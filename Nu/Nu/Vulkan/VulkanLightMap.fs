// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Numerics
open System.Runtime.InteropServices
open Vortice.Vulkan
open Prime
open Nu

/// Represents the environment filter data for a shader, including which mip of its input cube map is reflected when
/// it's not rough and how much it's blended over the previous filter.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type EnvironmentFilterStruct =
    [<FieldOffset(0)>] val mutable roughness : single
    [<FieldOffset(4)>] val mutable resolution : single
    [<FieldOffset(8)>] val mutable sampleLod : single
    [<FieldOffset(12)>] val mutable alpha : single

/// Represents the irradiance data for a shader - how many samples to take along each side of each of its input cube
/// map's faces from which mip, and how much it's blended over the previous irradiance.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type IrradianceStruct =
    [<FieldOffset(0)>] val mutable sampleResolution : int
    [<FieldOffset(4)>] val mutable sampleLod : single
    [<FieldOffset(8)>] val mutable alpha : single

/// Describes an irradiance pipeline that's loaded into GPU.
type IrradiancePipeline =
    { Eye3dUniform : VulkanBuffer
      IrradianceUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes an environment filter pipeline that's loaded into GPU.
type EnvironmentFilterPipeline =
    { Eye3dUniform : VulkanBuffer
      EnvironmentFilterUniform : VulkanBuffer
      Pipeline : Pipeline }

/// A collection of cube maps composing a single 3d light map.
type [<Struct>] LightMap =
    { Enabled : bool
      Origin : Vector3
      Bounds : Box3
      AmbientColor : Color
      AmbientBrightness : single
      IrradianceMap : Texture
      EnvironmentFilterMap : Texture }

/// Light map operations.
[<RequireQualifiedAccess>]
module LightMap =

    /// Render a face of a reflection map, including its mipmaps.
    let renderReflectionMapFace render lightAmbientOverride origin face (reflectionMap : Texture) getCommandBuffer =

        // construct geometry viewport
        let resolution = reflectionMap.TextureMetadata.TextureWidth
        let bounds = box2i v2iZero (v2iDup resolution)
        let geometryViewport = Viewport.make Constants.Render.NearPlaneDistanceOmnipresent Constants.Render.FarPlaneDistanceOmnipresent bounds bounds bounds

        // compute eye directions
        let (eyeForward, eyeUp) =
            match face with
            | 0 -> (v3Right, v3Down)    // (+x)
            | 1 -> (v3Left, v3Down)     // (-x)
            | 2 -> (v3Up, v3Back)       // (+y)
            | 3 -> (v3Down, v3Forward)  // (-y)
            | 4 -> (v3Back, v3Down)     // (+z)
            | 5 -> (v3Forward, v3Down)  // (-z)
            | _ -> failwithumf ()

        // compute views and projection
        let eyeRotationMatrix = Matrix4x4.CreateLookAt (v3Zero, eyeForward, eyeUp)
        let eyeRotation = (Quaternion.CreateFromRotationMatrix eyeRotationMatrix).Inverted // from world to view, so inverted
        let view = Matrix4x4.CreateLookAt (origin, origin + eyeForward, eyeUp)
        let viewSkyBox =
            match face with
            | 2 -> // NOTE: special case for sky box top.
                let (eyeForward, eyeUp) = (v3Down, v3Forward)
                let eyeRotationMatrix = Matrix4x4.CreateLookAt (v3Zero, eyeForward, eyeUp)
                Matrix4x4.Transpose eyeRotationMatrix
            | 3 -> // NOTE: special case for sky box bottom.
                let (eyeForward, eyeUp) = (v3Up, v3Back)
                let eyeRotationMatrix = Matrix4x4.CreateLookAt (v3Zero, eyeForward, eyeUp)
                Matrix4x4.Transpose eyeRotationMatrix
            | _ -> Matrix4x4.Transpose eyeRotationMatrix
        let frustum = Viewport.getFrustum origin eyeRotation MathF.PI_OVER_2 geometryViewport
        let projection = Matrix4x4.CreatePerspectiveFieldOfView (MathF.PI_OVER_2, 1.0f, geometryViewport.DistanceNear, geometryViewport.DistanceFar)
        let bounds = VkRect2D (0, 0, uint resolution, uint resolution)

        // render to reflection map face
        Hl.recordTransitionLayout true 1 face 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite reflectionMap.Image (getCommandBuffer ())
        render false lightAmbientOverride origin view viewSkyBox frustum projection projection bounds face reflectionMap.Image
        Hl.recordTransitionLayout true 1 face 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead reflectionMap.Image (getCommandBuffer ())

        // take a snapshot for testing
        //Hl.saveFramebufferRgbaToBitmap resolution resolution ("Reflection." + string reflectionCubeMapId + "." + string face + ".bmp")

        // generate the face's mipmaps
        Hl.recordGenerateMipmaps (getCommandBuffer ()) resolution resolution reflectionMap.MipLevels face reflectionMap.Image

    /// Allocate a reflection map to be rendered, mipmapped so its irradiance can be projected from a small mip.
    let allocateReflectionMap resolution context =
        let metadata = TextureMetadata.make resolution resolution
        let mips = inc (int (MathF.Log2 (single resolution)))
        let reflectionMapInternal =
            TextureInternal.create
                "Reflection Map" (MipmapManual mips) (AttachmentColor false) TextureCubeMap (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst)
                Rgba16f Rgba metadata context
        EagerTexture reflectionMapInternal

    /// Create a reflection map.
    let createReflectionMap render resolution origin ambientColor ambientBrightness getCommandBuffer context =

        // render each face of an allocated reflection map
        let reflectionMap = allocateReflectionMap resolution context
        let lightAmbientOverride = Some (ambientColor, ambientBrightness)
        for i in 0 .. dec 6 do
            renderReflectionMapFace render lightAmbientOverride origin i reflectionMap getCommandBuffer

        // fin
        reflectionMap

    /// Create an IrradiancePipeline.
    let createIrradiancePipeline shaderPath colorAttachmentFormat (context : VulkanContext) =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Irradiance Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let irradianceUniform = VulkanBuffer.create "Irradiance Uniform" Uniform sizeof<IrradianceStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath [|VulkanUnblended; VulkanTransparent|] [|CullNone|]
                [|Pipeline.vertex 0 CubeMap.VertexSize VkVertexInputRate.Vertex
                    [|Pipeline.attribute 0 Single3 0|]|]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1|]
                  Pipeline.descriptorSet<Texture>
                      [|Pipeline.descriptor 0 SampledImage FragmentStage 1|]
                  Pipeline.descriptorSet<Sampler>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; irradianceUniform|]

        // fin
        { Eye3dUniform = eyeUniform; IrradianceUniform = irradianceUniform; Pipeline = pipeline }

    /// Destroy an IrradiancePipeline.
    let destroyIrradiancePipeline (irradiancePipeline : IrradiancePipeline) context =
        Pipeline.destroy irradiancePipeline.Pipeline context

    /// Draw an irradiance map's coefficients.
    let drawIrradiance
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projection : Matrix4x4)
        (sampleResolution : int)
        (sampleLod : single)
        (alpha : single)
        (cubeMap : Texture)
        (sampler : Sampler)
        (geometry : CubeMapGeometry)
        (resolution : Vector2i)
        (colorAttachment : VkImageView)
        (pipeline : IrradiancePipeline)
        (getCommandBuffer : unit -> VkCommandBuffer)
        (context : VulkanContext) =

        // compute matrices
        let viewInverse = view.Inverted
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        let (blend, loadOperation) = if alpha < 1.0f then (VulkanTransparent, LoadAttachments) else (VulkanUnblended, DontCareAttachments)
        match Pipeline.tryGetVkPipeline blend CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify irradiance
                let irradiance = IrradianceStruct (sampleResolution = sampleResolution, sampleLod = sampleLod, alpha = alpha)
                VulkanBuffer.uploadValue irradiance pipeline.IrradianceUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.IrradianceUniform vkSet

            // specify cube map
            let mutable cubeMapDescriptorSet = Pipeline.specifyDescriptorSet 1 cubeMap pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 cubeMap vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 2 sampler pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 sampler vkSet

            // set up render
            let commandBuffer = getCommandBuffer ()
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment|] None renderArea loadOperation true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (commandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (commandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (commandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (commandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let mutable vertexBuffer = geometry.VertexBuffer.VkBuffer
            let mutable vertexOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (commandBuffer, 0u, 1u, &&vertexBuffer, &&vertexOffset)
            DeviceApi.vkCmdBindIndexBuffer (commandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&cubeMapDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 2u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (commandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering commandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Render an irradiance map - the spherical harmonic coefficients (bands 0 through 2) of the irradiance a cube map's
    /// radiance casts, convolved with the cosine lobe and divided by pi, one per texel of a 9x1 texture. They're
    /// projected from the cube map's mip of IrradianceSampleResolution if it has one, otherwise more densely from its
    /// full resolution. They're blended over the irradiance map's existing coefficients by the given alpha.
    let renderIrradianceMap (cubeMapSurface : CubeMapSurface) sampler alpha (irradianceMap : Texture) irradiancePipeline getCommandBuffer context =

        // compute sampling
        let cubeMap = cubeMapSurface.CubeMap
        let sampleLod = int (MathF.Log2 (single cubeMap.TextureMetadata.TextureWidth / single Constants.Render.IrradianceSampleResolution))
        let (sampleResolution, sampleLod) =
            if dec cubeMap.MipLevels >= sampleLod
            then (Constants.Render.IrradianceSampleResolution, sampleLod)
            else (Constants.Render.IrradianceSampleResolutionUnmipped, 0)

        // compute view and projection that cover the irradiance map with the cube's faces, one fragment per coefficient
        let view = Matrix4x4.Identity
        let projection = Matrix4x4.CreateScale (1.0f, 1.0f, 0.25f) * Matrix4x4.CreateTranslation (0.0f, 0.0f, 0.5f)

        // render coefficients to irradiance map
        let resolution = v2i irradianceMap.TextureMetadata.TextureWidth irradianceMap.TextureMetadata.TextureHeight
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite irradianceMap.Image (getCommandBuffer ())
        drawIrradiance
            v3Zero view projection sampleResolution (single sampleLod) alpha cubeMap sampler
            cubeMapSurface.Geometry resolution irradianceMap.ImageView
            irradiancePipeline getCommandBuffer context
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead irradianceMap.Image (getCommandBuffer ())

    /// Create an irradiance map.
    let createIrradianceMap cubeMapSurface sampler colorFormat irradiancePipeline getCommandBuffer context =

        // create irradiance map
        let metadata = TextureMetadata.make Constants.Render.IrradianceMapCoefficients 1
        let irradianceMapInternal =
            TextureInternal.create
                "Irradiance Map" MipmapNone (AttachmentColor false) Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc)
                colorFormat Rgba metadata context
        let irradianceMap = EagerTexture irradianceMapInternal

        // render irradiance map
        renderIrradianceMap cubeMapSurface sampler 1.0f irradianceMap irradiancePipeline getCommandBuffer context

        // fin
        irradianceMap
    
    /// Create an EnvironmentFilterPipeline.
    let createEnvironmentFilterPipeline shaderPath colorAttachmentFormat (context : VulkanContext) =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Environment Filter Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let environmentFilterUniform = VulkanBuffer.create "Environment Filter Uniform" Uniform sizeof<EnvironmentFilterStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath [|VulkanUnblended; VulkanTransparent|] [|CullNone|]
                [|Pipeline.vertex 0 ((3 (*position*)) * sizeof<single>) VkVertexInputRate.Vertex
                    [|Pipeline.attribute 0 Single3 0|]|]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1|]
                  Pipeline.descriptorSet<Texture>
                      [|Pipeline.descriptor 0 SampledImage FragmentStage 1|]
                  Pipeline.descriptorSet<Sampler>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; environmentFilterUniform|]

        // fin
        { Eye3dUniform = eyeUniform; EnvironmentFilterUniform = environmentFilterUniform; Pipeline = pipeline }
    
    /// Destroy an EnvironmentFilterPipeline.
    let destroyEnvironmentFilterPipeline environmentFilterPipeline context =
        Pipeline.destroy environmentFilterPipeline.Pipeline context
    
    /// Draw an environment filter.
    let drawEnvironmentFilter
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projection : Matrix4x4)
        (roughness : single)
        (resolution : single)
        (sampleLod : single)
        (alpha : single)
        (cubeMap : Texture)
        (sampler : Sampler)
        (geometry : CubeMapGeometry)
        (colorAttachment : VkImageView)
        (pipeline : EnvironmentFilterPipeline)
        (getCommandBuffer : unit -> VkCommandBuffer)
        (context : VulkanContext) =

        // compute matrices
        let viewInverse = view.Inverted
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        let (blend, loadOperation) = if alpha < 1.0f then (VulkanTransparent, LoadAttachments) else (VulkanUnblended, DontCareAttachments)
        match Pipeline.tryGetVkPipeline blend CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify environment filter
                let environmentFilter = EnvironmentFilterStruct (roughness = roughness, resolution = single cubeMap.TextureMetadata.TextureWidth, sampleLod = sampleLod, alpha = alpha)
                VulkanBuffer.uploadValue environmentFilter pipeline.EnvironmentFilterUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.EnvironmentFilterUniform vkSet

            // specify cube map
            let mutable cubeMapDescriptorSet = Pipeline.specifyDescriptorSet 1 cubeMap pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 cubeMap vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 2 sampler pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 sampler vkSet

            // set up render
            let commandBuffer = getCommandBuffer ()
            let mutable renderArea = VkRect2D (0, 0, uint resolution, uint resolution)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment|] None renderArea loadOperation true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (commandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (commandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (commandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (commandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let mutable vertexBuffer = geometry.VertexBuffer.VkBuffer
            let mutable vertexOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (commandBuffer, 0u, 1u, &&vertexBuffer, &&vertexOffset)
            DeviceApi.vkCmdBindIndexBuffer (commandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&cubeMapDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (commandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 2u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (commandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering commandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")
    
    /// Compute the view and projection for drawing a face of an environment filter map.
    let computeEnvironmentFilterViewProjection face =
        let view =
            match face with
            | 0 -> Matrix4x4.CreateLookAt (v3Zero, v3Right, v3Down)
            | 1 -> Matrix4x4.CreateLookAt (v3Zero, v3Left, v3Down)
            | 2 -> Matrix4x4.CreateLookAt (v3Zero, v3Up, v3Back)
            | 3 -> Matrix4x4.CreateLookAt (v3Zero, v3Down, v3Forward)
            | 4 -> Matrix4x4.CreateLookAt (v3Zero, v3Back, v3Down)
            | 5 -> Matrix4x4.CreateLookAt (v3Zero, v3Forward, v3Down)
            | _ -> failwithumf ()
        let projection = Matrix4x4.CreatePerspectiveFieldOfView (MathF.PI_OVER_2, 1.0f, 0.1f, 10.0f)
        (view, projection)

    /// Render a face of an environment filter map, including its mips.
    let renderEnvironmentFilterMapFace (cubeMapSurface : CubeMapSurface) sampler face (environmentFilterMap : Texture) environmentFilterPipeline getCommandBuffer context =

        // compute view and projection
        let (view, projection) = computeEnvironmentFilterViewProjection face

        // begin environment filter map face rendering
        let mips = environmentFilterMap.MipLevels
        Hl.recordTransitionLayout true mips face 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite environmentFilterMap.Image (getCommandBuffer ())

        // render environment filter map face mips
        for mip in 0 .. dec mips do

            // draw mip
            let eyeCenter = v3Zero // assuming origin
            let mipRoughness = single mip / single (dec mips)
            let mipResolution = single environmentFilterMap.TextureMetadata.TextureWidth * pown 0.5f mip
            drawEnvironmentFilter
                eyeCenter view projection mipRoughness mipResolution 0.0f 1.0f cubeMapSurface.CubeMap sampler
                cubeMapSurface.Geometry environmentFilterMap.SubViews[mip, face]
                environmentFilterPipeline getCommandBuffer context

            // take a snapshot for testing
            //Hl.saveFramebufferRgbaToBitmap (int mipResolution) (int mipResolution) ("EnvironmentFilter." + string face + "." + string mip + ".bmp")

        // end environment filter map face rendering
        Hl.recordTransitionLayout true mips face 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead environmentFilterMap.Image (getCommandBuffer ())

    /// Blend every face and mip of another environment filter map over an environment filter map by the given alpha.
    let blendEnvironmentFilterMap (environmentFilterMapSurface : CubeMapSurface) sampler alpha (environmentFilterMap : Texture) environmentFilterPipeline getCommandBuffer context =

        // begin environment filter map rendering
        let mips = environmentFilterMap.MipLevels
        Hl.recordTransitionLayout true mips 0 6 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite environmentFilterMap.Image (getCommandBuffer ())

        // draw each mip of the other map as is by reflecting it without roughness
        for face in 0 .. dec 6 do
            let (view, projection) = computeEnvironmentFilterViewProjection face
            for mip in 0 .. dec mips do
                let mipResolution = single environmentFilterMap.TextureMetadata.TextureWidth * pown 0.5f mip
                drawEnvironmentFilter
                    v3Zero view projection 0.0f mipResolution (single mip) alpha environmentFilterMapSurface.CubeMap sampler
                    environmentFilterMapSurface.Geometry environmentFilterMap.SubViews[mip, face]
                    environmentFilterPipeline getCommandBuffer context

        // end environment filter map rendering
        Hl.recordTransitionLayout true mips 0 6 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead environmentFilterMap.Image (getCommandBuffer ())

    /// Allocate an environment filter map to be rendered.
    let allocateEnvironmentFilterMap resolution colorFormat context =
        let metadata = TextureMetadata.make resolution resolution
        let environmentFilterMapInternal =
            TextureInternal.create
                "Environment Filter Map" (MipmapManual Constants.Render.EnvironmentFilterMips) (AttachmentColor false) TextureCubeMap (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc)
                colorFormat Rgba metadata context
        EagerTexture environmentFilterMapInternal

    /// Create an environment filter map.
    let createEnvironmentFilterMap resolution cubeMapSurface sampler colorFormat environmentFilterPipeline getCommandBuffer context =

        // render each face of an allocated environment filter map
        let environmentFilterMap = allocateEnvironmentFilterMap resolution colorFormat context
        for i in 0 .. dec 6 do
            renderEnvironmentFilterMapFace cubeMapSurface sampler i environmentFilterMap environmentFilterPipeline getCommandBuffer context

        // fin
        environmentFilterMap

    /// Create a light map with existing irradiance and environment filter maps.
    let createLightMap enabled origin ambientColor ambientBrightness bounds irradianceMap environmentFilterMap =
        { Enabled = enabled
          Origin = origin
          AmbientColor = ambientColor
          AmbientBrightness = ambientBrightness
          Bounds = bounds
          IrradianceMap = irradianceMap
          EnvironmentFilterMap = environmentFilterMap }

    /// Get the size in bytes of a light map's raw form, which is its irradiance map followed by each face of each mip
    /// of its environment filter map.
    let getRawSize irradianceFormat environmentFilterFormat environmentFilterResolution =
        let mutable size = ImageFormat.getImageSize Constants.Render.IrradianceMapCoefficients 1 irradianceFormat
        for mip in 0 .. dec Constants.Render.EnvironmentFilterMips do
            let mipResolution = environmentFilterResolution >>> mip
            size <- size + ImageFormat.getImageSize mipResolution mipResolution environmentFilterFormat * 6
        size

    /// Record commands to copy a light map's irradiance and environment filter maps to a buffer in raw form.
    let recordCopyToBuffer (irradianceMap : Texture) (environmentFilterMap : Texture) vkBuffer commandBuffer =

        // copy irradiance map
        let irradianceWidth = irradianceMap.TextureMetadata.TextureWidth
        let irradianceHeight = irradianceMap.TextureMetadata.TextureHeight
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentRead TransferSrc irradianceMap.Image commandBuffer
        Hl.recordCopyImageToBuffer commandBuffer irradianceWidth irradianceHeight 0 0 irradianceMap.Image 0UL vkBuffer
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color TransferSrc ColorAttachmentRead irradianceMap.Image commandBuffer

        // copy each face of each environment filter map mip
        let mutable offset = uint64 (ImageFormat.getImageSize irradianceWidth irradianceHeight irradianceMap.ImageFormat)
        let mips = environmentFilterMap.MipLevels
        Hl.recordTransitionLayout true mips 0 6 VkImageAspectFlags.Color ColorAttachmentRead TransferSrc environmentFilterMap.Image commandBuffer
        for mip in 0 .. dec mips do
            let mipResolution = environmentFilterMap.TextureMetadata.TextureWidth >>> mip
            for face in 0 .. dec 6 do
                Hl.recordCopyImageToBuffer commandBuffer mipResolution mipResolution mip face environmentFilterMap.Image offset vkBuffer
                offset <- offset + uint64 (ImageFormat.getImageSize mipResolution mipResolution environmentFilterMap.ImageFormat)
        Hl.recordTransitionLayout true mips 0 6 VkImageAspectFlags.Color TransferSrc ColorAttachmentRead environmentFilterMap.Image commandBuffer

    /// Create a light map's irradiance and environment filter maps, recording commands to fill them from a buffer in
    /// raw form.
    let createMapsFromBuffer irradianceFormat environmentFilterFormat environmentFilterResolution vkBuffer commandBuffer context =

        // create irradiance map from buffer
        let irradianceWidth = Constants.Render.IrradianceMapCoefficients
        let irradianceMetadata = TextureMetadata.make irradianceWidth 1
        let irradianceMapInternal =
            TextureInternal.create
                "Irradiance Map" MipmapNone AttachmentNone Texture2d VkImageUsageFlags.TransferSrc
                irradianceFormat Rgba irradianceMetadata context
        Hl.recordCopyBufferToImage commandBuffer irradianceWidth 1 0 0 0UL vkBuffer irradianceMapInternal.Image

        // create environment filter map from buffer, filling each face of each mip
        let mutable offset = uint64 (ImageFormat.getImageSize irradianceWidth 1 irradianceFormat)
        let environmentFilterMetadata = TextureMetadata.make environmentFilterResolution environmentFilterResolution
        let environmentFilterMapInternal =
            TextureInternal.create
                "Environment Filter Map" (MipmapManual Constants.Render.EnvironmentFilterMips) AttachmentNone TextureCubeMap VkImageUsageFlags.TransferSrc
                environmentFilterFormat Rgba environmentFilterMetadata context
        for mip in 0 .. dec Constants.Render.EnvironmentFilterMips do
            let mipResolution = environmentFilterResolution >>> mip
            for face in 0 .. dec 6 do
                Hl.recordCopyBufferToImage commandBuffer mipResolution mipResolution mip face offset vkBuffer environmentFilterMapInternal.Image
                offset <- offset + uint64 (ImageFormat.getImageSize mipResolution mipResolution environmentFilterFormat)

        // fin
        (EagerTexture irradianceMapInternal, EagerTexture environmentFilterMapInternal)

    /// Destroy a light map, including its irradiance environment filter maps.
    let destroyLightMap lightMap context =
        Texture.destroy lightMap.IrradianceMap context
        Texture.destroy lightMap.EnvironmentFilterMap context
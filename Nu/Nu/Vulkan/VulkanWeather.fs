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

/// The precipitation's uniform values, laid out as the precipitation shaders' PrecipitationStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type PrecipitationStruct =
    [<FieldOffset(0)>] val mutable wind : Vector3
    [<FieldOffset(12)>] val mutable padding0 : single
    [<FieldOffset(16)>] val mutable windOffset : Vector2
    [<FieldOffset(24)>] val mutable padding1 : single
    [<FieldOffset(28)>] val mutable padding2 : single
    [<FieldOffset(32)>] val mutable rainColor : Vector4
    [<FieldOffset(48)>] val mutable rainWidth : single
    [<FieldOffset(52)>] val mutable rainFallSpeed : single
    [<FieldOffset(56)>] val mutable rainFallOffset : single
    [<FieldOffset(60)>] val mutable padding3 : single
    [<FieldOffset(64)>] val mutable snowColor : Vector4
    [<FieldOffset(80)>] val mutable snowSize : single
    [<FieldOffset(84)>] val mutable snowFallSpeed : single
    [<FieldOffset(88)>] val mutable snowFallOffset : single
    [<FieldOffset(92)>] val mutable swayOffset : single
    [<FieldOffset(96)>] val mutable skyLight : Vector3
    [<FieldOffset(108)>] val mutable lightsCount : int
    [<FieldOffset(112)>] val mutable lightCutoffMargin : single
    [<FieldOffset(116)>] val mutable lightScalar : single
    [<FieldOffset(120)>] val mutable ceilingBegin : single
    [<FieldOffset(124)>] val mutable ceilingEnd : single
    [<FieldOffset(128)>] val mutable waterLevel : single // beneath which the water the eye is near hides precipitation
    [<FieldOffset(132)>] val mutable padding4 : single
    [<FieldOffset(136)>] val mutable padding5 : single
    [<FieldOffset(140)>] val mutable padding6 : single
    [<FieldOffset(144)>] val mutable obstructionMatrix : Matrix4x4
    [<FieldOffset(208)>] val mutable obstructionDepth : single
    [<FieldOffset(212)>] val mutable obstructionEnabled : int
    [<FieldOffset(216)>] val mutable precipitationType : int // 0 for rain, 1 for snow

/// Describes the pipeline that renders rain and snow around the eye.
type PrecipitationPipeline =
    { Eye3dUniform : VulkanBuffer
      PrecipitationUniform : VulkanBuffer
      Light3dsUniform : VulkanBuffer
      ShadowMatricesUniform : VulkanBuffer
      Pipeline : Pipeline }

/// A lightning bolt's uniform values, laid out as the lightning shaders' LightningStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type LightningStruct =
    [<FieldOffset(0)>] val mutable top : Vector3
    [<FieldOffset(12)>] val mutable brightness : single
    [<FieldOffset(16)>] val mutable bottom : Vector3
    [<FieldOffset(28)>] val mutable seed : int
    [<FieldOffset(32)>] val mutable color : Vector3

/// Describes the pipeline that renders lightning bolts.
type LightningPipeline =
    { Eye3dUniform : VulkanBuffer
      LightningUniform : VulkanBuffer
      Pipeline : Pipeline }

/// The surface weather's uniform values, laid out as the surface weather shader's SurfaceWeatherStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SurfaceWeatherStruct =
    [<FieldOffset(0)>] val mutable obstructionMatrix : Matrix4x4
    [<FieldOffset(64)>] val mutable obstructionDepth : single
    [<FieldOffset(68)>] val mutable obstructionEnabled : int
    [<FieldOffset(72)>] val mutable wetness : single
    [<FieldOffset(76)>] val mutable snowCover : single
    [<FieldOffset(80)>] val mutable snowColor : Vector3

/// The geometry buffers that weathered surfaces are written to, read in place of the originals by the passes after.
type SurfaceWeatherAttachments =
    { WeatheredAlbedoPlusTexture : Texture
      WeatheredMaterialTexture : Texture
      WeatheredNormalPlusTexture : Texture
      WeatheredClearCoatPlusTexture : Texture }

/// Describes the pipeline that wets surfaces and covers them in snow.
type SurfaceWeatherPipeline =
    { Eye3dUniform : VulkanBuffer
      SurfaceWeatherUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Weather operations.
[<RequireQualifiedAccess>]
module Weather =

    /// The most rain streaks drawn at once, when rain is at its heaviest.
    let [<Literal>] RainCountMax = 8192

    /// The most snowflakes drawn at once, when snow is at its heaviest.
    let [<Literal>] SnowCountMax = 8192

    /// Unpack an obstruction map's flipped matrix and depth span, if any, into the values its shaders take.
    let unpackObstruction (obstructionOpt : struct (Matrix4x4 * single) voption) =
        match obstructionOpt with
        | ValueSome struct (matrix, depth) -> struct (matrix, depth, 1)
        | ValueNone -> struct (m4Identity, 1.0f, 0)

    /// Create the pipeline that renders rain and snow.
    let createPrecipitationPipeline colorAttachmentFormat depthAttachmentFormat context : PrecipitationPipeline =
        let eyeUniform = VulkanBuffer.create "Precipitation Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let precipitationUniform = VulkanBuffer.create "Precipitation Uniform" Uniform sizeof<PrecipitationStruct> context
        let lightsUniform = VulkanBuffer.create "Precipitation Lights Uniform" Uniform (Constants.Render.LightsMaxDeferred * sizeof<Light3dStruct>) context
        let shadowMatricesUniform = VulkanBuffer.create "Precipitation Shadow Matrices Uniform" Uniform (Constants.Render.ShadowMatricesMax * sizeof<Matrix4x4>) context
        let pipeline =
            Pipeline.create
                Constants.Paths.PrecipitationShaderFilePath
                [|VulkanTransmissive|] [|CullNone|]
                [|Pipeline.vertex 0 (PhysicallyBased.StaticVertexFieldCount * sizeof<single>) VkVertexInputRate.Vertex
                    [|Pipeline.attribute 0 Single3 0
                      Pipeline.attribute 1 Single2 12|]|]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer VertexAndFragmentStage 1 // precipitation
                      Pipeline.descriptor 2 SampledImage VertexStage 1 // obstructionTexture
                      Pipeline.descriptor 3 UniformBuffer VertexStage 1 // lights
                      Pipeline.descriptor 4 UniformBuffer VertexStage 1 // shadowMatrices
                      Pipeline.descriptor 5 SampledImage VertexStage 1 // shadowTextures
                      Pipeline.descriptor 6 SampledImage VertexStage 1|] // shadowMaps
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler VertexStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] (Some depthAttachmentFormat)
                [|eyeUniform; precipitationUniform; lightsUniform; shadowMatricesUniform|]
        { Eye3dUniform = eyeUniform
          PrecipitationUniform = precipitationUniform
          Light3dsUniform = lightsUniform
          ShadowMatricesUniform = shadowMatricesUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that renders rain and snow.
    let destroyPrecipitationPipeline (pipeline : PrecipitationPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw rain and snow around the eye over the scene, depth tested against it.
    let drawPrecipitation
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (wind : Vector3)
        (windOffset : Vector2)
        (rain : single)
        (rainColor : Color)
        (rainWidth : single)
        (snow : single)
        (snowColor : Color)
        (snowSize : single)
        (fallOffsets : Vector2)
        (swayOffset : single)
        (skyLight : Color)
        (ceilingOpt : Vector2 option)
        (waterLevel : single)
        (lightCutoffMargin : single)
        (lightOrigins : Vector3 array)
        (lightDirections : Vector3 array)
        (lightColors : Color array)
        (lightBrightnesses : single array)
        (lightAttenuationLinears : single array)
        (lightAttenuationQuadratics : single array)
        (lightCutoffs : single array)
        (lightTypes : int array)
        (lightConeInners : single array)
        (lightConeOuters : single array)
        (lightShadowIndices : int array)
        (lightsCount : int)
        (shadowMatrices : Matrix4x4 array)
        (obstructionOpt : struct (Matrix4x4 * single) voption)
        (obstructionTexture : Texture)
        (shadowTextureArray : Texture)
        (shadowMapArray : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PrecipitationPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices, reversing depth as the geometry passes do
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.FlippedReversed
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when there's something to draw and the required vkPipeline exists
        let rainCount = int (single RainCountMax * Math.Clamp (rain, 0.0f, 1.0f))
        let snowCount = int (single SnowCountMax * Math.Clamp (snow, 0.0f, 1.0f))
        match Pipeline.tryGetVkPipeline VulkanTransmissive CullNone pipeline.Pipeline with
        | Some vkPipeline when rainCount > 0 || snowCount > 0 ->

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render, testing against the scene's depth without writing it
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] (Some depthAttachment.ImageView) renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, VkFrontFace.CounterClockwise)
            DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
            DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, false)
            DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, VkCompareOp.GreaterOrEqual)

            // bind the quad's vertices alone since each particle is derived from its instance index
            let mutable vertexBuffer = geometry.VertexBuffer.VkBuffer
            let mutable vertexOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 1u, &&vertexBuffer, &&vertexOffset)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind samplers
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw rain then snow, each as instances of the quad
            for (precipitationType, count) in [|(0, rainCount); (1, snowCount)|] do
                if count > 0 then

                    // specify uniforms and textures, the precipitation type among them
                    let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                        let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                        VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                        Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet
                        let ceiling =
                            match ceilingOpt with
                            | Some ceiling -> ceiling
                            | None -> Constants.Environment.PrecipitationCeilingUnreachable
                        let struct (obstructionMatrix, obstructionDepth, obstructionEnabled) = unpackObstruction obstructionOpt
                        let precipitation =
                            PrecipitationStruct
                                (wind = wind,
                                 windOffset = windOffset,
                                 rainColor = rainColor.V4,
                                 rainWidth = rainWidth,
                                 rainFallSpeed = Constants.Environment.PrecipitationRainFallSpeed,
                                 rainFallOffset = fallOffsets.X,
                                 snowColor = snowColor.V4,
                                 snowSize = snowSize,
                                 snowFallSpeed = Constants.Environment.PrecipitationSnowFallSpeed,
                                 snowFallOffset = fallOffsets.Y,
                                 swayOffset = swayOffset,
                                 skyLight = skyLight.V3,
                                 lightsCount = lightsCount,
                                 lightCutoffMargin = lightCutoffMargin,
                                 lightScalar = Constants.Environment.WeatherLightScalar,
                                 ceilingBegin = ceiling.X,
                                 ceilingEnd = ceiling.Y,
                                 waterLevel = waterLevel,
                                 obstructionMatrix = obstructionMatrix,
                                 obstructionDepth = obstructionDepth,
                                 obstructionEnabled = obstructionEnabled,
                                 precipitationType = precipitationType)
                        VulkanBuffer.uploadValue precipitation pipeline.PrecipitationUniform context
                        Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.PrecipitationUniform vkSet
                        Pipeline.writeDescriptorSampledTexture 2 0 obstructionTexture vkSet

                        // specify the lights sorted around the eye, those the shaders scatter individually
                        let mutable light = Light3dStruct ()
                        use lightPtr = fixed &light
                        for i in 0 .. dec Constants.Render.LightsMaxDeferred do
                            if i < lightOrigins.Length then
                                light.origin <- lightOrigins[i]
                                light.direction <- lightDirections[i]
                                light.color <- lightColors[i].V3
                                light.brightness <- lightBrightnesses[i]
                                light.attenuationLinear <- lightAttenuationLinears[i]
                                light.attenuationQuadratic <- lightAttenuationQuadratics[i]
                                light.cutoff <- lightCutoffs[i]
                                light.lightType <- lightTypes[i]
                                light.coneInner <- lightConeInners[i]
                                light.coneOuter <- lightConeOuters[i]
                                light.shadowIndex <- lightShadowIndices[i]
                            else light <- Unchecked.defaultof<_>
                            VulkanBuffer.writeSubdata (i * sizeof<Light3dStruct>) 0 sizeof<Light3dStruct> 1 (NativeInterop.NativePtr.toNativeInt lightPtr) pipeline.Light3dsUniform context
                        VulkanBuffer.flushSubdata 0 0 sizeof<Light3dStruct> Constants.Render.LightsMaxDeferred pipeline.Light3dsUniform context
                        Pipeline.writeDescriptorUniformBuffer 3 0 pipeline.Light3dsUniform vkSet

                        // specify the shadows that the lights cast
                        use shadowMatricesPin = new ArrayPin<_> (shadowMatrices)
                        let shadowMatricesCount = min shadowMatrices.Length Constants.Render.ShadowMatricesMax
                        VulkanBuffer.uploadData sizeof<Matrix4x4> shadowMatricesCount shadowMatricesPin.NativeInt pipeline.ShadowMatricesUniform context
                        Pipeline.writeDescriptorUniformBuffer 4 0 pipeline.ShadowMatricesUniform vkSet
                        Pipeline.writeDescriptorSampledTexture 5 0 shadowTextureArray vkSet
                        Pipeline.writeDescriptorSampledTexture 6 0 shadowMapArray vkSet

                    // draw
                    DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
                    DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint count, 0u, 0, 0u)
                    Hl.reportDrawCall count true
                    Pipeline.advance pipeline.Pipeline

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // nothing to draw
        | Some _ -> ()

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create the pipeline that renders lightning bolts.
    let createLightningPipeline colorAttachmentFormat depthAttachmentFormat context : LightningPipeline =
        let eyeUniform = VulkanBuffer.create "Lightning Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightningUniform = VulkanBuffer.create "Lightning Uniform" Uniform sizeof<LightningStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.LightningShaderFilePath
                [|VulkanTransmissive|] [|CullNone|]
                [|Pipeline.vertex 0 (PhysicallyBased.StaticVertexFieldCount * sizeof<single>) VkVertexInputRate.Vertex
                    [|Pipeline.attribute 0 Single3 0
                      Pipeline.attribute 1 Single2 12|]|]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer VertexAndFragmentStage 1|]|] // lightning
                [||] [|colorAttachmentFormat|] (Some depthAttachmentFormat)
                [|eyeUniform; lightningUniform|]
        { Eye3dUniform = eyeUniform
          LightningUniform = lightningUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that renders lightning bolts.
    let destroyLightningPipeline (pipeline : LightningPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw a lightning bolt over the scene, depth tested against it.
    let drawLightning
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (color : Color)
        (brightness : single)
        (top : Vector3)
        (bottom : Vector3)
        (seed : int)
        (colorAttachment : Texture)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : LightningPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices, reversing depth as the geometry passes do
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.FlippedReversed
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when there's something to draw and the required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanTransmissive CullNone pipeline.Pipeline with
        | Some vkPipeline when brightness > 0.0f ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet
                let lightning = LightningStruct (top = top, brightness = brightness, bottom = bottom, seed = seed, color = color.V3)
                VulkanBuffer.uploadValue lightning pipeline.LightningUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.LightningUniform vkSet

            // set up render, testing against the scene's depth without writing it
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] (Some depthAttachment.ImageView) renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, VkFrontFace.CounterClockwise)
            DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
            DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, false)
            DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, VkCompareOp.GreaterOrEqual)

            // bind the quad's vertices alone since each segment is derived from its instance index
            let mutable vertexBuffer = geometry.VertexBuffer.VkBuffer
            let mutable vertexOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 1u, &&vertexBuffer, &&vertexOffset)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor set
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)

            // draw each segment of each channel as an instance of the quad
            let instanceCount = Constants.Environment.LightningInstanceCount
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint instanceCount, 0u, 0, 0u)
            Hl.reportDrawCall instanceCount true

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline

        // nothing to draw
        | Some _ -> ()

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create the geometry buffers that weathered surfaces are written to, matching the formats of the originals.
    let createSurfaceWeatherAttachments resolutionX resolutionY context : SurfaceWeatherAttachments =
        { WeatheredAlbedoPlusTexture = Attachment.createColorAttachment "Weathered Albedo Plus" Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba resolutionX resolutionY context
          WeatheredMaterialTexture = Attachment.createColorAttachment "Weathered Material" Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba resolutionX resolutionY context
          WeatheredNormalPlusTexture = Attachment.createColorAttachment "Weathered Normal Plus" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context
          WeatheredClearCoatPlusTexture = Attachment.createColorAttachment "Weathered Clear Coat Plus" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context }

    /// Update the size of the geometry buffers that weathered surfaces are written to.
    let updateSurfaceWeatherAttachmentsSize resolutionX resolutionY (attachments : SurfaceWeatherAttachments) context =
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.WeatheredAlbedoPlusTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.WeatheredMaterialTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.WeatheredNormalPlusTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.WeatheredClearCoatPlusTexture context

    /// Destroy the geometry buffers that weathered surfaces are written to.
    let destroySurfaceWeatherAttachments (attachments : SurfaceWeatherAttachments) context =
        Texture.destroy attachments.WeatheredAlbedoPlusTexture context
        Texture.destroy attachments.WeatheredMaterialTexture context
        Texture.destroy attachments.WeatheredNormalPlusTexture context
        Texture.destroy attachments.WeatheredClearCoatPlusTexture context

    /// Create the pipeline that wets surfaces and covers them in snow.
    let createSurfaceWeatherPipeline (attachments : SurfaceWeatherAttachments) context : SurfaceWeatherPipeline =
        let eyeUniform = VulkanBuffer.create "Surface Weather Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let surfaceWeatherUniform = VulkanBuffer.create "Surface Weather Uniform" Uniform sizeof<SurfaceWeatherStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.SurfaceWeatherShaderFilePath
                [|VulkanUnblended|] [|CullNone|] PhysicallyBased.StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // surface weather
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // albedoPlusTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // materialTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // normalPlusTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // clearCoatPlusTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1|] // obstructionTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||]
                [|attachments.WeatheredAlbedoPlusTexture.ImageFormat
                  attachments.WeatheredMaterialTexture.ImageFormat
                  attachments.WeatheredNormalPlusTexture.ImageFormat
                  attachments.WeatheredClearCoatPlusTexture.ImageFormat|]
                None
                [|eyeUniform; surfaceWeatherUniform|]
        { Eye3dUniform = eyeUniform
          SurfaceWeatherUniform = surfaceWeatherUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that wets surfaces and covers them in snow.
    let destroySurfaceWeatherPipeline (pipeline : SurfaceWeatherPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the geometry buffers' surfaces wetted and covered in snow where open to the sky into the weathered geometry
    /// buffers.
    let drawSurfaceWeather
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (wetness : single)
        (snowCover : single)
        (snowColor : Color)
        (obstructionOpt : struct (Matrix4x4 * single) voption)
        (obstructionTexture : Texture)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (unfilteredSampler : Sampler)
        (attachments : SurfaceWeatherAttachments)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : SurfaceWeatherPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms and textures
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet
                let struct (obstructionMatrix, obstructionDepth, obstructionEnabled) = unpackObstruction obstructionOpt
                let surfaceWeather =
                    SurfaceWeatherStruct
                        (obstructionMatrix = obstructionMatrix,
                         obstructionDepth = obstructionDepth,
                         obstructionEnabled = obstructionEnabled,
                         wetness = wetness,
                         snowCover = snowCover,
                         snowColor = snowColor.V3)
                VulkanBuffer.uploadValue surfaceWeather pipeline.SurfaceWeatherUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.SurfaceWeatherUniform vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 obstructionTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let weatheredTextures =
                [|attachments.WeatheredAlbedoPlusTexture
                  attachments.WeatheredMaterialTexture
                  attachments.WeatheredNormalPlusTexture
                  attachments.WeatheredClearCoatPlusTexture|]
            for texture in weatheredTextures do
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite texture context.RenderCommandBuffer
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo (weatheredTextures |> Array.map _.ImageView) None renderArea DontCareAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer
            Hl.reportDrawCall 1 true

            // tear down render
            for texture in weatheredTextures do
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead texture context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")
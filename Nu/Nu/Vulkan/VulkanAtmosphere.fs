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

/// Describes a pipeline that renders one of the atmosphere's lookup tables.
type AtmosphereLookupPipeline =
    { AtmosphereUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the pipeline that renders the clouds at a fraction of the screen's resolution.
type AtmosphereCloudsPipeline =
    { Eye3dUniform : VulkanBuffer
      AtmosphereUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the pipeline that renders the clouds' shadow map around the eye.
type AtmosphereCloudShadowPipeline =
    { AtmosphereUniform : VulkanBuffer
      Pipeline : Pipeline }

/// The atmosphere's lookup tables and the clouds' shadow map, rendered each frame that an atmosphere is present, the
/// clouds' 3d noise texture, loaded from its asset, and the clouds themselves along with their distances, rendered at a
/// fraction of the screen's resolution by each pass that draws the atmosphere.
type AtmosphereLookups =
    { TransmittanceTexture : Texture
      MultiScatteringTexture : Texture
      CloudNoiseTexture : Texture
      CloudShadowTexture : Texture
      CloudTexture : Texture
      CloudDistanceTexture : Texture }

/// Atmosphere operations.
[<RequireQualifiedAccess>]
module Atmosphere =

    /// Create the atmosphere's lookup tables.
    let createAtmosphereLookups context =
        let transmittanceResolution = Constants.Render.AtmosphereTransmittanceResolution
        let multiScatteringResolution = Constants.Render.AtmosphereMultiScatteringResolution
        let transmittanceTexture = Attachment.createColorAttachment Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba transmittanceResolution.X transmittanceResolution.Y context
        let multiScatteringTexture = Attachment.createColorAttachment Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba multiScatteringResolution.X multiScatteringResolution.Y context
        let cloudNoiseTexture =
            let extension = match Constants.Render.TextureBlockCompression with BcCompression -> ".dds" | AstcCompression -> ".ktx"
            match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/CloudNoise3d" + extension) RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load cloud noise texture due to: " + error)
        let cloudShadowResolution = Constants.Render.AtmosphereCloudShadowResolution
        let cloudShadowTexture = Attachment.createColorAttachment Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba cloudShadowResolution cloudShadowResolution context
        { TransmittanceTexture = transmittanceTexture
          MultiScatteringTexture = multiScatteringTexture
          CloudNoiseTexture = cloudNoiseTexture
          CloudShadowTexture = cloudShadowTexture
          CloudTexture = Attachment.createColorAttachment Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba 1 1 context
          CloudDistanceTexture = Attachment.createColorAttachment Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba 1 1 context }

    /// Update the size of the attachments the clouds render to.
    let updateAtmosphereCloudAttachmentsSize resolutionX resolutionY lookups context =
        Attachment.updateColorAttachmentSize resolutionX resolutionY lookups.CloudTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY lookups.CloudDistanceTexture context

    /// Destroy the atmosphere's lookup tables.
    let destroyAtmosphereLookups lookups context =
        Texture.destroy lookups.TransmittanceTexture context
        Texture.destroy lookups.MultiScatteringTexture context
        Texture.destroy lookups.CloudNoiseTexture context
        Texture.destroy lookups.CloudShadowTexture context
        Texture.destroy lookups.CloudTexture context
        Texture.destroy lookups.CloudDistanceTexture context

    /// Create the pipeline that renders the clouds' shadow map.
    let createAtmosphereCloudShadowPipeline colorAttachmentFormat context : AtmosphereCloudShadowPipeline =
        let atmosphereUniform = VulkanBuffer.create Uniform sizeof<AtmosphereStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.AtmosphereCloudShadowShaderFilePath
                [|VulkanUnblended|] [|CullNone|] PhysicallyBased.StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // atmosphere
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // cloudNoiseTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // cloudSampler
                [|Pipeline.pushConstant 0 (2 * sizeof<Vector4>) FragmentStage|] [|colorAttachmentFormat|] None
                [|atmosphereUniform|]
        { AtmosphereUniform = atmosphereUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that renders the clouds' shadow map.
    let destroyAtmosphereCloudShadowPipeline (pipeline : AtmosphereCloudShadowPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Create the pipeline that renders the transmittance lookup table.
    let createAtmosphereTransmittancePipeline colorAttachmentFormat context : AtmosphereLookupPipeline =
        let atmosphereUniform = VulkanBuffer.create Uniform sizeof<AtmosphereStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.AtmosphereTransmittanceShaderFilePath
                [|VulkanUnblended|] [|CullNone|] PhysicallyBased.StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1|]|] // atmosphere
                [||] [|colorAttachmentFormat|] None
                [|atmosphereUniform|]
        { AtmosphereUniform = atmosphereUniform
          Pipeline = pipeline }

    /// Create the pipeline that renders the multiple scattering lookup table.
    let createAtmosphereMultiScatteringPipeline colorAttachmentFormat context : AtmosphereLookupPipeline =
        let atmosphereUniform = VulkanBuffer.create Uniform sizeof<AtmosphereStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.AtmosphereMultiScatteringShaderFilePath
                [|VulkanUnblended|] [|CullNone|] PhysicallyBased.StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // atmosphere
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // transmittanceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [|atmosphereUniform|]
        { AtmosphereUniform = atmosphereUniform
          Pipeline = pipeline }

    /// Create the pipeline that renders the clouds at a fraction of the screen's resolution.
    let createAtmosphereCloudsPipeline cloudFormat cloudDistanceFormat context : AtmosphereCloudsPipeline =
        let eyeUniform = VulkanBuffer.create Uniform sizeof<Eye3dStruct> context
        let atmosphereUniform = VulkanBuffer.create Uniform sizeof<AtmosphereStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.AtmosphereCloudsShaderFilePath
                [|VulkanUnblended|] [|CullNone|] PhysicallyBased.StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // atmosphere
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // transmittanceTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // multiScatteringTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1|] // cloudNoiseTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // filteredSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // cloudSampler
                [||] [|cloudFormat; cloudDistanceFormat|] None
                [|eyeUniform; atmosphereUniform|]
        { Eye3dUniform = eyeUniform
          AtmosphereUniform = atmosphereUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that renders the clouds.
    let destroyAtmosphereCloudsPipeline (pipeline : AtmosphereCloudsPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Destroy a pipeline that renders one of the atmosphere's lookup tables.
    let destroyAtmosphereLookupPipeline (pipeline : AtmosphereLookupPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw a full-screen quad with the given pipeline and descriptor sets into the given attachment.
    let private drawQuad
        (vkPipeline : VkPipeline)
        (pipelineLayout : VkPipelineLayout)
        (descriptorSets : VkDescriptorSet array)
        (colorAttachment : Texture)
        (loadOperation : LoadOperation)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (context : VulkanContext) =

        // set up render
        let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable vkViewport = Hl.makeViewport false renderArea
        Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea loadOperation true $ fun renderingInfo ->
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
        for i in 0 .. dec descriptorSets.Length do
            let mutable descriptorSet = descriptorSets[i]
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipelineLayout, uint i, 1u, &&descriptorSet, 0u, nullPtr)

        // draw
        DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

        // tear down render
        DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // report drawing
        Hl.reportDrawCall 1 true

    /// Render the atmosphere's lookup tables, transmittance first since multiple scattering reads it.
    let drawAtmosphereLookups
        (atmosphere : AtmosphereStruct)
        (filteredSampler : Sampler)
        (lookups : AtmosphereLookups)
        (geometry : PhysicallyBasedGeometry)
        (transmittancePipeline : AtmosphereLookupPipeline)
        (multiScatteringPipeline : AtmosphereLookupPipeline)
        (context : VulkanContext) =

        // render transmittance lookup table
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone transmittancePipeline.Pipeline with
        | Some vkPipeline ->
            let uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 transmittancePipeline.Pipeline.DrawIndex transmittancePipeline.Pipeline $ fun vkSet ->
                VulkanBuffer.uploadValue atmosphere transmittancePipeline.AtmosphereUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 transmittancePipeline.AtmosphereUniform vkSet
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite lookups.TransmittanceTexture context.RenderCommandBuffer
            drawQuad
                vkPipeline transmittancePipeline.Pipeline.PipelineLayout [|uniformsDescriptorSet|]
                lookups.TransmittanceTexture (ClearAttachments Constants.Render.ViewportClearColor)
                Constants.Render.AtmosphereTransmittanceResolution geometry context
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead lookups.TransmittanceTexture context.RenderCommandBuffer
            Pipeline.advance transmittancePipeline.Pipeline
            VulkanContext.advanceRenderCommandBuffer context
        | None -> Log.warnOnce ("Cannot draw " + getTypeName transmittancePipeline + " because VkPipeline does not exist.")

        // render multiple scattering lookup table
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone multiScatteringPipeline.Pipeline with
        | Some vkPipeline ->
            let uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 multiScatteringPipeline.Pipeline.DrawIndex multiScatteringPipeline.Pipeline $ fun vkSet ->
                VulkanBuffer.uploadValue atmosphere multiScatteringPipeline.AtmosphereUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 multiScatteringPipeline.AtmosphereUniform vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 lookups.TransmittanceTexture vkSet
            let samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit multiScatteringPipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite lookups.MultiScatteringTexture context.RenderCommandBuffer
            drawQuad
                vkPipeline multiScatteringPipeline.Pipeline.PipelineLayout [|uniformsDescriptorSet; samplersDescriptorSet|]
                lookups.MultiScatteringTexture (ClearAttachments Constants.Render.ViewportClearColor)
                Constants.Render.AtmosphereMultiScatteringResolution geometry context
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead lookups.MultiScatteringTexture context.RenderCommandBuffer
            Pipeline.advance multiScatteringPipeline.Pipeline
            VulkanContext.advanceRenderCommandBuffer context
        | None -> Log.warnOnce ("Cannot draw " + getTypeName multiScatteringPipeline + " because VkPipeline does not exist.")

    /// Render the clouds' shadow map centered on the given point and covering the given span, both in meters of scene,
    /// cast along the given direction toward the light.
    let drawAtmosphereCloudShadow
        (atmosphere : AtmosphereStruct)
        (center : Vector2)
        (span : single)
        (shadowScalar : single)
        (lightDirection : Vector3)
        (cloudSampler : Sampler)
        (lookups : AtmosphereLookups)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : AtmosphereCloudShadowPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms, textures, and samplers
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                VulkanBuffer.uploadValue atmosphere pipeline.AtmosphereUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.AtmosphereUniform vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 lookups.CloudNoiseTexture vkSet
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 cloudSampler vkSet

            // set up render
            let texture = lookups.CloudShadowTexture
            let metadata = texture.TextureMetadata
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite texture context.RenderCommandBuffer
            let mutable renderArea = VkRect2D (0, 0, uint metadata.TextureWidth, uint metadata.TextureHeight)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|texture.ImageView|] None renderArea DontCareAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline, map placement, and light direction
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            let constants = [|Vector4 (center.X, center.Y, span, shadowScalar); Vector4 (lightDirection, 0.0f)|]
            use constantsPin = new ArrayPin<_> (constants)
            DeviceApi.vkCmdPushConstants
                (context.RenderCommandBuffer, pipeline.Pipeline.PipelineLayout, FragmentStage.VkShaderStageFlags,
                 0u, uint (2 * sizeof<Vector4>), constantsPin.VoidPtr)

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
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead texture context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline
            VulkanContext.advanceRenderCommandBuffer context

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Draw the clouds and their distances into their attachments at those attachments' resolution.
    let drawAtmosphereClouds
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (atmosphere : AtmosphereStruct)
        (lookups : AtmosphereLookups)
        (filteredSampler : Sampler)
        (cloudSampler : Sampler)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : AtmosphereCloudsPipeline)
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
                VulkanBuffer.uploadValue atmosphere pipeline.AtmosphereUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.AtmosphereUniform vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 lookups.TransmittanceTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 lookups.MultiScatteringTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 lookups.CloudNoiseTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 cloudSampler vkSet

            // set up render
            let cloudTexture = lookups.CloudTexture
            let cloudDistanceTexture = lookups.CloudDistanceTexture
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite cloudTexture context.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite cloudDistanceTexture context.RenderCommandBuffer
            let metadata = cloudTexture.TextureMetadata
            let mutable renderArea = VkRect2D (0, 0, uint metadata.TextureWidth, uint metadata.TextureHeight)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|cloudTexture.ImageView; cloudDistanceTexture.ImageView|] None renderArea DontCareAttachments true $ fun renderingInfo ->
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
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead cloudTexture context.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead cloudDistanceTexture context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline
            VulkanContext.advanceRenderCommandBuffer context

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")
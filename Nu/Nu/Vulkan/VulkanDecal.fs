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

/// A decal's uniform values, laid out as the surface decal shaders' SurfaceDecalStruct.
[<Struct; StructLayout (LayoutKind.Explicit, Size = 192)>]
type SurfaceDecalStruct =
    [<FieldOffset(0)>] val mutable model : Matrix4x4
    [<FieldOffset(64)>] val mutable modelInverse : Matrix4x4
    [<FieldOffset(128)>] val mutable texCoordsOffset : Vector4
    [<FieldOffset(144)>] val mutable albedo : Vector4
    [<FieldOffset(160)>] val mutable roughness : single
    [<FieldOffset(164)>] val mutable metallic : single
    [<FieldOffset(168)>] val mutable ambientOcclusion : single
    [<FieldOffset(172)>] val mutable albedoEnabled : int
    [<FieldOffset(176)>] val mutable materialEnabled : int
    [<FieldOffset(180)>] val mutable normalEnabled : int

/// The geometry buffers that decals are written to, read in place of the originals by the passes after.
type SurfaceDecalAttachments =
    { DecalAlbedoPlusTexture : Texture
      DecalMaterialTexture : Texture
      DecalNormalPlusTexture : Texture }

/// Describes the pipeline that projects decals onto static surfaces.
type SurfaceDecalPipeline =
    { Eye3dUniform : VulkanBuffer
      SurfaceDecalUniform : VulkanBuffer
      Pipeline : Pipeline }

/// A decal to draw: where its box is, the part of its images it shows, its material and properties, and which of the
/// surface's channels it changes.
type SurfaceDecal =
    { Model : Matrix4x4
      TexCoordsOffset : Box2
      Material : PhysicallyBasedMaterial
      MaterialProperties : PhysicallyBasedMaterialProperties
      AlbedoEnabled : bool
      MaterialEnabled : bool
      NormalEnabled : bool }

[<RequireQualifiedAccess>]
module Decal =

    /// Create the geometry buffers that decals are written to.
    let createSurfaceDecalAttachments resolutionX resolutionY context : SurfaceDecalAttachments =
        let usage = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferDst
        { DecalAlbedoPlusTexture = Attachment.createColorAttachment "Decal Albedo Plus" Texture2d usage Rgba8 Rgba resolutionX resolutionY context
          DecalMaterialTexture = Attachment.createColorAttachment "Decal Material" Texture2d usage Rgba8 Rgba resolutionX resolutionY context
          DecalNormalPlusTexture = Attachment.createColorAttachment "Decal Normal Plus" Texture2d usage Rgba16f Rgba resolutionX resolutionY context }

    /// Update the size of the geometry buffers that decals are written to.
    let updateSurfaceDecalAttachmentsSize resolutionX resolutionY (attachments : SurfaceDecalAttachments) context =
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.DecalAlbedoPlusTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.DecalMaterialTexture context
        Attachment.updateColorAttachmentSize resolutionX resolutionY attachments.DecalNormalPlusTexture context

    /// Destroy the geometry buffers that decals are written to.
    let destroySurfaceDecalAttachments (attachments : SurfaceDecalAttachments) context =
        Texture.destroy attachments.DecalAlbedoPlusTexture context
        Texture.destroy attachments.DecalMaterialTexture context
        Texture.destroy attachments.DecalNormalPlusTexture context

    /// Create the pipeline that projects decals onto static surfaces.
    let createSurfaceDecalPipeline (attachments : SurfaceDecalAttachments) context : SurfaceDecalPipeline =
        let eyeUniform = VulkanBuffer.create "Surface Decal Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let surfaceDecalUniform = VulkanBuffer.create "Surface Decal Uniform" Uniform sizeof<SurfaceDecalStruct> context
        let pipeline =
            Pipeline.create
                Constants.Paths.SurfaceDecalShaderFilePath
                [|VulkanOverlay|] [|CullNone|]
                [|Pipeline.vertex 0 CubeMap.VertexSize VkVertexInputRate.Vertex
                    [|Pipeline.attribute 0 Single3 0|]|]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1 // eye
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // albedoPlusTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1|] // normalPlusTexture
                  Pipeline.descriptorSet<PhysicallyBasedMaterial>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // albedoTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // roughnessTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // metallicTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // ambientOcclusionTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1|] // normalTexture
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1|] // surface decal
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // unfilteredSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // materialSampler
                [||]
                [|attachments.DecalAlbedoPlusTexture.ImageFormat
                  attachments.DecalMaterialTexture.ImageFormat
                  attachments.DecalNormalPlusTexture.ImageFormat|]
                None
                [|eyeUniform; surfaceDecalUniform|]
        { Eye3dUniform = eyeUniform
          SurfaceDecalUniform = surfaceDecalUniform
          Pipeline = pipeline }

    /// Destroy the pipeline that projects decals onto static surfaces.
    let destroySurfaceDecalPipeline (pipeline : SurfaceDecalPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the given decals, in order, onto the static surfaces of the geometry buffers, copying the buffers into the
    /// decal geometry buffers first so that each decal blends over the surface and any decals already drawn.
    let drawSurfaceDecals
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (decals : SurfaceDecal array)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (unfilteredSampler : Sampler)
        (materialSampler : Sampler)
        (attachments : SurfaceDecalAttachments)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : CubeMapGeometry)
        (pipeline : SurfaceDecalPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // copy the geometry buffers into the decal geometry buffers that the decals blend over
        let bounds = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
        let copies =
            [|(albedoPlusTexture, attachments.DecalAlbedoPlusTexture)
              (materialTexture, attachments.DecalMaterialTexture)
              (normalPlusTexture, attachments.DecalNormalPlusTexture)|]
        for (source, destination) in copies do
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc source context.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst destination context.RenderCommandBuffer
            DeviceApi.vkCmdBlitImage (context.RenderCommandBuffer, source.Image, TransferSrc.VkImageLayout, destination.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead source context.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentWrite destination context.RenderCommandBuffer

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanOverlay CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify eye and the original geometry buffers that decals read
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 normalPlusTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 3 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 materialSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            let decalImageViews =
                [|attachments.DecalAlbedoPlusTexture.ImageView
                  attachments.DecalMaterialTexture.ImageView
                  attachments.DecalNormalPlusTexture.ImageView|]
            Hl.withRenderingInfo decalImageViews None renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline and box geometry
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            let mutable vertexBuffer = geometry.VertexBuffer.VkBuffer
            let mutable vertexOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 1u, &&vertexBuffer, &&vertexOffset)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 3u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw each decal's box
            for decal in decals do

                // specify material
                let mutable materialDescriptorSet = Pipeline.specifyDescriptorSet 1 decal.Material pipeline.Pipeline $ fun vkSet ->
                    Pipeline.writeDescriptorSampledTexture 0 0 decal.Material.AlbedoTexture vkSet
                    Pipeline.writeDescriptorSampledTexture 1 0 decal.Material.RoughnessTexture vkSet
                    Pipeline.writeDescriptorSampledTexture 2 0 decal.Material.MetallicTexture vkSet
                    Pipeline.writeDescriptorSampledTexture 3 0 decal.Material.AmbientOcclusionTexture vkSet
                    Pipeline.writeDescriptorSampledTexture 4 0 decal.Material.NormalTexture vkSet

                // specify decal, varying by draw
                let mutable decalDescriptorSet = Pipeline.specifyDescriptorSet 2 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                    let properties = decal.MaterialProperties
                    let surfaceDecal =
                        SurfaceDecalStruct
                            (model = decal.Model,
                             modelInverse = decal.Model.Inverted,
                             texCoordsOffset = Vector4 (decal.TexCoordsOffset.Min, decal.TexCoordsOffset.Size.X, decal.TexCoordsOffset.Size.Y),
                             albedo = properties.Albedo.V4,
                             roughness = properties.Roughness,
                             metallic = properties.Metallic,
                             ambientOcclusion = properties.AmbientOcclusion,
                             albedoEnabled = (if decal.AlbedoEnabled then 1 else 0),
                             materialEnabled = (if decal.MaterialEnabled then 1 else 0),
                             normalEnabled = (if decal.NormalEnabled then 1 else 0))
                    VulkanBuffer.uploadValue surfaceDecal pipeline.SurfaceDecalUniform context
                    Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.SurfaceDecalUniform vkSet

                // draw
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&materialDescriptorSet, 0u, nullPtr)
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 2u, 1u, &&decalDescriptorSet, 0u, nullPtr)
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)
                Hl.reportDrawCall 1 true
                Pipeline.advance pipeline.Pipeline

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

        // return the decal geometry buffers to reading
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead attachments.DecalAlbedoPlusTexture context.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead attachments.DecalMaterialTexture context.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead attachments.DecalNormalPlusTexture context.RenderCommandBuffer
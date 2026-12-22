// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open Vortice.Vulkan
open Prime
open Nu

/// Attachment operations.
[<RequireQualifiedAccess>]
module Attachment =
    
    /// Create a color attachment.
    let createColorAttachment name textureType optionalUsageFlags internalFormat pixelFormat resolutionX resolutionY (context : VulkanContext) =
        let metadata = TextureMetadata.make resolutionX resolutionY
        let textureInternal =
            TextureInternal.create
                name MipmapNone (AttachmentColor true) textureType optionalUsageFlags
                (Hl.checkAttachmentFormat context.PhysicalDevice.VkPhysicalDevice internalFormat) pixelFormat metadata context
        EagerTexture textureInternal

    /// Update size of color attachment.
    let updateColorAttachmentSize resolutionX resolutionY color context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata color context

    /// Resize the final resolve image before frame recording, once its previous use is complete.
    let updateResolveAttachmentSize width height (color : Texture) (context : VulkanContext) =
        let metadata = color.TextureMetadata
        if width > 0 && height > 0 && (metadata.TextureWidth <> width || metadata.TextureHeight <> height) then
            // TextureInternal.updateSize waits for the render queue before destroying the old image.
            updateColorAttachmentSize width height color context

    /// Destroy color attachment.
    let destroyColorAttachment (color : Texture) context =
        Texture.destroy color context

    /// Create depth attachment.
    let createDepthAttachment name optionalUsages resolutionX resolutionY (context : VulkanContext) =
        let metadata = TextureMetadata.make resolutionX resolutionY
        let textureInternal =
            TextureInternal.create
                name MipmapNone (AttachmentDepth true) Texture2d optionalUsages
                (Hl.checkAttachmentFormat context.PhysicalDevice.VkPhysicalDevice D32f) Depth metadata context
        EagerTexture textureInternal

    /// Update size of depth attachment.
    let updateDepthAttachmentSize resolutionX resolutionY depth context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata depth context

    /// Destroy depth attachment.
    let destroyDepthAttachment (depth : Texture) context =
        Texture.destroy depth context

    /// Create bloom sample attachments.
    let createBloomSampleAttachments resolutionX resolutionY context =
        [|for i in 0 .. dec Constants.Render.BloomSampleLevels do
            let (resolutionX', resolutionY') = (resolutionX >>> i, resolutionY >>> i)
            if resolutionX' = 0 || resolutionY' = 0 then failwith ("Invalid resolution [" + string resolutionX' + " " + string resolutionY' + "] for bloom filter level.")
            createColorAttachment ("Bloom Sample " + string i) Texture2d VkImageUsageFlags.Sampled Rgba16f Rgb resolutionX' resolutionY' context|]

    /// Update size of bloom sample attachments.
    let updateBloomSampleAttachmentsSize resolutionX resolutionY (bloomSamples : Texture array) context =
        for i in 0 .. dec Constants.Render.BloomSampleLevels do
            let (resolutionX', resolutionY') = (resolutionX >>> i, resolutionY >>> i)
            let metadata = TextureMetadata.make resolutionX' resolutionY'
            Texture.updateSize metadata bloomSamples[i] context

    /// Destroy bloom sample attachments.
    let destroyBloomSampleAttachments (bloomSamples : Texture array) context =
        for i in 0 .. dec Constants.Render.BloomSampleLevels do
            Texture.destroy bloomSamples[i] context

    /// Create tone-mapping attachment.
    let createToneMappingAttachment resolutionX resolutionY context =
        createColorAttachment "Tone Mapping" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst) Rgba16f Rgb resolutionX resolutionY context

    /// Update size of tone-mapping attachment.
    let updateToneMappingAttachmentSize resolutionX resolutionY toneMapping context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata toneMapping context

    /// Destroy tone-mapping attachment.
    let destroyToneMappingAttachment (toneMapping : Texture) context =
        Texture.destroy toneMapping context

    /// Create gamma correction attachment.
    let createGammaCorrectionAttachment resolutionX resolutionY context =
        createColorAttachment "Gamma Correction" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rgba16f Rgba resolutionX resolutionY context

    /// Update size of gamma-correction attachments.
    let updateGammaCorrectionAttachmentSize resolutionX resolutionY gammaCorrection context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata gammaCorrection context

    /// Destroy gamma-correction attachments.
    let destroyGammaCorrectionAttachment (gammaCorrection : Texture) context =
        Texture.destroy gammaCorrection context

    /// Create shadow texture array attachments.
    let createShadowTextureArrayAttachments shadowResolutionX shadowResolutionY shadowResolutionZ context =
        let color = createColorAttachment "Shadow Texture Array Color" (Texture2dArray shadowResolutionZ) VkImageUsageFlags.Sampled Rg32f Rg shadowResolutionX shadowResolutionY context
        let z = createDepthAttachment "Shadow Texture Array Z" VkImageUsageFlags.None shadowResolutionX shadowResolutionY context
        (color, z)
    
    /// Update size of shadow texture array attachments.
    let updateShadowTextureArrayAttachmentsSize resolutionX resolutionY colorTexture zTexture context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata colorTexture context
        Texture.updateSize metadata zTexture context

    /// Destroy shadow texture array attachments.
    let destroyShadowTextureArrayAttachments colorTexture zTexture context =
        Texture.destroy colorTexture context
        Texture.destroy zTexture context
    
    /// Create shadow map array attachments.
    let createShadowMapArrayAttachments shadowResolutionX shadowResolutionY shadowMapCount context =
        let color = createColorAttachment "Shadow Map Array Color" (TextureCubeMapArray shadowMapCount) VkImageUsageFlags.Sampled R16f Red shadowResolutionX shadowResolutionY context
        let z = createDepthAttachment "Shadow Map Array Z" VkImageUsageFlags.None shadowResolutionX shadowResolutionY context
        (color, z)

    /// Update size of shadow map array attachments.
    let updateShadowMapArrayAttachmentsSize resolutionX resolutionY colorTexture zTexture context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata colorTexture context
        Texture.updateSize metadata zTexture context

    /// Destroy shadow map array attachments.
    let destroyShadowMapArrayAttachments colorTexture zTexture context =
        Texture.destroy colorTexture context
        Texture.destroy zTexture context

    /// Create shadow cascade array attachments.
    let createShadowCascadeArrayAttachments shadowCascadeResolutionX shadowCascadeResolutionY shadowCascadeLevels context =
        let color =
            createColorAttachment
                "Shadow Cascade Array Color" (Texture2dArray shadowCascadeLevels) VkImageUsageFlags.Sampled
                Rg32f Rg shadowCascadeResolutionX shadowCascadeResolutionY context
        let z = createDepthAttachment "Shadow Cascade Array Z" VkImageUsageFlags.None shadowCascadeResolutionX shadowCascadeResolutionY context
        (color, z)
    
    /// Update size of shadow cascade array attachments.
    let updateShadowCascadeArrayAttachmentsSize resolutionX resolutionY colorTexture zTexture context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata colorTexture context
        Texture.updateSize metadata zTexture context

    /// Destroy shadow cascade array attachments.
    let destroyShadowCascadeArrayAttachments colorTexture zTexture context =
        Texture.destroy colorTexture context
        Texture.destroy zTexture context
    
    /// Create geometry attachments.
    let createGeometryAttachments resolutionX resolutionY context =
        let depth = createColorAttachment "Geometry Depth" Texture2d VkImageUsageFlags.Sampled R32f Red resolutionX resolutionY context
        let albedoPlus = createColorAttachment "Geometry Albedo Plus" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rgba8 Rgba resolutionX resolutionY context
        let material = createColorAttachment "Geometry Material" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rgba8 Rgba resolutionX resolutionY context
        let normalPlus = createColorAttachment "Geometry Normal Plus" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rgba16f Rgba resolutionX resolutionY context
        let subdermalPlus = createColorAttachment "Geometry Subdermal Plus" Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba resolutionX resolutionY context
        let scatterPlus = createColorAttachment "Geometry Scatter Plus" Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba resolutionX resolutionY context
        let clearCoatPlus = createColorAttachment "Geometry Clear Coat Plus" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context
        let userDefinedBuffer = createColorAttachment "Geometry User Defined Buffer" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context
        let depthBuffer = createDepthAttachment "Geometry Depth Buffer" VkImageUsageFlags.None resolutionX resolutionY context
        (depth, albedoPlus, material, normalPlus, subdermalPlus, scatterPlus, clearCoatPlus, userDefinedBuffer, depthBuffer)

    /// Update size of geometry attachments.
    let updateGeometryAttachmentsSize resolutionX resolutionY (depth, albedoPlus, material, normalPlus, subdermalPlus, scatterPlus, clearCoatPlus, userDefinedBuffer, depthBuffer) context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata depth context
        Texture.updateSize metadata albedoPlus context
        Texture.updateSize metadata material context
        Texture.updateSize metadata normalPlus context
        Texture.updateSize metadata subdermalPlus context
        Texture.updateSize metadata scatterPlus context
        Texture.updateSize metadata clearCoatPlus context
        Texture.updateSize metadata userDefinedBuffer context
        Texture.updateSize metadata depthBuffer context

    /// Destroy geometry attachments.
    let destroyGeometryAttachments (depth : Texture, albedoPlus : Texture, material : Texture, normalPlus : Texture, subdermalPlus : Texture, scatterPlus : Texture, clearCoatPlus : Texture, userDefinedBuffer : Texture, depthBuffer : Texture) context =
        Texture.destroy depth context
        Texture.destroy albedoPlus context
        Texture.destroy material context
        Texture.destroy normalPlus context
        Texture.destroy subdermalPlus context
        Texture.destroy scatterPlus context
        Texture.destroy clearCoatPlus context
        Texture.destroy userDefinedBuffer context
        Texture.destroy depthBuffer context

    /// Create lighting attachment.
    let createLightingAttachment resolutionX resolutionY context =
        createColorAttachment "Lighting" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgb resolutionX resolutionY context

    /// Update size of lighting attachment.
    let updateLightingAttachmentSize resolutionX resolutionY lighting context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata lighting context

    /// Destroy lighting attachment.
    let destroyLightingAttachment (lighting : Texture) context =
        Texture.destroy lighting context

    /// Create light mapping attachment.
    let createLightMappingAttachment resolutionX resolutionY context =
        createColorAttachment "Light Mapping" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context

    /// Update size of light mapping attachment.
    let updateLightMappingAttachmentSize resolutionX resolutionY lightmapping context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata lightmapping context

    /// Destroy light mapping attachment.
    let destroyLightMappingAttachment (lightmapping : Texture) context =
        Texture.destroy lightmapping context

    /// Create ambient attachment.
    let createAmbientAttachment resolutionX resolutionY context =
        createColorAttachment "Ambient" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context

    /// Update size of ambient attachment.
    let updateAmbientAttachmentSize resolutionX resolutionY ambient context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata ambient context

    /// Destroy ambient attachment.
    let destroyAmbientAttachment (ambient : Texture) context =
        Texture.destroy ambient context

    /// Create irradiance attachment.
    let createIrradianceAttachment resolutionX resolutionY context =
        createColorAttachment "Irradiance" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context

    /// Update size of irradiance attachment.
    let updateIrradianceAttachmentSize resolutionX resolutionY irradiance context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata irradiance context

    /// Destroy irradiance attachment.
    let destroyIrradianceAttachment (irradiance : Texture) context =
        Texture.destroy irradiance context

    /// Create environment filter attachment.
    let createEnvironmentFilterAttachment resolutionX resolutionY context =
        createColorAttachment "Environment Filter" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context

    /// Update size of environment filter attachment.
    let updateEnvironmentFilterAttachmentSize resolutionX resolutionY environmentfilter context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata environmentfilter context

    /// Destroy environment filter attachment.
    let destroyEnvironmentFilterAttachment (environmentfilter : Texture) context =
        Texture.destroy environmentfilter context

    /// Create fogging attachment.
    let createFoggingAttachment resolutionX resolutionY context =
        createColorAttachment "Fogging" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferDst) Rgba16f Rgb resolutionX resolutionY context

    /// Update size of fogging attachment.
    let updateFoggingAttachmentSize resolutionX resolutionY fogging context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata fogging context

    /// Destroy fogging attachment.
    let destroyFoggingAttachment (fogging : Texture) context =
        Texture.destroy fogging context

    /// Create ssrl attachments.
    let createSsrlAttachments resolutionX resolutionY context =
        let color = createColorAttachment "Ssrl Color" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context
        let distance = createColorAttachment "Ssrl Distance" Texture2d VkImageUsageFlags.Sampled R16f Red resolutionX resolutionY context
        (color, distance)

    /// Update size of ssrl attachments.
    let updateSsrlAttachmentsSize resolutionX resolutionY (color, distance) context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata color context
        Texture.updateSize metadata distance context

    /// Destroy ssrl attachments.
    let destroySsrlAttachments (color : Texture, distance : Texture) context =
        Texture.destroy color context
        Texture.destroy distance context

    /// Create ssrl temporal attachments, a pair of histories that are alternately read from and written to.
    let createSsrlTemporalAttachments resolutionX resolutionY context =
        Array.init 2 $ fun i ->
            let color = createColorAttachment ("Ssrl Temporal Color " + string i) Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba resolutionX resolutionY context
            let distance = createColorAttachment ("Ssrl Temporal Distance " + string i) Texture2d VkImageUsageFlags.Sampled R32f Red resolutionX resolutionY context
            (color, distance)

    /// Update size of ssrl temporal attachments.
    let updateSsrlTemporalAttachmentsSize resolutionX resolutionY (attachments : (Texture * Texture) array) context =
        for attachment in attachments do
            updateSsrlAttachmentsSize resolutionX resolutionY attachment context

    /// Destroy ssrl temporal attachments.
    let destroySsrlTemporalAttachments (attachments : (Texture * Texture) array) context =
        for attachment in attachments do
            destroySsrlAttachments attachment context

    /// Create coloring attachments.
    let createColoringAttachments resolutionX resolutionY context =
        let color = createColorAttachment "Coloring Color" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgb resolutionX resolutionY context
        let depth = createColorAttachment "Coloring Depth" Texture2d VkImageUsageFlags.Sampled R32f Red resolutionX resolutionY context
        (color, depth)

    /// Update size of coloring attachments.
    let updateColoringAttachmentsSize resolutionX resolutionY (color, depth) context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata color context
        Texture.updateSize metadata depth context

    /// Destroy coloring attachments.
    let destroyColoringAttachments (color : Texture, depth : Texture) context =
        Texture.destroy color context
        Texture.destroy depth context

    /// Create composition attachments.
    let createCompositionAttachment resolutionX resolutionY context =
        createColorAttachment "Composition" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst) Rgba16f Rgba resolutionX resolutionY context

    /// Update size of composition attachments.
    let updateCompositionAttachmentSize resolutionX resolutionY color context =
        let metadata = TextureMetadata.make resolutionX resolutionY
        Texture.updateSize metadata color context

    /// Destroy composition attachments.
    let destroyCompositionAttachment (color : Texture) context =
        Texture.destroy color context
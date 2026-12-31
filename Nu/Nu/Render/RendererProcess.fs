// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Numerics
open System.Threading
open Microsoft.FSharp.NativeInterop
open SDL
open ImGuiNET
open Prime
open Vortice.Vulkan
open Nu.Vulkan

/// Represent the state of a window properties request.
type TryCreateVkSurfaceRequest =
    | TryCreateVkSurfaceRequestUninitiated
    | TryCreateVkSurfaceRequestInitiated of SDL_Window nativeptr * VkInstance
    | TryCreateVkSurfaceRequestSuccess of VkSurfaceKHR
    | TryCreateVkSurfaceRequestFailure

    /// Attempt to create a vulkan surface using the given SDL window and vulkan instance.
    /// TODO: move this somewhere more general?
    static member internal tryCreateVkSurface window instance =

        // check that window resource is available
        let windowResourceAvailable =
            if OperatingSystem.IsAndroid () then
                let windowProperties = Hl.WindowProperties.PropertiesHandle
                let windowPointer = SDL3.SDL_GetPointerProperty (windowProperties, SDL3.SDL_PROP_WINDOW_ANDROID_WINDOW_POINTER, 0n)
                windowPointer <> 0n
            else true // will presumably never be blocked on other platforms

        // ensure window resource is available for utilization
        if windowResourceAvailable then

            // inform the backgrounding callback that we begin the process of creating the surface and swapchain
            // that may need to be aborted/destroyed at any point before _or_ after completion due to a
            // backgrounding event, hence setup _initiated_
            Hl.setPresentationSetupInitiated ()

            // attempt to create vulkan surface
            Log.info "Creating vulkan surface..."
            let mutable surfacePtr = Unchecked.defaultof<VkSurfaceKHR_T nativeptr>
            let instance = NativePtr.ofNativeInt (VkInstance.op_Implicit instance)
            if SDL3.SDL_Vulkan_CreateSurface (window, instance, NativePtr.nullPtr, &&surfacePtr) |> SDLBool.op_Implicit then
                Log.info "Created vulkan surface."
                let surface = NativePtr.toNativeInt surfacePtr |> uint64 |> VkSurfaceKHR.op_Implicit
                Some surface
            else
                Log.error "Failed to create vulkan surface."
                Hl.setPresentationTeardownComplete () // inform callback to scrap setup attempt
                None

        // failure
        else None

/// A frame captured from the window's resolve image, as rows of pixels of its format from the top.
type FrameCapture =
    { Resolution : Vector2i
      Format : ImageFormat
      Pixels : byte array }

    /// Capture the resolve image, which must be in the color attachment write layout, waiting for the device to finish
    /// rendering what was recorded so far. This stalls the frame, so it's for occasional captures, not every frame.
    static member internal capture (resolveTexture : Texture) (context : VulkanContext) =
        let width = resolveTexture.TextureMetadata.TextureWidth
        let height = resolveTexture.TextureMetadata.TextureHeight
        let size = ImageFormat.getImageSize width height resolveTexture.ImageFormat
        let readbackBuffer = VulkanBuffer.create "Capture Readback Buffer" Readback size context
        let commandBuffer = context.RenderCommandBuffer
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentWrite TransferSrc resolveTexture.Image commandBuffer
        Hl.recordCopyImageToBuffer commandBuffer width height 0 0 resolveTexture.Image 0UL readbackBuffer.VkBuffer
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color TransferSrc ColorAttachmentWrite resolveTexture.Image commandBuffer
        VulkanContext.flushRenderCommandBuffer context
        let pixels = Array.zeroCreate<byte> size
        use pixelsPin = new ArrayPin<_> (pixels)
        VulkanBuffer.downloadData size pixelsPin.NativeInt readbackBuffer context
        VulkanBuffer.destroy readbackBuffer context
        { Resolution = v2i width height
          Format = resolveTexture.ImageFormat
          Pixels = pixels }

/// A renderer process that may or may not be threaded.
/// TODO: name all these abstract method parameters.
type RendererProcess =
    interface

        /// The current configuration of the 3d renderer.
        abstract Renderer3dConfig : Renderer3dConfig

        /// The adapted scene luminance that 3d auto-exposure last metered, before exposure, when it's adapting.
        abstract Luminance3dAdaptedOpt : single option

        /// The scene luminance that 3d auto-exposure last metered, before adapting to it and before exposure, when it's
        /// adapting.
        abstract Luminance3dOpt : single option

        /// Start the rendering process.
        abstract Start : ImFontAtlasPtr -> SDL_Window nativeptr option -> Viewport -> Viewport -> unit

        /// Attempt to get a texture id that can be used to visually represent the specified asset.
        abstract TryGetImGuiTextureId : AssetTag -> uint32 voption

        /// Enqueue a 3d rendering message.
        abstract EnqueueMessage3d : RenderMessage3d -> unit

        /// Potential fast-path for rendering billboards.
        abstract RenderBillboardFast : Matrix4x4 inref * bool * bool * Presence * Box2 voption * bool * bool * Material * MaterialProperties * single * RenderType * RenderPass -> unit

        /// Potential fast-path for rendering static models.
        abstract RenderStaticModelFast : Matrix4x4 inref * bool * bool * Presence * Box3 * Box2 voption * Material * MaterialProperties * StaticModel AssetTag * RenderType * RenderPass -> unit

        /// Potential fast-path for rendering static model surfaces.
        abstract RenderStaticModelSurfaceFast : Matrix4x4 inref * bool * bool * Presence * Box3 * Box2 voption * Material * MaterialProperties * StaticModel AssetTag * int * RenderType * RenderPass -> unit

        /// Potential fast-path for rendering animated models.
        abstract RenderAnimatedModelFast : Matrix4x4 inref * bool * bool * Presence * Box3 * Box2 voption * Material * MaterialProperties * single array * Matrix4x4 array * AnimatedModel AssetTag * Map<int, single> * Map<int, MaterialProperties option> * RenderType * RenderPass -> unit

        /// Potential fast-path for rendering animated model surfaces.
        abstract RenderAnimatedModelSurfaceFast : Matrix4x4 inref * bool * bool * Presence * Box3 * Box2 voption * Material * MaterialProperties * single array * Matrix4x4 array * AnimatedModel AssetTag * int * bool * RenderType * RenderPass -> unit

        /// Enqueue a 2d rendering message.
        abstract EnqueueMessage2d : RenderMessage2d -> unit

        /// Potential fast-path for rendering layered sprite.
        abstract RenderLayeredSpriteFast : single * single * AssetTag * Transform inref * Box2 ValueOption inref * Box2 ValueOption inref * Image AssetTag * UserDefinedImages inref * string * Color inref * Blend * Color inref * Flip * UserDefinedSettings inref -> unit

        /// Enqueue an ImGui rendering message.
        abstract EnqueueMessageImGui : RenderMessageImGui -> unit

        /// Submit enqueued render messages for processing.
        abstract SubmitMessages : DateTimeOffset -> Frustum -> Frustum -> Vector3 -> Quaternion -> single -> Vector2 -> Vector2 -> Viewport -> Viewport -> WindowProperties -> ImDrawDataPtr -> unit

        /// Request to swap the underlying render buffer.
        abstract RequestSwap : unit -> unit

        /// Request that the next submitted frame be captured, with imgui's rendering when imGui is true. A capture
        /// stalls its frame, so it's for occasional captures, not every frame.
        abstract RequestFrameCapture : imGui : bool -> unit

        /// Attempt to receive the last frame captured as requested, if it hasn't been received already.
        abstract TryReceiveFrameCapture : unit -> FrameCapture option

        /// Attempt to create a vulkan surface on the main thread for the renderer thread.
        abstract TryCreateVkSurface : SDL_Window nativeptr -> VkInstance -> VkSurfaceKHR option

        /// Terminate the rendering process, blocking until termination is complete.
        abstract Terminate : unit -> unit
        end

/// The stub implementation of RendererProcess, for running headless, as in tests. It renders nothing, discarding
/// whatever it's given.
type RendererStub () =

    interface RendererProcess with
        member rendererProcess.Renderer3dConfig = Renderer3dConfig.defaultConfig
        member rendererProcess.Luminance3dAdaptedOpt = None
        member rendererProcess.Luminance3dOpt = None
        member rendererProcess.Start _ _ _ _ = ()
        member rendererProcess.TryGetImGuiTextureId _ = ValueNone
        member rendererProcess.EnqueueMessage3d _ = ()
        member rendererProcess.RenderBillboardFast (_, _, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.RenderStaticModelFast (_, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.RenderStaticModelSurfaceFast (_, _, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.RenderAnimatedModelFast (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.RenderAnimatedModelSurfaceFast (_, _, _, _, _, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.EnqueueMessage2d _ = ()
        member rendererProcess.RenderLayeredSpriteFast (_, _, _, _, _, _, _, _, _, _, _, _, _, _) = ()
        member rendererProcess.EnqueueMessageImGui _ = ()
        member rendererProcess.SubmitMessages _ _ _ _ _ _ _ _ _ _ _ _ = ()
        member rendererProcess.RequestSwap () = ()
        member rendererProcess.RequestFrameCapture _ = ()
        member rendererProcess.TryReceiveFrameCapture () = None
        member rendererProcess.TryCreateVkSurface _ _ = None
        member rendererProcess.Terminate () = ()

/// A non-threaded render process.
type RendererInline (windowProperties) =

    let mutable started = false
    let mutable terminated = false
    let mutable windowOpt = Option<SDL_Window nativeptr>.None
    let mutable messages3d = List ()
    let mutable messages2d = List ()
    let mutable messagesImGui = List ()
    let mutable resolveTexture = Unchecked.defaultof<Texture>
    let mutable frameCaptureRequestOpt = Option<bool>.None
    let mutable frameCaptureOpt = Option<FrameCapture>.None
    let mutable dependenciesOpt = Option<Renderer3d * Renderer2d * RendererImGui * VulkanContext>.None
    let assetTextureRequests = ConcurrentDictionary<AssetTag, unit> HashIdentity.Structural
    let assetTextureOpts = ConcurrentDictionary<AssetTag, uint32 voption> HashIdentity.Structural

    do Hl.setWindowProperties windowProperties

    interface RendererProcess with

        member ri.Renderer3dConfig =
            match dependenciesOpt with
            | Some (renderer3d, _, _, _) -> renderer3d.RendererConfig
            | None -> Renderer3dConfig.defaultConfig

        member ri.Luminance3dAdaptedOpt =
            match dependenciesOpt with
            | Some (renderer3d, _, _, _) -> renderer3d.LuminanceAdaptedOpt
            | None -> None

        member ri.Luminance3dOpt =
            match dependenciesOpt with
            | Some (renderer3d, _, _, _) -> renderer3d.LuminanceOpt
            | None -> None

        member ri.Start fonts windowOpt_ geometryViewport windowViewport =

            // assign windowOpt
            windowOpt <- windowOpt_

            // ensure dependencies not already created
            match dependenciesOpt with
            | None ->

                // create dependencies
                match windowOpt with
                | Some window ->

                    // attempt to create VulkanContext, storing reference to it
                    let context =
                        match VulkanContext.tryCreate TryCreateVkSurfaceRequest.tryCreateVkSurface window with
                        | Some context -> context
                        | None -> Log.fail "Could not create Vulkan context."

                    // create and populate the empty texture
                    let emptyTexture =
                        let defaultImageTag = AssetTag.make Assets.Default.PackageName Assets.Default.ImageName
                        match Metadata.tryGetFilePath defaultImageTag with
                        | Some filePath ->
                            match TextureInternal.tryCreate true false Uncompressed filePath RenderThread context with
                            | Right textureInternal -> textureInternal
                            | Left _ -> TextureInternal.createEmpty context
                        | None -> TextureInternal.createEmpty context
                    Hl.initEmptyTexture emptyTexture

                    // create the resolve texture
                    let mutable width = Hl.WindowProperties.WidthPixels
                    let mutable height = Hl.WindowProperties.HeightPixels
                    if width <> 0 && height <> 0 then
                        let usageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
                        let surfaceExtent = VkExtent2D (width, height)
                        resolveTexture <- Attachment.createColorAttachment "Resolve" Texture2d usageFlags Rgba8 Rgba (int surfaceExtent.width) (int surfaceExtent.height) context
                    else Log.fail "Could not create resolve texture."

                    // create 3d renderer
                    let renderer3d =
                        if Constants.Render.StubRenderer3d
                        then StubRenderer3d.make () :> Renderer3d
                        else VulkanRenderer3d.make geometryViewport windowViewport context :> Renderer3d

                    // create 2d renderer
                    let renderer2d = VulkanRenderer2d.make windowViewport resolveTexture.ImageFormat context :> Renderer2d

                    // create imgui renderer
                    let rendererImGui = VulkanRendererImGui.make assetTextureRequests assetTextureOpts fonts windowViewport resolveTexture.ImageFormat context :> RendererImGui

                    // fin
                    dependenciesOpt <- Some (renderer3d, renderer2d, rendererImGui, context)

                // no dependencies
                | None -> dependenciesOpt <- None

                // fin
                started <- true

            // fail on already created
            | Some _ -> raise (InvalidOperationException "Redundant Start calls.")

        member ri.TryGetImGuiTextureId assetTag =
            assetTextureRequests[assetTag] <- ()
            match assetTextureOpts.TryGetValue assetTag with
            | (true, textureIdOpt) -> textureIdOpt
            | (false, _) -> ValueNone

        member ri.EnqueueMessage3d message =
            match dependenciesOpt with
            | Some _ -> messages3d.Add message 
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderBillboardFast (modelMatrix, castShadow, static_, presence, insetOpt, orientUp, planar, material, materialProperties, shadowOffset, renderType, renderPass) =
            match dependenciesOpt with
            | Some _ -> messages3d.Add (RenderBillboard { ModelMatrix = modelMatrix; CastShadow = castShadow; Static = static_; Presence = presence; InsetOpt = Option.ofValueOption insetOpt; OrientUp = orientUp; Planar = planar; Material = material; MaterialProperties = materialProperties; ShadowOffset = shadowOffset; RenderType = renderType; RenderPass = renderPass })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderStaticModelFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, staticModel, renderType, renderPass) =
            match dependenciesOpt with
            | Some _ -> messages3d.Add (RenderStaticModel { ModelMatrix = modelMatrix; CastShadow = castShadow; Static = static_; Presence = presence; Bounds = bounds; InsetOpt = Option.ofValueOption insetOpt; Material = material; MaterialProperties = materialProperties; StaticModel = staticModel; RenderType = renderType; RenderPass = renderPass })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderStaticModelSurfaceFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, staticModel, surfaceIndex, renderType, renderPass) =
            match dependenciesOpt with
            | Some _ -> messages3d.Add (RenderStaticModelSurface { ModelMatrix = modelMatrix; CastShadow = castShadow; Static = static_; Presence = presence; Bounds = bounds; InsetOpt = Option.ofValueOption insetOpt; Material = material; MaterialProperties = materialProperties; StaticModel = staticModel; SurfaceIndex = surfaceIndex; RenderType = renderType; RenderPass = renderPass })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderAnimatedModelFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, morphTargetWeights, boneTransforms, animatedModel, subsortOffsets, dualRenderedSurfaces, renderType, renderPass) =
            match dependenciesOpt with
            | Some _ -> messages3d.Add (RenderAnimatedModel { ModelMatrix = modelMatrix; CastShadow = castShadow; Static = static_; Presence = presence; Bounds = bounds; InsetOpt = Option.ofValueOption insetOpt; Material = material; MaterialProperties = materialProperties; MorphTargetWeights = morphTargetWeights; BoneTransforms = boneTransforms; AnimatedModel = animatedModel; SubsortOffsets = subsortOffsets; DualRenderedSurfaces = dualRenderedSurfaces; RenderType = renderType; RenderPass = renderPass })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderAnimatedModelSurfaceFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, morphTargetWeights, boneTransforms, animatedModel, surfaceIndex, dualRendering, renderType, renderPass) =
            match dependenciesOpt with
            | Some _ -> messages3d.Add (RenderAnimatedModelSurface { ModelMatrix = modelMatrix; CastShadow = castShadow; Static = static_; Presence = presence; Bounds = bounds; InsetOpt = Option.ofValueOption insetOpt; Material = material; MaterialProperties = materialProperties; MorphTargetWeights = morphTargetWeights; BoneTransforms = boneTransforms; AnimatedModel = animatedModel; SurfaceIndex = surfaceIndex; DualRendered = dualRendering; RenderType = renderType; RenderPass = renderPass })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.EnqueueMessage2d message =
            match dependenciesOpt with
            | Some _ -> messages2d.Add message 
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.RenderLayeredSpriteFast (elevation, horizon, assetTag, transform, insetOpt, clipOpt, image, userDefinedImages, pipelineName, color, blend, emission, flip, userDefinedSettings) =
            match dependenciesOpt with
            | Some _ ->
                let renderSprite =
                    { Transform = transform; InsetOpt = insetOpt; ClipOpt = clipOpt;
                      Image = image; UserDefinedImages = userDefinedImages; PipelineName = pipelineName;
                      Color = color; Blend = blend; Emission = emission; Flip = flip; UserDefinedSettings = userDefinedSettings }
                messages2d.Add (LayeredOperation2d { Elevation = elevation; Horizon = horizon; AssetTag = assetTag; RenderOperation2d = RenderSprite renderSprite })
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.EnqueueMessageImGui message =
            match dependenciesOpt with
            | Some _ -> messagesImGui.Add message 
            | None -> raise (InvalidOperationException "Renderers are not yet or are no longer valid.")

        member ri.SubmitMessages dateTime frustumInterior frustumExterior eye3dCenter eye3dRotation eye3dFieldOfView eye2dCenter eye2dSize geometryViewport windowViewport windowProperties drawData =

            // update cached window properties
            Hl.setWindowProperties windowProperties

            // attempt to render with dependencies
            match dependenciesOpt with
            | Some (renderer3d, renderer2d, rendererImGui, context) ->

                // take any frame capture request, leaving it for a frame that renders otherwise
                let frameCaptureRequestOpt' = frameCaptureRequestOpt
                frameCaptureRequestOpt <- None

                // await the frame in flight that last used this one's resources
                VulkanContext.awaitFrame context

                // attempt to size resolve texture
                let mutable width = Hl.WindowProperties.WidthPixels
                let mutable height = Hl.WindowProperties.HeightPixels
                if width <> 0 && height <> 0 then
                    let surfaceExtent = VkExtent2D (width, height)
                    Attachment.updateColorAttachmentSize (int surfaceExtent.width) (int surfaceExtent.height) resolveTexture context

                // pre-render 3d. OPTIMIZATION: don't render geometry when no 3D messages are encountered.
                let renderGeometry = messages3d.Count > 0
                renderer3d.PreRender frustumInterior frustumExterior eye3dCenter eye3dRotation messages3d
                messages3d.Clear ()

                // pre-render 2d
                renderer2d.PreRender eye2dCenter eye2dSize windowViewport messages2d resolveTexture.ImageFormat
                messages2d.Clear ()

                // pre-render imgui
                rendererImGui.PreRender messagesImGui
                messagesImGui.Clear ()

                // begin frame
                VulkanContext.beginFrame resolveTexture.Image context

                // render 3d
                VulkanContext.beginTiming "Renderer 3d" context
                renderer3d.Render dateTime frustumInterior frustumExterior eye3dCenter eye3dRotation eye3dFieldOfView geometryViewport windowViewport resolveTexture renderGeometry
                VulkanContext.endTiming context

                // render 2d
                VulkanContext.beginTiming "Renderer 2d" context
                renderer2d.Render eye2dCenter eye2dSize windowViewport resolveTexture
                VulkanContext.endTiming context

                // capture frame without imgui when requested
                if frameCaptureRequestOpt' = Some false then frameCaptureOpt <- Some (FrameCapture.capture resolveTexture context)

                // render imgui
                VulkanContext.beginTiming "Renderer ImGui" context
                rendererImGui.Render windowViewport drawData resolveTexture
                VulkanContext.endTiming context

                // capture frame with imgui when requested
                if frameCaptureRequestOpt' = Some true then frameCaptureOpt <- Some (FrameCapture.capture resolveTexture context)

                // end frame
                VulkanContext.endFrame windowViewport resolveTexture.Image context

            | None -> ()

        member ri.RequestSwap () =
            match dependenciesOpt with
            | Some (_, _, _, context) -> VulkanContext.present context
            | None -> ()

        member ri.RequestFrameCapture imGui =
            frameCaptureRequestOpt <- Some imGui

        member ri.TryReceiveFrameCapture () =
            let frameCaptureOpt' = frameCaptureOpt
            frameCaptureOpt <- None
            frameCaptureOpt'

        member ri.TryCreateVkSurface window instance =
            TryCreateVkSurfaceRequest.tryCreateVkSurface window instance

        member ri.Terminate () =

            // shut down only initialized dependencies
            match dependenciesOpt with
            | Some (renderer3d, renderer2d, rendererImGui, context) ->

                // drain texture uploads before waiting for device idle
                VulkanRenderer3d.stopTextureServer renderer3d
                DeviceApi.vkDeviceWaitIdle () |> Hl.check

                // clean up renderers and shared resources
                renderer3d.CleanUp ()
                renderer2d.CleanUp ()
                rendererImGui.CleanUp ()
                TextureInternal.destroy TextureInternal.empty context
                Hl.cleanUpEmptyTexture ()
                Texture.destroy resolveTexture context
                VulkanContext.cleanUp context
                dependenciesOpt <- None
                terminated <- true
            | None -> ()

/// A threaded render process.
type RendererThread (windowProperties) =

    let [<VolatileField>] mutable threadOpt = None
    let [<VolatileField>] mutable started = false
    let [<VolatileField>] mutable terminated = false
    let [<VolatileField>] mutable submissionOpt = Option<DateTimeOffset * Frustum * Frustum * RenderMessage3d List * RenderMessage2d List * RenderMessageImGui List * Vector3 * Quaternion * single * Vector2 * Vector2 * Viewport * Viewport * WindowProperties * ImDrawDataPtr>.None
    let [<VolatileField>] mutable swapRequested = false
    let [<VolatileField>] mutable swapRequestAcknowledged = false
    let [<VolatileField>] mutable frameCaptureRequestOpt = Option<bool>.None // as requested since the last submission
    let [<VolatileField>] mutable frameCaptureSubmittedOpt = Option<bool>.None // as requested with the last submission
    let [<VolatileField>] mutable frameCaptureOpt = Option<FrameCapture>.None
    let [<VolatileField>] mutable tryCreateVkSurfaceRequest = TryCreateVkSurfaceRequestUninitiated
    let [<VolatileField>] mutable renderer3dConfig = Renderer3dConfig.defaultConfig
    let [<VolatileField>] mutable luminance3dAdaptedOpt = Option<single>.None
    let [<VolatileField>] mutable luminance3dOpt = Option<single>.None
    let [<VolatileField>] mutable messageBufferIndex = 0
    let messageBuffers3d = [|List (); List ()|]
    let messageBuffers2d = [|List (); List ()|]
    let messageBuffersImGui = [|List (); List ()|]
    let assetTextureRequests = ConcurrentDictionary<AssetTag, unit> HashIdentity.Structural
    let assetTextureOpts = ConcurrentDictionary<AssetTag, uint32 voption> HashIdentity.Structural
    let cachedBillboardMessagesLock = obj ()
    let cachedBillboardMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedBillboardMessagesCapacity = Constants.Render.BillboardMessagesPrealloc
    let cachedStaticModelMessagesLock = obj ()
    let cachedStaticModelMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedStaticModelMessagesCapacity = Constants.Render.StaticModelMessagesPrealloc
    let cachedStaticModelSurfaceMessagesLock = obj ()
    let cachedStaticModelSurfaceMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedStaticModelSurfaceMessagesCapacity = Constants.Render.StaticModelSurfaceMessagesPrealloc
    let cachedAnimatedModelMessagesLock = obj ()
    let cachedAnimatedModelMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedAnimatedModelMessagesCapacity = Constants.Render.AnimatedModelMessagesPrealloc
    let cachedAnimatedModelSurfaceMessagesLock = obj ()
    let cachedAnimatedModelSurfaceMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedAnimatedModelSurfaceMessagesCapacity = Constants.Render.AnimatedModelSurfaceMessagesPrealloc
    let cachedSpriteMessagesLock = obj ()
    let cachedSpriteMessages = System.Collections.Generic.Queue ()
    let [<VolatileField>] mutable cachedSpriteMessagesCapacity = Constants.Render.SpriteMessagesPrealloc
    let mutable contextOpt = None
    let mutable resolveTexture = Unchecked.defaultof<Texture>
    
    do Hl.setWindowProperties windowProperties

    let allocBillboardMessage () =
        lock cachedBillboardMessagesLock (fun () ->
            if cachedBillboardMessages.Count = 0 then
                for _ in 0 .. dec cachedBillboardMessagesCapacity do
                    let billboardDescriptor =
                        { CachedBillboardMatrix = Unchecked.defaultof<_>
                          CachedBillboardCastShadow = Unchecked.defaultof<_>
                          CachedBillboardStatic = Unchecked.defaultof<_>
                          CachedBillboardPresence = Unchecked.defaultof<_>
                          CachedBillboardInsetOpt = Unchecked.defaultof<_>
                          CachedBillboardOrientUp = Unchecked.defaultof<_>
                          CachedBillboardPlanar = Unchecked.defaultof<_>
                          CachedBillboardMaterial = Unchecked.defaultof<_>
                          CachedBillboardMaterialProperties = Unchecked.defaultof<_>
                          CachedBillboardShadowOffset = Unchecked.defaultof<_>
                          CachedBillboardRenderType = Unchecked.defaultof<_>
                          CachedBillboardRenderPass = Unchecked.defaultof<_> }
                    let cachedBillboardMessage = RenderCachedBillboard billboardDescriptor
                    cachedBillboardMessages.Enqueue cachedBillboardMessage
                cachedBillboardMessagesCapacity <- cachedBillboardMessagesCapacity * 2
                cachedBillboardMessages.Dequeue ()
            else cachedBillboardMessages.Dequeue ())

    let freeBillboardMessages messages =
        lock cachedBillboardMessagesLock (fun () ->
            for message in messages do
                match message with
                | RenderCachedBillboard _ -> cachedBillboardMessages.Enqueue message
                | _ -> ())

    let allocStaticModelMessage () =
        lock cachedStaticModelMessagesLock (fun () ->
            if cachedStaticModelMessages.Count = 0 then
                for _ in 0 .. dec cachedStaticModelMessagesCapacity do
                    let staticModelDescriptor =
                        { CachedStaticModelMatrix = Unchecked.defaultof<_>
                          CachedStaticModelCastShadow = Unchecked.defaultof<_>
                          CachedStaticModelStatic = Unchecked.defaultof<_>
                          CachedStaticModelPresence = Unchecked.defaultof<_>
                          CachedStaticModelBounds = Unchecked.defaultof<_>
                          CachedStaticModelInsetOpt = Unchecked.defaultof<_>
                          CachedStaticModelMaterial = Unchecked.defaultof<_>
                          CachedStaticModelMaterialProperties = Unchecked.defaultof<_>
                          CachedStaticModel = Unchecked.defaultof<_>
                          CachedStaticModelRenderType = Unchecked.defaultof<_>
                          CachedStaticModelRenderPass = Unchecked.defaultof<_> }
                    let cachedStaticModelMessage = RenderCachedStaticModel staticModelDescriptor
                    cachedStaticModelMessages.Enqueue cachedStaticModelMessage
                cachedStaticModelMessagesCapacity <- cachedStaticModelMessagesCapacity * 2
                cachedStaticModelMessages.Dequeue ()
            else cachedStaticModelMessages.Dequeue ())

    let allocStaticModelSurfaceMessage () =
        lock cachedStaticModelSurfaceMessagesLock (fun () ->
            if cachedStaticModelSurfaceMessages.Count = 0 then
                for _ in 0 .. dec cachedStaticModelSurfaceMessagesCapacity do
                    let staticModelSurfaceDescriptor =
                        { CachedStaticModelSurfaceMatrix = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceCastShadow = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceStatic = Unchecked.defaultof<_>
                          CachedStaticModelSurfacePresence = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceBounds = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceInsetOpt = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceMaterial = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceMaterialProperties = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceModel = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceIndex = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceRenderType = Unchecked.defaultof<_>
                          CachedStaticModelSurfaceRenderPass = Unchecked.defaultof<_> }
                    let cachedStaticModelSurfaceMessage = RenderCachedStaticModelSurface staticModelSurfaceDescriptor
                    cachedStaticModelSurfaceMessages.Enqueue cachedStaticModelSurfaceMessage
                cachedStaticModelSurfaceMessagesCapacity <- cachedStaticModelSurfaceMessagesCapacity * 2
                cachedStaticModelSurfaceMessages.Dequeue ()
            else cachedStaticModelSurfaceMessages.Dequeue ())

    let freeStaticModelMessages messages =
        lock cachedStaticModelMessagesLock (fun () ->
            for message in messages do
                match message with
                | RenderCachedStaticModel _ -> cachedStaticModelMessages.Enqueue message
                | _ -> ())

    let freeStaticModelSurfaceMessages messages =
        lock cachedStaticModelSurfaceMessagesLock (fun () ->
            for message in messages do
                match message with
                | RenderCachedStaticModelSurface _ -> cachedStaticModelSurfaceMessages.Enqueue message
                | _ -> ())

    let allocAnimatedModelMessage () =
        lock cachedAnimatedModelMessagesLock (fun () ->
            if cachedAnimatedModelMessages.Count = 0 then
                for _ in 0 .. dec cachedAnimatedModelMessagesCapacity do
                    let animatedModelDescriptor =
                        { CachedAnimatedModelMatrix = Unchecked.defaultof<_>
                          CachedAnimatedModelCastShadow = Unchecked.defaultof<_>
                          CachedAnimatedModelStatic = Unchecked.defaultof<_>
                          CachedAnimatedModelPresence = Unchecked.defaultof<_>
                          CachedAnimatedModelBounds = Unchecked.defaultof<_>
                          CachedAnimatedModelInsetOpt = Unchecked.defaultof<_>
                          CachedAnimatedModelMaterial = Unchecked.defaultof<_>
                          CachedAnimatedModelMaterialProperties = Unchecked.defaultof<_>
                          CachedAnimatedModelMorphTargetWeights = Unchecked.defaultof<_>
                          CachedAnimatedModelBoneTransforms = Unchecked.defaultof<_>
                          CachedAnimatedModel = Unchecked.defaultof<_>
                          CachedAnimatedModelSubsortOffsets = Unchecked.defaultof<_>
                          CachedAnimatedModelDualRenderedSurfaces = Unchecked.defaultof<_>
                          CachedAnimatedModelRenderType = Unchecked.defaultof<_>
                          CachedAnimatedModelRenderPass = Unchecked.defaultof<_> }
                    let cachedAnimatedModelMessage = RenderCachedAnimatedModel animatedModelDescriptor
                    cachedAnimatedModelMessages.Enqueue cachedAnimatedModelMessage
                cachedAnimatedModelMessagesCapacity <- cachedAnimatedModelMessagesCapacity * 2
                cachedAnimatedModelMessages.Dequeue ()
            else cachedAnimatedModelMessages.Dequeue ())

    let allocAnimatedModelSurfaceMessage () =
        lock cachedAnimatedModelSurfaceMessagesLock (fun () ->
            if cachedAnimatedModelSurfaceMessages.Count = 0 then
                for _ in 0 .. dec cachedAnimatedModelSurfaceMessagesCapacity do
                    let animatedModelSurfaceDescriptor =
                        { CachedAnimatedModelSurfaceMatrix = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceCastShadow = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceStatic = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfacePresence = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceBounds = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceInsetOpt = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceMaterial = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceMaterialProperties = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceMorphTargetWeights = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceBoneTransforms = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceModel = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceIndex = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceDualRendering = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceRenderType = Unchecked.defaultof<_>
                          CachedAnimatedModelSurfaceRenderPass = Unchecked.defaultof<_> }
                    let cachedAnimatedModelSurfaceMessage = RenderCachedAnimatedModelSurface animatedModelSurfaceDescriptor
                    cachedAnimatedModelSurfaceMessages.Enqueue cachedAnimatedModelSurfaceMessage
                cachedAnimatedModelSurfaceMessagesCapacity <- cachedAnimatedModelSurfaceMessagesCapacity * 2
                cachedAnimatedModelSurfaceMessages.Dequeue ()
            else cachedAnimatedModelSurfaceMessages.Dequeue ())

    let freeAnimatedModelMessages messages =
        lock cachedAnimatedModelMessagesLock (fun () ->
            for message in messages do
                match message with
                | RenderCachedAnimatedModel _ -> cachedAnimatedModelMessages.Enqueue message
                | _ -> ())

    let freeAnimatedModelSurfaceMessages messages =
        lock cachedAnimatedModelSurfaceMessagesLock (fun () ->
            for message in messages do
                match message with
                | RenderCachedAnimatedModelSurface _ -> cachedAnimatedModelSurfaceMessages.Enqueue message
                | _ -> ())

    let allocSpriteMessage () =
        lock cachedSpriteMessagesLock (fun () ->
            if cachedSpriteMessages.Count = 0 then
                for _ in 0 .. dec cachedSpriteMessagesCapacity do
                    let spriteDescriptor = RenderCachedSprite { CachedSprite = SpriteValue.defaultValue }
                    let cachedSpriteMessage = LayeredOperation2d { Elevation = 0.0f; Horizon = 0.0f; AssetTag = Unchecked.defaultof<_>; RenderOperation2d = spriteDescriptor }
                    cachedSpriteMessages.Enqueue cachedSpriteMessage
                cachedSpriteMessagesCapacity <- cachedSpriteMessagesCapacity * 2
                cachedSpriteMessages.Dequeue ()
            else cachedSpriteMessages.Dequeue ())

    let freeSpriteMessages messages =
        lock cachedSpriteMessagesLock (fun () ->
            for message in messages do
                match message with
                | LayeredOperation2d opertion ->
                    match opertion.RenderOperation2d with
                    | RenderCachedSprite _ -> cachedSpriteMessages.Enqueue message
                    | _ -> ()
                | _ -> ())

    member private rt.Run fonts geometryViewport windowViewport context =

        // create and populate the empty texture
        let emptyTexture =
            let defaultImageTag = AssetTag.make Assets.Default.PackageName Assets.Default.ImageName
            match Metadata.tryGetFilePath defaultImageTag with
            | Some filePath ->
                match TextureInternal.tryCreate true false Uncompressed filePath RenderThread context with
                | Right textureInternal -> textureInternal
                | Left _ -> TextureInternal.createEmpty context
            | None -> TextureInternal.createEmpty context
        Hl.initEmptyTexture emptyTexture

        // create the resolve texture
        let mutable width = Hl.WindowProperties.WidthPixels
        let mutable height = Hl.WindowProperties.HeightPixels
        if width <> 0 && height <> 0 then
            let usageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
            let surfaceExtent = VkExtent2D (width, height)
            resolveTexture <- Attachment.createColorAttachment "Resolve" Texture2d usageFlags Rgba8 Rgba (int surfaceExtent.width) (int surfaceExtent.height) context
        else Log.fail "Could not create resolve texture."

        // create 3d renderer
        let renderer3d =
            if Constants.Render.StubRenderer3d
            then StubRenderer3d.make () :> Renderer3d
            else VulkanRenderer3d.make geometryViewport windowViewport context :> Renderer3d

        // create 2d renderer
        let renderer2d = VulkanRenderer2d.make windowViewport resolveTexture.ImageFormat context :> Renderer2d

        // create imgui renderer
        let rendererImGui = VulkanRendererImGui.make assetTextureRequests assetTextureOpts fonts windowViewport resolveTexture.ImageFormat context :> RendererImGui

        // mark as started
        started <- true

        // loop until terminated
        while not terminated do

            // wait for submission or termination
            while Option.isNone submissionOpt && not terminated do Thread.Yield () |> ignore<bool>

            // guard against early termination
            if not terminated then

                // take the submission
                let (dateTime, frustumInterior, frustumExterior, messages3d, messages2d, messagesImGui, eye3dCenter, eye3dRotation, eye3dFieldOfView, eye2dCenter, eye2dSize, geometryViewport, windowViewport, windowProperties, drawData) = Option.get submissionOpt
                let frameCaptureRequestOpt' = frameCaptureSubmittedOpt
                submissionOpt <- None

                // update cached window properties
                Hl.setWindowProperties windowProperties

                // await the frame in flight that last used this one's resources
                VulkanContext.awaitFrame context

                // attempt to size resolve texture
                let mutable width = Hl.WindowProperties.WidthPixels
                let mutable height = Hl.WindowProperties.HeightPixels
                if width <> 0 && height <> 0 then
                    let surfaceExtent = VkExtent2D (width, height)
                    Attachment.updateColorAttachmentSize (int surfaceExtent.width) (int surfaceExtent.height) resolveTexture context

                // pre-render 3d. OPTIMIZATION: don't render geometry when no 3D messages are encountered.
                let renderGeometry = messages3d.Count > 0
                renderer3d.PreRender frustumInterior frustumExterior eye3dCenter eye3dRotation messages3d
                renderer3dConfig <- renderer3d.RendererConfig

                // pre-render 2d
                renderer2d.PreRender eye2dCenter eye2dSize windowViewport messages2d resolveTexture.ImageFormat

                // pre-render imgui
                rendererImGui.PreRender messagesImGui

                // begin frame
                VulkanContext.beginFrame resolveTexture.Image context

                // render 3d, freeing allocated messaages after use
                VulkanContext.beginTiming "Renderer 3d" context
                renderer3d.Render dateTime frustumInterior frustumExterior eye3dCenter eye3dRotation eye3dFieldOfView geometryViewport windowViewport resolveTexture renderGeometry
                luminance3dAdaptedOpt <- renderer3d.LuminanceAdaptedOpt
                luminance3dOpt <- renderer3d.LuminanceOpt
                freeBillboardMessages messages3d
                freeStaticModelMessages messages3d
                freeStaticModelSurfaceMessages messages3d
                freeAnimatedModelMessages messages3d
                freeAnimatedModelSurfaceMessages messages3d
                VulkanContext.endTiming context

                // render 2d, freeing allocated messaages after use
                VulkanContext.beginTiming "Renderer 2d" context
                renderer2d.Render eye2dCenter eye2dSize windowViewport resolveTexture
                freeSpriteMessages messages2d
                VulkanContext.endTiming context

                // capture frame without imgui when requested
                if frameCaptureRequestOpt' = Some false then frameCaptureOpt <- Some (FrameCapture.capture resolveTexture context)

                // render imgui, freeing allocated messaages after use
                VulkanContext.beginTiming "Renderer ImGui" context
                rendererImGui.Render windowViewport drawData resolveTexture
                messagesImGui.Clear ()
                VulkanContext.endTiming context

                // capture frame with imgui when requested
                if frameCaptureRequestOpt' = Some true then frameCaptureOpt <- Some (FrameCapture.capture resolveTexture context)

                // end frame
                VulkanContext.endFrame windowViewport resolveTexture.Image context

                // guard against early termination
                if not terminated then

                    // wait until swap is requested
                    while not swapRequested && not terminated do Thread.Yield () |> ignore<bool>
                    swapRequested <- false

                    // guard against early termination
                    if not terminated then

                        // acknowledge swap request
                        swapRequestAcknowledged <- true

                        // present
                        VulkanContext.present context

        // drain texture uploads before waiting for device idle
        VulkanRenderer3d.stopTextureServer renderer3d
        DeviceApi.vkDeviceWaitIdle () |> Hl.check

        // clean up renderers and shared resources
        renderer3d.CleanUp ()
        renderer2d.CleanUp ()
        rendererImGui.CleanUp ()
        TextureInternal.destroy TextureInternal.empty context
        Hl.cleanUpEmptyTexture ()
        Texture.destroy resolveTexture context

    interface RendererProcess with

        member rt.Renderer3dConfig =
            renderer3dConfig

        member rt.Luminance3dAdaptedOpt =
            luminance3dAdaptedOpt

        member rt.Luminance3dOpt =
            luminance3dOpt

        member rt.Start fonts windowOpt geometryViewport windowViewport =

            // validate state
            if Option.isSome threadOpt then raise (InvalidOperationException "Renderer process already started.")

            // attempt to start thread
            match windowOpt with
            | Some window ->

                // attempt to create VulkanContext on main thread, storing a reference for clean-up.
                let context =
                    match VulkanContext.tryCreate TryCreateVkSurfaceRequest.tryCreateVkSurface window with
                    | Some context -> context
                    | None -> Log.fail "Could not create Vulkan context."
                contextOpt <- Some context

                // start real thread
                let thread = Thread (ThreadStart (fun () -> rt.Run fonts geometryViewport windowViewport context))
                threadOpt <- Some thread
                thread.Name <- nameof RendererThread
                thread.IsBackground <- true
                thread.Start ()

            | None ->

                // start empty thread
                let thread = Thread (ThreadStart (fun () ->
                    started <- true
                    while not terminated do
                        while Option.isNone submissionOpt && not terminated do Thread.Yield () |> ignore<bool>
                        submissionOpt <- None
                        if not terminated then
                            while not swapRequested && not terminated do ()
                            swapRequested <- false
                            if not terminated then
                                swapRequestAcknowledged <- true))
                threadOpt <- Some thread
                thread.Name <- nameof RendererThread
                thread.IsBackground <- true
                thread.Start ()

            // wait for thread to finish starting
            while not started do Thread.Yield () |> ignore<bool>

        member rt.TryGetImGuiTextureId assetTag =
            assetTextureRequests[assetTag] <- ()
            match assetTextureOpts.TryGetValue assetTag with
            | (true, textureIdOpt) -> textureIdOpt
            | (false, _) -> ValueNone

        member rt.EnqueueMessage3d message =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            match message with
            | RenderBillboard rb ->
                let cachedBillboardMessage = allocBillboardMessage ()
                match cachedBillboardMessage with
                | RenderCachedBillboard cachedMessage ->
                    cachedMessage.CachedBillboardMatrix <- rb.ModelMatrix
                    cachedMessage.CachedBillboardCastShadow <- rb.CastShadow
                    cachedMessage.CachedBillboardStatic <- rb.Static
                    cachedMessage.CachedBillboardPresence <- rb.Presence
                    cachedMessage.CachedBillboardInsetOpt <- ValueOption.ofOption rb.InsetOpt
                    cachedMessage.CachedBillboardOrientUp <- rb.OrientUp
                    cachedMessage.CachedBillboardPlanar <- rb.Planar
                    cachedMessage.CachedBillboardMaterial <- rb.Material
                    cachedMessage.CachedBillboardMaterialProperties <- rb.MaterialProperties
                    cachedMessage.CachedBillboardShadowOffset <- rb.ShadowOffset
                    cachedMessage.CachedBillboardRenderType <- rb.RenderType
                    cachedMessage.CachedBillboardRenderPass <- rb.RenderPass
                    messageBuffers3d[messageBufferIndex].Add cachedBillboardMessage
                | _ -> failwithumf ()
            | RenderStaticModel rsm ->
                let cachedStaticModelMessage = allocStaticModelMessage ()
                match cachedStaticModelMessage with
                | RenderCachedStaticModel cachedMessage ->
                    cachedMessage.CachedStaticModelMatrix <- rsm.ModelMatrix
                    cachedMessage.CachedStaticModelCastShadow <- rsm.CastShadow
                    cachedMessage.CachedStaticModelStatic <- rsm.Static
                    cachedMessage.CachedStaticModelPresence <- rsm.Presence
                    cachedMessage.CachedStaticModelBounds <- rsm.Bounds
                    cachedMessage.CachedStaticModelInsetOpt <- ValueOption.ofOption rsm.InsetOpt
                    cachedMessage.CachedStaticModelMaterial <- rsm.Material
                    cachedMessage.CachedStaticModelMaterialProperties <- rsm.MaterialProperties
                    cachedMessage.CachedStaticModel <- rsm.StaticModel
                    cachedMessage.CachedStaticModelRenderType <- rsm.RenderType
                    cachedMessage.CachedStaticModelRenderPass <- rsm.RenderPass
                    messageBuffers3d[messageBufferIndex].Add cachedStaticModelMessage
                | _ -> failwithumf ()
            | RenderStaticModelSurface rsms ->
                let cachedStaticModelSurfaceMessage = allocStaticModelSurfaceMessage ()
                match cachedStaticModelSurfaceMessage with
                | RenderCachedStaticModelSurface cachedMessage ->
                    cachedMessage.CachedStaticModelSurfaceMatrix <- rsms.ModelMatrix
                    cachedMessage.CachedStaticModelSurfaceCastShadow <- rsms.CastShadow
                    cachedMessage.CachedStaticModelSurfaceStatic <- rsms.Static
                    cachedMessage.CachedStaticModelSurfacePresence <- rsms.Presence
                    cachedMessage.CachedStaticModelSurfaceBounds <- rsms.Bounds
                    cachedMessage.CachedStaticModelSurfaceInsetOpt <- ValueOption.ofOption rsms.InsetOpt
                    cachedMessage.CachedStaticModelSurfaceMaterial <- rsms.Material
                    cachedMessage.CachedStaticModelSurfaceMaterialProperties <- rsms.MaterialProperties
                    cachedMessage.CachedStaticModelSurfaceModel <- rsms.StaticModel
                    cachedMessage.CachedStaticModelSurfaceIndex <- rsms.SurfaceIndex
                    cachedMessage.CachedStaticModelSurfaceRenderType <- rsms.RenderType
                    cachedMessage.CachedStaticModelSurfaceRenderPass <- rsms.RenderPass
                    messageBuffers3d[messageBufferIndex].Add cachedStaticModelSurfaceMessage
                | _ -> failwithumf ()
            | RenderAnimatedModel ram ->
                let cachedAnimatedModelMessage = allocAnimatedModelMessage ()
                match cachedAnimatedModelMessage with
                | RenderCachedAnimatedModel cachedMessage ->
                    cachedMessage.CachedAnimatedModelMatrix <- ram.ModelMatrix
                    cachedMessage.CachedAnimatedModelCastShadow <- ram.CastShadow
                    cachedMessage.CachedAnimatedModelStatic <- ram.Static
                    cachedMessage.CachedAnimatedModelPresence <- ram.Presence
                    cachedMessage.CachedAnimatedModelBounds <- ram.Bounds
                    cachedMessage.CachedAnimatedModelInsetOpt <- ValueOption.ofOption ram.InsetOpt
                    cachedMessage.CachedAnimatedModelMaterial <- ram.Material
                    cachedMessage.CachedAnimatedModelMaterialProperties <- ram.MaterialProperties
                    cachedMessage.CachedAnimatedModelMorphTargetWeights <- ram.MorphTargetWeights
                    cachedMessage.CachedAnimatedModelBoneTransforms <- ram.BoneTransforms
                    cachedMessage.CachedAnimatedModel <- ram.AnimatedModel
                    cachedMessage.CachedAnimatedModelSubsortOffsets <- ram.SubsortOffsets
                    cachedMessage.CachedAnimatedModelDualRenderedSurfaces <- ram.DualRenderedSurfaces
                    cachedMessage.CachedAnimatedModelRenderType <- ram.RenderType
                    cachedMessage.CachedAnimatedModelRenderPass <- ram.RenderPass
                    messageBuffers3d[messageBufferIndex].Add cachedAnimatedModelMessage
                | _ -> failwithumf ()
            | RenderAnimatedModelSurface rams ->
                let cachedAnimatedModelSurfaceMessage = allocAnimatedModelSurfaceMessage ()
                match cachedAnimatedModelSurfaceMessage with
                | RenderCachedAnimatedModelSurface cachedMessage ->
                    cachedMessage.CachedAnimatedModelSurfaceMatrix <- rams.ModelMatrix
                    cachedMessage.CachedAnimatedModelSurfaceCastShadow <- rams.CastShadow
                    cachedMessage.CachedAnimatedModelSurfaceStatic <- rams.Static
                    cachedMessage.CachedAnimatedModelSurfacePresence <- rams.Presence
                    cachedMessage.CachedAnimatedModelSurfaceBounds <- rams.Bounds
                    cachedMessage.CachedAnimatedModelSurfaceInsetOpt <- ValueOption.ofOption rams.InsetOpt
                    cachedMessage.CachedAnimatedModelSurfaceMaterial <- rams.Material
                    cachedMessage.CachedAnimatedModelSurfaceMaterialProperties <- rams.MaterialProperties
                    cachedMessage.CachedAnimatedModelSurfaceMorphTargetWeights <- rams.MorphTargetWeights
                    cachedMessage.CachedAnimatedModelSurfaceBoneTransforms <- rams.BoneTransforms
                    cachedMessage.CachedAnimatedModelSurfaceModel <- rams.AnimatedModel
                    cachedMessage.CachedAnimatedModelSurfaceIndex <- rams.SurfaceIndex
                    cachedMessage.CachedAnimatedModelSurfaceDualRendering <- rams.DualRendered
                    cachedMessage.CachedAnimatedModelSurfaceRenderType <- rams.RenderType
                    cachedMessage.CachedAnimatedModelSurfaceRenderPass <- rams.RenderPass
                    messageBuffers3d[messageBufferIndex].Add cachedAnimatedModelSurfaceMessage
                | _ -> failwithumf ()
            | _ -> messageBuffers3d[messageBufferIndex].Add message

        member rt.RenderBillboardFast (modelMatrix, castShadow, static_, presence, insetOpt, orientUp, planar, material, properties, shadowOffset, renderType, renderPass) =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let cachedBillboardMessage = allocBillboardMessage ()
            match cachedBillboardMessage with
            | RenderCachedBillboard cachedMessage ->
                cachedMessage.CachedBillboardMatrix <- modelMatrix
                cachedMessage.CachedBillboardCastShadow <- castShadow
                cachedMessage.CachedBillboardStatic <- static_
                cachedMessage.CachedBillboardPresence <- presence
                cachedMessage.CachedBillboardInsetOpt <- insetOpt
                cachedMessage.CachedBillboardOrientUp <- orientUp
                cachedMessage.CachedBillboardPlanar <- planar
                cachedMessage.CachedBillboardMaterial <- material
                cachedMessage.CachedBillboardMaterialProperties <- properties
                cachedMessage.CachedBillboardShadowOffset <- shadowOffset
                cachedMessage.CachedBillboardRenderType <- renderType
                cachedMessage.CachedBillboardRenderPass <- renderPass
                messageBuffers3d[messageBufferIndex].Add cachedBillboardMessage
            | _ -> failwithumf ()

        member rt.RenderStaticModelFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, staticModel, renderType, renderPass) =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let cachedStaticModelMessage = allocStaticModelMessage ()
            match cachedStaticModelMessage with
            | RenderCachedStaticModel cachedMessage ->
                cachedMessage.CachedStaticModelMatrix <- modelMatrix
                cachedMessage.CachedStaticModelCastShadow <- castShadow
                cachedMessage.CachedStaticModelStatic <- static_
                cachedMessage.CachedStaticModelPresence <- presence
                cachedMessage.CachedStaticModelBounds <- bounds
                cachedMessage.CachedStaticModelInsetOpt <- insetOpt
                cachedMessage.CachedStaticModelMaterial <- material
                cachedMessage.CachedStaticModelMaterialProperties <- properties
                cachedMessage.CachedStaticModel <- staticModel
                cachedMessage.CachedStaticModelRenderType <- renderType
                cachedMessage.CachedStaticModelRenderPass <- renderPass
                messageBuffers3d[messageBufferIndex].Add cachedStaticModelMessage
            | _ -> failwithumf ()

        member rt.RenderStaticModelSurfaceFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, staticModel, surfaceIndex, renderType, renderPass) =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let cachedStaticModelSurfaceMessage = allocStaticModelSurfaceMessage ()
            match cachedStaticModelSurfaceMessage with
            | RenderCachedStaticModelSurface cachedMessage ->
                cachedMessage.CachedStaticModelSurfaceMatrix <- modelMatrix
                cachedMessage.CachedStaticModelSurfaceCastShadow <- castShadow
                cachedMessage.CachedStaticModelSurfaceStatic <- static_
                cachedMessage.CachedStaticModelSurfacePresence <- presence
                cachedMessage.CachedStaticModelSurfaceBounds <- bounds
                cachedMessage.CachedStaticModelSurfaceInsetOpt <- insetOpt
                cachedMessage.CachedStaticModelSurfaceMaterial <- material
                cachedMessage.CachedStaticModelSurfaceMaterialProperties <- properties
                cachedMessage.CachedStaticModelSurfaceModel <- staticModel
                cachedMessage.CachedStaticModelSurfaceIndex <- surfaceIndex
                cachedMessage.CachedStaticModelSurfaceRenderType <- renderType
                cachedMessage.CachedStaticModelSurfaceRenderPass <- renderPass
                messageBuffers3d[messageBufferIndex].Add cachedStaticModelSurfaceMessage
            | _ -> failwithumf ()

        member rt.RenderAnimatedModelFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, morphTargetWeights, boneTransforms, animatedModel, subsortOffsets, dualRenderedSurfaces, renderType, renderPass) =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let cachedAnimatedModelMessage = allocAnimatedModelMessage ()
            match cachedAnimatedModelMessage with
            | RenderCachedAnimatedModel cachedMessage ->
                cachedMessage.CachedAnimatedModelMatrix <- modelMatrix
                cachedMessage.CachedAnimatedModelCastShadow <- castShadow
                cachedMessage.CachedAnimatedModelStatic <- static_
                cachedMessage.CachedAnimatedModelPresence <- presence
                cachedMessage.CachedAnimatedModelBounds <- bounds
                cachedMessage.CachedAnimatedModelInsetOpt <- insetOpt
                cachedMessage.CachedAnimatedModelMaterial <- material
                cachedMessage.CachedAnimatedModelMaterialProperties <- properties
                cachedMessage.CachedAnimatedModelMorphTargetWeights <- morphTargetWeights
                cachedMessage.CachedAnimatedModelBoneTransforms <- boneTransforms
                cachedMessage.CachedAnimatedModel <- animatedModel
                cachedMessage.CachedAnimatedModelSubsortOffsets <- subsortOffsets
                cachedMessage.CachedAnimatedModelDualRenderedSurfaces <- dualRenderedSurfaces
                cachedMessage.CachedAnimatedModelRenderType <- renderType
                cachedMessage.CachedAnimatedModelRenderPass <- renderPass
                messageBuffers3d[messageBufferIndex].Add cachedAnimatedModelMessage
            | _ -> failwithumf ()

        member rt.RenderAnimatedModelSurfaceFast (modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, morphTargetWeights, boneTransforms, animatedModel, surfaceIndex, dualRendering, renderType, renderPass) =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let cachedAnimatedModelSurfaceMessage = allocAnimatedModelSurfaceMessage ()
            match cachedAnimatedModelSurfaceMessage with
            | RenderCachedAnimatedModelSurface cachedMessage ->
                cachedMessage.CachedAnimatedModelSurfaceMatrix <- modelMatrix
                cachedMessage.CachedAnimatedModelSurfaceCastShadow <- castShadow
                cachedMessage.CachedAnimatedModelSurfaceStatic <- static_
                cachedMessage.CachedAnimatedModelSurfacePresence <- presence
                cachedMessage.CachedAnimatedModelSurfaceBounds <- bounds
                cachedMessage.CachedAnimatedModelSurfaceInsetOpt <- insetOpt
                cachedMessage.CachedAnimatedModelSurfaceMaterial <- material
                cachedMessage.CachedAnimatedModelSurfaceMaterialProperties <- properties
                cachedMessage.CachedAnimatedModelSurfaceMorphTargetWeights <- morphTargetWeights
                cachedMessage.CachedAnimatedModelSurfaceBoneTransforms <- boneTransforms
                cachedMessage.CachedAnimatedModelSurfaceModel <- animatedModel
                cachedMessage.CachedAnimatedModelSurfaceIndex <- surfaceIndex
                cachedMessage.CachedAnimatedModelSurfaceDualRendering <- dualRendering
                cachedMessage.CachedAnimatedModelSurfaceRenderType <- renderType
                cachedMessage.CachedAnimatedModelSurfaceRenderPass <- renderPass
                messageBuffers3d[messageBufferIndex].Add cachedAnimatedModelSurfaceMessage
            | _ -> failwithumf ()

        member rt.EnqueueMessage2d message =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            match message with
            | LayeredOperation2d operation ->
                match operation.RenderOperation2d with
                | RenderSprite sprite ->
                    let cachedSpriteMessage = allocSpriteMessage ()
                    match cachedSpriteMessage with
                    | LayeredOperation2d cachedOperation ->
                        match cachedOperation.RenderOperation2d with
                        | RenderCachedSprite descriptor ->
                            cachedOperation.Elevation <- operation.Elevation
                            cachedOperation.Horizon <- operation.Horizon
                            cachedOperation.AssetTag <- operation.AssetTag
                            descriptor.CachedSprite.Transform <- sprite.Transform
                            descriptor.CachedSprite.InsetOpt <- sprite.InsetOpt
                            descriptor.CachedSprite.ClipOpt <- sprite.ClipOpt
                            descriptor.CachedSprite.Image <- sprite.Image
                            descriptor.CachedSprite.Color <- sprite.Color
                            descriptor.CachedSprite.Blend <- sprite.Blend
                            descriptor.CachedSprite.Emission <- sprite.Emission
                            descriptor.CachedSprite.Flip <- sprite.Flip
                            messageBuffers2d[messageBufferIndex].Add cachedSpriteMessage 
                        | _ -> failwithumf ()
                    | _ -> failwithumf ()
                | _ -> messageBuffers2d[messageBufferIndex].Add message
            | _ -> messageBuffers2d[messageBufferIndex].Add message

        member rt.RenderLayeredSpriteFast (elevation, horizon, assetTag, transform, insetOpt, clipOpt, image, userDefinedImages, pipelineName, color, blend, emission, flip, userDefinedSettings) =
            let cachedSpriteMessage = allocSpriteMessage ()
            match cachedSpriteMessage with
            | LayeredOperation2d cachedOperation ->
                match cachedOperation.RenderOperation2d with
                | RenderCachedSprite descriptor ->
                    cachedOperation.Elevation <- elevation
                    cachedOperation.Horizon <- horizon
                    cachedOperation.AssetTag <- assetTag
                    descriptor.CachedSprite.Transform <- transform
                    descriptor.CachedSprite.InsetOpt <- insetOpt
                    descriptor.CachedSprite.ClipOpt <- clipOpt
                    descriptor.CachedSprite.Image <- image
                    descriptor.CachedSprite.UserDefinedImages <- userDefinedImages
                    descriptor.CachedSprite.PipelineName <- pipelineName
                    descriptor.CachedSprite.Color <- color
                    descriptor.CachedSprite.Blend <- blend
                    descriptor.CachedSprite.Emission <- emission
                    descriptor.CachedSprite.Flip <- flip
                    descriptor.CachedSprite.UserDefinedSettings <- userDefinedSettings
                    messageBuffers2d[messageBufferIndex].Add cachedSpriteMessage 
                | _ -> failwithumf ()
            | _ -> failwithumf ()

        member rt.EnqueueMessageImGui message =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            messageBuffersImGui[messageBufferIndex].Add message

        member rt.SubmitMessages dateTime frustumInterior frustumExterior eye3dCenter eye3dRotation eye3dFieldOfView eye2dCenter eye2dSize geometryViewport windowViewport windowProperties drawData =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let messages3d = messageBuffers3d[messageBufferIndex]
            let messages2d = messageBuffers2d[messageBufferIndex]
            let messagesImGui = messageBuffersImGui[messageBufferIndex]
            messageBufferIndex <- if messageBufferIndex = 0 then 1 else 0
            messageBuffers3d[messageBufferIndex].Clear ()
            messageBuffers2d[messageBufferIndex].Clear ()
            messageBuffersImGui[messageBufferIndex].Clear ()
            frameCaptureSubmittedOpt <- frameCaptureRequestOpt // NOTE: safe to replace since the last submission was rendered before its swap was acknowledged.
            frameCaptureRequestOpt <- None
            submissionOpt <- Some (dateTime, frustumInterior, frustumExterior, messages3d, messages2d, messagesImGui, eye3dCenter, eye3dRotation, eye3dFieldOfView, eye2dCenter, eye2dSize, geometryViewport, windowViewport, windowProperties, drawData)

        member rt.RequestSwap () =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            swapRequested <- true
            while not swapRequestAcknowledged && not terminated do
                Thread.Yield () |> ignore<bool>
                match tryCreateVkSurfaceRequest with
                | TryCreateVkSurfaceRequestInitiated (window, instance) ->
                    tryCreateVkSurfaceRequest <- 
                        match TryCreateVkSurfaceRequest.tryCreateVkSurface window instance with
                        | Some vkSurface -> TryCreateVkSurfaceRequestSuccess vkSurface
                        | None -> TryCreateVkSurfaceRequestFailure
                | _ -> ()
            swapRequestAcknowledged <- false

        member rt.RequestFrameCapture imGui =
            frameCaptureRequestOpt <- Some imGui

        member rt.TryReceiveFrameCapture () =
            Interlocked.Exchange (&frameCaptureOpt, None)

        member rt.TryCreateVkSurface window instance =
            match tryCreateVkSurfaceRequest with
            | TryCreateVkSurfaceRequestUninitiated ->
                tryCreateVkSurfaceRequest <- TryCreateVkSurfaceRequestInitiated (window, instance)
                let mutable stableRequest = tryCreateVkSurfaceRequest // use a stable variable since multiple operations are needed on the volatile field
                while stableRequest.IsTryCreateVkSurfaceRequestInitiated do
                    stableRequest <- tryCreateVkSurfaceRequest
                    Thread.Yield () |> ignore<bool>
                let vkSurfaceOpt =
                    match stableRequest with
                    | TryCreateVkSurfaceRequestSuccess vkSurface -> Some vkSurface
                    | TryCreateVkSurfaceRequestFailure -> None
                    | _ -> raise (InvalidOperationException "Renderer process tryCreateVkSurfaceRequest in invalid state, indicating a logic bug in its usage.")
                tryCreateVkSurfaceRequest <- TryCreateVkSurfaceRequestUninitiated
                vkSurfaceOpt
            | _ -> raise (InvalidOperationException "Renderer process already makng tryCreateVkSurfaceRequest.")

        member rt.Terminate () =
            if Option.isNone threadOpt then raise (InvalidOperationException "Renderer process not yet started or already terminated.")
            let thread = Option.get threadOpt
            if terminated then raise (InvalidOperationException "Redundant terminate calls.")
            terminated <- true
            thread.Join ()
            match contextOpt with
            | Some context ->
                VulkanContext.cleanUp context
                contextOpt <- None
            | None -> ()
            threadOpt <- None
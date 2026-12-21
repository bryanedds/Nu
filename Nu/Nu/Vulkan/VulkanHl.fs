// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Numerics
open System.Reflection
open System.Runtime.InteropServices
open System.Security.Cryptography
open System.Text
open System.Threading
open System.IO
open FSharp.NativeInterop
open AstcEncoder
open BCnEncoder.Shared.ImageFiles
open ImageMagick
open Pfim
open SDL
open Vortice.ShaderCompiler
open Vortice.Vulkan
open Prime
open Nu

/// The load operation for render pass attachments.
type LoadOperation =
    | LoadAttachments
    | DontCareAttachments
    | ClearAttachments of Color // clearing depth to the far plane of unreversed depth
    | ClearAttachmentsReversed of Color // clearing depth to the far plane of reversed depth

/// The format of an image.
type ImageFormat =
    | Rgba8
    | Rg8
    | R8
    | Rgba16f
    | Rgba32f
    | Rgb32f
    | Rg32f
    | Rg16f
    | R16f
    | R32f
    | Bc3
    | Bc5
    | Astc
    | D16
    | X8d24Pack32
    | D32f
    | D16s8ui
    | D24s8ui
    | D32fs8ui

    /// The VkFormat.
    member this.VkFormat =
        match this with
        | Rgba8 -> VkFormat.R8G8B8A8Unorm
        | Rg8 -> VkFormat.R8G8Unorm
        | R8 -> VkFormat.R8Unorm
        | Rgba16f -> VkFormat.R16G16B16A16Sfloat
        | Rgba32f -> VkFormat.R32G32B32A32Sfloat
        | Rgb32f -> VkFormat.R32G32B32Sfloat
        | Rg32f -> VkFormat.R32G32Sfloat
        | Rg16f -> VkFormat.R16G16Sfloat
        | R16f -> VkFormat.R16Sfloat
        | R32f -> VkFormat.R32Sfloat
        | Bc3 -> VkFormat.Bc3UnormBlock
        | Bc5 -> VkFormat.Bc5UnormBlock
        | Astc -> VkFormat.Astc4x4UnormBlock
        | D16 -> VkFormat.D16Unorm
        | X8d24Pack32 -> VkFormat.X8D24UnormPack32
        | D32f -> VkFormat.D32Sfloat
        | D16s8ui -> VkFormat.D16UnormS8Uint
        | D24s8ui -> VkFormat.D24UnormS8Uint
        | D32fs8ui -> VkFormat.D32SfloatS8Uint

    /// The VkFormat.
    member this.Blendable =
        match this with
        | Rgba8
        | Rg8
        | R8
        | Rgba16f
        | Rgba32f
        | Bc3
        | Bc5
        | Astc -> true
        | Rgb32f
        | Rg32f
        | Rg16f
        | R16f
        | R32f
        | D16
        | X8d24Pack32
        | D32f
        | D16s8ui
        | D24s8ui
        | D32fs8ui -> false

    /// The VkImageAspectFlags.
    member this.VkImageAspectFlags =
        match this with
        | Rgba8
        | Rg8
        | R8
        | Rgba16f
        | Rgba32f
        | Rgb32f
        | Rg32f
        | Rg16f
        | R16f
        | R32f
        | Bc3
        | Bc5
        | Astc -> VkImageAspectFlags.Color
        | D16
        | X8d24Pack32
        | D32f -> VkImageAspectFlags.Depth
        | D16s8ui
        | D24s8ui
        | D32fs8ui -> VkImageAspectFlags.Depth ||| VkImageAspectFlags.Stencil
        
    /// Get the size in bytes of an image with given width, height and format.
    static member getImageSize width height imageFormat =
        match imageFormat with
        | Rgba8 -> width * height * 4
        | Rg8 -> width * height * 2
        | R8 -> width * height
        | Rgba16f -> width * height * 8
        | Rgba32f -> width * height * 16
        | Rgb32f -> width * height * 12
        | Rg32f -> width * height * 8
        | Rg16f -> width * height * 4
        | R16f -> width * height * 2
        | R32f -> width * height * 4
        | Bc3
        | Bc5 
        | Astc ->
            let x = if width % 4 = 0 then width else (width / 4 + 1) * 4
            let y = if height % 4 = 0 then height else (height / 4 + 1) * 4
            x * y
        | D16 -> width * height * 2
        | X8d24Pack32 -> width * height * 4
        | D32f -> width * height * 4
        | D16s8ui -> width * height * 3
        | D24s8ui -> width * height * 4
        | D32fs8ui -> width * height * 5
    
/// The pixel format of an image.
type PixelFormat =
    | Rgba
    | Rgb
    | Rg
    | Red
    | Bgra
    | Depth

    /// The VkComponentSwizzles of a PixelFormat.
    member this.VkComponentSwizzles =
        match this with
        | Rgba | Rgb | Rg | Red | Depth -> struct (VkComponentSwizzle.R, VkComponentSwizzle.G, VkComponentSwizzle.B, VkComponentSwizzle.A)
        | Bgra -> struct (VkComponentSwizzle.B, VkComponentSwizzle.G, VkComponentSwizzle.R, VkComponentSwizzle.A)

/// An image layout in its access and pipeline stage context.
type ImageLayout =
    | Undefined
    | TransferSrc
    | TransferDst
    | ColorAttachmentRead
    | ColorAttachmentWrite
    | DepthAttachmentRead
    | DepthAttachmentWrite
    | Present

    /// The VkImageLayout.
    member this.VkImageLayout =
        match this with
        | Undefined -> VkImageLayout.Undefined
        | TransferSrc -> VkImageLayout.TransferSrcOptimal
        | TransferDst -> VkImageLayout.TransferDstOptimal
        | ColorAttachmentRead -> VkImageLayout.ShaderReadOnlyOptimal
        | ColorAttachmentWrite -> VkImageLayout.ColorAttachmentOptimal
        | DepthAttachmentRead -> VkImageLayout.DepthReadOnlyStencilAttachmentOptimal
        | DepthAttachmentWrite -> VkImageLayout.DepthStencilAttachmentOptimal
        | Present -> VkImageLayout.PresentSrcKHR

    /// The access flag.
    member this.Access =
        match this with
        | Undefined -> VkAccessFlags.None
        | TransferSrc -> VkAccessFlags.TransferRead
        | TransferDst -> VkAccessFlags.TransferWrite
        | ColorAttachmentRead -> VkAccessFlags.ShaderRead
        | ColorAttachmentWrite -> VkAccessFlags.ColorAttachmentWrite
        | DepthAttachmentRead -> VkAccessFlags.DepthStencilAttachmentRead
        | DepthAttachmentWrite -> VkAccessFlags.DepthStencilAttachmentRead ||| VkAccessFlags.DepthStencilAttachmentWrite
        | Present -> VkAccessFlags.None

    /// The pipeline stage.
    member this.PipelineStage =
        match this with
        | Undefined -> VkPipelineStageFlags.TopOfPipe
        | TransferSrc -> VkPipelineStageFlags.Transfer
        | TransferDst -> VkPipelineStageFlags.Transfer
        | ColorAttachmentRead -> VkPipelineStageFlags.FragmentShader
        | ColorAttachmentWrite -> VkPipelineStageFlags.ColorAttachmentOutput
        | DepthAttachmentRead -> VkPipelineStageFlags.EarlyFragmentTests ||| VkPipelineStageFlags.LateFragmentTests
        | DepthAttachmentWrite -> VkPipelineStageFlags.EarlyFragmentTests ||| VkPipelineStageFlags.LateFragmentTests
        | Present -> VkPipelineStageFlags.BottomOfPipe

/// The format of a vertex attribute.
type VertexAttribFormat =
    | Int       | Int2      | Int3      | Int4
    | Uint      | Uint2     | Uint3     | Uint4
    | Quarter   | Quarter2  | Quarter3  | Quarter4
    | Half      | Half2     | Half3     | Half4
    | Single    | Single2   | Single3   | Single4
    | Double    | Double2   | Double3   | Double4

    /// The VkFormat.
    member this.VkFormat =
        match this with
        | Int -> VkFormat.R32Sint
        | Int2 -> VkFormat.R32G32Sint
        | Int3 -> VkFormat.R32G32B32Sint
        | Int4 -> VkFormat.R32G32B32A32Sint
        | Uint -> VkFormat.R32Uint
        | Uint2 -> VkFormat.R32G32Uint
        | Uint3 -> VkFormat.R32G32B32Uint
        | Uint4 -> VkFormat.R32G32B32A32Uint
        | Quarter -> VkFormat.R8Unorm
        | Quarter2 -> VkFormat.R8G8Unorm
        | Quarter3 -> VkFormat.R8G8B8Unorm
        | Quarter4 -> VkFormat.R8G8B8A8Unorm
        | Half -> VkFormat.R16Sfloat
        | Half2 -> VkFormat.R16G16Sfloat
        | Half3 -> VkFormat.R16G16B16Sfloat
        | Half4 -> VkFormat.R16G16B16A16Sfloat
        | Single -> VkFormat.R32Sfloat
        | Single2 -> VkFormat.R32G32Sfloat
        | Single3 -> VkFormat.R32G32B32Sfloat
        | Single4 -> VkFormat.R32G32B32A32Sfloat
        | Double -> VkFormat.R64Sfloat
        | Double2 -> VkFormat.R64G64Sfloat
        | Double3 -> VkFormat.R64G64B64Sfloat
        | Double4 -> VkFormat.R64G64B64A64Sfloat
    
/// A shader stage or combination.
type ShaderStage =
    | VertexStage
    | FragmentStage
    | VertexAndFragmentStage

    /// The VkShaderStageFlags.
    member this.VkShaderStageFlags =
        match this with
        | VertexStage -> VkShaderStageFlags.Vertex
        | FragmentStage -> VkShaderStageFlags.Fragment
        | VertexAndFragmentStage -> VkShaderStageFlags.Vertex ||| VkShaderStageFlags.Fragment
    
/// The type of a resource descriptor.
type DescriptorType =
    | Sampler
    | CombinedImageSampler
    | SampledImage
    | UniformBuffer
    | StorageBuffer

    /// The VkDescriptorType.
    member this.VkDescriptorType =
        match this with
        | Sampler -> VkDescriptorType.Sampler
        | CombinedImageSampler -> VkDescriptorType.CombinedImageSampler
        | SampledImage -> VkDescriptorType.SampledImage
        | UniformBuffer -> VkDescriptorType.UniformBuffer
        | StorageBuffer -> VkDescriptorType.StorageBuffer

/// The compression to use for a texture, if any.
type TextureCompression =
    | Uncompressed
    | ColorCompression
    | NormalCompression

    /// The Vulkan internal format corresponding to this block compression. This can vary based on
    /// Constants.Render.TextureBlockCompression.
    member this.ImageFormat =
        match this with
        | Uncompressed ->
            Rgba8
        | ColorCompression ->
            match Constants.Render.TextureBlockCompression with
            | BcCompression -> Bc3
            | AstcCompression -> Astc
        | NormalCompression ->
            match Constants.Render.TextureBlockCompression with
            | BcCompression -> Bc5
            | AstcCompression -> Astc

    /// The Vulkan pixel format corresponding to this block compression.
    member this.PixelFormat =
        match this with
        | Uncompressed -> Bgra
        | ColorCompression | NormalCompression -> Rgba

/// The state of the program's OS-provided rendering surface.
type Surface =
    | SurfaceReady of VkSurfaceKHR
    | SurfaceLost of VkSurfaceKHR
    | SurfaceDestroyed

/// Represents a strict cycle ensuring that any presentation resources (surface and swapchains) that exist or are being
/// created during the onset of app backgrounding on a mobile device are torn down/cancelled.
type BackgroundingResponseState =

    /// Setup of presentation resources has begun and may be complete.
    | PresentationSetupInitiated

    /// Presentation resources can no longer be trusted as app has commenced backgrounding.
    | PresentationTeardownPending

    /// Presentation resources have been destroyed and restoration will commence when app is back in foreground.
    | PresentationTeardownComplete

/// The GPU time a render timing of a frame took, as measured by timestamp queries under RenderTiming.
type [<Struct>] RenderTiming =
    { Name : string
      Depth : int // how many timings the timing is nested in
      Milliseconds : single }

/// Vulkan operations.
[<AutoOpen>]
module Vulkan =

    /// Internal vulkan instance API reference; for internal use only.
    let mutable internal InstanceApi_ = Unchecked.defaultof<VkInstanceApi>

    /// Internal vulkan device API reference; for internal use only.
    let mutable internal DeviceApi_ = Unchecked.defaultof<VkDeviceApi>

    /// Set a VkInstanceApi value. Under normal operation, this can never be null.
    let internal SetInstanceApi vkInstanceApi = InstanceApi_ <- vkInstanceApi

    /// Set a VkDeviceApi value. Under normal operation, this can never be null.
    let internal SetDeviceApi vkDeviceApi = DeviceApi_ <- vkDeviceApi

    /// The Vulkan instance API. Ignore the type parameter as it's only use to expose InstanceApi in a convenient way.
    let inline internal InstanceApi<'a> = InstanceApi_

    /// The Vulkan device API. Ignore the type parameter as it's only use to expose InstanceApi in a convenient way.
    let inline internal DeviceApi<'a> = DeviceApi_

/// High-level vulkan operations.
[<RequireQualifiedAccess>]
module Hl =

    // provides id for a texture on the gpu that is globally unique i.e. cannot be reused after texture is destroyed,
    // which is essential for tracking descriptor writes
    let mutable private TextureIdCounterLock = obj ()
    let mutable private TextureIdCounter = 0u

    // the forward-declared empty texture value; initialized in RendererProcesses.
    // NOTE: if performance issues arise from checking / casting this, maybe use ValueOption or null directly.
    // TODO: see if instead of exposing mutability of this directly, we should define Init and CleanUp fns.
    let mutable internal EmptyTextureOpt_ : obj option = None
    let inline internal EmptyTextureOpt<'a> = EmptyTextureOpt_

    // cached window properties that have to come in from the main thread.
    let mutable internal WindowProperties_ = WindowProperties.empty
    let inline internal WindowProperties<'a> = WindowProperties_

    // index of the current Swapchain image.
    let mutable internal ImageIndex_ = 0u
    let inline internal ImageIndex<'a> = ImageIndex_

    // index of the current frame in flight.
    let mutable internal FrameIndex_ = 0
    let inline internal FrameIndex<'a> = FrameIndex_

    // number of the current frame, counting every frame begun.
    let mutable internal FrameNumber_ = 0L
    let inline internal FrameNumber<'a> = FrameNumber_

    // the currently utilized vulkan surface
    let mutable internal Surface_ = SurfaceDestroyed
    let inline internal Surface<'a> = Surface_

    // presentation teardown in response to backgrounding follows BackgroundingResponseState cycle,
    // whereas presentation setup need only care whether app is _currently_ in foreground
    let mutable private BackgroundingResponseStateLock = obj ()
    let mutable private BackgroundingResponseState = PresentationTeardownComplete

    // whether app is currently backgrounded (i.e. not in foreground)
    let mutable internal Backgrounded_ = false
    let inline internal Backgrounded<'a> = Backgrounded_

    // buffer memory counter
    let mutable private BufferMemoryCountLock = obj ()
    let mutable private BufferMemoryCount = 0L

    // image memory counter
    let mutable private ImageMemoryCountLock = obj ()
    let mutable private ImageMemoryCount = 0L

    // whether VK_EXT_debug_utils is enabled, as it is under RenderDebug, so that objects are named and commands are
    // debug labeled for debugging and profiling tools
    let mutable internal DebugUtilsEnabled_ = false
    let inline internal DebugUtilsEnabled<'a> = DebugUtilsEnabled_

    // the render timings of the latest frame measured
    let mutable private RenderTimingsLock = obj ()
    let mutable private RenderTimings : RenderTiming array = [||]

    // draw counters, running for the frame being rendered and latched for the last frame rendered so that they can be
    // read from another thread without catching a frame partway through
    let mutable private DrawCountersLock = obj ()
    let mutable private DrawInstanceCount = 0
    let mutable private DrawInstanceCountLast = 0
    let mutable private DrawCallCount = 0
    let mutable private DrawCallCountLast = 0
    let mutable private DrawScopeCount = 0
    let mutable private DrawScopeCountLast = 0

    /// Check the given Vulkan operation result, logging on non-Success.
    let check (result : VkResult) =
        if int result > 0 then
            Log.info ("Vulkan info: " + string result)
        elif int result < 0 then
            Log.warn ("Vulkan error: " + string result)

    /// Generate a globally unique texture id for use in descriptor writes.
    let internal genTextureId () =
        lock TextureIdCounterLock (fun () -> TextureIdCounter <- inc TextureIdCounter; TextureIdCounter)

    /// Initialize the empty texture value.
    let internal initEmptyTexture emptyTexture =
        if EmptyTextureOpt_.IsNone then
            EmptyTextureOpt_ <- Some emptyTexture

    /// Clean=up the empty texture value.
    let internal cleanUpEmptyTexture () =
        if EmptyTextureOpt_.IsSome then
            EmptyTextureOpt_ <- None

    /// Set the window properties coming in from SDL.
    let internal setWindowProperties windowProperties =
        WindowProperties_ <- windowProperties

    /// Set the index of the current swapchain image.
    let internal setImageIndex imageIndex =
        ImageIndex_ <- imageIndex

    /// Advance to the next frame in flight.
    let internal advanceFrame () =
        FrameIndex_ <- (inc FrameIndex_) % Constants.Vulkan.FramesInFlight
        FrameNumber_ <- inc FrameNumber_

    /// Callback to inform render loop about app backgrounding. Official documentation for android case -
    /// https://github.com/libsdl-org/SDL/blob/main/docs/README-android.md#activity-lifecycle
#nowarn 202
    [<UnmanagedCallersOnly (CallConvs = [|typeof<System.Runtime.CompilerServices.CallConvCdecl>|])>]
#warnon 202
    let private handleBackgrounding (userData : voidptr) (event : SDL_Event nativeptr) : SDLBool =
        ignore userData
        let event = NativePtr.toByRef event
        match event.Type with
        | SDL_EventType.SDL_EVENT_WILL_ENTER_BACKGROUND ->
            Backgrounded_ <- true
            lock BackgroundingResponseStateLock (fun () ->
                if BackgroundingResponseState = PresentationSetupInitiated then BackgroundingResponseState <- PresentationTeardownPending)
            true
        | SDL_EventType.SDL_EVENT_DID_ENTER_FOREGROUND ->
            Backgrounded_ <- false
            true
        | _ -> true

    /// Get the callback function for handling backgrounding events.
    let internal backgroundingCallback () =
        let handle = Assembly.GetExecutingAssembly().GetType("Nu.Vulkan.Hl").GetMethod(nameof handleBackgrounding, BindingFlags.NonPublic ||| BindingFlags.Static).MethodHandle
        handle.GetFunctionPointer ()

    /// Set the presentation setup initiated flag.
    let internal setPresentationSetupInitiated () =
        lock BackgroundingResponseStateLock (fun () -> BackgroundingResponseState <- PresentationSetupInitiated)

    /// Get whether the presentation teardown is pending due to backgrounding.
    let internal getBackgroundingRequested () =
        lock BackgroundingResponseStateLock (fun () -> BackgroundingResponseState = PresentationTeardownPending)

    /// Set the presentation teardown complete flag.
    let internal setPresentationTeardownComplete () =
        lock BackgroundingResponseStateLock (fun () -> BackgroundingResponseState <- PresentationTeardownComplete)

    /// Get whether the window is minimized.
    let internal getWindowMinimized () =
        WindowProperties_.WindowFlags &&& SDL_WindowFlags.SDL_WINDOW_MINIMIZED <> LanguagePrimitives.EnumOfValue 0UL

    /// Report the fact that buffer memory usage has been changed.
    let reportBufferMemoryChange bytes =
        lock BufferMemoryCountLock (fun () -> BufferMemoryCount <- BufferMemoryCount + bytes)

    /// Get the buffer memory usage.
    let getBufferMemoryCount () =
        lock BufferMemoryCountLock (fun () -> BufferMemoryCount)

    /// Report the fact that image memory usage has been changed.
    let reportImageMemoryChange bytes =
        lock ImageMemoryCountLock (fun () -> ImageMemoryCount <- ImageMemoryCount + bytes)

    /// Get the image memory usage.
    let getImageMemoryCount () =
        lock ImageMemoryCountLock (fun () -> ImageMemoryCount)

    /// Report the fact that a draw call has just been made with the given number of instances.
    let reportDrawScope () =
        lock DrawCountersLock (fun () ->
            DrawScopeCount <- inc DrawScopeCount )

    /// Report the fact that a draw call has just been made with the given number of instances.
    let reportDrawCall drawInstances drawScope =
        lock DrawCountersLock (fun () ->
            DrawInstanceCount <- DrawInstanceCount + drawInstances
            DrawCallCount <- inc DrawCallCount
            if drawScope then DrawScopeCount <- inc DrawScopeCount )

    /// Set the render timings of the latest frame measured.
    let internal setRenderTimings renderTimings =
        lock RenderTimingsLock (fun () -> RenderTimings <- renderTimings)

    /// Get the render timings of the latest frame measured, which are measured only under RenderTiming.
    let getRenderTimings () =
        lock RenderTimingsLock (fun () -> RenderTimings)

    /// Reset the running counts of draw events, latching them as the counts of the last frame rendered.
    let resetDrawCounters () =
        lock DrawCountersLock (fun () ->
            DrawInstanceCountLast <- DrawInstanceCount
            DrawCallCountLast <- DrawCallCount
            DrawScopeCountLast <- DrawScopeCount
            DrawInstanceCount <- 0
            DrawCallCount <- 0
            DrawScopeCount <- 0)

    /// Get the number of draw scopes of the last frame rendered.
    let getDrawScopeCount () =
        lock DrawCountersLock (fun () -> DrawScopeCountLast)

    /// Get the number of draw calls of the last frame rendered.
    let getDrawCallCount () =
        lock DrawCountersLock (fun () -> DrawCallCountLast)

    /// Get the number of draw instances of the last frame rendered.
    let getDrawInstanceCount () =
        lock DrawCountersLock (fun () -> DrawInstanceCountLast)

    /// Determine whether format is supported for use as an attachment.
    let supportsAttachment vkPhysicalDevice format =
        let requiredFeatures =
            match format with
            | Rgba8
            | Rg8
            | R8
            | Rgba16f
            | Rgba32f
            | Rgb32f
            | Rg32f
            | Rg16f
            | R16f
            | R32f
            | Bc3
            | Bc5
            | Astc -> VkFormatFeatureFlags.BlitSrc ||| VkFormatFeatureFlags.BlitDst ||| VkFormatFeatureFlags.ColorAttachment ||| VkFormatFeatureFlags.SampledImage
            | D16
            | X8d24Pack32
            | D32f
            | D16s8ui
            | D24s8ui
            | D32fs8ui -> VkFormatFeatureFlags.DepthStencilAttachment
        let mutable properties = Unchecked.defaultof<VkFormatProperties>
        InstanceApi.vkGetPhysicalDeviceFormatProperties (vkPhysicalDevice, format.VkFormat, &properties)
        properties.optimalTilingFeatures &&& requiredFeatures = requiredFeatures

    /// Check if an image format is supported for attachments, falling back to a standard format where possible.
    let rec checkAttachmentFormat vkPhysicalDevice (format : ImageFormat) =
        if not (supportsAttachment vkPhysicalDevice format) then
            
            // NOTE: formats required by spec - https://docs.vulkan.org/spec/latest/chapters/formats.html#features-required-format-support
            // NOTE: format fallbacks must not be ints for blit conversion.
            let (formatFallback : ImageFormat) =
                match format with
                | Bc3 | Bc5 | Astc ->
                    Log.fail ("Compressed image formats are not supported for attachment textures.")
                | Rgb32f ->
                    checkAttachmentFormat vkPhysicalDevice Rgba32f
                | Rgba32f ->
                    checkAttachmentFormat vkPhysicalDevice Rgba16f
                | Rgba8 | Rg8 | R8 | Rgba16f | Rg32f | Rg16f | R16f | R32f ->
                    Log.fail ("Vulkan attachment image format '" + scstring format.VkFormat + "' support is absent but required. Further, it's a requirement in the Vulkan specification!")
                | D32f ->
                    checkAttachmentFormat vkPhysicalDevice D32fs8ui
                | D32fs8ui ->
                    checkAttachmentFormat vkPhysicalDevice D24s8ui
                | D24s8ui ->
                    checkAttachmentFormat vkPhysicalDevice X8d24Pack32
                | X8d24Pack32 ->
                    checkAttachmentFormat vkPhysicalDevice D16
                | D16 ->
                    checkAttachmentFormat vkPhysicalDevice D16s8ui
                | D16s8ui ->
                    Log.fail "Could not find a suitable format for depth attachment textures."
            Log.info ("Falling back to " + scstring formatFallback.VkFormat + " attachment format due to unavailability of " + scstring format.VkFormat + " attachment format.")
            formatFallback

        else format

    /// Convert VkExtensionProperties.extensionName to a string.
    /// TODO: see if we can inline functions like these once F# supports C#'s representation of this fixed buffer type.
    let getExtensionName (extensionProps : VkExtensionProperties) =
        NativePtr.fixedBufferToString extensionProps.extensionName

    /// Convert VkLayerProperties.layerName to a string.
    let getLayerName (layerProps : VkLayerProperties) =
        NativePtr.fixedBufferToString layerProps.layerName

    /// Make a VkComponentMapping.
    let makeComponentMapping (pixelFormat : PixelFormat) =
        let struct (r, g, b, a) = pixelFormat.VkComponentSwizzles
        let mutable componentMapping = VkComponentMapping ()
        componentMapping.r <- r
        componentMapping.g <- g
        componentMapping.b <- b
        componentMapping.a <- a
        componentMapping

    /// Make a VkImageSubresourceRange representing a color image.
    let makeSubresourceRange mipLevel mipCount layer layerCount imageAspect =
        let mutable subresourceRange = VkImageSubresourceRange ()
        subresourceRange.aspectMask <- imageAspect
        subresourceRange.baseMipLevel <- uint mipLevel
        subresourceRange.levelCount <- uint mipCount
        subresourceRange.baseArrayLayer <- uint layer
        subresourceRange.layerCount <- uint layerCount
        subresourceRange

    /// Make a VkImageSubresourceLayers representing a color image.
    let makeSubresourceLayers (mipLevel : int) (layer : int) imageAspect =
        let mutable subresourceLayers = VkImageSubresourceLayers ()
        subresourceLayers.aspectMask <- imageAspect
        subresourceLayers.mipLevel <- uint mipLevel
        subresourceLayers.baseArrayLayer <- uint layer
        subresourceLayers.layerCount <- 1u
        subresourceLayers

    /// Make a VkViewport.
    let makeViewport invertY (rect : VkRect2D) =
        let mutable viewport = VkViewport ()
        viewport.x <- single rect.offset.x
        viewport.y <- if invertY then single rect.offset.y + single rect.extent.height else single rect.offset.y
        viewport.width <- single rect.extent.width
        viewport.height <- if invertY then -(single rect.extent.height) else single rect.extent.height
        viewport.minDepth <- 0.0f
        viewport.maxDepth <- 1.0f
        viewport

    /// Make a VkPipelineColorBlendAttachmentState.
    let makeBlendAttachment blendDataOpt =
        let mutable blendAttachment = VkPipelineColorBlendAttachmentState ()
        match blendDataOpt with
        | Some (srcColor, dstColor, srcAlpha, dstAlpha) ->
            blendAttachment.blendEnable <- true
            blendAttachment.srcColorBlendFactor <- srcColor
            blendAttachment.dstColorBlendFactor <- dstColor
            blendAttachment.colorBlendOp <- VkBlendOp.Add
            blendAttachment.srcAlphaBlendFactor <- srcAlpha
            blendAttachment.dstAlphaBlendFactor <- dstAlpha
            blendAttachment.alphaBlendOp <- VkBlendOp.Add
        | None -> ()
        blendAttachment.colorWriteMask <-
            VkColorComponentFlags.R |||
            VkColorComponentFlags.G |||
            VkColorComponentFlags.B |||
            VkColorComponentFlags.A
        blendAttachment

    /// Make a VkVertexInputBindingDescription.
    let makeVertexBinding (binding : int) (stride : int) inputRate =
        let mutable bindingDescription = VkVertexInputBindingDescription ()
        bindingDescription.binding <- uint binding
        bindingDescription.stride <- uint stride
        bindingDescription.inputRate <- inputRate
        bindingDescription

    /// Make a VkVertexInputAttributeDescription.
    let makeVertexAttribute (location : int) (binding : int) (format : VertexAttribFormat) (offset : int) =
        let mutable attribute = VkVertexInputAttributeDescription ()
        attribute.location <- uint location
        attribute.binding <- uint binding
        attribute.format <- format.VkFormat
        attribute.offset <- uint offset
        attribute

    /// Make a VkDescriptorSetLayoutBinding.
    let makeDescriptorBinding (binding : int) (descriptorType : DescriptorType) (descriptorCount : int) (shaderStage : ShaderStage) =
        let mutable layoutBinding = VkDescriptorSetLayoutBinding ()
        layoutBinding.binding <- uint binding
        layoutBinding.descriptorType <- descriptorType.VkDescriptorType
        layoutBinding.descriptorCount <- uint descriptorCount
        layoutBinding.stageFlags <- shaderStage.VkShaderStageFlags
        layoutBinding

    /// Make a VkPushConstantRange.
    let makePushConstantRange (offset : int) (size : int) (shaderStage : ShaderStage) =
        let mutable range = VkPushConstantRange ()
        range.stageFlags <- shaderStage.VkShaderStageFlags
        range.offset <- uint offset
        range.size <- uint size
        range

    /// Make a VkImageBlit, optionally inverting the destination vertically.
    let makeBlit invertY srcMipLevel dstMipLevel srcLayer dstLayer (srcRect : VkRect2D) (dstRect : VkRect2D) =
        let dstTop = dstRect.offset.y
        let dstBottom = dstRect.offset.y + int dstRect.extent.height
        let srcOffsetMin = VkOffset3D (srcRect.offset.x, srcRect.offset.y, 0)
        let dstOffsetMin = VkOffset3D (dstRect.offset.x, (if invertY then dstBottom else dstTop), 0)
        let srcOffsetMax = VkOffset3D (srcRect.offset.x + int srcRect.extent.width, srcRect.offset.y + int srcRect.extent.height, 1)
        let dstOffsetMax = VkOffset3D (dstRect.offset.x + int dstRect.extent.width, (if invertY then dstTop else dstBottom), 1)
        let mutable blit = VkImageBlit ()
        blit.srcSubresource <- makeSubresourceLayers srcMipLevel srcLayer VkImageAspectFlags.Color
        blit.srcOffsets <- NativePtr.writeArrayToFixedBuffer [|srcOffsetMin; srcOffsetMax|] blit.srcOffsets
        blit.dstSubresource <- makeSubresourceLayers dstMipLevel dstLayer VkImageAspectFlags.Color
        blit.dstOffsets <- NativePtr.writeArrayToFixedBuffer [|dstOffsetMin; dstOffsetMax|] blit.dstOffsets
        blit
        
    /// Make a VkRenderingInfo and utilize within the given scope for memory safety, storing the depth attachment's
    /// contents at the end of rendering only when depthStored is true.
    let withRenderingInfo (colorAttachments : VkImageView array) depthAttachmentOpt renderArea loadOperation depthStored action =
        
        // color attachment infos
        let colorInfos = Array.zeroCreate colorAttachments.Length
        for i in 0 .. dec colorInfos.Length do
            let mutable colorInfo = VkRenderingAttachmentInfo ()
            colorInfo.imageView <- colorAttachments[i]
            colorInfo.imageLayout <- ColorAttachmentWrite.VkImageLayout
            colorInfo.storeOp <- VkAttachmentStoreOp.Store
            match loadOperation with
            | LoadAttachments ->
                colorInfo.loadOp <- VkAttachmentLoadOp.Load
            | DontCareAttachments ->
                colorInfo.loadOp <- VkAttachmentLoadOp.DontCare
            | ClearAttachments color | ClearAttachmentsReversed color ->
                colorInfo.loadOp <- VkAttachmentLoadOp.Clear
                colorInfo.clearValue <- VkClearValue (color.R, color.G, color.B, color.A)
            colorInfos[i] <- colorInfo
        use colorInfosPin = new ArrayPin<_> (colorInfos)

        // depth attachment info
        let mutable depthInfo = VkRenderingAttachmentInfo ()
        match depthAttachmentOpt with
        | Some depthAttachment ->
            depthInfo.imageView <- depthAttachment
            depthInfo.imageLayout <- DepthAttachmentWrite.VkImageLayout
            depthInfo.storeOp <- if depthStored then VkAttachmentStoreOp.Store else VkAttachmentStoreOp.DontCare
            match loadOperation with
            | LoadAttachments ->
                depthInfo.loadOp <- VkAttachmentLoadOp.Load
            | DontCareAttachments ->
                depthInfo.loadOp <- VkAttachmentLoadOp.DontCare
            | ClearAttachments _ ->
                depthInfo.loadOp <- VkAttachmentLoadOp.Clear
                depthInfo.clearValue <- VkClearValue (1.0f, 0u)
            | ClearAttachmentsReversed _ ->
                depthInfo.loadOp <- VkAttachmentLoadOp.Clear
                depthInfo.clearValue <- VkClearValue (0.0f, 0u)
        | None -> ()

        // rendering info
        let mutable renderingInfo = VkRenderingInfo ()
        renderingInfo.renderArea <- renderArea
        renderingInfo.layerCount <- 1u
        renderingInfo.colorAttachmentCount <- uint colorInfos.Length
        renderingInfo.pColorAttachments <- colorInfosPin.Pointer
        if depthAttachmentOpt.IsSome then renderingInfo.pDepthAttachment <- &&depthInfo

        // invoke action
        action renderingInfo

    /// Check that VkRect2D has non-zero area.
    let validateRect (rect : VkRect2D) =
        rect.extent.width > 0u && rect.extent.height > 0u

    /// Clip a VkRect2D within the bounds of another.
    let clipRect (bounds : VkRect2D) (rect : VkRect2D) =
        let boundsMaxX = bounds.offset.x + int bounds.extent.width
        let boundsMaxY = bounds.offset.y + int bounds.extent.height
        let rectMaxX = rect.offset.x + int rect.extent.width
        let rectMaxY = rect.offset.y + int rect.extent.height
        let offsetX = max bounds.offset.x rect.offset.x
        let offsetY = max bounds.offset.y rect.offset.y
        let maxX = min boundsMaxX rectMaxX
        let maxY = min boundsMaxY rectMaxY
        let extentWidth = max 0 (maxX - offsetX)
        let extentHeight = max 0 (maxY - offsetY)
        let mutable result = VkRect2D ()
        result.offset.x <- offsetX
        result.offset.y <- offsetY
        result.extent.width <- uint extentWidth
        result.extent.height <- uint extentHeight
        result

    /// Attempt to get surface capabilities.
    let tryGetSurfaceCapabilities vkPhysicalDevice =
        match Surface_ with
        | SurfaceReady surface | SurfaceLost surface ->
            let mutable capabilities = Unchecked.defaultof<VkSurfaceCapabilitiesKHR>
            let result = InstanceApi.vkGetPhysicalDeviceSurfaceCapabilitiesKHR (vkPhysicalDevice, surface, &capabilities)
            if result <> VkResult.ErrorSurfaceLostKHR then
                check result
                Some capabilities
            else
                Surface_ <- SurfaceLost surface
                None
        | SurfaceDestroyed -> None

    /// Attempt to create a Vulkan surface, returning the resulting SurfaceState.
    let private tryCreateSurface tryCreateVulkanSurface window instance =
        match Surface_ with
        | SurfaceLost _ | SurfaceDestroyed ->
            match tryCreateVulkanSurface window instance with
            | Some vkSurface -> Surface_ <- SurfaceReady vkSurface
            | None -> ()
        | SurfaceReady _ -> ()

    /// Create a vulkan surface, waiting for app to enter foreground when necessary.
    let createSurface tryCreateVulkanSurface window instance =

        // wait for app to enter foreground if not already
        while Backgrounded_ do
            Thread.Yield () |> ignore<bool>

        // attempt to recreate vulkan surface
        // NOTE: failure cannot be tolerated as this function is intended to guarantee surface creation, otherwise must
        // set up a retry mechanism
        tryCreateSurface tryCreateVulkanSurface window instance
        if Surface_.IsSurfaceDestroyed then
            Log.fail "Vulkan surface creation failed."

    /// Destroy any existing Vulkan surface, and upon success, inform the backgrounding callback that the required
    /// teardown of presentation is complete.
    let destroySurface () =
        match Surface_ with
        | SurfaceReady surface | SurfaceLost surface ->

            // destroy surface and then inform the backgrounding callback that the required teardown of presentation is
            // complete so no action is required if another backgrounding event is triggered prior to recreation; this
            // must correspond exactly with SurfaceDestroyed, which is used by Swapchain
            Log.info "Destroying vulkan surface..."
            InstanceApi.vkDestroySurfaceKHR (surface, nullPtr)
            Surface_ <- SurfaceDestroyed
            setPresentationTeardownComplete ()
            Log.info "Destroyed vulkan surface."

        | SurfaceDestroyed -> ()

    /// Make the surface state reflect the loss of the surface.
    let loseSurface () =
        Log.info "Vulkan surface lost."
        match Surface_ with
        | SurfaceReady surface -> Surface_ <- SurfaceLost surface
        | SurfaceLost _ | SurfaceDestroyed -> ()

    /// Attempt to recreate the vulkan surface.
    let tryRecreateSurface window instance =
        destroySurface ()
        tryCreateSurface window instance

    /// Attempt to create a vulkan swapchain.
    let tryCreateVkSwapchain (surfaceFormat : VkSurfaceFormatKHR) graphicsQueueFamily presentQueueFamily vkPhysicalDevice =
        match Surface_ with
        | SurfaceReady surface ->
            match tryGetSurfaceCapabilities vkPhysicalDevice with
            | Some capabilities ->
                
                // get pixel resolution from sdl and clamp to surface capabilities
                let mutable width = WindowProperties.WidthPixels
                let mutable height = WindowProperties.HeightPixels
                if width > 0 && height > 0 then
                    width <- max width (int capabilities.minImageExtent.width)
                    width <- min width (int capabilities.maxImageExtent.width)
                    height <- max height (int capabilities.minImageExtent.height)
                    height <- min height (int capabilities.maxImageExtent.height)
                    if width > 0 && height > 0 then

                        // decide the minimum number of images in the swapchain. Sellers, Vulkan Programming Guide p. 144, recommends
                        // at least 3 for performance, but to keep latency low let's start with the more conservative recommendation of
                        // https://vulkan-tutorial.com/Drawing_a_triangle/Presentation/Swap_chain#page_Creating-the-swap-chain.
                        // Further, ask for an image more than there are frames in flight so that each can acquire one.
                        let minImageCountDesired = max (capabilities.minImageCount + 1u) (uint Constants.Vulkan.FramesInFlight + 1u)
                        let minImageCount = if capabilities.maxImageCount = 0u then minImageCountDesired else min minImageCountDesired capabilities.maxImageCount

                        // attempt to create swapchain, indicating that the surface is lost when such is indicated on creation failure
                        let surfaceExtent = VkExtent2D (width, height)
                        let indicesArray = [|graphicsQueueFamily; presentQueueFamily|]
                        use indicesArrayPin = new ArrayPin<_> (indicesArray)
                        let mutable info = VkSwapchainCreateInfoKHR ()
                        info.surface <- surface
                        info.minImageCount <- minImageCount
                        info.imageFormat <- surfaceFormat.format
                        info.imageColorSpace <- surfaceFormat.colorSpace
                        info.imageExtent <- surfaceExtent
                        info.imageArrayLayers <- 1u
                        info.imageUsage <- VkImageUsageFlags.ColorAttachment ||| VkImageUsageFlags.TransferDst
                        if graphicsQueueFamily = presentQueueFamily then
                            info.imageSharingMode <- VkSharingMode.Exclusive
                        else
                            info.imageSharingMode <- VkSharingMode.Concurrent
                            info.queueFamilyIndexCount <- 2u
                            info.pQueueFamilyIndices <- indicesArrayPin.Pointer
                        info.preTransform <- VkSurfaceTransformFlagsKHR.Identity
                        info.compositeAlpha <-
                            if capabilities.supportedCompositeAlpha &&& VkCompositeAlphaFlagsKHR.Opaque <> VkCompositeAlphaFlagsKHR.None then VkCompositeAlphaFlagsKHR.Opaque
                            elif capabilities.supportedCompositeAlpha &&& VkCompositeAlphaFlagsKHR.PreMultiplied <> VkCompositeAlphaFlagsKHR.None then VkCompositeAlphaFlagsKHR.PreMultiplied
                            elif capabilities.supportedCompositeAlpha &&& VkCompositeAlphaFlagsKHR.PostMultiplied <> VkCompositeAlphaFlagsKHR.None then VkCompositeAlphaFlagsKHR.PostMultiplied
                            else VkCompositeAlphaFlagsKHR.Inherit
                        info.presentMode <-
                            if Constants.Render.RenderVsync
                            then VkPresentModeKHR.Fifo // should work with VRR
                            else VkPresentModeKHR.Immediate
                        info.clipped <- true
                        let mutable vkSwapchain = Unchecked.defaultof<VkSwapchainKHR>
                        match DeviceApi.vkCreateSwapchainKHR (&info, nullPtr, &vkSwapchain) with
                        | VkResult.Success ->
                            Some (vkSwapchain, surfaceExtent)
                        | result when int result < 0 ->
                            loseSurface ()
                            None
                        | result ->
                            check result
                            None
                    else None
                else None

            | None -> None
        | SurfaceLost _ | SurfaceDestroyed -> None

    /// Name a vulkan object for debugging and profiling tools when debug utils are enabled.
    let setObjectName (objectType : VkObjectType) (handle : uint64) (name : string) =
        if DebugUtilsEnabled_ then
            InstanceApi.vkSetDebugUtilsObjectNameEXT (DeviceApi.Device, objectType, handle, name) |> check

    /// Make a debug label for a command buffer or queue.
    let private makeDebugLabel (name : StringWrap) =
        let mutable label = VkDebugUtilsLabelEXT ()
        label.sType <- VkStructureType.DebugUtilsLabelEXT
        label.pLabelName <- name.Pointer
        label

    /// Begin a debug label of a command buffer when debug utils are enabled. Every debug label begun must be ended in
    /// the same command buffer.
    let beginDebugLabel (name : string) commandBuffer =
        if DebugUtilsEnabled_ then
            use nameWrap = new StringWrap (name)
            let mutable label = makeDebugLabel nameWrap
            InstanceApi.vkCmdBeginDebugUtilsLabelEXT (commandBuffer, &&label)

    /// End the innermost debug label of a command buffer when debug utils are enabled.
    let endDebugLabel commandBuffer =
        if DebugUtilsEnabled_ then
            InstanceApi.vkCmdEndDebugUtilsLabelEXT commandBuffer

    /// Debug label a single point of a command buffer when debug utils are enabled.
    let insertDebugLabel (name : string) commandBuffer =
        if DebugUtilsEnabled_ then
            use nameWrap = new StringWrap (name)
            let mutable label = makeDebugLabel nameWrap
            InstanceApi.vkCmdInsertDebugUtilsLabelEXT (commandBuffer, &&label)

    /// Debug label a single point of a queue's work, such as a submission, when debug utils are enabled.
    let insertQueueDebugLabel (name : string) queue =
        if DebugUtilsEnabled_ then
            use nameWrap = new StringWrap (name)
            let mutable label = makeDebugLabel nameWrap
            InstanceApi.vkQueueInsertDebugUtilsLabelEXT (queue, &&label)

    /// Expand each `#include "<file>"` line of a shader's source into that file's source, found beside the shader, so
    /// that shaders can share code. Included files expand their own includes in turn.
    let rec private expandShaderIncludes (shaderPath : string) (shaderStr : string) : string =
        let shaderDirectory = PathF.GetDirectoryName shaderPath
        let builder = StringBuilder ()
        for line in shaderStr.Split '\n' do
            let lineTrimmed = line.Trim ()
            if lineTrimmed.StartsWith "#include \"" && lineTrimmed.EndsWith "\"" && lineTrimmed.Length > 10 then
                let includePath = PathF.Combine (shaderDirectory, lineTrimmed.Substring (10, lineTrimmed.Length - 11))
                let includeStr = expandShaderIncludes includePath (File.ReadAllText includePath)
                builder.Append(includeStr).Append '\n' |> ignore<StringBuilder>
            else builder.Append(line.TrimEnd '\r').Append '\n' |> ignore<StringBuilder>
        builder.ToString ()

    /// Try to compile GLSL file to SPIR-V code, with debug info for debugging tools under engine or render debugging.
    let tryCompileShader shaderPath shaderKind =
        let shaderStr = expandShaderIncludes shaderPath (File.ReadAllText shaderPath)
        let optimizationLevel = if Constants.Render.RenderDebug then OptimizationLevel.Zero else OptimizationLevel.Performance
        let generatedDebug = Constants.Engine.EngineDebug || Constants.Render.RenderDebug
        let cacheKey = shaderStr + scstring shaderKind + "|" + scstring optimizationLevel + "|" + scstring generatedDebug
        let cacheHash = Convert.ToHexString (SHA256.HashData (Encoding.UTF8.GetBytes cacheKey))
        try Directory.CreateDirectory "ShaderCache" |> ignore<DirectoryInfo>
        with exn -> Log.warn ("Failed to create ./ShaderCache directory due to: " + scstring exn)
        let cachePath = PathF.Combine ("ShaderCache", cacheHash + ".spv")
        if not (File.Exists cachePath) then
            use compiler = new Compiler ()
            let options = CompilerOptions (ShaderStage = shaderKind, OptimizationLevel = optimizationLevel, GeneratedDebug = generatedDebug)
            let result = compiler.Compile (shaderStr, shaderPath, options)
            if result.Status = CompilationStatus.Success then
                try File.WriteAllBytes (cachePath, result.Bytecode)
                with exn -> Log.warn ("Failed to save SPIR-V bytecode for shader '" + shaderPath + "' due to: " + scstring exn)
                Right result.Bytecode
            else Left ("Vulkan shader compilation failed due to:\n" + result.ErrorMessage)
        else Right (File.ReadAllBytes cachePath)

    /// Try to create a shader module from a GLSL file.
    /// TODO: create matching destroy fn and use that?
    let tryCreateShaderModuleFromGlsl shaderPath shaderKind =
        match tryCompileShader shaderPath shaderKind with
        | Right shader ->

            // NOTE: using a high level overload here to avoid questions about reinterpret casting and memory
            // alignment; see - https://vulkan-tutorial.com/Drawing_a_triangle/Graphics_pipeline_basics/Shader_modules#page_Creating-shader-modules
            let mutable shaderModule = Unchecked.defaultof<VkShaderModule>
            DeviceApi.vkCreateShaderModule (shader.AsSpan (), nullPtr, &shaderModule) |> check
            setObjectName VkObjectType.ShaderModule shaderModule.Handle (PathF.GetFileName shaderPath)
            Right shaderModule

        | Left msg -> Left msg

    /// Attempt to get the available vulkan present modes.
    let tryGetPresentModes device =
        match Surface_ with
        | SurfaceReady surface | SurfaceLost surface ->
            let mutable presentModeCount = 0u
            InstanceApi.vkGetPhysicalDeviceSurfacePresentModesKHR (device, surface, &&presentModeCount, NativePtr.nullPtr) |> check
            let presentModes = Array.zeroCreate<VkPresentModeKHR> (int presentModeCount)
            use presentModesPin = new ArrayPin<_> (presentModes)
            InstanceApi.vkGetPhysicalDeviceSurfacePresentModesKHR (device, surface, &&presentModeCount, presentModesPin.Pointer) |> check
            Some presentModes
        | SurfaceDestroyed -> None

    /// Record command to transition image layout.
    let recordTransitionLayout allLevels mipNumber layer layerCount imageAspect (oldLayout : ImageLayout) (newLayout : ImageLayout) vkImage commandBuffer =
    
        // mipNumber means total number of mips or the target mip depending on context
        let mipLevels = if allLevels then mipNumber else 1
        let mipLevel = if allLevels then 0 else mipNumber
    
        // transition layout
        let mutable barrier = VkImageMemoryBarrier ()
        barrier.srcAccessMask <- oldLayout.Access
        barrier.dstAccessMask <- newLayout.Access
        barrier.oldLayout <- oldLayout.VkImageLayout
        barrier.newLayout <- newLayout.VkImageLayout
        barrier.srcQueueFamilyIndex <- Vulkan.VK_QUEUE_FAMILY_IGNORED
        barrier.dstQueueFamilyIndex <- Vulkan.VK_QUEUE_FAMILY_IGNORED
        barrier.image <- vkImage
        barrier.subresourceRange <- makeSubresourceRange mipLevel mipLevels layer layerCount imageAspect
        DeviceApi.vkCmdPipelineBarrier
            (commandBuffer,
             oldLayout.PipelineStage,
             newLayout.PipelineStage,
             VkDependencyFlags.None,
             0u, nullPtr, 0u, nullPtr,
             1u, &&barrier)

    /// Create an image view.
    let createImageView name pixelFormat vkFormat mipLevel mipCount (layer : int) (layerCount : int) viewType imageAspect image =
        let mutable info = VkImageViewCreateInfo ()
        info.image <- image
        info.viewType <- viewType
        info.format <- vkFormat
        info.components <- makeComponentMapping pixelFormat
        info.subresourceRange <- makeSubresourceRange mipLevel mipCount layer layerCount imageAspect
        let mutable imageView = Unchecked.defaultof<VkImageView>
        DeviceApi.vkCreateImageView (&info, nullPtr, &imageView) |> check
        setObjectName VkObjectType.ImageView imageView.Handle name
        imageView

    /// Allocate an array of command buffers.
    let allocateCommandBuffers name count commandBufferLevel commandPool =
        let mutable info = VkCommandBufferAllocateInfo ()
        info.commandPool <- commandPool
        info.level <- commandBufferLevel
        info.commandBufferCount <- uint count
        let commandBuffers = Array.zeroCreate<VkCommandBuffer> count
        use commandBuffersPin = new ArrayPin<_> (commandBuffers)
        DeviceApi.vkAllocateCommandBuffers (&&info, commandBuffersPin.Pointer) |> check
        for commandBuffer in commandBuffers do
            setObjectName VkObjectType.CommandBuffer (uint64 commandBuffer.Handle) name
        commandBuffers

    /// Allocate a command buffer.
    let allocateCommandBuffer name commandBufferLevel commandPool =
        let commandBuffers = allocateCommandBuffers name 1 commandBufferLevel commandPool
        commandBuffers[0]

    /// Create a semaphore.
    /// TODO: create matching destroy fn and use that?
    let createSemaphore name =
        let info = VkSemaphoreCreateInfo ()
        let mutable semaphore = Unchecked.defaultof<VkSemaphore>
        DeviceApi.vkCreateSemaphore (&info, nullPtr, &semaphore) |> check
        setObjectName VkObjectType.Semaphore semaphore.Handle name
        semaphore

    /// Create a fence.
    /// TODO: create matching destroy fn and use that?
    let createFence name createSignaled =
        let info =
            if createSignaled then VkFenceCreateInfo (flags = VkFenceCreateFlags.Signaled)
            else VkFenceCreateInfo ()
        let mutable fence = Unchecked.defaultof<VkFence>
        DeviceApi.vkCreateFence (&info, nullPtr, &fence) |> check
        setObjectName VkObjectType.Fence fence.Handle name
        fence

    /// Create a transient command buffer.
    /// TODO: create matching destroy fn and use that?
    let createTransientCommandBuffer name commandPool =
        let commandBuffer = allocateCommandBuffer name VkCommandBufferLevel.Primary commandPool
        let mutable cbInfo = VkCommandBufferBeginInfo (flags = VkCommandBufferUsageFlags.OneTimeSubmit)
        DeviceApi.vkBeginCommandBuffer (commandBuffer, &&cbInfo) |> check
        commandBuffer

    /// Find a suitable memory type for a buffer or image.
    let findMemoryType typeFilter properties physicalDevice =

        // get memory types
        let mutable memProperties = Unchecked.defaultof<VkPhysicalDeviceMemoryProperties>
        InstanceApi.vkGetPhysicalDeviceMemoryProperties (physicalDevice, &memProperties)
        let memoryTypes = NativePtr.fixedBufferToArray<VkMemoryType> (int memProperties.memoryTypeCount) memProperties.memoryTypes

        // try find suitable memory type
        let mutable memoryTypeOpt = None
        for i in 0 .. dec memoryTypes.Length do
            match memoryTypeOpt with
            | None when typeFilter &&& (1u <<< i) <> 0u && memoryTypes[i].propertyFlags &&& properties = properties ->
                memoryTypeOpt <- Some (uint i)
            | Some _ | None -> ()

        // fin
        match memoryTypeOpt with
        | Some memoryType -> memoryType
        | None -> Log.fail "Failed to find suitable memory type!"

    /// Record command to copy buffer from the given byte offset to image.
    let recordCopyBufferToImage commandBuffer width height mipLevel layer (bufferOffset : uint64) vkBuffer vkImage =
        recordTransitionLayout false mipLevel layer 1 VkImageAspectFlags.Color Undefined TransferDst vkImage commandBuffer
        let mutable region = VkBufferImageCopy ()
        region.bufferOffset <- bufferOffset
        region.imageSubresource <- makeSubresourceLayers mipLevel layer VkImageAspectFlags.Color
        region.imageExtent <- VkExtent3D (width, height, 1)
        DeviceApi.vkCmdCopyBufferToImage
            (commandBuffer,
             vkBuffer,
             vkImage,
             TransferDst.VkImageLayout,
             1u, &&region)
        recordTransitionLayout false mipLevel layer 1 VkImageAspectFlags.Color TransferDst ColorAttachmentRead vkImage commandBuffer

    /// Record command to copy an image in the transfer source layout to a buffer at the given byte offset, making the
    /// copy visible to the host once the command buffer has finished executing.
    let recordCopyImageToBuffer commandBuffer width height mipLevel layer vkImage (bufferOffset : uint64) vkBuffer =
        let mutable region = VkBufferImageCopy ()
        region.bufferOffset <- bufferOffset
        region.imageSubresource <- makeSubresourceLayers mipLevel layer VkImageAspectFlags.Color
        region.imageExtent <- VkExtent3D (width, height, 1)
        DeviceApi.vkCmdCopyImageToBuffer (commandBuffer, vkImage, TransferSrc.VkImageLayout, vkBuffer, 1u, &&region)
        let mutable barrier = VkMemoryBarrier ()
        barrier.srcAccessMask <- VkAccessFlags.TransferWrite
        barrier.dstAccessMask <- VkAccessFlags.HostRead
        DeviceApi.vkCmdPipelineBarrier
            (commandBuffer,
             VkPipelineStageFlags.Transfer,
             VkPipelineStageFlags.Host,
             VkDependencyFlags.None,
             1u, &&barrier, 0u, nullPtr, 0u, nullPtr)

    /// Record command to copy buffer to a mip level of a 3d image.
    let recordCopyBufferToImage3d commandBuffer (width : int) (height : int) (depth : int) mipLevel vkBuffer vkImage =
        recordTransitionLayout false mipLevel 0 1 VkImageAspectFlags.Color Undefined TransferDst vkImage commandBuffer
        let mutable region = VkBufferImageCopy ()
        region.imageSubresource <- makeSubresourceLayers mipLevel 0 VkImageAspectFlags.Color
        region.imageExtent <- VkExtent3D (width, height, depth)
        DeviceApi.vkCmdCopyBufferToImage
            (commandBuffer,
             vkBuffer,
             vkImage,
             TransferDst.VkImageLayout,
             1u, &&region)
        recordTransitionLayout false mipLevel 0 1 VkImageAspectFlags.Color TransferDst ColorAttachmentRead vkImage commandBuffer

    /// Record commands to generate mipmaps.
    let recordGenerateMipmaps commandBuffer width height mipLevels layer vkImage =

        // use single barrier for all transfer operations
        let mutable barrier = VkImageMemoryBarrier ()
        barrier.srcQueueFamilyIndex <- Vulkan.VK_QUEUE_FAMILY_IGNORED
        barrier.dstQueueFamilyIndex <- Vulkan.VK_QUEUE_FAMILY_IGNORED
        barrier.image <- vkImage

        // transition mipmap images from undefined as they haven't been touched yet
        barrier.srcAccessMask <- Undefined.Access
        barrier.dstAccessMask <- TransferDst.Access
        barrier.oldLayout <- Undefined.VkImageLayout
        barrier.newLayout <- TransferDst.VkImageLayout
        barrier.subresourceRange <- makeSubresourceRange 1 (mipLevels - 1) layer 1 VkImageAspectFlags.Color
        DeviceApi.vkCmdPipelineBarrier
            (commandBuffer,
             Undefined.PipelineStage,
             TransferDst.PipelineStage,
             VkDependencyFlags.None,
             0u, nullPtr, 0u, nullPtr,
             1u, &&barrier)

        // transition original image separately as it's already set to shader read
        barrier.srcAccessMask <- ColorAttachmentRead.Access
        barrier.dstAccessMask <- TransferDst.Access
        barrier.oldLayout <- ColorAttachmentRead.VkImageLayout
        barrier.newLayout <- TransferDst.VkImageLayout
        barrier.subresourceRange.baseMipLevel <- 0u
        barrier.subresourceRange.levelCount <- 1u // only one level at a time from here on
        DeviceApi.vkCmdPipelineBarrier
            (commandBuffer,
             ColorAttachmentRead.PipelineStage,
             TransferDst.PipelineStage,
             VkDependencyFlags.None,
             0u, nullPtr, 0u, nullPtr,
             1u, &&barrier)

        // compute mipmap dimensions
        let mutable mipWidth = width
        let mutable mipHeight = height
        for i in 1 .. dec mipLevels do

            // transition layout of previous image to be copied from
            barrier.srcAccessMask <- TransferDst.Access
            barrier.dstAccessMask <- TransferSrc.Access
            barrier.oldLayout <- TransferDst.VkImageLayout
            barrier.newLayout <- TransferSrc.VkImageLayout
            barrier.subresourceRange.baseMipLevel <- uint (i - 1)
            DeviceApi.vkCmdPipelineBarrier
                (commandBuffer,
                 TransferDst.PipelineStage,
                 TransferSrc.PipelineStage,
                 VkDependencyFlags.None,
                 0u, nullPtr, 0u, nullPtr,
                 1u, &&barrier)

            // generate the next mipmap image from the previous one
            let nextWidth = if mipWidth > 1 then mipWidth / 2 else 1
            let nextHeight = if mipHeight > 1 then mipHeight / 2 else 1
            let mutable blit =
                makeBlit
                    false (i - 1) i layer layer
                    (VkRect2D (0, 0, uint mipWidth, uint mipHeight))
                    (VkRect2D (0, 0, uint nextWidth, uint nextHeight))
            DeviceApi.vkCmdBlitImage (commandBuffer, vkImage, TransferSrc.VkImageLayout, vkImage, TransferDst.VkImageLayout, 1u, &&blit, VkFilter.Linear)

            // transition layout of previous image to be read by shader
            barrier.srcAccessMask <- TransferSrc.Access
            barrier.dstAccessMask <- ColorAttachmentRead.Access
            barrier.oldLayout <- TransferSrc.VkImageLayout
            barrier.newLayout <- ColorAttachmentRead.VkImageLayout
            DeviceApi.vkCmdPipelineBarrier
                (commandBuffer,
                 TransferSrc.PipelineStage,
                 ColorAttachmentRead.PipelineStage,
                 VkDependencyFlags.None,
                 0u, nullPtr, 0u, nullPtr,
                 1u, &&barrier)

            // update mipmap dimensions
            mipWidth <- nextWidth
            mipHeight <- nextHeight

        // transition final mip image left unfinished by loop
        barrier.srcAccessMask <- TransferDst.Access
        barrier.dstAccessMask <- ColorAttachmentRead.Access
        barrier.oldLayout <- TransferDst.VkImageLayout
        barrier.newLayout <- ColorAttachmentRead.VkImageLayout
        barrier.subresourceRange.baseMipLevel <- uint (mipLevels - 1)
        DeviceApi.vkCmdPipelineBarrier
            (commandBuffer,
             TransferDst.PipelineStage,
             ColorAttachmentRead.PipelineStage,
             VkDependencyFlags.None,
             0u, nullPtr, 0u, nullPtr,
             1u, &&barrier)

    /// Infer that an asset with the given file path should be filtered in a 2D rendering context.
    let inferTextureFiltered2d filePath =
        let name = PathF.GetFileNameWithoutExtension filePath
        name.EndsWith "_f" ||
        name.EndsWith "Filtered"
        
    /// Infer that the texture at the given file path is a 3d texture, which is always uncompressed.
    let inferTexture3d filePath =
        let name = PathF.GetFileNameWithoutExtension filePath
        name.EndsWith "_v" ||
        name.EndsWith "Volume" ||
        name.EndsWith "3d" // works for "_3d" as well
        
    /// Infer whether the texture at the given file path may be compressed.
    let inferTextureCompressible filePath =
        if inferTexture3d filePath then
            false
        else
            match PathF.GetExtensionLower filePath with
            | ".dds" | ".ktx" -> true
            | _ -> false

    /// Infer the type of block compression that an asset with the given file path should utilize.
    let inferTextureCompression filePath =
        if inferTextureCompressible filePath then
            let name = PathF.GetFileNameWithoutExtension filePath
            if  name.EndsWith "_f" ||
                name.EndsWith "_hm" ||
                name.EndsWith "_b" ||
                name.EndsWith "_t" ||
                name.EndsWith "_l" ||
                name.EndsWith "_u" ||
                name.EndsWith "Face" ||
                name.EndsWith "HeightMap" ||
                name.EndsWith "Blend" ||
                name.EndsWith "Tint" ||
                name.EndsWith "Lut" ||
                name.EndsWith "Uncompressed" then Uncompressed
            elif
                name.EndsWith "_n" ||
                name.EndsWith "_normal" ||
                name.EndsWith "Normal" then NormalCompression
            else ColorCompression
        else Uncompressed

    /// Detect that a dds file uses a compressed representation.
    let detectTextureCompressionDds (dds : DdsFile) =
        let format = dds.header.ddsPixelFormat.DxgiFormat
        let formatStr = string format
        formatStr.StartsWith "DxgiFormatBc" ||
        formatStr.StartsWith "DxgiFormatAtc"

    /// Detect that a ktx file uses a compressed representation.
    let detectTextureCompressionKtx (ktx : KtxFile) =
        let format = ktx.header.GlInternalFormat
        let formatStr = string format
        formatStr.StartsWith "GlCompressed"

    /// Write the binary header of a ktx file.
    /// Implementation based on https://registry.khronos.org/KTX/specs/1.0/ktxspec.v1.html
    let writeKtxHeader (resolution : Vector2i) mipmapLevels compressed (writer : BinaryWriter) =
        writer.Write                            // ktx identifier
            [|0xABuy; 0x4Buy; 0x54uy; 0x58uy    //
              0x20uy; 0x31uy; 0x31uy; 0xBBuy    //
              0x0Duy; 0x0Auy; 0x1Auy; 0x0Auy|]  //
        writer.Write 0x04030201u                // endianness
        if compressed                           // glType
        then writer.Write 0x0000u               // (zero when compressed)
        else writer.Write 0x1401u               // OpenGL.Gl.UNSIGNED_BYTE
        writer.Write 1u                         // glTypeSize
        if compressed                           // glFormat
        then writer.Write 0x0000u               // (zero when compressed)
        else writer.Write 0x80E1u               // OpenGL.PixelFormat.Bgra
        if compressed                           // glInternalFormat
        then writer.Write 0x93B0u               // OpenGL.InternalFormat.CompressedRgbaAstc4x4
        else writer.Write 0x8058u               // OpenGL.InternalFormat.Rgba8
        if compressed                           // glBaseInternalFormat
        then writer.Write 0x1908u               // OpenGL.PixelFormat.Rgba (base format of the compressed format)
        else writer.Write 0x80E1u               // OpenGL.PixelFormat.Bgra (must equal glFormat when uncompressed)
        writer.Write (uint32 resolution.X)      // width
        writer.Write (uint32 resolution.Y)      // height
        writer.Write 0u                         // depth (zero for 2d textures)
        writer.Write 0u                         // array elements
        writer.Write 1u                         // faces
        writer.Write (uint32 mipmapLevels)      // mip levels
        writer.Write 0u                         // key-value data size

    /// Attempt to generate uncompressed astc bytes from a MagickImage.
    let tryGenerateUncompressedImage (image : MagickImage) =
        let pixelBytes = image.GetPixels().ToByteArray(PixelMapping.BGRA) // uncompressed images are BGRA
        let resolution = v2i (int image.Width) (int image.Height)
        Some (resolution, pixelBytes)

    /// Make a mipmap of a MagickImage at exactly the given resolution.
    let private makeMipmapImage (image : MagickImage) (width : uint) (height : uint) =
        let mip = image.Clone () :?> MagickImage
        mip.Resize (MagickGeometry (width, height, IgnoreAspectRatio = true)) // NOTE: exact size so it matches the ktx header.
        mip

    /// Attempt to generate uncompressed astc mipmap bytes from a MagickImage, continuing the chain down to 1x1 where
    /// each level halves (rounding down to no less than 1) each dimension of the level before it.
    let tryGenerateUncompressedMipmaps (image : MagickImage) =
        let mutable (width, height) = (image.Width, image.Height)
        let mipmapOpts =
            [while width > 1u || height > 1u do
                width <- max 1u (width / 2u)
                height <- max 1u (height / 2u)
                use mip = makeMipmapImage image width height
                tryGenerateUncompressedImage mip]
        match List.definitizePlus mipmapOpts with
        | (true, mipmaps) -> Some mipmaps
        | (false, _) -> None

    /// Attempt to compress a MagickImage to astc bytes.
    let tryCompressImage (image : MagickImage) =
    
        // attempt to configure astc encoder
        let pixelBytes = image.GetPixels().ToByteArray(PixelMapping.RGBA)
        let blockSize = 4u
        let mutable config = AstcencConfig ()
        let status = Astcenc.AstcencConfigInit (AstcencProfile.AstcencPrfLdr, blockSize, blockSize, 1u, Astcenc.AstcencPreMedium, Unchecked.defaultof<AstcencFlags>, &config)
        if status = AstcencError.AstcencSuccess then
    
            // attempt to initialize astc encoder
            let mutable context = AstcencContext ()
            let status = Astcenc.AstcencContextAlloc(ref config, 1u, &context)
            if status = AstcencError.AstcencSuccess then
    
                // attempt to compress astc image
                let mutable astcImage = AstcencImage (dimX = image.Width, dimY = image.Height, dimZ = 1u, dataType = AstcencType.AstcencTypeU8, data = [|pixelBytes|])
                let swizzle = AstcencSwizzle (r = AstcencSwz.AstcencSwzR, g = AstcencSwz.AstcencSwzG, b = AstcencSwz.AstcencSwzB, a = AstcencSwz.AstcencSwzA)
                let blockCountX = (uint image.Width + blockSize - 1u) / blockSize
                let blockCountY = (uint image.Height + blockSize - 1u) / blockSize
                let compressedLength = blockCountX * blockCountY * 16u
                let compressedData = Array.zeroCreate<byte> (int compressedLength)
                let status = Astcenc.AstcencCompressImage (context, &astcImage, swizzle, compressedData.AsSpan (), 0u)
                if status = AstcencError.AstcencSuccess
                then Some (v2i (int image.Width) (int image.Height), compressedData)
                else None
    
            // failure
            else None
    
        // failure
        else None

    /// Attempt to compress astc mipmap bytes from a MagickImage.
    let tryCompressMipmaps (image : MagickImage) =
        let mutable (width, height) = (image.Width, image.Height)
        let mipmapOpts =
            [while width >= 8u && height >= 8u do
                width <- width / 2u
                height <- height / 2u
                use mip = makeMipmapImage image width height
                tryCompressImage mip]
        match List.definitizePlus mipmapOpts with
        | (true, mipmaps) -> Some mipmaps
        | (false, _) -> None

    /// Attempt to format an uncompressed pfim image texture (non-mipmap).
    let tryFormatUncompressedPfimageTexture format height stride (data : byte array) =
        match format with
        | ImageFormat.Rgb24 ->
            let converted =
                [|let mutable y = 0
                  while y < height do
                    let mutable x = 0
                    while x < stride - 2 do
                        let i = x + stride * y
                        data[i]; data[i+1]; data[i+2]; 255uy
                        x <- x + 3
                    y <- inc y|]
            Some converted
        | ImageFormat.Rgba32 ->
            let converted =
                [|let mutable y = 0
                  while y < height do
                    let mutable x = 0
                    while x < stride - 3 do
                        let i = x + stride * y
                        data[i]; data[i+1]; data[i+2]; data[i+3]
                        x <- x + 4
                    y <- inc y|]
            Some converted
        | _ -> Log.info ("Unsupported image format '" + scstring format + "'."); None

    /// Format an uncompressed pfim image mipmap.
    let formatUncompressedPfimageMipmap format (mipmap : MipMapOffset) (data : byte array) =
        match format with
        | ImageFormat.Rgb24 ->
            let converted =
                [|let mutable y = 0
                  while y < mipmap.Height do
                    let mutable x = 0
                    while x < mipmap.Stride - 2 do
                        let i = x + mipmap.Stride * y + mipmap.DataOffset
                        data[i]; data[i+1]; data[i+2]; 255uy
                        x <- x + 3
                    y <- inc y|]
            (v2i mipmap.Width mipmap.Height, converted)
        | ImageFormat.Rgba32 ->
            let converted =
                [|let mutable y = 0
                  while y < mipmap.Height do
                    let mutable x = 0
                    while x < mipmap.Stride - 3 do
                        let i = x + mipmap.Stride * y + mipmap.DataOffset
                        data[i]; data[i+1]; data[i+2]; data[i+3]
                        x <- x + 4
                    y <- inc y|]
            (v2i mipmap.Width mipmap.Height, converted)
        | _ -> failwithumf ()

    /// Attempt to format an uncompressed pfim image.
    let tryFormatUncompressedPfimage minimal (image : IImage) =
        let minimal = minimal && image.MipMaps.Length >= 1 // NOTE: at least one mipmap is needed for minimal load.
        let data = image.Data // OPTIMIZATION: pulling all values out of image to avoid slow property calls.
        let format = image.Format
        let height = image.Height
        let stride = image.Stride
        let mipmaps = image.MipMaps
        let bytesOpt =
            if not minimal
            then tryFormatUncompressedPfimageTexture format height stride data
            else Some [||]
        match bytesOpt with
        | Some bytes ->
            let minimalMipmapIndex =
                if minimal
                then min (dec mipmaps.Length) (dec Constants.Render.TextureMinimalMipmapIndex)
                else 0
            let mipmapBytesArray =
                [|for i in minimalMipmapIndex .. dec mipmaps.Length do
                    formatUncompressedPfimageMipmap format mipmaps[i] data|]
            if minimal then
                let (minimalMipmapResolution, minimalMipmapBytes) = mipmapBytesArray[0]
                let remainingMipmapBytes = if minimalMipmapBytes.Length > 1 then Array.tail mipmapBytesArray else [||]
                Some (minimalMipmapResolution, minimalMipmapBytes, remainingMipmapBytes)
            else Some (v2i image.Width image.Height, bytes, mipmapBytesArray)
        | None -> None

    /// Format compressed pfim image data.
    let formatCompressedPfdds minimal (dds : Dds) =

        // compute mipmap properties per-axis so that non-square textures (such as color grade luts) are sized correctly
        let getMipmapSize (dims : Vector2i) = ((dims.X + 3) / 4) * ((dims.Y + 3) / 4) * 16
        let getMipmapDims (dims : Vector2i) = v2i (max 1 (dims.X / 2)) (max 1 (dims.Y / 2))
        let isMipmapValid (dims : Vector2i) = dims.X >= 4 && dims.Y >= 4 // NOTE: mipmaps smaller than a block aren't valid when compressed.

        // count valid mipmaps beyond the base image (header mipmap count includes the base image)
        let mipmapCount = int dds.Header.MipMapCount
        let mipmapValidCount =
            let mutable dims = v2i dds.Width dds.Height
            let mutable count = 0
            for _ in 1 .. dec mipmapCount do
                dims <- getMipmapDims dims
                if isMipmapValid dims then count <- inc count
            count

        // determine minimal load, which requires a valid mipmap at the minimal mipmap index
        let minimalMipmapIndex = max 1 Constants.Render.TextureMinimalMipmapIndex
        let minimal = minimal && mipmapValidCount >= minimalMipmapIndex
        let mutable dims = v2i dds.Width dds.Height
        let mutable size = getMipmapSize dims
        let mutable index = 0
        let bytes =
            if not minimal
            then dds.Data.AsSpan(index, size).ToArray()
            else [||]
        let mipmapIndexStart = if minimal then minimalMipmapIndex else 1
        let mipmapBytesArray =
            [|for i in 1 .. dec mipmapCount do
                index <- index + size
                dims <- getMipmapDims dims
                size <- getMipmapSize dims
                if i >= mipmapIndexStart && isMipmapValid dims then
                    (dims, dds.Data.AsSpan(index, size).ToArray())|]
        if minimal then
            let (minimalMipmapResolution, minimalMipmapBytes) = mipmapBytesArray[0]
            let remainingMipmapBytes = if minimalMipmapBytes.Length > 1 then Array.tail mipmapBytesArray else [||]
            (minimalMipmapResolution, minimalMipmapBytes, remainingMipmapBytes)
        else (v2i dds.Width dds.Height, bytes, mipmapBytesArray)
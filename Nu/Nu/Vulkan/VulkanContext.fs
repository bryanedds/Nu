// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Diagnostics
open System.Runtime.InteropServices
open System.Collections.Generic
open System.Reflection
open System.Runtime.CompilerServices
open FSharp.NativeInterop
open SDL
open Vortice.Vulkan
open Prime
open Nu

/// A representation of a physical device and associated information.
type PhysicalDevice =
    { VkPhysicalDevice : VkPhysicalDevice
      Properties : VkPhysicalDeviceProperties
      Features : VkPhysicalDeviceFeatures
      Extensions : VkExtensionProperties array
      SurfaceCapabilities : VkSurfaceCapabilitiesKHR // NOTE: keeping this here in case we want to use it for device selection.
      SurfaceFormats : VkSurfaceFormatKHR array
      GraphicsQueueFamily : uint
      PresentQueueFamily : uint
      GraphicsQueueCount : uint }

    /// Supports anisotropy.
    member this.SupportsAnisotropy =
        this.Features.samplerAnisotropy = VkBool32.True

    /// Supports cube map array textures.
    member this.SupportsImageCubeArray =
        this.Features.imageCubeArray = VkBool32.True

    /// Supports independent blending of color attachments.
    member this.SupportsIndependentBlend =
        this.Features.independentBlend = VkBool32.True

    /// Get properties.
    static member private getProperties vkPhysicalDevice =
        let mutable properties = Unchecked.defaultof<VkPhysicalDeviceProperties>
        InstanceApi.vkGetPhysicalDeviceProperties (vkPhysicalDevice, &properties)
        properties

    /// Get features.
    static member private getFeatures vkPhysicalDevice =
        let mutable features = Unchecked.defaultof<VkPhysicalDeviceFeatures>
        InstanceApi.vkGetPhysicalDeviceFeatures (vkPhysicalDevice, &features)
        features

    /// Get available extensions.
    static member private getExtensions vkPhysicalDevice =
        let mutable extensionCount = 0u
        InstanceApi.vkEnumerateDeviceExtensionProperties (vkPhysicalDevice, nullPtr, &&extensionCount, nullPtr) |> Hl.check
        let extensions = Array.zeroCreate<VkExtensionProperties> (int extensionCount)
        use extensionsPin = new ArrayPin<_> (extensions)
        InstanceApi.vkEnumerateDeviceExtensionProperties (vkPhysicalDevice, nullPtr, &&extensionCount, extensionsPin.Pointer) |> Hl.check
        extensions

    /// Attempt to get available surface formats.
    static member private tryGetSurfaceFormats vkPhysicalDevice =
        match Hl.Surface with
        | SurfaceReady surface | SurfaceLost surface ->
            let mutable formatCount = 0u
            InstanceApi.vkGetPhysicalDeviceSurfaceFormatsKHR (vkPhysicalDevice, surface, &&formatCount, nullPtr) |> Hl.check
            let formats = Array.zeroCreate<VkSurfaceFormatKHR> (int formatCount)
            use formatsPin = new ArrayPin<_> (formats)
            InstanceApi.vkGetPhysicalDeviceSurfaceFormatsKHR (vkPhysicalDevice, surface, &&formatCount, formatsPin.Pointer) |> Hl.check
            Some formats
        | SurfaceDestroyed -> None

    /// Attempt to get surface capabilities.
    static member private tryGetSurfaceCapabilities vkPhysicalDevice =
        match Hl.Surface with
        | SurfaceReady surface | SurfaceLost surface ->
            let mutable capabilities = Unchecked.defaultof<VkSurfaceCapabilitiesKHR>
            InstanceApi.vkGetPhysicalDeviceSurfaceCapabilitiesKHR (vkPhysicalDevice, surface, &capabilities) |> Hl.check
            Some capabilities
        | SurfaceDestroyed -> None

    /// Attempt to get the queue families.
    static member private tryGetQueueFamilies vkPhysicalDevice =
        
        // get queue families' properties
        let mutable queueFamilyCount = 0u
        InstanceApi.vkGetPhysicalDeviceQueueFamilyProperties (vkPhysicalDevice, &&queueFamilyCount, nullPtr)
        let queueFamilyProps = Array.zeroCreate<VkQueueFamilyProperties> (int queueFamilyCount)
        use queueFamilyPropsPin = new ArrayPin<_> (queueFamilyProps)
        InstanceApi.vkGetPhysicalDeviceQueueFamilyProperties (vkPhysicalDevice, &&queueFamilyCount, queueFamilyPropsPin.Pointer)

        // NOTE: it is *essential* to use the *first* compatible queue families in the array, *not* the last, as per
        // the tutorial and vortice vulkan sample. This was discovered this by accident because the queue families on
        // my AMD behaved exactly the same as the queue families on this one:
        // https://computergraphics.stackexchange.com/questions/9707/queue-from-a-family-queue-that-supports-presentation-doesnt-work-vulkan
        // General Lesson: trust level for vendors is too low for deviation from common practices to be advisable.
        let mutable graphicsQueueFamilyOpt = None
        let mutable presentQueueFamilyOpt = None
        for i in 0 .. dec queueFamilyProps.Length do

            // try get graphics queue family
            // NOTE: for reason noted above, do not attempt to derive transfer queue from seperate family.
            match graphicsQueueFamilyOpt with
            | None ->
                let props = queueFamilyProps[i]
                if props.queueFlags &&& VkQueueFlags.Graphics <> VkQueueFlags.None then
                    graphicsQueueFamilyOpt <- Some (uint i, props.queueCount)
            | Some _ -> ()

            // try get present queue family
            match presentQueueFamilyOpt with
            | None ->
                match Hl.Surface with
                | SurfaceReady surface | SurfaceLost surface ->
                    let mutable presentSupport = VkBool32.False
                    InstanceApi.vkGetPhysicalDeviceSurfaceSupportKHR (vkPhysicalDevice, uint i, surface, &presentSupport) |> Hl.check
                    if presentSupport = VkBool32.True then
                        presentQueueFamilyOpt <- Some (uint i)
                | SurfaceDestroyed -> ()
            | Some _ -> ()

        // fin
        (graphicsQueueFamilyOpt, presentQueueFamilyOpt)

    /// Attempt to construct a PhysicalDevice representation.
    static member tryMake vkPhysicalDevice =
        let properties = PhysicalDevice.getProperties vkPhysicalDevice
        let features = PhysicalDevice.getFeatures vkPhysicalDevice
        let extensions = PhysicalDevice.getExtensions vkPhysicalDevice
        match PhysicalDevice.tryGetSurfaceFormats vkPhysicalDevice with
        | Some surfaceFormats ->
            match PhysicalDevice.tryGetSurfaceCapabilities vkPhysicalDevice with
            | Some surfaceCapabilities ->
                match PhysicalDevice.tryGetQueueFamilies vkPhysicalDevice with
                | (Some (graphicsQueueFamily, graphicsQueueCount), Some presentQueueFamily) ->
                    let physicalDevice =
                        { VkPhysicalDevice = vkPhysicalDevice
                          Properties = properties
                          Features = features
                          Extensions = extensions
                          SurfaceCapabilities = surfaceCapabilities
                          SurfaceFormats = surfaceFormats
                          GraphicsQueueFamily = graphicsQueueFamily
                          PresentQueueFamily = presentQueueFamily
                          GraphicsQueueCount = graphicsQueueCount }
                    Some physicalDevice
                | (_, _) -> None
            | None -> None
        | None -> None

/// A wrapper for a vulkan swapchain and its assets.
type SwapchainWrapper =
    { VkSwapchain : VkSwapchainKHR
      Images : VkImage array
      ImageViews : VkImageView array
      SwapExtent : VkExtent2D }

    /// Get swapchain images.
    static member private getSwapchainImages vkSwapchain =
        let mutable imageCount = 0u
        DeviceApi.vkGetSwapchainImagesKHR (vkSwapchain, &&imageCount, nullPtr) |> Hl.check
        if imageCount > uint Constants.Vulkan.SwapchainImageMax then Log.warn "Swapchain image count greater than the conservative estimate in Constants.Vulkan.SwapchainImageMax."
        let images = Array.zeroCreate<VkImage> (int imageCount)
        use imagesPin = new ArrayPin<_> (images)
        DeviceApi.vkGetSwapchainImagesKHR (vkSwapchain, &&imageCount, imagesPin.Pointer) |> Hl.check
        images

    /// Create the image views.
    static member private createImageViews format (images : VkImage array) =
        let imageViews = Array.zeroCreate<VkImageView> images.Length
        for i in 0 .. dec imageViews.Length do
            Hl.setObjectName VkObjectType.Image images[i].Handle ("Swapchain Image " + string i)
            imageViews[i] <- Hl.createImageView ("Swapchain Image View " + string i) Rgba format 0 1 0 1 VkImageViewType.Image2D VkImageAspectFlags.Color images[i]
        imageViews

    /// Attempt to create a swapchain wrapper.
    static member tryCreate surfaceFormat physicalDevice =
        match Hl.tryCreateVkSwapchain surfaceFormat physicalDevice.GraphicsQueueFamily physicalDevice.PresentQueueFamily physicalDevice.VkPhysicalDevice with
        | Some (vkSwapchain, surfaceExtent) ->
            let images = SwapchainWrapper.getSwapchainImages vkSwapchain
            let imageViews = SwapchainWrapper.createImageViews surfaceFormat.format images
            let swapchainWrapper =
                { VkSwapchain = vkSwapchain
                  Images = images
                  ImageViews = imageViews
                  SwapExtent = surfaceExtent }
            Some swapchainWrapper
        | None -> None

    /// Destroy a swapchain wrapper.
    static member destroy swapchainWrapper =
        for i in 0 .. dec swapchainWrapper.ImageViews.Length do DeviceApi.vkDestroyImageView (swapchainWrapper.ImageViews[i], nullPtr)
        DeviceApi.vkDestroySwapchainKHR (swapchainWrapper.VkSwapchain, nullPtr)

/// A swapchain and its assets that may be refreshed for a different screen size.
type Swapchain =
    private
        { mutable SwapchainWrapperOpt_ : SwapchainWrapper option
          SurfaceFormat_ : VkSurfaceFormatKHR
          Window_ : SDL_Window nativeptr }

    /// The underlying vulkan swapchain when available.
    member this.SwapchainWrapperOpt =
        this.SwapchainWrapperOpt_

    /// Attempt to recreate the current vulkan surface and ensure swapchain validity.
    static member tryRecreateSurfaceAndEnsureSwapchainWrapper tryCreateVkSurface physicalDevice (swapchain : Swapchain) instance =
        match swapchain.SwapchainWrapperOpt_ with
        | Some swapchainWrapper ->
            SwapchainWrapper.destroy swapchainWrapper
            swapchain.SwapchainWrapperOpt_ <- None
        | None -> ()
        Hl.tryRecreateSurface tryCreateVkSurface swapchain.Window_ instance
        swapchain.SwapchainWrapperOpt_ <- SwapchainWrapper.tryCreate swapchain.SurfaceFormat_ physicalDevice

    /// Create a Swapchain.
    static member create surfaceFormat physicalDevice window =
        { SwapchainWrapperOpt_ = SwapchainWrapper.tryCreate surfaceFormat physicalDevice
          SurfaceFormat_ = surfaceFormat
          Window_ = window }

    /// Destroy a Swapchain.
    static member destroy swapchain =
        match swapchain.SwapchainWrapperOpt_ with
        | Some swapchainWrapper ->
            SwapchainWrapper.destroy swapchainWrapper
            swapchain.SwapchainWrapperOpt_ <- None
        | None -> ()

/// A command queue that internally synchronizes use across multiple threads.
type [<ReferenceEquality>] ConcurrentCommandQueue =
    private
        { VkQueueLock_ : obj
          VkQueue_ : VkQueue }

    /// Perform an arbitrary operation on the internal vulkan queue.
    static member withLock<'a> queue (op : VkQueue -> 'a) : 'a =
        lock queue.VkQueueLock_ (fun () -> op queue.VkQueue_)

    /// Wait for Queue to finish execution.
    static member waitIdle queue =
        ConcurrentCommandQueue.withLock queue $ fun vkQueue ->
            DeviceApi.vkQueueWaitIdle vkQueue |> Hl.check

    /// Transiently run and then free the given command buffer. Command pool and finish fence must NOT be shared
    /// between threads!
    static member runTransient commandBuffer commandPool finishFence (commandQueue : ConcurrentCommandQueue) =

        // end command buffer
        DeviceApi.vkEndCommandBuffer commandBuffer |> Hl.check

        // lock to get access to vulkan queue then submit commands
        // NOTE: the lock isn't held while waiting so that other threads can submit to the queue in the meantime.
        ConcurrentCommandQueue.withLock commandQueue $ fun vkQueue ->
            let mutable commandBuffer = commandBuffer
            let mutable info = VkSubmitInfo ()
            info.commandBufferCount <- 1u
            info.pCommandBuffers <- &&commandBuffer
            Hl.insertQueueDebugLabel "Transient Submit" vkQueue
            DeviceApi.vkQueueSubmit (vkQueue, 1u, &&info, finishFence) |> Hl.check

        // wait for run to finish
        // NOTE: on Android on my A17, we have to put vkWaitForFences in a loop because it will return before the
        // given timeout with a VkResult.Timeout result (which I'm not sure is standard-conformant).
        let mutable finishFence = finishFence
        let mutable waiting = true
        while waiting do
            let result = DeviceApi.vkWaitForFences (1u, &&finishFence, true, UInt64.MaxValue)
            if result <> VkResult.Timeout then
                waiting <- false
                Hl.check result
        DeviceApi.vkResetFences (1u, &&finishFence) |> Hl.check

        // free command buffer
        let mutable commandBuffer = commandBuffer
        DeviceApi.vkFreeCommandBuffers (commandPool, 1u, &&commandBuffer)

    /// Create a ConcurrentCommandQueue.
    static member create name queueFamilyIndex queueIndex =
        let mutable vkQueue = Unchecked.defaultof<VkQueue>
        DeviceApi.vkGetDeviceQueue (queueFamilyIndex, queueIndex, &vkQueue)
        Hl.setObjectName VkObjectType.Queue (uint64 vkQueue.Handle) name
        { VkQueueLock_ = obj (); VkQueue_ = vkQueue }

/// Exposes the vulkan handles that must be globally accessible within the renderer.
/// TODO: P1: group fields / properties by role rather than type.
type [<ReferenceEquality>] VulkanContext =
    private
        { Instance_ : VkInstance
          DebugMessengerOpt_ : VkDebugUtilsMessengerEXT option
          TryCreateVkSurface_ : SDL_Window nativeptr -> VkInstance -> VkSurfaceKHR option
          PhysicalDevice_ : PhysicalDevice
          Device_ : VkDevice
          VmaAllocator_ : VmaAllocator
          Swapchain_ : Swapchain
          RenderCommandPool_ : VkCommandPool
          TransientCommandPool_ : VkCommandPool
          TextureCommandPool_ : VkCommandPool
          RenderCommandBuffers_ : VkCommandBuffer List array
          mutable RenderCommandBuffersCursor_ : int
          RenderQueue_ : ConcurrentCommandQueue
          PresentQueue_ : ConcurrentCommandQueue
          TextureQueue_ : ConcurrentCommandQueue
          SwapchainImageSemaphores_ : VkSemaphore array
          RenderSemaphores_ : VkSemaphore array
          RenderFences_ : VkFence array
          TransientFence_ : VkFence
          TextureFence_ : VkFence
          RenderTimestampPools_ : VkQueryPool array // per frame in flight, empty when render timing is unavailable
          RenderTimestampPeriod_ : single // nanoseconds per timestamp tick
          RenderTimestampCounts_ : int array // timestamps written per frame in flight
          RenderTimings_ : struct (string * int * TimeSpan * int * int) List array // name, depth, cpu time, gpu timestamps
          RenderTimingsOpen_ : struct (string * int64 * int) Stack // name, cpu and gpu start of those not ended
          mutable FrameAbandoned_ : bool }

    /// The physical device.
    member this.PhysicalDevice = this.PhysicalDevice_

    /// Anisotropy supported.
    member this.AnisotropySupported = this.PhysicalDevice_.SupportsAnisotropy

    /// Maximum anisotropy.
    member this.MaxAnisotropy = this.PhysicalDevice_.Properties.limits.maxSamplerAnisotropy

    /// The vulkan instance API. Provided for use from user lambda callbacks.
    member this.InstanceApi = InstanceApi

    /// The vulkan device API. Provided for use from user lambda callbacks.
    member this.DeviceApi = DeviceApi

    /// The VMA allocator.
    member this.VmaAllocator = this.VmaAllocator_

    /// The command pool for transient command buffers.
    member this.TransientCommandPool = this.TransientCommandPool_

    /// The command pool for texture command buffers.
    member this.TextureCommandPool = this.TextureCommandPool_
    
    /// The current render command buffer.
    member this.RenderCommandBuffer = this.RenderCommandBuffers_[Hl.FrameIndex][this.RenderCommandBuffersCursor_]

    /// The render command queue.
    member this.RenderQueue = this.RenderQueue_

    /// The current render semaphore.
    member this.RenderSemaphore = this.RenderSemaphores_[int Hl.ImageIndex]

    /// The texture command queue.
    member this.TextureQueue = this.TextureQueue_
    
    /// The transient fence.
    member this.TransientFence = this.TransientFence_

    /// The texture fence.
    member this.TextureFence = this.TextureFence_

#nowarn 202
    [<UnmanagedCallersOnly (CallConvs = [|typeof<System.Runtime.CompilerServices.CallConvCdecl>|])>]
#warnon 202
    static member private debugCallback
        (messageSeverity : VkDebugUtilsMessageSeverityFlagsEXT)
        (messageType : VkDebugUtilsMessageTypeFlagsEXT)
        (pCallbackData : nativeint)
        (pUserData : nativeint) : uint32 =

        // get callback data
        let callbackData = NativePtr.toByRef (NativePtr.ofNativeInt<VkDebugUtilsMessengerCallbackDataEXT> pCallbackData)
        let message = NativePtr.unmanagedToString callbackData.pMessage

        // determine when to log
        let shouldLog =
            if messageType = VkDebugUtilsMessageTypeFlagsEXT.Performance
            then messageSeverity > VkDebugUtilsMessageSeverityFlagsEXT.Warning
            else messageSeverity > VkDebugUtilsMessageSeverityFlagsEXT.Info

        // construct log header
        if shouldLog then
            match messageSeverity with
            | VkDebugUtilsMessageSeverityFlagsEXT.Verbose -> Log.info message
            | VkDebugUtilsMessageSeverityFlagsEXT.Info -> Log.info message
            | VkDebugUtilsMessageSeverityFlagsEXT.Warning -> Log.warn message
            | VkDebugUtilsMessageSeverityFlagsEXT.Error -> Log.warn message
            | _ -> Log.info message

        // finish passively
        ignore pUserData
        0u

    static member private makeDebugMessengerInfo () =
        let mutable info = VkDebugUtilsMessengerCreateInfoEXT ()
        info.sType <- VkStructureType.DebugUtilsMessengerCreateInfoEXT
        info.messageSeverity <-
            VkDebugUtilsMessageSeverityFlagsEXT.Verbose |||
            VkDebugUtilsMessageSeverityFlagsEXT.Info |||
            VkDebugUtilsMessageSeverityFlagsEXT.Warning |||
            VkDebugUtilsMessageSeverityFlagsEXT.Error
        info.messageType <-
            VkDebugUtilsMessageTypeFlagsEXT.General |||
            VkDebugUtilsMessageTypeFlagsEXT.Validation |||
            VkDebugUtilsMessageTypeFlagsEXT.Performance
        let debugCallbackMethod = typeof<VulkanContext>.GetMethod(nameof VulkanContext.debugCallback, BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic).MethodHandle
        let callbackPointer = debugCallbackMethod.GetFunctionPointer () // requires UnmanagedCallersOnly on the function! See https://learn.microsoft.com/en-us/dotnet/api/system.runtimemethodhandle.getfunctionpointer#remarks
        let offset = Marshal.OffsetOf<VkDebugUtilsMessengerCreateInfoEXT> (nameof info.pfnUserCallback)
        let fieldRef = NativePtr.ofNativeInt<byte> (NativePtr.toNativeInt &&info + offset)
        Unsafe.WriteUnaligned (NativePtr.toByRef<byte> fieldRef, callbackPointer) // TODO: P1: report this F# compiler bug that allows direct assignment to compile without error but causes a crash at runtime.
        info.pUserData <- NativePtr.toVoidPtr NativePtr.nullPtr<byte>
        info

    /// Create the Vulkan instance.
    static member private createVulkanInstance debugInfo =

        // get available instance layers
        let mutable layerCount = 0u
        Vulkan.vkEnumerateInstanceLayerProperties (&&layerCount, nullPtr) |> Hl.check
        let layers = Array.zeroCreate<VkLayerProperties> (int layerCount)
        use layersPin = new ArrayPin<_> (layers)
        Vulkan.vkEnumerateInstanceLayerProperties (&&layerCount, layersPin.Pointer) |> Hl.check

        // check whether validation layer exists
        // TODO: try to automatically prevent validation from interfering with Nsight, starting with
        // VK_VALIDATION_FEATURE_DISABLE_UNIQUE_HANDLES_EXT.
        let validationLayerName = "VK_LAYER_KHRONOS_validation"
        let validationLayerExists = Array.exists (fun layer -> Hl.getLayerName layer = validationLayerName) layers
        if Constants.Render.RenderDebug && not validationLayerExists then
            Log.info (validationLayerName + " is not available. The Vulkan SDK must be installed to enable validation.")

        // attempt to use validation layer when desired
        let validationLayersActivated = Constants.Render.RenderDebug && validationLayerExists
        use layerWrap = new StringArrayWrap ([|validationLayerName|]) // must remain in scope until vkCreateInstance

        // get vulkan extensions
        let mutable vkExtensionCount = 0u
        let vkExtensions = SDL3.SDL_Vulkan_GetInstanceExtensions &&vkExtensionCount
        let vkExtensionCountInt = int vkExtensionCount
        if NativePtr.isNullPtr vkExtensions then Log.fail (SDL3.SDL_GetError ())

        // get available instance extensions
        let mutable availableExtensionCount = 0u
        Vulkan.vkEnumerateInstanceExtensionProperties (nullPtr, &&availableExtensionCount, nullPtr) |> Hl.check
        let availableExtensionProps = Array.zeroCreate<VkExtensionProperties> (int availableExtensionCount)
        use availableExtensionPropsPin = new ArrayPin<_> (availableExtensionProps)
        Vulkan.vkEnumerateInstanceExtensionProperties (nullPtr, &&availableExtensionCount, availableExtensionPropsPin.Pointer) |> Hl.check
        let availableExtensions = Array.map Hl.getExtensionName availableExtensionProps

        // choose extensions, enabling debug utils for validation and for debugging and profiling tools under render
        // debugging
        let debugUtilsName = NativePtr.spanToString Vulkan.VK_EXT_DEBUG_UTILS_EXTENSION_NAME
        let debugUtilsEnabled =
            validationLayersActivated ||
            Constants.Render.RenderDebug && Array.contains debugUtilsName availableExtensions
        use debugUtilsWrap = new StringWrap (debugUtilsName)
        let extensions =
            Array.init
                (vkExtensionCountInt + if debugUtilsEnabled then 1 else 0)
                (fun i -> if i < vkExtensionCountInt then NativePtr.get vkExtensions i else debugUtilsWrap.Pointer)

        // check for portability enumeration extension - using MoltenVK in place of Vulkan loader won't support it (on iOS Simulator),
        // while using MoltenVK from Vulkan loader (on iOS device / macOS) requires it
        let portabilityEnumeration = NativePtr.spanToString Vulkan.VK_KHR_PORTABILITY_ENUMERATION_EXTENSION_NAME
        use portabilityWrap = new StringWrap (portabilityEnumeration)
        let portabilityEnumerationAvailable = Array.contains portabilityEnumeration availableExtensions
        let extensions =
            if Constants.Vulkan.MoltenVk && portabilityEnumerationAvailable
            then Array.append extensions [|portabilityWrap.Pointer|]
            else extensions
        use extensionsPin = new ArrayPin<_> (extensions)

        // configure app info, naming the app and engine for debugging and profiling tools as well as drivers
        let appName = match Assembly.GetEntryAssembly () with null -> "Nu" | assembly -> assembly.GetName().Name
        use appNameWrap = new StringWrap (appName)
        use engineNameWrap = new StringWrap ("Nu")
        let mutable appInfo = VkApplicationInfo ()
        appInfo.pApplicationName <- appNameWrap.Pointer
        appInfo.pEngineName <- engineNameWrap.Pointer
        appInfo.apiVersion <- VkVersion.Version_1_3 // NOTE: this is the _max_ Vulkan version, not the _required_ version.

        // create instance
        let mutable instanceInfo = VkInstanceCreateInfo ()
        instanceInfo.pApplicationInfo <- &&appInfo
        instanceInfo.enabledExtensionCount <- uint extensions.Length
        instanceInfo.ppEnabledExtensionNames <- extensionsPin.Pointer
        if Constants.Vulkan.MoltenVk && portabilityEnumerationAvailable then
            instanceInfo.flags <- VkInstanceCreateFlags.EnumeratePortabilityKHR
        if validationLayersActivated then
            let mutable debugInfo = debugInfo
            instanceInfo.pNext <- asVoidPtr &debugInfo
            instanceInfo.enabledLayerCount <- 1u
            instanceInfo.ppEnabledLayerNames <- layerWrap.Pointer
        let mutable instance = Unchecked.defaultof<VkInstance>
        Vulkan.vkCreateInstance (&instanceInfo, nullPtr, &instance) |> Hl.check
        SetInstanceApi (Vulkan.GetApi instance)
        Hl.DebugUtilsEnabled_ <- debugUtilsEnabled
        (validationLayersActivated, instance)

    /// Create the debug messenger when validation layers are activated.
    /// TODO: try separate this from validation status, same for create instance debug.
    static member private tryCreateDebugMessenger validationLayersActivated info =
        if validationLayersActivated then
            let mutable debugMessenger = Unchecked.defaultof<VkDebugUtilsMessengerEXT>
            InstanceApi.vkCreateDebugUtilsMessengerEXT (&info, nullPtr, &debugMessenger) |> Hl.check
            Some debugMessenger
        else None

    /// Select compatible physical device when available.
    static member private trySelectPhysicalDevice () =

        // compatibility criteria: device must support essential rendering components, texture compression, cube map
        // arrays (for point light shadow maps), independent blending (for forward rendering) and at least Vulkan 1.3
        let isCompatible physicalDevice =
            let swapchainExtensionName = NativePtr.spanToString Vulkan.VK_KHR_SWAPCHAIN_EXTENSION_NAME
            let swapchainSupported = Array.exists (fun ext -> Hl.getExtensionName ext = swapchainExtensionName) physicalDevice.Extensions
            swapchainSupported &&
            physicalDevice.SurfaceFormats.Length > 0 &&
            physicalDevice.Properties.apiVersion >= VkVersion.Version_1_3 &&
            physicalDevice.SupportsImageCubeArray &&
            physicalDevice.SupportsIndependentBlend &&
            match Constants.Render.TextureBlockCompression with
            | BcCompression -> physicalDevice.Features.textureCompressionBC
            | AstcCompression -> physicalDevice.Features.textureCompressionASTC_LDR

        // preferability criteria: device ought to be discrete
        let isPreferable physicalDevice =
            physicalDevice.Properties.deviceType = VkPhysicalDeviceType.DiscreteGpu

        // log device selection process
        Log.info "Selecting Vulkan Device..."

        // get available physical devices
        let mutable deviceCount = 0u
        InstanceApi.vkEnumeratePhysicalDevices &deviceCount |> Hl.check
        let devices = Array.zeroCreate<VkPhysicalDevice> (int deviceCount)
        use devicesPin = new ArrayPin<_> (devices)
        InstanceApi.vkEnumeratePhysicalDevices (&&deviceCount, devicesPin.Pointer) |> Hl.check

        // gather devices together with relevant data for selection
        let candidates =
            [for i in 0 .. dec devices.Length do
                match PhysicalDevice.tryMake devices[i] with
                | Some physicalDevice -> physicalDevice
                | None -> ()]

        // filter and order candidates according to criteria
        let candidatesFiltered = List.filter isCompatible candidates
        let (fstChoice, sndChoice) = List.partition isPreferable candidatesFiltered
        let candidatesFilteredAndOrdered = List.append fstChoice sndChoice

        // attempt to select the most preferable compatible device
        let physicalDeviceOpt =

            // return the first along with its data
            if candidatesFilteredAndOrdered.Length > 0 then

                // select physical device
                let physicalDevice = List.head candidatesFilteredAndOrdered

                // log device information
                let properties = physicalDevice.Properties
                let deviceName = NativePtr.unmanagedToString &&properties.deviceName.FixedElementField
                Log.info (sprintf "Selected Vulkan Device %s, Driver v%u.%u.%u(%u)" deviceName properties.apiVersion.Major properties.apiVersion.Minor properties.apiVersion.Patch properties.apiVersion.Variant)
                if not physicalDevice.SupportsAnisotropy then Log.warn "Graphics device does not support anisotropy."

                // return physical device
                Some physicalDevice

            // otherwise error
            else Log.error "Could not find a suitable Vulkan Device."; None

        // fin
        physicalDeviceOpt

    /// Create the logical device.
    static member private createLogicalDevice instance (physicalDevice : PhysicalDevice) =

        // configure MoltenVK features
        let portabilitySubsetExtensionName = NativePtr.spanToString Vulkan.VK_KHR_PORTABILITY_SUBSET_EXTENSION_NAME
        let portabilitySubsetAvailable =
            Array.exists (fun ext -> Hl.getExtensionName ext = portabilitySubsetExtensionName) physicalDevice.Extensions
        let mutable portabilityFeatures = VkPhysicalDevicePortabilitySubsetFeaturesKHR ()
        portabilityFeatures.imageViewFormatSwizzle <- true

        // configure Vulkan 1.3 features
        let mutable vulkan13 = VkPhysicalDeviceVulkan13Features ()
        vulkan13.dynamicRendering <- true
        if Constants.Vulkan.MoltenVk && portabilitySubsetAvailable then vulkan13.pNext <- asVoidPtr &portabilityFeatures

        // queue create infos
        let mutable queuePriority = 1.0f
        let queueCreateInfosList = List ()
        let mutable qInfo = VkDeviceQueueCreateInfo ()
        qInfo.queueFamilyIndex <- physicalDevice.GraphicsQueueFamily
        qInfo.queueCount <- min 2u physicalDevice.GraphicsQueueCount
        qInfo.pQueuePriorities <- &&queuePriority
        queueCreateInfosList.Add qInfo
        if physicalDevice.GraphicsQueueFamily <> physicalDevice.PresentQueueFamily then
            let mutable qInfo = VkDeviceQueueCreateInfo ()
            qInfo.queueFamilyIndex <- physicalDevice.PresentQueueFamily
            qInfo.queueCount <- 1u
            qInfo.pQueuePriorities <- &&queuePriority
            queueCreateInfosList.Add qInfo
        let queueCreateInfos = queueCreateInfosList.ToArray ()
        use queueCreateInfosPin = new ArrayPin<_> (queueCreateInfos)

        // get swapchain extension
        let swapchainExtensionName = NativePtr.spanToString Vulkan.VK_KHR_SWAPCHAIN_EXTENSION_NAME
        let extensionArray =
            if Constants.Vulkan.MoltenVk && portabilitySubsetAvailable
            then [|swapchainExtensionName; portabilitySubsetExtensionName|]
            else [|swapchainExtensionName|]
        use extensionArrayWrap = new StringArrayWrap (extensionArray)

        // specify device features to be enabled
        let mutable features = VkPhysicalDeviceFeatures ()
        if physicalDevice.SupportsAnisotropy then features.samplerAnisotropy <- true
        features.imageCubeArray <- true // NOTE: required by device selection.
        features.independentBlend <- true // NOTE: required by device selection.

        // create device
        let mutable info = VkDeviceCreateInfo ()
        info.pNext <- asVoidPtr &vulkan13
        info.queueCreateInfoCount <- uint queueCreateInfos.Length
        info.pQueueCreateInfos <- queueCreateInfosPin.Pointer
        info.enabledExtensionCount <- uint extensionArray.Length
        info.ppEnabledExtensionNames <- extensionArrayWrap.Pointer
        info.pEnabledFeatures <- &&features
        let mutable device = Unchecked.defaultof<VkDevice>
        InstanceApi.vkCreateDevice (physicalDevice.VkPhysicalDevice, &info, nullPtr, &device) |> Hl.check
        SetDeviceApi (Vulkan.GetApi (instance, device))
        device

    /// Create the VMA allocator.
    static member private createVmaAllocator (physicalDevice : PhysicalDevice) device instance =
        let mutable info = VmaAllocatorCreateInfo ()
        info.physicalDevice <- physicalDevice.VkPhysicalDevice
        info.device <- device
        info.instance <- instance
        let mutable allocator = Unchecked.defaultof<VmaAllocator>
        Vma.vmaCreateAllocator (&info, &allocator) |> Hl.check
        allocator

    /// Get surface format.
    static member private getSurfaceFormat formats =

        // specify preferred format and color space
        let isPreferred (format : VkSurfaceFormatKHR) =
            format.format = VkFormat.B8G8R8A8Unorm &&
            format.colorSpace = VkColorSpaceKHR.SrgbNonLinear

        // default to first format if preferred is unavailable
        let format =
            match Array.tryFind isPreferred formats with
            | Some format -> format
            | None -> formats[0]

        // fin
        format

    /// Create a command pool.
    static member private createCommandPool name transient queueFamilyIndex =

        // apply transient flag if desired
        let flags =
            if transient
            then VkCommandPoolCreateFlags.ResetCommandBuffer ||| VkCommandPoolCreateFlags.Transient
            else VkCommandPoolCreateFlags.ResetCommandBuffer

        // create command pool
        let mutable info = VkCommandPoolCreateInfo ()
        info.flags <- flags
        info.queueFamilyIndex <- queueFamilyIndex
        let mutable commandPool = Unchecked.defaultof<VkCommandPool>
        DeviceApi.vkCreateCommandPool (&info, nullPtr, &commandPool) |> Hl.check
        Hl.setObjectName VkObjectType.CommandPool commandPool.Handle name
        commandPool

    /// Create a timestamp query pool for each frame in flight when render timing on a device that can time its
    /// graphics work.
    static member private createRenderTimestampPools (physicalDevice : PhysicalDevice) =
        let limits = physicalDevice.Properties.limits
        if  Constants.Render.RenderTiming &&
            limits.timestampComputeAndGraphics = VkBool32.True &&
            limits.timestampPeriod > 0.0f then
            Array.init Constants.Vulkan.FramesInFlight (fun i ->
                let mutable info = VkQueryPoolCreateInfo ()
                info.queryType <- VkQueryType.Timestamp
                info.queryCount <- uint Constants.Vulkan.RenderTimestampCountMax
                let mutable queryPool = Unchecked.defaultof<VkQueryPool>
                DeviceApi.vkCreateQueryPool (&info, nullPtr, &queryPool) |> Hl.check
                Hl.setObjectName VkObjectType.QueryPool queryPool.Handle ("Render Timestamp Pool " + string i)
                queryPool)
        else [||]

    /// Write a timestamp of the current frame's gpu work, returning its index, or -1 when timestamps are unavailable
    /// or exhausted for the frame.
    static member private writeRenderTimestamp context =
        if context.RenderTimestampPools_.Length > 0 then
            let index = context.RenderTimestampCounts_[Hl.FrameIndex]
            if index < Constants.Vulkan.RenderTimestampCountMax then
                let queryPool = context.RenderTimestampPools_[Hl.FrameIndex]
                DeviceApi.vkCmdWriteTimestamp (context.RenderCommandBuffer, VkPipelineStageFlags.AllCommands, queryPool, uint index)
                context.RenderTimestampCounts_[Hl.FrameIndex] <- inc index
                index
            else
                Log.warnOnce "Render timestamps exhausted for a frame; increase Constants.Vulkan.RenderTimestampCountMax."
                -1
        else -1

    /// Read back the render timings of the frame in flight that's just been awaited.
    static member private readRenderTimings context =
        let timings = context.RenderTimings_[Hl.FrameIndex]
        let timestampCount = context.RenderTimestampCounts_[Hl.FrameIndex]
        if timings.Count > 0 && timestampCount > 0 then
            let timestamps = Array.zeroCreate<uint64> timestampCount
            use timestampsPin = new ArrayPin<_> (timestamps)
            let result =
                DeviceApi.vkGetQueryPoolResults
                    (context.RenderTimestampPools_[Hl.FrameIndex], 0u, uint timestampCount,
                     unativeint (timestampCount * sizeof<uint64>), NativePtr.toVoidPtr timestampsPin.Pointer, uint64 sizeof<uint64>,
                     VkQueryResultFlags.Bit64)
            if result = VkResult.Success then // NOTE: an abandoned frame's timestamps may never have been written.
                let timingsOrdered = Seq.sortBy (fun struct (_, _, _, timestampStart, _) -> timestampStart) timings // parents first
                let renderTimings =
                    [|for struct (name, depth, cpuTime, timestampStart, timestampEnd) in timingsOrdered ->
                        let ticks = timestamps[timestampEnd] - timestamps[timestampStart]
                        { Name = name
                          Depth = depth
                          CpuMilliseconds = single cpuTime.TotalMilliseconds
                          GpuMilliseconds = single ticks * context.RenderTimestampPeriod_ / 1000000.0f }|]
                Hl.setRenderTimings renderTimings
        timings.Clear ()
        context.RenderTimestampCounts_[Hl.FrameIndex] <- 0

    /// Begin a timing of the current frame's gpu work and the cpu work that records it, labeled for debugging and
    /// profiling tools when render debugging and timed when render timing. Timings may nest, and every one begun must be
    /// ended in the same frame.
    static member beginTiming name (context : VulkanContext) =
        if Hl.DebugUtilsEnabled || context.RenderTimestampPools_.Length > 0 then
            Hl.beginDebugLabel name context.RenderCommandBuffer
            let timestampStart = VulkanContext.writeRenderTimestamp context
            context.RenderTimingsOpen_.Push struct (name, Stopwatch.GetTimestamp (), timestampStart)

    /// End the innermost timing of the current frame.
    static member endTiming (context : VulkanContext) =
        if Hl.DebugUtilsEnabled || context.RenderTimestampPools_.Length > 0 then
            match context.RenderTimingsOpen_.TryPop () with
            | (true, struct (name, cpuStart, timestampStart)) ->
                if timestampStart > -1 then
                    let cpuTime = Stopwatch.GetElapsedTime cpuStart
                    let timestampEnd = VulkanContext.writeRenderTimestamp context
                    if timestampEnd > -1 then
                        context.RenderTimings_[Hl.FrameIndex].Add struct (name, context.RenderTimingsOpen_.Count, cpuTime, timestampStart, timestampEnd)
                Hl.endDebugLabel context.RenderCommandBuffer
            | (false, _) -> Log.warn "Render timing ended without one begun."

    /// Wait for every queue to finish execution, keeping other threads from using them in the meantime.
    static member waitIdle context =
        ConcurrentCommandQueue.withLock context.RenderQueue_ $ fun _ ->
            ConcurrentCommandQueue.withLock context.PresentQueue_ $ fun _ ->
                ConcurrentCommandQueue.withLock context.TextureQueue_ $ fun _ ->
                    DeviceApi.vkDeviceWaitIdle () |> Hl.check

    /// Attempt to utilize the swapchain wrapper in a validated rendering environment, or otherwise abandon the current
    /// rendering frame.
    static member private withSwapchainWrapperOpt context callback =

        // when frame abandoned, just bail
        if context.FrameAbandoned_ then
            callback None

        // when backgrounded, abandon frame
        elif Hl.Backgrounded then
            context.FrameAbandoned_ <- true
            callback None

        // when minimized, abandon frame
        elif Hl.getWindowMinimized () then
            context.FrameAbandoned_ <- true
            callback None

        // when surface lost, attempt to recreate surface and its dependent swapchain wrapper and abandon frame
        elif Hl.Surface.IsSurfaceLost then
            VulkanContext.waitIdle context
            Swapchain.tryRecreateSurfaceAndEnsureSwapchainWrapper context.TryCreateVkSurface_ context.PhysicalDevice_ context.Swapchain_ context.Instance_
            context.FrameAbandoned_ <- true
            callback None

        // surface not lost, proceed...
        else

            // when capabilities or a valid surface extent are unavailable, attempt to recreate surface and its
            // dependent swapchain wrapper and abandon frame
            let surfaceExtentOpt =
                match Hl.tryGetSurfaceCapabilities context.PhysicalDevice_.VkPhysicalDevice with
                | Some capabilities ->
                    let mutable width = Hl.WindowProperties.WidthPixels
                    let mutable height = Hl.WindowProperties.HeightPixels
                    if width > 0 && height > 0 then
                        width <- max width (int capabilities.minImageExtent.width)
                        width <- min width (int capabilities.maxImageExtent.width)
                        height <- max height (int capabilities.minImageExtent.height)
                        height <- min height (int capabilities.maxImageExtent.height)
                        if width > 0 && height > 0
                        then Some (VkExtent2D (width, height))
                        else None
                    else None
                | None -> None
            match surfaceExtentOpt with
            | None ->
                VulkanContext.waitIdle context
                Swapchain.tryRecreateSurfaceAndEnsureSwapchainWrapper context.TryCreateVkSurface_ context.PhysicalDevice_ context.Swapchain_ context.Instance_
                context.FrameAbandoned_ <- true
                callback None

            // capabilities and valid surface available, proceed...
            | Some surfaceExtent ->

                // when swapchain wrapper is unavailable or extents don't match, attempt to recreate surface and its
                // dependent swapchain wrapper and abandon frame
                let swapchainWrapperOpt =
                    match context.Swapchain_.SwapchainWrapperOpt with
                    | Some swapchainWrapper when swapchainWrapper.SwapExtent = surfaceExtent -> Some swapchainWrapper
                    | Some _ | None -> None
                match swapchainWrapperOpt with
                | None ->
                    VulkanContext.waitIdle context
                    Swapchain.tryRecreateSurfaceAndEnsureSwapchainWrapper context.TryCreateVkSurface_ context.PhysicalDevice_ context.Swapchain_ context.Instance_
                    context.FrameAbandoned_ <- true
                    callback None

                // swapchain wrapper available in a valid rendering environment
                | Some _ as swapchainWrapperOpt -> callback swapchainWrapperOpt

    /// Prepare the use of a new render command buffer.
    static member private beginRenderCommandBuffer context =

        // allocate current command buffer if needed
        let renderCommandBuffers = context.RenderCommandBuffers_[Hl.FrameIndex]
        if context.RenderCommandBuffersCursor_ >= renderCommandBuffers.Count then
            let buffers = Hl.allocateCommandBuffers ("Render Command Buffer " + string Hl.FrameIndex) renderCommandBuffers.Count VkCommandBufferLevel.Primary context.RenderCommandPool_
            renderCommandBuffers.AddRange buffers

        // prepare command buffer for immediate use
        let commandBuffer = renderCommandBuffers[context.RenderCommandBuffersCursor_]
        DeviceApi.vkResetCommandBuffer (commandBuffer, VkCommandBufferResetFlags.None) |> Hl.check
        let mutable beginInfo = VkCommandBufferBeginInfo ()
        DeviceApi.vkBeginCommandBuffer (commandBuffer, &&beginInfo) |> Hl.check

        // reopen the debug labels of the timings still open since debug labels can't span command buffers
        for struct (name, _, _) in Seq.rev context.RenderTimingsOpen_ do
            Hl.beginDebugLabel name commandBuffer

    /// Submit the current render command buffer.
    static member private endRenderCommandBuffer finalizeFrame context =

        // lock to get access to vulkan queue then submit it
        ConcurrentCommandQueue.withLock context.RenderQueue_ $ fun vkQueue ->

            // close the debug labels of the timings still open since debug labels can't span command buffers, then end
            // command buffer
            let mutable commandBuffer = context.RenderCommandBuffers_[Hl.FrameIndex][context.RenderCommandBuffersCursor_]
            for _ in 0 .. dec context.RenderTimingsOpen_.Count do
                Hl.endDebugLabel commandBuffer
            DeviceApi.vkEndCommandBuffer commandBuffer |> Hl.check

            // populate common submit info values, adding additional optionally utilized vulkan values on the stack
            let mutable submitInfo = VkSubmitInfo ()
            submitInfo.commandBufferCount <- 1u
            submitInfo.pCommandBuffers <- &&commandBuffer
            let mutable swapchainImageSemaphoreOpt = VkSemaphore.Null
            let mutable stageFlagOpt = VkPipelineStageFlags.None
            let mutable renderSemaphoreOpt = VkSemaphore.Null
            let mutable renderFenceOpt = VkFence.Null

            // wait for swapchain image and signal render semaphore and fence when finalizing frame
            if finalizeFrame then
                swapchainImageSemaphoreOpt <- context.SwapchainImageSemaphores_[Hl.FrameIndex]
                stageFlagOpt <- VkPipelineStageFlags.AllCommands
                submitInfo.waitSemaphoreCount <- 1u
                submitInfo.pWaitSemaphores <- &&swapchainImageSemaphoreOpt
                submitInfo.pWaitDstStageMask <- &&stageFlagOpt
                renderSemaphoreOpt <- context.RenderSemaphore
                submitInfo.signalSemaphoreCount <- 1u
                submitInfo.pSignalSemaphores <- &&renderSemaphoreOpt
                renderFenceOpt <- context.RenderFences_[Hl.FrameIndex]

            // submit commands
            Hl.insertQueueDebugLabel (if finalizeFrame then "Frame Submit" else "Render Submit") vkQueue
            DeviceApi.vkQueueSubmit (vkQueue, 1u, &&submitInfo, renderFenceOpt) |> Hl.check

        // advance cursor
        context.RenderCommandBuffersCursor_ <- inc context.RenderCommandBuffersCursor_

    /// Submit the current render command buffer, await the execution of every one submitted this frame, then start
    /// anew from the first, so that the resources of the commands recorded so far can be recycled mid-frame.
    static member flushRenderCommandBuffer context =
        VulkanContext.endRenderCommandBuffer false context
        ConcurrentCommandQueue.waitIdle context.RenderQueue_
        context.RenderCommandBuffersCursor_ <- 0
        VulkanContext.beginRenderCommandBuffer context

    /// Advance to the next frame in flight, awaiting the execution of the frame that last used it so that its
    /// resources can be reused.
    static member awaitFrame context =

        // advance frame
        Hl.advanceFrame ()

        // await render fence
        // NOTE: on Android on my Galaxy A17, we have to put vkWaitForFences in a loop because it will return before
        // the given timeout with a VkResult.Timeout result (which I'm not sure is standard-conformant).
        let mutable renderFence = context.RenderFences_[Hl.FrameIndex]
        let mutable waiting = true
        while waiting do
            let result = DeviceApi.vkWaitForFences (1u, &&renderFence, true, UInt64.MaxValue)
            if result <> VkResult.Timeout then
                waiting <- false
                Hl.check result
        DeviceApi.vkResetFences (1u, &&renderFence) |> Hl.check

        // read back the render timings of the frame that last used this frame in flight
        if context.RenderTimestampPools_.Length > 0 then VulkanContext.readRenderTimings context

    /// Begin the frame.
    static member beginFrame resolveImage context =

        // reset render command buffers cursor
        context.RenderCommandBuffersCursor_ <- 0

        // reset frame abandonment
        context.FrameAbandoned_ <- false

        // reset draw counters
        Hl.resetDrawCounters ()

        // begin render command recording
        VulkanContext.beginRenderCommandBuffer context

        // reset the frame's render timestamps, discarding any timings left open by the last frame
        if context.RenderTimingsOpen_.Count > 0 then
            Log.warn "Render timings were begun without being ended last frame."
            context.RenderTimingsOpen_.Clear ()
        if context.RenderTimestampPools_.Length > 0 then
            let queryPool = context.RenderTimestampPools_[Hl.FrameIndex]
            DeviceApi.vkCmdResetQueryPool (context.RenderCommandBuffer, queryPool, 0u, uint Constants.Vulkan.RenderTimestampCountMax)

        // clear resolve texture
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentRead TransferDst resolveImage context.RenderCommandBuffer
        let clearColor = Constants.Render.WindowClearColor
        let mutable clearColorValue = VkClearColorValue (clearColor.R, clearColor.G, clearColor.B, clearColor.A)
        let mutable subresourceRange = Hl.makeSubresourceRange 0 1 0 1 VkImageAspectFlags.Color
        DeviceApi.vkCmdClearColorImage (context.RenderCommandBuffer, resolveImage, TransferDst.VkImageLayout, &&clearColorValue, 1u, &&subresourceRange)

        // begin main rendering path by making resolve texture ready for rendering
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color TransferDst ColorAttachmentWrite resolveImage context.RenderCommandBuffer

    /// End the frame.
    static member endFrame windowViewport resolveImage (context : VulkanContext) =

        // attempt to blit the resolve image to the swapchain image, otherwise signal swapchain image semaphore manually
        VulkanContext.withSwapchainWrapperOpt context $ function
            | Some swapchainWrapper ->

                // attempt to acquire the next swapchain image, signaling its semaphore once the image is available
                let mutable imageIndex = Hl.ImageIndex
                let result = DeviceApi.vkAcquireNextImageKHR (swapchainWrapper.VkSwapchain, UInt64.MaxValue, context.SwapchainImageSemaphores_[Hl.FrameIndex], VkFence.Null, &imageIndex)
                if int result >= 0 then
                    Hl.setImageIndex imageIndex // image index is undefined on failure

                // blit to the swapchain image when acquired, or signal its semaphore manually when the surface is lost
                // since the frame's submission waits on it regardless
                match result with
                | VkResult.Success ->

                    // transition images for blitting
                    let swapchainImage = swapchainWrapper.Images[int Hl.ImageIndex]
                    Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentWrite TransferSrc resolveImage context.RenderCommandBuffer
                    Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color Undefined TransferDst swapchainImage context.RenderCommandBuffer

                    // account for a surface resize since frame submission
                    let resolveBounds = VkRect2D (0, 0, uint windowViewport.Outer.Size.X, uint windowViewport.Outer.Size.Y)
                    let swapchainBounds = VkRect2D (0, 0, swapchainWrapper.SwapExtent.width, swapchainWrapper.SwapExtent.height)
                    let mutable region = Hl.makeBlit false 0 0 0 0 resolveBounds swapchainBounds
                    DeviceApi.vkCmdBlitImage (context.RenderCommandBuffer, resolveImage, TransferSrc.VkImageLayout, swapchainImage, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
                    Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color TransferSrc ColorAttachmentWrite resolveImage context.RenderCommandBuffer
                    Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color TransferDst Present swapchainImage context.RenderCommandBuffer

                | VkResult.ErrorSurfaceLostKHR | VkResult.ErrorOutOfDateKHR ->

                    // have the surface recreated on its next use
                    Hl.loseSurface ()

                    // signal swapchain image semaphore manually since the failed acquisition won't
                    ConcurrentCommandQueue.withLock context.RenderQueue_ $ fun vkQueue ->
                        let mutable swapchainImageSemaphore = context.SwapchainImageSemaphores_[Hl.FrameIndex]
                        let mutable submitInfo = VkSubmitInfo ()
                        submitInfo.signalSemaphoreCount <- 1u
                        submitInfo.pSignalSemaphores <- &&swapchainImageSemaphore
                        DeviceApi.vkQueueSubmit (vkQueue, submitInfo, VkFence.Null) |> Hl.check

                | VkResult.SuboptimalKHR ->
                    () // NOTE: ignore for now since Android always signals this.

                | result -> Hl.check result

            | None ->

                // signal swapchain image semaphore manually since no swapchain image is acquired
                ConcurrentCommandQueue.withLock context.RenderQueue_ $ fun vkQueue ->
                    let mutable swapchainImageSemaphore = context.SwapchainImageSemaphores_[Hl.FrameIndex]
                    let mutable submitInfo = VkSubmitInfo ()
                    submitInfo.signalSemaphoreCount <- 1u
                    submitInfo.pSignalSemaphores <- &&swapchainImageSemaphore
                    DeviceApi.vkQueueSubmit (vkQueue, submitInfo, VkFence.Null) |> Hl.check

        // transition resolve image back to read
        Hl.recordTransitionLayout true 1 0 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead resolveImage context.RenderCommandBuffer

        // end resolve rendering path, signaling render semaphore and fence
        VulkanContext.endRenderCommandBuffer true context

    /// Present the image back to the swapchain to appear on screen.
    static member present (context : VulkanContext) =
        VulkanContext.withSwapchainWrapperOpt context $ function
            | Some swapchainWrapper ->
                ConcurrentCommandQueue.withLock context.PresentQueue_ $ fun vkQueue ->
                    Hl.insertQueueDebugLabel "Present" vkQueue
                    let mutable renderSemaphore = context.RenderSemaphore
                    let mutable vkSwapchain = swapchainWrapper.VkSwapchain
                    let mutable imageIndex = Hl.ImageIndex
                    let mutable info = VkPresentInfoKHR ()
                    info.waitSemaphoreCount <- 1u
                    info.pWaitSemaphores <- &&renderSemaphore
                    info.swapchainCount <- 1u
                    info.pSwapchains <- &&vkSwapchain
                    info.pImageIndices <- &&imageIndex
                    match DeviceApi.vkQueuePresentKHR (vkQueue, &&info) with
                    | VkResult.ErrorSurfaceLostKHR -> Hl.loseSurface ()
                    | VkResult.ErrorOutOfDateKHR -> Hl.loseSurface ()
                    | VkResult.SuboptimalKHR -> () // NOTE: ignore for now since Android always signals this.
                    | result -> Hl.check result
            | None ->
                ConcurrentCommandQueue.withLock context.PresentQueue_ $ fun vkQueue ->
                    let mutable renderSemaphore = context.RenderSemaphore
                    let mutable submitInfo = VkSubmitInfo ()
                    let mutable stageFlagOpt = VkPipelineStageFlags.AllCommands
                    submitInfo.waitSemaphoreCount <- 1u
                    submitInfo.pWaitSemaphores <- &&renderSemaphore
                    submitInfo.pWaitDstStageMask <- &&stageFlagOpt
                    DeviceApi.vkQueueSubmit (vkQueue, submitInfo, VkFence.Null) |> Hl.check

    /// Attempt to create a VulkanContext.
    /// NOTE: this procedure is intended to be invoked from the main thread to satisfy the requirements of Mac and
    /// iOS surface creation, and possibly other platforms.
    static member tryCreate tryCreateVkSurface window =

        // load vulkan; not vulkan function
        Vulkan.vkInitialize () |> Hl.check

        // make debug info
        let debugInfo = VulkanContext.makeDebugMessengerInfo ()

        // create instance
        let (validationLayersActivated, instance) = VulkanContext.createVulkanInstance debugInfo

        // create debug messenger if validation activated
        let debugMessengerOpt = VulkanContext.tryCreateDebugMessenger validationLayersActivated debugInfo

        // create surface
        Hl.createSurface tryCreateVkSurface window instance

        // attempt to select physical device
        match VulkanContext.trySelectPhysicalDevice () with
        | Some physicalDevice ->

            // create device
            let device = VulkanContext.createLogicalDevice instance physicalDevice

            // create vma allocator
            let allocator = VulkanContext.createVmaAllocator physicalDevice device instance

            // create render queue
            let renderQueue = ConcurrentCommandQueue.create "Render Queue" physicalDevice.GraphicsQueueFamily 0u

            // create seperate present queue if graphics queue family does not support presentation
            let presentQueue =
                if physicalDevice.GraphicsQueueFamily <> physicalDevice.PresentQueueFamily
                then ConcurrentCommandQueue.create "Present Queue" physicalDevice.PresentQueueFamily 0u
                else renderQueue

            // create seperate queue for texture server thread if available
            let textureQueue =
                if physicalDevice.GraphicsQueueCount > 1u
                then ConcurrentCommandQueue.create "Texture Queue" physicalDevice.GraphicsQueueFamily 1u
                else renderQueue

            // setup execution for rendering on render thread, per frame in flight
            let renderFences = Array.init Constants.Vulkan.FramesInFlight (fun i -> Hl.createFence ("Render Fence " + string i) true)
            let renderCommandPool = VulkanContext.createCommandPool "Render Command Pool" false physicalDevice.GraphicsQueueFamily
            let renderCommandBuffers =
                Array.init Constants.Vulkan.FramesInFlight (fun i ->
                    let name = "Render Command Buffer " + string i
                    List (Hl.allocateCommandBuffers name Constants.Vulkan.RenderCommandBufferCountDefault VkCommandBufferLevel.Primary renderCommandPool))

            // setup execution for presentation on render thread, per frame in flight
            let swapchainImageSemaphores = Array.init Constants.Vulkan.FramesInFlight (fun i -> Hl.createSemaphore ("Swapchain Image Semaphore " + string i))

            // setup swapchain image render semaphores
            let renderSemaphores = Array.init Constants.Vulkan.SwapchainImageMax (fun i -> Hl.createSemaphore ("Render Semaphore " + string i))

            // setup transient (one time) execution on render thread
            let transientCommandPool = VulkanContext.createCommandPool "Transient Command Pool" true physicalDevice.GraphicsQueueFamily
            let transientFence = Hl.createFence "Transient Fence" false

            // setup transient (one time) execution on texture server thread
            let textureCommandPool = VulkanContext.createCommandPool "Texture Command Pool" true physicalDevice.GraphicsQueueFamily
            let textureFence = Hl.createFence "Texture Fence" false

            // setup render timestamp pools when render timing
            let renderTimestampPools = VulkanContext.createRenderTimestampPools physicalDevice

            // setup swapchain
            let surfaceFormat = VulkanContext.getSurfaceFormat physicalDevice.SurfaceFormats
            let swapchain = Swapchain.create surfaceFormat physicalDevice window

            // make vulkan context
            let vulkanContext =
                { Instance_ = instance
                  DebugMessengerOpt_ = debugMessengerOpt
                  TryCreateVkSurface_ = tryCreateVkSurface
                  PhysicalDevice_ = physicalDevice
                  Device_ = device
                  VmaAllocator_ = allocator
                  Swapchain_ = swapchain
                  RenderCommandPool_ = renderCommandPool
                  TransientCommandPool_ = transientCommandPool
                  TextureCommandPool_ = textureCommandPool
                  RenderCommandBuffers_ = renderCommandBuffers
                  RenderCommandBuffersCursor_ = 0
                  RenderQueue_ = renderQueue
                  PresentQueue_ = presentQueue
                  TextureQueue_ = textureQueue
                  SwapchainImageSemaphores_ = swapchainImageSemaphores
                  RenderSemaphores_ = renderSemaphores
                  RenderFences_ = renderFences
                  TransientFence_ = transientFence
                  TextureFence_ = textureFence
                  RenderTimestampPools_ = renderTimestampPools
                  RenderTimestampPeriod_ = physicalDevice.Properties.limits.timestampPeriod
                  RenderTimestampCounts_ = Array.zeroCreate Constants.Vulkan.FramesInFlight
                  RenderTimings_ = Array.init Constants.Vulkan.FramesInFlight (fun _ -> List ())
                  RenderTimingsOpen_ = Stack ()
                  FrameAbandoned_ = false }

            // success
            Some vulkanContext

        // failure
        | None -> None

    /// Clean-up a vulkan context.
    /// NOTE: intended to be invoked from the main thread.
    static member cleanUp context =
        VulkanContext.waitIdle context
        Swapchain.destroy context.Swapchain_
        for swapchainImageSemaphore in context.SwapchainImageSemaphores_ do DeviceApi.vkDestroySemaphore (swapchainImageSemaphore, nullPtr)
        for renderSemaphore in context.RenderSemaphores_ do DeviceApi.vkDestroySemaphore (renderSemaphore, nullPtr)
        for renderFence in context.RenderFences_ do DeviceApi.vkDestroyFence (renderFence, nullPtr)
        DeviceApi.vkDestroyFence (context.TransientFence, nullPtr)
        DeviceApi.vkDestroyFence (context.TextureFence, nullPtr)
        DeviceApi.vkDestroyCommandPool (context.RenderCommandPool_, nullPtr)
        DeviceApi.vkDestroyCommandPool (context.TransientCommandPool, nullPtr)
        DeviceApi.vkDestroyCommandPool (context.TextureCommandPool_, nullPtr)
        for renderTimestampPool in context.RenderTimestampPools_ do DeviceApi.vkDestroyQueryPool (renderTimestampPool, nullPtr)
        Vma.vmaDestroyAllocator context.VmaAllocator
        DeviceApi.vkDestroyDevice (nullPtr)
        Hl.destroySurface ()
        match context.DebugMessengerOpt_ with Some debugMessenger -> InstanceApi.vkDestroyDebugUtilsMessengerEXT (debugMessenger, nullPtr) | None -> ()
        InstanceApi.vkDestroyInstance nullPtr

/// A container for resources to be destroyed once no frame in flight may still be using them.
type 'r ResourceDumpster =
    private
        { Resources_ : struct (int64 * 'r) List // each with the number of the frame it was tossed in
          Destroy_ : 'r -> unit }

    /// Destroy the tossed resources that no frame in flight may still be using.
    static member dump (dumpster : 'r ResourceDumpster) =
        let frameNumberSafe = Hl.FrameNumber - int64 Constants.Vulkan.FramesInFlight
        for struct (frameNumber, resource) in dumpster.Resources_ do
            if frameNumber <= frameNumberSafe then dumpster.Destroy_ resource
        dumpster.Resources_.RemoveAll (fun struct (frameNumber, _) -> frameNumber <= frameNumberSafe) |> ignore<int>

    /// Destroy all tossed resources, which the device must have finished using.
    static member dumpAll (dumpster : 'r ResourceDumpster) =
        for struct (_, resource) in dumpster.Resources_ do
            dumpster.Destroy_ resource
        dumpster.Resources_.Clear ()

    /// Relinquish a resource for safe destruction.
    static member toss (resource : 'r) (dumpster : 'r ResourceDumpster) =
        dumpster.Resources_.Add struct (Hl.FrameNumber, resource)

    /// Make a ResourceDumpster that destroys its resources with the given function.
    static member make (destroy : 'r -> unit) : 'r ResourceDumpster =
        { Resources_ = List ()
          Destroy_ = destroy }
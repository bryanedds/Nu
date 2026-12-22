// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Collections.Generic
open System.Numerics
open FSharp.NativeInterop
open Vortice.Vulkan
open Prime
open Nu

/// The type of vulkan buffer being utilized.
type BufferType =
    | Staging
    | Readback
    | Vertex of UploadEnabled : bool
    | VertexStorage // a vertex buffer that shaders can also read as a storage buffer
    | Index of UploadEnabled : bool
    | Instance
    | Uniform
    | Storage

/// Wraps a vulkan buffer and its metadata.
/// OPTIMIZATION: this is a struct to avoid reduce GC presence.
/// OPTIMIZATION: staleness tracking allows skipping the copy of existing contents during buffer growth.
type [<Struct>] BufferWrapper =
    private
        { mutable VkBuffer_ : VkBuffer
          VmaAllocation_ : VmaAllocation
          Mapping_ : voidptr
          Size_ : int
          mutable Stale_ : bool
          UploadEnabled_ : bool
          DownloadEnabled_ : bool }

    /// The underlying vulkan buffer.
    member this.VkBuffer = this.VkBuffer_

    /// The size of the underlying buffer.
    member this.Size = this.Size_

    static member private makeCreateInfo usage (size : int) =
        let mutable info = VkBufferCreateInfo ()
        info.usage <- usage
        info.size <- uint64 size
        info.sharingMode <- VkSharingMode.Exclusive
        info

    /// Create buffer wrapper.
    static member createPlus (name : string, uploadEnabled, downloadEnabled, bufferUsage, stale, bufferInfo : VkBufferCreateInfo byref, context : VulkanContext) =

        // allocation create info
        let mutable allocInfo = VmaAllocationCreateInfo ()
        allocInfo.usage <- bufferUsage
        if uploadEnabled then
            allocInfo.flags <- VmaAllocationCreateFlags.HostAccessSequentialWrite ||| VmaAllocationCreateFlags.Mapped
        elif downloadEnabled then
            allocInfo.flags <- VmaAllocationCreateFlags.HostAccessRandom ||| VmaAllocationCreateFlags.Mapped

        // create vma buffer
        let mutable vkBuffer = Unchecked.defaultof<VkBuffer>
        let mutable vmaAllocation = Unchecked.defaultof<VmaAllocation>
        let mutable vmaAllocationInfo = Unchecked.defaultof<VmaAllocationInfo>
        Vma.vmaCreateBuffer (context.VmaAllocator, &&bufferInfo, &&allocInfo, &vkBuffer, &vmaAllocation, &vmaAllocationInfo) |> Hl.check

        // report buffer memory added
        Hl.reportBufferMemoryChange (int64 bufferInfo.size)

        // name buffer and its allocation for debugging and profiling tools
        Hl.setObjectName VkObjectType.Buffer vkBuffer.Handle name
        if Hl.DebugUtilsEnabled then Vma.vmaSetAllocationName (context.VmaAllocator, vmaAllocation, name)

        // make buffer wrapper
        let bufferWrapper =
            { VkBuffer_ = vkBuffer
              VmaAllocation_ = vmaAllocation
              Mapping_ = vmaAllocationInfo.pMappedData
              Size_ = int bufferInfo.size
              Stale_ = stale
              UploadEnabled_ = uploadEnabled
              DownloadEnabled_ = downloadEnabled }

        // fin
        bufferWrapper

    /// Create buffer wrapper.
    static member create name bufferType bufferSize stale context =

        // compute uploadability and downloadability
        let struct (uploadEnabled, downloadEnabled, bufferUsage) =
            match bufferType with
            | Staging -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)
            | Readback -> struct (false, true, VmaMemoryUsage.AutoPreferHost)
            | Vertex true -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)
            | Vertex false -> struct (false, false, VmaMemoryUsage.AutoPreferDevice)
            | VertexStorage -> struct (false, false, VmaMemoryUsage.AutoPreferDevice)
            | Index true -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)
            | Index false -> struct (false, false, VmaMemoryUsage.AutoPreferDevice)
            | Instance -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)
            | Uniform -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)
            | Storage -> struct (true, false, VmaMemoryUsage.AutoPreferDevice)

        // make create info
        let mutable createInfo =
            match bufferType with
            | Staging ->
                let usage = VkBufferUsageFlags.TransferSrc
                BufferWrapper.makeCreateInfo usage bufferSize
            | Readback ->
                let usage = VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | Vertex uploadEnabled ->
                let usage =
                    if uploadEnabled
                    then VkBufferUsageFlags.VertexBuffer ||| VkBufferUsageFlags.TransferSrc ||| VkBufferUsageFlags.TransferDst
                    else VkBufferUsageFlags.VertexBuffer ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | VertexStorage ->
                let usage = VkBufferUsageFlags.VertexBuffer ||| VkBufferUsageFlags.StorageBuffer ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | Index uploadEnabled ->
                let usage =
                    if uploadEnabled
                    then VkBufferUsageFlags.IndexBuffer ||| VkBufferUsageFlags.TransferSrc ||| VkBufferUsageFlags.TransferDst
                    else VkBufferUsageFlags.IndexBuffer ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | Instance ->
                let usage = VkBufferUsageFlags.VertexBuffer ||| VkBufferUsageFlags.TransferSrc ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | Uniform ->
                let usage = VkBufferUsageFlags.UniformBuffer ||| VkBufferUsageFlags.TransferSrc ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize
            | Storage ->
                let usage = VkBufferUsageFlags.StorageBuffer ||| VkBufferUsageFlags.TransferSrc ||| VkBufferUsageFlags.TransferDst
                BufferWrapper.makeCreateInfo usage bufferSize

        // make buffer
        BufferWrapper.createPlus (name, uploadEnabled, downloadEnabled, bufferUsage, stale, &createInfo, context)

    /// Write data to buffer if upload is enabled.
    static member write (offset, alignment, size, count, data, bufferWrapper : BufferWrapper byref, _ : VulkanContext) =
        bufferWrapper.Stale_ <- false
        if bufferWrapper.UploadEnabled_ then
            if size > 0 then
                let stride = Math.Stride (alignment, size)
                let offset = Math.AlignOffset (offset, alignment)
                if offset + stride * count <= bufferWrapper.Size_ then
                    
                    // upload as single blob if possible, otherwise upload one value at a time to create padding
                    if size = stride then
                        NativePtr.memCopy offset (size * count) (NativePtr.nativeintToVoidPtr data) bufferWrapper.Mapping_
                    else
                        for i in 0 .. dec count do
                            let ptr = NativePtr.add (NativePtr.nativeintToBytePtr data) (i * size)
                            NativePtr.memCopy (offset + i * stride) size (NativePtr.toVoidPtr ptr) bufferWrapper.Mapping_

                else Log.warn "Write to Vulkan buffer failed because it exceeded the size of that buffer."
            else Log.warn "Write to Vulkan buffer failed because 'size' argument was less than or equal to zero."
        else Log.warn "Write to Vulkan buffer failed because upload was not enabled for that buffer."

    /// Flush data to buffer if upload is enabled.
    static member flush (offset, alignment, size, count, bufferWrapper : BufferWrapper inref, context : VulkanContext) =
        if bufferWrapper.UploadEnabled_ then
            if size > 0 then
                let stride = Math.Stride (alignment, size)
                let offset = Math.AlignOffset (offset, alignment)
                if offset + stride * count <= bufferWrapper.Size_ then
                    
                    // NOTE: we manually flush as memory may not be host-coherent on non-windows platforms:
                    // https://gpuopen-librariesandsdks.github.io/VulkanMemoryAllocator/html/memory_mapping.html#memory_mapping_cache_control
                    Vma.vmaFlushAllocation (context.VmaAllocator, bufferWrapper.VmaAllocation_, uint64 offset, uint64 (stride * count)) |> Hl.check

                else Log.warn "Flush of Vulkan buffer failed because it exceeded the size of that buffer."
            else Log.warn "Flush of Vulkan buffer failed because 'size' argument was less than or equal to zero."
        else Log.warn "Flush of Vulkan buffer failed because upload was not enabled for that buffer."

    /// Read data from buffer if download is enabled, which the device must have finished writing.
    static member read (offset, size, data, bufferWrapper : BufferWrapper inref, context : VulkanContext) =
        if bufferWrapper.DownloadEnabled_ then
            if size > 0 then
                if offset + size <= bufferWrapper.Size_ then

                    // NOTE: we manually invalidate as memory may not be host-coherent on non-windows platforms:
                    // https://gpuopen-librariesandsdks.github.io/VulkanMemoryAllocator/html/memory_mapping.html#memory_mapping_cache_control
                    Vma.vmaInvalidateAllocation (context.VmaAllocator, bufferWrapper.VmaAllocation_, uint64 offset, uint64 size) |> Hl.check
                    let source = NativePtr.add (NativePtr.ofVoidPtr<byte> bufferWrapper.Mapping_) offset
                    NativePtr.memCopy 0 size (NativePtr.toVoidPtr source) (NativePtr.nativeintToVoidPtr data)

                else Log.warn "Read of Vulkan buffer failed because it exceeded the size of that buffer."
            else Log.warn "Read of Vulkan buffer failed because 'size' argument was less than or equal to zero."
        else Log.warn "Read of Vulkan buffer failed because download was not enabled for that buffer."

    /// Destroy buffer and allocation.
    static member destroy (bufferWrapper : BufferWrapper byref, context : VulkanContext) =
        if bufferWrapper.VkBuffer_.IsNotNull then
            Vma.vmaDestroyBuffer (context.VmaAllocator, bufferWrapper.VkBuffer_, bufferWrapper.VmaAllocation_)
            Hl.reportBufferMemoryChange (-int64 bufferWrapper.Size_)
            bufferWrapper.VkBuffer_ <- VkBuffer.Null

/// Represents a dynamically growing multibuffer with parallel underlying vulkan buffers. Maintains an internal
/// cursor that selects the currently active buffer, which is reset via beginFrame and advanced to the next vulkan
/// buffer with advance. Automatically resizes when usage exceeds its capacity and creates additional buffers when
/// the cursor moves beyond current capacity. This type is intended for transient or frequently updated GPU data
/// such as storage data, uniform data, and streaming data.
/// Once begun, a buffer keeps a set of underlying buffers for each frame in flight so that a frame never writes those
/// of another frame the device may still be reading, a buffer not begun in a frame being begun on its first write.
/// NOTE: this type's name is prefixed with "Vulkan" in order to reliably disambiguate it from System.Buffer.
type VulkanBuffer =
    private
        { mutable BufferWrappersCursor_ : int
          mutable BufferWrappers_ : BufferWrapper array
          FrameBufferWrappers_ : BufferWrapper array array // the underlying buffers of each frame in flight
          mutable FrameIndex_ : int // the frame in flight whose underlying buffers are current
          mutable Framed_ : bool // whether the buffer has been begun, keeping underlying buffers per frame in flight
          Name_ : string
          BufferType_ : BufferType
          BufferSize_ : int
          VulkanContext_ : VulkanContext }

    /// Get the vulkan buffer currently at the cursor.
    member this.VkBuffer =
        this.BufferWrappers_[this.BufferWrappersCursor_].VkBuffer

    static member private ensureHeight (buffer : VulkanBuffer) context =
        // begin a buffer not begun this frame upon its first write
        if buffer.Framed_ && buffer.FrameIndex_ <> Hl.FrameIndex then VulkanBuffer.beginFrame buffer
        while buffer.BufferWrappersCursor_ >= buffer.BufferWrappers_.Length do
            let bufferWrappers = Array.init buffer.BufferWrappers_.Length (fun _ -> BufferWrapper.create buffer.Name_ buffer.BufferType_ buffer.BufferSize_ true context)
            buffer.BufferWrappers_ <- Array.append buffer.BufferWrappers_ bufferWrappers

    /// Expand current buffer width as necessary, preserving the contents of a widened buffer unless they're stale.
    /// OPTIMIZATION: this may swap unutilized buffers around to best utilize existing buffers.
    static member ensureWidth size (buffer : VulkanBuffer) context =

        // ensure height before attempt to ensure width
        VulkanBuffer.ensureHeight buffer context

        // ensure current buffer is wide enough
        let cursor = buffer.BufferWrappersCursor_
        if buffer.BufferWrappers_[cursor].Size < size then

            // when too narrow, find the best fit buffer as well as largest buffer and...
            let mutable bestFitIndex = -1
            let mutable bestFitSize = Int32.MaxValue
            let mutable largestIndex = cursor
            let mutable largestSize = buffer.BufferWrappers_[cursor].Size
            for i in inc cursor .. dec buffer.BufferWrappers_.Length do
                let candidate = &buffer.BufferWrappers_[i]
                if candidate.Size >= size && candidate.Size < bestFitSize then
                    bestFitIndex <- i
                    bestFitSize <- candidate.Size
                if candidate.Size > largestSize then
                    largestIndex <- i
                    largestSize <- candidate.Size

            // when a fit is found...
            if bestFitIndex > -1 then

                // swap buffer into current buffer
                let wrapper = buffer.BufferWrappers_[cursor]
                buffer.BufferWrappers_[cursor] <- buffer.BufferWrappers_[bestFitIndex]
                buffer.BufferWrappers_[bestFitIndex] <- wrapper

            // otherwise when no fit is found...
            else

                // increase the width of the largest buffer found, copying its contents only when they may be needed
                let mutable bufferWrapperOld = &buffer.BufferWrappers_[largestIndex]
                let mutable bufferWrapperNew = BufferWrapper.create buffer.Name_ buffer.BufferType_ size bufferWrapperOld.Stale_ context
                if not bufferWrapperOld.Stale_ then
                    VulkanBuffer.copyData bufferWrapperOld.Size bufferWrapperOld.VkBuffer bufferWrapperNew.VkBuffer context
                BufferWrapper.destroy (&bufferWrapperOld, context)
                buffer.BufferWrappers_[largestIndex] <- bufferWrapperNew

                // ...and swap it if it's not already the current buffer
                if largestIndex <> cursor then
                    let wrapper = buffer.BufferWrappers_[cursor]
                    buffer.BufferWrappers_[cursor] <- buffer.BufferWrappers_[largestIndex]
                    buffer.BufferWrappers_[largestIndex] <- wrapper

    /// Copy data from the source buffer to the destination buffer.
    static member private copyData size source destination (context : VulkanContext) =
        let commandBuffer = Hl.createTransientCommandBuffer "Buffer Copy" context.TransientCommandPool
        let mutable region = VkBufferCopy (size = uint64 size)
        DeviceApi.vkCmdCopyBuffer (commandBuffer, source, destination, 1u, &&region)
        ConcurrentCommandQueue.runTransient commandBuffer context.TransientCommandPool context.TransientFence context.RenderQueue

    /// Begin use of this buffer for the current frame, marking the contents of its underlying buffers as stale since
    /// each frame writes what it uses.
    static member beginFrame buffer =
        buffer.Framed_ <- true
        buffer.FrameBufferWrappers_[buffer.FrameIndex_] <- buffer.BufferWrappers_
        buffer.FrameIndex_ <- Hl.FrameIndex
        match buffer.FrameBufferWrappers_[buffer.FrameIndex_] with
        | null -> buffer.BufferWrappers_ <- [|BufferWrapper.create buffer.Name_ buffer.BufferType_ buffer.BufferSize_ true buffer.VulkanContext_|]
        | bufferWrappers -> buffer.BufferWrappers_ <- bufferWrappers
        buffer.BufferWrappersCursor_ <- 0
        for i in 0 .. dec buffer.BufferWrappers_.Length do
            buffer.BufferWrappers_[i].Stale_ <- true

    /// Advance the cursor.
    static member advance buffer =
        buffer.BufferWrappersCursor_ <- inc buffer.BufferWrappersCursor_

    /// Create a new buffer.
    /// NOTE: its initial underlying buffer isn't known to be stale since data may be copied in rather than written.
    static member create name (bufferType : BufferType) bufferSize context =
        let bufferWrappers = [|BufferWrapper.create name bufferType bufferSize false context|]
        let frameBufferWrappers = Array.zeroCreate Constants.Vulkan.FramesInFlight
        frameBufferWrappers[0] <- bufferWrappers
        { BufferWrappersCursor_ = 0
          BufferWrappers_ = bufferWrappers
          FrameBufferWrappers_ = frameBufferWrappers
          FrameIndex_ = 0
          Framed_ = false
          Name_ = name
          BufferType_ = bufferType
          BufferSize_ = bufferSize
          VulkanContext_ = context }

    /// Write subdata to buffer. Caller is reponsible for ensuring buffer width and height.
    static member writeSubdata offset alignment size count data (buffer : VulkanBuffer) context =
        VulkanBuffer.ensureHeight buffer context
        let mutable bufferWrapper = &buffer.BufferWrappers_[buffer.BufferWrappersCursor_]
        BufferWrapper.write (offset, alignment, size, count, data, &bufferWrapper, context)

    /// Flush subdata from buffer. Caller is reponsible for ensuring buffer width and height.
    static member flushSubdata offset alignment size count (buffer : VulkanBuffer) context =
        VulkanBuffer.ensureHeight buffer context
        let mutable bufferWrapper = &buffer.BufferWrappers_[buffer.BufferWrappersCursor_]
        BufferWrapper.flush (offset, alignment, size, count, &bufferWrapper, context)

    /// Upload data to buffer.
    static member uploadData size count data (buffer : VulkanBuffer) context =
        let bufferSize = size * count
        VulkanBuffer.ensureHeight buffer context
        VulkanBuffer.ensureWidth bufferSize buffer context
        let mutable bufferWrapper = &buffer.BufferWrappers_[buffer.BufferWrappersCursor_]
        BufferWrapper.write (0, 0, size, count, data, &bufferWrapper, context)
        BufferWrapper.flush (0, 0, size, count, &bufferWrapper, context)

    /// Upload a value to buffer.
    static member uploadValue (value : 'a) buffer context =
        let mutable value = value
        VulkanBuffer.uploadData sizeof<'a> 1 (asNativeInt &value) buffer context

    /// Upload an array to buffer.
    static member uploadArray (array : 'a array) buffer context =
        use arrayPin = new ArrayPin<_> (array)
        VulkanBuffer.uploadData sizeof<'a> array.Length arrayPin.NativeInt buffer context

    /// Download data from buffer, which the device must have finished writing.
    static member downloadData size data (buffer : VulkanBuffer) context =
        let bufferWrapper = &buffer.BufferWrappers_[buffer.BufferWrappersCursor_]
        BufferWrapper.read (0, size, data, &bufferWrapper, context)

    /// Download a value from buffer, which the device must have finished writing.
    static member downloadValue<'a when 'a : unmanaged> (buffer : VulkanBuffer) context =
        let mutable value = Unchecked.defaultof<'a>
        VulkanBuffer.downloadData sizeof<'a> (asNativeInt &value) buffer context
        value

    /// Create a staging buffer and stage the data.
    static member stageData name size data context =
        let buffer = VulkanBuffer.create name Staging size context
        VulkanBuffer.uploadData size 1 data buffer context
        buffer

    /// Create a vertex buffer of the given type with data uploaded via staging buffer.
    static member private createVertexStagedPlus name bufferType size data context =
        let stagingBuffer = VulkanBuffer.stageData (name + " Staging") size data context
        let vertexBuffer = VulkanBuffer.create name bufferType size context
        VulkanBuffer.copyData size stagingBuffer.VkBuffer vertexBuffer.VkBuffer context
        VulkanBuffer.destroy stagingBuffer context
        vertexBuffer

    /// Create a vertex buffer with data uploaded via staging buffer.
    static member createVertexStaged name size data context =
        VulkanBuffer.createVertexStagedPlus name (Vertex false) size data context

    /// Create a vertex buffer that shaders can also read as a storage buffer with data uploaded via staging buffer.
    static member createVertexStorageStaged name size data context =
        VulkanBuffer.createVertexStagedPlus name VertexStorage size data context

    /// Create an index buffer with data uploaded via staging buffer.
    static member createIndexStaged name size data context =
        let stagingBuffer = VulkanBuffer.stageData (name + " Staging") size data context
        let indexBuffer = VulkanBuffer.create name (Index false) size context
        VulkanBuffer.copyData size stagingBuffer.VkBuffer indexBuffer.VkBuffer context
        VulkanBuffer.destroy stagingBuffer context
        indexBuffer

    /// Create a vertex buffer with data uploaded via staging buffer from an array.
    static member createVertexStagedFromArray name (array : 'a array) context =
        let size = array.Length * sizeof<'a>
        use arrayPin = new ArrayPin<_> (array)
        VulkanBuffer.createVertexStaged name size arrayPin.NativeInt context

    /// Create an index buffer with data uploaded via staging buffer from an array.
    static member createIndexStagedFromArray name (array : 'a array) context =
        let size = array.Length * sizeof<'a>
        use arrayPin = new ArrayPin<_> (array)
        VulkanBuffer.createIndexStaged name size arrayPin.NativeInt context

    /// Create a vertex buffer with data uploaded via staging buffer from memory.
    static member createVertexStagedFromMemory name (memory : 'a Memory) context =
        let size = memory.Length * sizeof<'a>
        use arrayPin = new ArrayPin<_> (memory)
        VulkanBuffer.createVertexStaged name size arrayPin.NativeInt context

    /// Create a vertex buffer that shaders can also read as a storage buffer with data uploaded via staging buffer
    /// from memory.
    static member createVertexStorageStagedFromMemory name (memory : 'a Memory) context =
        let size = memory.Length * sizeof<'a>
        use arrayPin = new ArrayPin<_> (memory)
        VulkanBuffer.createVertexStorageStaged name size arrayPin.NativeInt context

    /// Create an index buffer with data uploaded via staging buffer from memory.
    static member createIndexStagedFromMemory name (memory : 'a Memory) context =
        let size = memory.Length * sizeof<'a>
        use arrayPin = new ArrayPin<_> (memory)
        VulkanBuffer.createIndexStaged name size arrayPin.NativeInt context

    /// Destroy buffer.
    static member destroy (buffer : VulkanBuffer) context =
        buffer.FrameBufferWrappers_[buffer.FrameIndex_] <- buffer.BufferWrappers_
        for bufferWrappers in buffer.FrameBufferWrappers_ do
            if notNull bufferWrappers then
                for i in 0 .. dec bufferWrappers.Length do
                    let mutable bufferWrapper = &bufferWrappers[i]
                    BufferWrapper.destroy (&bufferWrapper, context)

/// A staged copy into an immutable mesh buffer.
type [<Struct; NoEquality; NoComparison>] private MeshBufferCopy =
    { Source : VulkanBuffer
      Target : VulkanBuffer
      Size : int }

/// A scene-local queue of immutable mesh copies. The staging allocations
/// belong to the batch until its fence signals. No command buffer escapes.
type internal MeshUploadBatch () =
    let copies = List<MeshBufferCopy> ()
    let mutable bytes = 0L
    let mutable owner = Unchecked.defaultof<VulkanContext>

    member private _.Flush () =
        if copies.Count > 0 then
            try
                let commands = Hl.createTransientCommandBuffer "Mesh Upload" owner.TransientCommandPool
                for copy in copies do
                    let mutable region = VkBufferCopy (size = uint64 copy.Size)
                    DeviceApi.vkCmdCopyBuffer (commands, copy.Source.VkBuffer, copy.Target.VkBuffer, 1u, &&region)
                ConcurrentCommandQueue.runTransient commands owner.TransientCommandPool owner.TransientFence owner.RenderQueue
            finally
                for copy in copies do VulkanBuffer.destroy copy.Source owner
                copies.Clear ()
                bytes <- 0L

    member this.Upload (vertices : single Memory) (indices : int Memory) (context : VulkanContext) =
        let vertexSize = vertices.Length * sizeof<single>
        let indexSize = indices.Length * sizeof<int>
        let size = int64 vertexSize + int64 indexSize
        if bytes + size > Constants.Vulkan.MeshStagingBytesMax || copies.Count >= Constants.Vulkan.MeshStagingCopiesMax then
            this.Flush ()
        if size > Constants.Vulkan.MeshStagingBytesMax || vertexSize <= 0 || indexSize <= 0 then
            // Large meshes retain the original one-buffer-at-a-time staging path.
            (VulkanBuffer.createVertexStagedFromMemory "Static Vertices" vertices context,
             VulkanBuffer.createIndexStagedFromMemory "Static Indices" indices context)
        else
            owner <- context
            use vertexPin = new ArrayPin<_> (vertices)
            use indexPin = new ArrayPin<_> (indices)
            // Reserve both slots before allocating resources. Transfer ownership
            // only once the pair is complete, releasing any partial allocation.
            copies.EnsureCapacity (copies.Count + 2) |> ignore<int>
            let mutable queued = false
            let vertex = VulkanBuffer.create "Static Vertices" (Vertex false) vertexSize context
            try
                let index = VulkanBuffer.create "Static Indices" (Index false) indexSize context
                try
                    let v = VulkanBuffer.stageData "Static Vertex Staging" vertexSize vertexPin.NativeInt context
                    try
                        let i = VulkanBuffer.stageData "Static Index Staging" indexSize indexPin.NativeInt context
                        copies.Add { Source = v; Target = vertex; Size = vertexSize }
                        copies.Add { Source = i; Target = index; Size = indexSize }
                        bytes <- bytes + size
                        queued <- true
                        (vertex, index)
                    finally if not queued then VulkanBuffer.destroy v context
                finally if not queued then VulkanBuffer.destroy index context
            finally if not queued then VulkanBuffer.destroy vertex context

    interface IDisposable with
        member this.Dispose () = this.Flush ()
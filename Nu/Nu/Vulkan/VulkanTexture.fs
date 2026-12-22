// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Numerics
open System.Runtime.InteropServices
open System.Threading
open FSharp.NativeInterop
open SDL
open ImageMagick
open BCnEncoder.Shared.ImageFiles
open Pfim
open Vortice.Vulkan
open Prime
open Nu

////////////////////////////////////////////
// NOTE: on Nu's texturing nomenclature - //
// Texture | Texture2d =    2d texture    //
// Texture3d =              3d texture    //
// (Cube|_)Map =            cube map      //
////////////////////////////////////////////

/// A Vulkan sampler.
type Sampler =
    private
        { VkSampler_ : VkSampler }

    member this.VkSampler =
        this.VkSampler_

    /// Create a Sampler.
    static member create name addressMode minFilter magFilter anisoFilter (context : VulkanContext) =
        let mutable info = VkSamplerCreateInfo ()
        info.magFilter <- magFilter
        info.minFilter <- minFilter
        info.mipmapMode <- VkSamplerMipmapMode.Linear
        info.addressModeU <- addressMode
        info.addressModeV <- addressMode
        info.addressModeW <- addressMode
        if anisoFilter then
            info.anisotropyEnable <- context.AnisotropySupported
            info.maxAnisotropy <- min context.MaxAnisotropy Constants.Render.TextureAnisotropyMax
        info.maxLod <- Vulkan.VK_LOD_CLAMP_NONE
        let mutable vkSampler = Unchecked.defaultof<VkSampler>
        DeviceApi.vkCreateSampler (&info, nullPtr, &vkSampler) |> Hl.check
        Hl.setObjectName VkObjectType.Sampler vkSampler.Handle name
        { VkSampler_ = vkSampler }

    /// Destroy a Sampler.
    static member destroy sampler =
        DeviceApi.vkDestroySampler (sampler.VkSampler_, nullPtr)

/// The thread on which a texture is loaded.
type TextureLoadThread =
    | RenderThread
    | TextureStreamingThread

    /// Get the vulkan resources responsible for loading textures on a thread.
    static member getResources thread (context : VulkanContext) =
        match thread with
        | RenderThread -> (context.RenderQueue, context.TransientCommandPool, context.TransientFence)
        | TextureStreamingThread -> (context.TextureQueue, context.TextureCommandPool, context.TextureFence)

/// Determines whether a texture has mipmaps, and whether they are handled manually or automatically.
type MipmapMode =
    | MipmapNone
    | MipmapManual of MipmapCount : int
    | MipmapAuto

/// Determines whether a texture is intended as an attachment, what sort, and whether to parallelize for frames in flight.
type AttachmentMode =
    | AttachmentNone
    | AttachmentColor of IsParallel : bool
    | AttachmentDepth of IsParallel : bool

    /// The VkImageAspectFlags for a given attachment mode. This is because, unlike layout transitions, image view creation only needs
    /// the *intended* image aspect e.g. depth, not every aspect contained in the format e.g. depth & stencil.
    member this.VkImageAspectFlags =
        match this with
        | AttachmentNone
        | AttachmentColor _ -> VkImageAspectFlags.Color
        | AttachmentDepth _ -> VkImageAspectFlags.Depth

/// Determines how a texture is configured based on intended usage.
type TextureType =
    | Texture2d
    | Texture2dArray of Count : int
    | Texture3d of Depth : int
    | TextureCubeMap
    | TextureCubeMapArray of Count : int

    /// The number of layers.
    member this.Layers =
        match this with
        | Texture2d -> 1
        | Texture2dArray count -> count
        | Texture3d _ -> 1
        | TextureCubeMap -> 6
        | TextureCubeMapArray count -> 6 * count

    /// The depth of the base mip level, which is 1 for all but 3d textures.
    member this.Depth =
        match this with
        | Texture2d | Texture2dArray _ | TextureCubeMap | TextureCubeMapArray _ -> 1
        | Texture3d depth -> depth
    
    /// The VkImageViewType for a given type.
    member this.VkImageViewType =
        match this with
        | Texture2d -> VkImageViewType.Image2D
        | Texture2dArray _ -> VkImageViewType.Image2DArray
        | Texture3d _ -> VkImageViewType.Image3D
        | TextureCubeMap -> VkImageViewType.ImageCube
        | TextureCubeMapArray _ -> VkImageViewType.ImageCubeArray

/// A Vulkan texture's metadata.
type TextureMetadata =
    { TextureWidth : int
      TextureHeight : int
      TextureDepth : int
      TextureTexelWidth : single
      TextureTexelHeight : single
      TextureTexelDepth : single }

    /// Make 3d texture metadata.
    static member make3d width height depth =
        { TextureWidth = width
          TextureHeight = height
          TextureDepth = depth
          TextureTexelWidth = 1.0f / single width
          TextureTexelHeight = 1.0f / single height
          TextureTexelDepth = 1.0f / single depth }

    /// Make texture metadata.
    static member make width height =
        TextureMetadata.make3d width height 1

    /// Unpopulated texture data.
    static member empty =
        { TextureWidth = 0
          TextureHeight = 0
          TextureDepth = 0
          TextureTexelWidth = 0.0f
          TextureTexelHeight = 0.0f
          TextureTexelDepth = 0.0f }

/// 3d texture data, always uncompressed rgba8, its mip levels in order from the largest, each as its resolution and its
/// bytes with its slices laid out one after another.
type Texture3dData =
    { Texture3dMips : (Vector3i * byte array) array }

/// 3d texture data operations, including reading and writing 3d textures as dds files with dx10 headers and as
/// ktx (version 1) files.
[<RequireQualifiedAccess>]
module Texture3dData =

    let [<Literal>] private DdsMagic = 0x20534444u // "DDS "
    let [<Literal>] private DdsFourCcDx10 = 0x30315844u // "DX10"
    let [<Literal>] private DdsFlagsVolume = 0x00801007u // caps, height, width, pixel format, and depth
    let [<Literal>] private DdsFlagsPitch = 0x00000008u
    let [<Literal>] private DdsFlagsMipmapCount = 0x00020000u
    let [<Literal>] private DdsPixelFormatFourCc = 0x4u
    let [<Literal>] private DdsPixelFormatRgb = 0x40u
    let [<Literal>] private DdsCapsComplex = 0x8u
    let [<Literal>] private DdsCapsTexture = 0x1000u
    let [<Literal>] private DdsCapsMipmap = 0x400000u
    let [<Literal>] private DdsCaps2Volume = 0x200000u
    let [<Literal>] private DxgiR8g8b8a8Unorm = 28u
    let [<Literal>] private DxgiR8g8b8a8UnormSrgb = 29u
    let [<Literal>] private DxgiDimensionTexture3d = 4u
    let [<Literal>] private GlUnsignedByte = 0x1401u
    let [<Literal>] private GlRgba = 0x1908u
    let [<Literal>] private GlRgba8 = 0x8058u
    let [<Uniform>] private KtxIdentifier = [|0xABuy; 0x4Buy; 0x54uy; 0x58uy; 0x20uy; 0x31uy; 0x31uy; 0xBBuy; 0x0Duy; 0x0Auy; 0x1Auy; 0x0Auy|]

    /// Compute the resolution of the mip level below one of the given resolution.
    let getMipResolution (resolution : Vector3i) =
        v3i (max 1 (resolution.X / 2)) (max 1 (resolution.Y / 2)) (max 1 (resolution.Z / 2))

    /// Compute the number of mip levels in a full chain from the given resolution down to a single texel.
    let getMipLevels (resolution : Vector3i) =
        inc (int (floor (Math.Log2 (double (max resolution.X (max resolution.Y resolution.Z))))))

    /// Compute the size in bytes of a mip level of the given resolution.
    let getMipSize (resolution : Vector3i) =
        resolution.X * resolution.Y * resolution.Z * 4

    /// Generate the mip level below 3d texture data of the given resolution by averaging each 2x2x2 block of texels, or
    /// each smaller block along an axis that's already a single texel.
    let generateMip (resolution : Vector3i) (bytes : byte array) =
        let mipResolution = getMipResolution resolution
        let mipBytes = Array.zeroCreate<byte> (getMipSize mipResolution)
        let spanX = if resolution.X > 1 then 2 else 1
        let spanY = if resolution.Y > 1 then 2 else 1
        let spanZ = if resolution.Z > 1 then 2 else 1
        let count = spanX * spanY * spanZ
        for z in 0 .. dec mipResolution.Z do
            for y in 0 .. dec mipResolution.Y do
                for x in 0 .. dec mipResolution.X do
                    for c in 0 .. dec 4 do
                        let mutable sum = 0
                        for dz in 0 .. dec spanZ do
                            for dy in 0 .. dec spanY do
                                for dx in 0 .. dec spanX do
                                    let sx = x * spanX + dx
                                    let sy = y * spanY + dy
                                    let sz = z * spanZ + dz
                                    sum <- sum + int bytes[((sz * resolution.Y + sy) * resolution.X + sx) * 4 + c]
                        mipBytes[((z * mipResolution.Y + y) * mipResolution.X + x) * 4 + c] <- byte ((sum + count / 2) / count)
        (mipResolution, mipBytes)

    /// Generate a full mip chain from 3d texture data of the given resolution, including the given data as its first
    /// level.
    let generateMips (resolution : Vector3i) (bytes : byte array) =
        let mips = Array.zeroCreate (getMipLevels resolution)
        mips[0] <- (resolution, bytes)
        for i in 1 .. dec mips.Length do
            let (resolution, bytes) = mips[dec i]
            mips[i] <- generateMip resolution bytes
        mips

    // read the mip levels of 3d texture data laid out one after another from the given reader
    let private readMips (reader : BinaryReader) (resolution : Vector3i) mipLevels =
        let mutable mipResolution = resolution
        [|for _ in 0 .. dec mipLevels do
            let size = getMipSize mipResolution
            let bytes = reader.ReadBytes size
            if bytes.Length <> size then failwith "3d texture data is truncated."
            yield (mipResolution, bytes)
            mipResolution <- getMipResolution mipResolution|]

    // attempt to read 3d texture data from a stream holding a dds file, returning None when it's not an rgba8 3d
    // texture
    let private tryReadDds (stream : Stream) (filePath : string) =
        try use reader = new BinaryReader (stream, Text.Encoding.UTF8, true)
            if stream.Length >= 128L && reader.ReadUInt32 () = DdsMagic then

                // read header
                reader.ReadUInt32 () |> ignore<uint> // size
                let flags = reader.ReadUInt32 ()
                let height = int (reader.ReadUInt32 ())
                let width = int (reader.ReadUInt32 ())
                reader.ReadUInt32 () |> ignore<uint> // pitch or linear size
                let depth = int (reader.ReadUInt32 ())
                let mipLevels = if flags &&& DdsFlagsMipmapCount <> 0u then max 1 (int (reader.ReadUInt32 ())) else (reader.ReadUInt32 () |> ignore<uint>; 1)
                stream.Position <- 80L
                let pixelFormatFlags = reader.ReadUInt32 ()
                let fourCc = reader.ReadUInt32 ()
                let bitCount = reader.ReadUInt32 ()
                let redMask = reader.ReadUInt32 ()
                stream.Position <- 112L
                let caps2 = reader.ReadUInt32 ()
                stream.Position <- 128L

                // determine whether it's an rgba8 3d texture
                let rgba8 =
                    if pixelFormatFlags &&& DdsPixelFormatFourCc <> 0u && fourCc = DdsFourCcDx10 then
                        let dxgiFormat = reader.ReadUInt32 ()
                        let dimension = reader.ReadUInt32 ()
                        stream.Position <- 148L
                        if dimension = DxgiDimensionTexture3d then
                            match dxgiFormat with
                            | DxgiR8g8b8a8Unorm | DxgiR8g8b8a8UnormSrgb -> true
                            | _ -> Log.info ("Unsupported dxgi format " + string dxgiFormat + " of 3d texture '" + filePath + "'; 3d textures must be RGBA8."); false
                        else false
                    elif caps2 &&& DdsCaps2Volume <> 0u && depth > 0 then
                        if bitCount = 32u && pixelFormatFlags &&& DdsPixelFormatRgb <> 0u && redMask = 0x000000FFu then true
                        else Log.info ("Unsupported pixel format of 3d texture '" + filePath + "'; 3d textures must be RGBA8."); false
                    else false

                // read mips
                if rgba8 then
                    let mips = readMips reader (v3i width height (max 1 depth)) mipLevels
                    Some { Texture3dMips = mips }
                else None

            else None
        with exn -> Log.info ("Could not read 3d texture '" + filePath + "' due to: " + scstring exn); None

    // attempt to read 3d texture data from a stream holding a ktx (version 1) file, returning None when it's not an
    // rgba8 3d texture
    let private tryReadKtx (stream : Stream) (filePath : string) =
        try use reader = new BinaryReader (stream, Text.Encoding.UTF8, true)
            if stream.Length >= 64L && reader.ReadBytes 12 = KtxIdentifier && reader.ReadUInt32 () = 0x04030201u then

                // read header
                reader.ReadUInt32 () |> ignore<uint> // gl type
                reader.ReadUInt32 () |> ignore<uint> // gl type size
                let glFormat = reader.ReadUInt32 ()
                let glInternalFormat = reader.ReadUInt32 ()
                reader.ReadUInt32 () |> ignore<uint> // gl base internal format
                let width = int (reader.ReadUInt32 ())
                let height = int (reader.ReadUInt32 ())
                let depth = int (reader.ReadUInt32 ())
                reader.ReadUInt32 () |> ignore<uint> // array elements
                reader.ReadUInt32 () |> ignore<uint> // faces
                let mipLevels = max 1 (int (reader.ReadUInt32 ()))
                let keyValueSize = reader.ReadUInt32 ()
                stream.Position <- 64L + int64 keyValueSize

                // determine whether it's an rgba8 3d texture
                let rgba8 =
                    if depth > 0 then
                        if glInternalFormat = GlRgba8 && glFormat = GlRgba then true
                        else Log.info ("Unsupported gl format of 3d texture '" + filePath + "'; 3d textures must be RGBA8."); false
                    else false

                // read mips, each preceded by its size and followed by padding to four bytes, their rows needing no
                // padding since rgba8 rows are always a multiple of four bytes
                if rgba8 then
                    let mutable resolution = v3i width height depth
                    let mips =
                        [|for _ in 0 .. dec mipLevels do
                            let size = int (reader.ReadUInt32 ())
                            let bytes = reader.ReadBytes size
                            if bytes.Length <> size then failwith "3d texture data is truncated."
                            reader.ReadBytes ((4 - size % 4) % 4) |> ignore<byte array>
                            if size <> getMipSize resolution then failwith "3d texture data is of an unexpected size."
                            yield (resolution, bytes)
                            resolution <- getMipResolution resolution|]
                    Some { Texture3dMips = mips }
                else None

            else None
        with exn -> Log.info ("Could not read 3d texture '" + filePath + "' due to: " + scstring exn); None

    /// Attempt to read 3d texture data from a dds or ktx file, logging why and returning None when it's not an rgba8 3d
    /// texture.
    let tryRead (filePath : string) =
        let texture3dOpt =
            try match PathF.GetExtensionLower filePath with
                | ".dds" -> use stream = File.OpenRead filePath in tryReadDds stream filePath
                | ".ktx" -> use stream = File.OpenRead filePath in tryReadKtx stream filePath
                | _ -> None
            with _ -> None
        if texture3dOpt.IsNone then Log.info ("Could not read '" + filePath + "' as a 3d texture as its name says it is.")
        texture3dOpt

    /// Write 3d texture data to a dds file with a dx10 header.
    let writeDds (filePath : string) (texture3d : Texture3dData) =
        let (resolution, _) = texture3d.Texture3dMips[0]
        use stream = File.Create filePath
        use writer = new BinaryWriter (stream)
        writer.Write DdsMagic                                                   // identifier
        writer.Write 124u                                                       // header size
        writer.Write (DdsFlagsVolume ||| DdsFlagsMipmapCount ||| DdsFlagsPitch) //
        writer.Write (uint resolution.Y)                                        // height
        writer.Write (uint resolution.X)                                        // width
        writer.Write (uint (resolution.X * 4))                                  // pitch
        writer.Write (uint resolution.Z)                                        // depth
        writer.Write (uint texture3d.Texture3dMips.Length)                      // mipmap count
        for _ in 0 .. dec 11 do writer.Write 0u                                 // reserved
        writer.Write 32u                                                        // pixel format size
        writer.Write DdsPixelFormatFourCc                                       //
        writer.Write DdsFourCcDx10                                              //
        for _ in 0 .. dec 5 do writer.Write 0u                                  // bit count and masks
        writer.Write (DdsCapsComplex ||| DdsCapsTexture ||| DdsCapsMipmap)      //
        writer.Write DdsCaps2Volume                                             //
        for _ in 0 .. dec 3 do writer.Write 0u                                  // caps 3, caps 4, and reserved
        writer.Write DxgiR8g8b8a8Unorm                                          //
        writer.Write DxgiDimensionTexture3d                                     //
        writer.Write 0u                                                         // misc flags
        writer.Write 1u                                                         // array size
        writer.Write 0u                                                         // misc flags 2
        for (_, bytes) in texture3d.Texture3dMips do writer.Write bytes         //

    /// Write 3d texture data to a ktx (version 1) file.
    /// Implementation based on https://registry.khronos.org/KTX/specs/1.0/ktxspec.v1.html
    let writeKtx (filePath : string) (texture3d : Texture3dData) =
        let (resolution, _) = texture3d.Texture3dMips[0]
        use stream = File.Create filePath
        use writer = new BinaryWriter (stream)
        writer.Write KtxIdentifier                          // identifier
        writer.Write 0x04030201u                            // endianness
        writer.Write GlUnsignedByte                         //
        writer.Write 1u                                     // gl type size
        writer.Write GlRgba                                 // gl format
        writer.Write GlRgba8                                // gl internal format
        writer.Write GlRgba                                 // gl base internal format
        writer.Write (uint resolution.X)                    //
        writer.Write (uint resolution.Y)                    //
        writer.Write (uint resolution.Z)                    //
        writer.Write 0u                                     // array elements
        writer.Write 1u                                     // faces
        writer.Write (uint texture3d.Texture3dMips.Length)  //
        writer.Write 0u                                     // key-value data size
        for (_, bytes) in texture3d.Texture3dMips do
            writer.Write (uint bytes.Length)                // mip size
            writer.Write bytes                              // mip data

/// Describes data loaded from a texture. Mipmap data is of a 3d texture when its metadata's depth is greater than 1,
/// each of its mipmaps halving that depth.
type TextureData =
    | TextureDataDotNet of Metadata : TextureMetadata * Bytes : byte array
    | TextureDataMipmap of Metadata : TextureMetadata * BlockCompressed : bool * Bytes : byte array * Mipmaps : (Vector2i * byte array) array
    | TextureDataNative of Metadata : TextureMetadata * TextureDataPtr : nativeint * Disposer : IDisposable
    
    /// Whether the texture can be loaded lazily.
    member this.LazyLoadable =
        match this with
        | TextureDataDotNet (_, _) -> false
        | TextureDataMipmap (_, _, _, _) -> true
        | TextureDataNative (_, _, _) -> false
    
    /// The metadata portion of this texture data.
    member this.Metadata =
        match this with
        | TextureDataDotNet (metadata, _) -> metadata
        | TextureDataMipmap (metadata, _, _, _) -> metadata
        | TextureDataNative (metadata, _, _) -> metadata
    
    /// The texture byte data.
    member this.Bytes =
        match this with
        | TextureDataDotNet (_, bytes) -> (false, bytes)
        | TextureDataMipmap (_, compressed, bytes, _) -> (compressed, bytes)
        | TextureDataNative (metadata, textureDataPtr, _) ->
            let bytes = Array.zeroCreate<byte> (metadata.TextureWidth * metadata.TextureHeight * sizeof<uint>)
            Marshal.Copy (textureDataPtr, bytes, 0, bytes.Length)
            (false, bytes)

    /// Make uploadable mipmap texture data from 3d texture data, its metadata describing its largest mip level.
    static member makeFromTexture3dData (texture3d : Texture3dData) =
        let (resolution, bytes) = texture3d.Texture3dMips[0]
        let metadata = TextureMetadata.make3d resolution.X resolution.Y resolution.Z
        let mipmaps = texture3d.Texture3dMips |> Array.tail |> Array.map (fun (resolution, bytes) -> (resolution.V2i, bytes))
        TextureDataMipmap (metadata, false, bytes, mipmaps)

    static member private tryCreateFromBitmap (bitmap : Drawing.Bitmap) (source : IDisposable) =
        let data = bitmap.LockBits (Drawing.Rectangle (0, 0, bitmap.Width, bitmap.Height), Drawing.Imaging.ImageLockMode.ReadOnly, Drawing.Imaging.PixelFormat.Format32bppArgb)
        let metadata = TextureMetadata.make bitmap.Width bitmap.Height
        let scan0 = data.Scan0
        Some (TextureDataNative (metadata, scan0, { new IDisposable with member this.Dispose () = bitmap.UnlockBits data; bitmap.Dispose (); source.Dispose () })) // NOTE: calling UnlockBits explicitly since I can't figure out if Dispose does.

    static member private tryCreateFromSurface (unconvertedPtr : SDL_Surface nativeptr) =
        let format = SDL_PixelFormat.SDL_PIXELFORMAT_ARGB8888 // seems to be the right format on Ubuntu...
        if NativePtr.notNullPtr unconvertedPtr then
            let unconverted = NativePtr.toByRef unconvertedPtr
            let metadata = TextureMetadata.make unconverted.w unconverted.h
            if unconverted.format <> format then
                let convertedPtr = SDL3.SDL_ConvertSurface (unconvertedPtr, format)
                let converted = NativePtr.toByRef convertedPtr
                SDL3.SDL_DestroySurface unconvertedPtr // no longer need this
                Some (TextureDataNative (metadata, converted.pixels, { new IDisposable with member this.Dispose () = SDL3.SDL_DestroySurface convertedPtr }))
            else Some (TextureDataNative (metadata, unconverted.pixels, { new IDisposable with member this.Dispose () = SDL3.SDL_DestroySurface unconvertedPtr }))
        else None

    /// Attempt to create uploadable texture data from the bytes of an image file, such as one embedded in a model.
    static member tryCreateFromBytes (bytes : byte array) =
        let platform = Environment.OSVersion.Platform
        if platform = PlatformID.Win32NT || platform = PlatformID.Win32Windows then
            try let stream = new MemoryStream (bytes) // NOTE: a bitmap reads from its stream for its lifetime.
                TextureData.tryCreateFromBitmap (new Drawing.Bitmap (stream)) stream
            with _ -> None
        else
            use bytesPin = new ArrayPin<_> (bytes)
            let stream = SDL3.SDL_IOFromConstMem (bytesPin.NativeInt, unativeint bytes.Length)
            TextureData.tryCreateFromSurface (SDL3_image.IMG_Load_IO (stream, true))

    /// Attempt to create uploadable texture data from the given file path.
    static member tryCreate minimal (filePath : string) =
        if File.Exists filePath then

            // determine platform and file extension
            let platform = Environment.OSVersion.Platform
            let fileExtension = PathF.GetExtensionLower filePath

            // attempt to load data as an uncompressed 3d texture when its name says it's one, skipping its largest mips
            // when minimal as with other textures
            if (fileExtension = ".dds" || fileExtension = ".ktx") && Hl.inferTexture3d filePath then
                match Texture3dData.tryRead filePath with
                | Some texture3d ->
                    let texture3d =
                        if minimal && texture3d.Texture3dMips.Length > Constants.Render.TextureMinimalMipmapIndex
                        then { Texture3dMips = Array.skip Constants.Render.TextureMinimalMipmapIndex texture3d.Texture3dMips }
                        else texture3d
                    Some (TextureData.makeFromTexture3dData texture3d)
                | None -> None

            // attempt to load data as dds (compressed or uncompressed)
            elif fileExtension = ".dds" then
                try use fileStream = File.OpenRead filePath
                    let config = PfimConfig (decompress = false)
                    use dds = Dds.Create (fileStream, config)
                    if dds.Compressed then
                        if int dds.Header.MipMapCount <= 1 && (dds.Width > 4 || dds.Height > 4) then
                            Log.info ("Block-compressed texture '" + filePath + "' has no mipmaps and will be rendered without mip filtering; consider exporting it with mipmaps.")
                        let (resolution, bytes, mipmapBytesArray) = Hl.formatCompressedPfdds minimal dds
                        let metadata = TextureMetadata.make resolution.X resolution.Y
                        Some (TextureDataMipmap (metadata, true, bytes, mipmapBytesArray))
                    else
                        match Hl.tryFormatUncompressedPfimage minimal dds with
                        | Some (resolution, bytes, mipmapBytesArray) ->
                            let metadata = TextureMetadata.make resolution.X resolution.Y
                            Some (TextureDataMipmap (metadata, false, bytes, mipmapBytesArray))
                        | None -> None
                with _ -> None

            // attempt to load data as ktx (compressed or uncompressed)
            elif fileExtension = ".ktx" then
                try use fileStream = File.OpenRead filePath
                    let ktx = KtxFile.Load fileStream
                    let compressed = Hl.detectTextureCompressionKtx ktx
                    let bytesArray =
                        ktx.MipMaps
                        |> Array.ofSeq
                        |> Array.map (fun mip ->
                            let resolution = v2i (int mip.Width) (int mip.Height)
                            let bytes = mip.Faces[0].Data
                            (resolution, bytes))
                    match bytesArray with
                    | [|(resolution, _)|] when compressed && (resolution.X > 4 || resolution.Y > 4) ->
                        Log.info ("Block-compressed texture '" + filePath + "' has no mipmaps and will be rendered without mip filtering; consider exporting it with mipmaps.")
                    | _ -> ()
                    if minimal && bytesArray.Length > Constants.Render.TextureMinimalMipmapIndex then
                        let bytesArray = Array.skip Constants.Render.TextureMinimalMipmapIndex bytesArray
                        let (resolution, bytes) = Array.head bytesArray
                        let metadata = TextureMetadata.make resolution.X resolution.Y
                        Some (TextureDataMipmap (metadata, compressed, bytes, Array.tail bytesArray))
                    else
                        let (resolution, bytes) = Array.head bytesArray
                        let metadata = TextureMetadata.make resolution.X resolution.Y
                        Some (TextureDataMipmap (metadata, compressed, bytes, Array.tail bytesArray))
                with _ -> None
        
            // attempt to load data as tga
            elif fileExtension = ".tga" then
                try let image = Pfimage.FromFile filePath
                    match Hl.tryFormatUncompressedPfimage false image with
                    | Some (resolution, bytes, _) ->
                        let metadata = TextureMetadata.make resolution.X resolution.Y
                        Some (TextureDataDotNet (metadata, bytes))
                    | None -> None
                with _ -> None

            // attempt to load data as any format supported by Drawing.Bitmap on Windows
            elif platform = PlatformID.Win32NT || platform = PlatformID.Win32Windows then
                match PathF.GetExtensionLower filePath with
                | ImageExtension _ ->
                    try TextureData.tryCreateFromBitmap (new Drawing.Bitmap (filePath)) { new IDisposable with member this.Dispose () = () }
                    with _ -> None
                | _ -> None

            // attempt to load data as any format supported by SDL_image on any device
            else TextureData.tryCreateFromSurface (SDL3_image.IMG_Load (PathF.GetFullPath filePath))

        else None
    
    /// Manual destruction.
    static member destroy data =
        match data with
        | TextureDataDotNet (_, _) -> ()
        | TextureDataMipmap (_, _, _, _) -> ()
        | TextureDataNative (_, _, disposer) -> disposer.Dispose ()

    /// Attempt to read the pixels of the image file at the given path as colors in [0, 1], its first row first,
    /// decompressing it when it's a block-compressed dds.
    /// TODO: see if we can find a more appropriate place to put this function.
    static member tryGetPixels (filePath : string) =
        let toPixels (resolution : Vector2i) (bytes : byte array) = // from bgra bytes
            let scalar = 1.0f / single Byte.MaxValue
            let pixels = Array.init (resolution.X * resolution.Y) (fun i ->
                v4 (single bytes[i * 4 + 2] * scalar) (single bytes[i * 4 + 1] * scalar) (single bytes[i * 4] * scalar) (single bytes[i * 4 + 3] * scalar))
            (resolution, pixels)
        match TextureData.tryCreate false filePath with
        | Some textureData ->
            let metadata = textureData.Metadata
            let (compressed, bytes) = textureData.Bytes
            TextureData.destroy textureData
            if not compressed then Some (toPixels (v2i metadata.TextureWidth metadata.TextureHeight) bytes)
            elif PathF.GetExtensionLower filePath = ".dds" then
                try use fileStream = File.OpenRead filePath
                    use dds = Dds.Create (fileStream, PfimConfig (decompress = true))
                    Hl.tryFormatUncompressedPfimageTexture dds.Format dds.Height dds.Stride dds.Data
                    |> Option.map (toPixels (v2i dds.Width dds.Height))
                with exn -> Log.infoOnce ("Could not decompress image '" + filePath + "' due to: " + scstring exn); None
            else Log.infoOnce ("Image '" + filePath + "' must be uncompressed or dds."); None
        | None -> None

/// Wraps a vulkan texture in the various ways that vulkan provides.
type TextureWrapper =
    { Image : VkImage
      Allocation : VmaAllocation
      ImageView : VkImageView
      LayerViews : VkImageView array
      SubViews : VkImageView array2d
      TextureMetadata : TextureMetadata
      StagingBuffers : VulkanBuffer List }

    static member private createImage name vkFormat extent mipLevels (textureType : TextureType) usageFlags (context : VulkanContext) =
        let mutable imageInfo = VkImageCreateInfo ()
        if textureType.IsTextureCubeMap || textureType.IsTextureCubeMapArray then imageInfo.flags <- VkImageCreateFlags.CubeCompatible
        imageInfo.imageType <- if textureType.IsTexture3d then VkImageType.Image3D else VkImageType.Image2D
        imageInfo.format <- vkFormat
        imageInfo.extent <- extent
        imageInfo.mipLevels <- uint mipLevels
        imageInfo.arrayLayers <- uint textureType.Layers
        imageInfo.samples <- VkSampleCountFlags.Count1
        imageInfo.tiling <- VkImageTiling.Optimal
        imageInfo.usage <- usageFlags
        imageInfo.sharingMode <- VkSharingMode.Exclusive
        imageInfo.initialLayout <- Undefined.VkImageLayout
        let mutable allocInfo = VmaAllocationCreateInfo (usage = VmaMemoryUsage.AutoPreferDevice)
        let mutable image = Unchecked.defaultof<VkImage>
        let mutable allocation = Unchecked.defaultof<VmaAllocation>
        let mutable allocationInfo = Unchecked.defaultof<VmaAllocationInfo>
        Vma.vmaCreateImage (context.VmaAllocator, &&imageInfo, &&allocInfo, &image, &allocation, &allocationInfo) |> Hl.check
        Hl.reportImageMemoryChange (int64 allocationInfo.size)
        Hl.setObjectName VkObjectType.Image image.Handle name
        if Hl.DebugUtilsEnabled then Vma.vmaSetAllocationName (context.VmaAllocator, allocation, name)
        (image, allocation)

    static member private destroyImage texture (context : VulkanContext) =

        // destroy image
        let mutable allocationInfo = VmaAllocationInfo ()
        Vma.vmaGetAllocationInfo (context.VmaAllocator, texture.Allocation, &&allocationInfo)
        DeviceApi.vkDestroyImageView (texture.ImageView, nullPtr)
        for i in 0 .. dec (texture.LayerViews.Length) do
            DeviceApi.vkDestroyImageView (texture.LayerViews[i], nullPtr)
        for i in 0 .. dec (texture.SubViews.GetLength 0) do
            for j in 0 .. dec (texture.SubViews.GetLength 1) do
                DeviceApi.vkDestroyImageView (texture.SubViews[i, j], nullPtr)
        Vma.vmaDestroyImage (context.VmaAllocator, texture.Image, texture.Allocation)
        Hl.reportImageMemoryChange -(int64 allocationInfo.size)

    /// Create a texture wrapper.
    static member create name pixelFormat (internalFormat : Vulkan.ImageFormat) metadata mipLevels (attachmentMode : AttachmentMode) (textureType : TextureType) usageFlags (context : VulkanContext) =

        // create image
        let extent = VkExtent3D (metadata.TextureWidth, metadata.TextureHeight, textureType.Depth)
        let (image, allocation) = TextureWrapper.createImage name internalFormat.VkFormat extent mipLevels textureType usageFlags context

        // create image view
        let imageView = Hl.createImageView (name + " View") pixelFormat internalFormat.VkFormat 0 mipLevels 0 textureType.Layers textureType.VkImageViewType attachmentMode.VkImageAspectFlags image

        // create layer views
        let layerViews =
            if attachmentMode.IsAttachmentColor && textureType.Layers > 1 then
                let layerViews = Array.zeroCreate<VkImageView> textureType.Layers
                for i in 0 .. dec textureType.Layers do
                    layerViews[i] <- Hl.createImageView (name + " Layer " + string i) pixelFormat internalFormat.VkFormat 0 mipLevels i 1 VkImageViewType.Image2D attachmentMode.VkImageAspectFlags image
                layerViews
            else Array.zeroCreate<VkImageView> 0

        // create sub views
        let subViews =
            if attachmentMode.IsAttachmentColor && mipLevels * textureType.Layers > 1 then
                let subViews = Array2D.zeroCreate<VkImageView> mipLevels textureType.Layers
                for i in 0 .. dec mipLevels do
                    for j in 0 .. dec textureType.Layers do
                        subViews[i, j] <- Hl.createImageView (name + " Mip " + string i + " Layer " + string j) pixelFormat internalFormat.VkFormat i 1 j 1 VkImageViewType.Image2D attachmentMode.VkImageAspectFlags image
                subViews
            else Array2D.zeroCreate<VkImageView> 0 0

        // transition layout as appropriate
        // NOTE: DJL: we use render thread here as attachments are not intended for lazy loading.
        match attachmentMode with
        | AttachmentNone -> ()
        | AttachmentColor _ | AttachmentDepth _ ->
            let (queue, pool, fence) = TextureLoadThread.getResources RenderThread context
            let commandBuffer = Hl.createTransientCommandBuffer "Attachment Layout Transition" pool
            match attachmentMode with
            | AttachmentColor _ -> Hl.recordTransitionLayout true mipLevels 0 textureType.Layers internalFormat.VkImageAspectFlags Undefined ColorAttachmentRead image commandBuffer
            | AttachmentDepth _ -> Hl.recordTransitionLayout true mipLevels 0 textureType.Layers internalFormat.VkImageAspectFlags Undefined DepthAttachmentRead image commandBuffer
            | _ -> ()
            ConcurrentCommandQueue.runTransient commandBuffer pool fence queue

        // fin
        { Image = image
          Allocation = allocation
          ImageView = imageView
          LayerViews = layerViews
          SubViews = subViews
          TextureMetadata = metadata
          StagingBuffers = List () }

    /// Destroy a texture wrapper.
    static member destroy texture (context : VulkanContext) =

        // destroy any utilized staging buffers
        for i in 0 .. dec texture.StagingBuffers.Count do
            VulkanBuffer.destroy texture.StagingBuffers[i] context

        // destroy image
        TextureWrapper.destroyImage texture context

/// An internal representation of a texture as managed by Vulkan.
type [<CustomEquality; NoComparison>] TextureInternal =
    private
        { Id_ : uint32
          Name_ : string
          ImageFormat_ : Vulkan.ImageFormat
          PixelFormat_ : PixelFormat
          MipLevels_ : int
          ImageUsages_ : VkImageUsageFlags
          AttachmentMode_ : AttachmentMode
          TextureType_ : TextureType
          mutable TextureMetadata_ : TextureMetadata
          mutable TextureWrapper_ : TextureWrapper }

    /// The id.
    member this.Id = this.Id_

    /// The name given to the texture's vulkan objects for debugging and profiling tools.
    member this.Name = this.Name_

    /// The image format.
    member this.ImageFormat = this.ImageFormat_

    /// The mip level count.
    member this.MipLevels = this.MipLevels_

    /// The number of layer used in this type of texture.
    member this.Layers = this.TextureType_.Layers

    /// The type of texture.
    member this.TextureType = this.TextureType_

    /// The image.
    member this.Image = this.TextureWrapper_.Image

    /// The image view.
    member this.ImageView = this.TextureWrapper_.ImageView

    /// The image views for each layer.
    member this.LayerViews = this.TextureWrapper_.LayerViews

    /// The image views for each mip level and layer.
    member this.SubViews = this.TextureWrapper_.SubViews

    /// Metadata describing the texture.
    member this.TextureMetadata = this.TextureMetadata_

    /// Determine which image usage flags to use.
    static member private inferImageUsageFlags (mipmapMode : MipmapMode) (attachmentMode : AttachmentMode) optionalUsageFlags =
        (if mipmapMode.IsMipmapAuto then VkImageUsageFlags.TransferSrc else VkImageUsageFlags.None) |||
        (if attachmentMode.IsAttachmentNone then VkImageUsageFlags.TransferDst else VkImageUsageFlags.None) |||
        (if attachmentMode.IsAttachmentNone then VkImageUsageFlags.Sampled else VkImageUsageFlags.None) |||
        (if attachmentMode.IsAttachmentColor then VkImageUsageFlags.ColorAttachment else VkImageUsageFlags.None) |||
        (if attachmentMode.IsAttachmentDepth then VkImageUsageFlags.DepthStencilAttachment else VkImageUsageFlags.None) |||
        optionalUsageFlags

    /// Create a TextureInternal.
    static member create name mipmapMode attachmentMode textureType optionalUsageFlags (internalFormat : Vulkan.ImageFormat) pixelFormat metadata (context : VulkanContext) =

        // determine mip levels
        let mipLevels =
            match mipmapMode with
            | MipmapNone -> 1
            | MipmapManual mips ->
                match attachmentMode with
                | AttachmentNone
                | AttachmentColor _ ->
                    if mips = 1 then Log.infoOnce "Only 1 mip level specified for texture so will be treated as un-mipmapped."
                    mips
                | AttachmentDepth _ ->
                    Log.infoOnce "Mipmaps not supported for depth texture."; 1
            | MipmapAuto ->
                match attachmentMode with
                | AttachmentNone ->

                    // check that hardware supports mipmap generation; this is done here to prevent unused (i.e. blank) mip levels
                    let mutable formatProperties = Unchecked.defaultof<VkFormatProperties>
                    InstanceApi.vkGetPhysicalDeviceFormatProperties (context.PhysicalDevice.VkPhysicalDevice, internalFormat.VkFormat, &formatProperties)
                    let mipGenSupport = formatProperties.optimalTilingFeatures &&& VkFormatFeatureFlags.SampledImageFilterLinear <> VkFormatFeatureFlags.None
                    
                    // calculate mip levels
                    if mipGenSupport
                    then max metadata.TextureWidth metadata.TextureHeight |> Math.Log2 |> floor |> inc |> int
                    else Log.errorOnce "Graphics device does not support mipmap generation for some used image format(s)."; 1
                
                | _ -> Log.infoOnce "Automatic mipmap generation not supported for attachment texture."; 1
        
        // create vulkan texture
        let usageFlags = TextureInternal.inferImageUsageFlags mipmapMode attachmentMode optionalUsageFlags
        let textureWrapper = TextureWrapper.create name pixelFormat internalFormat metadata mipLevels attachmentMode textureType usageFlags context

        // make internal texture
        let textureInternal =
            { Id_ = Hl.genTextureId ()
              Name_ = name
              ImageFormat_ = internalFormat
              PixelFormat_ = pixelFormat
              MipLevels_ = mipLevels
              ImageUsages_ = usageFlags
              AttachmentMode_ = attachmentMode
              TextureType_ = textureType
              TextureWrapper_ = textureWrapper
              TextureMetadata_ = metadata }

        // fin
        textureInternal

    /// Create an empty TextureInternal.
    /// NOTE: this is for fast empty texture creation. It is not preferred for TextureInternal.empty, which is created
    /// from Assets.Default.Image.
    static member createEmpty (context : VulkanContext) =
        TextureInternal.create
            "Empty Texture" MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None
            Uncompressed.ImageFormat Uncompressed.PixelFormat (TextureMetadata.make 32 32) context

    /// Create an internal texture representation from existing texture data.
    /// NOTE: this function will destroy textureData.
    static member createFromData name mipmaps (compression : TextureCompression) textureData thread context =

        // upload data to vulkan as appropriate
        match textureData with
        | TextureDataDotNet (metadata, bytes) ->
            let mipmapMode = if mipmaps then MipmapAuto else MipmapNone
            let textureInternal = TextureInternal.create name mipmapMode AttachmentNone Texture2d VkImageUsageFlags.None compression.ImageFormat compression.PixelFormat metadata context
            TextureInternal.uploadArray metadata 0 0 bytes thread textureInternal context
            if mipmaps then TextureInternal.generateMipmaps metadata 0 thread textureInternal context
            textureInternal
        | TextureDataMipmap (metadata, blockCompressed, bytes, mipmapBytesArray) ->

            // handle all compression scenarios
            let compression =
                if blockCompressed then
                    if compression.IsUncompressed then
                        Log.info "Potential inadvertent block-compression of texture (place a breakpoint here for more detail)."
                        ColorCompression // continue with compression in order to avoid AVE
                    else compression
                else Uncompressed
        
            // a texture whose metadata has depth is a 3d texture
            let textureType = if metadata.TextureDepth > 1 then Texture3d metadata.TextureDepth else Texture2d

            // if pregenerated mipmap images are available then that determines texture mipmaps, otherwise determined by
            // parameter as usual, except that mipmaps aren't generated for 3d textures or for block-compressed textures
            // (which can't be blitted to)
            let mipmapMode =
                if mipmapBytesArray.Length > 0 then
                    MipmapManual (inc mipmapBytesArray.Length)
                elif mipmaps && textureType.IsTexture2d && not blockCompressed then
                    MipmapAuto
                else MipmapNone

            // create texture and upload original image
            let pixelFormat = if textureType.IsTexture3d then Rgba else compression.PixelFormat // 3d data comes in as rgba
            let textureInternal = TextureInternal.create name mipmapMode AttachmentNone textureType VkImageUsageFlags.None compression.ImageFormat pixelFormat metadata context
            TextureInternal.uploadArray metadata 0 0 bytes thread textureInternal context

            // populate mipmaps as determined, each halving the depth of a 3d texture
            match mipmapMode with
            | MipmapNone -> ()
            | MipmapManual mipLevels ->
                let mutable mipmapIndex = 0
                while mipmapIndex < mipLevels - 1 do
                    let (mipmapResolution, mipmapBytes) = mipmapBytesArray[mipmapIndex]
                    let mipmapDepth = max 1 (metadata.TextureDepth >>> inc mipmapIndex)
                    let metadata = TextureMetadata.make3d mipmapResolution.X mipmapResolution.Y mipmapDepth
                    TextureInternal.uploadArray metadata (inc mipmapIndex) 0 mipmapBytes thread textureInternal context
                    mipmapIndex <- inc mipmapIndex
            | MipmapAuto -> TextureInternal.generateMipmaps metadata 0 thread textureInternal context
        
            // fin
            textureInternal

        | TextureDataNative (metadata, bytesPtr, disposer) ->
            use _ = disposer
            let mipmapMode = if mipmaps then MipmapAuto else MipmapNone
            let textureInternal = TextureInternal.create name mipmapMode AttachmentNone Texture2d VkImageUsageFlags.None compression.ImageFormat compression.PixelFormat metadata context
            TextureInternal.upload metadata 0 0 bytesPtr thread textureInternal context
            if mipmaps then TextureInternal.generateMipmaps metadata 0 thread textureInternal context
            textureInternal

    /// Attempt to create an internal texture representation from a file.
    static member tryCreate minimal mipmaps (compression : TextureCompression) filePath thread context =
        match TextureData.tryCreate minimal filePath with
        | Some textureData ->
            let texture = TextureInternal.createFromData filePath mipmaps compression textureData thread context
            Right texture
        | None -> Left ("Missing file or unloadable texture data '" + filePath + "'.")

    /// Destroy TextureInternal.
    static member destroy (textureInternal : TextureInternal) (context : VulkanContext) =
        TextureWrapper.destroy textureInternal.TextureWrapper_ context

    /// Check that the current texture size is the same as the given size, resizing if necessary. If used, must be called every frame.
    static member updateSize textureMetadata (textureInternal : TextureInternal) (context : VulkanContext) =
        if  textureMetadata.TextureWidth <> textureInternal.TextureMetadata_.TextureWidth ||
            textureMetadata.TextureHeight <> textureInternal.TextureMetadata_.TextureHeight then
            let textureWrapper = TextureWrapper.create textureInternal.Name_ textureInternal.PixelFormat_ textureInternal.ImageFormat_ textureMetadata textureInternal.MipLevels_ textureInternal.AttachmentMode_ textureInternal.TextureType_ textureInternal.ImageUsages_ context
            ConcurrentCommandQueue.waitIdle context.RenderQueue // frames in flight may still be using the old texture
            TextureWrapper.destroy textureInternal.TextureWrapper_ context
            textureInternal.TextureWrapper_ <- textureWrapper
            textureInternal.TextureMetadata_ <- textureMetadata
    
    /// Record commands to upload pixel data to TextureInternal, all of a 3d texture's slices when it has depth.
    /// Can only be done once.
    static member uploadAsync commandBuffer metadata mipLevel layer pixels (textureInternal : TextureInternal) (context : VulkanContext) =
        match textureInternal.AttachmentMode_ with
        | AttachmentNone ->
            let uploadSize = ImageFormat.getImageSize metadata.TextureWidth metadata.TextureHeight textureInternal.ImageFormat_ * metadata.TextureDepth
            let stagingBuffer = VulkanBuffer.stageData (textureInternal.Name_ + " Staging") uploadSize pixels context
            textureInternal.TextureWrapper_.StagingBuffers.Add stagingBuffer
            if textureInternal.TextureType_.IsTexture3d
            then Hl.recordCopyBufferToImage3d commandBuffer metadata.TextureWidth metadata.TextureHeight metadata.TextureDepth mipLevel stagingBuffer.VkBuffer textureInternal.Image
            else Hl.recordCopyBufferToImage commandBuffer metadata.TextureWidth metadata.TextureHeight mipLevel layer 0UL stagingBuffer.VkBuffer textureInternal.Image
        | AttachmentColor _
        | AttachmentDepth _ -> Log.warn "Upload not supported for attachment texture."

    /// Upload pixel data to TextureInternal. Can only be done once.
    static member upload metadata mipLevel layer pixels thread (textureInternal : TextureInternal) (context : VulkanContext) =

        // upload pixel data
        let (queue, pool, fence) = TextureLoadThread.getResources thread context
        let commandBuffer = Hl.createTransientCommandBuffer "Texture Upload" pool
        TextureInternal.uploadAsync commandBuffer metadata mipLevel layer pixels textureInternal context
        ConcurrentCommandQueue.runTransient commandBuffer pool fence queue

        // destroy staging buffer (only) when it was created by async function in synchronous context to prevent
        // massive waste of vram
        if textureInternal.AttachmentMode_.IsAttachmentNone then
            let lastIndex = dec textureInternal.TextureWrapper_.StagingBuffers.Count
            VulkanBuffer.destroy textureInternal.TextureWrapper_.StagingBuffers[lastIndex] context
            textureInternal.TextureWrapper_.StagingBuffers.RemoveAt lastIndex

    /// Record commands to upload array of pixel data to TextureInternal. Can only be done once.
    static member uploadArrayAsync commandBuffer metadata mipLevel layer (array : 'a array) textureInternal context =
        use arrayPin = new ArrayPin<_> (array)
        TextureInternal.uploadAsync commandBuffer metadata mipLevel layer arrayPin.NativeInt textureInternal context

    /// Upload array of pixel data to TextureInternal. Can only be done once.
    static member uploadArray metadata mipLevel layer (array : byte array) thread textureInternal context =
        use arrayPin = new ArrayPin<_> (array)
        TextureInternal.upload metadata mipLevel layer arrayPin.NativeInt thread textureInternal context

    /// Generate mipmaps in TextureInternal. Can be done only once, after upload to (only) mip level 0.
    static member generateMipmaps metadata layer thread (textureInternal : TextureInternal) (context : VulkanContext) =
        if textureInternal.MipLevels > 1 then
            let (queue, pool, fence) = TextureLoadThread.getResources thread context
            let commandBuffer = Hl.createTransientCommandBuffer "Mipmap Generation" pool
            Hl.recordGenerateMipmaps commandBuffer metadata.TextureWidth metadata.TextureHeight textureInternal.MipLevels layer textureInternal.Image
            ConcurrentCommandQueue.runTransient commandBuffer pool fence queue
        else Log.warn "Mipmap generation attempted on texture with only one mip level."

    // Both preview and full loads otherwise allocate a complete DDS plus a
    // copy of each mip. Seek past unused levels and reuse one buffer for
    // tightly packed BC3 colour images. Keep other layouts on the decoder.
    static member internal tryStreamBc3 minimal (path : string) compression thread context =
        // Nu selects ASTC on Android, iOS and macOS. Only stream DDS data when the selected format is BC3.
        if compression <> ColorCompression || compression.ImageFormat <> Bc3 ||
           not (path.EndsWith (".dds", StringComparison.OrdinalIgnoreCase)) ||
           Hl.inferTexture3d path then None
        else
            try
                // Read one header, seek and read directly into the pooled
                // transfer buffer. A second per-file read buffer adds garbage.
                use source = new FileStream (path, FileMode.Open, FileAccess.Read, FileShare.Read, 1)
                let header = Array.zeroCreate<byte> 128 // four-byte DDS signature followed by the 124-byte legacy header
                let field (offset : int) = System.Buffers.Binary.BinaryPrimitives.ReadInt32LittleEndian (header.AsSpan (offset, sizeof<int>))
                // Byte offsets in the legacy DDS header include its four-byte magic.
                let read = source.ReadAtLeast (header.AsSpan (), header.Length, false)
                let ddsMagic = 0x20534444 // little-endian DDS signature including the trailing space
                let pixelFormatBytes = 32 // size of DDS_PIXELFORMAT in the header
                let fourCcFlag = 0x4 // DDPF_FOURCC identifies a format by its four-character code
                let dxt5 = 0x35545844 // little-endian DXT5 code for BC3
                let w, h, levels = field 16, field 12, field 28
                let pixelFormatSize, flags, fourCc = field 76, field 80, field 84
                let caps2, depth = field 112, field 24
                if read <> header.Length || field 0 <> ddsMagic || field 4 <> header.Length - sizeof<int> ||
                   pixelFormatSize <> pixelFormatBytes || flags <> fourCcFlag ||
                   fourCc <> dxt5 || caps2 <> 0 || depth <> 0 ||
                   w < 1 || h < 1 || max w h > Constants.Render.Bc3StreamDimensionMax ||
                   levels < 2 || levels > Constants.Render.Bc3StreamMipLevelsMax || min w h >>> (levels - 1) < 1 then None
                else
                    // BC3 stores each 4x4 block in 16 bytes, including partial edge blocks.
                    let block = 4
                    let blockBytes = 16
                    let blocks n = (n + block - 1) / block
                    let size i = blocks (w >>> i) * blocks (h >>> i) * blockBytes
                    let mutable length = int64 header.Length
                    for i in 0 .. levels - 1 do length <- length + int64 (size i)
                    if length <> source.Length then None
                    else
                        let pool = System.Buffers.ArrayPool<byte>.Shared
                        // Match formatCompressedPfdds, including its minimum block size.
                        let mutable validLevels = levels
                        while validLevels > 1 && min w h >>> (validLevels - 1) < block do
                            validLevels <- validLevels - 1
                        let preview = max 1 Constants.Render.TextureMinimalMipmapIndex
                        let first = if minimal && preview < validLevels then preview else 0
                        for i in 0 .. first - 1 do
                            source.Seek (int64 (size i), SeekOrigin.Current) |> ignore<int64>
                        let buffer = pool.Rent (size first)
                        try
                            let texture = TextureInternal.create path (MipmapManual (validLevels - first)) AttachmentNone Texture2d
                                              VkImageUsageFlags.None Bc3 ColorCompression.PixelFormat
                                              (TextureMetadata.make (w >>> first) (h >>> first)) context
                            let mutable complete = false
                            try
                                let mutable level = first
                                let mutable reading = true
                                while reading && level < validLevels do
                                    let count = size level
                                    reading <- source.ReadAtLeast (buffer.AsSpan (0, count), count, false) = count
                                    if reading then
                                        let metadata = TextureMetadata.make (w >>> level) (h >>> level)
                                        TextureInternal.uploadArray metadata (level - first) 0 buffer thread texture context
                                        level <- inc level
                                complete <- level = validLevels
                                if complete then Some texture else None
                            finally if not complete then TextureInternal.destroy texture context
                        finally pool.Return buffer
            with :? IOException -> None

    /// Represents the empty texture used in Vulkan.
    static member empty =
        match Hl.EmptyTextureOpt with
        | Some (:? TextureInternal as empty) -> empty
        | Some _ | None -> failwith "TextureInternal.empty not initialized properly."
    
    override this.Equals thatObj =
        match thatObj with
        | :? TextureInternal as that -> this.Id_ = that.Id_
        | _ -> false

    override this.GetHashCode () = 
        hash this.Id_

/// A texture that can be loaded from another thread.
type LazyTexture (filePath : string, minimalTexture : TextureInternal) =

    let [<VolatileField>] mutable fullServeAttempted = false
    let [<VolatileField>] mutable fullTextureOpt = ValueOption<TextureInternal>.None
    let [<VolatileField>] mutable destroyed = false
    let destructionLock = obj ()

    (* Client API - only the client may call this! *)

    member this.FilePath =
        if destroyed then failwith "Accessing field of destroyed texture."
        filePath

    member this.TextureMetadata =
        if destroyed then failwith "Accessing field of destroyed texture."
        if fullServeAttempted then
            match fullTextureOpt with
            | ValueSome fullTexture -> fullTexture.TextureMetadata
            | ValueNone -> minimalTexture.TextureMetadata
        else minimalTexture.TextureMetadata

    member this.TextureInternal =
        if destroyed then failwith "Accessing field of destroyed texture."
        if fullServeAttempted then
            match fullTextureOpt with
            | ValueSome fullTexture -> fullTexture
            | ValueNone -> minimalTexture
        else minimalTexture

    member this.Destroy context =
        lock destructionLock $ fun () ->
            if not destroyed then
                TextureInternal.destroy minimalTexture context
                if fullServeAttempted then
                    match fullTextureOpt with
                    | ValueSome fullTexture ->
                        TextureInternal.destroy fullTexture context
                        fullTextureOpt <- ValueNone
                    | ValueNone -> ()
                    fullServeAttempted <- false
                destroyed <- true

    (* Server API - only the server may call this! *)

    member internal this.TryServe context =
        lock destructionLock $ fun () ->
            if not destroyed && not fullServeAttempted then
                let compression = Hl.inferTextureCompression filePath
                match TextureInternal.tryStreamBc3 false filePath compression TextureStreamingThread context with
                | Some texture -> fullTextureOpt <- ValueSome texture
                | None ->
                    match TextureInternal.tryCreate false false compression filePath TextureStreamingThread context with
                    | Right texture -> fullTextureOpt <- ValueSome texture
                    | Left error -> Log.info ("Could not serve lazy texture due to:" + error)
                fullServeAttempted <- true

/// A vulkan texture.
type [<CustomEquality; NoComparison>] Texture =
    | EmptyTexture
    | EagerTexture of TextureInternal
    | LazyTexture of LazyTexture

    member private this.TextureInternal =
        match this with
        | EmptyTexture -> TextureInternal.empty
        | EagerTexture texture -> texture
        | LazyTexture lazyTexture -> lazyTexture.TextureInternal

    member this.Id = this.TextureInternal.Id
    member this.ImageFormat = this.TextureInternal.ImageFormat
    member this.MipLevels = this.TextureInternal.MipLevels
    member this.Layers = this.TextureInternal.Layers
    member this.Image = this.TextureInternal.Image
    member this.ImageView = this.TextureInternal.ImageView
    member this.LayerViews = this.TextureInternal.LayerViews
    member this.SubViews = this.TextureInternal.SubViews

    member this.TextureMetadata =
        match this with
        | EmptyTexture -> TextureMetadata.empty
        | EagerTexture texture -> texture.TextureMetadata
        | LazyTexture lazyTexture -> lazyTexture.TextureMetadata

    static member hash texture =
        match texture with
        | EmptyTexture -> 0
        | EagerTexture texture -> hash texture.Id
        | LazyTexture lazyTexture -> hash lazyTexture

    static member equals this that =
        match this with
        | EmptyTexture ->
            match that with
            | EmptyTexture -> true
            | _ -> false
        | EagerTexture eagerThis ->
            match that with
            | EagerTexture eagerThat -> eagerThis.Id = eagerThat.Id
            | _ -> false
        | LazyTexture lazyThis ->
            match that with
            | LazyTexture lazyThat -> lazyThis = lazyThat
            | _ -> false
    
    static member destroy texture context =
        match texture with
        | EmptyTexture -> ()
        | EagerTexture texture -> TextureInternal.destroy texture context
        | LazyTexture lazyTexture -> lazyTexture.Destroy context

    /// Check that the current texture size is the same as the given size, resizing if necessary. If used, must be called every frame.
    static member updateSize metadata texture context =
        match texture with
        | EmptyTexture -> ()
        | EagerTexture texture -> TextureInternal.updateSize metadata texture context
        | LazyTexture lazyTexture -> TextureInternal.updateSize metadata lazyTexture.TextureInternal context

    /// Asynchronously transition the layout of the current texture.
    static member recordTransitionLayout srcLayout dstLayout (texture : Texture) commandBuffer =
        Hl.recordTransitionLayout true texture.MipLevels 0 texture.Layers texture.ImageFormat.VkImageAspectFlags srcLayout dstLayout texture.Image commandBuffer
    
    override this.GetHashCode () =
        Texture.hash this

    override this.Equals that =
        match that with
        | :? Texture as texture -> Texture.equals this texture
        | _ -> false

    interface System.IEquatable<Texture> with
        member this.Equals that =
            Texture.equals this that

/// Memoizes and optionally threads texture loads.
type TextureClient (lazyTextureQueuesOpt : ConcurrentDictionary<_, _> option) =
    let textures = Dictionary<string, Texture> StringComparer.Ordinal
    let lazyTextureQueue = ConcurrentQueue ()
    do  match lazyTextureQueuesOpt with
        | Some lazyTextureQueues -> lazyTextureQueues.TryAdd (lazyTextureQueue, lazyTextureQueue) |> ignore<bool>
        | None -> ()

    /// Memoized textures.
    member this.Textures = textures

    /// Lazy texture queue.
    member this.LazyTextureQueue = lazyTextureQueue

    /// Attempt to create a memoized texture from a file.
    member this.TryCreateTexture desireLazy mipmaps compression (filePath : string) thread context =

        // memoize texture
        match textures.TryGetValue filePath with
        | (false, _) ->

            // attempt to create internal texture
            let textureOpt =
                if desireLazy then TextureInternal.tryStreamBc3 true filePath compression thread context
                else None
            let result =
                match textureOpt with
                | Some texture -> Right texture
                | None -> TextureInternal.tryCreate desireLazy mipmaps compression filePath thread context
            match result with
            | Right textureInternal ->
                let texture =
                    if  desireLazy &&
                        (PathF.GetExtensionLower filePath = ".dds" || PathF.GetExtensionLower filePath = ".ktx") then
                        let lazyTexture = new LazyTexture (filePath, textureInternal)
                        lazyTextureQueue.Enqueue lazyTexture
                        LazyTexture lazyTexture
                    else EagerTexture textureInternal
                textures.Add (filePath, texture)
                Right texture
            | Left error -> Left error

        // already exists
        | (true, texture) -> Right texture

    /// Attempt to create a filtered memoized texture from a file.
    member this.TryCreateTextureFiltered desireLazy compression filePath thread context =
        this.TryCreateTexture desireLazy true compression filePath thread context
    
    /// Attempt to create an unfiltered memoized texture from a file.
    member this.TryCreateTextureUnfiltered desireLazy filePath thread context =
        this.TryCreateTexture desireLazy false Uncompressed filePath thread context

    /// Attempt to create a filtered memoized texture embedded in the model of the given file path, where the texture
    /// file path is the model's reference to it, as *0 for its first one.
    member this.TryCreateTextureEmbedded (modelFilePath : string) (textureFilePath : string) (tryCreateTextureData : unit -> TextureData option) thread context =
        let key = modelFilePath + textureFilePath
        match textures.TryGetValue key with
        | (false, _) ->
            match tryCreateTextureData () with
            | Some textureData ->
                let texture = EagerTexture (TextureInternal.createFromData key true Uncompressed textureData thread context)
                textures.Add (key, texture)
                Right texture
            | None -> Left ("Unloadable texture '" + textureFilePath + "' embedded in '" + modelFilePath + "'.")
        | (true, texture) -> Right texture

    /// Remove the memoized textures embedded in the model of the given file path, giving them for destruction.
    member this.RemoveTexturesEmbedded (modelFilePath : string) =
        let keys = textures.Keys |> Seq.filter (fun key -> key.StartsWith (modelFilePath + "*")) |> Array.ofSeq
        [|for key in keys do
            textures[key]
            textures.Remove key |> ignore<bool>|]

/// Populate the vulkan textures and handles of lazy textures in a threaded manner.
/// TODO: abstract this to interface that can represent either inline or threaded implementation.
type TextureServer (lazyTextureQueues : ConcurrentDictionary<LazyTexture ConcurrentQueue, LazyTexture ConcurrentQueue>, context) =
    let mutable threadOpt = None
    let [<VolatileField>] mutable started = false
    let [<VolatileField>] mutable terminated = false

    member private this.Run () =
        started <- true
        while not terminated do
            let batchTime = Stopwatch.StartNew () // NOTE: we stop loading after 1/2 frame passed so far.
            let desiredFrameTimeMinimumMs = GameTime.DesiredFrameTimeMinimum * 1000.0
            let frameTimeOutMs = max 4L (int64 (desiredFrameTimeMinimumMs * 0.5))
            let lazyTextureQueueEnr = lazyTextureQueues.GetEnumerator ()
            while not terminated && batchTime.ElapsedMilliseconds < frameTimeOutMs && lazyTextureQueueEnr.MoveNext () do
                let lazyTextureQueue = lazyTextureQueueEnr.Current.Key
                let mutable lazyTexture = Unchecked.defaultof<_>
                while not terminated && batchTime.ElapsedMilliseconds < frameTimeOutMs && lazyTextureQueue.TryDequeue &lazyTexture do
                    lazyTexture.TryServe context
            Thread.Sleep (max 1 (int desiredFrameTimeMinimumMs - int batchTime.ElapsedMilliseconds + 1))

    member this.Start () =
        if not started then
            let thread =
                Thread (ThreadStart (fun () ->
                    try this.Run ()
                    with exn -> Log.error (scstring exn)))
            threadOpt <- Some thread
            thread.Name <- nameof TextureServer
            thread.IsBackground <- true
            thread.Start ()
            while not started do Thread.Yield () |> ignore<bool>

    member this.Terminate () =
        if started && not terminated then
            let thread = Option.get threadOpt
            terminated <- true
            thread.Join ()
            threadOpt <- None
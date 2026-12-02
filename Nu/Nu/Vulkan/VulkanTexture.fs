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
    static member create addressMode minFilter magFilter anisoFilter (context : VulkanContext) =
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

    /// The number of layers.
    member this.Layers =
        match this with
        | Texture2d -> 1
        | Texture2dArray count -> count
        | Texture3d _ -> 1
        | TextureCubeMap -> 6

    /// The depth of the base mip level, which is 1 for all but 3d textures.
    member this.Depth =
        match this with
        | Texture2d | Texture2dArray _ | TextureCubeMap -> 1
        | Texture3d depth -> depth
    
    /// The VkImageViewType for a given type.
    member this.VkImageViewType =
        match this with
        | Texture2d -> VkImageViewType.Image2D
        | Texture2dArray _ -> VkImageViewType.Image2DArray
        | Texture3d _ -> VkImageViewType.Image3D
        | TextureCubeMap -> VkImageViewType.ImageCube

/// A Vulkan texture's metadata.
type TextureMetadata =
    { TextureWidth : int
      TextureHeight : int
      TextureTexelWidth : single
      TextureTexelHeight : single }

    /// Make texture metadata.
    static member make width height =
        { TextureWidth = width
          TextureHeight = height
          TextureTexelWidth = 1.0f / single width
          TextureTexelHeight = 1.0f / single height }

    /// Unpopulated texture data.
    static member empty =
        { TextureWidth = 0
          TextureHeight = 0
          TextureTexelWidth = 0.0f
          TextureTexelHeight = 0.0f }

/// 3d texture data, its mip levels in order from the largest, each as its resolution and its bytes with its
/// slices laid out one after another.
type Texture3dData =
    { Texture3dFormat : Vulkan.ImageFormat // R8, Rgba8, Bc3, or Bc5
      Texture3dMips : (Vector3i * byte array) array }

/// 3d texture data operations, including reading and writing 3d textures as dds files with dx10 headers and as
/// ktx (version 1) files.
[<RequireQualifiedAccess>]
module Texture3dData =

    let [<Literal>] private DdsMagic = 0x20534444u // "DDS "
    let [<Literal>] private DdsFourCcDx10 = 0x30315844u // "DX10"
    let [<Literal>] private DdsFourCcDxt5 = 0x35545844u // "DXT5"
    let [<Literal>] private DdsFourCcAti2 = 0x32495441u // "ATI2"
    let [<Literal>] private DdsFourCcBc5u = 0x55354342u // "BC5U"
    let [<Literal>] private DdsFlagsVolume = 0x00801007u // caps, height, width, pixel format, and depth
    let [<Literal>] private DdsFlagsPitch = 0x00000008u
    let [<Literal>] private DdsFlagsLinearSize = 0x00080000u
    let [<Literal>] private DdsFlagsMipmapCount = 0x00020000u
    let [<Literal>] private DdsPixelFormatFourCc = 0x4u
    let [<Literal>] private DdsPixelFormatRgb = 0x40u
    let [<Literal>] private DdsPixelFormatLuminance = 0x20000u
    let [<Literal>] private DdsCapsComplex = 0x8u
    let [<Literal>] private DdsCapsTexture = 0x1000u
    let [<Literal>] private DdsCapsMipmap = 0x400000u
    let [<Literal>] private DdsCaps2Volume = 0x200000u
    let [<Literal>] private DxgiR8g8b8a8Unorm = 28u
    let [<Literal>] private DxgiR8g8b8a8UnormSrgb = 29u
    let [<Literal>] private DxgiR8Unorm = 61u
    let [<Literal>] private DxgiBc3Unorm = 77u
    let [<Literal>] private DxgiBc3UnormSrgb = 78u
    let [<Literal>] private DxgiBc5Unorm = 83u
    let [<Literal>] private DxgiB8g8r8a8Unorm = 87u
    let [<Literal>] private DxgiB8g8r8a8UnormSrgb = 91u
    let [<Literal>] private DxgiDimensionTexture3d = 4u
    let [<Literal>] private GlUnsignedByte = 0x1401u
    let [<Literal>] private GlRed = 0x1903u
    let [<Literal>] private GlRgba = 0x1908u
    let [<Literal>] private GlBgra = 0x80E1u
    let [<Literal>] private GlR8 = 0x8229u
    let [<Literal>] private GlRgba8 = 0x8058u
    let [<Uniform>] private KtxIdentifier = [|0xABuy; 0x4Buy; 0x54uy; 0x58uy; 0x20uy; 0x31uy; 0x31uy; 0xBBuy; 0x0Duy; 0x0Auy; 0x1Auy; 0x0Auy|]

    /// Compute the resolution of the mip level below one of the given resolution.
    let getMipResolution (resolution : Vector3i) =
        v3i (max 1 (resolution.X / 2)) (max 1 (resolution.Y / 2)) (max 1 (resolution.Z / 2))

    /// Compute the number of mip levels in a full chain from the given resolution down to a single texel.
    let getMipLevels (resolution : Vector3i) =
        inc (int (floor (Math.Log2 (double (max resolution.X (max resolution.Y resolution.Z))))))

    /// Compute the size in bytes of a mip level of the given resolution and format.
    let getMipSize (resolution : Vector3i) format =
        Vulkan.ImageFormat.getImageSize resolution.X resolution.Y format * resolution.Z

    /// Get the number of channels of an uncompressed 3d texture format, or none for a compressed one.
    let getChannelsOpt format =
        match format with
        | R8 -> Some 1
        | Rgba8 -> Some 4
        | _ -> None

    /// Generate the mip level below uncompressed 3d texture data of the given resolution and channel count by
    /// averaging each 2x2x2 block of texels, or each smaller block along an axis that's already a single texel.
    let generateMip (resolution : Vector3i) channels (bytes : byte array) =
        let mipResolution = getMipResolution resolution
        let mipBytes = Array.zeroCreate<byte> (mipResolution.X * mipResolution.Y * mipResolution.Z * channels)
        let spanX = if resolution.X > 1 then 2 else 1
        let spanY = if resolution.Y > 1 then 2 else 1
        let spanZ = if resolution.Z > 1 then 2 else 1
        let count = spanX * spanY * spanZ
        for z in 0 .. dec mipResolution.Z do
            for y in 0 .. dec mipResolution.Y do
                for x in 0 .. dec mipResolution.X do
                    for c in 0 .. dec channels do
                        let mutable sum = 0
                        for dz in 0 .. dec spanZ do
                            for dy in 0 .. dec spanY do
                                for dx in 0 .. dec spanX do
                                    let sx = x * spanX + dx
                                    let sy = y * spanY + dy
                                    let sz = z * spanZ + dz
                                    sum <- sum + int bytes[((sz * resolution.Y + sy) * resolution.X + sx) * channels + c]
                        mipBytes[((z * mipResolution.Y + y) * mipResolution.X + x) * channels + c] <- byte ((sum + count / 2) / count)
        (mipResolution, mipBytes)

    /// Generate a full mip chain from uncompressed 3d texture data of the given resolution and channel count,
    /// including the given data as its first level.
    let generateMips (resolution : Vector3i) channels (bytes : byte array) =
        let mips = Array.zeroCreate (getMipLevels resolution)
        mips[0] <- (resolution, bytes)
        for i in 1 .. dec mips.Length do
            let (resolution, bytes) = mips[dec i]
            mips[i] <- generateMip resolution channels bytes
        mips

    // swap the red and blue channels of bgra bytes in place, making them rgba
    let private swapRedBlue (bytes : byte array) =
        for i in 0 .. 4 .. bytes.Length - 4 do
            let red = bytes[i + 2]
            bytes[i + 2] <- bytes[i]
            bytes[i] <- red

    // read the mip levels of 3d texture data laid out one after another from the given reader, swapping red and blue
    // when stored as bgra
    let private readMips (reader : BinaryReader) (resolution : Vector3i) mipLevels format bgra =
        let mutable mipResolution = resolution
        [|for _ in 0 .. dec mipLevels do
            let size = getMipSize mipResolution format
            let bytes = reader.ReadBytes size
            if bytes.Length <> size then failwith "3d texture data is truncated."
            if bgra then swapRedBlue bytes
            yield (mipResolution, bytes)
            mipResolution <- getMipResolution mipResolution|]

    // compute the size in bytes of a mip level of the given resolution and uncompressed format as stored in a ktx
    // file, where each row is padded to four bytes
    let private getMipSizeKtx (resolution : Vector3i) channels =
        let rowSize = resolution.X * channels
        let rowPitch = (rowSize + 3) / 4 * 4
        rowPitch * resolution.Y * resolution.Z

    // strip the padding that pads each row of an uncompressed mip level to four bytes in a ktx file
    let private unpadMipKtx (resolution : Vector3i) channels (bytes : byte array) =
        let rowSize = resolution.X * channels
        let rowPitch = (rowSize + 3) / 4 * 4
        if rowPitch = rowSize then bytes
        else
            let rowCount = resolution.Y * resolution.Z
            let unpadded = Array.zeroCreate<byte> (rowSize * rowCount)
            for row in 0 .. dec rowCount do Array.blit bytes (row * rowPitch) unpadded (row * rowSize) rowSize
            unpadded

    /// Attempt to read 3d texture data from a stream holding a dds file, returning None when it's not a 3d texture or
    /// not of a supported format. Leaves the stream open.
    let tryReadDds (stream : Stream) (filePath : string) =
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

                // determine whether it's a 3d texture and of which format
                let formatOpt =
                    if pixelFormatFlags &&& DdsPixelFormatFourCc <> 0u && fourCc = DdsFourCcDx10 then
                        let dxgiFormat = reader.ReadUInt32 ()
                        let dimension = reader.ReadUInt32 ()
                        stream.Position <- 148L
                        if dimension = DxgiDimensionTexture3d then
                            match dxgiFormat with
                            | DxgiR8Unorm -> Some (R8, false)
                            | DxgiR8g8b8a8Unorm | DxgiR8g8b8a8UnormSrgb -> Some (Rgba8, false)
                            | DxgiB8g8r8a8Unorm | DxgiB8g8r8a8UnormSrgb -> Some (Rgba8, true)
                            | DxgiBc3Unorm | DxgiBc3UnormSrgb -> Some (Bc3, false)
                            | DxgiBc5Unorm -> Some (Bc5, false)
                            | _ -> Log.info ("Unsupported dxgi format " + string dxgiFormat + " of 3d texture '" + filePath + "'."); None
                        else None
                    elif caps2 &&& DdsCaps2Volume <> 0u && depth > 0 then
                        if pixelFormatFlags &&& DdsPixelFormatFourCc <> 0u then
                            if fourCc = DdsFourCcDxt5 then Some (Bc3, false)
                            elif fourCc = DdsFourCcAti2 || fourCc = DdsFourCcBc5u then Some (Bc5, false)
                            else Log.info ("Unsupported four cc format of 3d texture '" + filePath + "'."); None
                        elif bitCount = 32u && pixelFormatFlags &&& DdsPixelFormatRgb <> 0u then Some (Rgba8, (redMask = 0x00FF0000u))
                        elif bitCount = 8u && (pixelFormatFlags &&& DdsPixelFormatLuminance <> 0u || redMask = 0xFFu) then Some (R8, false)
                        else Log.info ("Unsupported pixel format of 3d texture '" + filePath + "'."); None
                    else None

                // read mips
                match formatOpt with
                | Some (format, bgra) ->
                    let mips = readMips reader (v3i width height (max 1 depth)) mipLevels format bgra
                    Some { Texture3dFormat = format; Texture3dMips = mips }
                | None -> None

            else None
        with exn -> Log.info ("Could not read 3d texture '" + filePath + "' due to: " + scstring exn); None

    /// Attempt to read 3d texture data from a stream holding a ktx (version 1) file, returning None when it's not a 3d
    /// texture or not of a supported format. Leaves the stream open.
    let tryReadKtx (stream : Stream) (filePath : string) =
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

                // determine whether it's a 3d texture and of which format
                let formatOpt =
                    if depth > 0 then
                        match glInternalFormat with
                        | GlR8 -> Some (R8, 1, false)
                        | GlRgba8 -> Some (Rgba8, 4, (glFormat = GlBgra))
                        | _ -> Log.info ("Unsupported gl internal format of 3d texture '" + filePath + "'."); None
                    else None

                // read mips, each preceded by its size, its rows padded to four bytes, and followed by padding to four
                // bytes, also accepting rows without padding as written by earlier versions of the engine
                match formatOpt with
                | Some (format, channels, bgra) ->
                    let mutable resolution = v3i width height depth
                    let mips =
                        [|for _ in 0 .. dec mipLevels do
                            let size = int (reader.ReadUInt32 ())
                            let bytes = reader.ReadBytes size
                            if bytes.Length <> size then failwith "3d texture data is truncated."
                            reader.ReadBytes ((4 - size % 4) % 4) |> ignore<byte array>
                            let bytes =
                                if size = getMipSizeKtx resolution channels then unpadMipKtx resolution channels bytes
                                elif size = getMipSize resolution format then bytes
                                else failwith "3d texture data is of an unexpected size."
                            if bgra then swapRedBlue bytes
                            yield (resolution, bytes)
                            resolution <- getMipResolution resolution|]
                    Some { Texture3dFormat = format; Texture3dMips = mips }
                | None -> None

            else None
        with exn -> Log.info ("Could not read 3d texture '" + filePath + "' due to: " + scstring exn); None

    /// Attempt to read 3d texture data from a dds or ktx file, returning None when it's not a 3d texture.
    let tryRead (filePath : string) =
        try match PathF.GetExtensionLower filePath with
            | ".dds" -> use stream = File.OpenRead filePath in tryReadDds stream filePath
            | ".ktx" -> use stream = File.OpenRead filePath in tryReadKtx stream filePath
            | _ -> None
        with _ -> None

    /// Write 3d texture data to a dds file with a dx10 header.
    let writeDds (filePath : string) (texture3d : Texture3dData) =
        let (resolution, _) = texture3d.Texture3dMips[0]
        let dxgiFormat =
            match texture3d.Texture3dFormat with
            | R8 -> DxgiR8Unorm
            | Rgba8 -> DxgiR8g8b8a8Unorm
            | Bc3 -> DxgiBc3Unorm
            | Bc5 -> DxgiBc5Unorm
            | format -> failwith ("Cannot write 3d texture of format " + scstring format + " to dds.")
        let compressed = texture3d.Texture3dFormat.IsBc3 || texture3d.Texture3dFormat.IsBc5
        use stream = File.Create filePath
        use writer = new BinaryWriter (stream)
        writer.Write DdsMagic                                               // identifier
        writer.Write 124u                                                   // header size
        writer.Write (DdsFlagsVolume ||| DdsFlagsMipmapCount ||| (if compressed then DdsFlagsLinearSize else DdsFlagsPitch))
        writer.Write (uint resolution.Y)                                    // height
        writer.Write (uint resolution.X)                                    // width
        if compressed                                                       //
        then writer.Write (uint (Vulkan.ImageFormat.getImageSize resolution.X resolution.Y texture3d.Texture3dFormat)) // linear size of a slice
        else writer.Write (uint (Vulkan.ImageFormat.getImageSize resolution.X 1 texture3d.Texture3dFormat)) // pitch
        writer.Write (uint resolution.Z)                                    // depth
        writer.Write (uint texture3d.Texture3dMips.Length)                  // mipmap count
        for _ in 0 .. dec 11 do writer.Write 0u                             // reserved
        writer.Write 32u                                                    // pixel format size
        writer.Write DdsPixelFormatFourCc                                   //
        writer.Write DdsFourCcDx10                                          //
        for _ in 0 .. dec 5 do writer.Write 0u                              // bit count and masks
        writer.Write (DdsCapsComplex ||| DdsCapsTexture ||| DdsCapsMipmap)  //
        writer.Write DdsCaps2Volume                                         //
        for _ in 0 .. dec 3 do writer.Write 0u                              // caps 3, caps 4, and reserved
        writer.Write dxgiFormat                                             //
        writer.Write DxgiDimensionTexture3d                                 //
        writer.Write 0u                                                     // misc flags
        writer.Write 1u                                                     // array size
        writer.Write 0u                                                     // misc flags 2
        for (_, bytes) in texture3d.Texture3dMips do writer.Write bytes     //

    /// Write uncompressed 3d texture data to a ktx (version 1) file.
    /// Implementation based on https://registry.khronos.org/KTX/specs/1.0/ktxspec.v1.html
    let writeKtx (filePath : string) (texture3d : Texture3dData) =
        let (resolution, _) = texture3d.Texture3dMips[0]
        let (glFormat, glInternalFormat, channels) =
            match texture3d.Texture3dFormat with
            | R8 -> (GlRed, GlR8, 1)
            | Rgba8 -> (GlRgba, GlRgba8, 4)
            | format -> failwith ("Cannot write 3d texture of format " + scstring format + " to ktx.")
        use stream = File.Create filePath
        use writer = new BinaryWriter (stream)
        writer.Write KtxIdentifier                          // identifier
        writer.Write 0x04030201u                            // endianness
        writer.Write GlUnsignedByte                         //
        writer.Write 1u                                     // gl type size
        writer.Write glFormat                               //
        writer.Write glInternalFormat                       //
        writer.Write glFormat                               // gl base internal format
        writer.Write (uint resolution.X)                    //
        writer.Write (uint resolution.Y)                    //
        writer.Write (uint resolution.Z)                    //
        writer.Write 0u                                     // array elements
        writer.Write 1u                                     // faces
        writer.Write (uint texture3d.Texture3dMips.Length)  //
        writer.Write 0u                                     // key-value data size
        for (resolution, bytes) in texture3d.Texture3dMips do
            let rowSize = resolution.X * channels
            let rowPadding = Array.zeroCreate<byte> ((4 - rowSize % 4) % 4)
            let size = getMipSizeKtx resolution channels
            writer.Write (uint size)
            for row in 0 .. dec (resolution.Y * resolution.Z) do
                writer.Write (bytes, row * rowSize, rowSize)
                writer.Write rowPadding
            writer.Write (Array.zeroCreate<byte> ((4 - size % 4) % 4))

/// Describes data loaded from a texture.
type TextureData =
    | TextureDataDotNet of Metadata : TextureMetadata * Bytes : byte array
    | TextureDataMipmap of Metadata : TextureMetadata * BlockCompressed : bool * Bytes : byte array * Mipmaps : (Vector2i * byte array) array
    | TextureDataNative of Metadata : TextureMetadata * TextureDataPtr : nativeint * Disposer : IDisposable
    | TextureData3d of Metadata : TextureMetadata * Data : Texture3dData
    
    /// Whether the texture can be loaded lazily.
    member this.LazyLoadable =
        match this with
        | TextureDataDotNet (_, _) -> false
        | TextureDataMipmap (_, _, _, _) -> true
        | TextureDataNative (_, _, _) -> false
        | TextureData3d (_, _) -> false
    
    /// The metadata portion of this texture data.
    member this.Metadata =
        match this with
        | TextureDataDotNet (metadata, _) -> metadata
        | TextureDataMipmap (metadata, _, _, _) -> metadata
        | TextureDataNative (metadata, _, _) -> metadata
        | TextureData3d (metadata, _) -> metadata
    
    /// The texture byte data.
    member this.Bytes =
        match this with
        | TextureDataDotNet (_, bytes) -> (false, bytes)
        | TextureDataMipmap (_, compressed, bytes, _) -> (compressed, bytes)
        | TextureDataNative (metadata, textureDataPtr, _) ->
            let bytes = Array.zeroCreate<byte> (metadata.TextureWidth * metadata.TextureHeight * sizeof<uint>)
            Marshal.Copy (textureDataPtr, bytes, 0, bytes.Length)
            (false, bytes)
        | TextureData3d (_, texture3d) ->
            let compressed = texture3d.Texture3dFormat.IsBc3 || texture3d.Texture3dFormat.IsBc5
            let bytes = snd texture3d.Texture3dMips[0]
            (compressed, bytes)

    /// Make uploadable texture data from 3d texture data, its metadata describing its largest mip level's slices.
    static member makeFromTexture3dData (texture3d : Texture3dData) =
        let (resolution, _) = texture3d.Texture3dMips[0]
        TextureData3d (TextureMetadata.make resolution.X resolution.Y, texture3d)

    /// Attempt to create uploadable texture data from the given file path.
    static member tryCreate minimal (filePath : string) =
        if File.Exists filePath then

            // determine platform and file extension
            let platform = Environment.OSVersion.Platform
            let fileExtension = PathF.GetExtensionLower filePath

            // attempt to load data as dds (compressed or uncompressed), or as a 3d texture when its header
            // says it's one, reading the file once
            if fileExtension = ".dds" then
                try use fileStream = File.OpenRead filePath
                    match Texture3dData.tryReadDds fileStream filePath with
                    | None ->
                        fileStream.Position <- 0L
                        let config = PfimConfig (decompress = false)
                        use dds = Dds.Create (fileStream, config)
                        if dds.Compressed then
                            let (resolution, bytes, mipmapBytesArray) = Hl.formatCompressedPfdds minimal dds
                            let metadata = TextureMetadata.make resolution.X resolution.Y
                            Some (TextureDataMipmap (metadata, true, bytes, mipmapBytesArray))
                        else
                            match Hl.tryFormatUncompressedPfimage minimal dds with
                            | Some (resolution, bytes, mipmapBytesArray) ->
                                let metadata = TextureMetadata.make resolution.X resolution.Y
                                Some (TextureDataMipmap (metadata, false, bytes, mipmapBytesArray))
                            | None -> None
                    | Some texture3d -> Some (TextureData.makeFromTexture3dData texture3d)
                with _ -> None

            // attempt to load data as ktx (compressed or uncompressed), or as a 3d texture when its header
            // says it's one, reading the file once
            elif fileExtension = ".ktx" then
                try use fileStream = File.OpenRead filePath
                    match Texture3dData.tryReadKtx fileStream filePath with
                    | None ->
                        fileStream.Position <- 0L
                        let ktx = KtxFile.Load fileStream
                        let compressed = Hl.detectTextureCompressionKtx ktx
                        let bytesArray =
                            ktx.MipMaps
                            |> Array.ofSeq
                            |> Array.map (fun mip ->
                                let resolution = v2i (int mip.Width) (int mip.Height)
                                let bytes = mip.Faces[0].Data
                                (resolution, bytes))
                        if minimal && bytesArray.Length > Constants.Render.TextureMinimalMipmapIndex then
                            let bytesArray = Array.skip Constants.Render.TextureMinimalMipmapIndex bytesArray
                            let (resolution, bytes) = Array.head bytesArray
                            let metadata = TextureMetadata.make resolution.X resolution.Y
                            Some (TextureDataMipmap (metadata, compressed, bytes, Array.tail bytesArray))
                        else
                            let (resolution, bytes) = Array.head bytesArray
                            let metadata = TextureMetadata.make resolution.X resolution.Y
                            Some (TextureDataMipmap (metadata, compressed, bytes, Array.tail bytesArray))
                    | Some texture3d -> Some (TextureData.makeFromTexture3dData texture3d)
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
                let extension = PathF.GetExtensionLower filePath
                match extension with
                | ImageExtension _ ->
                    try let bitmap = new Drawing.Bitmap (filePath)
                        let data = bitmap.LockBits (Drawing.Rectangle (0, 0, bitmap.Width, bitmap.Height), Drawing.Imaging.ImageLockMode.ReadOnly, Drawing.Imaging.PixelFormat.Format32bppArgb)
                        let metadata = TextureMetadata.make bitmap.Width bitmap.Height
                        let scan0 = data.Scan0
                        Some (TextureDataNative (metadata, scan0, { new IDisposable with member this.Dispose () = bitmap.UnlockBits data; bitmap.Dispose () })) // NOTE: calling UnlockBits explicitly since I can't figure out if Dispose does.
                    with _ -> None
                | _ -> None

            // attempt to load data as any format supported by SDL_image on any device
            else
                let format = SDL_PixelFormat.SDL_PIXELFORMAT_ARGB8888 // seems to be the right format on Ubuntu...
                let filePathSdl = PathF.GetFullPath filePath
                let unconvertedPtr = SDL3_image.IMG_Load filePathSdl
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

        else None
    
    /// Manual destruction.
    static member destroy data =
        match data with
        | TextureDataDotNet (_, _) -> ()
        | TextureDataMipmap (_, _, _, _) -> ()
        | TextureDataNative (_, _, disposer) -> disposer.Dispose ()
        | TextureData3d (_, _) -> ()

/// Wraps a vulkan texture in the various ways that vulkan provides.
type TextureWrapper =
    { Image : VkImage
      Allocation : VmaAllocation
      ImageView : VkImageView
      LayerViews : VkImageView array
      SubViews : VkImageView array2d
      TextureMetadata : TextureMetadata
      StagingBuffers : VulkanBuffer List }

    static member private createImage vkFormat extent mipLevels (textureType : TextureType) usageFlags (context : VulkanContext) =
        let mutable imageInfo = VkImageCreateInfo ()
        if textureType.IsTextureCubeMap then imageInfo.flags <- VkImageCreateFlags.CubeCompatible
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
    static member create pixelFormat (internalFormat : Vulkan.ImageFormat) metadata mipLevels (attachmentMode : AttachmentMode) (textureType : TextureType) usageFlags (context : VulkanContext) =

        // create image
        let extent = VkExtent3D (metadata.TextureWidth, metadata.TextureHeight, textureType.Depth)
        let (image, allocation) = TextureWrapper.createImage internalFormat.VkFormat extent mipLevels textureType usageFlags context

        // create image view
        let imageView = Hl.createImageView pixelFormat internalFormat.VkFormat 0 mipLevels 0 textureType.Layers textureType.VkImageViewType attachmentMode.VkImageAspectFlags image

        // create layer views
        let layerViews =
            if attachmentMode.IsAttachmentColor && textureType.Layers > 1 then
                let layerViews = Array.zeroCreate<VkImageView> textureType.Layers
                for i in 0 .. dec textureType.Layers do
                    layerViews[i] <- Hl.createImageView pixelFormat internalFormat.VkFormat 0 mipLevels i 1 VkImageViewType.Image2D attachmentMode.VkImageAspectFlags image
                layerViews
            else Array.zeroCreate<VkImageView> 0

        // create sub views
        let subViews =
            if attachmentMode.IsAttachmentColor && mipLevels * textureType.Layers > 1 then
                let subViews = Array2D.zeroCreate<VkImageView> mipLevels textureType.Layers
                for i in 0 .. dec mipLevels do
                    for j in 0 .. dec textureType.Layers do
                        subViews[i, j] <- Hl.createImageView pixelFormat internalFormat.VkFormat i 1 j 1 VkImageViewType.Image2D attachmentMode.VkImageAspectFlags image
                subViews
            else Array2D.zeroCreate<VkImageView> 0 0

        // transition layout as appropriate
        // NOTE: DJL: we use render thread here as attachments are not intended for lazy loading.
        match attachmentMode with
        | AttachmentNone -> ()
        | AttachmentColor _ | AttachmentDepth _ ->
            let (queue, pool, fence) = TextureLoadThread.getResources RenderThread context
            let commandBuffer = Hl.createTransientCommandBuffer pool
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
    static member create mipmapMode attachmentMode textureType optionalUsageFlags (internalFormat : Vulkan.ImageFormat) pixelFormat metadata (context : VulkanContext) =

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
        let textureWrapper = TextureWrapper.create pixelFormat internalFormat metadata mipLevels attachmentMode textureType usageFlags context

        // make internal texture
        let textureInternal =
            { Id_ = Hl.genTextureId ()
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
            MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None
            Uncompressed.ImageFormat Uncompressed.PixelFormat (TextureMetadata.make 32 32) context

    /// Create an internal texture representation from existing texture data.
    /// NOTE: this function will destroy textureData.
    static member createFromData mipmaps (compression : TextureCompression) textureData thread context =

        // upload data to vulkan as appropriate
        match textureData with
        | TextureDataDotNet (metadata, bytes) ->
            let mipmapMode = if mipmaps then MipmapAuto else MipmapNone
            let textureInternal = TextureInternal.create mipmapMode AttachmentNone Texture2d VkImageUsageFlags.None compression.ImageFormat compression.PixelFormat metadata context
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
        
            // if pregenerated mipmap images are available then that determines texture mipmaps, otherwise determined by parameter as usual
            let mipmapMode =
                if mipmapBytesArray.Length > 0 then MipmapManual (inc mipmapBytesArray.Length)
                elif mipmaps then MipmapAuto
                else MipmapNone

            // create texture and upload original image
            let textureInternal = TextureInternal.create mipmapMode AttachmentNone Texture2d VkImageUsageFlags.None compression.ImageFormat compression.PixelFormat metadata context
            TextureInternal.uploadArray metadata 0 0 bytes thread textureInternal context

            // populate mipmaps as determined
            match mipmapMode with
            | MipmapNone -> ()
            | MipmapManual mipLevels ->
                let mutable mipmapIndex = 0
                while mipmapIndex < mipLevels - 1 do
                    let (mipmapResolution, mipmapBytes) = mipmapBytesArray[mipmapIndex]
                    let metadata = TextureMetadata.make mipmapResolution.X mipmapResolution.Y
                    TextureInternal.uploadArray metadata (inc mipmapIndex) 0 mipmapBytes thread textureInternal context
                    mipmapIndex <- inc mipmapIndex
            | MipmapAuto -> TextureInternal.generateMipmaps metadata 0 thread textureInternal context
        
            // fin
            textureInternal

        | TextureDataNative (metadata, bytesPtr, disposer) ->
            use _ = disposer
            let mipmapMode = if mipmaps then MipmapAuto else MipmapNone
            let textureInternal = TextureInternal.create mipmapMode AttachmentNone Texture2d VkImageUsageFlags.None compression.ImageFormat compression.PixelFormat metadata context
            TextureInternal.upload metadata 0 0 bytesPtr thread textureInternal context
            if mipmaps then TextureInternal.generateMipmaps metadata 0 thread textureInternal context
            textureInternal

        | TextureData3d (_, texture3d) ->
            let pixelFormat = if texture3d.Texture3dFormat.IsR8 then Red else Rgba
            TextureInternal.createTexture3d texture3d.Texture3dFormat pixelFormat texture3d.Texture3dMips thread context

    /// Create an internal 3d texture representation from 3d texture data, its mip levels given in order from the
    /// largest, each as its resolution and its bytes with its slices laid out one after another.
    static member createTexture3d (internalFormat : Vulkan.ImageFormat) pixelFormat (mipmaps : (Vector3i * byte array) array) thread context =

        // create texture
        let (resolution, _) = mipmaps[0]
        let metadata = TextureMetadata.make resolution.X resolution.Y
        let mipmapMode = if mipmaps.Length > 1 then MipmapManual mipmaps.Length else MipmapNone
        let textureInternal = TextureInternal.create mipmapMode AttachmentNone (Texture3d resolution.Z) VkImageUsageFlags.None internalFormat pixelFormat metadata context

        // upload every mip level in one submission
        let (queue, pool, fence) = TextureLoadThread.getResources thread context
        let commandBuffer = Hl.createTransientCommandBuffer pool
        let stagingBuffers =
            [|for mipLevel in 0 .. dec mipmaps.Length do
                let (resolution, bytes) = mipmaps[mipLevel]
                let size = ImageFormat.getImageSize resolution.X resolution.Y internalFormat * resolution.Z
                use bytesPin = new ArrayPin<_> (bytes)
                let stagingBuffer = VulkanBuffer.stageData size bytesPin.NativeInt context
                Hl.recordCopyBufferToImage3d commandBuffer resolution.X resolution.Y resolution.Z mipLevel stagingBuffer.VkBuffer textureInternal.Image
                stagingBuffer|]
        ConcurrentCommandQueue.runTransient commandBuffer pool fence queue
        for stagingBuffer in stagingBuffers do VulkanBuffer.destroy stagingBuffer context
        textureInternal

    /// Attempt to create an internal texture representation from a file.
    static member tryCreate minimal mipmaps (compression : TextureCompression) filePath thread context =
        match TextureData.tryCreate minimal filePath with
        | Some textureData ->
            let texture = TextureInternal.createFromData mipmaps compression textureData thread context
            Right texture
        | None -> Left ("Missing file or unloadable texture data '" + filePath + "'.")

    /// Destroy TextureInternal.
    static member destroy (textureInternal : TextureInternal) (context : VulkanContext) =
        TextureWrapper.destroy textureInternal.TextureWrapper_ context

    /// Check that the current texture size is the same as the given size, resizing if necessary. If used, must be called every frame.
    static member updateSize textureMetadata (textureInternal : TextureInternal) (context : VulkanContext) =
        if  textureMetadata.TextureWidth <> textureInternal.TextureMetadata_.TextureWidth ||
            textureMetadata.TextureHeight <> textureInternal.TextureMetadata_.TextureHeight then
            let textureWrapper = TextureWrapper.create textureInternal.PixelFormat_ textureInternal.ImageFormat_ textureMetadata textureInternal.MipLevels_ textureInternal.AttachmentMode_ textureInternal.TextureType_ textureInternal.ImageUsages_ context
            TextureWrapper.destroy textureInternal.TextureWrapper_ context
            textureInternal.TextureWrapper_ <- textureWrapper
            textureInternal.TextureMetadata_ <- textureMetadata
    
    /// Record commands to upload pixel data to TextureInternal. Can only be done once.
    static member uploadAsync commandBuffer metadata mipLevel layer pixels (textureInternal : TextureInternal) (context : VulkanContext) =
        match textureInternal.AttachmentMode_ with
        | AttachmentNone ->
            let uploadSize = ImageFormat.getImageSize metadata.TextureWidth metadata.TextureHeight textureInternal.ImageFormat_
            let stagingBuffer = VulkanBuffer.stageData uploadSize pixels context
            textureInternal.TextureWrapper_.StagingBuffers.Add stagingBuffer
            Hl.recordCopyBufferToImage commandBuffer metadata.TextureWidth metadata.TextureHeight mipLevel layer stagingBuffer.VkBuffer textureInternal.Image
        | AttachmentColor _
        | AttachmentDepth _ -> Log.warn "Upload not supported for attachment texture."

    /// Upload pixel data to TextureInternal. Can only be done once.
    static member upload metadata mipLevel layer pixels thread (textureInternal : TextureInternal) (context : VulkanContext) =

        // upload pixel data
        let (queue, pool, fence) = TextureLoadThread.getResources thread context
        let commandBuffer = Hl.createTransientCommandBuffer pool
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
            let commandBuffer = Hl.createTransientCommandBuffer pool
            Hl.recordGenerateMipmaps commandBuffer metadata.TextureWidth metadata.TextureHeight textureInternal.MipLevels layer textureInternal.Image
            ConcurrentCommandQueue.runTransient commandBuffer pool fence queue
        else Log.warn "Mipmap generation attempted on texture with only one mip level."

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
                match TextureInternal.tryCreate false false (Hl.inferTextureCompression filePath) filePath TextureStreamingThread context with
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

/// A container for textures to be destroyed once their frame has executed.
type TextureDumpster =
    private
        { Textures_ : Texture List }

    /// Destroy all textures from latest finished frame.
    static member dump dumpster context =
        for texture in dumpster.Textures_ do
            Texture.destroy texture context
        dumpster.Textures_.Clear ()

    /// Relinquish texture for safe destruction.
    static member toss texture dumpster =
        dumpster.Textures_.Add texture

    /// Create a TextureDumpster.
    static member create () =
        { Textures_ = List () }

    /// Destroy a TextureDumpster.
    static member destroy dumpster context =
        TextureDumpster.dump dumpster context

/// Memoizes and optionally threads texture loads.
type TextureClient (lazyTextureQueuesOpt : ConcurrentDictionary<_, _> option) =
    let textures = Dictionary<string, Texture> HashIdentity.Structural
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
            match TextureInternal.tryCreate desireLazy mipmaps compression filePath thread context with
            | Right textureInternal ->
                let texture =
                    if  desireLazy &&
                        not textureInternal.TextureType.IsTexture3d && // TODO: P1: consider supporting lazy 3d texture loading.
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
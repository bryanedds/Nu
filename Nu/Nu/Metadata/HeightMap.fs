// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Buffers.Binary
open System.IO
open System.Numerics
open Prime

/// The endianness which indicates byte order in a raw asset.
type [<Struct>] Endianness =
    | LittleEndian
    | BigEndian

/// The format of a raw asset.
type [<Struct>] RawFormat =
    | RawUInt8
    | RawUInt16 of Endianness : Endianness
    | RawUInt32 of Endianness : Endianness
    | RawSingle of Endianness : Endianness

/// A height map for 3d terrain constructed from a raw asset.
type [<Struct>] RawHeightMap =
    { Resolution : Vector2i
      RawFormat : RawFormat
      RawAsset : Raw AssetTag }

/// Metadata for a height map, including resolution, normalized heights, and positions and texture coordinates.
type HeightMapMetadata =
    { Resolution : Vector2i
      HeightsNormalized : single array
      PositionsAndTexCoordses : struct (Vector3 * Vector2) array }

/// A height map for terrain.
type [<StructuralEquality; NoComparison>] HeightMap =
    | ImageHeightMap of Image AssetTag // only supports 8-bit depth on Red channel
    | RawHeightMap of RawHeightMap

    static member private tryGetTextureData tryGetFilePath (assetTag : Image AssetTag) =
        match tryGetFilePath assetTag with
        | Some filePath ->
            match Vulkan.TextureData.tryCreate false filePath with
            | Some textureData ->
                let metadata = textureData.Metadata
                let (compressed, bytes) = textureData.Bytes
                Vulkan.TextureData.destroy textureData
                ValueSome (metadata, compressed, bytes)
            | None -> ValueNone
        | None -> ValueNone

    static member private tryGetRawAssetData tryGetFilePath (assetTag : Raw AssetTag) =
        match tryGetFilePath assetTag with
        | Some filePath ->
            try let bytes = File.ReadAllBytes filePath
                ValueSome bytes
            with exn ->
                Log.info ("Could not load texture '" + filePath + "' due to: " + scstring exn)
                ValueNone
        | None -> ValueNone

    static member private tryGetImageHeightMapMetadata tryGetFilePath (bounds : Box3) tiles image =

        // attempt to load texture data
        match HeightMap.tryGetTextureData tryGetFilePath image with
        | ValueSome (metadata, compressed, bytes) ->

            // currently only supporting height data from block-compressed files
            if not compressed then

                // compute normalized heights
                let resolutionX = metadata.TextureWidth
                let resolutionY = metadata.TextureHeight
                let scalar = 1.0f / single Byte.MaxValue
                let heightsNormalized =
                    [|for y in 0 .. dec resolutionY do
                        for x in 0 .. dec resolutionX do
                            let index = (resolutionX * y + x) * 4 + 2 // extract r channel of pixel
                            single bytes[index] * scalar|]

                // compute positions and tex coordses
                let quadSizeX = bounds.Size.X / single (dec resolutionX)
                let quadSizeY = bounds.Size.Z / single (dec resolutionY)
                let terrainHeight = bounds.Size.Y
                let terrainPositionX = bounds.Min.X
                let terrainPositionY = bounds.Min.Y
                let terrainPositionZ = bounds.Min.Z
                let texelWidth = 1.0f / single resolutionX
                let texelHeight = 1.0f / single resolutionY
                let positionsAndTexCoordses =
                    [|for y in 0 .. dec resolutionY do
                        for x in 0 .. dec resolutionX do
                            let normalized = heightsNormalized[y * resolutionX + x]
                            let position = v3 (single x * quadSizeX + terrainPositionX) (normalized * terrainHeight + terrainPositionY) (single y * quadSizeY + terrainPositionZ)
                            let texCoords = v2 (single x * texelWidth) (single y * texelHeight) * tiles
                            struct (position, texCoords)|]

                // fin
                ValueSome { Resolution = v2i resolutionX resolutionY; HeightsNormalized = heightsNormalized; PositionsAndTexCoordses = positionsAndTexCoordses }
            else Log.info "Block-compressed image files are unsupported for use as height maps."; ValueNone
        | ValueNone -> ValueNone

    static member private tryGetRawHeightMapMetadata tryGetFilePath (bounds : Box3) tiles map =

        // ensure raw asset exists
        match HeightMap.tryGetRawAssetData tryGetFilePath map.RawAsset with
        | ValueSome rawAsset ->

            // Validate before allocating or slicing, including products that exceed Int32.
            let resolutionX = map.Resolution.X
            let resolutionY = map.Resolution.Y
            let sampleSize =
                match map.RawFormat with
                | RawUInt8 -> sizeof<byte>
                | RawUInt16 _ -> sizeof<uint16>
                | RawUInt32 _ -> sizeof<uint32>
                | RawSingle _ -> sizeof<single>
            if resolutionX < 2 || resolutionY < 2 then
                Log.infoOnce ("Ignoring raw height map. " + nameof map.Resolution + " must span at least one quad.")
                ValueNone
            elif int64 resolutionX * int64 resolutionY > int64 (rawAsset.Length / sampleSize) then
                Log.infoOnce ("Ignoring truncated raw height map " + scstring map.RawAsset + ".")
                ValueNone
            else
                let quadSizeX = bounds.Size.X / single (dec resolutionX)
                let quadSizeY = bounds.Size.Z / single (dec resolutionY)
                let terrainHeight = bounds.Size.Y
                let terrainPositionX = bounds.Min.X
                let terrainPositionY = bounds.Min.Y
                let terrainPositionZ = bounds.Min.Z
                let texelWidth = 1.0f / single resolutionX
                let texelHeight = 1.0f / single resolutionY
                let count = resolutionY * resolutionX
                let heightsNormalized = Array.zeroCreate<single> count
                match map.RawFormat with
                | RawUInt8 ->
                    let scalar = 1.0f / single Byte.MaxValue
                    for i in 0 .. dec count do
                        heightsNormalized[i] <- single rawAsset[i] * scalar
                | RawUInt16 endianness ->
                    let scalar = 1.0f / single UInt16.MaxValue
                    for i in 0 .. dec count do
                        let value =
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.ReadUInt16LittleEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                            | BigEndian -> BinaryPrimitives.ReadUInt16BigEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                        heightsNormalized[i] <- single value * scalar
                | RawUInt32 endianness ->
                    let scalar = 1.0f / single UInt32.MaxValue
                    for i in 0 .. dec count do
                        let value =
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.ReadUInt32LittleEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                            | BigEndian -> BinaryPrimitives.ReadUInt32BigEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                        heightsNormalized[i] <- single value * scalar
                | RawSingle endianness ->
                    for i in 0 .. dec count do
                        let value =
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.ReadSingleLittleEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                            | BigEndian -> BinaryPrimitives.ReadSingleBigEndian (ReadOnlySpan<byte> (rawAsset, i * sampleSize, sampleSize))
                        heightsNormalized[i] <- value

                // compute positions and tex coordses
                let positionsAndTexCoordses = Array.zeroCreate<struct (Vector3 * Vector2)> count
                for y in 0 .. dec resolutionY do
                    for x in 0 .. dec resolutionX do
                        let normalized = heightsNormalized[y * resolutionX + x]
                        let position = v3 (single x * quadSizeX + terrainPositionX) (normalized * terrainHeight + terrainPositionY) (single y * quadSizeY + terrainPositionZ)
                        let texCoords = v2 (single x * texelWidth) (1.0f - single y * texelHeight) * tiles // NOTE: flip y because textures are loaded 'upside-down'
                        positionsAndTexCoordses[y * resolutionX + x] <- struct (position, texCoords)

                // fin
                ValueSome { Resolution = v2i resolutionX resolutionY; HeightsNormalized = heightsNormalized; PositionsAndTexCoordses = positionsAndTexCoordses }
        | ValueNone -> ValueNone

    /// Attempt to compute height map metadata, loading assets as required.
    /// NOTE: if the heightmap pixel represents a quad in the terrain geometry in the exporting program, the geometry
    /// produced here is slightly different, with the border slightly clipped, and the terrain and quad size, slightly
    /// larger. i.e if the original map is 32m^2 and the original quad 1m^2 and the heightmap is 32x32, the quad axes
    /// below will be > 1.0.
    static member tryGetMetadata (tryGetFilePath : AssetTag -> string option) bounds tiles heightMap =
        match heightMap with
        | ImageHeightMap image -> HeightMap.tryGetImageHeightMapMetadata tryGetFilePath bounds tiles image
        | RawHeightMap map -> HeightMap.tryGetRawHeightMapMetadata tryGetFilePath bounds tiles map
// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Buffers.Binary
open System.Collections.Generic
open System.Globalization
open System.Numerics
open System.Text
open ImageMagick
open Prime
open Nu

/// The kind of a 3d terrain's map that the Gaia editor edits in memory.
type TerrainMapKind =
    | HeightTerrainMap // the terrain's heights
    | BlendTerrainMap // the weights of the terrain's blend material's layers
    | TintTerrainMap // the terrain's tint
    | ControlTerrainMap // a foliage's lean, density and height across its terrain

    /// The map's name as MCP tools take it.
    member this.Name =
        match this with
        | HeightTerrainMap -> "Height"
        | BlendTerrainMap -> "Blend"
        | TintTerrainMap -> "Tint"
        | ControlTerrainMap -> "Control"

    /// Attempt to parse a map's name as MCP tools take it.
    static member tryParse (name : string) =
        match name.Trim().ToLowerInvariant () with
        | "height" -> Right HeightTerrainMap
        | "blend" -> Right BlendTerrainMap
        | "tint" -> Right TintTerrainMap
        | "control" -> Right ControlTerrainMap
        | _ -> Left ("'" + name + "' isn't a terrain map; give Height, Blend, Tint or Control.")

/// The assets that a terrain map is kept in.
type TerrainMapAssets =
    | RawHeightAssets of RawHeightMap
    | ImageHeightAssets of Image AssetTag
    | RgbaBlendAssets of Image AssetTag
    | RedsBlendAssets of Image AssetTag array
    | ImageAssets of Image AssetTag // a tint or control image
    | NoAssets // a tint or control map that's yet to have an image

    /// The asset tags of the assets, in the order their files are encoded.
    member this.AssetTags =
        match this with
        | RawHeightAssets raw -> [raw.RawAsset :> AssetTag]
        | ImageHeightAssets image | RgbaBlendAssets image | ImageAssets image -> [image :> AssetTag]
        | RedsBlendAssets images -> [for image in images do image :> AssetTag]
        | NoAssets -> []

/// The contents of a file that a terrain map is encoded to.
type TerrainMapFile =
    | RawFile of Bytes : byte array
    | ImageFile of Resolution : Vector2i * Rgba : byte array

/// A terrain map held in memory while it's edited, before it's applied to its assets. Heights are in meters, other
/// values in [0, 1], and the values are interleaved by channel with the first row at the terrain's minimum z and the
/// first column at its minimum x, as the terrain's vertices are laid out.
type TerrainMap =
    { TerrainMapEntity : Entity // the terrain, or a foliage for its control map
      TerrainMapKind : TerrainMapKind
      TerrainMapAssets : TerrainMapAssets
      TerrainBounds : Box3
      Resolution : Vector2i
      Channels : int
      Values : single array
      SourceWriteTimes : Map<string, DateTime> // when its assets' source files were last written as it read them
      Changed : bool }

/// TerrainMap functions.
[<RequireQualifiedAccess>]
module TerrainMap =

    let private BlendViewColors =
        [|v3 1.0f 0.0f 0.0f; v3 0.0f 1.0f 0.0f; v3 0.0f 0.0f 1.0f; v3 1.0f 1.0f 0.0f
          v3 0.0f 1.0f 1.0f; v3 1.0f 0.0f 1.0f; v3 1.0f 0.5f 0.0f; v3 1.0f 1.0f 1.0f|]

    let private formatValue (value : single) =
        value.ToString ("0.###", CultureInfo.InvariantCulture)

    let private smoothstep (value : single) =
        let value = Math.Clamp (value, 0.0f, 1.0f)
        value * value * (3.0f - 2.0f * value)

    /// The names of a map's channels.
    let getChannelNames map =
        match map.TerrainMapKind with
        | HeightTerrainMap -> ["height"]
        | BlendTerrainMap -> [for i in 0 .. dec map.Channels do "layer " + string i]
        | TintTerrainMap -> ["red"; "green"; "blue"]
        | ControlTerrainMap -> ["lean x"; "lean z"; "density"; "height"]

    /// The meters between a map's texels in x and z.
    let getTexelSpacing map =
        v2
            (map.TerrainBounds.Size.X / single (max 1 (dec map.Resolution.X)))
            (map.TerrainBounds.Size.Z / single (max 1 (dec map.Resolution.Y)))

    /// The world position (x, z) of a map's texel.
    let getPosition map x y =
        let spacing = getTexelSpacing map
        v2 (map.TerrainBounds.Min.X + single x * spacing.X) (map.TerrainBounds.Min.Z + single y * spacing.Y)

    /// The fractional texel (column, row) at a world position (x, z).
    let getTexel map (position : Vector2) =
        let bounds = map.TerrainBounds
        v2
            ((position.X - bounds.Min.X) / bounds.Size.X * single (dec map.Resolution.X))
            ((position.Y - bounds.Min.Z) / bounds.Size.Z * single (dec map.Resolution.Y))

    /// Sample a map's channel at a world position (x, z), interpolating between texels and clamping to its edges.
    let sample map channel position =
        let texel = getTexel map position
        let u = Math.Clamp (texel.X, 0.0f, single (dec map.Resolution.X))
        let v = Math.Clamp (texel.Y, 0.0f, single (dec map.Resolution.Y))
        let u0 = min (int u) (max 0 (map.Resolution.X - 2))
        let v0 = min (int v) (max 0 (map.Resolution.Y - 2))
        let u1 = min (inc u0) (dec map.Resolution.X)
        let v1 = min (inc v0) (dec map.Resolution.Y)
        let fu = Math.Clamp (u - single u0, 0.0f, 1.0f)
        let fv = Math.Clamp (v - single v0, 0.0f, 1.0f)
        let value x y = map.Values[(y * map.Resolution.X + x) * map.Channels + channel]
        let value0 = Math.Lerp (value u0 v0, value u1 v0, fu)
        let value1 = Math.Lerp (value u0 v1, value u1 v1, fu)
        Math.Lerp (value0, value1, fv)

    /// Sample the slope in radians from flat of a height map at a world position (x, z).
    let sampleSlope map position =
        let spacing = getTexelSpacing map
        let dx = (sample map 0 (position + v2 spacing.X 0.0f) - sample map 0 (position - v2 spacing.X 0.0f)) / (2.0f * spacing.X)
        let dz = (sample map 0 (position + v2 0.0f spacing.Y) - sample map 0 (position - v2 0.0f spacing.Y)) / (2.0f * spacing.Y)
        MathF.Atan (MathF.Sqrt (dx * dx + dz * dz))

    /// Count the heights of a height map that lie outside its terrain's height range, which applying clamps.
    let countHeightsOutOfRange map =
        match map.TerrainMapKind with
        | HeightTerrainMap ->
            let bounds = map.TerrainBounds
            map.Values |> Array.filter (fun height -> height < bounds.Min.Y || height > bounds.Max.Y) |> Array.length
        | BlendTerrainMap | TintTerrainMap | ControlTerrainMap -> 0

    /// Attempt to read the heights of a terrain from its height map.
    let private tryReadHeights (terrain : Entity) world =
        let bounds = terrain.GetBounds world
        let heightMap = terrain.GetHeightMap world
        match HeightMap.tryGetMetadata Metadata.tryGetFilePath bounds v2One heightMap with
        | ValueSome metadata ->
            let heights = metadata.HeightsNormalized |> Array.map (fun normalized -> bounds.Min.Y + normalized * bounds.Size.Y)
            Right (bounds, heightMap, metadata.Resolution, heights)
        | ValueNone -> Left "Could not read the terrain's height map."

    /// Attempt to read the channels of an image.
    let private tryReadImageChannels (image : Image AssetTag) channels =
        match Option.bind Vulkan.TextureData.tryGetPixels (Metadata.tryGetFilePath image) with
        | Some (resolution, pixels) ->
            let values = Array.zeroCreate<single> (pixels.Length * channels)
            for i in 0 .. dec pixels.Length do
                let pixel = pixels[i]
                for channel in 0 .. dec channels do values[i * channels + channel] <- pixel[channel]
            Right (resolution, values)
        | None -> Left ("Could not read the image " + scstring image + "; it must be an uncompressed image or a dds.")

    /// Attempt to get the bounds of the terrain that a map covers now, which may have changed since it was opened.
    let tryGetTerrainBounds (entity : Entity) kind world =
        match kind with
        | HeightTerrainMap | BlendTerrainMap | TintTerrainMap ->
            if entity.GetExists world && entity.Has<TerrainFacet> world then Some (entity.GetBounds world) else None
        | ControlTerrainMap ->
            match tryResolve (entity.GetTerrain world) entity with
            | Some terrain when terrain.GetExists world && terrain.Has<TerrainFacet> world -> Some (terrain.GetBounds world)
            | Some _ | None -> None

    /// Attempt to get the assets that an entity's properties keep a map in now, which undo may have changed since the
    /// map was read or applied.
    let tryGetAssets (entity : Entity) kind world =
        match kind with
        | HeightTerrainMap ->
            match entity.GetHeightMap world with
            | RawHeightMap raw -> Right (RawHeightAssets raw)
            | ImageHeightMap image -> Right (ImageHeightAssets image)
        | BlendTerrainMap ->
            match entity.GetTerrainMaterial world with
            | BlendMaterial blendMaterial ->
                match blendMaterial.BlendMap with
                | RgbaMap image -> Right (RgbaBlendAssets image)
                | RedsMap images -> Right (RedsBlendAssets images)
            | FlatMaterial _ -> Left "The terrain has a flat material; give it a BlendMaterial to have a Blend map."
        | TintTerrainMap ->
            match entity.GetTintImageOpt world with
            | Some image -> Right (ImageAssets image)
            | None -> Right NoAssets
        | ControlTerrainMap ->
            match entity.GetControlImageOpt world with
            | Some image -> Right (ImageAssets image)
            | None -> Right NoAssets

    /// Attempt to make a map by reading it from its entity's assets.
    let tryMake (entity : Entity) kind world =
        let make assets bounds resolution channels values =
            { TerrainMapEntity = entity
              TerrainMapKind = kind
              TerrainMapAssets = assets
              TerrainBounds = bounds
              Resolution = resolution
              Channels = channels
              Values = values
              SourceWriteTimes = Map.empty
              Changed = false }
        match kind with
        | HeightTerrainMap | BlendTerrainMap | TintTerrainMap when not (entity.Has<TerrainFacet> world) ->
            Left "It isn't a terrain."
        | HeightTerrainMap ->
            match tryReadHeights entity world with
            | Right (bounds, heightMap, resolution, heights) ->
                let assets = match heightMap with RawHeightMap raw -> RawHeightAssets raw | ImageHeightMap image -> ImageHeightAssets image
                Right (make assets bounds resolution 1 heights)
            | Left error -> Left error
        | BlendTerrainMap ->
            match entity.GetTerrainMaterial world with
            | BlendMaterial blendMaterial ->
                let bounds = entity.GetBounds world
                match blendMaterial.BlendMap with
                | RgbaMap image ->
                    match tryReadImageChannels image 4 with
                    | Right (resolution, values) -> Right (make (RgbaBlendAssets image) bounds resolution 4 values)
                    | Left error -> Left error
                | RedsMap images when Array.isEmpty images -> Left "The terrain's blend map has no images."
                | RedsMap images ->
                    let reds = images |> Array.map (fun image -> tryReadImageChannels image 1)
                    match reds |> Array.tryPick (function Left error -> Some error | Right _ -> None) with
                    | Some error -> Left error
                    | None ->
                        let reds = reds |> Array.map (function Right red -> red | Left _ -> failwithumf ())
                        let resolution = fst reds[0]
                        if reds |> Array.forall (fun (redResolution, _) -> redResolution = resolution) then
                            let channels = reds.Length
                            let values = Array.zeroCreate<single> (resolution.X * resolution.Y * channels)
                            for channel in 0 .. dec channels do
                                let red = snd reds[channel]
                                for i in 0 .. dec red.Length do values[i * channels + channel] <- red[i]
                            Right (make (RedsBlendAssets images) bounds resolution channels values)
                        else Left "The terrain's blend images differ in resolution."
            | FlatMaterial _ -> Left "The terrain has a flat material; give it a BlendMaterial to have a Blend map."
        | TintTerrainMap ->
            let bounds = entity.GetBounds world
            match entity.GetTintImageOpt world with
            | Some image ->
                match tryReadImageChannels image 3 with
                | Right (resolution, values) -> Right (make (ImageAssets image) bounds resolution 3 values)
                | Left error -> Left error
            | None ->
                match tryReadHeights entity world with
                | Right (_, _, resolution, _) -> Right (make NoAssets bounds resolution 3 (Array.create (resolution.X * resolution.Y * 3) 1.0f))
                | Left error -> Left error
        | ControlTerrainMap ->
            if entity.Has<FoliageFacet> world then
                match tryResolve (entity.GetTerrain world) entity with
                | Some terrain when terrain.GetExists world && terrain.Has<TerrainFacet> world ->
                    let bounds = terrain.GetBounds world
                    match entity.GetControlImageOpt world with
                    | Some image ->
                        match tryReadImageChannels image 4 with
                        | Right (resolution, values) -> Right (make (ImageAssets image) bounds resolution 4 values)
                        | Left error -> Left error
                    | None ->
                        match tryReadHeights terrain world with
                        | Right (_, _, resolution, _) ->
                            let values = Array.init (resolution.X * resolution.Y * 4) (fun i -> if i % 4 < 2 then 0.5f else 1.0f)
                            Right (make NoAssets bounds resolution 4 values)
                        | Left error -> Left error
                | Some _ | None -> Left ("The foliage's terrain, " + scstring (entity.GetTerrain world) + ", isn't a terrain.")
            else Left "It isn't a foliage, which a Control map belongs to."

    /// Describe a map, its channels' ranges, and what applying would clamp, naming its entity by the given address.
    let describe addressStr map =
        let builder = StringBuilder ()
        let bounds = map.TerrainBounds
        let spacing = getTexelSpacing map
        let assetsStr =
            match map.TerrainMapAssets.AssetTags with
            | [] -> "with no assets yet"
            | assetTags -> "in " + (assetTags |> List.map scstring |> String.join ", ")
        builder.Append(map.TerrainMapKind.Name + " map of " + addressStr)
               .Append(if map.Changed then " (changed since read or applied)" else "")
               .Append(", " + assetsStr + ".\n")
               .Append("Resolution " + string map.Resolution.X + "x" + string map.Resolution.Y + " texels, " +
                       formatValue spacing.X + " by " + formatValue spacing.Y + " m apart, covering x " +
                       formatValue bounds.Min.X + " to " + formatValue bounds.Max.X + " and z " +
                       formatValue bounds.Min.Z + " to " + formatValue bounds.Max.Z + " m; row 0 is at the least z.\n") |> ignore
        let channelNames = getChannelNames map
        for channel in 0 .. dec map.Channels do
            let mutable minimum = Single.MaxValue
            let mutable maximum = Single.MinValue
            let mutable sum = 0.0
            for i in channel .. map.Channels .. dec map.Values.Length do
                let value = map.Values[i]
                minimum <- min minimum value
                maximum <- max maximum value
                sum <- sum + double value
            let mean = sum / double (max 1 (map.Values.Length / map.Channels))
            builder.Append("Channel " + string channel + " (" + channelNames[channel] + "): least " + formatValue minimum +
                           ", greatest " + formatValue maximum + ", mean " + formatValue (single mean) + ".\n") |> ignore
        match map.TerrainMapKind with
        | HeightTerrainMap ->
            builder.Append("The terrain's height range is " + formatValue bounds.Min.Y + " to " + formatValue bounds.Max.Y + " m") |> ignore
            match countHeightsOutOfRange map with
            | 0 -> builder.Append ".\n" |> ignore
            | count -> builder.Append("; " + string count + " heights lie outside it and are clamped when applied unless the terrain's bounds grow to hold them.\n") |> ignore
        | BlendTerrainMap | TintTerrainMap | ControlTerrainMap -> ()
        string builder

    /// Describe a map's values at world positions, in a region of texels, or in a downsampled grid.
    let tryDescribeValues map (points : Vector2 list) (regionOpt : (Vector2i * Vector2i) option) (gridOpt : int option) =
        let builder = StringBuilder ()
        let appendTexel x y =
            let index = (y * map.Resolution.X + x) * map.Channels
            if map.Channels = 1 then builder.Append (formatValue map.Values[index]) |> ignore
            else
                builder.Append '(' |> ignore
                for channel in 0 .. dec map.Channels do
                    if channel > 0 then builder.Append ' ' |> ignore
                    builder.Append (formatValue map.Values[index + channel]) |> ignore
                builder.Append ')' |> ignore
        for point in points do
            builder.Append("At " + formatValue point.X + ", " + formatValue point.Y + ":") |> ignore
            for channel in 0 .. dec map.Channels do builder.Append(" " + formatValue (sample map channel point)) |> ignore
            builder.Append '\n' |> ignore
        let regionResult =
            match regionOpt with
            | Some (origin, size) ->
                if origin.X < 0 || origin.Y < 0 || size.X < 1 || size.Y < 1 || origin.X + size.X > map.Resolution.X || origin.Y + size.Y > map.Resolution.Y then
                    Left "The region must lie within the map."
                elif size.X * size.Y * map.Channels > Constants.Gaia.McpTerrainMapValuesMax then
                    Left ("The region has more than " + string Constants.Gaia.McpTerrainMapValuesMax + " values; give a smaller one.")
                else
                    builder.Append("Texels from (" + string origin.X + ", " + string origin.Y + "), row by row:\n") |> ignore
                    for y in origin.Y .. dec (origin.Y + size.Y) do
                        for x in origin.X .. dec (origin.X + size.X) do
                            if x > origin.X then builder.Append ' ' |> ignore
                            appendTexel x y
                        builder.Append '\n' |> ignore
                    Right ()
            | None -> Right ()
        let gridResult =
            match gridOpt with
            | Some grid ->
                let grid = max 2 grid
                if grid * grid * map.Channels > Constants.Gaia.McpTerrainMapValuesMax then
                    Left ("The grid has more than " + string Constants.Gaia.McpTerrainMapValuesMax + " values; give a smaller one.")
                else
                    builder.Append("A " + string grid + "x" + string grid + " grid sampled evenly across the map, row by row from the least z:\n") |> ignore
                    for j in 0 .. dec grid do
                        let y = int (MathF.Round (single j * single (dec map.Resolution.Y) / single (dec grid)))
                        for i in 0 .. dec grid do
                            let x = int (MathF.Round (single i * single (dec map.Resolution.X) / single (dec grid)))
                            if i > 0 then builder.Append ' ' |> ignore
                            appendTexel x y
                        builder.Append '\n' |> ignore
                    Right ()
            | None -> Right ()
        match (regionResult, gridResult) with
        | (Left error, _) | (_, Left error) -> Left error
        | (Right (), Right ()) -> Right (string builder)

    // shade the relief of a height map at a world position (x, z) by how squarely it faces a light from the least x and
    // z, 45 degrees up, flat ground shading as 1
    let private shadeRelief heightMap (position : Vector2) =
        let spacing = getTexelSpacing heightMap
        let dx = (sample heightMap 0 (position + v2 spacing.X 0.0f) - sample heightMap 0 (position - v2 spacing.X 0.0f)) / (2.0f * spacing.X)
        let dz = (sample heightMap 0 (position + v2 0.0f spacing.Y) - sample heightMap 0 (position - v2 0.0f spacing.Y)) / (2.0f * spacing.Y)
        let normal = (v3 -dx 1.0f -dz).Normalized
        let light = (v3 -1.0f (MathF.Sqrt 2.0f) -1.0f).Normalized
        let flat = Vector3.Dot (v3Up, light)
        let facing = max 0.0f (Vector3.Dot (normal, light) / flat)
        min (Constants.Gaia.TerrainMapReliefAmbient + (1.0f - Constants.Gaia.TerrainMapReliefAmbient) * facing) Constants.Gaia.TerrainMapReliefShadeMax

    // color a height by where it lies between the least and greatest heights, from green through tan to white
    let private colorHeight (amount : single) =
        let amount = Math.Clamp (amount, 0.0f, 1.0f)
        if amount < 0.5f then Vector3.Lerp (v3 0.2f 0.4f 0.2f, v3 0.6f 0.52f 0.36f, amount * 2.0f)
        else Vector3.Lerp (v3 0.6f 0.52f 0.36f, v3 0.95f 0.95f 0.95f, (amount - 0.5f) * 2.0f)

    /// Render a map as a PNG image with a description, downsampled to fit a size, optionally shading the relief of the
    /// given height map, which is the map itself for a height map.
    let view map (reliefOpt : TerrainMap option) (channelOpt : int option) (contourIntervalOpt : single option) sizeMax =
        let step = max 1 (int (MathF.Ceiling (single (max map.Resolution.X map.Resolution.Y) / single (max 1 sizeMax))))
        let resolution = v2i (dec map.Resolution.X / step + 1) (dec map.Resolution.Y / step + 1)
        let pixels = Array.zeroCreate<byte> (resolution.X * resolution.Y * 4)
        let toByte (value : single) = byte (MathF.Round (Math.Clamp (value, 0.0f, 1.0f) * 255.0f))
        let (minimum, maximum) =
            match map.TerrainMapKind with
            | HeightTerrainMap when channelOpt.IsNone || channelOpt = Some 0 -> (Array.min map.Values, Array.max map.Values)
            | _ -> (0.0f, 1.0f)
        let range = if maximum > minimum then maximum - minimum else 1.0f
        let getColor x y =
            let index = (y * map.Resolution.X + x) * map.Channels
            match channelOpt with
            | Some channel -> v3Dup ((map.Values[index + channel] - minimum) / range)
            | None ->
                match map.TerrainMapKind with
                | HeightTerrainMap ->
                    let amount = (map.Values[index] - minimum) / range
                    if reliefOpt.IsSome then colorHeight amount else v3Dup amount
                | BlendTerrainMap ->
                    let mutable color = v3Zero
                    for channel in 0 .. dec map.Channels do
                        color <- color + BlendViewColors[channel % BlendViewColors.Length] * map.Values[index + channel]
                    color
                | TintTerrainMap | ControlTerrainMap ->
                    v3 map.Values[index] map.Values[index + 1] map.Values[index + 2]
        let contour x y =
            match contourIntervalOpt with
            | Some interval when interval > 0.0f && map.TerrainMapKind = HeightTerrainMap ->
                let level x y = MathF.Floor (map.Values[(y * map.Resolution.X + x) * map.Channels] / interval)
                let x' = min (x + step) (dec map.Resolution.X)
                let y' = min (y + step) (dec map.Resolution.Y)
                level x y <> level x' y || level x y <> level x y'
            | Some _ | None -> false
        for j in 0 .. dec resolution.Y do
            for i in 0 .. dec resolution.X do
                let x = min (i * step) (dec map.Resolution.X)
                let y = min (j * step) (dec map.Resolution.Y)
                let color =
                    if contour x y then v3 1.0f 0.3f 0.0f
                    else
                        match reliefOpt with
                        | Some relief -> getColor x y * shadeRelief relief (getPosition map x y)
                        | None -> getColor x y
                let index = (j * resolution.X + i) * 4
                pixels[index] <- toByte color.X
                pixels[index + 1] <- toByte color.Y
                pixels[index + 2] <- toByte color.Z
                pixels[index + 3] <- 255uy
        use image = new MagickImage ()
        image.ReadPixels (pixels, PixelReadSettings (uint resolution.X, uint resolution.Y, StorageType.Char, PixelMapping.RGBA))
        let png = image.ToByteArray MagickFormat.Png
        let shownStr =
            match (channelOpt, map.TerrainMapKind) with
            | (Some channel, _) -> "channel " + string channel + " (" + (getChannelNames map)[channel] + ") in gray"
            | (None, HeightTerrainMap) when reliefOpt.IsSome -> "heights colored from green through tan to white"
            | (None, HeightTerrainMap) -> "heights in gray"
            | (None, BlendTerrainMap) -> "layers 0 to " + string (dec map.Channels) + " as red, lime, blue, yellow, cyan, magenta, orange and white"
            | (None, TintTerrainMap) -> "the tint's colors"
            | (None, ControlTerrainMap) -> "lean x as red, lean z as green and density as blue"
        let text =
            "Image of " + string resolution.X + "x" + string resolution.Y + " pixels, one per " + string step + " texels, showing " + shownStr +
            (if minimum <> 0.0f || maximum <> 1.0f then " from " + formatValue minimum + " to " + formatValue maximum else "") +
            (if reliefOpt.IsSome then ", shaded by the terrain's relief as lit from the top left" else "") +
            (match contourIntervalOpt with Some interval when map.TerrainMapKind = HeightTerrainMap -> ", with orange contours every " + formatValue interval + " m" | _ -> "") +
            ". Its top row is at the terrain's least z and its left column at its least x."
        (png, text)

    // compute an operation's mask, as a weight per texel and the texel rectangle outside which it's zero, and, for a
    // path, the parameterized segment nearest each texel
    let private tryComputeMask map (operation : McpArguments.TerrainMapOperation) =
        let falloff = Math.Clamp (Option.defaultValue Constants.Gaia.TerrainMapFalloffDefault operation.Falloff, 0.0f, 1.0f)
        let fade distance halfWidth =
            if distance >= halfWidth then 0.0f
            else
                let inner = halfWidth * (1.0f - falloff)
                if distance <= inner then 1.0f else smoothstep ((halfWidth - distance) / (halfWidth - inner))
        let getRect (minimum : Vector2) (maximum : Vector2) =
            let texelMin = getTexel map minimum
            let texelMax = getTexel map maximum
            (max 0 (int (MathF.Floor texelMin.X)), max 0 (int (MathF.Floor texelMin.Y)),
             min (dec map.Resolution.X) (int (MathF.Ceiling texelMax.X)), min (dec map.Resolution.Y) (int (MathF.Ceiling texelMax.Y)))
        match (operation.Center, operation.Points, operation.Polygon) with
        | (Some _, Some _, _) | (Some _, _, Some _) | (_, Some _, Some _) ->
            Left "Give one mask: a circle's center, a path's points or a polygon's points."
        | (Some center, None, None) ->
            match operation.Radius with
            | Some radius when radius > 0.0f ->
                let weights = Array.zeroCreate<single> (map.Resolution.X * map.Resolution.Y)
                let (x0, y0, x1, y1) = getRect (center - v2Dup radius) (center + v2Dup radius)
                for y in y0 .. y1 do
                    for x in x0 .. x1 do
                        weights[y * map.Resolution.X + x] <- fade (getPosition map x y - center).Magnitude radius
                Right (weights, (x0, y0, x1, y1), None)
            | Some _ | None -> Left "A circle mask needs a radius greater than 0."
        | (None, Some points, None) ->
            match operation.Width with
            | Some width when width > 0.0f && points.Length >= 2 ->
                let points = Array.ofList points
                let halfWidth = width * 0.5f
                let weights = Array.zeroCreate<single> (map.Resolution.X * map.Resolution.Y)
                let nearests = Array.zeroCreate<struct (int * single)> (map.Resolution.X * map.Resolution.Y)
                let minimum = Array.reduce (fun (a : Vector2) b -> Vector2.Min (a, b)) points - v2Dup halfWidth
                let maximum = Array.reduce (fun (a : Vector2) b -> Vector2.Max (a, b)) points + v2Dup halfWidth
                let (x0, y0, x1, y1) = getRect minimum maximum
                for y in y0 .. y1 do
                    for x in x0 .. x1 do
                        let position = getPosition map x y
                        let mutable distanceNearest = Single.MaxValue
                        let mutable nearest = struct (0, 0.0f)
                        for i in 0 .. points.Length - 2 do
                            let start = points[i]
                            let segment = points[inc i] - start
                            let lengthSquared = segment.MagnitudeSquared
                            let t = if lengthSquared > 0.0f then Math.Clamp (Vector2.Dot (position - start, segment) / lengthSquared, 0.0f, 1.0f) else 0.0f
                            let distance = (position - (start + segment * t)).Magnitude
                            if distance < distanceNearest then
                                distanceNearest <- distance
                                nearest <- struct (i, t)
                        let index = y * map.Resolution.X + x
                        weights[index] <- fade distanceNearest halfWidth
                        nearests[index] <- nearest
                Right (weights, (x0, y0, x1, y1), Some (points, nearests))
            | Some _ | None -> Left "A path mask needs at least two points and a width greater than 0."
        | (None, None, Some polygon) ->
            match Array.ofList polygon with
            | points when points.Length >= 3 ->
                let fade = max 0.0f (Option.defaultValue 0.0f operation.EdgeFade)
                let weights = Array.zeroCreate<single> (map.Resolution.X * map.Resolution.Y)
                let minimum = Array.reduce (fun (a : Vector2) b -> Vector2.Min (a, b)) points
                let maximum = Array.reduce (fun (a : Vector2) b -> Vector2.Max (a, b)) points
                let (x0, y0, x1, y1) = getRect minimum maximum
                for y in y0 .. y1 do
                    for x in x0 .. x1 do

                        // find whether the texel's inside by the even-odd rule, and its distance to the nearest edge
                        let position = getPosition map x y
                        let mutable inside = false
                        let mutable distanceNearest = Single.MaxValue
                        for i in 0 .. dec points.Length do
                            let start = points[i]
                            let stop = points[(inc i) % points.Length]
                            if (start.Y > position.Y) <> (stop.Y > position.Y) &&
                               position.X < start.X + (position.Y - start.Y) / (stop.Y - start.Y) * (stop.X - start.X) then
                                inside <- not inside
                            let segment = stop - start
                            let lengthSquared = segment.MagnitudeSquared
                            let t = if lengthSquared > 0.0f then Math.Clamp (Vector2.Dot (position - start, segment) / lengthSquared, 0.0f, 1.0f) else 0.0f
                            distanceNearest <- min distanceNearest (position - (start + segment * t)).Magnitude

                        // weigh it in, fading in from the edge
                        if inside then
                            weights[y * map.Resolution.X + x] <- if fade > 0.0f then smoothstep (distanceNearest / fade) else 1.0f

                Right (weights, (x0, y0, x1, y1), None)
            | _ -> Left "A polygon mask needs at least three points."
        | (None, None, None) ->
            Right (Array.create (map.Resolution.X * map.Resolution.Y) 1.0f, (0, 0, dec map.Resolution.X, dec map.Resolution.Y), None)

    // hash a lattice point to a value in [-1, 1]
    let private hashLattice (x : int) (y : int) (seed : int) =
        let mutable hash = uint32 x * 374761393u + uint32 y * 668265263u + uint32 seed * 2246822519u
        hash <- (hash ^^^ (hash >>> 13)) * 1274126177u
        hash <- hash ^^^ (hash >>> 16)
        single hash / single UInt32.MaxValue * 2.0f - 1.0f

    // sample gradient noise in about [-1, 1], interpolating the lattice's randomly directed gradients with a quintic
    let private sampleGradientNoise (position : Vector2) seed =
        let x0 = int (MathF.Floor position.X)
        let y0 = int (MathF.Floor position.Y)
        let fx = position.X - single x0
        let fy = position.Y - single y0
        let gradient x y (offsetX : single) (offsetY : single) =
            let angle = hashLattice x y seed * MathF.PI
            MathF.Cos angle * offsetX + MathF.Sin angle * offsetY
        let fade (t : single) = t * t * t * (t * (t * 6.0f - 15.0f) + 10.0f)
        let u = fade fx
        let v = fade fy
        let value0 = Math.Lerp (gradient x0 y0 fx fy, gradient (inc x0) y0 (fx - 1.0f) fy, u)
        let value1 = Math.Lerp (gradient x0 (inc y0) fx (fy - 1.0f), gradient (inc x0) (inc y0) (fx - 1.0f) (fy - 1.0f), u)
        Math.Lerp (value0, value1, v) * MathF.Sqrt 2.0f

    // sample fractal noise whose largest features have the given wavelength, smooth noise lying in [-1, 1] and ridged
    // noise, whose sharp crests are where the smooth noise crosses zero, lying in [0, 1]
    let private sampleFractalNoise (position : Vector2) wavelength octaves seed ridged =
        let mutable value = 0.0f
        let mutable amplitude = 1.0f
        let mutable amplitudes = 0.0f
        let mutable frequency = 1.0f / wavelength
        for octave in 0 .. dec octaves do
            let noise = Math.Clamp (sampleGradientNoise (position * frequency) (seed + octave), -1.0f, 1.0f)
            let noise = if ridged then (1.0f - abs noise) * (1.0f - abs noise) else noise
            value <- value + noise * amplitude
            amplitudes <- amplitudes + amplitude
            amplitude <- amplitude * 0.5f
            frequency <- frequency * 2.0f
        value / amplitudes

    // sample fractal noise at a position displaced by two more smooth noises of the same wavelength, by up to the given
    // distance, so that its features bend and stretch irregularly
    let private sampleWarpedNoise (position : Vector2) wavelength octaves seed ridged warp =
        let position =
            if warp > 0.0f then
                let warpX = sampleFractalNoise (position + v2 52.0f 13.0f) wavelength octaves (seed + 1000) false
                let warpZ = sampleFractalNoise (position + v2 17.0f 92.0f) wavelength octaves (seed + 2000) false
                position + v2 warpX warpZ * warp
            else position
        sampleFractalNoise position wavelength octaves seed ridged

    // weigh a value by how far inside a range it is, fading out over the given distance beyond the range's ends
    let private weighInRange (value : single) (minimumOpt : single option) (maximumOpt : single option) (fade : single) =
        let weigh beyond = if beyond <= 0.0f then 1.0f elif fade > 0.0f then max 0.0f (1.0f - beyond / fade) else 0.0f
        let weightMinimum = match minimumOpt with Some minimum -> weigh (minimum - value) | None -> 1.0f
        let weightMaximum = match maximumOpt with Some maximum -> weigh (value - maximum) | None -> 1.0f
        weightMinimum * weightMaximum

    /// Attempt to apply an operation to a map, sampling heights for splatting from the given height map.
    let tryEdit (heightMapOpt : TerrainMap option) (operation : McpArguments.TerrainMapOperation) map =
        let values = Array.copy map.Values
        let channels = map.Channels
        let strength = Math.Clamp (Option.defaultValue 1.0f operation.Strength, 0.0f, 1.0f)
        let heights = map.TerrainMapKind = HeightTerrainMap
        let channelsResult =
            match operation.Channel with
            | Some channel when channel < 0 || channel >= channels -> Left ("The map has channels 0 to " + string (dec channels) + ".")
            | Some channel -> Right [channel]
            | None when map.TerrainMapKind = BlendTerrainMap && operation.Operation <> "normalize" && operation.Operation <> "write_region" ->
                Left "Give the Blend layer to change as channel."
            | None -> Right [0 .. dec channels]
        match channelsResult with
        | Right channelsChanged ->
            match tryComputeMask map operation with
            | Right (weights, (x0, y0, x1, y1), pathOpt) ->
                let forMasked (edit : int -> int -> single -> unit) =
                    for y in y0 .. y1 do
                        for x in x0 .. x1 do
                            let texel = y * map.Resolution.X + x
                            let weight = weights[texel] * strength
                            if weight > 0.0f then edit x y weight
                let moveToward channel x y weight (target : single) =
                    let index = (y * map.Resolution.X + x) * channels + channel
                    values[index] <- if weight >= 1.0f then target else values[index] + (target - values[index]) * weight
                let editResult =
                    match operation.Operation with
                    | "set" ->
                        match (operation.Value, operation.Center, pathOpt) with
                        | (Some value, _, _) ->
                            forMasked (fun x y weight -> for channel in channelsChanged do moveToward channel x y weight value)
                            Right ()
                        | (None, Some center, _) when heights ->
                            let target = sample map 0 center
                            forMasked (fun x y weight -> moveToward 0 x y weight target)
                            Right ()
                        | (None, None, Some (points, nearests)) when heights ->
                            let pointHeights = points |> Array.map (sample map 0)
                            forMasked (fun x y weight ->
                                let struct (i, t) = nearests[y * map.Resolution.X + x]
                                moveToward 0 x y weight (Math.Lerp (pointHeights[i], pointHeights[inc i], t)))
                            Right ()
                        | (None, _, _) -> Left "set needs a value, except on a Height map with a circle or path mask."
                    | "add" ->
                        match operation.Value with
                        | Some value ->
                            forMasked (fun x y weight ->
                                for channel in channelsChanged do
                                    let index = (y * map.Resolution.X + x) * channels + channel
                                    values[index] <- values[index] + value * weight)
                            Right ()
                        | None -> Left "add needs a value."
                    | "smooth" ->
                        for _ in 0 .. dec (max 1 (Option.defaultValue 1 operation.Iterations)) do
                            let source = Array.copy values
                            forMasked (fun x y weight ->
                                for channel in channelsChanged do
                                    let mutable sum = 0.0f
                                    for dy in -1 .. 1 do
                                        for dx in -1 .. 1 do
                                            let x' = Math.Clamp (x + dx, 0, dec map.Resolution.X)
                                            let y' = Math.Clamp (y + dy, 0, dec map.Resolution.Y)
                                            sum <- sum + source[(y' * map.Resolution.X + x') * channels + channel]
                                    moveToward channel x y weight (sum / 9.0f))
                        Right ()
                    | "noise" ->
                        match (operation.Value, operation.Scale) with
                        | (Some amplitude, Some wavelength) when wavelength > 0.0f ->
                            let octaves = max 1 (Option.defaultValue Constants.Gaia.TerrainMapNoiseOctavesDefault operation.Octaves)
                            let seed = Option.defaultValue 0 operation.Seed
                            let ridged = Option.defaultValue false operation.Ridged
                            let warp = max 0.0f (Option.defaultValue 0.0f operation.Warp)
                            forMasked (fun x y weight ->
                                let noise = sampleWarpedNoise (getPosition map x y) wavelength octaves seed ridged warp
                                for channel in channelsChanged do
                                    let index = (y * map.Resolution.X + x) * channels + channel
                                    values[index] <- values[index] + noise * amplitude * weight)
                            Right ()
                        | (_, _) -> Left "noise needs a value as its amplitude and a scale greater than 0."
                    | "remap" ->
                        match (operation.Min, operation.Max) with
                        | (Some minimum, Some maximum) ->
                            for channel in channelsChanged do
                                let mutable least = Single.MaxValue
                                let mutable greatest = Single.MinValue
                                forMasked (fun x y _ ->
                                    let value = values[(y * map.Resolution.X + x) * channels + channel]
                                    least <- min least value
                                    greatest <- max greatest value)
                                forMasked (fun x y weight ->
                                    let value = values[(y * map.Resolution.X + x) * channels + channel]
                                    let target =
                                        if greatest > least then minimum + (value - least) / (greatest - least) * (maximum - minimum)
                                        else (minimum + maximum) * 0.5f
                                    moveToward channel x y weight target)
                            Right ()
                        | (_, _) -> Left "remap needs a min and a max."
                    | "clamp" ->
                        let minimum = Option.defaultValue Single.MinValue operation.Min
                        let maximum = Option.defaultValue Single.MaxValue operation.Max
                        forMasked (fun x y weight ->
                            for channel in channelsChanged do
                                let value = values[(y * map.Resolution.X + x) * channels + channel]
                                moveToward channel x y weight (Math.Clamp (value, minimum, maximum)))
                        Right ()
                    | "splat" ->
                        match heightMapOpt with
                        | Some heightMap ->
                            let target = Option.defaultValue 1.0f operation.Value
                            let heightFade = max 0.0f (Option.defaultValue 0.0f operation.HeightFade)
                            let slopeFade = max 0.0f (Option.defaultValue 0.0f operation.SlopeFade)
                            forMasked (fun x y weight ->
                                let position = getPosition map x y
                                let weightHeight = weighInRange (sample heightMap 0 position) operation.HeightMin operation.HeightMax heightFade
                                let weightSlope = weighInRange (sampleSlope heightMap position) operation.SlopeMin operation.SlopeMax slopeFade
                                let weight = weight * weightHeight * weightSlope
                                if weight > 0.0f then for channel in channelsChanged do moveToward channel x y weight target)
                            Right ()
                        | None -> Left "Could not read the terrain's heights to splat by."
                    | "normalize" ->
                        if map.TerrainMapKind = BlendTerrainMap then
                            forMasked (fun x y _ ->
                                let index = (y * map.Resolution.X + x) * channels
                                let mutable sum = 0.0f
                                for channel in 0 .. dec channels do sum <- sum + max 0.0f values[index + channel]
                                if sum > 0.0f then for channel in 0 .. dec channels do values[index + channel] <- max 0.0f values[index + channel] / sum
                                else values[index] <- 1.0f)
                            Right ()
                        else Left "normalize applies to Blend maps."
                    | "write_region" ->
                        match (operation.Origin, operation.Size, operation.Values) with
                        | (Some origin, Some size, Some regionValues) ->
                            let regionChannels = channelsChanged.Length
                            if origin.X < 0 || origin.Y < 0 || size.X < 1 || size.Y < 1 || origin.X + size.X > map.Resolution.X || origin.Y + size.Y > map.Resolution.Y then
                                Left "The region must lie within the map."
                            elif regionValues.Length <> size.X * size.Y * regionChannels then
                                Left ("The region needs " + string (size.X * size.Y * regionChannels) + " values.")
                            else
                                let regionValues = Array.ofList regionValues
                                for y in 0 .. dec size.Y do
                                    for x in 0 .. dec size.X do
                                        for i in 0 .. dec regionChannels do
                                            let index = ((origin.Y + y) * map.Resolution.X + origin.X + x) * channels + channelsChanged[i]
                                            values[index] <- regionValues[(y * size.X + x) * regionChannels + i]
                                Right ()
                        | (_, _, _) -> Left "write_region needs an origin, a size and values."
                    | name -> Left ("'" + name + "' isn't an operation; give set, add, smooth, noise, remap, clamp, splat, normalize or write_region.")
                match editResult with
                | Right () ->

                    // keep values other than heights in range
                    if not heights then for i in 0 .. dec values.Length do values[i] <- Math.Clamp (values[i], 0.0f, 1.0f)

                    // keep the weights of the edited blend layer's texels summing to 1 by scaling the other layers
                    match (map.TerrainMapKind, operation.Channel) with
                    | (BlendTerrainMap, Some channelEdited) when operation.Operation <> "normalize" && channels > 1 ->
                        for y in y0 .. y1 do
                            for x in x0 .. x1 do
                                let index = (y * map.Resolution.X + x) * channels
                                if values[index + channelEdited] <> map.Values[index + channelEdited] then
                                    let remainder = 1.0f - values[index + channelEdited]
                                    let mutable others = 0.0f
                                    for channel in 0 .. dec channels do if channel <> channelEdited then others <- others + values[index + channel]
                                    if others > 0.0f then
                                        for channel in 0 .. dec channels do
                                            if channel <> channelEdited then values[index + channel] <- values[index + channel] * remainder / others
                                    else values[index + (if channelEdited = 0 then 1 else 0)] <- remainder
                    | (_, _) -> ()

                    // fin
                    Right { map with Values = values; Changed = true }

                | Left error -> Left error
            | Left error -> Left error
        | Left error -> Left error

    /// Encode a map to the contents of its files, in the order of its assets' tags, and count the heights clamped.
    let encode map =
        let toByte (value : single) = byte (MathF.Round (Math.Clamp (value, 0.0f, 1.0f) * 255.0f))
        let texels = map.Resolution.X * map.Resolution.Y
        let encodeImage (getRgba : int -> struct (single * single * single * single)) =
            let rgba = Array.zeroCreate<byte> (texels * 4)
            for i in 0 .. dec texels do
                let struct (r, g, b, a) = getRgba i
                rgba[i * 4] <- toByte r
                rgba[i * 4 + 1] <- toByte g
                rgba[i * 4 + 2] <- toByte b
                rgba[i * 4 + 3] <- toByte a
            ImageFile (map.Resolution, rgba)
        let bounds = map.TerrainBounds
        let normalize (height : single) = if bounds.Size.Y > 0.0f then Math.Clamp ((height - bounds.Min.Y) / bounds.Size.Y, 0.0f, 1.0f) else 0.0f
        let files =
            match map.TerrainMapAssets with
            | RawHeightAssets raw ->
                let bytes =
                    match raw.RawFormat with
                    | RawUInt8 -> map.Values |> Array.map (fun height -> byte (MathF.Round (normalize height * single Byte.MaxValue)))
                    | RawUInt16 endianness ->
                        let bytes = Array.zeroCreate<byte> (texels * 2)
                        for i in 0 .. dec texels do
                            let value = uint16 (MathF.Round (normalize map.Values[i] * single UInt16.MaxValue))
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.WriteUInt16LittleEndian (bytes.AsSpan (i * 2), value)
                            | BigEndian -> BinaryPrimitives.WriteUInt16BigEndian (bytes.AsSpan (i * 2), value)
                        bytes
                    | RawUInt32 endianness ->
                        let bytes = Array.zeroCreate<byte> (texels * 4)
                        for i in 0 .. dec texels do
                            let value = uint32 (Math.Round (double (normalize map.Values[i]) * double UInt32.MaxValue))
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.WriteUInt32LittleEndian (bytes.AsSpan (i * 4), value)
                            | BigEndian -> BinaryPrimitives.WriteUInt32BigEndian (bytes.AsSpan (i * 4), value)
                        bytes
                    | RawSingle endianness ->
                        let bytes = Array.zeroCreate<byte> (texels * 4)
                        for i in 0 .. dec texels do
                            let value = normalize map.Values[i]
                            match endianness with
                            | LittleEndian -> BinaryPrimitives.WriteSingleLittleEndian (bytes.AsSpan (i * 4), value)
                            | BigEndian -> BinaryPrimitives.WriteSingleBigEndian (bytes.AsSpan (i * 4), value)
                        bytes
                [RawFile bytes]
            | ImageHeightAssets _ ->
                [encodeImage (fun i -> let value = normalize map.Values[i] in struct (value, value, value, 1.0f))]
            | RgbaBlendAssets _ ->
                [encodeImage (fun i -> struct (map.Values[i * 4], map.Values[i * 4 + 1], map.Values[i * 4 + 2], map.Values[i * 4 + 3]))]
            | RedsBlendAssets _ ->
                [for channel in 0 .. dec map.Channels do
                    encodeImage (fun i -> let value = map.Values[i * map.Channels + channel] in struct (value, value, value, 1.0f))]
            | ImageAssets _ | NoAssets ->
                match map.TerrainMapKind with
                | ControlTerrainMap -> [encodeImage (fun i -> struct (map.Values[i * 4], map.Values[i * 4 + 1], map.Values[i * 4 + 2], map.Values[i * 4 + 3]))]
                | HeightTerrainMap | BlendTerrainMap | TintTerrainMap -> [encodeImage (fun i -> struct (map.Values[i * 3], map.Values[i * 3 + 1], map.Values[i * 3 + 2], 1.0f))]
        (files, countHeightsOutOfRange map)

    /// Make a changed copy of a map whose texels a function gives the channel values of from their column, row, world
    /// position (x, z) and current channel values.
    let mapTexels (mapper : int -> int -> Vector2 -> single array -> single array) map =
        let values = Array.copy map.Values
        for y in 0 .. dec map.Resolution.Y do
            for x in 0 .. dec map.Resolution.X do
                let index = (y * map.Resolution.X + x) * map.Channels
                let texel = mapper x y (getPosition map x y) (Array.sub values index map.Channels)
                if texel.Length <> map.Channels then failwith ("The map's texels have " + string map.Channels + " channels.")
                Array.blit texel 0 values index map.Channels
        if map.TerrainMapKind <> HeightTerrainMap then for i in 0 .. dec values.Length do values[i] <- Math.Clamp (values[i], 0.0f, 1.0f)
        { map with Values = values; Changed = true }

    /// Write the contents of a terrain map's file.
    let writeFile (filePath : string) file =
        match file with
        | RawFile bytes -> IO.File.WriteAllBytes (filePath, bytes)
        | ImageFile (resolution, rgba) ->
            use image = new MagickImage ()
            image.ReadPixels (rgba, PixelReadSettings (uint resolution.X, uint resolution.Y, StorageType.Char, PixelMapping.RGBA))
            image.Write filePath

/// The terrain maps that the Gaia editor holds open in memory, which scripts in its interactive session can edit too.
[<RequireQualifiedAccess>]
module TerrainMaps =

    let private Opened = Dictionary<struct (Entity * TerrainMapKind), TerrainMap> HashIdentity.Structural

    /// Refresh a map's terrain bounds and assets from its entity's properties, which may have changed since it was
    /// opened, as by an undo, keeping its heights in meters.
    let refresh map world =
        let bounds = Option.defaultValue map.TerrainBounds (TerrainMap.tryGetTerrainBounds map.TerrainMapEntity map.TerrainMapKind world)
        let assets =
            if map.TerrainMapEntity.GetExists world then
                match TerrainMap.tryGetAssets map.TerrainMapEntity map.TerrainMapKind world with
                | Right assets -> assets
                | Left _ -> map.TerrainMapAssets
            else map.TerrainMapAssets
        { map with TerrainBounds = bounds; TerrainMapAssets = assets }

    /// Attempt to get an entity's open map of the given kind, refreshed.
    let tryGet (entity : Entity) kind world =
        match Opened.TryGetValue struct (entity, kind) with
        | (true, map) -> Some (refresh map world)
        | (false, _) -> None

    /// Get the open maps, refreshed.
    let getAll world =
        [for map in Opened.Values do refresh map world]

    /// Keep a map open in place of any open map of its entity and kind.
    let put map =
        Opened[struct (map.TerrainMapEntity, map.TerrainMapKind)] <- map

    /// Close an entity's open map of the given kind, discarding its unapplied edits.
    let close (entity : Entity) kind =
        Opened.Remove struct (entity, kind) |> ignore<bool>

    /// Edit the open map of the given kind of the entity at an address, as Screen/Group/Entity, by giving each of its
    /// texels new channel values from their column, row, world position (x, z) and current channel values, heights
    /// being in meters and other values from 0 to 1. For scripts in Gaia's interactive session, such as erosion,
    /// rivers, terraces or computed fields.
    let editTexels (address : string) kind (mapper : int -> int -> Vector2 -> single array -> single array) world =
        let names = address.Trim().Split ('/', StringSplitOptions.RemoveEmptyEntries)
        let names = if names.Length > 0 && names[0] = Constants.Engine.GameName then names else Array.append [|Constants.Engine.GameName|] names
        match tryGet (Nu.Entity names) kind world with
        | Some map -> put (TerrainMap.mapTexels mapper map)
        | None -> failwith ("The " + kind.Name + " map of " + address + " isn't open; open it with open_terrain_map.")
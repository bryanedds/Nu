// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Diagnostics
open System.Numerics
open SDL
open TiledSharp
open DotRecast.Core.Collections
open DotRecast.Core.Numerics
open DotRecast.Recast
open DotRecast.Recast.Geom
open Prime

/// The attributes of an entity that are used to infer its bounds. There are three general use cases for inferred
/// attributes -
/// 1) things with a definite, asset-based size like sprites and models. 
/// 2) things with a size that is only sensibly defined by users like emitters and effects.
/// 3) things where size won't matter in any case like sky boxes and configuration stand-ins.
/// TODO: see if we can refactor this type to make its representation and algo more understandable.
type AttributesInferred =
    { Unimportant : bool
      SizeInferred : Vector3
      OffsetInferred : Vector3 }

    static member important size offset =
        { Unimportant = false
          SizeInferred = size
          OffsetInferred = offset }

    static member unimportant =
        { Unimportant = true
          SizeInferred = v3Zero
          OffsetInferred = v3Zero }

    static member choose (left : AttributesInferred) (right : AttributesInferred) =
        if left.Unimportant then right
        elif right.Unimportant then left
        elif right.OffsetInferred.MagnitudeSquared >= left.OffsetInferred.MagnitudeSquared then right // HACK: picking the attribute whose offset is more impactful...
        else left

/// Describes a Tiled tile.
type [<Struct>] TileDescriptor =
    { mutable Tile : TmxLayerTile
      mutable TileI : int
      mutable TileJ : int
      mutable TilePositionI : Vector2i
      mutable TilePositionF : Vector2
      mutable TileSetTileOpt : TmxTilesetTile option }

/// Describes a Tiled tile animation.
type [<Struct>] TileAnimationDescriptor =
    { TileAnimationRun : int
      TileAnimationStride : int
      TileAnimationDelay : GameTime }

/// Describes a Tiled tile map.
type TileMapDescriptor =
    { TileMap : TmxMap
      TileSizeI : Vector2i
      TileSizeF : Vector2
      TileMapSizeM : Vector2i
      TileMapSizeI : Vector2i
      TileMapSizeF : Vector2
      TileMapPosition : Vector2 }

/// The timing with which an effect should be evaluated in a frame.
type RunMode =
    | RunEarly
    | RunLate

/// Configure the construction of 3d navigation meshes.
type [<SymbolicExpansion>] Nav3dConfig =
    { CellSize : single
      CellHeight : single
      AgentHeight : single
      AgentRadius : single
      AgentClimbMax : single
      AgentSlopeMax : single
      RegionSizeMin : int
      RegionSizeMerge : int
      EdgeLengthMax : single
      EdgeErrorMax : single
      VertsPerPolygon : int
      DetailSampleDistance : single
      DetailSampleErrorMax : single
      FilterLowHangingObstacles : bool
      FilterLedgeSpans : bool
      FilterWalkableLowHeightSpans : bool
      PartitionType : RcPartition }

    /// The default 3d navigation configuration.
    static member val defaultConfig =
        { CellSize = 0.1f
          CellHeight = 0.1f
          AgentHeight = 1.5f
          AgentRadius = 0.3f
          AgentClimbMax = 0.4f
          AgentSlopeMax = 45.0f
          RegionSizeMin = 8
          RegionSizeMerge = 20
          EdgeLengthMax = 6.0f
          EdgeErrorMax = 1.3f
          VertsPerPolygon = 6
          DetailSampleDistance = 6.0f
          DetailSampleErrorMax = 1.0f
          FilterLowHangingObstacles = true
          FilterLedgeSpans = true
          FilterWalkableLowHeightSpans = true
          PartitionType = RcPartition.LAYERS }

/// 3d navigation input geometry provider.
type Nav3dInputGeomProvider (vertices, indices, bounds : Box3) =
    let triMesh = RcTriMesh (vertices, indices)
    let meshes = RcImmutableArray.Create triMesh
    let offMeshConnections = List ()
    let convexVolumes = List ()
    interface IRcInputGeomProvider with
        member this.GetMesh () = triMesh
        member this.GetMeshBoundsMin () = RcVec3f (bounds.Min.X, bounds.Min.Y, bounds.Min.Z)
        member this.GetMeshBoundsMax () = RcVec3f (bounds.Max.X, bounds.Max.Y, bounds.Max.Z)
        member this.Meshes () = meshes
        member this.AddConvexVolume convexVolume = convexVolumes.Add convexVolume
        member this.ConvexVolumes () = convexVolumes
        member this.GetOffMeshConnections () = offMeshConnections
        member this.AddOffMeshConnection (start, end_, radius, bidir, area, flags) = offMeshConnections.Add (RcOffMeshConnection (start, end_, radius, bidir, area, flags))
        member this.RemoveOffMeshConnections filter = offMeshConnections.RemoveAll filter |> ignore<int>
        end

/// The result of a navigation computation.
type NavOutput =
    { NavPosition : Vector3
      NavRotation : Quaternion
      NavLinearVelocity : Vector3
      NavAngularVelocity : Vector3 }

/// The data collected from a navigation builder result.
type [<SymbolicExpansion>] NavBuilderResultData =
    { NavEdgesMinY : single
      NavEdgesMaxY : single
      NavInteriorEdges : Segment3 array
      NavExteriorEdges : Segment3 array }

    /// Make from an RcBuilderResult.
    static member make (builderResult : RcBuilderResult) =

        // compute interior edges
        let dmesh = builderResult.MeshDetail
        let mutable edgesMinY = Single.MaxValue
        let mutable edgesMaxY = Single.MinValue
        let interiorEdges =
            [|for i in 0 .. dec dmesh.nmeshes do
                let m = i * 4
                let bverts = dmesh.meshes[m]
                let btris = dmesh.meshes[m + 2]
                let ntris = dmesh.meshes[m + 3]
                let verts = bverts * 3
                let tris = btris * 4
                for j in 0 .. dec ntris do
                    let t = tris + j * 4
                    let mutable k = 0
                    let mutable kp = 2
                    while k < 3 do
                        let ef = (dmesh.tris[t + 3] >>> (kp * 2)) &&& 0x3
                        if ef = 0 then
                            let start =
                                v3
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3]
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3 + 1]
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3 + 2]
                            let stop =
                                v3
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3]
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3 + 1]
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3 + 2]
                            segment3 start stop
                        kp <- k
                        k <- inc k|]

        // compute exterior edges
        let exteriorEdges =
            [|for i in 0 .. dec dmesh.nmeshes do
                let m = i * 4
                let bverts = dmesh.meshes[m]
                let btris = dmesh.meshes[m + 2]
                let ntris = dmesh.meshes[m + 3]
                let verts = bverts * 3
                let tris = btris * 4
                for j in 0 .. dec ntris do
                    let t = tris + j * 4
                    let mutable k = 0
                    let mutable kp = 2
                    while k < 3 do
                        let ef = (dmesh.tris[t + 3] >>> (kp * 2)) &&& 0x3
                        if ef <> 0 then
                            let start =
                                v3
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3]
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3 + 1]
                                    dmesh.verts[verts + dmesh.tris[t + kp] * 3 + 2]
                            let stop =
                                v3
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3]
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3 + 1]
                                    dmesh.verts[verts + dmesh.tris[t + k] * 3 + 2]
                            if edgesMinY > start.Y then edgesMinY <- start.Y
                            if edgesMaxY < start.Y then edgesMaxY <- start.Y
                            if edgesMinY > stop.Y then edgesMinY <- stop.Y
                            if edgesMaxY < stop.Y then edgesMaxY <- stop.Y
                            segment3 start stop
                        kp <- k
                        k <- inc k|]

        // fin
        { NavEdgesMinY = edgesMinY
          NavEdgesMaxY = edgesMaxY
          NavInteriorEdges = interiorEdges
          NavExteriorEdges = exteriorEdges }

/// A cell of generated foliage instances.
type [<ReferenceEquality>] FoliageCell =
    { Bounds : Box3
      Footprint : Box3 // grid square over its terrain's heights, the same for all foliage of the terrain and cell size
      Items : StaticModelSurfacePreBatchItem array array // by layer
      PreBatchIds : Guid array array array } // by layer, then level of detail, then surface index

/// An octahedral impostor baked from the coarsest level of detail of a foliage model.
type [<ReferenceEquality>] FoliageImpostor =
    { StaticModel : StaticModel AssetTag // user-defined card whose material holds the atlases
      Images : Image AssetTag array // user-defined atlases - albedo, normal with depth as alpha, roughness, scatter
      Center : Vector3 // in object space, of the sphere bounding the coarsest level that the frames look at
      Radius : single }

/// The generated state of a foliage layer, covering its entire terrain.
type [<ReferenceEquality>] FoliageField =
    { Bounds : Box3
      Resolution : Vector2i
      Positions : Vector3 array
      Normals : Vector3 array
      Variation : Vector4 array // tileable variation texture - RG = lean, B = density, A = height
      ControlOpt : (Vector2i * Vector4 array) option // control map - RG = lean, B = density, A = height
      ModelBounds : Box3
      Lods : struct (StaticModel AssetTag * int) array // model and surface count by level of detail, finest first
      ImpostorOpt : FoliageImpostor option // drawn as the last level of detail when present
      Cells : FoliageCell array }

/// Describes a state of weather as it looks across an environment, from its clouds, wind, waves, and precipitation to
/// its fog, surfaces, lightning, and sky box. Every value but the fog type is continuous, so states blend by
/// interpolation, with rain and snow blending into sleet and the fog type switching to the target's halfway through.
type [<SymbolicExpansion>] WeatherState =
    { CloudCoverage : single // from 0 to 1
      CloudDiffusion : single // light diffusing through thick cloud, which overcast skies want more of
      CloudEvolution : single // how quickly clouds change shape
      WindVelocity : Vector2 // horizontally along x and z
      WindStrength : single // how far gusts bend foliage
      WaveHeight : single // from trough to crest of the largest waves on water
      WaveChoppiness : single // from 0 to 1, how steep and sharp-crested waves on water become
      Rain : single // from 0 to 1
      Snow : single // from 0 to 1
      FogType : FogType // how distance fog thickens with distance
      FogStart : single // where linear distance fog begins
      FogFinish : single // where linear distance fog reaches its full opacity
      FogDensity : single // how quickly exponential distance fog thickens with distance
      FogColor : Color // albedo lit by the sun and moon, with alpha as full opacity, where 0 disables it
      FogVariance : single // from 0 to 1, how far fog's density varies in banks and wisps that drift with the wind
      FogVarianceScale : single // the span over which fog's variance repeats
      FogThickness : single // the height over which distance fog thins, 0 keeping it uniform
      SsvfIntensity : single // intensity of the volumetric fog that lights scatter through, where 0 disables it
      Wetness : single // from 0 to 1, how wet surfaces become
      SnowCover : single // from 0 to 1, how much snow settles on surfaces
      LightningFrequency : single // in strikes per minute
      SkyBoxAmbientColor : Color // tints the sky box's ambient lighting
      SkyBoxAmbientBrightness : single // scales the sky box's ambient lighting
      SkyBoxColor : Color // tints the sky box
      SkyBoxBrightness : single } // scales the sky box

    /// Interpolate between two weather states.
    static member lerp (a : WeatherState) (b : WeatherState) (progress : single) =
        let lerp (x : single) (y : single) = x + (y - x) * progress
        let lerpColor (x : Color) (y : Color) = Color (lerp x.R y.R, lerp x.G y.G, lerp x.B y.B, lerp x.A y.A)
        { CloudCoverage = lerp a.CloudCoverage b.CloudCoverage
          CloudDiffusion = lerp a.CloudDiffusion b.CloudDiffusion
          CloudEvolution = lerp a.CloudEvolution b.CloudEvolution
          WindVelocity = Vector2.Lerp (a.WindVelocity, b.WindVelocity, progress)
          WindStrength = lerp a.WindStrength b.WindStrength
          WaveHeight = lerp a.WaveHeight b.WaveHeight
          WaveChoppiness = lerp a.WaveChoppiness b.WaveChoppiness
          Rain = lerp a.Rain b.Rain
          Snow = lerp a.Snow b.Snow
          FogType = if progress < 0.5f then a.FogType else b.FogType
          FogStart = lerp a.FogStart b.FogStart
          FogFinish = lerp a.FogFinish b.FogFinish
          FogDensity = lerp a.FogDensity b.FogDensity
          FogColor = lerpColor a.FogColor b.FogColor
          FogVariance = lerp a.FogVariance b.FogVariance
          FogVarianceScale = lerp a.FogVarianceScale b.FogVarianceScale
          FogThickness = lerp a.FogThickness b.FogThickness
          SsvfIntensity = lerp a.SsvfIntensity b.SsvfIntensity
          Wetness = lerp a.Wetness b.Wetness
          SnowCover = lerp a.SnowCover b.SnowCover
          LightningFrequency = lerp a.LightningFrequency b.LightningFrequency
          SkyBoxAmbientColor = lerpColor a.SkyBoxAmbientColor b.SkyBoxAmbientColor
          SkyBoxAmbientBrightness = lerp a.SkyBoxAmbientBrightness b.SkyBoxAmbientBrightness
          SkyBoxColor = lerpColor a.SkyBoxColor b.SkyBoxColor
          SkyBoxBrightness = lerp a.SkyBoxBrightness b.SkyBoxBrightness }

    /// Clear skies with a light breeze.
    static member val clear =
        { CloudCoverage = 0.15f; CloudDiffusion = 0.0f; CloudEvolution = 0.3f; WindVelocity = v2 2.0f 1.0f; WindStrength = 0.1f
          WaveHeight = 0.15f; WaveChoppiness = 0.2f
          Rain = 0.0f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 128.0f; FogFinish = 4096.0f; FogDensity = 0.0002f; FogColor = Color (0.6f, 0.62f, 0.66f, 0.0f)
          FogVariance = 0.2f; FogVarianceScale = 48.0f; FogThickness = 200.0f; SsvfIntensity = 0.1f
          Wetness = 0.0f; SnowCover = 0.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color.White; SkyBoxAmbientBrightness = 0.5f; SkyBoxColor = Color.White; SkyBoxBrightness = 1.0f }

    /// Scattered clouds with a moderate breeze.
    static member val cloudy =
        { CloudCoverage = 0.25f; CloudDiffusion = 0.1f; CloudEvolution = 0.5f; WindVelocity = v2 5.0f 2.0f; WindStrength = 0.25f
          WaveHeight = 0.4f; WaveChoppiness = 0.35f
          Rain = 0.0f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 96.0f; FogFinish = 2048.0f; FogDensity = 0.0005f; FogColor = Color (0.6f, 0.62f, 0.66f, 0.1f)
          FogVariance = 0.2f; FogVarianceScale = 48.0f; FogThickness = 200.0f; SsvfIntensity = 0.2f
          Wetness = 0.0f; SnowCover = 0.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color.White; SkyBoxAmbientBrightness = 0.45f; SkyBoxColor = Color (0.95f, 0.95f, 0.97f, 1.0f); SkyBoxBrightness = 0.9f }

    /// A sky mostly covered by cloud.
    static member val overcast =
        { CloudCoverage = 0.5f; CloudDiffusion = 0.6f; CloudEvolution = 0.4f; WindVelocity = v2 6.0f 3.0f; WindStrength = 0.3f
          WaveHeight = 0.6f; WaveChoppiness = 0.45f
          Rain = 0.0f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 64.0f; FogFinish = 1024.0f; FogDensity = 0.001f; FogColor = Color (0.6f, 0.62f, 0.66f, 0.25f)
          FogVariance = 0.4f; FogVarianceScale = 48.0f; FogThickness = 300.0f; SsvfIntensity = 0.3f
          Wetness = 0.0f; SnowCover = 0.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxAmbientBrightness = 0.38f; SkyBoxColor = Color (0.8f, 0.82f, 0.85f, 1.0f); SkyBoxBrightness = 0.65f }

    /// A light sprinkle from scattered cloud with barely a breeze, leaving surfaces damp.
    static member val sprinkle =
        { CloudCoverage = 0.35f; CloudDiffusion = 0.3f; CloudEvolution = 0.4f; WindVelocity = v2 1.5f 0.75f; WindStrength = 0.1f
          WaveHeight = 0.12f; WaveChoppiness = 0.2f
          Rain = 0.15f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 64.0f; FogFinish = 1536.0f; FogDensity = 0.0008f; FogColor = Color (0.6f, 0.62f, 0.66f, 0.15f)
          FogVariance = 0.3f; FogVarianceScale = 48.0f; FogThickness = 200.0f; SsvfIntensity = 0.25f
          Wetness = 0.4f; SnowCover = 0.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.92f, 0.93f, 0.95f, 1.0f); SkyBoxAmbientBrightness = 0.42f; SkyBoxColor = Color (0.88f, 0.89f, 0.92f, 1.0f); SkyBoxBrightness = 0.8f }

    /// Steady rain under heavy cloud.
    static member val rain =
        { CloudCoverage = 0.5f; CloudDiffusion = 0.8f; CloudEvolution = 0.5f; WindVelocity = v2 2.0f 1.0f; WindStrength = 0.4f
          WaveHeight = 0.3f; WaveChoppiness = 0.35f
          Rain = 0.5f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 24.0f; FogFinish = 512.0f; FogDensity = 0.004f; FogColor = Color (0.6f, 0.62f, 0.66f, 0.5f)
          FogVariance = 0.7f; FogVarianceScale = 48.0f; FogThickness = 250.0f; SsvfIntensity = 0.6f
          Wetness = 1.0f; SnowCover = 0.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.75f, 0.78f, 0.82f, 1.0f); SkyBoxAmbientBrightness = 0.3f; SkyBoxColor = Color (0.7f, 0.72f, 0.76f, 1.0f); SkyBoxBrightness = 0.5f }

    /// Downpour, high winds, and lightning.
    static member val storm =
        { CloudCoverage = 0.7f; CloudDiffusion = 1.0f; CloudEvolution = 1.0f; WindVelocity = v2 16.0f 8.0f; WindStrength = 0.8f
          WaveHeight = 2.5f; WaveChoppiness = 0.85f
          Rain = 1.0f; Snow = 0.0f
          FogType = ExponentialSquaredFog; FogStart = 12.0f; FogFinish = 256.0f; FogDensity = 0.008f; FogColor = Color (0.55f, 0.57f, 0.62f, 0.7f)
          FogVariance = 1.0f; FogVarianceScale = 48.0f; FogThickness = 300.0f; SsvfIntensity = 0.7f
          Wetness = 1.0f; SnowCover = 0.0f; LightningFrequency = 6.0f
          SkyBoxAmbientColor = Color (0.6f, 0.63f, 0.68f, 1.0f); SkyBoxAmbientBrightness = 0.2f; SkyBoxColor = Color (0.55f, 0.57f, 0.62f, 1.0f); SkyBoxBrightness = 0.3f }

    /// Steady snowfall under heavy cloud.
    static member val snow =
        { CloudCoverage = 0.5f; CloudDiffusion = 0.6f; CloudEvolution = 0.3f; WindVelocity = v2 4.0f 2.0f; WindStrength = 0.2f
          WaveHeight = 0.35f; WaveChoppiness = 0.3f
          Rain = 0.0f; Snow = 0.5f
          FogType = ExponentialSquaredFog; FogStart = 16.0f; FogFinish = 384.0f; FogDensity = 0.005f; FogColor = Color (0.8f, 0.82f, 0.86f, 0.5f)
          FogVariance = 0.5f; FogVarianceScale = 48.0f; FogThickness = 250.0f; SsvfIntensity = 0.6f
          Wetness = 0.0f; SnowCover = 1.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.88f, 0.9f, 0.94f, 1.0f); SkyBoxAmbientBrightness = 0.42f; SkyBoxColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxBrightness = 0.7f }

    /// Heavy snowfall driven by high winds.
    static member val blizzard =
        { CloudCoverage = 0.7f; CloudDiffusion = 1.0f; CloudEvolution = 0.8f; WindVelocity = v2 18.0f 9.0f; WindStrength = 0.9f
          WaveHeight = 2.5f; WaveChoppiness = 0.8f
          Rain = 0.0f; Snow = 1.0f
          FogType = ExponentialSquaredFog; FogStart = 2.0f; FogFinish = 48.0f; FogDensity = 0.04f; FogColor = Color (0.8f, 0.82f, 0.86f, 0.9f)
          FogVariance = 1.0f; FogVarianceScale = 48.0f; FogThickness = 400.0f; SsvfIntensity = 0.8f
          Wetness = 0.0f; SnowCover = 1.0f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxAmbientBrightness = 0.35f; SkyBoxColor = Color (0.8f, 0.82f, 0.86f, 1.0f); SkyBoxBrightness = 0.55f }

    /// Steady rain and snow together as sleet under heavy cloud, leaving surfaces soaked under thin patches of slush.
    static member val sleet =
        { CloudCoverage = 0.5f; CloudDiffusion = 0.7f; CloudEvolution = 0.4f; WindVelocity = v2 3.0f 1.5f; WindStrength = 0.3f
          WaveHeight = 0.3f; WaveChoppiness = 0.35f
          Rain = 0.5f; Snow = 0.5f
          FogType = ExponentialSquaredFog; FogStart = 20.0f; FogFinish = 448.0f; FogDensity = 0.0045f; FogColor = Color (0.7f, 0.72f, 0.76f, 0.5f)
          FogVariance = 0.5f; FogVarianceScale = 48.0f; FogThickness = 250.0f; SsvfIntensity = 0.7f
          Wetness = 1.0f; SnowCover = 0.333f; LightningFrequency = 0.0f
          SkyBoxAmbientColor = Color (0.82f, 0.84f, 0.88f, 1.0f); SkyBoxAmbientBrightness = 0.36f; SkyBoxColor = Color (0.77f, 0.79f, 0.83f, 1.0f); SkyBoxBrightness = 0.6f }

    /// Heavy rain and snow together as sleet, driven by high winds, leaving surfaces soaked under patchy slush.
    static member val sleetStorm =
        { CloudCoverage = 0.7f; CloudDiffusion = 1.0f; CloudEvolution = 0.9f; WindVelocity = v2 14.0f 7.0f; WindStrength = 0.8f
          WaveHeight = 2.0f; WaveChoppiness = 0.8f
          Rain = 1.0f; Snow = 1.0f
          FogType = ExponentialSquaredFog; FogStart = 6.0f; FogFinish = 128.0f; FogDensity = 0.016f; FogColor = Color (0.68f, 0.7f, 0.74f, 0.8f)
          FogVariance = 1.0f; FogVarianceScale = 48.0f; FogThickness = 300.0f; SsvfIntensity = 0.9f
          Wetness = 1.0f; SnowCover = 0.5f; LightningFrequency = 1.0f
          SkyBoxAmbientColor = Color (0.72f, 0.75f, 0.79f, 1.0f); SkyBoxAmbientBrightness = 0.27f; SkyBoxColor = Color (0.66f, 0.68f, 0.72f, 1.0f); SkyBoxBrightness = 0.4f }

    /// The weather presets by name, in the order that they're listed for selection.
    static member val presets =
        [|("Clear", WeatherState.clear)
          ("Cloudy", WeatherState.cloudy)
          ("Overcast", WeatherState.overcast)
          ("Sprinkle", WeatherState.sprinkle)
          ("Rain", WeatherState.rain)
          ("Storm", WeatherState.storm)
          ("Sleet", WeatherState.sleet)
          ("Sleet Storm", WeatherState.sleetStorm)
          ("Snow", WeatherState.snow)
          ("Blizzard", WeatherState.blizzard)|]

/// A return stroke of a strike of lightning.
[<Struct>]
type LightningStroke =
    { LightningStrokeDelay : GameTime // from when its strike began to when it flashes
      LightningStrokeStrength : single } // relative to its strike's first stroke

/// A strike of lightning in progress.
type LightningStrike =
    { LightningStrikeTop : Vector3 // where the bolt leaves the sky
      LightningStrikeBottom : Vector3 // where the bolt meets the ground
      LightningStrikeSeed : int // shapes the bolt
      LightningStrikeStrokes : LightningStroke array // its return strokes
      LightningStrikeStartTime : GameTime } // when the strike began

/// The manner in which a gui entity may be docked by a parent entity.
type DockType =

    /// Dock in the available center space of the parent entity.
    | DockCenter

    /// Dock in the available top side of the parent entity.
    | DockTop

    /// Dock in the available right side of the parent entity.
    | DockRight

    /// Dock in the available bottom side of the parent entity.
    | DockBottom

    /// Dock in the available left side of the parent entity.
    | DockLeft

/// The manner in which a layout limits the flow its children.
type FlowLimit =

    /// Flow within the parent's bounds.
    | FlowParent

    /// Flow without limit.
    | FlowUnlimited

    /// Flow to a specific distance.
    | FlowTo of single

/// The direction in which a layout flows its children.
type FlowDirection =

    /// Flow to the right.
    | FlowRightward

    /// Flow downward.
    | FlowDownward

    /// Flow to the left.
    | FlowLeftward

    /// Flow upward.
    | FlowUpward

/// A gui layout.
type Layout =

    /// Flow children in the given direcion up to the given limit.
    | Flow of FlowDirection : FlowDirection * FlowLimit : FlowLimit

    /// Dock children using the given margins (X = Left, Y = Top, Z = Right, W = Bottom).
    | Dock of Margins : Vector4 * PercentageBased : bool * ResizeChildren : bool

    /// Arrange children in a grid with the given dimensions, optional flow direction, and with optional resizing behavior.
    | Grid of Dims : Vector2i * FlowDirectionOpt : FlowDirection option * ResizeChildren : bool

    /// Utilize no layout, allowing children to be placed freely.
    | Manual

/// The side from which a fill bar fills.
type FillDirection =

    /// Fill from the left side.
    | FillFromLeft

    /// Fill from the right side.
    | FillFromRight

    /// Fill from the bottom side.
    | FillFromBottom

    /// Fill from the top side.
    | FillFromTop

/// The type of a screen transition. Incoming means a new screen is being shown and Outgoing
/// means an existing screen being hidden.
type TransitionType =

    /// A transition that occurs when a screen has been selected.
    | Incoming

    /// A transition that occurs when a screen is being deselected.
    | Outgoing

/// The state of a screen's transition.
type TransitionState =
    | IncomingState of GameTime
    | OutgoingState of GameTime
    | IdlingState of GameTime
    member this.TransitionTime =
        match this with
        | IncomingState time -> time
        | OutgoingState time -> time
        | IdlingState time -> time

/// Describes one of a screen's transition processes.
type [<SymbolicExpansion>] Transition =
    { TransitionType : TransitionType
      TransitionLifeTime : GameTime
      DissolveImageOpt : Image AssetTag option
      SongOpt : SongDescriptor option }

    /// Make a screen transition.
    static member make transitionType =
        let lifeTime = GameTime.zero
        { TransitionType = transitionType
          TransitionLifeTime = lifeTime
          DissolveImageOpt = None
          SongOpt = None }

/// The manner in which an entity paste operation should be executed.
type PasteType =
    | PasteAtLook
    | PasteAtMouse
    | PasteAt of Vector3

/// Describes the behavior of the screen dissolving algorithm.
type DissolveDescriptor =
    { IncomingTime : GameTime
      OutgoingTime : GameTime
      DissolveImage : Image AssetTag }

/// Describes the behavior of the screen slide algorithm.
type SlideDescriptor =
    { DissolveDescriptor : DissolveDescriptor
      IdlingTime : GameTime
      SlideImageOpt : Image AssetTag option }

/// Specifies an overlay.
type OverlayDescriptor =
    | NoOverlay
    | RoutedOverlay
    | DefaultOverlay
    | ExplicitOverlay of string

/// A tasklet to be completed at the scheduled time.
type [<ReferenceEquality>] 'w Tasklet =
    { ScheduledGameTime : GameTime
      ScheduledTimeScaled : bool
      ScheduledOp : 'w -> unit }

/// Configuration parameters for the world.
type [<ReferenceEquality>] WorldConfig =
    { Imperative : bool
      Accompanied : bool
      TimeAdvancing : bool
      TickDeltaOverride : int64 option
      FramePacing : bool
      ModeOpt : string option
      SdlConfig : SdlConfig }

    /// That Nu is to run unaccompanied.
    member this.Unaccompanied =
        not this.Accompanied

    /// The default configuration of the world.
    static member val defaultConfig =
        { Imperative = true
          Accompanied = false
          TimeAdvancing = true
          TickDeltaOverride = None
          FramePacing = false
          ModeOpt = None
          SdlConfig = SdlConfig.defaultConfig }

/// Engine timing objects.
type Timers =
    { InputTimer : Stopwatch
      PhysicsTimer : Stopwatch
      PreUpdateTimer : Stopwatch
      PreUpdateGatherTimer : Stopwatch
      PreUpdateGameTimer : Stopwatch
      PreUpdateScreensTimer : Stopwatch
      PreUpdateGroupsTimer : Stopwatch
      UpdateTimer : Stopwatch
      UpdateGatherTimer : Stopwatch
      UpdateGameTimer : Stopwatch
      UpdateScreensTimer : Stopwatch
      UpdateGroupsTimer : Stopwatch
      UpdateEntitiesTimer : Stopwatch
      PostUpdateTimer : Stopwatch
      PostUpdateGatherTimer : Stopwatch
      PostUpdateGameTimer : Stopwatch
      PostUpdateScreensTimer : Stopwatch
      PostUpdateGroupsTimer : Stopwatch
      CoroutinesTimer : Stopwatch
      TaskletsTimer : Stopwatch
      DestructionTimer : Stopwatch
      PerProcessTimer : Stopwatch
      PreProcessTimer : Stopwatch
      PostProcessTimer : Stopwatch
      RenderGatherTimer : Stopwatch
      RenderEntityMessagesTimer : Stopwatch
      RenderMessagesTimer : Stopwatch
      AudioTimer : Stopwatch
      FrameTimer : Stopwatch
      MainThreadTimer : Stopwatch
      mutable MainThreadTime : TimeSpan
      ImGuiTimer : Stopwatch
      mutable ImGuiTime : TimeSpan
      StallTimes : single array
      mutable StallFrameCount : int64 }

    /// Make timers.
    static member make () =
        { InputTimer = Stopwatch ()
          PhysicsTimer = Stopwatch ()
          PreUpdateTimer = Stopwatch ()
          PreUpdateGatherTimer = Stopwatch ()
          PreUpdateGameTimer = Stopwatch ()
          PreUpdateScreensTimer = Stopwatch ()
          PreUpdateGroupsTimer = Stopwatch ()
          UpdateTimer = Stopwatch ()
          UpdateGatherTimer = Stopwatch ()
          UpdateGameTimer = Stopwatch ()
          UpdateScreensTimer = Stopwatch ()
          UpdateGroupsTimer = Stopwatch ()
          UpdateEntitiesTimer = Stopwatch ()
          PostUpdateTimer = Stopwatch ()
          PostUpdateGatherTimer = Stopwatch ()
          PostUpdateGameTimer = Stopwatch ()
          PostUpdateScreensTimer = Stopwatch ()
          PostUpdateGroupsTimer = Stopwatch ()
          CoroutinesTimer = Stopwatch ()
          TaskletsTimer = Stopwatch ()
          DestructionTimer = Stopwatch ()
          PerProcessTimer = Stopwatch ()
          PreProcessTimer = Stopwatch ()
          PostProcessTimer = Stopwatch ()
          RenderGatherTimer = Stopwatch ()
          RenderEntityMessagesTimer = Stopwatch ()
          RenderMessagesTimer = Stopwatch ()
          AudioTimer = Stopwatch ()
          FrameTimer = Stopwatch ()
          MainThreadTimer = Stopwatch ()
          MainThreadTime = TimeSpan.Zero
          ImGuiTimer = Stopwatch ()
          ImGuiTime = TimeSpan.Zero
          StallTimes = Array.zeroCreate Constants.Runtime.StallHistoryLength
          StallFrameCount = 0L }

/// Measures the main thread's stop-the-world stalls - the runtime's execution engine suspensions, for garbage
/// collection or otherwise, overlapping a frame's busy time (all of it but its frame pacing) - in milliseconds per
/// frame, into Timers.StallTimes indexed by frame count modulo its length. Suspensions are reported by the
/// runtime's events on another thread, a few milliseconds or more late, so a recent frame's stall grows as they arrive.
/// Their timestamps are of the runtime's event clock, which is offset from Stopwatch by its session's coarse start
/// time, so that offset is calibrated by timing forced collections.
[<RequireQualifiedAccess>]
module StallProfiler =

    let private HistoryLength = Constants.Runtime.StallHistoryLength
    let private UncalibratedMax = 4096
    let private Suspensions = System.Collections.Concurrent.ConcurrentQueue<struct (double * double * bool)> ()
    let private SuspensionsUncalibrated = List<struct (double * double)> () // event clock ms
    let private SuspensionsUnattributed = List<struct (double * double)> () // stopwatch ms
    let private Calibrations = List<struct (double * double)> () // stopwatch ms before and after each forced collection
    let private CalibrationSuspensions = List<struct (double * double)> () // event clock ms
    let private FrameStarts = Array.zeroCreate<double> HistoryLength
    let private FrameIdleStarts = Array.zeroCreate<double> HistoryLength
    let private FrameIdleEnds = Array.zeroCreate<double> HistoryLength
    let private FrameEnds = Array.zeroCreate<double> HistoryLength
    let mutable private OffsetOpt = ValueNone // event clock ms less stopwatch ms
    let mutable private IdleStartOpt = ValueNone
    let mutable private IdleEndOpt = ValueNone

    let private getStopwatchMs () =
        double (Stopwatch.GetTimestamp ()) * 1000.0 / double Stopwatch.Frequency

    let private getOverlap start end' start2 end2 =
        max 0.0 (min end' end2 - max start start2)

    /// Add a suspension reported by the runtime by its event clock's start and end ticks. Thread-safe.
    let addSuspension (startTicks : int64) (endTicks : int64) induced =
        Suspensions.Enqueue struct (double startTicks / 10000.0, double endTicks / 10000.0, induced)

    /// Calibrate the event clock's offset from Stopwatch by timing forced gen 0 collections, whose suspensions arrive
    /// flagged as induced. Call once, on the main thread, after the runtime's suspension events are listened to.
    let calibrate () =
        for _ in 0 .. dec Constants.Runtime.StallCalibrations do
            let before = getStopwatchMs ()
            GC.Collect (0, GCCollectionMode.Forced, true)
            let after = getStopwatchMs ()
            Calibrations.Add struct (before, after)

    /// Mark the start of the main thread idling, as when it paces a frame.
    let beginIdle () =
        IdleStartOpt <- ValueSome (getStopwatchMs ())

    /// Mark the end of the main thread idling.
    let endIdle () =
        IdleEndOpt <- ValueSome (getStopwatchMs ())

    let private tryCalibrate () =

        // a suspension of a timed collection started and ended inside its timing, bounding the clocks' offset
        if OffsetOpt.IsNone && Calibrations.Count > 0 && CalibrationSuspensions.Count = Calibrations.Count then
            let mutable offsetMin = Double.NegativeInfinity
            let mutable offsetMax = Double.PositiveInfinity
            for i in 0 .. dec Calibrations.Count do
                let struct (before, after) = Calibrations[i]
                let struct (start, end') = CalibrationSuspensions[i]
                offsetMin <- max offsetMin (end' - after)
                offsetMax <- min offsetMax (start - before)
            if offsetMin > offsetMax then
                Log.warn "Stall clock calibration was inconsistent; stall times may be misattributed to frames."
            OffsetOpt <- ValueSome ((offsetMin + offsetMax) * 0.5)

    let private attributeSuspensions (timers : Timers) =

        // attribute each suspension to the frames it overlaps once the latest frame has ended after it
        let frameCount = timers.StallFrameCount
        let frameIndexOldest = max 0L (frameCount - int64 HistoryLength)
        let frameEndLatest = FrameEnds[int ((frameCount - 1L) % int64 HistoryLength)]
        let mutable i = 0
        while i < SuspensionsUnattributed.Count do
            let struct (start, end') = SuspensionsUnattributed[i]
            if end' <= frameEndLatest then
                let mutable frameIndex = dec frameCount
                while frameIndex >= frameIndexOldest && FrameEnds[int (frameIndex % int64 HistoryLength)] > start do
                    let slot = int (frameIndex % int64 HistoryLength)
                    let overlap =
                        getOverlap start end' FrameStarts[slot] FrameIdleStarts[slot] +
                        getOverlap start end' FrameIdleEnds[slot] FrameEnds[slot]
                    timers.StallTimes[slot] <- timers.StallTimes[slot] + single overlap
                    frameIndex <- dec frameIndex
                SuspensionsUnattributed[i] <- SuspensionsUnattributed[dec SuspensionsUnattributed.Count]
                SuspensionsUnattributed.RemoveAt (dec SuspensionsUnattributed.Count)
            else i <- inc i

    /// Mark the end of a frame, just after its frame timer has stopped, attributing to the frames in history the
    /// suspensions reported so far.
    let endFrame (timers : Timers) =

        // record frame
        let frameEnd = getStopwatchMs ()
        let slot = int (timers.StallFrameCount % int64 HistoryLength)
        FrameStarts[slot] <- frameEnd - timers.FrameTimer.Elapsed.TotalMilliseconds
        FrameIdleStarts[slot] <- match IdleStartOpt with ValueSome idleStart -> idleStart | ValueNone -> frameEnd
        FrameIdleEnds[slot] <- match IdleEndOpt with ValueSome idleEnd -> idleEnd | ValueNone -> frameEnd
        FrameEnds[slot] <- frameEnd
        timers.StallTimes[slot] <- 0.0f
        timers.StallFrameCount <- inc timers.StallFrameCount
        IdleStartOpt <- ValueNone
        IdleEndOpt <- ValueNone

        // collect reported suspensions, using those of the timed collections to calibrate
        let mutable suspension = Unchecked.defaultof<_>
        while Suspensions.TryDequeue &suspension do
            let struct (start, end', induced) = suspension
            if induced && CalibrationSuspensions.Count < Calibrations.Count
            then CalibrationSuspensions.Add struct (start, end')
            else SuspensionsUncalibrated.Add struct (start, end')
        tryCalibrate ()

        // attribute calibrated suspensions, bounding those waiting on calibration in case it never completes
        match OffsetOpt with
        | ValueSome offset ->
            for struct (start, end') in SuspensionsUncalibrated do
                SuspensionsUnattributed.Add struct (start - offset, end' - offset)
            SuspensionsUncalibrated.Clear ()
            attributeSuspensions timers
        | ValueNone ->
            if SuspensionsUncalibrated.Count > UncalibratedMax then
                SuspensionsUncalibrated.RemoveRange (0, SuspensionsUncalibrated.Count - UncalibratedMax)

/// Measures the main thread's stop-the-world stalls - the runtime's execution engine suspensions, for garbage
/// collection or otherwise, overlapping a frame's busy time (all of it but its frame pacing) - in milliseconds per
/// frame, into Timers.StallTimes indexed by frame count modulo its length. Suspensions are reported by the
/// runtime's events on another thread, a few milliseconds or more late, so a recent frame's stall grows as they arrive.
/// Their timestamps are of the runtime's event clock, which is offset from Stopwatch by its session's coarse start
/// time, so that offset is calibrated by timing forced collections.
[<RequireQualifiedAccess>]
module StallProfiler =

    let private HistoryLength = Constants.Runtime.StallHistoryLength
    let private UncalibratedMax = 4096
    let private Suspensions = System.Collections.Concurrent.ConcurrentQueue<struct (double * double * bool)> ()
    let private SuspensionsUncalibrated = List<struct (double * double)> () // event clock ms
    let private SuspensionsUnattributed = List<struct (double * double)> () // stopwatch ms
    let private Calibrations = List<struct (double * double)> () // stopwatch ms before and after each forced collection
    let private CalibrationSuspensions = List<struct (double * double)> () // event clock ms
    let private FrameStarts = Array.zeroCreate<double> HistoryLength
    let private FrameIdleStarts = Array.zeroCreate<double> HistoryLength
    let private FrameIdleEnds = Array.zeroCreate<double> HistoryLength
    let private FrameEnds = Array.zeroCreate<double> HistoryLength
    let mutable private OffsetOpt = ValueNone // event clock ms less stopwatch ms
    let mutable private IdleStartOpt = ValueNone
    let mutable private IdleEndOpt = ValueNone

    let private getStopwatchMs () =
        double (Stopwatch.GetTimestamp ()) * 1000.0 / double Stopwatch.Frequency

    let private getOverlap start end' start2 end2 =
        max 0.0 (min end' end2 - max start start2)

    /// Add a suspension reported by the runtime by its event clock's start and end ticks. Thread-safe.
    let addSuspension (startTicks : int64) (endTicks : int64) induced =
        Suspensions.Enqueue struct (double startTicks / 10000.0, double endTicks / 10000.0, induced)

    /// Calibrate the event clock's offset from Stopwatch by timing forced gen 0 collections, whose suspensions arrive
    /// flagged as induced. Call once, on the main thread, after the runtime's suspension events are listened to.
    let calibrate () =
        for _ in 0 .. dec Constants.Runtime.StallCalibrations do
            let before = getStopwatchMs ()
            GC.Collect (0, GCCollectionMode.Forced, true)
            let after = getStopwatchMs ()
            Calibrations.Add struct (before, after)

    /// Mark the start of the main thread idling, as when it paces a frame.
    let beginIdle () =
        IdleStartOpt <- ValueSome (getStopwatchMs ())

    /// Mark the end of the main thread idling.
    let endIdle () =
        IdleEndOpt <- ValueSome (getStopwatchMs ())

    let private tryCalibrate () =

        // a suspension of a timed collection started and ended inside its timing, bounding the clocks' offset
        if OffsetOpt.IsNone && Calibrations.Count > 0 && CalibrationSuspensions.Count = Calibrations.Count then
            let mutable offsetMin = Double.NegativeInfinity
            let mutable offsetMax = Double.PositiveInfinity
            for i in 0 .. dec Calibrations.Count do
                let struct (before, after) = Calibrations[i]
                let struct (start, end') = CalibrationSuspensions[i]
                offsetMin <- max offsetMin (end' - after)
                offsetMax <- min offsetMax (start - before)
            if offsetMin > offsetMax then
                Log.warn "Stall clock calibration was inconsistent; stall times may be misattributed to frames."
            OffsetOpt <- ValueSome ((offsetMin + offsetMax) * 0.5)

    let private attributeSuspensions (timers : Timers) =

        // attribute each suspension to the frames it overlaps once the latest frame has ended after it
        let frameCount = timers.StallFrameCount
        let frameIndexOldest = max 0L (frameCount - int64 HistoryLength)
        let frameEndLatest = FrameEnds[int ((frameCount - 1L) % int64 HistoryLength)]
        let mutable i = 0
        while i < SuspensionsUnattributed.Count do
            let struct (start, end') = SuspensionsUnattributed[i]
            if end' <= frameEndLatest then
                let mutable frameIndex = dec frameCount
                while frameIndex >= frameIndexOldest && FrameEnds[int (frameIndex % int64 HistoryLength)] > start do
                    let slot = int (frameIndex % int64 HistoryLength)
                    let overlap =
                        getOverlap start end' FrameStarts[slot] FrameIdleStarts[slot] +
                        getOverlap start end' FrameIdleEnds[slot] FrameEnds[slot]
                    timers.StallTimes[slot] <- timers.StallTimes[slot] + single overlap
                    frameIndex <- dec frameIndex
                SuspensionsUnattributed[i] <- SuspensionsUnattributed[dec SuspensionsUnattributed.Count]
                SuspensionsUnattributed.RemoveAt (dec SuspensionsUnattributed.Count)
            else i <- inc i

    /// Mark the end of a frame, just after its frame timer has stopped, attributing to the frames in history the
    /// suspensions reported so far.
    let endFrame (timers : Timers) =

        // record frame
        let frameEnd = getStopwatchMs ()
        let slot = int (timers.StallFrameCount % int64 HistoryLength)
        FrameStarts[slot] <- frameEnd - timers.FrameTimer.Elapsed.TotalMilliseconds
        FrameIdleStarts[slot] <- match IdleStartOpt with ValueSome idleStart -> idleStart | ValueNone -> frameEnd
        FrameIdleEnds[slot] <- match IdleEndOpt with ValueSome idleEnd -> idleEnd | ValueNone -> frameEnd
        FrameEnds[slot] <- frameEnd
        timers.StallTimes[slot] <- 0.0f
        timers.StallFrameCount <- inc timers.StallFrameCount
        IdleStartOpt <- ValueNone
        IdleEndOpt <- ValueNone

        // collect reported suspensions, using those of the timed collections to calibrate
        let mutable suspension = Unchecked.defaultof<_>
        while Suspensions.TryDequeue &suspension do
            let struct (start, end', induced) = suspension
            if induced && CalibrationSuspensions.Count < Calibrations.Count
            then CalibrationSuspensions.Add struct (start, end')
            else SuspensionsUncalibrated.Add struct (start, end')
        tryCalibrate ()

        // attribute calibrated suspensions, bounding those waiting on calibration in case it never completes
        match OffsetOpt with
        | ValueSome offset ->
            for struct (start, end') in SuspensionsUncalibrated do
                SuspensionsUnattributed.Add struct (start - offset, end' - offset)
            SuspensionsUncalibrated.Clear ()
            attributeSuspensions timers
        | ValueNone ->
            if SuspensionsUncalibrated.Count > UncalibratedMax then
                SuspensionsUncalibrated.RemoveRange (0, SuspensionsUncalibrated.Count - UncalibratedMax)

[<AutoOpen>]
module internal AmbientState =

    let [<Literal>] private ImperativeMask =                  0b000000001u
    let [<Literal>] private AccompaniedMask =                 0b000000010u
    let [<Literal>] private TimeAdvancingMask =               0b000000100u
    let [<Literal>] private TimeResumptionRequestedMask =     0b000001000u
    let [<Literal>] private TimeHaltRequestedMask =           0b000010000u
    let [<Literal>] private TimeAdvancementClearedMask =      0b000100000u
    let [<Literal>] private FramePacingMask =                 0b001000000u
    let [<Literal>] private UpdatingSimulantsMask =           0b010000000u
    let [<Literal>] private EndFrameProcessingStartedMask =   0b100000000u

    /// The 'ambient' state of the world (miscellaneous world state such as time).
    type [<ReferenceEquality>] internal 'w AmbientState =
        private
            { Flags : uint
              Alive : bool
              UpdateDelta : int64
              UpdateTime : int64
              ClockDelta : single
              TimeScalar : single
              ScaledDeltaUnits : int64
              ScaledTimeUnits : int64
              ClockTime : single
              TickDelta : int64
              KeyValueStore : SUMap<string, obj>
              TickTime : int64
              ScaledTimeAccumulator : double
              TickWatch : Stopwatch
              TickDeltaOverride : int64 option
              DateDelta : TimeSpan
              TickDeltaPrevious : int64
              DateTime : DateTimeOffset
              Coroutines : OMap<uint64, GameTime * bool * (unit -> bool) * CoroutineDelayed>
              Tasklets : OMap<Simulant, 'w Tasklet UList>
              SdlDepsOpt : SdlDeps option
              Symbolics : Symbolics
              Overlayer : Overlayer
              Timers : Timers
              LightMapRenderRequested : bool
              VistaShadowRenderRequested : bool
              ObstructionRenderRequestOpt : (single * single) option }

        member this.Imperative = this.Flags &&& ImperativeMask <> 0u
        member this.Accompanied = this.Flags &&& AccompaniedMask <> 0u
        member this.TimeAdvancing = this.Flags &&& TimeAdvancingMask <> 0u
        member this.TimeResumptionRequested = this.Flags &&& TimeResumptionRequestedMask <> 0u
        member this.TimeHaltedRequested = this.Flags &&& TimeHaltRequestedMask <> 0u
        member this.TimeAdvancementCleared = this.Flags &&& TimeAdvancementClearedMask <> 0u
        member this.FramePacing = this.Flags &&& FramePacingMask <> 0u
        member this.UpdatingSimulants = this.Flags &&& UpdatingSimulantsMask <> 0u
        member this.EndFrameProcessingStarted = this.Flags &&& EndFrameProcessingStartedMask <> 0u

    let internal getAlive state =
        state.Alive

    let internal setTimeAdvancing timeAdvancing (state : _ AmbientState) =
        let state = { state with Flags = if timeAdvancing then state.Flags ||| TimeResumptionRequestedMask else state.Flags ||| TimeHaltRequestedMask }
        if state.TimeResumptionRequested && state.TimeHaltedRequested then Log.warn "TimeResumption and TimeHalt both requested in the same frame, but these will resolve in a predefined order."
        state

    let internal setFramePacing framePacing (state : _ AmbientState) =
        { state with Flags = if framePacing then state.Flags ||| FramePacingMask else state.Flags &&& ~~~FramePacingMask }

    let internal getUpdatingSimulants (state : _ AmbientState) =
        state.UpdatingSimulants

    let internal setUpdatingSimulants updatingSimulants (state : _ AmbientState) =
        { state with Flags = if updatingSimulants then state.Flags ||| UpdatingSimulantsMask else state.Flags &&& ~~~UpdatingSimulantsMask }

    let internal getEndFrameProcessingStarted (state : _ AmbientState) =
        state.EndFrameProcessingStarted

    let internal setEndFrameProcessingStarted endFrameProcessingStarted (state : _ AmbientState) =
        { state with Flags = if endFrameProcessingStarted then state.Flags ||| EndFrameProcessingStartedMask else state.Flags &&& ~~~EndFrameProcessingStartedMask }

    let internal getCollectionConfig (state : _ AmbientState) =
        if state.Imperative then TConfig.Imperative else TConfig.Functional

    let internal clearTimeAdvancement (state : _ AmbientState) =
        { state with
            Flags = state.Flags &&& ~~~TimeAdvancingMask ||| TimeAdvancementClearedMask
            UpdateDelta = 0L
            ClockDelta = 0.0f
            TickDelta = 0L }

    let internal restoreTimeAdvancement timeAdvancing updateDelta clockDelta tickDelta (state : _ AmbientState) =
        let flags = state.Flags
        let flags = if timeAdvancing then flags ||| TimeAdvancingMask else flags &&& ~~~TimeAdvancingMask
        let flags = flags &&& ~~~TimeAdvancementClearedMask
        { state with
            Flags = flags
            UpdateDelta = updateDelta
            ClockDelta = clockDelta
            TickDelta = tickDelta }

    let internal getUpdateDelta state =
        state.UpdateDelta

    let internal getUpdateTime state =
        state.UpdateTime

    let internal getClockDelta state =
        state.ClockDelta

    let internal getClockTime state =
        state.ClockTime

    let internal getTickDelta state =
        state.TickDelta

    let internal getTickTime state =
        state.TickTime

    let internal getUnscaledDelta (state : 'w AmbientState) =
        match Constants.GameTime.DesiredFrameRate with
        | StaticFrameRate _ -> UpdateTime (if state.TimeAdvancing then 1L else 0L)
        | DynamicFrameRate _ -> TickTime (getTickDelta state)

    let internal getUnscaledTime state =
        match Constants.GameTime.DesiredFrameRate with
        | StaticFrameRate _ -> UpdateTime (getUpdateTime state)
        | DynamicFrameRate _ -> TickTime (getTickTime state)

    let internal getScaledDelta (state : 'w AmbientState) =
        let units = if state.TimeAdvancing then state.ScaledDeltaUnits else 0L
        match Constants.GameTime.DesiredFrameRate with
        | StaticFrameRate _ -> UpdateTime units
        | DynamicFrameRate _ -> TickTime units

    let internal getScaledTime (state : 'w AmbientState) =
        match Constants.GameTime.DesiredFrameRate with
        | StaticFrameRate _ -> UpdateTime state.ScaledTimeUnits
        | DynamicFrameRate _ -> TickTime state.ScaledTimeUnits

    let internal getTimeScalar (state : 'w AmbientState) =
        state.TimeScalar

    let internal setTimeScalar (scalar : single) (state : 'w AmbientState) =
        { state with TimeScalar = max 0.0f scalar }

    let internal getDateDelta state =
        state.DateDelta

    let internal getDateTime state =
        state.DateTime

    let internal getTimers state =
        state.Timers

    let internal getTickDeltaOverride state =
        state.TickDeltaOverride

    let internal setTickDeltaOverride tickDeltaOverride (state : 'w AmbientState) =
        { state with TickDeltaOverride = tickDeltaOverride }

    let internal processTime (state : 'w AmbientState) =
        let state =
            if state.TimeResumptionRequested then
                state.TickWatch.Start ()
                { state with Flags = state.Flags ||| TimeAdvancingMask &&& ~~~TimeResumptionRequestedMask }
            else state
        let state =
            if state.TimeHaltedRequested then
                state.TickWatch.Stop ()
                { state with Flags = state.Flags &&& ~~~TimeAdvancingMask &&& ~~~TimeHaltRequestedMask }
            else state
        let tickDeltaCurrent =
            if state.TimeAdvancing then
                match state.TickDeltaOverride with
                | Some tickDeltaOverride -> tickDeltaOverride
                | None -> min state.TickWatch.ElapsedTicks Constants.Engine.TickDeltaMax
            else 0L
        state.TickWatch.Restart ()
        let updateDelta = if state.TimeAdvancing then 1L else 0L
        let tickDelta =
            if Constants.Engine.TickDeltaAveraging && state.TickDeltaOverride.IsNone
            then (tickDeltaCurrent + state.TickDeltaPrevious) / 2L
            else tickDeltaCurrent
        let tickTime = state.TickTime + tickDelta
        let unscaledDeltaUnits =
            match Constants.GameTime.DesiredFrameRate with
            | StaticFrameRate _ -> updateDelta
            | DynamicFrameRate _ -> tickDelta
        let scaledDeltaUnitsMax =
            match Constants.GameTime.DesiredFrameRate with
            | StaticFrameRate frameRate -> double Constants.Engine.TickDeltaMax / double Stopwatch.Frequency * double frameRate
            | DynamicFrameRate _ -> double Constants.Engine.TickDeltaMax
        let scaledTimeAccumulator = state.ScaledTimeAccumulator + min (double unscaledDeltaUnits * double state.TimeScalar) scaledDeltaUnitsMax
        let scaledTimeUnits = int64 scaledTimeAccumulator
        let dateTime = DateTimeOffset.Now
        { state with
            UpdateDelta = updateDelta
            UpdateTime = state.UpdateTime + updateDelta
            ClockDelta = single tickDelta / single Stopwatch.Frequency
            ScaledDeltaUnits = scaledTimeUnits - state.ScaledTimeUnits
            ScaledTimeUnits = scaledTimeUnits
            ClockTime = single tickTime / single Stopwatch.Frequency
            TickDelta = tickDelta
            TickTime = tickTime
            ScaledTimeAccumulator = scaledTimeAccumulator
            DateDelta = dateTime - state.DateTime
            TickDeltaPrevious = tickDeltaCurrent
            DateTime = dateTime }

    let internal switch (state : 'w AmbientState) =
        if state.TimeAdvancing
        then state.TickWatch.Start ()
        else state.TickWatch.Stop ()
        state

    let internal exit state =
        { state with Alive = false }

    let internal getKeyValueStore state =
        state.KeyValueStore

    let internal getKeyValueStoreBy by state =
        by state.KeyValueStore

    let internal setKeyValueStore store state =
        { state with KeyValueStore = store }

    let internal mapKeyValueStore mapper state =
        let store = mapper (getKeyValueStore state)
        { state with KeyValueStore = store }

    let internal getCoroutines state =
        state.Coroutines

    let internal setCoroutines coroutines state =
        { state with Coroutines = coroutines }

    let internal addCoroutine coroutine state =
        let id = Gen.id64
        let coroutines = OMap.add id coroutine state.Coroutines
        { state with Coroutines = coroutines }

    let internal getTasklets state =
        state.Tasklets

    let internal removeTasklets simulant state =
        { state with Tasklets = OMap.remove simulant state.Tasklets }

    let internal clearTasklets state =
        { state with Tasklets = OMap.makeEmpty HashIdentity.Structural (OMap.config state.Tasklets) }

    let internal restoreTasklets tasklets state =
        { state with Tasklets = tasklets }

    let internal addTasklet (simulant : Simulant) tasklet state =
        { state with
            Tasklets =
                match state.Tasklets.TryGetValue simulant with
                | (true, taskletList) -> OMap.add simulant (UList.add tasklet taskletList) state.Tasklets
                | (false, _) -> OMap.add simulant (UList.singleton (OMap.config state.Tasklets) tasklet) state.Tasklets }

    let internal tryGetWindowFlags state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window -> Some (SDL3.SDL_GetWindowFlags window)
        | _ -> None

    let internal tryGetWindowPixelDensity state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let pixelDensity = SDL3.SDL_GetWindowPixelDensity window
            if pixelDensity = 0.0f then Some 1.0f else Some pixelDensity
        | _ -> None

    let internal tryGetWindowMinimized state =
        Option.map (fun flags -> flags &&& SDL_WindowFlags.SDL_WINDOW_MINIMIZED <> LanguagePrimitives.EnumOfValue 0UL) (tryGetWindowFlags state)

    let internal tryGetWindowMaximized state =
        Option.map (fun flags -> flags &&& SDL_WindowFlags.SDL_WINDOW_MAXIMIZED <> LanguagePrimitives.EnumOfValue 0UL) (tryGetWindowFlags state)

    let internal tryGetWindowFullScreen state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let flags = SDL3.SDL_GetWindowFlags window
            let fullScreen = flags &&& SDL_WindowFlags.SDL_WINDOW_FULLSCREEN <> LanguagePrimitives.EnumOfValue 0UL
            Some fullScreen
        | _ -> None

    let internal trySetWindowFullScreen fullScreen state =
        match state.SdlDepsOpt with
        | Some deps -> { state with SdlDepsOpt = Some (SdlDeps.trySetWindowFullScreen fullScreen deps) }
        | None -> state

    let internal tryToggleWindowFullScreen state =
        match tryGetWindowFullScreen state with
        | Some fullScreen -> trySetWindowFullScreen (not fullScreen) state
        | None -> state

    let internal tryGetWindowPosition state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let pixelDensity = SDL3.SDL_GetWindowPixelDensity window
            let mutable (x, y) = (0, 0) in SDL3.SDL_GetWindowPosition (window, &&x, &&y) |> ignore<SDLBool>
            Some (v2i (int (single x * pixelDensity)) (int (single y * pixelDensity)))
        | _ -> None

    let internal trySetWindowPosition (position : Vector2i) state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let pixelDensity = SDL3.SDL_GetWindowPixelDensity window
            SDL3.SDL_SetWindowPosition (window, int (single position.X / pixelDensity), int (single position.Y / pixelDensity)) |> ignore<SDLBool>
        | None -> ()

    let internal tryGetWindowSize state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let mutable width, height = 0, 0
            SDL3.SDL_GetWindowSizeInPixels (window, &&width, &&height) |> ignore<SDLBool>
            Some (v2i width height)
        | _ -> None

    let internal trySetWindowSize (size : Vector2i) state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window ->
            let pixelDensity = SDL3.SDL_GetWindowPixelDensity window
            SDL3.SDL_SetWindowSize (window, int (single size.X / pixelDensity), int (single size.Y / pixelDensity)) |> ignore<SDLBool>
            SDL3.SDL_SyncWindow window |> ignore<SDLBool>
        | None -> ()

    let internal tryGetWindowProperties state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window -> Some (WindowProperties.make window)
        | _ -> None

    let internal getSymbolicsBy by state =
        by state.Symbolics

    let internal getSymbolics state =
        getSymbolicsBy id state

    let internal setSymbolics symbolics state =
        { state with Symbolics = symbolics }

    let internal mapSymbolics mapper state =
        let store = mapper (getSymbolics state)
        { state with Symbolics = store }

    let internal getOverlayer state =
        state.Overlayer

    let internal setOverlayer overlayer state =
        { state with Overlayer = overlayer }

    let internal acknowledgeLightMapRenderRequest state =
        { state with LightMapRenderRequested = false }

    let internal getLightMapRenderRequested state =
        state.LightMapRenderRequested

    let internal requestLightMapRender state =
        { state with LightMapRenderRequested = true }

    let internal acknowledgeVistaShadowRenderRequest state =
        { state with VistaShadowRenderRequested = false }

    let internal getVistaShadowRenderRequested state =
        state.VistaShadowRenderRequested

    let internal requestVistaShadowRender state =
        { state with VistaShadowRenderRequested = true }

    let internal acknowledgeObstructionRenderRequest state =
        { state with ObstructionRenderRequestOpt = None }

    let internal getObstructionRenderRequestOpt state =
        state.ObstructionRenderRequestOpt

    let internal requestObstructionRender span height state =
        if span > 0.0f && height > 0.0f then
            match state.ObstructionRenderRequestOpt with
            | Some (spanRequested, heightRequested) -> { state with ObstructionRenderRequestOpt = Some (max span spanRequested, max height heightRequested) }
            | None -> { state with ObstructionRenderRequestOpt = Some (span, height) }
        else state

    let internal make imperative accompanied timeAdvancing tickDeltaOverride framePacing symbolics overlayer timers sdlDepsOpt =
        let flags =
            (if imperative then ImperativeMask else 0u) |||
            (if accompanied then AccompaniedMask else 0u) |||
            (if timeAdvancing then TimeAdvancingMask else 0u) |||
            (if framePacing then FramePacingMask else 0u)
        let config = if imperative then TConfig.Imperative else TConfig.Functional
        { Flags = flags
          Alive = true
          UpdateDelta = 0L
          UpdateTime = 0L
          ClockDelta = 0.0f
          TimeScalar = 1.0f
          ScaledDeltaUnits = 0L
          ScaledTimeUnits = 0L
          ClockTime = 0.0f
          TickDelta = 0L
          KeyValueStore = SUMap.makeEmpty HashIdentity.Structural config
          TickTime = 0L
          ScaledTimeAccumulator = 0.0
          TickWatch = if timeAdvancing then Stopwatch.StartNew () else Stopwatch ()
          TickDeltaOverride = tickDeltaOverride
          DateDelta = TimeSpan.Zero
          TickDeltaPrevious = 0L
          DateTime = DateTime.Now
          Coroutines = OMap.makeEmpty HashIdentity.Structural config
          Tasklets = OMap.makeEmpty HashIdentity.Structural config
          SdlDepsOpt = sdlDepsOpt
          Symbolics = symbolics
          Overlayer = overlayer
          Timers = timers
          LightMapRenderRequested = false
          VistaShadowRenderRequested = false
          ObstructionRenderRequestOpt = None }

type internal 'w AmbientState = 'w AmbientState.AmbientState
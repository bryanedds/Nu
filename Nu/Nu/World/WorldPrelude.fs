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
open DotRecast.Detour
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
    { VariantName : string // names the navigation file to use in place of the usual one, unless empty
      Bounds : Box3 // the box within which navigation is built
      CellSize : single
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
        { VariantName = ""
          Bounds = box3 (v3Dup -32.0f) (v3Dup 64.0f)
          CellSize = 0.1f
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

/// Something to avoid while navigating, being a circle on the ground that may be moving.
type [<Struct>] NavObstacle =
    { NavObstaclePosition : Vector3
      NavObstacleVelocity : Vector3
      NavObstacleRadius : single }

/// The data collected from a built navigation mesh for drawing it.
type [<SymbolicExpansion>] NavDataCached =
    { NavTriangles : Triangles3d // the walkable area, colored by height
      NavBorders : Segments3d } // the edges of the walkable area, colored by height

    /// Make from a DtNavMesh.
    static member make (navMesh : DtNavMesh) =

        // collect the detail triangles of each tile's ground polygons, skipping off-mesh connections, along with the
        // edges of the polygons that have no neighbor, which border the walkable area
        let positions = List<struct (Vector3 * Vector3 * Vector3)> ()
        let borders = List<Segment3> ()
        for tileIndex in 0 .. dec (navMesh.GetMaxTiles ()) do
            let tile = navMesh.GetTile tileIndex
            if notNull tile && notNull tile.data then
                let data = tile.data
                for polyIndex in 0 .. dec data.header.polyCount do
                    let poly = data.polys[polyIndex]
                    if poly.GetPolyType () <> DtPolyTypes.DT_POLYTYPE_OFFMESH_CONNECTION then
                        let detail = data.detailMeshes[polyIndex]
                        let getVertex index =
                            if index < poly.vertCount then
                                let v = poly.verts[index] * 3
                                v3 data.verts[v] data.verts[v + 1] data.verts[v + 2]
                            else
                                let v = (detail.vertBase + index - poly.vertCount) * 3
                                v3 data.detailVerts[v] data.detailVerts[v + 1] data.detailVerts[v + 2]
                        for triIndex in 0 .. dec (int detail.triCount) do
                            let t = (detail.triBase + triIndex) * 4
                            let a = getVertex data.detailTris[t]
                            let b = getVertex data.detailTris[t + 1]
                            let c = getVertex data.detailTris[t + 2]
                            positions.Add struct (a, b, c)
                        for edgeIndex in 0 .. dec poly.vertCount do
                            if poly.neis[edgeIndex] = 0 then
                                let a = getVertex edgeIndex
                                let b = getVertex ((edgeIndex + 1) % poly.vertCount)
                                borders.Add (segment3 a b)

        // color each triangle and border by its height within the mesh, from red at the bottom to blue at the top,
        // the borders less faded than the triangles so that the edges of the walkable area stand out
        let mutable minY = Single.MaxValue
        let mutable maxY = Single.MinValue
        for struct (a, b, c) in positions do
            let y = (a.Y + b.Y + c.Y) / 3.0f
            minY <- min minY y
            maxY <- max maxY y
        let rangeY = maxY - minY
        let computeColor y alpha =
            let height = if rangeY > 0.0f then saturate ((y - minY) / rangeY) else 0.0f
            Color (1.0f, 1.0f - height, height, alpha)
        let triangles =
            { Vertices = [|for struct (a, b, c) in positions do a; b; c|]
              Color =
                Right
                    [|for struct (a, b, c) in positions do
                        computeColor ((a.Y + b.Y + c.Y) / 3.0f) Constants.Nav.Mesh3dRenderAlpha|]
              DepthTest = LessThanOrEqualTest }
        let borders =
            { Segment = borders.ToArray ()
              Color =
                Right
                    [|for border in borders do
                        computeColor ((border.A.Y + border.B.Y) * 0.5f) Constants.Nav.Mesh3dBorderRenderAlpha|]
              Width = Constants.Nav.Mesh3dBorderRenderWidth
              DepthTest = LessThanOrEqualTest }

        // fin
        { NavTriangles = triangles
          NavBorders = borders }

/// Tracks the static shadow passes of point and spot lights whose casters the 3d renderer keeps, so that their casters
/// are sent only when the passes are first sent. The renderer forgets the kept casters of a pass that isn't sent in a
/// frame, and this likewise forgets a pass that isn't sent in a frame.
type internal StaticShadowPasses () =

    let mutable sent = HashSet<RenderPass> HashIdentity.Structural
    let mutable sending = HashSet<RenderPass> HashIdentity.Structural
    let mutable resendFrames = 0

    /// Send the casters of every static shadow pass anew for the given number of frames.
    member this.Resend frames =
        resendFrames <- max frames resendFrames

    /// Note that a static shadow pass is sent this frame, returning whether the renderer keeps its casters.
    member this.Send renderPass =
        sending.Add renderPass |> ignore<bool>
        resendFrames = 0 && sent.Contains renderPass

    /// Finish the current frame's sending of static shadow passes.
    member this.Finish () =
        let sentOld = sent
        sent <- sending
        sending <- sentOld
        sending.Clear ()
        if resendFrames > 0 then resendFrames <- dec resendFrames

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
/// its fog, surfaces, lightning, and sky box. Every value but the distance fog type is continuous, so states blend by
/// interpolation, with rain and snow blending into sleet and the distance fog type switching to the target's halfway
/// through.
type [<SymbolicExpansion>] WeatherState =
    { CloudCoverage : single // from 0 to 1
      CloudAltitudeBottom : single // the altitude of the bases of clouds
      CloudAltitudeTop : single // the altitude of the tops of clouds
      CloudDensity : single // extinction per meter at full density
      CloudDiffusion : single // light diffusing through thick cloud, which overcast skies want more of
      CloudEvolution : single // how quickly clouds change shape
      WindVelocity : Vector2 // horizontally along x and z
      WindStrength : single // how far gusts bend foliage
      WaveHeight : single // from trough to crest of the largest waves on water
      WaveChoppiness : single // from 0 to 1, how steep and sharp-crested waves on water become
      ShorePeriod : GameTime // time between the waves that come ashore
      Rain : single // from 0 to 1
      RainWidth : single // the width of a rain streak
      Snow : single // from 0 to 1
      SnowSize : single // the size of a snowflake
      FoggingVariance : single // from 0 to 1, how far fog's density varies in banks and wisps that drift with the wind
      FoggingVarianceScale : single // the span over which fog's variance repeats
      FoggingVarianceEvolution : single // how quickly fog's variance changes shape as it drifts
      FoggingThickness : single // the height over which fog thins, 0 keeping it uniform
      DistanceFogType : DistanceFogType // how distance fog thickens with distance
      DistanceFogStart : single // where linear distance fog begins
      DistanceFogFinish : single // where linear distance fog reaches its full opacity
      DistanceFogDensity : single // how quickly exponential distance fog thickens with distance
      DistanceFogColor : Color // albedo lit by the sun and moon, with alpha as full opacity, where 0 disables it
      SsvfIntensity : single // intensity of the volumetric fog that lights scatter through, where 0 disables it
      AerialPerspectiveDistanceScalar : single // scales the distance over which the atmosphere's haze gathers
      Wetness : single // from 0 to 1, how wet surfaces become
      SnowCover : single // from 0 to 1, how much snow settles on surfaces
      LightningFrequency : single // in strikes per minute
      LightningBrightness : single // brightness of a strike's flash at its brightest
      LightningDistance : Vector2 // how far from the eye strikes land
      SkyBoxAmbientColor : Color // tints the sky box's ambient lighting
      SkyBoxAmbientBrightness : single // scales the sky box's ambient lighting
      SkyBoxColor : Color // tints the sky box
      SkyBoxBrightness : single } // scales the sky box

    /// Interpolate between two weather states.
    static member lerp (a : WeatherState) (b : WeatherState) (progress : single) =
        let lerp (x : single) (y : single) = x + (y - x) * progress
        let lerpColor (x : Color) (y : Color) = Color (lerp x.R y.R, lerp x.G y.G, lerp x.B y.B, lerp x.A y.A)
        { CloudCoverage = lerp a.CloudCoverage b.CloudCoverage
          CloudAltitudeBottom = lerp a.CloudAltitudeBottom b.CloudAltitudeBottom
          CloudAltitudeTop = lerp a.CloudAltitudeTop b.CloudAltitudeTop
          CloudDensity = lerp a.CloudDensity b.CloudDensity
          CloudDiffusion = lerp a.CloudDiffusion b.CloudDiffusion
          CloudEvolution = lerp a.CloudEvolution b.CloudEvolution
          WindVelocity = Vector2.Lerp (a.WindVelocity, b.WindVelocity, progress)
          WindStrength = lerp a.WindStrength b.WindStrength
          WaveHeight = lerp a.WaveHeight b.WaveHeight
          WaveChoppiness = lerp a.WaveChoppiness b.WaveChoppiness
          ShorePeriod = a.ShorePeriod + GameTime.scale (double progress) (b.ShorePeriod - a.ShorePeriod)
          Rain = lerp a.Rain b.Rain
          RainWidth = lerp a.RainWidth b.RainWidth
          Snow = lerp a.Snow b.Snow
          SnowSize = lerp a.SnowSize b.SnowSize
          FoggingVariance = lerp a.FoggingVariance b.FoggingVariance
          FoggingVarianceScale = lerp a.FoggingVarianceScale b.FoggingVarianceScale
          FoggingVarianceEvolution = lerp a.FoggingVarianceEvolution b.FoggingVarianceEvolution
          FoggingThickness = lerp a.FoggingThickness b.FoggingThickness
          DistanceFogType = if progress < 0.5f then a.DistanceFogType else b.DistanceFogType
          DistanceFogStart = lerp a.DistanceFogStart b.DistanceFogStart
          DistanceFogFinish = lerp a.DistanceFogFinish b.DistanceFogFinish
          DistanceFogDensity = lerp a.DistanceFogDensity b.DistanceFogDensity
          DistanceFogColor = lerpColor a.DistanceFogColor b.DistanceFogColor
          SsvfIntensity = lerp a.SsvfIntensity b.SsvfIntensity
          AerialPerspectiveDistanceScalar = lerp a.AerialPerspectiveDistanceScalar b.AerialPerspectiveDistanceScalar
          Wetness = lerp a.Wetness b.Wetness
          SnowCover = lerp a.SnowCover b.SnowCover
          LightningFrequency = lerp a.LightningFrequency b.LightningFrequency
          LightningBrightness = lerp a.LightningBrightness b.LightningBrightness
          LightningDistance = Vector2.Lerp (a.LightningDistance, b.LightningDistance, progress)
          SkyBoxAmbientColor = lerpColor a.SkyBoxAmbientColor b.SkyBoxAmbientColor
          SkyBoxAmbientBrightness = lerp a.SkyBoxAmbientBrightness b.SkyBoxAmbientBrightness
          SkyBoxColor = lerpColor a.SkyBoxColor b.SkyBoxColor
          SkyBoxBrightness = lerp a.SkyBoxBrightness b.SkyBoxBrightness }

    /// Clear skies with a light breeze.
    static member val clear =
        { CloudCoverage = 0.15f; CloudAltitudeBottom = 1500.0f; CloudAltitudeTop = 4000.0f; CloudDensity = 0.032f; CloudDiffusion = 0.0f; CloudEvolution = 0.3f
          WindVelocity = v2 2.0f 1.0f; WindStrength = 0.1f
          WaveHeight = 0.15f; WaveChoppiness = 0.2f; ShorePeriod = GameTime.ofSeconds 7.0
          Rain = 0.0f; RainWidth = 0.012f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 0.2f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.4f; FoggingThickness = 200.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 128.0f; DistanceFogFinish = 4096.0f; DistanceFogDensity = 0.0002f; DistanceFogColor = Color (0.6f, 0.62f, 0.66f, 0.0f)
          SsvfIntensity = 0.1f
          AerialPerspectiveDistanceScalar = 1.0f
          Wetness = 0.0f; SnowCover = 0.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color.White; SkyBoxAmbientBrightness = 0.5f; SkyBoxColor = Color.White; SkyBoxBrightness = 1.0f }

    /// Scattered clouds with a moderate breeze.
    static member val cloudy =
        { CloudCoverage = 0.25f; CloudAltitudeBottom = 1500.0f; CloudAltitudeTop = 4000.0f; CloudDensity = 0.032f; CloudDiffusion = 0.1f; CloudEvolution = 0.5f
          WindVelocity = v2 5.0f 2.0f; WindStrength = 0.25f
          WaveHeight = 0.4f; WaveChoppiness = 0.35f; ShorePeriod = GameTime.ofSeconds 8.0
          Rain = 0.0f; RainWidth = 0.012f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 0.2f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.4f; FoggingThickness = 200.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 96.0f; DistanceFogFinish = 2048.0f; DistanceFogDensity = 0.0005f; DistanceFogColor = Color (0.6f, 0.62f, 0.66f, 0.1f)
          SsvfIntensity = 0.2f
          AerialPerspectiveDistanceScalar = 1.0f
          Wetness = 0.0f; SnowCover = 0.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color.White; SkyBoxAmbientBrightness = 0.45f; SkyBoxColor = Color (0.95f, 0.95f, 0.97f, 1.0f); SkyBoxBrightness = 0.9f }

    /// A sky mostly covered by cloud.
    static member val overcast =
        { CloudCoverage = 0.5f; CloudAltitudeBottom = 1200.0f; CloudAltitudeTop = 3400.0f; CloudDensity = 0.032f; CloudDiffusion = 0.6f; CloudEvolution = 0.4f
          WindVelocity = v2 6.0f 3.0f; WindStrength = 0.3f
          WaveHeight = 0.6f; WaveChoppiness = 0.45f; ShorePeriod = GameTime.ofSeconds 8.5
          Rain = 0.0f; RainWidth = 0.012f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 0.4f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.4f; FoggingThickness = 300.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 64.0f; DistanceFogFinish = 1024.0f; DistanceFogDensity = 0.001f; DistanceFogColor = Color (0.6f, 0.62f, 0.66f, 0.25f)
          SsvfIntensity = 0.3f
          AerialPerspectiveDistanceScalar = 1.25f
          Wetness = 0.0f; SnowCover = 0.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxAmbientBrightness = 0.38f; SkyBoxColor = Color (0.8f, 0.82f, 0.85f, 1.0f); SkyBoxBrightness = 0.65f }

    /// A light sprinkle from scattered cloud with barely a breeze, leaving surfaces damp.
    static member val sprinkle =
        { CloudCoverage = 0.35f; CloudAltitudeBottom = 1400.0f; CloudAltitudeTop = 4000.0f; CloudDensity = 0.032f; CloudDiffusion = 0.3f; CloudEvolution = 0.4f
          WindVelocity = v2 1.5f 0.75f; WindStrength = 0.1f
          WaveHeight = 0.12f; WaveChoppiness = 0.2f; ShorePeriod = GameTime.ofSeconds 7.0
          Rain = 0.15f; RainWidth = 0.006f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 0.3f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.4f; FoggingThickness = 200.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 64.0f; DistanceFogFinish = 1536.0f; DistanceFogDensity = 0.0008f; DistanceFogColor = Color (0.6f, 0.62f, 0.66f, 0.15f)
          SsvfIntensity = 0.25f
          AerialPerspectiveDistanceScalar = 1.25f
          Wetness = 0.4f; SnowCover = 0.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.92f, 0.93f, 0.95f, 1.0f); SkyBoxAmbientBrightness = 0.42f; SkyBoxColor = Color (0.88f, 0.89f, 0.92f, 1.0f); SkyBoxBrightness = 0.8f }

    /// Steady rain under heavy cloud.
    static member val rain =
        { CloudCoverage = 0.5f; CloudAltitudeBottom = 1000.0f; CloudAltitudeTop = 3300.0f; CloudDensity = 0.032f; CloudDiffusion = 0.8f; CloudEvolution = 0.5f
          WindVelocity = v2 2.0f 1.0f; WindStrength = 0.4f
          WaveHeight = 0.3f; WaveChoppiness = 0.35f; ShorePeriod = GameTime.ofSeconds 8.0
          Rain = 0.5f; RainWidth = 0.012f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 0.7f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.5f; FoggingThickness = 250.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 24.0f; DistanceFogFinish = 512.0f; DistanceFogDensity = 0.004f; DistanceFogColor = Color (0.6f, 0.62f, 0.66f, 0.5f)
          SsvfIntensity = 0.6f
          AerialPerspectiveDistanceScalar = 1.75f
          Wetness = 1.0f; SnowCover = 0.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.75f, 0.78f, 0.82f, 1.0f); SkyBoxAmbientBrightness = 0.3f; SkyBoxColor = Color (0.7f, 0.72f, 0.76f, 1.0f); SkyBoxBrightness = 0.5f }

    /// Downpour, high winds, and lightning.
    static member val storm =
        { CloudCoverage = 0.7f; CloudAltitudeBottom = 700.0f; CloudAltitudeTop = 8000.0f; CloudDensity = 0.05f; CloudDiffusion = 1.0f; CloudEvolution = 1.0f
          WindVelocity = v2 16.0f 8.0f; WindStrength = 0.8f
          WaveHeight = 2.5f; WaveChoppiness = 0.85f; ShorePeriod = GameTime.ofSeconds 11.0
          Rain = 1.0f; RainWidth = 0.018f; Snow = 0.0f; SnowSize = 0.03f
          FoggingVariance = 1.0f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 1.0f; FoggingThickness = 300.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 12.0f; DistanceFogFinish = 256.0f; DistanceFogDensity = 0.008f; DistanceFogColor = Color (0.55f, 0.57f, 0.62f, 0.7f)
          SsvfIntensity = 0.7f
          AerialPerspectiveDistanceScalar = 2.0f
          Wetness = 1.0f; SnowCover = 0.0f
          LightningFrequency = 6.0f; LightningBrightness = 40.0f; LightningDistance = v2 200.0f 2000.0f
          SkyBoxAmbientColor = Color (0.6f, 0.63f, 0.68f, 1.0f); SkyBoxAmbientBrightness = 0.2f; SkyBoxColor = Color (0.55f, 0.57f, 0.62f, 1.0f); SkyBoxBrightness = 0.3f }

    /// Steady snowfall under heavy cloud.
    static member val snow =
        { CloudCoverage = 0.5f; CloudAltitudeBottom = 900.0f; CloudAltitudeTop = 3000.0f; CloudDensity = 0.032f; CloudDiffusion = 0.6f; CloudEvolution = 0.3f
          WindVelocity = v2 4.0f 2.0f; WindStrength = 0.2f
          WaveHeight = 0.35f; WaveChoppiness = 0.3f; ShorePeriod = GameTime.ofSeconds 8.0
          Rain = 0.0f; RainWidth = 0.012f; Snow = 0.5f; SnowSize = 0.03f
          FoggingVariance = 0.5f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.3f; FoggingThickness = 250.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 16.0f; DistanceFogFinish = 384.0f; DistanceFogDensity = 0.005f; DistanceFogColor = Color (0.8f, 0.82f, 0.86f, 0.5f)
          SsvfIntensity = 0.6f
          AerialPerspectiveDistanceScalar = 1.75f
          Wetness = 0.0f; SnowCover = 1.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.88f, 0.9f, 0.94f, 1.0f); SkyBoxAmbientBrightness = 0.42f; SkyBoxColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxBrightness = 0.7f }

    /// Heavy snowfall driven by high winds.
    static member val blizzard =
        { CloudCoverage = 0.7f; CloudAltitudeBottom = 600.0f; CloudAltitudeTop = 5500.0f; CloudDensity = 0.045f; CloudDiffusion = 1.0f; CloudEvolution = 0.8f
          WindVelocity = v2 18.0f 9.0f; WindStrength = 0.9f
          WaveHeight = 2.5f; WaveChoppiness = 0.8f; ShorePeriod = GameTime.ofSeconds 11.0
          Rain = 0.0f; RainWidth = 0.012f; Snow = 1.0f; SnowSize = 0.018f
          FoggingVariance = 1.0f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 1.2f; FoggingThickness = 400.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 2.0f; DistanceFogFinish = 48.0f; DistanceFogDensity = 0.04f; DistanceFogColor = Color (0.8f, 0.82f, 0.86f, 0.9f)
          SsvfIntensity = 0.8f
          AerialPerspectiveDistanceScalar = 3.0f
          Wetness = 0.0f; SnowCover = 1.0f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.85f, 0.87f, 0.9f, 1.0f); SkyBoxAmbientBrightness = 0.35f; SkyBoxColor = Color (0.8f, 0.82f, 0.86f, 1.0f); SkyBoxBrightness = 0.55f }

    /// Steady rain and snow together as sleet under heavy cloud, leaving surfaces soaked under thin patches of slush.
    static member val sleet =
        { CloudCoverage = 0.5f; CloudAltitudeBottom = 900.0f; CloudAltitudeTop = 3200.0f; CloudDensity = 0.032f; CloudDiffusion = 0.7f; CloudEvolution = 0.4f
          WindVelocity = v2 3.0f 1.5f; WindStrength = 0.3f
          WaveHeight = 0.3f; WaveChoppiness = 0.35f; ShorePeriod = GameTime.ofSeconds 8.0
          Rain = 0.5f; RainWidth = 0.01f; Snow = 0.5f; SnowSize = 0.018f
          FoggingVariance = 0.5f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 0.5f; FoggingThickness = 250.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 20.0f; DistanceFogFinish = 448.0f; DistanceFogDensity = 0.0045f; DistanceFogColor = Color (0.7f, 0.72f, 0.76f, 0.5f)
          SsvfIntensity = 0.7f
          AerialPerspectiveDistanceScalar = 1.75f
          Wetness = 1.0f; SnowCover = 0.333f
          LightningFrequency = 0.0f; LightningBrightness = 30.0f; LightningDistance = v2 400.0f 3000.0f
          SkyBoxAmbientColor = Color (0.82f, 0.84f, 0.88f, 1.0f); SkyBoxAmbientBrightness = 0.36f; SkyBoxColor = Color (0.77f, 0.79f, 0.83f, 1.0f); SkyBoxBrightness = 0.6f }

    /// Heavy rain and snow together as sleet, driven by high winds, leaving surfaces soaked under patchy slush.
    static member val sleetStorm =
        { CloudCoverage = 0.7f; CloudAltitudeBottom = 700.0f; CloudAltitudeTop = 7000.0f; CloudDensity = 0.048f; CloudDiffusion = 1.0f; CloudEvolution = 0.9f
          WindVelocity = v2 14.0f 7.0f; WindStrength = 0.8f
          WaveHeight = 2.0f; WaveChoppiness = 0.8f; ShorePeriod = GameTime.ofSeconds 10.5
          Rain = 1.0f; RainWidth = 0.014f; Snow = 1.0f; SnowSize = 0.015f
          FoggingVariance = 1.0f; FoggingVarianceScale = 48.0f; FoggingVarianceEvolution = 1.0f; FoggingThickness = 300.0f
          DistanceFogType = ExponentialSquaredFog; DistanceFogStart = 6.0f; DistanceFogFinish = 128.0f; DistanceFogDensity = 0.016f; DistanceFogColor = Color (0.68f, 0.7f, 0.74f, 0.8f)
          SsvfIntensity = 0.9f
          AerialPerspectiveDistanceScalar = 2.25f
          Wetness = 1.0f; SnowCover = 0.5f
          LightningFrequency = 1.0f; LightningBrightness = 35.0f; LightningDistance = v2 300.0f 2500.0f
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
      LightningStrikeStrokes : LightningStroke array } // its return strokes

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
      PreUpdateEntitiesTimer : Stopwatch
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
      PostUpdateEntitiesTimer : Stopwatch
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
      GcStallMaxes : single array
      mutable GcStallFrameCount : int64 }

    /// Make timers.
    static member make () =
        { InputTimer = Stopwatch ()
          PhysicsTimer = Stopwatch ()
          PreUpdateTimer = Stopwatch ()
          PreUpdateGatherTimer = Stopwatch ()
          PreUpdateGameTimer = Stopwatch ()
          PreUpdateScreensTimer = Stopwatch ()
          PreUpdateGroupsTimer = Stopwatch ()
          PreUpdateEntitiesTimer = Stopwatch ()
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
          PostUpdateEntitiesTimer = Stopwatch ()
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
          GcStallMaxes = Array.zeroCreate Constants.Runtime.GcStallHistoryLength
          GcStallFrameCount = 0L }

/// Measures the main thread's GC stalls - the runtime's stop-the-world execution engine suspensions for garbage
/// collection - as each frame's longest stall in milliseconds, into Timers.GcStallMaxes indexed by frame count modulo
/// its length. Frames are contiguous, each starting where the last ended, and a stall counts the whole of its busy
/// time (all but that spent frame pacing), attributed to the frame it overlaps the most even when it spans several.
/// Suspensions are reported by the runtime's events on another thread, a few milliseconds or more late, so a recent
/// frame's stall can grow as they arrive.
/// Their timestamps are of the runtime's event clock, which is offset from Stopwatch by its session's coarse start
/// time, so that offset is calibrated by timing forced collections.
[<RequireQualifiedAccess>]
module GcStallProfiler =

    let private HistoryLength = Constants.Runtime.GcStallHistoryLength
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
        for _ in 0 .. dec Constants.Runtime.GcStallCalibrations do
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
                Log.warn "GC stall clock calibration was inconsistent; GC stalls may be misattributed to frames."
            OffsetOpt <- ValueSome ((offsetMin + offsetMax) * 0.5)

    let private attributeSuspensions (timers : Timers) =

        // attribute each suspension to the frame it overlaps most once the latest frame has ended after it
        let frameCount = timers.GcStallFrameCount
        let frameIndexOldest = max 0L (frameCount - int64 HistoryLength)
        let frameEndLatest = FrameEnds[int ((frameCount - 1L) % int64 HistoryLength)]
        let mutable i = 0
        while i < SuspensionsUnattributed.Count do
            let struct (start, end') = SuspensionsUnattributed[i]
            if end' <= frameEndLatest then

                // total the suspension's busy time across the frames it overlaps, finding the one it overlaps most
                let mutable frameIndex = dec frameCount
                let mutable overlapTotal = 0.0
                let mutable overlapMost = 0.0
                let mutable slotMost = -1
                while frameIndex >= frameIndexOldest && FrameEnds[int (frameIndex % int64 HistoryLength)] > start do
                    let slot = int (frameIndex % int64 HistoryLength)
                    let overlap =
                        getOverlap start end' FrameStarts[slot] FrameIdleStarts[slot] +
                        getOverlap start end' FrameIdleEnds[slot] FrameEnds[slot]
                    overlapTotal <- overlapTotal + overlap
                    if overlap > overlapMost then
                        overlapMost <- overlap
                        slotMost <- slot
                    frameIndex <- dec frameIndex

                // attribute the suspension's whole busy time to that frame
                if slotMost >= 0 then
                    timers.GcStallMaxes[slotMost] <- max timers.GcStallMaxes[slotMost] (single overlapTotal)

                // be done with the suspension
                SuspensionsUnattributed[i] <- SuspensionsUnattributed[dec SuspensionsUnattributed.Count]
                SuspensionsUnattributed.RemoveAt (dec SuspensionsUnattributed.Count)
            else i <- inc i

    /// Mark the end of a frame, just after its frame timer has stopped, attributing to the frames in history the
    /// suspensions reported so far.
    let endFrame (timers : Timers) =

        // record frame, starting it where the last frame ended so that no time between frames goes unattributed
        let frameEnd = getStopwatchMs ()
        let slot = int (timers.GcStallFrameCount % int64 HistoryLength)
        FrameStarts[slot] <-
            if timers.GcStallFrameCount > 0L
            then FrameEnds[int ((timers.GcStallFrameCount - 1L) % int64 HistoryLength)]
            else frameEnd - timers.FrameTimer.Elapsed.TotalMilliseconds
        FrameIdleStarts[slot] <- match IdleStartOpt with ValueSome idleStart -> idleStart | ValueNone -> frameEnd
        FrameIdleEnds[slot] <- match IdleEndOpt with ValueSome idleEnd -> idleEnd | ValueNone -> frameEnd
        FrameEnds[slot] <- frameEnd
        timers.GcStallMaxes[slot] <- 0.0f
        timers.GcStallFrameCount <- inc timers.GcStallFrameCount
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
        | DynamicFrameRate _ -> TickTime (getTickDelta state)
        | StaticFrameRate _ -> UpdateTime (getUpdateDelta state)

    let internal getUnscaledTime state =
        match Constants.GameTime.DesiredFrameRate with
        | DynamicFrameRate _ -> TickTime (getTickTime state)
        | StaticFrameRate _ -> UpdateTime (getUpdateTime state)

    let internal getScaledDelta (state : 'w AmbientState) =
        let units = if state.TimeAdvancing then state.ScaledDeltaUnits else 0L
        match Constants.GameTime.DesiredFrameRate with
        | DynamicFrameRate _ -> TickTime units
        | StaticFrameRate _ -> UpdateTime units

    let internal getScaledTime (state : 'w AmbientState) =
        match Constants.GameTime.DesiredFrameRate with
        | DynamicFrameRate _ -> TickTime state.ScaledTimeUnits
        | StaticFrameRate _ -> UpdateTime state.ScaledTimeUnits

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
            | DynamicFrameRate _ -> tickDelta
            | StaticFrameRate _ -> updateDelta
        let scaledDeltaUnitsMax =
            match Constants.GameTime.DesiredFrameRate with
            | DynamicFrameRate _ -> double Constants.Engine.TickDeltaMax
            | StaticFrameRate frameRate -> double Constants.Engine.TickDeltaMax / double Stopwatch.Frequency * double frameRate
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

    let internal restoreTasklets (tasklets : OMap<Simulant, 'w Tasklet UList>) (state : 'w AmbientState) =
        let tasklets =
            OMap.fold (fun (tasklets : OMap<Simulant, 'w Tasklet UList>) simulant taskletsAdded ->
                match tasklets.TryGetValue simulant with
                | (true, taskletList) -> OMap.add simulant (UList.addMany taskletsAdded taskletList) tasklets
                | (false, _) -> OMap.add simulant taskletsAdded tasklets)
                tasklets
                state.Tasklets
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

    let internal trySetMousePosition (position : Vector2) state =
        match Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt) with
        | Some window -> MouseState.setPositionSdl window position
        | None -> ()

    let internal simulateMouseButtonChange mouseButton down state =
        let windowOpt = Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt)
        SdlEvents.pushMouseButtonChange windowOpt mouseButton down

    let internal simulateMouseScroll travel state =
        let windowOpt = Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt)
        SdlEvents.pushMouseScroll windowOpt travel

    let internal simulateKeyboardKeyChange key down state =
        let windowOpt = Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt)
        SdlEvents.pushKeyboardKeyChange windowOpt key down

    let internal simulateTextInput text state =
        let windowOpt = Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt)
        SdlEvents.pushTextInput windowOpt text

    let internal releaseSimulatedInput state =
        let windowOpt = Option.flatten (Option.map SdlDeps.getWindowOpt state.SdlDepsOpt)
        SdlEvents.pushSimulatedReleases windowOpt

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
          KeyValueStore = SUMap.makeEmpty StringComparer.Ordinal config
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
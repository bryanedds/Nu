// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Constants
open System
open System.Collections.Frozen
open System.Configuration
open System.Diagnostics
open System.Numerics
open Prime
open Nu

[<RequireQualifiedAccess>]
module Runtime =

    let [<Uniform>] mutable GcDebug = match ConfigurationManager.AppSettings["GcDebug"] with null -> false | value -> scvalue value
    let [<Literal>] GcStallHistoryLength = 1024 // frames of history kept so late suspensions land in theirs
    let [<Literal>] GcStallCalibrations = 4 // forced gen 0 collections timing the event clock against Stopwatch

[<RequireQualifiedAccess>]
module Assimp =

    let [<Literal>] PostProcessSteps =
        Assimp.PostProcessSteps.Triangulate |||
        Assimp.PostProcessSteps.GlobalScale |||
        Assimp.PostProcessSteps.CalculateTangentSpace |||
        Assimp.PostProcessSteps.JoinIdenticalVertices
    let [<Literal>] RawPropertyPrefix = "$raw."
    let [<Literal>] RenderStylePropertyName = RawPropertyPrefix + "RenderStyle"
    let [<Literal>] PresencePropertyName = RawPropertyPrefix + "Presence"
    let [<Literal>] IgnoreLightMapsPropertyName = RawPropertyPrefix + "IgnoreLightMaps"
    let [<Literal>] AnisotropyPropertyName = RawPropertyPrefix + "Anisotropy"
    let [<Literal>] OpaqueDistancePropertyName = RawPropertyPrefix + "OpaqueDistance"
    let [<Literal>] FinenessOffsetPropertyName = RawPropertyPrefix + "FinenessOffset"
    let [<Literal>] ScatterTypePropertyName = RawPropertyPrefix + "ScatterType"
    let [<Literal>] SpecularScalarPropertyName = RawPropertyPrefix + "SpecularScalar"
    let [<Literal>] SubsurfaceCutoffPropertyName = RawPropertyPrefix + "SubsurfaceCutoff"
    let [<Literal>] SubsurfaceCutoffMarginPropertyName = RawPropertyPrefix + "SubsurfaceCutoffMargin"
    let [<Literal>] RefractiveIndexPropertyName = RawPropertyPrefix + "RefractiveIndex"
    let [<Literal>] ClearCoatPropertyName = RawPropertyPrefix + "ClearCoat"
    let [<Literal>] ClearCoatRoughnessPropertyName = RawPropertyPrefix + "ClearCoatRoughness"
    let [<Literal>] UserDefinedSettingPropertyName = RawPropertyPrefix + "UserDefinedSetting"
    let [<Literal>] CullModePropertyName = RawPropertyPrefix + "CullMode"
    let [<Literal>] ClippedPropertyName = RawPropertyPrefix + "Clipped"
    let [<Literal>] DepthTestPropertyName = RawPropertyPrefix + "DepthTest"
    let [<Literal>] DepthWritePropertyName = RawPropertyPrefix + "DepthWrite"
    let [<Literal>] BlendPropertyName = RawPropertyPrefix + "Blend"
    let [<Literal>] PipelineNamePropertyName = RawPropertyPrefix + "PipelineName"
    let [<Literal>] NavShapePropertyName = RawPropertyPrefix + "NavShape"

[<RequireQualifiedAccess>]
module Vulkan =

    let [<Uniform>] FramesInFlight = match ConfigurationManager.AppSettings["FramesInFlight"] with null -> 2 | value -> max 1 (scvalue value)
    let [<Uniform>] MoltenVk = OperatingSystem.IsIOS () || match ConfigurationManager.AppSettings["MoltenVk"] with null -> true | value -> scvalue value // NOTE: setting this to false uses KosmicKrisp on macOS, but FPS of Metrics project drops from 50 to 2.
    let [<Literal>] RenderCommandBufferCountDefault = 32
    let [<Literal>] DescriptorSetCountDefault = 32
    let [<Literal>] SwapchainImageMax = 32 // NOTE: assuming this is a conservative maximum of the number of swapchain images available.
    let [<Literal>] RenderTimestampCountMax = 4096

[<RequireQualifiedAccess>]
module ImGui =

    let [<Uniform>] mutable ImGuiFontSize = match ConfigurationManager.AppSettings["ImGuiFontSize"] with null -> 13.0f | value -> scvalue value
    let [<Literal>] LabelWidthEms = 17.0f // how many font heights property labels take, left of their values.
    let [<Literal>] LabelWidthMinEms = 7.0f // how many font heights a nested label keeps, pushing its value right.
    let [<Literal>] ValueWidthMinEms = 11.0f // how many font heights values keep, narrowing labels in narrow windows.

[<RequireQualifiedAccess>]
module Engine =

    let [<Literal>] ExitCodeSuccess = 0
    let [<Literal>] ExitCodeFailure = 1
    let [<Literal>] TargetFramework = "net11.0"
    let [<Uniform>] mutable Meter2d = match ConfigurationManager.AppSettings["Meter2d"] with null -> 32.0f | value -> scvalue value
    let [<Uniform>] mutable RunSynchronously = match ConfigurationManager.AppSettings["RunSynchronously"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable TickDeltaAveraging = match ConfigurationManager.AppSettings["TickDeltaAveraging"] with null -> false | value -> scvalue value
    let [<Uniform>] TickDeltaMax = 1.0 / 10.0 * double Stopwatch.Frequency |> int64
    let [<Uniform>] QuadtreeElementMagnitudeMax = 1000.0f // if volume is too big, will wreck quadtree performance
    let [<Uniform>] OctreeElementMagnitudeMax = 100.0f // if volume is too big, will wreck octree performance
    let [<Literal>] GameSortPriority = Single.MaxValue
    let [<Uniform>] ScreenSortPriority = GameSortPriority * 0.5f
    let [<Uniform>] GroupSortPriority = ScreenSortPriority * 0.5f
    let [<Uniform>] EntitySortPriority = GroupSortPriority * 0.5f
    let [<Literal>] NamePropertyName = "Name"
    let [<Literal>] SurnamesPropertyName = "Surnames"
    let [<Literal>] GameName = "Game"
    let [<Literal>] DispatcherPropertyName = "Dispatcher"
    let [<Literal>] PropertiesPropertyName = "Properties"
    let [<Literal>] RequiredDispatcherPropertyName = "RequiredDispatcher"
    let [<Literal>] FacetsPropertyName = "Facets"
    let [<Literal>] OverlayNameOptPropertyName = "OverlayNameOpt"
    let [<Literal>] DispatcherNamePropertyName = "DispatcherName"
    let [<Literal>] FacetNamesPropertyName = "FacetNames"
    let [<Literal>] MountOptPropertyName = "MountOpt"
    let [<Literal>] ModelPropertyName = "Model"
    let [<Literal>] TransformPropertyName = "Transform"
    let [<Literal>] BoundsPropertyName = "Bounds"
    let [<Literal>] XtensionPropertyName = "Xtension"
    let [<Literal>] BodyTypePropertyName = "BodyType"
    let [<Literal>] MotionTypePropertyName = "MotionType"
    let [<Literal>] EffectNameDefault = "Effect"
    let [<Literal>] RefinementDir = "refinement"
    let [<Uniform>] Entity2dSizeDefault = Vector3 (32.0f, 32.0f, 0.0f)
    let [<Uniform>] EntityGuiSizeDefault = Vector3 (128.0f, 32.0f, 0.0f)
    let [<Uniform>] Entity3dSizeDefault = Vector3 (1.0f, 1.0f, 1.0f)
    let [<Uniform>] EntityVuiSizeDefault = Vector3 (4.0f, 1.0f, 1.0f)
    let [<Uniform>] Particle2dSizeDefault = Vector3 (4.0f, 4.0f, 0.0f)
    let [<Uniform>] Particle3dSizeDefault = Vector3 (0.25f, 0.25f, 0.25f)
    let [<Uniform>] DecalSizeDefault = Vector3 (0.5f, 0.5f, 0.5f)
    let [<Uniform>] BodyJoint2dSizeDefault = Vector3 (16.0f, 16.0f, 0.0f)
    let [<Uniform>] BodyJoint3dSizeDefault = Vector3 (0.25f, 0.25f, 0.25f)
    let [<Literal>] ParticleShadowOffsetDefault = 0.15f
    let [<Literal>] BillboardShadowOffsetDefault = 0.6f
    let [<Uniform>] Eye3dCenterDefault = Vector3 (0.0f, 0.0f, 2.0f)
    let [<Uniform>] Eye3dFieldOfViewDefault = MathF.PI_OVER_3
    let [<Uniform>] mutable QuadnodeSize = match ConfigurationManager.AppSettings["QuadnodeSize"] with null -> 512.0f | value -> scvalue value
    let [<Uniform>] mutable QuadtreeDepth = match ConfigurationManager.AppSettings["QuadtreeDepth"] with null -> 8 | value -> scvalue value
    let [<Uniform>] QuadtreeSize = Vector2 (QuadnodeSize * single (pown 2 QuadtreeDepth))
    let [<Uniform>] mutable OctnodeSize = match ConfigurationManager.AppSettings["OctnodeSize"] with null -> 16.0f | value -> scvalue value
    let [<Uniform>] mutable OctreeDepth = match ConfigurationManager.AppSettings["OctreeDepth"] with null -> 8 | value -> scvalue value
    let [<Uniform>] OctreeSize = Vector3 (OctnodeSize * single (pown 2 OctreeDepth))
    let [<Uniform>] mutable EventTracing = match ConfigurationManager.AppSettings["EventTracing"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable EventFilter = match ConfigurationManager.AppSettings["EventFilter"] with null -> Pass | value -> scvalue value
    let [<Uniform>] EnvironmentMagnitudeThreshold = 48.0f // sqrt (32^2 + 32^2 + 16^2) = more likely an environment than a static prop
    let [<Uniform>] NonPersistentPropertyNames =
        FrozenSet.ToFrozenSet
            ([(* Simulant Properties *)
              "Dispatcher"
              "Content"
              "Protection"
              "Id"
              (* Game Properties *)
              "Eye3dFrustumInterior"
              "Eye3dFrustumExterior"
              (* Screen Properties *)
              "TransitionState"
              "Nav3d"
              (* Entity Properties *)
              "Facets"
              "Surnames"
              "RotationMatrix"
              "Angles"
              "AnglesLocal"
              "Degrees"
              "DegreesLocal"
              "AffineMatrix"
              "PerimeterUnscaled"
              "Perimeter"
              "PerimeterCenter"
              "PerimeterBottom"
              "PerimeterBottomLeft"
              "PerimeterMin"
              "PerimeterMax"
              "PerimeterCenterLocal"
              "PerimeterBottomLocal"
              "PerimeterBottomLeftLocal"
              "PerimeterMinLocal"
              "PerimeterMaxLocal"
              "Bounds"
              "Imperative"
              "PublishChangeEvents"
              "PublishPreUpdates"
              "PublishUpdates"
              "PublishPostUpdates"
              "Mounted"
              "Is2d"
              "Is3d"
              "Physical"
              "LightProbe"
              "Light"
              "Optimized"],
             StringComparer.Ordinal)
    let [<Uniform>] NonDebugViewablePropertyNames =
        FrozenSet.ToFrozenSet
            ([(* Entity Properties *)
              "PropagatedDescriptorOpt"],
             StringComparer.Ordinal)
    let [<Literal>] EngineDebug =
#if DEBUG
        true
#else
        false
#endif
    let [<Literal>] BuildName = if EngineDebug then "Debug" else "Release"

[<RequireQualifiedAccess>]
module Render =

    ///////////////////////////////////////////////////////////////////////////////////////////////////////////////////
    // Primer on Lighting Terminology in Nu -
    //
    // Light is in linear scene units, which have no absolute scale. No value is yet in a photometric unit such as lux,
    // nits, or candelas, so light values are meaningful only relative to each other.
    //
    // * Color means a light's hue and relative amount per channel, before any brightness scales it.
    //
    // * Brightness means a unitless multiplier of a color, as with lights, the sun, moon, sky, stars, lightning, and
    //   ambient light.
    //
    // * Light, as a quantity rather than an entity, means linear RGB scaled by its brightness, as one system hands it
    //   to another, such as a weather's celestial light and sky light.
    //
    // * Radiance means linear RGB light along a direction, and irradiance means linear RGB light arriving at a point or
    //   from a directional source such as the sun, both in scene units.
    //
    // * Luminance means relative luminance, the Rec.709-weighted sum (0.2126, 0.7152, 0.0722) of linear RGB, in scene
    //   units, as auto-exposure meters and bloom thresholds. Luma means a weighted sum of gamma-encoded RGB, as SMAA
    //   and the Karis averages of bloom and depth of field use.
    //
    // * Intensity means an unbounded multiplier of an effect, such as screen-space ambient occlusion or bloom.
    //
    // * Strength means a 0-1 amount of how fully an effect applies, such as auto-exposure or color grading.
    ///////////////////////////////////////////////////////////////////////////////////////////////////////////////////

    let [<Uniform>] ResourceConstrained = OperatingSystem.IsAndroid () || OperatingSystem.IsIOS () // TODO: update this as we can determine more platforms that are memory-constrained.
    let [<Literal>] IgnoreLightMapsName = "IgnoreLightMaps"
    let [<Literal>] AnisotropyName = "Anisotropy"
    let [<Literal>] OpaqueDistanceName = "OpaqueDistance"
    let [<Literal>] FinenessOffsetName = "FinenessOffset"
    let [<Literal>] ScatterTypeName = "ScatterType"
    let [<Literal>] SpecularScalarName = "SpecularScalar"
    let [<Literal>] SubsurfaceCutoffName = "SubsurfaceCutoff"
    let [<Literal>] SubsurfaceCutoffMarginName = "SubsurfaceCutoffMargin"
    let [<Literal>] RefractiveIndexName = "RefractiveIndex"
    let [<Literal>] ClearCoatName = "ClearCoat"
    let [<Literal>] ClearCoatRoughnessName = "ClearCoatRoughness"
    let [<Literal>] ClearCoatNormalName = "ClearCoatNormal"
    let [<Literal>] WindName = "Wind"
    let [<Uniform>] FacetSharedSettingNames =
        Map.ofList
            [("StaticBillboardFacet", [|ClearCoatName; ClearCoatRoughnessName|])
             ("AnimatedBillboardFacet", [|ClearCoatName; ClearCoatRoughnessName|])
             ("BasicStaticBillboardEmitterFacet", [|ClearCoatName; ClearCoatRoughnessName|])
             ("StaticModelFacet", [|ClearCoatName; ClearCoatRoughnessName|])
             ("StaticModelSurfaceFacet", [|ClearCoatName; ClearCoatRoughnessName|])
             ("AnimatedModelFacet", [|ClearCoatName; ClearCoatRoughnessName|])]
    let [<Uniform>] FacetSharedImageNames =
        Map.ofList
            [("StaticBillboardFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("AnimatedBillboardFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("BasicStaticBillboardEmitterFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("StaticModelFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("StaticModelSurfaceFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("AnimatedModelFacet", [|ClearCoatName; ClearCoatRoughnessName; ClearCoatNormalName|])
             ("FoliageFacet", [|WindName|])]
    let [<Literal>] UserDefinedSettingName = "UserDefinedSetting"
    let [<Literal>] TwoSidedName = "TwoSided"
    let [<Literal>] ClippedName = "Clipped"
    let [<Literal>] PipelineNameName = "PipelineName"
    let [<Literal>] NavShapeName = "NavShape"
    let [<Uniform>] mutable RenderDebug = match ConfigurationManager.AppSettings["RenderDebug"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable RenderTiming = match ConfigurationManager.AppSettings["RenderTiming"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable RenderVsync = match ConfigurationManager.AppSettings["RenderVsync"] with null -> true | value -> scvalue value
    let [<Uniform>] mutable StubRenderer3d = match ConfigurationManager.AppSettings["StubRenderer3d"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable NearPlaneDistanceInterior = match ConfigurationManager.AppSettings["NearPlaneDistanceInterior"] with null -> 0.125f | value -> scvalue value
    let [<Uniform>] mutable FarPlaneDistanceInterior = match ConfigurationManager.AppSettings["FarPlaneDistanceInterior"] with null -> 32.0f | value -> scvalue value
    let [<Uniform>] mutable NearPlaneDistanceExterior = match ConfigurationManager.AppSettings["NearPlaneDistanceExterior"] with null -> 32.0f | value -> scvalue value
    let [<Uniform>] mutable FarPlaneDistanceExterior = match ConfigurationManager.AppSettings["FarPlaneDistanceExterior"] with null -> 16384.0f | value -> scvalue value
    let [<Uniform>] mutable NearPlaneDistanceOmnipresent = NearPlaneDistanceInterior
    let [<Uniform>] mutable FarPlaneDistanceOmnipresent = FarPlaneDistanceExterior
    let [<Uniform>] mutable DisplayVirtualResolution = match ConfigurationManager.AppSettings["DisplayVirtualResolution"] with null -> v2i 640 360 | value -> scvalue value
    let [<Uniform>] mutable SsaoResolutionDivisor = match ConfigurationManager.AppSettings["SsaoResolutionDivisor"] with null -> 1 | value -> scvalue value
    let [<Uniform>] mutable SsgiResolutionDivisor = match ConfigurationManager.AppSettings["SsgiResolutionDivisor"] with null -> 2 | value -> scvalue value
    let [<Uniform>] mutable AtmosphereCloudResolutionDivisor = match ConfigurationManager.AppSettings["AtmosphereCloudResolutionDivisor"] with null -> 2 | value -> scvalue value
    let [<Uniform>] mutable ObstructionResolution = match ConfigurationManager.AppSettings["ObstructionResolution"] with null -> 1024 | value -> scvalue value
    let [<Uniform>] mutable ObstructionSpan = match ConfigurationManager.AppSettings["ObstructionSpan"] with null -> 64.0f | value -> scvalue value
    let [<Uniform>] mutable ObstructionHeight = match ConfigurationManager.AppSettings["ObstructionHeight"] with null -> 64.0f | value -> scvalue value
    let [<Uniform>] ObstructionLead = 0.35f // portion of the obstruction span its center leads the eye by, wasting less behind it
    let [<Uniform>] WindowClearColor = Color.Zero
    let [<Uniform>] ViewportClearColor = Color.Zero // NOTE: do not change this color as the deferred lighting shader checks if position.w zero to ignore fragment.
    let [<Uniform>] AmbientClearColor = Color.One // NOTE: do not change this color as it has special meaning to the shader.
    let [<Uniform>] IrradianceClearColor = Color.One // NOTE: do not change this color as it has special meaning to the shader.
    let [<Uniform>] EnvironmentClearColor = Color.One // NOTE: do not change this color as it has special meaning to the shader.
    let [<Uniform>] SsaoClearColor = Color.One // NOTE: do not change this color as it has special meaning to the shader.
    let [<Uniform>] SsgiClearColor = Color.Zero // NOTE: do not change this color as unwritten ssgi must add no light.
    let [<Literal>] TexturePriorityDefault = 0.5f // higher priority than (supposed) default, but not maximum. this value is arrived at through experimenting with a Windows NVidia driver.
    let [<Uniform>] mutable TextureAnisotropyMax = match ConfigurationManager.AppSettings["TextureAnisotropyMax"] with null -> 16.0f | value -> scvalue value
    let [<Uniform>] mutable TextureMinimalMipmapIndex = match ConfigurationManager.AppSettings["TextureMinimalMipmapIndex"] with null -> 1 | value -> scvalue value
    let [<Uniform>] TextureBlockCompression = if OperatingSystem.IsMacOS () || OperatingSystem.IsAndroid () || OperatingSystem.IsIOS() then AstcCompression else BcCompression
    let [<Literal>] SpriteBatchSize = 128 // NOTE: remember to update SPRITE_BATCH_SIZE in shaders when changing this!
    let [<Literal>] SpriteBorderTexelScalar = 0.001f
    let [<Literal>] SpriteMessagesPrealloc = 256
    let [<Literal>] BillboardMessagesPrealloc = 256
    let [<Literal>] StaticModelMessagesPrealloc = 256
    let [<Literal>] StaticModelSurfaceMessagesPrealloc = 256
    let [<Literal>] MorphTargetsActiveMax = 8 // NOTE: update MORPH_TARGETS_ACTIVE_MAX in shaders when changing this!
    let [<Literal>] BonesMax = 128 // NOTE: remember to update BONES_MAX in shaders when changing this!
    let [<Literal>] AnimatedModelTicksPerSecondDefault = 30.0 // for animations whose files don't give their ticks per second
    let [<Literal>] AnimatedModelMessagesPrealloc = 128
    let [<Literal>] AnimatedModelSurfaceMessagesPrealloc = 128
    let [<Literal>] InstanceFieldCount = 52 // NOTE: up to 35 is reserved for engine use, 36 - 43 are shared, and 44 - 51 are user-defined.
    let [<Literal>] InstanceBatchPrealloc = 256
    let [<Literal>] TerrainLayersMax = 6
    let [<Literal>] TerrainPatchCells = 32 // cells across a terrain quadtree patch's sides (see TERRAIN_PATCH_CELLS)
    let [<Literal>] TerrainLevelRange = 128.0f // distance a terrain level reaches in cells (see TERRAIN_LEVEL_RANGE)
    let [<Literal>] BrdfResolution = 256 // NOTE: half typical resolution because we use 32-bit floats instead of 16-bit.
    let [<Literal>] BrdfSamples = 1024
    let [<Uniform>] SmaaAreaTextureResolution = v2i 160 560
    let [<Uniform>] SmaaSearchTextureResolution = v2i 64 16
    let [<Literal>] LightMapsMaxDeferred = 26 // NOTE: remember to update LIGHT_MAPS_MAX in deferred shaders when changing this!
    let [<Literal>] LightMapsMaxForward = 2 // NOTE: remember to update LIGHT_MAPS_MAX in forward shaders when changing this!
    let [<Literal>] LightMapsMaxWater = LightMapsMaxDeferred // NOTE: remember to update LIGHT_MAPS_MAX in water shaders when changing this!
    let [<Literal>] LightsMaxDeferred = 96 // NOTE: remember to update LIGHTS_MAX in deferred shaders when changing this!
    let [<Literal>] LightsMaxForward = 9 // NOTE: remember to update LIGHTS_MAX in forward shaders when changing this!
    let [<Literal>] LightsMaxWater = LightsMaxDeferred // NOTE: remember to update LIGHTS_MAX in water shaders when changing this!
    let [<Uniform>] mutable ShadowVirtualResolution = match ConfigurationManager.AppSettings["ShadowVirtualResolution"] with null -> 256 | value -> scvalue value
    let [<Uniform>] mutable ShadowDisplayScalarMax = match ConfigurationManager.AppSettings["ShadowDisplayScalarMax"] with null -> (if ResourceConstrained then 2 else 3) | value -> scvalue value
    let [<Literal>] ShadowTexturesMax = 24 // NOTE: remember to update SHADOW_TEXTURES_MAX in shaders when changing this!
    let [<Literal>] ShadowMapsMax = 24
    let [<Literal>] ShadowCascadesMax = 1 // NOTE: remember to update SHADOW_CASCADES_MAX in shaders when changing this!
    let [<Literal>] ShadowCascadeLevels = 3 // NOTE: remember to update SHADOW_CASCADE_LEVELS_SIZE in shaders when changing this!
    let [<Uniform>] mutable ShadowCascadeSplitLambda = match ConfigurationManager.AppSettings["ShadowCascadeSplitLambda"] with null -> 0.75f | value -> scvalue value // blend of logarithmic (1) and uniform (0) cascade splits
    let [<Literal>] ShadowCascadeDepthExtension = 1.0f // how far beyond each cascade toward the light, relative to the light cutoff, casters are gathered for pancaking
    let [<Literal>] ShadowCascadeRadiusSteps = 4.0f // steps per doubling that cascade radii are rounded up to
    let [<Literal>] ShadowCascadeRadiusUsageMin = 0.6f // how much of a cascade's radius must be needed for it to be kept rather than refit
    let [<Literal>] ShadowVistaLevel = ShadowCascadeLevels // face index of a cascaded light's vista shadow pass, following its cascade levels
    let [<Uniform>] mutable ShadowVistaResolution = match ConfigurationManager.AppSettings["ShadowVistaResolution"] with null -> 4096 | value -> max 512 (scvalue value)
    let [<Literal>] ShadowMatricesMax = ShadowTexturesMax + ShadowCascadesMax * ShadowCascadeLevels + ShadowCascadesMax // NOTE: remember to update SHADOW_MATRICES_MAX in shaders when changing this!
    let [<Literal>] ShadowFovMax = 2.1f // NOTE: remember to update SHADOW_FOV_MAX in shaders when changing this!
    let [<Literal>] LightMapInvalidationDistance = 128.0f
    let [<Literal>] LightMapFeedbackBrightnessMax = 0.75f // most ambient brightness with which a dynamic light map lights its own updates, below 1 so that they don't brighten one another without end
    let [<Literal>] ReflectionMapResolution = 512
    let [<Literal>] IrradianceMapCoefficients = 9 // NOTE: the spherical harmonic coefficients of bands 0 through 2, which shaders assume.
    let [<Literal>] IrradianceSampleResolution = 8 // samples along each side of each cube face from the mip of that size, each its texels' average
    let [<Literal>] IrradianceSampleResolutionUnmipped = 32 // samples along each side of each cube face of a cube map without that mip
    let [<Literal>] EnvironmentFilterResolution = 512
    let [<Literal>] EnvironmentFilterMips = 7 // NOTE: changing this requires changing the REFLECTION_LOD_MAX constants in shader code.
    let [<Uniform>] AtmosphereTransmittanceResolution = Vector2i (256, 64) // NOTE: must match the atmosphere shaders.
    let [<Uniform>] AtmosphereMultiScatteringResolution = Vector2i (32, 32) // NOTE: must match the atmosphere shaders.
    let [<Literal>] BloomSampleLevels = 6
    let [<Literal>] UserDefinedSettingCount = 8 // NOTE: to change this requires more changes across F# and shaders!
    let [<Literal>] PipelineNameDefault = "Default"
    let [<Literal>] PipelineNameFoliageImpostor = "FoliageImpostor" // built-in pipeline of foliage impostors
    let [<Literal>] OcclusionCullingEnabledGlobalDefault = true
    let [<Literal>] OcclusionCullingEnabledLocalDefault = true
    let [<Uniform>] OcclusionBufferResolution = Vector2i (256, 144)
    let [<Literal>] OcclusionPixelTolerance = 0.00390625f // portion of an occlusion buffer pixel allowed for rounding
    let [<Literal>] OcclusionDepthTolerance = 0.001f // relative depth difference within which a surface isn't hidden
    let [<Literal>] OcclusionViewsMax = 16 // views culled together before rendering, any others being culled when rendered
    let [<Literal>] OcclusionHorizonDirections = 256 // directions around the eye in which a horizon of terrain is found
    let [<Literal>] OcclusionHorizonDistances = 48 // distances from the eye by which a horizon of terrain is found
    let [<Literal>] OcclusionHorizonDistanceMin = 4.0f // least of those distances
    let [<Literal>] OcclusionHorizonDistanceScalar = 1.15f // how much greater each of those distances is than the last
    let [<Literal>] OcclusionHorizonDirectionTolerance = 0.001f // portion of a direction allowed for rounding
    let [<Literal>] OcclusionHorizonSlopeTolerance = 0.0001f // slope allowed for rounding
    let [<Literal>] OcclusionHorizonEyeHeightMin = 0.25f // height an eye must be above terrain for it to occlude
    let [<Literal>] OccluderCoverageMin = 0.002f // portion of the view an occluder and each of its polygons must cover
    let [<Literal>] OccluderPolygonsDrawnMax = 1024 // polygons drawn for a view, those covering the most of it first
    let [<Literal>] OccluderPolygonsMax = 32 // polygons kept in an occluder, the largest first
    let [<Literal>] OccluderFlatnessTolerance = 0.0001f // relative distance from flat or straight allowed for rounding
    let [<Literal>] SkyBoxEnabledDefault = true
    let [<Literal>] LightMappingEnabledDefault = true
    let [<Literal>] LightCutoffMarginDefault = 0.4f
    let [<Literal>] LightShadowingEnabledDefault = true
    let [<Literal>] LightShadowSamplesDefault = 3
    let [<Literal>] LightShadowBiasDefault = 0.025f
    let [<Literal>] LightShadowSampleScalarDefault = 0.02f
    let [<Uniform>] LightShadowExponentsDefault = Vector4 (40.0f, 40.0f, 40.0f, 85.0f)
    let [<Literal>] LightShadowVistaEnabledGlobalDefault = true
    let [<Literal>] LightShadowVistaEnabledLocalDefault = true
    let [<Literal>] LightShadowRadiusDefault = 1.25f
    let [<Literal>] LightShadowDensityDefault = 12.0f
    let [<Literal>] LightMapSingletonBlendMarginDefault = 0.1f
    let [<Literal>] LightExposureDefault = 1.0f
    let [<Literal>] AutoExposureEnabledGlobalDefault = true
    let [<Literal>] AutoExposureEnabledLocalDefault = false
    let [<Literal>] AutoExposureStrengthDefault = 0.6f
    let [<Literal>] AutoExposureReferenceDefault = 0.5f
    let [<Literal>] AutoExposureCenterWeightedDefault = true
    let [<Literal>] AutoExposurePercentileMinDefault = 0.7f
    let [<Literal>] AutoExposurePercentileMaxDefault = 0.95f
    let [<Literal>] AutoExposureScalarMinDefault = 0.25f
    let [<Literal>] AutoExposureScalarMaxDefault = 4.0f
    let [<Literal>] AutoExposureLightAdaptationSpeedDefault = 10.0f
    let [<Literal>] AutoExposureDarkAdaptationSpeedDefault = 1.0f
    let [<Literal>] AutoExposureMeteringResolution = 16 // NOTE: a simple compute shader would be faster for auto-exposure, but this is probably cheap enough for now.
    let [<Uniform>] ToneMapTypeDefault = AgXToneMap
    let [<Uniform>] ToneMapSlopeDefault = v3One
    let [<Uniform>] ToneMapOffsetDefault = v3Zero
    let [<Uniform>] ToneMapPowerDefault = v3One
    let [<Literal>] ToneMapSaturationDefault = 1.0f
    let [<Literal>] ToneMapWhitePointDefault = 4.0f
    let [<Literal>] ColorGradeStrengthDefault = 0.0f
    let [<Literal>] FoggingVarianceDefault = 0.0f
    let [<Literal>] FoggingVarianceScaleDefault = 96.0f
    let [<Uniform>] FoggingVarianceOffsetDefault = v3Zero
    let [<Literal>] FoggingBaseHeightDefault = 0.0f
    let [<Literal>] FoggingThicknessDefault = 0.0f
    let [<Literal>] DistanceFogEnabledDefault = false
    let [<Uniform>] DistanceFogTypeDefault = LinearFog
    let [<Literal>] DistanceFogStartDefault = 8.0f
    let [<Literal>] DistanceFogFinishDefault = 128.0f
    let [<Literal>] DistanceFogDensityDefault = 0.01f
    let [<Uniform>] DistanceFogColorDefault = Color.Gray.WithA 0.5f
    let [<Literal>] DistanceFogObstructingDefault = false
    let [<Literal>] DecalsEnabledGlobalDefault = true
    let [<Literal>] DecalsEnabledLocalDefault = true
    let [<Literal>] SssEnabledGlobalDefault = true
    let [<Literal>] SssEnabledLocalDefault = true
    let [<Literal>] SsaoEnabledGlobalDefault = true
    let [<Literal>] SsaoEnabledLocalDefault = true
    let [<Literal>] SsaoSampleCountDefault = 12
    let [<Literal>] SsaoSampleCountMax = 128
    let [<Literal>] SsaoIntensityDefault = 1.25f
    let [<Literal>] SsaoBiasDefault = 0.01f
    let [<Literal>] SsaoRadiusDefault = 0.2f
    let [<Literal>] SsaoDistanceMaxDefault = 0.05f
    let [<Literal>] SsgiEnabledGlobalDefault = true
    let [<Literal>] SsgiEnabledLocalDefault = false
    let [<Literal>] SsgiSampleCountDefault = 4
    let [<Literal>] SsgiSampleCountMax = 32 // NOTE: remember to update SSGI_SAMPLES_MAX in shaders when changing this!
    let [<Literal>] SsgiFilterPasses = 5 // a-trous passes filtering ssgi, widest first, each halving tap spacing
    let [<Literal>] SsgiIntensityDefault = 1.0f
    let [<Literal>] SsgiStepsDefault = 16
    let [<Literal>] SsgiStepsMax = 64 // NOTE: remember to update SSGI_STEPS_MAX in shaders when changing this!
    let [<Literal>] SsgiDistanceMaxDefault = 8.0f // maximum distance a ray can travel before being discarded
    let [<Literal>] SsgiRayThicknessDefault = 0.25f // how thick surfaces are taken to be behind the depth buffer
    let [<Literal>] SsgiLuminanceMaxDefault = 1.0f // luminance past which a ray's light is capped
    let [<Literal>] SsgiTemporalDefault = true
    let [<Literal>] SsgiTemporalBlendDefault = 0.1f
    let [<Literal>] SsgiTemporalClipGammaDefault = 8.0f
    let [<Literal>] SsgiTemporalDepthTolerance = 0.05f // relative eye distance difference past which history is rejected
    let [<Literal>] SsgiTemporalCutDistance = 2.0f // eye movement in a frame past which history is discarded
    let [<Literal>] SsgiTemporalCutAngle = 0.5f // eye rotation in a frame past which history is discarded
    let [<Literal>] SsgiJitterFrames = 64 // frames over which ssgi noise repeats
    let [<Literal>] SsvfEnabledGlobalDefault = true
    let [<Literal>] SsvfEnabledLocalDefault = true
    let [<Literal>] SsvfIntensityDefault = 0.5f
    let [<Literal>] SsvfStepsDefault = 8
    let [<Literal>] SsvfAsymmetryDefault = 0.1f
    let [<Literal>] SsrlEnabledGlobalDefault = true
    let [<Literal>] SsrlEnabledLocalDefault = true
    let [<Literal>] SsrlIntensityDefault = 1.0f
    let [<Literal>] SsrlBoostDefault = 0.0f
    let [<Literal>] SsrlTemporalDefault = true
    let [<Literal>] SsrlTemporalBlendDefault = 0.1f
    let [<Literal>] SsrlDetailDefault = 0.21f
    let [<Literal>] SsrlRefinementsMaxDefault = 8
    let [<Literal>] SsrlRayThicknessDefault = 0.02f
    let [<Literal>] SsrlTowardEyeCutoffDefault = 0.9f
    let [<Literal>] SsrlDistanceCutoffDefault = 64.0f
    let [<Literal>] SsrlDistanceCutoffMarginDefault = 0.2f
    let [<Literal>] SsrlRoughnessCutoffDefault = 0.3f
    let [<Literal>] SsrlRoughnessCutoffMarginDefault = 0.3f
    let [<Literal>] SsrlSlopeCutoffDefault = 0.05f
    let [<Literal>] SsrlSlopeCutoffMarginDefault = 0.2f
    let [<Literal>] SsrlEdgeHorizontalMarginDefault = 0.05f
    let [<Literal>] SsrlEdgeVerticalMarginDefault = 0.05f
    let [<Literal>] SsrlTemporalDepthTolerance = 0.05f // relative eye distance difference past which history is rejected
    let [<Literal>] SsrlTemporalCutDistance = 2.0f // eye movement in a frame past which history is discarded
    let [<Literal>] SsrlTemporalCutAngle = 0.5f // eye rotation in a frame past which history is discarded
    let [<Literal>] SsrlJitterFrames = 64 // frames over which ssrl jitter repeats
    let [<Literal>] SsrrEnabledGlobalDefault = true
    let [<Literal>] SsrrEnabledLocalDefault = true
    let [<Literal>] SsrrIntensityDefault = 1.0f
    let [<Literal>] SsrrDetailDefault = 0.25f
    let [<Literal>] SsrrRefinementsMaxDefault = 12
    let [<Literal>] SsrrRayThicknessDefault = 0.25f
    let [<Literal>] SsrrDistanceCutoffDefault = 64.0f
    let [<Literal>] SsrrDistanceCutoffMarginDefault = 0.2f
    let [<Literal>] SsrrEdgeHorizontalMarginDefault = 0.05f
    let [<Literal>] SsrrEdgeVerticalMarginDefault = 0.05f
    let [<Literal>] BloomEnabledGlobalDefault = true
    let [<Literal>] BloomEnabledLocalDefault = true
    let [<Literal>] BloomIntensityDefault = 0.03f
    let [<Literal>] BloomThresholdDefault = 0.5f
    let [<Literal>] BloomKarisAverageEnabledDefault = true
    let [<Literal>] BloomFilterRadiusDefault = 0.004f
    let [<Literal>] DepthOfFieldEnabledGlobalDefault = true
    let [<Literal>] DepthOfFieldEnabledLocalDefault = false
    let [<Uniform>] DepthOfFieldFocalTypeDefault = StaticFocalDistance
    let [<Literal>] DepthOfFieldBlurRadiusDefault = 4.0f
    let [<Literal>] DepthOfFieldNearStrengthDefault = 2.0f
    let [<Literal>] DepthOfFieldFarStrengthDefault = 1.0f
    let [<Literal>] DepthOfFieldNearDistanceDefault = 0.0f
    let [<Literal>] DepthOfFieldFarDistanceDefault = 64.0f
    let [<Literal>] DepthOfFieldFocalDistanceDefault = 0.4f
    let [<Literal>] DepthOfFieldApertureDefault = 0.5f
    let [<Uniform>] DepthOfFieldFocalPointDefault = Vector2.Zero
    let [<Literal>] DepthOfFieldFocalRadiusDefault = 0.05f
    let [<Literal>] DepthOfFieldFocalAdaptationSpeedDefault = 5.0f
    let [<Literal>] SmaaEnabledDefault = true
    let [<Uniform>] SmaaEdgeDetectionDefault = PredicatedEdgeDetection
    let [<Literal>] SmaaThresholdDefault = 0.1f // the gamma-encoded luma contrast at which a luma edge is detected
    let [<Literal>] SmaaSearchStepsDefault = 16 // each step of a horizontal or vertical edge search covers two pixels
    let [<Literal>] SmaaSearchStepsDiagonalDefault = 8 // each step of a diagonal edge search covers one pixel
    let [<Literal>] SmaaCornerRoundingDefault = 0.25f // from 0 keeping sharp corners sharp to 1 blending them fully
    let [<Literal>] FxaaEnabledDefault = false
    let [<Literal>] FxaaSpanMaxDefault = 16.0f
    let [<Literal>] FxaaReduceMinDivisorDefault = 64.0f
    let [<Literal>] FxaaReduceMulDivisorDefault = 8.0f
    let [<Literal>] ChromaticAberrationEnabledGlobalDefault = true
    let [<Literal>] ChromaticAberrationEnabledLocalDefault = false
    let [<Uniform>] ChromaticAberrationChannelOffsetsDefault = Vector3 (0.003f, 0.002f, -0.002f)
    let [<Uniform>] ChromaticAberrationFocalPointDefault = Vector2.Zero
    let [<Literal>] AreaResolveEnabledDefault = false
    let [<Literal>] LightProbeSizeDefault = 3.0f
    let [<Literal>] LightMapCutoffDefault = 32.0f
    let [<Literal>] BrightnessDefault = 3.0f
    let [<Literal>] LightCutoffDefault = 3.0f
    let [<Uniform>] VistaBoundsDefault = Box3 (Vector3 (-256.0f), Vector3 (512.0f))
    let [<Uniform>] AttenuationLinearDefault = 1.0f / (BrightnessDefault * LightCutoffDefault)
    let [<Uniform>] AttenuationQuadraticDefault = 1.0f / (BrightnessDefault * pown LightCutoffDefault 2)
    let [<Literal>] LightOcclusionFadeStart = 0.75f // fraction of a presence limit distance where lights begin fading
    let [<Uniform>] AlbedoDefault = Color.White
    let [<Uniform>] RoughnessDefault = 1.0f
    let [<Literal>] MetallicDefault = 1.0f
    let [<Literal>] AmbientOcclusionDefault = 1.0f
    let [<Literal>] EmissionDefault = 1.0f
    let [<Literal>] IgnoreLightMapsDefault = false
    let [<Literal>] AnisotropyDefault = 0.0f
    let [<Literal>] OpaqueDistanceDefault = 100000.0f
    let [<Literal>] FinenessOffsetDefault = 0.0f
    let [<Uniform>] ScatterTypeDefault = NoScatter
    let [<Literal>] SpecularScalarDefault = 1.0f
    let [<Literal>] SubsurfaceCutoffDefault = 8.0f
    let [<Literal>] SubsurfaceCutoffMarginDefault = 0.2f
    let [<Literal>] RefractiveIndexDefault = 1.0f
    let [<Literal>] FontSizeDefault = 14.0f
    let [<Literal>] Body3dSegmentRenderMagnitudeMax = 48.0f
    let [<Literal>] Body3dSegmentRenderDistanceMax = 40.0f
    let [<Literal>] Body3dRenderDistanceMax = 32.0f
    let [<Uniform>] Body2dRenderElevation = Single.MaxValue // draws 2d bodies over everything else.

[<RequireQualifiedAccess>]
module Environment =

    let [<Literal>] PrecipitationRainFallSpeed = 9.0f
    let [<Literal>] PrecipitationSnowFallSpeed = 1.2f
    let [<Literal>] PrecipitationCeilingPortion = 0.25f // portion of cloud band above its base fading precipitation
    let [<Literal>] PrecipitationWindWrap = 80.0f // NOTE: a whole number of each volume in the shader.
    let [<Literal>] PrecipitationRainFallWrap = 400.0f // NOTE: FALL_SPEED_STEPS times RAIN_VOLUME.
    let [<Literal>] PrecipitationSnowFallWrap = 320.0f // NOTE: FALL_SPEED_STEPS times SNOW_VOLUME.
    let [<Literal>] PrecipitationSwayWrap = 62.831853f // NOTE: 20 pi, after which snow sway repeats.
    let [<Literal>] WeatherLightScalar = 0.3f // portion of the sun, moon, lightning, and lights that precipitation and fog scatter
    let [<Literal>] WeatherLightMin = 0.01f // light that precipitation and fog scatter with neither sun nor moon
    let [<Literal>] SkyBoxTwilightBegin = -0.1f // height of the sun's direction at which a sky box begins to brighten
    let [<Literal>] SkyBoxTwilightEnd = 0.1f // height of the sun's direction at which a sky box is fully bright
    let [<Literal>] SkyBoxDuskWidth = 0.3f // height of the sun's direction either side of the horizon tinting dusk
    let [<Literal>] LightElevationMin = 0.4363323f // least elevation of sun and moon lights (25 degrees)
    let [<Uniform>] PrecipitationCeilingUnreachable = Vector2 (1.0e9f, 2.0e9f) // shaders' stand-in for none
    let [<Literal>] LightningDurationSeconds = 0.6 // how long a strike flickers for
    let [<Literal>] LightningStrokesMax = 4 // most return strokes that a strike flickers with
    let [<Literal>] LightningStrokeIntervalSeconds = 0.08 // the least time between return strokes
    let [<Literal>] LightningStrokeIntervalVariance = 0.5f // portion of the interval that it may lengthen by
    let [<Literal>] LightningStrokeDecaySeconds = 0.05 // the time over which a stroke's light falls by about two thirds
    let [<Literal>] LightningStrokeStrengthMin = 0.4f // relative strength of the weakest return stroke
    let [<Literal>] LightningCeiling = 1500.0f // the height above the eye at which bolts leave a sky without clouds
    let [<Literal>] LightningGroundSearch = 4000.0f // the depth below a bolt's top searched for the ground it strikes
    let [<Literal>] LightningGroundFallback = 200.0f // the depth below the eye at which a bolt ends when it finds no ground
    let [<Literal>] LightningInstanceCount = 240 // NOTE: must match the segments and branches in Lightning.vert.
    let [<Literal>] SkyBrightnessDefault = 1.0f // scales the light that the sky scatters, its clouds included
    let [<Literal>] SunBrightnessDefault = 3.0f // lights the sky and the sun light, as bright as a light by default
    let [<Literal>] MoonBrightnessDefault = 0.025f // a full moon's, 1/120 of the sun's, so nights are dark but visible
    let [<Literal>] StarDensityDefault = 0.005f // the portion of the sky's cells that hold a star
    let [<Literal>] StarBrightnessDefault = 0.075f // faint enough that stars don't overwhelm a moonlit sky
    let [<Literal>] NightBrightnessDefault = 0.05f // portion of its brightness that a sky box keeps at night

[<RequireQualifiedAccess>]
module Audio =

    let [<Literal>] TrackPoolSize = 64
    let [<Literal>] SpeedOfSound = 343.0f // through air, as thunder travels
    let [<Uniform>] mutable MasterAudioVolumeDefault = match ConfigurationManager.AppSettings["MasterAudioVolumeDefault"] with null -> 1.0f | value -> scvalue value
    let [<Uniform>] mutable MasterSoundVolumeDefault = match ConfigurationManager.AppSettings["MasterSoundVolumeDefault"] with null -> 1.0f | value -> scvalue value
    let [<Uniform>] mutable MasterSongVolumeDefault = match ConfigurationManager.AppSettings["MasterSongVolumeDefault"] with null -> 1.0f | value -> scvalue value
    let [<Literal>] SoundVolumeDefault = 1.0f
    let [<Literal>] SongVolumeDefault = 1.0f
    let [<Literal>] FadeOutTimeSecondsDefault = 0.5
    let [<Literal>] SongResumptionSecondsMax = 90.0 // HACK: prevents songs from starting over too often due to hack in SdlAudioPlayer.playSong.
    let [<Literal>] FadeInSecondsMin = 0.1 // NOTE: Mix_FadeInMusicPos seems to sometimes cause audio 'popping' when starting a song, so a minimum fade is used instead.

[<RequireQualifiedAccess>]
module Physics =

    let [<Uniform>] GravityDefault = Vector3 (0.0f, -9.80665f, 0.0f)
    let [<Literal>] FrictionDefault = 0.5f
    let [<Literal>] AngularDampingDefault = 0.2f
    let [<Literal>] CollisionWildcard = "*"
    let [<Literal>] Collision2dLinearSlop = 0.005f // Box2D default in meters; the package constant is internal.
    let [<Uniform>] mutable Collision2dSteps = match ConfigurationManager.AppSettings["Collision2dSteps"] with null -> 4 | value -> scvalue value
    let [<Uniform>] mutable Collision2dFrameCompensation = match ConfigurationManager.AppSettings["Collision2dFrameCompensation"] with null -> false | value -> scvalue value
    let [<Uniform>] mutable Collision3dBodiesMax = match ConfigurationManager.AppSettings["Collision3dBodiesMax"] with null -> 131072 | value -> scvalue value
    let [<Uniform>] mutable Collision3dBodyPairsMax = match ConfigurationManager.AppSettings["Collision3dBodyPairsMax"] with null -> 65536 | value -> scvalue value
    let [<Uniform>] mutable Collision3dContactConstraintsMax = match ConfigurationManager.AppSettings["Collision3dContactConstraintsMax"] with null -> 32768 | value -> scvalue value
    let [<Uniform>] mutable Collision3dSteps = match ConfigurationManager.AppSettings["Collision3dSteps"] with null -> 1 | value -> scvalue value
    let [<Uniform>] mutable Collision3dThreads = match ConfigurationManager.AppSettings["Collision3dThreads"] with null -> max 1 (Environment.ProcessorCount / 2) | value -> scvalue value
    let [<Uniform>] mutable Collision3dBarriersMax = match ConfigurationManager.AppSettings["Collision3dBarriersMax"] with null -> 8 | value -> scvalue value
    let [<Uniform>] mutable Collision3dJobsMax = match ConfigurationManager.AppSettings["Collision3dJobsMax"] with null -> 2048 | value -> scvalue value
    let [<Uniform>] mutable Collision3dBodyUnoptimizedCreationMax = 128 * 3 // NOTE: related to https://github.com/jrouwe/JoltPhysics/issues/1520#issuecomment-2667060129
    let [<Uniform>] mutable GroundAngleMax = match ConfigurationManager.AppSettings["GroundAngleMax"] with null -> MathF.PI_OVER_4 | value -> scvalue value
    let [<Uniform>] internal BroadPhaseLayerNonMoving = byte 0
    let [<Uniform>] internal BroadPhaseLayerMoving = byte 1
    let [<Uniform>] internal ObjectLayerNonMoving = JoltPhysicsSharp.ObjectLayer 0u
    let [<Uniform>] internal ObjectLayerMoving = JoltPhysicsSharp.ObjectLayer 1u
    let [<Uniform>] internal ObjectLayerDisabled = JoltPhysicsSharp.ObjectLayer 2u
    let [<Literal>] internal InternalIndex = -1
    let [<Uniform>] BodyPropertyAffectingPropertyNames =
        FrozenSet.ToFrozenSet
            (["Scale"
              "Offset"
              "Size"
              "BodyEnabled"
              "BodyFrozen"
              "BodyType"
              "BodyShape"
              "SleepingAllowed"
              "Friction"
              "Restitution"
              "LinearDamping"
              "AngularDamping"
              "AngularFactor"
              "KinematicPushLimitOpt"
              "Substance"
              "Gravity"
              "CharacterProperties"
              "VehicleProperties"
              "CollisionDetection"
              "CollisionGroup"
              "CollisionCategories"
              "CollisionMask"
              "Sensor"],
             StringComparer.Ordinal)

[<RequireQualifiedAccess>]
module Nav =
    
    let [<Literal>] Mesh3dRenderAlpha = 0.35f // the opacity of a nav mesh's triangles as they're rendered.
    let [<Literal>] Mesh3dBorderRenderAlpha = 0.85f // the opacity of a nav mesh's borders as they're rendered.
    let [<Literal>] Mesh3dBorderRenderWidth = 2.0f // the width in pixels of a nav mesh's borders as they're rendered.
    let [<Literal>] ObstacleDistanceMax = 8.0f // how far away obstacles and nav mesh edges are avoided from.
    let [<Literal>] ObstacleCrowdDistanceMax = 16.0f // how far away obstacles are considered as part of a crowd that's in the way.
    let [<Literal>] ObstaclesMax = 8 // the most obstacles avoided at once, being those nearest.
    let [<Literal>] ObstacleEdgesMax = 8 // the most nav mesh edges avoided at once.
    let [<Literal>] ObstacleContactDistance = 0.25f // how near to an obstacle counts as being up against it.
    let [<Literal>] ObstacleStoppingScalar = 0.1f // the scalar of an agent's speed below which avoiding has it stop.
    let [<Literal>] ObstacleStartingScalar = 0.2f // the scalar of an agent's speed above which avoiding has it start from rest.
    let [<Literal>] ObstacleReactionSeconds = 0.2f // how gradually an agent eases into avoiding, keeping it from twitching.

[<RequireQualifiedAccess>]
module Lens =

    let [<Literal>] ChangeName = "Change"
    let [<Literal>] EventName = "Event"
    let [<Uniform>] ChangeNameHash = hash ChangeName
    let [<Uniform>] EventNameHash = hash EventName

[<RequireQualifiedAccess>]
module Associations =

    let [<Literal>] Symbol = "Symbol"
    let [<Literal>] Render2d = "Render2d"
    let [<Literal>] Render3d = "Render3d"
    let [<Literal>] Audio = "Audio"
    let [<Literal>] Cursor = "Cursor"

[<RequireQualifiedAccess>]
module Gui =

    let [<Uniform>] mutable SliceMarginDefault = match ConfigurationManager.AppSettings["SliceMarginDefault"] with null -> Vector2 (4.0f, 4.0f) | value -> scvalue value
    let [<Uniform>] ColorDisabledDefault = Color (0.75f, 0.75f, 0.75f, 0.75f)
    let [<Literal>] TextShiftDefault = 0.5f
    let [<Uniform>] LayoutPropertyAffectingPropertyNames =
        FrozenSet.ToFrozenSet
            (["Size"
              "Perimeter"
              "Layout"
              "LayoutMargin"
              "LayoutOrder"],
             StringComparer.Ordinal)

[<RequireQualifiedAccess>]
module TileMap =

    let [<Literal>] AnimationPropertyName = "A"
    let [<Literal>] CollisionPropertyName = "C"
    let [<Literal>] ElevationPropertyName = "E"
    let [<Literal>] InfoPropertyName = "I"

[<RequireQualifiedAccess>]
module Particles =

    let [<Literal>] RestitutionDefault = 0.9f

[<RequireQualifiedAccess>]
module Foliage =

    let [<Literal>] WindCycle = 60.0f // seconds after which wind motion repeats, keeping its phase precise
    let [<Literal>] GustTileSize = 24.0f // meters per gust noise tile (must match GUST_SCALE in foliage shaders)
    let [<Literal>] LodBand = 0.2f // fraction of a level over which it cross-fades (must match LOD_BAND in foliage shaders)
    let LodStartScalar = MathF.Pow (2.0f, -1.0f - LodBand) // multiple of a level's end distance at which it begins
    let [<Literal>] VariationResolution = 128
    let [<Literal>] VariationPeriod = 8 // noise lattice cells across the variation texture
    let [<Literal>] VariationOctaveRatio = 2.37f // non-integer so that the two octaves don't repeat together
    let [<Literal>] LodsMax = 10 // levels of detail a foliage model can have, the coarser named by suffixes +1 to +9
    let [<Literal>] AlbedoAlphaMin = 0.3f // albedo alpha below which foliage clips (must match ALBEDO_ALPHA_MIN in shaders)
    let [<Literal>] ImpostorFrames = 8 // frames along each side of an impostor's octahedral atlas
    let [<Literal>] ImpostorFrameResolution = 256 // texels along each side of an impostor frame
    let [<Literal>] ImpostorSupersampling = 2 // samples along each side of an impostor texel when baking
    let [<Literal>] ImpostorSpreadRings = 16 // rings of texels an impostor frame's colors spread past its edges

[<RequireQualifiedAccess>]
module Water =

    let [<Literal>] WaveCycle = 256.0f // seconds over which waves repeat, keeping their phase precise (see WAVE_CYCLE)
    let [<Literal>] GridCellSize = 0.5f // edge length of the cells of the water grid's finest level
    let [<Literal>] GridPatchCells = 16 // cells across each side of the patches that tile the water grid's levels
    let [<Literal>] GridLevelRange = 96.0f // distance each water grid level reaches in its cells (see GRID_LEVEL_RANGE)
    let [<Literal>] GridExtent = 16384.0f // least distance from the eye that the water grid reaches
    let [<Literal>] GridCullMargin = 1.0f // least distance that waves may displace water from its patch
    let [<Literal>] GridCullMarginPerWaveHeight = 3.0f // growth of that distance per meter of wave height
    let [<Literal>] ShoreMapResolution = 1024 // texels across each side of a shore map
    let [<Literal>] ShoreDeepDepth = 20.0f // depth beyond which the shore doesn't slow waves (see SHORE_DEEP_DEPTH)
    let [<Literal>] ShoreShallowDepthMin = 0.25f // least depth that shore maps time waves over, keeping them moving
    let [<Literal>] ShoreFacingSecondsMin = 2.0f // seconds from shore within which waves fully turn to face it
    let [<Literal>] ShoreFacingSecondsMax = 10.0f // seconds from shore beyond which waves don't yet turn to face it
    let [<Literal>] ShoreFacingLandHeight = 3.0f // greatest height of land that takes part in evening waves out
    let [<Literal>] ShoreFacingDistance = 16.0f // distance along shore over which waves are evened to land together
    let [<Literal>] ShorePeriodSecondsMin = 4.0 // least seconds between the waves that come ashore

[<RequireQualifiedAccess>]
module Effects =

    let [<Literal>] EffectHistoryMaxSecondsDefault = 1.0 // how far back an effect's history goes

[<RequireQualifiedAccess>]
module Paths =

    let [<Literal>] LogFilePath = "Log.txt"
    let [<Literal>] ImGuiShaderFilePath = "Assets/Default/ImGui"
    let [<Literal>] SpriteSingletonShaderFilePath = "Assets/Default/SpriteSingleton"
    let [<Literal>] SpriteBatchShaderFilePath = "Assets/Default/SpriteBatch"
    let [<Literal>] ContourShaderFilePath = "Assets/Default/Contour"
    let [<Literal>] Segment2dShaderFilePath = "Assets/Default/Segment2d"
    let [<Literal>] Triangle2dShaderFilePath = "Assets/Default/Triangle2d"
    let [<Literal>] SkyBoxShaderFilePath = "Assets/Default/SkyBox"
    let [<Literal>] AtmosphereTransmittanceShaderFilePath = "Assets/Default/AtmosphereTransmittance"
    let [<Literal>] AtmosphereMultiScatteringShaderFilePath = "Assets/Default/AtmosphereMultiScattering"
    let [<Literal>] AtmosphereCloudsShaderFilePath = "Assets/Default/AtmosphereClouds"
    let [<Literal>] SurfaceDecalShaderFilePath = "Assets/Default/SurfaceDecal"
    let [<Literal>] PrecipitationShaderFilePath = "Assets/Default/Precipitation"
    let [<Literal>] SurfaceWeatherShaderFilePath = "Assets/Default/SurfaceWeather"
    let [<Literal>] LightningShaderFilePath = "Assets/Default/Lightning"
    let [<Literal>] Segment3dShaderFilePath = "Assets/Default/Segment3d"
    let [<Literal>] Triangle3dShaderFilePath = "Assets/Default/Triangle3d"
    let [<Literal>] IrradianceShaderFilePath = "Assets/Default/Irradiance"
    let [<Literal>] EnvironmentFilterShaderFilePath = "Assets/Default/EnvironmentFilter"
    let [<Literal>] PhysicallyBasedShadowStaticPointShaderFilePath = "Assets/Default/PhysicallyBasedShadowStaticPoint"
    let [<Literal>] PhysicallyBasedShadowStaticSpotShaderFilePath = "Assets/Default/PhysicallyBasedShadowStaticSpot"
    let [<Literal>] PhysicallyBasedShadowStaticDirectionalShaderFilePath = "Assets/Default/PhysicallyBasedShadowStaticDirectional"
    let [<Literal>] PhysicallyBasedShadowAnimatedPointShaderFilePath = "Assets/Default/PhysicallyBasedShadowAnimatedPoint"
    let [<Literal>] PhysicallyBasedShadowAnimatedSpotShaderFilePath = "Assets/Default/PhysicallyBasedShadowAnimatedSpot"
    let [<Literal>] PhysicallyBasedShadowAnimatedDirectionalShaderFilePath = "Assets/Default/PhysicallyBasedShadowAnimatedDirectional"
    let [<Literal>] PhysicallyBasedShadowTerrainPointShaderFilePath = "Assets/Default/PhysicallyBasedShadowTerrainPoint"
    let [<Literal>] PhysicallyBasedShadowTerrainSpotShaderFilePath = "Assets/Default/PhysicallyBasedShadowTerrainSpot"
    let [<Literal>] PhysicallyBasedShadowTerrainDirectionalShaderFilePath = "Assets/Default/PhysicallyBasedShadowTerrainDirectional"
    let [<Literal>] PhysicallyBasedShadowFoliagePointShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliagePoint"
    let [<Literal>] PhysicallyBasedShadowFoliageSpotShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliageSpot"
    let [<Literal>] PhysicallyBasedShadowFoliageDirectionalShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliageDirectional"
    let [<Literal>] PhysicallyBasedShadowFoliageImpostorPointShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliageImpostorPoint"
    let [<Literal>] PhysicallyBasedShadowFoliageImpostorSpotShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliageImpostorSpot"
    let [<Literal>] PhysicallyBasedShadowFoliageImpostorDirectionalShaderFilePath = "Assets/Default/PhysicallyBasedShadowFoliageImpostorDirectional"
    let [<Literal>] PhysicallyBasedDeferredStaticShaderFilePath = "Assets/Default/PhysicallyBasedDeferredStatic"
    let [<Literal>] PhysicallyBasedDeferredStaticClippedShaderFilePath = "Assets/Default/PhysicallyBasedDeferredStaticClipped"
    let [<Literal>] PhysicallyBasedDeferredAnimatedShaderFilePath = "Assets/Default/PhysicallyBasedDeferredAnimated"
    let [<Literal>] PhysicallyBasedDeferredFoliageShaderFilePath = "Assets/Default/PhysicallyBasedDeferredFoliage"
    let [<Literal>] PhysicallyBasedDeferredFoliageImpostorShaderFilePath = "Assets/Default/PhysicallyBasedDeferredFoliageImpostor"
    let [<Literal>] PhysicallyBasedDeferredTerrainShaderFilePath = "Assets/Default/PhysicallyBasedDeferredTerrain"
    let [<Literal>] PhysicallyBasedDeferredLighting3dShaderFilePath = "Assets/Default/PhysicallyBasedDeferredLighting3d"
    let [<Literal>] PhysicallyBasedDeferredFogging3dShaderFilePath = "Assets/Default/PhysicallyBasedDeferredFogging3d"
    let [<Literal>] PhysicallyBasedDeferredLightMappingShaderFilePath = "Assets/Default/PhysicallyBasedDeferredLightMapping"
    let [<Literal>] PhysicallyBasedDeferredAmbientShaderFilePath = "Assets/Default/PhysicallyBasedDeferredAmbient"
    let [<Literal>] PhysicallyBasedDeferredIrradianceShaderFilePath = "Assets/Default/PhysicallyBasedDeferredIrradiance"
    let [<Literal>] PhysicallyBasedDeferredEnvironmentFilterShaderFilePath = "Assets/Default/PhysicallyBasedDeferredEnvironmentFilter"
    let [<Literal>] PhysicallyBasedDeferredSsaoShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsao"
    let [<Literal>] PhysicallyBasedDeferredSsgiShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsgi"
    let [<Literal>] PhysicallyBasedDeferredSsgiFilterShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsgiFilter"
    let [<Literal>] PhysicallyBasedDeferredSsgiTemporalShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsgiTemporal"
    let [<Literal>] PhysicallyBasedDeferredSsrlShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsrl"
    let [<Literal>] PhysicallyBasedDeferredSsrlTemporalShaderFilePath = "Assets/Default/PhysicallyBasedDeferredSsrlTemporal"
    let [<Literal>] PhysicallyBasedDeferredColoringShaderFilePath = "Assets/Default/PhysicallyBasedDeferredColoring"
    let [<Literal>] PhysicallyBasedDeferredCompositionShaderFilePath = "Assets/Default/PhysicallyBasedDeferredComposition"
    let [<Literal>] PhysicallyBasedDeferredAtmosphereShaderFilePath = "Assets/Default/PhysicallyBasedDeferredAtmosphere"
    let [<Literal>] PhysicallyBasedDeferredUnderwaterShaderFilePath = "Assets/Default/PhysicallyBasedDeferredUnderwater"
    let [<Literal>] PhysicallyBasedForwardStaticShaderFilePath = "Assets/Default/PhysicallyBasedForwardStatic"
    let [<Literal>] PhysicallyBasedForwardAnimatedShaderFilePath = "Assets/Default/PhysicallyBasedForwardAnimated"
    let [<Literal>] PhysicallyBasedForwardWaterShaderFilePath = "Assets/Default/PhysicallyBasedForwardWater"
    let [<Literal>] FilterBox1dShaderFilePath = "Assets/Default/FilterBox1d"
    let [<Literal>] FilterGaussianEsmShaderFilePath = "Assets/Default/FilterGaussianEsm"
    let [<Literal>] FilterGaussianDofShaderFilePath = "Assets/Default/FilterGaussianDof"
    let [<Literal>] FilterBilateralDownSample4dShaderFilePath = "Assets/Default/FilterBilateralDownSample4d"
    let [<Literal>] FilterBilateralUpSample4dShaderFilePath = "Assets/Default/FilterBilateralUpSample4d"
    let [<Literal>] FilterBloomExtractShaderFilePath = "Assets/Default/FilterBloomExtract"
    let [<Literal>] FilterBloomDownSampleShaderFilePath = "Assets/Default/FilterBloomDownSample"
    let [<Literal>] FilterBloomUpSampleShaderFilePath = "Assets/Default/FilterBloomUpSample"
    let [<Literal>] FilterBloomApplyShaderFilePath = "Assets/Default/FilterBloomApply"
    let [<Literal>] FilterDepthOfFieldAdaptationShaderFilePath = "Assets/Default/FilterDepthOfFieldAdaptation"
    let [<Literal>] FilterDepthOfFieldShaderFilePath = "Assets/Default/FilterDepthOfField"
    let [<Literal>] FilterAutoExposureMeteringShaderFilePath = "Assets/Default/FilterAutoExposureMetering"
    let [<Literal>] FilterAutoExposureAdaptationShaderFilePath = "Assets/Default/FilterAutoExposureAdaptation"
    let [<Literal>] FilterToneMappingShaderFilePath = "Assets/Default/FilterToneMapping"
    let [<Literal>] FilterSmaaEdgeDetectionShaderFilePath = "Assets/Default/FilterSmaaEdgeDetection"
    let [<Literal>] FilterSmaaBlendingWeightShaderFilePath = "Assets/Default/FilterSmaaBlendingWeight"
    let [<Literal>] FilterSmaaNeighborhoodBlendingShaderFilePath = "Assets/Default/FilterSmaaNeighborhoodBlending"
    let [<Literal>] FilterFxaaShaderFilePath = "Assets/Default/FilterFxaa"
    let [<Literal>] FilterChromaticAberrationShaderFilePath = "Assets/Default/FilterChromaticAberration"
    let [<Literal>] FilterGammaCorrectionShaderFilePath = "Assets/Default/FilterGammaCorrection"
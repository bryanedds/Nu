// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Collections.Generic
open System.IO
open System.Linq
open System.Numerics
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open Vortice.Vulkan
open Prime
open Nu

[<Struct; StructLayout (LayoutKind.Explicit)>]
type GaussianEsmStruct =
    [<FieldOffset(0)>] val mutable scale : Vector2
    [<FieldOffset(8)>] val mutable radius : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type GaussianDofStruct =
    [<FieldOffset(0)>] val mutable scale : Vector2
    [<FieldOffset(8)>] val mutable radius : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type DepthOfFieldAdaptationStruct =
    [<FieldOffset(0)>] val mutable focalPoint : Vector2
    [<FieldOffset(8)>] val mutable focalRadius : single
    [<FieldOffset(12)>] val mutable aspectRatio : single
    [<FieldOffset(16)>] val mutable adaptedPreviously : int
    [<FieldOffset(20)>] val mutable focalAdaptation : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type DepthOfFieldStruct =
    [<FieldOffset(0)>] val mutable focalType : int
    [<FieldOffset(4)>] val mutable nearStrength : single
    [<FieldOffset(8)>] val mutable farStrength : single
    [<FieldOffset(12)>] val mutable nearDistance : single
    [<FieldOffset(16)>] val mutable farDistance : single
    [<FieldOffset(20)>] val mutable focalDistance : single
    [<FieldOffset(24)>] val mutable aperture : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type AutoExposureAdaptationStruct =
    [<FieldOffset(0)>] val mutable centerWeighted : int
    [<FieldOffset(4)>] val mutable aspectRatio : single
    [<FieldOffset(8)>] val mutable percentileMin : single
    [<FieldOffset(12)>] val mutable percentileMax : single
    [<FieldOffset(16)>] val mutable adaptedPreviously : int
    [<FieldOffset(20)>] val mutable lightAdaptation : single
    [<FieldOffset(24)>] val mutable darkAdaptation : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type ToneMappingStruct =
    [<FieldOffset(0)>] val mutable lightExposure : single
    [<FieldOffset(4)>] val mutable autoExposureEnabled : int
    [<FieldOffset(8)>] val mutable autoExposureStrength : single
    [<FieldOffset(12)>] val mutable autoExposureReference : single
    [<FieldOffset(16)>] val mutable autoExposureScalarMin : single
    [<FieldOffset(20)>] val mutable autoExposureScalarMax : single
    [<FieldOffset(24)>] val mutable toneMapType : int
    [<FieldOffset(32)>] val mutable toneMapSlope : Vector3
    [<FieldOffset(48)>] val mutable toneMapOffset : Vector3
    [<FieldOffset(64)>] val mutable toneMapPower : Vector3
    [<FieldOffset(76)>] val mutable toneMapSaturation : single
    [<FieldOffset(80)>] val mutable toneMapWhitePoint : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type ColorGradeStruct =
    [<FieldOffset(0)>] val mutable colorGradeStrength : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type SmaaEdgeDetectionStruct =
    [<FieldOffset(0)>] val mutable edgeDetection : int
    [<FieldOffset(4)>] val mutable threshold : single
    [<FieldOffset(8)>] val mutable texelAngle : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type SmaaBlendingWeightStruct =
    [<FieldOffset(0)>] val mutable searchSteps : int
    [<FieldOffset(4)>] val mutable searchStepsDiagonal : int
    [<FieldOffset(8)>] val mutable cornerRounding : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type FxaaStruct =
    [<FieldOffset(0)>] val mutable spanMax : single
    [<FieldOffset(4)>] val mutable reduceMinDivisor : single
    [<FieldOffset(8)>] val mutable reduceMulDivisor : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type ChromaticAberrationStruct =
    [<FieldOffset(0)>] val mutable channelOffsets : Vector3
    [<FieldOffset(16)>] val mutable focalPoint : Vector2

[<Struct; StructLayout (LayoutKind.Explicit)>]
type BloomExtractStruct =
    [<FieldOffset(0)>] val mutable threshold : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type BloomDownSampleStruct =
    [<FieldOffset(0)>] val mutable karisAverageEnabled : int
    [<FieldOffset(4)>] val mutable sampleLevel : int
    [<FieldOffset(8)>] val mutable sourceResolution : Vector2

[<Struct; StructLayout (LayoutKind.Explicit)>]
type BloomUpSampleStruct =
    [<FieldOffset(0)>] val mutable radius : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type BloomApplyStruct =
    [<FieldOffset(0)>] val mutable intensity : single

[<Struct; StructLayout (LayoutKind.Explicit, Size = 80)>]
type ShadowVertStruct =
    [<FieldOffset(0)>] val mutable viewProjection : Matrix4x4
    [<FieldOffset(64)>] val mutable eye3dCenter : Vector3 // the eye's rather than the light's, by which foliage fades

[<Struct; StructLayout (LayoutKind.Explicit, Size = 32)>]
type ShadowFragStruct =
    [<FieldOffset(0)>] val mutable eyeCenter : Vector3
    [<FieldOffset(12)>] val mutable lightShadowExponent : single
    [<FieldOffset(16)>] val mutable ditherOrigin : Vector2 // shadow map pixel of the world origin, anchoring dither

/// The morph target counts of an animated surface, laid out as the head of the animated shaders' MorphTargetsUniform.
[<Struct; StructLayout (LayoutKind.Explicit, Size = 16)>]
type MorphTargetsStruct =
    [<FieldOffset(0)>] val mutable morphTargetCount : int
    [<FieldOffset(4)>] val mutable morphTargetActiveCount : int

/// An active morph target of an animated surface, laid out as the animated shaders' MorphTargetStruct.
[<Struct; StructLayout (LayoutKind.Explicit, Size = 16)>]
type MorphTargetStruct =
    [<FieldOffset(0)>] val mutable target : int
    [<FieldOffset(4)>] val mutable weight : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type TerrainStruct =
    [<FieldOffset(0)>] val mutable layersCount : int
    [<FieldOffset(4)>] val mutable lightShadowSamples : int
    [<FieldOffset(8)>] val mutable lightShadowBias : single
    [<FieldOffset(12)>] val mutable lightShadowSampleScalar : single
    [<FieldOffset(16)>] val mutable lightShadowExponent : single
    [<FieldOffset(20)>] val mutable lightShadowDensity : single

/// How a terrain's quadtree patches morph their vertices onto the next coarser level's by their distance from the
/// origin, as in CDLOD (Strugar, 2009).
[<Struct; StructLayout (LayoutKind.Explicit)>]
type TerrainMorphStruct =
    [<FieldOffset(0)>] val mutable origin : Vector3 // where distances are measured from, the top-level eye's center
    [<FieldOffset(12)>] val mutable cellSize : single // edge length of the cells of the terrain's finest level
    [<FieldOffset(16)>] val mutable resolution : Vector2i // vertices along each side of the full-resolution grid
    [<FieldOffset(24)>] val mutable levelMax : int // coarsest level, each level doubling the last's cell size

[<Struct; StructLayout (LayoutKind.Explicit)>]
type Lighting3dStruct =
    [<FieldOffset(0)>] val mutable lightCutoffMargin : single
    [<FieldOffset(16)>] val mutable lightAmbientColor : Vector3
    [<FieldOffset(28)>] val mutable lightAmbientBrightness : single
    [<FieldOffset(32)>] val mutable lightShadowSamples : int
    [<FieldOffset(36)>] val mutable lightShadowBias : single
    [<FieldOffset(40)>] val mutable lightShadowSampleScalar : single
    [<FieldOffset(44)>] val mutable lightShadowExponent : single
    [<FieldOffset(48)>] val mutable lightShadowDensity : single
    [<FieldOffset(64)>] val mutable foggingVarianceOffset : Vector3
    [<FieldOffset(76)>] val mutable foggingVariance : single
    [<FieldOffset(80)>] val mutable foggingVarianceScale : single
    [<FieldOffset(84)>] val mutable foggingBaseHeight : single
    [<FieldOffset(88)>] val mutable foggingHeightFalloff : single
    [<FieldOffset(92)>] val mutable distanceFogEnabled : int
    [<FieldOffset(96)>] val mutable distanceFogType : int
    [<FieldOffset(100)>] val mutable distanceFogStart : single
    [<FieldOffset(104)>] val mutable distanceFogFinish : single
    [<FieldOffset(108)>] val mutable distanceFogDensity : single
    [<FieldOffset(112)>] val mutable distanceFogColor : Vector4
    [<FieldOffset(128)>] val mutable ssvfEnabled : int
    [<FieldOffset(132)>] val mutable ssvfIntensity : single
    [<FieldOffset(136)>] val mutable ssvfSteps : int
    [<FieldOffset(140)>] val mutable ssvfAsymmetry : single
    [<FieldOffset(144)>] val mutable ssrrEnabled : int
    [<FieldOffset(148)>] val mutable ssrrIntensity : single
    [<FieldOffset(152)>] val mutable ssrrDetail : single
    [<FieldOffset(156)>] val mutable ssrrRefinementsMax : int
    [<FieldOffset(160)>] val mutable ssrrRayThickness : single
    [<FieldOffset(164)>] val mutable ssrrDistanceCutoff : single
    [<FieldOffset(168)>] val mutable ssrrDistanceCutoffMargin : single
    [<FieldOffset(172)>] val mutable ssrrEdgeHorizontalMargin : single
    [<FieldOffset(176)>] val mutable ssrrEdgeVerticalMargin : single
    [<FieldOffset(180)>] val mutable ssrlEnabled : int
    [<FieldOffset(184)>] val mutable ssrlIntensity : single
    [<FieldOffset(188)>] val mutable ssrlBoost : single
    [<FieldOffset(192)>] val mutable ssrlDetail : single
    [<FieldOffset(196)>] val mutable ssrlRefinementsMax : int
    [<FieldOffset(200)>] val mutable ssrlRayThickness : single
    [<FieldOffset(204)>] val mutable ssrlTowardEyeCutoff : single
    [<FieldOffset(208)>] val mutable ssrlDistanceCutoff : single
    [<FieldOffset(212)>] val mutable ssrlDistanceCutoffMargin : single
    [<FieldOffset(216)>] val mutable ssrlRoughnessCutoff : single
    [<FieldOffset(220)>] val mutable ssrlRoughnessCutoffMargin : single
    [<FieldOffset(224)>] val mutable ssrlSlopeCutoff : single
    [<FieldOffset(228)>] val mutable ssrlSlopeCutoffMargin : single
    [<FieldOffset(232)>] val mutable ssrlEdgeHorizontalMargin : single
    [<FieldOffset(236)>] val mutable ssrlEdgeVerticalMargin : single
    [<FieldOffset(240)>] val mutable shadowNear : single
    [<FieldOffset(244)>] val mutable shadowCascadeSplitLambda : single
    [<FieldOffset(256)>] val mutable lightShadowExponents : Vector4

/// The fog obstruction's uniform values, laid out as the deferred composition shader's FogObstructionStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type FogObstructionStruct =
    [<FieldOffset(0)>] val mutable obstructionMatrix : Matrix4x4
    [<FieldOffset(64)>] val mutable obstructionDepth : single
    [<FieldOffset(68)>] val mutable obstructionEnabled : int

[<Struct; StructLayout (LayoutKind.Explicit)>]
type Lighting3d2Struct =
    [<FieldOffset(0)>] val mutable lightCutoffMargin : single
    [<FieldOffset(4)>] val mutable lightShadowSamples : int
    [<FieldOffset(8)>] val mutable lightShadowBias : single
    [<FieldOffset(12)>] val mutable lightShadowSampleScalar : single
    [<FieldOffset(16)>] val mutable lightShadowExponent : single
    [<FieldOffset(20)>] val mutable lightShadowDensity : single
    [<FieldOffset(24)>] val mutable sssEnabled : int
    [<FieldOffset(28)>] val mutable lightsCount : int
    [<FieldOffset(32)>] val mutable shadowNear : single
    [<FieldOffset(36)>] val mutable shadowCascadeSplitLambda : single
    [<FieldOffset(48)>] val mutable lightShadowExponents : Vector4

[<Struct; StructLayout (LayoutKind.Explicit, Size = 64)>]
type LightMapStruct =
    [<FieldOffset(0)>] val mutable origin : Vector3
    [<FieldOffset(16)>] val mutable min : Vector3
    [<FieldOffset(32)>] val mutable size : Vector3
    [<FieldOffset(48)>] val mutable ambientColor : Vector3
    [<FieldOffset(60)>] val mutable ambientBrightness : single

[<Struct; StructLayout (LayoutKind.Explicit)>]
type Lighting3d3Struct =
    [<FieldOffset(0)>] val mutable lightMapsCount : int
    [<FieldOffset(4)>] val mutable lightMapSingletonBlendMargin : single
    [<FieldOffset(8)>] val mutable lightsCount : int

[<Struct; StructLayout (LayoutKind.Explicit, Size = 96)>]
type Light3dStruct =
    [<FieldOffset(0)>] val mutable origin : Vector3
    [<FieldOffset(16)>] val mutable direction : Vector3
    [<FieldOffset(32)>] val mutable color : Vector3
    [<FieldOffset(44)>] val mutable brightness : single
    [<FieldOffset(48)>] val mutable attenuationLinear : single
    [<FieldOffset(52)>] val mutable attenuationQuadratic : single
    [<FieldOffset(56)>] val mutable specularity : single
    [<FieldOffset(60)>] val mutable cutoff : single
    [<FieldOffset(64)>] val mutable lightType : int
    [<FieldOffset(68)>] val mutable radius : single
    [<FieldOffset(72)>] val mutable coneInner : single
    [<FieldOffset(76)>] val mutable coneOuter : single
    [<FieldOffset(80)>] val mutable desireFog : int
    [<FieldOffset(84)>] val mutable shadowIndex : int

[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsaoStruct =
    [<FieldOffset(0)>] val mutable resolution : Vector2i
    [<FieldOffset(8)>] val mutable intensity : single
    [<FieldOffset(12)>] val mutable bias : single
    [<FieldOffset(16)>] val mutable radius : single
    [<FieldOffset(20)>] val mutable distanceMax : single
    [<FieldOffset(24)>] val mutable sampleCount : int

/// The ssgi pass's uniform values, laid out as the deferred ssgi shader's SsgiStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsgiStruct =
    [<FieldOffset(0)>] val mutable intensity : single
    [<FieldOffset(4)>] val mutable distanceMax : single
    [<FieldOffset(8)>] val mutable rayThickness : single
    [<FieldOffset(12)>] val mutable luminanceMax : single
    [<FieldOffset(16)>] val mutable sampleCount : int
    [<FieldOffset(20)>] val mutable stepCount : int
    [<FieldOffset(24)>] val mutable frameIndex : int

/// The ssgi filter pass's uniform values, laid out as the deferred ssgi filter shader's SsgiFilterStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsgiFilterStruct =
    [<FieldOffset(0)>] val mutable scale : Vector2

/// The ssgi temporal pass's uniform values, laid out as the deferred ssgi temporal shader's SsgiTemporalStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsgiTemporalStruct =
    [<FieldOffset(0)>] val mutable viewProjectionPrevious : Matrix4x4
    [<FieldOffset(64)>] val mutable eyeCenterPrevious : Vector3
    [<FieldOffset(76)>] val mutable blend : single
    [<FieldOffset(80)>] val mutable clipGamma : single
    [<FieldOffset(84)>] val mutable historyValid : int
    [<FieldOffset(88)>] val mutable depthTolerance : single

/// The ssrl pass's uniform values, laid out as the deferred ssrl shader's SsrlStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsrlStruct =
    [<FieldOffset(0)>] val mutable frameIndex : int
    [<FieldOffset(4)>] val mutable jitterEnabled : int

/// The ssrl temporal pass's uniform values, laid out as the deferred ssrl temporal shader's SsrlTemporalStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type SsrlTemporalStruct =
    [<FieldOffset(0)>] val mutable viewProjectionPrevious : Matrix4x4
    [<FieldOffset(64)>] val mutable eyeCenterPrevious : Vector3
    [<FieldOffset(76)>] val mutable blend : single
    [<FieldOffset(80)>] val mutable historyValid : int
    [<FieldOffset(84)>] val mutable depthTolerance : single
    [<FieldOffset(88)>] val mutable roughnessCutoff : single

/// The atmosphere's uniform values, laid out as the atmosphere shaders' AtmosphereStruct. Distances are in kilometers
/// and coefficients per kilometer, except for the ground's height and the distance fog's values, which are in meters
/// of scene.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type AtmosphereStruct =
    [<FieldOffset(0)>] val mutable sunDirection : Vector3
    [<FieldOffset(16)>] val mutable sunColor : Vector3
    [<FieldOffset(28)>] val mutable sunBrightness : single
    [<FieldOffset(32)>] val mutable sunAngularRadius : single
    [<FieldOffset(48)>] val mutable moonDirection : Vector3
    [<FieldOffset(60)>] val mutable moonBrightness : single
    [<FieldOffset(64)>] val mutable moonAngularRadius : single
    [<FieldOffset(68)>] val mutable skyBrightness : single
    [<FieldOffset(72)>] val mutable starBrightness : single
    [<FieldOffset(76)>] val mutable starDensity : single
    [<FieldOffset(80)>] val mutable starRotation : Matrix4x4
    [<FieldOffset(144)>] val mutable planetRadius : single
    [<FieldOffset(148)>] val mutable atmosphereRadius : single
    [<FieldOffset(152)>] val mutable groundVisible : int
    [<FieldOffset(156)>] val mutable groundAltitude : single
    [<FieldOffset(160)>] val mutable groundAlbedo : Vector3
    [<FieldOffset(172)>] val mutable groundHeight : single
    [<FieldOffset(176)>] val mutable rayleighScattering : Vector3
    [<FieldOffset(188)>] val mutable rayleighScaleHeight : single
    [<FieldOffset(192)>] val mutable mieScattering : single
    [<FieldOffset(196)>] val mutable mieAbsorption : single
    [<FieldOffset(200)>] val mutable mieScaleHeight : single
    [<FieldOffset(204)>] val mutable mieAsymmetry : single
    [<FieldOffset(208)>] val mutable ozoneAbsorption : Vector3
    [<FieldOffset(220)>] val mutable ozoneCenterAltitude : single
    [<FieldOffset(224)>] val mutable ozoneWidth : single
    [<FieldOffset(228)>] val mutable aerialPerspectiveDistanceScalar : single
    [<FieldOffset(232)>] val mutable cloudsEnabled : int
    [<FieldOffset(236)>] val mutable cloudAmbientBrightness : single
    [<FieldOffset(240)>] val mutable cloudGroundBounceBrightness : single
    [<FieldOffset(244)>] val mutable cloudCoverage : single
    [<FieldOffset(248)>] val mutable cloudDiffusion : single
    [<FieldOffset(252)>] val mutable cloudDensity : single
    [<FieldOffset(256)>] val mutable cloudScale : single
    [<FieldOffset(260)>] val mutable cloudBottom : single
    [<FieldOffset(264)>] val mutable cloudTop : single
    [<FieldOffset(272)>] val mutable cloudOffset : Vector3
    [<FieldOffset(288)>] val mutable lightningPosition : Vector3
    [<FieldOffset(304)>] val mutable lightningColor : Vector3
    [<FieldOffset(316)>] val mutable lightningBrightness : single
    [<FieldOffset(320)>] val mutable distanceFogColor : Vector4
    [<FieldOffset(336)>] val mutable distanceFogParams : Vector4
    [<FieldOffset(352)>] val mutable foggingHeight : Vector4

[<Struct; StructLayout (LayoutKind.Explicit, Size = 96)>]
type UnderwaterStruct =
    [<FieldOffset(0)>] val mutable scattering : Vector3 // the color that light scattered within the water takes on
    [<FieldOffset(12)>] val mutable waterLevel : single
    [<FieldOffset(16)>] val mutable ambientColor : Vector3
    [<FieldOffset(28)>] val mutable ambientBrightness : single
    [<FieldOffset(32)>] val mutable lightDownward : Vector3 // light from global lights, weighted by how directly it heads down
    [<FieldOffset(48)>] val mutable waveSettings : Vector4 // wave angle, height, choppiness, and phase
    [<FieldOffset(64)>] val mutable shoreWave : Vector4 // the shore wave's change of period, its periods, and its phase
    [<FieldOffset(80)>] val mutable shoreBounds : Vector4

/// A set of the physically-based attachments that a 3d pass renders to, whether from the eye or into a light map, all
/// sized for its viewport.
type PhysicallyBasedPassAttachments3d =
    { GeometryAttachments : Texture * Texture * Texture * Texture * Texture * Texture * Texture * Texture * Texture
      LightingAttachment : Texture
      LightMappingAttachment : Texture
      AmbientAttachment : Texture
      IrradianceAttachment : Texture
      EnvironmentFilterAttachment : Texture
      SsaoUnfilteredAttachment : Texture
      SsaoFilteredAttachment : Texture
      SsgiUnfilteredAttachment : Texture
      SsgiFilteredAttachment : Texture
      SsrlAttachments : Texture * Texture
      ColoringAttachments : Texture * Texture
      CompositionAttachment : Texture
      ToneMappingAttachment : Texture
      SmaaEdgeAttachment : Texture
      SmaaBlendingWeightAttachment : Texture
      ColorFull0Attachment : Texture }

/// A set of the physically-based attachments that shadows are rendered to and filtered with, sized by shadow resolution.
type PhysicallyBasedShadowAttachments3d =
    { ShadowTextureArrayAttachments : Texture * Texture
      ShadowMapArrayAttachments : Texture * Texture
      ShadowCascadeArrayAttachmentsArray : (Texture * Texture) array
      GaussianEsmAttachment : Texture
      GaussianEsmArrayAttachment : Texture }

/// A set of the physically-based attachments that are rendered to only from the eye, in addition to those of its pass.
type PhysicallyBasedEyeAttachments3d =
    { FoggingAttachment : Texture
      DownSampleColorAttachment : Texture
      DownSampleDepthAttachment : Texture
      UpSampleColorAttachment : Texture
      SsgiTemporalAttachments : (Texture * Texture) array
      SsrlTemporalAttachments : (Texture * Texture) array
      BloomExtractAttachment : Texture
      BloomSampleAttachments : Texture array
      BloomApplyAttachment : Texture
      DepthOfFieldAdaptationAttachment : Texture
      DepthOfFieldFocalDepthAttachment : Texture
      ColorHalf0Attachment : Texture
      ColorHalf1Attachment : Texture
      AutoExposureMeteringAttachment : Texture
      AutoExposureAdaptationAttachment : Texture
      AutoExposureLuminanceAttachment : Texture
      GammaCorrectionAttachment : Texture }

/// Describes a physically-based material for 3d surfaces.
type [<CustomEquality; NoComparison>] PhysicallyBasedMaterial =
    { AlbedoTexture : Texture
      RoughnessTexture : Texture
      MetallicTexture : Texture
      AmbientOcclusionTexture : Texture
      EmissionTexture : Texture
      NormalTexture : Texture
      SubdermalTexture : Texture
      FinenessTexture : Texture
      ScatterTexture : Texture
      SharedImage0Texture : Texture
      SharedImage1Texture : Texture
      SharedImage2Texture : Texture
      UserDefinedImage0Texture : Texture
      UserDefinedImage1Texture : Texture
      UserDefinedImage2Texture : Texture
      CullMode : CullMode
      Clipped : bool
      DepthTest : DepthTest
      DepthWrite : bool
      Blend : Blend
      PipelineName : string
      Names : string }

    /// The empty material.
    static member empty =
        { AlbedoTexture = Texture.EmptyTexture
          RoughnessTexture = Texture.EmptyTexture
          MetallicTexture = Texture.EmptyTexture
          AmbientOcclusionTexture = Texture.EmptyTexture
          EmissionTexture = Texture.EmptyTexture
          NormalTexture = Texture.EmptyTexture
          SubdermalTexture = Texture.EmptyTexture
          FinenessTexture = Texture.EmptyTexture
          ScatterTexture = Texture.EmptyTexture
          SharedImage0Texture = Texture.EmptyTexture
          SharedImage1Texture = Texture.EmptyTexture
          SharedImage2Texture = Texture.EmptyTexture
          UserDefinedImage0Texture = Texture.EmptyTexture
          UserDefinedImage1Texture = Texture.EmptyTexture
          UserDefinedImage2Texture = Texture.EmptyTexture
          CullMode = CullBack
          Clipped = false
          DepthTest = LessThanTest
          DepthWrite = true
          Blend = Transparent
          PipelineName = Constants.Render.PipelineNameDefault
          Names = "" }

    /// Compute hash.
    static member hash material =
        (hash material.AlbedoTexture <<<                00) ^^^
        (hash material.RoughnessTexture <<<             01) ^^^
        (hash material.MetallicTexture <<<              02) ^^^
        (hash material.AmbientOcclusionTexture <<<      03) ^^^
        (hash material.EmissionTexture <<<              04) ^^^
        (hash material.NormalTexture <<<                05) ^^^
        (hash material.SubdermalTexture <<<             06) ^^^
        (hash material.FinenessTexture <<<              07) ^^^
        (hash material.ScatterTexture <<<               08) ^^^
        (hash material.SharedImage0Texture <<<          09) ^^^
        (hash material.SharedImage1Texture <<<          10) ^^^
        (hash material.SharedImage2Texture <<<          11) ^^^
        (hash material.UserDefinedImage0Texture <<<     12) ^^^
        (hash material.UserDefinedImage1Texture <<<     13) ^^^
        (hash material.UserDefinedImage2Texture <<<     14) ^^^
        (hash material.CullMode <<<                     15) ^^^
        (hash material.Clipped <<<                      16) ^^^
        (hash material.DepthTest <<<                    17) ^^^
        (hash material.DepthWrite <<<                   18) ^^^
        (hash material.Blend <<<                        19) ^^^
        (hash material.PipelineName <<<                 20) ^^^
        (hash material.Names <<<                        21)

    /// Determing equality.
    static member equals left right =
        refEq left right || // OPTIMIZATION: first check ref equality.
        left.AlbedoTexture = right.AlbedoTexture &&
        left.RoughnessTexture = right.RoughnessTexture &&
        left.MetallicTexture = right.MetallicTexture &&
        left.AmbientOcclusionTexture = right.AmbientOcclusionTexture &&
        left.EmissionTexture = right.EmissionTexture &&
        left.NormalTexture = right.NormalTexture &&
        left.SubdermalTexture = right.SubdermalTexture &&
        left.FinenessTexture = right.FinenessTexture &&
        left.ScatterTexture = right.ScatterTexture &&
        left.SharedImage0Texture = right.SharedImage0Texture &&
        left.SharedImage1Texture = right.SharedImage1Texture &&
        left.SharedImage2Texture = right.SharedImage2Texture &&
        left.UserDefinedImage0Texture = right.UserDefinedImage0Texture &&
        left.UserDefinedImage1Texture = right.UserDefinedImage1Texture &&
        left.UserDefinedImage2Texture = right.UserDefinedImage2Texture &&
        left.CullMode = right.CullMode &&
        left.Clipped = right.Clipped &&
        left.DepthTest = right.DepthTest &&
        left.DepthWrite = right.DepthWrite &&
        left.Blend = right.Blend &&
        left.PipelineName = right.PipelineName &&
        left.Names = right.Names

    override this.GetHashCode () = 
        PhysicallyBasedMaterial.hash this

    override this.Equals that =
        match that with
        | :? PhysicallyBasedMaterial as that -> PhysicallyBasedMaterial.equals this that
        | _ -> false

/// Describes the configurable properties of a physically-based 3dmaterial for 3d surfaces.
type PhysicallyBasedMaterialProperties =
    { Albedo : Color
      Roughness : single
      Metallic : single
      AmbientOcclusion : single
      Emission : single
      IgnoreLightMaps : bool
      Anisotropy : single
      OpaqueDistance : single
      FinenessOffset : single
      ScatterType : ScatterType
      SpecularScalar : single
      SubsurfaceCutoff : single
      SubsurfaceCutoffMargin : single
      RefractiveIndex : single
      SharedSetting0 : single
      SharedSetting1 : single
      SharedSetting2 : single
      SharedSetting3 : single
      SharedSetting4 : single
      SharedSetting5 : single
      SharedSetting6 : single
      SharedSetting7 : single
      UserDefinedSetting0 : single
      UserDefinedSetting1 : single
      UserDefinedSetting2 : single
      UserDefinedSetting3 : single
      UserDefinedSetting4 : single
      UserDefinedSetting5 : single
      UserDefinedSetting6 : single
      UserDefinedSetting7 : single }

    /// The empty material properties.
    static member empty =
        { Albedo = Color.Zero
          Roughness = 0.0f
          Metallic = 0.0f
          AmbientOcclusion = 0.0f
          Emission = 0.0f
          IgnoreLightMaps = false
          Anisotropy = 0.0f
          OpaqueDistance = 0.0f
          FinenessOffset = 0.0f
          ScatterType = NoScatter
          SpecularScalar = 0.0f
          SubsurfaceCutoff = 0.0f
          SubsurfaceCutoffMargin = 0.0f
          RefractiveIndex = 0.0f
          SharedSetting0 = 0.0f
          SharedSetting1 = 0.0f
          SharedSetting2 = 0.0f
          SharedSetting3 = 0.0f
          SharedSetting4 = 0.0f
          SharedSetting5 = 0.0f
          SharedSetting6 = 0.0f
          SharedSetting7 = 0.0f
          UserDefinedSetting0 = 0.0f
          UserDefinedSetting1 = 0.0f
          UserDefinedSetting2 = 0.0f
          UserDefinedSetting3 = 0.0f
          UserDefinedSetting4 = 0.0f
          UserDefinedSetting5 = 0.0f
          UserDefinedSetting6 = 0.0f
          UserDefinedSetting7 = 0.0f }

/// Describes the morph targets of some physically-based animated geometry that are loaded into VRAM, as each vertex's
/// offsets of position, normal and tangent toward each target.
type PhysicallyBasedMorphTargets =
    { TargetCount : int // zero for geometry of a mesh that doesn't share the morph targets of its model's first mesh
      OffsetBuffer : VulkanBuffer }

/// Describes some physically-based geometry that's loaded into VRAM.
type PhysicallyBasedGeometry =
    { Bounds : Box3
      PrimitiveTopology : VkPrimitiveTopology
      ElementCount : int
      Vertices : Vector3 array
      Indices : int array
      mutable TrianglesCached : Vector3 array option
      VertexBuffer : VulkanBuffer
      InstanceBuffer : VulkanBuffer
      IndexBuffer : VulkanBuffer
      OccluderOpt : Occluder voption // present on renderable static geometry that can hide what's behind it
      MorphTargetsOpt : PhysicallyBasedMorphTargets voption } // present on animated geometry, even without targets

    /// Lazily access triangles, building them from Vertices and Indices if needed.
    member this.Triangles =
        match this.TrianglesCached with
        | None ->
            assert (this.PrimitiveTopology = VkPrimitiveTopology.TriangleList) // should hold since we use Assimp.PostProcessSteps.Triangulate
            let triangles =
                [|for points in Array.chunkBySize 3 this.Indices do
                    this.Vertices[points[0]]
                    this.Vertices[points[1]]
                    this.Vertices[points[2]]|]
            this.TrianglesCached <- Some triangles
            triangles
        | Some triangles -> triangles

/// Describes a renderable physically-based surface.
type [<CustomEquality; NoComparison>] PhysicallyBasedSurface =
    { HashCode : int
      SurfaceNames : string array
      SurfaceMatrixIsIdentity : bool // OPTIMIZATION: avoid matrix multiply when unnecessary.
      SurfaceMatrix : Matrix4x4
      SurfaceBounds : Box3
      SurfaceMaterial : PhysicallyBasedMaterial
      SurfaceMaterialProperties : PhysicallyBasedMaterialProperties
      SurfaceMaterialIndex : int
      SurfaceNode : Assimp.Node
      PhysicallyBasedGeometry : PhysicallyBasedGeometry }

    static member inline hash surface =
        surface.HashCode

    static member equals left right =
        refEq left right || // OPTIMIZATION: first check ref equality.
        left.HashCode = right.HashCode && // OPTIMIZATION: check hash equality to bail as quickly as possible.
        left.SurfaceMaterial = right.SurfaceMaterial &&
        left.SurfaceMaterialIndex = right.SurfaceMaterialIndex &&
        refEq left.PhysicallyBasedGeometry right.PhysicallyBasedGeometry

    static member comparer =
        HashIdentity.FromFunctions PhysicallyBasedSurface.hash PhysicallyBasedSurface.equals

    static member extractPresence presenceDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.PresenceOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue presenceDefault material.PresenceOpt
            | Some _ | None -> presenceDefault
        | ValueSome presence -> presence

    static member extractRenderStyle renderStyleDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.RenderStyleOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue renderStyleDefault material.RenderStyleOpt
            | Some _ | None -> renderStyleDefault
        | ValueSome renderStyle -> renderStyle

    static member extractIgnoreLightMaps ignoreLightMapsDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.IgnoreLightMapsOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue ignoreLightMapsDefault material.IgnoreLightMapsOpt
            | Some _ | None -> ignoreLightMapsDefault
        | ValueSome ignoreLightMaps -> ignoreLightMaps

    static member extractAnisotropy anisotropyDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.AnisotropyOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue anisotropyDefault material.AnisotropyOpt
            | Some _ | None -> anisotropyDefault
        | ValueSome anisotropy -> anisotropy

    static member extractOpaqueDistance opaqueDistanceDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.OpaqueDistanceOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue opaqueDistanceDefault material.OpaqueDistanceOpt
            | Some _ | None -> opaqueDistanceDefault
        | ValueSome opaqueDistance -> opaqueDistance

    static member extractFinenessOffset finenessOffsetDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.FinenessOffsetOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue finenessOffsetDefault material.FinenessOffsetOpt
            | Some _ | None -> finenessOffsetDefault
        | ValueSome finenessOffset -> finenessOffset

    static member extractScatterType scatterTypeDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.ScatterTypeOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue scatterTypeDefault material.ScatterTypeOpt
            | Some _ | None -> scatterTypeDefault
        | ValueSome scatterType -> scatterType

    static member extractSpecularScalar specularScalarDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.SpecularScalarOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue specularScalarDefault material.SpecularScalarOpt
            | Some _ | None -> specularScalarDefault
        | ValueSome specularScalar -> specularScalar

    static member extractSubsurfaceCutoff subsurfaceCutoffDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.SubsurfaceCutoffOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue subsurfaceCutoffDefault material.SubsurfaceCutoffOpt
            | Some _ | None -> subsurfaceCutoffDefault
        | ValueSome subsurfaceCutoff -> subsurfaceCutoff

    static member extractSubsurfaceCutoffMargin subsurfaceCutoffMarginDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.SubsurfaceCutoffMarginOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue subsurfaceCutoffMarginDefault material.SubsurfaceCutoffMarginOpt
            | Some _ | None -> subsurfaceCutoffMarginDefault
        | ValueSome subsurfaceCutoffMargin -> subsurfaceCutoffMargin

    static member extractRefractiveIndex refractiveIndexDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.RefractiveIndexOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue refractiveIndexDefault material.RefractiveIndexOpt
            | Some _ | None -> refractiveIndexDefault
        | ValueSome refractiveIndex -> refractiveIndex

    static member extractSharedSetting0 sharedSettingDefault (sceneOpt : Assimp.Scene option) surface =

        // NOTE: currently just looks for clear coat, but could be used for other shared settings in the future.
        match surface.SurfaceNode.ClearCoatOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue sharedSettingDefault material.ClearCoatOpt
            | Some _ | None -> sharedSettingDefault
        | ValueSome clearCoat -> clearCoat

    static member extractSharedSetting1 sharedSettingDefault (sceneOpt : Assimp.Scene option) surface =

        // NOTE: currently just looks for clear coat roughness, but could be used for other shared settings in the
        // future.
        match surface.SurfaceNode.ClearCoatRoughnessOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue sharedSettingDefault material.ClearCoatRoughnessOpt
            | Some _ | None -> sharedSettingDefault
        | ValueSome clearCoatRoughness -> clearCoatRoughness

    static member extractUserDefinedSetting index userDefinedSettingDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.UserDefinedSettingOpt index with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue userDefinedSettingDefault (material.UserDefinedSettingOpt index)
            | Some _ | None -> userDefinedSettingDefault
        | ValueSome clearCoatRoughness -> clearCoatRoughness

    static member extractNavShape shapeDefault (sceneOpt : Assimp.Scene option) surface =
        match surface.SurfaceNode.NavShapeOpt with
        | ValueNone ->
            match sceneOpt with
            | Some scene when surface.SurfaceMaterialIndex < scene.Materials.Count ->
                let material = scene.Materials[surface.SurfaceMaterialIndex]
                ValueOption.defaultValue shapeDefault material.NavShapeOpt
            | Some _ | None -> shapeDefault
        | ValueSome shape -> shape

    static member make names (surfaceMatrix : Matrix4x4) bounds material properties materialIndex surfaceNode geometry =
        let hashCode =
            hash material ^^^
            hash materialIndex ^^^
            Runtime.CompilerServices.RuntimeHelpers.GetHashCode geometry
        { HashCode = hashCode
          SurfaceNames = names
          SurfaceMatrixIsIdentity = surfaceMatrix.IsIdentity
          SurfaceMatrix = surfaceMatrix
          SurfaceBounds = bounds
          SurfaceMaterial = material
          SurfaceMaterialProperties = properties
          SurfaceMaterialIndex = materialIndex
          SurfaceNode = surfaceNode
          PhysicallyBasedGeometry = geometry }

    member this.Equals that =
        PhysicallyBasedSurface.equals this that

    override this.Equals (thatObj : obj) =
        match thatObj with
        | :? PhysicallyBasedSurface as that -> PhysicallyBasedSurface.equals this that
        | _ -> false

    override this.GetHashCode () =
        this.HashCode

/// Physically-based surface operations.
[<RequireQualifiedAccess>]
module PhysicallyBasedSurfaceFns =
    let extractPresence = PhysicallyBasedSurface.extractPresence
    let extractRenderStyle = PhysicallyBasedSurface.extractRenderStyle
    let extractIgnoreLightMaps = PhysicallyBasedSurface.extractIgnoreLightMaps
    let extractAnisotropy = PhysicallyBasedSurface.extractAnisotropy
    let extractOpaqueDistance = PhysicallyBasedSurface.extractOpaqueDistance
    let extractFinenessOffset = PhysicallyBasedSurface.extractFinenessOffset
    let extractScatterType = PhysicallyBasedSurface.extractScatterType
    let extractSpecularScalar = PhysicallyBasedSurface.extractSpecularScalar
    let extractSubsurfaceCutoff = PhysicallyBasedSurface.extractSubsurfaceCutoff
    let extractSubsurfaceCutoffMargin = PhysicallyBasedSurface.extractSubsurfaceCutoffMargin
    let extractRefractiveIndex = PhysicallyBasedSurface.extractRefractiveIndex
    let extractSharedSetting0 = PhysicallyBasedSurface.extractSharedSetting0
    let extractSharedSetting1 = PhysicallyBasedSurface.extractSharedSetting1
    let extractUserDefinedSetting = PhysicallyBasedSurface.extractUserDefinedSetting
    let extractNavShape = PhysicallyBasedSurface.extractNavShape
    let hash = PhysicallyBasedSurface.hash
    let equals = PhysicallyBasedSurface.equals
    let comparer = PhysicallyBasedSurface.comparer
    let make = PhysicallyBasedSurface.make

/// A light probe inside a physically-based static model.
type PhysicallyBasedLightProbe =
    { LightProbeNames : string array
      LightProbeMatrixIsIdentity : bool
      LightProbeMatrix : Matrix4x4
      LightProbeBounds : Box3 }

/// A light inside a physically-based static model.
type PhysicallyBasedLight3d =
    { LightNames : string array
      LightMatrixIsIdentity : bool
      LightMatrix : Matrix4x4
      LightColor : Color
      LightBrightness : single
      LightAttenuationLinear : single
      LightAttenuationQuadratic : single
      LightSpecularity : single
      LightCutoff : single
      LightType : LightType
      LightDesireShadows : bool }

/// A part of a physically-based hierarchy.
type PhysicallyBasedPart =
    | PhysicallyBasedNode of string array
    | PhysicallyBasedLightProbe of PhysicallyBasedLightProbe
    | PhysicallyBasedLight3d of PhysicallyBasedLight3d
    | PhysicallyBasedSurface of PhysicallyBasedSurface

/// A physically-based model.
type PhysicallyBasedModel =
    { Animated : bool
      Bounds : Box3
      LightProbes : PhysicallyBasedLightProbe array
      Lights : PhysicallyBasedLight3d array
      Surfaces : PhysicallyBasedSurface array
      SceneOpt : Assimp.Scene option
      PhysicallyBasedHierarchy : PhysicallyBasedPart array TreeNode }

/// Describes a physically-based depth pipeline that's loaded into GPU.
type PhysicallyBasedShadowPipeline =
    { ShadowVertUniform : VulkanBuffer
      MorphTargetUniform : VulkanBuffer
      BoneUniform : VulkanBuffer
      ShadowFragUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a physically-based pipeline that's loaded into GPU.
type PhysicallyBasedPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3dUniform : VulkanBuffer
      MorphTargetUniform : VulkanBuffer
      BoneUniform : VulkanBuffer
      LightMapUniform : VulkanBuffer
      Lighting3d3Uniform : VulkanBuffer
      LightUniform : VulkanBuffer
      ShadowMatrixUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a physically-based deferred terrain pipeline that's loaded into GPU.
type PhysicallyBasedDeferredTerrainPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3d3Uniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the 3d lighting pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredLighting3dPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting2Uniform : VulkanBuffer
      LightUniform : VulkanBuffer
      ShadowMatrixUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the fogging pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredFogging3dPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3dUniform : VulkanBuffer
      Lighting3d3Uniform : VulkanBuffer
      Light3dsUniform : VulkanBuffer
      ShadowMatricesUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the light mapping pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredLightMappingPipeline =
    { Eye3dUniform : VulkanBuffer
      LightMapsUniform : VulkanBuffer
      Lighting3d3Uniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ambient pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredAmbientPipeline =
    { Eye3dUniform : VulkanBuffer
      LightMapUniform : VulkanBuffer
      LightMapsUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the irradiance pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredIrradiancePipeline =
    { Eye3dUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the environment filter pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredEnvironmentFilterPipeline =
    { Eye3dUniform : VulkanBuffer
      LightMapsUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssao pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsaoPipeline =
    { Eye3dUniform : VulkanBuffer
      SsaoUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssgi pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsgiPipeline =
    { Eye3dUniform : VulkanBuffer
      SsgiUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssgi filter pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsgiFilterPipeline =
    { SsgiFilterUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssgi temporal pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsgiTemporalPipeline =
    { Eye3dUniform : VulkanBuffer
      SsgiTemporalUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssrl pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsrlPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3dUniform : VulkanBuffer
      SsrlUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the ssrl temporal pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredSsrlTemporalPipeline =
    { Eye3dUniform : VulkanBuffer
      SsrlTemporalUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the coloring pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredColoringPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3dUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the composition pass of a deferred physically-based pipeline that's loaded into GPU.
type PhysicallyBasedDeferredCompositionPipeline =
    { Eye3dUniform : VulkanBuffer
      Lighting3dUniform : VulkanBuffer
      FogObstructionUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the atmosphere pass of a deferred physically-based pipeline that's loaded into GPU, drawing the sky behind
/// the scene and the aerial perspective over it.
type PhysicallyBasedDeferredAtmospherePipeline =
    { Eye3dUniform : VulkanBuffer
      AtmosphereUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes the underwater pass of a deferred physically-based pipeline that's loaded into GPU, drawing the water the
/// eye is beneath over the scene.
type PhysicallyBasedDeferredUnderwaterPipeline =
    { Eye3dUniform : VulkanBuffer
      UnderwaterUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a box filter pipeline that's loaded into GPU.
type FilterBoxPipeline =
    { Pipeline : Pipeline }

/// Describes an esm gaussian filter pipeline that's loaded into GPU.
type FilterGaussianEsmPipeline =
    { GaussianEsmUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a down-sample filter pipeline that's loaded into GPU.
type FilterDownSamplePipeline =
    { Pipeline : Pipeline }

/// Describes an up-sample filter pipeline that's loaded into GPU.
type FilterUpSamplePipeline =
    { Pipeline : Pipeline }

/// Describes a depth-of-field gaussian filter pipeline that's loaded into GPU.
type FilterGaussianDofPipeline =
    { GaussianDofUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a depth-of-field adaptation filter pipeline that's loaded into GPU.
type FilterDepthOfFieldAdaptationPipeline =
    { DepthOfFieldAdaptationUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a depth-of-field filter pipeline that's loaded into GPU.
type FilterDepthOfFieldPipeline =
    { DepthOfFieldUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a bloom extract filter pipeline that's loaded into GPU.
type FilterBloomExtractPipeline =
    { BloomExtractUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a bloom down-sample filter pipeline that's loaded into GPU.
type FilterBloomDownSamplePipeline =
    { BloomDownSampleUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a bloom up-sample filter pipeline that's loaded into GPU.
type FilterBloomUpSamplePipeline =
    { BloomUpSampleUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a bloom apply filter pipeline that's loaded into GPU.
type FilterBloomApplyPipeline =
    { BloomApplyUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes an auto-exposure metering filter pipeline that's loaded into GPU.
type FilterAutoExposureMeteringPipeline =
    { Pipeline : Pipeline }

/// Describes an auto-exposure adaptation filter pipeline that's loaded into GPU.
type FilterAutoExposureAdaptationPipeline =
    { AutoExposureAdaptationUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a tone-mapping filter pipeline that's loaded into GPU.
type FilterToneMappingPipeline =
    { ToneMappingUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes an smaa edge detection filter pipeline that's loaded into GPU.
type FilterSmaaEdgeDetectionPipeline =
    { SmaaEdgeDetectionUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes an smaa blending weight filter pipeline that's loaded into GPU.
type FilterSmaaBlendingWeightPipeline =
    { SmaaBlendingWeightUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes an smaa neighborhood blending filter pipeline that's loaded into GPU.
type FilterSmaaNeighborhoodBlendingPipeline =
    { Pipeline : Pipeline }

/// Describes an fxaa filter pipeline that's loaded into GPU.
type FilterFxaaPipeline =
    { FxaaUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a chromatic aberration filter pipeline that's loaded into GPU.
type FilterChromaticAberrationPipeline =
    { ChromaticAberrationUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Describes a gamma-correction filter pipeline that's loaded into GPU.
type FilterGammaCorrectionPipeline =
    { ColorGradeUniform : VulkanBuffer
      Pipeline : Pipeline }

/// Physically-based pipelines.
type PhysicallyBasedPipelines =
    { FilterBox1dPipeline : FilterBoxPipeline
      FilterBilateralDownSamplePipeline : FilterDownSamplePipeline
      FilterBilateralUpSamplePipeline : FilterUpSamplePipeline
      FilterGaussianEsmPipeline : FilterGaussianEsmPipeline
      FilterGaussianDofPipeline : FilterGaussianDofPipeline
      FilterDepthOfFieldAdaptationPipeline : FilterDepthOfFieldAdaptationPipeline
      FilterDepthOfFieldPipeline : FilterDepthOfFieldPipeline
      FilterBloomExtractPipeline : FilterBloomExtractPipeline
      FilterBloomDownSamplePipeline : FilterBloomDownSamplePipeline
      FilterBloomUpSamplePipeline : FilterBloomUpSamplePipeline
      FilterBloomApplyPipeline : FilterBloomApplyPipeline
      FilterAutoExposureMeteringPipeline : FilterAutoExposureMeteringPipeline
      FilterAutoExposureAdaptationPipeline : FilterAutoExposureAdaptationPipeline
      FilterToneMappingPipeline : FilterToneMappingPipeline
      FilterSmaaEdgeDetectionPipeline : FilterSmaaEdgeDetectionPipeline
      FilterSmaaBlendingWeightPipeline : FilterSmaaBlendingWeightPipeline
      FilterSmaaNeighborhoodBlendingPipeline : FilterSmaaNeighborhoodBlendingPipeline
      FilterFxaaPipeline : FilterFxaaPipeline
      FilterChromaticAberrationPipeline : FilterChromaticAberrationPipeline
      FilterGammaCorrectionPipeline : FilterGammaCorrectionPipeline
      ShadowStaticPointPipeline : PhysicallyBasedShadowPipeline
      ShadowStaticSpotPipeline : PhysicallyBasedShadowPipeline
      ShadowStaticDirectionalPipeline : PhysicallyBasedShadowPipeline
      ShadowAnimatedPointPipeline : PhysicallyBasedShadowPipeline
      ShadowAnimatedSpotPipeline : PhysicallyBasedShadowPipeline
      ShadowAnimatedDirectionalPipeline : PhysicallyBasedShadowPipeline
      ShadowTerrainPointPipeline : PhysicallyBasedDeferredTerrainPipeline
      ShadowTerrainSpotPipeline : PhysicallyBasedDeferredTerrainPipeline
      ShadowTerrainDirectionalPipeline : PhysicallyBasedDeferredTerrainPipeline
      ShadowFoliagePointPipeline : PhysicallyBasedShadowPipeline
      ShadowFoliageSpotPipeline : PhysicallyBasedShadowPipeline
      ShadowFoliageDirectionalPipeline : PhysicallyBasedShadowPipeline
      ShadowFoliageImpostorPointPipeline : PhysicallyBasedShadowPipeline
      ShadowFoliageImpostorSpotPipeline : PhysicallyBasedShadowPipeline
      ShadowFoliageImpostorDirectionalPipeline : PhysicallyBasedShadowPipeline
      DeferredStaticPipeline : PhysicallyBasedPipeline
      DeferredStaticClippedPipeline : PhysicallyBasedPipeline
      DeferredAnimatedPipeline : PhysicallyBasedPipeline
      DeferredFoliagePipeline : PhysicallyBasedPipeline
      DeferredFoliageImpostorPipeline : PhysicallyBasedPipeline
      DeferredTerrainPipeline : PhysicallyBasedDeferredTerrainPipeline
      DeferredLighting3dPipeline : PhysicallyBasedDeferredLighting3dPipeline
      DeferredFogging3dPipeline : PhysicallyBasedDeferredFogging3dPipeline
      DeferredLightMappingPipeline : PhysicallyBasedDeferredLightMappingPipeline
      DeferredAmbientPipeline : PhysicallyBasedDeferredAmbientPipeline
      DeferredIrradiancePipeline : PhysicallyBasedDeferredIrradiancePipeline
      DeferredEnvironmentFilterPipeline : PhysicallyBasedDeferredEnvironmentFilterPipeline
      DeferredSsaoPipeline : PhysicallyBasedDeferredSsaoPipeline
      DeferredSsgiPipeline : PhysicallyBasedDeferredSsgiPipeline
      DeferredSsgiFilterPipeline : PhysicallyBasedDeferredSsgiFilterPipeline
      DeferredSsgiTemporalPipeline : PhysicallyBasedDeferredSsgiTemporalPipeline
      DeferredSsrlPipeline : PhysicallyBasedDeferredSsrlPipeline
      DeferredSsrlTemporalPipeline : PhysicallyBasedDeferredSsrlTemporalPipeline
      DeferredColoringPipeline : PhysicallyBasedDeferredColoringPipeline
      DeferredCompositionPipeline : PhysicallyBasedDeferredCompositionPipeline
      DeferredAtmospherePipeline : PhysicallyBasedDeferredAtmospherePipeline
      DeferredUnderwaterPipeline : PhysicallyBasedDeferredUnderwaterPipeline
      ForwardStaticPipeline : PhysicallyBasedPipeline
      ForwardAnimatedPipeline : PhysicallyBasedPipeline
      ForwardWaterPipeline : PhysicallyBasedPipeline
      UserDefinedDeferredStaticPipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedDeferredStaticClippedPipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedDeferredAnimatedPipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedFoliagePipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedForwardStaticPipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedForwardAnimatedPipelines : Dictionary<string, PhysicallyBasedPipeline>
      UserDefinedTerrainPipelines : Dictionary<string, PhysicallyBasedDeferredTerrainPipeline>
      UserDefinedWaterPipelines : Dictionary<string, PhysicallyBasedPipeline> }

/// Physically-based rendering operations.
[<RequireQualifiedAccess>]
module PhysicallyBased =
    
    // static vertex definition
    let StaticVertexFieldCount = 20
    let StaticVertices =
        [|Pipeline.vertex 0 (StaticVertexFieldCount * sizeof<single>) VkVertexInputRate.Vertex
            [|Pipeline.attribute 0 Single3 0
              Pipeline.attribute 1 Single2 12
              Pipeline.attribute 2 Single2 20
              Pipeline.attribute 3 Single2 28
              Pipeline.attribute 4 Single3 36
              Pipeline.attribute 5 Single4 48
              Pipeline.attribute 6 Single4 64|]
          Pipeline.vertex 1 (Constants.Render.InstanceFieldCount * sizeof<single>) VkVertexInputRate.Instance
            [|Pipeline.attribute 7 Single4 0
              Pipeline.attribute 8 Single4 (4 * sizeof<single>)
              Pipeline.attribute 9 Single4 (8 * sizeof<single>)
              Pipeline.attribute 10 Single4 (12 * sizeof<single>)
              Pipeline.attribute 11 Single4 (16 * sizeof<single>)
              Pipeline.attribute 12 Single4 (20 * sizeof<single>)
              Pipeline.attribute 13 Single4 (24 * sizeof<single>)
              Pipeline.attribute 14 Single4 (28 * sizeof<single>)
              Pipeline.attribute 15 Single4 (32 * sizeof<single>)
              Pipeline.attribute 16 Single4 (36 * sizeof<single>)
              Pipeline.attribute 17 Single4 (40 * sizeof<single>)
              Pipeline.attribute 18 Single4 (44 * sizeof<single>)
              Pipeline.attribute 19 Single4 (48 * sizeof<single>)|]|]

    // animated vertex definition
    let AnimatedVertexFieldCount = 28
    let AnimatedVertices =
        [|Pipeline.vertex 0 (AnimatedVertexFieldCount * sizeof<single>) VkVertexInputRate.Vertex
            [|Pipeline.attribute 0 Single3 0
              Pipeline.attribute 1 Single2 12
              Pipeline.attribute 2 Single2 20
              Pipeline.attribute 3 Single2 28
              Pipeline.attribute 4 Single3 36
              Pipeline.attribute 5 Single4 48
              Pipeline.attribute 6 Single4 64
              Pipeline.attribute 7 Single4 80
              Pipeline.attribute 8 Single4 96|]
          Pipeline.vertex 1 (Constants.Render.InstanceFieldCount * sizeof<single>) VkVertexInputRate.Instance
            [|Pipeline.attribute 9 Single4 0
              Pipeline.attribute 10 Single4 (4 * sizeof<single>)
              Pipeline.attribute 11 Single4 (8 * sizeof<single>)
              Pipeline.attribute 12 Single4 (12 * sizeof<single>)
              Pipeline.attribute 13 Single4 (16 * sizeof<single>)
              Pipeline.attribute 14 Single4 (20 * sizeof<single>)
              Pipeline.attribute 15 Single4 (24 * sizeof<single>)
              Pipeline.attribute 16 Single4 (28 * sizeof<single>)
              Pipeline.attribute 17 Single4 (32 * sizeof<single>)
              Pipeline.attribute 18 Single4 (36 * sizeof<single>)
              Pipeline.attribute 19 Single4 (40 * sizeof<single>)
              Pipeline.attribute 20 Single4 (44 * sizeof<single>)
              Pipeline.attribute 21 Single4 (48 * sizeof<single>)|]|]

    // terrain vertex definition, the vertices being read from storage by the vertex shader at the points of its
    // quadtree patches' grids, which it finds from their indices
    let TerrainVertexFieldCount = 19
    let TerrainVertices =
        [|Pipeline.vertex 1 (Constants.Render.InstanceFieldCount * sizeof<single>) VkVertexInputRate.Instance
            [|Pipeline.attribute 6 Single4 0
              Pipeline.attribute 7 Single4 (4 * sizeof<single>)
              Pipeline.attribute 8 Single4 (8 * sizeof<single>)
              Pipeline.attribute 9 Single4 (12 * sizeof<single>)
              Pipeline.attribute 10 Single4 (16 * sizeof<single>)
              Pipeline.attribute 11 Single4 (20 * sizeof<single>)
              Pipeline.attribute 12 Single4 (24 * sizeof<single>)
              Pipeline.attribute 13 Single4 (28 * sizeof<single>)
              Pipeline.attribute 14 Single4 (32 * sizeof<single>)
              Pipeline.attribute 15 Single4 (36 * sizeof<single>)
              Pipeline.attribute 16 Single4 (40 * sizeof<single>)
              Pipeline.attribute 17 Single4 (44 * sizeof<single>)
              Pipeline.attribute 18 Single4 (48 * sizeof<single>)|]|]

    /// The size of the uniform that gives an animated surface's vertex shader its active morph targets, its counts
    /// followed by its active morph targets.
    let MorphTargetsUniformSize =
        sizeof<MorphTargetsStruct> + Constants.Render.MorphTargetsActiveMax *
        sizeof<MorphTargetStruct>

    /// Create the attachments required for a physically-based 3d pass with the given viewport.
    let createPhysicallyBasedPassAttachments (geometryViewport : Viewport) context =

        // create geometry attachments
        let geometryAttachments = Attachment.createGeometryAttachments geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create lighting attachment
        let lightingAttachment = Attachment.createLightingAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create light mapping attachment
        let lightMappingAttachment = Attachment.createLightMappingAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create ambient attachment
        let ambientAttachment = Attachment.createAmbientAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create irradiance attachment
        let irradianceAttachment = Attachment.createIrradianceAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create environment filter attachment
        let environmentfilterAttachment = Attachment.createEnvironmentFilterAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create ssao attachments
        let ssaoUsageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
        let ssaoResolution = geometryViewport.SsaoResolution
        let ssaoUnfilteredAttachment = Attachment.createColorAttachment "Ssao Unfiltered" Texture2d ssaoUsageFlags R16f Red ssaoResolution.X ssaoResolution.Y context
        let ssaoFilteredAttachment = Attachment.createColorAttachment "Ssao Filtered" Texture2d ssaoUsageFlags R16f Red ssaoResolution.X ssaoResolution.Y context

        // create ssgi attachments
        let ssgiResolution = geometryViewport.SsgiResolution
        let ssgiUnfilteredAttachment = Attachment.createColorAttachment "Ssgi Unfiltered" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba ssgiResolution.X ssgiResolution.Y context
        let ssgiFilteredAttachment = Attachment.createColorAttachment "Ssgi Filtered" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba ssgiResolution.X ssgiResolution.Y context

        // create ssrl attachments
        let ssrlAttachments = Attachment.createSsrlAttachments geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create coloring attachments
        let coloringAttachments = Attachment.createColoringAttachments geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create composition attachments
        let compositionAttachment = Attachment.createCompositionAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create tone-mapping attachment
        let toneMappingAttachment = Attachment.createToneMappingAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create smaa attachments
        let smaaEdgeAttachment = Attachment.createColorAttachment "Smaa Edge" Texture2d VkImageUsageFlags.Sampled Rg8 Rg geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context
        let smaaBlendingWeightAttachment = Attachment.createColorAttachment "Smaa Blending Weight" Texture2d VkImageUsageFlags.Sampled Rgba8 Rgba geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create color full attachment
        let colorFullUsageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
        let colorFull0Attachment = Attachment.createColorAttachment "Color Full0" Texture2d colorFullUsageFlags Rgba16f Rgba geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // make record
        { GeometryAttachments = geometryAttachments
          LightingAttachment = lightingAttachment
          LightMappingAttachment = lightMappingAttachment
          AmbientAttachment = ambientAttachment
          IrradianceAttachment = irradianceAttachment
          EnvironmentFilterAttachment = environmentfilterAttachment
          SsaoUnfilteredAttachment = ssaoUnfilteredAttachment
          SsaoFilteredAttachment = ssaoFilteredAttachment
          SsgiUnfilteredAttachment = ssgiUnfilteredAttachment
          SsgiFilteredAttachment = ssgiFilteredAttachment
          SsrlAttachments = ssrlAttachments
          ColoringAttachments = coloringAttachments
          CompositionAttachment = compositionAttachment
          ToneMappingAttachment = toneMappingAttachment
          SmaaEdgeAttachment = smaaEdgeAttachment
          SmaaBlendingWeightAttachment = smaaBlendingWeightAttachment
          ColorFull0Attachment = colorFull0Attachment }

    /// Update the size of the attachments of a physically-based 3d pass.
    let updatePhysicallyBasedPassAttachmentsSize (geometryViewport : Viewport) (attachments : PhysicallyBasedPassAttachments3d) context =
        Attachment.updateGeometryAttachmentsSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.GeometryAttachments context
        Attachment.updateLightingAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.LightingAttachment context
        Attachment.updateLightMappingAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.LightMappingAttachment context
        Attachment.updateAmbientAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.AmbientAttachment context
        Attachment.updateIrradianceAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.IrradianceAttachment context
        Attachment.updateEnvironmentFilterAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.EnvironmentFilterAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.SsaoResolution.X geometryViewport.SsaoResolution.Y attachments.SsaoUnfilteredAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.SsaoResolution.X geometryViewport.SsaoResolution.Y attachments.SsaoFilteredAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.SsgiResolution.X geometryViewport.SsgiResolution.Y attachments.SsgiUnfilteredAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.SsgiResolution.X geometryViewport.SsgiResolution.Y attachments.SsgiFilteredAttachment context
        Attachment.updateSsrlAttachmentsSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.SsrlAttachments context
        Attachment.updateColoringAttachmentsSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.ColoringAttachments context
        Attachment.updateCompositionAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.CompositionAttachment context
        Attachment.updateToneMappingAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.ToneMappingAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.SmaaEdgeAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.SmaaBlendingWeightAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.ColorFull0Attachment context

    /// Destroy the attachments of a physically-based 3d pass.
    let destroyPhysicallyBasedPassAttachments (attachments : PhysicallyBasedPassAttachments3d) context =
        Attachment.destroyGeometryAttachments attachments.GeometryAttachments context
        Attachment.destroyLightingAttachment attachments.LightingAttachment context
        Attachment.destroyLightMappingAttachment attachments.LightMappingAttachment context
        Attachment.destroyAmbientAttachment attachments.AmbientAttachment context
        Attachment.destroyIrradianceAttachment attachments.IrradianceAttachment context
        Attachment.destroyEnvironmentFilterAttachment attachments.EnvironmentFilterAttachment context
        Attachment.destroyColorAttachment attachments.SsaoUnfilteredAttachment context
        Attachment.destroyColorAttachment attachments.SsaoFilteredAttachment context
        Attachment.destroyColorAttachment attachments.SsgiUnfilteredAttachment context
        Attachment.destroyColorAttachment attachments.SsgiFilteredAttachment context
        Attachment.destroySsrlAttachments attachments.SsrlAttachments context
        Attachment.destroyColoringAttachments attachments.ColoringAttachments context
        Attachment.destroyCompositionAttachment attachments.CompositionAttachment context
        Attachment.destroyToneMappingAttachment attachments.ToneMappingAttachment context
        Attachment.destroyColorAttachment attachments.SmaaEdgeAttachment context
        Attachment.destroyColorAttachment attachments.SmaaBlendingWeightAttachment context
        Attachment.destroyColorAttachment attachments.ColorFull0Attachment context

    /// Create the physically-based attachments that shadows are rendered to and filtered with.
    let createPhysicallyBasedShadowAttachments (geometryViewport : Viewport) context =

        // create shadow texture array attachments
        let shadowTextureArrayAttachments =
            let shadowResolution = geometryViewport.ShadowTextureResolution
            Attachment.createShadowTextureArrayAttachments shadowResolution.X shadowResolution.Y Constants.Render.ShadowTexturesMax context

        // create shadow map array attachments
        let shadowMapArrayAttachments =
            let shadowResolution = geometryViewport.ShadowMapResolution
            Attachment.createShadowMapArrayAttachments shadowResolution.X shadowResolution.Y Constants.Render.ShadowMapsMax context

        // create shadow cascade array attachments array
        let shadowCascadeArrayAttachmentsArray =
            [|for _ in 0 .. dec Constants.Render.ShadowCascadesMax do
                let shadowResolution = geometryViewport.ShadowCascadeResolution
                Attachment.createShadowCascadeArrayAttachments shadowResolution.X shadowResolution.Y Constants.Render.ShadowCascadeLevels context|]

        // create gaussian esm attachment
        let gaussianEsmResolution = geometryViewport.ShadowTextureResolution
        let gaussianEsmAttachment = Attachment.createColorAttachment "Gaussian Esm" Texture2d VkImageUsageFlags.Sampled Rg32f Rg gaussianEsmResolution.X gaussianEsmResolution.Y context

        // create gaussian esm array attachments
        let gaussianEsmArrayResolution = geometryViewport.ShadowCascadeResolution
        let gaussianEsmArrayAttachment = Attachment.createColorAttachment "Gaussian Esm Array" (Texture2dArray Constants.Render.ShadowCascadeLevels) VkImageUsageFlags.Sampled Rg32f Rg gaussianEsmArrayResolution.X gaussianEsmArrayResolution.Y context

        // make record
        { ShadowTextureArrayAttachments = shadowTextureArrayAttachments
          ShadowMapArrayAttachments = shadowMapArrayAttachments
          ShadowCascadeArrayAttachmentsArray = shadowCascadeArrayAttachmentsArray
          GaussianEsmAttachment = gaussianEsmAttachment
          GaussianEsmArrayAttachment = gaussianEsmArrayAttachment }

    /// Update the size of the physically-based attachments that shadows are rendered to and filtered with.
    let updatePhysicallyBasedShadowAttachmentsSize (geometryViewport : Viewport) (attachments : PhysicallyBasedShadowAttachments3d) context =
        let (colorTexture, zTexture) = attachments.ShadowTextureArrayAttachments
        Attachment.updateShadowTextureArrayAttachmentsSize geometryViewport.ShadowTextureResolution.X geometryViewport.ShadowTextureResolution.Y colorTexture zTexture context
        let (colorTexture, zTexture) = attachments.ShadowMapArrayAttachments
        Attachment.updateShadowMapArrayAttachmentsSize geometryViewport.ShadowMapResolution.X geometryViewport.ShadowMapResolution.Y colorTexture zTexture context
        for i in 0 .. dec attachments.ShadowCascadeArrayAttachmentsArray.Length do
            let (colorTexture, zTexture) = attachments.ShadowCascadeArrayAttachmentsArray[i]
            Attachment.updateShadowCascadeArrayAttachmentsSize geometryViewport.ShadowCascadeResolution.X geometryViewport.ShadowCascadeResolution.Y colorTexture zTexture context
        Attachment.updateColorAttachmentSize geometryViewport.ShadowTextureResolution.X geometryViewport.ShadowTextureResolution.Y attachments.GaussianEsmAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.ShadowCascadeResolution.X geometryViewport.ShadowCascadeResolution.Y attachments.GaussianEsmArrayAttachment context

    /// Destroy the physically-based attachments that shadows are rendered to and filtered with.
    let destroyPhysicallyBasedShadowAttachments (attachments : PhysicallyBasedShadowAttachments3d) context =
        let (colorTexture, zTexture) = attachments.ShadowTextureArrayAttachments
        Attachment.destroyShadowTextureArrayAttachments colorTexture zTexture context
        let (colorTexture, zTexture) = attachments.ShadowMapArrayAttachments
        Attachment.destroyShadowMapArrayAttachments colorTexture zTexture context
        for i in 0 .. dec attachments.ShadowCascadeArrayAttachmentsArray.Length do
            let (colorTexture, zTexture) = attachments.ShadowCascadeArrayAttachmentsArray[i]
            Attachment.destroyShadowCascadeArrayAttachments colorTexture zTexture context
        Attachment.destroyColorAttachment attachments.GaussianEsmAttachment context
        Attachment.destroyColorAttachment attachments.GaussianEsmArrayAttachment context

    /// Create the physically-based attachments that are rendered to only from the eye.
    let createPhysicallyBasedEyeAttachments (geometryViewport : Viewport) context =

        // create fogging attachment
        let foggingAttachment = Attachment.createFoggingAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create down/up-sample attachments
        let sampleUsageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
        let downSampleColorAttachment = Attachment.createColorAttachment "Down Sample Color" Texture2d sampleUsageFlags Rgba16f Rgba (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) context
        let downSampleDepthAttachment = Attachment.createColorAttachment "Down Sample Depth" Texture2d sampleUsageFlags R16f Red (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) context
        let upSampleColorAttachment = Attachment.createColorAttachment "Up Sample Color" Texture2d sampleUsageFlags Rgba16f Rgba geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create ssgi temporal attachments, each a history and the eye distances it was found at
        let ssgiResolution = geometryViewport.SsgiResolution
        let ssgiTemporalAttachments =
            Array.init 2 (fun i ->
                (Attachment.createColorAttachment ("Ssgi Temporal Color " + string i) Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba ssgiResolution.X ssgiResolution.Y context,
                 Attachment.createColorAttachment ("Ssgi Temporal Distance " + string i) Texture2d VkImageUsageFlags.Sampled R32f Red ssgiResolution.X ssgiResolution.Y context))

        // create ssrl temporal attachments
        let ssrlTemporalAttachments = Attachment.createSsrlTemporalAttachments geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create bloom attachments
        let bloomExtractAttachment = Attachment.createColorAttachment "Bloom Extract" Texture2d VkImageUsageFlags.Sampled Rgba16f Rgba geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context
        let bloomSampleAttachments = Attachment.createBloomSampleAttachments (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) context
        let bloomApplyAttachment = Attachment.createColorAttachment "Bloom Apply" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rgba16f Rgba geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // create depth-of-field attachments, which keep their resolutions so the adapted focal depth survives resizing
        let depthOfFieldAdaptationAttachment = Attachment.createColorAttachment "Depth Of Field Adaptation" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) R32f Red 1 1 context
        let depthOfFieldFocalDepthAttachment = Attachment.createColorAttachment "Depth Of Field Focal Depth" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferDst) R32f Red 1 1 context

        // create color half attachments
        let colorHalfUsageFlags = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
        let colorHalf0Attachment = Attachment.createColorAttachment "Color Half0" Texture2d colorHalfUsageFlags Rgba16f Rgba (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) context
        let colorHalf1Attachment = Attachment.createColorAttachment "Color Half1" Texture2d colorHalfUsageFlags Rgba16f Rgba (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) context

        // create auto-exposure attachments, which keep their resolutions so the adapted luminance survives resizing
        let autoExposureMeteringAttachment =
            Attachment.createColorAttachment
                "Auto Exposure Metering" Texture2d VkImageUsageFlags.Sampled R16f Red
                Constants.Render.AutoExposureMeteringResolution Constants.Render.AutoExposureMeteringResolution context
        let autoExposureAdaptationAttachment = Attachment.createColorAttachment "Auto Exposure Adaptation" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc) Rg32f Rg 1 1 context
        let autoExposureLuminanceAttachment = Attachment.createColorAttachment "Auto Exposure Luminance" Texture2d (VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferDst) R32f Red 1 1 context

        // create gamma-correction attachment
        let gammaCorrectionAttachment = Attachment.createGammaCorrectionAttachment geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y context

        // make record
        { FoggingAttachment = foggingAttachment
          DownSampleColorAttachment = downSampleColorAttachment
          DownSampleDepthAttachment = downSampleDepthAttachment
          UpSampleColorAttachment = upSampleColorAttachment
          SsgiTemporalAttachments = ssgiTemporalAttachments
          SsrlTemporalAttachments = ssrlTemporalAttachments
          BloomExtractAttachment = bloomExtractAttachment
          BloomSampleAttachments = bloomSampleAttachments
          BloomApplyAttachment = bloomApplyAttachment
          DepthOfFieldAdaptationAttachment = depthOfFieldAdaptationAttachment
          DepthOfFieldFocalDepthAttachment = depthOfFieldFocalDepthAttachment
          ColorHalf0Attachment = colorHalf0Attachment
          ColorHalf1Attachment = colorHalf1Attachment
          AutoExposureMeteringAttachment = autoExposureMeteringAttachment
          AutoExposureAdaptationAttachment = autoExposureAdaptationAttachment
          AutoExposureLuminanceAttachment = autoExposureLuminanceAttachment
          GammaCorrectionAttachment = gammaCorrectionAttachment }

    /// Update the size of the physically-based attachments that are rendered to only from the eye.
    let updatePhysicallyBasedEyeAttachmentsSize (geometryViewport : Viewport) (attachments : PhysicallyBasedEyeAttachments3d) context =
        Attachment.updateFoggingAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.FoggingAttachment context
        Attachment.updateColorAttachmentSize (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) attachments.DownSampleColorAttachment context
        Attachment.updateColorAttachmentSize (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) attachments.DownSampleDepthAttachment context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.UpSampleColorAttachment context
        for (historyTexture, historyDistanceTexture) in attachments.SsgiTemporalAttachments do
            Attachment.updateColorAttachmentSize geometryViewport.SsgiResolution.X geometryViewport.SsgiResolution.Y historyTexture context
            Attachment.updateColorAttachmentSize geometryViewport.SsgiResolution.X geometryViewport.SsgiResolution.Y historyDistanceTexture context
        Attachment.updateSsrlTemporalAttachmentsSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.SsrlTemporalAttachments context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.BloomExtractAttachment context
        Attachment.updateBloomSampleAttachmentsSize (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) attachments.BloomSampleAttachments context
        Attachment.updateColorAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.BloomApplyAttachment context
        Attachment.updateColorAttachmentSize (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) attachments.ColorHalf0Attachment context
        Attachment.updateColorAttachmentSize (geometryViewport.Bounds.Size.X / 2) (geometryViewport.Bounds.Size.Y / 2) attachments.ColorHalf1Attachment context
        Attachment.updateGammaCorrectionAttachmentSize geometryViewport.Bounds.Size.X geometryViewport.Bounds.Size.Y attachments.GammaCorrectionAttachment context

    /// Destroy the physically-based attachments that are rendered to only from the eye.
    let destroyPhysicallyBasedEyeAttachments (attachments : PhysicallyBasedEyeAttachments3d) context =
        Attachment.destroyFoggingAttachment attachments.FoggingAttachment context
        Attachment.destroyColorAttachment attachments.DownSampleColorAttachment context
        Attachment.destroyColorAttachment attachments.DownSampleDepthAttachment context
        Attachment.destroyColorAttachment attachments.UpSampleColorAttachment context
        for (historyTexture, historyDistanceTexture) in attachments.SsgiTemporalAttachments do
            Attachment.destroyColorAttachment historyTexture context
            Attachment.destroyColorAttachment historyDistanceTexture context
        Attachment.destroySsrlTemporalAttachments attachments.SsrlTemporalAttachments context
        Attachment.destroyColorAttachment attachments.BloomExtractAttachment context
        Attachment.destroyBloomSampleAttachments attachments.BloomSampleAttachments context
        Attachment.destroyColorAttachment attachments.BloomApplyAttachment context
        Attachment.destroyColorAttachment attachments.DepthOfFieldAdaptationAttachment context
        Attachment.destroyColorAttachment attachments.DepthOfFieldFocalDepthAttachment context
        Attachment.destroyColorAttachment attachments.ColorHalf0Attachment context
        Attachment.destroyColorAttachment attachments.ColorHalf1Attachment context
        Attachment.destroyColorAttachment attachments.AutoExposureMeteringAttachment context
        Attachment.destroyColorAttachment attachments.AutoExposureAdaptationAttachment context
        Attachment.destroyColorAttachment attachments.AutoExposureLuminanceAttachment context
        Attachment.destroyGammaCorrectionAttachment attachments.GammaCorrectionAttachment context

    /// Create a mesh for physically-based full screen rendering, a single triangle overhanging the screen, which spares the
    /// duplicate shading that two triangles' shared diagonal causes.
    let createPhysicallyBasedFullScreenMesh () =

        // make vertex data, the triangle overhanging the screen so that its texture coordinates span 0 to 1 across it
        let vertexData =
            [|
                (*   positions   *)         (* tex coords *)    (* tex coords 2 *)  (* tex coords 3 *)  (*    normals    *)     (*        tangents        *)     (*   colors   *)
                -1.0f; -1.0f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
                +3.0f; -1.0f; +0.0f;        2.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // past bottom-right
                -1.0f; +3.0f; +0.0f;        0.0f; 2.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // past top-left
            |]

        // make index data trivially
        let indexData = Array.init 3 id

        // make bounds trivially
        let bounds = box3 (v3 -1.0f -1.0f 0.0f) (v3 4.0f 4.0f 0.0f)

        // fin
        (vertexData, indexData, bounds)

    /// Create a mesh for a physically-based quad.
    let createPhysicallyBasedQuadMesh () =

        // make vertex data
        let vertexData =
            [|
                (*   positions   *)         (* tex coords *)    (* tex coords 2 *)  (* tex coords 3 *)  (*    normals    *)     (*        tangents        *)     (*   colors   *)
                -1.0f; -1.0f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
                +1.0f; -1.0f; +0.0f;        1.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-right
                +1.0f; +1.0f; +0.0f;        1.0f; 1.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                +1.0f; +1.0f; +0.0f;        1.0f; 1.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                -1.0f; +1.0f; +0.0f;        0.0f; 1.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-left
                -1.0f; -1.0f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f; -1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
            |]

        // make index data trivially
        let indexData = Array.init 6 id

        // make bounds trivially
        let bounds = box3 (v3 -1.0f -1.0f 0.0f) (v3 2.0f 2.0f 0.0f)

        // fin
        (vertexData, indexData, bounds)

    /// Create a mesh for a physically-based particle.
    let createPhysicallyBasedParticleMesh () =

        // make vertex data
        let vertexData =
            [|
                (*   positions   *)         (* tex coords *)    (* tex coords 2 *)  (* tex coords 3 *)  (*    normals    *)     (*        tangents        *)     (*   colors   *)
                -0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
                +0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-right
                +0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                +0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                -0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-left
                -0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
            |]

        // make index data trivially
        let indexData = Array.init 6 id

        // make bounds trivially
        let bounds = box3 (v3 -0.5f -0.5f 0.0f) (v3 1.0f 1.0f 0.0f)

        // fin
        (vertexData, indexData, bounds)

    /// Create a mesh for a physically-based billboard.
    let createPhysicallyBasedBillboardMesh () =

        // make vertex data
        let vertexData =
            [|
                (*   positions   *)         (* tex coords *)    (* tex coords *)    (* tex coords *)    (*    normals    *)     (*        tangents        *)     (*   colors   *)
                -0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
                +0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-right
                +0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                -0.5f; -0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-right
                +0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // top-left
                -0.5f; +0.5f; +0.0f;        0.0f; 0.0f;         0.0f; 0.0f;         0.0f; 0.0f;         0.0f;  0.0f;  1.0f;     1.0f;  0.0f;  0.0f;  1.0f;     0.0f; 0.0f; 0.0f; 0.0f // bottom-left
            |]

        // make index data trivially
        let indexData = Array.init 6 id

        // make bounds trivially
        let bounds = box3 (v3 -0.5f -0.5f 0.0f) (v3 1.0f 1.0f 0.0f)

        // fin
        (vertexData, indexData, bounds)

    /// Attempt to create texture data from a texture embedded in an assimp scene, as its *0 file path refers to its first.
    let tryCreateTextureDataEmbedded (scene : Assimp.Scene) (textureFilePath : string) =
        match Int32.TryParse (textureFilePath.Substring 1) with
        | (true, textureIndex) when textureIndex >= 0 && textureIndex < scene.TextureCount ->
            let texture = scene.Textures[textureIndex]
            if texture.IsCompressed then
                TextureData.tryCreateFromBytes texture.CompressedData
            elif texture.HasNonCompressedData then
                let bytes = Array.zeroCreate<byte> (texture.Width * texture.Height * 4)
                for i in 0 .. dec texture.NonCompressedData.Length do
                    let texel = texture.NonCompressedData[i]
                    bytes[i * 4] <- texel.B
                    bytes[i * 4 + 1] <- texel.G
                    bytes[i * 4 + 2] <- texel.R
                    bytes[i * 4 + 3] <- texel.A
                Some (TextureDataDotNet (TextureMetadata.make texture.Width texture.Height, bytes))
            else None
        | (_, _) -> None

    /// Create physically-based material from an assimp mesh, falling back on defaults in case of missing textures.
    /// Uses file name-based inferences to look for texture files in case the ones that were hard-coded in the model
    /// files can't be located. Textures embedded in the model, as in a glb file, are referred to as *0, *1 and so on.
    /// Thread-safe if contextOpt = None.
    let createPhysicallyBasedMaterial (modelFilePath : string) defaultMaterial (textureClient : TextureClient) (scene : Assimp.Scene) (material : Assimp.Material) contextOpt =

        // compute the directory string to prefix to a local asset file path
        let dirPath = PathF.GetDirectoryName modelFilePath
        let dirPrefix = if dirPath <> "" then dirPath + "/" else ""

        // create a texture from its file or else from the model when embedded there
        let tryCreateTexture (textureFilePath : string) context =
            if textureFilePath.StartsWith "*"
            then textureClient.TryCreateTextureEmbedded modelFilePath textureFilePath (fun () -> tryCreateTextureDataEmbedded scene textureFilePath) RenderThread context
            else textureClient.TryCreateTextureFiltered true (Hl.inferTextureCompression textureFilePath) (dirPrefix + textureFilePath) RenderThread context

        // attempt to load albedo info
        let albedo =
            if material.HasColorDiffuse
            then color material.ColorDiffuse.R material.ColorDiffuse.G material.ColorDiffuse.B material.ColorDiffuse.A
            else Constants.Render.AlbedoDefault
        let mutable (_, albedoTextureSlotA) = material.GetMaterialTexture (Assimp.TextureType.BaseColor, 0)
        let mutable (_, albedoTextureSlotB) = material.GetMaterialTexture (Assimp.TextureType.Diffuse, 0)
        let mutable albedoTextureSlotFilePath =
            if isNull albedoTextureSlotA.FilePath then
                if isNull albedoTextureSlotB.FilePath then ""
                else albedoTextureSlotB.FilePath
            else albedoTextureSlotA.FilePath
        if albedoTextureSlotFilePath <> "" && not (albedoTextureSlotFilePath.StartsWith "*") then // NOTE: embedded textures aren't files.
            albedoTextureSlotFilePath <- PathF.Normalize albedoTextureSlotFilePath
            let individualPaths = albedoTextureSlotFilePath.Split "/"
            let possibleFilePaths =
                [|for i in dec individualPaths.Length .. -1 .. 0 do
                    let possibleFilePath = String.join "/" (Array.skip i individualPaths)
                    possibleFilePath
                    if PathF.GetExtensionLower possibleFilePath = ".psd" then PathF.ChangeExtension (possibleFilePath, ".png")
                    match Constants.Render.TextureBlockCompression with
                    | BcCompression -> PathF.ChangeExtension (possibleFilePath, ".dds")
                    | AstcCompression -> PathF.ChangeExtension (possibleFilePath, ".ktx")|]
            let mutable found = false
            let mutable i = 0
            while not found && i < possibleFilePaths.Length do
                let possibleFilePath = possibleFilePaths[i]
                if File.Exists (dirPrefix + possibleFilePath) then
                    albedoTextureSlotFilePath <- possibleFilePath
                    found <- true
                else i <- inc i
        let albedoTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture albedoTextureSlotFilePath context with
                | Right texture -> texture
                | Left _ -> defaultMaterial.AlbedoTexture
            | None -> defaultMaterial.AlbedoTexture

        // infer possible substitute texture names
        let albedoTextureDirName =              match albedoTextureSlotFilePath with null -> "" | filePath -> PathF.GetDirectoryName filePath
        let albedoTextureFileName =             PathF.GetFileName albedoTextureSlotFilePath
        let substitutionPrefix =                if albedoTextureDirName <> "" then albedoTextureDirName + "/" else ""
        let has_bc =                            albedoTextureFileName.Contains "_bc"
        let has_d =                             albedoTextureFileName.Contains "_d"
        let hasBaseColor =                      albedoTextureFileName.Contains "BaseColor"
        let hasDiffuse =                        albedoTextureFileName.Contains "Diffuse"
        let hasAlbedo =                         albedoTextureFileName.Contains "Albedo"
        let mTextureFilePath =                  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_m")                       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_m")                        else ""
        let g_mTextureFilePath =                if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_g_m")                     elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_g_m")                      else ""
        let g_m_aoTextureFilePath =             if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_g_m_ao")                  elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_g_m_ao")                   else ""
        let gTextureFilePath =                  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_g")                       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_g")                        else ""
        let sTextureFilePath =                  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_s")                       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_s")                        else ""
        let aoTextureFilePath =                 if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_ao")                      elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_ao")                       else ""
        let eTextureFilePath =                  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_e")                       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_e")                        else ""
        let nTextureFilePath =                  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_n")                       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_n")                        else ""
        let subdermalTextureFilePath =          if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_subdermal")               elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_subdermal")                else ""
        let finenessTextureFilePath =           if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_fineness")                elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_fineness")                 else ""
        let scatterTextureFilePath =            if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_scatter")                 elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_scatter")                  else ""
        let clearCoatTextureFilePath =          if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_clear_coat")              elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_clear_coat")               else ""
        let clearCoatRoughnessTextureFilePath = if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_clear_coat_roughness")    elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_clear_coat_roughness")     else ""
        let clearCoatNormalTextureFilePath =    if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_clear_coat_normal")       elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_clear_coat_normal")        else ""
        let userDefinedImage0TextureFilePath =  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_user_defined_image_0")    elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_user_defined_image_0")     else ""
        let userDefinedImage1TextureFilePath =  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_user_defined_Image_1")    elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_user_defined_Image_1")     else ""
        let userDefinedImage2TextureFilePath =  if has_bc       then substitutionPrefix + albedoTextureFileName.Replace ("_bc", "_user_defined_Image_2")    elif has_d      then substitutionPrefix + albedoTextureFileName.Replace ("_d", "_user_defined_Image_2")     else ""
        let rmTextureFilePath =                 if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "RM")                 elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "RM")                   elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "RM")                    else ""
        let rmaTextureFilePath =                if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "RMA")                elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "RMA")                  elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "RMA")                   else ""
        let roughnessTextureFilePath =          if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Roughness")          elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Roughness")            elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Roughness")             else ""
        let metallicTextureFilePath =           if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Metallic")           elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Metallic")             elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Metallic")              else ""
        let metalnessTextureFilePath =          if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Metalness")          elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Metalness")            elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Metalness")             else ""
        let ambientOcclusionTextureFilePath =   if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "AmbientOcclusion")   elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "AmbientOcclusion")     elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "AmbientOcclusion")      else ""
        let occlusionTextureFilePath =          if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Occlusion")          elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Occlusion")            elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Occlusion")             else ""
        let aoTextureFilePath' =                if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "AO")                 elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "AO")                   elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "AO")                    else ""
        let normalTextureFilePath =             if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Normal")             elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Normal")               elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Normal")                else ""
        let emissiveTextureFilePath =           if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Emissive")           elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Emissive")             elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Emissive")              else ""
        let emissionTextureFilePath =           if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Emission")           elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Emission")             elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Emission")              else ""
        let subdermalTextureFilePath' =         if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Subdermal")          elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Subdermal")            elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Subdermal")             else ""
        let finenessTextureFilePath' =          if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Fineness")           elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Fineness")             elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Fineness")              else ""
        let scatterTextureFilePath' =           if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "Scatter")            elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "Scatter")              elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "Scatter")               else ""
        let clearCoatTextureFilePath' =         if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "ClearCoat")          elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "ClearCoat")            elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "ClearCoat")             else ""
        let clearCoatRoughnessTextureFilePath' =if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "ClearCoatRoughness") elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "ClearCoatRoughness")   elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "ClearCoatRoughness")    else ""
        let clearCoatNormalTextureFilePath' =   if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "ClearCoatNormal")    elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "ClearCoatNormal")      elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "ClearCoatNormal")       else ""
        let userDefinedImage0TextureFilePath' = if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "UserDefinedImage0")  elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "UserDefinedImage0")    elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "UserDefinedImage0")     else ""
        let userDefinedImage1TextureFilePath' = if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "UserDefinedImage1")  elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "UserDefinedImage1")    elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "UserDefinedImage1")     else ""
        let userDefinedImage2TextureFilePath' = if hasBaseColor then substitutionPrefix + albedoTextureFileName.Replace ("BaseColor", "UserDefinedImage2")  elif hasDiffuse then substitutionPrefix + albedoTextureFileName.Replace ("Diffuse", "UserDefinedImage2")    elif hasAlbedo  then substitutionPrefix + albedoTextureFileName.Replace ("Albedo", "UserDefinedImage2")     else ""

        // attempt to load roughness info
        let roughness = Constants.Render.RoughnessDefault
        let mutable (_, roughnessTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Roughness, 0)
        if isNull roughnessTextureSlot.FilePath then roughnessTextureSlot.FilePath <- "" // ensure not null
        roughnessTextureSlot.FilePath <- roughnessTextureSlot.FilePath // trim
        let roughnessTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture roughnessTextureSlot.FilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture gTextureFilePath context with
                    | Right texture -> texture
                    | Left _ ->
                        match tryCreateTexture sTextureFilePath context with
                        | Right texture -> texture
                        | Left _ ->
                            match tryCreateTexture g_mTextureFilePath context with
                            | Right texture -> texture
                            | Left _ ->
                                match tryCreateTexture g_m_aoTextureFilePath context with
                                | Right texture -> texture
                                | Left _ ->
                                    match tryCreateTexture roughnessTextureFilePath context with
                                    | Right texture -> texture
                                    | Left _ ->
                                        match tryCreateTexture rmTextureFilePath context with
                                        | Right texture -> texture
                                        | Left _ ->
                                            match tryCreateTexture rmaTextureFilePath context with
                                            | Right texture -> texture
                                            | Left _ -> defaultMaterial.RoughnessTexture
            | None -> defaultMaterial.RoughnessTexture

        // attempt to load metallic info
        let metallic = Constants.Render.MetallicDefault
        let mutable (_, metallicTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Metalness, 0)
        if isNull metallicTextureSlot.FilePath
        then metallicTextureSlot.FilePath <- "" // ensure not null
        else metallicTextureSlot.FilePath <- PathF.Normalize metallicTextureSlot.FilePath
        let metallicTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture metallicTextureSlot.FilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture mTextureFilePath context with
                    | Right texture -> texture
                    | Left _ ->
                        match tryCreateTexture g_mTextureFilePath context with
                        | Right texture -> texture
                        | Left _ ->
                            match tryCreateTexture g_m_aoTextureFilePath context with
                            | Right texture -> texture
                            | Left _ ->
                                match tryCreateTexture metallicTextureFilePath context with
                                | Right texture -> texture
                                | Left _ ->
                                    match tryCreateTexture metalnessTextureFilePath context with
                                    | Right texture -> texture
                                    | Left _ ->
                                        match tryCreateTexture rmTextureFilePath context with
                                        | Right texture -> texture
                                        | Left _ ->
                                            match tryCreateTexture rmaTextureFilePath context with
                                            | Right texture -> texture
                                            | Left _ -> defaultMaterial.MetallicTexture
            | None -> defaultMaterial.MetallicTexture

        // attempt to load ambient occlusion info
        let ambientOcclusion = Constants.Render.AmbientOcclusionDefault
        let mutable (_, ambientOcclusionTextureSlotA) = material.GetMaterialTexture (Assimp.TextureType.Ambient, 0)
        let mutable (_, ambientOcclusionTextureSlotB) = material.GetMaterialTexture (Assimp.TextureType.AmbientOcclusion, 0)
        let ambientOcclusionTextureSlotFilePath =
            if isNull ambientOcclusionTextureSlotA.FilePath then
                if isNull ambientOcclusionTextureSlotB.FilePath then ""
                else ambientOcclusionTextureSlotB.FilePath
            else ambientOcclusionTextureSlotA.FilePath
        let ambientOcclusionTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture ambientOcclusionTextureSlotFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture aoTextureFilePath context with
                    | Right texture -> texture
                    | Left _ ->
                        match tryCreateTexture g_m_aoTextureFilePath context with
                        | Right texture -> texture
                        | Left _ ->
                            match tryCreateTexture ambientOcclusionTextureFilePath context with
                            | Right texture -> texture
                            | Left _ ->
                                match tryCreateTexture occlusionTextureFilePath context with
                                | Right texture -> texture
                                | Left _ ->
                                    match tryCreateTexture aoTextureFilePath' context with
                                    | Right texture -> texture
                                    | Left _ ->
                                        match tryCreateTexture rmaTextureFilePath context with
                                        | Right texture -> texture
                                        | Left _ -> defaultMaterial.AmbientOcclusionTexture
            | None -> defaultMaterial.AmbientOcclusionTexture

        // attempt to load emission info
        let emission = Constants.Render.EmissionDefault
        let mutable (_, emissionTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Emissive, 0)
        if isNull emissionTextureSlot.FilePath
        then emissionTextureSlot.FilePath <- "" // ensure not null
        else emissionTextureSlot.FilePath <- PathF.Normalize emissionTextureSlot.FilePath
        let emissionTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture emissionTextureSlot.FilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture eTextureFilePath context with
                    | Right texture -> texture
                    | Left _ ->
                        match tryCreateTexture emissiveTextureFilePath context with
                        | Right texture -> texture
                        | Left _ ->
                            match tryCreateTexture emissionTextureFilePath context with
                            | Right texture -> texture
                            | Left _ -> defaultMaterial.EmissionTexture
            | None -> defaultMaterial.EmissionTexture

        // attempt to load normal info
        let mutable (_, normalTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Normals, 0)
        if isNull normalTextureSlot.FilePath
        then normalTextureSlot.FilePath <- "" // ensure not null
        else normalTextureSlot.FilePath <- PathF.Normalize normalTextureSlot.FilePath
        let normalTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture normalTextureSlot.FilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture nTextureFilePath context with
                    | Right texture -> texture
                    | Left _ ->
                        match tryCreateTexture normalTextureFilePath context with
                        | Right texture -> texture
                        | Left _ -> defaultMaterial.NormalTexture
            | None -> defaultMaterial.NormalTexture

        // compute ignore light maps
        let ignoreLightMaps =
            match material.IgnoreLightMapsOpt with
            | ValueSome ignoreLightMaps -> ignoreLightMaps
            | ValueNone -> Constants.Render.IgnoreLightMapsDefault

        // compute anisotropy
        let anisotropy =
            match material.AnisotropyOpt with
            | ValueSome anisotropy -> anisotropy
            | ValueNone -> Constants.Render.AnisotropyDefault

        // compute opaque distance
        let opaqueDistance =
            match material.OpaqueDistanceOpt with
            | ValueSome opqaqueDistance -> opqaqueDistance
            | ValueNone -> Constants.Render.OpaqueDistanceDefault

        // attempt to load subdermal info
        let subdermalTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture subdermalTextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture subdermalTextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.SubdermalTexture
            | None -> defaultMaterial.SubdermalTexture

        // attempt to load fineness info
        let finenessOffset = Constants.Render.FinenessOffsetDefault
        let finenessTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture finenessTextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture finenessTextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.FinenessTexture
            | None -> defaultMaterial.FinenessTexture

        // attempt to load scatter info
        let scatterType = Constants.Render.ScatterTypeDefault
        let scatterTexture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture scatterTextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture scatterTextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.ScatterTexture
            | None -> defaultMaterial.ScatterTexture

        // attempt to load specular scalar info
        let specularScalar =
            match material.SpecularScalarOpt with
            | ValueSome specularScalar -> specularScalar
            | ValueNone -> Constants.Render.SpecularScalarDefault

        // attempt to load subsurface cutoff info
        let subsurfaceCutoff =
            match material.SubsurfaceCutoffOpt with
            | ValueSome subsurfaceCutoff -> subsurfaceCutoff
            | ValueNone -> Constants.Render.SubsurfaceCutoffDefault

        // attempt to load subsurface cutoff margin info
        let subsurfaceCutoffMargin =
            match material.SubsurfaceCutoffMarginOpt with
            | ValueSome subsurfaceCutoffMargin -> subsurfaceCutoffMargin
            | ValueNone -> Constants.Render.SubsurfaceCutoffMarginDefault

        // attempt to load refractive index info
        let refractiveIndex =
            match material.RefractiveIndexOpt with
            | ValueSome refractiveIndex -> refractiveIndex
            | ValueNone -> Constants.Render.RefractiveIndexDefault

        // attempt to load clear coat info into the shared settings and images that the default deferred pipelines
        // read it from. A clear coat scalar is 1 when its texture is found so that the texture applies as is, and 0
        // otherwise so that the default shared image doesn't apply.
        // NOTE: currently just looks for clear coat info, but could find other shared resource info in the future.
        let struct (sharedSetting0, sharedImage0Texture) =
            match contextOpt with
            | Some context ->
                match tryCreateTexture clearCoatTextureFilePath context with
                | Right texture -> struct (1.0f, texture)
                | Left _ ->
                    match tryCreateTexture clearCoatTextureFilePath' context with
                    | Right texture -> struct (1.0f, texture)
                    | Left _ -> struct (0.0f, defaultMaterial.SharedImage0Texture)
            | None -> struct (0.0f, defaultMaterial.SharedImage0Texture)

        // attempt to load clear coat roughness info
        // NOTE: currently just looks for clear coat roughness info, but could find other shared resource info in the
        // future.
        let struct (sharedSetting1, sharedImage1Texture) =
            match contextOpt with
            | Some context ->
                match tryCreateTexture clearCoatRoughnessTextureFilePath context with
                | Right texture -> struct (1.0f, texture)
                | Left _ ->
                    match tryCreateTexture clearCoatRoughnessTextureFilePath' context with
                    | Right texture -> struct (1.0f, texture)
                    | Left _ -> struct (0.0f, defaultMaterial.SharedImage1Texture)
            | None -> struct (0.0f, defaultMaterial.SharedImage1Texture)

        // attempt to load clear coat normal info
        // NOTE: currently just looks for clear coat normal info, but could find other shared resource info in the
        // future.
        let sharedImage2Texture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture clearCoatNormalTextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture clearCoatNormalTextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.SharedImage2Texture
            | None -> defaultMaterial.SharedImage2Texture

        // attempt to load user-defined settings
        let userDefinedSettings =
            [for i in 0 .. dec Constants.Render.UserDefinedSettingCount do
                match material.UserDefinedSettingOpt i with
                | ValueSome userDefinedSetting -> userDefinedSetting
                | ValueNone -> 0.0f]
        let userDefinedImage0Texture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture userDefinedImage0TextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture userDefinedImage0TextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.UserDefinedImage0Texture
            | None -> defaultMaterial.UserDefinedImage0Texture
        let userDefinedImage1Texture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture userDefinedImage1TextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture userDefinedImage1TextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.UserDefinedImage1Texture
            | None -> defaultMaterial.UserDefinedImage1Texture
        let userDefinedImage2Texture =
            match contextOpt with
            | Some context ->
                match tryCreateTexture userDefinedImage2TextureFilePath context with
                | Right texture -> texture
                | Left _ ->
                    match tryCreateTexture userDefinedImage2TextureFilePath' context with
                    | Right texture -> texture
                    | Left _ -> defaultMaterial.UserDefinedImage2Texture
            | None -> defaultMaterial.UserDefinedImage2Texture

        // compute cull mode
        let cullMode =
            match material.CullModeOpt with
            | ValueSome cullMode -> cullMode
            | ValueNone -> CullBack

        // compute clippedness
        let clipped =
            match material.ClippedOpt with
            | ValueSome clipped -> clipped
            | ValueNone -> false

        // compute depth test
        let depthTest =
            match material.DepthTestOpt with
            | ValueSome depthTest -> depthTest
            | ValueNone -> LessThanTest

        // compute depth write
        let depthWrite =
            match material.DepthWriteOpt with
            | ValueSome depthWrite -> depthWrite
            | ValueNone -> true

        // compute blend mode
        let blend =
            match material.BlendOpt with
            | ValueSome blend -> blend
            | ValueNone -> Transparent

        // compute pipeline name override
        let pipelineName =
            match material.PipelineNameOpt with
            | ValueSome pipelineName -> pipelineName
            | ValueNone -> Constants.Render.PipelineNameDefault

        // compose names when not rendering so that surfaces can be correlated without textures
        let names =
            match contextOpt with
            | Some _ ->
                albedoTextureSlotFilePath + "/" +
                roughnessTextureSlot.FilePath + "/" +
                metallicTextureSlot.FilePath + "/" +
                ambientOcclusionTextureSlotA.FilePath + "/" +
                ambientOcclusionTextureSlotB.FilePath + "/" +
                emissionTextureSlot.FilePath + "/" +
                normalTextureSlot.FilePath
            | None -> ""

        // make material
        let material =
            { AlbedoTexture = albedoTexture
              RoughnessTexture = roughnessTexture
              MetallicTexture = metallicTexture
              AmbientOcclusionTexture = ambientOcclusionTexture
              EmissionTexture = emissionTexture
              NormalTexture = normalTexture
              SubdermalTexture = subdermalTexture
              FinenessTexture = finenessTexture
              ScatterTexture = scatterTexture
              SharedImage0Texture = sharedImage0Texture
              SharedImage1Texture = sharedImage1Texture
              SharedImage2Texture = sharedImage2Texture
              UserDefinedImage0Texture = userDefinedImage0Texture
              UserDefinedImage1Texture = userDefinedImage1Texture
              UserDefinedImage2Texture = userDefinedImage2Texture
              CullMode = cullMode
              Clipped = clipped
              DepthTest = depthTest
              DepthWrite = depthWrite
              Blend = blend
              PipelineName = pipelineName
              Names = names }

        // make properties
        let properties =
            { Albedo = color albedo.R albedo.G albedo.B albedo.A
              Roughness = roughness
              Metallic = metallic
              AmbientOcclusion = ambientOcclusion
              Emission = emission
              IgnoreLightMaps = ignoreLightMaps
              Anisotropy = anisotropy
              OpaqueDistance = opaqueDistance
              FinenessOffset = finenessOffset
              ScatterType = scatterType
              SubsurfaceCutoff = subsurfaceCutoff
              SubsurfaceCutoffMargin = subsurfaceCutoffMargin
              SpecularScalar = specularScalar
              RefractiveIndex = refractiveIndex
              SharedSetting0 = sharedSetting0
              SharedSetting1 = sharedSetting1
              SharedSetting2 = 0.0f
              SharedSetting3 = 0.0f
              SharedSetting4 = 0.0f
              SharedSetting5 = 0.0f
              SharedSetting6 = 0.0f
              SharedSetting7 = 0.0f
              UserDefinedSetting0 = userDefinedSettings[0]
              UserDefinedSetting1 = userDefinedSettings[1]
              UserDefinedSetting2 = userDefinedSettings[2]
              UserDefinedSetting3 = userDefinedSettings[3]
              UserDefinedSetting4 = userDefinedSettings[4]
              UserDefinedSetting5 = userDefinedSettings[5]
              UserDefinedSetting6 = userDefinedSettings[6]
              UserDefinedSetting7 = userDefinedSettings[7] }

        // fin
        (material, properties)

    /// Attempt to create physically-based material from an assimp scene.
    /// Thread-safe if contextOpt = None.
    let tryCreatePhysicallyBasedMaterials modelFilePath defaultMaterial textureClient (scene : Assimp.Scene) contextOpt =
        let mutable errorOpt = None
        let materials = Array.zeroCreate scene.Materials.Count
        for i in 0 .. dec scene.Materials.Count do
            if Option.isNone errorOpt then
                let (material, properties) = createPhysicallyBasedMaterial modelFilePath defaultMaterial textureClient scene scene.Materials[i] contextOpt
                materials[i] <- (material, properties)
        match errorOpt with
        | Some error -> Left error
        | None -> Right materials

    /// Get the handedness of a vertex's tangent space, -1 where its texture coordinates are mirrored and 1 elsewhere,
    /// such that its binormal is the cross product of its normal and tangent scaled by it.
    let private getTangentHandedness (mesh : Assimp.Mesh) vertexIndex =
        if  vertexIndex < mesh.Normals.Count &&
            vertexIndex < mesh.Tangents.Count &&
            vertexIndex < mesh.BiTangents.Count then
            let binormal = Assimp.Vector3D.Cross (mesh.Normals[vertexIndex], mesh.Tangents[vertexIndex])
            if Assimp.Vector3D.Dot (binormal, mesh.BiTangents[vertexIndex]) < 0.0f then -1.0f else 1.0f
        else 1.0f

    /// Create physically-based static mesh from an assimp mesh.
    let createPhysicallyBasedStaticMesh indexData (mesh : Assimp.Mesh) =

        // populate vertex data and bounds
        let vertexData = Array.zeroCreate<single> (mesh.Vertices.Count * StaticVertexFieldCount)
        let mutable positionMin = v3Zero
        let mutable positionMax = v3Zero
        for i in 0 .. dec mesh.Vertices.Count do
            let v = i * StaticVertexFieldCount
            let position = if i < mesh.VertexCount then mesh.Vertices[i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords = if mesh.TextureCoordinateChannelCount >= 1 && i < mesh.TextureCoordinateChannels[0].Capacity then mesh.TextureCoordinateChannels[0][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords2 = if mesh.TextureCoordinateChannelCount >= 2 && i < mesh.TextureCoordinateChannels[1].Capacity then mesh.TextureCoordinateChannels[1][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords3 = if mesh.TextureCoordinateChannelCount >= 3 && i < mesh.TextureCoordinateChannels[2].Capacity then mesh.TextureCoordinateChannels[2][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let normal = if i < mesh.Normals.Count then mesh.Normals[i] else Assimp.Vector3D (0.5f, 0.5f, 1.0f)
            let tangent = if i < mesh.Tangents.Count then mesh.Tangents[i] else Assimp.Vector3D (0.5f, 1.0f, 0.5f)
            let color = if mesh.VertexColorChannelCount >= 1 && i < mesh.VertexColorChannels[0].Count then mesh.VertexColorChannels[0][i] else Assimp.Color4D (0.0f, 0.0f, 0.0f, 0.0f)
            vertexData[v] <- position.X
            vertexData[v+1] <- position.Y
            vertexData[v+2] <- position.Z
            vertexData[v+3] <- texCoords.X
            vertexData[v+4] <- 1.0f - texCoords.Y
            vertexData[v+5] <- texCoords2.X
            vertexData[v+6] <- 1.0f - texCoords2.Y
            vertexData[v+7] <- texCoords3.X
            vertexData[v+8] <- 1.0f - texCoords3.Y
            vertexData[v+9] <- normal.X
            vertexData[v+10] <- normal.Y
            vertexData[v+11] <- normal.Z
            vertexData[v+12] <- tangent.X
            vertexData[v+13] <- tangent.Y
            vertexData[v+14] <- tangent.Z
            vertexData[v+15] <- getTangentHandedness mesh i
            vertexData[v+16] <- color.R
            vertexData[v+17] <- color.G
            vertexData[v+18] <- color.B
            vertexData[v+19] <- color.A
            positionMin.X <- min positionMin.X position.X
            positionMin.Y <- min positionMin.Y position.Y
            positionMin.Z <- min positionMin.Z position.Z
            positionMax.X <- max positionMax.X position.X
            positionMax.Y <- max positionMax.Y position.Y
            positionMax.Z <- max positionMax.Z position.Z
        let bounds = box3 positionMin (positionMax - positionMin)

        // fin
        (vertexData, indexData, bounds)

    /// Create the morph target offsets of an assimp mesh, by vertex and then by morph target, each offset being a
    /// position, normal and tangent offset padded to four floats apiece.
    let createPhysicallyBasedMorphTargetOffsets (mesh : Assimp.Mesh) =
        let morphTargets = mesh.MeshAnimationAttachments
        let targetCount = morphTargets.Count
        let offsetData = Array.zeroCreate<single> (max 1 (mesh.VertexCount * targetCount) * 12) // one at least to bind
        for t in 0 .. dec targetCount do
            let morphTarget = morphTargets[t]
            for v in 0 .. dec mesh.VertexCount do
                let o = (v * targetCount + t) * 12
                if v < morphTarget.Vertices.Count then
                    let delta = morphTarget.Vertices[v] - mesh.Vertices[v]
                    offsetData[o] <- delta.X; offsetData[o+1] <- delta.Y; offsetData[o+2] <- delta.Z
                if v < morphTarget.Normals.Count && v < mesh.Normals.Count then
                    let delta = morphTarget.Normals[v] - mesh.Normals[v]
                    offsetData[o+4] <- delta.X; offsetData[o+5] <- delta.Y; offsetData[o+6] <- delta.Z
                if v < morphTarget.Tangents.Count && v < mesh.Tangents.Count then
                    let delta = morphTarget.Tangents[v] - mesh.Tangents[v]
                    offsetData[o+8] <- delta.X; offsetData[o+9] <- delta.Y; offsetData[o+10] <- delta.Z
        (targetCount, offsetData)

    /// Create physically-based animated mesh from an assimp mesh.
    let createPhysicallyBasedAnimatedMesh indexData (mesh : Assimp.Mesh) =

        // populate vertex data (except bone) and bounds
        let boneIdsOffset = 20
        let weightsOffset = 24
        let vertexData = Array.zeroCreate<single> (mesh.Vertices.Count * AnimatedVertexFieldCount)
        let mutable positionMin = v3Zero
        let mutable positionMax = v3Zero
        for i in 0 .. dec mesh.Vertices.Count do
            let v = i * AnimatedVertexFieldCount
            let position = if i < mesh.VertexCount then mesh.Vertices[i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords = if mesh.TextureCoordinateChannelCount >= 1 && i < mesh.TextureCoordinateChannels[0].Capacity then mesh.TextureCoordinateChannels[0][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords2 = if mesh.TextureCoordinateChannelCount >= 2 && i < mesh.TextureCoordinateChannels[1].Capacity then mesh.TextureCoordinateChannels[1][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let texCoords3 = if mesh.TextureCoordinateChannelCount >= 3 && i < mesh.TextureCoordinateChannels[2].Capacity then mesh.TextureCoordinateChannels[2][i] else Assimp.Vector3D (0.0f, 0.0f, 0.0f)
            let normal = if i < mesh.Normals.Count then mesh.Normals[i] else Assimp.Vector3D (0.0f, 0.0f, 1.0f)
            let tangent = if i < mesh.Tangents.Count then mesh.Tangents[i] else Assimp.Vector3D (1.0f, 0.0f, 0.0f)
            let color = if mesh.VertexColorChannelCount >= 1 && i < mesh.VertexColorChannels[0].Count then mesh.VertexColorChannels[0][i] else Assimp.Color4D (0.0f, 0.0f, 0.0f, 0.0f)
            vertexData[v] <- position.X
            vertexData[v+1] <- position.Y
            vertexData[v+2] <- position.Z
            vertexData[v+3] <- texCoords.X
            vertexData[v+4] <- 1.0f - texCoords.Y
            vertexData[v+5] <- texCoords2.X
            vertexData[v+6] <- 1.0f - texCoords2.Y
            vertexData[v+7] <- texCoords3.X
            vertexData[v+8] <- 1.0f - texCoords3.Y
            vertexData[v+9] <- normal.X
            vertexData[v+10] <- normal.Y
            vertexData[v+11] <- normal.Z
            vertexData[v+12] <- tangent.X
            vertexData[v+13] <- tangent.Y
            vertexData[v+14] <- tangent.Z
            vertexData[v+15] <- getTangentHandedness mesh i
            vertexData[v+16] <- color.R
            vertexData[v+17] <- color.G
            vertexData[v+18] <- color.B
            vertexData[v+19] <- color.A
            vertexData[v+20] <- -1.0f // boneIdsOffset
            vertexData[v+21] <- -1.0f
            vertexData[v+22] <- -1.0f
            vertexData[v+23] <- -1.0f
            vertexData[v+24] <- 0.0f // weightsOffset
            vertexData[v+25] <- 0.0f
            vertexData[v+26] <- 0.0f
            vertexData[v+27] <- 0.0f
            positionMin.X <- min positionMin.X position.X
            positionMin.Y <- min positionMin.Y position.Y
            positionMin.Z <- min positionMin.Z position.Z
            positionMax.X <- max positionMax.X position.X
            positionMax.Y <- max positionMax.Y position.Y
            positionMax.Z <- max positionMax.Z position.Z
        let bounds = box3 positionMin (positionMax - positionMin)

        // populate vertex bone data
        for boneIndex in 0 .. dec mesh.Bones.Count do
            let weights = mesh.Bones[boneIndex].VertexWeights
            let weightsCount = mesh.Bones[boneIndex].VertexWeights.Count
            for weightIndex in 0 .. dec weightsCount do
                let vertexId = weights[weightIndex].VertexID
                let vertexOffset = vertexId * AnimatedVertexFieldCount
                let weight = weights[weightIndex].Weight
                if weight > 0.0f then

                    // find a free slot to specify the current index and weight (free slots are designated as -1.0f index above)
                    let mutable found = false
                    let mutable i = 0
                    while not found && i < 4 do
                        if vertexData[vertexOffset+boneIdsOffset+i] = single boneIndex then // already found
                            found <- true
                        elif vertexData[vertexOffset+boneIdsOffset+i] < 0.0f then // found free slot
                            vertexData[vertexOffset+boneIdsOffset+i] <- single boneIndex
                            vertexData[vertexOffset+weightsOffset+i] <- weight
                            found <- true
                        else i <- inc i

                    // when all slots are allocated, replace the index and weight of the lowest-weight entry iff the current weight is higher
                    if not found then
                        let mutable lowestOpt = ValueNone
                        for i in 0 .. dec 4 do
                            match lowestOpt with
                            | ValueSome lowest ->
                                if vertexData[vertexOffset+weightsOffset+i] < vertexData[vertexOffset+weightsOffset+lowest] then
                                    lowestOpt <- ValueSome i
                            | ValueNone -> lowestOpt <- ValueSome i
                        match lowestOpt with
                        | ValueSome lowest ->
                            if vertexData[vertexOffset+weightsOffset+lowest] < weight then
                                vertexData[vertexOffset+boneIdsOffset+lowest] <- single boneIndex
                                vertexData[vertexOffset+weightsOffset+lowest] <- weight
                        | ValueNone -> failwithumf ()

        // fin
        (vertexData, indexData, bounds)

    /// Create physically-based static geometry from a mesh.
    let createPhysicallyBasedStaticGeometry primitiveTopology (vertexData : single Memory) (indexData : int Memory) bounds contextOpt =

        // compute vertices
        let vertices = Array.zeroCreate (vertexData.Length / StaticVertexFieldCount)
        let vertexSpan = vertexData.Span
        for i in 0 .. dec vertices.Length do
            let j = i * StaticVertexFieldCount
            vertices[i] <- v3 vertexSpan[j] vertexSpan[j+1] vertexSpan[j+2]

        // create indices
        let indices = indexData.ToArray ()

        // make buffers
        let (vertices, indices, vertexBuffer, instanceBuffer, indexBuffer, occluderOpt) =

            // make renderable
            match contextOpt with
            | Some context ->

                // create buffers
                let vertexBuffer = VulkanBuffer.createVertexStagedFromMemory "Physically Based Static Geometry Vertex Buffer" false vertexData context
                let instanceBuffer = VulkanBuffer.create "Physically Based Static Geometry Instance Buffer" Instance (Constants.Render.InstanceFieldCount * sizeof<single>) context
                let indexBuffer = VulkanBuffer.createIndexStagedFromMemory "Physically Based Static Geometry Index Buffer" indexData context

                // prepare instance buffer
                let instanceData = Array.zeroCreate Constants.Render.InstanceFieldCount
                m4Identity.ToArray (instanceData, 0)
                VulkanBuffer.uploadArray instanceData instanceBuffer context
                
                // attempt to make occluder
                let occluderOpt = if primitiveTopology = VkPrimitiveTopology.TriangleList then Occluder.tryMake vertices indices else ValueNone

                // fin
                ([||], [||], vertexBuffer, instanceBuffer, indexBuffer, occluderOpt)

            // fake buffers
            | None -> (vertices, indices, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>, ValueNone)

        // make physically-based geometry
        let geometry =
            { Bounds = bounds
              PrimitiveTopology = primitiveTopology
              ElementCount = indexData.Length
              Vertices = vertices
              Indices = indices
              TrianglesCached = None
              VertexBuffer = vertexBuffer
              InstanceBuffer = instanceBuffer
              IndexBuffer = indexBuffer
              OccluderOpt = occluderOpt
              MorphTargetsOpt = ValueNone }

        // fin
        geometry

    /// Create physically-based full screen geometry.
    let createPhysicallyBasedFullScreenGeometry contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedFullScreenMesh ()
        createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create physically-based quad geometry.
    let createPhysicallyBasedQuadGeometry contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedQuadMesh ()
        createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create physically-based particle geometry.
    let createPhysicallyBasedParticleGeometry contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedParticleMesh ()
        createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create physically-based billboard geometry.
    let createPhysicallyBasedBillboardGeometry contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedBillboardMesh ()
        createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create a mesh for physically-based water, a square patch of uniform cells one unit across, which the water's
    /// grid tiles at doubling scales out from the eye.
    let createPhysicallyBasedWaterMesh () =

        // make vertex data, facing up, at whole cell coordinates so that the water shader can tell which vertices to
        // morph onto the next coarser level's
        let cellsAcross = Constants.Water.GridPatchCells
        let verticesAcross = inc cellsAcross
        let vertexData = Array.zeroCreate<single> (verticesAcross * verticesAcross * StaticVertexFieldCount)
        for j in 0 .. dec verticesAcross do
            for i in 0 .. dec verticesAcross do
                let offset = (j * verticesAcross + i) * StaticVertexFieldCount
                vertexData[offset] <- single i // position
                vertexData[offset + 2] <- single j
                vertexData[offset + 10] <- 1.0f // normal
                vertexData[offset + 12] <- 1.0f // tangent
                vertexData[offset + 15] <- 1.0f // tangent handedness

        // make index data, wound to face up
        let indexData = Array.zeroCreate<int> (cellsAcross * cellsAcross * 6)
        for j in 0 .. dec cellsAcross do
            for i in 0 .. dec cellsAcross do
                let offset = (j * cellsAcross + i) * 6
                let v00 = j * verticesAcross + i
                let v10 = v00 + 1
                let v01 = v00 + verticesAcross
                let v11 = v01 + 1
                indexData[offset] <- v00
                indexData[offset + 1] <- v01
                indexData[offset + 2] <- v10
                indexData[offset + 3] <- v10
                indexData[offset + 4] <- v01
                indexData[offset + 5] <- v11

        // make bounds
        let bounds = box3 v3Zero (v3 (single cellsAcross) 0.0f (single cellsAcross))

        // fin
        (vertexData, indexData, bounds)

    /// Create physically-based water geometry.
    let createPhysicallyBasedWaterGeometry contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedWaterMesh ()
        createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create physically-based static geometry from an assimp mesh.
    let createPhysicallyBasedStaticGeometryFromMesh indexData (mesh : Assimp.Mesh) contextOpt =
        match createPhysicallyBasedStaticMesh indexData mesh with
        | (vertexData, indexData, bounds) -> createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds contextOpt

    /// Create physically-based animated geometry from a mesh.
    let createPhysicallyBasedAnimatedGeometry primitiveTopology (vertexData : single Memory) (indexData : int Memory) bounds morphTargetCount (morphTargetOffsetData : single array) contextOpt =

        // make buffers
        let (vertices, indices, vertexBuffer, instanceBuffer, indexBuffer, morphTargetsOpt) =

            // make renderable
            match contextOpt with
            | Some context ->

                // create buffers
                let vertexBuffer = VulkanBuffer.createVertexStagedFromMemory "Physically Based Animated Geometry Vertex Buffer" false vertexData context
                let instanceBuffer = VulkanBuffer.create "Physically Based Animated Geometry Instance Buffer" Instance (Constants.Render.InstanceFieldCount * sizeof<single>) context
                let indexBuffer = VulkanBuffer.createIndexStagedFromMemory "Physically Based Animated Geometry Index Buffer" indexData context

                // prepare instance buffer
                let instanceData = Array.zeroCreate Constants.Render.InstanceFieldCount
                m4Identity.ToArray (instanceData, 0)
                VulkanBuffer.uploadArray instanceData instanceBuffer context

                // create morph target offset buffer, read by shaders as a storage buffer
                let morphTargetOffsetBuffer = VulkanBuffer.create "Physically Based Animated Geometry Morph Target Offset Buffer" Storage (morphTargetOffsetData.Length * sizeof<single>) context
                VulkanBuffer.uploadArray morphTargetOffsetData morphTargetOffsetBuffer context
                let morphTargets = { TargetCount = morphTargetCount; OffsetBuffer = morphTargetOffsetBuffer }

                // fin
                ([||], [||], vertexBuffer, instanceBuffer, indexBuffer, ValueSome morphTargets)

            // fake buffers
            | None ->

                // compute vertices
                let vertices = Array.zeroCreate (vertexData.Length / AnimatedVertexFieldCount)
                let vertexData = vertexData.Span
                for i in 0 .. dec vertices.Length do
                    let j = i * AnimatedVertexFieldCount
                    let vertex = v3 vertexData[j] vertexData[j+1] vertexData[j+2]
                    vertices[i] <- vertex

                // create indices
                let indices = indexData.ToArray ()

                // fin
                (vertices, indices, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>, ValueNone)

        // make physically-based geometry
        let geometry =
            { Bounds = bounds
              PrimitiveTopology = primitiveTopology
              ElementCount = indexData.Length
              Vertices = vertices
              Indices = indices
              TrianglesCached = None
              VertexBuffer = vertexBuffer
              InstanceBuffer = instanceBuffer
              IndexBuffer = indexBuffer
              OccluderOpt = ValueNone
              MorphTargetsOpt = morphTargetsOpt }

        // fin
        geometry

    /// Create physically-based animated geometry from an assimp mesh.
    let createPhysicallyBasedAnimatedGeometryFromMesh indexData sharesMorphTargets (mesh : Assimp.Mesh) contextOpt =
        let (vertexData, indexData, bounds) = createPhysicallyBasedAnimatedMesh indexData mesh
        let (morphTargetCount, morphTargetOffsetData) =
            if sharesMorphTargets // NOTE: only meshes sharing the morph targets of the model's first mesh animate them.
            then createPhysicallyBasedMorphTargetOffsets mesh
            else (0, Array.zeroCreate<single> 12) // one offset at least to bind
        createPhysicallyBasedAnimatedGeometry
            VkPrimitiveTopology.TriangleList (vertexData.AsMemory ()) (indexData.AsMemory ()) bounds morphTargetCount morphTargetOffsetData contextOpt

    // retain the source data needed to identify shared geometry
    type private StaticGeometryEntry =
        { SourceMesh : Assimp.Mesh
          SourceIndices : int array
          StaticGeometry : PhysicallyBasedGeometry }

    /// Create physically-based static geometries from an assimp scene.
    /// OPTIMIZATION: duplicate geometry is detected and deduplicated here, which does have some run-time cost.
    let createPhysicallyBasedStaticGeometries (scene : Assimp.Scene) contextOpt =

        // keep the original indices for comparison even when renderable geometry discards its CPU copy
        let meshAndGeometryLists =
            Dictionary<int * int * Assimp.BoundingBox, StaticGeometryEntry List> HashIdentity.Structural
        let geometries = SList.make ()
        for i in 0 .. dec scene.Meshes.Count do

            // find candidates by populated size and bounds
            let indexDataEntry = scene.Metadata["IndexData" + string i]
            let indexData = indexDataEntry.Data :?> int array
            let mesh = scene.Meshes[i]
            let key = (mesh.VertexCount, indexData.Length, mesh.BoundingBox)
            let meshAndGeometryListOpt = Dictionary.tryFind key meshAndGeometryLists

            // share only when the indices and all static vertex inputs agree
            let mutable found = false
            match meshAndGeometryListOpt with
            | Some (meshAndGeometry : StaticGeometryEntry List) ->
                let mutable enr = meshAndGeometry.GetEnumerator ()
                while not found && enr.MoveNext () do
                    let entry = enr.Current
                    let meshCached = entry.SourceMesh
                    if  Enumerable.SequenceEqual (entry.SourceIndices, indexData) &&
                        Enumerable.SequenceEqual (meshCached.Vertices, mesh.Vertices) &&
                        Enumerable.SequenceEqual (meshCached.Normals, mesh.Normals) &&
                        Enumerable.SequenceEqual (meshCached.Tangents, mesh.Tangents) &&
                        Enumerable.SequenceEqual (meshCached.BiTangents, mesh.BiTangents) &&
                        meshCached.TextureCoordinateChannelCount = mesh.TextureCoordinateChannelCount &&
                        Enumerable.SequenceEqual (meshCached.TextureCoordinateChannels[0], mesh.TextureCoordinateChannels[0]) &&
                        Enumerable.SequenceEqual (meshCached.TextureCoordinateChannels[1], mesh.TextureCoordinateChannels[1]) &&
                        Enumerable.SequenceEqual (meshCached.TextureCoordinateChannels[2], mesh.TextureCoordinateChannels[2]) &&
                        meshCached.VertexColorChannelCount = mesh.VertexColorChannelCount &&
                        (mesh.VertexColorChannelCount = 0 ||
                         Enumerable.SequenceEqual (meshCached.VertexColorChannels[0], mesh.VertexColorChannels[0])) then
                        geometries.Add entry.StaticGeometry
                        found <- true
            | None -> ()

            // cache distinct geometry for later meshes in this scene
            if not found then
                let geometry = createPhysicallyBasedStaticGeometryFromMesh indexData mesh contextOpt
                let entry = { SourceMesh = mesh; SourceIndices = indexData; StaticGeometry = geometry }
                match meshAndGeometryListOpt with
                | Some meshesAndGeometries -> meshesAndGeometries.Add entry
                | None -> meshAndGeometryLists[key] <- List [entry]
                geometries.Add geometry

        // return one geometry per mesh in scene order
        geometries

    /// Create physically-based animated geometries from an assimp scene.
    /// TODO: consider deduplicating geometry like in createPhysicallyBasedStaticGeometries?
    let createPhysicallyBasedAnimatedGeometries (scene : Assimp.Scene) contextOpt =
        let geometries = SList.make ()
        for i in 0 .. dec scene.Meshes.Count do
            let indexDataEntry = scene.Metadata["IndexData" + string i]
            let indexData = indexDataEntry.Data :?> int array
            let mesh = scene.Meshes[i]
            let geometry = createPhysicallyBasedAnimatedGeometryFromMesh indexData (scene.SharesMorphTargets i) mesh contextOpt
            geometries.Add geometry
        geometries

    /// Create physically-based terrain geometry from a mesh.
    let createPhysicallyBasedTerrainGeometry primitiveTopology (vertexData : single Memory) (indexData : int Memory) bounds contextOpt =

        // make buffers
        let (vertices, indices, vertexBuffer, instanceBuffer, indexBuffer) =

            // make renderable
            match contextOpt with
            | Some context ->

                // create buffers, the vertex buffer read by shaders as storage at the points of the patches' grids
                let vertexBuffer = VulkanBuffer.createVertexStagedFromMemory "Physically Based Terrain Geometry Vertex Buffer" true vertexData context
                let instanceBuffer = VulkanBuffer.create "Physically Based Terrain Geometry Instance Buffer" Instance (Constants.Render.InstanceFieldCount * sizeof<single>) context
                let indexBuffer = VulkanBuffer.createIndexStagedFromMemory "Physically Based Terrain Geometry Index Buffer" indexData context

                // prepare instance buffer
                let instanceData = Array.zeroCreate Constants.Render.InstanceFieldCount
                m4Identity.ToArray (instanceData, 0)
                VulkanBuffer.uploadArray instanceData instanceBuffer context
                
                // fin
                ([||], [||], vertexBuffer, instanceBuffer, indexBuffer)

            // fake buffers
            | None ->

                // compute vertices
                let vertices = Array.zeroCreate (vertexData.Length / TerrainVertexFieldCount)
                let vertexData = vertexData.Span
                for i in 0 .. dec vertices.Length do
                    let j = i * TerrainVertexFieldCount
                    let vertex = v3 vertexData[j] vertexData[j+1] vertexData[j+2]
                    vertices[i] <- vertex

                // create indices
                let indices = indexData.ToArray ()

                // fin
                (vertices, indices, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>, Unchecked.defaultof<VulkanBuffer>)

        // make physically-based geometry
        let geometry =
            { Bounds = bounds
              PrimitiveTopology = primitiveTopology
              ElementCount = indexData.Length
              Vertices = vertices
              Indices = indices
              TrianglesCached = None
              VertexBuffer = vertexBuffer
              InstanceBuffer = instanceBuffer
              IndexBuffer = indexBuffer
              OccluderOpt = ValueNone
              MorphTargetsOpt = ValueNone }

        // fin
        geometry

    /// Destroy physically-based geometry resources.
    let destroyPhysicallyBasedGeometry geometry context =
        VulkanBuffer.destroy geometry.VertexBuffer context
        VulkanBuffer.destroy geometry.InstanceBuffer context
        VulkanBuffer.destroy geometry.IndexBuffer context
        match geometry.MorphTargetsOpt with
        | ValueSome morphTargets -> VulkanBuffer.destroy morphTargets.OffsetBuffer context
        | ValueNone -> ()

    /// Destroy physically-based model resources.
    /// NOTE: models are created via a PhysicallyBasedSceneClient instance.
    let destroyPhysicallyBasedModel (model : PhysicallyBasedModel) context =
        for surface in model.Surfaces do
            destroyPhysicallyBasedGeometry surface.PhysicallyBasedGeometry context

    /// Create a box filter pipeline.
    let createFilterBoxPipeline shaderPath colorAttachmentFormat =

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [||]

        // make pipeline
        let filterBoxPipeline =
            { FilterBoxPipeline.Pipeline = pipeline }

        // fin
        filterBoxPipeline

    /// Destroy a box filter pipeline.
    let destroyFilterBoxPipeline (filterBoxPipeline : FilterBoxPipeline) context =
        Pipeline.destroy filterBoxPipeline.Pipeline context

    /// Draw the box filter pass of a physically-based surface.
    let drawFilterBoxSurface
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterBoxPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify texture
            let mutable textureDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 inputTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&textureDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a down-sampler filter pipeline.
    let createFilterDownSamplePipeline shaderFilePath colorAttachmentFormats =

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // colorTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // depthTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // filteredSampler
                [||] colorAttachmentFormats None
                [||]

        // make pipeline
        let filterDownSamplePipeline =
            { FilterDownSamplePipeline.Pipeline = pipeline }

        // fin
        filterDownSamplePipeline

    /// Destroy a down-sample filter pipeline.
    let destroyFilterDownSamplePipeline (downSamplePipeline : FilterDownSamplePipeline) context =
        Pipeline.destroy downSamplePipeline.Pipeline context

    /// Draw the down-sample filter pass of a physically-based surface.
    let drawFilterDownSampleSurface
        (colorTexture : Texture)
        (depthTexture : Texture)
        (filteredSampler : Sampler)
        (colorAttachment : VkImageView)
        (depthAttachment : VkImageView)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterDownSamplePipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify textures
            let mutable texturesDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 colorTexture vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment; depthAttachment|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&texturesDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an up-sampler filter pipeline.
    let createFilterUpSamplePipeline shaderFilePath colorAttachmentFormat =

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // downSampledColorTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // downSampledDepthTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // depthTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [||]

        // make pipeline
        let filterUpSamplePipeline =
            { FilterUpSamplePipeline.Pipeline = pipeline }

        // fin
        filterUpSamplePipeline

    /// Destroy a up-sample filter pipeline.
    let destroyFilterUpSamplePipeline (upSamplePipeline : FilterUpSamplePipeline) context =
        Pipeline.destroy upSamplePipeline.Pipeline context

    /// Draw the up-sample filter pass of a physically-based surface.
    let drawFilterUpSampleSurface
        (downSampledColorTexture : Texture)
        (downSampledDepthTexture : Texture)
        (depthTexture : Texture)
        (filteredSampler : Sampler)
        (colorAttachment : VkImageView)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterUpSamplePipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify textures
            let mutable texturesDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 downSampledColorTexture vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 downSampledDepthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&texturesDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an esm guassian filter pipeline.
    let createFilterGaussianEsmPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let gaussianEsmUniform = VulkanBuffer.create "Filter Gaussian Esm Uniform" Uniform sizeof<GaussianEsmStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterGaussianEsmShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1|] // gaussianEsm
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|gaussianEsmUniform|]

        // make pipeline
        let filterGaussianEsmPipeline =
            { GaussianEsmUniform = gaussianEsmUniform
              Pipeline = pipeline }

        // fin
        filterGaussianEsmPipeline

    /// Destroy an esm gaussian filter pipeline.
    let destroyFilterGaussianEsmPipeline (gaussianEsmPipeline : FilterGaussianEsmPipeline) context =
        Pipeline.destroy gaussianEsmPipeline.Pipeline context

    /// Draw the esm gaussian filter pass of a physically-based surface.
    let drawFilterGaussianEsmSurface
        (scale : Vector2)
        (radius : single)
        (esmImageView : VkImageView)
        (filteredSampler : Sampler)
        (colorAttachment : VkImageView)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterGaussianEsmPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify gaussianEsm
            let mutable gaussianEsmDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                let gaussianEsm = GaussianEsmStruct (scale = scale, radius = radius)
                VulkanBuffer.uploadValue gaussianEsm pipeline.GaussianEsmUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.GaussianEsmUniform vkSet

            // specify image views
            let mutable imageViewsDescriptorSet = Pipeline.specifyDescriptorSet 1 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledImageView 0 0 esmImageView vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 2 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet

            // set up render
            let clearColor = Color (1.0f, Single.MaxValue, 0.0f, 0.0f) // TODO: P1: make derived from constant.
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment|] None renderArea (ClearAttachments clearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&gaussianEsmDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&imageViewsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 2u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a depth-of-field guassian filter pipeline.
    let createFilterGaussianDofPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let gaussianDofUniform = VulkanBuffer.create "Filter Gaussian Dof Uniform" Uniform sizeof<GaussianDofStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterGaussianDofShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1|] // gaussianDof
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|gaussianDofUniform|]

        // make pipeline
        let filterGaussianDofPipeline =
            { GaussianDofUniform = gaussianDofUniform
              Pipeline = pipeline }

        // fin
        filterGaussianDofPipeline

    /// Destroy a depth-of-field gaussian filter pipeline.
    let destroyFilterGaussianDofPipeline (gaussianDofPipeline : FilterGaussianDofPipeline) context =
        Pipeline.destroy gaussianDofPipeline.Pipeline context

    /// Draw the depth-of-field gaussian filter pass of a physically-based surface.
    let drawFilterGaussianDofSurface
        (scale : Vector2)
        (radius : single)
        (dofImageView : VkImageView)
        (filteredSampler : Sampler)
        (colorAttachment : VkImageView)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterGaussianDofPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify gaussianDof
            let mutable gaussianDofDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                let gaussianDof = GaussianDofStruct (scale = scale, radius = radius)
                VulkanBuffer.uploadValue gaussianDof pipeline.GaussianDofUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.GaussianDofUniform vkSet

            // specify image views
            let mutable imageViewsDescriptorSet = Pipeline.specifyDescriptorSet 1 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledImageView 0 0 dofImageView vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 2 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet

            // set up render
            let clearColor = Color (1.0f, Single.MaxValue, 0.0f, 0.0f) // TODO: P1: make derived from constant.
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment|] None renderArea (ClearAttachments clearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&gaussianDofDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&imageViewsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 2u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a depth-of-field adaptation filter pipeline.
    let createFilterDepthOfFieldAdaptationPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let depthOfFieldAdaptationUniform = VulkanBuffer.create "Filter Depth Of Field Adaptation Uniform" Uniform sizeof<DepthOfFieldAdaptationStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterDepthOfFieldAdaptationShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // depthOfFieldAdaptation
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // focalDepthTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] None
                [|depthOfFieldAdaptationUniform|]

        // make pipeline
        let filterDepthOfFieldAdaptationPipeline =
            { DepthOfFieldAdaptationUniform = depthOfFieldAdaptationUniform
              Pipeline = pipeline }

        // fin
        filterDepthOfFieldAdaptationPipeline

    /// Destroy a depth-of-field adaptation filter pipeline.
    let destroyFilterDepthOfFieldAdaptationPipeline (depthOfFieldAdaptationPipeline : FilterDepthOfFieldAdaptationPipeline) context =
        Pipeline.destroy depthOfFieldAdaptationPipeline.Pipeline context

    /// Draw the depth-of-field adaptation filter pass of a physically-based surface, writing the adapted focal depth
    /// moved toward the sampled one by the given amount, or set to it when not adapted previously.
    let drawFilterDepthOfFieldAdaptationSurface
        (focalPoint : Vector2)
        (focalRadius : single)
        (aspectRatio : single)
        (adaptedPreviously : bool)
        (focalAdaptation : single)
        (depthTexture : Texture)
        (focalDepthTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterDepthOfFieldAdaptationPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify depth-of-field adaptation
                let depthOfFieldAdaptation =
                    DepthOfFieldAdaptationStruct
                        (focalPoint = focalPoint,
                         focalRadius = focalRadius,
                         aspectRatio = aspectRatio,
                         adaptedPreviously = (if adaptedPreviously then 1 else 0),
                         focalAdaptation = focalAdaptation)
                VulkanBuffer.uploadValue depthOfFieldAdaptation pipeline.DepthOfFieldAdaptationUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.DepthOfFieldAdaptationUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 focalDepthTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a depth-of-field filter pipeline.
    let createFilterDepthOfFieldPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let depthOfFieldUniform = VulkanBuffer.create "Filter Depth Of Field Uniform" Uniform sizeof<DepthOfFieldStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterDepthOfFieldShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // depthOfField
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // focalDepthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // blurredTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1|] // unblurredTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // unfilteredSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [|depthOfFieldUniform|]

        // make pipeline
        let filterDepthOfFieldPipeline =
            { DepthOfFieldUniform = depthOfFieldUniform
              Pipeline = pipeline }

        // fin
        filterDepthOfFieldPipeline

    /// Destroy a tone-mapping filter pipeline.
    let destroyFilterDepthOfFieldPipeline (depthOfFieldPipeline : FilterDepthOfFieldPipeline) context =
        Pipeline.destroy depthOfFieldPipeline.Pipeline context

    /// Draw the depth-of-field filter pass of a physically-based surface.
    let drawFilterDepthOfFieldSurface
        (focalType : int)
        (nearStrength : single)
        (farStrength : single)
        (nearDistance : single)
        (farDistance : single)
        (focalDistance : single)
        (aperture : single)
        (depthTexture : Texture)
        (focalDepthTexture : Texture)
        (blurredTexture : Texture)
        (unblurredTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterDepthOfFieldPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify depth-of-field
                let depthOfField =
                    DepthOfFieldStruct
                        (focalType = focalType,
                         nearStrength = nearStrength,
                         farStrength = farStrength,
                         nearDistance = nearDistance,
                         farDistance = farDistance,
                         focalDistance = focalDistance,
                         aperture = aperture)
                VulkanBuffer.uploadValue depthOfField pipeline.DepthOfFieldUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.DepthOfFieldUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 focalDepthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 blurredTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 unblurredTexture vkSet

            // specify samplers
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a bloom down-sample filter pipeline.
    let createFilterBloomDownSamplePipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let bloomDownSampleUniform = VulkanBuffer.create "Filter Bloom Down Sample Uniform" Uniform sizeof<BloomDownSampleStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterBloomDownSampleShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // bloomDownSample
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|bloomDownSampleUniform|]

        // make pipeline
        let filterBloomDownSamplePipeline =
            { BloomDownSampleUniform = bloomDownSampleUniform
              Pipeline = pipeline }

        // fin
        filterBloomDownSamplePipeline

    /// Destroy a bloom down-sample filter pipeline.
    let destroyFilterBloomDownSamplePipeline (bloomDownSamplePipeline : FilterBloomDownSamplePipeline) context =
        Pipeline.destroy bloomDownSamplePipeline.Pipeline context

    /// Draw the bloom down-sample filter passes of a physically-based surface.
    let drawFilterBloomDownSampleSurfaces
        (karisAverageEnabled : bool)
        (inputResolution : Vector2i)
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachments : Texture array)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterBloomDownSamplePipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // draw down-sample levels
            for i in 0 .. dec Constants.Render.BloomSampleLevels do

                // compute source resolution and texture
                let sourceResolution = v2i (inputResolution.X >>> i) (inputResolution.Y >>> i)
                let sourceTexture = if i = 0 then inputTexture else colorAttachments[dec i]

                // compute target resolution and texture
                let targetResolution = v2i (resolution.X >>> i) (resolution.Y >>> i)
                let targetTexture = colorAttachments[i]

                // transition target to write
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite targetTexture context.RenderCommandBuffer

                // specify uniforms
                let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                    // specify bloom down-sample
                    let karisAverageEnabledInt = if karisAverageEnabled then 1 else 0
                    let bloomDownSample = BloomDownSampleStruct (karisAverageEnabled = karisAverageEnabledInt, sampleLevel = i, sourceResolution = sourceResolution.V2)
                    VulkanBuffer.uploadValue bloomDownSample pipeline.BloomDownSampleUniform context
                    Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.BloomDownSampleUniform vkSet

                    // specify input texture
                    Pipeline.writeDescriptorSampledTexture 1 0 sourceTexture vkSet

                // specify sampler
                let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                    Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

                // set up render
                let mutable renderArea = VkRect2D (0, 0, uint targetResolution.X, uint targetResolution.Y)
                let mutable vkViewport = Hl.makeViewport false renderArea
                Hl.withRenderingInfo [|targetTexture.ImageView|] None renderArea DontCareAttachments true $ fun renderingInfo ->
                    let mutable renderingInfo = renderingInfo
                    DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
                DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
                DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

                // set up pipeline
                DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

                // bind vertex and index buffers
                let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
                let vertexOffsets = [|0UL; 0UL|]
                use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
                use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
                DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
                DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

                // bind descriptor sets
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

                // draw
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

                // tear down render
                DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

                // report drawing
                Hl.reportDrawCall 1 true

                // advance pipeline
                Pipeline.advance pipeline.Pipeline
                
                // transition target to read
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead targetTexture context.RenderCommandBuffer

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a bloom up-sample filter pipeline.
    let createFilterBloomUpSamplePipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let bloomUpSampleUniform = VulkanBuffer.create "Filter Bloom Up Sample Uniform" Uniform sizeof<BloomUpSampleStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterBloomUpSampleShaderFilePath
                [|VulkanSummation|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // bloomUpSample
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|bloomUpSampleUniform|]

        // make pipeline
        let filterBloomUpSamplePipeline =
            { BloomUpSampleUniform = bloomUpSampleUniform
              Pipeline = pipeline }

        // fin
        filterBloomUpSamplePipeline

    /// Destroy a bloom up-sample filter pipeline.
    let destroyFilterBloomUpSamplePipeline (bloomUpSamplePipeline : FilterBloomUpSamplePipeline) context =
        Pipeline.destroy bloomUpSamplePipeline.Pipeline context

    /// Draw the bloom up-sample filter passes of a physically-based surface.
    let drawFilterBloomUpSampleSurfaces
        (radius : single)
        (inputTextures : Texture array)
        (inputSampler : Sampler)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterBloomUpSamplePipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanSummation CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // draw up-sample levels
            for i in dec Constants.Render.BloomSampleLevels .. -1 .. 1 do

                // compute source texture
                let sourceTexture = inputTextures[i]

                // compute target resolution and texture
                let targetResolution = v2i (resolution.X >>> i) (resolution.Y >>> i)
                let targetTexture = inputTextures[dec i]

                // transition target to write
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite targetTexture context.RenderCommandBuffer

                // specify uniforms
                let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                    // specify bloom up-sample
                    let bloomUpSample = BloomUpSampleStruct (radius = radius)
                    VulkanBuffer.uploadValue bloomUpSample pipeline.BloomUpSampleUniform context
                    Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.BloomUpSampleUniform vkSet

                    // specify input texture
                    Pipeline.writeDescriptorSampledTexture 1 0 sourceTexture vkSet

                // specify sampler
                let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                    Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

                // set up render
                let mutable renderArea = VkRect2D (0, 0, uint targetResolution.X, uint targetResolution.Y)
                let mutable vkViewport = Hl.makeViewport false renderArea
                Hl.withRenderingInfo [|targetTexture.ImageView|] None renderArea LoadAttachments true $ fun renderingInfo ->
                    let mutable renderingInfo = renderingInfo
                    DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
                DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
                DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

                // set up pipeline
                DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

                // bind vertex and index buffers
                let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
                let vertexOffsets = [|0UL; 0UL|]
                use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
                use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
                DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
                DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

                // bind descriptor sets
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

                // draw
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

                // tear down render
                DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

                // report drawing
                Hl.reportDrawCall 1 true

                // advance pipeline
                Pipeline.advance pipeline.Pipeline
                
                // transition target to read
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead targetTexture context.RenderCommandBuffer

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a bloom extract filter pipeline.
    let createFilterBloomExtractPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let bloomExtractUniform = VulkanBuffer.create "Filter Bloom Extract Uniform" Uniform sizeof<BloomExtractStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterBloomExtractShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // bloomExtract
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|bloomExtractUniform|]

        // make pipeline
        let filterBloomExtractPipeline =
            { BloomExtractUniform = bloomExtractUniform
              Pipeline = pipeline }

        // fin
        filterBloomExtractPipeline

    /// Destroy a bloom extract filter pipeline.
    let destroyFilterBloomExtractPipeline (bloomExtractPipeline : FilterBloomExtractPipeline) context =
        Pipeline.destroy bloomExtractPipeline.Pipeline context

    /// Draw the bloom extract filter pass of a physically-based surface.
    let drawFilterBloomExtractSurface
        (threshold : single)
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterBloomExtractPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                
                // specify bloom extract
                let bloomExtract = BloomExtractStruct (threshold = threshold)
                VulkanBuffer.uploadValue bloomExtract pipeline.BloomExtractUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.BloomExtractUniform vkSet

                // specify input texture
                Pipeline.writeDescriptorSampledTexture 1 0 inputTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a bloom apply filter pipeline.
    let createFilterBloomApplyPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let bloomApplyUniform = VulkanBuffer.create "Filter Bloom Apply Uniform" Uniform sizeof<BloomApplyStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterBloomApplyShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // bloomApply
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // bloomFilterTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // compositionTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|bloomApplyUniform|]

        // make pipeline
        let filterBloomApplyPipeline =
            { BloomApplyUniform = bloomApplyUniform
              Pipeline = pipeline }

        // fin
        filterBloomApplyPipeline

    /// Destroy a bloom apply filter pipeline.
    let destroyFilterBloomApplyPipeline (bloomApplyPipeline : FilterBloomApplyPipeline) context =
        Pipeline.destroy bloomApplyPipeline.Pipeline context

    /// Draw the bloom apply filter pass of a physically-based surface.
    let drawFilterBloomApplySurface
        (intensity : single)
        (bloomApplyTexture : Texture)
        (compositionTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterBloomApplyPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                
                // specify bloom apply
                let bloomApply = BloomApplyStruct (intensity = intensity)
                VulkanBuffer.uploadValue bloomApply pipeline.BloomApplyUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.BloomApplyUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 bloomApplyTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 compositionTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an auto-exposure metering filter pipeline.
    let createFilterAutoExposureMeteringPipeline colorAttachmentFormat =

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterAutoExposureMeteringShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [||]

        // make pipeline
        let filterAutoExposureMeteringPipeline =
            { FilterAutoExposureMeteringPipeline.Pipeline = pipeline }

        // fin
        filterAutoExposureMeteringPipeline

    /// Destroy an auto-exposure metering filter pipeline.
    let destroyFilterAutoExposureMeteringPipeline (autoExposureMeteringPipeline : FilterAutoExposureMeteringPipeline) context =
        Pipeline.destroy autoExposureMeteringPipeline.Pipeline context

    /// Draw the auto-exposure metering filter pass of a physically-based surface, writing the log luminance of the
    /// input texture over a small grid of texels.
    let drawFilterAutoExposureMeteringSurface
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterAutoExposureMeteringPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify texture
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 inputTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an auto-exposure adaptation filter pipeline.
    let createFilterAutoExposureAdaptationPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let autoExposureAdaptationUniform = VulkanBuffer.create "Filter Auto Exposure Adaptation Uniform" Uniform sizeof<AutoExposureAdaptationStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterAutoExposureAdaptationShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // autoExposureAdaptation
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // meteringTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // luminanceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] None
                [|autoExposureAdaptationUniform|]

        // make pipeline
        let filterAutoExposureAdaptationPipeline =
            { AutoExposureAdaptationUniform = autoExposureAdaptationUniform
              Pipeline = pipeline }

        // fin
        filterAutoExposureAdaptationPipeline

    /// Destroy an auto-exposure adaptation filter pipeline.
    let destroyFilterAutoExposureAdaptationPipeline (autoExposureAdaptationPipeline : FilterAutoExposureAdaptationPipeline) context =
        Pipeline.destroy autoExposureAdaptationPipeline.Pipeline context

    /// Draw the auto-exposure adaptation filter pass of a physically-based surface, writing the adapted log luminance
    /// moved toward the metered average by the given amounts, or set to it when not adapted previously.
    let drawFilterAutoExposureAdaptationSurface
        (centerWeighted : bool)
        (aspectRatio : single)
        (percentileMin : single)
        (percentileMax : single)
        (adaptedPreviously : bool)
        (lightAdaptation : single)
        (darkAdaptation : single)
        (meteringTexture : Texture)
        (luminanceTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterAutoExposureAdaptationPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify auto-exposure adaptation
                let autoExposureAdaptation =
                    AutoExposureAdaptationStruct
                        (centerWeighted = (if centerWeighted then 1 else 0),
                         aspectRatio = aspectRatio,
                         percentileMin = percentileMin,
                         percentileMax = percentileMax,
                         adaptedPreviously = (if adaptedPreviously then 1 else 0),
                         lightAdaptation = lightAdaptation,
                         darkAdaptation = darkAdaptation)
                VulkanBuffer.uploadValue autoExposureAdaptation pipeline.AutoExposureAdaptationUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.AutoExposureAdaptationUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 meteringTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 luminanceTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a tone-mapping filter pipeline.
    let createFilterToneMappingPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let toneMappingUniform = VulkanBuffer.create "Filter Tone Mapping Uniform" Uniform sizeof<ToneMappingStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterToneMappingShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // toneMapping
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // inputTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // autoExposureTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|toneMappingUniform|]

        // make pipeline
        let filterToneMappingPipeline =
            { ToneMappingUniform = toneMappingUniform
              Pipeline = pipeline }

        // fin
        filterToneMappingPipeline

    /// Destroy a tone-mapping filter pipeline.
    let destroyFilterToneMappingPipeline (toneMappingPipeline : FilterToneMappingPipeline) context =
        Pipeline.destroy toneMappingPipeline.Pipeline context

    /// Draw the tone-mapping filter pass of a physically-based surface.
    let drawFilterToneMappingSurface
        (lightExposure : single)
        (autoExposureEnabled : bool)
        (autoExposureStrength : single)
        (autoExposureReference : single)
        (autoExposureScalarMin : single)
        (autoExposureScalarMax : single)
        (toneMapType : ToneMapType)
        (toneMapSlope : Vector3)
        (toneMapOffset : Vector3)
        (toneMapPower : Vector3)
        (toneMapSaturation : single)
        (toneMapWhitePoint : single)
        (inputTexture : Texture)
        (autoExposureTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterToneMappingPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                
                // specify tone-mapping
                let toneMapping =
                    ToneMappingStruct
                        (lightExposure = lightExposure,
                         autoExposureEnabled = (if autoExposureEnabled then 1 else 0),
                         autoExposureStrength = autoExposureStrength,
                         autoExposureReference = autoExposureReference,
                         autoExposureScalarMin = autoExposureScalarMin,
                         autoExposureScalarMax = autoExposureScalarMax,
                         toneMapType = toneMapType.Enumerate,
                         toneMapSlope = toneMapSlope,
                         toneMapOffset = toneMapOffset,
                         toneMapPower = toneMapPower,
                         toneMapSaturation = toneMapSaturation,
                         toneMapWhitePoint = toneMapWhitePoint)
                VulkanBuffer.uploadValue toneMapping pipeline.ToneMappingUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.ToneMappingUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 inputTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 autoExposureTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an smaa edge detection filter pipeline.
    let createFilterSmaaEdgeDetectionPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let smaaEdgeDetectionUniform = VulkanBuffer.create "Filter Smaa Edge Detection Uniform" Uniform sizeof<SmaaEdgeDetectionStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterSmaaEdgeDetectionShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // smaaEdgeDetection
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // colorTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // depthTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] None
                [|smaaEdgeDetectionUniform|]

        // make pipeline
        let filterSmaaEdgeDetectionPipeline =
            { SmaaEdgeDetectionUniform = smaaEdgeDetectionUniform
              Pipeline = pipeline }

        // fin
        filterSmaaEdgeDetectionPipeline

    /// Destroy an smaa edge detection filter pipeline.
    let destroyFilterSmaaEdgeDetectionPipeline (smaaEdgeDetectionPipeline : FilterSmaaEdgeDetectionPipeline) context =
        Pipeline.destroy smaaEdgeDetectionPipeline.Pipeline context

    /// Draw the smaa edge detection filter pass of a physically-based surface.
    let drawFilterSmaaEdgeDetectionSurface
        (edgeDetection : int)
        (threshold : single)
        (texelAngle : single)
        (colorTexture : Texture)
        (depthTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterSmaaEdgeDetectionPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify smaa edge detection
                let smaaEdgeDetection = SmaaEdgeDetectionStruct (edgeDetection = edgeDetection, threshold = threshold, texelAngle = texelAngle)
                VulkanBuffer.uploadValue smaaEdgeDetection pipeline.SmaaEdgeDetectionUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.SmaaEdgeDetectionUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 colorTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an smaa blending weight filter pipeline.
    let createFilterSmaaBlendingWeightPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let smaaBlendingWeightUniform = VulkanBuffer.create "Filter Smaa Blending Weight Uniform" Uniform sizeof<SmaaBlendingWeightStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterSmaaBlendingWeightShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // smaaBlendingWeight
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // edgeTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // areaTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1|] // searchTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // unfilteredSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [|smaaBlendingWeightUniform|]

        // make pipeline
        let filterSmaaBlendingWeightPipeline =
            { SmaaBlendingWeightUniform = smaaBlendingWeightUniform
              Pipeline = pipeline }

        // fin
        filterSmaaBlendingWeightPipeline

    /// Destroy an smaa blending weight filter pipeline.
    let destroyFilterSmaaBlendingWeightPipeline (smaaBlendingWeightPipeline : FilterSmaaBlendingWeightPipeline) context =
        Pipeline.destroy smaaBlendingWeightPipeline.Pipeline context

    /// Draw the smaa blending weight filter pass of a physically-based surface.
    let drawFilterSmaaBlendingWeightSurface
        (searchSteps : int)
        (searchStepsDiagonal : int)
        (cornerRounding : single)
        (edgeTexture : Texture)
        (areaTexture : Texture)
        (searchTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterSmaaBlendingWeightPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify smaa blending weight
                let smaaBlendingWeight =
                    SmaaBlendingWeightStruct
                        (searchSteps = searchSteps,
                         searchStepsDiagonal = searchStepsDiagonal,
                         cornerRounding = cornerRounding)
                VulkanBuffer.uploadValue smaaBlendingWeight pipeline.SmaaBlendingWeightUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.SmaaBlendingWeightUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 1 0 edgeTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 areaTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 searchTexture vkSet

            // specify samplers
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an smaa neighborhood blending filter pipeline.
    let createFilterSmaaNeighborhoodBlendingPipeline colorAttachmentFormat =

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterSmaaNeighborhoodBlendingShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // colorTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // blendingWeightTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [||]

        // make pipeline
        let filterSmaaNeighborhoodBlendingPipeline =
            { FilterSmaaNeighborhoodBlendingPipeline.Pipeline = pipeline }

        // fin
        filterSmaaNeighborhoodBlendingPipeline

    /// Destroy an smaa neighborhood blending filter pipeline.
    let destroyFilterSmaaNeighborhoodBlendingPipeline (smaaNeighborhoodBlendingPipeline : FilterSmaaNeighborhoodBlendingPipeline) context =
        Pipeline.destroy smaaNeighborhoodBlendingPipeline.Pipeline context

    /// Draw the smaa neighborhood blending filter pass of a physically-based surface.
    let drawFilterSmaaNeighborhoodBlendingSurface
        (colorTexture : Texture)
        (blendingWeightTexture : Texture)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterSmaaNeighborhoodBlendingPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify textures
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTexture 0 0 colorTexture vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 blendingWeightTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create an fxaa filter pipeline.
    let createFilterFxaaPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let fxaaUniform = VulkanBuffer.create "Filter Fxaa Uniform" Uniform sizeof<FxaaStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterFxaaShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // fxaa
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|fxaaUniform|]

        // make pipeline
        let filterFxaaPipeline =
            { FxaaUniform = fxaaUniform
              Pipeline = pipeline }

        // fin
        filterFxaaPipeline

    /// Destroy an fxaa filter pipeline.
    let destroyFilterFxaaPipeline (fxaaPipeline : FilterFxaaPipeline) context =
        Pipeline.destroy fxaaPipeline.Pipeline context

    /// Draw the fxaa filter pass of a physically-based surface.
    let drawFilterFxaaSurface
        (spanMax : single)
        (reduceMinDivisor : single)
        (reduceMulDivisor : single)
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterFxaaPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                
                // specify fxaa
                let fxaa = FxaaStruct (spanMax = spanMax, reduceMinDivisor = reduceMinDivisor, reduceMulDivisor = reduceMulDivisor)
                VulkanBuffer.uploadValue fxaa pipeline.FxaaUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.FxaaUniform vkSet

                // specify input texture
                Pipeline.writeDescriptorSampledTexture 1 0 inputTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a chromatic aberration filter pipeline.
    let createFilterChromaticAberrationPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let chromaticAberrationUniform = VulkanBuffer.create "Filter Chromatic Aberration Uniform" Uniform sizeof<ChromaticAberrationStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterChromaticAberrationShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // chromaticAberration
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // inputTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|chromaticAberrationUniform|]

        // make pipeline
        let filterChromaticAberrationPipeline =
            { ChromaticAberrationUniform = chromaticAberrationUniform
              Pipeline = pipeline }

        // fin
        filterChromaticAberrationPipeline

    /// Destroy a tone-mapping filter pipeline.
    let destroyFilterChromaticAberrationPipeline (chromaticAberrationPipeline : FilterChromaticAberrationPipeline) context =
        Pipeline.destroy chromaticAberrationPipeline.Pipeline context

    /// Draw the tone-mapping filter pass of a physically-based surface.
    let drawFilterChromaticAberrationSurface
        (channelOffsets : Vector3)
        (focalPoint : Vector2)
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterChromaticAberrationPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                
                // specify tone-mapping
                let chromaticAberration = ChromaticAberrationStruct (channelOffsets = channelOffsets, focalPoint = focalPoint)
                VulkanBuffer.uploadValue chromaticAberration pipeline.ChromaticAberrationUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.ChromaticAberrationUniform vkSet

                // specify input texture
                Pipeline.writeDescriptorSampledTexture 1 0 inputTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a gamma-correction filter pipeline.
    let createFilterGammaCorrectionPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let colorGradeUniform = VulkanBuffer.create "Filter Gamma Correction Color Grade Uniform" Uniform sizeof<ColorGradeStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.FilterGammaCorrectionShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // colorGrade
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // inputTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1|] // colorGradeLutTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // inputSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // colorGradeLutSampler
                [||] [|colorAttachmentFormat|] None
                [|colorGradeUniform|]

        // make pipeline
        let filterGammaCorrectionPipeline =
            { ColorGradeUniform = colorGradeUniform
              Pipeline = pipeline }

        // fin
        filterGammaCorrectionPipeline

    /// Destroy a gamma-correction filter pipeline.
    let destroyFilterGammaCorrectionPipeline (filterGammaCorrectionPipeline : FilterGammaCorrectionPipeline) context =
        Pipeline.destroy filterGammaCorrectionPipeline.Pipeline context

    /// Draw the gamma-correction filter pass of a physically-based surface.
    let drawFilterGammaCorrectionSurface
        (colorGradeStrength : single)
        (colorGradeLutTexture : Texture)
        (colorGradeLutSampler : Sampler)
        (inputTexture : Texture)
        (inputSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : FilterGammaCorrectionPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify color grade
                let colorGrade =
                    ColorGradeStruct
                        (colorGradeStrength = colorGradeStrength)
                VulkanBuffer.uploadValue colorGrade pipeline.ColorGradeUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.ColorGradeUniform vkSet

                // specify input texture
                Pipeline.writeDescriptorSampledTexture 1 0 inputTexture vkSet

                // specify color grade lut texture
                Pipeline.writeDescriptorSampledTexture 2 0 colorGradeLutTexture vkSet

            // specify samplers
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 inputSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 colorGradeLutSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Upload the active morph targets of an animated surface, the most strongly weighted of its geometry's morph
    /// targets up to Constants.Render.MorphTargetsActiveMax of them, for its vertex shader to apply.
    let private uploadMorphTargets (morphTargetWeights : single array) (geometry : PhysicallyBasedGeometry) morphTargetUniform context =

        // select the active morph targets by descending weight magnitude, dropping the weakest when full
        let activeMax = Constants.Render.MorphTargetsActiveMax
        let actives = NativePtr.stackalloc<MorphTargetStruct> activeMax
        let targetCount = match geometry.MorphTargetsOpt with ValueSome morphTargets -> morphTargets.TargetCount | ValueNone -> 0
        let mutable activeCount = 0
        for target in 0 .. dec (min targetCount morphTargetWeights.Length) do
            let weight = morphTargetWeights[target]
            if weight <> 0.0f && (activeCount < activeMax || abs weight > abs (NativePtr.get actives (dec activeMax)).weight) then
                let mutable i = min activeCount (dec activeMax)
                while i > 0 && abs (NativePtr.get actives (dec i)).weight < abs weight do
                    NativePtr.set actives i (NativePtr.get actives (dec i))
                    i <- dec i
                let mutable active = MorphTargetStruct ()
                active.target <- target
                active.weight <- weight
                NativePtr.set actives i active
                if activeCount < activeMax then activeCount <- inc activeCount
        for i in activeCount .. dec activeMax do
            NativePtr.set actives i (MorphTargetStruct ())

        // upload the morph target counts followed by the active morph targets
        let mutable morphTargets = MorphTargetsStruct ()
        morphTargets.morphTargetCount <- targetCount
        morphTargets.morphTargetActiveCount <- activeCount
        use morphTargetsPtr = fixed &morphTargets
        VulkanBuffer.writeSubdata 0 0 sizeof<MorphTargetsStruct> 1 (NativePtr.toNativeInt morphTargetsPtr) morphTargetUniform context
        VulkanBuffer.writeSubdata sizeof<MorphTargetsStruct> 0 sizeof<MorphTargetStruct> activeMax (NativePtr.toNativeInt actives) morphTargetUniform context
        VulkanBuffer.flushSubdata 0 0 MorphTargetsUniformSize 1 morphTargetUniform context

    /// Create a physically-based shadow pipeline.
    let createPhysicallyBasedShadowPipeline shaderPath vertexBindings colorAttachmentFormats depthAttachmentFormat context =

        // create set 0 uniform buffers
        let shadowVertUniform = VulkanBuffer.create "Physically Based Shadow Vert Uniform" Uniform sizeof<ShadowVertStruct> context
        let shadowFragUniform = VulkanBuffer.create "Physically Based Shadow Frag Uniform" Uniform sizeof<ShadowFragStruct> context

        // create set 1 uniform buffers
        let morphTargetUniform = VulkanBuffer.create "Physically Based Shadow Morph Target Uniform" Uniform MorphTargetsUniformSize context
        let boneUniform = VulkanBuffer.create "Physically Based Shadow Bone Uniform" Uniform (Constants.Render.BonesMax * sizeof<Matrix4x4>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath
                [|VulkanUnblended|] [|CullNone; CullBack; CullFront|] vertexBindings
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1|]
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 StorageBuffer VertexStage 1 // morphTargetOffsets
                      Pipeline.descriptor 1 UniformBuffer VertexStage 1 // morphTargets
                      Pipeline.descriptor 2 UniformBuffer VertexStage 1|]|] // bones
                [||] colorAttachmentFormats (Some depthAttachmentFormat)
                [|shadowVertUniform; morphTargetUniform; boneUniform; shadowFragUniform|]

        // make PhysicallyBasedDepthPipeline
        let physicallyBasedDepthPipeline =
            { ShadowVertUniform = shadowVertUniform
              MorphTargetUniform = morphTargetUniform
              BoneUniform = boneUniform
              ShadowFragUniform = shadowFragUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDepthPipeline

    /// Create a PhysicallyBasedShadowPipeline for foliage, which also samples its material's albedo to clip by alpha.
    let createPhysicallyBasedShadowFoliagePipeline shaderPath vertexBindings colorAttachmentFormats depthAttachmentFormat context =

        // create set 0 uniform buffers
        let shadowVertUniform = VulkanBuffer.create "Physically Based Shadow Foliage Shadow Vert Uniform" Uniform sizeof<ShadowVertStruct> context
        let shadowFragUniform = VulkanBuffer.create "Physically Based Shadow Foliage Shadow Frag Uniform" Uniform sizeof<ShadowFragStruct> context

        // create set 1 uniform buffers
        let morphTargetUniform = VulkanBuffer.create "Physically Based Shadow Foliage Morph Target Uniform" Uniform MorphTargetsUniformSize context
        let boneUniform = VulkanBuffer.create "Physically Based Shadow Foliage Bone Uniform" Uniform (Constants.Render.BonesMax * sizeof<Matrix4x4>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath
                [|VulkanUnblended|] [|CullNone; CullBack; CullFront|] vertexBindings
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1|]
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1|]
                  Pipeline.descriptorSet<PhysicallyBasedMaterial>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // albedoTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1|] // normalTexture, holding impostor depths
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // materialRepeatSampler
                [||] colorAttachmentFormats (Some depthAttachmentFormat)
                [|shadowVertUniform; morphTargetUniform; boneUniform; shadowFragUniform|]

        // make PhysicallyBasedShadowPipeline
        { ShadowVertUniform = shadowVertUniform
          MorphTargetUniform = morphTargetUniform
          BoneUniform = boneUniform
          ShadowFragUniform = shadowFragUniform
          Pipeline = pipeline }

    /// Destroy PhysicallyBasedShadowPipeline.
    let destroyPhysicallyBasedShadowPipeline (physicallyBasedShadowPipeline : PhysicallyBasedShadowPipeline) context =
        Pipeline.destroy physicallyBasedShadowPipeline.Pipeline context

    /// Begin rendering a shadow, its depth attachment's contents not being stored at the end of rendering since only
    /// its color is read once it's rendered.
    let beginPhysicallyBasedShadow
        (loadOperation : LoadOperation)
        (colorAttachment : VkImageView)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (context : VulkanContext) =

        // set up render
        let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable vkViewport = Hl.makeViewport false renderArea
        Hl.withRenderingInfo [|colorAttachment|] (Some depthAttachment.ImageView) renderArea loadOperation false $ fun renderingInfo ->
            let mutable renderingInfo = renderingInfo
            DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
        DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
        DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

    /// Specify the uniforms of a pipeline's physically-based shadow surfaces for the given render pass.
    let specifyPhysicallyBasedShadowSurfaces
        (cubeMapFace : bool)
        (eye3dCenter : Vector3)
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightShadowExponent : single)
        (ditherOrigin : Vector2)
        (renderPassIndex : int)
        (pipeline : PhysicallyBasedShadowPipeline)
        (context : VulkanContext) =
        
        // compute vulkan-appropriate matrices
        // NOTE: we do NOT flip when rendering to a cube map face!
        let projection = if cubeMapFace then projectionUnflipped else projectionUnflipped.Flipped
        let viewProjection = view * projection

        // specify uniforms
        let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

            // specify shadow vert
            let shadowVert = ShadowVertStruct (viewProjection = viewProjection, eye3dCenter = eye3dCenter)
            VulkanBuffer.uploadValue shadowVert pipeline.ShadowVertUniform context
            Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.ShadowVertUniform vkSet

            // specify shadow frag
            let shadowFrag =
                ShadowFragStruct (eyeCenter = eyeCenter, lightShadowExponent = lightShadowExponent, ditherOrigin = ditherOrigin)
            VulkanBuffer.uploadValue shadowFrag pipeline.ShadowFragUniform context
            Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.ShadowFragUniform vkSet

        // fin
        uniformsDescriptorSet

    /// Draw a batch of physically-based deferred shadow surfaces.
    let drawPhysicallyBasedShadowSurfaces
        (cubeMapFace : bool)
        (morphTargetWeights : single array)
        (bones : Matrix4x4 array)
        (surfacesCount : int)
        (instanceFields : single array)
        (mirrored : bool)
        (material : PhysicallyBasedMaterial)
        (geometry : PhysicallyBasedGeometry)
        (uniformsDescriptorSet : VkDescriptorSet)
        (pipeline : PhysicallyBasedShadowPipeline)
        (context : VulkanContext) =

        // ensure there is a surface to render to avoid potentially utilizing destroyed textures
        if surfacesCount > 0 then

            // only draw when required vkPipeline exists
            // NOTE: we invert cull mode when rendering to a cube map face since it lacks a flipped projection!
            let cullMode = if cubeMapFace then material.CullMode.Inverted else material.CullMode
            match Pipeline.tryGetVkPipeline VulkanUnblended cullMode pipeline.Pipeline with
            | Some vkPipeline ->

                // specify instancing
                use instanceFieldsPin = new ArrayPin<_> (instanceFields)
                VulkanBuffer.uploadData (Constants.Render.InstanceFieldCount * sizeof<single>) surfacesCount instanceFieldsPin.NativeInt geometry.InstanceBuffer context

                // specify dynamic when animated
                let dynamicDescriptorSet =
                    if bones.Length = 0 then
                        Pipeline.specifyDescriptorSet 1 0 pipeline.Pipeline ignore
                    else
                        Pipeline.specifyDescriptorSet 1 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                            match geometry.MorphTargetsOpt with
                            | ValueSome morphTargets -> Pipeline.writeDescriptorStorageVkBuffer 0 0 morphTargets.OffsetBuffer.VkBuffer vkSet
                            | ValueNone -> ()
                            uploadMorphTargets morphTargetWeights geometry pipeline.MorphTargetUniform context
                            Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.MorphTargetUniform vkSet
                            use bonesPin = new ArrayPin<_> (bones)
                            VulkanBuffer.uploadData sizeof<Matrix4x4> (min bones.Length Constants.Render.BonesMax) bonesPin.NativeInt pipeline.BoneUniform context
                            Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.BoneUniform vkSet

                // set up pipeline
                DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
                DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, if mirrored then VkFrontFace.Clockwise else VkFrontFace.CounterClockwise)
                DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
                DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, true)
                DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, VkCompareOp.Less)

                // bind vertex and index buffers
                // OPTIMIZATION: eliding ArrayPins here since this is one of the high-frequency draw calls.
                let vertexBuffers = NativePtr.stackalloc<VkBuffer> 2
                NativePtr.set vertexBuffers 0 geometry.VertexBuffer.VkBuffer
                NativePtr.set vertexBuffers 1 geometry.InstanceBuffer.VkBuffer
                let vertexOffsets = NativePtr.stackalloc<uint64> 2
                NativePtr.set vertexOffsets 0 0UL
                NativePtr.set vertexOffsets 1 0UL
                DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffers, vertexOffsets)
                DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

                // bind descriptor sets
                let descriptorSets = NativePtr.stackalloc<VkDescriptorSet> 2
                NativePtr.set descriptorSets 0 uniformsDescriptorSet
                NativePtr.set descriptorSets 1 dynamicDescriptorSet
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 2u, descriptorSets, 0u, nullPtr)

                // draw
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint surfacesCount, 0u, 0, 0u)

                // report drawing
                Hl.reportDrawCall surfacesCount false

                // advance instancing
                VulkanBuffer.advance geometry.InstanceBuffer

                // advance pipeline
                Pipeline.advance pipeline.Pipeline

            // abort
            | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Draw a batch of physically-based foliage shadow surfaces, clipped by their material's albedo alpha.
    let drawPhysicallyBasedShadowFoliageSurfaces
        (cubeMapFace : bool)
        (surfacesCount : int)
        (instanceFields : single array)
        (material : PhysicallyBasedMaterial)
        (materialRepeatSampler : Sampler)
        (geometry : PhysicallyBasedGeometry)
        (uniformsDescriptorSet : VkDescriptorSet)
        (pipeline : PhysicallyBasedShadowPipeline)
        (context : VulkanContext) =

        // ensure there is a surface to render to avoid potentially utilizing destroyed textures
        if surfacesCount > 0 then

            // only draw when required vkPipeline exists
            // NOTE: we invert cull mode when rendering to a cube map face since it lacks a flipped projection!
            let cullMode = if cubeMapFace then material.CullMode.Inverted else material.CullMode
            match Pipeline.tryGetVkPipeline VulkanUnblended cullMode pipeline.Pipeline with
            | Some vkPipeline ->

                // specify instancing
                use instanceFieldsPin = new ArrayPin<_> (instanceFields)
                VulkanBuffer.uploadData (Constants.Render.InstanceFieldCount * sizeof<single>) surfacesCount instanceFieldsPin.NativeInt geometry.InstanceBuffer context

                // specify the unused dynamic set, the material's albedo and normal, and the sampler
                let dynamicDescriptorSet = Pipeline.specifyDescriptorSet 1 0 pipeline.Pipeline ignore
                let materialDescriptorSet = Pipeline.specifyDescriptorSet 2 material pipeline.Pipeline $ fun vkSet ->
                    let imageViews = NativePtr.stackalloc<VkImageView> 2
                    NativePtr.set imageViews 0 material.AlbedoTexture.ImageView
                    NativePtr.set imageViews 1 material.NormalTexture.ImageView
                    Pipeline.writeDescriptorSampledImageViewBindings 0 2 imageViews vkSet
                let samplerDescriptorSet = Pipeline.specifyDescriptorSet 3 Unit pipeline.Pipeline $ fun vkSet ->
                    Pipeline.writeDescriptorSampler 0 0 materialRepeatSampler vkSet

                // set up pipeline
                DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
                DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, VkFrontFace.CounterClockwise)
                DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
                DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, true)
                DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, VkCompareOp.Less)

                // bind vertex and index buffers
                // OPTIMIZATION: eliding ArrayPins here since this is one of the high-frequency draw calls.
                let vertexBuffers = NativePtr.stackalloc<VkBuffer> 2
                NativePtr.set vertexBuffers 0 geometry.VertexBuffer.VkBuffer
                NativePtr.set vertexBuffers 1 geometry.InstanceBuffer.VkBuffer
                let vertexOffsets = NativePtr.stackalloc<uint64> 2
                NativePtr.set vertexOffsets 0 0UL
                NativePtr.set vertexOffsets 1 0UL
                DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffers, vertexOffsets)
                DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

                // bind descriptor sets
                let descriptorSets = NativePtr.stackalloc<VkDescriptorSet> 4
                NativePtr.set descriptorSets 0 uniformsDescriptorSet
                NativePtr.set descriptorSets 1 dynamicDescriptorSet
                NativePtr.set descriptorSets 2 materialDescriptorSet
                NativePtr.set descriptorSets 3 samplerDescriptorSet
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 4u, descriptorSets, 0u, nullPtr)

                // draw
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint surfacesCount, 0u, 0, 0u)

                // report drawing
                Hl.reportDrawCall surfacesCount false

                // advance instancing
                VulkanBuffer.advance geometry.InstanceBuffer

                // advance pipeline
                Pipeline.advance pipeline.Pipeline

            // abort
            | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// End rendering a shadow.
    let endPhysicallyBasedShadow (context : VulkanContext) =

        // tear down render
        DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // report draw scope
        Hl.reportDrawScope ()

    /// Create a physically-based pipeline.
    let createPhysicallyBasedPipeline lightMapsMax lightsMax shaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat context =

        // create set 0 uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Lighting Uniform" Uniform sizeof<Lighting3dStruct> context

        // create set 2 uniform buffers
        let morphTargetUniform = VulkanBuffer.create "Physically Based Morph Target Uniform" Uniform MorphTargetsUniformSize context
        let boneUniform = VulkanBuffer.create "Physically Based Bone Uniform" Uniform (Constants.Render.BonesMax * sizeof<Matrix4x4>) context
        let lightMapsUniform = VulkanBuffer.create "Physically Based Light Maps Uniform" Uniform (lightMapsMax * sizeof<LightMapStruct>) context
        let lighting3Uniform = VulkanBuffer.create "Physically Based Lighting3 Uniform" Uniform sizeof<Lighting3d3Struct> context
        let lightsUniform = VulkanBuffer.create "Physically Based Lights Uniform" Uniform (lightsMax * sizeof<Light3dStruct>) context
        let shadowMatrixUniform = VulkanBuffer.create "Physically Based Shadow Matrix Uniform" Uniform (Constants.Render.ShadowMatricesMax * sizeof<Matrix4x4>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderPath
                blends cullModes vertexBindings
                
                // descriptor set 0: per render pass
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // colorTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // brdfTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // irradianceMap
                      Pipeline.descriptor 6 SampledImage FragmentStage 1|] // environmentFilterMap

                  // descriptor set 1: per material
                  Pipeline.descriptorSet<PhysicallyBasedMaterial>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage 1 // albedoTexture
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // roughnessTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // metallicTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // ambientOcclusionTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // emissionTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // normalTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // subdermalTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // finenessTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1 // scatterTexture
                      Pipeline.descriptor 9 SampledImage VertexAndFragmentStage 1 // sharedImage0Texture
                      Pipeline.descriptor 10 SampledImage VertexAndFragmentStage 1 // sharedImage1Texture
                      Pipeline.descriptor 11 SampledImage VertexAndFragmentStage 1 // sharedImage2Texture
                      Pipeline.descriptor 12 SampledImage VertexAndFragmentStage 1 // userDefinedImage0Texture
                      Pipeline.descriptor 13 SampledImage VertexAndFragmentStage 1 // userDefinedImage1Texture
                      Pipeline.descriptor 14 SampledImage VertexAndFragmentStage 1|] // userDefinedImage2Texture

                  // descriptor set 2: dynamic
                  Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 StorageBuffer VertexStage 1 // morphTargetOffsets
                      Pipeline.descriptor 1 UniformBuffer VertexStage 1 // morphTargets
                      Pipeline.descriptor 2 UniformBuffer VertexStage 1 // bone
                      Pipeline.descriptor 3 UniformBuffer FragmentStage 1 // lightMap
                      Pipeline.descriptor 4 UniformBuffer FragmentStage 1 // lighting3
                      Pipeline.descriptor 5 UniformBuffer FragmentStage 1 // lights
                      Pipeline.descriptor 6 UniformBuffer FragmentStage 1 // shadowMatrices
                      Pipeline.descriptor 7 SampledImage FragmentStage lightMapsMax // irradianceMaps
                      Pipeline.descriptor 8 SampledImage FragmentStage lightMapsMax // environmentFilterMaps
                      Pipeline.descriptor 9 SampledImage FragmentStage 1 // shadowTextures
                      Pipeline.descriptor 10 SampledImage FragmentStage 1 // shadowMaps
                      Pipeline.descriptor 11 SampledImage FragmentStage Constants.Render.ShadowCascadesMax // shadowCascades
                      Pipeline.descriptor 12 SampledImage FragmentStage Constants.Render.ShadowCascadesMax|] // shadowVistas

                  // descriptor set 3: samplers
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 1 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 2 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 3 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 4 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 5 Sampler VertexAndFragmentStage 1|]|]

                [||] colorAttachmentFormats (Some depthAttachmentFormat)
                [|eyeUniform
                  lightingUniform
                  morphTargetUniform
                  boneUniform
                  lightMapsUniform
                  lighting3Uniform
                  lightsUniform
                  shadowMatrixUniform|]

        // make PhysicallyBasedPipeline
        let physicallyBasedPipeline =
            { Eye3dUniform = eyeUniform
              Lighting3dUniform = lightingUniform
              MorphTargetUniform = morphTargetUniform
              BoneUniform = boneUniform
              LightMapUniform = lightMapsUniform
              Lighting3d3Uniform = lighting3Uniform
              LightUniform = lightsUniform
              ShadowMatrixUniform = shadowMatrixUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedPipeline
    
    /// Destroy PhysicallyBasedPipeline.
    let destroyPhysicallyBasedPipeline (pipeline : PhysicallyBasedPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Begin drawing a batch of physically-based deferred surfaces.
    let beginPhysicallyBasedDeferredSurfaces
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (materialSamplers : Sampler array)
        (loadOperation : LoadOperation)
        (colorAttachments : VkImageView array)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (pipeline : PhysicallyBasedPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices, reversing depth as the geometry passes do
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.FlippedReversed
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // specify eye
        let mutable eyeDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->
            let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
            VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
            Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

        // specify samplers
        let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 3 Unit pipeline.Pipeline $ fun vkSet ->
            Pipeline.writeDescriptorSampler 0 0 materialSamplers[0] vkSet
            Pipeline.writeDescriptorSampler 1 0 materialSamplers[1] vkSet
            Pipeline.writeDescriptorSampler 2 0 materialSamplers[2] vkSet
            Pipeline.writeDescriptorSampler 3 0 materialSamplers[3] vkSet
            Pipeline.writeDescriptorSampler 4 0 materialSamplers[4] vkSet
            Pipeline.writeDescriptorSampler 5 0 materialSamplers[5] vkSet
            
        // set up render
        let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable vkViewport = Hl.makeViewport false renderArea
        Hl.withRenderingInfo colorAttachments (Some depthAttachment.ImageView) renderArea loadOperation true $ fun renderingInfo ->
            let mutable renderingInfo = renderingInfo
            DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
        DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
        DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

        // fin
        (eyeDescriptorSet, samplerDescriptorSet)

    /// Draw a batch of physically-based deferred surfaces.
    let drawPhysicallyBasedDeferredSurfaces
        (morphTargetWeights : single array)
        (bones : Matrix4x4 array)
        (surfacesCount : int)
        (instanceFields : single array)
        (mirrored : bool)
        (material : PhysicallyBasedMaterial)
        (geometry : PhysicallyBasedGeometry)
        (eyeDescriptorSet : VkDescriptorSet)
        (samplerDescriptorSet : VkDescriptorSet)
        (pipeline : PhysicallyBasedPipeline)
        (context : VulkanContext) =

        // only set up when there is a surface to render to avoid potentially utilizing destroyed textures
        if surfacesCount > 0 then

            // only draw when required vkPipeline exists
            match Pipeline.tryGetVkPipeline VulkanUnblended material.CullMode pipeline.Pipeline with
            | Some vkPipeline ->

                // specify instancing
                use instanceFieldsPin = new ArrayPin<_> (instanceFields)
                VulkanBuffer.uploadData (Constants.Render.InstanceFieldCount * sizeof<single>) surfacesCount instanceFieldsPin.NativeInt geometry.InstanceBuffer context

                // specify material
                let materialDescriptorSet = Pipeline.specifyDescriptorSet 1 material pipeline.Pipeline $ fun vkSet ->
                    let imageViews = NativePtr.stackalloc<VkImageView> 15
                    NativePtr.set imageViews 0 material.AlbedoTexture.ImageView
                    NativePtr.set imageViews 1 material.RoughnessTexture.ImageView
                    NativePtr.set imageViews 2 material.MetallicTexture.ImageView
                    NativePtr.set imageViews 3 material.AmbientOcclusionTexture.ImageView
                    NativePtr.set imageViews 4 material.EmissionTexture.ImageView
                    NativePtr.set imageViews 5 material.NormalTexture.ImageView
                    NativePtr.set imageViews 6 material.SubdermalTexture.ImageView
                    NativePtr.set imageViews 7 material.FinenessTexture.ImageView
                    NativePtr.set imageViews 8 material.ScatterTexture.ImageView
                    NativePtr.set imageViews 9 material.SharedImage0Texture.ImageView
                    NativePtr.set imageViews 10 material.SharedImage1Texture.ImageView
                    NativePtr.set imageViews 11 material.SharedImage2Texture.ImageView
                    NativePtr.set imageViews 12 material.UserDefinedImage0Texture.ImageView
                    NativePtr.set imageViews 13 material.UserDefinedImage1Texture.ImageView
                    NativePtr.set imageViews 14 material.UserDefinedImage2Texture.ImageView
                    Pipeline.writeDescriptorSampledImageViewBindings 0 15 imageViews vkSet

                // specify dynamic when animated
                let dynamicDescriptorSet =
                    if bones.Length = 0 then
                        Pipeline.specifyDescriptorSet 2 0 pipeline.Pipeline ignore
                    else
                        Pipeline.specifyDescriptorSet 2 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                            match geometry.MorphTargetsOpt with
                            | ValueSome morphTargets -> Pipeline.writeDescriptorStorageVkBuffer 0 0 morphTargets.OffsetBuffer.VkBuffer vkSet
                            | ValueNone -> ()
                            uploadMorphTargets morphTargetWeights geometry pipeline.MorphTargetUniform context
                            Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.MorphTargetUniform vkSet
                            use bonesPin = new ArrayPin<_> (bones)
                            VulkanBuffer.uploadData sizeof<Matrix4x4> (min bones.Length Constants.Render.BonesMax) bonesPin.NativeInt pipeline.BoneUniform context
                            Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.BoneUniform vkSet

                // set up pipeline
                DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
                DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, if mirrored then VkFrontFace.Clockwise else VkFrontFace.CounterClockwise)
                DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, not material.DepthTest.IsAlwaysPassTest)
                DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, material.DepthWrite)
                DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, Pipeline.depthTestToVkCompareOpReversed material.DepthTest)

                // bind vertex and index buffers
                // OPTIMIZATION: eliding ArrayPins here since this is one of the high-frequency draw calls.
                let vertexBuffers = NativePtr.stackalloc<VkBuffer> 2
                NativePtr.set vertexBuffers 0 geometry.VertexBuffer.VkBuffer
                NativePtr.set vertexBuffers 1 geometry.InstanceBuffer.VkBuffer
                let vertexOffsets = NativePtr.stackalloc<uint64> 2
                NativePtr.set vertexOffsets 0 0UL
                NativePtr.set vertexOffsets 1 0UL
                DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffers, vertexOffsets)
                DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

                // bind descriptor sets
                let descriptorSets = NativePtr.stackalloc<VkDescriptorSet> 4
                NativePtr.set descriptorSets 0 eyeDescriptorSet
                NativePtr.set descriptorSets 1 materialDescriptorSet
                NativePtr.set descriptorSets 2 dynamicDescriptorSet
                NativePtr.set descriptorSets 3 samplerDescriptorSet
                DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 4u, descriptorSets, 0u, nullPtr)

                // draw
                DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint surfacesCount, 0u, 0, 0u)

                // report drawing
                Hl.reportDrawCall surfacesCount false

                // advance instancing
                VulkanBuffer.advance geometry.InstanceBuffer

                // advance pipeline
                Pipeline.advance pipeline.Pipeline

            // abort
            | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// End the process of drawing physically-based deferred surfaces.
    let endPhysicallyBasedDeferredSurfaces (_ : PhysicallyBasedPipeline) (context : VulkanContext) =

        // tear down render
        DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // report draw scope
        Hl.reportDrawScope ()

    let createPhysicallyBasedTerrainPipeline shaderFilePath colorAttachmentFormats depthTest context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Terrain Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let terrainUniform = VulkanBuffer.create "Physically Based Terrain Uniform" Uniform sizeof<TerrainStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                shaderFilePath
                [|VulkanUnblended|] [|CullBack; CullFront|] TerrainVertices
                [|Pipeline.descriptorSet<int * int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer VertexAndFragmentStage 1|] // terrain
                  Pipeline.descriptorSet<PhysicallyBasedMaterial array>
                    [|Pipeline.descriptor 0 SampledImage FragmentStage Constants.Render.TerrainLayersMax // albedoTextures
                      Pipeline.descriptor 1 SampledImage FragmentStage Constants.Render.TerrainLayersMax // roughnessTextures
                      Pipeline.descriptor 2 SampledImage FragmentStage Constants.Render.TerrainLayersMax // ambientOcclusionTextures
                      Pipeline.descriptor 3 SampledImage FragmentStage Constants.Render.TerrainLayersMax // normalTextures
                      Pipeline.descriptor 4 SampledImage VertexAndFragmentStage Constants.Render.TerrainLayersMax // userDefinedImageTextures
                      Pipeline.descriptor 5 SampledImage VertexAndFragmentStage 1 // userDefinedImage0Texture
                      Pipeline.descriptor 6 SampledImage VertexAndFragmentStage 1|] // userDefinedImage1Texture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 1 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 2 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 3 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 4 Sampler VertexAndFragmentStage 1
                      Pipeline.descriptor 5 Sampler VertexAndFragmentStage 1|]
                  Pipeline.descriptorSet<VkBuffer>
                    [|Pipeline.descriptor 0 StorageBuffer VertexAndFragmentStage 1|]|] // vertices
                [|Pipeline.pushConstant 0 sizeof<TerrainMorphStruct> VertexStage|] colorAttachmentFormats (Some depthTest)
                [|eyeUniform; terrainUniform|]

        // make PhysicallyBasedDeferredLighting3dPipeline
        let physicallyBasedDeferredTerrainPipeline =
            { Eye3dUniform = eyeUniform
              Lighting3d3Uniform = terrainUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredTerrainPipeline
    
    /// Destroy PhysicallyBasedTerrainPipeline.
    let destroyPhysicallyBasedDeferredTerrainPipeline (pipeline : PhysicallyBasedDeferredTerrainPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Begin drawing a batch of physically-based terrain patches.
    let beginPhysicallyBasedTerrain
        (loadOperation : LoadOperation)
        (colorAttachments : VkImageView array)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (context : VulkanContext) =

        // set up render
        let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable vkViewport = Hl.makeViewport false renderArea
        Hl.withRenderingInfo colorAttachments (Some depthAttachment.ImageView) renderArea loadOperation true $ fun renderingInfo ->
            let mutable renderingInfo = renderingInfo
            DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
        DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
        DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

    /// Draw the selected patches of a physically-based terrain's quadtree, each patch an instance.
    let drawPhysicallyBasedTerrain
        (shadowCubeMapFace : bool)
        (depthReversed : bool)
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (terrainMorph : TerrainMorphStruct)
        (instanceCount : int)
        (instanceFields : single array)
        (lightShadowSamples : int)
        (lightShadowBias : single)
        (lightShadowSampleScalar : single)
        (lightShadowExponent : single)
        (lightShadowDensity : single)
        (materials : PhysicallyBasedMaterial array)
        (userDefinedImage0Texture : Texture)
        (userDefinedImage1Texture : Texture)
        (materialSamplers : Sampler array)
        (geometry : PhysicallyBasedGeometry)
        (renderPassIndex : int)
        (pipeline : PhysicallyBasedDeferredTerrainPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices, reversing depth when the pass does
        // NOTE: we do NOT flip when rendering to a shadow cube map face!
        let viewInverse = view.Inverted
        let projection =
            if shadowCubeMapFace then projectionUnflipped
            elif depthReversed then projectionUnflipped.FlippedReversed
            else projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // enforce layer limit
        let layersCount = min materials.Length Constants.Render.TerrainLayersMax

        // only draw when required vkPipeline exists
        // NOTE: we invert cull mode when rendering to a shadow cube map face since it lacks a flipped projection!
        let cullMode = if shadowCubeMapFace then CullFront else CullBack
        match Pipeline.tryGetVkPipeline VulkanUnblended cullMode pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 (layersCount, renderPassIndex) pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify terrain frag
                let mutable terrain = TerrainStruct ()
                terrain.layersCount <- layersCount
                terrain.lightShadowSamples <- lightShadowSamples
                terrain.lightShadowBias <- lightShadowBias
                terrain.lightShadowSampleScalar <- lightShadowSampleScalar
                terrain.lightShadowExponent <- lightShadowExponent
                terrain.lightShadowDensity <- lightShadowDensity
                VulkanBuffer.uploadValue terrain pipeline.Lighting3d3Uniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3d3Uniform vkSet

            // specify materials
            // TODO: P1: maybe receive these arrays pre-formed?
            let materialsDescriptorSet = Pipeline.specifyDescriptorSet 1 materials pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampledTextures 0 0 (materials |> Array.map _.AlbedoTexture) vkSet
                Pipeline.writeDescriptorSampledTextures 1 0 (materials |> Array.map _.RoughnessTexture) vkSet
                Pipeline.writeDescriptorSampledTextures 2 0 (materials |> Array.map _.AmbientOcclusionTexture) vkSet
                Pipeline.writeDescriptorSampledTextures 3 0 (materials |> Array.map _.NormalTexture) vkSet
                Pipeline.writeDescriptorSampledTextures 4 0 (materials |> Array.map _.UserDefinedImage0Texture) vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 userDefinedImage0Texture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 userDefinedImage1Texture vkSet

            // specify samplers
            let samplerDescriptorSet = Pipeline.specifyDescriptorSet 2 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 materialSamplers[0] vkSet
                Pipeline.writeDescriptorSampler 1 0 materialSamplers[1] vkSet
                Pipeline.writeDescriptorSampler 2 0 materialSamplers[2] vkSet
                Pipeline.writeDescriptorSampler 3 0 materialSamplers[3] vkSet
                Pipeline.writeDescriptorSampler 4 0 materialSamplers[4] vkSet
                Pipeline.writeDescriptorSampler 5 0 materialSamplers[5] vkSet

            // specify vertices, read by the vertex shader at the points of the patches' grids and by the fragment
            // shader to look up attributes at full resolution
            let verticesDescriptorSet = Pipeline.specifyDescriptorSet 3 geometry.VertexBuffer.VkBuffer pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorStorageVkBuffer 0 0 geometry.VertexBuffer.VkBuffer vkSet

            // specify instancing
            use instanceFieldsPin = new ArrayPin<_> (instanceFields)
            VulkanBuffer.uploadData (Constants.Render.InstanceFieldCount * sizeof<single>) instanceCount instanceFieldsPin.NativeInt geometry.InstanceBuffer context

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, VkFrontFace.CounterClockwise)
            DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
            DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, true)
            DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, if depthReversed then VkCompareOp.Greater else VkCompareOp.Less)

            // bind instance and index buffers, the index buffer indexing a patch's grid
            let mutable instanceVkBuffer = geometry.InstanceBuffer.VkBuffer
            let mutable instanceOffset = 0UL
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 1u, 1u, &&instanceVkBuffer, &&instanceOffset)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let descriptorSets = NativePtr.stackalloc<VkDescriptorSet> 4
            NativePtr.set descriptorSets 0 uniformsDescriptorSet
            NativePtr.set descriptorSets 1 materialsDescriptorSet
            NativePtr.set descriptorSets 2 samplerDescriptorSet
            NativePtr.set descriptorSets 3 verticesDescriptorSet
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 4u, descriptorSets, 0u, nullPtr)

            // specify morph
            let mutable terrainMorph = terrainMorph
            DeviceApi.vkCmdPushConstants
                (context.RenderCommandBuffer, pipeline.Pipeline.PipelineLayout, VertexStage.VkShaderStageFlags,
                 0u, uint sizeof<TerrainMorphStruct>, NativePtr.toVoidPtr &&terrainMorph)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint instanceCount, 0u, 0, 0u)

            // report drawing
            Hl.reportDrawCall instanceCount false

            // advance instancing
            VulkanBuffer.advance geometry.InstanceBuffer

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// End drawing a batch of physically-based terrain patches.
    let endPhysicallyBasedTerrain (_ : PhysicallyBasedDeferredTerrainPipeline) (context : VulkanContext) =

        // tear down render
        DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // report draw scope
        Hl.reportDrawScope ()

    /// Create a PhysicallyBasedDeferredLighting3dPipeline.
    let createPhysicallyBasedDeferredLighting3dPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Lighting3d Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Deferred Lighting3d Lighting Uniform" Uniform sizeof<Lighting3d2Struct> context
        let lightUniform = VulkanBuffer.create "Physically Based Deferred Lighting3d Light Uniform" Uniform (Constants.Render.LightsMaxDeferred * sizeof<Light3dStruct>) context
        let shadowMatrixUniform = VulkanBuffer.create "Physically Based Deferred Lighting3d Shadow Matrix Uniform" Uniform (Constants.Render.ShadowMatricesMax * sizeof<Matrix4x4>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredLighting3dShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // lights
                      Pipeline.descriptor 3 UniformBuffer FragmentStage 1 // shadowMatrices
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // albedoPlus
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // material
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // normalPlus
                      Pipeline.descriptor 8 SampledImage FragmentStage 1 // subdermalPlus
                      Pipeline.descriptor 9 SampledImage FragmentStage 1 // scatterPlus
                      Pipeline.descriptor 10 SampledImage FragmentStage 1 // clearCoatPlus
                      Pipeline.descriptor 11 SampledImage FragmentStage 1 // userDefinedBuffer
                      Pipeline.descriptor 12 SampledImage FragmentStage 1 // shadowTextures
                      Pipeline.descriptor 13 SampledImage FragmentStage 1 // shadowMaps
                      Pipeline.descriptor 14 SampledImage FragmentStage Constants.Render.ShadowCascadesMax // shadowCascades
                      Pipeline.descriptor 15 SampledImage FragmentStage Constants.Render.ShadowCascadesMax|] // shadowVistas
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightingUniform; lightUniform; shadowMatrixUniform|]

        // make PhysicallyBasedDeferredLighting3dPipeline
        let physicallyBasedDeferredLighting3dPipeline =
            { Eye3dUniform = eyeUniform
              Lighting2Uniform = lightingUniform
              LightUniform = lightUniform
              ShadowMatrixUniform = shadowMatrixUniform
              Pipeline = pipeline }
        
        // fin
        physicallyBasedDeferredLighting3dPipeline
    
    /// Destroy PhysicallyBasedDeferredLighting3dPipeline.
    let destroyPhysicallyBasedDeferredLighting3dPipeline (pipeline : PhysicallyBasedDeferredLighting3dPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred lighting pass of a physically-based surface.
    let drawPhysicallyBasedDeferredLighting3dSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightCutoffMargin : single)
        (lightShadowSamples : int)
        (lightShadowBias : single)
        (lightShadowSampleScalar : single)
        (lightShadowExponent : single)
        (lightShadowExponents : Vector4)
        (lightShadowDensity : single)
        (sssEnabled : int)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (subdermalPlusTexture : Texture)
        (scatterPlusTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (userDefinedBufferTexture : Texture)
        (shadowTextureArray : Texture)
        (shadowMapArray : Texture)
        (shadowCascades : Texture array)
        (shadowVistas : Texture array)
        (lightOrigins : Vector3 array)
        (lightDirections : Vector3 array)
        (lightColors : Color array)
        (lightBrightnesses : single array)
        (lightAttenuationLinears : single array)
        (lightAttenuationQuadratics : single array)
        (lightSpecularities : single array)
        (lightCutoffs : single array)
        (lightTypes : int array)
        (lightRadii : single array)
        (lightConeInners : single array)
        (lightConeOuters : single array)
        (lightDesireFogs : int array)
        (lightShadowIndices : int array)
        (lightsCount : int)
        (shadowNear : single)
        (shadowMatrices : Matrix4x4 array)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (lightAccumAttachment : Texture)
        (pipeline : PhysicallyBasedDeferredLighting3dPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify lighting 2
                let mutable lighting2 = Lighting3d2Struct ()
                lighting2.lightCutoffMargin <- lightCutoffMargin
                lighting2.lightShadowSamples <- lightShadowSamples
                lighting2.lightShadowBias <- lightShadowBias
                lighting2.lightShadowSampleScalar <- lightShadowSampleScalar
                lighting2.lightShadowExponent <- lightShadowExponent
                lighting2.lightShadowDensity <- lightShadowDensity
                lighting2.sssEnabled <- sssEnabled
                lighting2.lightsCount <- lightsCount
                lighting2.shadowNear <- shadowNear
                lighting2.shadowCascadeSplitLambda <- Constants.Render.ShadowCascadeSplitLambda
                lighting2.lightShadowExponents <- lightShadowExponents
                VulkanBuffer.uploadValue lighting2 pipeline.Lighting2Uniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting2Uniform vkSet

                // specify lights
                let mutable light = Light3dStruct ()
                use lightPtr = fixed &light
                for i in 0 .. dec Constants.Render.LightsMaxDeferred do
                    if i < lightOrigins.Length then
                        light.origin <- lightOrigins[i]
                        light.direction <- lightDirections[i]
                        light.color <- lightColors[i].V3
                        light.brightness <- lightBrightnesses[i]
                        light.attenuationLinear <- lightAttenuationLinears[i]
                        light.attenuationQuadratic <- lightAttenuationQuadratics[i]
                        light.specularity <- lightSpecularities[i]
                        light.cutoff <- lightCutoffs[i]
                        light.lightType <- lightTypes[i]
                        light.radius <- lightRadii[i]
                        light.coneInner <- lightConeInners[i]
                        light.coneOuter <- lightConeOuters[i]
                        light.desireFog <- lightDesireFogs[i]
                        light.shadowIndex <- lightShadowIndices[i]
                    else light <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<Light3dStruct>) 0 sizeof<Light3dStruct> 1 (NativePtr.toNativeInt lightPtr) pipeline.LightUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<Light3dStruct> Constants.Render.LightsMaxDeferred pipeline.LightUniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.LightUniform vkSet

                // specify shadow matrices
                use shadowMatricesPin = new ArrayPin<_> (shadowMatrices)
                let shadowMatricesCount = min shadowMatrices.Length Constants.Render.ShadowMatricesMax
                VulkanBuffer.uploadData sizeof<Matrix4x4> shadowMatricesCount shadowMatricesPin.NativeInt pipeline.ShadowMatrixUniform context
                Pipeline.writeDescriptorUniformBuffer 3 0 pipeline.ShadowMatrixUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 4 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 subdermalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 scatterPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 10 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 11 0 userDefinedBufferTexture vkSet
                Pipeline.writeDescriptorSampledTexture 12 0 shadowTextureArray vkSet
                Pipeline.writeDescriptorSampledTexture 13 0 shadowMapArray vkSet
                Pipeline.writeDescriptorSampledTextures 14 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowCascades) vkSet
                Pipeline.writeDescriptorSampledTextures 15 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowVistas) vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|lightAccumAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredFogging3dPipeline.
    let createPhysicallyBasedDeferredFogging3dPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Fogging3d Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Deferred Fogging3d Lighting Uniform" Uniform sizeof<Lighting3dStruct> context
        let lighting3Uniform = VulkanBuffer.create "Physically Based Deferred Fogging3d Lighting3 Uniform" Uniform sizeof<Lighting3d3Struct> context
        let lightsUniform = VulkanBuffer.create "Physically Based Deferred Fogging3d Lights Uniform" Uniform (Constants.Render.LightsMaxDeferred * sizeof<Light3dStruct>) context
        let shadowMatricesUniform = VulkanBuffer.create "Physically Based Deferred Fogging3d Shadow Matrices Uniform" Uniform (Constants.Render.ShadowMatricesMax * sizeof<Matrix4x4>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredFogging3dShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // lighting3
                      Pipeline.descriptor 3 UniformBuffer FragmentStage 1 // lights
                      Pipeline.descriptor 4 UniformBuffer FragmentStage 1 // shadowMatrices
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // shadowTextures
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // shadowMaps
                      Pipeline.descriptor 8 SampledImage FragmentStage Constants.Render.ShadowCascadesMax // shadowCascades
                      Pipeline.descriptor 9 SampledImage FragmentStage 1 // fogNoiseTexture
                      Pipeline.descriptor 10 SampledImage FragmentStage Constants.Render.ShadowCascadesMax|] // shadowVistas
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1
                      Pipeline.descriptor 2 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightingUniform; lighting3Uniform; lightsUniform; shadowMatricesUniform|]

        // make PhysicallyBasedDeferredFogging3dPipeline
        let physicallyBasedDeferredFogging3dPipeline =
            { Eye3dUniform = eyeUniform
              Lighting3dUniform = lightingUniform
              Lighting3d3Uniform = lighting3Uniform
              Light3dsUniform = lightsUniform
              ShadowMatricesUniform = shadowMatricesUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredFogging3dPipeline

    /// Destroy PhysicallyBasedDeferredFogging3dPipeline.
    let destroyPhysicallyBasedDeferredFogging3dPipeline (pipeline : PhysicallyBasedDeferredFogging3dPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred fogging pass of a physically-based surface.
    let drawPhysicallyBasedDeferredFogging3dSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightCutoffMargin : single)
        (foggingVarianceOffset : Vector3)
        (foggingVariance : single)
        (foggingVarianceScale : single)
        (foggingBaseHeight : single)
        (foggingHeightFalloff : single)
        (ssvfIntensity : single)
        (ssvfSteps : int)
        (ssvfAsymmetry : single)
        (shadowNear : single)
        (depthTexture : Texture)
        (shadowTextureArray : Texture)
        (shadowMapArray : Texture)
        (shadowCascades : Texture array)
        (shadowVistas : Texture array)
        (fogNoiseTexture : Texture)
        (lightMapsCount : int)
        (lightMapSingletonBlendMargin : single)
        (lightOrigins : Vector3 array)
        (lightDirections : Vector3 array)
        (lightColors : Color array)
        (lightBrightnesses : single array)
        (lightAttenuationLinears : single array)
        (lightAttenuationQuadratics : single array)
        (lightSpecularities : single array)
        (lightCutoffs : single array)
        (lightTypes : int array)
        (lightRadii : single array)
        (lightConeInners : single array)
        (lightConeOuters : single array)
        (lightDesireFogs : int array)
        (lightShadowIndices : int array)
        (lightsCount : int)
        (shadowMatrices : Matrix4x4 array)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (fogNoiseSampler : Sampler)
        (foggingAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredFogging3dPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify lighting
                let mutable lighting = Lighting3dStruct ()
                lighting.lightCutoffMargin <- lightCutoffMargin
                lighting.foggingVarianceOffset <- foggingVarianceOffset
                lighting.foggingVariance <- foggingVariance
                lighting.foggingVarianceScale <- foggingVarianceScale
                lighting.foggingBaseHeight <- foggingBaseHeight
                lighting.foggingHeightFalloff <- foggingHeightFalloff
                lighting.ssvfIntensity <- ssvfIntensity
                lighting.ssvfSteps <- ssvfSteps
                lighting.ssvfAsymmetry <- ssvfAsymmetry
                lighting.shadowNear <- shadowNear
                lighting.shadowCascadeSplitLambda <- Constants.Render.ShadowCascadeSplitLambda
                VulkanBuffer.uploadValue lighting pipeline.Lighting3dUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3dUniform vkSet

                // specify lighting 3
                let mutable lighting3 = Lighting3d3Struct ()
                lighting3.lightMapsCount <- lightMapsCount
                lighting3.lightMapSingletonBlendMargin <- lightMapSingletonBlendMargin
                lighting3.lightsCount <- lightsCount
                VulkanBuffer.uploadValue lighting3 pipeline.Lighting3d3Uniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.Lighting3d3Uniform vkSet

                // specify lights
                let mutable light = Light3dStruct ()
                use lightPtr = fixed &light
                for i in 0 .. dec Constants.Render.LightsMaxDeferred do
                    if i < lightOrigins.Length then
                        light.origin <- lightOrigins[i]
                        light.direction <- lightDirections[i]
                        light.color <- lightColors[i].V3
                        light.brightness <- lightBrightnesses[i]
                        light.attenuationLinear <- lightAttenuationLinears[i]
                        light.attenuationQuadratic <- lightAttenuationQuadratics[i]
                        light.specularity <- lightSpecularities[i]
                        light.cutoff <- lightCutoffs[i]
                        light.lightType <- lightTypes[i]
                        light.radius <- lightRadii[i]
                        light.coneInner <- lightConeInners[i]
                        light.coneOuter <- lightConeOuters[i]
                        light.desireFog <- lightDesireFogs[i]
                        light.shadowIndex <- lightShadowIndices[i]
                    else light <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<Light3dStruct>) 0 sizeof<Light3dStruct> 1 (NativePtr.toNativeInt lightPtr) pipeline.Light3dsUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<Light3dStruct> Constants.Render.LightsMaxDeferred pipeline.Light3dsUniform context
                Pipeline.writeDescriptorUniformBuffer 3 0 pipeline.Light3dsUniform vkSet

                // specify shadow matrices
                use shadowMatricesPin = new ArrayPin<_> (shadowMatrices)
                let shadowMatricesCount = min shadowMatrices.Length Constants.Render.ShadowMatricesMax
                VulkanBuffer.uploadData sizeof<Matrix4x4> shadowMatricesCount shadowMatricesPin.NativeInt pipeline.ShadowMatricesUniform context
                Pipeline.writeDescriptorUniformBuffer 4 0 pipeline.ShadowMatricesUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 5 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 shadowTextureArray vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 shadowMapArray vkSet
                Pipeline.writeDescriptorSampledTextures 8 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowCascades) vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 fogNoiseTexture vkSet
                Pipeline.writeDescriptorSampledTextures 10 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowVistas) vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet
                Pipeline.writeDescriptorSampler 2 0 fogNoiseSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|foggingAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredLightMappingPipeline.
    let createPhysicallyBasedDeferredLightMappingPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Light Mapping Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightMapsUniform = VulkanBuffer.create "Physically Based Deferred Light Mapping Light Maps Uniform" Uniform (Constants.Render.LightMapsMaxDeferred * sizeof<LightMapStruct>) context
        let lighting3Uniform = VulkanBuffer.create "Physically Based Deferred Light Mapping Lighting3 Uniform" Uniform sizeof<Lighting3d3Struct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredLightMappingShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lightMaps
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // lighting3
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 4 SampledImage FragmentStage 1|] // normalPlus
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightMapsUniform; lighting3Uniform|]

        // make PhysicallyBasedDeferredLighting3dPipeline
        let physicallyBasedDeferredLightMappingPipeline =
            { Eye3dUniform = eyeUniform
              LightMapsUniform = lightMapsUniform
              Lighting3d3Uniform = lighting3Uniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredLightMappingPipeline
    
    /// Destroy PhysicallyBasedDeferredLightMappingPipeline.
    let destroyPhysicallyBasedDeferredLightMappingPipeline (pipeline : PhysicallyBasedDeferredLightMappingPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred light mapping pass of a physically-based surface.
    let drawPhysicallyBasedDeferredLightMappingSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightMapOrigins : Vector3 array)
        (lightMapMins : Vector3 array)
        (lightMapSizes : Vector3 array)
        (lightMapAmbientColors : Color array)
        (lightMapAmbientBrightnesses : single array)
        (lightMapsCount : int)
        (lightMapSingletonBlendMargin : single)
        (lightsCount : int)
        (depthTexture : Texture)
        (normalPlusTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredLightMappingPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify light maps
                let mutable lightMap = LightMapStruct ()
                use lightMapPtr = fixed &lightMap
                for i in 0 .. dec Constants.Render.LightMapsMaxDeferred do
                    if i < lightMapOrigins.Length then
                        lightMap.origin <- lightMapOrigins[i]
                        lightMap.min <- lightMapMins[i]
                        lightMap.size <- lightMapSizes[i]
                        lightMap.ambientColor <- lightMapAmbientColors[i].V3
                        lightMap.ambientBrightness <- lightMapAmbientBrightnesses[i]
                    else lightMap <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<LightMapStruct>) 0 sizeof<LightMapStruct> 1 (NativePtr.toNativeInt lightMapPtr) pipeline.LightMapsUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<LightMapStruct> Constants.Render.LightMapsMaxDeferred pipeline.LightMapsUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.LightMapsUniform vkSet

                // specify lighting 3
                let mutable lighting3 = Lighting3d3Struct ()
                lighting3.lightMapsCount <- lightMapsCount
                lighting3.lightMapSingletonBlendMargin <- lightMapSingletonBlendMargin
                lighting3.lightsCount <- lightsCount
                VulkanBuffer.uploadValue lighting3 pipeline.Lighting3d3Uniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.Lighting3d3Uniform vkSet

                // specify static environment textures
                Pipeline.writeDescriptorSampledTexture 3 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 normalPlusTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredAmbientPipeline.
    let createPhysicallyBasedDeferredAmbientPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ambient Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightMapUniform = VulkanBuffer.create "Physically Based Deferred Ambient Light Map Uniform" Uniform sizeof<LightMapStruct> context
        let lightMapsUniform = VulkanBuffer.create "Physically Based Deferred Ambient Light Maps Uniform" Uniform (Constants.Render.LightMapsMaxDeferred * sizeof<LightMapStruct>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredAmbientShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lightMap
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // lightMaps
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 4 SampledImage FragmentStage 1|] // lightMapping
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightMapUniform; lightMapsUniform|]

        // make PhysicallyBasedDeferredAmbientPipeline
        let physicallyBasedDeferredAmbientPipeline =
            { Eye3dUniform = eyeUniform
              LightMapUniform = lightMapUniform
              LightMapsUniform = lightMapsUniform
              Pipeline = pipeline }
        
        // fin
        physicallyBasedDeferredAmbientPipeline

    /// Destroy PhysicallyBasedDeferredAmbientPipeline.
    let destroyPhysicallyBasedDeferredAmbientPipeline (pipeline : PhysicallyBasedDeferredAmbientPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred ambient pass of a physically-based surface.
    let drawPhysicallyBasedDeferredAmbientSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightMapFallbackAmbientColor : Color)
        (lightMapFallbackAmbientBrightness : single)
        (lightMapAmbientColors : Color array)
        (lightMapAmbientBrightnesses : single array)
        (depthTexture : Texture)
        (lightMappingTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredAmbientPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify fallback light map
                let mutable lightMap = LightMapStruct ()
                lightMap.ambientColor <- lightMapFallbackAmbientColor.V3
                lightMap.ambientBrightness <- lightMapFallbackAmbientBrightness
                VulkanBuffer.uploadValue lightMap pipeline.LightMapUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.LightMapUniform vkSet

                // specify light maps
                use lightMapPtr = fixed &lightMap
                for i in 0 .. dec Constants.Render.LightMapsMaxDeferred do
                    if i < lightMapAmbientColors.Length then
                        lightMap.ambientColor <- lightMapAmbientColors[i].V3
                        lightMap.ambientBrightness <- lightMapAmbientBrightnesses[i]
                    else lightMap <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<LightMapStruct>) 0 sizeof<LightMapStruct> 1 (NativePtr.toNativeInt lightMapPtr) pipeline.LightMapsUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<LightMapStruct> Constants.Render.LightMapsMaxDeferred pipeline.LightMapsUniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.LightMapsUniform vkSet

                // specify static environment textures
                Pipeline.writeDescriptorSampledTexture 3 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 lightMappingTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.AmbientClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredIrradiancePipeline.
    let createPhysicallyBasedDeferredIrradiancePipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Irradiance Eye Uniform" Uniform sizeof<Eye3dStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredIrradianceShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // normalPlus
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // lightMapping
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // irradianceMap
                      Pipeline.descriptor 5 SampledImage FragmentStage Constants.Render.LightMapsMaxDeferred|] // iraddianceMaps
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform|]

        // make PhysicallyBasedDeferredIrradiancePipeline
        let physicallyBasedDeferredIrradiancePipeline =
            { PhysicallyBasedDeferredIrradiancePipeline.Eye3dUniform = eyeUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredIrradiancePipeline

    /// Destroy PhysicallyBasedDeferredIrradiancePipeline.
    let destroyPhysicallyBasedDeferredIrradiancePipeline (pipeline : PhysicallyBasedDeferredIrradiancePipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred irradiance pass of a physically-based surface.
    let drawPhysicallyBasedDeferredIrradianceSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (depthTexture : Texture)
        (normalPlusTexture : Texture)
        (lightMappingTexture : Texture)
        (irradianceMap : Texture)
        (irradianceMaps : Texture array)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredIrradiancePipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify static environment textures
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 lightMappingTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 irradianceMap vkSet
                Pipeline.writeDescriptorSampledTextures 5 0 (Array.tryTake Constants.Render.LightMapsMaxDeferred irradianceMaps) vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.IrradianceClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a deferred environment filter pipeline of a physically-based surface.
    let createPhysicallyBasedDeferredEnvironmentFilterPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Environment Filter Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightMapsUniform = VulkanBuffer.create "Physically Based Deferred Environment Filter Light Maps Uniform" Uniform (Constants.Render.LightMapsMaxDeferred * sizeof<LightMapStruct>) context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredEnvironmentFilterShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lightMaps
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depth
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // material
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // normalPlus
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // clearCoatPlus
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // lightMapping
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // environmentFilterMap
                      Pipeline.descriptor 8 SampledImage FragmentStage Constants.Render.LightMapsMaxDeferred|] // environmentFilterMaps
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightMapsUniform|]

        // make PhysicallyBasedDeferredEnvironmentFilterPipeline
        let physicallyBasedDeferredEnvironmentFilterPipeline =
            { Eye3dUniform = eyeUniform
              LightMapsUniform = lightMapsUniform
              Pipeline = pipeline }
        
        // fin
        physicallyBasedDeferredEnvironmentFilterPipeline

    /// Destroy a deferred environment filter pipeline of a physically-based surface.
    let destroyPhysicallyBasedDeferredEnvironmentFilterPipeline (pipeline : PhysicallyBasedDeferredEnvironmentFilterPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw a deferred environment filter pass of a physically-based surface.
    let drawPhysicallyBasedDeferredEnvironmentFilterSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightMapOrigins : Vector3 array)
        (lightMapMins : Vector3 array)
        (lightMapSizes : Vector3 array)
        (lightMapAmbientColors : Color array)
        (lightMapAmbientBrightnesses : single array)
        (depthTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (lightMappingTexture : Texture)
        (environmentFilterMap : Texture)
        (environmentFilterMaps : Texture array)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredEnvironmentFilterPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify light maps
                let mutable lightMap = LightMapStruct ()
                use lightMapPtr = fixed &lightMap
                for i in 0 .. dec Constants.Render.LightMapsMaxDeferred do
                    if i < lightMapOrigins.Length then
                        lightMap.origin <- lightMapOrigins[i]
                        lightMap.min <- lightMapMins[i]
                        lightMap.size <- lightMapSizes[i]
                        lightMap.ambientColor <- lightMapAmbientColors[i].V3
                        lightMap.ambientBrightness <- lightMapAmbientBrightnesses[i]
                    else lightMap <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<LightMapStruct>) 0 sizeof<LightMapStruct> 1 (NativePtr.toNativeInt lightMapPtr) pipeline.LightMapsUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<LightMapStruct> Constants.Render.LightMapsMaxDeferred pipeline.LightMapsUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.LightMapsUniform vkSet

                // specify static environment textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 lightMappingTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 environmentFilterMap vkSet
                Pipeline.writeDescriptorSampledTextures 8 0 (Array.tryTake Constants.Render.LightMapsMaxDeferred environmentFilterMaps) vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.EnvironmentClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a deferred ssao pipeline of a physically-based surface.
    let createPhysicallyBasedDeferredSsaoPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ssao Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let ssaoUniform = VulkanBuffer.create "Physically Based Deferred Ssao Uniform" Uniform sizeof<SsaoStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsaoShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // ssao
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1|] // normalPlusTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // inputSampler
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; ssaoUniform|]

        // make pipeline
        let physicallyBasedDeferredSsaoPipeline =
            { Eye3dUniform = eyeUniform
              SsaoUniform = ssaoUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsaoPipeline

    /// Destroy a deferred ssao pipeline of a physically-based surface.
    let destroyPhysicallyBasedDeferredSsaoPipeline (ssaoPipeline : PhysicallyBasedDeferredSsaoPipeline) context =
        Pipeline.destroy ssaoPipeline.Pipeline context

    /// Draw a deferred ssao pass of a physically-based surface.
    let drawPhysicallyBasedDeferredSsaoSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (intensity : single)
        (bias : single)
        (radius : single)
        (distanceMax : single)
        (sampleCount : int)
        (depthTexture : Texture)
        (normalPlusTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsaoPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify ssao
                let ssao = SsaoStruct (resolution = resolution, intensity = intensity, bias = bias, radius = radius, distanceMax = distanceMax, sampleCount = sampleCount)
                VulkanBuffer.uploadValue ssao pipeline.SsaoUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.SsaoUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 normalPlusTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.SsaoClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a deferred ssgi pipeline of a physically-based surface.
    let createPhysicallyBasedDeferredSsgiPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ssgi Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let ssgiUniform = VulkanBuffer.create "Physically Based Deferred Ssgi Uniform" Uniform sizeof<SsgiStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsgiShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // ssgi
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // albedoPlusTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // materialTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // normalPlusTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // lightAccumTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // ambientTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1 // irradianceTexture
                      Pipeline.descriptor 9 SampledImage FragmentStage 1|] // ssaoTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; ssgiUniform|]

        // make pipeline
        let physicallyBasedDeferredSsgiPipeline =
            { PhysicallyBasedDeferredSsgiPipeline.Eye3dUniform = eyeUniform
              SsgiUniform = ssgiUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsgiPipeline

    /// Destroy a deferred ssgi pipeline of a physically-based surface.
    let destroyPhysicallyBasedDeferredSsgiPipeline (ssgiPipeline : PhysicallyBasedDeferredSsgiPipeline) context =
        Pipeline.destroy ssgiPipeline.Pipeline context

    /// Draw a deferred ssgi pass of a physically-based surface, gathering the light that reaches each surface from what
    /// its rays hit on screen.
    let drawPhysicallyBasedDeferredSsgiSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (intensity : single)
        (distanceMax : single)
        (rayThickness : single)
        (luminanceMax : single)
        (sampleCount : int)
        (stepCount : int)
        (frameIndex : int)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (lightAccumTexture : Texture)
        (ambientTexture : Texture)
        (irradianceTexture : Texture)
        (ssaoTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsgiPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify ssgi
                let ssgi = SsgiStruct (intensity = intensity, distanceMax = distanceMax, rayThickness = rayThickness, luminanceMax = luminanceMax, sampleCount = sampleCount, stepCount = stepCount, frameIndex = frameIndex)
                VulkanBuffer.uploadValue ssgi pipeline.SsgiUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.SsgiUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 lightAccumTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 ambientTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 irradianceTexture vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 ssaoTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.SsgiClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a deferred ssgi filter pipeline of a physically-based surface.
    let createPhysicallyBasedDeferredSsgiFilterPipeline colorAttachmentFormat context =

        // create set 0 uniform buffers
        let ssgiFilterUniform = VulkanBuffer.create "Physically Based Deferred Ssgi Filter Uniform" Uniform sizeof<SsgiFilterStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsgiFilterShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // ssgiFilter
                      Pipeline.descriptor 1 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // normalPlusTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1|] // ssgiTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|] // unfilteredSampler
                [||] [|colorAttachmentFormat|] None
                [|ssgiFilterUniform|]

        // make pipeline
        let physicallyBasedDeferredSsgiFilterPipeline =
            { SsgiFilterUniform = ssgiFilterUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsgiFilterPipeline

    /// Destroy a deferred ssgi filter pipeline of a physically-based surface.
    let destroyPhysicallyBasedDeferredSsgiFilterPipeline (ssgiFilterPipeline : PhysicallyBasedDeferredSsgiFilterPipeline) context =
        Pipeline.destroy ssgiFilterPipeline.Pipeline context

    /// Draw a deferred ssgi filter pass of a physically-based surface, averaging ssgi over nearby alike surfaces along
    /// the direction of the given scale.
    let drawPhysicallyBasedDeferredSsgiFilterSurface
        (scale : Vector2)
        (depthTexture : Texture)
        (normalPlusTexture : Texture)
        (ssgiTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsgiFilterPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms and textures, varying by draw since the filter draws once per direction
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                let ssgiFilter = SsgiFilterStruct (scale = scale)
                VulkanBuffer.uploadValue ssgiFilter pipeline.SsgiFilterUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.SsgiFilterUniform vkSet
                Pipeline.writeDescriptorSampledTexture 1 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 2 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 ssgiTexture vkSet

            // specify sampler
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.SsgiClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredSsgiTemporalPipeline.
    let createPhysicallyBasedDeferredSsgiTemporalPipeline colorAttachmentFormats context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ssgi Temporal Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let ssgiTemporalUniform = VulkanBuffer.create "Physically Based Deferred Ssgi Temporal Uniform" Uniform sizeof<SsgiTemporalStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsgiTemporalShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // ssgiTemporal
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // ssgiTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // historyTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1|] // historyDistanceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] colorAttachmentFormats None
                [|eyeUniform; ssgiTemporalUniform|]

        // make PhysicallyBasedDeferredSsgiTemporalPipeline
        let physicallyBasedDeferredSsgiTemporalPipeline =
            { PhysicallyBasedDeferredSsgiTemporalPipeline.Eye3dUniform = eyeUniform
              SsgiTemporalUniform = ssgiTemporalUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsgiTemporalPipeline

    /// Destroy PhysicallyBasedDeferredSsgiTemporalPipeline.
    let destroyPhysicallyBasedDeferredSsgiTemporalPipeline (pipeline : PhysicallyBasedDeferredSsgiTemporalPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred ssgi temporal pass of a physically-based surface, accumulating the current ssgi into history.
    let drawPhysicallyBasedDeferredSsgiTemporalSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (viewProjectionPrevious : Matrix4x4)
        (eyeCenterPrevious : Vector3)
        (blend : single)
        (clipGamma : single)
        (historyValid : int)
        (depthTolerance : single)
        (depthTexture : Texture)
        (ssgiTexture : Texture)
        (historyTexture : Texture)
        (historyDistanceTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachments : VkImageView array)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsgiTemporalPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify ssgi temporal
                let mutable ssgiTemporal = SsgiTemporalStruct ()
                ssgiTemporal.viewProjectionPrevious <- viewProjectionPrevious
                ssgiTemporal.eyeCenterPrevious <- eyeCenterPrevious
                ssgiTemporal.blend <- blend
                ssgiTemporal.clipGamma <- clipGamma
                ssgiTemporal.historyValid <- historyValid
                ssgiTemporal.depthTolerance <- depthTolerance
                VulkanBuffer.uploadValue ssgiTemporal pipeline.SsgiTemporalUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.SsgiTemporalUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 ssgiTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 historyTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 historyDistanceTexture vkSet

            // specify samplers
            let mutable samplerDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo colorAttachments None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplerDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredSsrlPipeline.
    let createPhysicallyBasedDeferredSsrlPipeline colorAttachmentFormats context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ssrl Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Deferred Ssrl Lighting Uniform" Uniform sizeof<Lighting3dStruct> context
        let ssrlUniform = VulkanBuffer.create "Physically Based Deferred Ssrl Uniform" Uniform sizeof<SsrlStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsrlShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // ssrl
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // albedoPlusTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // materialTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // normalPlusTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // clearCoatPlusTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1 // lightAccumTexture
                      Pipeline.descriptor 9 SampledImage FragmentStage 1 // ambientTexture
                      Pipeline.descriptor 10 SampledImage FragmentStage 1|] // irradianceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1|]|]
                [||] colorAttachmentFormats None
                [|eyeUniform; lightingUniform; ssrlUniform|]

        // make PhysicallyBasedDeferredSsrlPipeline
        let physicallyBasedDeferredSsrlPipeline =
            { PhysicallyBasedDeferredSsrlPipeline.Eye3dUniform = eyeUniform
              Lighting3dUniform = lightingUniform
              SsrlUniform = ssrlUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsrlPipeline

    /// Destroy PhysicallyBasedDeferredSsrlPipeline.
    let destroyPhysicallyBasedDeferredSsrlPipeline (pipeline : PhysicallyBasedDeferredSsrlPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred ssrl pass of a physically-based surface.
    let drawPhysicallyBasedDeferredSsrlSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (ssrlIntensity : single)
        (ssrlBoost : single)
        (ssrlDetail : single)
        (ssrlRefinementsMax : int)
        (ssrlRayThickness : single)
        (ssrlTowardEyeCutoff : single)
        (ssrlDistanceCutoff : single)
        (ssrlDistanceCutoffMargin : single)
        (ssrlRoughnessCutoff : single)
        (ssrlRoughnessCutoffMargin : single)
        (ssrlSlopeCutoff : single)
        (ssrlSlopeCutoffMargin : single)
        (ssrlEdgeHorizontalMargin : single)
        (ssrlEdgeVerticalMargin : single)
        (frameIndex : int)
        (jitterEnabled : int)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (lightAccumTexture : Texture)
        (ambientTexture : Texture)
        (irradianceTexture : Texture)
        (unfilteredSampler : Sampler)
        (colorAttachments : VkImageView array)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsrlPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify lighting
                let mutable lighting = Lighting3dStruct ()
                lighting.ssrlIntensity <- ssrlIntensity
                lighting.ssrlBoost <- ssrlBoost
                lighting.ssrlDetail <- ssrlDetail
                lighting.ssrlRefinementsMax <- ssrlRefinementsMax
                lighting.ssrlRayThickness <- ssrlRayThickness
                lighting.ssrlTowardEyeCutoff <- ssrlTowardEyeCutoff
                lighting.ssrlDistanceCutoff <- ssrlDistanceCutoff
                lighting.ssrlDistanceCutoffMargin <- ssrlDistanceCutoffMargin
                lighting.ssrlRoughnessCutoff <- ssrlRoughnessCutoff
                lighting.ssrlRoughnessCutoffMargin <- ssrlRoughnessCutoffMargin
                lighting.ssrlSlopeCutoff <- ssrlSlopeCutoff
                lighting.ssrlSlopeCutoffMargin <- ssrlSlopeCutoffMargin
                lighting.ssrlEdgeHorizontalMargin <- ssrlEdgeHorizontalMargin
                lighting.ssrlEdgeVerticalMargin <- ssrlEdgeVerticalMargin
                VulkanBuffer.uploadValue lighting pipeline.Lighting3dUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3dUniform vkSet

                // specify ssrl
                let ssrl = SsrlStruct (frameIndex = frameIndex, jitterEnabled = jitterEnabled)
                VulkanBuffer.uploadValue ssrl pipeline.SsrlUniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.SsrlUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 3 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 lightAccumTexture vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 ambientTexture vkSet
                Pipeline.writeDescriptorSampledTexture 10 0 irradianceTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo colorAttachments None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredSsrlTemporalPipeline.
    let createPhysicallyBasedDeferredSsrlTemporalPipeline colorAttachmentFormats context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Ssrl Temporal Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let ssrlTemporalUniform = VulkanBuffer.create "Physically Based Deferred Ssrl Temporal Uniform" Uniform sizeof<SsrlTemporalStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredSsrlTemporalShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // ssrlTemporal
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // materialTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // clearCoatPlusTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // ssrlTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // ssrlDistanceTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // historyTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1|] // historyDistanceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] colorAttachmentFormats None
                [|eyeUniform; ssrlTemporalUniform|]

        // make PhysicallyBasedDeferredSsrlTemporalPipeline
        let physicallyBasedDeferredSsrlTemporalPipeline =
            { PhysicallyBasedDeferredSsrlTemporalPipeline.Eye3dUniform = eyeUniform
              SsrlTemporalUniform = ssrlTemporalUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredSsrlTemporalPipeline

    /// Destroy PhysicallyBasedDeferredSsrlTemporalPipeline.
    let destroyPhysicallyBasedDeferredSsrlTemporalPipeline (pipeline : PhysicallyBasedDeferredSsrlTemporalPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred ssrl temporal pass of a physically-based surface, accumulating the current ssrl into history.
    let drawPhysicallyBasedDeferredSsrlTemporalSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (viewProjectionPrevious : Matrix4x4)
        (eyeCenterPrevious : Vector3)
        (blend : single)
        (historyValid : int)
        (depthTolerance : single)
        (roughnessCutoff : single)
        (depthTexture : Texture)
        (materialTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (ssrlTexture : Texture)
        (ssrlDistanceTexture : Texture)
        (historyTexture : Texture)
        (historyDistanceTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachments : VkImageView array)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredSsrlTemporalPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify ssrl temporal
                let mutable ssrlTemporal = SsrlTemporalStruct ()
                ssrlTemporal.viewProjectionPrevious <- viewProjectionPrevious
                ssrlTemporal.eyeCenterPrevious <- eyeCenterPrevious
                ssrlTemporal.blend <- blend
                ssrlTemporal.historyValid <- historyValid
                ssrlTemporal.depthTolerance <- depthTolerance
                ssrlTemporal.roughnessCutoff <- roughnessCutoff
                VulkanBuffer.uploadValue ssrlTemporal pipeline.SsrlTemporalUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.SsrlTemporalUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 ssrlTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 ssrlDistanceTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 historyTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 historyDistanceTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo colorAttachments None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredColoringPipeline.
    let createPhysicallyBasedDeferredColoringPipeline colorAttachmentFormats context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Coloring Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Deferred Coloring Lighting Uniform" Uniform sizeof<Lighting3dStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredColoringShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // albedoPlusTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // materialTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // normalPlusTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // clearCoatPlusTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // userDefinedBufferTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1 // lightAccumTexture
                      Pipeline.descriptor 9 SampledImage FragmentStage 1 // brdfTexture
                      Pipeline.descriptor 10 SampledImage FragmentStage 1 // ambientTexture
                      Pipeline.descriptor 11 SampledImage FragmentStage 1 // irradianceTexture
                      Pipeline.descriptor 12 SampledImage FragmentStage 1 // environmentFilterTexture
                      Pipeline.descriptor 13 SampledImage FragmentStage 1 // ssaoTexture
                      Pipeline.descriptor 14 SampledImage FragmentStage 1 // ssgiTexture
                      Pipeline.descriptor 15 SampledImage FragmentStage 1|] // ssrlTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|]
                [||] colorAttachmentFormats None
                [|eyeUniform; lightingUniform|]

        // make PhysicallyBasedDeferredColoringPipeline
        let physicallyBasedDeferredColoringPipeline =
            { PhysicallyBasedDeferredColoringPipeline.Eye3dUniform = eyeUniform
              Lighting3dUniform = lightingUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredColoringPipeline

    /// Destroy PhysicallyBasedDeferredColoringPipeline.
    let destroyPhysicallyBasedDeferredColoringPipeline (pipeline : PhysicallyBasedDeferredColoringPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred coloring pass of a physically-based surface.
    let drawPhysicallyBasedDeferredColoringSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (ssrlEnabled : int)
        (depthTexture : Texture)
        (albedoPlusTexture : Texture)
        (materialTexture : Texture)
        (normalPlusTexture : Texture)
        (clearCoatPlusTexture : Texture)
        (userDefinedBufferTexture : Texture)
        (lightAccumTexture : Texture)
        (brdfTexture : Texture)
        (ambientTexture : Texture)
        (irradianceTexture : Texture)
        (environmentFilterTexture : Texture)
        (ssaoTexture : Texture)
        (ssgiTexture : Texture)
        (ssrlTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachments : VkImageView array)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredColoringPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify lighting
                let mutable lighting = Lighting3dStruct ()
                lighting.ssrlEnabled <- ssrlEnabled
                VulkanBuffer.uploadValue lighting pipeline.Lighting3dUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3dUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 albedoPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 materialTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 normalPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 clearCoatPlusTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 userDefinedBufferTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 lightAccumTexture vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 brdfTexture vkSet
                Pipeline.writeDescriptorSampledTexture 10 0 ambientTexture vkSet
                Pipeline.writeDescriptorSampledTexture 11 0 irradianceTexture vkSet
                Pipeline.writeDescriptorSampledTexture 12 0 environmentFilterTexture vkSet
                Pipeline.writeDescriptorSampledTexture 13 0 ssaoTexture vkSet
                Pipeline.writeDescriptorSampledTexture 14 0 ssgiTexture vkSet
                Pipeline.writeDescriptorSampledTexture 15 0 ssrlTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo colorAttachments None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredCompositionPipeline.
    let createPhysicallyBasedDeferredCompositionPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Composition Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let lightingUniform = VulkanBuffer.create "Physically Based Deferred Composition Lighting Uniform" Uniform sizeof<Lighting3dStruct> context
        let fogObstructionUniform = VulkanBuffer.create "Physically Based Deferred Composition Fog Obstruction Uniform" Uniform sizeof<FogObstructionStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredCompositionShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // lighting
                      Pipeline.descriptor 2 UniformBuffer FragmentStage 1 // fog obstruction
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // userDefinedBufferTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // colorTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // fogAccumTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1 // fogNoiseTexture
                      Pipeline.descriptor 8 SampledImage FragmentStage 1|] // obstructionTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // fogNoiseSampler
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; lightingUniform; fogObstructionUniform|]

        // make PhysicallyBasedDeferredCompositionPipeline
        let physicallyBasedDeferredCompositionPipeline =
            { PhysicallyBasedDeferredCompositionPipeline.Eye3dUniform = eyeUniform
              Lighting3dUniform = lightingUniform
              FogObstructionUniform = fogObstructionUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredCompositionPipeline

    /// Destroy PhysicallyBasedDeferredCompositionPipeline.
    let destroyPhysicallyBasedDeferredCompositionPipeline (pipeline : PhysicallyBasedDeferredCompositionPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred composition pass of a physically-based surface.
    let drawPhysicallyBasedDeferredCompositionSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (foggingVarianceOffset : Vector3)
        (foggingVariance : single)
        (foggingVarianceScale : single)
        (foggingBaseHeight : single)
        (foggingHeightFalloff : single)
        (distanceFogEnabled : int)
        (distanceFogType : int)
        (distanceFogStart : single)
        (distanceFogFinish : single)
        (distanceFogDensity : single)
        (distanceFogColor : Color)
        (fogObstructionOpt : struct (Matrix4x4 * single) voption)
        (depthTexture : Texture)
        (userDefinedBufferTexture : Texture)
        (colorTexture : Texture)
        (fogAccumTexture : Texture)
        (fogNoiseTexture : Texture)
        (obstructionTexture : Texture)
        (unfilteredSampler : Sampler)
        (fogNoiseSampler : Sampler)
        (compositionAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredCompositionPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify lighting
                let mutable lighting = Lighting3dStruct ()
                lighting.foggingVarianceOffset <- foggingVarianceOffset
                lighting.foggingVariance <- foggingVariance
                lighting.foggingVarianceScale <- foggingVarianceScale
                lighting.foggingBaseHeight <- foggingBaseHeight
                lighting.foggingHeightFalloff <- foggingHeightFalloff
                lighting.distanceFogEnabled <- distanceFogEnabled
                lighting.distanceFogType <- distanceFogType
                lighting.distanceFogStart <- distanceFogStart
                lighting.distanceFogFinish <- distanceFogFinish
                lighting.distanceFogDensity <- distanceFogDensity
                lighting.distanceFogColor <- distanceFogColor.V4
                VulkanBuffer.uploadValue lighting pipeline.Lighting3dUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3dUniform vkSet

                // specify fog obstruction
                let fogObstruction =
                    match fogObstructionOpt with
                    | ValueSome struct (obstructionMatrix, obstructionDepth) ->
                        FogObstructionStruct (obstructionMatrix = obstructionMatrix, obstructionDepth = obstructionDepth, obstructionEnabled = 1)
                    | ValueNone -> FogObstructionStruct (obstructionMatrix = m4Identity, obstructionDepth = 1.0f, obstructionEnabled = 0)
                VulkanBuffer.uploadValue fogObstruction pipeline.FogObstructionUniform context
                Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.FogObstructionUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 3 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 userDefinedBufferTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 colorTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 fogAccumTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 fogNoiseTexture vkSet
                Pipeline.writeDescriptorSampledTexture 8 0 obstructionTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 fogNoiseSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|compositionAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let mutable (uniformsDescriptorSet, samplersDescriptorSet) = (uniformsDescriptorSet, samplersDescriptorSet)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredAtmospherePipeline.
    let createPhysicallyBasedDeferredAtmospherePipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Atmosphere Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let atmosphereUniform = VulkanBuffer.create "Physically Based Deferred Atmosphere Uniform" Uniform sizeof<AtmosphereStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredAtmosphereShaderFilePath
                [|VulkanTransmissive|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer FragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer FragmentStage 1 // atmosphere
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // fogAccumTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // transmittanceTexture
                      Pipeline.descriptor 5 SampledImage FragmentStage 1 // multiScatteringTexture
                      Pipeline.descriptor 6 SampledImage FragmentStage 1 // cloudTexture
                      Pipeline.descriptor 7 SampledImage FragmentStage 1|] // cloudDistanceTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // unfilteredSampler
                      Pipeline.descriptor 1 Sampler FragmentStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; atmosphereUniform|]

        // make PhysicallyBasedDeferredAtmospherePipeline
        let physicallyBasedDeferredAtmospherePipeline =
            { PhysicallyBasedDeferredAtmospherePipeline.Eye3dUniform = eyeUniform
              AtmosphereUniform = atmosphereUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredAtmospherePipeline

    /// Destroy PhysicallyBasedDeferredAtmospherePipeline.
    let destroyPhysicallyBasedDeferredAtmospherePipeline (pipeline : PhysicallyBasedDeferredAtmospherePipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred atmosphere pass of a physically-based surface, drawing the sky behind the scene and the aerial
    /// perspective over it into the composition attachment.
    let drawPhysicallyBasedDeferredAtmosphereSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (atmosphere : AtmosphereStruct)
        (depthTexture : Texture)
        (fogAccumTexture : Texture)
        (transmittanceTexture : Texture)
        (multiScatteringTexture : Texture)
        (cloudTexture : Texture)
        (cloudDistanceTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (compositionAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredAtmospherePipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanTransmissive CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify atmosphere
                VulkanBuffer.uploadValue atmosphere pipeline.AtmosphereUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.AtmosphereUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 fogAccumTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 transmittanceTexture vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 multiScatteringTexture vkSet
                Pipeline.writeDescriptorSampledTexture 6 0 cloudTexture vkSet
                Pipeline.writeDescriptorSampledTexture 7 0 cloudDistanceTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render, drawing over the composition while keeping what's there
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|compositionAttachment.ImageView|] None renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Create a PhysicallyBasedDeferredUnderwaterPipeline.
    let createPhysicallyBasedDeferredUnderwaterPipeline colorAttachmentFormat context =

        // create uniform buffers
        let eyeUniform = VulkanBuffer.create "Physically Based Deferred Underwater Eye Uniform" Uniform sizeof<Eye3dStruct> context
        let underwaterUniform = VulkanBuffer.create "Physically Based Deferred Underwater Uniform" Uniform sizeof<UnderwaterStruct> context

        // create pipeline
        let pipeline =
            Pipeline.create
                Constants.Paths.PhysicallyBasedDeferredUnderwaterShaderFilePath
                [|VulkanUnblended|] [|CullNone|] StaticVertices
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1 // eye
                      Pipeline.descriptor 1 UniformBuffer VertexAndFragmentStage 1 // underwater
                      Pipeline.descriptor 2 SampledImage FragmentStage 1 // depthTexture
                      Pipeline.descriptor 3 SampledImage FragmentStage 1 // compositionTexture
                      Pipeline.descriptor 4 SampledImage FragmentStage 1 // irradianceMap
                      Pipeline.descriptor 5 SampledImage VertexStage 1|] // shoreTexture
                  Pipeline.descriptorSet<Unit>
                    [|Pipeline.descriptor 0 Sampler FragmentStage 1 // unfilteredSampler
                      Pipeline.descriptor 1 Sampler VertexStage 1|]|] // filteredSampler
                [||] [|colorAttachmentFormat|] None
                [|eyeUniform; underwaterUniform|]

        // make PhysicallyBasedDeferredUnderwaterPipeline
        let physicallyBasedDeferredUnderwaterPipeline =
            { PhysicallyBasedDeferredUnderwaterPipeline.Eye3dUniform = eyeUniform
              UnderwaterUniform = underwaterUniform
              Pipeline = pipeline }

        // fin
        physicallyBasedDeferredUnderwaterPipeline

    /// Destroy PhysicallyBasedDeferredUnderwaterPipeline.
    let destroyPhysicallyBasedDeferredUnderwaterPipeline (pipeline : PhysicallyBasedDeferredUnderwaterPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw the deferred underwater pass of a physically-based surface, drawing the water the eye is beneath over the
    /// scene into the color attachment.
    let drawPhysicallyBasedDeferredUnderwaterSurface
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (scattering : Color)
        (waterLevel : single)
        (ambientColor : Color)
        (ambientBrightness : single)
        (lightDownward : Vector3)
        (waveAngle : single)
        (waveHeight : single)
        (waveChoppiness : single)
        (wavePhase : single)
        (shoreChangeTime : GameTime)
        (shorePeriodSource : GameTime)
        (shorePeriod : GameTime)
        (shorePhase : single)
        (shoreBounds : Box2)
        (depthTexture : Texture)
        (compositionTexture : Texture)
        (irradianceMap : Texture)
        (shoreTexture : Texture)
        (unfilteredSampler : Sampler)
        (filteredSampler : Sampler)
        (colorAttachment : Texture)
        (resolution : Vector2i)
        (geometry : PhysicallyBasedGeometry)
        (pipeline : PhysicallyBasedDeferredUnderwaterPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.Flipped
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // only draw when required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanUnblended CullNone pipeline.Pipeline with
        | Some vkPipeline ->

            // specify uniforms
            let mutable uniformsDescriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify eye
                let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
                VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

                // specify underwater
                let underwater =
                    UnderwaterStruct
                        (scattering = scattering.V3,
                         waterLevel = waterLevel,
                         ambientColor = ambientColor.V3,
                         ambientBrightness = ambientBrightness,
                         lightDownward = lightDownward,
                         waveSettings = v4 waveAngle waveHeight waveChoppiness wavePhase,
                         shoreBounds = v4 shoreBounds.Min.X shoreBounds.Min.Y shoreBounds.Size.X shoreBounds.Size.Y,
                         shoreWave = v4 shoreChangeTime.SecondsF shorePeriodSource.SecondsF shorePeriod.SecondsF shorePhase)
                VulkanBuffer.uploadValue underwater pipeline.UnderwaterUniform context
                Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.UnderwaterUniform vkSet

                // specify textures
                Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
                Pipeline.writeDescriptorSampledTexture 3 0 compositionTexture vkSet
                Pipeline.writeDescriptorSampledTexture 4 0 irradianceMap vkSet
                Pipeline.writeDescriptorSampledTexture 5 0 shoreTexture vkSet

            // specify samplers
            let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 1 Unit pipeline.Pipeline $ fun vkSet ->
                Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet
                Pipeline.writeDescriptorSampler 1 0 filteredSampler vkSet

            // set up render
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] None renderArea (ClearAttachments Constants.Render.ViewportClearColor) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)

            // bind vertex and index buffers
            let vertexBuffers = [|geometry.VertexBuffer.VkBuffer; geometry.InstanceBuffer.VkBuffer|]
            let vertexOffsets = [|0UL; 0UL|]
            use vertexBuffersPin = new ArrayPin<_> (vertexBuffers)
            use vertexOffsetsPin = new ArrayPin<_> (vertexOffsets)
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffersPin.Pointer, vertexOffsetsPin.Pointer)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&uniformsDescriptorSet, 0u, nullPtr)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 1u, 1u, &&samplersDescriptorSet, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, 1u, 0u, 0, 0u)

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

            // report drawing
            Hl.reportDrawCall 1 true

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Begin the process of drawing physically-based forward surfaces.
    let beginPhysicallyBasedForwardSurfaces
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (lightCutoffMargin : single)
        (lightAmbientColor : Color)
        (lightAmbientBrightness : single)
        (lightShadowSamples : int)
        (lightShadowBias : single)
        (lightShadowSampleScalar : single)
        (lightShadowExponent : single)
        (lightShadowExponents : Vector4)
        (lightShadowDensity : single)
        (foggingBaseHeight : single)
        (foggingHeightFalloff : single)
        (distanceFogEnabled : int)
        (distanceFogType : int)
        (distanceFogStart : single)
        (distanceFogFinish : single)
        (distanceFogDensity : single)
        (distanceFogColor : Color)
        (ssvfEnabled : int)
        (ssvfIntensity : single)
        (ssvfSteps : int)
        (ssvfAsymmetry : single)
        (ssrrEnabled : int)
        (ssrrIntensity : single)
        (ssrrDetail : single)
        (ssrrRefinementsMax : int)
        (ssrrRayThickness : single)
        (ssrrDistanceCutoff : single)
        (ssrrDistanceCutoffMargin : single)
        (ssrrEdgeHorizontalMargin : single)
        (ssrrEdgeVerticalMargin : single)
        (shadowNear : single)
        (depthTexture : Texture)
        (colorTexture : Texture)
        (brdfTexture : Texture)
        (irradianceMap : Texture)
        (environmentFilterMap : Texture)
        (materialSamplers : Sampler array)
        (colorAttachments : VkImageView array)
        (depthAttachment : VkImageView)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (pipeline : PhysicallyBasedPipeline)
        (context : VulkanContext) =

        // compute vulkan-appropriate matrices, reversing depth as the geometry passes do
        let viewInverse = view.Inverted
        let projection = projectionUnflipped.FlippedReversed
        let projectionInverse = projection.Inverted
        let viewProjection = view * projection

        // specify uniforms
        let mutable uniformDescriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->

            // specify eye
            let eye = Eye3dStruct (center = eyeCenter, view = view, viewInverse = viewInverse, projection = projection, projectionInverse = projectionInverse, viewProjection = viewProjection)
            VulkanBuffer.uploadValue eye pipeline.Eye3dUniform context
            Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Eye3dUniform vkSet

            // specify lighting
            let mutable lighting = Lighting3dStruct ()
            lighting.lightCutoffMargin <- lightCutoffMargin
            lighting.lightAmbientColor <- lightAmbientColor.V3
            lighting.lightAmbientBrightness <- lightAmbientBrightness
            lighting.lightShadowSamples <- lightShadowSamples
            lighting.lightShadowBias <- lightShadowBias
            lighting.lightShadowSampleScalar <- lightShadowSampleScalar
            lighting.lightShadowExponent <- lightShadowExponent
            lighting.lightShadowDensity <- lightShadowDensity
            lighting.foggingBaseHeight <- foggingBaseHeight
            lighting.foggingHeightFalloff <- foggingHeightFalloff
            lighting.distanceFogEnabled <- distanceFogEnabled
            lighting.distanceFogType <- distanceFogType
            lighting.distanceFogStart <- distanceFogStart
            lighting.distanceFogFinish <- distanceFogFinish
            lighting.distanceFogDensity <- distanceFogDensity
            lighting.distanceFogColor <- distanceFogColor.V4
            lighting.ssvfEnabled <- ssvfEnabled
            lighting.ssvfIntensity <- ssvfIntensity
            lighting.ssvfSteps <- ssvfSteps
            lighting.ssvfAsymmetry <- ssvfAsymmetry
            lighting.ssrrEnabled <- ssrrEnabled
            lighting.ssrrIntensity <- ssrrIntensity
            lighting.ssrrDetail <- ssrrDetail
            lighting.ssrrRefinementsMax <- ssrrRefinementsMax
            lighting.ssrrRayThickness <- ssrrRayThickness
            lighting.ssrrDistanceCutoff <- ssrrDistanceCutoff
            lighting.ssrrDistanceCutoffMargin <- ssrrDistanceCutoffMargin
            lighting.ssrrEdgeHorizontalMargin <- ssrrEdgeHorizontalMargin
            lighting.ssrrEdgeVerticalMargin <- ssrrEdgeVerticalMargin
            lighting.shadowNear <- shadowNear
            lighting.shadowCascadeSplitLambda <- Constants.Render.ShadowCascadeSplitLambda
            lighting.lightShadowExponents <- lightShadowExponents
            VulkanBuffer.uploadValue lighting pipeline.Lighting3dUniform context
            Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.Lighting3dUniform vkSet

            // specify static environment textures
            Pipeline.writeDescriptorSampledTexture 2 0 depthTexture vkSet
            Pipeline.writeDescriptorSampledTexture 3 0 colorTexture vkSet
            Pipeline.writeDescriptorSampledTexture 4 0 brdfTexture vkSet
            Pipeline.writeDescriptorSampledTexture 5 0 irradianceMap vkSet
            Pipeline.writeDescriptorSampledTexture 6 0 environmentFilterMap vkSet

        // specify samplers
        let mutable samplersDescriptorSet = Pipeline.specifyDescriptorSet 3 Unit pipeline.Pipeline $ fun vkSet ->
            Pipeline.writeDescriptorSampler 0 0 materialSamplers[0] vkSet
            Pipeline.writeDescriptorSampler 1 0 materialSamplers[1] vkSet
            Pipeline.writeDescriptorSampler 2 0 materialSamplers[2] vkSet
            Pipeline.writeDescriptorSampler 3 0 materialSamplers[3] vkSet
            Pipeline.writeDescriptorSampler 4 0 materialSamplers[4] vkSet
            Pipeline.writeDescriptorSampler 5 0 materialSamplers[5] vkSet

        // set up render
        let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
        let mutable vkViewport = Hl.makeViewport false renderArea
        Hl.withRenderingInfo colorAttachments (Some depthAttachment) renderArea LoadAttachments true $ fun renderingInfo ->
            let mutable renderingInfo = renderingInfo
            DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
        DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
        DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)

        // fin
        (uniformDescriptorSet, samplersDescriptorSet)

    /// Draw a batch of physically-based forward surfaces.
    /// TODO: P1: consider altering the representation of incoming light maps and lights data so that each can be
    /// uploaded with a single driver call.
    let drawPhysicallyBasedForwardSurfaces
        (morphTargetWeights : single array)
        (bones : Matrix4x4 array)
        (surfacesCount : int)
        (instanceFields : single array)
        (mirrored : bool)
        (irradianceMaps : Texture array)
        (environmentFilterMaps : Texture array)
        (shadowTextureArray : Texture)
        (shadowMapArray : Texture)
        (shadowCascades : Texture array)
        (shadowVistas : Texture array)
        (lightMapOrigins : Vector3 array)
        (lightMapMins : Vector3 array)
        (lightMapSizes : Vector3 array)
        (lightMapAmbientColors : Color array)
        (lightMapAmbientBrightnesses : single array)
        (lightMapsMax : int)
        (lightMapsCount : int)
        (lightMapSingletonBlendMargin : single)
        (lightOrigins : Vector3 array)
        (lightDirections : Vector3 array)
        (lightColors : Color array)
        (lightBrightnesses : single array)
        (lightAttenuationLinears : single array)
        (lightAttenuationQuadratics : single array)
        (lightSpecularities : single array)
        (lightCutoffs : single array)
        (lightTypes : int array)
        (lightRadii : single array)
        (lightConeInners : single array)
        (lightConeOuters : single array)
        (lightDesireFogs : int array)
        (lightShadowIndices : int array)
        (lightsMax : int)
        (lightsCount : int)
        (shadowMatrices : Matrix4x4 array)
        (material : PhysicallyBasedMaterial)
        (geometry : PhysicallyBasedGeometry)
        (uniformsDescriptorSet : VkDescriptorSet)
        (samplersDescriptorSet : VkDescriptorSet)
        (pipeline : PhysicallyBasedPipeline)
        (context : VulkanContext) =

        // only draw when required vkPipeline exists
        let blend = Pipeline.blendToVkBlend material.Blend
        match Pipeline.tryGetVkPipeline blend material.CullMode pipeline.Pipeline with
        | Some vkPipeline ->

            // specify instancing
            use instanceFieldsPin = new ArrayPin<_> (instanceFields)
            VulkanBuffer.uploadData (Constants.Render.InstanceFieldCount * sizeof<single>) surfacesCount instanceFieldsPin.NativeInt geometry.InstanceBuffer context

            // specify material
            let materialDescriptorSet = Pipeline.specifyDescriptorSet 1 material pipeline.Pipeline $ fun vkSet ->
                let imageViews = NativePtr.stackalloc<VkImageView> 15
                NativePtr.set imageViews 0 material.AlbedoTexture.ImageView
                NativePtr.set imageViews 1 material.RoughnessTexture.ImageView
                NativePtr.set imageViews 2 material.MetallicTexture.ImageView
                NativePtr.set imageViews 3 material.AmbientOcclusionTexture.ImageView
                NativePtr.set imageViews 4 material.EmissionTexture.ImageView
                NativePtr.set imageViews 5 material.NormalTexture.ImageView
                NativePtr.set imageViews 6 material.SubdermalTexture.ImageView
                NativePtr.set imageViews 7 material.FinenessTexture.ImageView
                NativePtr.set imageViews 8 material.ScatterTexture.ImageView
                NativePtr.set imageViews 9 material.SharedImage0Texture.ImageView
                NativePtr.set imageViews 10 material.SharedImage1Texture.ImageView
                NativePtr.set imageViews 11 material.SharedImage2Texture.ImageView
                NativePtr.set imageViews 12 material.UserDefinedImage0Texture.ImageView
                NativePtr.set imageViews 13 material.UserDefinedImage1Texture.ImageView
                NativePtr.set imageViews 14 material.UserDefinedImage2Texture.ImageView
                Pipeline.writeDescriptorSampledImageViewBindings 0 15 imageViews vkSet

            // specify dynamic
            // NOTE: we do more work on bones specification even when there aren't bones to specify than in the other
            // draw calls.
            let dynamicDescriptorSet = Pipeline.specifyDescriptorSet 2 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->

                // specify morph targets and bones when animated
                if bones.Length > 0 then
                    match geometry.MorphTargetsOpt with
                    | ValueSome morphTargets -> Pipeline.writeDescriptorStorageVkBuffer 0 0 morphTargets.OffsetBuffer.VkBuffer vkSet
                    | ValueNone -> ()
                    uploadMorphTargets morphTargetWeights geometry pipeline.MorphTargetUniform context
                    Pipeline.writeDescriptorUniformBuffer 1 0 pipeline.MorphTargetUniform vkSet
                    use bonesPin = new ArrayPin<_> (bones)
                    let bonesCount = min bones.Length Constants.Render.BonesMax
                    VulkanBuffer.uploadData sizeof<Matrix4x4> bonesCount bonesPin.NativeInt pipeline.BoneUniform context
                    Pipeline.writeDescriptorUniformBuffer 2 0 pipeline.BoneUniform vkSet

                // specify light maps
                let mutable lightMap = LightMapStruct ()
                use lightMapPtr = fixed &lightMap
                for i in 0 .. dec lightMapsMax do
                    if i < lightMapOrigins.Length then
                        lightMap.origin <- lightMapOrigins[i]
                        lightMap.min <- lightMapMins[i]
                        lightMap.size <- lightMapSizes[i]
                        lightMap.ambientColor <- lightMapAmbientColors[i].V3
                        lightMap.ambientBrightness <- lightMapAmbientBrightnesses[i]
                    else lightMap <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<LightMapStruct>) 0 sizeof<LightMapStruct> 1 (NativePtr.toNativeInt lightMapPtr) pipeline.LightMapUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<LightMapStruct> lightMapsMax pipeline.LightMapUniform context
                Pipeline.writeDescriptorUniformBuffer 3 0 pipeline.LightMapUniform vkSet

                // specify lighting 3
                let mutable lighting3 = Lighting3d3Struct ()
                lighting3.lightMapsCount <- lightMapsCount
                lighting3.lightMapSingletonBlendMargin <- lightMapSingletonBlendMargin
                lighting3.lightsCount <- lightsCount
                VulkanBuffer.uploadValue lighting3 pipeline.Lighting3d3Uniform context
                Pipeline.writeDescriptorUniformBuffer 4 0 pipeline.Lighting3d3Uniform vkSet

                // specify lights
                let mutable light = Light3dStruct ()
                use lightPtr = fixed &light
                for i in 0 .. dec lightsMax do
                    if i < lightOrigins.Length then
                        light.origin <- lightOrigins[i]
                        light.direction <- lightDirections[i]
                        light.color <- lightColors[i].V3
                        light.brightness <- lightBrightnesses[i]
                        light.attenuationLinear <- lightAttenuationLinears[i]
                        light.attenuationQuadratic <- lightAttenuationQuadratics[i]
                        light.specularity <- lightSpecularities[i]
                        light.cutoff <- lightCutoffs[i]
                        light.lightType <- lightTypes[i]
                        light.radius <- lightRadii[i]
                        light.coneInner <- lightConeInners[i]
                        light.coneOuter <- lightConeOuters[i]
                        light.desireFog <- lightDesireFogs[i]
                        light.shadowIndex <- lightShadowIndices[i]
                    else light <- Unchecked.defaultof<_>
                    VulkanBuffer.writeSubdata (i * sizeof<Light3dStruct>) 0 sizeof<Light3dStruct> 1 (NativePtr.toNativeInt lightPtr) pipeline.LightUniform context
                VulkanBuffer.flushSubdata 0 0 sizeof<Light3dStruct> lightsMax pipeline.LightUniform context
                Pipeline.writeDescriptorUniformBuffer 5 0 pipeline.LightUniform vkSet

                // specify shadow matrices
                use shadowMatricesPin = new ArrayPin<_> (shadowMatrices)
                let shadowMatricesCount = min shadowMatrices.Length Constants.Render.ShadowMatricesMax
                VulkanBuffer.uploadData sizeof<Matrix4x4> shadowMatricesCount shadowMatricesPin.NativeInt pipeline.ShadowMatrixUniform context
                Pipeline.writeDescriptorUniformBuffer 6 0 pipeline.ShadowMatrixUniform vkSet

                // specify dynamic environment textures
                Pipeline.writeDescriptorSampledTextures 7 0 (Array.tryTake lightMapsMax irradianceMaps) vkSet
                Pipeline.writeDescriptorSampledTextures 8 0 (Array.tryTake lightMapsMax environmentFilterMaps) vkSet
                Pipeline.writeDescriptorSampledTexture 9 0 shadowTextureArray vkSet
                Pipeline.writeDescriptorSampledTexture 10 0 shadowMapArray vkSet
                Pipeline.writeDescriptorSampledTextures 11 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowCascades) vkSet
                Pipeline.writeDescriptorSampledTextures 12 0 (Array.tryTake Constants.Render.ShadowCascadesMax shadowVistas) vkSet

            // set up pipeline
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, if mirrored then VkFrontFace.Clockwise else VkFrontFace.CounterClockwise)
            DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, not material.DepthTest.IsAlwaysPassTest)
            DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, material.DepthWrite)
            DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, Pipeline.depthTestToVkCompareOpReversed material.DepthTest)

            // bind vertex and index buffers
            // OPTIMIZATION: eliding ArrayPins here since this is one of the high-frequency draw calls.
            let vertexBuffers = NativePtr.stackalloc<VkBuffer> 2
            NativePtr.set vertexBuffers 0 geometry.VertexBuffer.VkBuffer
            NativePtr.set vertexBuffers 1 geometry.InstanceBuffer.VkBuffer
            let vertexOffsets = NativePtr.stackalloc<uint64> 2
            NativePtr.set vertexOffsets 0 0UL
            NativePtr.set vertexOffsets 1 0UL
            DeviceApi.vkCmdBindVertexBuffers (context.RenderCommandBuffer, 0u, 2u, vertexBuffers, vertexOffsets)
            DeviceApi.vkCmdBindIndexBuffer (context.RenderCommandBuffer, geometry.IndexBuffer.VkBuffer, 0UL, VkIndexType.Uint32)

            // bind descriptor sets
            let descriptorSets = NativePtr.stackalloc<VkDescriptorSet> 4
            NativePtr.set descriptorSets 0 uniformsDescriptorSet
            NativePtr.set descriptorSets 1 materialDescriptorSet
            NativePtr.set descriptorSets 2 dynamicDescriptorSet
            NativePtr.set descriptorSets 3 samplersDescriptorSet
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 4u, descriptorSets, 0u, nullPtr)

            // draw
            DeviceApi.vkCmdDrawIndexed (context.RenderCommandBuffer, uint geometry.ElementCount, uint surfacesCount, 0u, 0, 0u)

            // report drawing
            Hl.reportDrawCall surfacesCount false

            // advance instancing
            VulkanBuffer.advance geometry.InstanceBuffer

            // advance pipeline
            Pipeline.advance pipeline.Pipeline

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// End the process of drawing physically-based forward surfaces.
    let endPhysicallyBasedForwardSurfaces (_ : PhysicallyBasedPipeline) (context : VulkanContext)=

        // tear down render
        DeviceApi.vkCmdEndRendering context.RenderCommandBuffer

        // report draw scope
        Hl.reportDrawScope ()

    let createPhysicallyBasedPipelines lightMapsMax lightsMax (shadowAttachments : PhysicallyBasedShadowAttachments3d) (eyeAttachments : PhysicallyBasedEyeAttachments3d) (passAttachments : PhysicallyBasedPassAttachments3d) context =

        // create 1d box filter pipeline
        let filterBox1dPipeline = createFilterBoxPipeline Constants.Paths.FilterBox1dShaderFilePath R16f

        // create bilateral down-sample pipeline
        let filterBilateralDownSamplePipeline =
            createFilterDownSamplePipeline
                Constants.Paths.FilterBilateralDownSample4dShaderFilePath
                [|eyeAttachments.DownSampleColorAttachment.ImageFormat
                  eyeAttachments.DownSampleDepthAttachment.ImageFormat|]

        // create bilateral up-sample pipeline
        let filterBilateralUpSamplePipeline =
            createFilterUpSamplePipeline
                Constants.Paths.FilterBilateralUpSample4dShaderFilePath
                eyeAttachments.UpSampleColorAttachment.ImageFormat

        // create esm gaussian filter pipeline
        let filterGaussianEsmPipeline = createFilterGaussianEsmPipeline Rg32f context

        // create depth-of-field gaussian filter pipeline
        let filterGaussianDofPipeline = createFilterGaussianDofPipeline Rgba16f context

        // create depth-of-field filter pipelines
        let filterDepthOfFieldAdaptationPipeline = createFilterDepthOfFieldAdaptationPipeline eyeAttachments.DepthOfFieldAdaptationAttachment.ImageFormat context
        let filterDepthOfFieldPipeline = createFilterDepthOfFieldPipeline Rgba16f context

        // create bloom extract filter pipeline
        let filterBloomExtractPipeline = createFilterBloomExtractPipeline eyeAttachments.BloomExtractAttachment.ImageFormat context

        // create bloom down-sample filter pipeline
        let filterBloomDownSamplePipeline = createFilterBloomDownSamplePipeline eyeAttachments.BloomSampleAttachments[0].ImageFormat context

        // create bloom up-sample filter pipeline
        let filterBloomUpSamplePipeline = createFilterBloomUpSamplePipeline eyeAttachments.BloomSampleAttachments[0].ImageFormat context

        // create bloom apply filter pipeline
        let filterBloomApplyPipeline = createFilterBloomApplyPipeline eyeAttachments.BloomApplyAttachment.ImageFormat context

        // create auto-exposure filter pipelines
        let filterAutoExposureMeteringPipeline = createFilterAutoExposureMeteringPipeline eyeAttachments.AutoExposureMeteringAttachment.ImageFormat
        let filterAutoExposureAdaptationPipeline = createFilterAutoExposureAdaptationPipeline eyeAttachments.AutoExposureAdaptationAttachment.ImageFormat context

        // create tone-mapping filter pipeline
        let filterToneMappingPipeline = createFilterToneMappingPipeline passAttachments.ToneMappingAttachment.ImageFormat context

        // create smaa filter pipelines
        let filterSmaaEdgeDetectionPipeline = createFilterSmaaEdgeDetectionPipeline passAttachments.SmaaEdgeAttachment.ImageFormat context
        let filterSmaaBlendingWeightPipeline = createFilterSmaaBlendingWeightPipeline passAttachments.SmaaBlendingWeightAttachment.ImageFormat context
        let filterSmaaNeighborhoodBlendingPipeline = createFilterSmaaNeighborhoodBlendingPipeline passAttachments.ColorFull0Attachment.ImageFormat

        // create fxaa filter pipeline
        let filterFxaaPipeline = createFilterFxaaPipeline passAttachments.ColorFull0Attachment.ImageFormat context

        // create chromatic aberration filter pipeline
        let filterChromaticAberrationPipeline = createFilterChromaticAberrationPipeline Rgba16f context

        // create gamma-correction filter pipeline
        let filterGammaCorrectionPipeline = createFilterGammaCorrectionPipeline eyeAttachments.GammaCorrectionAttachment.ImageFormat context

        // create shadow static point pipeline
        let (shadowMapArrayColorAttachment, shadowMapArrayZAttachment) = shadowAttachments.ShadowMapArrayAttachments
        let shadowStaticPointPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowStaticPointShaderFilePath
                StaticVertices
                [|shadowMapArrayColorAttachment.ImageFormat|]
                shadowMapArrayZAttachment.ImageFormat
                context

        // create shadow static spot pipeline
        let (shadowTextureArrayColorAttachment, shadowTextureArrayZAttachment) = shadowAttachments.ShadowTextureArrayAttachments
        let shadowStaticSpotPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowStaticSpotShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow static directional pipeline
        let shadowStaticDirectionalPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowStaticDirectionalShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow animated point pipeline
        let shadowAnimatedPointPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowAnimatedPointShaderFilePath
                AnimatedVertices
                [|shadowMapArrayColorAttachment.ImageFormat|]
                shadowMapArrayZAttachment.ImageFormat
                context

        // create shadow animated spot pipeline
        let shadowAnimatedSpotPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowAnimatedSpotShaderFilePath
                AnimatedVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow animated directional pipeline
        let shadowAnimatedDirectionalPipeline =
            createPhysicallyBasedShadowPipeline
                Constants.Paths.PhysicallyBasedShadowAnimatedDirectionalShaderFilePath
                AnimatedVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow terrain point pipeline
        let shadowTerrainPointPipeline =
            createPhysicallyBasedTerrainPipeline
                Constants.Paths.PhysicallyBasedShadowTerrainPointShaderFilePath
                [|shadowMapArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow terrain spot pipeline
        let shadowTerrainSpotPipeline =
            createPhysicallyBasedTerrainPipeline
                Constants.Paths.PhysicallyBasedShadowTerrainSpotShaderFilePath
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow terrain directional pipeline
        let shadowTerrainDirectionalPipeline =
            createPhysicallyBasedTerrainPipeline
                Constants.Paths.PhysicallyBasedShadowTerrainDirectionalShaderFilePath
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow foliage point pipeline
        let shadowFoliagePointPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliagePointShaderFilePath
                StaticVertices
                [|shadowMapArrayColorAttachment.ImageFormat|]
                shadowMapArrayZAttachment.ImageFormat
                context

        // create shadow foliage spot pipeline
        let shadowFoliageSpotPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliageSpotShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow foliage directional pipeline
        let shadowFoliageDirectionalPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliageDirectionalShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow foliage impostor point pipeline
        let shadowFoliageImpostorPointPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliageImpostorPointShaderFilePath
                StaticVertices
                [|shadowMapArrayColorAttachment.ImageFormat|]
                shadowMapArrayZAttachment.ImageFormat
                context

        // create shadow foliage impostor spot pipeline
        let shadowFoliageImpostorSpotPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliageImpostorSpotShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create shadow foliage impostor directional pipeline
        let shadowFoliageImpostorDirectionalPipeline =
            createPhysicallyBasedShadowFoliagePipeline
                Constants.Paths.PhysicallyBasedShadowFoliageImpostorDirectionalShaderFilePath
                StaticVertices
                [|shadowTextureArrayColorAttachment.ImageFormat|]
                shadowTextureArrayZAttachment.ImageFormat
                context

        // create deferred static pipeline
        let (depth, albedoPlus, material, normalPlus, subdermalPlus, scatterPlus, clearCoatPlus, userDefinedBuffer, depthBuffer) =
            passAttachments.GeometryAttachments
        let deferredColorAttachmentFormats =
            [|depth.ImageFormat; albedoPlus.ImageFormat; material.ImageFormat; normalPlus.ImageFormat; subdermalPlus.ImageFormat; scatterPlus.ImageFormat; clearCoatPlus.ImageFormat; userDefinedBuffer.ImageFormat|]
        let deferredStaticPipeline =
            createPhysicallyBasedPipeline
                lightMapsMax
                lightsMax
                Constants.Paths.PhysicallyBasedDeferredStaticShaderFilePath
                [|VulkanUnblended|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context

        // create deferred static clipped pipeline
        let deferredStaticClippedPipeline =
            createPhysicallyBasedPipeline
                lightMapsMax
                lightsMax
                Constants.Paths.PhysicallyBasedDeferredStaticClippedShaderFilePath
                [|VulkanUnblended|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context

        // create deferred animated pipeline
        let deferredAnimatedPipeline =
            createPhysicallyBasedPipeline
                lightMapsMax
                lightsMax
                Constants.Paths.PhysicallyBasedDeferredAnimatedShaderFilePath
                [|VulkanUnblended|]
                [|CullNone; CullBack; CullFront|]
                AnimatedVertices
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context

        // create deferred foliage pipeline
        let deferredFoliagePipeline =
            createPhysicallyBasedPipeline
                lightMapsMax
                lightsMax
                Constants.Paths.PhysicallyBasedDeferredFoliageShaderFilePath
                [|VulkanUnblended|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context

        // create deferred foliage impostor pipeline
        let deferredFoliageImpostorPipeline =
            createPhysicallyBasedPipeline
                lightMapsMax
                lightsMax
                Constants.Paths.PhysicallyBasedDeferredFoliageImpostorShaderFilePath
                [|VulkanUnblended|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context

        // create deferred terrain pipeline
        let deferredTerrainPipeline =
            createPhysicallyBasedTerrainPipeline
                Constants.Paths.PhysicallyBasedDeferredTerrainShaderFilePath
                deferredColorAttachmentFormats
                depthBuffer.ImageFormat
                context
        
        // create deferred lighting pipelines
        let deferredLightingPipeline = createPhysicallyBasedDeferredLighting3dPipeline passAttachments.LightingAttachment.ImageFormat context
        let deferredFoggingPipeline = createPhysicallyBasedDeferredFogging3dPipeline eyeAttachments.FoggingAttachment.ImageFormat context
        let deferredLightMappingPipeline = createPhysicallyBasedDeferredLightMappingPipeline passAttachments.LightMappingAttachment.ImageFormat context
        let deferredAmbientPipeline = createPhysicallyBasedDeferredAmbientPipeline passAttachments.AmbientAttachment.ImageFormat context
        let deferredIrradiancePipeline = createPhysicallyBasedDeferredIrradiancePipeline passAttachments.IrradianceAttachment.ImageFormat context
        let deferredEnvironmentFilterPipeline = createPhysicallyBasedDeferredEnvironmentFilterPipeline passAttachments.EnvironmentFilterAttachment.ImageFormat context
        let deferredSsaoPipeline = createPhysicallyBasedDeferredSsaoPipeline passAttachments.SsaoUnfilteredAttachment.ImageFormat context
        let deferredSsgiPipeline = createPhysicallyBasedDeferredSsgiPipeline passAttachments.SsgiUnfilteredAttachment.ImageFormat context
        let deferredSsgiFilterPipeline = createPhysicallyBasedDeferredSsgiFilterPipeline passAttachments.SsgiFilteredAttachment.ImageFormat context
        let deferredSsgiTemporalPipeline = createPhysicallyBasedDeferredSsgiTemporalPipeline [|(fst eyeAttachments.SsgiTemporalAttachments[0]).ImageFormat; (snd eyeAttachments.SsgiTemporalAttachments[0]).ImageFormat|] context
        let deferredSsrlPipeline = createPhysicallyBasedDeferredSsrlPipeline [|(fst passAttachments.SsrlAttachments).ImageFormat; (snd passAttachments.SsrlAttachments).ImageFormat|] context
        let deferredSsrlTemporalPipeline = createPhysicallyBasedDeferredSsrlTemporalPipeline [|(fst eyeAttachments.SsrlTemporalAttachments[0]).ImageFormat; (snd eyeAttachments.SsrlTemporalAttachments[0]).ImageFormat|] context
        let deferredColoringPipeline = createPhysicallyBasedDeferredColoringPipeline [|(fst passAttachments.ColoringAttachments).ImageFormat; (snd passAttachments.ColoringAttachments).ImageFormat|] context
        let deferredCompositionPipeline = createPhysicallyBasedDeferredCompositionPipeline passAttachments.CompositionAttachment.ImageFormat context
        let deferredAtmospherePipeline = createPhysicallyBasedDeferredAtmospherePipeline passAttachments.CompositionAttachment.ImageFormat context
        let deferredUnderwaterPipeline = createPhysicallyBasedDeferredUnderwaterPipeline passAttachments.ColorFull0Attachment.ImageFormat context
        
        // create forward static pipeline
        let composition = passAttachments.CompositionAttachment
        let forwardStaticPipeline =
            createPhysicallyBasedPipeline
                Constants.Render.LightMapsMaxForward
                Constants.Render.LightsMaxForward
                Constants.Paths.PhysicallyBasedForwardStaticShaderFilePath
                [|VulkanUnblended; VulkanTransparent; VulkanAdditive; VulkanSummation; VulkanOverwrite|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                [|depth.ImageFormat; composition.ImageFormat|]
                depthBuffer.ImageFormat
                context

        // create forward animated pipeline
        let forwardAnimatedPipeline =
            createPhysicallyBasedPipeline
                Constants.Render.LightMapsMaxForward
                Constants.Render.LightsMaxForward
                Constants.Paths.PhysicallyBasedForwardAnimatedShaderFilePath
                [|VulkanUnblended; VulkanTransparent; VulkanAdditive; VulkanSummation; VulkanOverwrite|]
                [|CullNone; CullBack; CullFront|]
                AnimatedVertices
                [|depth.ImageFormat; composition.ImageFormat|]
                depthBuffer.ImageFormat
                context

        // create forward water pipeline
        let forwardWaterPipeline =
            createPhysicallyBasedPipeline
                Constants.Render.LightMapsMaxWater
                Constants.Render.LightsMaxWater
                Constants.Paths.PhysicallyBasedForwardWaterShaderFilePath
                [|VulkanUnblended; VulkanTransparent; VulkanAdditive; VulkanSummation; VulkanOverwrite|]
                [|CullNone; CullBack; CullFront|]
                StaticVertices
                [|depth.ImageFormat; composition.ImageFormat|]
                depthBuffer.ImageFormat
                context
        
        // create PhysicallyBasedPipelines
        let physicallyBasedPipelines =
            { FilterBox1dPipeline = filterBox1dPipeline
              FilterBilateralDownSamplePipeline = filterBilateralDownSamplePipeline
              FilterBilateralUpSamplePipeline = filterBilateralUpSamplePipeline
              FilterGaussianEsmPipeline = filterGaussianEsmPipeline
              FilterGaussianDofPipeline = filterGaussianDofPipeline
              FilterDepthOfFieldAdaptationPipeline = filterDepthOfFieldAdaptationPipeline
              FilterDepthOfFieldPipeline = filterDepthOfFieldPipeline
              FilterBloomExtractPipeline = filterBloomExtractPipeline
              FilterBloomDownSamplePipeline = filterBloomDownSamplePipeline
              FilterBloomUpSamplePipeline = filterBloomUpSamplePipeline
              FilterBloomApplyPipeline = filterBloomApplyPipeline
              FilterAutoExposureMeteringPipeline = filterAutoExposureMeteringPipeline
              FilterAutoExposureAdaptationPipeline = filterAutoExposureAdaptationPipeline
              FilterToneMappingPipeline = filterToneMappingPipeline
              FilterSmaaEdgeDetectionPipeline = filterSmaaEdgeDetectionPipeline
              FilterSmaaBlendingWeightPipeline = filterSmaaBlendingWeightPipeline
              FilterSmaaNeighborhoodBlendingPipeline = filterSmaaNeighborhoodBlendingPipeline
              FilterFxaaPipeline = filterFxaaPipeline
              FilterChromaticAberrationPipeline = filterChromaticAberrationPipeline
              FilterGammaCorrectionPipeline = filterGammaCorrectionPipeline
              ShadowStaticPointPipeline = shadowStaticPointPipeline
              ShadowStaticSpotPipeline = shadowStaticSpotPipeline
              ShadowStaticDirectionalPipeline = shadowStaticDirectionalPipeline
              ShadowAnimatedPointPipeline = shadowAnimatedPointPipeline
              ShadowAnimatedSpotPipeline = shadowAnimatedSpotPipeline
              ShadowAnimatedDirectionalPipeline = shadowAnimatedDirectionalPipeline
              ShadowTerrainPointPipeline = shadowTerrainPointPipeline
              ShadowTerrainSpotPipeline = shadowTerrainSpotPipeline
              ShadowTerrainDirectionalPipeline = shadowTerrainDirectionalPipeline
              ShadowFoliagePointPipeline = shadowFoliagePointPipeline
              ShadowFoliageSpotPipeline = shadowFoliageSpotPipeline
              ShadowFoliageDirectionalPipeline = shadowFoliageDirectionalPipeline
              ShadowFoliageImpostorPointPipeline = shadowFoliageImpostorPointPipeline
              ShadowFoliageImpostorSpotPipeline = shadowFoliageImpostorSpotPipeline
              ShadowFoliageImpostorDirectionalPipeline = shadowFoliageImpostorDirectionalPipeline
              DeferredStaticPipeline = deferredStaticPipeline
              DeferredStaticClippedPipeline = deferredStaticClippedPipeline
              DeferredAnimatedPipeline = deferredAnimatedPipeline
              DeferredFoliagePipeline = deferredFoliagePipeline
              DeferredFoliageImpostorPipeline = deferredFoliageImpostorPipeline
              DeferredTerrainPipeline = deferredTerrainPipeline
              DeferredLighting3dPipeline = deferredLightingPipeline
              DeferredFogging3dPipeline = deferredFoggingPipeline
              DeferredLightMappingPipeline = deferredLightMappingPipeline
              DeferredAmbientPipeline = deferredAmbientPipeline
              DeferredIrradiancePipeline = deferredIrradiancePipeline
              DeferredEnvironmentFilterPipeline = deferredEnvironmentFilterPipeline
              DeferredSsaoPipeline = deferredSsaoPipeline
              DeferredSsgiPipeline = deferredSsgiPipeline
              DeferredSsgiFilterPipeline = deferredSsgiFilterPipeline
              DeferredSsgiTemporalPipeline = deferredSsgiTemporalPipeline
              DeferredSsrlPipeline = deferredSsrlPipeline
              DeferredSsrlTemporalPipeline = deferredSsrlTemporalPipeline
              DeferredColoringPipeline = deferredColoringPipeline
              DeferredCompositionPipeline = deferredCompositionPipeline
              DeferredAtmospherePipeline = deferredAtmospherePipeline
              DeferredUnderwaterPipeline = deferredUnderwaterPipeline
              ForwardStaticPipeline = forwardStaticPipeline
              ForwardAnimatedPipeline = forwardAnimatedPipeline
              ForwardWaterPipeline = forwardWaterPipeline
              UserDefinedDeferredStaticPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedDeferredStaticClippedPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedDeferredAnimatedPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedFoliagePipelines = dictPlus StringComparer.Ordinal []
              UserDefinedForwardStaticPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedForwardAnimatedPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedTerrainPipelines = dictPlus StringComparer.Ordinal []
              UserDefinedWaterPipelines = dictPlus StringComparer.Ordinal [] }

        // fin
        physicallyBasedPipelines

    let beginPhysicallyBasedPipelines physicallyBasedPipelines =
        Pipeline.beginFrame physicallyBasedPipelines.FilterBox1dPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBilateralDownSamplePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBilateralUpSamplePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterGaussianEsmPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterGaussianDofPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterDepthOfFieldAdaptationPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterDepthOfFieldPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBloomExtractPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBloomDownSamplePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBloomUpSamplePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterBloomApplyPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterAutoExposureMeteringPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterAutoExposureAdaptationPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterToneMappingPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterSmaaEdgeDetectionPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterSmaaBlendingWeightPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterSmaaNeighborhoodBlendingPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterFxaaPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterChromaticAberrationPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.FilterGammaCorrectionPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowStaticPointPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowStaticSpotPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowStaticDirectionalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowAnimatedPointPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowAnimatedSpotPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowAnimatedDirectionalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowTerrainPointPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowTerrainSpotPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowTerrainDirectionalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliagePointPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliageSpotPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliageDirectionalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliageImpostorPointPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliageImpostorSpotPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ShadowFoliageImpostorDirectionalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredStaticPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredStaticClippedPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredAnimatedPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredFoliagePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredFoliageImpostorPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredTerrainPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredLighting3dPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredFogging3dPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredLightMappingPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredAmbientPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredIrradiancePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredEnvironmentFilterPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsaoPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsgiPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsgiFilterPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsgiTemporalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsrlPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredSsrlTemporalPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredColoringPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredCompositionPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredAtmospherePipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.DeferredUnderwaterPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ForwardStaticPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ForwardAnimatedPipeline.Pipeline
        Pipeline.beginFrame physicallyBasedPipelines.ForwardWaterPipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedFoliagePipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedForwardStaticPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedForwardAnimatedPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedTerrainPipelines.Values do Pipeline.beginFrame pipeline.Pipeline
        for pipeline in physicallyBasedPipelines.UserDefinedWaterPipelines.Values do Pipeline.beginFrame pipeline.Pipeline

    let destroyPhysicallyBasedPipelines physicallyBasedPipelines context =
        destroyFilterBoxPipeline physicallyBasedPipelines.FilterBox1dPipeline context
        destroyFilterDownSamplePipeline physicallyBasedPipelines.FilterBilateralDownSamplePipeline context
        destroyFilterUpSamplePipeline physicallyBasedPipelines.FilterBilateralUpSamplePipeline context
        destroyFilterGaussianEsmPipeline physicallyBasedPipelines.FilterGaussianEsmPipeline context
        destroyFilterGaussianDofPipeline physicallyBasedPipelines.FilterGaussianDofPipeline context
        destroyFilterDepthOfFieldAdaptationPipeline physicallyBasedPipelines.FilterDepthOfFieldAdaptationPipeline context
        destroyFilterDepthOfFieldPipeline physicallyBasedPipelines.FilterDepthOfFieldPipeline context
        destroyFilterBloomExtractPipeline physicallyBasedPipelines.FilterBloomExtractPipeline context
        destroyFilterBloomDownSamplePipeline physicallyBasedPipelines.FilterBloomDownSamplePipeline context
        destroyFilterBloomUpSamplePipeline physicallyBasedPipelines.FilterBloomUpSamplePipeline context
        destroyFilterBloomApplyPipeline physicallyBasedPipelines.FilterBloomApplyPipeline context
        destroyFilterAutoExposureMeteringPipeline physicallyBasedPipelines.FilterAutoExposureMeteringPipeline context
        destroyFilterAutoExposureAdaptationPipeline physicallyBasedPipelines.FilterAutoExposureAdaptationPipeline context
        destroyFilterToneMappingPipeline physicallyBasedPipelines.FilterToneMappingPipeline context
        destroyFilterSmaaEdgeDetectionPipeline physicallyBasedPipelines.FilterSmaaEdgeDetectionPipeline context
        destroyFilterSmaaBlendingWeightPipeline physicallyBasedPipelines.FilterSmaaBlendingWeightPipeline context
        destroyFilterSmaaNeighborhoodBlendingPipeline physicallyBasedPipelines.FilterSmaaNeighborhoodBlendingPipeline context
        destroyFilterFxaaPipeline physicallyBasedPipelines.FilterFxaaPipeline context
        destroyFilterChromaticAberrationPipeline physicallyBasedPipelines.FilterChromaticAberrationPipeline context
        destroyFilterGammaCorrectionPipeline physicallyBasedPipelines.FilterGammaCorrectionPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowStaticPointPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowStaticSpotPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowStaticDirectionalPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowAnimatedPointPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowAnimatedSpotPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowAnimatedDirectionalPipeline context
        destroyPhysicallyBasedDeferredTerrainPipeline physicallyBasedPipelines.ShadowTerrainPointPipeline context
        destroyPhysicallyBasedDeferredTerrainPipeline physicallyBasedPipelines.ShadowTerrainSpotPipeline context
        destroyPhysicallyBasedDeferredTerrainPipeline physicallyBasedPipelines.ShadowTerrainDirectionalPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliagePointPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliageSpotPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliageDirectionalPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliageImpostorPointPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliageImpostorSpotPipeline context
        destroyPhysicallyBasedShadowPipeline physicallyBasedPipelines.ShadowFoliageImpostorDirectionalPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.DeferredStaticPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.DeferredStaticClippedPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.DeferredAnimatedPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.DeferredFoliagePipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.DeferredFoliageImpostorPipeline context
        destroyPhysicallyBasedDeferredTerrainPipeline physicallyBasedPipelines.DeferredTerrainPipeline context
        destroyPhysicallyBasedDeferredLighting3dPipeline physicallyBasedPipelines.DeferredLighting3dPipeline context
        destroyPhysicallyBasedDeferredFogging3dPipeline physicallyBasedPipelines.DeferredFogging3dPipeline context
        destroyPhysicallyBasedDeferredLightMappingPipeline physicallyBasedPipelines.DeferredLightMappingPipeline context
        destroyPhysicallyBasedDeferredAmbientPipeline physicallyBasedPipelines.DeferredAmbientPipeline context
        destroyPhysicallyBasedDeferredIrradiancePipeline physicallyBasedPipelines.DeferredIrradiancePipeline context
        destroyPhysicallyBasedDeferredEnvironmentFilterPipeline physicallyBasedPipelines.DeferredEnvironmentFilterPipeline context
        destroyPhysicallyBasedDeferredSsaoPipeline physicallyBasedPipelines.DeferredSsaoPipeline context
        destroyPhysicallyBasedDeferredSsgiPipeline physicallyBasedPipelines.DeferredSsgiPipeline context
        destroyPhysicallyBasedDeferredSsgiFilterPipeline physicallyBasedPipelines.DeferredSsgiFilterPipeline context
        destroyPhysicallyBasedDeferredSsgiTemporalPipeline physicallyBasedPipelines.DeferredSsgiTemporalPipeline context
        destroyPhysicallyBasedDeferredSsrlPipeline physicallyBasedPipelines.DeferredSsrlPipeline context
        destroyPhysicallyBasedDeferredSsrlTemporalPipeline physicallyBasedPipelines.DeferredSsrlTemporalPipeline context
        destroyPhysicallyBasedDeferredColoringPipeline physicallyBasedPipelines.DeferredColoringPipeline context
        destroyPhysicallyBasedDeferredCompositionPipeline physicallyBasedPipelines.DeferredCompositionPipeline context
        destroyPhysicallyBasedDeferredAtmospherePipeline physicallyBasedPipelines.DeferredAtmospherePipeline context
        destroyPhysicallyBasedDeferredUnderwaterPipeline physicallyBasedPipelines.DeferredUnderwaterPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.ForwardStaticPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.ForwardAnimatedPipeline context
        destroyPhysicallyBasedPipeline physicallyBasedPipelines.ForwardWaterPipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticPipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedFoliagePipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedForwardStaticPipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedForwardAnimatedPipelines.Values do destroyPhysicallyBasedPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedTerrainPipelines.Values do destroyPhysicallyBasedDeferredTerrainPipeline pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedWaterPipelines.Values do destroyPhysicallyBasedPipeline pipeline context

    let reloadPhysicallyBasedShaders physicallyBasedPipelines context =
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBox1dPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBilateralDownSamplePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBilateralUpSamplePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterGaussianEsmPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterGaussianDofPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterDepthOfFieldAdaptationPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterDepthOfFieldPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBloomExtractPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBloomDownSamplePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBloomUpSamplePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterBloomApplyPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterAutoExposureMeteringPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterAutoExposureAdaptationPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterToneMappingPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterSmaaEdgeDetectionPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterSmaaBlendingWeightPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterSmaaNeighborhoodBlendingPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterFxaaPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterChromaticAberrationPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.FilterGammaCorrectionPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowStaticPointPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowStaticSpotPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowStaticDirectionalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowAnimatedPointPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowAnimatedSpotPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowAnimatedDirectionalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowTerrainPointPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowTerrainSpotPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowTerrainDirectionalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliagePointPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliageSpotPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliageDirectionalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliageImpostorPointPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliageImpostorSpotPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ShadowFoliageImpostorDirectionalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredStaticPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredStaticClippedPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredAnimatedPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredFoliagePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredFoliageImpostorPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredTerrainPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredLighting3dPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredFogging3dPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredLightMappingPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredAmbientPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredIrradiancePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredEnvironmentFilterPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsaoPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsgiPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsgiFilterPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsgiTemporalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsrlPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredSsrlTemporalPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredColoringPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredCompositionPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredAtmospherePipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.DeferredUnderwaterPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ForwardStaticPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ForwardAnimatedPipeline.Pipeline context
        Pipeline.reloadShaders physicallyBasedPipelines.ForwardWaterPipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedFoliagePipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedForwardStaticPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedForwardAnimatedPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedTerrainPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context
        for pipeline in physicallyBasedPipelines.UserDefinedWaterPipelines.Values do Pipeline.reloadShaders pipeline.Pipeline context

/// Memoizes physically-based scene loads.
type PhysicallyBasedSceneClient () =

    /// Attempt to create physically-based model from a model file with assimp.
    /// Thread-safe if contextOpt = None.
    member this.TryCreatePhysicallyBasedModel filePath defaultMaterial textureClient contextOpt =

        // attempt to import from assimp scene
        match AssimpContext.TryGetScene filePath with
        | Right scene ->
            match PhysicallyBased.tryCreatePhysicallyBasedMaterials filePath defaultMaterial textureClient scene contextOpt with
            | Right materials ->
                let animated = scene.Animations.Count <> 0
                let geometries =
                    if animated
                    then PhysicallyBased.createPhysicallyBasedAnimatedGeometries scene contextOpt
                    else PhysicallyBased.createPhysicallyBasedStaticGeometries scene contextOpt

                // collect light nodes
                let lightNodes =
                    [|for i in 0 .. dec scene.LightCount do
                        let light = scene.Lights[i]
                        let node = scene.RootNode.FindNode light.Name
                        yield (light, node)|]

                // construct bounds and hierarchy
                // TODO: P1: consider sanitizing incoming names. Corrupted or incompatible names cause subtle hierarchy bugs.
                let lightProbes = SList.make ()
                let lights = SList.make ()
                let surfaces = SList.make ()
                let mutable bounds = box3Zero
                let hierarchy =
                    scene.RootNode.Map ([||], m4Identity, fun node names transform ->

                        [|// collect node
                          yield PhysicallyBasedNode names

                          // attempt to collect light probe
                          let lastNameLower = Array.last(names).ToLowerInvariant()
                          if lastNameLower.Contains "probe" && not (lastNameLower.Contains "probes") then
                            let name = "LightProbe"
                            let names = Array.append names [|name|]
                            let lightProbeOrigin = transform.Translation
                            let lightProbeBounds =
                                box3
                                    (v3Dup Constants.Render.LightProbeSizeDefault * -0.5f + lightProbeOrigin)
                                    (v3Dup Constants.Render.LightProbeSizeDefault)
                            let lightProbe =
                                { LightProbeNames = names
                                  LightProbeMatrixIsIdentity = transform.IsIdentity
                                  LightProbeMatrix = transform
                                  LightProbeBounds = lightProbeBounds }
                            lightProbes.Add lightProbe
                            yield PhysicallyBasedLightProbe lightProbe

                          // collect light
                          // NOTE: this is an n^2 algorithm to deal with nodes having no light information
                          for i in 0 .. dec lightNodes.Length do
                            let (light, lightNode) = lightNodes[i]
                            if lightNode = node then
                                let name = if i > 0 then String.Intern ("Light" + string i) else "Light"
                                let names = Array.append names [|name|]
                                let lightMatrix = Assimp.ExportMatrix node.TransformWorld
                                let color = color (min 1.0f light.ColorDiffuse.R) (min 1.0f light.ColorDiffuse.G) (min 1.0f light.ColorDiffuse.B) 1.0f
                                let areaSize = light.AreaSize
                                let radius = areaSize.Length () * 0.5f
                                let lightType =
                                    match light.LightType with
                                    | Assimp.LightSourceType.Spot -> SpotLight (radius, light.AngleInnerCone, light.AngleOuterCone)
                                    | _ -> PointLight (radius, None) // default to point light
                                let physicallyBasedLight =
                                    { LightNames = names
                                      LightMatrixIsIdentity = lightMatrix.IsIdentity
                                      LightMatrix = lightMatrix
                                      LightColor = color
                                      LightBrightness = Constants.Render.BrightnessDefault // TODO: figure out if we can populate this properly.
                                      LightAttenuationLinear = if light.AttenuationLinear > 0.0f then light.AttenuationLinear else Constants.Render.AttenuationLinearDefault
                                      LightAttenuationQuadratic = if light.AttenuationQuadratic > 0.0f then light.AttenuationQuadratic else Constants.Render.AttenuationQuadraticDefault
                                      LightSpecularity = 1.0f
                                      LightCutoff = Constants.Render.LightCutoffDefault // TODO: figure out if we can populate this properly.
                                      LightType = lightType
                                      LightDesireShadows = false }
                                lights.Add physicallyBasedLight
                                yield PhysicallyBasedLight3d physicallyBasedLight

                          // collect surfaces
                          for i in 0 .. dec node.MeshIndices.Count do
                            let name = if i > 0 then String.Intern ("Geometry" + string (inc i)) else "Geometry"
                            let names = Array.append names [|name|]
                            let meshIndex = node.MeshIndices[i]
                            let materialIndex = scene.Meshes[meshIndex].MaterialIndex
                            let (material, properties) = materials[materialIndex]
                            let geometry = geometries[meshIndex]
                            let surface = PhysicallyBasedSurface.make names transform geometry.Bounds material properties materialIndex node geometry
                            bounds <- bounds.Combine (geometry.Bounds.Transform transform)
                            surfaces.Add surface
                            yield PhysicallyBasedSurface surface|]
                        |> TreeNode)

                // fin
                Right
                    { Animated = animated
                      Bounds = bounds
                      LightProbes = Array.ofSeq lightProbes
                      Lights = Array.ofSeq lights
                      Surfaces = Array.ofSeq surfaces
                      SceneOpt = Some scene
                      PhysicallyBasedHierarchy = hierarchy }

            // error
            | Left error -> Left ("Could not load materials for static model in file name '" + filePath + "' due to: " + error)
        | Left error -> Left error
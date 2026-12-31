// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Numerics
open System.Threading.Tasks
open Vortice.Vulkan
open SDL
open Prime
open Nu.Vulkan

/// Material properties for terrain surfaces.
type [<SymbolicExpansion>] TerrainMaterialProperties =
    { AlbedoOpt : Color option
      RoughnessOpt : single option
      AmbientOcclusionOpt : single option
      IgnoreLightMapsOpt : bool option
      UserDefinedSetting0Opt : single option
      UserDefinedSetting1Opt : single option
      UserDefinedSetting2Opt : single option
      UserDefinedSetting3Opt : single option
      UserDefinedSetting4Opt : single option
      UserDefinedSetting5Opt : single option
      UserDefinedSetting6Opt : single option
      UserDefinedSetting7Opt : single option }

/// A layer from which a 3d terrain's material is composed.
type TerrainLayer =
    { AlbedoImage : Image AssetTag
      RoughnessImage : Image AssetTag
      AmbientOcclusionImage : Image AssetTag
      NormalImage : Image AssetTag
      UserDefinedImage : Image AssetTag }

/// Blend-weights for a 3d terrain.
type BlendMap =
    | RgbaMap of Image AssetTag
    | RedsMap of Image AssetTag array

/// A material as projected from images to a 3d terrain.
type FlatMaterial =
    { AlbedoImage : Image AssetTag
      RoughnessImage : Image AssetTag
      AmbientOcclusionImage : Image AssetTag
      NormalImage : Image AssetTag
      UserDefinedImage : Image AssetTag
      UserDefinedImage0 : Image AssetTag
      UserDefinedImage1 : Image AssetTag
      PipelineName : string }

/// Blend-weighted material for a 3d terrain.
type BlendMaterial =
    { TerrainLayers : TerrainLayer array
      BlendMap : BlendMap
      UserDefinedImage0 : Image AssetTag
      UserDefinedImage1 : Image AssetTag
      PipelineName : string }

/// Describes the material of which a 3d terrain is composed.
type TerrainMaterial =
    | FlatMaterial of FlatMaterial
    | BlendMaterial of BlendMaterial

/// TerrainMaterialProperties functions.
[<RequireQualifiedAccess>]
module TerrainMaterialProperties =

    /// Terrain material properties with populated default properties.
    let defaultProperties =
        { AlbedoOpt = Some Constants.Render.AlbedoDefault
          RoughnessOpt = Some Constants.Render.RoughnessDefault
          AmbientOcclusionOpt = Some Constants.Render.AmbientOcclusionDefault
          IgnoreLightMapsOpt = Some false
          UserDefinedSetting0Opt = Some 0.0f
          UserDefinedSetting1Opt = Some 0.0f
          UserDefinedSetting2Opt = Some 0.0f
          UserDefinedSetting3Opt = Some 0.0f
          UserDefinedSetting4Opt = Some 0.0f
          UserDefinedSetting5Opt = Some 0.0f
          UserDefinedSetting6Opt = Some 0.0f
          UserDefinedSetting7Opt = Some 0.0f }

    /// Empty terrain material properties.
    let empty =
        { AlbedoOpt = None
          RoughnessOpt = None
          AmbientOcclusionOpt = None
          IgnoreLightMapsOpt = None
          UserDefinedSetting0Opt = None
          UserDefinedSetting1Opt = None
          UserDefinedSetting2Opt = None
          UserDefinedSetting3Opt = None
          UserDefinedSetting4Opt = None
          UserDefinedSetting5Opt = None
          UserDefinedSetting6Opt = None
          UserDefinedSetting7Opt = None }

/// Material description for 3d surfaces.
type [<SymbolicExpansion; CustomEquality; NoComparison>] Material =
    { AlbedoImageOpt : Image AssetTag voption
      RoughnessImageOpt : Image AssetTag voption
      MetallicImageOpt : Image AssetTag voption
      AmbientOcclusionImageOpt : Image AssetTag voption
      EmissionImageOpt : Image AssetTag voption
      NormalImageOpt : Image AssetTag voption
      SubdermalImageOpt : Image AssetTag voption
      FinenessImageOpt : Image AssetTag voption
      ScatterImageOpt : Image AssetTag voption
      SharedImage0Opt : Image AssetTag voption
      SharedImage1Opt : Image AssetTag voption
      SharedImage2Opt : Image AssetTag voption
      UserDefinedImage0Opt : Image AssetTag voption
      UserDefinedImage1Opt : Image AssetTag voption
      UserDefinedImage2Opt : Image AssetTag voption
      CullModeOpt : CullMode voption
      ClippedOpt : bool voption
      DepthTestOpt : DepthTest voption
      DepthWriteOpt : bool voption
      BlendOpt : Blend voption
      PipelineNameOpt : string voption }

    member this.AlbedoImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.AlbedoName) this.AlbedoImageOpt
    member this.RoughnessImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.RoughnessName) this.RoughnessImageOpt
    member this.MetallicImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.MetallicName) this.MetallicImageOpt
    member this.AmbientOcclusionImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.AmbientOcclusionName) this.AmbientOcclusionImageOpt
    member this.EmissionImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.EmissionName) this.EmissionImageOpt
    member this.NormalImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.NormalName) this.NormalImageOpt
    member this.SubdermalImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.SubdermalName) this.SubdermalImageOpt
    member this.FinenessImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.FinenessName) this.FinenessImageOpt
    member this.ScatterImage = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.ScatterName) this.ScatterImageOpt
    member this.SharedImage0 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.SharedImage0Name) this.SharedImage0Opt
    member this.SharedImage1 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.SharedImage1Name) this.SharedImage1Opt
    member this.SharedImage2 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.SharedImage2Name) this.SharedImage2Opt
    member this.UserDefinedImage0 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.UserDefinedImage0Name) this.UserDefinedImage0Opt
    member this.UserDefinedImage1 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.UserDefinedImage1Name) this.UserDefinedImage1Opt
    member this.UserDefinedImage2 = ValueOption.defaultValue (asset Assets.Default.PackageName Assets.Default.UserDefinedImage2Name) this.UserDefinedImage2Opt
    member this.CullMode = ValueOption.defaultValue CullBack this.CullModeOpt
    member this.Clipped = ValueOption.defaultValue false this.ClippedOpt
    member this.DepthTest = ValueOption.defaultValue LessThanTest this.DepthTestOpt
    member this.DepthWrite = ValueOption.defaultValue true this.DepthWriteOpt
    member this.Blend = ValueOption.defaultValue Transparent this.BlendOpt
    member this.PipelineName = ValueOption.defaultValue Constants.Render.PipelineNameDefault this.PipelineNameOpt

    /// Get the hash code for this material.
    static member hash material =
        hash material.AlbedoImageOpt ^^^
        hash material.RoughnessImageOpt ^^^
        hash material.MetallicImageOpt ^^^
        hash material.AmbientOcclusionImageOpt ^^^
        hash material.EmissionImageOpt ^^^
        hash material.NormalImageOpt ^^^
        hash material.SubdermalImageOpt ^^^
        hash material.FinenessImageOpt ^^^
        hash material.ScatterImageOpt ^^^
        hash material.SharedImage0Opt ^^^
        hash material.SharedImage1Opt ^^^
        hash material.SharedImage2Opt ^^^
        hash material.UserDefinedImage0Opt ^^^
        hash material.UserDefinedImage1Opt ^^^
        hash material.UserDefinedImage2Opt ^^^
        hash material.CullModeOpt ^^^
        hash material.ClippedOpt ^^^
        hash material.BlendOpt ^^^
        hash material.PipelineNameOpt

    /// Check that two materials are equal.
    static member equals this that =
        refEq this that ||
        this.AlbedoImageOpt = that.AlbedoImageOpt &&
        this.RoughnessImageOpt = that.RoughnessImageOpt &&
        this.MetallicImageOpt = that.MetallicImageOpt &&
        this.AmbientOcclusionImageOpt = that.AmbientOcclusionImageOpt &&
        this.EmissionImageOpt = that.EmissionImageOpt &&
        this.NormalImageOpt = that.NormalImageOpt &&
        this.SubdermalImageOpt = that.SubdermalImageOpt &&
        this.FinenessImageOpt = that.FinenessImageOpt &&
        this.ScatterImageOpt = that.ScatterImageOpt &&
        this.SharedImage0Opt = that.SharedImage0Opt &&
        this.SharedImage1Opt = that.SharedImage1Opt &&
        this.SharedImage2Opt = that.SharedImage2Opt &&
        this.UserDefinedImage0Opt = that.UserDefinedImage0Opt &&
        this.UserDefinedImage1Opt = that.UserDefinedImage1Opt &&
        this.UserDefinedImage2Opt = that.UserDefinedImage2Opt &&
        this.CullModeOpt = that.CullModeOpt &&
        this.ClippedOpt = that.ClippedOpt &&
        this.DepthTestOpt = that.DepthTestOpt &&
        this.DepthWriteOpt = that.DepthWriteOpt &&
        this.BlendOpt = that.BlendOpt &&
        this.PipelineNameOpt = that.PipelineNameOpt

    /// The material with populated default images.
    static member val defaultMaterial =
        { AlbedoImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.AlbedoName)
          RoughnessImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.RoughnessName)
          MetallicImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.MetallicName)
          AmbientOcclusionImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.AmbientOcclusionName)
          EmissionImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.EmissionName)
          NormalImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.NormalName)
          SubdermalImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.SubdermalName)
          FinenessImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.FinenessName)
          ScatterImageOpt = ValueSome (asset Assets.Default.PackageName Assets.Default.ScatterName)
          SharedImage0Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.SharedImage0Name)
          SharedImage1Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.SharedImage1Name)
          SharedImage2Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.SharedImage2Name)
          UserDefinedImage0Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.UserDefinedImage0Name)
          UserDefinedImage1Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.UserDefinedImage1Name)
          UserDefinedImage2Opt = ValueSome (asset Assets.Default.PackageName Assets.Default.UserDefinedImage2Name)
          CullModeOpt = ValueSome CullBack
          ClippedOpt = ValueSome false
          DepthTestOpt = ValueSome LessThanTest
          DepthWriteOpt = ValueSome true
          BlendOpt = ValueSome Transparent
          PipelineNameOpt = ValueSome Constants.Render.PipelineNameDefault }

    /// The empty material.
    static member val empty =
        { AlbedoImageOpt = ValueNone
          RoughnessImageOpt = ValueNone
          MetallicImageOpt = ValueNone
          AmbientOcclusionImageOpt = ValueNone
          EmissionImageOpt = ValueNone
          NormalImageOpt = ValueNone
          SubdermalImageOpt = ValueNone
          FinenessImageOpt = ValueNone
          ScatterImageOpt = ValueNone
          SharedImage0Opt = ValueNone
          SharedImage1Opt = ValueNone
          SharedImage2Opt = ValueNone
          UserDefinedImage0Opt = ValueNone
          UserDefinedImage1Opt = ValueNone
          UserDefinedImage2Opt = ValueNone
          CullModeOpt = ValueNone
          ClippedOpt = ValueNone
          DepthTestOpt = ValueNone
          DepthWriteOpt = ValueNone
          BlendOpt = ValueNone
          PipelineNameOpt = ValueNone }

    override this.GetHashCode () =
        Material.hash this

    override this.Equals (that : obj) =
        match that with
        | :? Material as that -> Material.equals this that
        | _ -> false

    interface IEquatable<Material> with
        member this.Equals that =
            Material.equals this that

/// Material properties for 3d surfaces.
/// NOTE: this type has to go after TerrainMaterialProperties lest the latter's field names shadow this one's.
type [<SymbolicExpansion>] MaterialProperties =
    { AlbedoOpt : Color voption
      RoughnessOpt : single voption
      MetallicOpt : single voption
      AmbientOcclusionOpt : single voption
      EmissionOpt : single voption
      IgnoreLightMapsOpt : bool voption
      AnisotropyOpt : single voption // forward only
      OpaqueDistanceOpt : single voption // forward only
      FinenessOffsetOpt : single voption // deferred only
      ScatterTypeOpt : ScatterType voption // deferred only - TODO: consider moving this and related use above FinenessOffsetOpt.
      SpecularScalarOpt : single voption // forward only
      SubsurfaceCutoffOpt : single voption // forward only
      SubsurfaceCutoffMarginOpt : single voption // forward only
      RefractiveIndexOpt : single voption // forward only
      SharedSetting0Opt : single voption
      SharedSetting1Opt : single voption
      SharedSetting2Opt : single voption
      SharedSetting3Opt : single voption
      SharedSetting4Opt : single voption
      SharedSetting5Opt : single voption
      SharedSetting6Opt : single voption
      SharedSetting7Opt : single voption
      UserDefinedSetting0Opt : single voption
      UserDefinedSetting1Opt : single voption
      UserDefinedSetting2Opt : single voption
      UserDefinedSetting3Opt : single voption
      UserDefinedSetting4Opt : single voption
      UserDefinedSetting5Opt : single voption
      UserDefinedSetting6Opt : single voption
      UserDefinedSetting7Opt : single voption }

    member this.Albedo = ValueOption.defaultValue Constants.Render.AlbedoDefault this.AlbedoOpt
    member this.Roughness = ValueOption.defaultValue Constants.Render.RoughnessDefault this.RoughnessOpt
    member this.Metallic = ValueOption.defaultValue Constants.Render.MetallicDefault this.MetallicOpt
    member this.AmbientOcclusion = ValueOption.defaultValue Constants.Render.AmbientOcclusionDefault this.AmbientOcclusionOpt
    member this.Emission = ValueOption.defaultValue Constants.Render.EmissionDefault this.EmissionOpt
    member this.IgnoreLightMaps = ValueOption.defaultValue Constants.Render.IgnoreLightMapsDefault this.IgnoreLightMapsOpt
    member this.Anisotropy = ValueOption.defaultValue Constants.Render.AnisotropyDefault this.AnisotropyOpt
    member this.OpaqueDistance = ValueOption.defaultValue Constants.Render.OpaqueDistanceDefault this.OpaqueDistanceOpt
    member this.FinenessOffset = ValueOption.defaultValue Constants.Render.FinenessOffsetDefault this.FinenessOffsetOpt
    member this.ScatterType = ValueOption.defaultValue Constants.Render.ScatterTypeDefault this.ScatterTypeOpt
    member this.SpecularScalar = ValueOption.defaultValue Constants.Render.SpecularScalarDefault this.SpecularScalarOpt
    member this.SubsurfaceCutoff = ValueOption.defaultValue Constants.Render.SubsurfaceCutoffDefault this.SubsurfaceCutoffOpt
    member this.SubsurfaceCutoffMargin = ValueOption.defaultValue Constants.Render.SubsurfaceCutoffMarginDefault this.SubsurfaceCutoffMarginOpt
    member this.RefractiveIndex = ValueOption.defaultValue Constants.Render.RefractiveIndexDefault this.RefractiveIndexOpt
    member this.SharedSetting0 = ValueOption.defaultValue 0.0f this.SharedSetting0Opt
    member this.SharedSetting1 = ValueOption.defaultValue 0.0f this.SharedSetting1Opt
    member this.SharedSetting2 = ValueOption.defaultValue 0.0f this.SharedSetting2Opt
    member this.SharedSetting3 = ValueOption.defaultValue 0.0f this.SharedSetting3Opt
    member this.SharedSetting4 = ValueOption.defaultValue 0.0f this.SharedSetting4Opt
    member this.SharedSetting5 = ValueOption.defaultValue 0.0f this.SharedSetting5Opt
    member this.SharedSetting6 = ValueOption.defaultValue 0.0f this.SharedSetting6Opt
    member this.SharedSetting7 = ValueOption.defaultValue 0.0f this.SharedSetting7Opt
    member this.UserDefinedSetting0 = ValueOption.defaultValue 0.0f this.UserDefinedSetting0Opt
    member this.UserDefinedSetting1 = ValueOption.defaultValue 0.0f this.UserDefinedSetting1Opt
    member this.UserDefinedSetting2 = ValueOption.defaultValue 0.0f this.UserDefinedSetting2Opt
    member this.UserDefinedSetting3 = ValueOption.defaultValue 0.0f this.UserDefinedSetting3Opt
    member this.UserDefinedSetting4 = ValueOption.defaultValue 0.0f this.UserDefinedSetting4Opt
    member this.UserDefinedSetting5 = ValueOption.defaultValue 0.0f this.UserDefinedSetting5Opt
    member this.UserDefinedSetting6 = ValueOption.defaultValue 0.0f this.UserDefinedSetting6Opt
    member this.UserDefinedSetting7 = ValueOption.defaultValue 0.0f this.UserDefinedSetting7Opt

    /// Override material properties.
    static member overrideProperties (properties : MaterialProperties) (override_ : MaterialProperties) =
        { AlbedoOpt = match override_.AlbedoOpt with ValueSome _ as opt -> opt | ValueNone -> properties.AlbedoOpt
          RoughnessOpt = match override_.RoughnessOpt with ValueSome _ as opt -> opt | ValueNone -> properties.RoughnessOpt
          MetallicOpt = match override_.MetallicOpt with ValueSome _ as opt -> opt | ValueNone -> properties.MetallicOpt
          AmbientOcclusionOpt = match override_.AmbientOcclusionOpt with ValueSome _ as opt -> opt | ValueNone -> properties.AmbientOcclusionOpt
          EmissionOpt = match override_.EmissionOpt with ValueSome _ as opt -> opt | ValueNone -> properties.EmissionOpt
          IgnoreLightMapsOpt = match override_.IgnoreLightMapsOpt with ValueSome _ as opt -> opt | ValueNone -> properties.IgnoreLightMapsOpt
          AnisotropyOpt = match override_.AnisotropyOpt with ValueSome _ as opt -> opt | ValueNone -> properties.AnisotropyOpt
          OpaqueDistanceOpt = match override_.OpaqueDistanceOpt with ValueSome _ as opt -> opt | ValueNone -> properties.OpaqueDistanceOpt
          FinenessOffsetOpt = match override_.FinenessOffsetOpt with ValueSome _ as opt -> opt | ValueNone -> properties.FinenessOffsetOpt
          ScatterTypeOpt = match override_.ScatterTypeOpt with ValueSome _ as opt -> opt | ValueNone -> properties.ScatterTypeOpt
          SpecularScalarOpt = match override_.SpecularScalarOpt with ValueSome _ as opt -> opt | ValueNone -> properties.SpecularScalarOpt
          SubsurfaceCutoffOpt = match override_.SubsurfaceCutoffOpt with ValueSome _ as opt -> opt | ValueNone -> properties.SubsurfaceCutoffOpt
          SubsurfaceCutoffMarginOpt = match override_.SubsurfaceCutoffMarginOpt with ValueSome _ as opt -> opt | ValueNone -> properties.SubsurfaceCutoffMarginOpt
          RefractiveIndexOpt = match override_.RefractiveIndexOpt with ValueSome _ as opt -> opt | ValueNone -> properties.RefractiveIndexOpt
          SharedSetting0Opt = match override_.SharedSetting0Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting0Opt
          SharedSetting1Opt = match override_.SharedSetting1Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting1Opt
          SharedSetting2Opt = match override_.SharedSetting2Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting2Opt
          SharedSetting3Opt = match override_.SharedSetting3Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting3Opt
          SharedSetting4Opt = match override_.SharedSetting4Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting4Opt
          SharedSetting5Opt = match override_.SharedSetting5Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting5Opt
          SharedSetting6Opt = match override_.SharedSetting6Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting6Opt
          SharedSetting7Opt = match override_.SharedSetting7Opt with ValueSome _ as opt -> opt | ValueNone -> properties.SharedSetting7Opt
          UserDefinedSetting0Opt = match override_.UserDefinedSetting0Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting0Opt
          UserDefinedSetting1Opt = match override_.UserDefinedSetting1Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting1Opt
          UserDefinedSetting2Opt = match override_.UserDefinedSetting2Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting2Opt
          UserDefinedSetting3Opt = match override_.UserDefinedSetting3Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting3Opt
          UserDefinedSetting4Opt = match override_.UserDefinedSetting4Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting4Opt
          UserDefinedSetting5Opt = match override_.UserDefinedSetting5Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting5Opt
          UserDefinedSetting6Opt = match override_.UserDefinedSetting6Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting6Opt
          UserDefinedSetting7Opt = match override_.UserDefinedSetting7Opt with ValueSome _ as opt -> opt | ValueNone -> properties.UserDefinedSetting7Opt }

    /// Material properties with populated default properties.
    static member val defaultProperties =
        { AlbedoOpt = ValueSome Constants.Render.AlbedoDefault
          RoughnessOpt = ValueSome Constants.Render.RoughnessDefault
          MetallicOpt = ValueSome Constants.Render.MetallicDefault
          AmbientOcclusionOpt = ValueSome Constants.Render.AmbientOcclusionDefault
          EmissionOpt = ValueSome Constants.Render.EmissionDefault
          IgnoreLightMapsOpt = ValueSome Constants.Render.IgnoreLightMapsDefault
          AnisotropyOpt = ValueSome Constants.Render.AnisotropyDefault
          OpaqueDistanceOpt = ValueSome Constants.Render.OpaqueDistanceDefault
          FinenessOffsetOpt = ValueSome Constants.Render.FinenessOffsetDefault
          ScatterTypeOpt = ValueSome Constants.Render.ScatterTypeDefault
          SpecularScalarOpt = ValueSome Constants.Render.SpecularScalarDefault
          SubsurfaceCutoffOpt = ValueSome Constants.Render.SubsurfaceCutoffDefault
          SubsurfaceCutoffMarginOpt = ValueSome Constants.Render.SubsurfaceCutoffMarginDefault
          RefractiveIndexOpt = ValueSome Constants.Render.RefractiveIndexDefault
          SharedSetting0Opt = ValueSome 0.0f
          SharedSetting1Opt = ValueSome 0.0f
          SharedSetting2Opt = ValueSome 0.0f
          SharedSetting3Opt = ValueSome 0.0f
          SharedSetting4Opt = ValueSome 0.0f
          SharedSetting5Opt = ValueSome 0.0f
          SharedSetting6Opt = ValueSome 0.0f
          SharedSetting7Opt = ValueSome 0.0f
          UserDefinedSetting0Opt = ValueSome 0.0f
          UserDefinedSetting1Opt = ValueSome 0.0f
          UserDefinedSetting2Opt = ValueSome 0.0f
          UserDefinedSetting3Opt = ValueSome 0.0f
          UserDefinedSetting4Opt = ValueSome 0.0f
          UserDefinedSetting5Opt = ValueSome 0.0f
          UserDefinedSetting6Opt = ValueSome 0.0f
          UserDefinedSetting7Opt = ValueSome 0.0f }

    /// Empty material properties.
    static member val empty =
        { AlbedoOpt = ValueNone
          RoughnessOpt = ValueNone
          MetallicOpt = ValueNone
          AmbientOcclusionOpt = ValueNone
          EmissionOpt = ValueNone
          IgnoreLightMapsOpt = ValueNone
          AnisotropyOpt = ValueNone
          OpaqueDistanceOpt = ValueNone
          FinenessOffsetOpt = ValueNone
          ScatterTypeOpt = ValueNone
          SpecularScalarOpt = ValueNone
          SubsurfaceCutoffOpt = ValueNone
          SubsurfaceCutoffMarginOpt = ValueNone
          RefractiveIndexOpt = ValueNone
          SharedSetting0Opt = ValueNone
          SharedSetting1Opt = ValueNone
          SharedSetting2Opt = ValueNone
          SharedSetting3Opt = ValueNone
          SharedSetting4Opt = ValueNone
          SharedSetting5Opt = ValueNone
          SharedSetting6Opt = ValueNone
          SharedSetting7Opt = ValueNone
          UserDefinedSetting0Opt = ValueNone
          UserDefinedSetting1Opt = ValueNone
          UserDefinedSetting2Opt = ValueNone
          UserDefinedSetting3Opt = ValueNone
          UserDefinedSetting4Opt = ValueNone
          UserDefinedSetting5Opt = ValueNone
          UserDefinedSetting6Opt = ValueNone
          UserDefinedSetting7Opt = ValueNone }

/// Describes the properties of a physically-based atmosphere. Distances are in meters, while the scattering and
/// absorption coefficients are per kilometer, as their names say, since they'd be unreadably small per meter.
type [<SymbolicExpansion>] AtmosphereProperties =
    { PlanetRadius : single
      AtmosphereHeight : single
      RayleighScatteringPerKm : Vector3
      RayleighScaleHeight : single
      MieScatteringPerKm : single
      MieAbsorptionPerKm : single
      MieScaleHeight : single
      MieAsymmetry : single
      OzoneAbsorptionPerKm : Vector3
      OzoneCenterAltitude : single
      OzoneWidth : single
      AerialPerspectiveDistanceScalar : single
      GroundVisible : bool // whether the ground is drawn below the horizon rather than the sky coming down over it
      GroundAlbedo : Color
      GroundAltitude : single
      SkyBrightness : single
      StarBrightness : single
      StarDensity : single
      CloudsEnabled : bool
      CloudAltitudeBottom : single
      CloudAltitudeTop : single
      CloudDensity : single
      CloudScale : single
      CloudDiffusion : single
      CloudAmbientBrightness : single
      CloudGroundBounceBrightness : single }

    /// Compute the extinction per kilometer at the given altitude in meters. Must match computeExtinction in the
    /// atmosphere shaders.
    static member computeExtinction (altitude : single) config =
        let rayleighDensity = exp (-altitude / config.RayleighScaleHeight)
        let mieDensity = exp (-altitude / config.MieScaleHeight)
        let ozoneDensity = max 0.0f (1.0f - abs (altitude - config.OzoneCenterAltitude) / (config.OzoneWidth * 0.5f))
        config.RayleighScatteringPerKm * rayleighDensity +
        v3Dup ((config.MieScatteringPerKm + config.MieAbsorptionPerKm) * mieDensity) +
        config.OzoneAbsorptionPerKm * ozoneDensity

    /// Compute the transmittance from the given altitude in meters to the top of the atmosphere along the given
    /// direction, being zero where the planet blocks the way.
    static member computeTransmittance (altitude : single) (direction : Vector3) config =
        let groundRadius = config.PlanetRadius
        let topRadius = groundRadius + config.AtmosphereHeight
        let altitude = Math.Clamp (altitude, 0.0f, config.AtmosphereHeight)
        let origin = v3 0.0f (groundRadius + altitude) 0.0f
        let b = Vector3.Dot (origin, direction)
        let groundDiscriminant = b * b - altitude * (2.0f * groundRadius + altitude) // NOTE: avoids r^2 - R^2 cancellation.
        if b < 0.0f && groundDiscriminant >= 0.0f then v3Zero
        else
            let topDiscriminant = b * b - (origin.LengthSquared () - topRadius * topRadius)
            let pathLength = if topDiscriminant >= 0.0f then max 0.0f (-b + sqrt topDiscriminant) else 0.0f
            let steps = 32
            let stepLength = pathLength / single steps
            let mutable opticalDepth = v3Zero
            for i in 0 .. dec steps do
                let position = origin + direction * ((single i + 0.5f) * stepLength)
                let altitude = position.Length () - groundRadius
                opticalDepth <- opticalDepth + AtmosphereProperties.computeExtinction altitude config * (stepLength * 0.001f)
            v3 (exp -opticalDepth.X) (exp -opticalDepth.Y) (exp -opticalDepth.Z)

    /// The default properties, which approximate Earth's atmosphere.
    static member defaultProperties =
        { PlanetRadius = 6360000.0f
          AtmosphereHeight = 100000.0f
          RayleighScatteringPerKm = v3 0.005802f 0.013558f 0.0331f
          RayleighScaleHeight = 8000.0f
          MieScatteringPerKm = 0.003996f
          MieAbsorptionPerKm = 0.000444f
          MieScaleHeight = 1200.0f
          MieAsymmetry = 0.8f
          OzoneAbsorptionPerKm = v3 0.000650f 0.001881f 0.000085f
          OzoneCenterAltitude = 25000.0f
          OzoneWidth = 30000.0f
          AerialPerspectiveDistanceScalar = 1.0f
          GroundVisible = true
          GroundAlbedo = Color (0.3f, 0.3f, 0.3f, 1.0f)
          GroundAltitude = 0.0f
          SkyBrightness = Constants.Environment.SkyBrightnessDefault
          StarBrightness = Constants.Environment.StarBrightnessDefault
          StarDensity = Constants.Environment.StarDensityDefault
          CloudsEnabled = true
          CloudAltitudeBottom = 1500.0f
          CloudAltitudeTop = 4000.0f
          CloudDensity = 0.032f // extinction per meter at full density
          CloudScale = 12000.0f // the span over which the clouds' noise repeats
          CloudDiffusion = 0.25f // light diffusing through thick cloud, which overcast skies want more of
          CloudAmbientBrightness = 1.0f
          CloudGroundBounceBrightness = 0.25f } // light reflected onto cloud bases by the sunlit ground

/// A mutable light probe value.
type [<Struct>] LightProbeValue =
    { mutable LightProbeId : uint64
      mutable Enabled : bool
      mutable Origin : Vector3
      mutable Bounds : Box3
      mutable Stale : bool }

/// A mutable 3d light value.
type [<Struct>] Light3dValue =
    { mutable LightId : uint64
      mutable Origin : Vector3
      mutable Rotation : Quaternion
      mutable Direction : Vector3
      mutable Presence : Presence
      mutable Color : Color
      mutable Brightness : single
      mutable AttenuationLinear : single
      mutable AttenuationQuadratic : single
      mutable Specularity : single
      mutable LightCutoff : single
      mutable LightType : LightType
      mutable DesireShadows : bool }

/// A mutable billboard value.
type [<Struct>] BillboardValue =
    { mutable ModelMatrix : Matrix4x4
      mutable CastShadow : bool
      mutable Presence : Presence
      mutable InsetOpt : Box2 option
      mutable Material : Material
      mutable MaterialProperties : MaterialProperties
      mutable ShadowOffset : single
      mutable RenderType : RenderType }

/// A mutable static model value.
type [<Struct>] StaticModelValue =
    { mutable ModelMatrix : Matrix4x4
      mutable CastShadow : bool
      mutable Presence : Presence
      mutable InsetOpt : Box2 option
      mutable Material : Material
      mutable MaterialProperties : MaterialProperties
      mutable StaticModel : StaticModel AssetTag
      mutable RenderType : RenderType }

/// A mutable static model surface value.
type [<Struct>] StaticModelSurfaceValue =
    { mutable ModelMatrix : Matrix4x4
      mutable CastShadow : bool
      mutable Presence : Presence
      mutable InsetOpt : Box2 option
      mutable Material : Material
      mutable MaterialProperties : MaterialProperties
      mutable StaticModel : StaticModel AssetTag
      mutable SurfaceIndex : int
      mutable RenderType : RenderType }

/// Describes billboard-based particles.
type BillboardParticlesDescriptor =
    { Material : Material
      MaterialProperties : MaterialProperties
      ShadowOffset : single
      Particles : Particle SArray
      RenderType : RenderType }

/// Describes a static 3d terrain geometry.
type TerrainGeometryDescriptor =
    { Bounds : Box3
      Material : TerrainMaterial
      TintImageOpt : Image AssetTag option
      NormalImageOpt : Image AssetTag option
      Tiles : Vector2
      HeightMap : HeightMap }

/// A static 3d terrain's geometry, its vertices at full resolution along with the indices of one patch of its quadtree,
/// drawn once for each patch selected, as in CDLOD (Strugar, 2009).
type TerrainGeometry =
    { Resolution : Vector2i // vertices along each side of the full-resolution grid
      CellSize : single // edge length of the finest level's cells, the longer of the grid's spacings
      Heights : TerrainHeights
      LevelMax : int // the coarsest level, whose one patch covers the grid
      PatchCounts : Vector2i array // the patches along each side of each level, from the finest
      PatchHeights : Vector2 array array // the least and greatest heights of each level's patches, row by row
      Geometry : PhysicallyBasedGeometry }

/// Describes a static 3d terrain.
type TerrainDescriptor =
    { Bounds : Box3
      CastShadow : bool
      Static : bool
      InsetOpt : Box2 option
      Material : TerrainMaterial
      MaterialProperties : TerrainMaterialProperties
      TintImageOpt : Image AssetTag option
      NormalImageOpt : Image AssetTag option
      Tiles : Vector2
      HeightMap : HeightMap }

    /// Construct a related terrain geometry desciptor.
    member this.TerrainGeometryDescriptor =
        { Bounds = this.Bounds
          Material = this.Material
          TintImageOpt = this.TintImageOpt
          NormalImageOpt = this.NormalImageOpt
          Tiles = this.Tiles
          HeightMap = this.HeightMap }

/// Describes a point to render over the scene from the eye, as a dot facing it.
type [<Struct>] Point3d =
    { Position : Vector3
      Color : Color
      Size : single // the dot's diameter in pixels
      DepthTest : DepthTest }

/// Describes a segment to render over the scene from the eye, as a line facing it.
type [<Struct>] Segment3d =
    { Segment : Segment3
      Color : Color
      Width : single // the line's width in pixels
      DepthTest : DepthTest }

/// Describes a triangle to render over the scene from the eye, in its color.
type [<Struct>] Triangle3d =
    { A : Vector3
      B : Vector3
      C : Vector3
      Color : Color
      DepthTest : DepthTest }

/// Describes points to render over the scene from the eye, each as a dot facing it, in one color or a color each.
type [<Struct>] Points3d =
    { Position : Vector3 array
      Color : Either<Color, Color array>
      Size : single // the dots' diameter in pixels
      DepthTest : DepthTest }

/// Describes segments to render over the scene from the eye, each as a line facing it, in one color or a color each.
type [<Struct>] Segments3d =
    { Segment : Segment3 array
      Color : Either<Color, Color array>
      Width : single // the lines' width in pixels
      DepthTest : DepthTest }

/// Describes triangles to render over the scene from the eye, in one color or a color each.
type [<Struct>] Triangles3d =
    { Vertices : Vector3 array // every three vertices make a triangle
      Color : Either<Color, Color array>
      DepthTest : DepthTest }

/// An internally cached billboard used to reduce GC promotion or pressure.
type CachedBillboardMessage =
    { mutable CachedBillboardMatrix : Matrix4x4
      mutable CachedBillboardCastShadow : bool
      mutable CachedBillboardStatic : bool
      mutable CachedBillboardPresence : Presence
      mutable CachedBillboardInsetOpt : Box2 voption
      mutable CachedBillboardOrientUp : bool
      mutable CachedBillboardPlanar : bool
      mutable CachedBillboardMaterial : Material
      mutable CachedBillboardMaterialProperties : MaterialProperties
      mutable CachedBillboardShadowOffset : single
      mutable CachedBillboardRenderType : RenderType
      mutable CachedBillboardRenderPass : RenderPass }

/// An internally cached static model used to reduce GC promotion or pressure.
type CachedStaticModelMessage =
    { mutable CachedStaticModelMatrix : Matrix4x4
      mutable CachedStaticModelCastShadow : bool
      mutable CachedStaticModelStatic : bool
      mutable CachedStaticModelPresence : Presence
      mutable CachedStaticModelBounds : Box3
      mutable CachedStaticModelInsetOpt : Box2 voption
      mutable CachedStaticModelMaterial : Material
      mutable CachedStaticModelMaterialProperties : MaterialProperties
      mutable CachedStaticModel : StaticModel AssetTag
      mutable CachedStaticModelRenderType : RenderType
      mutable CachedStaticModelRenderPass : RenderPass }

/// An internally cached static model surface used to reduce GC promotion or pressure.
type CachedStaticModelSurfaceMessage =
    { mutable CachedStaticModelSurfaceMatrix : Matrix4x4
      mutable CachedStaticModelSurfaceCastShadow : bool
      mutable CachedStaticModelSurfaceStatic : bool
      mutable CachedStaticModelSurfacePresence : Presence
      mutable CachedStaticModelSurfaceBounds : Box3
      mutable CachedStaticModelSurfaceInsetOpt : Box2 voption
      mutable CachedStaticModelSurfaceMaterial : Material
      mutable CachedStaticModelSurfaceMaterialProperties : MaterialProperties
      mutable CachedStaticModelSurfaceModel : StaticModel AssetTag
      mutable CachedStaticModelSurfaceIndex : int
      mutable CachedStaticModelSurfaceRenderType : RenderType
      mutable CachedStaticModelSurfaceRenderPass : RenderPass }

/// An internally cached animated model used to reduce GC promotion or pressure.
type CachedAnimatedModelMessage =
    { mutable CachedAnimatedModelMatrix : Matrix4x4
      mutable CachedAnimatedModelCastShadow : bool
      mutable CachedAnimatedModelStatic : bool
      mutable CachedAnimatedModelPresence : Presence
      mutable CachedAnimatedModelBounds : Box3
      mutable CachedAnimatedModelInsetOpt : Box2 voption
      mutable CachedAnimatedModelMaterial : Material
      mutable CachedAnimatedModelMaterialProperties : MaterialProperties
      mutable CachedAnimatedModelMorphTargetWeights : single array
      mutable CachedAnimatedModelBoneTransforms : Matrix4x4 array
      mutable CachedAnimatedModel : AnimatedModel AssetTag
      mutable CachedAnimatedModelSubsortOffsets : Map<int, single>
      mutable CachedAnimatedModelDualRenderedSurfaces : Map<int, MaterialProperties option>
      mutable CachedAnimatedModelRenderType : RenderType
      mutable CachedAnimatedModelRenderPass : RenderPass }

/// An internally cached animated model surface used to reduce GC promotion or pressure.
type CachedAnimatedModelSurfaceMessage =
    { mutable CachedAnimatedModelSurfaceMatrix : Matrix4x4
      mutable CachedAnimatedModelSurfaceCastShadow : bool
      mutable CachedAnimatedModelSurfaceStatic : bool
      mutable CachedAnimatedModelSurfacePresence : Presence
      mutable CachedAnimatedModelSurfaceBounds : Box3
      mutable CachedAnimatedModelSurfaceInsetOpt : Box2 voption
      mutable CachedAnimatedModelSurfaceMaterial : Material
      mutable CachedAnimatedModelSurfaceMaterialProperties : MaterialProperties
      mutable CachedAnimatedModelSurfaceMorphTargetWeights : single array
      mutable CachedAnimatedModelSurfaceBoneTransforms : Matrix4x4 array
      mutable CachedAnimatedModelSurfaceModel : AnimatedModel AssetTag
      mutable CachedAnimatedModelSurfaceIndex : int
      mutable CachedAnimatedModelSurfaceDualRendering : bool
      mutable CachedAnimatedModelSurfaceRenderType : RenderType
      mutable CachedAnimatedModelSurfaceRenderPass : RenderPass }

/// Describes how to create a user-defined 3d rendering pipeline.
type CreateUserDefinedPipeline3d =
    { Pipeline3dDescriptor : UserDefinedPipeline3dDescriptor }

/// Describes a static model surface.
type StaticModelSurfaceDescriptor =
    { Positions : Vector3 array
      TexCoordses : Vector2 array
      TexCoordses2 : Vector2 array
      TexCoordses3 : Vector2 array
      Normals : Vector3 array
      Tangents : Vector4 array
      Colors : Color array
      Indices : int array
      ModelMatrix : Matrix4x4
      Bounds : Box3
      MaterialProperties : PhysicallyBasedMaterialProperties
      IgnoreLightMaps : bool
      AlbedoImage : Image AssetTag
      RoughnessImage : Image AssetTag
      MetallicImage : Image AssetTag
      AmbientOcclusionImage : Image AssetTag
      EmissionImage : Image AssetTag
      NormalImage : Image AssetTag
      HeightImage : Image AssetTag
      SubdermalImage : Image AssetTag
      FinenessImage : Image AssetTag
      ScatterImage : Image AssetTag
      SharedImage0 : Image AssetTag
      SharedImage1 : Image AssetTag
      SharedImage2 : Image AssetTag
      UserDefinedImage0 : Image AssetTag
      UserDefinedImage1 : Image AssetTag
      UserDefinedImage2 : Image AssetTag
      CullMode : CullMode
      Clipped : bool
      DepthTest : DepthTest
      DepthWrite : bool
      Blend : Blend
      PipelineName : string }

/// Describes how to create a user-defined image for the 3d renderer.
type CreateUserDefinedImage3d =
    { Resolution : Vector2i
      Pixels : byte array // bgra, row by row from the top
      Image : Image AssetTag }

/// Describes how to destroy a user-defined image of the 3d renderer.
type DestroyUserDefinedImage3d =
    { Image : Image AssetTag }

/// Describes how to create a user-defined static model.
type CreateUserDefinedStaticModel =
    { StaticModelSurfaceDescriptors : StaticModelSurfaceDescriptor array
      Bounds : Box3
      StaticModel : StaticModel AssetTag }

/// Describes how to destroy a user-defined static model.
type DestroyUserDefinedStaticModel =
    { StaticModel : StaticModel AssetTag }

/// Describes how to render a sky box.
type RenderSkyBox =
    { AmbientColor : Color
      AmbientBrightness : single
      CubeMapColor : Color
      CubeMapBrightness : single
      CubeMap : CubeMap AssetTag
      RenderPass : RenderPass }

/// Describes how to render a physically-based atmosphere, which draws the sky in place of any sky box.
type RenderAtmosphere =
    { Origin : Vector3 // where the atmosphere's light map is rendered from
      AmbientColor : Color // tints the atmosphere's light map, which lights where no light probe applies
      AmbientBrightness : single // scales the atmosphere's light map, which lights where no light probe applies
      AtmosphereProperties : AtmosphereProperties
      SunDirection : Vector3
      SunColor : Color
      SunBrightness : single
      SunAngularRadius : single
      MoonDirection : Vector3
      MoonBrightness : single
      MoonAngularRadius : single
      StarRotation : Matrix4x4
      CloudCoverage : single
      CloudOffset : Vector3 // how far the clouds have drifted
      GroundHeight : single // the scene height at which the atmosphere's ground lies
      RenderPass : RenderPass }

/// Describes how to render a decal, projected along its box's local -z onto the static surfaces within it.
type RenderDecal =
    { ModelMatrix : Matrix4x4 // places the unit box centered on the origin that the decal projects through
      Presence : Presence
      InsetOpt : Box2 option
      Material : Material
      MaterialProperties : MaterialProperties
      AlbedoEnabled : bool
      MaterialEnabled : bool // roughness, metallic and ambient occlusion
      NormalEnabled : bool
      DecalSort : int // decals of a higher sort draw over those of a lower one
      RenderPass : RenderPass }

/// Describes how to render rain and snow around the eye.
type RenderPrecipitation =
    { Wind : Vector3
      WindOffset : Vector2 // how far the wind has carried precipitation, wrapped seamlessly
      Rain : single
      RainColor : Color // the albedo of rain, with alpha as its opacity
      RainWidth : single // the width of a rain streak
      Snow : single
      SnowColor : Color // the albedo of snow, with alpha as its opacity
      SnowSize : single // the size of a snowflake
      FallOffsets : Vector2 // how far rain and snow have fallen, wrapped seamlessly
      SwayOffset : single // how far snow has swayed, wrapped seamlessly
      SkyLight : Color // light from the sun, moon, and lightning, scattered evenly
      CeilingOpt : Vector2 option // the heights between which precipitation fades out toward its clouds
      RenderPass : RenderPass }

/// Describes how to render a lightning strike's bolt and the glow of the clouds it leaves.
type RenderLightning =
    { LightningColor : Color
      LightningBrightness : single
      LightningTop : Vector3 // where the bolt leaves the sky
      LightningBottom : Vector3 // where the bolt meets the ground
      LightningSeed : int // shapes the bolt
      RenderPass : RenderPass }

/// Describes how to wet surfaces and cover them in snow where they're open to the sky.
type RenderSurfaceWeather =
    { Wetness : single // from 0 to 1
      SnowCover : single // from 0 to 1
      SnowColor : Color // the albedo of settled snow
      RenderPass : RenderPass }

/// The depth of water beneath its surface and when waves arrive from deep water, measured on a grid over a horizontal
/// area, where land has a negative depth.
type [<ReferenceEquality>] WaterShoreMap =
    { Bounds : Box2 // the horizontal (x, z) area that the map covers
      Resolution : Vector2i
      Texels : Vector2 array } // depth (m) and arrival time (s), row by row from the minimum

/// Describes how to render a body of water whose surface follows the eye out to the horizon.
type RenderWater =
    { WaterId : uint64
      WaterLevel : single
      WaveDirection : Vector2 // horizontal direction (x, z) that waves travel toward
      WaveHeight : single // from trough to crest of the largest waves
      WaveChoppiness : single // from 0 to 1, how steep and sharp-crested waves become
      WavePhase : single // from 0 to 1, how far waves are through their cycle
      ShoreChangeTime : GameTime // when the period of the waves that come ashore last changes, from now
      ShorePeriodSource : GameTime // time between the waves that come ashore before that change
      ShorePeriod : GameTime // time between the waves that come ashore after that change
      ShorePhase : single // from 0 to 1, how far the wave leaving deep water now is through its period
      ShoreMapOpt : WaterShoreMap option
      Material : Material
      MaterialProperties : MaterialProperties
      RenderPass : RenderPass }

/// Describes how to render a light probe, whose light map is cached in its file in raw form when it has one.
type RenderLightProbe =
    { LightProbeId : uint64
      LightMapFilePathOpt : string option
      Enabled : bool
      Origin : Vector3
      AmbientColor : Color
      AmbientBrightness : single
      Bounds : Box3
      RenderPass : RenderPass }

/// Describes how to render a light probe's light map, which falls back on the sky box where it can't see anything.
type RenderSkyBoxLightMap =
    { LightProbeId : uint64
      RenderPass : RenderPass }

/// Describes how to render a dynamic light map, which is captured in place of the sky box's or atmosphere's light map.
type RenderDynamicLightMap =
    { Origin : Vector3
      Temporal : bool
      FacesPerFrame : int
      RenderPass : RenderPass }

/// Describes how to render a light map.
type RenderLightMap =
    | RenderSkyBoxLightMap of RenderSkyBoxLightMap
    | RenderAtmosphereLightMap // the atmosphere's light map, which lights where no light probe applies
    | RenderDynamicLightMap of RenderDynamicLightMap

/// Describes how to render a cascaded light's vista shadow, which shadows the scene past the light's cascades.
type RenderShadowVista =
    { LightId : uint64
      RenderPass : RenderPass }

/// Describes how to render a 3d light.
type RenderLight3d =
    { LightId : uint64
      Origin : Vector3
      Rotation : Quaternion
      Direction : Vector3
      Color : Color
      Brightness : single
      AttenuationLinear : single
      AttenuationQuadratic : single
      Specularity : single
      LightCutoff : single
      LightType : LightType
      ShadowingType : ShadowingType
      DesireFog : bool
      VistaShadowFilePathOpt : string option // where a cascaded light's vista shadow is cached in raw form, if anywhere
      RenderPass : RenderPass }

/// Describes how to render a billboard.
type RenderBillboard =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      InsetOpt : Box2 option
      OrientUp : bool
      Planar : bool
      Material : Material
      MaterialProperties : MaterialProperties
      ShadowOffset : single
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render multiple billboards with shared attributes.
type RenderBillboards =
    { Billboards : (Matrix4x4 * bool * bool * Presence * Box2 option * bool * bool) SList
      Material : Material
      MaterialProperties : MaterialProperties
      ShadowOffset : single
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render billboard particles.
type RenderBillboardParticles =
    { CastShadow : bool
      Presence : Presence
      Material : Material
      MaterialProperties : MaterialProperties
      ShadowOffset : single
      Particles : Particle SArray
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render a static model surface.
type RenderStaticModelSurface =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      Bounds : Box3
      InsetOpt : Box2 option
      MaterialProperties : MaterialProperties
      Material : Material
      StaticModel : StaticModel AssetTag
      SurfaceIndex : int
      RenderType : RenderType
      RenderPass : RenderPass }

/// Represents a batchable static model surface.
type [<Struct>] StaticModelSurfacePreBatchItem =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      ShadowObstructs : bool
      Presence : Presence
      Inset : Box2
      MaterialProperties : MaterialProperties
      Bounds : Box3 }

/// Represents a pre-composed batch of static model surfaces.
type StaticModelSurfacePreBatch =
    { PreBatchId : Guid
      PreBatchItems : StaticModelSurfacePreBatchItem array
      Mirrored : bool
      Presence : Presence
      Material : Material
      StaticModel : StaticModel AssetTag
      SurfaceIndex : int
      RenderType : RenderType
      Bounds : Box3 }

/// Describes how to render a static model surface pre-batch.
type RenderStaticModelSurfacePreBatch =
    { StaticModelSurfacePreBatch : StaticModelSurfacePreBatch
      RenderPass : RenderPass }

/// Describes how to render multiple static model surface pre-batches with shared attributes.
type RenderStaticModelSurfacePreBatches =
    { StaticModelSurfacePreBatches : StaticModelSurfacePreBatch array
      RenderPass : RenderPass }

/// Represents a pre-composed batch of foliage, which is always rendered deferred.
type FoliagePreBatch =
    { PreBatchId : Guid
      PreBatchItems : StaticModelSurfacePreBatchItem array
      Bounds : Box3 // covers every item
      Material : Material
      MaterialPropertiesOverride : MaterialProperties voption
      StaticModel : StaticModel AssetTag
      SurfaceIndex : int }

/// Describes how to render multiple foliage pre-batches with foliage pipelines.
type RenderFoliage =
    { FoliagePreBatches : FoliagePreBatch array
      RenderPass : RenderPass }

/// Describes how to render a static model.
type RenderStaticModel =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      Bounds : Box3
      InsetOpt : Box2 option
      Material : Material
      MaterialProperties : MaterialProperties
      StaticModel : StaticModel AssetTag
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render multiple static model with shared attributes.
type RenderStaticModels =
    { StaticModels : (Matrix4x4 * bool * bool * Presence * Box3 * Box2 option * Material * MaterialProperties) SList
      StaticModel : StaticModel AssetTag
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render an animated model surface.
type RenderAnimatedModelSurface =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      Bounds : Box3
      InsetOpt : Box2 option
      Material : Material
      MaterialProperties : MaterialProperties
      MorphTargetWeights : single array
      BoneTransforms : Matrix4x4 array
      AnimatedModel : AnimatedModel AssetTag
      SurfaceIndex : int
      DualRendered : bool
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render an animated model.
type RenderAnimatedModel =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      Bounds : Box3
      InsetOpt : Box2 option
      Material : Material
      MaterialProperties : MaterialProperties
      MorphTargetWeights : single array
      BoneTransforms : Matrix4x4 array
      AnimatedModel : AnimatedModel AssetTag
      SubsortOffsets : Map<int, single>
      DualRenderedSurfaces : Map<int, MaterialProperties option>
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render multiple animated models with shared attributes.
type RenderAnimatedModels =
    { MorphTargetWeights : single array
      BoneTransforms : Matrix4x4 array
      AnimatedModels : (Matrix4x4 * bool * bool * Presence * Box3 * Box2 option * Material * MaterialProperties) SList
      AnimatedModel : AnimatedModel AssetTag
      SubsortOffsets : Map<int, single>
      DualRenderedSurfaces : Map<int, MaterialProperties option>
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render a user-defined static model.
type RenderUserDefinedStaticModel =
    { ModelMatrix : Matrix4x4
      CastShadow : bool
      Static : bool
      Presence : Presence
      InsetOpt : Box2 option
      Material : Material
      MaterialProperties : MaterialProperties
      StaticModelSurfaceDescriptors : StaticModelSurfaceDescriptor array
      Bounds : Box3
      RenderType : RenderType
      RenderPass : RenderPass }

/// Describes how to render terrain.
type RenderTerrain =
    { Visible : bool
      TerrainDescriptor : TerrainDescriptor
      RenderPass : RenderPass }

/// Configures 3d lighting.
type [<SymbolicExpansion>] Lighting3dConfig =
    { OcclusionCullingEnabled : bool
      LightCutoffMargin : single
      LightShadowSamples : int
      LightShadowBias : single
      LightShadowSampleScalar : single
      LightShadowExponents : Vector4 // the exponents of each shadow cascade and then the vista, x also for spot and directional lights
      LightShadowVistaEnabled : bool
      LightShadowRadius : single
      LightShadowDensity : single
      LightMapSingletonBlendMargin : single
      LightExposure : single
      AutoExposureEnabled : bool
      AutoExposureStrength : single // how fully auto-exposure evens out scene luminance, 0 not at all and 1 fully
      AutoExposureReference : single // the scene luminance at which auto-exposure leaves light exposure as it is
      AutoExposureCenterWeighted : bool // whether auto-exposure meters the center of the screen more than its edges
      AutoExposurePercentileMin : single // the percentile of metered luminance below which auto-exposure ignores it
      AutoExposurePercentileMax : single // the percentile of metered luminance above which auto-exposure ignores it
      AutoExposureScalarMin : single // the least that auto-exposure scales light exposure by
      AutoExposureScalarMax : single // the most that auto-exposure scales light exposure by
      AutoExposureLightAdaptationSpeed : single // how quickly auto-exposure adapts to a brighter scene, per second
      AutoExposureDarkAdaptationSpeed : single // how quickly auto-exposure adapts to a darker scene, per second
      ToneMapType : ToneMapType
      ToneMapSlope : Vector3
      ToneMapOffset : Vector3
      ToneMapPower : Vector3
      ToneMapSaturation : single
      ToneMapWhitePoint : single
      ColorGradeStrength : single
      ColorGradeLut : Image AssetTag
      FoggingVariance : single // how far the density of distance and volumetric fog varies, from 0 to 1
      FoggingVarianceScale : single // the span over which fog's density varies before repeating
      FoggingVarianceOffset : Vector3 // how far fog's variance has drifted
      FoggingBaseHeight : single // the height at which fog has its full density
      FoggingThickness : single // the height over which fog thins, 0 keeping it uniform
      DistanceFogEnabled : bool
      DistanceFogType : DistanceFogType
      DistanceFogStart : single
      DistanceFogFinish : single
      DistanceFogDensity : single
      DistanceFogColor : Color
      DistanceFogObstructing : bool // whether distance fog gathers only in air open to the sky, per the obstruction map
      DecalsEnabled : bool
      SssEnabled : bool
      SsaoEnabled : bool
      SsaoIntensity : single
      SsaoBias : single
      SsaoRadius : single
      SsaoDistanceMax : single
      SsgiEnabled : bool
      SsgiIntensity : single
      SsgiSteps : int
      SsgiDistanceMax : single
      SsgiRayThickness : single
      SsgiLuminanceMax : single // luminance past which a ray's light is capped, lower steadier yet darker
      SsgiTemporal : bool
      SsgiTemporalBlend : single // portion of each frame's ssgi blended into its history, lower being smoother
      SsgiTemporalClipGamma : single // deviations of current ssgi that history may stray, higher accumulating more
      SsvfEnabled : bool
      SsvfIntensity : single
      SsvfSteps : int
      SsvfAsymmetry : single
      SsrlEnabled : bool
      SsrlIntensity : single
      SsrlBoost : single // light added to whatever ssrl reflects
      SsrlTemporal : bool
      SsrlTemporalBlend : single // portion of each frame's ssrl blended into its history, lower being smoother
      SsrlDetail : single
      SsrlRefinementsMax : int
      SsrlRayThickness : single
      SsrlTowardEyeCutoff : single
      SsrlDistanceCutoff : single
      SsrlDistanceCutoffMargin : single
      SsrlRoughnessCutoff : single
      SsrlRoughnessCutoffMargin : single
      SsrlSlopeCutoff : single
      SsrlSlopeCutoffMargin : single
      SsrlEdgeHorizontalMargin : single
      SsrlEdgeVerticalMargin : single
      SsrrEnabled : bool
      SsrrIntensity : single
      SsrrDetail : single
      SsrrRefinementsMax : int
      SsrrRayThickness : single
      SsrrDistanceCutoff : single
      SsrrDistanceCutoffMargin : single
      SsrrEdgeHorizontalMargin : single
      SsrrEdgeVerticalMargin : single
      BloomEnabled : bool
      BloomIntensity : single
      BloomThreshold : single
      BloomKarisAverageEnabled : bool
      BloomFilterRadius : single
      DepthOfFieldEnabled : bool
      DepthOfFieldFocalType : FocalType
      DepthOfFieldBlurRadius : single
      DepthOfFieldNearStrength : single
      DepthOfFieldFarStrength : single
      DepthOfFieldNearDistance : single
      DepthOfFieldFarDistance : single
      DepthOfFieldFocalDistance : single
      DepthOfFieldAperture : single
      DepthOfFieldFocalPoint : Vector2
      DepthOfFieldFocalRadius : single
      DepthOfFieldFocalAdaptationSpeed : single
      ChromaticAberrationEnabled : bool
      ChromaticAberrationChannelOffsets : Vector3
      ChromaticAberrationFocalPoint : Vector2 }

    static member val defaultConfig =
        { OcclusionCullingEnabled = Constants.Render.OcclusionCullingEnabledLocalDefault
          LightCutoffMargin = Constants.Render.LightCutoffMarginDefault
          LightShadowSamples = Constants.Render.LightShadowSamplesDefault
          LightShadowBias = Constants.Render.LightShadowBiasDefault
          LightShadowSampleScalar = Constants.Render.LightShadowSampleScalarDefault
          LightShadowExponents = Constants.Render.LightShadowExponentsDefault
          LightShadowVistaEnabled = Constants.Render.LightShadowVistaEnabledLocalDefault
          LightShadowRadius = Constants.Render.LightShadowRadiusDefault
          LightShadowDensity = Constants.Render.LightShadowDensityDefault
          LightMapSingletonBlendMargin = Constants.Render.LightMapSingletonBlendMarginDefault
          LightExposure = Constants.Render.LightExposureDefault
          AutoExposureEnabled = Constants.Render.AutoExposureEnabledLocalDefault
          AutoExposureStrength = Constants.Render.AutoExposureStrengthDefault
          AutoExposureReference = Constants.Render.AutoExposureReferenceDefault
          AutoExposureCenterWeighted = Constants.Render.AutoExposureCenterWeightedDefault
          AutoExposurePercentileMin = Constants.Render.AutoExposurePercentileMinDefault
          AutoExposurePercentileMax = Constants.Render.AutoExposurePercentileMaxDefault
          AutoExposureScalarMin = Constants.Render.AutoExposureScalarMinDefault
          AutoExposureScalarMax = Constants.Render.AutoExposureScalarMaxDefault
          AutoExposureLightAdaptationSpeed = Constants.Render.AutoExposureLightAdaptationSpeedDefault
          AutoExposureDarkAdaptationSpeed = Constants.Render.AutoExposureDarkAdaptationSpeedDefault
          ToneMapType = Constants.Render.ToneMapTypeDefault
          ToneMapSlope = Constants.Render.ToneMapSlopeDefault
          ToneMapOffset = Constants.Render.ToneMapOffsetDefault
          ToneMapPower = Constants.Render.ToneMapPowerDefault
          ToneMapSaturation = Constants.Render.ToneMapSaturationDefault
          ToneMapWhitePoint = Constants.Render.ToneMapWhitePointDefault
          ColorGradeStrength = Constants.Render.ColorGradeStrengthDefault
          ColorGradeLut = asset<Image> Assets.Default.PackageName Assets.Default.ColorGradeLutName
          FoggingVariance = Constants.Render.FoggingVarianceDefault
          FoggingVarianceScale = Constants.Render.FoggingVarianceScaleDefault
          FoggingVarianceOffset = Constants.Render.FoggingVarianceOffsetDefault
          FoggingBaseHeight = Constants.Render.FoggingBaseHeightDefault
          FoggingThickness = Constants.Render.FoggingThicknessDefault
          DistanceFogEnabled = Constants.Render.DistanceFogEnabledDefault
          DistanceFogType = Constants.Render.DistanceFogTypeDefault
          DistanceFogStart = Constants.Render.DistanceFogStartDefault
          DistanceFogFinish = Constants.Render.DistanceFogFinishDefault
          DistanceFogDensity = Constants.Render.DistanceFogDensityDefault
          DistanceFogColor = Constants.Render.DistanceFogColorDefault
          DistanceFogObstructing = Constants.Render.DistanceFogObstructingDefault
          DecalsEnabled = Constants.Render.DecalsEnabledLocalDefault
          SssEnabled = Constants.Render.SssEnabledLocalDefault
          SsaoEnabled = Constants.Render.SsaoEnabledLocalDefault
          SsaoIntensity = Constants.Render.SsaoIntensityDefault
          SsaoBias = Constants.Render.SsaoBiasDefault
          SsaoRadius = Constants.Render.SsaoRadiusDefault
          SsaoDistanceMax = Constants.Render.SsaoDistanceMaxDefault
          SsgiEnabled = Constants.Render.SsgiEnabledLocalDefault
          SsgiIntensity = Constants.Render.SsgiIntensityDefault
          SsgiSteps = Constants.Render.SsgiStepsDefault
          SsgiDistanceMax = Constants.Render.SsgiDistanceMaxDefault
          SsgiRayThickness = Constants.Render.SsgiRayThicknessDefault
          SsgiLuminanceMax = Constants.Render.SsgiLuminanceMaxDefault
          SsgiTemporal = Constants.Render.SsgiTemporalDefault
          SsgiTemporalBlend = Constants.Render.SsgiTemporalBlendDefault
          SsgiTemporalClipGamma = Constants.Render.SsgiTemporalClipGammaDefault
          SsvfEnabled = Constants.Render.SsvfEnabledLocalDefault
          SsvfIntensity = Constants.Render.SsvfIntensityDefault
          SsvfSteps = Constants.Render.SsvfStepsDefault
          SsvfAsymmetry = Constants.Render.SsvfAsymmetryDefault
          SsrlEnabled = Constants.Render.SsrlEnabledLocalDefault
          SsrlIntensity = Constants.Render.SsrlIntensityDefault
          SsrlBoost = Constants.Render.SsrlBoostDefault
          SsrlTemporal = Constants.Render.SsrlTemporalDefault
          SsrlTemporalBlend = Constants.Render.SsrlTemporalBlendDefault
          SsrlDetail = Constants.Render.SsrlDetailDefault
          SsrlRefinementsMax = Constants.Render.SsrlRefinementsMaxDefault
          SsrlRayThickness = Constants.Render.SsrlRayThicknessDefault
          SsrlTowardEyeCutoff = Constants.Render.SsrlTowardEyeCutoffDefault
          SsrlDistanceCutoff = Constants.Render.SsrlDistanceCutoffDefault
          SsrlDistanceCutoffMargin = Constants.Render.SsrlDistanceCutoffMarginDefault
          SsrlRoughnessCutoff = Constants.Render.SsrlRoughnessCutoffDefault
          SsrlRoughnessCutoffMargin = Constants.Render.SsrlRoughnessCutoffMarginDefault
          SsrlSlopeCutoff = Constants.Render.SsrlSlopeCutoffDefault
          SsrlSlopeCutoffMargin = Constants.Render.SsrlSlopeCutoffMarginDefault
          SsrlEdgeHorizontalMargin = Constants.Render.SsrlEdgeHorizontalMarginDefault
          SsrlEdgeVerticalMargin = Constants.Render.SsrlEdgeVerticalMarginDefault
          SsrrEnabled = Constants.Render.SsrrEnabledLocalDefault
          SsrrIntensity = Constants.Render.SsrrIntensityDefault
          SsrrDetail = Constants.Render.SsrrDetailDefault
          SsrrRefinementsMax = Constants.Render.SsrrRefinementsMaxDefault
          SsrrRayThickness = Constants.Render.SsrrRayThicknessDefault
          SsrrDistanceCutoff = Constants.Render.SsrrDistanceCutoffDefault
          SsrrDistanceCutoffMargin = Constants.Render.SsrrDistanceCutoffMarginDefault
          SsrrEdgeHorizontalMargin = Constants.Render.SsrrEdgeHorizontalMarginDefault
          SsrrEdgeVerticalMargin = Constants.Render.SsrrEdgeVerticalMarginDefault
          BloomEnabled = Constants.Render.BloomEnabledLocalDefault
          BloomIntensity = Constants.Render.BloomIntensityDefault
          BloomThreshold = Constants.Render.BloomThresholdDefault
          BloomKarisAverageEnabled = Constants.Render.BloomKarisAverageEnabledDefault
          BloomFilterRadius = Constants.Render.BloomFilterRadiusDefault
          DepthOfFieldEnabled = Constants.Render.DepthOfFieldEnabledLocalDefault
          DepthOfFieldFocalType = Constants.Render.DepthOfFieldFocalTypeDefault
          DepthOfFieldBlurRadius = Constants.Render.DepthOfFieldBlurRadiusDefault
          DepthOfFieldNearStrength = Constants.Render.DepthOfFieldNearStrengthDefault
          DepthOfFieldFarStrength = Constants.Render.DepthOfFieldFarStrengthDefault
          DepthOfFieldNearDistance = Constants.Render.DepthOfFieldNearDistanceDefault
          DepthOfFieldFarDistance = Constants.Render.DepthOfFieldFarDistanceDefault
          DepthOfFieldFocalDistance = Constants.Render.DepthOfFieldFocalDistanceDefault
          DepthOfFieldAperture = Constants.Render.DepthOfFieldApertureDefault
          DepthOfFieldFocalPoint = Constants.Render.DepthOfFieldFocalPointDefault
          DepthOfFieldFocalRadius = Constants.Render.DepthOfFieldFocalRadiusDefault
          DepthOfFieldFocalAdaptationSpeed = Constants.Render.DepthOfFieldFocalAdaptationSpeedDefault
          ChromaticAberrationEnabled = Constants.Render.ChromaticAberrationEnabledLocalDefault
          ChromaticAberrationChannelOffsets = Constants.Render.ChromaticAberrationChannelOffsetsDefault
          ChromaticAberrationFocalPoint = Constants.Render.ChromaticAberrationFocalPointDefault }

/// Configures 3d renderer.
type [<SymbolicExpansion>] Renderer3dConfig =
    { OcclusionCullingEnabled : bool
      SkyBoxEnabled : bool
      LightMappingEnabled : bool
      LightShadowingEnabled : bool
      LightShadowVistaEnabled : bool
      DecalsEnabled : bool
      SssEnabled : bool
      SsaoEnabled : bool
      SsaoSampleCount : int
      SsgiEnabled : bool
      SsgiSampleCount : int
      SsvfEnabled : bool
      SsrlEnabled : bool
      SsrrEnabled : bool
      BloomEnabled : bool
      DepthOfFieldEnabled : bool
      AutoExposureEnabled : bool
      SmaaEnabled : bool
      SmaaEdgeDetection : SmaaEdgeDetection
      SmaaThreshold : single
      SmaaSearchSteps : int
      SmaaSearchStepsDiagonal : int
      SmaaCornerRounding : single
      FxaaEnabled : bool
      FxaaSpanMax : single
      FxaaReduceMinDivisor : single
      FxaaReduceMulDivisor : single
      ChromaticAberrationEnabled : bool
      AreaResolveEnabled : bool }

    static member val defaultConfig =
        { OcclusionCullingEnabled = Constants.Render.OcclusionCullingEnabledGlobalDefault
          SkyBoxEnabled = Constants.Render.SkyBoxEnabledDefault
          LightMappingEnabled = Constants.Render.LightMappingEnabledDefault
          LightShadowingEnabled = Constants.Render.LightShadowingEnabledDefault
          LightShadowVistaEnabled = Constants.Render.LightShadowVistaEnabledGlobalDefault
          DecalsEnabled = Constants.Render.DecalsEnabledGlobalDefault
          SssEnabled = Constants.Render.SssEnabledGlobalDefault
          SsaoEnabled = Constants.Render.SsaoEnabledGlobalDefault
          SsaoSampleCount = Constants.Render.SsaoSampleCountDefault
          SsgiEnabled = Constants.Render.SsgiEnabledGlobalDefault
          SsgiSampleCount = Constants.Render.SsgiSampleCountDefault
          SsvfEnabled = Constants.Render.SsvfEnabledGlobalDefault
          SsrlEnabled = Constants.Render.SsrlEnabledGlobalDefault
          SsrrEnabled = Constants.Render.SsrrEnabledGlobalDefault
          BloomEnabled = Constants.Render.BloomEnabledGlobalDefault
          DepthOfFieldEnabled = Constants.Render.DepthOfFieldEnabledGlobalDefault
          AutoExposureEnabled = Constants.Render.AutoExposureEnabledGlobalDefault
          SmaaEnabled = Constants.Render.SmaaEnabledDefault
          SmaaEdgeDetection = Constants.Render.SmaaEdgeDetectionDefault
          SmaaThreshold = Constants.Render.SmaaThresholdDefault
          SmaaSearchSteps = Constants.Render.SmaaSearchStepsDefault
          SmaaSearchStepsDiagonal = Constants.Render.SmaaSearchStepsDiagonalDefault
          SmaaCornerRounding = Constants.Render.SmaaCornerRoundingDefault
          FxaaEnabled = Constants.Render.FxaaEnabledDefault
          FxaaSpanMax = Constants.Render.FxaaSpanMaxDefault
          FxaaReduceMinDivisor = Constants.Render.FxaaReduceMinDivisorDefault
          FxaaReduceMulDivisor = Constants.Render.FxaaReduceMulDivisorDefault
          ChromaticAberrationEnabled = Constants.Render.ChromaticAberrationEnabledGlobalDefault
          AreaResolveEnabled = Constants.Render.AreaResolveEnabledDefault }

/// A message to the 3d renderer.
type RenderMessage3d =
    | CreateUserDefinedPipeline3d of CreateUserDefinedPipeline3d
    | CreateUserDefinedImage3d of CreateUserDefinedImage3d
    | DestroyUserDefinedImage3d of DestroyUserDefinedImage3d
    | CreateUserDefinedStaticModel of CreateUserDefinedStaticModel
    | DestroyUserDefinedStaticModel of DestroyUserDefinedStaticModel
    | RenderSkyBox of RenderSkyBox
    | RenderAtmosphere of RenderAtmosphere
    | RenderDecal of RenderDecal
    | RenderPrecipitation of RenderPrecipitation
    | RenderSurfaceWeather of RenderSurfaceWeather
    | RenderWater of RenderWater
    | RenderLightning of RenderLightning
    | RenderLightProbe of RenderLightProbe
    | RenderLightMap of RenderLightMap
    | RenderLight3d of RenderLight3d
    | RenderShadowVista of RenderShadowVista
    | RenderBillboard of RenderBillboard
    | RenderBillboards of RenderBillboards
    | RenderBillboardParticles of RenderBillboardParticles
    | RenderCachedBillboard of CachedBillboardMessage
    | RenderStaticModelSurface of RenderStaticModelSurface
    | RenderStaticModelSurfacePreBatch of RenderStaticModelSurfacePreBatch
    | RenderStaticModelSurfacePreBatches of RenderStaticModelSurfacePreBatches
    | RenderFoliage of RenderFoliage
    | RenderStaticModel of RenderStaticModel
    | RenderStaticModels of RenderStaticModels
    | RenderCachedStaticModel of CachedStaticModelMessage
    | RenderCachedStaticModelSurface of CachedStaticModelSurfaceMessage
    | RenderUserDefinedStaticModel of RenderUserDefinedStaticModel
    | RenderAnimatedModelSurface of RenderAnimatedModelSurface
    | RenderAnimatedModel of RenderAnimatedModel
    | RenderAnimatedModels of RenderAnimatedModels
    | RenderCachedAnimatedModel of CachedAnimatedModelMessage
    | RenderCachedAnimatedModelSurface of CachedAnimatedModelSurfaceMessage
    | RenderTerrain of RenderTerrain
    | RenderPoint3d of Point3d
    | RenderPoints3d of Points3d
    | RenderSegment3d of Segment3d
    | RenderSegments3d of Segments3d
    | RenderTriangle3d of Triangle3d
    | RenderTriangles3d of Triangles3d
    | RenderEmptyPass of RenderPass
    | RenderKeptShadowPass of RenderPass
    | ConfigureLighting3d of Lighting3dConfig
    | ConfigureRenderer3d of Renderer3dConfig
    | LoadRenderPackage3d of string
    | UnloadRenderPackage3d of string
    | ReloadRenderAssets3d

/// A sortable light map.
/// OPTIMIZATION: mutable field for caching distance squared.
type private SortableLightMap =
    { SortableLightMapEnabled : bool
      SortableLightMapOrigin : Vector3
      SortableLightMapAmbientColor : Color
      SortableLightMapAmbientBrightness : single
      SortableLightMapBounds : Box3
      SortableLightMapIrradianceMap : Texture
      SortableLightMapEnvironmentFilterMap : Texture
      mutable SortableLightMapDistanceSquared : single }

    /// Sort light maps into array for uploading to Vulkan.
    /// TODO: consider getting rid of allocation here.
    static member sortLightMaps lightMapsMax position boundsOpt irradianceMapDefault environmentMapDefault lightMaps =
        let lightMapOrigins = Array.zeroCreate<Vector3> lightMapsMax
        let lightMapMins = Array.zeroCreate<Vector3> lightMapsMax
        let lightMapSizes = Array.zeroCreate<Vector3> lightMapsMax
        let lightMapAmbientColors = Array.zeroCreate<Color> lightMapsMax
        let lightMapAmbientBrightnesses = Array.zeroCreate<single> lightMapsMax
        let lightMapIrradianceMaps = Array.replicate<Texture> lightMapsMax irradianceMapDefault
        let lightMapEnvironmentFilterMaps = Array.replicate<Texture> lightMapsMax environmentMapDefault
        let lightMapsFiltered =
            match boundsOpt with
            | Some (bounds : Box3) -> lightMaps |> Array.filter (fun lightMap -> lightMap.SortableLightMapBounds.Intersects bounds)
            | None -> lightMaps
        for lightMap in lightMapsFiltered do
            lightMap.SortableLightMapDistanceSquared <- lightMap.SortableLightMapBounds.DistanceSquared position
        let lightMapsSorted =
            lightMapsFiltered
            |> Array.sortWith (fun lightMap lightMap2 -> lightMap.SortableLightMapDistanceSquared.CompareTo lightMap2.SortableLightMapDistanceSquared)
        for i in 0 .. dec lightMapsMax do
            if i < lightMapsSorted.Length then
                let lightMap = lightMapsSorted[i]
                lightMapOrigins[i] <- lightMap.SortableLightMapOrigin
                lightMapMins[i] <- lightMap.SortableLightMapBounds.Min
                lightMapSizes[i] <- lightMap.SortableLightMapBounds.Size
                lightMapAmbientColors[i] <- lightMap.SortableLightMapAmbientColor
                lightMapAmbientBrightnesses[i] <- lightMap.SortableLightMapAmbientBrightness
                lightMapIrradianceMaps[i] <- lightMap.SortableLightMapIrradianceMap
                lightMapEnvironmentFilterMaps[i] <- lightMap.SortableLightMapEnvironmentFilterMap
        (lightMapOrigins, lightMapMins, lightMapSizes, lightMapAmbientColors, lightMapAmbientBrightnesses, lightMapIrradianceMaps, lightMapEnvironmentFilterMaps)

/// A sortable light 'projection' used for sorting lights by desirability for rendering.
[<CustomComparison; CustomEquality>]
type private SortableLightProjection =
    { DirectionalWeight : int
      LightDistance : single
      DesiredShadowsWeight : int }

    /// Compare two sortable light projections for equality.
    static member equals left right =
        left.DirectionalWeight = right.DirectionalWeight &&
        left.LightDistance = right.LightDistance &&
        left.DesiredShadowsWeight = right.DesiredShadowsWeight

    /// Compare two sortable light projections for ordering.
    static member compare left right =
        if left.DirectionalWeight < right.DirectionalWeight then -1
        elif left.DirectionalWeight > right.DirectionalWeight then 1
        elif left.LightDistance < right.LightDistance then -1
        elif left.LightDistance > right.LightDistance then 1
        elif left.DesiredShadowsWeight < right.DesiredShadowsWeight then -1
        elif left.DesiredShadowsWeight > right.DesiredShadowsWeight then 1
        else 0

    /// Make a sortable light projection.
    static member make directionalWeight lightDistance desiredShadowsWeight =
        { DirectionalWeight = directionalWeight
          LightDistance = lightDistance
          DesiredShadowsWeight = desiredShadowsWeight }

    override this.Equals that =
        match that with
        | :? SortableLightProjection as that -> SortableLightProjection.equals this that
        | _ -> false

    override this.GetHashCode () =
        HashCode.Combine (this.DirectionalWeight, this.LightDistance, this.DesiredShadowsWeight)

    interface IComparable<SortableLightProjection> with
        member this.CompareTo that =
            SortableLightProjection.compare this that

    interface IComparable with
        member this.CompareTo that =
            match that with
            | :? SortableLightProjection as that -> SortableLightProjection.compare this that
            | _ -> failwithumf ()

/// A sortable light.
/// OPTIMIZATION: mutable field for caching distance squared.
type private SortableLight =
    { SortableLightId : uint64
      SortableLightOrigin : Vector3
      SortableLightRotation : Quaternion
      SortableLightDirection : Vector3
      SortableLightColor : Color
      SortableLightBrightness : single
      SortableLightAttenuationLinear : single
      SortableLightAttenuationQuadratic : single
      SortableLightSpecularity : single
      SortableLightCutoff : single
      SortableLightType : int
      SortableLightRadius : single
      SortableLightConeInner : single
      SortableLightConeOuter : single
      SortableLightDesireShadows : int
      SortableLightDesireFog : int
      mutable SortableLightDistance : single }

    static member private project light =
        let directionalWeight = match light.SortableLightType with 2 -> -1 | _ -> 0
        let desiredShadowsWeight = -light.SortableLightDesireShadows
        SortableLightProjection.make directionalWeight light.SortableLightDistance desiredShadowsWeight

    /// Collect shadowing lights of the given types in the order their shadow passes were received, which is the order
    /// in which World prioritized them.
    static member collectShadowingLightsIntoArray lightsMax (isLightType : int -> bool) (lightIds : uint64 List) (lights : Dictionary<uint64, SortableLight>) =
        let lightsArray = Array.zeroCreate<_> lightsMax
        let mutable lightIndex = 0
        for lightId in lightIds do
            match lights.TryGetValue lightId with
            | (true, light) when lightIndex < lightsMax && isLightType light.SortableLightType ->
                lightsArray[lightIndex] <- struct (light.SortableLightId, light.SortableLightOrigin, light.SortableLightCutoff, light.SortableLightConeOuter, light.SortableLightDesireShadows)
                lightIndex <- inc lightIndex
            | (_, _) -> ()
        lightsArray

    /// Sort lights into float array for uploading to Vulkan.
    /// TODO: see if we can get rid of allocation here.
    static member sortLights lightsMax position lights =
        let lightIds = Array.zeroCreate<uint64> lightsMax
        let lightOrigins = Array.zeroCreate<Vector3> lightsMax
        let lightDirections = Array.zeroCreate<Vector3> lightsMax
        let lightColors = Array.zeroCreate<Color> lightsMax
        let lightBrightnesses = Array.zeroCreate<single> lightsMax
        let lightAttenuationLinears = Array.zeroCreate<single> lightsMax
        let lightAttenuationQuadratics = Array.zeroCreate<single> lightsMax
        let lightSpecularities = Array.zeroCreate<single> lightsMax
        let lightCutoffs = Array.zeroCreate<single> lightsMax
        let lightTypes = Array.zeroCreate<int> lightsMax
        let lightRadii = Array.zeroCreate<single> lightsMax
        let lightConeInners = Array.zeroCreate<single> lightsMax
        let lightConeOuters = Array.zeroCreate<single> lightsMax
        let lightDesireFogs = Array.zeroCreate<int> lightsMax
        for light in lights do
            light.SortableLightDistance <-
                (light.SortableLightOrigin - position).Magnitude - light.SortableLightCutoff |> max 0.0f
        let lightsSorted = lights |> Seq.toArray |> Array.sortBy SortableLight.project
        for i in 0 .. dec lightsMax do
            if i < lightsSorted.Length then
                let light = lightsSorted[i]
                lightIds[i] <- light.SortableLightId
                lightOrigins[i] <- light.SortableLightOrigin
                lightDirections[i] <- light.SortableLightDirection
                lightColors[i] <- light.SortableLightColor
                lightBrightnesses[i] <- light.SortableLightBrightness
                lightAttenuationLinears[i] <- light.SortableLightAttenuationLinear
                lightAttenuationQuadratics[i] <- light.SortableLightAttenuationQuadratic
                lightSpecularities[i] <- light.SortableLightSpecularity
                lightCutoffs[i] <- light.SortableLightCutoff
                lightTypes[i] <- light.SortableLightType
                lightRadii[i] <- light.SortableLightRadius
                lightConeInners[i] <- light.SortableLightConeInner
                lightConeOuters[i] <- light.SortableLightConeOuter
                lightDesireFogs[i] <- light.SortableLightDesireFog
        (lightIds, lightOrigins, lightDirections, lightColors, lightBrightnesses, lightAttenuationLinears, lightAttenuationQuadratics, lightSpecularities, lightCutoffs, lightTypes, lightRadii, lightConeInners, lightConeOuters, lightDesireFogs)

    /// Sort light shadow indices.
    static member sortLightShadowIndices (lightShadowIndices : Dictionary<uint64, int>) (lightIds : uint64 array) =
        let indices =
            [|for lightId in lightIds do
                match lightShadowIndices.TryGetValue lightId with
                | (true, index) -> index
                | (false, _) -> -1|]
        let indicesPadded = Array.append indices (Array.create lightIds.Length -1)
        Array.take lightIds.Length indicesPadded

/// Enables efficient comparison of static model surfaces.
type [<CustomEquality; NoComparison; Struct>] private StaticModelSurfaceKey =
    { Mirrored : bool
      StaticSurface : PhysicallyBasedSurface }

    static member hash smsKey =
        PhysicallyBasedSurface.hash smsKey.StaticSurface ^^^ smsKey.Mirrored.GetHashCode ()

    static member equals left right =
        left.Mirrored = right.Mirrored &&
        PhysicallyBasedSurface.equals left.StaticSurface right.StaticSurface

    static member comparer =
        HashIdentity.FromFunctions StaticModelSurfaceKey.hash StaticModelSurfaceKey.equals

    override this.GetHashCode () =
        StaticModelSurfaceKey.hash this

    override this.Equals thatObj =
        match thatObj with
        | :? StaticModelSurfaceKey as that -> StaticModelSurfaceKey.equals this that
        | _ -> false

/// Enables efficient comparison of animated model surfaces.
type [<CustomEquality; NoComparison; Struct>] private AnimatedModelSurfaceKey =
    { Mirrored : bool
      MorphTargetWeights : single array
      BoneTransforms : Matrix4x4 array
      AnimatedSurface : PhysicallyBasedSurface }

    static member hash amsKey =
        let mutable hashCode = amsKey.Mirrored.GetHashCode ()
        for i in 0 .. dec amsKey.MorphTargetWeights.Length do hashCode <- hashCode ^^^ amsKey.MorphTargetWeights[i].GetHashCode ()
        for i in 0 .. dec amsKey.BoneTransforms.Length do hashCode <- hashCode ^^^ amsKey.BoneTransforms[i].GetHashCode ()
        hashCode <- hashCode ^^^ PhysicallyBasedSurface.hash amsKey.AnimatedSurface
        hashCode

    static member equals left right =
        if  left.Mirrored = right.Mirrored &&
            left.MorphTargetWeights.Length = right.MorphTargetWeights.Length &&
            left.BoneTransforms.Length = right.BoneTransforms.Length then
            let mutable equal = true
            let mutable i = 0
            while i < left.MorphTargetWeights.Length && equal do
                equal <- left.MorphTargetWeights[i] = right.MorphTargetWeights[i]
                i <- inc i
            i <- 0
            while i < left.BoneTransforms.Length && equal do
                equal <- left.BoneTransforms[i] = right.BoneTransforms[i]
                i <- inc i
            equal && PhysicallyBasedSurface.equals left.AnimatedSurface right.AnimatedSurface
        else false

    static member comparer =
        HashIdentity.FromFunctions AnimatedModelSurfaceKey.hash AnimatedModelSurfaceKey.equals

    override this.GetHashCode () =
        AnimatedModelSurfaceKey.hash this

    override this.Equals thatObj =
        match thatObj with
        | :? AnimatedModelSurfaceKey as that -> AnimatedModelSurfaceKey.equals this that
        | _ -> false

/// A dynamic light map along with the maps that it's brought up to date from. Each frame, some faces of the next
/// reflection map are captured, the same faces of the next environment filter map are filtered from the finished
/// reflection map, and the light map is blended further toward the finished maps, reaching them as all faces are done
/// and the next maps become the finished ones. Each reflection map is captured from what the origin was at its first
/// face so that its faces agree. When all faces are updated in one frame, each map is instead finished as soon as it's
/// rendered so that the light map isn't behind. When not blending, the light map is instead replaced by the finished
/// maps.
type [<ReferenceEquality>] private DynamicLightMap =
    { LightMap : LightMap
      mutable EnvironmentFilterMap : Texture
      mutable EnvironmentFilterMapNext : Texture
      mutable ReflectionMap : Texture
      mutable ReflectionMapNext : Texture
      mutable ReflectionMapNextOrigin : Vector3
      mutable FaceNext : int }

    static member finishReflectionMap dynamicLightMap =
        let reflectionMap = dynamicLightMap.ReflectionMap
        dynamicLightMap.ReflectionMap <- dynamicLightMap.ReflectionMapNext
        dynamicLightMap.ReflectionMapNext <- reflectionMap

    static member finishEnvironmentFilterMap dynamicLightMap =
        let environmentFilterMap = dynamicLightMap.EnvironmentFilterMap
        dynamicLightMap.EnvironmentFilterMap <- dynamicLightMap.EnvironmentFilterMapNext
        dynamicLightMap.EnvironmentFilterMapNext <- environmentFilterMap

/// The attachments that a 3d pass renders to, whether from the eye or into a light map, all sized for its viewport.
type [<ReferenceEquality>] private PassAttachments =
    { PhysicallyBasedPassAttachments : PhysicallyBasedPassAttachments3d
      AtmosphereCloudAttachments : AtmosphereCloudAttachments
      SurfaceDecalAttachments : SurfaceDecalAttachments
      SurfaceWeatherAttachments : SurfaceWeatherAttachments }

    static member private getCloudResolution (geometryViewport : Viewport) =
        Vector2i.Max (geometryViewport.Bounds.Size / max Constants.Render.AtmosphereCloudResolutionDivisor 1, v2iOne)

    static member make (geometryViewport : Viewport) context =
        let resolution = geometryViewport.Bounds.Size
        let cloudResolution = PassAttachments.getCloudResolution geometryViewport
        { PhysicallyBasedPassAttachments = PhysicallyBased.createPhysicallyBasedPassAttachments geometryViewport context
          AtmosphereCloudAttachments = Atmosphere.createAtmosphereCloudAttachments cloudResolution.X cloudResolution.Y context
          SurfaceDecalAttachments = Decal.createSurfaceDecalAttachments resolution.X resolution.Y context
          SurfaceWeatherAttachments = Weather.createSurfaceWeatherAttachments resolution.X resolution.Y context }

    static member updateSize (geometryViewport : Viewport) passAttachments context =
        let resolution = geometryViewport.Bounds.Size
        let cloudResolution = PassAttachments.getCloudResolution geometryViewport
        PhysicallyBased.updatePhysicallyBasedPassAttachmentsSize geometryViewport passAttachments.PhysicallyBasedPassAttachments context
        Atmosphere.updateAtmosphereCloudAttachmentsSize cloudResolution.X cloudResolution.Y passAttachments.AtmosphereCloudAttachments context
        Decal.updateSurfaceDecalAttachmentsSize resolution.X resolution.Y passAttachments.SurfaceDecalAttachments context
        Weather.updateSurfaceWeatherAttachmentsSize resolution.X resolution.Y passAttachments.SurfaceWeatherAttachments context

    static member destroy passAttachments context =
        PhysicallyBased.destroyPhysicallyBasedPassAttachments passAttachments.PhysicallyBasedPassAttachments context
        Atmosphere.destroyAtmosphereCloudAttachments passAttachments.AtmosphereCloudAttachments context
        Decal.destroySurfaceDecalAttachments passAttachments.SurfaceDecalAttachments context
        Weather.destroySurfaceWeatherAttachments passAttachments.SurfaceWeatherAttachments context

/// A collection of tasks in a render pass.
type [<ReferenceEquality>] private RenderTasks =
    { SkyBoxes : (Color * single * Color * single * CubeMap AssetTag) List
      Atmospheres : RenderAtmosphere List
      Decals : struct (PhysicallyBasedMaterial * PhysicallyBasedMaterialProperties * RenderDecal) List
      Precipitations : RenderPrecipitation List
      SurfaceWeathers : RenderSurfaceWeather List
      Lightnings : RenderLightning List
      Waters : RenderWater List
      Segments3d : Dictionary<DepthTest, Segment3dStruct List> // points as well, each a segment whose ends meet
      Triangles3d : Dictionary<DepthTest, Triangle3dStruct List>
      LightProbes : Dictionary<uint64, struct (bool * Vector3 * Color * single * Box3)>
      LightMapFilePathOpts : Dictionary<uint64, string option>
      LightMaps : SortableLightMap List
      LightMapRenders : uint64 HashSet
      ShadowVistaRenders : uint64 HashSet
      ShadowVistaFilePathOpts : Dictionary<uint64, string option>
      Lights : SortableLight List
      DeferredStatic : Dictionary<string, Dictionary<StaticModelSurfaceKey, struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List>>
      DeferredStaticPreBatches : Dictionary<string, Dictionary<Guid, struct (bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * Box3)>>
      DeferredStaticClipped : Dictionary<string, Dictionary<StaticModelSurfaceKey, struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List>>
      DeferredStaticClippedPreBatches : Dictionary<string, Dictionary<Guid, struct (bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * Box3)>>
      DeferredFoliage : Dictionary<string, Dictionary<Guid, struct (PhysicallyBasedSurface * MaterialProperties voption * StaticModelSurfacePreBatchItem array * Box3)>>
      DeferredAnimated : Dictionary<string, Dictionary<AnimatedModelSurfaceKey, struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List>>
      DeferredTerrains : Dictionary<string, struct (TerrainDescriptor * TerrainGeometry) List>
      Forward : struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface) List
      ForwardSorted : struct (Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface) List
      DeferredStaticRemovals : struct (string * StaticModelSurfaceKey) List
      DeferredStaticClippedRemovals : struct (string * StaticModelSurfaceKey) List
      DeferredAnimatedRemovals : struct (string * AnimatedModelSurfaceKey) List
      mutable ShadowBufferIndexOpt : int option }

    static member make () =
        { SkyBoxes = List ()
          Atmospheres = List ()
          Decals = List ()
          Precipitations = List ()
          SurfaceWeathers = List ()
          Lightnings = List ()
          Waters = List ()
          Segments3d = Dictionary HashIdentity.Structural
          Triangles3d = Dictionary HashIdentity.Structural
          LightProbes = Dictionary HashIdentity.Structural
          LightMapFilePathOpts = Dictionary HashIdentity.Structural
          LightMapRenders = HashSet HashIdentity.Structural
          ShadowVistaRenders = HashSet HashIdentity.Structural
          ShadowVistaFilePathOpts = Dictionary HashIdentity.Structural
          LightMaps = List ()
          Lights = List ()
          DeferredStatic = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus StaticModelSurfaceKey.comparer [])]
          DeferredStaticPreBatches = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus HashIdentity.Structural [])]
          DeferredStaticClipped = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus StaticModelSurfaceKey.comparer [])]
          DeferredStaticClippedPreBatches = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus HashIdentity.Structural [])]
          DeferredFoliage = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus HashIdentity.Structural [])]
          DeferredAnimated = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, dictPlus AnimatedModelSurfaceKey.comparer [])]
          DeferredTerrains = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, List ())]
          Forward = List ()
          ForwardSorted = List ()
          DeferredStaticRemovals = List ()
          DeferredStaticClippedRemovals = List ()
          DeferredAnimatedRemovals = List ()
          ShadowBufferIndexOpt = None }

    static member clear lightProbesIncluded renderTasks =

        renderTasks.SkyBoxes.Clear ()
        renderTasks.Atmospheres.Clear ()
        renderTasks.Decals.Clear ()
        renderTasks.Precipitations.Clear ()
        renderTasks.SurfaceWeathers.Clear ()
        renderTasks.Lightnings.Clear ()
        renderTasks.Waters.Clear ()
        for entry in renderTasks.Segments3d do entry.Value.Clear ()
        for entry in renderTasks.Triangles3d do entry.Value.Clear ()
        if lightProbesIncluded then
            renderTasks.LightProbes.Clear ()
            renderTasks.LightMapFilePathOpts.Clear ()
        renderTasks.LightMapRenders.Clear ()
        renderTasks.ShadowVistaRenders.Clear ()
        renderTasks.ShadowVistaFilePathOpts.Clear ()
        renderTasks.LightMaps.Clear ()
        renderTasks.Lights.Clear ()

        for item in renderTasks.DeferredStatic.Values do
            for entry in item do
                entry.Value.Clear ()

        for entry in renderTasks.DeferredStaticPreBatches do
            entry.Value.Clear ()

        for item in renderTasks.DeferredStaticClipped.Values do
            for entry in item do
                entry.Value.Clear ()

        for entry in renderTasks.DeferredStaticClippedPreBatches do
            entry.Value.Clear ()

        for entry in renderTasks.DeferredFoliage do
            entry.Value.Clear ()

        for item in renderTasks.DeferredAnimated.Values do
            for entry in item do
                entry.Value.Clear ()

        renderTasks.Forward.Clear ()
        renderTasks.ForwardSorted.Clear ()

        for item in renderTasks.DeferredTerrains.Values do
            item.Clear ()

        renderTasks.ShadowBufferIndexOpt <- None

    static member sweep renderTasks =

        for entry in renderTasks.DeferredStatic do
            for entry2 in entry.Value do
                if entry2.Value.Count = 0 then
                    renderTasks.DeferredStaticRemovals.Add struct (entry.Key, entry2.Key)

        for struct (key, key2) in renderTasks.DeferredStaticRemovals do
            match renderTasks.DeferredStatic.TryGetValue key with
            | (true, item) -> item.Remove key2 |> ignore<bool>
            | (false, _) -> failwithumf ()

        renderTasks.DeferredStaticRemovals.Clear ()

        for entry in renderTasks.DeferredStaticClipped do
            for entry2 in entry.Value do
                if entry2.Value.Count = 0 then
                    renderTasks.DeferredStaticClippedRemovals.Add struct (entry.Key, entry2.Key)

        for struct (key, key2) in renderTasks.DeferredStaticClippedRemovals do
            match renderTasks.DeferredStaticClipped.TryGetValue key with
            | (true, item) -> item.Remove key2 |> ignore<bool>
            | (false, _) -> failwithumf ()

        renderTasks.DeferredStaticClippedRemovals.Clear ()

        for entry in renderTasks.DeferredAnimated do
            for entry2 in entry.Value do
                if entry2.Value.Count = 0 then
                    renderTasks.DeferredAnimatedRemovals.Add struct (entry.Key, entry2.Key)

        for struct (key, key2) in renderTasks.DeferredAnimatedRemovals do
            match renderTasks.DeferredAnimated.TryGetValue key with
            | (true, item) -> item.Remove key2 |> ignore<bool>
            | (false, _) -> failwithumf ()

        renderTasks.DeferredAnimatedRemovals.Clear ()

    /// Whether a shadow pass's render tasks hold no casters at all, so that its shadow is merely cleared.
    static member shadowEmpty renderTasks =
        renderTasks.DeferredStatic.Values |> Seq.forall (fun inner -> inner.Values |> Seq.forall (fun parameters -> parameters.Count = 0)) &&
        renderTasks.DeferredStaticPreBatches.Values |> Seq.forall (fun inner -> inner.Count = 0) &&
        renderTasks.DeferredStaticClipped.Values |> Seq.forall (fun inner -> inner.Values |> Seq.forall (fun parameters -> parameters.Count = 0)) &&
        renderTasks.DeferredStaticClippedPreBatches.Values |> Seq.forall (fun inner -> inner.Count = 0) &&
        renderTasks.DeferredFoliage.Values |> Seq.forall (fun inner -> inner.Count = 0) &&
        renderTasks.DeferredAnimated.Values |> Seq.forall (fun inner -> inner.Values |> Seq.forall (fun parameters -> parameters.Count = 0)) &&
        renderTasks.DeferredTerrains.Values |> Seq.forall (fun inner -> inner.Count = 0) &&
        renderTasks.Forward.Count = 0

    static member shadowUpToDate lightShadowConfigChanged renderingConfigChanged renderTasks renderTasksCached =

        if not lightShadowConfigChanged && not renderingConfigChanged then

            let deferredStaticCached =
                renderTasks.DeferredStatic.Count = renderTasksCached.DeferredStatic.Count &&
                let mutable changed = false
                let mutable enrOuter = renderTasks.DeferredStatic.GetEnumerator ()
                while not changed && enrOuter.MoveNext () do
                    let entryOuter = enrOuter.Current
                    let valueInner = entryOuter.Value
                    match renderTasksCached.DeferredStatic.TryGetValue entryOuter.Key with
                    | (true, valueInnerCached) ->
                        if valueInner.Count <> valueInnerCached.Count
                        then changed <- true
                        else
                            let mutable enrInner = valueInner.GetEnumerator ()
                            while not changed && enrInner.MoveNext () do
                                let entryInner = enrInner.Current
                                let value = entryInner.Value
                                match valueInnerCached.TryGetValue entryInner.Key with
                                | (true, valueCached) ->
                                    if  value.Count <> valueCached.Count ||
                                        Seq.exists2 (fun struct (m, cs, _, _, _, _, _) struct (mCached, csCached, _, _, _, _, _) -> m <> mCached || cs <> csCached) value valueCached then
                                        changed <- true
                                | (false, _) -> changed <- true
                    | (false, _) -> changed <- true
                not changed

            let deferredStaticClippedCached =
                renderTasks.DeferredStaticClipped.Count = renderTasksCached.DeferredStaticClipped.Count &&
                let mutable changed = false
                let mutable enrOuter = renderTasks.DeferredStaticClipped.GetEnumerator ()
                while not changed && enrOuter.MoveNext () do
                    let entryOuter = enrOuter.Current
                    let valueInner = entryOuter.Value
                    match renderTasksCached.DeferredStaticClipped.TryGetValue entryOuter.Key with
                    | (true, valueInnerCached) ->
                        if valueInner.Count <> valueInnerCached.Count
                        then changed <- true
                        else
                            let mutable enrInner = valueInner.GetEnumerator ()
                            while not changed && enrInner.MoveNext () do
                                let entryInner = enrInner.Current
                                let value = entryInner.Value
                                match valueInnerCached.TryGetValue entryInner.Key with
                                | (true, valueCached) ->
                                    if  value.Count <> valueCached.Count ||
                                        Seq.exists2 (fun struct (m, cs, _, _, _, _, _) struct (mCached, csCached, _, _, _, _, _) -> m <> mCached || cs <> csCached) value valueCached then
                                        changed <- true
                                | (false, _) -> changed <- true
                    | (false, _) -> changed <- true
                not changed

            let deferredStaticPreBatchesCached =
                renderTasks.DeferredStaticPreBatches.Count = renderTasksCached.DeferredStaticPreBatches.Count &&
                Seq.forall (fun (entryOuter : KeyValuePair<_, Dictionary<_, _>>) ->
                    match renderTasksCached.DeferredStaticPreBatches.TryGetValue entryOuter.Key with
                    | (true, innerCached) ->
                        let inner = entryOuter.Value
                        inner.Count = innerCached.Count &&
                        Seq.forall (fun (preBatch : KeyValuePair<_, _>) -> innerCached.ContainsKey preBatch.Key) inner
                    | (false, _) -> false)
                    renderTasks.DeferredStaticPreBatches

            let deferredStaticClippedPreBatchesCached =
                renderTasks.DeferredStaticClippedPreBatches.Count = renderTasksCached.DeferredStaticClippedPreBatches.Count &&
                Seq.forall (fun (entryOuter : KeyValuePair<_, Dictionary<_, _>>) ->
                    match renderTasksCached.DeferredStaticClippedPreBatches.TryGetValue entryOuter.Key with
                    | (true, innerCached) ->
                        let inner = entryOuter.Value
                        inner.Count = innerCached.Count &&
                        Seq.forall (fun (preBatch : KeyValuePair<_, _>) -> innerCached.ContainsKey preBatch.Key) inner
                    | (false, _) -> false)
                    renderTasks.DeferredStaticClippedPreBatches

            let deferredFoliageCached =
                renderTasks.DeferredFoliage.Count = renderTasksCached.DeferredFoliage.Count &&
                Seq.forall (fun (entryOuter : KeyValuePair<_, Dictionary<_, _>>) ->
                    match renderTasksCached.DeferredFoliage.TryGetValue entryOuter.Key with
                    | (true, innerCached) ->
                        let inner = entryOuter.Value
                        inner.Count = innerCached.Count &&
                        Seq.forall (fun (preBatch : KeyValuePair<_, _>) -> innerCached.ContainsKey preBatch.Key) inner
                    | (false, _) -> false)
                    renderTasks.DeferredFoliage

            let deferredAnimatedCached =
                renderTasks.DeferredAnimated.Count = renderTasksCached.DeferredAnimated.Count &&
                let mutable changed = false
                let mutable enrOuter = renderTasks.DeferredAnimated.GetEnumerator ()
                while not changed && enrOuter.MoveNext () do
                    let entryOuter = enrOuter.Current
                    let valueInner = entryOuter.Value
                    match renderTasksCached.DeferredAnimated.TryGetValue entryOuter.Key with
                    | (true, valueInnerCached) ->
                        if valueInner.Count <> valueInnerCached.Count
                        then changed <- true
                        else
                            let mutable enrInner = valueInner.GetEnumerator ()
                            while not changed && enrInner.MoveNext () do
                                let entryInner = enrInner.Current
                                let value = entryInner.Value
                                match valueInnerCached.TryGetValue entryInner.Key with
                                | (true, valueCached) ->
                                    if  value.Count <> valueCached.Count ||
                                        Seq.exists2 (fun struct (m, cs, _, _, _, _, _) struct (mCached, csCached, _, _, _, _, _) -> m <> mCached || cs <> csCached) value valueCached then
                                        changed <- true
                                | (false, _) -> changed <- true
                    | (false, _) -> changed <- true
                not changed

            let deferredTerrainsCached =
                renderTasks.DeferredTerrains.Count = renderTasksCached.DeferredTerrains.Count &&
                Seq.forall (fun (entry : KeyValuePair<_, _ List>) ->
                    match renderTasksCached.DeferredTerrains.TryGetValue entry.Key with
                    | (true, terrainsCached) ->
                        let terrains = entry.Value
                        terrains.Count = terrainsCached.Count &&
                        Seq.forall2 (fun struct (terrainDescriptor : TerrainDescriptor, _) struct (terrainDescriptorCached : TerrainDescriptor, _) ->
                            terrainDescriptor.Bounds = terrainDescriptorCached.Bounds &&
                            terrainDescriptor.CastShadow = terrainDescriptorCached.CastShadow &&
                            terrainDescriptor.HeightMap = terrainDescriptorCached.HeightMap)
                            terrains terrainsCached
                    | (false, _) -> false)
                    renderTasks.DeferredTerrains

            let forwardCached =
                renderTasks.Forward.Count = renderTasksCached.Forward.Count &&
                (renderTasks.Forward, renderTasksCached.Forward)
                ||> Seq.forall2 (fun struct (_, _, m, cs, _, _, _, _, mw, bo, s) struct (_, _, mCached, csCached, _, _, _, _, mwCached, boCached, sCached) ->
                    m = mCached &&
                    cs = csCached &&
                    mw = mwCached &&
                    bo = boCached && // TODO: P1: optimize?
                    PhysicallyBasedSurfaceFns.equals s sCached)

            deferredStaticCached &&
            deferredStaticPreBatchesCached &&
            deferredStaticClippedCached &&
            deferredStaticClippedPreBatchesCached &&
            deferredFoliageCached &&
            deferredAnimatedCached &&
            deferredTerrainsCached &&
            forwardCached

        else false

    /// Hash the shadow casters in a shadow pass's render tasks, covering what shadowUpToDate compares. The order of
    /// instances within a list matters to it, but the order of entries across dictionaries doesn't since dictionaries
    /// don't keep a stable order, so each entry's hash is scrambled and summed with the others.
    static member shadowHash renderTasks =

        // hashing operations
        let inline combine (hash : int64) (value : int) = (hash ^^^ int64 value) * 1099511628211L
        let inline scramble (hash : int64) =
            let hash = (hash ^^^ (hash >>> 30)) * -4658895280553007687L
            let hash = (hash ^^^ (hash >>> 27)) * -7723592293110705685L
            hash ^^^ (hash >>> 31)
        let mutable total = 0L

        // hash static instances
        for entryOuter in renderTasks.DeferredStatic do
            let entryOuterKeyHash = let entryOuterKey = entryOuter.Key in entryOuterKey.GetHashCode ()
            for entryInner in entryOuter.Value do
                let mutable hash = combine (combine 1L entryOuterKeyHash) (StaticModelSurfaceKey.hash entryInner.Key)
                for struct (model, castShadow, _, _, _, _, _) in entryInner.Value do
                    hash <- combine (combine hash (model.GetHashCode ())) (if castShadow then 1 else 0)
                total <- total + scramble hash

        // hash clipped static instances
        for entryOuter in renderTasks.DeferredStaticClipped do
            let entryOuterKeyHash = let entryOuterKey = entryOuter.Key in entryOuterKey.GetHashCode ()
            for entryInner in entryOuter.Value do
                let mutable hash = combine (combine 2L entryOuterKeyHash) (StaticModelSurfaceKey.hash entryInner.Key)
                for struct (model, castShadow, _, _, _, _, _) in entryInner.Value do
                    hash <- combine (combine hash (model.GetHashCode ())) (if castShadow then 1 else 0)
                total <- total + scramble hash

        // hash static pre-batches
        for entryOuter in renderTasks.DeferredStaticPreBatches do
            let entryOuterKeyHash = let entryOuterKey = entryOuter.Key in entryOuterKey.GetHashCode ()
            for entryInner in entryOuter.Value do
                let entryInnerKeyHash = let entryInnerKey = entryInner.Key in entryInnerKey.GetHashCode ()
                total <- total + scramble (combine (combine 3L entryOuterKeyHash) entryInnerKeyHash)

        // hash clipped static pre-batches
        for entryOuter in renderTasks.DeferredStaticClippedPreBatches do
            let entryOuterKeyHash = let entryOuterKey = entryOuter.Key in entryOuterKey.GetHashCode ()
            for entryInner in entryOuter.Value do
                let entryInnerKeyHash = let entryInnerKey = entryInner.Key in entryInnerKey.GetHashCode ()
                total <- total + scramble (combine (combine 4L entryOuterKeyHash) entryInnerKeyHash)

        // hash foliage pre-batches
        for entryOuter in renderTasks.DeferredFoliage do
            let entryOuterKeyHash = let entryOuterKey = entryOuter.Key in entryOuterKey.GetHashCode ()
            for entryInner in entryOuter.Value do
                let entryInnerKeyHash = let entryInnerKey = entryInner.Key in entryInnerKey.GetHashCode ()
                total <- total + scramble (combine (combine 5L entryOuterKeyHash) entryInnerKeyHash)

        // hash animated instances
        for entryOuter in renderTasks.DeferredAnimated do
            for entryInner in entryOuter.Value do
                let mutable hash = combine (combine 6L (entryOuter.Key.GetHashCode ())) (AnimatedModelSurfaceKey.hash entryInner.Key)
                for struct (model, castShadow, _, _, _, _, _) in entryInner.Value do
                    hash <- combine (combine hash (model.GetHashCode ())) (if castShadow then 1 else 0)
                total <- total + scramble hash

        // hash terrains
        for entry in renderTasks.DeferredTerrains do
            let mutable hash = combine 7L (entry.Key.GetHashCode ())
            for struct (terrainDescriptor : TerrainDescriptor, _) in entry.Value do
                hash <- combine hash (terrainDescriptor.Bounds.GetHashCode ())
                hash <- combine hash (if terrainDescriptor.CastShadow then 1 else 0)
                hash <- combine hash (terrainDescriptor.HeightMap.GetHashCode ())
            total <- total + scramble hash

        // hash forward instances
        let mutable hash = 8L
        for struct (_, _, model, castShadow, _, _, _, _, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.Forward do
            hash <- combine (combine hash (model.GetHashCode ())) (if castShadow then 1 else 0)
            for morphTargetWeight in morphTargetWeights do hash <- combine hash (morphTargetWeight.GetHashCode ())
            match boneTransformsOpt with
            | ValueSome boneTransforms -> for boneTransform in boneTransforms do hash <- combine hash (boneTransform.GetHashCode ())
            | ValueNone -> ()
            hash <- combine hash (PhysicallyBasedSurfaceFns.hash surface)
        total + scramble hash

/// A slot in one of the shadow arrays - a point light's shadow map or a spot or directional light's shadow texture -
/// remembering the light that holds it and what each of its faces last rendered, so that a light's shadow is reused for
/// as long as the light holds its slot and its casters don't change, including across frames where it doesn't shadow.
type [<ReferenceEquality>] private ShadowSlot =
    { mutable LightIdOpt : uint64 voption
      mutable TimeUsed : int64
      RenderPassesRendered : RenderPass voption array // per face, the render pass last rendered
      CasterHashesRendered : int64 array } // per face, the hash of the shadow casters last rendered

    /// Make a shadow slot with the given number of faces.
    static member make faces =
        { LightIdOpt = ValueNone
          TimeUsed = Int64.MinValue
          RenderPassesRendered = Array.create faces ValueNone
          CasterHashesRendered = Array.zeroCreate faces }

    /// Forget what a slot's faces rendered so that they render again.
    static member invalidate slot =
        Array.fill slot.RenderPassesRendered 0 slot.RenderPassesRendered.Length ValueNone

    /// Check that a slot's face holds the shadow of the given render pass and shadow casters.
    static member holds face renderPass casterHash slot =
        match slot.RenderPassesRendered[face] with
        | ValueSome renderPassRendered -> slot.CasterHashesRendered[face] = casterHash && RenderPass.equals renderPassRendered renderPass
        | ValueNone -> false

    /// Remember that a slot's face holds the shadow of the given render pass and shadow casters.
    static member remember face renderPass casterHash slot =
        slot.RenderPassesRendered[face] <- ValueSome renderPass
        slot.CasterHashesRendered[face] <- casterHash

    /// Assign each light a slot, returning each light's slot index. A light keeps the slot it holds, otherwise taking
    /// the least recently used slot that none of the lights holds and forgetting what it rendered. There must be no
    /// more lights than slots.
    static member assign (lightIds : uint64 array) time (slots : ShadowSlot array) =

        // keep the slots the lights hold
        let slotIndices = Array.create lightIds.Length -1
        let slotsHeld = Array.zeroCreate<bool> slots.Length
        for i in 0 .. dec lightIds.Length do
            for j in 0 .. dec slots.Length do
                if slots[j].LightIdOpt = ValueSome lightIds[i] then
                    slotIndices[i] <- j
                    slotsHeld[j] <- true

        // give the other lights the least recently used slots left
        for i in 0 .. dec lightIds.Length do
            if slotIndices[i] < 0 then
                let mutable leastRecent = -1
                for j in 0 .. dec slots.Length do
                    if not slotsHeld[j] && (leastRecent < 0 || slots[j].TimeUsed < slots[leastRecent].TimeUsed) then
                        leastRecent <- j
                let slot = slots[leastRecent]
                slot.LightIdOpt <- ValueSome lightIds[i]
                ShadowSlot.invalidate slot
                slotIndices[i] <- leastRecent
                slotsHeld[leastRecent] <- true

        // mark the assigned slots used
        for slotIndex in slotIndices do
            slots[slotIndex].TimeUsed <- time
        slotIndices

/// A shadow pass along with what's found of it at the start of a frame, telling both occlusion culling and shadow
/// rendering whether it's to be drawn.
type [<Struct>] private PreparedShadow =
    { ShadowRenderPass : RenderPass
      ShadowRenderTasks : RenderTasks // the kept casters when it's a static shadow sent to draw with them
      ShadowCasterHash : int64 // unused by a cascade
      ShadowLightOrigin : Vector3
      ShadowLightCutoff : single
      ShadowLightConeOuter : single
      ShadowIndex : int // that of its shadow texture, shadow map, or cascade buffer
      ShadowShouldDraw : bool } // whether what it last rendered is out of date

/// The occlusion culling of a view, whether that of the eye or of a shadow or obstruction pass. Different views may be
/// culled at the same time as one another.
type [<ReferenceEquality>] private OcclusionView =
    { mutable FrustumInterior : Frustum
      mutable FrustumExterior : Frustum
      mutable RenderPass : RenderPass
      mutable RenderTasks : RenderTasks
      mutable ViewProjection : Matrix4x4
      mutable EyeCenterOpt : Vector3 voption // where the eye is when the view is its own, terrain only occluding from there
      OcclusionBuffer : OcclusionBuffer
      OcclusionHorizon : OcclusionHorizon
      PreBatchesVisible : Dictionary<StaticModelSurfacePreBatchItem array, struct (Box3 * int * int)> // bounds, start and count
      PreBatchItemsVisible : int List // the items of each pre-batch in view, or -1 where occluded
      Occluders : struct (Matrix4x4 * bool * CullMode * Box3 * Occluder * int) List
      OccludersChosen : int List
      OccluderPolygonCoverages : single array
      mutable OccluderPolygonsCount : int
      mutable OccluderPolygonsChosen : bool array
      mutable OccluderPolygonsRankedCount : int
      mutable OccluderPolygonsRanked : struct (int * int) array
      mutable OccluderPolygonsRankedCoverages : single array }

    /// Make an occlusion view.
    static member make () =
        { FrustumInterior = Unchecked.defaultof<_>
          FrustumExterior = Unchecked.defaultof<_>
          RenderPass = NormalPass
          RenderTasks = Unchecked.defaultof<_>
          ViewProjection = m4Identity
          EyeCenterOpt = ValueNone
          OcclusionBuffer = OcclusionBuffer Constants.Render.OcclusionBufferResolution
          OcclusionHorizon = OcclusionHorizon ()
          PreBatchesVisible = Dictionary HashIdentity.Reference
          PreBatchItemsVisible = List ()
          Occluders = List ()
          OccludersChosen = List ()
          OccluderPolygonCoverages = Array.zeroCreate (Occluder.padPolygonCount Constants.Render.OccluderPolygonsMax)
          OccluderPolygonsCount = 0
          OccluderPolygonsChosen = Array.zeroCreate Constants.Render.InstanceBatchPrealloc
          OccluderPolygonsRankedCount = 0
          OccluderPolygonsRanked = Array.zeroCreate Constants.Render.InstanceBatchPrealloc
          OccluderPolygonsRankedCoverages = Array.zeroCreate Constants.Render.InstanceBatchPrealloc }

    /// Specify what an occlusion view is of.
    static member specify frustumInterior frustumExterior renderPass renderTasks viewProjection eyeCenterOpt occlusionView =
        occlusionView.FrustumInterior <- frustumInterior
        occlusionView.FrustumExterior <- frustumExterior
        occlusionView.RenderPass <- renderPass
        occlusionView.RenderTasks <- renderTasks
        occlusionView.ViewProjection <- viewProjection
        occlusionView.EyeCenterOpt <- eyeCenterOpt

    /// Check that an occlusion view entirely hides bounds.
    static member occludes (bounds : Box3) occlusionView =
        occlusionView.OcclusionBuffer.IsOccluded bounds ||
        occlusionView.OcclusionHorizon.IsOccluded bounds

    /// Check that bounds are entirely hidden in an occlusion view when there is one.
    static member isOccluded (bounds : Box3) occlusionViewOpt =
        match occlusionViewOpt with
        | ValueSome occlusionView -> OcclusionView.occludes bounds occlusionView
        | ValueNone -> false

    /// Attempt to get the visible items of a pre-batch along with where they start and how many there are.
    static member tryGetPreBatchItemsVisible (preBatch : StaticModelSurfacePreBatchItem array) occlusionViewOpt =
        match occlusionViewOpt with
        | ValueSome occlusionView ->
            match occlusionView.PreBatchesVisible.TryGetValue preBatch with
            | (true, struct (_, start, count)) -> ValueSome struct (occlusionView.PreBatchItemsVisible, start, count)
            | (false, _) -> ValueNone
        | ValueNone -> ValueNone

/// The 3d renderer. Represents a 3d rendering subsystem in Nu generally.
type Renderer3d =

    /// The current renderer configuration.
    abstract RendererConfig : Renderer3dConfig

    /// The 3d rendered adapted luminance that auto-exposure last metered, before exposure, when it's adapting.
    abstract LuminanceAdaptedOpt : single option

    /// The 3d rendered luminance that auto-exposure last metered, before adapting to it and before exposure, when it's
    /// adapting.
    abstract LuminanceOpt : single option

    /// Pre-render a frame of the game.
    abstract PreRender :
        frustumInterior : Frustum ->
        frustumExterior : Frustum ->
        eyeCenter : Vector3 ->
        eyeRotation : Quaternion ->
        renderMessages : RenderMessage3d List -> unit

    /// Render a frame of the game.
    abstract Render :
        dateTime : DateTimeOffset ->
        frustumInterior : Frustum ->
        frustumExterior : Frustum ->
        eyeCenter : Vector3 ->
        eyeRotation : Quaternion ->
        eyeFieldOfView : single ->
        geometryViewport : Viewport ->
        windowViewport : Viewport ->
        resolveTexture : Texture ->
        renderGeometry : bool -> unit

    /// Handle render clean up by freeing all loaded render assets.
    abstract CleanUp : unit -> unit

/// The stub implementation of Renderer3d.
type [<ReferenceEquality>] StubRenderer3d =
    private
        { StubRenderer3d : unit }

    /// Make a StubRenderer3d.
    static member make () =
        { StubRenderer3d = () }

    interface Renderer3d with
        member renderer.RendererConfig = Renderer3dConfig.defaultConfig
        member renderer.LuminanceAdaptedOpt = None
        member renderer.LuminanceOpt = None
        member renderer.PreRender _ _ _ _ _ = ()
        member renderer.Render _ _ _ _ _ _ _ _ _ _ = ()
        member renderer.CleanUp () = ()

/// The Vulkan implementation of Renderer3d.
type [<ReferenceEquality>] VulkanRenderer3d =
    private
        { VulkanContext : VulkanContext
          mutable GeometryViewport : Viewport
          mutable WindowViewport : Viewport
          mutable DateTime : DateTimeOffset
          UnfilteredSampler : Sampler
          FilteredSampler : Sampler
          NoiseSampler : Sampler
          MaterialSamplers : Sampler array // TODO: consider making this a record type with named fields.
          mutable RenderPassIndex : int
          GeometryInstanced : PhysicallyBasedGeometry HashSet
          mutable SkyBoxPipeline : SkyBoxPipeline
          mutable AtmosphereTransmittancePipeline : AtmosphereLookupPipeline
          mutable AtmosphereMultiScatteringPipeline : AtmosphereLookupPipeline
          mutable AtmosphereCloudsPipeline : AtmosphereCloudsPipeline
          mutable SurfaceDecalPipeline : SurfaceDecalPipeline
          mutable PrecipitationPipeline : PrecipitationPipeline
          mutable SurfaceWeatherPipeline : SurfaceWeatherPipeline
          mutable LightningPipeline : LightningPipeline
          mutable Segment3dPipeline : Segment3dStruct Primitive3dPipeline
          mutable Triangle3dPipeline : Triangle3dStruct Primitive3dPipeline
          ObstructionColorTexture : Texture
          ObstructionDepthTexture : Texture
          mutable ObstructionOpt : struct (Matrix4x4 * single) voption // flipped matrix and depth span
          AtmosphereLookups : AtmosphereLookups
          mutable IrradiancePipeline : IrradiancePipeline
          mutable EnvironmentFilterPipeline : EnvironmentFilterPipeline
          mutable PhysicallyBasedPipelines : PhysicallyBasedPipelines
          ShadowMatricesFlipped : Matrix4x4 array
          LightShadowIndices : Dictionary<uint64, int>
          LightsDesiringShadows : Dictionary<uint64, SortableLight>
          ShadowLightIdList : uint64 List
          ShadowLightIdSet : uint64 HashSet
          ShadowVistas : Dictionary<uint64, struct (Texture * Matrix4x4)> // each cascaded light's vista shadow and its flipped matrix
          ShadowVistasUtilized : uint64 HashSet
          ShadowVistaFilePathOpts : Dictionary<uint64, string option> // where each light's vista shadow is cached, if anywhere
          StaticShadowTasks : Dictionary<RenderPass, struct (RenderTasks * int64)> // kept static shadow casters, hashed
          StaticShadowPassesSent : RenderPass HashSet // static shadow passes sent with their casters this frame
          StaticShadowPassesKept : RenderPass HashSet // static shadow passes sent to draw with kept casters this frame
          mutable ShadowVistaAttachmentsOpt : struct (Texture * Texture) voption // blur and depth attachments, made with the first vista
          ShadowVistaTextures : Texture array // the vista shadow of each cascaded shadow, or the white texture where it has none
          ShadowTextureLayersCleared : VkImage voption array // per shadow texture layer, the image holding just a clear
          ShadowTextureSlots : ShadowSlot array // per shadow texture layer, the light holding it and what it rendered
          ShadowMapSlots : ShadowSlot array // per shadow map, the light holding it and what its faces rendered
          mutable ShadowSlotsTime : int64 // the time by which shadow slots are used, advancing once per frame
          PreparedShadowTextures : PreparedShadow List // each spot and directional light's shadow this frame
          PreparedShadowMapFaces : PreparedShadow List // each face of each point light's shadow this frame
          PreparedShadowCascades : PreparedShadow List // each level of each cascaded light's shadow this frame
          ShadowCascadeLayersCleared : VkImage voption array // per cascade layer, the image holding just a clear there
          CubeMapGeometry : CubeMapGeometry
          FullScreenGeometry : PhysicallyBasedGeometry
          QuadGeometry : PhysicallyBasedGeometry
          BillboardGeometry : PhysicallyBasedGeometry
          WaterGeometry : PhysicallyBasedGeometry
          TerrainGeometries : Dictionary<TerrainGeometryDescriptor, TerrainGeometry>
          TerrainGeometriesUtilized : TerrainGeometryDescriptor HashSet
          WaterShoreTextures : Dictionary<WaterShoreMap, Texture>
          WaterShoreTexturesUtilized : WaterShoreMap HashSet
          CubeMap : Texture
          ImageTexture : Texture
          WhiteTexture : Texture
          BlackTexture : Texture
          BrdfTexture : Texture
          SmaaAreaTexture : Texture
          SmaaSearchTexture : Texture
          FogNoiseTexture : Texture
          IrradianceMap : Texture
          EnvironmentFilterMap : Texture
          PhysicallyBasedMaterial : PhysicallyBasedMaterial
          PhysicallyBasedShadowAttachments : PhysicallyBasedShadowAttachments3d
          PhysicallyBasedEyeAttachments : PhysicallyBasedEyeAttachments3d
          EyePassAttachments : PassAttachments
          mutable LightMapPassAttachmentsOpt : PassAttachments option // made once a light map is first rendered
          StaticLightMaps : Dictionary<uint64, LightMap>
          StaticLightMapFilePathOpts : Dictionary<uint64, string option>
          mutable AtmosphereLightMapOpt : LightMap option
          mutable AtmosphereLightMapRequested : bool
          mutable DynamicLightMapOpt : DynamicLightMap option
          mutable DynamicLightMapRequestOpt : RenderDynamicLightMap option
          mutable LightingConfig : Lighting3dConfig
          mutable LightShadowConfigChanged : bool
          mutable RendererConfig : Renderer3dConfig
          mutable RendererConfigChanged : bool
          mutable DepthOfFieldAdaptedTimeOpt : DateTimeOffset option
          AutoExposureReadbackBuffer : VulkanBuffer
          mutable AutoExposureAdaptedTimeOpt : DateTimeOffset option
          mutable AutoExposureLuminanceAdaptedOpt : single option
          mutable AutoExposureLuminanceOpt : single option
          mutable SsgiFrameIndex : int
          mutable SsgiHistoryIndex : int
          mutable SsgiHistoryValid : bool
          mutable SsgiEyeCenterPrevious : Vector3
          mutable SsgiEyeForwardPrevious : Vector3
          mutable SsgiViewProjectionPrevious : Matrix4x4
          mutable SsrlFrameIndex : int
          mutable SsrlHistoryIndex : int
          mutable SsrlHistoryValid : bool
          mutable SsrlEyeCenterPrevious : Vector3
          mutable SsrlEyeForwardPrevious : Vector3
          mutable SsrlViewProjectionPrevious : Matrix4x4
          mutable InstanceFields : single array
          mutable UserDefinedStaticModelFields : single array
          UserDefinedStaticModelsToDestroy : StaticModel AssetTag SList
          DeferredPreBatchesComparer : IComparer<struct (single * bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * int * int)>
          DeferredPreBatchesSortBuffer : struct (single * bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * int * int) List
          mutable DeferredPreBatchItemsOrder : int array
          mutable DeferredPreBatchItemsDepths : single array
          OcclusionViews : OcclusionView List // culled together before rendering
          mutable OcclusionViewsCount : int
          OcclusionViewUnprepared : OcclusionView // culled when rendering a pass that none of the others are of
          ForwardSurfacesComparer : IComparer<struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface * single * int)>
          ForwardSurfacesSortBuffer : struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface * single * int) List
          RenderPackages : Packages<RenderAsset, AssetClient>
          mutable RenderPasses : OrderedDictionary<RenderPass, RenderTasks> // render passes are ordered since shadow passes must be processed in the order they were received
          mutable RenderPasses2 : OrderedDictionary<RenderPass, RenderTasks>
          RenderPassesUtilized : RenderPass HashSet
          RenderPassesUnutilized : RenderPass List
          mutable RenderPackageCachedOpt : RenderPackageCached
          mutable RenderAssetCached : RenderAssetCached
          mutable ReloadAssetsRequested : bool
          LazyTextureQueues : ConcurrentDictionary<LazyTexture ConcurrentQueue, LazyTexture ConcurrentQueue>
          TextureServer : TextureServer
          TextureDumpster : Texture ResourceDumpster
          GeometryDumpster : PhysicallyBasedGeometry ResourceDumpster }

    static member private computeLightCones lightType =
        match lightType with
        | PointLight (_, Some (coneInner, coneOuter)) | SpotLight (_, coneInner, coneOuter) ->
            let coneOuter = min coneOuter MathF.TWO_PI
            struct (min coneInner coneOuter, coneOuter)
        | PointLight (_, None) | DirectionalLight _ | CascadedLight -> struct (MathF.TWO_PI, MathF.TWO_PI)

    static member private handleRenderAssetUnavailable (assetTag : AssetTag) renderer =
        if assetTag.PackageName = Assets.Default.PackageName && assetTag.AssetName = Assets.Default.ImageName then
            ValueSome (TextureAsset renderer.ImageTexture)
        elif assetTag.PackageName = Assets.Default.PackageName && assetTag.AssetName = Assets.Default.UserDefinedImage0Name then
            ValueSome (TextureAsset renderer.PhysicallyBasedMaterial.UserDefinedImage0Texture)
        elif assetTag.PackageName = Assets.Default.PackageName && assetTag.AssetName = Assets.Default.UserDefinedImage1Name then
            ValueSome (TextureAsset renderer.PhysicallyBasedMaterial.UserDefinedImage1Texture)
        elif assetTag.PackageName = Assets.Default.PackageName && assetTag.AssetName = Assets.Default.UserDefinedImage2Name then
            ValueSome (TextureAsset renderer.PhysicallyBasedMaterial.UserDefinedImage2Texture)
        else
            let message =
                "Render asset " + assetTag.AssetName + " is not available from " + assetTag.PackageName + " package in a " + Constants.Associations.Render3d + " context. " +
                "Note that images from a " + Constants.Associations.Render2d + " context are usually not available in a " + Constants.Associations.Render3d + " context."
            Log.infoOnce message
            ValueNone

    static member private radicalInverse (bits : uint) =
        let mutable bits = bits
        bits <- (bits <<< 16) ||| (bits >>> 16);
        bits <- ((bits &&& 0x55555555u) <<< 1) ||| ((bits &&& 0xAAAAAAAAu) >>> 1)
        bits <- ((bits &&& 0x33333333u) <<< 2) ||| ((bits &&& 0xCCCCCCCCu) >>> 2)
        bits <- ((bits &&& 0x0F0F0F0Fu) <<< 4) ||| ((bits &&& 0xF0F0F0F0u) >>> 4)
        bits <- ((bits &&& 0x00FF00FFu) <<< 8) ||| ((bits &&& 0xFF00FF00u) >>> 8)
        single bits * 2.3283064365386963e-10f

    static member private hammersley (i : int) (N : int) =
        v2 (single i / single N) (VulkanRenderer3d.radicalInverse (uint i))

    static member private importanceSampleGGX (xi : Vector2) (roughness : single) (n : Vector3) =

        // compute dependencies
        let a = roughness * roughness
        let phi = MathF.TWO_PI * xi.X
        let cosTheta = sqrt ((1.0f - xi.Y) / (1.0f + (a * a - 1.0f) * xi.Y))
        let sinTheta = sqrt (1.0f - cosTheta * cosTheta)
        
        // from spherical coordinates to cartesian coordinates
        let mutable h = v3Zero
        h.X <- cos phi * sinTheta
        h.Y <- sin phi * sinTheta
        h.Z <- cosTheta

        // from tangent-space vector to world-space sample vector
        let up = if abs n.Z < 0.999f then v3Back else v3Right
        let tangent = (up.Cross n).Normalized
        let bitangent = n.Cross tangent

        // importance sample
        (tangent * h.X + bitangent * h.Y + n * h.Z).Normalized

    static member private geometrySchlickGGX (nDotV : single) (roughness : single) =
        let a = roughness
        let k = a * a / 2.0f
        let nom = nDotV
        let denom = nDotV * (1.0f - k) + k
        nom / denom

    static member private geometrySmith (roughness : single) (nov : single) (nol : single) =
        let ggx2 = VulkanRenderer3d.geometrySchlickGGX nov roughness
        let ggx1 = VulkanRenderer3d.geometrySchlickGGX nol roughness
        ggx1 * ggx2
        
    static member private integrateBrdf (nDotV : single) (roughness : single) (samples : int) =
        let mutable v = v3Zero
        v.X <- sqrt (1.0f - nDotV * nDotV)
        v.Y <- 0.0f
        v.Z <- nDotV
        let mutable a = 0.0f
        let mutable b = 0.0f
        let n = v3Back
        for i in 0 .. dec samples do
            let xi = VulkanRenderer3d.hammersley i samples
            let h = VulkanRenderer3d.importanceSampleGGX xi roughness n
            let l = (2.0f * v.Dot h * h - v).Normalized
            let nol = max l.Z 0.0f
            let noh = max h.Z 0.0f
            let voh = max (v.Dot h) 0.0f
            let nov = max (n.Dot v) 0.0f
            if nol > 0.0f then
                let g = VulkanRenderer3d.geometrySmith roughness nov nol
                let gVis = (g * voh) / (noh * nov)
                let fc = pown (1.0f - voh) 5
                a <- a + (1.0f - fc) * gVis
                b <- b + fc * gVis
        v2 (a / single samples) (b / single samples)

    static member private invalidateCaches renderer =
        renderer.RenderPackageCachedOpt <- Unchecked.defaultof<_>
        renderer.RenderAssetCached.CachedAssetTagOpt <- Unchecked.defaultof<_>
        renderer.RenderAssetCached.CachedRenderAsset <- RawAsset

    static member private clearRenderPasses lightProbesIncluded renderer =

        // clear current render passes with possible exception of light probes to preserve tracking of associated light maps
        let mutable normalTasks = Unchecked.defaultof<RenderTasks>
        let normalTasksFound = renderer.RenderPasses.TryGetValue (NormalPass, &normalTasks)
        renderer.RenderPasses.Clear ()
        if normalTasksFound then
            RenderTasks.clear lightProbesIncluded normalTasks
            renderer.RenderPasses.Add (NormalPass, normalTasks)

        // clear previous render passes
        renderer.RenderPasses2.Clear ()

        // forget what shadow slots rendered since the assets they rendered may have changed
        VulkanRenderer3d.invalidateShadowSlots renderer

    static member private invalidateShadowSlots renderer =
        for slot in renderer.ShadowTextureSlots do ShadowSlot.invalidate slot
        for slot in renderer.ShadowMapSlots do ShadowSlot.invalidate slot

    static member private tryLoadTextureAsset (assetClient : AssetClient) (asset : Asset) renderer =
        VulkanRenderer3d.invalidateCaches renderer
        match assetClient.TextureClient.TryCreateTextureFiltered true (Hl.inferTextureCompression asset.FilePath) asset.FilePath RenderThread renderer.VulkanContext with
        | Right texture ->
            Some texture
        | Left error ->
            Log.info ("Could not load texture '" + asset.FilePath + "' due to '" + error + "'.")
            None

    static member private tryLoadCubeMapAsset (assetClient : AssetClient) (asset : Asset) renderer =
        VulkanRenderer3d.invalidateCaches renderer
        match File.ReadAllLines asset.FilePath |> Array.filter (String.IsNullOrWhiteSpace >> not) with
        | [|faceRightFilePath; faceLeftFilePath; faceTopFilePath; faceBottomFilePath; faceBackFilePath; faceFrontFilePath|] ->
            let dirPath = PathF.GetDirectoryName asset.FilePath
            let faceRightFilePath = dirPath + "/" + faceRightFilePath.Trim ()
            let faceLeftFilePath = dirPath + "/" + faceLeftFilePath.Trim ()
            let faceTopFilePath = dirPath + "/" + faceTopFilePath.Trim ()
            let faceBottomFilePath = dirPath + "/" + faceBottomFilePath.Trim ()
            let faceBackFilePath = dirPath + "/" + faceBackFilePath.Trim ()
            let faceFrontFilePath = dirPath + "/" + faceFrontFilePath.Trim ()
            let cubeMapKey = (faceRightFilePath, faceLeftFilePath, faceTopFilePath, faceBottomFilePath, faceBackFilePath, faceFrontFilePath)
            match assetClient.CubeMapClient.TryCreateCubeMap cubeMapKey RenderThread renderer.VulkanContext with
            | Right cubeMap -> Some (cubeMapKey, cubeMap, ref None)
            | Left error -> Log.info ("Could not load cube map '" + asset.FilePath + "' due to: " + error); None
        | _ -> Log.info ("Could not load cube map '" + asset.FilePath + "' due to requiring exactly 6 file paths with each file path on its own line."); None

    static member private tryLoadModelAsset (assetClient : AssetClient) (asset : Asset) renderer =
        VulkanRenderer3d.invalidateCaches renderer
        match assetClient.SceneClient.TryCreatePhysicallyBasedModel asset.FilePath renderer.PhysicallyBasedMaterial assetClient.TextureClient (Some renderer.VulkanContext) with
        | Right model -> Some model
        | Left error -> Log.info ("Could not load model '" + asset.FilePath + "' due to: " + error); None

    static member private tryLoadRawAsset (asset : Asset) renderer =
        VulkanRenderer3d.invalidateCaches renderer
        if File.Exists asset.FilePath
        then Some ()
        else None

    static member private tryLoadRenderAsset (assetClient : AssetClient) (asset : Asset) renderer =
        VulkanRenderer3d.invalidateCaches renderer
        match PathF.GetExtensionLower asset.FilePath with
        | RawExtension _ ->
            match VulkanRenderer3d.tryLoadRawAsset asset renderer with
            | Some () -> Some RawAsset
            | None -> None
        | ImageExtension _ ->
            match VulkanRenderer3d.tryLoadTextureAsset assetClient asset renderer with
            | Some texture -> Some (TextureAsset texture)
            | None -> None
        | CubeMapExtension _ ->
            match VulkanRenderer3d.tryLoadCubeMapAsset assetClient asset renderer with
            | Some (cubeMapKey, cubeMap, opt) -> Some (CubeMapAsset (cubeMapKey, cubeMap, opt))
            | None -> None
        | ModelExtension _ ->
            match VulkanRenderer3d.tryLoadModelAsset assetClient asset renderer with
            | Some model ->
                if model.Animated
                then Some (AnimatedModelAsset model)
                else Some (StaticModelAsset (false, model))
            | None -> None
        | _ -> None

    static member private freeRenderAsset (assetClient : AssetClient) (asset : Asset) renderAsset renderer =
        VulkanRenderer3d.invalidateCaches renderer
        match renderAsset with
        | RawAsset -> () // nothing to do
        | TextureAsset texture ->
            assetClient.TextureClient.Textures.Remove asset.FilePath |> ignore<bool>
            ResourceDumpster<_>.toss texture renderer.TextureDumpster
        | FontAsset (_, font) -> SDL3_ttf.TTF_CloseFont font
        | CubeMapAsset (cubeMapKey, cubeMap, irradianceAndEnvironmentMapOptRef) ->
            assetClient.CubeMapClient.CubeMaps.Remove cubeMapKey |> ignore<bool>
            ResourceDumpster<_>.toss cubeMap renderer.TextureDumpster
            match irradianceAndEnvironmentMapOptRef.Value with
            | Some (irradiance, environment) -> 
                ResourceDumpster<_>.toss irradiance renderer.TextureDumpster
                ResourceDumpster<_>.toss environment renderer.TextureDumpster
            | None -> ()
        | StaticModelAsset (_, model) ->
            for texture in assetClient.TextureClient.RemoveTexturesEmbedded asset.FilePath do
                ResourceDumpster<_>.toss texture renderer.TextureDumpster
            for surface in model.Surfaces do
                ResourceDumpster<_>.toss surface.PhysicallyBasedGeometry renderer.GeometryDumpster
        | AnimatedModelAsset model ->
            for texture in assetClient.TextureClient.RemoveTexturesEmbedded asset.FilePath do
                ResourceDumpster<_>.toss texture renderer.TextureDumpster
            for surface in model.Surfaces do
                ResourceDumpster<_>.toss surface.PhysicallyBasedGeometry renderer.GeometryDumpster

    static member private tryLoadRenderPackage packageName renderer =

        // make a new asset graph and load its assets
        let assetGraph = AssetGraph.makeFromFileOpt Assets.Global.AssetGraphFilePath
        match AssetGraph.tryCollectAssetsFromPackage (Some Constants.Associations.Render3d) packageName assetGraph with
        | Right assetsCollected ->

            // log when image assets are being shared between 2d and 3d renders
            if List.exists (fun (asset : Asset) ->
                let extension = PathF.GetExtensionLower asset.FilePath
                match extension with
                | ImageExtension _ ->
                    asset.Associations.Contains Constants.Associations.Render2d &&
                    asset.Associations.Contains Constants.Associations.Render3d
                | _ -> false)
                assetsCollected then
                Log.warnOnce "Due to asset graph limitations, associating image assets with both Render2d and Render3d is not fully supported."

            // find or create render package
            let renderPackage =
                match Dictionary.tryFind packageName renderer.RenderPackages with
                | Some renderPackage -> renderPackage
                | None ->
                    let assetClient =
                        AssetClient
                            (TextureClient (Some renderer.LazyTextureQueues),
                             CubeMapClient (),
                             PhysicallyBasedSceneClient ())
                    let renderPackage = { Assets = dictPlus StringComparer.Ordinal []; PackageState = assetClient }
                    renderer.RenderPackages[packageName] <- renderPackage
                    renderPackage

            // categorize existing assets based on the required action
            let assetsExisting = renderPackage.Assets
            let assetsToFree = Dictionary ()
            let assetsToKeep = Dictionary ()
            for assetEntry in assetsExisting do
                let assetName = assetEntry.Key
                let (lastWriteTime, asset, renderAsset) = assetEntry.Value
                let lastWriteTime' =
                    if String.IsNullOrEmpty asset.FilePath then lastWriteTime // created at runtime, so no file can be newer
                    else
                        try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                        with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                if lastWriteTime < lastWriteTime'
                then assetsToFree.Add (assetName, (asset, renderAsset))
                else assetsToKeep.Add (assetName, (lastWriteTime, asset, renderAsset))

            // free assets, removing them from the package since reloading them may fail
            for assetEntry in assetsToFree do
                let assetName = assetEntry.Key
                let (asset, renderAsset) = assetEntry.Value
                VulkanRenderer3d.freeRenderAsset renderPackage.PackageState asset renderAsset renderer
                renderPackage.Assets.Remove assetName |> ignore<bool>

            // categorize assets to load
            let assetsToLoad = HashSet ()
            for asset in assetsCollected do
                if not (assetsToKeep.ContainsKey asset.AssetTag.AssetName) then
                    assetsToLoad.Add asset |> ignore<bool>

            // preload assets
            renderPackage.PackageState.PreloadAssets (false, assetsToLoad, renderer.VulkanContext)

            // load assets
            let assetsLoaded = Dictionary ()
            for asset in assetsToLoad do
                match VulkanRenderer3d.tryLoadRenderAsset renderPackage.PackageState asset renderer with
                | Some renderAsset ->
                    let lastWriteTime =
                        try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                        with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                    assetsLoaded[asset.AssetTag.AssetName] <- (lastWriteTime, asset, renderAsset)
                | None -> ()

            // update assets to keep
            let assetsUpdated =
                [|for assetEntry in assetsToKeep do
                    let assetName = assetEntry.Key
                    let (lastWriteTime, asset, renderAsset) = assetEntry.Value
                    let renderAsset =
                        match renderAsset with
                        | RawAsset | TextureAsset _ | FontAsset _ | CubeMapAsset _ ->
                            renderAsset
                        | StaticModelAsset (userDefinedImage, staticModel) ->
                            match staticModel.SceneOpt with
                            | Some scene when not userDefinedImage ->
                                let surfaces =
                                    [|for surface in staticModel.Surfaces do
                                        let surfaceMaterial = scene.Materials[surface.SurfaceMaterialIndex]
                                        let (surfaceMaterial, _) = PhysicallyBased.createPhysicallyBasedMaterial asset.FilePath renderer.PhysicallyBasedMaterial renderPackage.PackageState.TextureClient scene surfaceMaterial (Some renderer.VulkanContext)
                                        { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }|]
                                StaticModelAsset (userDefinedImage, { staticModel with Surfaces = surfaces })
                            | Some _ | None -> renderAsset
                        | AnimatedModelAsset animatedModel ->
                            match animatedModel.SceneOpt with
                            | Some scene ->
                                let surfaces =
                                    [|for surface in animatedModel.Surfaces do
                                        let surfaceMaterial = scene.Materials[surface.SurfaceMaterialIndex]
                                        let (surfaceMaterial, _) = PhysicallyBased.createPhysicallyBasedMaterial asset.FilePath renderer.PhysicallyBasedMaterial renderPackage.PackageState.TextureClient scene surfaceMaterial (Some renderer.VulkanContext)
                                        { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }|]
                                AnimatedModelAsset { animatedModel with Surfaces = surfaces }
                            | None -> renderAsset
                    KeyValuePair (assetName, (lastWriteTime, asset, renderAsset))|]

            // insert assets into package
            for assetEntry in Seq.append assetsUpdated assetsLoaded do
                let assetName = assetEntry.Key
                let (lastWriteTime, asset, renderAsset) = assetEntry.Value
                renderPackage.Assets[assetName] <- (lastWriteTime, asset, renderAsset)

#if DEBUG
            // warn about non-embedded textures that models refer to but that aren't assets of the package
            let assetFilePaths = HashSet (Seq.map (fun (_, asset : Asset, _) -> asset.FilePath) renderPackage.Assets.Values, StringComparer.Ordinal)
            for textureFilePath in renderPackage.PackageState.TextureClient.Textures.Keys do
                if not (textureFilePath.Contains '*') && not (assetFilePaths.Contains textureFilePath) then
                    Log.warnOnce ("Texture '" + textureFilePath + "' is used by a model in package '" + packageName + "' but is not a Render3d asset of that package, so it will not be reloaded or freed.")
#endif

        // handle error cases
        | Left failedAssetNames ->
            Log.infoOnce ("Render package load failed due to unloadable assets '" + failedAssetNames + "' for package '" + packageName + "'.")

    static member private tryGetRenderAsset (assetTag : AssetTag) renderer =
        let mutable assetInfo = Unchecked.defaultof<DateTimeOffset * Asset * RenderAsset> // OPTIMIZATION: seems like TryGetValue allocates here if we use the tupling idiom (this may only be the case in Debug builds tho).
        if  renderer.RenderAssetCached.CachedAssetTagOpt :> obj |> notNull &&
            assetTag = renderer.RenderAssetCached.CachedAssetTagOpt then
            renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag // NOTE: this isn't redundant because we want to trigger refEq early-out.
            ValueSome renderer.RenderAssetCached.CachedRenderAsset
        elif
            renderer.RenderPackageCachedOpt :> obj |> notNull &&
            renderer.RenderPackageCachedOpt.CachedPackageName = assetTag.PackageName then
            let assets = renderer.RenderPackageCachedOpt.CachedPackageAssets
            if assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                let asset = Triple.thd assetInfo
                renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                renderer.RenderAssetCached.CachedRenderAsset <- asset
                ValueSome asset
            else VulkanRenderer3d.handleRenderAssetUnavailable assetTag renderer
        else
            match Dictionary.tryFind assetTag.PackageName renderer.RenderPackages with
            | Some package ->
                renderer.RenderPackageCachedOpt <- { CachedPackageName = assetTag.PackageName; CachedPackageAssets = package.Assets }
                if package.Assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                    let asset = Triple.thd assetInfo
                    renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                    renderer.RenderAssetCached.CachedRenderAsset <- asset
                    ValueSome asset
                else VulkanRenderer3d.handleRenderAssetUnavailable assetTag renderer
            | None ->
                Log.infoOnce ("Loading Render3d package '" + assetTag.PackageName + "' for asset '" + assetTag.AssetName + "' on the fly.")
                VulkanRenderer3d.tryLoadRenderPackage assetTag.PackageName renderer
                match renderer.RenderPackages.TryGetValue assetTag.PackageName with
                | (true, package) ->
                    renderer.RenderPackageCachedOpt <- { CachedPackageName = assetTag.PackageName; CachedPackageAssets = package.Assets }
                    if package.Assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                        let asset = Triple.thd assetInfo
                        renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                        renderer.RenderAssetCached.CachedRenderAsset <- asset
                        ValueSome asset
                    else VulkanRenderer3d.handleRenderAssetUnavailable assetTag renderer
                | (false, _) -> ValueNone

    static member private tryGetFilePath (assetTag : AssetTag) renderer =
        match VulkanRenderer3d.tryGetRenderAsset assetTag renderer with
        | ValueSome _ ->
            match renderer.RenderPackages.TryGetValue assetTag.PackageName with
            | (true, package) ->
                match package.Assets.TryGetValue assetTag.AssetName with
                | (true, (_, asset, _)) -> Some asset.FilePath
                | (false, _) -> None
            | (false, _) -> None
        | ValueNone -> None

    static member private tryGetTextureData minimal (assetTag : Image AssetTag) renderer =
        match VulkanRenderer3d.tryGetFilePath assetTag renderer with
        | Some filePath ->
            match TextureData.tryCreate minimal filePath with
            | Some textureData ->
                let metadata = textureData.Metadata
                let (compressed, bytes) = textureData.Bytes
                TextureData.destroy textureData
                Some (metadata, compressed, bytes)
            | None -> None
        | None -> None

    static member private tryGetHeightMapResolution heightMap renderer =
        match heightMap with
        | ImageHeightMap image ->
            match VulkanRenderer3d.tryGetRenderAsset image renderer with
            | ValueSome renderAsset ->
                match renderAsset with
                | TextureAsset texture ->
                    let metadata = texture.TextureMetadata
                    Some (metadata.TextureWidth, metadata.TextureHeight)
                | _ -> None
            | ValueNone -> None
        | RawHeightMap map -> Some (map.Resolution.X, map.Resolution.Y)

    static member private tryCreateUserDefinedPipeline (descriptor : UserDefinedPipeline3dDescriptor) renderer =

        let (depth, albedoPlus, material, normalPlus, subdermalPlus, scatterPlus, clearCoatPlus, userDefinedBuffer, depthBuffer) =
            renderer.EyePassAttachments.PhysicallyBasedPassAttachments.GeometryAttachments

        let (blends, cullModes) =
            match descriptor.Pipeline3dType with
            | DeferredStaticPipeline | DeferredStaticClippedPipeline | DeferredAnimatedPipeline | FoliagePipeline ->
                ([|VulkanUnblended|], [|CullNone; CullBack; CullFront|])
            | ForwardStaticPipeline | ForwardAnimatedPipeline | WaterPipeline ->
                ([|VulkanUnblended; VulkanTransparent; VulkanAdditive; VulkanSummation; VulkanOverwrite|], [|CullNone; CullBack; CullFront|])
            | TerrainPipeline ->
                ([|VulkanUnblended|], [|CullBack|])

        let (colorAttachmentFormats, depthAttachmentFormat) =
            match descriptor.Pipeline3dType with
            | DeferredStaticPipeline | DeferredStaticClippedPipeline | DeferredAnimatedPipeline | FoliagePipeline | TerrainPipeline ->
                let deferredColorAttachmentFormats =
                    [|depth.ImageFormat; albedoPlus.ImageFormat; material.ImageFormat; normalPlus.ImageFormat; subdermalPlus.ImageFormat; scatterPlus.ImageFormat; clearCoatPlus.ImageFormat; userDefinedBuffer.ImageFormat|]
                (deferredColorAttachmentFormats, depthBuffer.ImageFormat)
            | ForwardStaticPipeline | ForwardAnimatedPipeline | WaterPipeline ->
                let composition = renderer.EyePassAttachments.PhysicallyBasedPassAttachments.CompositionAttachment
                ([|depth.ImageFormat; composition.ImageFormat|], depthBuffer.ImageFormat)

        let (lightMapsMax, lightsMax, vertexBindings) =
            match descriptor.Pipeline3dType with
            | DeferredStaticPipeline | DeferredStaticClippedPipeline | FoliagePipeline ->
                (Constants.Render.LightMapsMaxDeferred, Constants.Render.LightsMaxDeferred, PhysicallyBased.StaticVertices)
            | DeferredAnimatedPipeline ->
                (Constants.Render.LightMapsMaxDeferred, Constants.Render.LightsMaxDeferred, PhysicallyBased.AnimatedVertices)
            | ForwardStaticPipeline ->
                (Constants.Render.LightMapsMaxForward, Constants.Render.LightsMaxForward, PhysicallyBased.StaticVertices)
            | ForwardAnimatedPipeline ->
                (Constants.Render.LightMapsMaxForward, Constants.Render.LightsMaxForward, PhysicallyBased.AnimatedVertices)
            | TerrainPipeline ->
                (Constants.Render.LightMapsMaxDeferred, Constants.Render.LightsMaxDeferred, PhysicallyBased.TerrainVertices)
            | WaterPipeline ->
                (Constants.Render.LightMapsMaxWater, Constants.Render.LightsMaxWater, PhysicallyBased.StaticVertices)

        match descriptor.Pipeline3dType with
        | DeferredStaticPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | DeferredStaticClippedPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | DeferredAnimatedPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | FoliagePipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedFoliagePipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | ForwardStaticPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedForwardStaticPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | ForwardAnimatedPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedForwardAnimatedPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | TerrainPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedTerrainPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedTerrainPipeline descriptor.ShaderPath colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedDeferredTerrainPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline
        | WaterPipeline ->
            let pipelines = renderer.PhysicallyBasedPipelines.UserDefinedWaterPipelines
            let pipeline = PhysicallyBased.createPhysicallyBasedPipeline lightMapsMax lightsMax descriptor.ShaderPath blends cullModes vertexBindings colorAttachmentFormats depthAttachmentFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, pipeline) ->                
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                PhysicallyBased.destroyPhysicallyBasedPipeline pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline

    static member private tryCreateUserDefinedImage (resolution : Vector2i) (pixels : byte array) (assetTag : Image AssetTag) renderer =

        // ensure target package is loaded if possible
        if not (renderer.RenderPackages.ContainsKey assetTag.PackageName) then
            VulkanRenderer3d.tryLoadRenderPackage assetTag.PackageName renderer

        // determine if target asset can be created
        let canCreateUserDefinedImage =
            match renderer.RenderPackages.TryGetValue assetTag.PackageName with
            | (true, package) -> not (package.Assets.ContainsKey assetTag.AssetName)
            | (false, _) -> true

        // ensure the user can create the image
        if canCreateUserDefinedImage then

            // create mipmapped texture
            let metadata = TextureMetadata.make resolution.X resolution.Y
            let textureInternal = TextureInternal.createFromData (string assetTag) true Uncompressed (TextureDataDotNet (metadata, pixels)) RenderThread renderer.VulkanContext
            let texture = EagerTexture textureInternal

            // assign texture as appropriate render package asset
            let asset = Asset.make assetTag "" [] (Set.singleton Constants.Associations.Render3d)
            match renderer.RenderPackages.TryGetValue assetTag.PackageName with
            | (true, package) -> package.Assets[assetTag.AssetName] <- (DateTimeOffset.MinValue.DateTime, asset, TextureAsset texture)
            | (false, _) ->
                let assetClient =
                    AssetClient
                        (TextureClient (Some renderer.LazyTextureQueues),
                         CubeMapClient (),
                         PhysicallyBasedSceneClient ())
                let package = { Assets = Dictionary.singleton StringComparer.Ordinal assetTag.AssetName (DateTimeOffset.MinValue.DateTime, asset, TextureAsset texture); PackageState = assetClient }
                renderer.RenderPackages[assetTag.PackageName] <- package

        // attempted to replace a loaded asset
        else Log.info ("Cannot replace a loaded asset '" + scstring assetTag + "' with a user-created image.")

    static member private tryDestroyUserDefinedImage (assetTag : Image AssetTag) renderer =

        // free any existing user-created image, tossing its texture so that frames still in flight can finish with it
        match renderer.RenderPackages.TryGetValue assetTag.PackageName with
        | (true, package) ->
            match package.Assets.TryGetValue assetTag.AssetName with
            | (true, (_, asset, TextureAsset texture)) when String.IsNullOrEmpty asset.FilePath ->
                VulkanRenderer3d.invalidateCaches renderer
                ResourceDumpster<_>.toss texture renderer.TextureDumpster
                package.Assets.Remove assetTag.AssetName |> ignore<bool>
            | (_, _) -> ()
        | (false, _) -> ()

    static member private tryCreateUserDefinedStaticModel surfaceDescriptors bounds (assetTag : StaticModel AssetTag) renderer =

        // ensure target package is loaded if possible
        if not (renderer.RenderPackages.ContainsKey assetTag.PackageName) then
            VulkanRenderer3d.tryLoadRenderPackage assetTag.PackageName renderer

        // determine if target asset can be created
        let canCreateUserDefinedStaticModel =
            match renderer.RenderPackages.TryGetValue assetTag.PackageName with
            | (true, package) -> not (package.Assets.ContainsKey assetTag.AssetName)
            | (false, _) -> true

        // ensure the user can create the static model
        if canCreateUserDefinedStaticModel then

            // create surfaces
            let surfaces = List ()
            for (surfaceDescriptor : StaticModelSurfaceDescriptor) in surfaceDescriptors do

                // get albedo metadata and texture
                let albedoTexture =
                    match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.AlbedoImage renderer with
                    | ValueSome (TextureAsset texture) -> texture
                    | _ -> renderer.PhysicallyBasedMaterial.AlbedoTexture

                // make material
                let material =
                    { AlbedoTexture = albedoTexture
                      RoughnessTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.RoughnessImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.RoughnessTexture
                      MetallicTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.MetallicImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.MetallicTexture
                      AmbientOcclusionTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.AmbientOcclusionImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.AmbientOcclusionTexture
                      EmissionTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.EmissionImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.EmissionTexture
                      NormalTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.NormalImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.NormalTexture
                      SubdermalTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.SubdermalImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.SubdermalTexture
                      FinenessTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.FinenessImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.FinenessTexture
                      ScatterTexture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.ScatterImage renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.ScatterTexture
                      SharedImage0Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.SharedImage0 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.SharedImage0Texture
                      SharedImage1Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.SharedImage1 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.SharedImage1Texture
                      SharedImage2Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.SharedImage2 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.SharedImage2Texture
                      UserDefinedImage0Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.UserDefinedImage0 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage0Texture
                      UserDefinedImage1Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.UserDefinedImage1 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage1Texture
                      UserDefinedImage2Texture = match VulkanRenderer3d.tryGetRenderAsset surfaceDescriptor.UserDefinedImage2 renderer with ValueSome (TextureAsset texture) -> texture | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage2Texture
                      CullMode = surfaceDescriptor.CullMode
                      Clipped = surfaceDescriptor.Clipped
                      DepthTest = surfaceDescriptor.DepthTest
                      DepthWrite = surfaceDescriptor.DepthWrite
                      Blend = surfaceDescriptor.Blend
                      PipelineName = surfaceDescriptor.PipelineName
                      Names = "" }

                // make material properties
                let properties =
                    { Albedo = surfaceDescriptor.MaterialProperties.Albedo
                      Roughness = surfaceDescriptor.MaterialProperties.Roughness
                      Metallic = surfaceDescriptor.MaterialProperties.Metallic
                      AmbientOcclusion = surfaceDescriptor.MaterialProperties.AmbientOcclusion
                      Emission = surfaceDescriptor.MaterialProperties.Emission
                      IgnoreLightMaps = surfaceDescriptor.MaterialProperties.IgnoreLightMaps
                      Anisotropy = surfaceDescriptor.MaterialProperties.Anisotropy
                      OpaqueDistance = surfaceDescriptor.MaterialProperties.OpaqueDistance
                      FinenessOffset = surfaceDescriptor.MaterialProperties.FinenessOffset
                      ScatterType = surfaceDescriptor.MaterialProperties.ScatterType
                      SpecularScalar = surfaceDescriptor.MaterialProperties.SpecularScalar
                      SubsurfaceCutoff = surfaceDescriptor.MaterialProperties.SubsurfaceCutoff
                      SubsurfaceCutoffMargin = surfaceDescriptor.MaterialProperties.SubsurfaceCutoffMargin
                      RefractiveIndex = surfaceDescriptor.MaterialProperties.RefractiveIndex
                      SharedSetting0 = surfaceDescriptor.MaterialProperties.SharedSetting0
                      SharedSetting1 = surfaceDescriptor.MaterialProperties.SharedSetting1
                      SharedSetting2 = surfaceDescriptor.MaterialProperties.SharedSetting2
                      SharedSetting3 = surfaceDescriptor.MaterialProperties.SharedSetting3
                      SharedSetting4 = surfaceDescriptor.MaterialProperties.SharedSetting4
                      SharedSetting5 = surfaceDescriptor.MaterialProperties.SharedSetting5
                      SharedSetting6 = surfaceDescriptor.MaterialProperties.SharedSetting6
                      SharedSetting7 = surfaceDescriptor.MaterialProperties.SharedSetting7
                      UserDefinedSetting0 = surfaceDescriptor.MaterialProperties.UserDefinedSetting0
                      UserDefinedSetting1 = surfaceDescriptor.MaterialProperties.UserDefinedSetting1
                      UserDefinedSetting2 = surfaceDescriptor.MaterialProperties.UserDefinedSetting2
                      UserDefinedSetting3 = surfaceDescriptor.MaterialProperties.UserDefinedSetting3
                      UserDefinedSetting4 = surfaceDescriptor.MaterialProperties.UserDefinedSetting4
                      UserDefinedSetting5 = surfaceDescriptor.MaterialProperties.UserDefinedSetting5
                      UserDefinedSetting6 = surfaceDescriptor.MaterialProperties.UserDefinedSetting6
                      UserDefinedSetting7 = surfaceDescriptor.MaterialProperties.UserDefinedSetting7 }

                // create vertex data, truncating it when required
                let vertexCount = surfaceDescriptor.Positions.Length
                let elementCount = vertexCount * PhysicallyBased.StaticVertexFieldCount
                if  renderer.UserDefinedStaticModelFields.Length < elementCount then
                    renderer.UserDefinedStaticModelFields <- Array.zeroCreate elementCount // TODO: grow this by power of two.
                let vertexData = renderer.UserDefinedStaticModelFields.AsMemory (0, elementCount)
                let mutable i = 0
                try
                    let vertexData = vertexData.Span
                    while i < vertexCount do
                        let u = i * PhysicallyBased.StaticVertexFieldCount
                        vertexData[u] <- surfaceDescriptor.Positions[i].X
                        vertexData[u+1] <- surfaceDescriptor.Positions[i].Y
                        vertexData[u+2] <- surfaceDescriptor.Positions[i].Z
                        vertexData[u+3] <- surfaceDescriptor.TexCoordses[i].X
                        vertexData[u+4] <- surfaceDescriptor.TexCoordses[i].Y
                        vertexData[u+5] <- surfaceDescriptor.TexCoordses2[i].X
                        vertexData[u+6] <- surfaceDescriptor.TexCoordses2[i].Y
                        vertexData[u+7] <- surfaceDescriptor.TexCoordses3[i].X
                        vertexData[u+8] <- surfaceDescriptor.TexCoordses3[i].Y
                        vertexData[u+9] <- surfaceDescriptor.Normals[i].X
                        vertexData[u+10] <- surfaceDescriptor.Normals[i].Y
                        vertexData[u+11] <- surfaceDescriptor.Normals[i].Z
                        vertexData[u+12] <- surfaceDescriptor.Tangents[i].X
                        vertexData[u+13] <- surfaceDescriptor.Tangents[i].Y
                        vertexData[u+14] <- surfaceDescriptor.Tangents[i].Z
                        vertexData[u+15] <- surfaceDescriptor.Tangents[i].W
                        vertexData[u+16] <- surfaceDescriptor.Colors[i].R
                        vertexData[u+17] <- surfaceDescriptor.Colors[i].G
                        vertexData[u+18] <- surfaceDescriptor.Colors[i].B
                        vertexData[u+19] <- surfaceDescriptor.Colors[i].A
                        i <- inc i
                with :? IndexOutOfRangeException ->
                    Log.info "Vertex data truncated due to an unequal count among surface descriptor Positions, TexCoordses, and Normals."

                // create index data
                let indexData = surfaceDescriptor.Indices.AsMemory ()

                // create geometry
                // TODO: consider letting user specify primitive drawing type.
                let geometry = PhysicallyBased.createPhysicallyBasedStaticGeometry VkPrimitiveTopology.TriangleList vertexData indexData surfaceDescriptor.Bounds (Some renderer.VulkanContext)

                // create surface
                let surface = PhysicallyBasedSurface.make Array.empty surfaceDescriptor.ModelMatrix surfaceDescriptor.Bounds material properties -1 Assimp.Node.Empty geometry
                surfaces.Add surface

            // create user-defined static model
            let surfaces = Seq.toArray surfaces
            let hierarchy = TreeNode (Array.map PhysicallyBasedSurface surfaces)
            let model =
                { Animated = false
                  Bounds = bounds
                  LightProbes = [||]
                  Lights = [||]
                  Surfaces = surfaces
                  SceneOpt = None
                  PhysicallyBasedHierarchy = hierarchy }

            // assign model as appropriate render package asset
            match renderer.RenderPackages.TryGetValue assetTag.PackageName with
            | (true, package) ->
                let asset = Asset.make assetTag "" [] (Set.singleton Constants.Associations.Render3d)
                package.Assets[assetTag.AssetName] <- (DateTimeOffset.MinValue.DateTime, asset, StaticModelAsset (true, model))
            | (false, _) ->
                let assetClient =
                    AssetClient
                        (TextureClient (Some renderer.LazyTextureQueues),
                         CubeMapClient (),
                         PhysicallyBasedSceneClient ())
                let asset = Asset.make assetTag "" [] (Set.singleton Constants.Associations.Render3d)
                let package = { Assets = Dictionary.singleton StringComparer.Ordinal assetTag.AssetName (DateTimeOffset.MinValue.DateTime, asset, StaticModelAsset (true, model)); PackageState = assetClient }
                renderer.RenderPackages[assetTag.PackageName] <- package

        // attempted to replace a loaded asset
        else Log.info ("Cannot replace a loaded asset '" + scstring assetTag + "' with a user-created static model.")

    static member private tryDestroyUserDefinedStaticModel assetTag renderer =

        // ensure target package is loaded if possible
        if not (renderer.RenderPackages.ContainsKey assetTag.PackageName) then
            VulkanRenderer3d.tryLoadRenderPackage assetTag.PackageName renderer

        // free any existing user-created static model, also determining if target asset can be user-created
        match renderer.RenderPackages.TryGetValue assetTag.PackageName with
        | (true, package) ->
            match package.Assets.TryGetValue assetTag.AssetName with
            | (true, (_, asset, renderAsset)) ->
                match renderAsset with
                | StaticModelAsset (userDefined, _) when userDefined ->
                    VulkanRenderer3d.freeRenderAsset package.PackageState asset renderAsset renderer
                    package.Assets.Remove assetTag.AssetName |> ignore<bool>
                | _ -> ()
            | (false, _) -> ()
        | (false, _) -> ()

    static member private getRenderTasks renderPass renderer =
        renderer.RenderPassesUtilized.Add renderPass |> ignore<bool>
        let mutable renderTasks = Unchecked.defaultof<RenderTasks> // OPTIMIZATION: seems like TryGetValue allocates here if we use the tupling idiom (this may only be the case in Debug builds tho).
        if renderer.RenderPasses.TryGetValue (renderPass, &renderTasks)
        then renderTasks
        else
            let displacedPasses =
                [for entry in renderer.RenderPasses do
                    if RenderPass.displaces renderPass entry.Key then
                        entry]
            let mutable insertionIndex = renderer.RenderPasses.Count
            for displacedPass in displacedPasses do
                let displacedIndex = renderer.RenderPasses.IndexOf displacedPass.Key
                renderer.RenderPasses.RemoveAt displacedIndex
                insertionIndex <- min insertionIndex displacedIndex
            let renderTasks =
                match displacedPasses with
                | head :: _ ->
                    let recycledTasks = head.Value
                    RenderTasks.clear true recycledTasks
                    recycledTasks
                | _ -> RenderTasks.make ()

            // insert render pass, taking its displaced pass's position if any
            let insertionIndex = min insertionIndex renderer.RenderPasses.Count
            renderer.RenderPasses.Insert (insertionIndex, renderPass, renderTasks)
            renderTasks

    static member private getLastSkyBoxOpt renderPass renderer =
        // NOTE: the sky is global, so a pass without a sky box of its own, such as a light map's that renders only
        // static entities, takes the normal pass's.
        let renderTasks = VulkanRenderer3d.getRenderTasks renderPass renderer
        let skyBoxOpt =
            match Seq.tryLast renderTasks.SkyBoxes with
            | Some _ as skyBoxOpt -> skyBoxOpt
            | None -> Seq.tryLast (VulkanRenderer3d.getRenderTasks NormalPass renderer).SkyBoxes
        match skyBoxOpt with
        | Some (lightAmbientColor, lightAmbientBrightness, cubeMapColor, cubeMapBrightness, cubeMapAsset) when renderer.RendererConfig.SkyBoxEnabled ->
            match VulkanRenderer3d.tryGetRenderAsset cubeMapAsset renderer with
            | ValueSome asset ->
                match asset with
                | CubeMapAsset (_, cubeMap, cubeMapIrradianceAndEnvironmentMapOptRef) ->
                    let cubeMapOpt = Some (cubeMapColor, cubeMapBrightness, cubeMap, cubeMapIrradianceAndEnvironmentMapOptRef)
                    (lightAmbientColor, lightAmbientBrightness, cubeMapOpt)
                | _ ->
                    Log.infoOnce "Could not utilize sky box due to mismatched cube map asset."
                    (lightAmbientColor, lightAmbientBrightness, None)
            | ValueNone ->
                Log.infoOnce "Could not utilize sky box due to non-existent cube map asset."
                (lightAmbientColor, lightAmbientBrightness, None)
        | Some _ | None -> (Color.White, 1.0f, None)

    static member private getLastAtmosphereOpt renderPass renderer =
        // NOTE: the sky is global, so a pass without an atmosphere of its own, such as a light map's that renders only
        // static entities, takes the normal pass's.
        if renderer.RendererConfig.SkyBoxEnabled then
            let renderTasks = VulkanRenderer3d.getRenderTasks renderPass renderer
            match Seq.tryLast renderTasks.Atmospheres with
            | Some _ as atmosphereOpt -> atmosphereOpt
            | None -> Seq.tryLast (VulkanRenderer3d.getRenderTasks NormalPass renderer).Atmospheres
        else None

    static member private beginTiming name enabled (renderer : VulkanRenderer3d) =
        if enabled then VulkanContext.beginTiming name renderer.VulkanContext

    static member private endTiming enabled (renderer : VulkanRenderer3d) =
        if enabled then VulkanContext.endTiming renderer.VulkanContext

    static member private makeAtmosphereStruct (atmosphere : RenderAtmosphere) (lightningOpt : RenderLightning option) (distanceFogColor : Color) (distanceFogParams : Vector4) (foggingHeight : Vector4) =
        let (lightningPosition, lightningBrightness, lightningColor) =
            match lightningOpt with
            | Some lightning ->
                // place the strike's top in the atmosphere's kilometers, its height as an altitude above the planet
                let top = lightning.LightningTop
                let altitude = atmosphere.AtmosphereProperties.GroundAltitude + top.Y - atmosphere.GroundHeight
                ((v3 top.X altitude top.Z) * 0.001f, lightning.LightningBrightness, lightning.LightningColor.V3)
            | None -> (v3Zero, 0.0f, v3Zero)
        let properties = atmosphere.AtmosphereProperties
        AtmosphereStruct
            (sunDirection = atmosphere.SunDirection,
             sunColor = atmosphere.SunColor.V3,
             sunBrightness = atmosphere.SunBrightness,
             sunAngularRadius = atmosphere.SunAngularRadius,
             moonDirection = atmosphere.MoonDirection,
             moonBrightness = atmosphere.MoonBrightness,
             moonAngularRadius = atmosphere.MoonAngularRadius,
             skyBrightness = properties.SkyBrightness,
             starBrightness = properties.StarBrightness,
             starDensity = properties.StarDensity,
             starRotation = atmosphere.StarRotation,
             planetRadius = properties.PlanetRadius * 0.001f,
             atmosphereRadius = (properties.PlanetRadius + properties.AtmosphereHeight) * 0.001f,
             groundVisible = (if properties.GroundVisible then 1 else 0),
             groundAltitude = properties.GroundAltitude * 0.001f,
             groundAlbedo = properties.GroundAlbedo.V3,
             groundHeight = atmosphere.GroundHeight,
             rayleighScattering = properties.RayleighScatteringPerKm,
             rayleighScaleHeight = properties.RayleighScaleHeight * 0.001f,
             mieScattering = properties.MieScatteringPerKm,
             mieAbsorption = properties.MieAbsorptionPerKm,
             mieScaleHeight = properties.MieScaleHeight * 0.001f,
             mieAsymmetry = properties.MieAsymmetry,
             ozoneAbsorption = properties.OzoneAbsorptionPerKm,
             ozoneCenterAltitude = properties.OzoneCenterAltitude * 0.001f,
             ozoneWidth = properties.OzoneWidth * 0.001f,
             aerialPerspectiveDistanceScalar = properties.AerialPerspectiveDistanceScalar,
             cloudsEnabled = (if properties.CloudsEnabled then 1 else 0),
             cloudAmbientBrightness = properties.CloudAmbientBrightness,
             cloudGroundBounceBrightness = properties.CloudGroundBounceBrightness,
             cloudCoverage = atmosphere.CloudCoverage,
             cloudDiffusion = properties.CloudDiffusion,
             cloudDensity = properties.CloudDensity * 1000.0f,
             cloudScale = max properties.CloudScale 10.0f * 0.001f,
             cloudBottom = properties.CloudAltitudeBottom * 0.001f,
             cloudTop = max properties.CloudAltitudeTop (properties.CloudAltitudeBottom + 10.0f) * 0.001f,
             cloudOffset = atmosphere.CloudOffset * 0.001f, // to kilometers
             lightningPosition = lightningPosition,
             lightningColor = lightningColor,
             lightningBrightness = lightningBrightness,
             distanceFogColor = Vector4 (distanceFogColor.R, distanceFogColor.G, distanceFogColor.B, distanceFogColor.A),
             distanceFogParams = distanceFogParams,
             foggingHeight = foggingHeight)

    static member private createPhysicallyBasedTerrainNormals (resolution : Vector2i) (positionsAndTexCoordses : struct (Vector3 * Vector2) array) =
        [|for y in 0 .. dec resolution.Y do
            for x in 0 .. dec resolution.X do
                if x > 0 && y > 0 && x < dec resolution.X && y < dec resolution.Y then
                    let v  = fst' positionsAndTexCoordses[resolution.X * y + x]
                    let n  = fst' positionsAndTexCoordses[resolution.X * dec y + x]
                    let ne = fst' positionsAndTexCoordses[resolution.X * dec y + inc x]
                    let e  = fst' positionsAndTexCoordses[resolution.X * y + inc x]
                    let s  = fst' positionsAndTexCoordses[resolution.X * inc y + x]
                    let sw = fst' positionsAndTexCoordses[resolution.X * inc y + dec x]
                    let w  = fst' positionsAndTexCoordses[resolution.X * y + dec x]
                    let normalSum =
                        Vector3.Cross (ne - v, n - v) +
                        Vector3.Cross (e - v,  ne - v) +
                        Vector3.Cross (s - v,  e - v) +
                        Vector3.Cross (sw - v, s - v) +
                        Vector3.Cross (w - v,  sw - v) +
                        Vector3.Cross (n - v,  w - v)
                    let normal = normalSum.Normalized
                    normal
                else v3Up|]

    static member private tryCreatePhysicallyBasedTerrainGeometryData (geometryDescriptor : TerrainGeometryDescriptor) (heightMapMetadata : HeightMapMetadata) renderer =

        // compute normals
        let resolution = heightMapMetadata.Resolution
        let positionsAndTexCoordses = heightMapMetadata.PositionsAndTexCoordses
        let normalsOpt =
            match geometryDescriptor.NormalImageOpt with
            | Some normalImage ->
                match VulkanRenderer3d.tryGetTextureData false normalImage renderer with
                | Some (metadata, compressed, bytes) ->
                    if metadata.TextureWidth * metadata.TextureHeight = positionsAndTexCoordses.Length then
                        if not compressed then
                            let scalar = 1.0f / single Byte.MaxValue
                            Array.init positionsAndTexCoordses.Length (fun i ->
                                let span = bytes.Span
                                let color = v3 (single span[i * 4 + 2]) (single span[i * 4 + 1]) (single span[i * 4]) * scalar
                                let tangent = (color * 2.0f - v3One).Normalized
                                let normal = v3 tangent.X tangent.Z -tangent.Y
                                normal)
                            |> Some
                        else Log.info "Block-compressed images not supported for terrain normal images."; None
                    else Log.info "Normal image resolution does not match terrain resolution."; None
                | None -> Some (VulkanRenderer3d.createPhysicallyBasedTerrainNormals resolution positionsAndTexCoordses)
            | None -> Some (VulkanRenderer3d.createPhysicallyBasedTerrainNormals resolution positionsAndTexCoordses)

        // compute tint
        let tintOpt =
            match geometryDescriptor.TintImageOpt with
            | Some tintImage ->
                match VulkanRenderer3d.tryGetTextureData false tintImage renderer with
                | Some (metadata, compressed, bytes) ->
                    if metadata.TextureWidth * metadata.TextureHeight = positionsAndTexCoordses.Length then
                        if not compressed then
                            let scalar = 1.0f / single Byte.MaxValue
                            Array.init positionsAndTexCoordses.Length (fun i ->
                                let span = bytes.Span
                                v3 (single span[i * 4 + 2]) (single span[i * 4 + 1]) (single span[i * 4]) * scalar)
                            |> Some
                        else Log.info "Block-compressed images not supported for terrain tint images."; None
                    else Log.info "Tint image resolution does not match terrain resolution."; None
                | None -> Some (Array.init positionsAndTexCoordses.Length (fun _ -> v3One))
            | _ -> Some (Array.init positionsAndTexCoordses.Length (fun _ -> v3One))

        // compute blendses, logging if more than the safe number of terrain layers is utilized
        // NOTE: there are 8 blends, each of which we account for regardless of TerrainLayersMax.
        let blendses = Array2D.zeroCreate<single> positionsAndTexCoordses.Length 8
        match geometryDescriptor.Material with
        | BlendMaterial blendMaterial ->
            if blendMaterial.TerrainLayers.Length > Constants.Render.TerrainLayersMax then
                Log.infoOnce
                    ("Terrain has more than " +
                     string Constants.Render.TerrainLayersMax +
                     " layers which references more than the number of supported fragment shader textures.")
            match blendMaterial.BlendMap with
            | RgbaMap rgbaMap ->
                match VulkanRenderer3d.tryGetTextureData false rgbaMap renderer with
                | Some (metadata, compressed, bytes) ->
                    if metadata.TextureWidth * metadata.TextureHeight = positionsAndTexCoordses.Length then
                        if not compressed then
                            let span = bytes.Span
                            let scalar = 1.0f / single Byte.MaxValue
                            for i in 0 .. dec positionsAndTexCoordses.Length do
                                // ARGB reverse byte order, from Drawing.Bitmap (windows).
                                // TODO: confirm it is the same for SDL (linux).
                                blendses[i, 0] <- single span[i * 4 + 2] * scalar
                                blendses[i, 1] <- single span[i * 4 + 1] * scalar
                                blendses[i, 2] <- single span[i * 4 + 0] * scalar
                                blendses[i, 3] <- single span[i * 4 + 3] * scalar
                        else Log.info "Block-compressed images not supported for terrain blend iamges."
                    else Log.info "Blend image resolution does not match terrain resolution."
                | None -> Log.info ("Could not locate texture data for blend image '" + scstring rgbaMap + "'.")
            | RedsMap reds ->
                let scalar = 1.0f / single Byte.MaxValue
                for i in 0 .. dec (min reds.Length 8) do
                    let red = reds[i]
                    match VulkanRenderer3d.tryGetTextureData false red renderer with
                    | Some (metadata, compressed, bytes) ->
                        if metadata.TextureWidth * metadata.TextureHeight = positionsAndTexCoordses.Length then
                            if not compressed then
                                let span = bytes.Span
                                for j in 0 .. dec positionsAndTexCoordses.Length do
                                    blendses[j, i] <- single span[j * 4 + 2] * scalar
                            else Log.info "Block-compressed images not supported for terrain blend images."
                        else Log.info "Blend image resolution does not match terrain resolution."
                    | None -> Log.info ("Could not locate texture data for blend image '" + scstring red + "'.")
        | FlatMaterial _ ->
            for i in 0 .. dec positionsAndTexCoordses.Length do
                blendses[i,0] <- 1.0f

        // ensure we've got usable input data
        match (normalsOpt, tintOpt) with
        | (Some normals, Some tint) ->
                
            // provide data necessary for creating geometry
            Some (positionsAndTexCoordses, normals, blendses, tint)

        // error
        | (_, _) -> None

    static member private makePhysicallyBasedMaterial (material : Material) (properties : MaterialProperties) renderer =
        let albedoTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.AlbedoImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.AlbedoTexture
        let roughnessTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.RoughnessImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.RoughnessTexture
        let metallicTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.MetallicImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.MetallicTexture
        let ambientOcclusionTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.AmbientOcclusionImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.AmbientOcclusionTexture
        let emissionTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.EmissionImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.EmissionTexture
        let normalTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.NormalImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.NormalTexture
        let subdermalTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.SubdermalImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.SubdermalTexture
        let finenessTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.FinenessImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.FinenessTexture
        let scatterTexture =
            match VulkanRenderer3d.tryGetRenderAsset material.ScatterImage renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.ScatterTexture
        let sharedImage0Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.SharedImage0 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.SharedImage0Texture
        let sharedImage1Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.SharedImage1 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.SharedImage1Texture
        let sharedImage2Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.SharedImage2 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.SharedImage2Texture
        let userDefinedImage0Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.UserDefinedImage0 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage0Texture
        let userDefinedImage1Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.UserDefinedImage1 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage1Texture
        let userDefinedImage2Texture =
            match VulkanRenderer3d.tryGetRenderAsset material.UserDefinedImage2 renderer with
            | ValueSome (TextureAsset texture) -> texture
            | _ -> renderer.PhysicallyBasedMaterial.UserDefinedImage2Texture
        let material : PhysicallyBasedMaterial =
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
              CullMode = material.CullMode
              Clipped = material.Clipped
              DepthTest = material.DepthTest
              DepthWrite = material.DepthWrite
              Blend = material.Blend
              PipelineName = material.PipelineName
              Names = "" }
        let properties : PhysicallyBasedMaterialProperties =
            { Albedo = properties.Albedo
              Roughness = properties.Roughness
              Metallic = properties.Metallic
              AmbientOcclusion = properties.AmbientOcclusion
              Emission = properties.Emission
              IgnoreLightMaps = properties.IgnoreLightMaps
              Anisotropy = properties.Anisotropy
              OpaqueDistance = properties.OpaqueDistance
              FinenessOffset = properties.FinenessOffset
              ScatterType = properties.ScatterType
              SpecularScalar = properties.SpecularScalar
              SubsurfaceCutoff = properties.SubsurfaceCutoff
              SubsurfaceCutoffMargin = properties.SubsurfaceCutoffMargin
              RefractiveIndex = properties.RefractiveIndex
              SharedSetting0 = properties.SharedSetting0
              SharedSetting1 = properties.SharedSetting1
              SharedSetting2 = properties.SharedSetting2
              SharedSetting3 = properties.SharedSetting3
              SharedSetting4 = properties.SharedSetting4
              SharedSetting5 = properties.SharedSetting5
              SharedSetting6 = properties.SharedSetting6
              SharedSetting7 = properties.SharedSetting7
              UserDefinedSetting0 = properties.UserDefinedSetting0
              UserDefinedSetting1 = properties.UserDefinedSetting1
              UserDefinedSetting2 = properties.UserDefinedSetting2
              UserDefinedSetting3 = properties.UserDefinedSetting3
              UserDefinedSetting4 = properties.UserDefinedSetting4
              UserDefinedSetting5 = properties.UserDefinedSetting5
              UserDefinedSetting6 = properties.UserDefinedSetting6
              UserDefinedSetting7 = properties.UserDefinedSetting7 }
        struct (material, properties)

    static member private applyMaterialToSurfaceMaterial (material : Material) (surfaceMaterial : PhysicallyBasedMaterial) renderer =
        let albedoTexture =
            match material.AlbedoImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.AlbedoTexture
            | ValueNone -> surfaceMaterial.AlbedoTexture
        let roughnessTexture =
            match material.RoughnessImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.RoughnessTexture
            | ValueNone -> surfaceMaterial.RoughnessTexture
        let metallicTexture =
            match material.MetallicImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.MetallicTexture
            | ValueNone -> surfaceMaterial.MetallicTexture
        let ambientOcclusionTexture =
            match material.AmbientOcclusionImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.AmbientOcclusionTexture
            | ValueNone -> surfaceMaterial.AmbientOcclusionTexture
        let emissionTexture =
            match material.EmissionImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.EmissionTexture
            | ValueNone -> surfaceMaterial.EmissionTexture
        let normalTexture =
            match material.NormalImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.NormalTexture
            | ValueNone -> surfaceMaterial.NormalTexture
        let finenessTexture =
            match material.FinenessImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.FinenessTexture
            | ValueNone -> surfaceMaterial.FinenessTexture
        let subdermalTexture =
            match material.SubdermalImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.SubdermalTexture
            | ValueNone -> surfaceMaterial.SubdermalTexture
        let scatterTexture =
            match material.ScatterImageOpt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.ScatterTexture
            | ValueNone -> surfaceMaterial.ScatterTexture
        let sharedImage0Texture =
            match material.SharedImage0Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.SharedImage0Texture
            | ValueNone -> surfaceMaterial.SharedImage0Texture
        let sharedImage1Texture =
            match material.SharedImage1Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.SharedImage1Texture
            | ValueNone -> surfaceMaterial.SharedImage1Texture
        let sharedImage2Texture =
            match material.SharedImage2Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.SharedImage2Texture
            | ValueNone -> surfaceMaterial.SharedImage2Texture
        let userDefinedImage0Texture =
            match material.UserDefinedImage0Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.UserDefinedImage0Texture
            | ValueNone -> surfaceMaterial.UserDefinedImage0Texture
        let userDefinedImage1Texture =
            match material.UserDefinedImage1Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.UserDefinedImage1Texture
            | ValueNone -> surfaceMaterial.UserDefinedImage1Texture
        let userDefinedImage2Texture =
            match material.UserDefinedImage2Opt with
            | ValueSome image ->
                match VulkanRenderer3d.tryGetRenderAsset image renderer with
                | ValueSome (TextureAsset texture) -> texture
                | _ -> surfaceMaterial.UserDefinedImage2Texture
            | ValueNone -> surfaceMaterial.UserDefinedImage2Texture
        let cullMode =
            match material.CullModeOpt with
            | ValueSome cullMode -> cullMode
            | ValueNone -> surfaceMaterial.CullMode
        let clipped =
            match material.ClippedOpt with
            | ValueSome clipped -> clipped
            | ValueNone -> surfaceMaterial.Clipped
        let blend =
            match material.BlendOpt with
            | ValueSome blend -> blend
            | ValueNone -> surfaceMaterial.Blend
        let pipelineNameOpt =
            match material.PipelineNameOpt with
            | ValueSome pipelineName -> pipelineName
            | ValueNone -> Constants.Render.PipelineNameDefault
        let surfaceMaterial : PhysicallyBasedMaterial =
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
              DepthTest = material.DepthTest
              DepthWrite = material.DepthWrite
              Blend = blend
              PipelineName = pipelineNameOpt
              Names = "" }
        surfaceMaterial

    static member private applyMaterialToSurface (material : Material) (surface : PhysicallyBasedSurface) renderer =
        if material <> Material.empty then // OPTIMIZATION: apply surface material only if effective.
            let surfaceMaterial = VulkanRenderer3d.applyMaterialToSurfaceMaterial material surface.SurfaceMaterial renderer
            { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }
        else surface

    static member private handleReloadShaders renderer =
        Pipeline.reloadShaders renderer.SkyBoxPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.AtmosphereTransmittancePipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.AtmosphereMultiScatteringPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.AtmosphereCloudsPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.SurfaceDecalPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.PrecipitationPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.SurfaceWeatherPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.LightningPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.Segment3dPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.Triangle3dPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.IrradiancePipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.EnvironmentFilterPipeline.Pipeline renderer.VulkanContext
        PhysicallyBased.reloadPhysicallyBasedShaders renderer.PhysicallyBasedPipelines renderer.VulkanContext
    
    static member private handleLoadRenderPackage hintPackageName renderer =
        VulkanRenderer3d.tryLoadRenderPackage hintPackageName renderer

    static member private handleUnloadRenderPackage hintPackageName renderer =
        VulkanRenderer3d.invalidateCaches renderer
        renderer.StaticShadowTasks.Clear () // kept casters may refer to the unloaded assets
        match Dictionary.tryFind hintPackageName renderer.RenderPackages with
        | Some package ->
            for (_, asset, renderAsset) in package.Assets.Values do
                VulkanRenderer3d.freeRenderAsset package.PackageState asset renderAsset renderer
            let mutable unused = Unchecked.defaultof<_>
            renderer.LazyTextureQueues.Remove (package.PackageState.TextureClient.LazyTextureQueue, &unused) |> ignore<bool>
            renderer.RenderPackages.Remove hintPackageName |> ignore
        | None -> ()

    static member private handleReloadRenderAssets renderer =
        VulkanRenderer3d.invalidateCaches renderer
        for terrainGeometry in renderer.TerrainGeometries.Values do // keyed by asset tags whose maps may have changed
            ResourceDumpster<_>.toss terrainGeometry.Geometry renderer.GeometryDumpster
        renderer.TerrainGeometries.Clear ()
        renderer.StaticShadowTasks.Clear () // kept casters may refer to the reloaded assets
        VulkanRenderer3d.clearRenderPasses false renderer // invalidate render task keys that now contain potentially stale data (but keep light probes for light map tracking)
        VulkanRenderer3d.handleReloadShaders renderer // waits for renders to complete, relevant to all asset reload
        for packageName in renderer.RenderPackages |> Seq.map (fun entry -> entry.Key) |> Array.ofSeq do
            VulkanRenderer3d.tryLoadRenderPackage packageName renderer
    
    static member private sortForwardSurfaces
        eyeCenter
        (surfaces : struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface) List)
        (forwardSurfacesComparer : IComparer<struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface * single * int)>)
        (forwardSurfacesSortBuffer : struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface * single * int) List) =
        for i in 0 .. dec surfaces.Count do
            let struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) = surfaces[i]
            forwardSurfacesSortBuffer.Add struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface, (model.Translation - eyeCenter).MagnitudeSquared, i)
        forwardSurfacesSortBuffer.Sort forwardSurfacesComparer
        forwardSurfacesSortBuffer

    static member private shouldRender frustumInterior frustumExterior renderPass (presence : Presence) (bounds : Box3) =
        match renderPass with
        | LightMapPass (_, _) -> true // TODO: see if we have enough context to cull here.
        | ShadowPass (_, _, _, _, _, _)
        | ObstructionPass (_, _, _, _)
        | ReflectionPass (_, _)
        | NormalPass ->
            let struct (passFrustumInteriorOpt, passFrustumExterior) =
                match renderPass with
                | ShadowPass (_, _, shadowLightType, _, _, shadowFrustum) ->
                    let shadowFrustumInteriorOpt = if LightType.shouldShadowInterior shadowLightType then ValueSome shadowFrustum else ValueNone
                    struct (shadowFrustumInteriorOpt, shadowFrustum)
                | ObstructionPass (_, _, _, obstructionFrustum) -> struct (ValueNone, obstructionFrustum)
                | ReflectionPass (_, reflFrustum) -> struct (ValueNone, reflFrustum)
                | NormalPass | LightMapPass (_, _) -> struct (ValueSome frustumInterior, frustumExterior)
            (presence.IsExterior || presence.IsOmnipresent) && passFrustumExterior.Intersects bounds ||
            match passFrustumInteriorOpt with ValueSome passFrustumInterior -> passFrustumInterior.Intersects bounds | ValueNone -> false

    static member private getSurfaceMorphTargetWeights (morphTargetWeights : single array) (surface : PhysicallyBasedSurface) =
        match surface.PhysicallyBasedGeometry.MorphTargetsOpt with
        | ValueSome morphTargets when morphTargets.TargetCount > 0 -> morphTargetWeights
        | ValueSome _ | ValueNone -> Array.empty

    static member private getPrimitives3d depthTest (primitives : Dictionary<DepthTest, 'p List>) =
        match primitives.TryGetValue depthTest with
        | (true, primitiveList) -> primitiveList
        | (false, _) ->
            let primitiveList = List ()
            primitives.Add (depthTest, primitiveList)
            primitiveList

    static member private getPrimitives3dCount primitiveCount (color : Either<Color, Color array>) =
        match color with
        | Left _ -> primitiveCount
        | Right colors ->
            if colors.Length <> primitiveCount then
                Log.warnOnce "Primitive color array differs in length from its primitives; drawing only as many as both have."
            min primitiveCount colors.Length

    static member private categorizeBillboardSurface
        (eyeCenter : Vector3,
         eyeRotation : Quaternion,
         model : Matrix4x4,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         insetOpt : Box2 voption,
         albedoMetadata : TextureMetadata,
         properties,
         orientUp,
         planar,
         shadowOffset,
         billboardSurface : PhysicallyBasedSurface,
         renderType,
         renderPass,
         renderTasks,
         _ : VulkanRenderer3d) =

        // compute tex coords offset
        let texCoordsOffset =
            match insetOpt with
            | ValueSome inset ->
                let texelWidth = albedoMetadata.TextureTexelWidth
                let texelHeight = albedoMetadata.TextureTexelHeight
                let px = inset.Min.X * texelWidth
                let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                let sx = inset.Size.X * texelWidth
                let sy = -inset.Size.Y * texelHeight
                Box2 (px, py, sx, sy)
            | ValueNone ->
                let px = 0.0f
                let py = 1.0f
                let sx = 1.0f
                let sy = -1.0f
                Box2 (px, py, sx, sy)

        // render as appropriate
        match renderPass with
        | ShadowPass (_, shadowFaceInfoOpt, shadowLightType, _, shadowRotation, _) ->

            // compute the direction toward the light, taking it from a point light's position since each of its
            // cube map faces has its own rotation, and otherwise from the light's rotation (which is exact for
            // directional lights and approximates spot lights by their axis)
            let toLight =
                match (shadowLightType, shadowFaceInfoOpt) with
                | (PointLight _, Some (_, shadowView, _)) ->
                    let toLight = shadowView.Inverted.Translation - model.Translation
                    if toLight.MagnitudeSquared > 0.000001f then toLight.Normalized else shadowRotation.Up
                | (_, _) -> shadowRotation.Up

            // compute billboard rotation to face the light as the camera-view billboard faces the eye, respecting
            // orient up and planarness. NOTE: with a single direction toward the light per billboard, planar and
            // non-planar billboards orient alike.
            let billboardRotation =
                if orientUp then
                    let toLightFlat = toLight.WithY 0.0f
                    if toLightFlat.MagnitudeSquared > 0.000001f then
                        let forward = toLightFlat.Normalized
                        let right = Vector3.Cross (v3Up, forward)
                        (right, v3Up, forward)
                        |> Matrix4x4.CreateRotation
                        |> Matrix4x4.Transpose
                    else m4Identity // light directly above or below, where any yaw casts the same shadow
                else
                    let forward = toLight
                    let upHint = if abs (forward.Dot v3Up) < 0.999f then v3Up else v3Forward
                    let right = (Vector3.Cross (upHint, forward)).Normalized
                    let up = Vector3.Cross (forward, right)
                    (right, up, forward)
                    |> Matrix4x4.CreateRotation
                    |> Matrix4x4.Transpose

            // add render task as appropriate, offsetting away from the light
            let mutable affineRotation = model
            affineRotation.Translation <- v3Zero
            let mutable billboardMatrix = model * billboardRotation
            billboardMatrix.Translation <- model.Translation - toLight * shadowOffset
            let bounds = billboardSurface.PhysicallyBasedGeometry.Bounds.Transform billboardMatrix
            match renderType with
            | DeferredRenderType ->
                let surfaceKey = { Mirrored = billboardMatrix.Mirrored; StaticSurface = billboardSurface }
                if not billboardSurface.SurfaceMaterial.Clipped then
                    let item =
                        match renderTasks.DeferredStatic.TryGetValue billboardSurface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus StaticModelSurfaceKey.comparer []
                            renderTasks.DeferredStatic.Add (billboardSurface.SurfaceMaterial.PipelineName, item)
                            item
                    let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                    if item.TryGetValue (surfaceKey, &renderOps)
                    then renderOps.Add struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                    else item.Add (surfaceKey, List ([struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
                else
                    let item =
                        match renderTasks.DeferredStaticClipped.TryGetValue billboardSurface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus StaticModelSurfaceKey.comparer []
                            renderTasks.DeferredStaticClipped.Add (billboardSurface.SurfaceMaterial.PipelineName, item)
                            item
                    let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                    if item.TryGetValue (surfaceKey, &renderOps)
                    then renderOps.Add struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                    else item.Add (surfaceKey, List ([struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
            | ForwardRenderType (subsort, sort) ->
                renderTasks.Forward.Add struct (subsort, sort, billboardMatrix, castShadow, presence, bounds, texCoordsOffset, properties, Array.empty, ValueNone, billboardSurface)

        | _ ->
            
            // compute billboard rotation based on orient up and planarness
            let billboardRotation =
                if orientUp then

                    // oriented up and planar, like a tree billboard
                    if planar then
                        let up = Vector3.UnitY
                        let camRight = Vector3.Transform (Vector3.UnitX, eyeRotation)
                        let rightFlat = Vector3 (camRight.X, 0.0f, camRight.Z)
                        let right = if rightFlat.LengthSquared () > 0.000001f then Vector3.Normalize rightFlat else Vector3.UnitX
                        let forwardCandidate = Vector3.Cross (right, up)
                        let toCamera = eyeCenter - model.Translation
                        let below = Vector3.Dot (forwardCandidate, toCamera) >= 0.0f
                        let forward = if below then forwardCandidate else Vector3.Cross (up, right)
                        (right, up, forward)
                        |> Matrix4x4.CreateRotation
                        |> Matrix4x4.Transpose

                    // oriented up and not planar, like a character billboard
                    else
                        let eyeFlat = eyeCenter.WithY 0.0f
                        let positionFlat = model.Translation.WithY 0.0f
                        let eyeToPositionFlat = positionFlat - eyeFlat
                        if eyeToPositionFlat.MagnitudeSquared > 0.0f then
                            let forward = eyeToPositionFlat.Normalized
                            let yaw = MathF.Atan2 (forward.X, forward.Z) - MathF.PI
                            Matrix4x4.CreateRotationY yaw
                        else m4Identity

                // not oriented up and planar, like a simple billboard
                elif planar then
                    Matrix4x4.CreateFromQuaternion eyeRotation 

                // not oriented up and not planar, like a sprite
                else
                    let lookat = Matrix4x4.CreateLookAt (eyeCenter, model.Translation, eyeRotation.Up)
                    lookat.Inverted
                    
            // add render task as appropriate
            let mutable affineRotation = model
            affineRotation.Translation <- v3Zero
            let mutable billboardMatrix = model * billboardRotation
            billboardMatrix.Translation <- model.Translation
            let bounds = billboardSurface.PhysicallyBasedGeometry.Bounds.Transform billboardMatrix
            match renderType with
            | DeferredRenderType ->
                let surfaceKey = { Mirrored = billboardMatrix.Mirrored; StaticSurface = billboardSurface }
                if not billboardSurface.SurfaceMaterial.Clipped then
                    let item =
                        match renderTasks.DeferredStatic.TryGetValue billboardSurface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus StaticModelSurfaceKey.comparer []
                            renderTasks.DeferredStatic.Add (billboardSurface.SurfaceMaterial.PipelineName, item)
                            item
                    let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                    if item.TryGetValue (surfaceKey, &renderOps)
                    then renderOps.Add struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                    else item.Add (surfaceKey, List ([struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
                else
                    let item =
                        match renderTasks.DeferredStaticClipped.TryGetValue billboardSurface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus StaticModelSurfaceKey.comparer []
                            renderTasks.DeferredStaticClipped.Add (billboardSurface.SurfaceMaterial.PipelineName, item)
                            item
                    let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                    if item.TryGetValue (surfaceKey, &renderOps)
                    then renderOps.Add struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                    else item.Add (surfaceKey, List ([struct (billboardMatrix, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
            | ForwardRenderType (subsort, sort) ->
                renderTasks.Forward.Add struct (subsort, sort, billboardMatrix, castShadow, presence, bounds, texCoordsOffset, properties, Array.empty, ValueNone, billboardSurface)

    static member private categorizeStaticModelSurface
        (model : Matrix4x4 inref,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         bounds : Box3,
         insetOpt : Box2 voption inref,
         properties : MaterialProperties,
         surface : PhysicallyBasedSurface,
         renderType : RenderType,
         renderPass : RenderPass,
         renderTasksOpt : RenderTasks voption,
         renderer) =

        // compute tex coords offset
        let texCoordsOffset =
            match insetOpt with
            | ValueSome inset ->
                let albedoMetadata = surface.SurfaceMaterial.AlbedoTexture.TextureMetadata
                let texelWidth = albedoMetadata.TextureTexelWidth
                let texelHeight = albedoMetadata.TextureTexelHeight
                let px = inset.Min.X * texelWidth
                let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                let sx = inset.Size.X * texelWidth
                let sy = -inset.Size.Y * texelHeight
                Box2 (px, py, sx, sy)
            | ValueNone -> box2 v2Zero v2Zero

        // decide destination of render tasks
        let renderTasks =
            match renderTasksOpt with
            | ValueSome renderTasks -> renderTasks
            | ValueNone -> VulkanRenderer3d.getRenderTasks renderPass renderer

        // render as appropriate
        match renderType with
        | DeferredRenderType ->
            let surfaceKey = { Mirrored = model.Mirrored; StaticSurface = surface }
            if not surface.SurfaceMaterial.Clipped then
                let item =
                    match renderTasks.DeferredStatic.TryGetValue surface.SurfaceMaterial.PipelineName with
                    | (true, item) -> item
                    | (false, _) ->
                        let item = dictPlus StaticModelSurfaceKey.comparer []
                        renderTasks.DeferredStatic.Add (surface.SurfaceMaterial.PipelineName, item)
                        item
                let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                if item.TryGetValue (surfaceKey, &renderOps)
                then renderOps.Add struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                else item.Add (surfaceKey, List ([struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
            else
                let item =
                    match renderTasks.DeferredStaticClipped.TryGetValue surface.SurfaceMaterial.PipelineName with
                    | (true, item) -> item
                    | (false, _) ->
                        let item = dictPlus StaticModelSurfaceKey.comparer []
                        renderTasks.DeferredStaticClipped.Add (surface.SurfaceMaterial.PipelineName, item)
                        item
                let mutable renderOps = Unchecked.defaultof<_> // OPTIMIZATION: TryGetValue using the auto-pairing syntax of F# allocation when the 'TValue is a struct tuple.
                if item.TryGetValue (surfaceKey, &renderOps)
                then renderOps.Add struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                else item.Add (surfaceKey, List ([struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))
        | ForwardRenderType (subsort, sort) ->
            renderTasks.Forward.Add struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, Array.empty, ValueNone, surface)

    static member private categorizeStaticModelSurfaceByIndex
        (frustumInterior : Frustum,
         frustumExterior : Frustum,
         model : Matrix4x4 inref,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         bounds : Box3,
         insetOpt : Box2 voption inref,
         material : Material,
         properties : MaterialProperties,
         staticModel : StaticModel AssetTag,
         surfaceIndex : int,
         renderType : RenderType,
         renderPass : RenderPass,
         renderer) =
        match VulkanRenderer3d.tryGetRenderAsset staticModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | StaticModelAsset (_, modelAsset) ->
                if surfaceIndex > -1 && surfaceIndex < modelAsset.Surfaces.Length then
                    let surface = modelAsset.Surfaces[surfaceIndex]
                    if VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass presence bounds then
                        let surface = VulkanRenderer3d.applyMaterialToSurface material surface renderer
                        VulkanRenderer3d.categorizeStaticModelSurface (&model, castShadow, static_, presence, bounds, &insetOpt, properties, surface, renderType, renderPass, ValueNone, renderer)
            | _ -> Log.infoOnce ("Cannot render static model surface with a non-static model asset for '" + scstring staticModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render static model surface due to unloadable asset(s) for '" + scstring staticModel + "'.")

    static member private categorizeStaticModelSurfacePreBatch
        (preBatchId : Guid,
         preBatchItems : StaticModelSurfacePreBatchItem array,
         mirrored : bool,
         material : Material,
         staticModel : StaticModel AssetTag,
         surfaceIndex : int,
         renderType : RenderType,
         bounds : Box3,
         frustumInterior : Frustum,
         frustumExterior : Frustum,
         renderPass : RenderPass,
         renderTasks : RenderTasks,
         renderer) =
        match VulkanRenderer3d.tryGetRenderAsset staticModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | StaticModelAsset (_, modelAsset) ->
                if surfaceIndex > -1 && surfaceIndex < modelAsset.Surfaces.Length then
                    let surface = modelAsset.Surfaces[surfaceIndex]
                    match renderType with
                    | DeferredRenderType ->

                        // a pre-batch none of whose items reach the pass is left out so that a shadow with nothing in it
                        // is found empty, its items otherwise culled one by one when drawn
                        let shouldRender =
                            Array.exists (fun (item : StaticModelSurfacePreBatchItem) ->
                                (not renderPass.IsShadowPass || item.CastShadow) &&
                                VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass item.Presence item.Bounds)
                                preBatchItems
                        if shouldRender then
                            let surface = VulkanRenderer3d.applyMaterialToSurface material surface renderer
                            if not surface.SurfaceMaterial.Clipped then
                                let item =
                                    match renderTasks.DeferredStaticPreBatches.TryGetValue surface.SurfaceMaterial.PipelineName with
                                    | (true, item) -> item
                                    | (false, _) ->
                                        let item = dictPlus HashIdentity.Structural []
                                        renderTasks.DeferredStaticPreBatches.Add (surface.SurfaceMaterial.PipelineName, item)
                                        item
                                if item.ContainsKey preBatchId then
                                    Log.warnOnce "Multiple pre-batches with the same PreBatchId may indicate undesired usage. Only the last submitted deferred pre-batch will be rendered."
                                item[preBatchId] <- struct (mirrored, surface, preBatchItems, bounds)
                            else
                                let item =
                                    match renderTasks.DeferredStaticClippedPreBatches.TryGetValue surface.SurfaceMaterial.PipelineName with
                                    | (true, item) -> item
                                    | (false, _) ->
                                        let item = dictPlus HashIdentity.Structural []
                                        renderTasks.DeferredStaticClippedPreBatches.Add (surface.SurfaceMaterial.PipelineName, item)
                                        item
                                if item.ContainsKey preBatchId then
                                    Log.warnOnce "Multiple pre-batches with the same PreBatchId may indicate undesired usage. Only the last submitted deferred pre-batch will be rendered."
                                item[preBatchId] <- struct (mirrored, surface, preBatchItems, bounds)
                    | ForwardRenderType (subsort, sort) ->
                        let surface = VulkanRenderer3d.applyMaterialToSurface material surface renderer
                        for i in 0 .. dec preBatchItems.Length do
                            let item = &preBatchItems[i]
                            let shouldRender =
                                match renderPass with
                                | ShadowPass (_, _, _, _, _, _) -> item.CastShadow
                                | ObstructionPass (_, _, _, _) -> item.CastShadow && item.ShadowObstructs
                                | LightMapPass (_, _) | ReflectionPass (_, _) | NormalPass -> true
                            let shouldRender =
                                shouldRender && VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass item.Presence item.Bounds
                            if shouldRender then
                                renderTasks.Forward.Add struct (subsort, sort, item.ModelMatrix, item.CastShadow, item.Presence, item.Bounds, item.Inset, item.MaterialProperties, Array.empty, ValueNone, surface)
            | _ -> ()
        | ValueNone -> ()

    static member private categorizeFoliagePreBatch
        (preBatch : FoliagePreBatch,
         renderTasks : RenderTasks,
         renderer) =
        match VulkanRenderer3d.tryGetRenderAsset preBatch.StaticModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | StaticModelAsset (_, modelAsset) ->
                if preBatch.SurfaceIndex > -1 && preBatch.SurfaceIndex < modelAsset.Surfaces.Length then
                    let surface = modelAsset.Surfaces[preBatch.SurfaceIndex]
                    let surface = VulkanRenderer3d.applyMaterialToSurface preBatch.Material surface renderer
                    let foliage = renderTasks.DeferredFoliage
                    let item =
                        match foliage.TryGetValue surface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus HashIdentity.Structural []
                            foliage.Add (surface.SurfaceMaterial.PipelineName, item)
                            item
                    if item.ContainsKey preBatch.PreBatchId then
                        Log.warnOnce "Multiple foliage pre-batches with the same PreBatchId may indicate undesired usage. Only the last submitted will be rendered."
                    item[preBatch.PreBatchId] <- struct (surface, preBatch.MaterialPropertiesOverride, preBatch.PreBatchItems, preBatch.Bounds)
                else Log.infoOnce ("Foliage surface index '" + string preBatch.SurfaceIndex + "' out of range for '" + scstring preBatch.StaticModel + "'.")
            | _ -> Log.infoOnce ("Cannot render foliage with a non-static model asset for '" + scstring preBatch.StaticModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render foliage due to unloadable asset(s) for '" + scstring preBatch.StaticModel + "'.")

    static member private categorizeStaticModel
        (frustumInterior : Frustum,
         frustumExterior : Frustum,
         model : Matrix4x4 inref,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         bounds : Box3,
         insetOpt : Box2 voption inref,
         material : Material,
         properties : MaterialProperties,
         staticModel : StaticModel AssetTag,
         renderType : RenderType,
         renderPass : RenderPass,
         renderTasks : RenderTasks,
         renderer) =
        let renderStyle = match renderType with DeferredRenderType -> Deferred | ForwardRenderType (subsort, sort) -> Forward (subsort, sort)
        match VulkanRenderer3d.tryGetRenderAsset staticModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | StaticModelAsset (_, modelAsset) ->
                for light in modelAsset.Lights do
                    let lightMatrix = light.LightMatrix * model
                    let lightBounds = Box3 (lightMatrix.Translation - v3Dup light.LightCutoff, v3Dup light.LightCutoff * 2.0f)
                    let direction = lightMatrix.Rotation.Down
                    let unculled =
                        match renderPass with
                        | LightMapPass (_, _) -> true // TODO: see if we have enough context to cull here.
                        | NormalPass -> Presence.intersects3d (ValueSome frustumInterior) frustumExterior presence lightBounds
                        | _ -> false
                    if unculled then
                        let struct (coneInner, coneOuter) = VulkanRenderer3d.computeLightCones light.LightType
                        let light =
                            { SortableLightId = 0UL
                              SortableLightOrigin = lightMatrix.Translation
                              SortableLightRotation = lightMatrix.Rotation
                              SortableLightDirection = direction
                              SortableLightColor = light.LightColor
                              SortableLightBrightness = light.LightBrightness
                              SortableLightAttenuationLinear = light.LightAttenuationLinear
                              SortableLightAttenuationQuadratic = light.LightAttenuationQuadratic
                              SortableLightSpecularity = light.LightSpecularity
                              SortableLightCutoff = light.LightCutoff
                              SortableLightType = light.LightType.Enumerate
                              SortableLightRadius = light.LightType.Radius
                              SortableLightConeInner = coneInner
                              SortableLightConeOuter = coneOuter
                              SortableLightDesireShadows = 0
                              SortableLightDesireFog = 0
                              SortableLightDistance = Single.MaxValue }
                        renderTasks.Lights.Add light
                for surface in modelAsset.Surfaces do
                    let surfaceMatrix = if surface.SurfaceMatrixIsIdentity then model else surface.SurfaceMatrix * model
                    let presence = PhysicallyBasedSurface.extractPresence presence modelAsset.SceneOpt surface
                    let renderStyle = PhysicallyBasedSurface.extractRenderStyle renderStyle modelAsset.SceneOpt surface
                    let renderType = match renderStyle with Deferred -> DeferredRenderType | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
                    let ignoreLightMaps = PhysicallyBasedSurface.extractIgnoreLightMaps properties.IgnoreLightMaps modelAsset.SceneOpt surface
                    let properties = if ignoreLightMaps <> properties.IgnoreLightMaps then { properties with IgnoreLightMapsOpt = ValueSome ignoreLightMaps } else properties
                    let finenessOffset = PhysicallyBasedSurface.extractFinenessOffset properties.FinenessOffset modelAsset.SceneOpt surface
                    let properties = if finenessOffset <> properties.FinenessOffset then { properties with FinenessOffsetOpt = ValueSome finenessOffset } else properties
                    let scatterType = PhysicallyBasedSurface.extractScatterType properties.ScatterType modelAsset.SceneOpt surface
                    let properties = if scatterType <> properties.ScatterType then { properties with ScatterTypeOpt = ValueSome scatterType } else properties
                    if VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass presence bounds then
                        let surface = VulkanRenderer3d.applyMaterialToSurface material surface renderer
                        VulkanRenderer3d.categorizeStaticModelSurface (&surfaceMatrix, castShadow, static_, presence, bounds, &insetOpt, properties, surface, renderType, renderPass, ValueSome renderTasks, renderer)
            | _ -> Log.infoOnce ("Cannot render static model with a non-static model asset for '" + scstring staticModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render static model due to unloadable asset(s) for '" + scstring staticModel + "'.")

    static member private categorizeAnimatedModelSurface
        (model : Matrix4x4 inref,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         bounds : Box3,
         insetOpt : Box2 voption inref,
         material : Material,
         properties : MaterialProperties,
         morphTargetWeights : single array,
         boneTransforms : Matrix4x4 array,
         animatedModel : AnimatedModel AssetTag,
         surfaceIndex : int,
         dualRendering : bool,
         renderType : RenderType,
         renderTasks : RenderTasks,
         renderer) =

        // ensure we have the required animated model
        match VulkanRenderer3d.tryGetRenderAsset animatedModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | AnimatedModelAsset modelAsset ->

                // compute tex coords offset
                let surface = modelAsset.Surfaces[surfaceIndex]
                let texCoordsOffset =
                    match insetOpt with
                    | ValueSome inset ->
                        let albedoMetadata = surface.SurfaceMaterial.AlbedoTexture.TextureMetadata
                        let texelWidth = albedoMetadata.TextureTexelWidth
                        let texelHeight = albedoMetadata.TextureTexelHeight
                        let px = inset.Min.X * texelWidth
                        let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                        let sx = inset.Size.X * texelWidth
                        let sy = -inset.Size.Y * texelHeight
                        Box2 (px, py, sx, sy)
                    | ValueNone -> box2 v2Zero v2Zero

                // apply surface material
                let surfaceMaterial = VulkanRenderer3d.applyMaterialToSurfaceMaterial material surface.SurfaceMaterial renderer
                let surface = { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }

                // find the morph target weights of the surface's mesh
                let surfaceMorphTargetWeights = VulkanRenderer3d.getSurfaceMorphTargetWeights morphTargetWeights surface

                // deferred render animated surface when needed
                if renderType = DeferredRenderType || dualRendering then
                    let item =
                        match renderTasks.DeferredAnimated.TryGetValue surface.SurfaceMaterial.PipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = dictPlus AnimatedModelSurfaceKey.comparer []
                            renderTasks.DeferredAnimated.Add (surface.SurfaceMaterial.PipelineName, item)
                            item
                    let animatedModelSurfaceKey = { Mirrored = model.Mirrored; MorphTargetWeights = surfaceMorphTargetWeights; BoneTransforms = boneTransforms; AnimatedSurface = surface }
                    match item.TryGetValue animatedModelSurfaceKey with
                    | (true, renderOps) -> renderOps.Add struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                    | (false, _) -> item.Add (animatedModelSurfaceKey, List ([struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))

                // forward render animated surface when needed
                let settingsOpt =
                    match renderType with
                    | ForwardRenderType (subsort, sort) -> ValueSome struct (subsort, sort, surface)
                    | _ ->
                        if dualRendering then
                            let depthTest = LessThanOrEqualTest
                            let surfaceMaterial = { surface.SurfaceMaterial with DepthTest = LessThanOrEqualTest }
                            let surface = { surface with HashCode = surface.HashCode ^^^ hash depthTest; SurfaceMaterial = surfaceMaterial }
                            ValueSome struct (0.0f, 0.0f, surface)
                        else ValueNone
                match settingsOpt with
                | ValueSome struct (subsort, sort, surface) ->
                    renderTasks.Forward.Add struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, surfaceMorphTargetWeights, ValueSome boneTransforms, surface)
                | ValueNone -> ()

            // unable to render
            | _ -> Log.infoOnce ("Cannot render animated model with a non-animated model asset '" + scstring animatedModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render animated model due to unloadable asset(s) for '" + scstring animatedModel + "'.")

    static member private categorizeAnimatedModel
        (model : Matrix4x4 inref,
         castShadow : bool,
         static_ : bool,
         presence : Presence,
         bounds : Box3,
         insetOpt : Box2 voption inref,
         material : Material,
         properties : MaterialProperties,
         morphTargetWeights : single array,
         boneTransforms : Matrix4x4 array,
         animatedModel : AnimatedModel AssetTag,
         subsortOffsets : Map<int, single>,
         dualRenderedSurfaces : Map<int, MaterialProperties option>,
         renderType : RenderType,
         renderTasks : RenderTasks,
         renderer) =

        // TODO: P1: see if we can implement this function mostly in terms of categorizeAnimatedModelSurface or perhaps
        // some new function common to both.

        // ensure we have the required animated model
        match VulkanRenderer3d.tryGetRenderAsset animatedModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | AnimatedModelAsset modelAsset ->

                // render animated surfaces
                for i in 0 .. dec modelAsset.Surfaces.Length do

                    // compute tex coords offset
                    let surface = modelAsset.Surfaces[i]
                    let texCoordsOffset =
                        match insetOpt with
                        | ValueSome inset ->
                            let albedoMetadata = surface.SurfaceMaterial.AlbedoTexture.TextureMetadata
                            let texelWidth = albedoMetadata.TextureTexelWidth
                            let texelHeight = albedoMetadata.TextureTexelHeight
                            let px = inset.Min.X * texelWidth
                            let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                            let sx = inset.Size.X * texelWidth
                            let sy = -inset.Size.Y * texelHeight
                            Box2 (px, py, sx, sy)
                        | ValueNone -> box2 v2Zero v2Zero

                    // apply surface material
                    let surfaceMaterial = VulkanRenderer3d.applyMaterialToSurfaceMaterial material surface.SurfaceMaterial renderer
                    let surface = { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }

                    // check if dual rendering needed
                    let (dualRendering, properties) =
                        match dualRenderedSurfaces.TryGetValue i with
                        | (true, propertiesOpt) -> (true, Option.defaultValue properties propertiesOpt)
                        | (false, _) -> (false, properties)

                    // find the morph target weights of the surface's mesh
                    let surfaceMorphTargetWeights = VulkanRenderer3d.getSurfaceMorphTargetWeights morphTargetWeights surface

                    // deferred render animated surface when needed
                    if renderType = DeferredRenderType || dualRendering then
                        let item =
                            match renderTasks.DeferredAnimated.TryGetValue surface.SurfaceMaterial.PipelineName with
                            | (true, item) -> item
                            | (false, _) ->
                                let item = dictPlus AnimatedModelSurfaceKey.comparer []
                                renderTasks.DeferredAnimated.Add (surface.SurfaceMaterial.PipelineName, item)
                                item
                        let animatedModelSurfaceKey = { Mirrored = model.Mirrored; MorphTargetWeights = surfaceMorphTargetWeights; BoneTransforms = boneTransforms; AnimatedSurface = surface }
                        match item.TryGetValue animatedModelSurfaceKey with
                        | (true, renderOps) -> renderOps.Add struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                        | (false, _) -> item.Add (animatedModelSurfaceKey, List ([struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))

                    // forward render animated surface when needed
                    let settingsOpt =
                        match renderType with
                        | ForwardRenderType (subsort, sort) ->
                            let subsortOffset =
                                match subsortOffsets.TryGetValue i with
                                | (true, subsortOffset) -> subsortOffset
                                | (false, _) -> 0.0f
                            ValueSome struct (subsort + subsortOffset, sort, surface)
                        | _ ->
                            if dualRendering then
                                let depthTest = LessThanOrEqualTest
                                let surfaceMaterial = { surface.SurfaceMaterial with DepthTest = LessThanOrEqualTest }
                                let surface = { surface with HashCode = surface.HashCode ^^^ hash depthTest; SurfaceMaterial = surfaceMaterial }
                                ValueSome struct (0.0f, 0.0f, surface)
                            else ValueNone
                    match settingsOpt with
                    | ValueSome struct (subsort, sort, surface) ->
                        renderTasks.Forward.Add struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, surfaceMorphTargetWeights, ValueSome boneTransforms, surface)
                    | ValueNone -> ()

            // unable to render
            | _ -> Log.infoOnce ("Cannot render animated model with a non-animated model asset '" + scstring animatedModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render animated model due to unloadable asset(s) for '" + scstring animatedModel + "'.")

    static member private categorizeAnimatedModels
        (animatedModels : (Matrix4x4 * bool * bool * Presence * Box3 * Box2 option * Material * MaterialProperties) SList,
         morphTargetWeights : single array,
         boneTransforms : Matrix4x4 array,
         animatedModel : AnimatedModel AssetTag,
         subsortOffsets : Map<int, single>,
         dualRenderedSurfaces : Map<int, MaterialProperties option>,
         renderType : RenderType,
         renderTasks : RenderTasks,
         renderer) =

        // ensure we have the required animated model
        match VulkanRenderer3d.tryGetRenderAsset animatedModel renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | AnimatedModelAsset modelAsset ->

                // render animated surfaces
                for i in 0 .. dec modelAsset.Surfaces.Length do

                    // render animated surfaces
                    let surface = modelAsset.Surfaces[i]
                    for (model, castShadow, static_, presence, bounds, insetOpt, material, properties) in animatedModels do // TODO: see if these should be struct tuples.

                        // compute tex coords offset
                        let texCoordsOffset =
                            match insetOpt with
                            | Some inset ->
                                let albedoMetadata = surface.SurfaceMaterial.AlbedoTexture.TextureMetadata
                                let texelWidth = albedoMetadata.TextureTexelWidth
                                let texelHeight = albedoMetadata.TextureTexelHeight
                                let px = inset.Min.X * texelWidth
                                let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                                let sx = inset.Size.X * texelWidth
                                let sy = -inset.Size.Y * texelHeight
                                Box2 (px, py, sx, sy)
                            | None -> box2 v2Zero v2Zero

                        // apply surface material
                        let surfaceMaterial = VulkanRenderer3d.applyMaterialToSurfaceMaterial material surface.SurfaceMaterial renderer
                        let surface = { surface with HashCode = surface.HashCode ^^^ hash surfaceMaterial; SurfaceMaterial = surfaceMaterial }

                        // check if dual rendering needed
                        let (dualRendering, properties) =
                            match dualRenderedSurfaces.TryGetValue i with
                            | (true, propertiesOpt) -> (true, Option.defaultValue properties propertiesOpt)
                            | (false, _) -> (false, properties)

                        // find the morph target weights of the surface's mesh
                        let surfaceMorphTargetWeights = VulkanRenderer3d.getSurfaceMorphTargetWeights morphTargetWeights surface

                        // deferred render animated surface when needed
                        if renderType = DeferredRenderType then
                            let item =
                                match renderTasks.DeferredAnimated.TryGetValue surface.SurfaceMaterial.PipelineName with
                                | (true, item) -> item
                                | (false, _) ->
                                    let item = dictPlus AnimatedModelSurfaceKey.comparer []
                                    renderTasks.DeferredAnimated.Add (surface.SurfaceMaterial.PipelineName, item)
                                    item
                            let animatedModelSurfaceKey = { Mirrored = model.Mirrored; MorphTargetWeights = surfaceMorphTargetWeights; BoneTransforms = boneTransforms; AnimatedSurface = surface }
                            match item.TryGetValue animatedModelSurfaceKey with
                            | (true, renderOps) -> renderOps.Add struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)
                            | (false, _) -> item.Add (animatedModelSurfaceKey, List ([struct (model, castShadow, static_, presence, bounds, texCoordsOffset, properties)]))

                        // forward render animated surface when needed
                        let settingsOpt =
                            match renderType with
                            | ForwardRenderType (subsort, sort) ->
                                let subsortOffset =
                                    match subsortOffsets.TryGetValue i with
                                    | (true, subsortOffset) -> subsortOffset
                                    | (false, _) -> 0.0f
                                ValueSome struct (subsort + subsortOffset, sort, surface)
                            | _ ->
                                if dualRendering then
                                    let depthTest = LessThanOrEqualTest
                                    let surfaceMaterial = { surface.SurfaceMaterial with DepthTest = LessThanOrEqualTest }
                                    let surface = { surface with HashCode = surface.HashCode ^^^ hash depthTest; SurfaceMaterial = surfaceMaterial }
                                    ValueSome struct (0.0f, 0.0f, surface)
                                else ValueNone
                        match settingsOpt with
                        | ValueSome struct (subsort, sort, surface) ->
                            renderTasks.Forward.Add struct (subsort, sort, model, castShadow, presence, bounds, texCoordsOffset, properties, surfaceMorphTargetWeights, ValueSome boneTransforms, surface)
                        | ValueNone -> ()

            // unable to render
            | _ -> Log.infoOnce ("Cannot render animated model with a non-animated model asset '" + scstring animatedModel + "'.")
        | ValueNone -> Log.infoOnce ("Cannot render animated model due to unloadable asset(s) for '" + scstring animatedModel + "'.")

    static member private categorizeTerrain
        (frustumInterior : Frustum,
         frustumExterior : Frustum,
         visible : bool,
         terrainDescriptor : TerrainDescriptor,
         renderPass : RenderPass,
         renderTasks : RenderTasks,
         renderer) =

        // attempt to create terrain geometry when not already cached
        let geometryDescriptor = terrainDescriptor.TerrainGeometryDescriptor
        if not (renderer.TerrainGeometries.ContainsKey geometryDescriptor) then

            // attempt to get height map metadata to compute patches
            let heightMapMetadataOpt =
                HeightMap.tryGetMetadata
                    (fun assetTag -> VulkanRenderer3d.tryGetFilePath assetTag renderer)
                    terrainDescriptor.Bounds
                    terrainDescriptor.Tiles
                    terrainDescriptor.HeightMap

            // attempt to extract height map metadata for geometry creation
            match heightMapMetadataOpt with
            | ValueSome heightMapMetadata ->

                // attempt to create geometry data for the entire terrain
                match VulkanRenderer3d.tryCreatePhysicallyBasedTerrainGeometryData geometryDescriptor heightMapMetadata renderer with
                | Some (positionsAndTexCoordses, normals, blendses, tint) ->

                    // create the terrain's geometry, its vertices read by its shaders at the points of its quadtree's
                    // selected patches, and its index buffer indexing one patch's grid
                    let resolution = heightMapMetadata.Resolution
                    if resolution.X >= 2 && resolution.Y >= 2 then
                        let vertices = Array.zeroCreate<single> (positionsAndTexCoordses.Length * PhysicallyBased.TerrainVertexFieldCount)
                        for i in 0 .. dec positionsAndTexCoordses.Length do
                            let struct (p, tc) = positionsAndTexCoordses[i]
                            let n = normals[i]
                            let t = tint[i]
                            let j = i * PhysicallyBased.TerrainVertexFieldCount
                            vertices[j] <- p.X; vertices[j + 1] <- p.Y; vertices[j + 2] <- p.Z
                            vertices[j + 3] <- tc.X; vertices[j + 4] <- tc.Y
                            vertices[j + 5] <- n.X; vertices[j + 6] <- n.Y; vertices[j + 7] <- n.Z
                            vertices[j + 8] <- t.X; vertices[j + 9] <- t.Y; vertices[j + 10] <- t.Z
                            for k in 0 .. dec 8 do vertices[j + 11 + k] <- blendses[i, k]

                        // compute a patch's indices, splitting each cell along the standard orientation (as used by
                        // World Creator, AFAIK)
                        let patchCells = Constants.Render.TerrainPatchCells
                        let stride = inc patchCells
                        let indices =
                            [|for y in 0 .. dec patchCells do
                                for x in 0 .. dec patchCells do
                                    yield stride * y + x
                                    yield stride * inc y + x
                                    yield stride * y + inc x
                                    yield stride * inc y + x
                                    yield stride * inc y + inc x
                                    yield stride * y + inc x|]
                        let geometry = PhysicallyBased.createPhysicallyBasedTerrainGeometry VkPrimitiveTopology.TriangleList (vertices.AsMemory ()) (indices.AsMemory ()) geometryDescriptor.Bounds (Some renderer.VulkanContext)

                        // find the coarsest level, whose one patch covers the grid, and the patches along each level
                        let cells = resolution - v2iOne
                        let mutable levelMax = 0
                        while patchCells <<< levelMax < max cells.X cells.Y do levelMax <- inc levelMax
                        let patchCounts =
                            [|for level in 0 .. levelMax do
                                let span = patchCells <<< level
                                v2i ((cells.X + dec span) / span) ((cells.Y + dec span) / span)|]

                        // bound the heights of each level's patches, the finest by the vertices they span and each
                        // coarser by the finer patches they're made of
                        let patchHeights = Array.zeroCreate<Vector2 array> (inc levelMax)
                        patchHeights[0] <-
                            [|for py in 0 .. dec patchCounts[0].Y do
                                for px in 0 .. dec patchCounts[0].X do
                                    let mutable heights = v2 Single.MaxValue Single.MinValue
                                    for y in py * patchCells .. min ((inc py) * patchCells) cells.Y do
                                        for x in px * patchCells .. min ((inc px) * patchCells) cells.X do
                                            let struct (position, _) = positionsAndTexCoordses[y * resolution.X + x]
                                            heights <- v2 (min heights.X position.Y) (max heights.Y position.Y)
                                    heights|]
                        for level in 1 .. levelMax do
                            let finerCounts = patchCounts[dec level]
                            patchHeights[level] <-
                                [|for py in 0 .. dec patchCounts[level].Y do
                                    for px in 0 .. dec patchCounts[level].X do
                                        let mutable heights = v2 Single.MaxValue Single.MinValue
                                        for y in py * 2 .. min (py * 2 + 1) (dec finerCounts.Y) do
                                            for x in px * 2 .. min (px * 2 + 1) (dec finerCounts.X) do
                                                let finer = patchHeights[dec level][y * finerCounts.X + x]
                                                heights <- v2 (min heights.X finer.X) (max heights.Y finer.Y)
                                        heights|]

                        // fin
                        let bounds = geometryDescriptor.Bounds
                        let heights = Array.map (fun struct (position : Vector3, _) -> position.Y) positionsAndTexCoordses
                        let terrainGeometry =
                            { Resolution = resolution
                              CellSize = max (bounds.Size.X / single cells.X) (bounds.Size.Z / single cells.Y)
                              Heights = TerrainHeights.make bounds resolution heights
                              LevelMax = levelMax
                              PatchCounts = patchCounts
                              PatchHeights = patchHeights
                              Geometry = geometry }
                        renderer.TerrainGeometries.Add (geometryDescriptor, terrainGeometry)

                        // clean up memory footprint
                        Core.collectGarbage true

                    // invalid terrain resolution
                    else Log.error "Terrain resolution must be at least 2x2."

                // could not create geometry data
                | None -> ()

            // could not extract height map metadata
            | ValueNone -> ()

        // attempt to add the terrain to the appropriate render list when it's visible and in the pass's frustums,
        // bounded by its heights so that a shadow without it can be found empty
        if visible then
            match renderer.TerrainGeometries.TryGetValue geometryDescriptor with
            | (true, terrainGeometry) ->
                let heights = terrainGeometry.PatchHeights[terrainGeometry.LevelMax][0]
                let bounds = terrainDescriptor.Bounds
                let terrainBounds = box3 (v3 bounds.Min.X heights.X bounds.Min.Z) (v3 bounds.Size.X (heights.Y - heights.X) bounds.Size.Z)
                if VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass Exterior terrainBounds then
                    let pipelineName =
                        match terrainDescriptor.Material with
                        | FlatMaterial material -> material.PipelineName
                        | BlendMaterial material -> material.PipelineName
                    let item =
                        match renderTasks.DeferredTerrains.TryGetValue pipelineName with
                        | (true, item) -> item
                        | (false, _) ->
                            let item = List ()
                            renderTasks.DeferredTerrains.Add (pipelineName, item)
                            item
                    item.Add struct (terrainDescriptor, terrainGeometry)
            | (false, _) -> ()

        // mark terrain geometry as utilized regardless of visibility (to keep it from being destroyed)
        renderer.TerrainGeometriesUtilized.Add geometryDescriptor |> ignore<bool>

    static member private categorize
        frustumInterior
        frustumExterior
        eyeCenter
        eyeRotation
        renderMessages
        renderer =
        for message in renderMessages do
            match message with
            | CreateUserDefinedPipeline3d cudp ->
                VulkanRenderer3d.tryCreateUserDefinedPipeline cudp.Pipeline3dDescriptor renderer
            | CreateUserDefinedImage3d cudi ->
                VulkanRenderer3d.tryCreateUserDefinedImage cudi.Resolution cudi.Pixels cudi.Image renderer
            | DestroyUserDefinedImage3d dudi ->
                VulkanRenderer3d.tryDestroyUserDefinedImage dudi.Image renderer
            | CreateUserDefinedStaticModel cudsm ->
                VulkanRenderer3d.tryCreateUserDefinedStaticModel cudsm.StaticModelSurfaceDescriptors cudsm.Bounds cudsm.StaticModel renderer
            | DestroyUserDefinedStaticModel dudsm ->
                renderer.UserDefinedStaticModelsToDestroy.Add dudsm.StaticModel 
            | RenderSkyBox rsb ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rsb.RenderPass renderer
                renderTasks.SkyBoxes.Add (rsb.AmbientColor, rsb.AmbientBrightness, rsb.CubeMapColor, rsb.CubeMapBrightness, rsb.CubeMap)
            | RenderAtmosphere ra ->
                let renderTasks = VulkanRenderer3d.getRenderTasks ra.RenderPass renderer
                renderTasks.Atmospheres.Add ra
            | RenderDecal rd ->
                if VulkanRenderer3d.shouldRender frustumInterior frustumExterior rd.RenderPass rd.Presence ((box3 (v3Dup -0.5f) v3One).Transform rd.ModelMatrix) then
                    let struct (decalMaterial, decalProperties) = VulkanRenderer3d.makePhysicallyBasedMaterial rd.Material rd.MaterialProperties renderer
                    let renderTasks = VulkanRenderer3d.getRenderTasks rd.RenderPass renderer
                    renderTasks.Decals.Add struct (decalMaterial, decalProperties, rd)
            | RenderPrecipitation rp ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rp.RenderPass renderer
                renderTasks.Precipitations.Add rp
            | RenderSurfaceWeather rsw ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rsw.RenderPass renderer
                renderTasks.SurfaceWeathers.Add rsw
            | RenderWater rw ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rw.RenderPass renderer
                renderTasks.Waters.Add rw
            | RenderLightning rl ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rl.RenderPass renderer
                renderTasks.Lightnings.Add rl
            | RenderLightProbe rlp ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rlp.RenderPass renderer
                if renderTasks.LightProbes.ContainsKey rlp.LightProbeId then
                    Log.warnOnce ("Multiple light probe messages coming in with the same id of '" + string rlp.LightProbeId + "'.")
                    renderTasks.LightProbes.Remove rlp.LightProbeId |> ignore<bool>
                renderTasks.LightProbes.Add (rlp.LightProbeId, struct (rlp.Enabled, rlp.Origin, rlp.AmbientColor, rlp.AmbientBrightness, rlp.Bounds))
                renderTasks.LightMapFilePathOpts[rlp.LightProbeId] <- rlp.LightMapFilePathOpt
            | RenderLightMap rlm ->
                match rlm with
                | RenderSkyBoxLightMap rsblm ->
                    let renderTasks = VulkanRenderer3d.getRenderTasks rsblm.RenderPass renderer
                    renderTasks.LightMapRenders.Add rsblm.LightProbeId |> ignore<bool>
                | RenderAtmosphereLightMap ->
                    renderer.AtmosphereLightMapRequested <- true
                | RenderDynamicLightMap rdlm ->
                    renderer.DynamicLightMapRequestOpt <- Some rdlm
            | RenderLight3d rl ->
                let direction = rl.Rotation.Down
                let renderTasks = VulkanRenderer3d.getRenderTasks rl.RenderPass renderer
                let struct (coneInner, coneOuter) = VulkanRenderer3d.computeLightCones rl.LightType
                let light =
                    { SortableLightId = rl.LightId
                      SortableLightOrigin = rl.Origin
                      SortableLightRotation = rl.Rotation
                      SortableLightDirection = direction
                      SortableLightColor = rl.Color
                      SortableLightBrightness = rl.Brightness
                      SortableLightAttenuationLinear = rl.AttenuationLinear
                      SortableLightAttenuationQuadratic = rl.AttenuationQuadratic
                      SortableLightSpecularity = rl.Specularity
                      SortableLightCutoff = rl.LightCutoff
                      SortableLightType = rl.LightType.Enumerate
                      SortableLightRadius = rl.LightType.Radius
                      SortableLightConeInner = coneInner
                      SortableLightConeOuter = coneOuter
                      SortableLightDesireShadows = if rl.ShadowingType.IsShadowing then 1 else 0
                      SortableLightDesireFog = if rl.DesireFog then 1 else 0
                      SortableLightDistance = Single.MaxValue }
                renderTasks.Lights.Add light
                if rl.ShadowingType.IsShadowing then
                    renderer.LightsDesiringShadows[rl.LightId] <- light
                match (rl.RenderPass, rl.LightType) with
                | (NormalPass, CascadedLight) ->
                    renderer.ShadowVistasUtilized.Add rl.LightId |> ignore<bool>
                    renderTasks.ShadowVistaFilePathOpts[rl.LightId] <- rl.VistaShadowFilePathOpt
                | (_, _) -> ()
            | RenderShadowVista rsv ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rsv.RenderPass renderer
                renderTasks.ShadowVistaRenders.Add rsv.LightId |> ignore<bool>
            | RenderBillboard rb ->
                let struct (billboardMaterial, billboardProperties) = VulkanRenderer3d.makePhysicallyBasedMaterial rb.Material rb.MaterialProperties renderer
                let billboardSurface = PhysicallyBasedSurface.make Array.empty m4Identity (box3 (v3 -0.5f 0.5f -0.5f) v3One) billboardMaterial billboardProperties -1 Assimp.Node.Empty renderer.BillboardGeometry
                let renderTasks = VulkanRenderer3d.getRenderTasks rb.RenderPass renderer
                if VulkanRenderer3d.shouldRender frustumInterior frustumExterior rb.RenderPass rb.Presence ((box3 (v3Dup -0.5f) v3One).Transform rb.ModelMatrix) then
                    VulkanRenderer3d.categorizeBillboardSurface (eyeCenter, eyeRotation, rb.ModelMatrix, rb.CastShadow, rb.Static, rb.Presence, Option.toValueOption rb.InsetOpt, billboardMaterial.AlbedoTexture.TextureMetadata, rb.MaterialProperties, rb.OrientUp, rb.Planar, rb.ShadowOffset, billboardSurface, rb.RenderType, rb.RenderPass, renderTasks, renderer)
            | RenderBillboards rbs ->
                let struct (billboardMaterial, billboardProperties) = VulkanRenderer3d.makePhysicallyBasedMaterial rbs.Material rbs.MaterialProperties renderer
                let billboardSurface = PhysicallyBasedSurface.make Array.empty m4Identity (box3 (v3 -0.5f -0.5f -0.5f) v3One) billboardMaterial billboardProperties -1 Assimp.Node.Empty renderer.BillboardGeometry
                let renderTasks = VulkanRenderer3d.getRenderTasks rbs.RenderPass renderer
                for (model, castShadow, static_, presence, insetOpt, orientUp, planar) in rbs.Billboards do
                    if VulkanRenderer3d.shouldRender frustumInterior frustumExterior rbs.RenderPass presence ((box3 (v3Dup -0.5f) v3One).Transform model) then
                        VulkanRenderer3d.categorizeBillboardSurface (eyeCenter, eyeRotation, model, castShadow, static_, presence, Option.toValueOption insetOpt, billboardMaterial.AlbedoTexture.TextureMetadata, rbs.MaterialProperties, orientUp, planar, rbs.ShadowOffset, billboardSurface, rbs.RenderType, rbs.RenderPass, renderTasks, renderer)
            | RenderBillboardParticles rbps ->
                let struct (billboardMaterial, billboardProperties) = VulkanRenderer3d.makePhysicallyBasedMaterial rbps.Material rbps.MaterialProperties renderer
                let renderTasks = VulkanRenderer3d.getRenderTasks rbps.RenderPass renderer
                for particle in rbps.Particles do
                    let billboardMatrix =
                        Matrix4x4.CreateAffine
                            (particle.Transform.Position,
                             particle.Transform.Rotation,
                             particle.Transform.Size * particle.Transform.Scale)
                    let billboardProperties = { billboardProperties with Albedo = billboardProperties.Albedo * particle.Color; Emission = particle.Emission.R }
                    let billboardSurface = PhysicallyBasedSurface.make Array.empty m4Identity box3Zero billboardMaterial billboardProperties -1 Assimp.Node.Empty renderer.BillboardGeometry
                    if VulkanRenderer3d.shouldRender frustumInterior frustumExterior rbps.RenderPass rbps.Presence ((box3 (v3Dup -0.5f) v3One).Transform billboardMatrix) then
                        VulkanRenderer3d.categorizeBillboardSurface (eyeCenter, eyeRotation, billboardMatrix, rbps.CastShadow, false, rbps.Presence, particle.InsetOpt, billboardMaterial.AlbedoTexture.TextureMetadata, rbps.MaterialProperties, true, false, rbps.ShadowOffset, billboardSurface, rbps.RenderType, rbps.RenderPass, renderTasks, renderer)
            | RenderCachedBillboard cb ->
                let struct (billboardMaterial, billboardProperties) = VulkanRenderer3d.makePhysicallyBasedMaterial cb.CachedBillboardMaterial cb.CachedBillboardMaterialProperties renderer
                let billboardSurface = PhysicallyBasedSurface.make Array.empty m4Identity (box3 (v3 -0.5f 0.5f -0.5f) v3One) billboardMaterial billboardProperties -1 Assimp.Node.Empty renderer.BillboardGeometry
                let renderTasks = VulkanRenderer3d.getRenderTasks cb.CachedBillboardRenderPass renderer
                if VulkanRenderer3d.shouldRender frustumInterior frustumExterior cb.CachedBillboardRenderPass cb.CachedBillboardPresence ((box3 (v3Dup -0.5f) v3One).Transform cb.CachedBillboardMatrix) then
                    VulkanRenderer3d.categorizeBillboardSurface (eyeCenter, eyeRotation, cb.CachedBillboardMatrix, cb.CachedBillboardCastShadow, cb.CachedBillboardStatic, cb.CachedBillboardPresence, cb.CachedBillboardInsetOpt, billboardMaterial.AlbedoTexture.TextureMetadata, cb.CachedBillboardMaterialProperties, cb.CachedBillboardOrientUp, cb.CachedBillboardPlanar, cb.CachedBillboardShadowOffset, billboardSurface, cb.CachedBillboardRenderType, cb.CachedBillboardRenderPass, renderTasks, renderer)
            | RenderStaticModelSurface rsms ->
                let insetOpt = Option.toValueOption rsms.InsetOpt
                VulkanRenderer3d.categorizeStaticModelSurfaceByIndex (frustumInterior, frustumExterior, &rsms.ModelMatrix, rsms.CastShadow, rsms.Static, rsms.Presence, rsms.Bounds, &insetOpt, rsms.Material, rsms.MaterialProperties, rsms.StaticModel, rsms.SurfaceIndex, rsms.RenderType, rsms.RenderPass, renderer)
            | RenderStaticModelSurfacePreBatch rsmsb ->
                let renderPass = rsmsb.RenderPass
                let renderTasks = VulkanRenderer3d.getRenderTasks renderPass renderer
                VulkanRenderer3d.categorizeStaticModelSurfacePreBatch (rsmsb.StaticModelSurfacePreBatch.PreBatchId, rsmsb.StaticModelSurfacePreBatch.PreBatchItems, rsmsb.StaticModelSurfacePreBatch.Mirrored, rsmsb.StaticModelSurfacePreBatch.Material, rsmsb.StaticModelSurfacePreBatch.StaticModel, rsmsb.StaticModelSurfacePreBatch.SurfaceIndex, rsmsb.StaticModelSurfacePreBatch.RenderType, rsmsb.StaticModelSurfacePreBatch.Bounds, frustumInterior, frustumExterior, renderPass, renderTasks, renderer)
            | RenderStaticModelSurfacePreBatches rsmsbs ->
                let renderPass = rsmsbs.RenderPass
                let renderTasks = VulkanRenderer3d.getRenderTasks renderPass renderer
                for preBatch in rsmsbs.StaticModelSurfacePreBatches do
                    VulkanRenderer3d.categorizeStaticModelSurfacePreBatch (preBatch.PreBatchId, preBatch.PreBatchItems, preBatch.Mirrored, preBatch.Material, preBatch.StaticModel, preBatch.SurfaceIndex, preBatch.RenderType, preBatch.Bounds, frustumInterior, frustumExterior, renderPass, renderTasks, renderer)
            | RenderFoliage rf ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rf.RenderPass renderer
                for preBatch in rf.FoliagePreBatches do
                    VulkanRenderer3d.categorizeFoliagePreBatch (preBatch, renderTasks, renderer)
            | RenderStaticModel rsm ->
                let insetOpt = Option.toValueOption rsm.InsetOpt
                let renderTasks = VulkanRenderer3d.getRenderTasks rsm.RenderPass renderer
                VulkanRenderer3d.categorizeStaticModel (frustumInterior, frustumExterior, &rsm.ModelMatrix, rsm.CastShadow, rsm.Static, rsm.Presence, rsm.Bounds, &insetOpt, rsm.Material, rsm.MaterialProperties, rsm.StaticModel, rsm.RenderType, rsm.RenderPass, renderTasks, renderer)
            | RenderStaticModels rsms ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rsms.RenderPass renderer
                for (model, castShadow, static_, presence, bounds, insetOpt, properties, material) in rsms.StaticModels do // TODO: see if these should be struct tuples.
                    let insetOpt = Option.toValueOption insetOpt
                    VulkanRenderer3d.categorizeStaticModel (frustumInterior, frustumExterior, &model, castShadow, static_, presence, bounds, &insetOpt, properties, material, rsms.StaticModel, rsms.RenderType, rsms.RenderPass, renderTasks, renderer)
            | RenderCachedStaticModel csmm ->
                let renderTasks = VulkanRenderer3d.getRenderTasks csmm.CachedStaticModelRenderPass renderer
                VulkanRenderer3d.categorizeStaticModel (frustumInterior, frustumExterior, &csmm.CachedStaticModelMatrix, csmm.CachedStaticModelCastShadow, csmm.CachedStaticModelStatic, csmm.CachedStaticModelPresence, csmm.CachedStaticModelBounds, &csmm.CachedStaticModelInsetOpt, csmm.CachedStaticModelMaterial, csmm.CachedStaticModelMaterialProperties, csmm.CachedStaticModel, csmm.CachedStaticModelRenderType, csmm.CachedStaticModelRenderPass, renderTasks, renderer)
            | RenderCachedStaticModelSurface csmsm ->
                VulkanRenderer3d.categorizeStaticModelSurfaceByIndex (frustumInterior, frustumExterior, &csmsm.CachedStaticModelSurfaceMatrix, csmsm.CachedStaticModelSurfaceCastShadow, csmsm.CachedStaticModelSurfaceStatic, csmsm.CachedStaticModelSurfacePresence, csmsm.CachedStaticModelSurfaceBounds, &csmsm.CachedStaticModelSurfaceInsetOpt, csmsm.CachedStaticModelSurfaceMaterial, csmsm.CachedStaticModelSurfaceMaterialProperties, csmsm.CachedStaticModelSurfaceModel, csmsm.CachedStaticModelSurfaceIndex, csmsm.CachedStaticModelSurfaceRenderType, csmsm.CachedStaticModelSurfaceRenderPass, renderer)
            | RenderUserDefinedStaticModel rudsm ->
                let insetOpt = Option.toValueOption rudsm.InsetOpt
                let assetTag = asset Assets.Default.PackageName Gen.name // TODO: see if we should instead use a specialized package for temporary assets like these.
                VulkanRenderer3d.tryCreateUserDefinedStaticModel rudsm.StaticModelSurfaceDescriptors rudsm.Bounds assetTag renderer
                let renderTasks = VulkanRenderer3d.getRenderTasks rudsm.RenderPass renderer
                VulkanRenderer3d.categorizeStaticModel (frustumInterior, frustumExterior, &rudsm.ModelMatrix, rudsm.CastShadow, rudsm.Static, rudsm.Presence, rudsm.Bounds.Transform rudsm.ModelMatrix, &insetOpt, rudsm.Material, rudsm.MaterialProperties, assetTag, rudsm.RenderType, rudsm.RenderPass, renderTasks, renderer)
                renderer.UserDefinedStaticModelsToDestroy.Add assetTag
            | RenderAnimatedModelSurface rams ->
                let insetOpt = Option.toValueOption rams.InsetOpt
                let renderTasks = VulkanRenderer3d.getRenderTasks rams.RenderPass renderer
                VulkanRenderer3d.categorizeAnimatedModelSurface (&rams.ModelMatrix, rams.CastShadow, rams.Static, rams.Presence, rams.Bounds, &insetOpt, rams.Material, rams.MaterialProperties, rams.MorphTargetWeights, rams.BoneTransforms, rams.AnimatedModel, rams.SurfaceIndex, rams.DualRendered, rams.RenderType, renderTasks, renderer)
            | RenderAnimatedModel ram ->
                let insetOpt = Option.toValueOption ram.InsetOpt
                let renderTasks = VulkanRenderer3d.getRenderTasks ram.RenderPass renderer
                VulkanRenderer3d.categorizeAnimatedModel (&ram.ModelMatrix, ram.CastShadow, ram.Static, ram.Presence, ram.Bounds, &insetOpt, ram.Material, ram.MaterialProperties, ram.MorphTargetWeights, ram.BoneTransforms, ram.AnimatedModel, ram.SubsortOffsets, ram.DualRenderedSurfaces, ram.RenderType, renderTasks, renderer)
            | RenderAnimatedModels rams ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rams.RenderPass renderer
                VulkanRenderer3d.categorizeAnimatedModels (rams.AnimatedModels, rams.MorphTargetWeights, rams.BoneTransforms, rams.AnimatedModel, rams.SubsortOffsets, rams.DualRenderedSurfaces, rams.RenderType, renderTasks, renderer)
            | RenderCachedAnimatedModel cam ->
                let renderTasks = VulkanRenderer3d.getRenderTasks cam.CachedAnimatedModelRenderPass renderer
                VulkanRenderer3d.categorizeAnimatedModel (&cam.CachedAnimatedModelMatrix, cam.CachedAnimatedModelCastShadow, cam.CachedAnimatedModelStatic, cam.CachedAnimatedModelPresence, cam.CachedAnimatedModelBounds, &cam.CachedAnimatedModelInsetOpt, cam.CachedAnimatedModelMaterial, cam.CachedAnimatedModelMaterialProperties, cam.CachedAnimatedModelMorphTargetWeights, cam.CachedAnimatedModelBoneTransforms, cam.CachedAnimatedModel, cam.CachedAnimatedModelSubsortOffsets, cam.CachedAnimatedModelDualRenderedSurfaces, cam.CachedAnimatedModelRenderType, renderTasks, renderer)
            | RenderCachedAnimatedModelSurface cams ->
                let renderTasks = VulkanRenderer3d.getRenderTasks cams.CachedAnimatedModelSurfaceRenderPass renderer
                VulkanRenderer3d.categorizeAnimatedModelSurface (&cams.CachedAnimatedModelSurfaceMatrix, cams.CachedAnimatedModelSurfaceCastShadow, cams.CachedAnimatedModelSurfaceStatic, cams.CachedAnimatedModelSurfacePresence, cams.CachedAnimatedModelSurfaceBounds, &cams.CachedAnimatedModelSurfaceInsetOpt, cams.CachedAnimatedModelSurfaceMaterial, cams.CachedAnimatedModelSurfaceMaterialProperties, cams.CachedAnimatedModelSurfaceMorphTargetWeights, cams.CachedAnimatedModelSurfaceBoneTransforms, cams.CachedAnimatedModelSurfaceModel, cams.CachedAnimatedModelSurfaceIndex, cams.CachedAnimatedModelSurfaceDualRendering, cams.CachedAnimatedModelSurfaceRenderType, renderTasks, renderer)
            | RenderTerrain rt ->
                let renderTasks = VulkanRenderer3d.getRenderTasks rt.RenderPass renderer
                VulkanRenderer3d.categorizeTerrain (frustumInterior, frustumExterior, rt.Visible, rt.TerrainDescriptor, rt.RenderPass, renderTasks, renderer)
            | RenderPoint3d rp ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let segments = VulkanRenderer3d.getPrimitives3d rp.DepthTest renderTasks.Segments3d
                segments.Add (Segment3dStruct (start = rp.Position, width = rp.Size, stop = rp.Position, color = rp.Color.V4))
            | RenderPoints3d rp ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let segments = VulkanRenderer3d.getPrimitives3d rp.DepthTest renderTasks.Segments3d
                let count = VulkanRenderer3d.getPrimitives3dCount rp.Position.Length rp.Color
                for i in 0 .. dec count do
                    let color = match rp.Color with Left color -> color | Right colors -> colors[i]
                    segments.Add (Segment3dStruct (start = rp.Position[i], width = rp.Size, stop = rp.Position[i], color = color.V4))
            | RenderSegment3d rs ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let segments = VulkanRenderer3d.getPrimitives3d rs.DepthTest renderTasks.Segments3d
                segments.Add (Segment3dStruct (start = rs.Segment.A, width = rs.Width, stop = rs.Segment.B, color = rs.Color.V4))
            | RenderSegments3d rs ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let segments = VulkanRenderer3d.getPrimitives3d rs.DepthTest renderTasks.Segments3d
                let count = VulkanRenderer3d.getPrimitives3dCount rs.Segment.Length rs.Color
                for i in 0 .. dec count do
                    let color = match rs.Color with Left color -> color | Right colors -> colors[i]
                    segments.Add (Segment3dStruct (start = rs.Segment[i].A, width = rs.Width, stop = rs.Segment[i].B, color = color.V4))
            | RenderTriangle3d rt ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let triangles = VulkanRenderer3d.getPrimitives3d rt.DepthTest renderTasks.Triangles3d
                triangles.Add (Triangle3dStruct (a = rt.A, b = rt.B, c = rt.C, color = rt.Color.V4))
            | RenderTriangles3d rt ->
                let renderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                let triangles = VulkanRenderer3d.getPrimitives3d rt.DepthTest renderTasks.Triangles3d
                if rt.Vertices.Length % 3 <> 0 then
                    Log.warnOnce "Triangle vertex count isn't a multiple of three; dropping the vertices left over."
                let count = VulkanRenderer3d.getPrimitives3dCount (rt.Vertices.Length / 3) rt.Color
                for i in 0 .. dec count do
                    let color = match rt.Color with Left color -> color | Right colors -> colors[i]
                    let v = i * 3
                    triangles.Add (Triangle3dStruct (a = rt.Vertices[v], b = rt.Vertices[v + 1], c = rt.Vertices[v + 2], color = color.V4))
            | RenderEmptyPass renderPass ->
                VulkanRenderer3d.registerPass renderPass renderer
                if VulkanRenderer3d.isStaticShadowPass renderPass then
                    renderer.StaticShadowPassesSent.Add renderPass |> ignore<bool>
            | RenderKeptShadowPass renderPass ->
                VulkanRenderer3d.registerPass renderPass renderer
                renderer.StaticShadowPassesKept.Add renderPass |> ignore<bool>
                match renderer.StaticShadowTasks.TryGetValue renderPass with
                | (true, struct (renderTasks, _)) ->
                    // keep the terrain geometries that the kept casters draw from being destroyed
                    for item in renderTasks.DeferredTerrains.Values do
                        for struct (terrainDescriptor, _) in item do
                            renderer.TerrainGeometriesUtilized.Add terrainDescriptor.TerrainGeometryDescriptor |> ignore<bool>
                | (false, _) -> ()
            | ConfigureLighting3d l3c ->
                // NOTE: only the lighting config fields that affect shadow map contents invalidate cached shadows.
                if  renderer.LightingConfig.LightShadowExponents <> l3c.LightShadowExponents ||
                    renderer.LightingConfig.LightShadowRadius <> l3c.LightShadowRadius then
                    renderer.LightShadowConfigChanged <- true
                renderer.LightingConfig <- l3c
            | ConfigureRenderer3d r3c ->
                if renderer.RendererConfig <> r3c then renderer.RendererConfigChanged <- true
                renderer.RendererConfig <- r3c
            | LoadRenderPackage3d packageName ->
                VulkanRenderer3d.handleLoadRenderPackage packageName renderer
            | UnloadRenderPackage3d packageName ->
                VulkanRenderer3d.handleUnloadRenderPackage packageName renderer
            | ReloadRenderAssets3d ->
                renderer.ReloadAssetsRequested <- true

    /// Register a render pass so that it exists in the renderer even when nothing renders into it.
    static member private registerPass renderPass renderer =
        VulkanRenderer3d.getRenderTasks renderPass renderer |> ignore<RenderTasks>
        match renderPass with
        | ShadowPass (lightId, _, _, _, _, _) ->
            // NOTE: World sends a light's shadow passes in priority order, each preceded by its empty pass, so
            // recording light ids here captures World's shadow light priority.
            if renderer.ShadowLightIdSet.Add lightId then renderer.ShadowLightIdList.Add lightId
        | LightMapPass (_, _) | ObstructionPass (_, _, _, _) | ReflectionPass (_, _) | NormalPass -> ()

    /// Check that a render pass is that of a point or spot light's static shadow, whose casters are kept so that World
    /// sends them only when it first sends the pass.
    static member private isStaticShadowPass renderPass =
        match renderPass with
        | ShadowPass (_, _, lightType, dynamicShadowing, _, _) ->
            not dynamicShadowing &&
            (match lightType with PointLight _ | SpotLight _ -> true | DirectionalLight _ | CascadedLight -> false)
        | LightMapPass (_, _) | ObstructionPass (_, _, _, _) | ReflectionPass (_, _) | NormalPass -> false

    /// Get a shadow pass's casters and their hash, taking the kept casters of a static shadow pass sent to draw with
    /// them.
    static member private getShadowTasks renderPass renderTasks renderer =
        let mutable kept = Unchecked.defaultof<_>
        if  renderer.StaticShadowPassesKept.Contains renderPass &&
            renderer.StaticShadowTasks.TryGetValue (renderPass, &kept) then
            kept
        else struct (renderTasks, RenderTasks.shadowHash renderTasks)

    /// Begin rendering a shadow to the given attachments.
    static member private beginPhysicallyBasedShadow loadOperation colorAttachment depthAttachment resolution renderer =
        PhysicallyBased.beginPhysicallyBasedShadow loadOperation colorAttachment depthAttachment resolution renderer.VulkanContext

    /// Specify the uniforms with which a shadow pipeline's surfaces are drawn, getting their descriptor set.
    static member private specifyPhysicallyBasedShadowSurfaces
        cubeMapFace eye3dCenter eyeCenter view projection lightShadowExponent ditherOrigin renderPassIndex pipeline renderer =
        PhysicallyBased.specifyPhysicallyBasedShadowSurfaces
            cubeMapFace eye3dCenter eyeCenter view projection lightShadowExponent ditherOrigin renderPassIndex pipeline renderer.VulkanContext

    /// Check that a pre-batch's item casts into a shadow or obstruction pass, being in its frustum.
    /// NOTE: takes its arguments as a tuple so that the item can be passed by reference.
    static member private shouldRenderShadow (obstruction, shadowLightType, shadowFrustum : Frustum, item : StaticModelSurfacePreBatchItem inref) =
        item.CastShadow &&
        (item.ShadowObstructs || not obstruction) &&
        match item.Presence with
        | Interior -> LightType.shouldShadowInterior shadowLightType && shadowFrustum.Intersects item.Bounds
        | Exterior | Omnipresent -> shadowFrustum.Intersects item.Bounds

    /// Check that a foliage pre-batch's item shows at the pre-batch's level of detail, given the level's end and draw
    /// distance that FoliageFacet overrides its shared settings with (must match computeFades in foliage shaders).
    /// NOTE: takes its arguments as a tuple so that the item can be passed by reference.
    static member private shouldRenderFoliage (eyeCenter : Vector3, lodEnd : single, drawDistance : single, item : StaticModelSurfacePreBatchItem inref) =
        let model = &item.ModelMatrix
        let distanceSquared = Vector3.DistanceSquared (model.Translation, eyeCenter)
        let verticalScaleSquared = (v3 model.M21 model.M22 model.M23).MagnitudeSquared
        let lodEndSquared = lodEnd * lodEnd * verticalScaleSquared
        let lodStartScalar = Constants.Foliage.LodStartScalar
        distanceSquared < drawDistance * drawDistance &&
        (lodEnd < 0.0f || distanceSquared < lodEndSquared) && // negated for the last level
        (drawDistance < 0.0f || distanceSquared > lodEndSquared * lodStartScalar * lodStartScalar) // negated for the first

    /// Add an occluder to an occlusion view when it covers enough of the view, ranking those of its polygons that do so
    /// as well.
    /// NOTE: takes its arguments as a tuple so that the model can be passed by reference.
    static member private tryAddOccluder (model : Matrix4x4 inref, mirrored, cullMode, bounds, occluder, occlusionView) =
        if occlusionView.OcclusionBuffer.GetCoverage bounds >= Constants.Render.OccluderCoverageMin then

            // add occluder along with a place for whether each of its polygons is chosen
            let index = occlusionView.Occluders.Count
            let polygonsIndex = occlusionView.OccluderPolygonsCount
            occlusionView.Occluders.Add struct (model, mirrored, cullMode, bounds, occluder, polygonsIndex)
            occlusionView.OccluderPolygonsCount <- polygonsIndex + occluder.PolygonLengths.Length
            if occlusionView.OccluderPolygonsChosen.Length < occlusionView.OccluderPolygonsCount then
                Array.Resize (&occlusionView.OccluderPolygonsChosen, occlusionView.OccluderPolygonsCount * 2)

            // add those of its polygons that cover enough of the view to be ranked
            let coverages = occlusionView.OccluderPolygonCoverages
            occlusionView.OcclusionBuffer.GetPolygonCoverages (&model, occluder, cullMode, mirrored, coverages)
            for i in 0 .. dec occluder.PolygonLengths.Length do
                if coverages[i] >= Constants.Render.OccluderCoverageMin then
                    let rankedIndex = occlusionView.OccluderPolygonsRankedCount
                    if occlusionView.OccluderPolygonsRanked.Length = rankedIndex then
                        Array.Resize (&occlusionView.OccluderPolygonsRanked, rankedIndex * 2)
                        Array.Resize (&occlusionView.OccluderPolygonsRankedCoverages, rankedIndex * 2)
                    occlusionView.OccluderPolygonsRanked[rankedIndex] <- struct (index, polygonsIndex + i)
                    occlusionView.OccluderPolygonsRankedCoverages[rankedIndex] <- -coverages[i] // negated to descend
                    occlusionView.OccluderPolygonsRankedCount <- inc rankedIndex

    /// Gather occluders from static surfaces.
    /// NOTE: surfaces occlude by their geometry alone, so one whose user-defined pipeline moves or discards any of it
    /// may hide what's really in view. The same goes for pre-batches and terrains.
    static member private gatherOccluders occlusionView =
        for item in occlusionView.RenderTasks.DeferredStatic.Values do
            for entry in item do
                let surface = entry.Key.StaticSurface
                match surface.PhysicallyBasedGeometry.OccluderOpt with
                | ValueSome occluder ->
                    for struct (model, _, _, _, _, _, _) in entry.Value do
                        let bounds = surface.PhysicallyBasedGeometry.Bounds.Transform model
                        VulkanRenderer3d.tryAddOccluder (&model, entry.Key.Mirrored, surface.SurfaceMaterial.CullMode, bounds, occluder, occlusionView)
                | ValueNone -> ()

    /// Find the items of pre-batches that are in view, gathering occluders from them when they may occlude.
    static member private gatherPreBatchItems
        occluding (preBatches : Dictionary<string, Dictionary<Guid, struct (bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * Box3)>>) occlusionView =
        let struct (shadowing, obstruction, shadowLightType, shadowFrustum) =
            match occlusionView.RenderPass with
            | ShadowPass (_, _, shadowLightType, _, _, shadowFrustum) -> struct (true, false, shadowLightType, shadowFrustum)
            | ObstructionPass (_, _, _, obstructionFrustum) -> struct (true, true, DirectionalLight 0.0f, obstructionFrustum)
            | LightMapPass (_, _) | ReflectionPass (_, _) | NormalPass -> struct (false, false, DirectionalLight 0.0f, occlusionView.FrustumExterior)
        for item in preBatches.Values do
            for entry in item do
                let struct (mirrored, surface, preBatch, bounds) = entry.Value
                let occluderOpt = if occluding then surface.PhysicallyBasedGeometry.OccluderOpt else ValueNone
                let start = occlusionView.PreBatchItemsVisible.Count
                for i in 0 .. dec preBatch.Length do
                    let item = &preBatch[i]
                    let inView =
                        if shadowing
                        then VulkanRenderer3d.shouldRenderShadow (obstruction, shadowLightType, shadowFrustum, &item)
                        else
                            VulkanRenderer3d.shouldRender
                                occlusionView.FrustumInterior occlusionView.FrustumExterior occlusionView.RenderPass item.Presence item.Bounds
                    if inView then
                        occlusionView.PreBatchItemsVisible.Add i
                        match occluderOpt with
                        | ValueSome occluder ->
                            VulkanRenderer3d.tryAddOccluder
                                (&item.ModelMatrix, mirrored, surface.SurfaceMaterial.CullMode, item.Bounds, occluder, occlusionView)
                        | ValueNone -> ()
                occlusionView.PreBatchesVisible[preBatch] <- struct (bounds, start, occlusionView.PreBatchItemsVisible.Count - start)

    /// Draw the polygons of the gathered occluders that cover the most of the view into the occlusion buffer, passing
    /// over any occluder that others already hide.
    static member private drawOccluders occlusionView =

        // choose the polygons that cover the most of the view, ordering occluders by the greatest of theirs
        Array.Sort (occlusionView.OccluderPolygonsRankedCoverages, occlusionView.OccluderPolygonsRanked, 0, occlusionView.OccluderPolygonsRankedCount)
        Array.Clear (occlusionView.OccluderPolygonsChosen, 0, occlusionView.OccluderPolygonsCount)
        for i in 0 .. dec (min occlusionView.OccluderPolygonsRankedCount Constants.Render.OccluderPolygonsDrawnMax) do
            let struct (index, polygonIndex) = occlusionView.OccluderPolygonsRanked[i]
            let struct (_, _, _, _, occluder, polygonsIndex) = occlusionView.Occluders[index]
            if Array.IndexOf (occlusionView.OccluderPolygonsChosen, true, polygonsIndex, occluder.PolygonLengths.Length) = -1 then
                occlusionView.OccludersChosen.Add index
            occlusionView.OccluderPolygonsChosen[polygonIndex] <- true

        // draw the chosen polygons an occluder at a time
        for index in occlusionView.OccludersChosen do
            let struct (model, mirrored, cullMode, bounds, occluder, polygonsIndex) = occlusionView.Occluders[index]
            if not (occlusionView.OcclusionBuffer.IsOccluded bounds) then
                occlusionView.OcclusionBuffer.DrawOccluder (&model, occluder, cullMode, mirrored, occlusionView.OccluderPolygonsChosen, polygonsIndex)

    /// Find the horizon of the terrains around the eye.
    static member private findHorizon occlusionView =
        occlusionView.OcclusionHorizon.Clear (ValueOption.defaultValue v3Zero occlusionView.EyeCenterOpt)
        if occlusionView.EyeCenterOpt.IsSome then
            for item in occlusionView.RenderTasks.DeferredTerrains.Values do
                for struct (_, terrainGeometry) in item do
                    occlusionView.OcclusionHorizon.AddTerrain terrainGeometry.Heights
            occlusionView.OcclusionHorizon.Finish ()

    /// Leave out the items of pre-batches that are hidden behind occluders, checking them one by one only when their
    /// pre-batch isn't hidden as a whole.
    static member private cullOccludedPreBatchItems occlusionView =
        for entry in occlusionView.PreBatchesVisible do
            let struct (bounds, start, count) = entry.Value
            let occluded = count > 1 && OcclusionView.occludes bounds occlusionView
            for i in start .. dec (start + count) do
                if occluded || OcclusionView.occludes entry.Key[occlusionView.PreBatchItemsVisible[i]].Bounds occlusionView then
                    occlusionView.PreBatchItemsVisible[i] <- -1

    /// Cull what an occlusion view is of, removing the surfaces hidden from the eye. What's hidden in a shadow isn't
    /// removed aside from the items of pre-batches since shadow casters are kept to find whether they've changed.
    static member private cullOcclusionView occlusionView =
        occlusionView.PreBatchesVisible.Clear ()
        occlusionView.PreBatchItemsVisible.Clear ()
        occlusionView.Occluders.Clear ()
        occlusionView.OccludersChosen.Clear ()
        occlusionView.OccluderPolygonsCount <- 0
        occlusionView.OccluderPolygonsRankedCount <- 0
        occlusionView.OcclusionBuffer.Clear occlusionView.ViewProjection
        VulkanRenderer3d.gatherOccluders occlusionView
        VulkanRenderer3d.gatherPreBatchItems true occlusionView.RenderTasks.DeferredStaticPreBatches occlusionView
        VulkanRenderer3d.gatherPreBatchItems false occlusionView.RenderTasks.DeferredStaticClippedPreBatches occlusionView
        VulkanRenderer3d.drawOccluders occlusionView
        VulkanRenderer3d.findHorizon occlusionView
        VulkanRenderer3d.cullOccludedPreBatchItems occlusionView
        if occlusionView.RenderPass.IsNormalPass then VulkanRenderer3d.cullOccludedSurfaces occlusionView

    /// Add a view to those to be culled ahead of time this frame.
    /// NOTE: a view past the most allowed isn't added, getOcclusionViewOpt culling it once it's rendered instead.
    static member private addOcclusionView frustumInterior frustumExterior renderPass renderTasks viewProjection eyeCenterOpt renderer =
        if renderer.OcclusionViewsCount < Constants.Render.OcclusionViewsMax then
            if renderer.OcclusionViews.Count = renderer.OcclusionViewsCount then renderer.OcclusionViews.Add (OcclusionView.make ())
            OcclusionView.specify
                frustumInterior frustumExterior renderPass renderTasks viewProjection eyeCenterOpt
                renderer.OcclusionViews[renderer.OcclusionViewsCount]
            renderer.OcclusionViewsCount <- inc renderer.OcclusionViewsCount

    /// Find which shadows are to be rendered this frame, assigning each its place and checking once whether what it last
    /// rendered there is still up to date.
    static member private prepareShadows renderer =

        // clear shadows prepared last frame
        renderer.PreparedShadowTextures.Clear ()
        renderer.PreparedShadowMapFaces.Clear ()
        renderer.PreparedShadowCascades.Clear ()

        // advance the time by which shadow slots are used
        renderer.ShadowSlotsTime <- inc renderer.ShadowSlotsTime

        // collect shadowing spot and directional lights in the order World prioritized their shadows
        let spotAndDirectionalLightsArray =
            SortableLight.collectShadowingLightsIntoArray
                Constants.Render.ShadowTexturesMax (fun lightType -> lightType = 1 || lightType = 2)
                renderer.ShadowLightIdList renderer.LightsDesiringShadows
            |> Array.filter (fun struct (_, _, _, _, lightDesireShadows) -> renderer.RendererConfig.LightShadowingEnabled && lightDesireShadows = 1)

        // assign each spot and directional light a shadow texture, keeping the one it holds so its shadow can be reused
        let shadowTextureIndices =
            ShadowSlot.assign
                (Array.map (fun struct (lightId, _, _, _, _) -> lightId) spotAndDirectionalLightsArray)
                renderer.ShadowSlotsTime renderer.ShadowTextureSlots

        // prepare each shadow texture, which is drawn unless its slot holds it already
        for i in 0 .. dec spotAndDirectionalLightsArray.Length do
            let struct (lightId, lightOrigin, lightCutoff, lightConeOuter, _) = spotAndDirectionalLightsArray[i]
            let shadowTextureIndex = shadowTextureIndices[i]
            for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
                match renderPass with
                | ShadowPass (shadowLightId, None, _, _, _, _) when lightId = shadowLightId ->
                    let struct (renderTasks, casterHash) = VulkanRenderer3d.getShadowTasks renderPass renderTasks renderer
                    let shouldDraw =
                        renderer.LightShadowConfigChanged ||
                        renderer.RendererConfigChanged ||
                        not (ShadowSlot.holds 0 renderPass casterHash renderer.ShadowTextureSlots[shadowTextureIndex])
                    renderer.PreparedShadowTextures.Add
                        { ShadowRenderPass = renderPass
                          ShadowRenderTasks = renderTasks
                          ShadowCasterHash = casterHash
                          ShadowLightOrigin = lightOrigin
                          ShadowLightCutoff = lightCutoff
                          ShadowLightConeOuter = lightConeOuter
                          ShadowIndex = shadowTextureIndex
                          ShadowShouldDraw = shouldDraw }
                | _ -> ()

        // collect shadowing point lights in the order World prioritized their shadows
        let pointLightsArray =
            SortableLight.collectShadowingLightsIntoArray
                Constants.Render.ShadowMapsMax (fun lightType -> lightType = 0)
                renderer.ShadowLightIdList renderer.LightsDesiringShadows
            |> Array.filter (fun struct (_, _, _, _, lightDesireShadows) -> renderer.RendererConfig.LightShadowingEnabled && lightDesireShadows = 1)

        // assign each point light a shadow map, keeping the one it holds so its shadow can be reused
        let shadowMapIndices =
            ShadowSlot.assign
                (Array.map (fun struct (lightId, _, _, _, _) -> lightId) pointLightsArray)
                renderer.ShadowSlotsTime renderer.ShadowMapSlots

        // prepare each shadow map face, which is drawn unless its slot holds it already
        for i in 0 .. dec pointLightsArray.Length do
            let struct (lightId, lightOrigin, lightCutoff, lightConeOuter, _) = pointLightsArray[i]
            let shadowMapIndex = shadowMapIndices[i]
            for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
                match renderPass with
                | ShadowPass (shadowLightId, Some (shadowFace, _, _), _, _, _, _) when lightId = shadowLightId ->
                    let struct (renderTasks, casterHash) = VulkanRenderer3d.getShadowTasks renderPass renderTasks renderer
                    let shouldDraw =
                        renderer.LightShadowConfigChanged ||
                        renderer.RendererConfigChanged ||
                        not (ShadowSlot.holds shadowFace renderPass casterHash renderer.ShadowMapSlots[shadowMapIndex])
                    renderer.PreparedShadowMapFaces.Add
                        { ShadowRenderPass = renderPass
                          ShadowRenderTasks = renderTasks
                          ShadowCasterHash = casterHash
                          ShadowLightOrigin = lightOrigin
                          ShadowLightCutoff = lightCutoff
                          ShadowLightConeOuter = lightConeOuter
                          ShadowIndex = shadowMapIndex
                          ShadowShouldDraw = shouldDraw }
                | _ -> ()

        // collect cascaded lights in the order World prioritized their shadows
        let cascadedLightsArray =
            SortableLight.collectShadowingLightsIntoArray
                Constants.Render.ShadowCascadesMax (fun lightType -> lightType = 3)
                renderer.ShadowLightIdList renderer.LightsDesiringShadows

        // sort cascaded lights so that shadows that have the possibility of cache reuse come to the front
        // NOTE: this approach has O(n^2) complexity altho perhaps it could be optimized.
        let cascadedLightsArray =
            Array.sortBy (fun struct (id, _, _, _, _) ->
                renderer.RenderPasses2.Pairs
                |> Seq.choose (fun (renderPass, renderTasks) -> match renderPass with ShadowPass (id2, indexInfoOpt, _, _, _, _) when id2 = id && indexInfoOpt.IsSome -> renderTasks.ShadowBufferIndexOpt | _ -> None)
                |> Seq.headOrDefault Int32.MaxValue
                :> IComparable) // OPTIMIZATION: boxing here to avoid it downstream.
                cascadedLightsArray

        // prepare each shadow cascade, which is drawn unless its buffer holds it already
        // NOTE: this behavior completely DEPENDS on shadow index messages for a shadow cascade being received and
        // processed in numerical order.
        let mutable shadowCascadeBufferIndex = 0
        for struct (lightId, lightOrigin, lightCutoff, lightConeOuter, lightDesireShadows) in cascadedLightsArray do
            if renderer.RendererConfig.LightShadowingEnabled && lightDesireShadows = 1 then
                for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
                    match renderPass with
                    | ShadowPass (shadowLightId, Some (shadowCascadeLevel, _, _), _, _, _, _) when
                        lightId = shadowLightId && shadowCascadeLevel < Constants.Render.ShadowCascadeLevels && shadowCascadeBufferIndex < Constants.Render.ShadowCascadesMax ->
                        let shouldDraw =
                            match (renderer.RenderPasses2.TryGetValue renderPass : bool * RenderTasks) with
                            | (true, renderTasksCached) ->
                                not (Option.contains (shadowCascadeBufferIndex + Constants.Render.ShadowTexturesMax) renderTasksCached.ShadowBufferIndexOpt) ||
                                not (RenderTasks.shadowUpToDate renderer.LightShadowConfigChanged renderer.RendererConfigChanged renderTasks renderTasksCached)
                            | (_, _) -> true
                        renderer.PreparedShadowCascades.Add
                            { ShadowRenderPass = renderPass
                              ShadowRenderTasks = renderTasks
                              ShadowCasterHash = 0L
                              ShadowLightOrigin = lightOrigin
                              ShadowLightCutoff = lightCutoff
                              ShadowLightConeOuter = lightConeOuter
                              ShadowIndex = shadowCascadeBufferIndex
                              ShadowShouldDraw = shouldDraw }
                        if shadowCascadeLevel = dec Constants.Render.ShadowCascadeLevels then
                            shadowCascadeBufferIndex <- inc shadowCascadeBufferIndex
                    | _ -> ()

    /// Add the view of a shadow to those to be culled ahead of time this frame unless it's up to date or has no
    /// casters.
    /// NOTE: the view must be computed just as it is when the shadow is rendered since getOcclusionViewOpt finds it by
    /// its matrix.
    static member private addShadowOcclusionView (shadow : PreparedShadow) renderer =
        if shadow.ShadowShouldDraw && not (RenderTasks.shadowEmpty shadow.ShadowRenderTasks) then
            match shadow.ShadowRenderPass with
            | ShadowPass (_, faceInfoOpt, shadowLightType, _, shadowRotation, shadowFrustum) ->
                let struct (shadowView, shadowProjection) =
                    match faceInfoOpt with
                    | Some (_, shadowView, shadowProjection) -> struct (shadowView, shadowProjection)
                    | None ->
                        let struct (shadowView, shadowProjection, _) =
                            VulkanRenderer3d.getShadowTextureView
                                shadow.ShadowLightOrigin shadow.ShadowLightCutoff shadow.ShadowLightConeOuter shadowLightType shadowRotation
                        struct (shadowView, shadowProjection)
                VulkanRenderer3d.addOcclusionView
                    shadowFrustum shadowFrustum shadow.ShadowRenderPass shadow.ShadowRenderTasks (shadowView * shadowProjection) ValueNone renderer
            | _ -> ()

    /// Cull the views that are to be rendered this frame, all at the same time, returning once every one is culled.
    static member private cullOcclusionViews
        frustumInterior frustumExterior eyeCenter (eyeView : Matrix4x4) (eyeProjection : Matrix4x4) renderGeometry renderer =
        renderer.OcclusionViewsCount <- 0
        if renderer.RendererConfig.OcclusionCullingEnabled && renderer.LightingConfig.OcclusionCullingEnabled then

            // add the view of the eye
            if renderGeometry then
                let normalTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
                VulkanRenderer3d.addOcclusionView
                    frustumInterior frustumExterior NormalPass normalTasks (eyeView * eyeProjection) (ValueSome eyeCenter) renderer

            // add the view of the obstruction pass
            for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
                match renderPass with
                | ObstructionPass (None, obstructionView, obstructionProjection, obstructionFrustum) ->
                    VulkanRenderer3d.addOcclusionView
                        obstructionFrustum obstructionFrustum renderPass renderTasks (obstructionView * obstructionProjection) ValueNone renderer
                | _ -> ()

            // add the views of the shadows that are to be drawn
            for shadow in renderer.PreparedShadowTextures do VulkanRenderer3d.addShadowOcclusionView shadow renderer
            for shadow in renderer.PreparedShadowMapFaces do VulkanRenderer3d.addShadowOcclusionView shadow renderer
            for shadow in renderer.PreparedShadowCascades do VulkanRenderer3d.addShadowOcclusionView shadow renderer

            // cull views
            if renderer.OcclusionViewsCount > 1 && not Constants.Engine.RunSynchronously then
                Parallel.For (0, renderer.OcclusionViewsCount, fun i -> VulkanRenderer3d.cullOcclusionView renderer.OcclusionViews[i]) |> ignore<ParallelLoopResult>
            else
                for i in 0 .. dec renderer.OcclusionViewsCount do
                    VulkanRenderer3d.cullOcclusionView renderer.OcclusionViews[i]

    /// Get the occlusion view of a pass that's being rendered when culling by occlusion, culling it now when it wasn't
    /// culled ahead of time.
    static member private getOcclusionViewOpt frustumInterior frustumExterior renderPass renderTasks viewProjection eyeCenterOpt renderer =
        if renderer.RendererConfig.OcclusionCullingEnabled && renderer.LightingConfig.OcclusionCullingEnabled then
            let mutable occlusionViewOpt = ValueNone
            let mutable i = 0
            while occlusionViewOpt.IsNone && i < renderer.OcclusionViewsCount do
                let occlusionView = renderer.OcclusionViews[i]
                if  refEq occlusionView.RenderTasks renderTasks &&
                    occlusionView.ViewProjection = viewProjection &&
                    RenderPass.equals occlusionView.RenderPass renderPass then
                    occlusionViewOpt <- ValueSome occlusionView
                i <- inc i
            if occlusionViewOpt.IsNone then
                VulkanRenderer3d.beginTiming "Occlusion Culling" true renderer
                OcclusionView.specify
                    frustumInterior frustumExterior renderPass renderTasks viewProjection eyeCenterOpt
                    renderer.OcclusionViewUnprepared
                VulkanRenderer3d.cullOcclusionView renderer.OcclusionViewUnprepared
                occlusionViewOpt <- ValueSome renderer.OcclusionViewUnprepared
                VulkanRenderer3d.endTiming true renderer
            occlusionViewOpt
        else ValueNone

    /// Render the instances of a surface into a shadow, leaving out those hidden from the light.
    static member private renderPhysicallyBasedShadowSurfaces
        cubeMapFace occlusionViewOpt morphTargetWeights bones (parameters : struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List) mirrored (surface : PhysicallyBasedSurface)
        uniformsDescriptorSet pipeline renderer =

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while parameters.Count * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit parameters to instance fields
        // NOTE: parameters are left as they are since they're compared against to find whether a shadow has changed.
        let mutable i = 0
        for j in 0 .. dec parameters.Count do
            let struct (model, _, _, _, bounds, _, _) = parameters[j]
            if not (OcclusionView.isOccluded bounds occlusionViewOpt) then
                model.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
                i <- inc i

        // draw deferred surfaces
        PhysicallyBased.drawPhysicallyBasedShadowSurfaces
            cubeMapFace morphTargetWeights bones i renderer.InstanceFields mirrored surface.SurfaceMaterial surface.PhysicallyBasedGeometry
            uniformsDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// Render the items of a pre-batch that cast into a shadow or obstruction pass, leaving out those hidden from the
    /// light.
    /// NOTE: items are checked against the frustum here only when there's no occlusion view, which has checked them
    /// already otherwise.
    static member private renderPhysicallyBasedShadowSurfacePreBatch
        obstruction shadowLightType (shadowFrustum : Frustum) occlusionViewOpt morphTargetWeights bones (parameters : StaticModelSurfacePreBatchItem array) mirrored (surface : PhysicallyBasedSurface)
        uniformsDescriptorSet pipeline renderer =

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while parameters.Length * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit parameters to instance fields
        let itemsVisibleOpt = OcclusionView.tryGetPreBatchItemsVisible parameters occlusionViewOpt
        let itemsCount = match itemsVisibleOpt with ValueSome struct (_, _, count) -> count | ValueNone -> parameters.Length
        let mutable i = 0
        for j in 0 .. dec itemsCount do
            let itemIndex = match itemsVisibleOpt with ValueSome struct (itemsVisible, start, _) -> itemsVisible[start + j] | ValueNone -> j
            if  itemIndex >= 0 &&
                (itemsVisibleOpt.IsSome || VulkanRenderer3d.shouldRenderShadow (obstruction, shadowLightType, shadowFrustum, &parameters[itemIndex])) then
                let item = &parameters[itemIndex]
                item.ModelMatrix.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
                i <- inc i

        // draw shadow surfaces
        PhysicallyBased.drawPhysicallyBasedShadowSurfaces
            shadowLightType.ShadowsUseCubeMap morphTargetWeights bones i renderer.InstanceFields mirrored surface.SurfaceMaterial surface.PhysicallyBasedGeometry
            uniformsDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// Render the items of a foliage pre-batch that cast into a shadow or obstruction pass, along with the shared settings
    /// by which they fade between levels of detail and by which impostors are placed.
    /// NOTE: items aren't checked for occlusion one by one since there are so many that it costs more than it saves.
    static member private renderPhysicallyBasedShadowFoliagePreBatch
        obstruction eye3dCenter shadowLightType (shadowFrustum : Frustum) (propertiesOverride : MaterialProperties voption) (parameters : StaticModelSurfacePreBatchItem array)
        (surface : PhysicallyBasedSurface) uniformsDescriptorSet pipeline renderer =

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while parameters.Length * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit parameters to instance fields, including every shared setting since instance fields left unset would keep
        // what the last draw to use them set
        let sharedSetting0Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting0Opt | ValueNone -> ValueNone
        let sharedSetting1Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting1Opt | ValueNone -> ValueNone
        let sharedSetting2Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting2Opt | ValueNone -> ValueNone
        let sharedSetting3Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting3Opt | ValueNone -> ValueNone
        let sharedSetting4Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting4Opt | ValueNone -> ValueNone
        let sharedSetting5Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting5Opt | ValueNone -> ValueNone
        let sharedSetting6Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting6Opt | ValueNone -> ValueNone
        let sharedSetting7Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting7Opt | ValueNone -> ValueNone
        let lodEnd = ValueOption.defaultValue Single.NegativeInfinity sharedSetting5Override
        let drawDistance = ValueOption.defaultValue Single.NegativeInfinity sharedSetting6Override
        let mutable i = 0
        for j in 0 .. dec parameters.Length do
            let item = &parameters[j]
            if  VulkanRenderer3d.shouldRenderFoliage (eye3dCenter, lodEnd, drawDistance, &item) &&
                VulkanRenderer3d.shouldRenderShadow (obstruction, shadowLightType, shadowFrustum, &item) then
                item.ModelMatrix.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
                let sharedSetting0 =
                    match sharedSetting0Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting0
                let sharedSetting1 =
                    match sharedSetting1Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting1
                let sharedSetting2 =
                    match sharedSetting2Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting2
                let sharedSetting3 =
                    match sharedSetting3Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting3
                let sharedSetting4 =
                    match sharedSetting4Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting4
                let sharedSetting5 =
                    match sharedSetting5Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting5
                let sharedSetting6 =
                    match sharedSetting6Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting6
                let sharedSetting7 =
                    match sharedSetting7Override with
                    | ValueSome value -> value
                    | ValueNone -> match item.MaterialProperties.SharedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting7
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 36] <- sharedSetting0
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 37] <- sharedSetting1
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 38] <- sharedSetting2
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 39] <- sharedSetting3
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 40] <- sharedSetting4
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 41] <- sharedSetting5
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 42] <- sharedSetting6
                renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 43] <- sharedSetting7
                i <- inc i

        // draw shadow surfaces
        PhysicallyBased.drawPhysicallyBasedShadowFoliageSurfaces
            shadowLightType.ShadowsUseCubeMap i renderer.InstanceFields surface.SurfaceMaterial renderer.MaterialSamplers[2] surface.PhysicallyBasedGeometry
            uniformsDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// End rendering a shadow.
    static member private endPhysicallyBasedShadow context =
        PhysicallyBased.endPhysicallyBasedShadow context

    /// Begin rendering deferred surfaces to the geometry textures, getting the descriptor sets of the eye and samplers.
    static member private beginPhysicallyBasedDeferredSurfaces
        eyeCenter view projection materialSamplers loadOperation colorAttachments depthAttachment resolution renderPassIndex pipeline renderer =
        PhysicallyBased.beginPhysicallyBasedDeferredSurfaces
            eyeCenter view projection materialSamplers loadOperation colorAttachments depthAttachment resolution renderPassIndex pipeline renderer.VulkanContext

    /// Render the instances of a surface to the geometry textures, each instance's material properties falling back to
    /// the surface's where unset.
    /// NOTE: instances aren't checked for occlusion here since those hidden from the eye are removed ahead of time.
    static member private renderPhysicallyBasedDeferredSurfaces
        morphTargetWeights bones (parameters : struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List) mirrored (surface : PhysicallyBasedSurface)
        eyeDescriptorSet samplerDescriptorSet pipeline renderer =
                                                                      
        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while parameters.Count * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit parameters to instance fields
        for i in 0 .. dec parameters.Count do
            let struct (model, _, static_, _, _, texCoordsOffset, properties) = parameters[i]
            model.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16] <- texCoordsOffset.Min.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 1] <- texCoordsOffset.Min.Y
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 2] <- texCoordsOffset.Min.X + texCoordsOffset.Size.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 3] <- texCoordsOffset.Min.Y + texCoordsOffset.Size.Y
            let albedo = match properties.AlbedoOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Albedo
            let roughness = match properties.RoughnessOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Roughness
            let metallic = match properties.MetallicOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Metallic
            let ambientOcclusion = match properties.AmbientOcclusionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.AmbientOcclusion
            let emission = match properties.EmissionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Emission
            let ignoreLightMaps = match properties.IgnoreLightMapsOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.IgnoreLightMaps
            let finenessOffset = match properties.FinenessOffsetOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.FinenessOffset
            let scatterType = match properties.ScatterTypeOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.ScatterType
            let sharedSetting0 = match properties.SharedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting0
            let sharedSetting1 = match properties.SharedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting1
            let sharedSetting2 = match properties.SharedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting2
            let sharedSetting3 = match properties.SharedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting3
            let sharedSetting4 = match properties.SharedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting4
            let sharedSetting5 = match properties.SharedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting5
            let sharedSetting6 = match properties.SharedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting6
            let sharedSetting7 = match properties.SharedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting7
            let userDefinedSetting0 = match properties.UserDefinedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting0
            let userDefinedSetting1 = match properties.UserDefinedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting1
            let userDefinedSetting2 = match properties.UserDefinedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting2
            let userDefinedSetting3 = match properties.UserDefinedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting3
            let userDefinedSetting4 = match properties.UserDefinedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting4
            let userDefinedSetting5 = match properties.UserDefinedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting5
            let userDefinedSetting6 = match properties.UserDefinedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting6
            let userDefinedSetting7 = match properties.UserDefinedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting7
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20] <- albedo.R
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 1] <- albedo.G
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 2] <- albedo.B
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 3] <- albedo.A
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24] <- roughness
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 1] <- metallic
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 2] <- ambientOcclusion
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 3] <- emission
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 28] <- if ignoreLightMaps then 1.0f else 0.0f
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 29] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 30] <- if static_ then 1.0f else 0.0f
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 31] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 32] <- finenessOffset
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 33] <- scatterType.Enumerate
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 34] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 35] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 36] <- sharedSetting0
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 37] <- sharedSetting1
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 38] <- sharedSetting2
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 39] <- sharedSetting3
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 40] <- sharedSetting4
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 41] <- sharedSetting5
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 42] <- sharedSetting6
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 43] <- sharedSetting7
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 44] <- userDefinedSetting0
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 45] <- userDefinedSetting1
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 46] <- userDefinedSetting2
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 47] <- userDefinedSetting3
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 48] <- userDefinedSetting4
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 49] <- userDefinedSetting5
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 50] <- userDefinedSetting6
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 51] <- userDefinedSetting7

        // draw deferred surfaces
        PhysicallyBased.drawPhysicallyBasedDeferredSurfaces
            morphTargetWeights bones parameters.Count renderer.InstanceFields mirrored surface.SurfaceMaterial surface.PhysicallyBasedGeometry
            eyeDescriptorSet samplerDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// Render the items of a pre-batch in a range of the given order to the geometry textures. Material properties come
    /// from the override, then the item, then the surface.
    /// NOTE: items aren't checked against the frustum here, so the order must leave out those that aren't in view.
    static member private renderPhysicallyBasedDeferredSurfacePreBatch
        morphTargetWeights bones (parameters : StaticModelSurfacePreBatchItem array)
        (order : int array) (orderStart : int) (orderCount : int)
        (propertiesOverride : MaterialProperties voption) (mirrored : bool) (surface : PhysicallyBasedSurface)
        eyeDescriptorSet samplerDescriptorSet pipeline renderer =

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while orderCount * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // extract override material properties once for the whole pre-batch, leaving each unset when there's no override
        let albedoOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.AlbedoOpt | ValueNone -> ValueNone
        let roughnessOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.RoughnessOpt | ValueNone -> ValueNone
        let metallicOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.MetallicOpt | ValueNone -> ValueNone
        let ambientOcclusionOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.AmbientOcclusionOpt | ValueNone -> ValueNone
        let emissionOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.EmissionOpt | ValueNone -> ValueNone
        let ignoreLightMapsOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.IgnoreLightMapsOpt | ValueNone -> ValueNone
        let finenessOffsetOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.FinenessOffsetOpt | ValueNone -> ValueNone
        let scatterTypeOverride = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.ScatterTypeOpt | ValueNone -> ValueNone
        let sharedSetting0Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting0Opt | ValueNone -> ValueNone
        let sharedSetting1Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting1Opt | ValueNone -> ValueNone
        let sharedSetting2Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting2Opt | ValueNone -> ValueNone
        let sharedSetting3Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting3Opt | ValueNone -> ValueNone
        let sharedSetting4Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting4Opt | ValueNone -> ValueNone
        let sharedSetting5Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting5Opt | ValueNone -> ValueNone
        let sharedSetting6Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting6Opt | ValueNone -> ValueNone
        let sharedSetting7Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.SharedSetting7Opt | ValueNone -> ValueNone
        let userDefinedSetting0Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting0Opt | ValueNone -> ValueNone
        let userDefinedSetting1Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting1Opt | ValueNone -> ValueNone
        let userDefinedSetting2Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting2Opt | ValueNone -> ValueNone
        let userDefinedSetting3Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting3Opt | ValueNone -> ValueNone
        let userDefinedSetting4Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting4Opt | ValueNone -> ValueNone
        let userDefinedSetting5Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting5Opt | ValueNone -> ValueNone
        let userDefinedSetting6Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting6Opt | ValueNone -> ValueNone
        let userDefinedSetting7Override = match propertiesOverride with ValueSome propertiesOverride -> propertiesOverride.UserDefinedSetting7Opt | ValueNone -> ValueNone

        // blit parameters to instance fields
        for i in 0 .. dec orderCount do
            let item = &parameters[order[orderStart + i]]
            item.ModelMatrix.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16] <- item.Inset.Min.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 1] <- item.Inset.Min.Y
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 2] <- item.Inset.Min.X + item.Inset.Size.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 3] <- item.Inset.Min.Y + item.Inset.Size.Y
            let albedo =
                match albedoOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.AlbedoOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Albedo
            let roughness =
                match roughnessOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.RoughnessOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Roughness
            let metallic =
                match metallicOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.MetallicOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Metallic
            let ambientOcclusion =
                match ambientOcclusionOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.AmbientOcclusionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.AmbientOcclusion
            let emission =
                match emissionOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.EmissionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Emission
            let ignoreLightMaps =
                match ignoreLightMapsOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.IgnoreLightMapsOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.IgnoreLightMaps
            let finenessOffset =
                match finenessOffsetOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.FinenessOffsetOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.FinenessOffset
            let scatterType =
                match scatterTypeOverride with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.ScatterTypeOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.ScatterType
            let sharedSetting0 =
                match sharedSetting0Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting0
            let sharedSetting1 =
                match sharedSetting1Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting1
            let sharedSetting2 =
                match sharedSetting2Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting2
            let sharedSetting3 =
                match sharedSetting3Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting3
            let sharedSetting4 =
                match sharedSetting4Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting4
            let sharedSetting5 =
                match sharedSetting5Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting5
            let sharedSetting6 =
                match sharedSetting6Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting6
            let sharedSetting7 =
                match sharedSetting7Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.SharedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SharedSetting7
            let userDefinedSetting0 =
                match userDefinedSetting0Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting0
            let userDefinedSetting1 =
                match userDefinedSetting1Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting1
            let userDefinedSetting2 =
                match userDefinedSetting2Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting2
            let userDefinedSetting3 =
                match userDefinedSetting3Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting3
            let userDefinedSetting4 =
                match userDefinedSetting4Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting4
            let userDefinedSetting5 =
                match userDefinedSetting5Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting5
            let userDefinedSetting6 =
                match userDefinedSetting6Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting6
            let userDefinedSetting7 =
                match userDefinedSetting7Override with
                | ValueSome value -> value
                | ValueNone -> match item.MaterialProperties.UserDefinedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting7
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20] <- albedo.R
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 1] <- albedo.G
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 2] <- albedo.B
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 3] <- albedo.A
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24] <- roughness
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 1] <- metallic
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 2] <- ambientOcclusion
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 3] <- emission
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 28] <- if ignoreLightMaps then 1.0f else 0.0f
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 29] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 30] <- if item.Static then 1.0f else 0.0f
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 31] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 32] <- finenessOffset
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 33] <- scatterType.Enumerate
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 34] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 35] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 36] <- sharedSetting0
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 37] <- sharedSetting1
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 38] <- sharedSetting2
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 39] <- sharedSetting3
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 40] <- sharedSetting4
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 41] <- sharedSetting5
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 42] <- sharedSetting6
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 43] <- sharedSetting7
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 44] <- userDefinedSetting0
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 45] <- userDefinedSetting1
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 46] <- userDefinedSetting2
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 47] <- userDefinedSetting3
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 48] <- userDefinedSetting4
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 49] <- userDefinedSetting5
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 50] <- userDefinedSetting6
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 51] <- userDefinedSetting7

        // draw deferred surfaces
        PhysicallyBased.drawPhysicallyBasedDeferredSurfaces
            morphTargetWeights bones orderCount renderer.InstanceFields mirrored surface.SurfaceMaterial surface.PhysicallyBasedGeometry
            eyeDescriptorSet samplerDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// Remove the surfaces hidden behind occluders, aside from those in pre-batches.
    static member private cullOccludedSurfaces occlusionView =
        let renderTasks = occlusionView.RenderTasks
        for item in renderTasks.DeferredStatic.Values do
            for entry in item do
                VulkanRenderer3d.cullOccludedModels entry.Value occlusionView
        for item in renderTasks.DeferredStaticClipped.Values do
            for entry in item do
                VulkanRenderer3d.cullOccludedModels entry.Value occlusionView
        for item in renderTasks.DeferredAnimated.Values do
            for entry in item do
                VulkanRenderer3d.cullOccludedModels entry.Value occlusionView
        let forward = renderTasks.Forward
        let mutable count = 0
        for i in 0 .. dec forward.Count do
            let struct (_, _, _, _, _, bounds, _, _, _, _, _) = forward[i]
            if not (OcclusionView.occludes bounds occlusionView) then
                forward[count] <- forward[i]
                count <- inc count
        forward.RemoveRange (count, forward.Count - count)

    /// Remove the instances of a surface that are hidden behind occluders, keeping the order of the rest.
    static member private cullOccludedModels
        (parameters : struct (Matrix4x4 * bool * bool * Presence * Box3 * Box2 * MaterialProperties) List) occlusionView =
        let mutable count = 0
        for i in 0 .. dec parameters.Count do
            let struct (_, _, _, _, bounds, _, _) = parameters[i]
            if not (OcclusionView.occludes bounds occlusionView) then
                parameters[count] <- parameters[i]
                count <- inc count
        parameters.RemoveRange (count, parameters.Count - count)

    /// Render deferred surface pre-batches front to back, their items nearest first and the pre-batches by their nearest
    /// items, so that early depth testing rejects more of the fragments hidden behind what's already drawn.
    static member private renderPhysicallyBasedDeferredSurfacePreBatchesSorted
        frustumInterior frustumExterior renderPass occlusionViewOpt (eyeCenter : Vector3) (eyeForward : Vector3)
        (preBatches : Dictionary<Guid, struct (bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * Box3)>)
        eyeDescriptorSet samplerDescriptorSet pipeline renderer =

        // sort the visible items of each pre-batch by depth
        let sortBuffer = renderer.DeferredPreBatchesSortBuffer
        sortBuffer.Clear ()
        let mutable itemCount = 0
        for entry in preBatches do
            let struct (mirrored, surface, preBatch, _) = entry.Value

            // ensure we have large enough item order and depth arrays
            let mutable length = renderer.DeferredPreBatchItemsOrder.Length
            while itemCount + preBatch.Length > length do length <- length * 2
            if renderer.DeferredPreBatchItemsOrder.Length < length then
                let order = Array.zeroCreate<int> length
                let depths = Array.zeroCreate<single> length
                Array.blit renderer.DeferredPreBatchItemsOrder 0 order 0 itemCount
                Array.blit renderer.DeferredPreBatchItemsDepths 0 depths 0 itemCount
                renderer.DeferredPreBatchItemsOrder <- order
                renderer.DeferredPreBatchItemsDepths <- depths

            // cull and sort items
            let itemStart = itemCount
            let itemsVisibleOpt = OcclusionView.tryGetPreBatchItemsVisible preBatch occlusionViewOpt
            let itemsCount = match itemsVisibleOpt with ValueSome struct (_, _, count) -> count | ValueNone -> preBatch.Length
            for i in 0 .. dec itemsCount do
                let itemIndex = match itemsVisibleOpt with ValueSome struct (itemsVisible, start, _) -> itemsVisible[start + i] | ValueNone -> i
                if  itemIndex >= 0 &&
                    (itemsVisibleOpt.IsSome ||
                     VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass preBatch[itemIndex].Presence preBatch[itemIndex].Bounds) then
                    let item = &preBatch[itemIndex]
                    renderer.DeferredPreBatchItemsOrder[itemCount] <- itemIndex
                    renderer.DeferredPreBatchItemsDepths[itemCount] <- (item.Bounds.Center - eyeCenter).Dot eyeForward
                    itemCount <- inc itemCount
            let preBatchItemCount = itemCount - itemStart
            if preBatchItemCount > 0 then
                Array.Sort (renderer.DeferredPreBatchItemsDepths, renderer.DeferredPreBatchItemsOrder, itemStart, preBatchItemCount)
                sortBuffer.Add struct (renderer.DeferredPreBatchItemsDepths[itemStart], mirrored, surface, preBatch, itemStart, preBatchItemCount)

        // render pre-batches nearest first
        sortBuffer.Sort renderer.DeferredPreBatchesComparer
        for struct (_, mirrored, surface, preBatch, itemStart, preBatchItemCount) in sortBuffer do
            VulkanRenderer3d.renderPhysicallyBasedDeferredSurfacePreBatch
                [||] [||] preBatch renderer.DeferredPreBatchItemsOrder itemStart preBatchItemCount
                ValueNone mirrored surface eyeDescriptorSet samplerDescriptorSet pipeline renderer

    /// Render the items of a foliage pre-batch in view that show at its level of detail to the geometry textures.
    static member private renderPhysicallyBasedDeferredFoliagePreBatch
        frustumInterior frustumExterior renderPass eyeCenter (propertiesOverride : MaterialProperties voption)
        (preBatch : StaticModelSurfacePreBatchItem array) surface eyeDescriptorSet samplerDescriptorSet pipeline renderer =

        // ensure we have a large enough item order array
        let mutable length = renderer.DeferredPreBatchItemsOrder.Length
        while preBatch.Length > length do length <- length * 2
        if renderer.DeferredPreBatchItemsOrder.Length < length then
            renderer.DeferredPreBatchItemsOrder <- Array.zeroCreate<int> length
            renderer.DeferredPreBatchItemsDepths <- Array.zeroCreate<single> length

        // cull items
        let lodEndOpt = match propertiesOverride with ValueSome properties -> properties.SharedSetting5Opt | ValueNone -> ValueNone
        let drawDistanceOpt = match propertiesOverride with ValueSome properties -> properties.SharedSetting6Opt | ValueNone -> ValueNone
        let lodEnd = ValueOption.defaultValue Single.NegativeInfinity lodEndOpt
        let drawDistance = ValueOption.defaultValue Single.NegativeInfinity drawDistanceOpt
        let mutable itemCount = 0
        for i in 0 .. dec preBatch.Length do
            let item = &preBatch[i]
            if  VulkanRenderer3d.shouldRenderFoliage (eyeCenter, lodEnd, drawDistance, &item) &&
                VulkanRenderer3d.shouldRender frustumInterior frustumExterior renderPass item.Presence item.Bounds then
                renderer.DeferredPreBatchItemsOrder[itemCount] <- i
                itemCount <- inc itemCount

        // render the rest in their own order
        if itemCount > 0 then
            VulkanRenderer3d.renderPhysicallyBasedDeferredSurfacePreBatch
                [||] [||] preBatch renderer.DeferredPreBatchItemsOrder 0 itemCount
                propertiesOverride false surface eyeDescriptorSet samplerDescriptorSet pipeline renderer

    /// End rendering deferred surfaces.
    static member private endPhysicallyBasedDeferredSurfaces pipeline context =
        PhysicallyBased.endPhysicallyBasedDeferredSurfaces pipeline context

    /// Begin rendering forward surfaces or water to the depth and composition attachments, getting the descriptor sets
    /// of the uniforms and samplers.
    static member private beginPhysicallyBasedForwardSurfaces
        eyeCenter view projection lightCutoffMargin lightAmbientColor lightAmbientBrightness lightShadowSamples lightShadowBias lightShadowSampleScalar lightShadowExponent lightShadowExponents lightShadowDensity
        foggingBaseHeight foggingHeightFalloff distanceFogEnabled distanceFogType distanceFogStart distanceFogFinish distanceFogDensity distanceFogColor ssvfEnabled ssvfIntensity ssvfSteps ssvfAsymmetry ssrrEnabled ssrrIntensity ssrrDetail ssrrRefinementsMax ssrrRayThickness ssrrDistanceCutoff ssrrDistanceCutoffMargin ssrrEdgeHorizontalMargin ssrrEdgeVerticalMargin shadowNear
        depthTexture colorTexture brdfTexture irradianceMap environmentFilterMap materialSamplers colorAttachments depthAttachment resolution renderPass pipeline context =
        PhysicallyBased.beginPhysicallyBasedForwardSurfaces
            eyeCenter view projection lightCutoffMargin lightAmbientColor lightAmbientBrightness lightShadowSamples lightShadowBias lightShadowSampleScalar lightShadowExponent lightShadowExponents lightShadowDensity
            foggingBaseHeight foggingHeightFalloff distanceFogEnabled distanceFogType distanceFogStart distanceFogFinish distanceFogDensity distanceFogColor ssvfEnabled ssvfIntensity ssvfSteps ssvfAsymmetry ssrrEnabled ssrrIntensity ssrrDetail ssrrRefinementsMax ssrrRayThickness ssrrDistanceCutoff ssrrDistanceCutoffMargin ssrrEdgeHorizontalMargin ssrrEdgeVerticalMargin shadowNear
            depthTexture colorTexture brdfTexture irradianceMap environmentFilterMap materialSamplers colorAttachments depthAttachment resolution renderPass pipeline context

    /// Render the instances of a surface to the depth and composition attachments, lighting them as they're drawn with
    /// the given light maps and lights.
    /// NOTE: forward surfaces have instance fields of their own in place of some that deferred surfaces use, such as
    /// subsurface cutoff in place of fineness offset.
    static member private renderPhysicallyBasedForwardSurfaces
        morphTargetWeights bonesArrays (parameters : struct (Matrix4x4 * Presence * Box2 * MaterialProperties) SList) mirrored
        irradianceMaps environmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses lightMapsCount lightMapSingletonBlendMargin
        lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices lightsCount shadowMatricesFlipped
        (surface : PhysicallyBasedSurface) uniformsDescriptorSet samplersDescriptorSet pipeline renderer =

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while parameters.Length * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit parameters to instance fields
        for i in 0 .. dec parameters.Length do
            let struct (model, _, texCoordsOffset, properties) = parameters[i]
            model.ToArray (renderer.InstanceFields, i * Constants.Render.InstanceFieldCount)
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16] <- texCoordsOffset.Min.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 1] <- texCoordsOffset.Min.Y
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 2] <- texCoordsOffset.Min.X + texCoordsOffset.Size.X
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 16 + 3] <- texCoordsOffset.Min.Y + texCoordsOffset.Size.Y
            let albedo = match properties.AlbedoOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Albedo
            let roughness = match properties.RoughnessOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Roughness
            let metallic = match properties.MetallicOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Metallic
            let ambientOcclusion = match properties.AmbientOcclusionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.AmbientOcclusion
            let emission = match properties.EmissionOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Emission
            let ignoreLightMaps = match properties.IgnoreLightMapsOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.IgnoreLightMaps
            let anisotropy = match properties.AnisotropyOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.Anisotropy
            let opaqueDistance = match properties.OpaqueDistanceOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.OpaqueDistance
            let subsurfaceCutoff = match properties.SubsurfaceCutoffOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SubsurfaceCutoff
            let subsurfaceCutoffMargin = match properties.SubsurfaceCutoffMarginOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SubsurfaceCutoffMargin
            let specularScalar = match properties.SpecularScalarOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.SpecularScalar
            let refractiveIndex = match properties.RefractiveIndexOpt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.RefractiveIndex
            let userDefinedSetting0 = match properties.UserDefinedSetting0Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting0
            let userDefinedSetting1 = match properties.UserDefinedSetting1Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting1
            let userDefinedSetting2 = match properties.UserDefinedSetting2Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting2
            let userDefinedSetting3 = match properties.UserDefinedSetting3Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting3
            let userDefinedSetting4 = match properties.UserDefinedSetting4Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting4
            let userDefinedSetting5 = match properties.UserDefinedSetting5Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting5
            let userDefinedSetting6 = match properties.UserDefinedSetting6Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting6
            let userDefinedSetting7 = match properties.UserDefinedSetting7Opt with ValueSome value -> value | ValueNone -> surface.SurfaceMaterialProperties.UserDefinedSetting7
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20] <- albedo.R
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 1] <- albedo.G
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 2] <- albedo.B
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 20 + 3] <- albedo.A
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24] <- roughness
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 1] <- metallic
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 2] <- ambientOcclusion
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 24 + 3] <- emission
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 28] <- if ignoreLightMaps then 1.0f else 0.0f
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 29] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 30] <- anisotropy
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 31] <- opaqueDistance
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 32] <- subsurfaceCutoff
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 33] <- subsurfaceCutoffMargin
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 34] <- specularScalar
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 35] <- refractiveIndex
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 36] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 37] <- 0.0f // free
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 38] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 39] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 40] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 41] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 42] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 43] <- 0.0f // reserved
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 44] <- userDefinedSetting0
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 45] <- userDefinedSetting1
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 46] <- userDefinedSetting2
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 47] <- userDefinedSetting3
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 48] <- userDefinedSetting4
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 49] <- userDefinedSetting5
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 50] <- userDefinedSetting6
            renderer.InstanceFields[i * Constants.Render.InstanceFieldCount + 51] <- userDefinedSetting7

        // make these bindings mutable for passing by ref
        let mutable (uniformsDescriptorSet, samplersDescriptorSet) =
            (uniformsDescriptorSet, samplersDescriptorSet)

        // draw forward surfaces
        PhysicallyBased.drawPhysicallyBasedForwardSurfaces
            morphTargetWeights bonesArrays parameters.Length renderer.InstanceFields mirrored
            irradianceMaps environmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses Constants.Render.LightMapsMaxForward lightMapsCount lightMapSingletonBlendMargin
            lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices Constants.Render.LightsMaxForward lightsCount shadowMatricesFlipped
            surface.SurfaceMaterial surface.PhysicallyBasedGeometry uniformsDescriptorSet samplersDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add surface.PhysicallyBasedGeometry |> ignore<bool>

    /// End rendering forward surfaces or water.
    static member private endPhysicallyBasedForwardSurfaces pipeline context =
        PhysicallyBased.endPhysicallyBasedForwardSurfaces pipeline context

    /// Get the texture of a water's shore map, creating it when first used.
    /// NOTE: also marks the texture as used this frame since those that go unused for a frame are destroyed.
    static member private getWaterShoreTexture (shoreMap : WaterShoreMap) renderer =
        renderer.WaterShoreTexturesUtilized.Add shoreMap |> ignore<bool>
        match renderer.WaterShoreTextures.TryGetValue shoreMap with
        | (true, texture) -> texture
        | (false, _) ->

            // pack the shore map's depths and arrival times as half floats so that it filters everywhere
            let texels = shoreMap.Texels
            let halves = Array.zeroCreate<Half> (texels.Length * 2)
            for i in 0 .. dec texels.Length do
                halves[i * 2] <- Half.op_Explicit texels[i].X
                halves[i * 2 + 1] <- Half.op_Explicit texels[i].Y
            let bytes = Runtime.InteropServices.MemoryMarshal.AsBytes(halves.AsSpan ()).ToArray ()

            // create and cache the shore texture
            let metadata = TextureMetadata.make shoreMap.Resolution.X shoreMap.Resolution.Y
            let textureInternal = TextureInternal.create "Shore Texture" MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None Rg16f Rg metadata renderer.VulkanContext
            TextureInternal.uploadArray metadata 0 0 bytes RenderThread textureInternal renderer.VulkanContext
            let texture = EagerTexture textureInternal
            renderer.WaterShoreTextures[shoreMap] <- texture
            texture

    /// Select the patches of the water's grid, each level's cells twice the size of the last level's and each level
    /// used out to its range from the eye, the patches fixed in the world so that their vertices don't swim through the
    /// waves as the eye moves. Each node is two by two patches of its level, a patch subdividing into a node of the next
    /// finer level where it comes within that level's range.
    /// NOTE: a level's range must exceed 2 * sqrt 2 patches of its cells so that each level borders only the next one,
    /// whose vertices it morphs onto by the end of its range.
    /// Patches outside the frustum or hidden behind occluders are culled along with the finer patches they'd subdivide
    /// into, their bounds reaching as far beyond water level as waves may displace the water.
    static member private selectWaterPatches (eyeCenter : Vector3) (waterLevel : single) (waveHeight : single) (frustum : Frustum) occlusionViewOpt =

        // find whether a square at water level comes within a distance of the eye
        let eyeHeight = eyeCenter.Y - waterLevel
        let within (min : Vector2) (size : single) (distance : single) =
            let dx = max (max (min.X - eyeCenter.X) (eyeCenter.X - min.X - size)) 0.0f
            let dz = max (max (min.Y - eyeCenter.Z) (eyeCenter.Z - min.Y - size)) 0.0f
            dx * dx + dz * dz + eyeHeight * eyeHeight <= distance * distance

        // find whether a patch's bounds, reaching as far as waves may displace its water, meet the frustum and aren't
        // hidden
        let margin = Constants.Water.GridCullMargin + Constants.Water.GridCullMarginPerWaveHeight * max waveHeight 0.0f
        let visible (min : Vector2) (size : single) =
            let boundsMin = v3 (min.X - margin) (waterLevel - margin) (min.Y - margin)
            let boundsSize = v3 (size + margin * 2.0f) (margin * 2.0f) (size + margin * 2.0f)
            let bounds = box3 boundsMin boundsSize
            frustum.Intersects bounds && not (OcclusionView.isOccluded bounds occlusionViewOpt)

        // select the visible patches of a node, subdividing those within the next finer level's range
        let patchCells = single Constants.Water.GridPatchCells
        let cellSize level = Constants.Water.GridCellSize * single (1 <<< level)
        let range level = Constants.Water.GridLevelRange * cellSize level
        let patches = List<struct (Vector2 * single)> ()
        let rec selectNode level (min : Vector2) =
            let patchSize = patchCells * cellSize level
            for j in 0 .. 1 do
                for i in 0 .. 1 do
                    let patchMin = min + v2 (single i) (single j) * patchSize
                    if visible patchMin patchSize then
                        if level > 0 && within patchMin patchSize (range (dec level))
                        then selectNode (dec level) patchMin
                        else patches.Add struct (patchMin, cellSize level)

        // select the nodes of the coarsest level, which reaches the grid's extent, around the eye
        let mutable levelMax = 0
        while range levelMax < Constants.Water.GridExtent do levelMax <- inc levelMax
        let nodeSize = 2.0f * patchCells * cellSize levelMax
        let reach = range levelMax
        for j in int (floor ((eyeCenter.Z - reach) / nodeSize)) .. int (floor ((eyeCenter.Z + reach) / nodeSize)) do
            for i in int (floor ((eyeCenter.X - reach) / nodeSize)) .. int (floor ((eyeCenter.X + reach) / nodeSize)) do
                let min = v2 (single i * nodeSize) (single j * nodeSize)
                if within min nodeSize reach then selectNode levelMax min
        patches

    /// How far above its water level a water's waves may displace it.
    static member private getWaterReach (water : RenderWater) =
        Constants.Water.GridCullMargin + Constants.Water.GridCullMarginPerWaveHeight * max water.WaveHeight 0.0f

    /// Render the visible patches of a water's grid to the depth and composition attachments as instances of one patch.
    static member private renderPhysicallyBasedWater
        (eyeCenter : Vector3) (frustum : Frustum) occlusionViewOpt topLevelRender (water : RenderWater)
        irradianceMaps environmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses lightMapsCount lightMapSingletonBlendMargin
        lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices lightsCount shadowMatricesFlipped
        uniformsDescriptorSet samplersDescriptorSet pipeline renderer =

        // make the water's material, sampling its shore map in place of its first shared image
        let struct (material, properties) = VulkanRenderer3d.makePhysicallyBasedMaterial water.Material water.MaterialProperties renderer
        let (material, shoreBounds) =
            match water.ShoreMapOpt with
            | Some shoreMap -> ({ material with SharedImage0Texture = VulkanRenderer3d.getWaterShoreTexture shoreMap renderer }, shoreMap.Bounds)
            | None -> (material, box2Zero)

        // draw both of the water's sides when the eye may be beneath its waves so that it's seen from below, except for
        // light maps, whose captures from beneath would otherwise see their own previous light map through its window
        let material =
            if topLevelRender && eyeCenter.Y < water.WaterLevel + VulkanRenderer3d.getWaterReach water
            then { material with CullMode = CullNone }
            else material

        // select the visible patches of the water's grid around the eye
        let patches = VulkanRenderer3d.selectWaterPatches eyeCenter water.WaterLevel water.WaveHeight frustum occlusionViewOpt

        // ensure we have a large enough instance fields array
        let mutable length = renderer.InstanceFields.Length
        while patches.Count * Constants.Render.InstanceFieldCount > length do length <- length * 2
        if renderer.InstanceFields.Length < length then
            renderer.InstanceFields <- Array.zeroCreate<single> length

        // blit the water to the first patch's instance fields, with the wave that comes ashore in place of the texture
        // coordinates offset and its waves and shore map bounds in place of the shared settings, which water never uses
        let fields = renderer.InstanceFields
        fields[16] <- water.ShoreChangeTime.SecondsF
        fields[16 + 1] <- water.ShorePeriodSource.SecondsF
        fields[16 + 2] <- water.ShorePeriod.SecondsF
        fields[16 + 3] <- water.ShorePhase
        fields[20] <- properties.Albedo.R
        fields[20 + 1] <- properties.Albedo.G
        fields[20 + 2] <- properties.Albedo.B
        fields[20 + 3] <- properties.Albedo.A
        fields[24] <- properties.Roughness
        fields[24 + 1] <- properties.Metallic
        fields[24 + 2] <- properties.AmbientOcclusion
        fields[24 + 3] <- properties.Emission
        fields[28] <- if properties.IgnoreLightMaps then 1.0f else 0.0f
        fields[29] <- 0.0f // free
        fields[30] <- properties.Anisotropy
        fields[31] <- properties.OpaqueDistance
        fields[32] <- properties.SubsurfaceCutoff
        fields[33] <- properties.SubsurfaceCutoffMargin
        fields[34] <- properties.SpecularScalar
        fields[35] <- properties.RefractiveIndex
        fields[36] <- atan2 water.WaveDirection.Y water.WaveDirection.X
        fields[37] <- water.WaveHeight
        fields[38] <- water.WaveChoppiness
        fields[39] <- water.WavePhase
        fields[40] <- shoreBounds.Min.X
        fields[41] <- shoreBounds.Min.Y
        fields[42] <- shoreBounds.Size.X
        fields[43] <- shoreBounds.Size.Y
        fields[44] <- properties.UserDefinedSetting0
        fields[45] <- properties.UserDefinedSetting1
        fields[46] <- properties.UserDefinedSetting2
        fields[47] <- properties.UserDefinedSetting3
        fields[48] <- properties.UserDefinedSetting4
        fields[49] <- properties.UserDefinedSetting5
        fields[50] <- properties.UserDefinedSetting6
        fields[51] <- properties.UserDefinedSetting7

        // blit each patch's model, scaling the patch's cells to its level's, along with the water's fields after it
        let modelFieldCount = 16
        for i in 0 .. dec patches.Count do
            let struct (patchMin, cellSize) = patches[i]
            let scale = Matrix4x4.CreateScale (cellSize, 1.0f, cellSize)
            let model = scale * Matrix4x4.CreateTranslation (patchMin.X, water.WaterLevel, patchMin.Y)
            let offset = i * Constants.Render.InstanceFieldCount
            model.ToArray (fields, offset)
            if i > 0 then
                let count = Constants.Render.InstanceFieldCount - modelFieldCount
                Array.Copy (fields, modelFieldCount, fields, offset + modelFieldCount, count)

        // draw water
        PhysicallyBased.drawPhysicallyBasedForwardSurfaces
            [||] [||] patches.Count fields false
            irradianceMaps environmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses Constants.Render.LightMapsMaxWater lightMapsCount lightMapSingletonBlendMargin
            lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices Constants.Render.LightsMaxWater lightsCount shadowMatricesFlipped
            material renderer.WaterGeometry uniformsDescriptorSet samplersDescriptorSet pipeline renderer.VulkanContext

        // track geometry instancing
        renderer.GeometryInstanced.Add renderer.WaterGeometry |> ignore<bool>

    /// Pre-render 3d surfaces.
    static member preRender
        frustumInterior
        frustumExterior
        eyeCenter
        eyeRotation
        (renderMessages : _ List)
        (renderer : VulkanRenderer3d) =

        // begin the frames of the instance buffers and pipelines drawn with on the previous frame
        VulkanRenderer3d.beginPipelineFrames renderer

        // reload render assets when requested on previous frame, doing so before categorizing messages so that this
        // frame's render passes aren't cleared by the reload
        if renderer.ReloadAssetsRequested then
            VulkanRenderer3d.handleReloadRenderAssets renderer
            renderer.ReloadAssetsRequested <- false

        // categorize messages, noting the render passes they utilize
        renderer.RenderPassesUtilized.Clear ()
        VulkanRenderer3d.categorize frustumInterior frustumExterior eyeCenter eyeRotation renderMessages renderer

        // forget the render passes that no message utilized, except the normal pass, since a pass that stops being sent
        // would otherwise linger with empty tasks in the render passes it was last utilized in, to be rendered every
        // other frame as the render passes are swapped
        for renderPass in renderer.RenderPasses.Keys do
            if not renderPass.IsNormalPass && not (renderer.RenderPassesUtilized.Contains renderPass) then
                renderer.RenderPassesUnutilized.Add renderPass
        for renderPass in renderer.RenderPassesUnutilized do
            renderer.RenderPasses.Remove renderPass |> ignore<bool>
        renderer.RenderPassesUnutilized.Clear ()

    /// Begin the frames of the instance buffers and pipelines drawn with since they were last begun, recycling the
    /// per-draw resources of draws that have executed.
    static member private beginPipelineFrames renderer =

        // begin instance buffer frames
        for geometry in renderer.GeometryInstanced do
            VulkanBuffer.beginFrame geometry.InstanceBuffer
        renderer.GeometryInstanced.Clear ()

        // begin the auto exposure readback buffer's frame so that it reads back what was copied when this frame in
        // flight was last rendered
        VulkanBuffer.beginFrame renderer.AutoExposureReadbackBuffer

        // begin pipeline frames
        Pipeline.beginFrame renderer.SkyBoxPipeline.Pipeline
        Pipeline.beginFrame renderer.AtmosphereTransmittancePipeline.Pipeline
        Pipeline.beginFrame renderer.AtmosphereMultiScatteringPipeline.Pipeline
        Pipeline.beginFrame renderer.AtmosphereCloudsPipeline.Pipeline
        Pipeline.beginFrame renderer.SurfaceDecalPipeline.Pipeline
        Pipeline.beginFrame renderer.PrecipitationPipeline.Pipeline
        Pipeline.beginFrame renderer.SurfaceWeatherPipeline.Pipeline
        Pipeline.beginFrame renderer.LightningPipeline.Pipeline
        Pipeline.beginFrame renderer.Segment3dPipeline.Pipeline
        Pipeline.beginFrame renderer.Triangle3dPipeline.Pipeline
        Pipeline.beginFrame renderer.IrradiancePipeline.Pipeline
        Pipeline.beginFrame renderer.EnvironmentFilterPipeline.Pipeline
        PhysicallyBased.beginPhysicallyBasedPipelines renderer.PhysicallyBasedPipelines

    /// Submit the commands recorded so far this frame and await their execution, then recycle the per-draw resources
    /// and tossed textures they used, so that a frame rerendering many light maps needs only as many of those as one
    /// light map draws.
    static member private flush renderer =
        VulkanContext.flushRenderCommandBuffer renderer.VulkanContext
        VulkanRenderer3d.beginPipelineFrames renderer
        ResourceDumpster<_>.dumpAll renderer.TextureDumpster
        ResourceDumpster<_>.dumpAll renderer.GeometryDumpster

    /// Toss a light probe's light map, if it has one.
    static member private tossLightMap lightProbeId renderer =
        match renderer.StaticLightMaps.TryGetValue lightProbeId with
        | (true, lightMap) ->
            ResourceDumpster<_>.toss lightMap.IrradianceMap renderer.TextureDumpster
            ResourceDumpster<_>.toss lightMap.EnvironmentFilterMap renderer.TextureDumpster
            renderer.StaticLightMaps.Remove lightProbeId |> ignore<bool>
        | (false, _) -> ()

    /// Load a light probe's light map from its file in raw form, replacing any existing one, which is tossed even when
    /// loading fails so that a probe never keeps a light map that wasn't made for it.
    static member private loadLightMap lightProbeId (filePath : string) renderer =

        // toss any existing light map
        VulkanRenderer3d.tossLightMap lightProbeId renderer

        // read raw light map file, ensuring it has the size of the current light map formats
        let irradianceFormat = renderer.IrradianceMap.ImageFormat
        let environmentFilterFormat = renderer.EnvironmentFilterMap.ImageFormat
        let rawSize = LightMap.getRawSize irradianceFormat environmentFilterFormat Constants.Render.EnvironmentFilterResolution
        let bytesOpt =
            try let bytes = File.ReadAllBytes filePath
                if bytes.Length = rawSize then Some bytes
                else Log.warn ("Light map file '" + filePath + "' has an unexpected size and will not be loaded."); None
            with exn -> Log.warn ("Failed to load light map file '" + filePath + "' due to: " + scstring exn); None
        match bytesOpt with
        | Some bytes ->

            // create irradiance and env filter maps from staged raw form
            let stagingBuffer =
                use bytesPin = new ArrayPin<_> (bytes)
                VulkanBuffer.stageData "Light Map Staging" rawSize bytesPin.NativeInt renderer.VulkanContext
            let (irradianceMap, environmentFilterMap) =
                LightMap.createMapsFromBuffer
                    irradianceFormat environmentFilterFormat Constants.Render.EnvironmentFilterResolution
                    stagingBuffer.VkBuffer renderer.VulkanContext.RenderCommandBuffer renderer.VulkanContext

            // add light map, taking its probe's properties from the normal pass, which is where the renderer keeps
            // light maps synchronized with their probes
            let struct (lightProbeEnabled, lightProbeOrigin, lightProbeAmbientColor, lightProbeAmbientBrightness, lightProbeBounds) =
                match (VulkanRenderer3d.getRenderTasks NormalPass renderer).LightProbes.TryGetValue lightProbeId with
                | (true, lightProbe) -> lightProbe
                | (false, _) -> struct (true, v3Zero, Color.White, 1.0f, box3Zero)
            renderer.StaticLightMaps[lightProbeId] <-
                LightMap.createLightMap
                    lightProbeEnabled lightProbeOrigin lightProbeAmbientColor lightProbeAmbientBrightness lightProbeBounds
                    irradianceMap environmentFilterMap

            // flush so the staging buffer is no longer in use when destroyed
            VulkanRenderer3d.flush renderer
            VulkanBuffer.destroy stagingBuffer renderer.VulkanContext

        // nothing to do
        | None -> ()

    /// Save a light probe's light map to its file in raw form, if it has one.
    static member private saveLightMap lightProbeId (filePath : string) renderer =
        match renderer.StaticLightMaps.TryGetValue lightProbeId with
        | (true, lightMap) ->

            // copy light map to a readback buffer in raw form, flushing so the device finishes copying it
            let irradianceMap = lightMap.IrradianceMap
            let environmentFilterMap = lightMap.EnvironmentFilterMap
            let rawSize = LightMap.getRawSize irradianceMap.ImageFormat environmentFilterMap.ImageFormat Constants.Render.EnvironmentFilterResolution
            let readbackBuffer = VulkanBuffer.create "Light Map Readback Buffer" Readback rawSize renderer.VulkanContext
            LightMap.recordCopyToBuffer irradianceMap environmentFilterMap readbackBuffer.VkBuffer renderer.VulkanContext.RenderCommandBuffer
            VulkanRenderer3d.flush renderer

            // write raw form to file
            let bytes = Array.zeroCreate<byte> rawSize
            use bytesPin = new ArrayPin<_> (bytes)
            VulkanBuffer.downloadData rawSize bytesPin.NativeInt readbackBuffer renderer.VulkanContext
            VulkanBuffer.destroy readbackBuffer renderer.VulkanContext
            try let directoryPath = PathF.GetDirectoryName filePath
                if not (String.IsNullOrEmpty directoryPath) then Directory.CreateDirectory directoryPath |> ignore<DirectoryInfo>
                if File.Exists filePath then File.SetAttributes (filePath, FileAttributes.None)
                File.WriteAllBytes (filePath, bytes)
            with exn -> Log.warn ("Failed to save light map file '" + filePath + "' due to: " + scstring exn)

        // nothing to do
        | (false, _) -> ()

    /// Render an obstruction map looking straight down, so that precipitation and the surfaces it wets can tell where
    /// they're sheltered.
    static member private renderObstruction
        renderPass
        renderTasks
        (eyeCenter : Vector3)
        (obstructionView : Matrix4x4)
        (obstructionProjection : Matrix4x4)
        (obstructionFrustum : Frustum)
        renderer =
        let resolution = max Constants.Render.ObstructionResolution 1
        Attachment.updateColorAttachmentSize resolution resolution renderer.ObstructionColorTexture renderer.VulkanContext
        Texture.updateSize (TextureMetadata.make resolution resolution) renderer.ObstructionDepthTexture renderer.VulkanContext
        let obstructionOrigin = obstructionView.Inverted.Translation
        let obstructionDepth = 1.0f / abs obstructionProjection.M33 // the height the normalized depth spans
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite renderer.ObstructionColorTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite renderer.ObstructionDepthTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.renderShadowTexture
            renderPass renderTasks renderer true eyeCenter obstructionOrigin obstructionView obstructionProjection obstructionFrustum
            (DirectionalLight 0.0f) (obstructionDepth * 0.5f) (v2iDup resolution)
            renderer.ObstructionColorTexture.ImageView renderer.ObstructionDepthTexture
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead renderer.ObstructionColorTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead renderer.ObstructionDepthTexture renderer.VulkanContext.RenderCommandBuffer
        renderer.ObstructionOpt <- ValueSome struct (obstructionView * obstructionProjection.Flipped, obstructionDepth)

    /// Render the next faces of the dynamic light map when requested, or all of it when there's none captured near its
    /// origin, such as when it's first requested or after its origin moves far away at once. When no faces per frame are
    /// requested, any existing one is held as is.
    static member private renderDynamicLightMap frustumInterior frustumExterior renderer =

        // get any existing light map to light the update with so that what it captures is lit as currently as it is
        // rather than by the sky's light map, which only rerenders upon request. This stays usable even when tossed
        // below since tossing destroys nothing until later frames.
        let lightMapOverrideOpt = Option.map (fun dynamicLightMap -> dynamicLightMap.LightMap) renderer.DynamicLightMapOpt

        // toss any existing dynamic light map that's no longer requested or near its origin
        match renderer.DynamicLightMapOpt with
        | Some dynamicLightMap ->
            let keep =
                match renderer.DynamicLightMapRequestOpt with
                | Some request ->
                    request.FacesPerFrame <= 0 ||
                    (dynamicLightMap.ReflectionMapNextOrigin - request.Origin).Magnitude <= Constants.Render.LightMapInvalidationDistance
                | None -> false
            if not keep then
                ResourceDumpster<_>.toss dynamicLightMap.LightMap.IrradianceMap renderer.TextureDumpster
                ResourceDumpster<_>.toss dynamicLightMap.LightMap.EnvironmentFilterMap renderer.TextureDumpster
                ResourceDumpster<_>.toss dynamicLightMap.EnvironmentFilterMap renderer.TextureDumpster
                ResourceDumpster<_>.toss dynamicLightMap.EnvironmentFilterMapNext renderer.TextureDumpster
                ResourceDumpster<_>.toss dynamicLightMap.ReflectionMap renderer.TextureDumpster
                ResourceDumpster<_>.toss dynamicLightMap.ReflectionMapNext renderer.TextureDumpster
                renderer.DynamicLightMapOpt <- None
        | None -> ()

        // render either the next faces or everything
        match renderer.DynamicLightMapRequestOpt with
        | Some request ->
            VulkanRenderer3d.beginTiming "Dynamic Light Map" true renderer
            let origin = request.Origin
            let renderPass = request.RenderPass
            let renderTasks = VulkanRenderer3d.getRenderTasks renderPass renderer
            match renderer.DynamicLightMapOpt with
            | Some dynamicLightMap when request.FacesPerFrame <= 0 ->

                // hold as is, starting over from the first face upon resuming so that faces captured before holding
                // don't mix with those captured after
                dynamicLightMap.FaceNext <- 0

            | Some dynamicLightMap ->

                // find which faces to update, stopping at the last one so that the next maps finish at a frame's end
                let faceFirst = dynamicLightMap.FaceNext
                let faceCount = min request.FacesPerFrame (6 - faceFirst)
                let faceLast = dec (faceFirst + faceCount)
                let allFaces = faceCount = 6
                let finishing = faceLast = 5 && not allFaces // all faces are otherwise finished as they're rendered

                // capture faces of next reflection map
                if faceFirst = 0 then dynamicLightMap.ReflectionMapNextOrigin <- origin
                for face in faceFirst .. faceLast do
                    LightMap.renderReflectionMapFace
                        (VulkanRenderer3d.renderGeometry frustumInterior frustumExterior lightMapOverrideOpt renderPass renderTasks renderer)
                        None
                        dynamicLightMap.ReflectionMapNextOrigin
                        face
                        dynamicLightMap.ReflectionMapNext
                        (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                if allFaces then
                    DynamicLightMap.finishReflectionMap dynamicLightMap

                // filter faces of next environment filter map
                let reflectionMapSurface = CubeMapSurface.make dynamicLightMap.ReflectionMap renderer.CubeMapGeometry
                for face in faceFirst .. faceLast do
                    LightMap.renderEnvironmentFilterMapFace
                        reflectionMapSurface
                        renderer.FilteredSampler
                        face
                        dynamicLightMap.EnvironmentFilterMapNext
                        renderer.EnvironmentFilterPipeline
                        (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                        renderer.VulkanContext
                if allFaces then
                    DynamicLightMap.finishEnvironmentFilterMap dynamicLightMap

                // finish the next maps before the light map takes them on when it isn't blending
                if finishing && not request.Temporal then
                    DynamicLightMap.finishReflectionMap dynamicLightMap
                    DynamicLightMap.finishEnvironmentFilterMap dynamicLightMap

                // blend light map toward the finished maps in even steps per face that reach them at the last one, or
                // replace it with them when it isn't blending
                let alpha = if request.Temporal then single faceCount / single (6 - faceFirst) else 1.0f
                LightMap.renderIrradianceMap
                    (CubeMapSurface.make dynamicLightMap.ReflectionMap renderer.CubeMapGeometry)
                    renderer.FilteredSampler
                    alpha
                    dynamicLightMap.LightMap.IrradianceMap
                    renderer.IrradiancePipeline
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext
                LightMap.blendEnvironmentFilterMap
                    (CubeMapSurface.make dynamicLightMap.EnvironmentFilterMap renderer.CubeMapGeometry)
                    renderer.FilteredSampler
                    alpha
                    dynamicLightMap.LightMap.EnvironmentFilterMap
                    renderer.EnvironmentFilterPipeline
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext

                // finish the next maps after the light map reaches the previous ones when it is blending
                if finishing && request.Temporal then
                    DynamicLightMap.finishReflectionMap dynamicLightMap
                    DynamicLightMap.finishEnvironmentFilterMap dynamicLightMap

                // advance to next face
                dynamicLightMap.FaceNext <- inc faceLast % 6

            | None ->

                // capture reflection map
                let reflectionMap = LightMap.allocateReflectionMap Constants.Render.ReflectionMapResolution renderer.VulkanContext
                for face in 0 .. dec 6 do
                    LightMap.renderReflectionMapFace
                        (VulkanRenderer3d.renderGeometry frustumInterior frustumExterior lightMapOverrideOpt renderPass renderTasks renderer)
                        None
                        origin
                        face
                        reflectionMap
                        (fun () -> renderer.VulkanContext.RenderCommandBuffer)

                // filter light map from it
                let reflectionMapSurface = CubeMapSurface.make reflectionMap renderer.CubeMapGeometry
                let irradianceMap =
                    LightMap.createIrradianceMap
                        reflectionMapSurface
                        renderer.FilteredSampler
                        renderer.IrradianceMap.ImageFormat
                        renderer.IrradiancePipeline
                        (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                        renderer.VulkanContext
                let environmentFilterMap =
                    LightMap.createEnvironmentFilterMap
                        Constants.Render.EnvironmentFilterResolution
                        reflectionMapSurface
                        renderer.FilteredSampler
                        renderer.EnvironmentFilterMap.ImageFormat
                        renderer.EnvironmentFilterPipeline
                        (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                        renderer.VulkanContext

                // copy environment filter map for the light map to blend toward at first
                let environmentFilterMapFinished =
                    LightMap.allocateEnvironmentFilterMap
                        Constants.Render.EnvironmentFilterResolution renderer.EnvironmentFilterMap.ImageFormat renderer.VulkanContext
                LightMap.blendEnvironmentFilterMap
                    (CubeMapSurface.make environmentFilterMap renderer.CubeMapGeometry)
                    renderer.FilteredSampler
                    1.0f
                    environmentFilterMapFinished
                    renderer.EnvironmentFilterPipeline
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext

                // allocate next maps
                let environmentFilterMapNext =
                    LightMap.allocateEnvironmentFilterMap
                        Constants.Render.EnvironmentFilterResolution renderer.EnvironmentFilterMap.ImageFormat renderer.VulkanContext
                let reflectionMapNext = LightMap.allocateReflectionMap Constants.Render.ReflectionMapResolution renderer.VulkanContext

                // set dynamic light map, its ambient lighting being taken from the sky when used
                renderer.DynamicLightMapOpt <-
                    Some
                        { LightMap = LightMap.createLightMap true origin Color.White 1.0f box3Zero irradianceMap environmentFilterMap
                          EnvironmentFilterMap = environmentFilterMapFinished
                          EnvironmentFilterMapNext = environmentFilterMapNext
                          ReflectionMap = reflectionMap
                          ReflectionMapNext = reflectionMapNext
                          ReflectionMapNextOrigin = origin
                          FaceNext = 0 }

            renderer.DynamicLightMapRequestOpt <- None
            VulkanRenderer3d.endTiming true renderer

        | None -> ()

    /// Render the light maps of the atmosphere, sky boxes, and light probes that need rendering, loading or saving
    /// those of light probes that are cached in files.
    /// NOTE: each light probe's light map is flushed once rendered so that many can render in a frame without holding
    /// on to the resources of them all.
    static member private renderStaticLightMaps frustumInterior frustumExterior renderer =

        // render the atmosphere's light map from its origin when requested, when any light map rerenders, or when an
        // atmosphere first appears, doing so before light maps render since it lights them where they have no probe
        let lightMapRendersRequested = renderer.RenderPasses.Pairs |> Seq.exists (fun (_, renderTasks) -> renderTasks.LightMapRenders.Count > 0)
        match VulkanRenderer3d.getLastAtmosphereOpt NormalPass renderer with
        | Some atmosphere when renderer.AtmosphereLightMapRequested || lightMapRendersRequested || renderer.AtmosphereLightMapOpt.IsNone ->

            // render the atmosphere alone into a reflection map from the normal pass's atmosphere, with no geometry
            VulkanRenderer3d.beginTiming "Atmosphere Light Map" true renderer
            let atmosphereRenderTasks = RenderTasks.make ()
            let reflectionMap =
                LightMap.createReflectionMap
                    (VulkanRenderer3d.renderGeometry frustumInterior frustumExterior None NormalPass atmosphereRenderTasks renderer)
                    Constants.Render.ReflectionMapResolution
                    atmosphere.Origin
                    Color.White
                    1.0f
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext

            // convolve it into irradiance and env filter maps
            let irradianceMap =
                LightMap.createIrradianceMap
                    (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                    renderer.FilteredSampler
                    renderer.IrradianceMap.ImageFormat
                    renderer.IrradiancePipeline
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext
            let environmentFilterMap =
                LightMap.createEnvironmentFilterMap
                    Constants.Render.EnvironmentFilterResolution
                    (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                    renderer.FilteredSampler
                    renderer.EnvironmentFilterMap.ImageFormat
                    renderer.EnvironmentFilterPipeline
                    (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                    renderer.VulkanContext

            // replace any previous atmosphere light map, its ambient lighting being taken from the atmosphere when used
            match renderer.AtmosphereLightMapOpt with
            | Some lightMapOld ->
                ResourceDumpster<_>.toss lightMapOld.IrradianceMap renderer.TextureDumpster
                ResourceDumpster<_>.toss lightMapOld.EnvironmentFilterMap renderer.TextureDumpster
            | None -> ()
            renderer.AtmosphereLightMapOpt <- Some (LightMap.createLightMap true v3Zero Color.White 1.0f box3Zero irradianceMap environmentFilterMap)
            renderer.AtmosphereLightMapRequested <- false
            ResourceDumpster<_>.toss reflectionMap renderer.TextureDumpster
            VulkanRenderer3d.endTiming true renderer

        | Some _ | None -> ()

        // load the cached light maps of probes whose light map file path changed, such as when first seen, unless
        // rendering them, or cache the light maps of probes that just became cached when their files don't yet exist
        let normalPassRenderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
        for (lightProbeId, lightMapFilePathOpt) in normalPassRenderTasks.LightMapFilePathOpts.Pairs do
            let lightMapFilePathOptOldOpt =
                match renderer.StaticLightMapFilePathOpts.TryGetValue lightProbeId with
                | (true, lightMapFilePathOptOld) -> Some lightMapFilePathOptOld
                | (false, _) -> None
            if lightMapFilePathOptOldOpt <> Some lightMapFilePathOpt then
                let lightMapRendering =
                    renderer.RenderPasses.Pairs
                    |> Seq.exists (fun (_, renderTasks) -> renderTasks.LightMapRenders.Contains lightProbeId)
                if not lightMapRendering then
                    renderer.StaticLightMapFilePathOpts[lightProbeId] <- lightMapFilePathOpt
                    match lightMapFilePathOpt with
                    | Some filePath ->
                        if File.Exists filePath then VulkanRenderer3d.loadLightMap lightProbeId filePath renderer
                        elif lightMapFilePathOptOldOpt = Some None then VulkanRenderer3d.saveLightMap lightProbeId filePath renderer
                        else VulkanRenderer3d.tossLightMap lightProbeId renderer
                    | None -> ()

        // render light maps as needed
        for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do

            // fallback light map pre-pass
            match VulkanRenderer3d.getLastSkyBoxOpt renderPass renderer |> __c with
            | Some (_, _, cubeMap, irradianceAndEnvironmentMapsOptRef : (Texture * Texture) option ref) ->

                // render fallback irradiance and env filter maps
                if Option.isNone irradianceAndEnvironmentMapsOptRef.Value then

                    // render sky box to reflection map
                    let reflectionMap = VulkanRenderer3d.createSkyBoxReflectionMap cubeMap renderer

                    // render fallback irradiance map
                    let irradianceMap =
                        LightMap.createIrradianceMap
                            (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                            renderer.FilteredSampler
                            renderer.IrradianceMap.ImageFormat
                            renderer.IrradiancePipeline
                            (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                            renderer.VulkanContext

                    // render fallback env filter map
                    let environmentFilterMap =
                        LightMap.createEnvironmentFilterMap
                            Constants.Render.EnvironmentFilterResolution
                            (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                            renderer.FilteredSampler
                            renderer.EnvironmentFilterMap.ImageFormat
                            renderer.EnvironmentFilterPipeline
                            (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                            renderer.VulkanContext

                    // add to cache and create light map
                    irradianceAndEnvironmentMapsOptRef.Value <- Some (irradianceMap, environmentFilterMap)

                    // be rid of reflection map
                    ResourceDumpster<_>.toss reflectionMap renderer.TextureDumpster

                // nothing to do
                | None -> ()

            // render light map
            match renderPass with
            | LightMapPass (lightProbeId, _) ->
                match renderTasks.LightMapFilePathOpts.TryGetValue lightProbeId with
                | (true, lightMapFilePathOpt) when renderTasks.LightMapRenders.Contains lightProbeId ->

                    // destroy any existing light map
                    VulkanRenderer3d.tossLightMap lightProbeId renderer
                            
                    // create new light map
                    match renderTasks.LightProbes.TryGetValue lightProbeId with
                    | (true, struct (lightProbeEnabled, lightProbeOrigin, lightProbeAmbientColor, lightProbeAmbientBrightness, lightProbeBounds)) ->

                        // render the probe's obstruction map when one was sent so that the weather it captures knows
                        // where it's sheltered, capturing everything as open to the sky otherwise
                        VulkanRenderer3d.beginTiming ("Light Probe " + string lightProbeId) true renderer
                        renderer.ObstructionOpt <- ValueNone
                        for (obstructionPass, obstructionTasks) in renderer.RenderPasses.Pairs do
                            match obstructionPass with
                            | ObstructionPass (Some obstructionProbeId, obstructionView, obstructionProjection, obstructionFrustum)
                                when obstructionProbeId = lightProbeId ->
                                VulkanRenderer3d.renderObstruction
                                    obstructionPass obstructionTasks lightProbeOrigin obstructionView obstructionProjection obstructionFrustum renderer
                            | _ -> ()

                        // create reflection map
                        let reflectionMap =
                            LightMap.createReflectionMap
                                (VulkanRenderer3d.renderGeometry frustumInterior frustumExterior None renderPass (VulkanRenderer3d.getRenderTasks renderPass renderer) renderer)
                                Constants.Render.ReflectionMapResolution
                                lightProbeOrigin
                                lightProbeAmbientColor
                                lightProbeAmbientBrightness
                                (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                                renderer.VulkanContext

                        // create irradiance map
                        let irradianceMap =
                            LightMap.createIrradianceMap
                                (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                                renderer.FilteredSampler
                                renderer.IrradianceMap.ImageFormat
                                renderer.IrradiancePipeline
                                (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                                renderer.VulkanContext

                        // create env filter map
                        let environmentFilterMap =
                            LightMap.createEnvironmentFilterMap
                                Constants.Render.EnvironmentFilterResolution
                                (CubeMapSurface.make reflectionMap renderer.CubeMapGeometry)
                                renderer.FilteredSampler
                                renderer.EnvironmentFilterMap.ImageFormat
                                renderer.EnvironmentFilterPipeline
                                (fun () -> renderer.VulkanContext.RenderCommandBuffer)
                                renderer.VulkanContext

                        // create light map
                        let lightMap = LightMap.createLightMap lightProbeEnabled lightProbeOrigin lightProbeAmbientColor lightProbeAmbientBrightness lightProbeBounds irradianceMap environmentFilterMap

                        // add light map to cache
                        renderer.StaticLightMaps[lightProbeId] <- lightMap
                        renderer.StaticLightMapFilePathOpts[lightProbeId] <- lightMapFilePathOpt

                        // be rid of reflection map
                        ResourceDumpster<_>.toss reflectionMap renderer.TextureDumpster
                        VulkanRenderer3d.endTiming true renderer

                        // flush so the light map's render resources and reflection map are released before the next
                        VulkanRenderer3d.flush renderer

                        // save light map when it's cached
                        match lightMapFilePathOpt with
                        | Some filePath -> VulkanRenderer3d.saveLightMap lightProbeId filePath renderer
                        | None -> ()

                    | (false, _) -> ()

                | (_, _) -> ()
            | _ -> ()

    /// Render the casters of a shadow or obstruction pass to the given attachments, clearing them first.
    /// NOTE: the attachments must already be writable, and forward surfaces already in the render tasks' sorted buffer.
    static member private renderShadow
        renderPass
        obstruction
        (eye3dCenter : Vector3)
        lightOrigin
        (lightView : Matrix4x4)
        (lightProjection : Matrix4x4)
        (lightFrustum : Frustum)
        lightType
        lightCutoff
        (lightShadowExponent : single)
        (resolution : Vector2i)
        (colorAttachment : VkImageView)
        (depthAttachment : Texture)
        renderTasks
        renderer =

        // grab appropriate shaders
        let (shadowStaticPipeline, shadowAnimatedPipeline, shadowTerrainPipeline, shadowFoliagePipeline, shadowFoliageImpostorPipeline) =
            match lightType with
            | PointLight _ ->
                (renderer.PhysicallyBasedPipelines.ShadowStaticPointPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowAnimatedPointPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowTerrainPointPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliagePointPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliageImpostorPointPipeline)
            | SpotLight (_, _, _) ->
                (renderer.PhysicallyBasedPipelines.ShadowStaticSpotPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowAnimatedSpotPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowTerrainSpotPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliageSpotPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliageImpostorSpotPipeline)
            | DirectionalLight _ | CascadedLight ->
                (renderer.PhysicallyBasedPipelines.ShadowStaticDirectionalPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowAnimatedDirectionalPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowTerrainDirectionalPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliageDirectionalPipeline,
                 renderer.PhysicallyBasedPipelines.ShadowFoliageImpostorDirectionalPipeline)

        // compute the shadow map pixel of the world origin so foliage's cross-fade dither stays put in the world as a
        // cascade follows the eye, which moves it only by whole texels; other shadows don't follow the eye
        let ditherOrigin =
            match lightType with
            | CascadedLight ->
                let origin = Vector4.Transform (v4 0.0f 0.0f 0.0f 1.0f, lightView * lightProjection.Flipped)
                (origin.V2 / origin.W * 0.5f + v2Dup 0.5f) * resolution.V2
            | PointLight _ | SpotLight _ | DirectionalLight _ -> v2Zero

        // compute the shadow attachments' clear color
        let shadowClearColor =
            match lightType with
            | PointLight _ -> Color (lightCutoff, 0.0f, 0.0f, 0.0f) // TODO: make derived from constant.
            | SpotLight _ | DirectionalLight _ | CascadedLight -> Color (1.0f, Single.MaxValue, 0.0f, 0.0f) // TODO: make derived from constant.

        // gather terrains, nearest the light first so that they occlude the farther terrains behind them early
        // TODO: consider getting rid of frame-based allocation here.
        let terrains =
            [|for item in renderTasks.DeferredTerrains.Values do
                for terrain in item do
                    let struct (descriptor : TerrainDescriptor, _) = terrain
                    if lightFrustum.Intersects descriptor.Bounds then
                        terrain|]
        Array.sortInPlaceBy
            (fun struct (descriptor : TerrainDescriptor, _) -> descriptor.Bounds.DistanceSquared lightOrigin)
            terrains

        // begin rendering the shadow in a single pass that clears its attachments
        VulkanRenderer3d.beginPhysicallyBasedShadow (ClearAttachments shadowClearColor) colorAttachment depthAttachment resolution renderer
        let specify = fun pipeline ->
            VulkanRenderer3d.specifyPhysicallyBasedShadowSurfaces
                lightType.ShadowsUseCubeMap eye3dCenter lightOrigin lightView lightProjection lightShadowExponent ditherOrigin
                renderer.RenderPassIndex pipeline renderer

        // get the occlusion view that tells what the light doesn't reach
        let occlusionViewOpt =
            VulkanRenderer3d.getOcclusionViewOpt lightFrustum lightFrustum renderPass renderTasks (lightView * lightProjection) ValueNone renderer

        // deferred render terrain shadows, ahead of other shadows so that it occludes what's behind it early, their
        // patches selected from the top-level eye so that they cast from the same geometry that's seen
        VulkanRenderer3d.beginTiming "Terrain" true renderer
        for struct (descriptor, terrainGeometry) in terrains do
            VulkanRenderer3d.renderPhysicallyBasedTerrain
                lightType.ShadowsUseCubeMap false lightOrigin lightView lightProjection eye3dCenter lightFrustum occlusionViewOpt
                renderer.LightingConfig.LightShadowSamples renderer.LightingConfig.LightShadowBias renderer.LightingConfig.LightShadowSampleScalar lightShadowExponent renderer.LightingConfig.LightShadowDensity
                descriptor renderer.MaterialSamplers terrainGeometry renderer.RenderPassIndex shadowTerrainPipeline renderer
        VulkanRenderer3d.endTiming true renderer

        // deferred render static surface shadows
        VulkanRenderer3d.beginTiming "Static" true renderer
        let uniformsDescriptorSet = specify shadowStaticPipeline
        for item in renderTasks.DeferredStatic.Values do
            for entry in item do
                if entry.Value.Count > 0 then
                    VulkanRenderer3d.renderPhysicallyBasedShadowSurfaces lightType.ShadowsUseCubeMap occlusionViewOpt [||] [||] entry.Value entry.Key.Mirrored entry.Key.StaticSurface uniformsDescriptorSet shadowStaticPipeline renderer

        // deferred render static surface pre-batches shadows
        for item in renderTasks.DeferredStaticPreBatches.Values do
            for entry in item do
                let struct (mirrored, surface, preBatch, _) = entry.Value
                if preBatch.Length > 0 then
                    VulkanRenderer3d.renderPhysicallyBasedShadowSurfacePreBatch obstruction lightType lightFrustum occlusionViewOpt [||] [||] preBatch mirrored surface uniformsDescriptorSet shadowStaticPipeline renderer
        VulkanRenderer3d.endTiming true renderer

        // deferred render static surface clipped shadows (TODO: consider implementing clipped shadow rendering.)
        VulkanRenderer3d.beginTiming "Static Clipped" true renderer
        for item in renderTasks.DeferredStaticClipped.Values do
            for entry in item do
                if entry.Value.Count > 0 then
                    VulkanRenderer3d.renderPhysicallyBasedShadowSurfaces lightType.ShadowsUseCubeMap occlusionViewOpt [||] [||] entry.Value entry.Key.Mirrored entry.Key.StaticSurface uniformsDescriptorSet shadowStaticPipeline renderer

        // deferred render static surface pre-batches clipped shadows (TODO: consider implementing clipped shadow rendering.)
        for item in renderTasks.DeferredStaticClippedPreBatches.Values do
            for entry in item do
                let struct (mirrored, surface, preBatch, _) = entry.Value
                if preBatch.Length > 0 then
                    VulkanRenderer3d.renderPhysicallyBasedShadowSurfacePreBatch obstruction lightType lightFrustum occlusionViewOpt [||] [||] preBatch mirrored surface uniformsDescriptorSet shadowStaticPipeline renderer
        VulkanRenderer3d.endTiming true renderer

        // deferred render foliage shadows with the foliage shadow pipelines so that they cross-fade their levels of
        // detail as the foliage does, impostors with their own
        // TODO: consider animating foliage shadows by wind.
        VulkanRenderer3d.beginTiming "Foliage" true renderer
        for entry in renderTasks.DeferredFoliage do
            VulkanRenderer3d.beginTiming entry.Key true renderer
            let shadowFoliagePipeline =
                if entry.Key = Constants.Render.PipelineNameFoliageImpostor
                then shadowFoliageImpostorPipeline
                else shadowFoliagePipeline
            let foliageDescriptorSet = specify shadowFoliagePipeline
            for entry in entry.Value do
                let struct (surface, propertiesOverride, preBatch, bounds) = entry.Value
                if preBatch.Length > 0 && not (OcclusionView.isOccluded bounds occlusionViewOpt) then
                    VulkanRenderer3d.renderPhysicallyBasedShadowFoliagePreBatch
                        obstruction eye3dCenter lightType lightFrustum propertiesOverride preBatch surface foliageDescriptorSet shadowFoliagePipeline renderer
            VulkanRenderer3d.endTiming true renderer
        VulkanRenderer3d.endTiming true renderer

        // deferred render animated surface shadows
        VulkanRenderer3d.beginTiming "Animated" true renderer
        let animatedDescriptorSet = specify shadowAnimatedPipeline
        for item in renderTasks.DeferredAnimated.Values do
            for entry in item do
                let surfaceKey = entry.Key
                let parameters = entry.Value
                if parameters.Count > 0 then
                    VulkanRenderer3d.renderPhysicallyBasedShadowSurfaces
                        lightType.ShadowsUseCubeMap occlusionViewOpt surfaceKey.MorphTargetWeights surfaceKey.BoneTransforms parameters surfaceKey.Mirrored surfaceKey.AnimatedSurface animatedDescriptorSet shadowAnimatedPipeline renderer
        VulkanRenderer3d.endTiming true renderer

        // forward render (static and animated) surface shadows
        VulkanRenderer3d.beginTiming "Forward" true renderer
        for struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.ForwardSorted do
            if castShadow then
                let (boneTransforms, forwardPipeline, forwardDescriptorSet) =
                    match boneTransformsOpt with
                    | ValueNone -> ([||], shadowStaticPipeline, uniformsDescriptorSet)
                    | ValueSome boneTransforms -> (boneTransforms, shadowAnimatedPipeline, animatedDescriptorSet)
                VulkanRenderer3d.renderPhysicallyBasedShadowSurfaces
                    lightType.ShadowsUseCubeMap occlusionViewOpt morphTargetWeights boneTransforms (List ([struct (model, castShadow, false, presence, bounds, texCoordsOffset, properties)]))
                    model.Mirrored surface forwardDescriptorSet forwardPipeline renderer
        VulkanRenderer3d.endTiming true renderer

        // end rendering the shadow
        VulkanRenderer3d.endPhysicallyBasedShadow renderer.VulkanContext

        // advance render pass index
        renderer.RenderPassIndex <- inc renderer.RenderPassIndex

    /// Render the shadow texture of a spot or directional light, or the obstruction map.
    static member private renderShadowTexture
        renderPass
        renderTasks
        renderer
        (obstruction : bool)
        (eye3dCenter : Vector3)
        (lightOrigin : Vector3)
        (lightView : Matrix4x4)
        (lightProjection : Matrix4x4)
        (lightFrustum : Frustum)
        (lightType : LightType)
        (lightCutoff : single)
        (shadowResolution : Vector2i)
        (colorAttachment : VkImageView)
        (depthAttachment : Texture) =

        // send forward surfaces directly to sorted buffer since no sorting is needed for shadows, clearing it first
        // since kept casters draw again
        renderTasks.ForwardSorted.Clear ()
        for struct (_, _, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.Forward do
            renderTasks.ForwardSorted.Add struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface)

        // actually render shadow
        VulkanRenderer3d.renderShadow renderPass obstruction eye3dCenter lightOrigin lightView lightProjection lightFrustum lightType lightCutoff renderer.LightingConfig.LightShadowExponents.X shadowResolution colorAttachment depthAttachment renderTasks renderer

    /// Render a face of a point light's shadow map.
    static member private renderShadowMapFace
        renderPass
        (eye3dCenter : Vector3)
        (lightOrigin : Vector3)
        (lightCutoff : single)
        (shadowView : Matrix4x4)
        (shadowProjection : Matrix4x4)
        (shadowFrustum : Frustum)
        (shadowResolution : Vector2i)
        (colorAttachment : VkImageView)
        (depthAttachment : Texture)
        renderTasks
        renderer =

        // send forward surfaces directly to sorted buffer since no sorting is needed for shadows, clearing it first
        // since kept casters draw again
        renderTasks.ForwardSorted.Clear ()
        for struct (_, _, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.Forward do
            renderTasks.ForwardSorted.Add struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface)

        // actually render to shadow cube map face
        VulkanRenderer3d.renderShadow renderPass false eye3dCenter lightOrigin shadowView shadowProjection shadowFrustum (PointLight (0.0f, None)) lightCutoff renderer.LightingConfig.LightShadowExponents.X shadowResolution colorAttachment depthAttachment renderTasks renderer

    /// Render a level of a cascaded light's shadow, leaving its layer readable.
    static member private renderShadowCascade
        renderPass
        (eye3dCenter : Vector3)
        (lightOrigin : Vector3)
        (lightCutoff : single)
        (shadowCascadeLevel : int)
        (shadowView : Matrix4x4)
        (shadowProjection : Matrix4x4)
        (shadowFrustum : Frustum)
        (shadowResolution : Vector2i)
        (shadowCascadeArray : Texture)
        (depthAttachment : Texture)
        renderTasks
        renderer =

        // send forward surfaces directly to sorted buffer since no sorting is needed for shadows
        for struct (_, _, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.Forward do
            renderTasks.ForwardSorted.Add struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface)

        // make the shadow cascade's layer and depth attachment writable
        let commandBuffer = renderer.VulkanContext.RenderCommandBuffer
        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite shadowCascadeArray.Image commandBuffer
        Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite depthAttachment commandBuffer

        // actually render to shadow cascade with its own exponent
        VulkanRenderer3d.renderShadow renderPass false eye3dCenter lightOrigin shadowView shadowProjection shadowFrustum CascadedLight lightCutoff renderer.LightingConfig.LightShadowExponents[shadowCascadeLevel] shadowResolution shadowCascadeArray.LayerViews[shadowCascadeLevel] depthAttachment renderTasks renderer

        // make the shadow cascade's layer and depth attachment readable again
        let commandBuffer = renderer.VulkanContext.RenderCommandBuffer
        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead shadowCascadeArray.Image commandBuffer
        Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead depthAttachment commandBuffer

    /// Create a texture for a cascaded light's vista shadow, which can be rendered to, sampled, saved, and loaded.
    static member private createShadowVistaTexture (shadowResolution : Vector2i) renderer =
        let usage = VkImageUsageFlags.Sampled ||| VkImageUsageFlags.TransferSrc ||| VkImageUsageFlags.TransferDst
        Attachment.createColorAttachment "Shadow Vista" Texture2d usage Rg32f Rg shadowResolution.X shadowResolution.Y renderer.VulkanContext

    /// Toss a cascaded light's vista shadow, if it has one.
    static member private tossShadowVista lightId renderer =
        match renderer.ShadowVistas.TryGetValue lightId with
        | (true, struct (shadowVistaTexture, _)) ->
            ResourceDumpster<_>.toss shadowVistaTexture renderer.TextureDumpster
            renderer.ShadowVistas.Remove lightId |> ignore<bool>
        | (false, _) -> ()

    /// Load a cascaded light's vista shadow from its file in raw form - its flipped matrix followed by its texels -
    /// replacing any existing one, which is tossed even when loading fails so that a light never keeps a vista shadow
    /// that wasn't made for it.
    static member private loadShadowVista lightId (filePath : string) renderer =

        // toss any existing vista shadow
        VulkanRenderer3d.tossShadowVista lightId renderer

        // read raw vista shadow file, ensuring it has the size of the current vista shadow resolution
        let shadowResolution = v2iDup Constants.Render.ShadowVistaResolution
        let texelsSize = ImageFormat.getImageSize shadowResolution.X shadowResolution.Y Rg32f
        let matrixSize = sizeof<Matrix4x4>
        let bytesOpt =
            try let bytes = File.ReadAllBytes filePath
                if bytes.Length = matrixSize + texelsSize then Some bytes
                else Log.warn ("Vista shadow file '" + filePath + "' has an unexpected size and will not be loaded."); None
            with exn -> Log.warn ("Failed to load vista shadow file '" + filePath + "' due to: " + scstring exn); None
        match bytesOpt with
        | Some bytes ->

            // create vista shadow texture from staged texels
            let shadowVistaMatrixFlipped = Runtime.InteropServices.MemoryMarshal.Read<Matrix4x4> (ReadOnlySpan (bytes, 0, matrixSize))
            let shadowVistaTexture = VulkanRenderer3d.createShadowVistaTexture shadowResolution renderer
            let stagingBuffer =
                use bytesPin = new ArrayPin<_> (bytes)
                VulkanBuffer.stageData "Shadow Vista Staging" texelsSize (bytesPin.NativeInt + nativeint matrixSize) renderer.VulkanContext
            Hl.recordCopyBufferToImage
                renderer.VulkanContext.RenderCommandBuffer shadowResolution.X shadowResolution.Y 0 0 0UL
                stagingBuffer.VkBuffer shadowVistaTexture.Image
            renderer.ShadowVistas[lightId] <- struct (shadowVistaTexture, shadowVistaMatrixFlipped)

            // flush so the staging buffer is no longer in use when destroyed
            VulkanRenderer3d.flush renderer
            VulkanBuffer.destroy stagingBuffer renderer.VulkanContext

        // nothing to do
        | None -> ()

    /// Save a cascaded light's vista shadow to its file in raw form, if it has one.
    static member private saveShadowVista lightId (filePath : string) renderer =
        match renderer.ShadowVistas.TryGetValue lightId with
        | (true, struct (shadowVistaTexture, shadowVistaMatrixFlipped)) ->

            // copy vista shadow to a readback buffer, flushing so the device finishes copying it
            let shadowResolutionX = shadowVistaTexture.TextureMetadata.TextureWidth
            let shadowResolutionY = shadowVistaTexture.TextureMetadata.TextureHeight
            let texelsSize = ImageFormat.getImageSize shadowResolutionX shadowResolutionY Rg32f
            let matrixSize = sizeof<Matrix4x4>
            let readbackBuffer = VulkanBuffer.create "Shadow Vista Readback Buffer" Readback texelsSize renderer.VulkanContext
            let commandBuffer = renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc shadowVistaTexture commandBuffer
            Hl.recordCopyImageToBuffer commandBuffer shadowResolutionX shadowResolutionY 0 0 shadowVistaTexture.Image 0UL readbackBuffer.VkBuffer
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead shadowVistaTexture commandBuffer
            VulkanRenderer3d.flush renderer

            // write flipped matrix and texels to file
            let bytes = Array.zeroCreate<byte> (matrixSize + texelsSize)
            let mutable matrix = shadowVistaMatrixFlipped
            Runtime.InteropServices.MemoryMarshal.Write (Span (bytes, 0, matrixSize), &matrix)
            use bytesPin = new ArrayPin<_> (bytes)
            VulkanBuffer.downloadData texelsSize (bytesPin.NativeInt + nativeint matrixSize) readbackBuffer renderer.VulkanContext
            VulkanBuffer.destroy readbackBuffer renderer.VulkanContext
            try let directoryPath = PathF.GetDirectoryName filePath
                if not (String.IsNullOrEmpty directoryPath) then Directory.CreateDirectory directoryPath |> ignore<DirectoryInfo>
                if File.Exists filePath then File.SetAttributes (filePath, FileAttributes.None)
                File.WriteAllBytes (filePath, bytes)
            with exn -> Log.warn ("Failed to save vista shadow file '" + filePath + "' due to: " + scstring exn)

        // nothing to do
        | (false, _) -> ()

    /// Render a cascaded light's vista shadow, which reaches beyond its cascades and is kept until requested again.
    /// NOTE: what's drawn by distance is drawn by its distance from the light's origin rather than from the eye so that
    /// the shadow comes out the same wherever the eye is.
    static member private renderShadowVista
        renderPass
        (lightOrigin : Vector3)
        (lightCutoff : single)
        (shadowView : Matrix4x4)
        (shadowProjection : Matrix4x4)
        (shadowFrustum : Frustum)
        (shadowResolution : Vector2i)
        (colorAttachment : VkImageView)
        (depthAttachment : Texture)
        renderTasks
        renderer =

        // send forward surfaces directly to sorted buffer since no sorting is needed for shadows
        for struct (_, _, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.Forward do
            renderTasks.ForwardSorted.Add struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface)

        // actually render to vista shadow with its own exponent since it spans a far greater depth than cascades, taking
        // its origin at its terrain's center in place of the eye for what's drawn by distance (such as terrain levels of
        // detail and foliage fading) so that it comes out the same wherever the eye is when it's rendered
        VulkanRenderer3d.renderShadow renderPass false lightOrigin lightOrigin shadowView shadowProjection shadowFrustum CascadedLight lightCutoff renderer.LightingConfig.LightShadowExponents.W shadowResolution colorAttachment depthAttachment renderTasks renderer

    /// Get the view and projection with which a spot or directional light renders its shadow texture along with its
    /// cutoff.
    static member private getShadowTextureView (lightOrigin : Vector3) lightCutoff lightConeOuter shadowLightType (shadowRotation : Quaternion) =
        let shadowForward = shadowRotation.Down
        let shadowUp = shadowForward.OrthonormalUp
        let shadowView = Matrix4x4.CreateLookAt (lightOrigin, lightOrigin + shadowForward, shadowUp)
        let shadowCutoff = max lightCutoff (Constants.Render.NearPlaneDistanceInterior * 2.0f)
        match shadowLightType with
        | SpotLight (_, _, _) ->
            let shadowFov = max (min lightConeOuter Constants.Render.ShadowFovMax) 0.01f
            let shadowProjection = Matrix4x4.CreatePerspectiveFieldOfView (shadowFov, 1.0f, Constants.Render.NearPlaneDistanceInterior, shadowCutoff)
            struct (shadowView, shadowProjection, shadowCutoff)
        | DirectionalLight _ ->
            let shadowProjection = Matrix4x4.CreateOrthographic (shadowCutoff * 2.0f, shadowCutoff * 2.0f, -shadowCutoff, shadowCutoff)
            struct (shadowView, shadowProjection, shadowCutoff)
        | PointLight _ | CascadedLight -> failwithumf ()

    /// Render the prepared shadows that are out of date along with any vista shadows requested, then provide the
    /// matrices and indices with which lights find their shadows.
    /// NOTE: a shadow with no casters is only cleared, and isn't even that when it's known to be clear already.
    static member private renderShadows eye3dCenter renderer =

        // shadow texture pre-passes
        VulkanRenderer3d.beginTiming "Shadow Textures" true renderer
        for shadow in renderer.PreparedShadowTextures do
            let renderPass = shadow.ShadowRenderPass
            let renderTasks = shadow.ShadowRenderTasks
            let lightOrigin = shadow.ShadowLightOrigin
            let shadowTextureIndex = shadow.ShadowIndex
            match renderPass with
            | ShadowPass (lightId, _, shadowLightType, _, shadowRotation, shadowFrustum) ->

                // attempt to set up shadow texture drawing
                let struct (shadowView, shadowProjection, shadowCutoff) =
                    VulkanRenderer3d.getShadowTextureView lightOrigin shadow.ShadowLightCutoff shadow.ShadowLightConeOuter shadowLightType shadowRotation
                let (shadowColorTexture, shadowDepthTexture) = renderer.PhysicallyBasedShadowAttachments.ShadowTextureArrayAttachments

                // draw shadow texture unless its slot holds it already
                let shouldDraw = shadow.ShadowShouldDraw
                let shadowResolution = renderer.GeometryViewport.ShadowTextureResolution
                if shouldDraw then
                    match shadowLightType with
                    | SpotLight (_, _, _) -> VulkanRenderer3d.beginTiming ("Spot Light " + string lightId) true renderer
                    | DirectionalLight _ -> VulkanRenderer3d.beginTiming ("Directional Light " + string lightId) true renderer
                    | PointLight _ | CascadedLight -> failwithumf ()
                if shouldDraw && RenderTasks.shadowEmpty renderTasks then

                    // clear shadow texture when it has no casters unless its layer already holds just a clear,
                    // skipping its filtering since filtering a clear changes nothing, so that a shadow that
                    // follows the eye past no casters, such as a directional light's, costs nothing
                    if  renderer.LightShadowConfigChanged ||
                        renderer.RendererConfigChanged ||
                        renderer.ShadowTextureLayersCleared[shadowTextureIndex] <> ValueSome shadowColorTexture.Image then
                        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer
                        VulkanRenderer3d.renderShadowTexture
                            renderPass renderTasks renderer false eye3dCenter lightOrigin shadowView shadowProjection shadowFrustum
                            shadowLightType shadowCutoff shadowResolution shadowColorTexture.LayerViews[shadowTextureIndex] shadowDepthTexture
                        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer
                        renderer.ShadowTextureLayersCleared[shadowTextureIndex] <- ValueSome shadowColorTexture.Image

                elif shouldDraw then

                    // draw shadow texture
                    renderer.ShadowTextureLayersCleared[shadowTextureIndex] <- ValueNone
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer
                    VulkanRenderer3d.renderShadowTexture
                        renderPass renderTasks renderer false eye3dCenter lightOrigin shadowView shadowProjection shadowFrustum
                        shadowLightType shadowCutoff shadowResolution shadowColorTexture.LayerViews[shadowTextureIndex] shadowDepthTexture
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer

                    // filter shadows on the x
                    VulkanRenderer3d.beginTiming "Filter" true renderer
                    let gaussianEsmTexture = renderer.PhysicallyBasedShadowAttachments.GaussianEsmAttachment
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite gaussianEsmTexture renderer.VulkanContext.RenderCommandBuffer
                    PhysicallyBased.drawFilterGaussianEsmSurface
                        (v2 (1.0f / single shadowResolution.X) 0.0f) renderer.LightingConfig.LightShadowRadius
                        shadowColorTexture.LayerViews[shadowTextureIndex] renderer.FilteredSampler gaussianEsmTexture.ImageView shadowResolution
                        renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead gaussianEsmTexture renderer.VulkanContext.RenderCommandBuffer

                    // filter shadows on the y
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                    PhysicallyBased.drawFilterGaussianEsmSurface
                        (v2 0.0f (1.0f / single shadowResolution.Y)) renderer.LightingConfig.LightShadowRadius
                        gaussianEsmTexture.ImageView renderer.FilteredSampler shadowColorTexture.LayerViews[shadowTextureIndex] shadowResolution
                        renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                    VulkanRenderer3d.endTiming true renderer

                // remember what the slot holds
                if shouldDraw then
                    VulkanRenderer3d.endTiming true renderer
                    ShadowSlot.remember 0 renderPass shadow.ShadowCasterHash renderer.ShadowTextureSlots[shadowTextureIndex]

                // update renderer values
                renderer.ShadowMatricesFlipped[shadowTextureIndex] <- shadowView * shadowProjection.Flipped
                renderer.LightShadowIndices[lightId] <- shadowTextureIndex

            | _ -> ()
        VulkanRenderer3d.endTiming true renderer

        // shadow map pre-passes
        VulkanRenderer3d.beginTiming "Shadow Maps" true renderer
        for shadow in renderer.PreparedShadowMapFaces do
            let renderPass = shadow.ShadowRenderPass
            let renderTasks = shadow.ShadowRenderTasks
            let shadowMapIndex = shadow.ShadowIndex
            match renderPass with
            | ShadowPass (lightId, Some (shadowFace, shadowView, shadowProjection), shadowLightType, _, _, shadowFrustum) ->
                match shadowLightType with
                | PointLight _ ->

                    // draw shadow map face unless its slot holds it already
                    // NOTE: it's a tiny bit inefficient that we set up and tear down the same shadow map once
                    // per face render here, but probably nothing worth caring about.
                    if shadow.ShadowShouldDraw then // TODO: P1: see if we really need to potentially transition layout for each face...
                        VulkanRenderer3d.beginTiming ("Point Light " + string lightId + " Face " + string shadowFace) true renderer
                        let shadowResolution = renderer.GeometryViewport.ShadowMapResolution
                        let (shadowColorArrayAttachment, shadowDepthArrayAttachment) = renderer.PhysicallyBasedShadowAttachments.ShadowMapArrayAttachments
                        let shadowLayer = shadowMapIndex * 6 + shadowFace
                        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorArrayAttachment renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite shadowDepthArrayAttachment renderer.VulkanContext.RenderCommandBuffer
                        VulkanRenderer3d.renderShadowMapFace renderPass eye3dCenter shadow.ShadowLightOrigin shadow.ShadowLightCutoff shadowView shadowProjection shadowFrustum shadowResolution shadowColorArrayAttachment.LayerViews[shadowLayer] shadowDepthArrayAttachment renderTasks renderer
                        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorArrayAttachment renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead shadowDepthArrayAttachment renderer.VulkanContext.RenderCommandBuffer
                        ShadowSlot.remember shadowFace renderPass shadow.ShadowCasterHash renderer.ShadowMapSlots[shadowMapIndex]
                        VulkanRenderer3d.endTiming true renderer

                    // update renderer values
                    renderer.LightShadowIndices[lightId] <- shadowMapIndex + Constants.Render.ShadowTexturesMax

                | SpotLight (_, _, _) | DirectionalLight _ | CascadedLight -> failwithumf ()
            | _ -> ()

        // end shadow maps timing
        VulkanRenderer3d.endTiming true renderer

        // load the cached vista shadows of lights whose vista shadow file path changed, such as when first seen, unless
        // rendering them, or cache the vista shadows of lights that just became cached when their files don't yet exist
        let normalPassRenderTasks = VulkanRenderer3d.getRenderTasks NormalPass renderer
        for (lightId, shadowVistaFilePathOpt) in normalPassRenderTasks.ShadowVistaFilePathOpts.Pairs do
            let shadowVistaFilePathOptOldOpt =
                match renderer.ShadowVistaFilePathOpts.TryGetValue lightId with
                | (true, shadowVistaFilePathOptOld) -> Some shadowVistaFilePathOptOld
                | (false, _) -> None
            if shadowVistaFilePathOptOldOpt <> Some shadowVistaFilePathOpt then
                let shadowVistaRendering =
                    renderer.RenderPasses.Pairs
                    |> Seq.exists (fun (_, renderTasks) -> renderTasks.ShadowVistaRenders.Contains lightId)
                if not shadowVistaRendering then
                    renderer.ShadowVistaFilePathOpts[lightId] <- shadowVistaFilePathOpt
                    match shadowVistaFilePathOpt with
                    | Some filePath ->
                        if File.Exists filePath then VulkanRenderer3d.loadShadowVista lightId filePath renderer
                        elif shadowVistaFilePathOptOldOpt = Some None then VulkanRenderer3d.saveShadowVista lightId filePath renderer
                        else VulkanRenderer3d.tossShadowVista lightId renderer
                    | None -> ()

        // render vista shadows as requested, each into its light's own texture since it's kept until requested again
        VulkanRenderer3d.beginTiming "Vista Shadows" true renderer
        for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
            match renderPass with
            | ShadowPass (lightId, Some (shadowLevel, shadowView, shadowProjection), CascadedLight, _, _, shadowFrustum) when
                shadowLevel = Constants.Render.ShadowVistaLevel && renderTasks.ShadowVistaRenders.Contains lightId ->

                // ensure the blur and depth attachments are made and sized
                VulkanRenderer3d.beginTiming "Cascaded Light" true renderer
                let shadowResolution = v2iDup Constants.Render.ShadowVistaResolution
                let struct (gaussianEsmTexture, shadowDepthTexture) =
                    match renderer.ShadowVistaAttachmentsOpt with
                    | ValueSome attachments -> attachments
                    | ValueNone ->
                        let gaussianEsmTexture = Attachment.createColorAttachment "Gaussian Esm" Texture2d VkImageUsageFlags.Sampled Rg32f Rg shadowResolution.X shadowResolution.Y renderer.VulkanContext
                        let shadowDepthTexture = Attachment.createDepthAttachment "Shadow Depth" VkImageUsageFlags.None shadowResolution.X shadowResolution.Y renderer.VulkanContext
                        renderer.ShadowVistaAttachmentsOpt <- ValueSome struct (gaussianEsmTexture, shadowDepthTexture)
                        struct (gaussianEsmTexture, shadowDepthTexture)
                Attachment.updateColorAttachmentSize shadowResolution.X shadowResolution.Y gaussianEsmTexture renderer.VulkanContext
                Attachment.updateDepthAttachmentSize shadowResolution.X shadowResolution.Y shadowDepthTexture renderer.VulkanContext

                // ensure the light's vista texture is made and sized
                let shadowColorTexture =
                    match renderer.ShadowVistas.TryGetValue lightId with
                    | (true, struct (shadowColorTexture, _)) ->
                        Attachment.updateColorAttachmentSize shadowResolution.X shadowResolution.Y shadowColorTexture renderer.VulkanContext
                        shadowColorTexture
                    | (false, _) -> VulkanRenderer3d.createShadowVistaTexture shadowResolution renderer

                // draw vista shadow
                let shadowOrigin = shadowView.Inverted.Translation
                let shadowDepth = 1.0f / abs shadowProjection.M33 // the depth the normalized depth spans
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer
                VulkanRenderer3d.renderShadowVista renderPass shadowOrigin (shadowDepth * 0.5f) shadowView shadowProjection shadowFrustum shadowResolution shadowColorTexture.ImageView shadowDepthTexture renderTasks renderer
                Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead shadowDepthTexture renderer.VulkanContext.RenderCommandBuffer

                // filter vista shadow on the x
                VulkanRenderer3d.beginTiming "Filter" true renderer
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite gaussianEsmTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterGaussianEsmSurface
                    (v2 (1.0f / single shadowResolution.X) 0.0f) renderer.LightingConfig.LightShadowRadius
                    shadowColorTexture.ImageView renderer.FilteredSampler gaussianEsmTexture.ImageView shadowResolution
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead gaussianEsmTexture renderer.VulkanContext.RenderCommandBuffer

                // filter vista shadow on the y
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterGaussianEsmSurface
                    (v2 0.0f (1.0f / single shadowResolution.Y)) renderer.LightingConfig.LightShadowRadius
                    gaussianEsmTexture.ImageView renderer.FilteredSampler shadowColorTexture.ImageView shadowResolution
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead shadowColorTexture renderer.VulkanContext.RenderCommandBuffer
                VulkanRenderer3d.endTiming true renderer

                // end cascaded light timing
                VulkanRenderer3d.endTiming true renderer

                // keep vista shadow with its flipped matrix
                renderer.ShadowVistas[lightId] <- struct (shadowColorTexture, shadowView * shadowProjection.Flipped)

                // save vista shadow when it's cached
                let shadowVistaFilePathOpt =
                    match normalPassRenderTasks.ShadowVistaFilePathOpts.TryGetValue lightId with
                    | (true, shadowVistaFilePathOpt) -> shadowVistaFilePathOpt
                    | (false, _) -> None
                renderer.ShadowVistaFilePathOpts[lightId] <- shadowVistaFilePathOpt
                match shadowVistaFilePathOpt with
                | Some filePath -> VulkanRenderer3d.saveShadowVista lightId filePath renderer
                | None -> ()

            | _ -> ()
        VulkanRenderer3d.endTiming true renderer

        // clear the vista shadows of cascaded shadows, which those of lights that have one replace below, a zero
        // matrix telling shaders that there's none
        let shadowVistaMatrixIndex shadowCascadeBufferIndex = Constants.Render.ShadowMatricesMax - Constants.Render.ShadowCascadesMax + shadowCascadeBufferIndex
        for i in 0 .. dec Constants.Render.ShadowCascadesMax do
            renderer.ShadowVistaTextures[i] <- renderer.WhiteTexture
            renderer.ShadowMatricesFlipped[shadowVistaMatrixIndex i] <- m4Zero

        // shadow cascade pre-passes
        VulkanRenderer3d.beginTiming "Shadow Cascades" true renderer
        for shadow in renderer.PreparedShadowCascades do
            let renderPass = shadow.ShadowRenderPass
            let renderTasks = shadow.ShadowRenderTasks
            let lightOrigin = shadow.ShadowLightOrigin
            let lightCutoff = shadow.ShadowLightCutoff
            let shadowCascadeBufferIndex = shadow.ShadowIndex
            match renderPass with
            | ShadowPass (lightId, Some (shadowCascadeLevel, shadowView, shadowProjection), shadowLightType, _, _, shadowFrustum) ->
                match shadowLightType with
                | CascadedLight ->

                    // draw shadow cascade when not cached
                    let shouldDraw = shadow.ShadowShouldDraw
                    VulkanRenderer3d.beginTiming ("Cascaded Light Level " + string shadowCascadeLevel) shouldDraw renderer
                    let shadowCascadeLayer = shadowCascadeBufferIndex * Constants.Render.ShadowCascadeLevels + shadowCascadeLevel
                    let shadowResolution = renderer.GeometryViewport.ShadowCascadeResolution
                    let (shadowCascadeArray, shadowZTexture) = renderer.PhysicallyBasedShadowAttachments.ShadowCascadeArrayAttachmentsArray[shadowCascadeBufferIndex]
                    if shouldDraw && RenderTasks.shadowEmpty renderTasks then

                        // clear shadow cascade when it has no casters unless its layer already holds just a clear,
                        // skipping its filtering since filtering a clear changes nothing, so that a cascade that
                        // follows the eye past no casters costs nothing
                        if  renderer.LightShadowConfigChanged ||
                            renderer.RendererConfigChanged ||
                            renderer.ShadowCascadeLayersCleared[shadowCascadeLayer] <> ValueSome shadowCascadeArray.Image then
                            VulkanRenderer3d.renderShadowCascade renderPass eye3dCenter lightOrigin lightCutoff shadowCascadeLevel shadowView shadowProjection shadowFrustum shadowResolution shadowCascadeArray shadowZTexture renderTasks renderer
                            renderer.ShadowCascadeLayersCleared[shadowCascadeLayer] <- ValueSome shadowCascadeArray.Image

                    elif shouldDraw then

                        // draw shadow cascade
                        renderer.ShadowCascadeLayersCleared[shadowCascadeLayer] <- ValueNone
                        VulkanRenderer3d.renderShadowCascade renderPass eye3dCenter lightOrigin lightCutoff shadowCascadeLevel shadowView shadowProjection shadowFrustum shadowResolution shadowCascadeArray shadowZTexture renderTasks renderer

                        // filter shadows on the x
                        VulkanRenderer3d.beginTiming "Filter" true renderer
                        let gaussianEsmArrayTexture = renderer.PhysicallyBasedShadowAttachments.GaussianEsmArrayAttachment
                        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite gaussianEsmArrayTexture.Image renderer.VulkanContext.RenderCommandBuffer
                        PhysicallyBased.drawFilterGaussianEsmSurface
                            (v2 (1.0f / single shadowResolution.X) 0.0f) renderer.LightingConfig.LightShadowRadius
                            shadowCascadeArray.LayerViews[shadowCascadeLevel] renderer.FilteredSampler gaussianEsmArrayTexture.LayerViews[shadowCascadeLevel] shadowResolution
                            renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead gaussianEsmArrayTexture.Image renderer.VulkanContext.RenderCommandBuffer

                        // filter shadows on the y
                        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentRead ColorAttachmentWrite shadowCascadeArray.Image renderer.VulkanContext.RenderCommandBuffer
                        PhysicallyBased.drawFilterGaussianEsmSurface
                            (v2 0.0f (1.0f / single shadowResolution.Y)) renderer.LightingConfig.LightShadowRadius
                            gaussianEsmArrayTexture.LayerViews[shadowCascadeLevel] renderer.FilteredSampler shadowCascadeArray.LayerViews[shadowCascadeLevel] shadowResolution
                            renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianEsmPipeline renderer.VulkanContext
                        Hl.recordTransitionLayout true 1 shadowCascadeLevel 1 VkImageAspectFlags.Color ColorAttachmentWrite ColorAttachmentRead shadowCascadeArray.Image renderer.VulkanContext.RenderCommandBuffer
                        VulkanRenderer3d.endTiming true renderer

                    // end cascaded light level timing
                    VulkanRenderer3d.endTiming shouldDraw renderer

                    // remember the utilized index for the next frame
                    renderTasks.ShadowBufferIndexOpt <- Some (shadowCascadeBufferIndex + Constants.Render.ShadowTexturesMax)

                    // update renderer values
                    renderer.ShadowMatricesFlipped
                        [shadowCascadeBufferIndex * Constants.Render.ShadowCascadeLevels + shadowCascadeLevel + Constants.Render.ShadowTexturesMax] <-
                        shadowView * shadowProjection.Flipped
                    if shadowCascadeLevel = 0 then
                        renderer.LightShadowIndices[lightId] <- shadowCascadeBufferIndex + Constants.Render.ShadowTexturesMax
                        match renderer.ShadowVistas.TryGetValue lightId with
                        | (true, struct (shadowVistaTexture, shadowVistaMatrixFlipped)) when
                            renderer.RendererConfig.LightShadowVistaEnabled && renderer.LightingConfig.LightShadowVistaEnabled ->
                            renderer.ShadowVistaTextures[shadowCascadeBufferIndex] <- shadowVistaTexture
                            renderer.ShadowMatricesFlipped[shadowVistaMatrixIndex shadowCascadeBufferIndex] <- shadowVistaMatrixFlipped
                        | (_, _) -> ()

                | PointLight _ | SpotLight (_, _, _) | DirectionalLight _ -> failwithumf ()
            | _ -> ()
        VulkanRenderer3d.endTiming true renderer

    /// Begin rendering terrain to the geometry textures.
    static member private beginPhysicallyBasedTerrain loadOperation colorAttachments depthAttachment resolution renderer =
        PhysicallyBased.beginPhysicallyBasedTerrain loadOperation colorAttachments depthAttachment resolution renderer.VulkanContext

    /// Select the patches of a terrain's quadtree to draw, as in CDLOD (Strugar, 2009), each level's cells twice the
    /// size of the last level's and each level used out to its range from the origin, a patch subdividing into the next
    /// finer level's patches where it comes within that level's range.
    /// NOTE: a level's range must exceed 2 * sqrt 2 patches of its cells so that each level borders only the next one,
    /// whose vertices it morphs onto by the end of its range.
    /// Patches outside the frustum or hidden behind occluders are culled along with the finer patches they'd subdivide
    /// into.
    static member private selectTerrainPatches (origin : Vector3) (frustum : Frustum) occlusionViewOpt (bounds : Box3) (terrainGeometry : TerrainGeometry) =

        // find the bounds of a patch, reaching from its least to its greatest height
        let patchCells = Constants.Render.TerrainPatchCells
        let cells = terrainGeometry.Resolution - v2iOne
        let spacing = v2 (bounds.Size.X / single cells.X) (bounds.Size.Z / single cells.Y)
        let getPatchBounds level (patch : Vector2i) =
            let span = patchCells <<< level
            let texelMin = patch * span
            let texelMax = Vector2i.Min ((patch + v2iOne) * span, cells)
            let heights = terrainGeometry.PatchHeights[level][patch.Y * terrainGeometry.PatchCounts[level].X + patch.X]
            let boundsMin = v3 (bounds.Min.X + single texelMin.X * spacing.X) heights.X (bounds.Min.Z + single texelMin.Y * spacing.Y)
            let boundsSize = v3 (single (texelMax.X - texelMin.X) * spacing.X) (heights.Y - heights.X) (single (texelMax.Y - texelMin.Y) * spacing.Y)
            box3 boundsMin boundsSize

        // select the visible patches under a patch, subdividing it where it comes within the next finer level's range
        let range level = Constants.Render.TerrainLevelRange * terrainGeometry.CellSize * single (1 <<< level)
        let patches = List<struct (Vector2i * int)> ()
        let rec selectPatch level (patch : Vector2i) =
            let patchBounds = getPatchBounds level patch
            if frustum.Intersects patchBounds && not (OcclusionView.isOccluded patchBounds occlusionViewOpt) then
                let rangeFiner = if level > 0 then range (dec level) else 0.0f
                if level > 0 && patchBounds.DistanceSquared origin <= rangeFiner * rangeFiner then
                    let finerCounts = terrainGeometry.PatchCounts[dec level]
                    for j in 0 .. 1 do
                        for i in 0 .. 1 do
                            let finer = patch * 2 + v2i i j
                            if finer.X < finerCounts.X && finer.Y < finerCounts.Y then
                                selectPatch (dec level) finer
                else patches.Add struct (patch, level)

        // select from the coarsest level's one patch
        selectPatch terrainGeometry.LevelMax v2iZero
        patches

    /// Render the visible patches of a terrain, whether to the geometry textures or into a shadow, as instances of one
    /// patch.
    /// NOTE: patches are selected and morphed by their distances from the morph origin rather than from the eye center
    /// so that a shadow is cast from the same geometry that's seen.
    /// TODO: apply intention blocks to this function.
    static member private renderPhysicallyBasedTerrain
        shadowCubeMapFace depthReversed eyeCenter view projection (morphOrigin : Vector3) (frustum : Frustum) occlusionViewOpt
        lightShadowSamples lightShadowBias lightShadowSampleScalar lightShadowExponent lightShadowDensity
        terrainDescriptor materialSamplers (terrainGeometry : TerrainGeometry) renderPassIndex pipeline renderer =
        let (texelWidth, texelHeight, materials, userDefinedImage0Texture, userDefinedImage1Texture) =

            // determine terrain material textures
            match terrainDescriptor.Material with
            | BlendMaterial blendMaterial ->
                let defaultMaterial =
                    renderer.PhysicallyBasedMaterial
                let mutable texelWidth = Single.MaxValue
                let mutable texelHeight = Single.MaxValue
                let materials =
                    [|for i in 0 .. dec blendMaterial.TerrainLayers.Length do
                        let layer =
                            blendMaterial.TerrainLayers[i]
                        let albedoTexture =
                            match VulkanRenderer3d.tryGetRenderAsset layer.AlbedoImage renderer with
                            | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.AlbedoTexture
                            | ValueNone -> defaultMaterial.AlbedoTexture
                        let roughnessTexture =
                            match VulkanRenderer3d.tryGetRenderAsset layer.RoughnessImage renderer with
                            | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.RoughnessTexture
                            | ValueNone -> defaultMaterial.RoughnessTexture
                        let ambientOcclusionTexture =
                            match VulkanRenderer3d.tryGetRenderAsset layer.AmbientOcclusionImage renderer with
                            | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.AmbientOcclusionTexture
                            | ValueNone -> defaultMaterial.AmbientOcclusionTexture
                        let normalTexture =
                            match VulkanRenderer3d.tryGetRenderAsset layer.NormalImage renderer with
                            | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                            | ValueNone -> defaultMaterial.NormalTexture
                        let userDefinedImageTexture =
                            match VulkanRenderer3d.tryGetRenderAsset layer.UserDefinedImage renderer with
                            | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.UserDefinedImage0Texture
                            | ValueNone -> defaultMaterial.UserDefinedImage0Texture
                        let albedoMetadata = albedoTexture.TextureMetadata
                        texelWidth <- min texelWidth albedoMetadata.TextureTexelWidth
                        texelHeight <- min texelHeight albedoMetadata.TextureTexelHeight
                        { defaultMaterial with
                            AlbedoTexture = albedoTexture
                            RoughnessTexture = roughnessTexture
                            AmbientOcclusionTexture = ambientOcclusionTexture
                            NormalTexture = normalTexture
                            UserDefinedImage0Texture = userDefinedImageTexture }|]
                let userDefinedImage0Texture =
                    match VulkanRenderer3d.tryGetRenderAsset blendMaterial.UserDefinedImage0 renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                    | ValueNone -> defaultMaterial.UserDefinedImage0Texture
                let userDefinedImage1Texture =
                    match VulkanRenderer3d.tryGetRenderAsset blendMaterial.UserDefinedImage1 renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                    | ValueNone -> defaultMaterial.UserDefinedImage1Texture
                (texelWidth, texelHeight, materials, userDefinedImage0Texture, userDefinedImage1Texture)
            | FlatMaterial flatMaterial ->
                let defaultMaterial =
                    renderer.PhysicallyBasedMaterial
                let albedoTexture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.AlbedoImage renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.AlbedoTexture
                    | ValueNone -> defaultMaterial.AlbedoTexture
                let roughnessTexture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.RoughnessImage renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.RoughnessTexture
                    | ValueNone -> defaultMaterial.RoughnessTexture
                let ambientOcclusionTexture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.AmbientOcclusionImage renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.AmbientOcclusionTexture
                    | ValueNone -> defaultMaterial.AmbientOcclusionTexture
                let normalTexture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.NormalImage renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                    | ValueNone -> defaultMaterial.NormalTexture
                let userDefinedImageTexture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.UserDefinedImage renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.UserDefinedImage0Texture
                    | ValueNone -> defaultMaterial.UserDefinedImage0Texture
                let material =
                    { defaultMaterial with
                        AlbedoTexture = albedoTexture
                        RoughnessTexture = roughnessTexture
                        AmbientOcclusionTexture = ambientOcclusionTexture
                        NormalTexture = normalTexture
                        UserDefinedImage0Texture = userDefinedImageTexture }
                let albedoMetadata = albedoTexture.TextureMetadata
                let userDefinedImage0Texture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.UserDefinedImage0 renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                    | ValueNone -> defaultMaterial.UserDefinedImage0Texture
                let userDefinedImage1Texture =
                    match VulkanRenderer3d.tryGetRenderAsset flatMaterial.UserDefinedImage1 renderer with
                    | ValueSome renderAsset -> match renderAsset with TextureAsset texture -> texture | _ -> defaultMaterial.NormalTexture
                    | ValueNone -> defaultMaterial.UserDefinedImage1Texture
                (albedoMetadata.TextureTexelWidth, albedoMetadata.TextureTexelHeight, [|material|], userDefinedImage0Texture, userDefinedImage1Texture)

        // ensure that we have enough materials to fill the terrain material array
        let materials =
            Array.create Constants.Render.TerrainLayersMax PhysicallyBasedMaterial.empty
            |> Array.append materials
            |> Array.take Constants.Render.TerrainLayersMax

        // determine terrain material properties
        let terrainMaterialProperties =
            terrainDescriptor.MaterialProperties

        // determine terrain material properties with defaults
        let materialProperties =
            { Albedo = Option.defaultValue Constants.Render.AlbedoDefault terrainMaterialProperties.AlbedoOpt
              Roughness = Option.defaultValue Constants.Render.RoughnessDefault terrainMaterialProperties.RoughnessOpt
              Metallic = Constants.Render.MetallicDefault
              AmbientOcclusion = Option.defaultValue Constants.Render.AmbientOcclusionDefault terrainMaterialProperties.AmbientOcclusionOpt
              Emission = Constants.Render.EmissionDefault
              IgnoreLightMaps = Option.defaultValue Constants.Render.IgnoreLightMapsDefault terrainMaterialProperties.IgnoreLightMapsOpt
              Anisotropy = Constants.Render.AnisotropyDefault
              OpaqueDistance = Constants.Render.OpaqueDistanceDefault
              FinenessOffset = Constants.Render.FinenessOffsetDefault
              ScatterType = Constants.Render.ScatterTypeDefault
              SpecularScalar = Constants.Render.SpecularScalarDefault
              SubsurfaceCutoff = Constants.Render.SubsurfaceCutoffDefault
              SubsurfaceCutoffMargin = Constants.Render.SubsurfaceCutoffMarginDefault
              RefractiveIndex = Constants.Render.RefractiveIndexDefault
              SharedSetting0 = 0.0f
              SharedSetting1 = 0.0f
              SharedSetting2 = 0.0f
              SharedSetting3 = 0.0f
              SharedSetting4 = 0.0f
              SharedSetting5 = 0.0f
              SharedSetting6 = 0.0f
              SharedSetting7 = 0.0f
              UserDefinedSetting0 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting0Opt
              UserDefinedSetting1 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting1Opt
              UserDefinedSetting2 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting2Opt
              UserDefinedSetting3 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting3Opt
              UserDefinedSetting4 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting4Opt
              UserDefinedSetting5 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting5Opt
              UserDefinedSetting6 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting6Opt
              UserDefinedSetting7 = Option.defaultValue 0.0f terrainMaterialProperties.UserDefinedSetting7Opt }

        // determine terrain material texture coordinates offset
        let texCoordsOffset =
            match terrainDescriptor.InsetOpt with
            | Some inset ->
                let texelWidth = texelWidth
                let texelHeight = texelHeight
                let px = inset.Min.X * texelWidth
                let py = (inset.Min.Y + inset.Size.Y) * texelHeight
                let sx = inset.Size.X * texelWidth
                let sy = -inset.Size.Y * texelHeight
                Box2 (px, py, sx, sy)
            | None -> box2 v2Zero v2Zero

        // populate terrain material instance fields
        let instanceFields = Array.zeroCreate Constants.Render.InstanceFieldCount
        m4Identity.ToArray (instanceFields, 0)
        instanceFields[16] <- texCoordsOffset.Min.X
        instanceFields[17] <- texCoordsOffset.Min.Y
        instanceFields[18] <- texCoordsOffset.Min.X + texCoordsOffset.Size.X
        instanceFields[19] <- texCoordsOffset.Min.Y + texCoordsOffset.Size.Y
        instanceFields[20] <- materialProperties.Albedo.R
        instanceFields[21] <- materialProperties.Albedo.G
        instanceFields[22] <- materialProperties.Albedo.B
        instanceFields[23] <- materialProperties.Albedo.A
        instanceFields[24] <- materialProperties.Roughness
        instanceFields[25] <- materialProperties.Metallic
        instanceFields[26] <- materialProperties.AmbientOcclusion
        instanceFields[27] <- materialProperties.Emission
        instanceFields[28] <- if materialProperties.IgnoreLightMaps then 1.0f else 0.0f
        instanceFields[29] <- 0.0f // free
        instanceFields[30] <- if terrainDescriptor.Static then 1.0f else 0.0f
        instanceFields[31] <- 0.0f // free
        instanceFields[32] <- 0.0f // patch's least texel x, set per patch
        instanceFields[33] <- 0.0f // patch's least texel y, set per patch
        instanceFields[34] <- 0.0f // patch's level, set per patch
        instanceFields[35] <- 0.0f // free
        instanceFields[36] <- 0.0f // shared
        instanceFields[37] <- 0.0f // shared
        instanceFields[38] <- 0.0f // shared
        instanceFields[39] <- 0.0f // shared
        instanceFields[40] <- 0.0f // shared
        instanceFields[41] <- 0.0f // shared
        instanceFields[42] <- 0.0f // shared
        instanceFields[43] <- 0.0f // shared
        instanceFields[44] <- materialProperties.UserDefinedSetting0
        instanceFields[45] <- materialProperties.UserDefinedSetting1
        instanceFields[46] <- materialProperties.UserDefinedSetting2
        instanceFields[47] <- materialProperties.UserDefinedSetting3
        instanceFields[48] <- materialProperties.UserDefinedSetting4
        instanceFields[49] <- materialProperties.UserDefinedSetting5
        instanceFields[50] <- materialProperties.UserDefinedSetting6
        instanceFields[51] <- materialProperties.UserDefinedSetting7

        // select the patches of the terrain's quadtree to draw by their distances from the morph origin
        let patches = VulkanRenderer3d.selectTerrainPatches morphOrigin frustum occlusionViewOpt terrainDescriptor.Bounds terrainGeometry
        if patches.Count > 0 then

            // ensure we have a large enough instance fields array
            let mutable length = renderer.InstanceFields.Length
            while patches.Count * Constants.Render.InstanceFieldCount > length do length <- length * 2
            if renderer.InstanceFields.Length < length then
                renderer.InstanceFields <- Array.zeroCreate<single> length

            // blit the terrain's fields to each patch's instance, with the patch's least texel and level after them
            let fields = renderer.InstanceFields
            for i in 0 .. dec patches.Count do
                let struct (patch, level) = patches[i]
                let offset = i * Constants.Render.InstanceFieldCount
                Array.Copy (instanceFields, 0, fields, offset, Constants.Render.InstanceFieldCount)
                fields[offset + 32] <- single (patch.X * (Constants.Render.TerrainPatchCells <<< level))
                fields[offset + 33] <- single (patch.Y * (Constants.Render.TerrainPatchCells <<< level))
                fields[offset + 34] <- single level

            // morph the patches' vertices onto the next coarser level's by their distances from the morph origin
            let mutable terrainMorph = TerrainMorphStruct ()
            terrainMorph.origin <- morphOrigin
            terrainMorph.cellSize <- terrainGeometry.CellSize
            terrainMorph.resolution <- terrainGeometry.Resolution
            terrainMorph.levelMax <- terrainGeometry.LevelMax

            // draw
            let geometry = terrainGeometry.Geometry
            PhysicallyBased.drawPhysicallyBasedTerrain
                shadowCubeMapFace depthReversed eyeCenter view projection terrainMorph
                patches.Count fields lightShadowSamples lightShadowBias lightShadowSampleScalar lightShadowExponent lightShadowDensity
                materials userDefinedImage0Texture userDefinedImage1Texture materialSamplers geometry renderPassIndex pipeline renderer.VulkanContext

            // track geometry instancing
            renderer.GeometryInstanced.Add geometry |> ignore<bool>

    /// End rendering terrain.
    static member private endPhysicallyBasedTerrain pipeline context =
        PhysicallyBased.endPhysicallyBasedTerrain pipeline context

    /// Get the attachments that light maps render with, creating them when first used.
    static member private getLightMapPassAttachments (geometryViewport : Viewport) renderer =
        match renderer.LightMapPassAttachmentsOpt with
        | Some passAttachments -> passAttachments
        | None ->
            let passAttachments = PassAttachments.make geometryViewport renderer.VulkanContext
            renderer.LightMapPassAttachmentsOpt <- Some passAttachments
            passAttachments

    /// Create a reflection map of a sky box alone.
    /// NOTE: this leaves out the sky box's color and brightness so that the light map filtered from it can be reused as
    /// they change. They're applied along with ambient lighting instead.
    static member private createSkyBoxReflectionMap cubeMap renderer =

        // render sky box to composition attachment, then blit it to reflection map face, inverting its rows as
        // renderGeometry does
        let geometryViewport = Viewport.makeGeometry (v2iDup Constants.Render.ReflectionMapResolution)
        let geometryResolution = geometryViewport.Bounds.Size
        let physicallyBasedPassAttachments = (VulkanRenderer3d.getLightMapPassAttachments geometryViewport renderer).PhysicallyBasedPassAttachments
        let compositionTexture = physicallyBasedPassAttachments.CompositionAttachment
        let (_, _, _, _, _, _, _, _, depthBufferTexture) = physicallyBasedPassAttachments.GeometryAttachments
        let render =
            fun (_ : bool) (_ : (Color * single) option) eyeCenter (_ : Matrix4x4) viewSkyBox (_ : Frustum) (_ : Matrix4x4) windowProjection targetBounds targetLayer targetImage ->
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite compositionTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite depthBufferTexture renderer.VulkanContext.RenderCommandBuffer
                SkyBox.drawSkyBox
                    eyeCenter viewSkyBox windowProjection Color.White 1.0f Color.Zero v4Zero v4Zero cubeMap renderer.BlackTexture renderer.CubeMapGeometry renderer.FilteredSampler
                    compositionTexture depthBufferTexture geometryResolution (ClearAttachmentsReversed Constants.Render.ViewportClearColor) renderer.SkyBoxPipeline renderer.VulkanContext
                Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead depthBufferTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc compositionTexture renderer.VulkanContext.RenderCommandBuffer
                Hl.recordTransitionLayout true 1 targetLayer 1 VkImageAspectFlags.Color ColorAttachmentWrite TransferDst targetImage renderer.VulkanContext.RenderCommandBuffer
                let mutable region = Hl.makeBlit true 0 0 0 targetLayer (VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)) targetBounds
                DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, compositionTexture.Image, TransferSrc.VkImageLayout, targetImage, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
                Texture.recordTransitionLayout TransferSrc ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer
                Hl.recordTransitionLayout true 1 targetLayer 1 VkImageAspectFlags.Color TransferDst ColorAttachmentWrite targetImage renderer.VulkanContext.RenderCommandBuffer
        LightMap.createReflectionMap
            render
            Constants.Render.ReflectionMapResolution
            v3Zero
            Color.White
            1.0f
            (fun () -> renderer.VulkanContext.RenderCommandBuffer)
            renderer.VulkanContext

    /// Render everything in a pass as seen from an eye, from its deferred geometry through its lighting, forward
    /// surfaces, and filters, to the target image.
    /// NOTE: this renders both the view of the eye, for which top-level render is specified, and each face of a light
    /// map, which leaves out what's only meant for the eye, such as occlusion culling, precipitation, tone mapping, and
    /// the filters that smooth edges or adapt over time.
    static member private renderGeometry
        frustumInterior
        frustumExterior
        lightMapOverrideOpt
        renderPass
        (renderTasks : RenderTasks)
        renderer
        topLevelRender
        lightAmbientOverride
        (eyeCenter : Vector3)
        (view : Matrix4x4)
        (viewSkyBox : Matrix4x4)
        (geometryFrustum : Frustum)
        (geometryProjection : Matrix4x4)
        (windowProjection : Matrix4x4)
        targetBounds
        targetLayer
        targetImage =

        // choose the viewport and attachments to render with, light maps having ones of their own at the resolution of
        // their reflection maps
        let (geometryViewport, passAttachments) =
            if topLevelRender
            then (renderer.GeometryViewport, renderer.EyePassAttachments)
            else
                let geometryViewport = Viewport.makeGeometry (v2iDup Constants.Render.ReflectionMapResolution)
                (geometryViewport, VulkanRenderer3d.getLightMapPassAttachments geometryViewport renderer)
        let physicallyBasedPassAttachments = passAttachments.PhysicallyBasedPassAttachments

        // get ambient lighting, sky box opt, and fallback light map, taking the ambient lighting from the atmosphere
        // when there is one since its light map replaces the sky box's. Any light map override replaces either, with
        // ambient brightness limited when it's a dynamic light map lighting its own update.
        let atmosphereOpt = VulkanRenderer3d.getLastAtmosphereOpt renderPass renderer
        let (lightAmbientColor, lightAmbientBrightness, skyBoxOpt) = VulkanRenderer3d.getLastSkyBoxOpt renderPass renderer
        let (lightAmbientColor, lightAmbientBrightness) =
            match atmosphereOpt with
            | Some atmosphere -> (atmosphere.AmbientColor, atmosphere.AmbientBrightness)
            | None -> (lightAmbientColor, lightAmbientBrightness)
        let (lightAmbientColor, lightAmbientBrightness) = Option.defaultValue (lightAmbientColor, lightAmbientBrightness) lightAmbientOverride
        let lightAmbientBrightness =
            if Option.isSome lightMapOverrideOpt && not topLevelRender
            then min lightAmbientBrightness Constants.Render.LightMapFeedbackBrightnessMax
            else lightAmbientBrightness

        // apply sky box color and brightness to ambient lighting when the sky box's light map is the fallback since that
        // light map leaves them out
        let (lightAmbientColor, lightAmbientBrightness) =
            match (lightMapOverrideOpt, atmosphereOpt, skyBoxOpt) with
            | (None, None, Some (cubeMapColor, cubeMapBrightness, _, _)) -> (lightAmbientColor * cubeMapColor, lightAmbientBrightness * cubeMapBrightness)
            | (_, _, _) -> (lightAmbientColor, lightAmbientBrightness)
        let lightMapFallback =
            match (lightMapOverrideOpt, atmosphereOpt, renderer.AtmosphereLightMapOpt) with
            | (Some lightMapOverride, _, _) ->
                { lightMapOverride with AmbientColor = lightAmbientColor; AmbientBrightness = lightAmbientBrightness }
            | (_, Some _, Some atmosphereLightMap) ->
                { atmosphereLightMap with AmbientColor = lightAmbientColor; AmbientBrightness = lightAmbientBrightness }
            | (_, _, _) ->
                match skyBoxOpt with
                | Some (_, _, _, (irradianceAndEnvironmentMapsOptRef : (Texture * Texture) option ref)) ->
                    let (irradianceMap, environmentFilterMap) =
                        match irradianceAndEnvironmentMapsOptRef.Value with
                        | Some irradianceAndEnvironmentMaps -> irradianceAndEnvironmentMaps
                        | None -> (renderer.IrradianceMap, renderer.EnvironmentFilterMap)
                    LightMap.createLightMap true v3Zero lightAmbientColor lightAmbientBrightness box3Zero irradianceMap environmentFilterMap
                | None -> LightMap.createLightMap true v3Zero lightAmbientColor lightAmbientBrightness box3Zero renderer.IrradianceMap renderer.EnvironmentFilterMap

        // destroy cached light maps whose originating probe no longer exists (top-level only)
        if topLevelRender then
            for lightMapKvp in renderer.StaticLightMaps do
                if not (renderTasks.LightProbes.ContainsKey lightMapKvp.Key) then
                    ResourceDumpster<_>.toss lightMapKvp.Value.IrradianceMap renderer.TextureDumpster
                    ResourceDumpster<_>.toss lightMapKvp.Value.EnvironmentFilterMap renderer.TextureDumpster
                    renderer.StaticLightMaps.Remove lightMapKvp.Key |> ignore<bool>
            for lightMapFilePathOptKvp in renderer.StaticLightMapFilePathOpts do
                if not (renderTasks.LightProbes.ContainsKey lightMapFilePathOptKvp.Key) then
                    renderer.StaticLightMapFilePathOpts.Remove lightMapFilePathOptKvp.Key |> ignore<bool>

        // ensure light maps are synchronized with any light probe changes
        for (lightMapId, lightMap) in renderer.StaticLightMaps.Pairs do
            match renderTasks.LightProbes.TryGetValue lightMapId with
            | (true, (lightProbeEnabled, lightProbeOrigin, lightProbeAmbientColor, lightProbeAmbientBrightness, lightProbeBounds)) ->
                if  lightMap.Enabled <> lightProbeEnabled ||
                    lightMap.Origin <> lightProbeOrigin ||
                    lightMap.AmbientColor <> lightProbeAmbientColor ||
                    lightMap.AmbientBrightness <> lightProbeAmbientBrightness ||
                    lightMap.Bounds <> lightProbeBounds then
                    let lightMap =
                        { lightMap with
                            Enabled = lightProbeEnabled
                            Origin = lightProbeOrigin
                            AmbientColor = lightProbeAmbientColor
                            AmbientBrightness = lightProbeAmbientBrightness
                            Bounds = lightProbeBounds }
                    renderer.StaticLightMaps[lightMapId] <- lightMap
            | _ -> ()

        // collect light maps from cached light maps and ensure they're up to date with their light probes
        for lightMapKvp in renderer.StaticLightMaps do
            let lightMap =
                { SortableLightMapEnabled = lightMapKvp.Value.Enabled
                  SortableLightMapOrigin = lightMapKvp.Value.Origin
                  SortableLightMapBounds = lightMapKvp.Value.Bounds
                  SortableLightMapAmbientColor = lightMapKvp.Value.AmbientColor
                  SortableLightMapAmbientBrightness = lightMapKvp.Value.AmbientBrightness
                  SortableLightMapIrradianceMap = lightMapKvp.Value.IrradianceMap
                  SortableLightMapEnvironmentFilterMap = lightMapKvp.Value.EnvironmentFilterMap
                  SortableLightMapDistanceSquared = Single.MaxValue }
            let lightMap =
                match renderTasks.LightProbes.TryGetValue lightMapKvp.Key with
                | (true, (lightProbeEnabled, lightProbeOrigin, lightProbeAmbientColor, lightProbeAmbientBrightness, lightProbeBounds)) ->
                    if  lightMap.SortableLightMapEnabled <> lightProbeEnabled ||
                        lightMap.SortableLightMapOrigin <> lightProbeOrigin ||
                        lightMap.SortableLightMapAmbientColor <> lightProbeAmbientColor ||
                        lightMap.SortableLightMapAmbientBrightness <> lightProbeAmbientBrightness ||
                        lightMap.SortableLightMapBounds <> lightProbeBounds then
                        { lightMap with
                            SortableLightMapEnabled = lightProbeEnabled
                            SortableLightMapOrigin = lightProbeOrigin
                            SortableLightMapAmbientColor = lightProbeAmbientColor
                            SortableLightMapAmbientBrightness = lightProbeAmbientBrightness
                            SortableLightMapBounds = lightProbeBounds }
                    else lightMap
                | _ -> lightMap
            renderTasks.LightMaps.Add lightMap

        // filter light maps according to enabledness and intersection with the geometry frustum
        let lightMaps =
            renderTasks.LightMaps
            |> Array.ofSeq
            |> Array.filter (fun lightMap -> lightMap.SortableLightMapEnabled && geometryFrustum.Intersects lightMap.SortableLightMapBounds)

        // sort light maps for deferred rendering relative to eye center
        let (lightMapOrigins, lightMapMins, lightMapSizes, lightMapAmbientColors, lightMapAmbientBrightnesses, lightMapIrradianceMaps, lightMapEnvironmentFilterMaps) =
            if topLevelRender then
                SortableLightMap.sortLightMaps Constants.Render.LightMapsMaxDeferred eyeCenter None renderer.IrradianceMap renderer.EnvironmentFilterMap lightMaps
            else
                (Array.zeroCreate Constants.Render.LightMapsMaxDeferred,
                 Array.zeroCreate Constants.Render.LightMapsMaxDeferred,
                 Array.zeroCreate Constants.Render.LightMapsMaxDeferred,
                 Array.zeroCreate Constants.Render.LightMapsMaxDeferred,
                 Array.zeroCreate Constants.Render.LightMapsMaxDeferred,
                 Array.create Constants.Render.LightMapsMaxDeferred renderer.IrradianceMap,
                 Array.create Constants.Render.LightMapsMaxDeferred renderer.EnvironmentFilterMap)

        // sort lights for deferred rendering relative to eye center
        let (lightIds, lightOrigins, lightDirections, lightColors, lightBrightnesses, lightAttenuationLinears, lightAttenuationQuadratics, lightSpecularities, lightCutoffs, lightTypes, lightRadii, lightConeInners, lightConeOuters, lightDesireFogs) =
            SortableLight.sortLights Constants.Render.LightsMaxDeferred eyeCenter renderTasks.Lights

        // compute light shadow indices according to sorted lights
        let lightShadowIndices =
            if topLevelRender
            then SortableLight.sortLightShadowIndices renderer.LightShadowIndices lightIds
            else Array.init Constants.Render.LightsMaxDeferred (constant -1)

        // transition geometry textures to writing
        let (depthTexture, albedoPlusTexture, materialTexture, normalPlusTexture, subdermalPlusTexture, scatterPlusTexture, clearCoatPlusTexture, userDefinedBufferTexture, depthBufferTexture) = physicallyBasedPassAttachments.GeometryAttachments
        let geometryTextureViews = [|depthTexture.ImageView; albedoPlusTexture.ImageView; materialTexture.ImageView; normalPlusTexture.ImageView; subdermalPlusTexture.ImageView; scatterPlusTexture.ImageView; clearCoatPlusTexture.ImageView; userDefinedBufferTexture.ImageView|]
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite depthTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite albedoPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite materialTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite normalPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite subdermalPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite scatterPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite clearCoatPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite userDefinedBufferTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite depthBufferTexture renderer.VulkanContext.RenderCommandBuffer

        // the load operation of the next geometry pass begun, which clears the geometry textures (the depth buffer to the
        // far plane of the reversed depth that geometry renders with) in the first pass begun rather than in a pass of
        // its own
        let geometryResolution = geometryViewport.Bounds.Size
        let mutable loadOperation = ClearAttachmentsReversed Constants.Render.ViewportClearColor
        let takeLoadOperation = fun () ->
            let loadOperation' = loadOperation
            loadOperation <- LoadAttachments
            loadOperation'

        // get the occlusion view that tells what's hidden from the eye
        let occlusionViewOpt =
            if topLevelRender
            then VulkanRenderer3d.getOcclusionViewOpt frustumInterior frustumExterior renderPass renderTasks (view * geometryProjection) (ValueSome eyeCenter) renderer
            else ValueNone

        // deferred terrain rendering, ahead of other geometry so that it occludes what's behind it early
        VulkanRenderer3d.beginTiming "Terrain" topLevelRender renderer
        let pipelineNames = hashSetPlus StringComparer.Ordinal renderTasks.DeferredTerrains.Keys
        for pipelineName in pipelineNames do

            // compute pipeline
            VulkanRenderer3d.beginTiming pipelineName topLevelRender renderer
            let pipeline =
                match renderer.PhysicallyBasedPipelines.UserDefinedTerrainPipelines.TryGetValue pipelineName with
                | (true, pipeline) -> pipeline
                | (false, _) -> renderer.PhysicallyBasedPipelines.DeferredTerrainPipeline

            // render terrains deferred, nearest the eye first so that they occlude the farther terrains behind them
            // early
            // TODO: consider getting rid of frame-based allocation here.
            let terrains = renderTasks.DeferredTerrains[pipelineName].ToArray ()
            Array.sortInPlaceBy (fun struct (descriptor : TerrainDescriptor, _) -> descriptor.Bounds.DistanceSquared eyeCenter) terrains
            if terrains.Length > 0 then
                VulkanRenderer3d.beginPhysicallyBasedTerrain (takeLoadOperation ()) geometryTextureViews depthBufferTexture geometryResolution renderer
                for struct (descriptor, terrainGeometry) in terrains do
                    VulkanRenderer3d.renderPhysicallyBasedTerrain
                        false true eyeCenter view geometryProjection eyeCenter geometryFrustum occlusionViewOpt
                        renderer.LightingConfig.LightShadowSamples renderer.LightingConfig.LightShadowBias renderer.LightingConfig.LightShadowSampleScalar renderer.LightingConfig.LightShadowExponents.X renderer.LightingConfig.LightShadowDensity
                        descriptor renderer.MaterialSamplers terrainGeometry renderer.RenderPassIndex pipeline renderer
                VulkanRenderer3d.endPhysicallyBasedTerrain pipeline renderer.VulkanContext
            VulkanRenderer3d.endTiming topLevelRender renderer

        // end terrain timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // deferred static surface rendering
        // TODO: consider getting rid of frame-based allocation here.
        VulkanRenderer3d.beginTiming "Static" topLevelRender renderer
        let eyeForward = -view.Forward
        let pipelineNames =
            renderTasks.DeferredStatic.Keys
            |> Seq.append renderTasks.DeferredStaticPreBatches.Keys
            |> Seq.map (fun name -> if name = Constants.Render.PipelineNameDefault || renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticPipelines.ContainsKey name then Some name else None)
            |> Seq.definitize
            |> Seq.filter (fun name ->
                (match renderTasks.DeferredStatic.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false) ||
                (match renderTasks.DeferredStaticPreBatches.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false))
            |> hashSetPlus StringComparer.Ordinal
        for pipelineName in pipelineNames do

            // compute pipeline
            VulkanRenderer3d.beginTiming pipelineName topLevelRender renderer
            let pipeline =
                match renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticPipelines.TryGetValue pipelineName with
                | (true, pipeline) -> pipeline
                | (false, _) -> renderer.PhysicallyBasedPipelines.DeferredStaticPipeline

            // begin deferred static surface rendering
            let (eyeDescriptorSet, samplerDescriptorSet) =
                VulkanRenderer3d.beginPhysicallyBasedDeferredSurfaces
                    eyeCenter view geometryProjection renderer.MaterialSamplers (takeLoadOperation ()) geometryTextureViews depthBufferTexture
                    geometryResolution renderer.RenderPassIndex pipeline renderer

            // render deferred static surfaces
            match renderTasks.DeferredStatic.TryGetValue pipelineName with
            | (true, item) ->
                for entry in item do
                    VulkanRenderer3d.renderPhysicallyBasedDeferredSurfaces [||] [||] entry.Value entry.Key.Mirrored entry.Key.StaticSurface eyeDescriptorSet samplerDescriptorSet pipeline renderer
            | (false, _) -> ()

            // render deferred static surface pre-batches front to back
            match renderTasks.DeferredStaticPreBatches.TryGetValue pipelineName with
            | (true, item) ->
                VulkanRenderer3d.renderPhysicallyBasedDeferredSurfacePreBatchesSorted
                    frustumInterior frustumExterior renderPass occlusionViewOpt eyeCenter eyeForward item eyeDescriptorSet samplerDescriptorSet pipeline renderer
            | (false, _) -> ()

            // end deferred static surface rendering
            VulkanRenderer3d.endPhysicallyBasedDeferredSurfaces pipeline renderer.VulkanContext
            VulkanRenderer3d.endTiming topLevelRender renderer

        // end static timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // deferred static surface clipped rendering
        // TODO: consider getting rid of frame-based allocation here.
        VulkanRenderer3d.beginTiming "Static Clipped" topLevelRender renderer
        let pipelineNames =
            renderTasks.DeferredStaticClipped.Keys
            |> Seq.append renderTasks.DeferredStaticClippedPreBatches.Keys
            |> Seq.map (fun name -> if name = Constants.Render.PipelineNameDefault || renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines.ContainsKey name then Some name else None)
            |> Seq.definitize
            |> Seq.filter (fun name ->
                (match renderTasks.DeferredStaticClipped.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false) ||
                (match renderTasks.DeferredStaticClippedPreBatches.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false))
            |> hashSetPlus StringComparer.Ordinal
        for pipelineName in pipelineNames do

            // compute pipeline
            VulkanRenderer3d.beginTiming pipelineName topLevelRender renderer
            let pipeline =
                match renderer.PhysicallyBasedPipelines.UserDefinedDeferredStaticClippedPipelines.TryGetValue pipelineName with
                | (true, pipeline) -> pipeline
                | (false, _) -> renderer.PhysicallyBasedPipelines.DeferredStaticClippedPipeline

            // begin deferred static surface clipped rendering
            let (eyeDescriptorSet, samplerDescriptorSet) =
                VulkanRenderer3d.beginPhysicallyBasedDeferredSurfaces
                    eyeCenter view geometryProjection renderer.MaterialSamplers (takeLoadOperation ()) geometryTextureViews depthBufferTexture
                    geometryResolution renderer.RenderPassIndex pipeline renderer

            // render deferred static surfaces clipped
            match renderTasks.DeferredStaticClipped.TryGetValue pipelineName with
            | (true, item) ->
                for entry in item do
                    VulkanRenderer3d.renderPhysicallyBasedDeferredSurfaces [||] [||] entry.Value entry.Key.Mirrored entry.Key.StaticSurface eyeDescriptorSet samplerDescriptorSet pipeline renderer
            | (false, _) -> ()
        
            // render deferred static surface clipped pre-batches front to back
            match renderTasks.DeferredStaticClippedPreBatches.TryGetValue pipelineName with
            | (true, item) ->
                VulkanRenderer3d.renderPhysicallyBasedDeferredSurfacePreBatchesSorted
                    frustumInterior frustumExterior renderPass occlusionViewOpt eyeCenter eyeForward item eyeDescriptorSet samplerDescriptorSet pipeline renderer
            | (false, _) -> ()

            // end deferred static surface clipped rendering
            VulkanRenderer3d.endPhysicallyBasedDeferredSurfaces pipeline renderer.VulkanContext
            VulkanRenderer3d.endTiming topLevelRender renderer

        // end static clipped timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // deferred foliage rendering
        // TODO: consider getting rid of frame-based allocation here.
        VulkanRenderer3d.beginTiming "Foliage" topLevelRender renderer
        let pipelineNames =
            renderTasks.DeferredFoliage.Keys
            |> Seq.map (fun name ->
                if  name = Constants.Render.PipelineNameDefault ||
                    name = Constants.Render.PipelineNameFoliageImpostor ||
                    renderer.PhysicallyBasedPipelines.UserDefinedFoliagePipelines.ContainsKey name then
                    Some name
                else None)
            |> Seq.definitize
            |> Seq.filter (fun name -> match renderTasks.DeferredFoliage.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false)
            |> hashSetPlus StringComparer.Ordinal
        for pipelineName in pipelineNames do

            // compute pipeline
            VulkanRenderer3d.beginTiming pipelineName topLevelRender renderer
            let pipeline =
                if pipelineName = Constants.Render.PipelineNameFoliageImpostor
                then renderer.PhysicallyBasedPipelines.DeferredFoliageImpostorPipeline
                else
                    match renderer.PhysicallyBasedPipelines.UserDefinedFoliagePipelines.TryGetValue pipelineName with
                    | (true, pipeline) -> pipeline
                    | (false, _) -> renderer.PhysicallyBasedPipelines.DeferredFoliagePipeline

            // begin deferred foliage rendering
            let (eyeDescriptorSet, samplerDescriptorSet) =
                VulkanRenderer3d.beginPhysicallyBasedDeferredSurfaces
                    eyeCenter view geometryProjection renderer.MaterialSamplers (takeLoadOperation ()) geometryTextureViews depthBufferTexture
                    geometryResolution renderer.RenderPassIndex pipeline renderer

            // render deferred foliage pre-batches
            match renderTasks.DeferredFoliage.TryGetValue pipelineName with
            | (true, item) ->
                for entry in item do
                    let struct (surface, propertiesOverride, preBatch, bounds) = entry.Value
                    if not (OcclusionView.isOccluded bounds occlusionViewOpt) then
                        VulkanRenderer3d.renderPhysicallyBasedDeferredFoliagePreBatch frustumInterior frustumExterior renderPass eyeCenter propertiesOverride preBatch surface eyeDescriptorSet samplerDescriptorSet pipeline renderer
            | (false, _) -> ()

            // end deferred foliage rendering
            VulkanRenderer3d.endPhysicallyBasedDeferredSurfaces pipeline renderer.VulkanContext
            VulkanRenderer3d.endTiming topLevelRender renderer

        // end foliage timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // deferred animated rendering
        VulkanRenderer3d.beginTiming "Animated" topLevelRender renderer
        let pipelineNames =
            renderTasks.DeferredAnimated.Keys
            |> Seq.map (fun name -> if name = Constants.Render.PipelineNameDefault || renderer.PhysicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines.ContainsKey name then Some name else None)
            |> Seq.definitize
            |> Seq.filter (fun name -> match renderTasks.DeferredAnimated.TryGetValue name with (true, item) -> item.Count > 0 | (false, _) -> false)
            |> hashSetPlus StringComparer.Ordinal
        for pipelineName in pipelineNames do

            // compute pipeline
            VulkanRenderer3d.beginTiming pipelineName topLevelRender renderer
            let pipeline =
                match renderer.PhysicallyBasedPipelines.UserDefinedDeferredAnimatedPipelines.TryGetValue pipelineName with
                | (true, pipeline) -> pipeline
                | (false, _) -> renderer.PhysicallyBasedPipelines.DeferredAnimatedPipeline

            // begin deferred animated rendering
            let (eyeDescriptorSet, samplerDescriptorSet) =
                VulkanRenderer3d.beginPhysicallyBasedDeferredSurfaces
                    eyeCenter view geometryProjection renderer.MaterialSamplers (takeLoadOperation ()) geometryTextureViews depthBufferTexture
                    geometryResolution renderer.RenderPassIndex pipeline renderer
        
            // render animated surfaces deferred
            for entry in renderTasks.DeferredAnimated[pipelineName] do
                let surfaceKey = entry.Key
                let parameters = entry.Value
                VulkanRenderer3d.renderPhysicallyBasedDeferredSurfaces
                    surfaceKey.MorphTargetWeights surfaceKey.BoneTransforms parameters surfaceKey.Mirrored surfaceKey.AnimatedSurface
                    eyeDescriptorSet samplerDescriptorSet pipeline renderer

            // end deferred animated rendering
            VulkanRenderer3d.endPhysicallyBasedDeferredSurfaces
                pipeline renderer.VulkanContext
            VulkanRenderer3d.endTiming topLevelRender renderer

        // end animated timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // clear the geometry textures in a pass of their own when no geometry pass was begun to clear them
        match loadOperation with
        | ClearAttachmentsReversed _ ->
            let mutable renderArea = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            Hl.withRenderingInfo geometryTextureViews (Some depthBufferTexture.ImageView) renderArea (takeLoadOperation ()) true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (renderer.VulkanContext.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdEndRendering renderer.VulkanContext.RenderCommandBuffer
        | LoadAttachments | DontCareAttachments | ClearAttachments _ -> ()

        // transition geometry textures (except depthBufferTexture) back to reading
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead depthTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead albedoPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead materialTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead normalPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead subdermalPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead scatterPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead clearCoatPlusTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead userDefinedBufferTexture renderer.VulkanContext.RenderCommandBuffer

        // project decals onto the geometry buffers' static surfaces when enabled, lower sorts first so that higher ones
        // draw over them, the passes that follow reading the decal geometry buffers in place of the originals
        VulkanRenderer3d.beginTiming "Decals" topLevelRender renderer
        let (albedoPlusTexture, materialTexture, normalPlusTexture) =
            if  renderer.RendererConfig.DecalsEnabled &&
                renderer.LightingConfig.DecalsEnabled &&
                renderTasks.Decals.Count > 0 then
                let decals =
                    renderTasks.Decals
                    |> Seq.sortBy (fun struct (_, _, decal) -> decal.DecalSort)
                    |> Seq.map (fun struct (material, properties, decal) ->
                        let texCoordsOffset =
                            match decal.InsetOpt with
                            | Some inset ->
                                let albedoMetadata = material.AlbedoTexture.TextureMetadata
                                let texel = v2 albedoMetadata.TextureTexelWidth albedoMetadata.TextureTexelHeight
                                box2 (inset.Min * texel) (inset.Size * texel)
                            | None -> box2 v2Zero v2One
                        { Model = decal.ModelMatrix
                          TexCoordsOffset = texCoordsOffset
                          Material = material
                          MaterialProperties = properties
                          AlbedoEnabled = decal.AlbedoEnabled
                          MaterialEnabled = decal.MaterialEnabled
                          NormalEnabled = decal.NormalEnabled })
                    |> Seq.toArray
                let attachments = passAttachments.SurfaceDecalAttachments
                Decal.drawSurfaceDecals
                    eyeCenter view geometryProjection decals
                    depthTexture albedoPlusTexture materialTexture normalPlusTexture renderer.UnfilteredSampler renderer.MaterialSamplers[4]
                    attachments geometryResolution renderer.RenderPassIndex renderer.CubeMapGeometry renderer.SurfaceDecalPipeline renderer.VulkanContext
                (attachments.DecalAlbedoPlusTexture, attachments.DecalMaterialTexture, attachments.DecalNormalPlusTexture)
            else (albedoPlusTexture, materialTexture, normalPlusTexture)
        VulkanRenderer3d.endTiming topLevelRender renderer

        // weather the geometry buffers' surfaces when the normal pass's weather wets them or covers them in snow, as
        // seen from the eye or captured into a light map, the passes that follow reading the weathered buffers in place
        // of the originals
        VulkanRenderer3d.beginTiming "Weather" topLevelRender renderer
        let surfaceWeatherOpt =
            if topLevelRender then Seq.tryLast renderTasks.SurfaceWeathers
            elif renderPass.IsLightMapPass then
                let mutable normalTasks = Unchecked.defaultof<RenderTasks>
                if renderer.RenderPasses.TryGetValue (NormalPass, &normalTasks)
                then Seq.tryLast normalTasks.SurfaceWeathers
                else None
            else None
        let (albedoPlusTexture, materialTexture, normalPlusTexture, clearCoatPlusTexture) =
            match surfaceWeatherOpt with
            | Some surfaceWeather when surfaceWeather.Wetness > 0.0f || surfaceWeather.SnowCover > 0.0f ->
                let attachments = passAttachments.SurfaceWeatherAttachments
                Weather.drawSurfaceWeather
                    eyeCenter view geometryProjection surfaceWeather.Wetness surfaceWeather.SnowCover surfaceWeather.SnowColor renderer.ObstructionOpt renderer.ObstructionColorTexture
                    depthTexture albedoPlusTexture materialTexture normalPlusTexture clearCoatPlusTexture renderer.UnfilteredSampler
                    attachments geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.SurfaceWeatherPipeline renderer.VulkanContext
                (attachments.WeatheredAlbedoPlusTexture, attachments.WeatheredMaterialTexture, attachments.WeatheredNormalPlusTexture, attachments.WeatheredClearCoatPlusTexture)
            | Some _ | None -> (albedoPlusTexture, materialTexture, normalPlusTexture, clearCoatPlusTexture)
        VulkanRenderer3d.endTiming topLevelRender renderer

        // gather shadow resources
        VulkanRenderer3d.beginTiming "Lighting" topLevelRender renderer
        let shadowTextureArray = fst renderer.PhysicallyBasedShadowAttachments.ShadowTextureArrayAttachments
        let shadowMapArray = fst renderer.PhysicallyBasedShadowAttachments.ShadowMapArrayAttachments
        let shadowCascades = Array.map fst renderer.PhysicallyBasedShadowAttachments.ShadowCascadeArrayAttachmentsArray
        let shadowVistas = renderer.ShadowVistaTextures
        let shadowNear = Constants.Render.NearPlaneDistanceInterior
        let sssEnabled = if renderer.RendererConfig.SssEnabled && renderer.LightingConfig.SssEnabled then 1 else 0

        // deferred render quad to light accum texture
        let lightAccumTexture = physicallyBasedPassAttachments.LightingAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite lightAccumTexture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawPhysicallyBasedDeferredLighting3dSurface
            eyeCenter view geometryProjection renderer.LightingConfig.LightCutoffMargin renderer.LightingConfig.LightShadowSamples renderer.LightingConfig.LightShadowBias renderer.LightingConfig.LightShadowSampleScalar renderer.LightingConfig.LightShadowExponents.X renderer.LightingConfig.LightShadowExponents renderer.LightingConfig.LightShadowDensity sssEnabled
            depthTexture albedoPlusTexture materialTexture normalPlusTexture subdermalPlusTexture scatterPlusTexture clearCoatPlusTexture userDefinedBufferTexture shadowTextureArray shadowMapArray shadowCascades shadowVistas
            lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices (min lightIds.Length renderTasks.Lights.Count) shadowNear renderer.ShadowMatricesFlipped
            renderer.UnfilteredSampler renderer.FilteredSampler
            geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry lightAccumTexture renderer.PhysicallyBasedPipelines.DeferredLighting3dPipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead lightAccumTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // setup fogging textures and viewport
        VulkanRenderer3d.beginTiming "Fogging" topLevelRender renderer
        let ssvfEnabled = if renderer.RendererConfig.SsvfEnabled && renderer.LightingConfig.SsvfEnabled then 1 else 0
        let foggingHeightFalloff = if renderer.LightingConfig.FoggingThickness > 0.0f then 1.0f / renderer.LightingConfig.FoggingThickness else 0.0f
        let fogAccumTexture =

            // but only when desired
            if topLevelRender && ssvfEnabled = 1 && lightDesireFogs.Length > 0 then

                // deferred render quad to fogging textures
                let fogAccumTexture = renderer.PhysicallyBasedEyeAttachments.FoggingAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite fogAccumTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawPhysicallyBasedDeferredFogging3dSurface
                    eyeCenter view geometryProjection renderer.LightingConfig.LightCutoffMargin
                    renderer.LightingConfig.FoggingVarianceOffset renderer.LightingConfig.FoggingVariance renderer.LightingConfig.FoggingVarianceScale renderer.LightingConfig.FoggingBaseHeight foggingHeightFalloff
                    renderer.LightingConfig.SsvfIntensity renderer.LightingConfig.SsvfSteps renderer.LightingConfig.SsvfAsymmetry shadowNear
                    depthTexture shadowTextureArray shadowMapArray shadowCascades shadowVistas renderer.FogNoiseTexture lightMaps.Length renderer.LightingConfig.LightMapSingletonBlendMargin
                    lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices (min lightIds.Length renderTasks.Lights.Count)
                    renderer.ShadowMatricesFlipped renderer.UnfilteredSampler renderer.FilteredSampler renderer.NoiseSampler fogAccumTexture
                    geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredFogging3dPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead fogAccumTexture renderer.VulkanContext.RenderCommandBuffer

                // deferred render down-sample filter quad to down-sample texture
                let downSampleColorTexture = renderer.PhysicallyBasedEyeAttachments.DownSampleColorAttachment
                let downSampleDepthTexture = renderer.PhysicallyBasedEyeAttachments.DownSampleDepthAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite downSampleColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite downSampleDepthTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterDownSampleSurface
                    fogAccumTexture depthTexture renderer.FilteredSampler downSampleColorTexture.ImageView downSampleDepthTexture.ImageView
                    (geometryResolution / 2) renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBilateralDownSamplePipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead downSampleColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead downSampleDepthTexture renderer.VulkanContext.RenderCommandBuffer

                // deferred render up-sample filter quad to up-sample texture
                let upSampleColorTexture = renderer.PhysicallyBasedEyeAttachments.UpSampleColorAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite upSampleColorTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterUpSampleSurface
                    downSampleColorTexture downSampleDepthTexture depthTexture renderer.FilteredSampler upSampleColorTexture.ImageView
                    geometryResolution renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBilateralUpSamplePipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead upSampleColorTexture renderer.VulkanContext.RenderCommandBuffer

                // blit up-sample texture to fog accum texture
                Texture.recordTransitionLayout ColorAttachmentRead TransferSrc upSampleColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentRead TransferDst fogAccumTexture renderer.VulkanContext.RenderCommandBuffer
                let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
                let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
                DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, upSampleColorTexture.Image, TransferSrc.VkImageLayout, fogAccumTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
                Texture.recordTransitionLayout TransferSrc ColorAttachmentRead upSampleColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout TransferDst ColorAttachmentRead fogAccumTexture renderer.VulkanContext.RenderCommandBuffer
                fogAccumTexture

            // just use black texture
            else renderer.BlackTexture
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run light mapping pass
        VulkanRenderer3d.beginTiming "Light Mapping" topLevelRender renderer
        let lightMappingTexture =

            // but only when desired
            if renderer.RendererConfig.LightMappingEnabled then
                let lightMappingTexture = physicallyBasedPassAttachments.LightMappingAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite lightMappingTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawPhysicallyBasedDeferredLightMappingSurface
                    eyeCenter view geometryProjection lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses
                    (min lightMaps.Length Constants.Render.LightMapsMaxDeferred) renderer.LightingConfig.LightMapSingletonBlendMargin
                    renderTasks.Lights.Count depthTexture normalPlusTexture renderer.UnfilteredSampler lightMappingTexture
                    geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredLightMappingPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead lightMappingTexture renderer.VulkanContext.RenderCommandBuffer
                lightMappingTexture

            // just use black texture
            else renderer.BlackTexture
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run ambient pass
        VulkanRenderer3d.beginTiming "Ambient" topLevelRender renderer
        let ambientTexture = physicallyBasedPassAttachments.AmbientAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ambientTexture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawPhysicallyBasedDeferredAmbientSurface
            eyeCenter view geometryProjection lightMapFallback.AmbientColor lightMapFallback.AmbientBrightness lightMapAmbientColors lightMapAmbientBrightnesses depthTexture lightMappingTexture renderer.UnfilteredSampler ambientTexture
            geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredAmbientPipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ambientTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run irradiance pass
        VulkanRenderer3d.beginTiming "Irradiance" topLevelRender renderer
        let irradianceTexture = physicallyBasedPassAttachments.IrradianceAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite irradianceTexture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawPhysicallyBasedDeferredIrradianceSurface
            eyeCenter view geometryProjection depthTexture normalPlusTexture lightMappingTexture lightMapFallback.IrradianceMap lightMapIrradianceMaps renderer.UnfilteredSampler renderer.FilteredSampler irradianceTexture
            geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredIrradiancePipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead irradianceTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run environment filter pass
        VulkanRenderer3d.beginTiming "Environment Filter" topLevelRender renderer
        let environmentFilterTexture = physicallyBasedPassAttachments.EnvironmentFilterAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite environmentFilterTexture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawPhysicallyBasedDeferredEnvironmentFilterSurface
            eyeCenter view geometryProjection lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses
            depthTexture materialTexture normalPlusTexture clearCoatPlusTexture lightMappingTexture lightMapFallback.EnvironmentFilterMap lightMapEnvironmentFilterMaps renderer.UnfilteredSampler renderer.FilteredSampler environmentFilterTexture
            geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredEnvironmentFilterPipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead environmentFilterTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run ssao pass
        VulkanRenderer3d.beginTiming "Ssao" topLevelRender renderer
        let ssaoTexture =

            // but only when desired
            if renderer.RendererConfig.SsaoEnabled && renderer.LightingConfig.SsaoEnabled then

                // render deferred ssao
                let ssaoResolution = geometryViewport.SsaoResolution
                let ssaoUnfilteredTexture = physicallyBasedPassAttachments.SsaoUnfilteredAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ssaoUnfilteredTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawPhysicallyBasedDeferredSsaoSurface
                    eyeCenter view geometryProjection
                    renderer.LightingConfig.SsaoIntensity renderer.LightingConfig.SsaoBias renderer.LightingConfig.SsaoRadius renderer.LightingConfig.SsaoDistanceMax renderer.RendererConfig.SsaoSampleCount
                    depthTexture normalPlusTexture renderer.UnfilteredSampler ssaoUnfilteredTexture
                    ssaoResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsaoPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ssaoUnfilteredTexture renderer.VulkanContext.RenderCommandBuffer

                // filter deferred ssao
                let ssaoFilteredTexture = physicallyBasedPassAttachments.SsaoFilteredAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ssaoFilteredTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterBoxSurface
                    ssaoUnfilteredTexture renderer.UnfilteredSampler ssaoFilteredTexture ssaoResolution
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBox1dPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ssaoFilteredTexture renderer.VulkanContext.RenderCommandBuffer
                ssaoFilteredTexture

            // just use white texture
            else renderer.WhiteTexture
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run ssgi pass
        VulkanRenderer3d.beginTiming "Ssgi" topLevelRender renderer
        let ssgiEnabled = renderer.RendererConfig.SsgiEnabled && renderer.LightingConfig.SsgiEnabled
        let ssgiTexture =

            // but only when desired
            if ssgiEnabled then

                // render deferred ssgi, varying its noise by frame when it's to be accumulated over time
                let ssgiResolution = geometryViewport.SsgiResolution
                let ssgiUnfilteredTexture = physicallyBasedPassAttachments.SsgiUnfilteredAttachment
                let frameIndex = if topLevelRender && renderer.LightingConfig.SsgiTemporal then renderer.SsgiFrameIndex else 0
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ssgiUnfilteredTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawPhysicallyBasedDeferredSsgiSurface
                    eyeCenter view geometryProjection
                    renderer.LightingConfig.SsgiIntensity renderer.LightingConfig.SsgiDistanceMax renderer.LightingConfig.SsgiRayThickness
                    renderer.LightingConfig.SsgiLuminanceMax
                    renderer.RendererConfig.SsgiSampleCount renderer.LightingConfig.SsgiSteps frameIndex
                    depthTexture albedoPlusTexture materialTexture normalPlusTexture lightAccumTexture ambientTexture irradianceTexture ssaoTexture
                    renderer.UnfilteredSampler ssgiUnfilteredTexture
                    ssgiResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsgiPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ssgiUnfilteredTexture renderer.VulkanContext.RenderCommandBuffer

                // accumulate unfiltered ssgi over time when desired so that history holds only traced samples
                let ssgiAccumulatedTexture =
                    if topLevelRender && renderer.LightingConfig.SsgiTemporal then

                        // discard history when the eye cuts to somewhere else since nothing in it would be reusable
                        let eyeForward = v3 view.M13 view.M23 view.M33
                        let eyeMovement = (eyeCenter - renderer.SsgiEyeCenterPrevious).Magnitude
                        let eyeRotation = acos (Math.Clamp (Vector3.Dot (eyeForward, renderer.SsgiEyeForwardPrevious), -1.0f, 1.0f))
                        if  eyeMovement > Constants.Render.SsgiTemporalCutDistance ||
                            eyeRotation > Constants.Render.SsgiTemporalCutAngle then
                            renderer.SsgiHistoryValid <- false

                        // resolve current ssgi with history read from one history attachment into the other
                        let (historyTexture, historyDistanceTexture) = renderer.PhysicallyBasedEyeAttachments.SsgiTemporalAttachments[renderer.SsgiHistoryIndex]
                        let historyIndexNext = 1 - renderer.SsgiHistoryIndex
                        let (resolveTexture, resolveDistanceTexture) = renderer.PhysicallyBasedEyeAttachments.SsgiTemporalAttachments[historyIndexNext]
                        let historyValid = if renderer.SsgiHistoryValid then 1 else 0
                        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite resolveTexture renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite resolveDistanceTexture renderer.VulkanContext.RenderCommandBuffer
                        PhysicallyBased.drawPhysicallyBasedDeferredSsgiTemporalSurface
                            eyeCenter view geometryProjection renderer.SsgiViewProjectionPrevious renderer.SsgiEyeCenterPrevious
                            renderer.LightingConfig.SsgiTemporalBlend renderer.LightingConfig.SsgiTemporalClipGamma historyValid Constants.Render.SsgiTemporalDepthTolerance
                            depthTexture ssgiUnfilteredTexture historyTexture historyDistanceTexture
                            renderer.UnfilteredSampler renderer.FilteredSampler [|resolveTexture.ImageView; resolveDistanceTexture.ImageView|]
                            ssgiResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsgiTemporalPipeline renderer.VulkanContext
                        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead resolveTexture renderer.VulkanContext.RenderCommandBuffer
                        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead resolveDistanceTexture renderer.VulkanContext.RenderCommandBuffer

                        // advance temporal state
                        renderer.SsgiHistoryIndex <- historyIndexNext
                        renderer.SsgiHistoryValid <- true
                        renderer.SsgiEyeCenterPrevious <- eyeCenter
                        renderer.SsgiEyeForwardPrevious <- eyeForward
                        renderer.SsgiViewProjectionPrevious <- view * geometryProjection.Flipped
                        renderer.SsgiFrameIndex <- (inc renderer.SsgiFrameIndex) % Constants.Render.SsgiJitterFrames
                        resolveTexture

                    // otherwise use unfiltered ssgi alone
                    else ssgiUnfilteredTexture

                // filter accumulated ssgi over a-trous passes, widest first and each halving the spacing of its taps so
                // that narrower passes smooth over the bands that wider ones leave alongside edges, ping-ponging between
                // the unfiltered and filtered attachments
                let ssgiFilteredTexture = physicallyBasedPassAttachments.SsgiFilteredAttachment
                for pass in 0 .. dec Constants.Render.SsgiFilterPasses do
                    let (sourceTexture, targetTexture) =
                        if pass = 0 then (ssgiAccumulatedTexture, ssgiFilteredTexture)
                        elif pass % 2 = 0 then (ssgiUnfilteredTexture, ssgiFilteredTexture)
                        else (ssgiFilteredTexture, ssgiUnfilteredTexture)
                    let spacing = single (1 <<< (dec Constants.Render.SsgiFilterPasses - pass))
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite targetTexture renderer.VulkanContext.RenderCommandBuffer
                    PhysicallyBased.drawPhysicallyBasedDeferredSsgiFilterSurface
                        (v2 (spacing / single ssgiResolution.X) (spacing / single ssgiResolution.Y))
                        depthTexture normalPlusTexture sourceTexture renderer.UnfilteredSampler targetTexture
                        ssgiResolution renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsgiFilterPipeline renderer.VulkanContext
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead targetTexture renderer.VulkanContext.RenderCommandBuffer

                // use filtered ssgi, which an even number of passes ends in the unfiltered attachment
                if Constants.Render.SsgiFilterPasses % 2 = 0 then ssgiUnfilteredTexture else ssgiFilteredTexture

            // just use black texture
            else renderer.BlackTexture

        // discard ssgi history while it's not being accumulated so that stale history isn't used when it resumes
        if topLevelRender && not (ssgiEnabled && renderer.LightingConfig.SsgiTemporal) then renderer.SsgiHistoryValid <- false
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run ssrl pass
        VulkanRenderer3d.beginTiming "Ssrl" topLevelRender renderer
        let ssrlEnabled = renderer.RendererConfig.SsrlEnabled && renderer.LightingConfig.SsrlEnabled
        let ssrlTexture =

            // but only when desired
            if ssrlEnabled then

                // render deferred ssrl, jittering its march when it's to be accumulated over time
                let (ssrlColorTexture, ssrlDistanceTexture) = physicallyBasedPassAttachments.SsrlAttachments
                let jitterEnabled = if topLevelRender && renderer.LightingConfig.SsrlTemporal then 1 else 0
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ssrlColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite ssrlDistanceTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawPhysicallyBasedDeferredSsrlSurface
                    eyeCenter view geometryProjection
                    renderer.LightingConfig.SsrlIntensity renderer.LightingConfig.SsrlBoost renderer.LightingConfig.SsrlDetail renderer.LightingConfig.SsrlRefinementsMax renderer.LightingConfig.SsrlRayThickness renderer.LightingConfig.SsrlTowardEyeCutoff
                    renderer.LightingConfig.SsrlDistanceCutoff renderer.LightingConfig.SsrlDistanceCutoffMargin
                    renderer.LightingConfig.SsrlRoughnessCutoff renderer.LightingConfig.SsrlRoughnessCutoffMargin renderer.LightingConfig.SsrlSlopeCutoff renderer.LightingConfig.SsrlSlopeCutoffMargin
                    renderer.LightingConfig.SsrlEdgeHorizontalMargin renderer.LightingConfig.SsrlEdgeVerticalMargin
                    renderer.SsrlFrameIndex jitterEnabled
                    depthTexture albedoPlusTexture materialTexture normalPlusTexture clearCoatPlusTexture lightAccumTexture ambientTexture irradianceTexture
                    renderer.UnfilteredSampler [|ssrlColorTexture.ImageView; ssrlDistanceTexture.ImageView|] geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsrlPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ssrlColorTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead ssrlDistanceTexture renderer.VulkanContext.RenderCommandBuffer

                // accumulate deferred ssrl over time when desired
                if topLevelRender && renderer.LightingConfig.SsrlTemporal then

                    // discard history when the eye cuts to somewhere else since nothing in it would be reusable
                    let eyeForward = v3 view.M13 view.M23 view.M33
                    let eyeMovement = (eyeCenter - renderer.SsrlEyeCenterPrevious).Magnitude
                    let eyeRotation = acos (Math.Clamp (Vector3.Dot (eyeForward, renderer.SsrlEyeForwardPrevious), -1.0f, 1.0f))
                    if  eyeMovement > Constants.Render.SsrlTemporalCutDistance ||
                        eyeRotation > Constants.Render.SsrlTemporalCutAngle then
                        renderer.SsrlHistoryValid <- false

                    // resolve current ssrl with history read from one history attachment into the other
                    let (historyColorTexture, historyDistanceTexture) = renderer.PhysicallyBasedEyeAttachments.SsrlTemporalAttachments[renderer.SsrlHistoryIndex]
                    let historyIndexNext = 1 - renderer.SsrlHistoryIndex
                    let (resolveColorTexture, resolveDistanceTexture) = renderer.PhysicallyBasedEyeAttachments.SsrlTemporalAttachments[historyIndexNext]
                    let historyValid = if renderer.SsrlHistoryValid then 1 else 0
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite resolveColorTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite resolveDistanceTexture renderer.VulkanContext.RenderCommandBuffer
                    PhysicallyBased.drawPhysicallyBasedDeferredSsrlTemporalSurface
                        eyeCenter view geometryProjection renderer.SsrlViewProjectionPrevious renderer.SsrlEyeCenterPrevious
                        renderer.LightingConfig.SsrlTemporalBlend historyValid Constants.Render.SsrlTemporalDepthTolerance renderer.LightingConfig.SsrlRoughnessCutoff
                        depthTexture materialTexture clearCoatPlusTexture ssrlColorTexture ssrlDistanceTexture historyColorTexture historyDistanceTexture
                        renderer.UnfilteredSampler renderer.FilteredSampler [|resolveColorTexture.ImageView; resolveDistanceTexture.ImageView|]
                        geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredSsrlTemporalPipeline renderer.VulkanContext
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead resolveColorTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead resolveDistanceTexture renderer.VulkanContext.RenderCommandBuffer

                    // advance temporal state
                    renderer.SsrlHistoryIndex <- historyIndexNext
                    renderer.SsrlHistoryValid <- true
                    renderer.SsrlEyeCenterPrevious <- eyeCenter
                    renderer.SsrlEyeForwardPrevious <- eyeForward
                    renderer.SsrlViewProjectionPrevious <- view * geometryProjection.Flipped
                    renderer.SsrlFrameIndex <- (inc renderer.SsrlFrameIndex) % Constants.Render.SsrlJitterFrames
                    resolveColorTexture

                // otherwise use current ssrl alone
                else ssrlColorTexture

            // just use black texture
            else renderer.BlackTexture

        // discard ssrl history while it's not being accumulated so that stale history isn't used when it resumes
        if topLevelRender && not (ssrlEnabled && renderer.LightingConfig.SsrlTemporal) then renderer.SsrlHistoryValid <- false
        VulkanRenderer3d.endTiming topLevelRender renderer

        // setup coloring attachments
        VulkanRenderer3d.beginTiming "Coloring" topLevelRender renderer
        let (colorTexture, depth2Texture) = physicallyBasedPassAttachments.ColoringAttachments
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite depth2Texture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawPhysicallyBasedDeferredColoringSurface
            eyeCenter view geometryProjection (if ssrlEnabled then 1 else 0)
            depthTexture albedoPlusTexture materialTexture normalPlusTexture clearCoatPlusTexture userDefinedBufferTexture lightAccumTexture renderer.BrdfTexture ambientTexture irradianceTexture environmentFilterTexture ssaoTexture ssgiTexture ssrlTexture
            renderer.UnfilteredSampler renderer.FilteredSampler [|colorTexture.ImageView; depth2Texture.ImageView|] geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredColoringPipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead colorTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead depth2Texture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // begin rendering to depth and composition attachments
        VulkanRenderer3d.beginTiming "Composition" topLevelRender renderer
        let compositionTexture = physicallyBasedPassAttachments.CompositionAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite depthTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite compositionTexture renderer.VulkanContext.RenderCommandBuffer

        // find the water whose waves the eye may be beneath when rendering from the eye, the lowest should there be
        // several
        let underwaterOpt =
            if topLevelRender then
                renderTasks.Waters
                |> Seq.filter (fun water -> eyeCenter.Y < water.WaterLevel + VulkanRenderer3d.getWaterReach water)
                |> Seq.sortBy (fun water -> water.WaterLevel)
                |> Seq.tryHead
            else None

        // deferred render composition quad to composition attachment, without the air's distance fog while the eye is
        // beneath water level
        let beneathWaterLevel = match underwaterOpt with Some water -> eyeCenter.Y < water.WaterLevel | None -> false
        let distanceFogEnabled = if renderer.LightingConfig.DistanceFogEnabled && not beneathWaterLevel then 1 else 0
        let distanceFogType = renderer.LightingConfig.DistanceFogType.Enumerate
        let fogObstructionOpt = if renderer.LightingConfig.DistanceFogObstructing then renderer.ObstructionOpt else ValueNone
        PhysicallyBased.drawPhysicallyBasedDeferredCompositionSurface
            eyeCenter view geometryProjection renderer.LightingConfig.FoggingVarianceOffset renderer.LightingConfig.FoggingVariance renderer.LightingConfig.FoggingVarianceScale renderer.LightingConfig.FoggingBaseHeight foggingHeightFalloff
            distanceFogEnabled distanceFogType renderer.LightingConfig.DistanceFogStart renderer.LightingConfig.DistanceFogFinish renderer.LightingConfig.DistanceFogDensity renderer.LightingConfig.DistanceFogColor fogObstructionOpt
            depth2Texture userDefinedBufferTexture colorTexture fogAccumTexture renderer.FogNoiseTexture renderer.ObstructionColorTexture renderer.UnfilteredSampler renderer.NoiseSampler compositionTexture
            geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredCompositionPipeline renderer.VulkanContext
        VulkanRenderer3d.endTiming topLevelRender renderer

        // compute the state that water and forward surfaces begin rendering with
        VulkanRenderer3d.beginTiming "Water" topLevelRender renderer
        let ssrrEnabled = if renderer.RendererConfig.SsrrEnabled && renderer.LightingConfig.SsrrEnabled then 1 else 0
        let forwardSsvfSteps = renderer.LightingConfig.SsvfSteps * 2 // HACK: need an increase in forward-rendered steps since they don't get a blur pass.
        let beginForwardSurfaces = fun pipeline ->
            VulkanRenderer3d.beginPhysicallyBasedForwardSurfaces
                eyeCenter view geometryProjection renderer.LightingConfig.LightCutoffMargin lightAmbientColor lightAmbientBrightness
                renderer.LightingConfig.LightShadowSamples renderer.LightingConfig.LightShadowBias renderer.LightingConfig.LightShadowSampleScalar renderer.LightingConfig.LightShadowExponents.X renderer.LightingConfig.LightShadowExponents renderer.LightingConfig.LightShadowDensity
                renderer.LightingConfig.FoggingBaseHeight foggingHeightFalloff distanceFogEnabled distanceFogType renderer.LightingConfig.DistanceFogStart renderer.LightingConfig.DistanceFogFinish renderer.LightingConfig.DistanceFogDensity renderer.LightingConfig.DistanceFogColor ssvfEnabled renderer.LightingConfig.SsvfIntensity forwardSsvfSteps renderer.LightingConfig.SsvfAsymmetry
                ssrrEnabled renderer.LightingConfig.SsrrIntensity renderer.LightingConfig.SsrrDetail renderer.LightingConfig.SsrrRefinementsMax renderer.LightingConfig.SsrrRayThickness renderer.LightingConfig.SsrrDistanceCutoff renderer.LightingConfig.SsrrDistanceCutoffMargin renderer.LightingConfig.SsrrEdgeHorizontalMargin renderer.LightingConfig.SsrrEdgeVerticalMargin shadowNear
                depth2Texture colorTexture renderer.BrdfTexture lightMapFallback.IrradianceMap lightMapFallback.EnvironmentFilterMap renderer.MaterialSamplers [|depthTexture.ImageView; compositionTexture.ImageView|] depthBufferTexture.ImageView geometryResolution renderer.RenderPassIndex pipeline renderer.VulkanContext

        // render water to depth and composition attachments ahead of atmosphere so that it's hazed with distance like the
        // rest of the scene, and ahead of lightning, precipitation, and forward surfaces so that they show over it,
        // lighting it by the light maps and lights nearest the eye since it reaches the horizon
        for water in renderTasks.Waters do
            let pipeline =
                match renderer.PhysicallyBasedPipelines.UserDefinedWaterPipelines.TryGetValue water.Material.PipelineName with
                | (true, pipeline) -> pipeline
                | (false, _) -> renderer.PhysicallyBasedPipelines.ForwardWaterPipeline
            let (lightMapOrigins, lightMapMins, lightMapSizes, lightMapAmbientColors, lightMapAmbientBrightnesses, lightMapIrradianceMaps, lightMapEnvironmentFilterMaps) =
                SortableLightMap.sortLightMaps Constants.Render.LightMapsMaxWater eyeCenter None lightMapFallback.IrradianceMap lightMapFallback.EnvironmentFilterMap lightMaps
            let (lightIds, lightOrigins, lightDirections, lightColors, lightBrightnesses, lightAttenuationLinears, lightAttenuationQuadratics, lightSpecularities, lightCutoffs, lightTypes, lightRadii, lightConeInners, lightConeOuters, lightDesireFogs) =
                SortableLight.sortLights Constants.Render.LightsMaxWater eyeCenter renderTasks.Lights
            let lightShadowIndices =
                SortableLight.sortLightShadowIndices renderer.LightShadowIndices lightIds
            let (uniformsDescriptorSet, samplersDescriptorSet) = beginForwardSurfaces pipeline
            VulkanRenderer3d.renderPhysicallyBasedWater
                eyeCenter geometryFrustum occlusionViewOpt topLevelRender water
                lightMapIrradianceMaps lightMapEnvironmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses (min lightMaps.Length Constants.Render.LightMapsMaxWater) renderer.LightingConfig.LightMapSingletonBlendMargin
                lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices (min lightIds.Length renderTasks.Lights.Count) renderer.ShadowMatricesFlipped
                uniformsDescriptorSet samplersDescriptorSet pipeline renderer
            VulkanRenderer3d.endPhysicallyBasedForwardSurfaces pipeline renderer.VulkanContext
        VulkanRenderer3d.endTiming topLevelRender renderer

        // attempt to render atmosphere, otherwise sky box, to composition attachment, fogging it as distance fog fogs
        // what's infinitely far away
        VulkanRenderer3d.beginTiming "Sky / Atmosphere" topLevelRender renderer
        let skyFogColor = if distanceFogEnabled = 1 then renderer.LightingConfig.DistanceFogColor else Color.Zero
        let skyFogParams = v4 renderer.LightingConfig.DistanceFogStart renderer.LightingConfig.DistanceFogFinish renderer.LightingConfig.DistanceFogDensity (single distanceFogType)
        let skyFogHeight = v4 renderer.LightingConfig.FoggingBaseHeight foggingHeightFalloff eyeCenter.Y 0.0f
        match VulkanRenderer3d.getLastAtmosphereOpt renderPass renderer with
        | Some atmosphere ->
            let lightningOpt = if topLevelRender then Seq.tryLast renderTasks.Lightnings else None
            let atmosphereStruct = VulkanRenderer3d.makeAtmosphereStruct atmosphere lightningOpt skyFogColor skyFogParams skyFogHeight
            Atmosphere.drawAtmosphereClouds
                eyeCenter view geometryProjection atmosphereStruct renderer.AtmosphereLookups renderer.FilteredSampler renderer.NoiseSampler
                renderer.RenderPassIndex renderer.FullScreenGeometry passAttachments.AtmosphereCloudAttachments renderer.AtmosphereCloudsPipeline renderer.VulkanContext
            let lookups = renderer.AtmosphereLookups
            let cloudAttachments = passAttachments.AtmosphereCloudAttachments
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead depthTexture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawPhysicallyBasedDeferredAtmosphereSurface
                eyeCenter view geometryProjection atmosphereStruct
                depthTexture fogAccumTexture lookups.TransmittanceTexture lookups.MultiScatteringTexture cloudAttachments.CloudTexture cloudAttachments.CloudDistanceTexture
                renderer.UnfilteredSampler renderer.FilteredSampler compositionTexture
                geometryResolution renderer.RenderPassIndex renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredAtmospherePipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite depthTexture renderer.VulkanContext.RenderCommandBuffer
        | None ->
            match skyBoxOpt with
            | Some (cubeMapColor, cubeMapBrightness, cubeMap, _) ->
                SkyBox.drawSkyBox
                    eyeCenter viewSkyBox windowProjection cubeMapColor cubeMapBrightness skyFogColor skyFogParams skyFogHeight cubeMap fogAccumTexture renderer.CubeMapGeometry renderer.FilteredSampler
                    compositionTexture depthBufferTexture geometryResolution LoadAttachments renderer.SkyBoxPipeline renderer.VulkanContext
            | None ->
                if not topLevelRender then
                    SkyBox.drawSkyBox // let a light map see the same white that the fallback light map is made from when there's no sky
                        eyeCenter viewSkyBox windowProjection Color.White 1.0f skyFogColor skyFogParams skyFogHeight renderer.CubeMap fogAccumTexture renderer.CubeMapGeometry renderer.FilteredSampler
                        compositionTexture depthBufferTexture geometryResolution LoadAttachments renderer.SkyBoxPipeline renderer.VulkanContext
        VulkanRenderer3d.endTiming topLevelRender renderer

        // attempt to render a lightning bolt over the scene, only from the eye since light maps shouldn't capture it
        VulkanRenderer3d.beginTiming "Lightning" topLevelRender renderer
        if topLevelRender then
            match Seq.tryLast renderTasks.Lightnings with
            | Some lightning ->
                Weather.drawLightning
                    eyeCenter view geometryProjection
                    lightning.LightningColor lightning.LightningBrightness lightning.LightningTop lightning.LightningBottom lightning.LightningSeed
                    compositionTexture depthBufferTexture geometryResolution renderer.RenderPassIndex renderer.QuadGeometry renderer.LightningPipeline renderer.VulkanContext
            | None -> ()
        VulkanRenderer3d.endTiming topLevelRender renderer

        // attempt to render precipitation over the scene, only from the eye since light maps shouldn't capture it
        VulkanRenderer3d.beginTiming "Precipitation" topLevelRender renderer
        if topLevelRender then
            match Seq.tryLast renderTasks.Precipitations with
            | Some precipitation ->
                Weather.drawPrecipitation
                    eyeCenter view geometryProjection
                    precipitation.Wind precipitation.WindOffset precipitation.Rain precipitation.RainColor precipitation.RainWidth precipitation.Snow precipitation.SnowColor precipitation.SnowSize
                    precipitation.FallOffsets precipitation.SwayOffset precipitation.SkyLight precipitation.CeilingOpt
                    (match underwaterOpt with Some water -> water.WaterLevel | None -> Single.NegativeInfinity) renderer.LightingConfig.LightCutoffMargin
                    lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightCutoffs lightTypes lightConeInners lightConeOuters lightShadowIndices (min lightIds.Length renderTasks.Lights.Count)
                    renderer.ShadowMatricesFlipped renderer.ObstructionOpt renderer.ObstructionColorTexture shadowTextureArray shadowMapArray renderer.UnfilteredSampler
                    compositionTexture depthBufferTexture geometryResolution renderer.QuadGeometry renderer.PrecipitationPipeline renderer.VulkanContext
            | None -> ()
        VulkanRenderer3d.endTiming topLevelRender renderer

        // render forward (static and animated) surfaces to depth and composition attachments
        VulkanRenderer3d.beginTiming "Forward" topLevelRender renderer
        let mutable forwardPipeline = renderer.PhysicallyBasedPipelines.ForwardStaticPipeline // speculatively start with forward static
        let mutable uniformsDescriptorSet = Unchecked.defaultof<_>
        let mutable samplersDescriptorSet = Unchecked.defaultof<_>
        let beginBatch = fun () ->
            let (uniformsDescriptorSet', samplersDescriptorSet') = beginForwardSurfaces forwardPipeline
            uniformsDescriptorSet <- uniformsDescriptorSet'
            samplersDescriptorSet <- samplersDescriptorSet'
        let endBatch = fun () -> VulkanRenderer3d.endPhysicallyBasedForwardSurfaces forwardPipeline renderer.VulkanContext
        let checkBatch = fun forwardPipeline' ->
            if refNeq forwardPipeline forwardPipeline' then
                endBatch ()
                forwardPipeline <- forwardPipeline'
                beginBatch ()
        beginBatch ()

        // sort forward surfaces from far to near
        let forwardSurfacesSortBuffer = VulkanRenderer3d.sortForwardSurfaces eyeCenter renderTasks.Forward renderer.ForwardSurfacesComparer renderer.ForwardSurfacesSortBuffer
        for struct (_, _, model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface, _, _) in forwardSurfacesSortBuffer do
            renderTasks.ForwardSorted.Add struct (model, castShadow, presence, bounds, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface)
        forwardSurfacesSortBuffer.Clear ()

        // render forward (static and animated) surfaces to depth and composition attachments
        for (model, _, presence, _, texCoordsOffset, properties, morphTargetWeights, boneTransformsOpt, surface) in renderTasks.ForwardSorted do
            let pipeline =
                if boneTransformsOpt.IsNone then
                    match renderer.PhysicallyBasedPipelines.UserDefinedForwardStaticPipelines.TryGetValue surface.SurfaceMaterial.PipelineName with
                    | (true, pipeline) -> pipeline
                    | (false, _) -> renderer.PhysicallyBasedPipelines.ForwardStaticPipeline
                else
                    match renderer.PhysicallyBasedPipelines.UserDefinedForwardAnimatedPipelines.TryGetValue surface.SurfaceMaterial.PipelineName with
                    | (true, pipeline) -> pipeline
                    | (false, _) -> renderer.PhysicallyBasedPipelines.ForwardAnimatedPipeline
            checkBatch pipeline
            let (lightMapOrigins, lightMapMins, lightMapSizes, lightMapAmbientColors, lightMapAmbientBrightnesses, lightMapIrradianceMaps, lightMapEnvironmentFilterMaps) =
                let surfaceBounds = surface.SurfaceBounds.Transform model
                SortableLightMap.sortLightMaps Constants.Render.LightMapsMaxForward model.Translation (Some surfaceBounds) lightMapFallback.IrradianceMap lightMapFallback.EnvironmentFilterMap lightMaps
            let (lightIds, lightOrigins, lightDirections, lightColors, lightBrightnesses, lightAttenuationLinears, lightAttenuationQuadratics, lightSpecularities, lightCutoffs, lightTypes, lightRadii, lightConeInners, lightConeOuters, lightDesireFogs) =
                SortableLight.sortLights Constants.Render.LightsMaxForward model.Translation renderTasks.Lights
            let lightShadowIndices =
                SortableLight.sortLightShadowIndices renderer.LightShadowIndices lightIds
            let bonesArray =
                ValueOption.defaultValue [||] boneTransformsOpt
            VulkanRenderer3d.renderPhysicallyBasedForwardSurfaces
                morphTargetWeights bonesArray (SList.singleton (model, presence, texCoordsOffset, properties)) model.Mirrored
                lightMapIrradianceMaps lightMapEnvironmentFilterMaps shadowTextureArray shadowMapArray shadowCascades shadowVistas lightMapOrigins lightMapMins lightMapSizes lightMapAmbientColors lightMapAmbientBrightnesses lightMaps.Length renderer.LightingConfig.LightMapSingletonBlendMargin
                lightOrigins lightDirections lightColors lightBrightnesses lightAttenuationLinears lightAttenuationQuadratics lightSpecularities lightCutoffs lightTypes lightRadii lightConeInners lightConeOuters lightDesireFogs lightShadowIndices (min lightIds.Length renderTasks.Lights.Count) renderer.ShadowMatricesFlipped
                surface uniformsDescriptorSet samplersDescriptorSet pipeline renderer

        // end forward (static and animated) surface rendering to depth and composition attachments
        endBatch ()

        // end rendering to depth and composition attachments as well as depthBufferTexture
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead depthTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer
        Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead depthBufferTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply the water the eye is beneath over the scene
        VulkanRenderer3d.beginTiming "Underwater" topLevelRender renderer
        match underwaterOpt with
        | Some water ->

            // compute the light from global lights entering the water, weighted by how directly it heads down
            let mutable lightDownward = v3Zero
            for light in renderTasks.Lights do
                if light.SortableLightType = 2 || light.SortableLightType = 3 then
                    let downward = max -light.SortableLightDirection.Y 0.0f
                    lightDownward <- lightDownward + light.SortableLightColor.V3 * light.SortableLightBrightness * downward

            // find the water's shore map, by which its waves shoal and break
            let (shoreTexture, shoreBounds) =
                match water.ShoreMapOpt with
                | Some shoreMap -> (VulkanRenderer3d.getWaterShoreTexture shoreMap renderer, shoreMap.Bounds)
                | None -> (renderer.PhysicallyBasedMaterial.SharedImage0Texture, box2Zero)

            // render the scene beneath the water to color full filter 0 texture
            let colorFull0Texture = physicallyBasedPassAttachments.ColorFull0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawPhysicallyBasedDeferredUnderwaterSurface
                eyeCenter view geometryProjection water.MaterialProperties.Albedo water.WaterLevel lightAmbientColor lightAmbientBrightness lightDownward
                (atan2 water.WaveDirection.Y water.WaveDirection.X) water.WaveHeight water.WaveChoppiness water.WavePhase
                water.ShoreChangeTime water.ShorePeriodSource water.ShorePeriod water.ShorePhase shoreBounds
                depthTexture compositionTexture lightMapFallback.IrradianceMap shoreTexture renderer.UnfilteredSampler renderer.FilteredSampler colorFull0Texture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.DeferredUnderwaterPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer

            // blit color full filter 0 texture to composition texture
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst compositionTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, colorFull0Texture.Image, TransferSrc.VkImageLayout, compositionTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer

        | None -> ()
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply bloom filter when desired
        VulkanRenderer3d.beginTiming "Bloom" topLevelRender renderer
        if topLevelRender && renderer.RendererConfig.BloomEnabled && renderer.LightingConfig.BloomEnabled then

            // render bloom extract texture
            let bloomExtractTexture = renderer.PhysicallyBasedEyeAttachments.BloomExtractAttachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite bloomExtractTexture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterBloomExtractSurface
                renderer.LightingConfig.BloomThreshold compositionTexture renderer.FilteredSampler bloomExtractTexture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBloomExtractPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead bloomExtractTexture renderer.VulkanContext.RenderCommandBuffer

            // down-sample bloom textures
            let bloomSampleTextures = renderer.PhysicallyBasedEyeAttachments.BloomSampleAttachments
            PhysicallyBased.drawFilterBloomDownSampleSurfaces
                renderer.LightingConfig.BloomKarisAverageEnabled geometryResolution bloomExtractTexture renderer.FilteredSampler bloomSampleTextures (geometryResolution / 2)
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBloomDownSamplePipeline renderer.VulkanContext

            // up-sample bloom textures
            PhysicallyBased.drawFilterBloomUpSampleSurfaces
                renderer.LightingConfig.BloomFilterRadius bloomSampleTextures renderer.FilteredSampler geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBloomUpSamplePipeline renderer.VulkanContext

            // render bloom apply texture
            let bloomApplyTexture = renderer.PhysicallyBasedEyeAttachments.BloomApplyAttachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite bloomApplyTexture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterBloomApplySurface
                renderer.LightingConfig.BloomIntensity bloomSampleTextures[0] compositionTexture renderer.FilteredSampler bloomApplyTexture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterBloomApplyPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead bloomApplyTexture renderer.VulkanContext.RenderCommandBuffer

            // blit bloom apply texture to composition texture
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc bloomApplyTexture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst compositionTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, bloomApplyTexture.Image, TransferSrc.VkImageLayout, compositionTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead bloomApplyTexture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer

        // end bloom filter timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply depth of field adaptation to the top-level render when desired (step 1 of 2)
        VulkanRenderer3d.beginTiming "Depth Of Field" topLevelRender renderer
        let depthOfFieldEnabled = renderer.RendererConfig.DepthOfFieldEnabled && renderer.LightingConfig.DepthOfFieldEnabled
        let depthOfFieldFocalDepthTexture = renderer.PhysicallyBasedEyeAttachments.DepthOfFieldFocalDepthAttachment
        if topLevelRender then

            // adapt focal depth when desired
            if depthOfFieldEnabled && renderer.LightingConfig.DepthOfFieldFocalType.IsDynamicFocalDistance then

                // compute how far adaptation moves toward the sampled focal depth over the real time since it last
                // adapted, so that focus adapts over time even while time is halted for editing
                let (adaptedPreviously, focalAdaptation) =
                    match renderer.DepthOfFieldAdaptedTimeOpt with
                    | Some dateTimePrevious ->
                        let timeDelta = renderer.DateTime - dateTimePrevious
                        let timeDelta = max 0.0f (single timeDelta.TotalSeconds)
                        let focalAdaptation = 1.0f - exp (-timeDelta * max 0.0f renderer.LightingConfig.DepthOfFieldFocalAdaptationSpeed)
                        (true, focalAdaptation)
                    | None -> (false, 1.0f)
                renderer.DepthOfFieldAdaptedTimeOpt <- Some renderer.DateTime

                // run depth-of-field adaptation pass from depth and focal depth textures to adaptation texture
                let depthOfFieldAdaptationTexture = renderer.PhysicallyBasedEyeAttachments.DepthOfFieldAdaptationAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite depthOfFieldAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterDepthOfFieldAdaptationSurface
                    renderer.LightingConfig.DepthOfFieldFocalPoint renderer.LightingConfig.DepthOfFieldFocalRadius
                    (single geometryResolution.X / single (max geometryResolution.Y 1))
                    adaptedPreviously focalAdaptation
                    depthTexture depthOfFieldFocalDepthTexture renderer.UnfilteredSampler depthOfFieldAdaptationTexture v2iOne
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterDepthOfFieldAdaptationPipeline renderer.VulkanContext

                // blit depth-of-field adaptation texture to focal depth texture
                Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc depthOfFieldAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentRead TransferDst depthOfFieldFocalDepthTexture renderer.VulkanContext.RenderCommandBuffer
                let bounds = VkRect2D (0, 0, 1u, 1u)
                let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
                DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, depthOfFieldAdaptationTexture.Image, TransferSrc.VkImageLayout, depthOfFieldFocalDepthTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
                Texture.recordTransitionLayout TransferSrc ColorAttachmentRead depthOfFieldAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout TransferDst ColorAttachmentRead depthOfFieldFocalDepthTexture renderer.VulkanContext.RenderCommandBuffer

            // otherwise, forget adaptation so it starts afresh when next enabled
            else renderer.DepthOfFieldAdaptedTimeOpt <- None

        // apply depth of field when desired (step 2 of 2)
        if topLevelRender && depthOfFieldEnabled then

            // blit composition texture to color half filter 0 texture
            let colorHalf0Texture = renderer.PhysicallyBasedEyeAttachments.ColorHalf0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc compositionTexture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst colorHalf0Texture renderer.VulkanContext.RenderCommandBuffer
            let boundsSrc = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let boundsDst = VkRect2D (0, 0, uint geometryResolution.X / 2u, uint geometryResolution.Y / 2u)
            let mutable region = Hl.makeBlit false 0 0 0 0 boundsSrc boundsDst
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, compositionTexture.Image, TransferSrc.VkImageLayout, colorHalf0Texture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Linear)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead colorHalf0Texture renderer.VulkanContext.RenderCommandBuffer

            // render color half filter 1 on the x
            let colorHalf1Texture = renderer.PhysicallyBasedEyeAttachments.ColorHalf1Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorHalf1Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterGaussianDofSurface
                (v2 (1.0f / single geometryResolution.X / 2.0f) 0.0f) renderer.LightingConfig.DepthOfFieldBlurRadius
                colorHalf0Texture.ImageView renderer.FilteredSampler colorHalf1Texture.ImageView (geometryResolution / 2)
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianDofPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead colorHalf1Texture renderer.VulkanContext.RenderCommandBuffer

            // render color half filter 1 on the y
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorHalf0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterGaussianDofSurface
                (v2 0.0f (1.0f / single geometryResolution.Y / 2.0f)) renderer.LightingConfig.DepthOfFieldBlurRadius
                colorHalf1Texture.ImageView renderer.FilteredSampler colorHalf0Texture.ImageView (geometryResolution / 2)
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGaussianDofPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead colorHalf0Texture renderer.VulkanContext.RenderCommandBuffer

            // render color half filter 0 texture to color full filter 0 texture
            let colorFull0Texture = physicallyBasedPassAttachments.ColorFull0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterDepthOfFieldSurface
                renderer.LightingConfig.DepthOfFieldFocalType.Enumerate
                renderer.LightingConfig.DepthOfFieldNearStrength renderer.LightingConfig.DepthOfFieldFarStrength
                renderer.LightingConfig.DepthOfFieldNearDistance renderer.LightingConfig.DepthOfFieldFarDistance renderer.LightingConfig.DepthOfFieldFocalDistance
                renderer.LightingConfig.DepthOfFieldAperture
                depthTexture depthOfFieldFocalDepthTexture colorHalf0Texture compositionTexture renderer.UnfilteredSampler renderer.FilteredSampler colorFull0Texture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterDepthOfFieldPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer

            // blit color full filter 0 texture to composition texture
            Texture.recordTransitionLayout ColorAttachmentRead TransferSrc colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst compositionTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, colorFull0Texture.Image, TransferSrc.VkImageLayout, compositionTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead compositionTexture renderer.VulkanContext.RenderCommandBuffer

        // end depth of field timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply auto-exposure adaptation to the top-level render when desired
        VulkanRenderer3d.beginTiming "Auto Exposure" topLevelRender renderer
        let autoExposureEnabled = renderer.RendererConfig.AutoExposureEnabled && renderer.LightingConfig.AutoExposureEnabled
        let autoExposureLuminanceTexture = renderer.PhysicallyBasedEyeAttachments.AutoExposureLuminanceAttachment
        if topLevelRender then

            // adapt luminance when desired
            if autoExposureEnabled then

                // run auto-exposure metering pass from composition texture to auto-exposure metering texture
                let autoExposureMeteringTexture = renderer.PhysicallyBasedEyeAttachments.AutoExposureMeteringAttachment
                let autoExposureMeteringResolution = v2iDup Constants.Render.AutoExposureMeteringResolution
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite autoExposureMeteringTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterAutoExposureMeteringSurface
                    compositionTexture renderer.FilteredSampler autoExposureMeteringTexture autoExposureMeteringResolution
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterAutoExposureMeteringPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead autoExposureMeteringTexture renderer.VulkanContext.RenderCommandBuffer

                // read back the adapted and metered luminances copied when this frame in flight was last rendered,
                // which the device has finished writing since this frame began by awaiting it
                if renderer.AutoExposureAdaptedTimeOpt.IsSome then
                    let logLuminances = VulkanBuffer.downloadValue<Vector2> renderer.AutoExposureReadbackBuffer renderer.VulkanContext
                    renderer.AutoExposureLuminanceAdaptedOpt <- Some (MathF.Pow (2.0f, logLuminances.X))
                    renderer.AutoExposureLuminanceOpt <- Some (MathF.Pow (2.0f, logLuminances.Y))

                // compute how far adaptation moves toward the metered luminance over the real time since it last
                // adapted, so that what's shown adapts over time even while time is halted for editing
                let (adaptedPreviously, lightAdaptation, darkAdaptation) =
                    match renderer.AutoExposureAdaptedTimeOpt with
                    | Some dateTimePrevious ->
                        let timeDelta = renderer.DateTime - dateTimePrevious
                        let timeDelta = max 0.0f (single timeDelta.TotalSeconds)
                        let lightAdaptation = 1.0f - exp (-timeDelta * max 0.0f renderer.LightingConfig.AutoExposureLightAdaptationSpeed)
                        let darkAdaptation = 1.0f - exp (-timeDelta * max 0.0f renderer.LightingConfig.AutoExposureDarkAdaptationSpeed)
                        (true, lightAdaptation, darkAdaptation)
                    | None -> (false, 1.0f, 1.0f)
                renderer.AutoExposureAdaptedTimeOpt <- Some renderer.DateTime

                // run auto-exposure adaptation pass from metering and luminance textures to adaptation texture
                let autoExposureAdaptationTexture = renderer.PhysicallyBasedEyeAttachments.AutoExposureAdaptationAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite autoExposureAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterAutoExposureAdaptationSurface
                    renderer.LightingConfig.AutoExposureCenterWeighted (single geometryResolution.X / single (max geometryResolution.Y 1))
                    renderer.LightingConfig.AutoExposurePercentileMin renderer.LightingConfig.AutoExposurePercentileMax
                    adaptedPreviously lightAdaptation darkAdaptation
                    autoExposureMeteringTexture autoExposureLuminanceTexture renderer.UnfilteredSampler autoExposureAdaptationTexture v2iOne
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterAutoExposureAdaptationPipeline renderer.VulkanContext

                // blit auto-exposure adaptation texture to luminance texture
                Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc autoExposureAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout ColorAttachmentRead TransferDst autoExposureLuminanceTexture renderer.VulkanContext.RenderCommandBuffer
                let bounds = VkRect2D (0, 0, 1u, 1u)
                let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
                DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, autoExposureAdaptationTexture.Image, TransferSrc.VkImageLayout, autoExposureLuminanceTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)

                // copy auto-exposure adaptation texture to readback buffer for reading back next frame
                Hl.recordCopyImageToBuffer
                    renderer.VulkanContext.RenderCommandBuffer 1 1 0 0
                    autoExposureAdaptationTexture.Image 0UL renderer.AutoExposureReadbackBuffer.VkBuffer
                Texture.recordTransitionLayout TransferSrc ColorAttachmentRead autoExposureAdaptationTexture renderer.VulkanContext.RenderCommandBuffer
                Texture.recordTransitionLayout TransferDst ColorAttachmentRead autoExposureLuminanceTexture renderer.VulkanContext.RenderCommandBuffer

            // otherwise, forget adaptation so it starts afresh when next enabled
            else
                renderer.AutoExposureAdaptedTimeOpt <- None
                renderer.AutoExposureLuminanceAdaptedOpt <- None
                renderer.AutoExposureLuminanceOpt <- None

        // end auto-exposure adaptation timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // run tone-mapping pass, passing a light map's light through unexposed since what it lights is tone mapped itself
        VulkanRenderer3d.beginTiming "Tone Mapping" topLevelRender renderer
        let lightExposure = if topLevelRender then renderer.LightingConfig.LightExposure else 1.0f
        let toneMapType = if topLevelRender then renderer.LightingConfig.ToneMapType else PassThroughToneMap
        let toneMappingTexture = physicallyBasedPassAttachments.ToneMappingAttachment
        Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite toneMappingTexture renderer.VulkanContext.RenderCommandBuffer
        PhysicallyBased.drawFilterToneMappingSurface
            lightExposure (topLevelRender && autoExposureEnabled) renderer.LightingConfig.AutoExposureStrength renderer.LightingConfig.AutoExposureReference
            renderer.LightingConfig.AutoExposureScalarMin renderer.LightingConfig.AutoExposureScalarMax
            toneMapType renderer.LightingConfig.ToneMapSlope renderer.LightingConfig.ToneMapOffset
            renderer.LightingConfig.ToneMapPower renderer.LightingConfig.ToneMapSaturation renderer.LightingConfig.ToneMapWhitePoint
            compositionTexture autoExposureLuminanceTexture renderer.UnfilteredSampler toneMappingTexture geometryResolution
            renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterToneMappingPipeline renderer.VulkanContext
        Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead toneMappingTexture renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply smaa filter when desired
        VulkanRenderer3d.beginTiming "Smaa" topLevelRender renderer
        if topLevelRender && renderer.RendererConfig.SmaaEnabled then

            // run smaa edge detection pass from tone-mapping and depth textures to smaa edge texture, giving it the
            // angle a texel spans as the projection's vertical field of view divided over the rows
            let smaaEdgeTexture = physicallyBasedPassAttachments.SmaaEdgeAttachment
            let texelAngle = 2.0f / (geometryProjection.M22 * single geometryResolution.Y)
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite smaaEdgeTexture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterSmaaEdgeDetectionSurface
                renderer.RendererConfig.SmaaEdgeDetection.Enumerate renderer.RendererConfig.SmaaThreshold texelAngle
                toneMappingTexture depthTexture renderer.UnfilteredSampler smaaEdgeTexture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterSmaaEdgeDetectionPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead smaaEdgeTexture renderer.VulkanContext.RenderCommandBuffer

            // run smaa blending weight pass from smaa edge texture to smaa blending weight texture
            let smaaBlendingWeightTexture = physicallyBasedPassAttachments.SmaaBlendingWeightAttachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite smaaBlendingWeightTexture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterSmaaBlendingWeightSurface
                renderer.RendererConfig.SmaaSearchSteps renderer.RendererConfig.SmaaSearchStepsDiagonal renderer.RendererConfig.SmaaCornerRounding
                smaaEdgeTexture renderer.SmaaAreaTexture renderer.SmaaSearchTexture renderer.UnfilteredSampler renderer.FilteredSampler smaaBlendingWeightTexture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterSmaaBlendingWeightPipeline renderer.VulkanContext
            Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead smaaBlendingWeightTexture renderer.VulkanContext.RenderCommandBuffer

            // run smaa neighborhood blending pass from tone-mapping texture to color full 0
            let colorFull0Texture = physicallyBasedPassAttachments.ColorFull0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterSmaaNeighborhoodBlendingSurface
                toneMappingTexture smaaBlendingWeightTexture renderer.FilteredSampler colorFull0Texture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterSmaaNeighborhoodBlendingPipeline renderer.VulkanContext

            // blit from color full 0 back to tone-mapping texture
            Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst toneMappingTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, colorFull0Texture.Image, TransferSrc.VkImageLayout, toneMappingTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead toneMappingTexture renderer.VulkanContext.RenderCommandBuffer

        // end smaa filter timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply fxaa filter when desired, after smaa when both are so that fxaa only softens what smaa leaves
        VulkanRenderer3d.beginTiming "Fxaa" topLevelRender renderer
        if topLevelRender && renderer.RendererConfig.FxaaEnabled then

            // run fxaa pass from tone-mapping texture to color full 0
            let colorFull0Texture = physicallyBasedPassAttachments.ColorFull0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterFxaaSurface
                renderer.RendererConfig.FxaaSpanMax renderer.RendererConfig.FxaaReduceMinDivisor renderer.RendererConfig.FxaaReduceMulDivisor
                toneMappingTexture renderer.UnfilteredSampler colorFull0Texture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterFxaaPipeline renderer.VulkanContext

            // blit from color full 0 back to tone-mapping texture
            Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst toneMappingTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, colorFull0Texture.Image, TransferSrc.VkImageLayout, toneMappingTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead toneMappingTexture renderer.VulkanContext.RenderCommandBuffer

        // end fxaa filter timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // apply chromatic aberration texture when desired
        VulkanRenderer3d.beginTiming "Chromatic Aberration" topLevelRender renderer
        if topLevelRender && renderer.RendererConfig.ChromaticAberrationEnabled && renderer.LightingConfig.ChromaticAberrationEnabled then

            // run fxaa pass from tone-mapping texture to color full 0
            let colorFull0Texture = physicallyBasedPassAttachments.ColorFull0Attachment
            Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            PhysicallyBased.drawFilterChromaticAberrationSurface
                renderer.LightingConfig.ChromaticAberrationChannelOffsets renderer.LightingConfig.ChromaticAberrationFocalPoint
                toneMappingTexture renderer.UnfilteredSampler colorFull0Texture geometryResolution
                renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterChromaticAberrationPipeline renderer.VulkanContext

            // blit from color full 0 back to tone-mapping texture
            Texture.recordTransitionLayout ColorAttachmentWrite TransferSrc colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout ColorAttachmentRead TransferDst toneMappingTexture renderer.VulkanContext.RenderCommandBuffer
            let bounds = VkRect2D (0, 0, uint geometryResolution.X, uint geometryResolution.Y)
            let mutable region = Hl.makeBlit false 0 0 0 0 bounds bounds
            DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, colorFull0Texture.Image, TransferSrc.VkImageLayout, toneMappingTexture.Image, TransferDst.VkImageLayout, 1u, &&region, VkFilter.Nearest)
            Texture.recordTransitionLayout TransferSrc ColorAttachmentRead colorFull0Texture renderer.VulkanContext.RenderCommandBuffer
            Texture.recordTransitionLayout TransferDst ColorAttachmentRead toneMappingTexture renderer.VulkanContext.RenderCommandBuffer

        // end chromatic aberration timing
        VulkanRenderer3d.endTiming topLevelRender renderer

        // debug primitives need a color attachment that matches the full-sized depth buffer
        let segments = renderTasks.Segments3d
        let triangles = renderTasks.Triangles3d
        let mutable primitivesExist = false
        if topLevelRender then
            for entry in segments do if entry.Value.Count > 0 then primitivesExist <- true
            for entry in triangles do if entry.Value.Count > 0 then primitivesExist <- true

        // resolve supersampled scenes in linear light before gamma correction, using the upper left of the
        // existing attachment. Larger footprints would require more than three texels along an axis.
        let targetResolution = v2i (int targetBounds.extent.width) (int targetBounds.extent.height)
        let intermediateResolution =
            if  topLevelRender && renderer.RendererConfig.AreaResolveEnabled && not primitivesExist &&
                targetResolution.X > 0 && targetResolution.Y > 0 && geometryResolution <> targetResolution &&
                geometryResolution.X >= targetResolution.X && geometryResolution.Y >= targetResolution.Y &&
                geometryResolution.X <= 2 * targetResolution.X && geometryResolution.Y <= 2 * targetResolution.Y
            then targetResolution
            else geometryResolution

        // run gamma-correction pass, including color grade, when needed
        VulkanRenderer3d.beginTiming "Gamma Correction" topLevelRender renderer
        let intermediateTexture =
            if topLevelRender then

                // determine color grade lut texture, using white texture as a dummy binding when no lut is available
                let colorGradeLutTextureOpt =
                    if renderer.LightingConfig.ColorGradeStrength > 0.0f then
                        match VulkanRenderer3d.tryGetRenderAsset renderer.LightingConfig.ColorGradeLut renderer with
                        | ValueSome (TextureAsset texture) -> ValueSome texture
                        | _ -> ValueNone
                    else ValueNone
                let colorGradeStrength = if colorGradeLutTextureOpt.IsSome then renderer.LightingConfig.ColorGradeStrength else 0.0f
                let colorGradeLutTexture = ValueOption.defaultValue renderer.WhiteTexture colorGradeLutTextureOpt

                // run gamma-correction pass
                let gammaCorrectionTexture = renderer.PhysicallyBasedEyeAttachments.GammaCorrectionAttachment
                Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite gammaCorrectionTexture renderer.VulkanContext.RenderCommandBuffer
                PhysicallyBased.drawFilterGammaCorrectionSurface
                    colorGradeStrength colorGradeLutTexture renderer.FilteredSampler
                    toneMappingTexture renderer.UnfilteredSampler gammaCorrectionTexture intermediateResolution
                    renderer.FullScreenGeometry renderer.PhysicallyBasedPipelines.FilterGammaCorrectionPipeline renderer.VulkanContext
                Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead gammaCorrectionTexture renderer.VulkanContext.RenderCommandBuffer

                // draw triangles then points and segments over the scene, after its post-processing so that their
                // colors stay as given
                if primitivesExist then
                    Texture.recordTransitionLayout ColorAttachmentRead ColorAttachmentWrite gammaCorrectionTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout DepthAttachmentRead DepthAttachmentWrite depthBufferTexture renderer.VulkanContext.RenderCommandBuffer
                    Primitive3d.drawTriangles3d
                        view geometryProjection triangles gammaCorrectionTexture depthBufferTexture geometryResolution
                        renderer.RenderPassIndex renderer.Triangle3dPipeline renderer.VulkanContext
                    Primitive3d.drawSegments3d
                        view geometryProjection segments gammaCorrectionTexture depthBufferTexture geometryResolution
                        renderer.RenderPassIndex renderer.Segment3dPipeline renderer.VulkanContext
                    Texture.recordTransitionLayout DepthAttachmentWrite DepthAttachmentRead depthBufferTexture renderer.VulkanContext.RenderCommandBuffer
                    Texture.recordTransitionLayout ColorAttachmentWrite ColorAttachmentRead gammaCorrectionTexture renderer.VulkanContext.RenderCommandBuffer
                gammaCorrectionTexture

            else toneMappingTexture
        VulkanRenderer3d.endTiming topLevelRender renderer

        // blit from intermediate texture to target image with filtering when extents don't match. Geometry is rendered
        // with a flipped projection so that it presents upright, which leaves rows top-down. A cube map face (rendered
        // when not top-level) needs GL's bottom-up rows to match the cube map sampling convention, so we invert it here.
        VulkanRenderer3d.beginTiming "Blit" topLevelRender renderer
        Texture.recordTransitionLayout ColorAttachmentRead TransferSrc intermediateTexture renderer.VulkanContext.RenderCommandBuffer
        Hl.recordTransitionLayout true 1 targetLayer 1 VkImageAspectFlags.Color ColorAttachmentWrite TransferDst targetImage renderer.VulkanContext.RenderCommandBuffer
        let intermediateBounds = VkRect2D (0, 0, uint intermediateResolution.X, uint intermediateResolution.Y)
        let mutable region =
            Hl.makeBlit (not topLevelRender) 0 0 0 targetLayer intermediateBounds targetBounds
        let filter = if intermediateResolution = targetResolution then VkFilter.Nearest else VkFilter.Linear
        DeviceApi.vkCmdBlitImage (renderer.VulkanContext.RenderCommandBuffer, intermediateTexture.Image, TransferSrc.VkImageLayout, targetImage, TransferDst.VkImageLayout, 1u, &&region, filter)
        Texture.recordTransitionLayout TransferSrc ColorAttachmentRead intermediateTexture renderer.VulkanContext.RenderCommandBuffer
        Hl.recordTransitionLayout true 1 targetLayer 1 VkImageAspectFlags.Color TransferDst ColorAttachmentWrite targetImage renderer.VulkanContext.RenderCommandBuffer
        VulkanRenderer3d.endTiming topLevelRender renderer

        // advance render pass index
        renderer.RenderPassIndex <- inc renderer.RenderPassIndex

    /// Render 3d surfaces.
    static member render
        dateTime
        frustumInterior
        frustumExterior
        (eyeCenter : Vector3)
        eyeRotation
        eyeFieldOfView
        geometryViewport
        windowViewport
        (resolveTexture : Texture)
        renderGeometry
        (renderer : VulkanRenderer3d) =

        // update date time
        renderer.DateTime <- dateTime

        // update viewports
        if renderer.GeometryViewport <> geometryViewport then
            VulkanRenderer3d.invalidateCaches renderer
            renderer.SsgiHistoryValid <- false
            renderer.SsrlHistoryValid <- false
            renderer.RenderPasses2.Clear ()
            VulkanRenderer3d.invalidateShadowSlots renderer // shadow arrays are resized with the viewport
            renderer.GeometryViewport <- geometryViewport
        renderer.WindowViewport <- windowViewport

        // compute the geometry projection
        let geometryProjection = Viewport.getProjection3d eyeFieldOfView geometryViewport

        // update attachment sizes
        PhysicallyBased.updatePhysicallyBasedShadowAttachmentsSize geometryViewport renderer.PhysicallyBasedShadowAttachments renderer.VulkanContext
        PhysicallyBased.updatePhysicallyBasedEyeAttachmentsSize geometryViewport renderer.PhysicallyBasedEyeAttachments renderer.VulkanContext
        PassAttachments.updateSize geometryViewport renderer.EyePassAttachments renderer.VulkanContext

        // destroy the tossed resources that no frame in flight may still be using
        ResourceDumpster<_>.dump renderer.TextureDumpster
        ResourceDumpster<_>.dump renderer.GeometryDumpster

        // render atmosphere lookup tables from the first atmosphere found since every pass that draws one reads them
        if renderer.RendererConfig.SkyBoxEnabled then
            match renderer.RenderPasses.Values |> Seq.tryPick (fun renderTasks -> Seq.tryLast renderTasks.Atmospheres) with
            | Some atmosphere ->

                // render lookup tables
                VulkanRenderer3d.beginTiming "Atmosphere Lookups" true renderer
                let atmosphereStruct = VulkanRenderer3d.makeAtmosphereStruct atmosphere None Color.Zero v4Zero v4Zero
                Atmosphere.drawAtmosphereLookups
                    atmosphereStruct renderer.FilteredSampler renderer.AtmosphereLookups renderer.FullScreenGeometry
                    renderer.AtmosphereTransmittancePipeline renderer.AtmosphereMultiScatteringPipeline renderer.VulkanContext
                VulkanRenderer3d.endTiming true renderer

            | None -> ()

        // prepare shadows
        VulkanRenderer3d.prepareShadows renderer

        // cull what's hidden from the eye and in shadow and obstruction passes
        let view = Viewport.getView3d eyeCenter eyeRotation
        VulkanRenderer3d.beginTiming "Occlusion Culling" true renderer
        VulkanRenderer3d.cullOcclusionViews frustumInterior frustumExterior eyeCenter view geometryProjection renderGeometry renderer
        VulkanRenderer3d.endTiming true renderer

        // render light maps
        VulkanRenderer3d.beginTiming "Light Map Passes" true renderer
        VulkanRenderer3d.renderStaticLightMaps frustumInterior frustumExterior renderer
        VulkanRenderer3d.renderDynamicLightMap frustumInterior frustumExterior renderer
        VulkanRenderer3d.endTiming true renderer

        // render shadows
        VulkanRenderer3d.beginTiming "Shadow Passes" true renderer
        VulkanRenderer3d.renderShadows eyeCenter renderer
        VulkanRenderer3d.endTiming true renderer

        // render obstruction map from above the eye when an obstruction pass was sent, so that precipitation and the
        // surfaces it wets can tell where they're sheltered
        renderer.ObstructionOpt <- ValueNone
        for (renderPass, renderTasks) in renderer.RenderPasses.Pairs do
            match renderPass with
            | ObstructionPass (None, obstructionView, obstructionProjection, obstructionFrustum) ->
                VulkanRenderer3d.beginTiming "Obstruction Pass" true renderer
                VulkanRenderer3d.renderObstruction renderPass renderTasks eyeCenter obstructionView obstructionProjection obstructionFrustum renderer
                VulkanRenderer3d.endTiming true renderer
            | _ -> ()

        // render top-level geometry pass
        if renderGeometry then
            VulkanRenderer3d.beginTiming "Normal Pass" true renderer
            let viewSkyBox = Matrix4x4.CreateFromQuaternion eyeRotation.Inverted
            let geometryFrustum = Viewport.getFrustum eyeCenter eyeRotation eyeFieldOfView geometryViewport
            let windowProjection = Viewport.getProjection3d eyeFieldOfView windowViewport
            let targetBounds =
                VkRect2D
                    (renderer.WindowViewport.Inner.Min.X,
                     renderer.WindowViewport.Outer.Max.Y - renderer.WindowViewport.Inner.Max.Y,
                     uint renderer.WindowViewport.Inner.Size.X,
                     uint renderer.WindowViewport.Inner.Size.Y)
            let normalPass = NormalPass
            let normalTasks = VulkanRenderer3d.getRenderTasks normalPass renderer
            let lightMapOverrideOpt = Option.map (fun dynamicLightMap -> dynamicLightMap.LightMap) renderer.DynamicLightMapOpt
            VulkanRenderer3d.renderGeometry
                frustumInterior frustumExterior lightMapOverrideOpt normalPass normalTasks renderer true None
                eyeCenter view viewSkyBox geometryFrustum geometryProjection windowProjection
                targetBounds 0 resolveTexture.Image
            VulkanRenderer3d.endTiming true renderer

        // clear config dirty flags
        renderer.LightShadowConfigChanged <- false
        renderer.RendererConfigChanged <- false

        // clear light shadow indices
        renderer.LightShadowIndices.Clear ()

        // clear lights desiring shadows
        renderer.LightsDesiringShadows.Clear ()

        // clear shadow light ids
        renderer.ShadowLightIdList.Clear ()
        renderer.ShadowLightIdSet.Clear ()

        // destroy cached terrain geometries that weren't rendered this frame
        for geometry in renderer.TerrainGeometries do
            if not (renderer.TerrainGeometriesUtilized.Contains geometry.Key) then
                ResourceDumpster<_>.toss geometry.Value.Geometry renderer.GeometryDumpster
                renderer.TerrainGeometries.Remove geometry.Key |> ignore<bool>
        renderer.TerrainGeometriesUtilized.Clear ()

        // destroy cached water shore textures whose maps weren't rendered this frame
        for entry in renderer.WaterShoreTextures do
            if not (renderer.WaterShoreTexturesUtilized.Contains entry.Key) then
                ResourceDumpster<_>.toss entry.Value renderer.TextureDumpster
                renderer.WaterShoreTextures.Remove entry.Key |> ignore<bool>
        renderer.WaterShoreTexturesUtilized.Clear ()

        // destroy vista shadows whose lights didn't render with them this frame
        for entry in renderer.ShadowVistas do
            if not (renderer.ShadowVistasUtilized.Contains entry.Key) then
                let struct (shadowVistaTexture, _) = entry.Value
                ResourceDumpster<_>.toss shadowVistaTexture renderer.TextureDumpster
                renderer.ShadowVistas.Remove entry.Key |> ignore<bool>
        for entry in renderer.ShadowVistaFilePathOpts do
            if not (renderer.ShadowVistasUtilized.Contains entry.Key) then
                renderer.ShadowVistaFilePathOpts.Remove entry.Key |> ignore<bool>
        renderer.ShadowVistasUtilized.Clear ()

        // keep the casters of the static shadow passes sent with them this frame, giving their passes fresh tasks,
        // then forget the kept casters of the static shadow passes that weren't sent this frame
        for renderPass in renderer.StaticShadowPassesSent do
            let mutable renderTasks = Unchecked.defaultof<RenderTasks>
            if renderer.RenderPasses.TryGetValue (renderPass, &renderTasks) then
                renderer.StaticShadowTasks[renderPass] <- struct (renderTasks, RenderTasks.shadowHash renderTasks)
                renderer.RenderPasses[renderPass] <- RenderTasks.make ()
        for entry in renderer.StaticShadowTasks do
            if  not (renderer.StaticShadowPassesSent.Contains entry.Key) &&
                not (renderer.StaticShadowPassesKept.Contains entry.Key) then
                renderer.StaticShadowTasks.Remove entry.Key |> ignore<bool>
        renderer.StaticShadowPassesSent.Clear ()
        renderer.StaticShadowPassesKept.Clear ()

        // destroy user-defined static models
        for staticModel in renderer.UserDefinedStaticModelsToDestroy do
            VulkanRenderer3d.tryDestroyUserDefinedStaticModel staticModel renderer
        renderer.UserDefinedStaticModelsToDestroy.Clear ()

        // swap render passes
        for renderTasks in renderer.RenderPasses.Values do RenderTasks.sweep renderTasks
        for renderTasks in renderer.RenderPasses2.Values do RenderTasks.clear true renderTasks
        let renderPasses = renderer.RenderPasses
        renderer.RenderPasses <- renderer.RenderPasses2
        renderer.RenderPasses2 <- renderPasses

    /// Make a VulkanRenderer3d.
    static member make geometryViewport windowViewport context =

        // start lazy texture server
        let lazyTextureQueues = ConcurrentDictionary<LazyTexture ConcurrentQueue, LazyTexture ConcurrentQueue> HashIdentity.Reference
        let textureServer = TextureServer (lazyTextureQueues, context)
        textureServer.Start ()

        // create dumpsters
        let textureDumpster = ResourceDumpster<_>.make (fun texture -> Texture.destroy texture context)
        let geometryDumpster = ResourceDumpster<_>.make (fun geometry -> PhysicallyBased.destroyPhysicallyBasedGeometry geometry context)

        // create samplers
        let unfilteredSampler = Sampler.create "Unfiltered Sampler" VkSamplerAddressMode.ClampToEdge VkFilter.Nearest VkFilter.Nearest false context
        let filteredSampler = Sampler.create "Filtered Sampler" VkSamplerAddressMode.ClampToEdge VkFilter.Linear VkFilter.Linear false context
        let noiseSampler = Sampler.create "Noise Sampler" VkSamplerAddressMode.Repeat VkFilter.Linear VkFilter.Linear false context
        let materialSamplers =
            [|Sampler.create "Material Sampler Clamp Nearest" VkSamplerAddressMode.ClampToEdge VkFilter.Nearest VkFilter.Nearest false context
              Sampler.create "Material Sampler Clamp Linear" VkSamplerAddressMode.ClampToEdge VkFilter.Linear VkFilter.Linear false context
              Sampler.create "Material Sampler Repeat" VkSamplerAddressMode.Repeat VkFilter.Linear VkFilter.Linear true context
              Sampler.create "Material Sampler Mirrored Repeat" VkSamplerAddressMode.MirroredRepeat VkFilter.Linear VkFilter.Linear true context
              Sampler.create "Material Sampler Clamp" VkSamplerAddressMode.ClampToEdge VkFilter.Linear VkFilter.Linear true context
              Sampler.create "Material Sampler Clamp Border" VkSamplerAddressMode.ClampToBorder VkFilter.Linear VkFilter.Linear true context|]

        // create physically-based attachments using the geometry viewport
        let physicallyBasedShadowAttachments = PhysicallyBased.createPhysicallyBasedShadowAttachments geometryViewport context
        let physicallyBasedEyeAttachments = PhysicallyBased.createPhysicallyBasedEyeAttachments geometryViewport context
        let eyePassAttachments = PassAttachments.make geometryViewport context
        let physicallyBasedPassAttachments = eyePassAttachments.PhysicallyBasedPassAttachments

        // create auto-exposure readback buffer
        let autoExposureReadbackBuffer = VulkanBuffer.create "Auto Exposure Readback Buffer" Readback sizeof<Vector2> context

        // create sky box pipeline
        let compositionTexture = physicallyBasedPassAttachments.CompositionAttachment
        let (_, _, _, _, _, _, _, _, depthBufferTexture) = physicallyBasedPassAttachments.GeometryAttachments
        let skyBoxPipeline = SkyBox.createSkyBoxPipeline compositionTexture.ImageFormat depthBufferTexture.ImageFormat context

        // create atmosphere lookup tables and pipelines
        let atmosphereLookups = Atmosphere.createAtmosphereLookups context
        let atmosphereTransmittancePipeline = Atmosphere.createAtmosphereTransmittancePipeline atmosphereLookups.TransmittanceTexture.ImageFormat context
        let atmosphereMultiScatteringPipeline = Atmosphere.createAtmosphereMultiScatteringPipeline atmosphereLookups.MultiScatteringTexture.ImageFormat context
        let cloudAttachments = eyePassAttachments.AtmosphereCloudAttachments
        let atmosphereCloudsPipeline =
            Atmosphere.createAtmosphereCloudsPipeline
                cloudAttachments.CloudTexture.ImageFormat cloudAttachments.CloudDistanceTexture.ImageFormat context

        // create obstruction attachments
        let obstructionResolution = max Constants.Render.ObstructionResolution 1
        let obstructionColorTexture = Attachment.createColorAttachment "Obstruction Color" Texture2d VkImageUsageFlags.Sampled Rg32f Rg obstructionResolution obstructionResolution context
        let obstructionDepthTexture = Attachment.createDepthAttachment "Obstruction Depth" VkImageUsageFlags.None obstructionResolution obstructionResolution context

        // create surface decal pipeline
        let surfaceDecalPipeline = Decal.createSurfaceDecalPipeline eyePassAttachments.SurfaceDecalAttachments context

        // create precipitation pipeline
        let precipitationPipeline = Weather.createPrecipitationPipeline compositionTexture.ImageFormat depthBufferTexture.ImageFormat context

        // create surface weather pipeline
        let surfaceWeatherPipeline = Weather.createSurfaceWeatherPipeline eyePassAttachments.SurfaceWeatherAttachments context

        // create lightning pipeline
        let lightningPipeline = Weather.createLightningPipeline compositionTexture.ImageFormat depthBufferTexture.ImageFormat context

        // create point, segment, and triangle pipelines, drawing over the gamma-corrected scene
        let gammaCorrectionTexture = physicallyBasedEyeAttachments.GammaCorrectionAttachment
        let segment3dPipeline = Primitive3d.createSegment3dPipeline gammaCorrectionTexture.ImageFormat depthBufferTexture.ImageFormat context
        let triangle3dPipeline = Primitive3d.createTriangle3dPipeline gammaCorrectionTexture.ImageFormat depthBufferTexture.ImageFormat context

        // create irradiance pipeline
        let irradianceFormat = Rgba16f
        let irradiancePipeline = LightMap.createIrradiancePipeline Constants.Paths.IrradianceShaderFilePath irradianceFormat context

        // create environment filter pipeline
        let environmentFilterFormat = Rgba16f
        let environmentFilterPipeline = LightMap.createEnvironmentFilterPipeline Constants.Paths.EnvironmentFilterShaderFilePath environmentFilterFormat context

        // create physically-based pipelines
        let physicallyBasedPipelines =
            PhysicallyBased.createPhysicallyBasedPipelines
                Constants.Render.LightMapsMaxDeferred
                Constants.Render.LightsMaxDeferred
                physicallyBasedShadowAttachments
                physicallyBasedEyeAttachments
                physicallyBasedPassAttachments
                context

        // create shadow matrices flipped buffer
        let shadowMatricesFlipped = Array.zeroCreate<Matrix4x4> Constants.Render.ShadowMatricesMax

        // create white cube map
        let cubeMap =
            let white = "Assets/Default/White.png"
            match CubeMap.tryCreateCubeMap white white white white white white RenderThread context with
            | Right cubeMap -> cubeMap
            | Left error -> failwith error

        // create cube map geometry
        let cubeMapGeometry = CubeMap.createCubeMapGeometry true context

        // create physically-based full screen geometry
        let fullScreenGeometry = PhysicallyBased.createPhysicallyBasedFullScreenGeometry (Some context)

        // create physically-based quad
        let quadGeometry = PhysicallyBased.createPhysicallyBasedQuadGeometry (Some context)

        // create physically-based billboard geometry
        let billboardGeometry = PhysicallyBased.createPhysicallyBasedBillboardGeometry (Some context)

        // create physically-based water geometry
        let waterGeometry = PhysicallyBased.createPhysicallyBasedWaterGeometry (Some context)

        // create image texture
        let imageTexture =
            match TextureInternal.tryCreate false true Uncompressed "Assets/Default/Image.png" RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load image texture due to: " + error)

        // create white texture
        let whiteTexture =
            match TextureInternal.tryCreate false true Uncompressed "Assets/Default/White.png" RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load white texture due to: " + error)

        // create black texture
        let blackTexture =
            match TextureInternal.tryCreate false true Uncompressed "Assets/Default/Black.png" RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load black texture due to: " + error)
        
        // load or create and save brdf texture
        let brdfTexture =
            let brdfBuffer =
                let brdfFilePath = "Assets/Default/Brdf.raw"
                try File.ReadAllBytes brdfFilePath
                with _ ->
                    Log.info "Creating missing Brdf.raw file (this may take a lot of time!)"
                    let brdfBuffer =
                        [|for y in 0 .. dec Constants.Render.BrdfResolution do
                            for x in 0 .. dec Constants.Render.BrdfResolution do
                                let nov = (single x + 0.5f) * (1.0f / single Constants.Render.BrdfResolution)
                                let roughness = (single y + 0.5f) * (1.0f / single Constants.Render.BrdfResolution)
                                VulkanRenderer3d.integrateBrdf nov roughness Constants.Render.BrdfSamples|]
                        |> Array.map (fun v -> [|BitConverter.GetBytes v.X; BitConverter.GetBytes v.Y|])
                        |> Array.concat
                        |> Array.concat
                    File.WriteAllBytes (brdfFilePath, brdfBuffer)
                    brdfBuffer
            let brdfMetadata = TextureMetadata.make Constants.Render.BrdfResolution Constants.Render.BrdfResolution
            let brdfTextureInternal = TextureInternal.create "Brdf Texture" MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None Rg32f Rg brdfMetadata context
            TextureInternal.uploadArray brdfMetadata 0 0 brdfBuffer RenderThread brdfTextureInternal context
            EagerTexture brdfTextureInternal

        // load smaa area and search textures
        let loadSmaaTexture (filePath : string) (resolution : Vector2i) internalFormat pixelFormat =
            let buffer =
                try File.ReadAllBytes filePath
                with exn -> failwith ("Could not load smaa texture '" + filePath + "' due to: " + scstring exn)
            let metadata = TextureMetadata.make resolution.X resolution.Y
            let textureInternal = TextureInternal.create filePath MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None internalFormat pixelFormat metadata context
            TextureInternal.uploadArray metadata 0 0 buffer RenderThread textureInternal context
            EagerTexture textureInternal
        let smaaAreaTexture = loadSmaaTexture "Assets/Default/SmaaArea.raw" Constants.Render.SmaaAreaTextureResolution Rg8 Rg
        let smaaSearchTexture = loadSmaaTexture "Assets/Default/SmaaSearch.raw" Constants.Render.SmaaSearchTextureResolution R8 Red

        // load fog noise texture
        let fogNoiseTexture =
            let extension = match Constants.Render.TextureBlockCompression with BcCompression -> ".dds" | AstcCompression -> ".ktx"
            match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/FogNoise3d" + extension) RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load fog noise texture due to: " + error)

        // create default irradiance map and default environment filter map and set up transiently
        let commandBuffer = Hl.createTransientCommandBuffer "Default Light Map Creation" context.TransientCommandPool
        let irradianceMap =
            LightMap.createIrradianceMap
                (CubeMapSurface.make cubeMap cubeMapGeometry)
                filteredSampler
                irradianceFormat
                irradiancePipeline
                (fun () -> commandBuffer)
                context
        let environmentFilterMap =
            LightMap.createEnvironmentFilterMap
                Constants.Render.EnvironmentFilterResolution
                (CubeMapSurface.make cubeMap cubeMapGeometry)
                filteredSampler
                environmentFilterFormat
                environmentFilterPipeline
                (fun () -> commandBuffer)
                context
        let fence = Hl.createFence "Default Light Map Fence" false
        ConcurrentCommandQueue.runTransient commandBuffer context.TransientCommandPool fence context.RenderQueue
        DeviceApi.vkDestroyFence (fence, nullPtr)

        // compute compressed image file extension
        let ext =
            match Constants.Render.TextureBlockCompression with
            | BcCompression -> ".dds"
            | AstcCompression -> ".ktx"
        
        // get albedo metadata and texture
        let albedoTexture =
            match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Albedo" + ext) RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load albedo material due to: " + error)

        // create default physically-based material
        let physicallyBasedMaterial : PhysicallyBasedMaterial =
            let roughnessTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Roughness" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load roughness texture due to: " + error)
            let metallicTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Metallic" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load metallic texture due to: " + error)
            let ambientOcclusionTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/AmbientOcclusion" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load ambient occlusion texture due to: " + error)
            let emissionTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Emission" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load emission texture due to: " + error)
            let normalTexture =
                match TextureInternal.tryCreate false true NormalCompression ("Assets/Default/Normal" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load normal texture due to: " + error)
            let subdermalTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Subdermal" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load subdermal texture due to: " + error)
            let finenessTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Fineness" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load fineness texture due to: " + error)
            let scatterTexture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/Subdermal" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load scatter texture due to: " + error)
            let sharedImage0Texture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/SharedImage0" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load shared image 0 texture due to: " + error)
            let sharedImage1Texture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/SharedImage1" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load shared image 1 texture due to: " + error)
            let sharedImage2Texture =
                match TextureInternal.tryCreate false true ColorCompression ("Assets/Default/SharedImage2" + ext) RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load shared image 2 texture due to: " + error)
            let userDefinedImage0Texture =
                match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage0.png") RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load user-defined image 0 texture due to: " + error)
            let userDefinedImage1Texture =
                match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage1.png") RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load user-defined image 1 texture due to: " + error)
            let userDefinedImage2Texture =
                match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage2.png") RenderThread context with
                | Right textureInternal -> EagerTexture textureInternal
                | Left error -> failwith ("Could not load user-defined image 2 texture due to: " + error)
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
              CullMode = CullBack
              Clipped = false
              DepthTest = LessThanTest
              DepthWrite = true
              Blend = Transparent
              PipelineName = Constants.Render.PipelineNameDefault
              Names = "" }

        // create deferred pre-batches comparer, ordering pre-batches by the depth of their nearest drawn items
        let deferredPreBatchesComparer =
            { new IComparer<struct (single * bool * PhysicallyBasedSurface * StaticModelSurfacePreBatchItem array * int * int)> with
                member this.Compare ((depth, _, _, _, _, _), (depth2, _, _, _, _, _)) = depth.CompareTo depth2 }

        // create forward surfaces comparer
        let forwardSurfacesComparer =
            { new IComparer<struct (single * single * Matrix4x4 * bool * Presence * Box3 * Box2 * MaterialProperties * single array * Matrix4x4 array voption * PhysicallyBasedSurface * single * int)> with
                member this.Compare ((subsort, sort, _, _, _, _, _, _, _, _, _, distanceSquared, order), (subsort2, sort2, _, _, _, _, _, _, _, _, _, distanceSquared2, order2)) =
                    let sc = sort.CompareTo sort2
                    if sc <> 0 then sc
                    else
                        let dsc = distanceSquared.CompareTo distanceSquared2
                        if dsc <> 0 then -dsc // negated to draw furthest to nearest
                        else
                            let ssc = subsort.CompareTo subsort2
                            if ssc <> 0 then ssc
                            else -order.CompareTo order2 } // order enabled stable sort

        // create render passes, each starting with a normal pass
        let renderPasses = OrderedDictionary<RenderPass, RenderTasks> HashIdentity.Structural
        renderPasses.Add (NormalPass, RenderTasks.make ())
        let renderPasses2 = OrderedDictionary<RenderPass, RenderTasks> HashIdentity.Structural
        renderPasses2.Add (NormalPass, RenderTasks.make ())

        // make renderer
        let renderer =
            { GeometryViewport = geometryViewport
              WindowViewport = windowViewport
              DateTime = DateTimeOffset.MinValue
              UnfilteredSampler = unfilteredSampler
              FilteredSampler = filteredSampler
              NoiseSampler = noiseSampler
              MaterialSamplers = materialSamplers
              RenderPassIndex = 0
              GeometryInstanced = hashSetPlus HashIdentity.Reference []
              SkyBoxPipeline = skyBoxPipeline
              AtmosphereTransmittancePipeline = atmosphereTransmittancePipeline
              AtmosphereMultiScatteringPipeline = atmosphereMultiScatteringPipeline
              AtmosphereCloudsPipeline = atmosphereCloudsPipeline
              SurfaceDecalPipeline = surfaceDecalPipeline
              PrecipitationPipeline = precipitationPipeline
              SurfaceWeatherPipeline = surfaceWeatherPipeline
              LightningPipeline = lightningPipeline
              Segment3dPipeline = segment3dPipeline
              Triangle3dPipeline = triangle3dPipeline
              ObstructionColorTexture = obstructionColorTexture
              ObstructionDepthTexture = obstructionDepthTexture
              ObstructionOpt = ValueNone
              AtmosphereLookups = atmosphereLookups
              IrradiancePipeline = irradiancePipeline
              EnvironmentFilterPipeline = environmentFilterPipeline
              PhysicallyBasedPipelines = physicallyBasedPipelines
              ShadowMatricesFlipped = shadowMatricesFlipped
              LightShadowIndices = dictPlus HashIdentity.Structural []
              LightsDesiringShadows = dictPlus HashIdentity.Structural []
              ShadowLightIdList = List ()
              ShadowLightIdSet = hashSetPlus HashIdentity.Structural []
              ShadowVistas = dictPlus HashIdentity.Structural []
              ShadowVistasUtilized = hashSetPlus HashIdentity.Structural []
              StaticShadowTasks = dictPlus HashIdentity.Structural []
              StaticShadowPassesSent = hashSetPlus HashIdentity.Structural []
              StaticShadowPassesKept = hashSetPlus HashIdentity.Structural []
              ShadowVistaFilePathOpts = dictPlus HashIdentity.Structural []
              ShadowVistaAttachmentsOpt = ValueNone
              ShadowVistaTextures = Array.create Constants.Render.ShadowCascadesMax whiteTexture
              ShadowTextureLayersCleared = Array.create Constants.Render.ShadowTexturesMax ValueNone
              ShadowTextureSlots = Array.init Constants.Render.ShadowTexturesMax (fun _ -> ShadowSlot.make 1)
              ShadowMapSlots = Array.init Constants.Render.ShadowMapsMax (fun _ -> ShadowSlot.make 6)
              ShadowSlotsTime = 0L
              PreparedShadowTextures = List ()
              PreparedShadowMapFaces = List ()
              PreparedShadowCascades = List ()
              ShadowCascadeLayersCleared = Array.create (Constants.Render.ShadowCascadesMax * Constants.Render.ShadowCascadeLevels) ValueNone
              CubeMapGeometry = cubeMapGeometry
              FullScreenGeometry = fullScreenGeometry
              QuadGeometry = quadGeometry
              BillboardGeometry = billboardGeometry
              WaterGeometry = waterGeometry
              TerrainGeometries = Dictionary HashIdentity.Structural
              TerrainGeometriesUtilized = HashSet HashIdentity.Structural
              WaterShoreTextures = Dictionary HashIdentity.Reference
              WaterShoreTexturesUtilized = HashSet HashIdentity.Reference
              CubeMap = cubeMap
              ImageTexture = imageTexture
              WhiteTexture = whiteTexture
              BlackTexture = blackTexture
              BrdfTexture = brdfTexture
              SmaaAreaTexture = smaaAreaTexture
              SmaaSearchTexture = smaaSearchTexture
              FogNoiseTexture = fogNoiseTexture
              IrradianceMap = irradianceMap
              EnvironmentFilterMap = environmentFilterMap
              PhysicallyBasedMaterial = physicallyBasedMaterial
              PhysicallyBasedShadowAttachments = physicallyBasedShadowAttachments
              PhysicallyBasedEyeAttachments = physicallyBasedEyeAttachments
              EyePassAttachments = eyePassAttachments
              LightMapPassAttachmentsOpt = None
              StaticLightMaps = dictPlus HashIdentity.Structural []
              StaticLightMapFilePathOpts = dictPlus HashIdentity.Structural []
              AtmosphereLightMapOpt = None
              AtmosphereLightMapRequested = false
              DynamicLightMapOpt = None
              DynamicLightMapRequestOpt = None
              LightingConfig = Lighting3dConfig.defaultConfig
              LightShadowConfigChanged = false
              RendererConfig = Renderer3dConfig.defaultConfig
              RendererConfigChanged = false
              DepthOfFieldAdaptedTimeOpt = None
              AutoExposureReadbackBuffer = autoExposureReadbackBuffer
              AutoExposureAdaptedTimeOpt = None
              AutoExposureLuminanceAdaptedOpt = None
              AutoExposureLuminanceOpt = None
              SsgiFrameIndex = 0
              SsgiHistoryIndex = 0
              SsgiHistoryValid = false
              SsgiEyeCenterPrevious = v3Zero
              SsgiEyeForwardPrevious = v3Zero
              SsgiViewProjectionPrevious = m4Identity
              SsrlFrameIndex = 0
              SsrlHistoryIndex = 0
              SsrlHistoryValid = false
              SsrlEyeCenterPrevious = v3Zero
              SsrlEyeForwardPrevious = v3Zero
              SsrlViewProjectionPrevious = m4Identity
              InstanceFields = Array.zeroCreate<single> (Constants.Render.InstanceFieldCount * Constants.Render.InstanceBatchPrealloc)
              UserDefinedStaticModelFields = [||]
              UserDefinedStaticModelsToDestroy = SList.make ()
              DeferredPreBatchesComparer = deferredPreBatchesComparer
              DeferredPreBatchesSortBuffer = List ()
              DeferredPreBatchItemsOrder = Array.zeroCreate Constants.Render.InstanceBatchPrealloc
              DeferredPreBatchItemsDepths = Array.zeroCreate Constants.Render.InstanceBatchPrealloc
              OcclusionViews = List ()
              OcclusionViewsCount = 0
              OcclusionViewUnprepared = OcclusionView.make ()
              ForwardSurfacesComparer = forwardSurfacesComparer
              ForwardSurfacesSortBuffer = List ()
              RenderPackages = dictPlus StringComparer.Ordinal []
              RenderPasses = renderPasses
              RenderPasses2 = renderPasses2
              RenderPassesUtilized = hashSetPlus HashIdentity.Structural []
              RenderPassesUnutilized = List ()
              RenderPackageCachedOpt = Unchecked.defaultof<_>
              RenderAssetCached = { CachedAssetTagOpt = Unchecked.defaultof<_>; CachedRenderAsset = Unchecked.defaultof<_> }
              ReloadAssetsRequested = false
              LazyTextureQueues = lazyTextureQueues
              TextureServer = textureServer
              TextureDumpster = textureDumpster
              GeometryDumpster = geometryDumpster
              VulkanContext = context }

        // fin
        renderer

    interface Renderer3d with

        member renderer.RendererConfig =
            renderer.RendererConfig

        member renderer.LuminanceAdaptedOpt =
            renderer.AutoExposureLuminanceAdaptedOpt

        member renderer.LuminanceOpt =
            renderer.AutoExposureLuminanceOpt

        member renderer.PreRender frustumInterior frustumExterior eyeCenter eyeRotation renderMessages =
            VulkanRenderer3d.preRender frustumInterior frustumExterior eyeCenter eyeRotation renderMessages renderer

        member renderer.Render dateTime frustumInterior frustumExterior eyeCenter eyeRotation eyeFieldOfView geometryViewport windowViewport resolveTexture renderMessages =
            VulkanRenderer3d.render dateTime frustumInterior frustumExterior eyeCenter eyeRotation eyeFieldOfView geometryViewport windowViewport resolveTexture renderMessages renderer

        member renderer.CleanUp () =

            // destroy omnipresent samplers
            Sampler.destroy renderer.FilteredSampler
            Sampler.destroy renderer.UnfilteredSampler
            Sampler.destroy renderer.NoiseSampler
            for sampler in renderer.MaterialSamplers do Sampler.destroy sampler

            // destroy omnipresent pipelines
            SkyBox.destroySkyBoxPipeline renderer.SkyBoxPipeline renderer.VulkanContext
            Atmosphere.destroyAtmosphereLookupPipeline renderer.AtmosphereTransmittancePipeline renderer.VulkanContext
            Atmosphere.destroyAtmosphereLookupPipeline renderer.AtmosphereMultiScatteringPipeline renderer.VulkanContext
            Atmosphere.destroyAtmosphereCloudsPipeline renderer.AtmosphereCloudsPipeline renderer.VulkanContext
            Decal.destroySurfaceDecalPipeline renderer.SurfaceDecalPipeline renderer.VulkanContext
            Weather.destroyPrecipitationPipeline renderer.PrecipitationPipeline renderer.VulkanContext
            Weather.destroySurfaceWeatherPipeline renderer.SurfaceWeatherPipeline renderer.VulkanContext
            Weather.destroyLightningPipeline renderer.LightningPipeline renderer.VulkanContext
            Primitive3d.destroyPipeline renderer.Segment3dPipeline renderer.VulkanContext
            Primitive3d.destroyPipeline renderer.Triangle3dPipeline renderer.VulkanContext
            Texture.destroy renderer.ObstructionColorTexture renderer.VulkanContext
            Texture.destroy renderer.ObstructionDepthTexture renderer.VulkanContext
            Atmosphere.destroyAtmosphereLookups renderer.AtmosphereLookups renderer.VulkanContext
            LightMap.destroyIrradiancePipeline renderer.IrradiancePipeline renderer.VulkanContext
            LightMap.destroyEnvironmentFilterPipeline renderer.EnvironmentFilterPipeline renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedPipelines renderer.PhysicallyBasedPipelines renderer.VulkanContext

            // destroy omnipresent geometry
            CubeMap.destroyCubeMapGeometry renderer.CubeMapGeometry renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedGeometry renderer.FullScreenGeometry renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedGeometry renderer.QuadGeometry renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedGeometry renderer.BillboardGeometry renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedGeometry renderer.WaterGeometry renderer.VulkanContext

            // destroy terrain geometry
            for terrainGeometry in renderer.TerrainGeometries.Values do
                PhysicallyBased.destroyPhysicallyBasedGeometry terrainGeometry.Geometry renderer.VulkanContext
            renderer.TerrainGeometries.Clear ()

            // destroy water shore textures
            for texture in renderer.WaterShoreTextures.Values do Texture.destroy texture renderer.VulkanContext
            renderer.WaterShoreTextures.Clear ()

            // destroy vista shadows and their attachments
            for struct (shadowVistaTexture, _) in renderer.ShadowVistas.Values do Texture.destroy shadowVistaTexture renderer.VulkanContext
            renderer.ShadowVistas.Clear ()
            renderer.ShadowVistaFilePathOpts.Clear ()
            match renderer.ShadowVistaAttachmentsOpt with
            | ValueSome struct (gaussianEsmTexture, shadowDepthTexture) ->
                Texture.destroy gaussianEsmTexture renderer.VulkanContext
                Texture.destroy shadowDepthTexture renderer.VulkanContext
                renderer.ShadowVistaAttachmentsOpt <- ValueNone
            | ValueNone -> ()

            // destroy omnipresent textures
            Texture.destroy renderer.CubeMap renderer.VulkanContext
            Texture.destroy renderer.ImageTexture renderer.VulkanContext
            Texture.destroy renderer.WhiteTexture renderer.VulkanContext
            Texture.destroy renderer.BlackTexture renderer.VulkanContext
            Texture.destroy renderer.BrdfTexture renderer.VulkanContext
            Texture.destroy renderer.SmaaAreaTexture renderer.VulkanContext
            Texture.destroy renderer.SmaaSearchTexture renderer.VulkanContext
            Texture.destroy renderer.FogNoiseTexture renderer.VulkanContext
            Texture.destroy renderer.IrradianceMap renderer.VulkanContext
            Texture.destroy renderer.EnvironmentFilterMap renderer.VulkanContext

            // destroy omnipresent material
            Texture.destroy renderer.PhysicallyBasedMaterial.AlbedoTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.RoughnessTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.MetallicTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.AmbientOcclusionTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.EmissionTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.NormalTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.SubdermalTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.FinenessTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.ScatterTexture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.SharedImage0Texture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.SharedImage1Texture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.SharedImage2Texture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.UserDefinedImage0Texture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.UserDefinedImage1Texture renderer.VulkanContext
            Texture.destroy renderer.PhysicallyBasedMaterial.UserDefinedImage2Texture renderer.VulkanContext

            // destroy omnipresent attachments
            PhysicallyBased.destroyPhysicallyBasedShadowAttachments renderer.PhysicallyBasedShadowAttachments renderer.VulkanContext
            PhysicallyBased.destroyPhysicallyBasedEyeAttachments renderer.PhysicallyBasedEyeAttachments renderer.VulkanContext
            PassAttachments.destroy renderer.EyePassAttachments renderer.VulkanContext
            match renderer.LightMapPassAttachmentsOpt with
            | Some passAttachments ->
                PassAttachments.destroy passAttachments renderer.VulkanContext
                renderer.LightMapPassAttachmentsOpt <- None
            | None -> ()

            // destroy auto-exposure readback buffer
            VulkanBuffer.destroy renderer.AutoExposureReadbackBuffer renderer.VulkanContext

            // destroy light maps
            for staticLightMap in renderer.StaticLightMaps.Values do
                LightMap.destroyLightMap staticLightMap renderer.VulkanContext
            renderer.StaticLightMaps.Clear ()
            renderer.StaticLightMapFilePathOpts.Clear ()
            match renderer.AtmosphereLightMapOpt with
            | Some atmosphereLightMap ->
                LightMap.destroyLightMap atmosphereLightMap renderer.VulkanContext
                renderer.AtmosphereLightMapOpt <- None
            | None -> ()
            match renderer.DynamicLightMapOpt with
            | Some dynamicLightMap ->
                LightMap.destroyLightMap dynamicLightMap.LightMap renderer.VulkanContext
                Texture.destroy dynamicLightMap.EnvironmentFilterMap renderer.VulkanContext
                Texture.destroy dynamicLightMap.EnvironmentFilterMapNext renderer.VulkanContext
                Texture.destroy dynamicLightMap.ReflectionMap renderer.VulkanContext
                Texture.destroy dynamicLightMap.ReflectionMapNext renderer.VulkanContext
                renderer.DynamicLightMapOpt <- None
            | None -> ()

            // destroy loaded assets
            for package in renderer.RenderPackages.Values do
                for (_, asset, renderAsset) in package.Assets.Values do
                    VulkanRenderer3d.freeRenderAsset package.PackageState asset renderAsset renderer
            renderer.RenderPackages.Clear ()

            // empty dumpsters
            ResourceDumpster<_>.dumpAll renderer.TextureDumpster
            ResourceDumpster<_>.dumpAll renderer.GeometryDumpster

            // terminate lazy texture server
            renderer.TextureServer.Terminate ()
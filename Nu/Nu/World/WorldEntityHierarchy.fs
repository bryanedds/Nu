// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Numerics
open ImGuiNET
open Prime
open Nu

[<AutoOpen>]
module WorldEntityHierarchyExtensions =

    type Entity with

        member internal this.GetSurfaceFreezable world =
            let dispatcher = this.GetDispatcher world
            dispatcher.Is3d &&
            this.GetStatic world &&
            not (this.Has<LightProbeFacet> world) &&
            not (this.Has<Light3dFacet> world) &&
            (getType dispatcher = typeof<Entity3dDispatcher> ||
             this.Has<StaticModelSurfaceFacet> world ||
             this.Has<StaticModelFacet> world &&
             match Metadata.tryGetStaticModelMetadata (this.GetStaticModel world) with
             | ValueSome metadata -> metadata.LightProbes.Length = 0 && metadata.Lights.Length = 0
             | ValueNone -> false) &&
            Seq.forall (fun (child : Entity) -> child.GetSurfaceFreezable world) (this.GetChildren world)

        member internal this.GetBodyFreezableWhenSurfaceFreezable world =
            this.Has<RigidBodyFacet> world &&
            this.GetBodyType world = Static &&
            this.GetFriction world = Constants.Physics.FrictionDefault &&
            this.GetRestitution world = 0.0f &&
            not (this.GetSensor world)

    type World with

        /// Attempt to import a static model hierarchy below the target entity.
        static member tryImportEntityHierarchy presenceConferred staticModel surfaceMaterialsPopulated profile rigid (parent : Either<Group, Entity>) world =
            match Metadata.tryGetStaticModelMetadata staticModel with
            | ValueSome staticModelMetadata ->
                let mutable i = 0 // using mutation due to imperative API
                staticModelMetadata.PhysicallyBasedHierarchy.Traverse (fun nodes ->
                    for node in nodes do
                        match node with
                        | Vulkan.PhysicallyBasedNode names ->
                            let (mountToParent, surnames, group) =
                                match parent with
                                | Left group -> (names.Length > 0, names, group)
                                | Right entity -> (true, Array.append entity.Surnames names, entity.Group)
                            let mountOpt = if mountToParent then Some Address.parent else None
                            let child = World.createEntity<Entity3dDispatcher> mountOpt DefaultOverlay (Some surnames) group world
                            child.SetPresence presenceConferred world
                            child.SetStatic true world
                            child.AutoBounds world
                        | Vulkan.PhysicallyBasedLightProbe lightProbe ->
                            let (mountToParent, surnames, group) =
                                match parent with
                                | Left group -> (lightProbe.LightProbeNames.Length > 0, lightProbe.LightProbeNames, group)
                                | Right entity -> (true, Array.append entity.Surnames lightProbe.LightProbeNames, entity.Group)
                            let mountOpt = if mountToParent then Some Address.parent else None
                            let child = World.createEntity<LightProbeDispatcher> mountOpt DefaultOverlay (Some surnames) group world
                            child.SetProbeBounds lightProbe.LightProbeBounds world
                            child.SetPositionLocal lightProbe.LightProbeMatrix.Translation world
                            child.SetStatic true world
                            child.AutoBounds world
                        | Vulkan.PhysicallyBasedLight3d light ->
                            let (mountToParent, surnames, group) =
                                match parent with
                                | Left group -> (light.LightNames.Length > 0, light.LightNames, group)
                                | Right entity -> (true, Array.append entity.Surnames light.LightNames, entity.Group)
                            let mountOpt = if mountToParent then Some Address.parent else None
                            let child = World.createEntity<Light3dDispatcher> mountOpt DefaultOverlay (Some surnames) group world
                            child.SetColor light.LightColor world
                            child.SetLightType light.LightType world
                            let (position, rotation, world) =
                                let transform = light.LightMatrix
                                let mutable (scale, rotation, position) = (v3One, quatIdentity, v3Zero)
                                if Matrix4x4.Decompose (transform, &scale, &rotation, &position)
                                then (position, rotation, world)
                                else (transform.Translation, quatIdentity, world) // use translation, even from invalid transform
                            child.SetPositionLocal position world
                            child.SetRotationLocal rotation world
                            child.SetPresence presenceConferred world
                            child.SetStatic true world
                            child.AutoBounds world
                        | Vulkan.PhysicallyBasedSurface surface ->
                            let (mountToParent, surnames, group) =
                                match parent with
                                | Left group -> (surface.SurfaceNames.Length > 0, surface.SurfaceNames, group)
                                | Right entity -> (true, Array.append entity.Surnames surface.SurfaceNames, entity.Group)
                            let mountOpt = if mountToParent then Some Address.parent else None
                            let child =
                                if rigid then
                                    let child = World.createEntity<RigidModelSurfaceDispatcher> mountOpt DefaultOverlay (Some surnames) group world
                                    let surfaceShape =
                                        match child.GetBodyShape world with
                                        | StaticModelSurfaceShape surfaceShape -> surfaceShape
                                        | _ -> failwithumf () // should always be surface shape by default
                                    // TODO: P1: consider implementing this so we can get local concavity from model surface itself.
                                    //let concave = Vortice.Vulkan.PhysicallyBased.PhysicallyBasedSurfaceFns.extractConcave concave staticModelMetadata.SceneOpt surface
                                    let surfaceShape = { surfaceShape with Profile = profile }
                                    child.SetBodyShape (StaticModelSurfaceShape surfaceShape) world
                                    let navShape = Vulkan.PhysicallyBasedSurfaceFns.extractNavShape ContourNavShape staticModelMetadata.SceneOpt surface
                                    child.SetNavShape navShape world
                                    child
                                else World.createEntity<StaticModelSurfaceDispatcher> mountOpt DefaultOverlay (Some surnames) group world
                            let (position, rotation, scale, world) =
                                let transform = surface.SurfaceMatrix
                                let mutable (scale, rotation, position) = (v3One, quatIdentity, v3Zero)
                                if Matrix4x4.Decompose (transform, &scale, &rotation, &position)
                                then (position, rotation, scale, world)
                                else (transform.Translation, quatIdentity, transform.Scale, world) // use translation and scale, even from invalid transform
                            let presence = Vulkan.PhysicallyBasedSurfaceFns.extractPresence presenceConferred staticModelMetadata.SceneOpt surface
                            let renderStyle = Vulkan.PhysicallyBasedSurfaceFns.extractRenderStyle Deferred staticModelMetadata.SceneOpt surface
                            let ignoreLightMaps = Vulkan.PhysicallyBasedSurfaceFns.extractIgnoreLightMaps Constants.Render.IgnoreLightMapsDefault staticModelMetadata.SceneOpt surface
                            let anisotropy = Vulkan.PhysicallyBasedSurfaceFns.extractAnisotropy Constants.Render.AnisotropyDefault staticModelMetadata.SceneOpt surface
                            let opaqueDistance = Vulkan.PhysicallyBasedSurfaceFns.extractOpaqueDistance Constants.Render.OpaqueDistanceDefault staticModelMetadata.SceneOpt surface
                            let finenessOffset = Vulkan.PhysicallyBasedSurfaceFns.extractFinenessOffset Constants.Render.FinenessOffsetDefault staticModelMetadata.SceneOpt surface
                            let scatterType = Vulkan.PhysicallyBasedSurfaceFns.extractScatterType Constants.Render.ScatterTypeDefault staticModelMetadata.SceneOpt surface
                            let specularScalar = Vulkan.PhysicallyBasedSurfaceFns.extractSpecularScalar Constants.Render.SpecularScalarDefault staticModelMetadata.SceneOpt surface
                            let subsurfaceCutoff = Vulkan.PhysicallyBasedSurfaceFns.extractSubsurfaceCutoff Constants.Render.SubsurfaceCutoffDefault staticModelMetadata.SceneOpt surface
                            let subsurfaceCutoffMargin = Vulkan.PhysicallyBasedSurfaceFns.extractSubsurfaceCutoffMargin Constants.Render.SubsurfaceCutoffMarginDefault staticModelMetadata.SceneOpt surface
                            let refractiveIndex = Vulkan.PhysicallyBasedSurfaceFns.extractRefractiveIndex Constants.Render.RefractiveIndexDefault staticModelMetadata.SceneOpt surface
                            let sharedSetting0 = Vulkan.PhysicallyBasedSurfaceFns.extractSharedSetting0 surface.SurfaceMaterialProperties.SharedSetting0 staticModelMetadata.SceneOpt surface
                            let sharedSetting1 = Vulkan.PhysicallyBasedSurfaceFns.extractSharedSetting1 surface.SurfaceMaterialProperties.SharedSetting1 staticModelMetadata.SceneOpt surface
                            let userDefinedSettings =
                                [for i in 0 .. dec 8 do
                                    Vulkan.PhysicallyBasedSurfaceFns.extractUserDefinedSetting i 0.0f staticModelMetadata.SceneOpt surface]
                            child.SetPositionLocal position world
                            child.SetRotationLocal rotation world
                            child.SetScaleLocal scale world
                            child.SetPresence presence world
                            child.SetStatic true world
                            child.SetStaticModel staticModel world
                            child.SetSurfaceIndex i world
                            let material =
                                if surfaceMaterialsPopulated then
                                    { AlbedoImageOpt = Metadata.tryGetStaticModelAlbedoImage surface.SurfaceMaterialIndex staticModel
                                      RoughnessImageOpt = Metadata.tryGetStaticModelRoughnessImage surface.SurfaceMaterialIndex staticModel
                                      MetallicImageOpt = Metadata.tryGetStaticModelMetallicImage surface.SurfaceMaterialIndex staticModel
                                      AmbientOcclusionImageOpt = Metadata.tryGetStaticModelAmbientOcclusionImage surface.SurfaceMaterialIndex staticModel
                                      EmissionImageOpt = Metadata.tryGetStaticModelEmissionImage surface.SurfaceMaterialIndex staticModel
                                      NormalImageOpt = Metadata.tryGetStaticModelNormalImage surface.SurfaceMaterialIndex staticModel
                                      SubdermalImageOpt = Metadata.tryGetStaticModelSubdermalImage surface.SurfaceMaterialIndex staticModel
                                      FinenessImageOpt = Metadata.tryGetStaticModelFinenessImage surface.SurfaceMaterialIndex staticModel
                                      ScatterImageOpt = Metadata.tryGetStaticModelScatterImage surface.SurfaceMaterialIndex staticModel
                                      SharedImage0Opt = Metadata.tryGetStaticModelSharedImage0 surface.SurfaceMaterialIndex staticModel
                                      SharedImage1Opt = Metadata.tryGetStaticModelSharedImage1 surface.SurfaceMaterialIndex staticModel
                                      SharedImage2Opt = Metadata.tryGetStaticModelSharedImage2 surface.SurfaceMaterialIndex staticModel
                                      UserDefinedImage0Opt = Metadata.tryGetStaticModelUserDefinedImage0 surface.SurfaceMaterialIndex staticModel
                                      UserDefinedImage1Opt = Metadata.tryGetStaticModelUserDefinedImage1 surface.SurfaceMaterialIndex staticModel
                                      UserDefinedImage2Opt = Metadata.tryGetStaticModelUserDefinedImage2 surface.SurfaceMaterialIndex staticModel
                                      CullModeOpt = Metadata.tryGetStaticModelCullMode surface.SurfaceMaterialIndex staticModel
                                      ClippedOpt = Metadata.tryGetStaticModelClipped surface.SurfaceMaterialIndex staticModel
                                      DepthTestOpt = Metadata.tryGetStaticModelDepthTest surface.SurfaceMaterialIndex staticModel
                                      DepthWriteOpt = Metadata.tryGetStaticModelDepthWrite surface.SurfaceMaterialIndex staticModel
                                      BlendOpt = Metadata.tryGetStaticModelBlend surface.SurfaceMaterialIndex staticModel
                                      PipelineNameOpt = Metadata.tryGetStaticModelPipelineName surface.SurfaceMaterialIndex staticModel }
                                else Material.empty
                            child.SetMaterial material world
                            let properties =
                                { AlbedoOpt = ValueSome surface.SurfaceMaterialProperties.Albedo
                                  RoughnessOpt = ValueSome surface.SurfaceMaterialProperties.Roughness
                                  MetallicOpt = ValueSome surface.SurfaceMaterialProperties.Metallic
                                  AmbientOcclusionOpt = ValueSome surface.SurfaceMaterialProperties.AmbientOcclusion
                                  EmissionOpt = ValueSome surface.SurfaceMaterialProperties.Emission
                                  IgnoreLightMapsOpt = ValueSome ignoreLightMaps
                                  AnisotropyOpt = ValueSome anisotropy
                                  OpaqueDistanceOpt = ValueSome opaqueDistance
                                  FinenessOffsetOpt = ValueSome finenessOffset
                                  ScatterTypeOpt = ValueSome scatterType
                                  SpecularScalarOpt = ValueSome specularScalar
                                  SubsurfaceCutoffOpt = ValueSome subsurfaceCutoff
                                  SubsurfaceCutoffMarginOpt = ValueSome subsurfaceCutoffMargin
                                  RefractiveIndexOpt = ValueSome refractiveIndex
                                  SharedSetting0Opt = ValueSome sharedSetting0
                                  SharedSetting1Opt = ValueSome sharedSetting1
                                  SharedSetting2Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting2
                                  SharedSetting3Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting3
                                  SharedSetting4Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting4
                                  SharedSetting5Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting5
                                  SharedSetting6Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting6
                                  SharedSetting7Opt = ValueSome surface.SurfaceMaterialProperties.SharedSetting7
                                  UserDefinedSetting0Opt = ValueSome userDefinedSettings[0]
                                  UserDefinedSetting1Opt = ValueSome userDefinedSettings[1]
                                  UserDefinedSetting2Opt = ValueSome userDefinedSettings[2]
                                  UserDefinedSetting3Opt = ValueSome userDefinedSettings[3]
                                  UserDefinedSetting4Opt = ValueSome userDefinedSettings[4]
                                  UserDefinedSetting5Opt = ValueSome userDefinedSettings[5]
                                  UserDefinedSetting6Opt = ValueSome userDefinedSettings[6]
                                  UserDefinedSetting7Opt = ValueSome userDefinedSettings[7] }
                            child.SetMaterialProperties properties world
                            child.SetRenderStyle renderStyle world
                            child.AutoBounds world
                            i <- inc i)
            | ValueNone -> ()

        /// Attempt to freeze an entity hierarchy where certain types of children's rendering functionality are baked
        /// into a manually renderable array.
        static member freezeEntityHierarchy surfaceMaterialsPopulated (parent : Entity) world =
            let mutable boundsOpt = Option<Box3>.None // using mutation because I was in a big hurry when I wrote this
            let frozenEntities = List ()
            let frozenPreBatches =
                Dictionary<
                    bool * Presence * Material * Vulkan.PhysicallyBasedSurface * RenderType,
                    Guid * StaticModel AssetTag * int * StaticModelSurfacePreBatchItem List> ()
            let frozenNavShapes = List ()
            let frozenBodyShapes = List ()
            let rec getFrozenArtifacts (entity : Entity) =
                if entity <> parent then
                    if entity.GetSurfaceFreezable world then // NOTE: shouldn't matter in practice, but there are O(n^2) calls to GetFreezable implicated here.
                        if getType (entity.GetDispatcher world) = typeof<Entity3dDispatcher> then
                            frozenEntities.Add entity
                        elif entity.Has<StaticModelSurfaceFacet> world then
                            let mutable transform = entity.GetTransform world
                            let castShadow = transform.CastShadow
                            let static_ = transform.Static
                            let shadowObstructs = transform.ShadowObstructs
                            let affineMatrix = transform.AffineMatrix
                            let entityBounds = transform.Bounds3d
                            let presence = transform.Presence
                            let insetOpt = match entity.GetInsetOpt world with Some inset -> Some inset | None -> None // OPTIMIZATION: localize boxed value in memory.
                            let material = entity.GetMaterial world
                            let properties = entity.GetMaterialProperties world
                            let staticModel = entity.GetStaticModel world
                            let surfaceIndex = entity.GetSurfaceIndex world
                            let renderType = match entity.GetRenderStyle world with Deferred -> DeferredRenderType | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
                            boundsOpt <- match boundsOpt with Some bounds -> Some (bounds.Combine entityBounds) | None -> Some entityBounds
                            frozenEntities.Add entity
                            let metadata = Metadata.getStaticModelMetadata staticModel
                            let surface = metadata.Surfaces[surfaceIndex]
                            let frozenKey = (affineMatrix.Mirrored, presence, material, surface, renderType)
                            let frozenValue =
                                { ModelMatrix = affineMatrix
                                  CastShadow = castShadow
                                  Static = static_
                                  ShadowObstructs = shadowObstructs
                                  Presence = presence
                                  Inset = Option.defaultValue box2Zero insetOpt
                                  MaterialProperties = properties
                                  Bounds = entityBounds }
                            match frozenPreBatches.TryGetValue frozenKey with
                            | (true, (_, _, _, preBatch)) -> preBatch.Add frozenValue
                            | (false, _) -> frozenPreBatches.Add (frozenKey, (Gen.id, staticModel, surfaceIndex, List [frozenValue]))
                            if entity.GetBodyFreezableWhenSurfaceFreezable world then
                                let affine = Affine.make (entity.GetPosition world) (entity.GetRotation world) (entity.GetScale world)
                                let navShape = entity.GetNavShape world
                                let bodyShape = entity.GetBodyShape world
                                frozenNavShapes.Add (entityBounds, affineMatrix, staticModel, surfaceIndex, navShape)
                                frozenBodyShapes.Add (affine, bodyShape)
                        else
                            let mutable transform = entity.GetTransform world
                            let castShadow = transform.CastShadow
                            let static_ = transform.Static
                            let shadowObstructs = transform.ShadowObstructs
                            let affineMatrix = transform.AffineMatrix
                            let insetOpt = match entity.GetInsetOpt world with Some inset -> Some inset | None -> None // OPTIMIZATION: localize boxed value in memory.
                            let material = entity.GetMaterial world
                            let properties = entity.GetMaterialProperties world
                            let staticModel = entity.GetStaticModel world
                            let metadata = Metadata.getStaticModelMetadata (entity.GetStaticModel world)
                            let mutable surfaceIndex = 0
                            while surfaceIndex < metadata.Surfaces.Length do
                                let surface = metadata.Surfaces[surfaceIndex]
                                let surfaceMatrix = if surface.SurfaceMatrixIsIdentity then affineMatrix else surface.SurfaceMatrix * affineMatrix
                                let surfaceBounds = surface.SurfaceBounds.Transform surfaceMatrix
                                let presence = Vulkan.PhysicallyBasedSurfaceFns.extractPresence transform.Presence metadata.SceneOpt surface
                                let renderStyle = Vulkan.PhysicallyBasedSurfaceFns.extractRenderStyle (entity.GetRenderStyle world) metadata.SceneOpt surface
                                let renderType = match renderStyle with Deferred -> DeferredRenderType | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
                                let ignoreLightMaps = Vulkan.PhysicallyBasedSurfaceFns.extractIgnoreLightMaps properties.IgnoreLightMaps metadata.SceneOpt surface
                                let properties = if ignoreLightMaps <> properties.IgnoreLightMaps then { properties with IgnoreLightMapsOpt = ValueSome ignoreLightMaps } else properties
                                let finenessOffset = Vulkan.PhysicallyBasedSurfaceFns.extractFinenessOffset properties.FinenessOffset metadata.SceneOpt surface
                                let properties = if finenessOffset <> properties.FinenessOffset then { properties with FinenessOffsetOpt = ValueSome finenessOffset } else properties
                                let scatterType = Vulkan.PhysicallyBasedSurfaceFns.extractScatterType properties.ScatterType metadata.SceneOpt surface
                                let properties = if scatterType <> properties.ScatterType then { properties with ScatterTypeOpt = ValueSome scatterType } else properties
                                let material =
                                    if surfaceMaterialsPopulated then
                                        { AlbedoImageOpt = Metadata.tryGetStaticModelAlbedoImage surface.SurfaceMaterialIndex staticModel
                                          RoughnessImageOpt = Metadata.tryGetStaticModelRoughnessImage surface.SurfaceMaterialIndex staticModel
                                          MetallicImageOpt = Metadata.tryGetStaticModelMetallicImage surface.SurfaceMaterialIndex staticModel
                                          AmbientOcclusionImageOpt = Metadata.tryGetStaticModelAmbientOcclusionImage surface.SurfaceMaterialIndex staticModel
                                          EmissionImageOpt = Metadata.tryGetStaticModelEmissionImage surface.SurfaceMaterialIndex staticModel
                                          NormalImageOpt = Metadata.tryGetStaticModelNormalImage surface.SurfaceMaterialIndex staticModel
                                          SubdermalImageOpt = Metadata.tryGetStaticModelSubdermalImage surface.SurfaceMaterialIndex staticModel
                                          FinenessImageOpt = Metadata.tryGetStaticModelFinenessImage surface.SurfaceMaterialIndex staticModel
                                          ScatterImageOpt = Metadata.tryGetStaticModelScatterImage surface.SurfaceMaterialIndex staticModel
                                          SharedImage0Opt = Metadata.tryGetStaticModelSharedImage0 surface.SurfaceMaterialIndex staticModel
                                          SharedImage1Opt = Metadata.tryGetStaticModelSharedImage1 surface.SurfaceMaterialIndex staticModel
                                          SharedImage2Opt = Metadata.tryGetStaticModelSharedImage2 surface.SurfaceMaterialIndex staticModel
                                          UserDefinedImage0Opt = Metadata.tryGetStaticModelUserDefinedImage0 surface.SurfaceMaterialIndex staticModel
                                          UserDefinedImage1Opt = Metadata.tryGetStaticModelUserDefinedImage1 surface.SurfaceMaterialIndex staticModel
                                          UserDefinedImage2Opt = Metadata.tryGetStaticModelUserDefinedImage2 surface.SurfaceMaterialIndex staticModel
                                          CullModeOpt = Metadata.tryGetStaticModelCullMode surface.SurfaceMaterialIndex staticModel
                                          ClippedOpt = Metadata.tryGetStaticModelClipped surface.SurfaceMaterialIndex staticModel
                                          DepthTestOpt = Metadata.tryGetStaticModelDepthTest surface.SurfaceMaterialIndex staticModel
                                          DepthWriteOpt = Metadata.tryGetStaticModelDepthWrite surface.SurfaceMaterialIndex staticModel
                                          BlendOpt = Metadata.tryGetStaticModelBlend surface.SurfaceMaterialIndex staticModel
                                          PipelineNameOpt = Metadata.tryGetStaticModelPipelineName surface.SurfaceMaterialIndex staticModel }
                                    else material
                                boundsOpt <- match boundsOpt with Some bounds -> Some (bounds.Combine surfaceBounds) | None -> Some surfaceBounds
                                let metadata = Metadata.getStaticModelMetadata staticModel
                                let surface = metadata.Surfaces[surfaceIndex]
                                let frozenKey = (surfaceMatrix.Mirrored, presence, material, surface, renderType)
                                let frozenValue =
                                    { ModelMatrix = surfaceMatrix
                                      CastShadow = castShadow
                                      Static = static_
                                      ShadowObstructs = shadowObstructs
                                      Presence = presence
                                      Inset = Option.defaultValue box2Zero insetOpt
                                      MaterialProperties = properties
                                      Bounds = surfaceBounds }
                                match frozenPreBatches.TryGetValue frozenKey with
                                | (true, (_, _, _, preBatch)) -> preBatch.Add frozenValue
                                | (false, _) -> frozenPreBatches.Add (frozenKey, (Gen.id, staticModel, surfaceIndex, List [frozenValue]))
                                if entity.GetBodyFreezableWhenSurfaceFreezable world then
                                    let navShape = entity.GetNavShape world
                                    frozenNavShapes.Add (surfaceBounds, surfaceMatrix, staticModel, surfaceIndex, navShape)
                                surfaceIndex <- inc surfaceIndex
                            if entity.GetBodyFreezableWhenSurfaceFreezable world then
                                let affine = Affine.make (entity.GetPosition world) (entity.GetRotation world) (entity.GetScale world)
                                let bodyShape = entity.GetBodyShape world // covers all of the model's surfaces
                                frozenBodyShapes.Add (affine, bodyShape)
                            frozenEntities.Add entity
                for child in entity.GetChildren world do
                    getFrozenArtifacts child
            getFrozenArtifacts parent
            for entity in frozenEntities do
                entity.SetVisibleLocal false world
                if entity.GetBodyFreezableWhenSurfaceFreezable world then
                    entity.SetNavEnabled false world
                    entity.SetBodyFrozen true world
            match boundsOpt with
            | Some bounds ->
                let boundsOffset = parent.GetPosition world
                let bounds = bounds.Translate -boundsOffset
                let bounds = bounds.Transform (Matrix4x4.CreateFromQuaternion (parent.GetRotation world).Inverted)
                let bounds = bounds.Translate boundsOffset
                if bounds.Size.Magnitude >= Constants.Engine.EnvironmentMagnitudeThreshold then
                    parent.SetPickable false world
                    Log.infoOnce "Presuming large frozen parent contains an environment due to total bounds of children and therefore setting it non-pickable."
                parent.SetSize bounds.Size world
                parent.SetOffset (bounds.Center - parent.GetPosition world) world
            | None ->
                parent.SetSize v3One world
                parent.SetOffset v3Zero world
            let frozenPreBatches =
                frozenPreBatches
                |> Seq.map (fun entry ->
                    let (mirrored, presence, material, _, renderType) = entry.Key
                    let (preBatchId, staticModel, surfaceIndex, preBatch) = entry.Value
                    { PreBatchId = preBatchId
                      PreBatchItems = Seq.toArray preBatch
                      Mirrored = mirrored
                      Presence = presence
                      Material = material
                      StaticModel = staticModel
                      SurfaceIndex = surfaceIndex
                      RenderType = renderType
                      Bounds = preBatch |> Seq.map (fun item -> item.Bounds) |> Seq.reduce (fun bounds bounds2 -> bounds.Combine bounds2) })
                |> Seq.toArray
            (frozenPreBatches, Array.ofSeq frozenNavShapes, Array.ofSeq frozenBodyShapes, world)

        /// Attempt to thaw an entity hierarchy where certain types of children's rendering functionality were baked
        /// into a manually renderable array.
        static member thawEntityHierarchy presenceConferred (parent : Entity) world =
            let rec showChildren (entity : Entity) =
                if entity <> parent then
                    entity.SetVisibleLocal true world
                    if entity.GetBodyFreezableWhenSurfaceFreezable world then
                        entity.SetNavEnabled true world
                        entity.SetBodyFrozen false world
                for child in entity.GetChildren world do
                    showChildren child
            showChildren parent
            parent.SetPresence presenceConferred world // just choosing a default...
            if (parent.GetSize world).Magnitude >= Constants.Engine.EnvironmentMagnitudeThreshold then
                parent.SetPickable true world
                Log.infoOnce "Presuming large thawed parent contains an environment due to total bounds of children and therefore setting it pickable."
            parent.SetSize v3One world
            parent.SetOffset v3Zero world

[<AutoOpen>]
module Permafreezer3dDispatcherExtensions =

    type Entity with
        member this.GetPermafrozenPreBatches world : StaticModelSurfacePreBatch array = this.Get (nameof this.PermafrozenPreBatches) world
        member this.SetPermafrozenPreBatches (value : StaticModelSurfacePreBatch array) world = this.Set (nameof this.PermafrozenPreBatches) value world
        member this.PermafrozenPreBatches = lens (nameof this.PermafrozenPreBatches) this this.GetPermafrozenPreBatches this.SetPermafrozenPreBatches
        member this.GetPermafrozenNavShapes world : (Box3 * Matrix4x4 * StaticModel AssetTag * int * NavShape) array = this.Get (nameof this.PermafrozenNavShapes) world
        member this.SetPermafrozenNavShapes (value : (Box3 * Matrix4x4 * StaticModel AssetTag * int * NavShape) array) world = this.Set (nameof this.PermafrozenNavShapes) value world
        member this.PermafrozenNavShapes = lens (nameof this.PermafrozenNavShapes) this this.GetPermafrozenNavShapes this.SetPermafrozenNavShapes
        member this.GetPermafrozenBodyShapes world : (Affine * BodyShape) array = this.Get (nameof this.PermafrozenBodyShapes) world
        member this.SetPermafrozenBodyShapes (value : (Affine * BodyShape) array) world = this.Set (nameof this.PermafrozenBodyShapes) value world
        member this.PermafrozenBodyShapes = lens (nameof this.PermafrozenBodyShapes) this this.GetPermafrozenBodyShapes this.SetPermafrozenBodyShapes

        member internal this.RegisterFrozenShapesNav getFrozenNavShapes world =
            let mutable index = 0
            let frozenNavShapes = getFrozenNavShapes this world
            for (bounds, matrix, staticModel, surfaceIndex, navShape) in frozenNavShapes do
                let navId = { NavIndex = index; NavEntity = this }
                World.setNav3dBodyOpt (Some (bounds, matrix, StaticModelSurfaceNavBody (staticModel, surfaceIndex), navShape)) navId world
                index <- inc index

        member internal this.RegisterFrozenShapesPhysics getFrozenBodyShapes world =
            let mutable index = 0
            let frozenBodyShapes = getFrozenBodyShapes this world
            for (affine : Affine, bodyShape) in frozenBodyShapes do
                let bodyId = { BodySource = this; BodyIndex = index }
                let bodyProperties =
                    { Enabled = true
                      Center = affine.Translation
                      Rotation = affine.Rotation
                      Scale = affine.Scale
                      BodyShape = bodyShape
                      BodyType = Static
                      SleepingAllowed = true
                      Friction = Constants.Physics.FrictionDefault
                      Restitution = 0.0f
                      LinearVelocity = v3Zero
                      LinearDamping = 0.0f
                      AngularVelocity = v3Zero
                      AngularDamping = 0.0f
                      AngularFactor = v3Zero
                      KinematicPushLimitOpt = None
                      Substance = Mass 0.0f
                      Gravity = GravityWorld
                      CharacterProperties = StairSteppingCharacterProperties StairSteppingCharacterProperties.defaultProperties
                      VehicleProperties = VehiclePropertiesAbsent
                      CollisionGroup = 0
                      CollisionDetection = Discrete
                      CollisionCategories = 1UL
                      CollisionMask = UInt64.MaxValue
                      Sensor = false
                      BodyIndex = index }
                if this.GetIs2d world
                then World.createBody2d bodyId bodyProperties world
                else World.createBody3d bodyId bodyProperties world
                SdlEvents.poll () // avoid eco-hanging
                index <- inc index

        member internal this.RegisterFrozenShapes getFrozenNavShapes getFrozenBodyShapes world =
            this.RegisterFrozenShapesNav getFrozenNavShapes world
            this.RegisterFrozenShapesPhysics getFrozenBodyShapes world

        member internal this.UnregisterFrozenShapesNav getFrozenNavShapes world =
            let mutable index = 0
            let frozenNavShapes = getFrozenNavShapes this world
            for _ in frozenNavShapes do
                let navId = { NavIndex = index; NavEntity = this }
                World.setNav3dBodyOpt None navId world
                index <- inc index

        member internal this.UnregisterFrozenShapesPhysics getFrozenBodyShapes world =
            let mutable index = 0
            let frozenBodyShapes = getFrozenBodyShapes this world
            for _ in frozenBodyShapes do
                let bodyId = { BodySource = this; BodyIndex = index }
                World.destroyBody3d bodyId world
                index <- inc index

        member internal this.UnregisterFrozenShapes getFrozenNavShapes getFrozenBodyShapes world =
            this.UnregisterFrozenShapesNav getFrozenNavShapes world
            this.UnregisterFrozenShapesPhysics getFrozenBodyShapes world

        member internal this.RenderFrozenPreBatches (bounds, presenceConferred, getFrozenPreBatches, renderPass, entity, world) =

            // compute intersection function based on render pass
            let intersects =
                let interiorOpt = ValueSome (World.getGameEye3dFrustumInterior Game world)
                let exterior = World.getGameEye3dFrustumExterior Game world
                fun presence (bounds : Box3) ->
                    match renderPass with
                    | LightMapPass (_, lightMapBounds) -> lightMapBounds.Intersects bounds
                    | ShadowPass (_, _, _, _, _, frustum) -> frustum.Intersects bounds
                    | ObstructionPass (_, _, _, frustum) -> frustum.Intersects bounds
                    | ReflectionPass (_, _) -> false
                    | NormalPass -> Presence.intersects3d interiorOpt exterior presence bounds

            // render unculled pre-batches
            if intersects presenceConferred bounds then
                let preBatches =
                    world
                    |> getFrozenPreBatches (entity : Entity)
                    |> Array.filter (fun (preBatch : StaticModelSurfacePreBatch) -> intersects preBatch.Presence preBatch.Bounds)
                if Array.notEmpty preBatches then
                    let message = RenderStaticModelSurfacePreBatches { StaticModelSurfacePreBatches = preBatches; RenderPass = renderPass }
                    World.enqueueRenderMessage3d message world

/// Gives an entity the base behavior of a permafrozen hierarchy of potentially-rigid model surfaces.
type Permafreezer3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Properties =
        [define Entity.PermafrozenPreBatches [||]
         define Entity.PermafrozenNavShapes [||]
         define Entity.PermafrozenBodyShapes [||]
         define Entity.PresenceConferred Exterior]

    override this.Render (renderPass, entity, world) =
        let bounds = entity.GetBounds world
        let presenceConferred = entity.GetPresenceConferred world
        let getFrozenPreBatches = fun (entity : Entity) -> entity.GetPermafrozenPreBatches
        entity.RenderFrozenPreBatches (bounds, presenceConferred, getFrozenPreBatches, renderPass, entity, world)

    override this.RegisterPhysics (entity, world) =
        let getFrozenBodyShapes = fun (entity : Entity) -> entity.GetPermafrozenBodyShapes
        entity.RegisterFrozenShapesPhysics getFrozenBodyShapes world

    override this.UnregisterPhysics (entity, world) =
        let getFrozenBodyShapes = fun (entity : Entity) -> entity.GetPermafrozenBodyShapes
        entity.UnregisterFrozenShapesPhysics getFrozenBodyShapes world

    override this.RayCast (ray, entity, world) =
        if entity.GetPickable world then
            let intersectionOpt = ray.Intersects (entity.GetBounds world)
            [|Intersection.ofNullable intersectionOpt|]
        else [|Miss|]

[<AutoOpen>]
module Freezer3dFacetExtensions =

    type Entity with
        member this.GetFrozenPreBatches world : StaticModelSurfacePreBatch array = this.Get (nameof this.FrozenPreBatches) world
        member this.SetFrozenPreBatches (value : StaticModelSurfacePreBatch array) world = this.Set (nameof this.FrozenPreBatches) value world
        member this.FrozenPreBatches = lens (nameof this.FrozenPreBatches) this this.GetFrozenPreBatches this.SetFrozenPreBatches
        member this.GetFrozenNavShapes world : (Box3 * Matrix4x4 * StaticModel AssetTag * int * NavShape) array = this.Get (nameof this.FrozenNavShapes) world
        member this.SetFrozenNavShapes (value : (Box3 * Matrix4x4 * StaticModel AssetTag * int * NavShape) array) world = this.Set (nameof this.FrozenNavShapes) value world
        member this.FrozenNavShapes = lens (nameof this.FrozenNavShapes) this this.GetFrozenNavShapes this.SetFrozenNavShapes
        member this.GetFrozenBodyShapes world : (Affine * BodyShape) array = this.Get (nameof this.FrozenBodyShapes) world
        member this.SetFrozenBodyShapes (value : (Affine * BodyShape) array) world = this.Set (nameof this.FrozenBodyShapes) value world
        member this.FrozenBodyShapes = lens (nameof this.FrozenBodyShapes) this this.GetFrozenBodyShapes this.SetFrozenBodyShapes
        member this.GetFrozen world : bool = this.Get (nameof this.Frozen) world
        member this.SetFrozen (value : bool) world = this.Set (nameof this.Frozen) value world
        member this.Frozen = lens (nameof this.Frozen) this this.GetFrozen this.SetFrozen
        member this.GetSurfaceMaterialsPopulated world : bool = this.Get (nameof this.SurfaceMaterialsPopulated) world
        member this.SetSurfaceMaterialsPopulated (value : bool) world = this.Set (nameof this.SurfaceMaterialsPopulated) value world
        member this.SurfaceMaterialsPopulated = lens (nameof this.SurfaceMaterialsPopulated) this this.GetSurfaceMaterialsPopulated this.SetSurfaceMaterialsPopulated
        member this.GetIgnoreGlobalFreezerCommands world : bool = this.Get (nameof this.IgnoreGlobalFreezerCommands) world
        member this.SetIgnoreGlobalFreezerCommands (value : bool) world = this.Set (nameof this.IgnoreGlobalFreezerCommands) value world
        member this.IgnoreGlobalFreezerCommands = lens (nameof this.IgnoreGlobalFreezerCommands) this this.GetIgnoreGlobalFreezerCommands this.SetIgnoreGlobalFreezerCommands

        member internal this.UpdateFrozenHierarchy world =
            let getFrozenNavShapes = fun (entity : Entity) -> entity.GetFrozenNavShapes
            let getFrozenBodyShapes = fun (entity : Entity) -> entity.GetFrozenBodyShapes
            if this.GetFrozen world then
                let surfaceMaterialsPopulated = this.GetSurfaceMaterialsPopulated world
                let (frozenPreBatches, frozenNavShapes, frozenBodyShapes, world) = World.freezeEntityHierarchy surfaceMaterialsPopulated this world
                this.SetFrozenPreBatches frozenPreBatches world
                this.SetStatic true world
                if this.GetSelected world then this.UnregisterFrozenShapes getFrozenNavShapes getFrozenBodyShapes world
                this.SetFrozenNavShapes frozenNavShapes world
                this.SetFrozenBodyShapes frozenBodyShapes world
                if this.GetSelected world then this.RegisterFrozenShapes getFrozenNavShapes getFrozenBodyShapes world
            else
                if this.GetSelected world then this.UnregisterFrozenShapes getFrozenNavShapes getFrozenBodyShapes world
                this.SetFrozenNavShapes [||] world
                this.SetFrozenBodyShapes [||] world
                this.SetStatic false world
                this.SetFrozenPreBatches [||] world
                World.thawEntityHierarchy (this.GetPresenceConferred world) this world

        /// Permanently freeze a freezer entity's descendents by freezing and then destroying them.
        member this.Permafreeze world =
            this.SetFrozen true world
            let descendents =
                this.GetDescendants world
                |> Array.ofSeq
                |> Array.sortBy (fun descendant -> descendant.Names.Length)
            for descendent in descendents do
                if descendent.GetExists world && descendent.GetSurfaceFreezable world then
                    World.destroyEntityImmediate descendent world

        /// Permafreeze a freezer entity, then convert it to a permafreezer that keeps its frozen batches and shapes.
        member this.ConvertToPermafreezer world =
            this.Permafreeze world
            let size = this.GetSize world
            let offset = this.GetOffset world
            let frozenPreBatches = this.GetFrozenPreBatches world
            let frozenNavShapes = this.GetFrozenNavShapes world
            let frozenBodyShapes = this.GetFrozenBodyShapes world
            World.changeEntityDispatcher (nameof Permafreezer3dDispatcher) this world
            World.defer
                (fun world ->
                    // TODO: P1: figure out why we have to defer most of this stuff.
                    this.SetSize size world
                    this.SetOffset offset world
                    this.SetPermafrozenPreBatches frozenPreBatches world
                    this.SetPermafrozenNavShapes frozenNavShapes world
                    this.SetPermafrozenBodyShapes frozenBodyShapes world
                    this.RegisterFrozenShapesPhysics _.GetPermafrozenBodyShapes world
                    this.FacetNames.Map (Set.remove "Freezer3dFacet") world) // NOTE: named as Freezer3dFacet is defined below.
                this world

/// Gives an entity the ability to freeze hierarchies of 3D entities.
type Freezer3dFacet () =
    inherit Facet (false)

    static let handleUpdateFrozenHierarchy (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        entity.UpdateFrozenHierarchy world
        Cascade

    static member Properties =
        [define Entity.StaticModel Assets.Default.StaticModel
         nonPersistent Entity.FrozenPreBatches [||]
         nonPersistent Entity.FrozenNavShapes [||]
         nonPersistent Entity.FrozenBodyShapes [||]
         define Entity.Frozen false
         define Entity.PresenceConferred Exterior
         define Entity.SurfaceMaterialsPopulated false
         define Entity.IgnoreGlobalFreezerCommands false]

    override this.Register (entity, world) =
        entity.SetOffset v3Zero world
        World.defer (entity.UpdateFrozenHierarchy) entity world // children not loaded yet, so freeze at end of frame
        World.sense (nameof handleUpdateFrozenHierarchy) (entity.ChangeEvent (nameof entity.Frozen)) entity (nameof Freezer3dFacet) world

    override this.Render (renderPass, entity, world) =
        let bounds = entity.GetBounds world
        let presenceConferred = entity.GetPresenceConferred world
        let getFrozenPreBatches = fun (entity : Entity) -> entity.GetFrozenPreBatches
        entity.RenderFrozenPreBatches (bounds, presenceConferred, getFrozenPreBatches, renderPass, entity, world)

    override this.RegisterPhysics (entity, world) =
        let getFrozenBodyShapes = fun (entity : Entity) -> entity.GetFrozenBodyShapes
        entity.RegisterFrozenShapesPhysics getFrozenBodyShapes world

    override this.UnregisterPhysics (entity, world) =
        let getFrozenBodyShapes = fun (entity : Entity) -> entity.GetFrozenBodyShapes
        entity.UnregisterFrozenShapesPhysics getFrozenBodyShapes world

    override this.RayCast (ray, entity, world) =
        if entity.GetPickable world then
            let intersectionOpt = ray.Intersects (entity.GetBounds world)
            [|Intersection.ofNullable intersectionOpt|]
        else [|Miss|]

    override this.Edit (op, entity, world) =
        match op with
        | AppendProperties append ->
            if ImGui.Button "Permafreeze" then
                append.EditContext.Snapshot Permafreeze world
                entity.ConvertToPermafreezer world
        | _ -> ()

[<AutoOpen>]
module StaticModelHierarchyDispatcherExtensions =

    type Entity with
        member this.GetLoaded world : bool = this.Get (nameof this.Loaded) world
        member this.SetLoaded (value : bool) world = this.Set (nameof this.Loaded) value world
        member this.Loaded = lens (nameof this.Loaded) this this.GetLoaded this.SetLoaded

/// Gives an entity the base behavior of hierarchy of indexed static models.
type StaticModelHierarchyDispatcher () =
    inherit Entity3dDispatcher (false)

    static let updateLoadedHierarchy (entity : Entity) world =
        for child in entity.GetChildren world do
            World.destroyEntityImmediate child world
        World.tryImportEntityHierarchy
            (entity.GetPresenceConferred world)
            (entity.GetStaticModel world)
            (entity.GetSurfaceMaterialsPopulated world)
            Convex false (Right entity) world
        entity.UpdateFrozenHierarchy world

    static let handleUpdateLoadedHierarchy (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        updateLoadedHierarchy entity world
        Cascade

    static member Facets =
        [typeof<Freezer3dFacet>]

    static member Properties =
        [define Entity.StaticModel Assets.Default.StaticModel
         define Entity.Loaded false]

    override this.Register (entity, world) =
        if not (entity.GetLoaded world) then
            updateLoadedHierarchy entity world
            entity.SetLoaded true world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.StaticModel)) entity world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.PresenceConferred)) entity world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.SurfaceMaterialsPopulated)) entity world

    override this.Edit (op, _, _) =
        match op with
        | ReplaceProperty replace ->
            if replace.PropertyDescriptor.PropertyName = nameof Entity.Loaded then
                replace.IndicateReplaced ()
        | _ -> ()

[<AutoOpen>]
module RigidModelHierarchyDispatcherExtensions =

    type Entity with
        member this.GetProfile world : Profile = this.Get (nameof this.Profile) world
        member this.SetProfile (value : Profile) world = this.Set (nameof this.Profile) value world
        member this.Profile = lens (nameof this.Profile) this this.GetProfile this.SetProfile

/// Gives an entity the base behavior of a hierarchy of indexed, physics-driven rigid models.
type RigidModelHierarchyDispatcher () =
    inherit Entity3dDispatcher (true)

    static let updateLoadedHierarchy (entity : Entity) world =
        for child in entity.GetChildren world do
            World.destroyEntityImmediate child world
        World.tryImportEntityHierarchy
            (entity.GetPresenceConferred world)
            (entity.GetStaticModel world)
            (entity.GetSurfaceMaterialsPopulated world)
            (entity.GetProfile world)
            true (Right entity) world
        entity.UpdateFrozenHierarchy world

    static let handleUpdateLoadedHierarchy (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        updateLoadedHierarchy entity world
        Cascade

    static member Facets =
        [typeof<Freezer3dFacet>]

    static member Properties =
        [define Entity.StaticModel Assets.Default.StaticModel
         define Entity.Profile Convex
         define Entity.Loaded false]

    override this.Register (entity, world) =
        if not (entity.GetLoaded world) then
            updateLoadedHierarchy entity world
            entity.SetLoaded true world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.StaticModel)) entity world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.PresenceConferred)) entity world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.SurfaceMaterialsPopulated)) entity world
        World.monitor (nameof handleUpdateLoadedHierarchy) (entity.ChangeEvent (nameof entity.Profile)) entity world

    override this.Edit (op, _, _) =
        match op with
        | ReplaceProperty replace ->
            if replace.PropertyDescriptor.PropertyName = nameof Entity.Loaded then
                replace.IndicateReplaced ()
        | _ -> ()
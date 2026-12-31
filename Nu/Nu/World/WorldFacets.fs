// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.IO
open System.Numerics
open ImGuiNET
open TiledSharp
open Prime
open Nu
open Nu.Particles

/// Declaratively exposes simulant lenses and events.
[<AutoOpen>]
module Declarative =

    /// The ubiquitous Game simulant.
    let Game = Game.Handle

    /// Declaratively exposes Screen lenses and events.
    let Screen = Unchecked.defaultof<Screen>

    /// Declaratively exposes Group lenses and events.
    let Group = Unchecked.defaultof<Group>

    /// Declaratively exposes Entity lenses and events.
    let Entity = Unchecked.defaultof<Entity>

[<AutoOpen>]
module StaticSpriteFacetExtensions =
    type Entity with
        member this.GetUserDefinedSettings world : UserDefinedSettings = this.Get (nameof this.UserDefinedSettings) world
        member this.SetUserDefinedSettings (value : UserDefinedSettings) world = this.Set (nameof this.UserDefinedSettings) value world
        member this.UserDefinedSettings = lens (nameof this.UserDefinedSettings) this this.GetUserDefinedSettings this.SetUserDefinedSettings
        member this.GetUserDefinedImages world : UserDefinedImages = this.Get (nameof this.UserDefinedImages) world
        member this.SetUserDefinedImages (value : UserDefinedImages) world = this.Set (nameof this.UserDefinedImages) value world
        member this.UserDefinedImages = lens (nameof this.UserDefinedImages) this this.GetUserDefinedImages this.SetUserDefinedImages
        member this.GetPipelineName world : string = this.Get (nameof this.PipelineName) world
        member this.SetPipelineName (value : string) world = this.Set (nameof this.PipelineName) value world
        member this.PipelineName = lens (nameof this.PipelineName) this this.GetPipelineName this.SetPipelineName
        member this.GetInsetOpt world : Box2 option = this.Get (nameof this.InsetOpt) world
        member this.SetInsetOpt (value : Box2 option) world = this.Set (nameof this.InsetOpt) value world
        member this.InsetOpt = lens (nameof this.InsetOpt) this this.GetInsetOpt this.SetInsetOpt
        member this.GetClipOpt world : Box2 option = this.Get (nameof this.ClipOpt) world
        member this.SetClipOpt (value : Box2 option) world = this.Set (nameof this.ClipOpt) value world
        member this.ClipOpt = lens (nameof this.ClipOpt) this this.GetClipOpt this.SetClipOpt
        member this.GetStaticImage world : Image AssetTag = this.Get (nameof this.StaticImage) world
        member this.SetStaticImage (value : Image AssetTag) world = this.Set (nameof this.StaticImage) value world
        member this.StaticImage = lens (nameof this.StaticImage) this this.GetStaticImage this.SetStaticImage
        member this.GetColor world : Color = this.Get (nameof this.Color) world
        member this.SetColor (value : Color) world = this.Set (nameof this.Color) value world
        member this.Color = lens (nameof this.Color) this this.GetColor this.SetColor
        member this.GetBlend world : Blend = this.Get (nameof this.Blend) world
        member this.SetBlend (value : Blend) world = this.Set (nameof this.Blend) value world
        member this.Blend = lens (nameof this.Blend) this this.GetBlend this.SetBlend
        member this.GetEmission world : Color = this.Get (nameof this.Emission) world
        member this.SetEmission (value : Color) world = this.Set (nameof this.Emission) value world
        member this.Emission = lens (nameof this.Emission) this this.GetEmission this.SetEmission
        member this.GetFlip world : Flip = this.Get (nameof this.Flip) world
        member this.SetFlip (value : Flip) world = this.Set (nameof this.Flip) value world
        member this.Flip = lens (nameof this.Flip) this this.GetFlip this.SetFlip

/// Augments an entity with a static sprite.
type StaticSpriteFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.UserDefinedImages UserDefinedImages.defaultImages
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.InsetOpt None
         define Entity.ClipOpt None
         define Entity.StaticImage Assets.Default.StaticSprite
         define Entity.Color Color.One
         define Entity.Blend Transparent
         define Entity.Emission Color.Zero
         define Entity.Flip Unflipped]

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let staticImage = entity.GetStaticImage world
        let userDefinedImages = entity.GetUserDefinedImages world
        let pipelineName = entity.GetPipelineName world
        let insetOpt = entity.GetInsetOpt world |> Option.toValueOption
        let clipOpt = entity.GetClipOpt world |> Option.toValueOption
        let color = entity.GetColor world
        let blend = entity.GetBlend world
        let emission = entity.GetEmission world
        let flip = entity.GetFlip world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        World.renderLayeredSpriteFast
            (transform.Elevation, transform.Horizon, staticImage, &transform, &insetOpt, &clipOpt,
             staticImage, &userDefinedImages, pipelineName, &color, blend, &emission, flip, &userDefinedSettings, world)

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetTextureSizeF (entity.GetStaticImage world) with
        | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
        | ValueNone -> AttributesInferred.important Constants.Engine.Entity2dSizeDefault v3Zero

[<AutoOpen>]
module AnimatedSpriteFacetExtensions =
    type Entity with
        member this.GetCelSize world : Vector2 = this.Get (nameof this.CelSize) world
        member this.SetCelSize (value : Vector2) world = this.Set (nameof this.CelSize) value world
        member this.CelSize = lens (nameof this.CelSize) this this.GetCelSize this.SetCelSize
        member this.GetCelCount world : int = this.Get (nameof this.CelCount) world
        member this.SetCelCount (value : int) world = this.Set (nameof this.CelCount) value world
        member this.CelCount = lens (nameof this.CelCount) this this.GetCelCount this.SetCelCount
        member this.GetCelRun world : int = this.Get (nameof this.CelRun) world
        member this.SetCelRun (value : int) world = this.Set (nameof this.CelRun) value world
        member this.CelRun = lens (nameof this.CelRun) this this.GetCelRun this.SetCelRun
        member this.GetAnimationTime world : GameTime = this.Get (nameof this.AnimationTime) world
        member this.SetAnimationTime (value : GameTime) world = this.Set (nameof this.AnimationTime) value world
        member this.AnimationTime = lens (nameof this.AnimationTime) this this.GetAnimationTime this.SetAnimationTime
        member this.GetAnimationStride world : int = this.Get (nameof this.AnimationStride) world
        member this.SetAnimationStride (value : int) world = this.Set (nameof this.AnimationStride) value world
        member this.AnimationStride = lens (nameof this.AnimationStride) this this.GetAnimationStride this.SetAnimationStride
        member this.GetAnimationDelay world : GameTime = this.Get (nameof this.AnimationDelay) world
        member this.SetAnimationDelay (value : GameTime) world = this.Set (nameof this.AnimationDelay) value world
        member this.AnimationDelay = lens (nameof this.AnimationDelay) this this.GetAnimationDelay this.SetAnimationDelay
        member this.GetAnimationSheet world : Image AssetTag = this.Get (nameof this.AnimationSheet) world
        member this.SetAnimationSheet (value : Image AssetTag) world = this.Set (nameof this.AnimationSheet) value world
        member this.AnimationSheet = lens (nameof this.AnimationSheet) this this.GetAnimationSheet this.SetAnimationSheet

        /// Get the time that passes on the entity's animation time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetAnimationDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

        /// Attempt to compute the inset of the cel of the entity's animation sheet at its animation time.
        member this.TryComputeCelInset world =
            let celCount = this.GetCelCount world
            let celRun = this.GetCelRun world
            if celCount <> 0 && celRun <> 0 then
                let animationTime = this.GetAnimationTime world
                let animationDelay = this.GetAnimationDelay world
                let animationStride = this.GetAnimationStride world
                let cel = int64 (animationTime / animationDelay) % int64 celCount * int64 animationStride
                let celSize = this.GetCelSize world
                let celI = cel % int64 celRun
                let celJ = cel / int64 celRun
                let celX = single celI * celSize.X
                let celY = single celJ * celSize.Y
                let inset = box2 (v2 celX celY) celSize
                Some inset
            else None

/// Augments an entity with an animated sprite.
type AnimatedSpriteFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.UserDefinedImages UserDefinedImages.defaultImages
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.CelSize (Vector2 (32.0f, 32.0f))
         define Entity.CelCount 16
         define Entity.CelRun 4
         define Entity.AnimationTime GameTime.zero
         define Entity.AnimationDelay (GameTime.ofSeconds (1.0 / 15.0))
         define Entity.AnimationStride 1
         define Entity.AnimationSheet Assets.Default.AnimatedSprite
         define Entity.ClipOpt None
         define Entity.Color Color.One
         define Entity.Blend Transparent
         define Entity.Emission Color.Zero
         define Entity.Flip Unflipped]

    override this.PreUpdate (entity, world) =
        entity.SetAnimationTime (entity.GetAnimationTime world + entity.GetAnimationDelta world) world

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let animationSheet = entity.GetAnimationSheet world
        let userDefinedImages = entity.GetUserDefinedImages world
        let pipelineName= entity.GetPipelineName world
        let insetOpt = entity.TryComputeCelInset world |> Option.toValueOption
        let clipOpt = entity.GetClipOpt world |> Option.toValueOption
        let color = entity.GetColor world
        let blend = entity.GetBlend world
        let emission = entity.GetEmission world
        let flip = entity.GetFlip world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        World.renderLayeredSpriteFast
            (transform.Elevation, transform.Horizon, animationSheet, &transform, &insetOpt, &clipOpt,
             animationSheet, &userDefinedImages, pipelineName, &color, blend, &emission, flip, &userDefinedSettings, world)

    override this.GetAttributesInferred (entity, world) =
        AttributesInferred.important (entity.GetCelSize world).V3 v3Zero

[<AutoOpen>]
module BasicStaticSpriteEmitterFacetExtensions =
    type Entity with
        member this.GetSelfDestruct world : bool = this.Get (nameof this.SelfDestruct) world
        member this.SetSelfDestruct (value : bool) world = this.Set (nameof this.SelfDestruct) value world
        member this.SelfDestruct = lens (nameof this.SelfDestruct) this this.GetSelfDestruct this.SetSelfDestruct
        member this.GetEmitterGravity world : Vector3 = this.Get (nameof this.EmitterGravity) world
        member this.SetEmitterGravity (value : Vector3) world = this.Set (nameof this.EmitterGravity) value world
        member this.EmitterGravity = lens (nameof this.EmitterGravity) this this.GetEmitterGravity this.SetEmitterGravity
        member this.GetEmitterImage world : Image AssetTag = this.Get (nameof this.EmitterImage) world
        member this.SetEmitterImage (value : Image AssetTag) world = this.Set (nameof this.EmitterImage) value world
        member this.EmitterImage = lens (nameof this.EmitterImage) this this.GetEmitterImage this.SetEmitterImage
        member this.GetEmitterBlend world : Blend = this.Get (nameof this.EmitterBlend) world
        member this.SetEmitterBlend (value : Blend) world = this.Set (nameof this.EmitterBlend) value world
        member this.EmitterBlend = lens (nameof this.EmitterBlend) this this.GetEmitterBlend this.SetEmitterBlend
        member this.GetEmitterClipOpt world : Box2 option = this.Get (nameof this.EmitterClipOpt) world
        member this.SetEmitterClipOpt (value : Box2 option) world = this.Set (nameof this.EmitterClipOpt) value world
        member this.EmitterClipOpt = lens (nameof this.EmitterClipOpt) this this.GetEmitterClipOpt this.SetEmitterClipOpt
        member this.GetEmitterTime world : GameTime = this.Get (nameof this.EmitterTime) world
        member this.SetEmitterTime (value : GameTime) world = this.Set (nameof this.EmitterTime) value world
        member this.EmitterTime = lens (nameof this.EmitterTime) this this.GetEmitterTime this.SetEmitterTime
        member this.GetEmitterLifeTimeOpt world : GameTime = this.Get (nameof this.EmitterLifeTimeOpt) world
        member this.SetEmitterLifeTimeOpt (value : GameTime) world = this.Set (nameof this.EmitterLifeTimeOpt) value world
        member this.EmitterLifeTimeOpt = lens (nameof this.EmitterLifeTimeOpt) this this.GetEmitterLifeTimeOpt this.SetEmitterLifeTimeOpt
        member this.GetParticleLifeTimeMaxOpt world : GameTime = this.Get (nameof this.ParticleLifeTimeMaxOpt) world
        member this.SetParticleLifeTimeMaxOpt (value : GameTime) world = this.Set (nameof this.ParticleLifeTimeMaxOpt) value world
        member this.ParticleLifeTimeMaxOpt = lens (nameof this.ParticleLifeTimeMaxOpt) this this.GetParticleLifeTimeMaxOpt this.SetParticleLifeTimeMaxOpt
        member this.GetParticleRate world : single = this.Get (nameof this.ParticleRate) world
        member this.SetParticleRate (value : single) world = this.Set (nameof this.ParticleRate) value world
        member this.ParticleRate = lens (nameof this.ParticleRate) this this.GetParticleRate this.SetParticleRate
        member this.GetParticleMax world : int = this.Get (nameof this.ParticleMax) world
        member this.SetParticleMax (value : int) world = this.Set (nameof this.ParticleMax) value world
        member this.ParticleMax = lens (nameof this.ParticleMax) this this.GetParticleMax this.SetParticleMax
        member this.GetBasicParticleSeed world : Particles.BasicParticle = this.Get (nameof this.BasicParticleSeed) world
        member this.SetBasicParticleSeed (value : Particles.BasicParticle) world = this.Set (nameof this.BasicParticleSeed) value world
        member this.BasicParticleSeed = lens (nameof this.BasicParticleSeed) this this.GetBasicParticleSeed this.SetBasicParticleSeed
        member this.GetEmitterConstraint world : Particles.Constraint = this.Get (nameof this.EmitterConstraint) world
        member this.SetEmitterConstraint (value : Particles.Constraint) world = this.Set (nameof this.EmitterConstraint) value world
        member this.EmitterConstraint = lens (nameof this.EmitterConstraint) this this.GetEmitterConstraint this.SetEmitterConstraint
        member this.GetEmitterStyle world : string = this.Get (nameof this.EmitterStyle) world
        member this.SetEmitterStyle (value : string) world = this.Set (nameof this.EmitterStyle) value world
        member this.EmitterStyle = lens (nameof this.EmitterStyle) this this.GetEmitterStyle this.SetEmitterStyle
        member this.GetParticleSystem world : Particles.ParticleSystem = this.Get (nameof this.ParticleSystem) world
        member this.SetParticleSystem (value : Particles.ParticleSystem) world = this.Set (nameof this.ParticleSystem) value world
        member this.ParticleSystem = lens (nameof this.ParticleSystem) this this.GetParticleSystem this.SetParticleSystem

        /// Get the time that passes on the entity's emitter time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetEmitterDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with a basic static sprite emitter.
type BasicStaticSpriteEmitterFacet () =
    inherit Facet (false)

    static let tryMakeEmitter (entity : Entity) (world : World) =
        World.tryMakeEmitter
            (entity.GetEmitterTime world)
            (entity.GetEmitterLifeTimeOpt world)
            (entity.GetParticleLifeTimeMaxOpt world)
            (entity.GetParticleRate world)
            (entity.GetParticleMax world)
            (entity.GetEmitterStyle world)
            world
        |> Option.map cast<Particles.BasicStaticSpriteEmitter>

    static let makeEmitter entity world =
        match tryMakeEmitter entity world with
        | Some emitter ->
            let mutable transform = entity.GetTransform world
            { emitter with
                Body =
                    { Position = transform.Position
                      Scale = transform.Scale
                      Angles = transform.Angles
                      LinearVelocity = v3Zero
                      AngularVelocity = v3Zero
                      Restitution = Constants.Particles.RestitutionDefault }
                Elevation = transform.Elevation
                Absolute = transform.Absolute
                ClipOpt = entity.GetEmitterClipOpt world
                Blend = entity.GetEmitterBlend world
                Image = entity.GetEmitterImage world
                ParticleSeed = entity.GetBasicParticleSeed world
                Constraint = entity.GetEmitterConstraint world }
        | None ->
            Particles.BasicStaticSpriteEmitter.makeEmpty
                (entity.GetEmitterTime world)
                (entity.GetEmitterLifeTimeOpt world)
                (entity.GetParticleLifeTimeMaxOpt world)
                (entity.GetParticleRate world)
                (entity.GetParticleMax world)

    static let mapParticleSystem mapper (entity : Entity) world =
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = mapper particleSystem
        entity.SetParticleSystem particleSystem world

    static let mapEmitter mapper (entity : Entity) world =
        mapParticleSystem (fun particleSystem ->
            match Map.tryFind typeof<Particles.BasicStaticSpriteEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticSpriteEmitter as emitter) ->
                let emitter = mapper emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticSpriteEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem)
            entity world

    static let rec processOutput output entity world =
        match output with
        | Particles.OutputEmitter (name, emitter) -> mapParticleSystem (fun ps -> { ps with Emitters = Map.add name emitter ps.Emitters }) entity world
        | Particles.Outputs outputs -> for output in outputs do processOutput output entity world

    static let handleEmitterBlendChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterBlend = evt.Data.Value :?> Blend
        mapEmitter (fun emitter -> if emitter.Blend <> emitterBlend then { emitter with Blend = emitterBlend } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterClipOptChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterClipOpt = evt.Data.Value :?> Box2 option
        mapEmitter (fun emitter -> if emitter.ClipOpt <> emitterClipOpt then { emitter with ClipOpt = emitterClipOpt } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterImageChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterImage = evt.Data.Value :?> Image AssetTag
        mapEmitter (fun emitter -> if emitter.Image <> emitterImage then { emitter with Image = emitterImage } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterLifeTimeOptChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterLifeTimeOpt = evt.Data.Value :?> GameTime
        mapEmitter (fun emitter -> if emitter.Life.LifeTimeOpt <> emitterLifeTimeOpt then { emitter with Life = { emitter.Life with LifeTimeOpt = emitterLifeTimeOpt }} else emitter) evt.Subscriber world
        Cascade

    static let handleParticleLifeTimeMaxOptChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleLifeTimeMaxOpt = evt.Data.Value :?> GameTime
        mapEmitter (fun emitter -> if emitter.ParticleLifeTimeMaxOpt <> particleLifeTimeMaxOpt then { emitter with ParticleLifeTimeMaxOpt = particleLifeTimeMaxOpt } else emitter) evt.Subscriber world
        Cascade

    static let handleParticleRateChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleRate = evt.Data.Value :?> single
        mapEmitter (fun emitter -> if emitter.ParticleRate <> particleRate then { emitter with ParticleRate = particleRate } else emitter) evt.Subscriber world
        Cascade

    static let handleParticleMaxChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleMax = evt.Data.Value :?> int
        mapEmitter (fun emitter -> if emitter.ParticleRing.Length <> particleMax then Particles.BasicStaticSpriteEmitter.resize particleMax emitter else emitter) evt.Subscriber world
        Cascade

    static let handleBasicParticleSeedChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleSeed = evt.Data.Value :?> Particles.BasicParticle
        mapEmitter (fun emitter -> if emitter.ParticleSeed <> particleSeed then { emitter with ParticleSeed = particleSeed } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterConstraintChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterConstraint = evt.Data.Value :?> Particles.Constraint
        mapEmitter (fun emitter -> if emitter.Constraint <> emitterConstraint then { emitter with Constraint = emitterConstraint } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterStyleChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let emitter = makeEmitter entity world
        mapEmitter (constant emitter) entity world
        Cascade

    static let handlePositionChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let particleSystem = entity.GetParticleSystem world
        let particleSystem =
            match Map.tryFind typeof<Particles.BasicStaticSpriteEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticSpriteEmitter as emitter) ->
                let position = entity.GetPosition world
                let emitter =
                    if emitter.Body.Position <> position
                    then { emitter with Body = { emitter.Body with Position = position }}
                    else emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticSpriteEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem
        entity.SetParticleSystem particleSystem world
        Cascade

    static let handleRotationChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let particleSystem = entity.GetParticleSystem world
        let particleSystem =
            match Map.tryFind typeof<Particles.BasicStaticSpriteEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticSpriteEmitter as emitter) ->
                let angles = entity.GetAngles world
                let emitter =
                    if emitter.Body.Angles <> angles
                    then { emitter with Body = { emitter.Body with Angles = angles }}
                    else emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticSpriteEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem
        entity.SetParticleSystem particleSystem world
        Cascade

    static member Properties =
        [define Entity.SelfDestruct false
         define Entity.EmitterBlend Transparent
         define Entity.EmitterClipOpt None
         define Entity.EmitterImage Assets.Default.Image
         define Entity.EmitterTime GameTime.zero
         define Entity.EmitterLifeTimeOpt GameTime.zero
         define Entity.ParticleLifeTimeMaxOpt (GameTime.ofSeconds 1.0)
         define Entity.ParticleRate (match Constants.GameTime.DesiredFrameRate with DynamicFrameRate _ -> 60.0f | StaticFrameRate _ -> 1.0f)
         define Entity.ParticleMax 60
         define Entity.BasicParticleSeed { Life = Particles.Life.make GameTime.zero (GameTime.ofSeconds 1.0); Body = Particles.Body.defaultBody; Size = Constants.Engine.Particle2dSizeDefault; Offset = v3Zero; Inset = box2Zero; Color = Color.One; Emission = Color.Zero; Flip = Unflipped }
         define Entity.EmitterConstraint Particles.Constraint.empty
         define Entity.EmitterStyle "BasicStaticSpriteEmitter"
         nonPersistent Entity.ParticleSystem Particles.ParticleSystem.empty]

    override this.Register (entity, world) =
        let emitter = makeEmitter entity world
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticSpriteEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
        entity.SetParticleSystem particleSystem world
        World.sense (nameof handlePositionChange) entity.Position.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleRotationChange) entity.Rotation.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterBlendChange) entity.EmitterBlend.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterClipOptChange) entity.EmitterClipOpt.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterImageChange) entity.EmitterImage.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterLifeTimeOptChange) entity.EmitterLifeTimeOpt.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleParticleLifeTimeMaxOptChange) entity.ParticleLifeTimeMaxOpt.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleParticleRateChange) entity.ParticleRate.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleParticleMaxChange) entity.ParticleMax.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleBasicParticleSeedChange) entity.BasicParticleSeed.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterConstraintChange) entity.EmitterConstraint.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world
        World.sense (nameof handleEmitterStyleChange) entity.EmitterStyle.ChangeEvent entity (nameof BasicStaticSpriteEmitterFacet) world

    override this.Unregister (entity, world) =
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = { particleSystem with Emitters = Map.remove typeof<Particles.BasicStaticSpriteEmitter>.Name particleSystem.Emitters }
        entity.SetParticleSystem particleSystem world

    override this.PreUpdate (entity, world) =
        entity.SetEmitterTime (entity.GetEmitterTime world + entity.GetEmitterDelta world) world

    override this.Update (entity, world) =
        if entity.GetEnabled world then
            let emitterTime = entity.GetEmitterTime world
            let emitterDelta = entity.GetEmitterDelta world
            let particleSystem = entity.GetParticleSystem world
            let (particleSystem, output) = Particles.ParticleSystem.run emitterDelta emitterTime particleSystem
            entity.SetParticleSystem particleSystem world
            processOutput output entity world

    override this.Render (_, entity, world) =
        let emitterTime = entity.GetEmitterTime world
        let particleSystem = entity.GetParticleSystem world
        let particlesMessages =
            particleSystem
            |> Particles.ParticleSystem.toParticlesDescriptors emitterTime
            |> List.map (fun descriptor ->
                match descriptor with
                | Particles.SpriteParticlesDescriptor descriptor ->
                    Some
                        { Elevation = descriptor.Elevation
                          Horizon = descriptor.Horizon
                          AssetTag = descriptor.Image
                          RenderOperation2d = RenderSpriteParticles descriptor }
                | _ -> None)
            |> List.definitize
        World.enqueueLayeredOperations2d particlesMessages world

[<AutoOpen>]
module TextFacetExtensions =
    type Entity with
        member this.GetText world : string = this.Get (nameof this.Text) world
        member this.SetText (value : string) world = this.Set (nameof this.Text) value world
        member this.Text = lens (nameof this.Text) this this.GetText this.SetText
        member this.GetFont world : Font AssetTag = this.Get (nameof this.Font) world
        member this.SetFont (value : Font AssetTag) world = this.Set (nameof this.Font) value world
        member this.Font = lens (nameof this.Font) this this.GetFont this.SetFont
        member this.GetFontSizing world : single option = this.Get (nameof this.FontSizing) world
        member this.SetFontSizing (value : single option) world = this.Set (nameof this.FontSizing) value world
        member this.FontSizing = lens (nameof this.FontSizing) this this.GetFontSizing this.SetFontSizing
        member this.GetFontStyling world : FontStyle Set = this.Get (nameof this.FontStyling) world
        member this.SetFontStyling (value : FontStyle Set) world = this.Set (nameof this.FontStyling) value world
        member this.FontStyling = lens (nameof this.FontStyling) this this.GetFontStyling this.SetFontStyling
        member this.GetJustification world : Justification = this.Get (nameof this.Justification) world
        member this.SetJustification (value : Justification) world = this.Set (nameof this.Justification) value world
        member this.Justification = lens (nameof this.Justification) this this.GetJustification this.SetJustification
        member this.GetLineSpacing world : single = this.Get (nameof this.LineSpacing) world
        member this.SetLineSpacing (value : single) world = this.Set (nameof this.LineSpacing) value world
        member this.LineSpacing = lens (nameof this.LineSpacing) this this.GetLineSpacing this.SetLineSpacing
        member this.GetTextMargin world : Vector2 = this.Get (nameof this.TextMargin) world
        member this.SetTextMargin (value : Vector2) world = this.Set (nameof this.TextMargin) value world
        member this.TextMargin = lens (nameof this.TextMargin) this this.GetTextMargin this.SetTextMargin
        member this.GetTextColor world : Color = this.Get (nameof this.TextColor) world
        member this.SetTextColor (value : Color) world = this.Set (nameof this.TextColor) value world
        member this.TextColor = lens (nameof this.TextColor) this this.GetTextColor this.SetTextColor
        member this.GetTextColorDisabled world : Color = this.Get (nameof this.TextColorDisabled) world
        member this.SetTextColorDisabled (value : Color) world = this.Set (nameof this.TextColorDisabled) value world
        member this.TextColorDisabled = lens (nameof this.TextColorDisabled) this this.GetTextColorDisabled this.SetTextColorDisabled
        member this.GetTextOffset world : Vector2 = this.Get (nameof this.TextOffset) world
        member this.SetTextOffset (value : Vector2) world = this.Set (nameof this.TextOffset) value world
        member this.TextOffset = lens (nameof this.TextOffset) this this.GetTextOffset this.SetTextOffset
        member this.GetTextShift world : single = this.Get (nameof this.TextShift) world
        member this.SetTextShift (value : single) world = this.Set (nameof this.TextShift) value world
        member this.TextShift = lens (nameof this.TextShift) this this.GetTextShift this.SetTextShift
        member this.GetTextPipelineName world : string = this.Get (nameof this.TextPipelineName) world
        member this.SetTextPipelineName (value : string) world = this.Set (nameof this.TextPipelineName) value world
        member this.TextPipelineName = lens (nameof this.TextPipelineName) this this.GetTextPipelineName this.SetTextPipelineName
        member this.GetTextUserDefinedSettings world : UserDefinedSettings = this.Get (nameof this.TextUserDefinedSettings) world
        member this.SetTextUserDefinedSettings (value : UserDefinedSettings) world = this.Set (nameof this.TextUserDefinedSettings) value world
        member this.TextUserDefinedSettings = lens (nameof this.TextUserDefinedSettings) this this.GetTextUserDefinedSettings this.SetTextUserDefinedSettings

/// Augments an entity with text.
type TextFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.Text ""
         define Entity.Font Assets.Default.Font
         define Entity.FontSizing None
         define Entity.FontStyling Set.empty
         define Entity.Justification (Justified (JustifyCenter, JustifyMiddle))
         define Entity.LineSpacing 1.0f
         define Entity.TextMargin v2Zero
         define Entity.TextColor Color.White
         define Entity.TextColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.TextOffset v2Zero
         define Entity.TextShift Constants.Gui.TextShiftDefault
         define Entity.TextPipelineName Constants.Render.PipelineNameDefault
         define Entity.TextUserDefinedSettings UserDefinedSettings.defaultSettings]

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let absolute = transform.Absolute
        let perimeter = transform.Perimeter
        let offset = (entity.GetTextOffset world).V3
        let elevation = transform.Elevation
        let shift = entity.GetTextShift world
        let clipOpt = ValueSome transform.Bounds2d.Box2
        let pipelineName = entity.GetTextPipelineName world
        let text = entity.GetText world
        let margin = (entity.GetTextMargin world).V3
        let font = entity.GetFont world
        let fontSizing = entity.GetFontSizing world
        let fontStyling = entity.GetFontStyling world
        let color = if transform.Enabled then entity.GetTextColor world else entity.GetTextColorDisabled world
        let justification = entity.GetJustification world
        let lineSpacing = entity.GetLineSpacing world
        let userDefinedSettings = entity.GetTextUserDefinedSettings world
        World.renderGuiText
            absolute perimeter offset elevation shift clipOpt pipelineName text margin
            font fontSizing fontStyling color justification lineSpacing None userDefinedSettings world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module BackdroppableFacetExtensions =
    type Entity with
        member this.GetColorDisabled world : Color = this.Get (nameof this.ColorDisabled) world
        member this.SetColorDisabled (value : Color) world = this.Set (nameof this.ColorDisabled) value world
        member this.ColorDisabled = lens (nameof this.ColorDisabled) this this.GetColorDisabled this.SetColorDisabled
        member this.GetSliceMargin world : Vector2 = this.Get (nameof this.SliceMargin) world
        member this.SetSliceMargin (value : Vector2) world = this.Set (nameof this.SliceMargin) value world
        member this.SliceMargin = lens (nameof this.SliceMargin) this this.GetSliceMargin this.SetSliceMargin
        member this.GetBackdropImageOpt world : Image AssetTag option = this.Get (nameof this.BackdropImageOpt) world
        member this.SetBackdropImageOpt (value : Image AssetTag option) world = this.Set (nameof this.BackdropImageOpt) value world
        member this.BackdropImageOpt = lens (nameof this.BackdropImageOpt) this this.GetBackdropImageOpt this.SetBackdropImageOpt

/// Augments an entity with optional backdrop behavior.
type BackdroppableFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.SliceMargin Constants.Gui.SliceMarginDefault
         define Entity.Color Color.One
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.BackdropImageOpt None]

    override this.Render (_, entity, world) =
        match entity.GetBackdropImageOpt world with
        | Some spriteImage ->
            let mutable transform = entity.GetTransform world
            let pipelineName = entity.GetPipelineName world
            let userDefinedSettings = entity.GetUserDefinedSettings world
            let sliceMargin = entity.GetSliceMargin world
            let color = if transform.Enabled then entity.GetColor world else entity.GetColorDisabled world
            World.renderGuiSpriteSliced transform.Absolute transform.Perimeter sliceMargin spriteImage pipelineName transform.Offset transform.Elevation color userDefinedSettings world
        | None -> ()

    override this.GetAttributesInferred (entity, world) =
        match entity.GetBackdropImageOpt world with
        | Some backdropImage ->
            match Metadata.tryGetTextureSizeF backdropImage with
            | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
            | ValueNone -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero
        | None -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module ButtonFacetExtensions =
    type Entity with
        member this.GetDown world : bool = this.Get (nameof this.Down) world
        member this.SetDown (value : bool) world = this.Set (nameof this.Down) value world
        member this.Down = lens (nameof this.Down) this this.GetDown this.SetDown
        member this.GetDownOffset world : Vector2 = this.Get (nameof this.DownOffset) world
        member this.SetDownOffset (value : Vector2) world = this.Set (nameof this.DownOffset) value world
        member this.DownOffset = lens (nameof this.DownOffset) this this.GetDownOffset this.SetDownOffset
        member this.GetUpImage world : Image AssetTag = this.Get (nameof this.UpImage) world
        member this.SetUpImage (value : Image AssetTag) world = this.Set (nameof this.UpImage) value world
        member this.UpImage = lens (nameof this.UpImage) this this.GetUpImage this.SetUpImage
        member this.GetDownImage world : Image AssetTag = this.Get (nameof this.DownImage) world
        member this.SetDownImage (value : Image AssetTag) world = this.Set (nameof this.DownImage) value world
        member this.DownImage = lens (nameof this.DownImage) this this.GetDownImage this.SetDownImage
        member this.GetClickSoundOpt world : Sound AssetTag option = this.Get (nameof this.ClickSoundOpt) world
        member this.SetClickSoundOpt (value : Sound AssetTag option) world = this.Set (nameof this.ClickSoundOpt) value world
        member this.ClickSoundOpt = lens (nameof this.ClickSoundOpt) this this.GetClickSoundOpt this.SetClickSoundOpt
        member this.GetClickSoundVolume world : single = this.Get (nameof this.ClickSoundVolume) world
        member this.SetClickSoundVolume (value : single) world = this.Set (nameof this.ClickSoundVolume) value world
        member this.ClickSoundVolume = lens (nameof this.ClickSoundVolume) this this.GetClickSoundVolume this.SetClickSoundVolume
        member this.UpEvent = Events.UpEvent --> this
        member this.DownEvent = Events.DownEvent --> this
        member this.ClickEvent = Events.ClickEvent --> this

/// Augments an entity with button behavior.
type ButtonFacet () =
    inherit Facet (false)

    static let handleMouseLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled then
                    entity.SetDown true world
                    entity.TrySet (nameof Entity.TextOffset) (entity.GetDownOffset world) world |> ignore
                    let eventTrace = EventTrace.debug "ButtonFacet" "handleMouseLeftDown" "" EventTrace.empty
                    World.publishPlus () entity.DownEvent eventTrace entity true false world
                    Resolve
                else Resolve
            else Cascade
        else Cascade

    static let handleMouseLeftUp (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let wasDown = entity.GetDown world
        entity.SetDown false world
        entity.TrySet (nameof Entity.TextOffset) v2Zero world |> ignore
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled && wasDown then
                    let eventTrace = EventTrace.debug "ButtonFacet" "handleMouseLeftUp" "Up" EventTrace.empty
                    World.publishPlus () entity.UpEvent eventTrace entity true false world
                    let eventTrace = EventTrace.debug "ButtonFacet" "handleMouseLeftUp" "Click" EventTrace.empty
                    World.publishPlus () entity.ClickEvent eventTrace entity true false world
                    match entity.GetClickSoundOpt world with
                    | Some clickSound -> World.playSound 0.0f 0.0f (entity.GetClickSoundVolume world) clickSound world
                    | None -> ()
                    Resolve
                else Cascade
            else Cascade
        else Cascade

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.SliceMargin Constants.Gui.SliceMarginDefault
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.Down false
         define Entity.DownOffset v2Zero
         define Entity.UpImage Assets.Default.ButtonUp
         define Entity.DownImage Assets.Default.ButtonDown
         define Entity.ClickSoundOpt (Some Assets.Default.Sound)
         define Entity.ClickSoundVolume Constants.Audio.SoundVolumeDefault]

    override this.Register (entity, world) =
        World.sense (nameof handleMouseLeftDown) Nu.Game.Handle.MouseLeftDownEvent entity (nameof ButtonFacet) world
        World.sense (nameof handleMouseLeftUp) Nu.Game.Handle.MouseLeftUpEvent entity (nameof ButtonFacet) world

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let pipelineName = entity.GetPipelineName world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let sliceMargin = entity.GetSliceMargin world
        let spriteImage = if entity.GetDown world then entity.GetDownImage world else entity.GetUpImage world
        let color = if transform.Enabled then Color.One else entity.GetColorDisabled world
        World.renderGuiSpriteSliced transform.Absolute transform.Perimeter sliceMargin spriteImage pipelineName transform.Offset transform.Elevation color userDefinedSettings world

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetTextureSizeF (entity.GetUpImage world) with
        | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
        | ValueNone -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module ToggleButtonFacetExtensions =
    type Entity with
        member this.GetToggled world : bool = this.Get (nameof this.Toggled) world
        member this.SetToggled (value : bool) world = this.Set (nameof this.Toggled) value world
        member this.Toggled = lens (nameof this.Toggled) this this.GetToggled this.SetToggled
        member this.GetToggledOffset world : Vector2 = this.Get (nameof this.ToggledOffset) world
        member this.SetToggledOffset (value : Vector2) world = this.Set (nameof this.ToggledOffset) value world
        member this.ToggledOffset = lens (nameof this.ToggledOffset) this this.GetToggledOffset this.SetToggledOffset
        member this.GetPushed world : bool = this.Get (nameof this.Pushed) world
        member this.SetPushed (value : bool) world = this.Set (nameof this.Pushed) value world
        member this.Pushed = lens (nameof this.Pushed) this this.GetPushed this.SetPushed
        member this.GetPushedOffset world : Vector2 = this.Get (nameof this.PushedOffset) world
        member this.SetPushedOffset (value : Vector2) world = this.Set (nameof this.PushedOffset) value world
        member this.PushedOffset = lens (nameof this.PushedOffset) this this.GetPushedOffset this.SetPushedOffset
        member this.GetUntoggledImage world : Image AssetTag = this.Get (nameof this.UntoggledImage) world
        member this.SetUntoggledImage (value : Image AssetTag) world = this.Set (nameof this.UntoggledImage) value world
        member this.UntoggledImage = lens (nameof this.UntoggledImage) this this.GetUntoggledImage this.SetUntoggledImage
        member this.GetToggledImage world : Image AssetTag = this.Get (nameof this.ToggledImage) world
        member this.SetToggledImage (value : Image AssetTag) world = this.Set (nameof this.ToggledImage) value world
        member this.ToggledImage = lens (nameof this.ToggledImage) this this.GetToggledImage this.SetToggledImage
        member this.GetToggleSoundOpt world : Sound AssetTag option = this.Get (nameof this.ToggleSoundOpt) world
        member this.SetToggleSoundOpt (value : Sound AssetTag option) world = this.Set (nameof this.ToggleSoundOpt) value world
        member this.ToggleSoundOpt = lens (nameof this.ToggleSoundOpt) this this.GetToggleSoundOpt this.SetToggleSoundOpt
        member this.GetToggleSoundVolume world : single = this.Get (nameof this.ToggleSoundVolume) world
        member this.SetToggleSoundVolume (value : single) world = this.Set (nameof this.ToggleSoundVolume) value world
        member this.ToggleSoundVolume = lens (nameof this.ToggleSoundVolume) this this.GetToggleSoundVolume this.SetToggleSoundVolume
        member this.ToggleEvent = Events.ToggleEvent --> this
        member this.ToggledEvent = Events.ToggledEvent --> this
        member this.UntoggledEvent = Events.UntoggledEvent --> this

/// Augments an entity with toggle button behavior.
type ToggleButtonFacet () =
    inherit Facet (false)
    
    static let handleMouseLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled then
                    entity.SetPushed true world
                    Resolve
                else Resolve
            else Cascade
        else Cascade

    static let handleMouseLeftUp (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let wasPushed = entity.GetPushed world
        if wasPushed then entity.SetPushed false world
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled && wasPushed then
                    entity.SetToggled (not (entity.GetToggled world)) world
                    let toggled = entity.GetToggled world
                    let eventAddress = if toggled then entity.ToggledEvent else entity.UntoggledEvent
                    let eventTrace = EventTrace.debug "ToggleFacet" "handleMouseLeftUp" "" EventTrace.empty
                    World.publishPlus () eventAddress eventTrace entity true false world
                    let eventTrace = EventTrace.debug "ToggleFacet" "handleMouseLeftUp" "Toggle" EventTrace.empty
                    World.publishPlus toggled entity.ToggleEvent eventTrace entity true false world
                    match entity.GetToggleSoundOpt world with
                    | Some toggleSound -> World.playSound 0.0f 0.0f (entity.GetToggleSoundVolume world) toggleSound world
                    | None -> ()
                    Resolve
                else Cascade
            else Cascade
        else Cascade

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.SliceMargin Constants.Gui.SliceMarginDefault
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.Toggled false
         define Entity.ToggledOffset v2Zero
         define Entity.Pushed false
         define Entity.PushedOffset v2Zero
         define Entity.UntoggledImage Assets.Default.ButtonUp
         define Entity.ToggledImage Assets.Default.ButtonDown
         define Entity.ToggleSoundOpt (Some Assets.Default.Sound)
         define Entity.ToggleSoundVolume Constants.Audio.SoundVolumeDefault]

    override this.Register (entity, world) =
        World.sense (nameof handleMouseLeftDown) Nu.Game.Handle.MouseLeftDownEvent entity (nameof ToggleButtonFacet) world
        World.sense (nameof handleMouseLeftUp) Nu.Game.Handle.MouseLeftUpEvent entity (nameof ToggleButtonFacet) world

    override this.Update (entity, world) =
        let textOffset =
            if entity.GetPushed world then entity.GetPushedOffset world
            elif entity.GetToggled world then entity.GetToggledOffset world
            else v2Zero
        entity.TrySet (nameof Entity.TextOffset) textOffset world |> ignore

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let pipelineName = entity.GetPipelineName world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let sliceMargin = entity.GetSliceMargin world
        let spriteImage =
            if entity.GetToggled world || entity.GetPushed world
            then entity.GetToggledImage world
            else entity.GetUntoggledImage world
        let color = if transform.Enabled then Color.One else entity.GetColorDisabled world
        World.renderGuiSpriteSliced transform.Absolute transform.Perimeter sliceMargin spriteImage pipelineName transform.Offset transform.Elevation color userDefinedSettings world

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetTextureSizeF (entity.GetUntoggledImage world) with
        | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
        | ValueNone -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module RadioButtonFacetExtensions =
    type Entity with
        member this.GetDialed world : bool = this.Get (nameof this.Dialed) world
        member this.SetDialed (value : bool) world = this.Set (nameof this.Dialed) value world
        member this.Dialed = lens (nameof this.Dialed) this this.GetDialed this.SetDialed
        member this.GetDialedOffset world : Vector2 = this.Get (nameof this.DialedOffset) world
        member this.SetDialedOffset (value : Vector2) world = this.Set (nameof this.DialedOffset) value world
        member this.DialedOffset = lens (nameof this.DialedOffset) this this.GetDialedOffset this.SetDialedOffset
        member this.GetUndialedImage world : Image AssetTag = this.Get (nameof this.UndialedImage) world
        member this.SetUndialedImage (value : Image AssetTag) world = this.Set (nameof this.UndialedImage) value world
        member this.UndialedImage = lens (nameof this.UndialedImage) this this.GetUndialedImage this.SetUndialedImage
        member this.GetDialedImage world : Image AssetTag = this.Get (nameof this.DialedImage) world
        member this.SetDialedImage (value : Image AssetTag) world = this.Set (nameof this.DialedImage) value world
        member this.DialedImage = lens (nameof this.DialedImage) this this.GetDialedImage this.SetDialedImage
        member this.GetDialSoundOpt world : Sound AssetTag option = this.Get (nameof this.DialSoundOpt) world
        member this.SetDialSoundOpt (value : Sound AssetTag option) world = this.Set (nameof this.DialSoundOpt) value world
        member this.DialSoundOpt = lens (nameof this.DialSoundOpt) this this.GetDialSoundOpt this.SetDialSoundOpt
        member this.GetDialSoundVolume world : single = this.Get (nameof this.DialSoundVolume) world
        member this.SetDialSoundVolume (value : single) world = this.Set (nameof this.DialSoundVolume) value world
        member this.DialSoundVolume = lens (nameof this.DialSoundVolume) this this.GetDialSoundVolume this.SetDialSoundVolume
        member this.DialEvent = Events.DialEvent --> this
        member this.DialedEvent = Events.DialedEvent --> this
        member this.UndialedEvent = Events.UndialedEvent --> this

/// Augments an entity with radio button behavior.
type RadioButtonFacet () =
    inherit Facet (false)

    static let handleMouseLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled then
                    entity.SetPushed true world
                    Resolve
                else Resolve
            else Cascade
        else Cascade

    static let handleMouseLeftUp (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let wasPushed = entity.GetPushed world
        if wasPushed then entity.SetPushed false world
        let wasDialed = entity.GetDialed world
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled && wasPushed && not wasDialed then
                    entity.SetDialed true world
                    let dialed = entity.GetDialed world
                    let eventAddress = if dialed then entity.DialedEvent else entity.UndialedEvent
                    let eventTrace = EventTrace.debug "RadioButtonFacet" "handleMouseLeftUp" "" EventTrace.empty
                    World.publishPlus () eventAddress eventTrace entity true false world
                    let eventTrace = EventTrace.debug "RadioButtonFacet" "handleMouseLeftUp" "Dial" EventTrace.empty
                    World.publishPlus dialed entity.DialEvent eventTrace entity true false world
                    match entity.GetDialSoundOpt world with
                    | Some dialSound -> World.playSound 0.0f 0.0f (entity.GetDialSoundVolume world) dialSound world
                    | None -> ()
                    Resolve
                else Cascade
            else Cascade
        else Cascade

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.SliceMargin Constants.Gui.SliceMarginDefault
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.Dialed false
         define Entity.DialedOffset v2Zero
         define Entity.Pushed false
         define Entity.PushedOffset v2Zero
         define Entity.UndialedImage Assets.Default.ButtonUp
         define Entity.DialedImage Assets.Default.ButtonDown
         define Entity.DialSoundOpt (Some Assets.Default.Sound)
         define Entity.DialSoundVolume Constants.Audio.SoundVolumeDefault]

    override this.Register (entity, world) =
        World.sense (nameof handleMouseLeftDown) Nu.Game.Handle.MouseLeftDownEvent entity (nameof RadioButtonFacet) world
        World.sense (nameof handleMouseLeftUp) Nu.Game.Handle.MouseLeftUpEvent entity (nameof RadioButtonFacet) world

    override this.Update (entity, world) =
        let textOffset =
            if entity.GetPushed world then entity.GetPushedOffset world
            elif entity.GetDialed world then entity.GetDialedOffset world
            else v2Zero
        entity.TrySet (nameof Entity.TextOffset) textOffset world |> ignore

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let pipelineName = entity.GetPipelineName world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let sliceMargin = entity.GetSliceMargin world
        let spriteImage =
            if entity.GetDialed world || entity.GetPushed world
            then entity.GetDialedImage world
            else entity.GetUndialedImage world
        let color = if transform.Enabled then Color.One else entity.GetColorDisabled world
        World.renderGuiSpriteSliced transform.Absolute transform.Perimeter sliceMargin spriteImage pipelineName transform.Offset transform.Elevation color userDefinedSettings world

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetTextureSizeF (entity.GetUndialedImage world) with
        | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
        | ValueNone -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module FillBarFacetExtensions =
    type Entity with
        member this.GetFill world : single = this.Get (nameof this.Fill) world
        member this.SetFill (value : single) world = this.Set (nameof this.Fill) value world
        member this.Fill = lens (nameof this.Fill) this this.GetFill this.SetFill
        member this.GetFillInset world : single = this.Get (nameof this.FillInset) world
        member this.SetFillInset (value : single) world = this.Set (nameof this.FillInset) value world
        member this.FillInset = lens (nameof this.FillInset) this this.GetFillInset this.SetFillInset
        member this.GetFillDirection world : FillDirection = this.Get (nameof this.FillDirection) world
        member this.SetFillDirection (value : FillDirection) world = this.Set (nameof this.FillDirection) value world
        member this.FillDirection = lens (nameof this.FillDirection) this this.GetFillDirection this.SetFillDirection
        member this.GetFillColor world : Color = this.Get (nameof this.FillColor) world
        member this.SetFillColor (value : Color) world = this.Set (nameof this.FillColor) value world
        member this.FillColor = lens (nameof this.FillColor) this this.GetFillColor this.SetFillColor
        member this.GetFillImage world : Image AssetTag = this.Get (nameof this.FillImage) world
        member this.SetFillImage (value : Image AssetTag) world = this.Set (nameof this.FillImage) value world
        member this.FillImage = lens (nameof this.FillImage) this this.GetFillImage this.SetFillImage
        member this.GetBorderColor world : Color = this.Get (nameof this.BorderColor) world
        member this.SetBorderColor (value : Color) world = this.Set (nameof this.BorderColor) value world
        member this.BorderColor = lens (nameof this.BorderColor) this this.GetBorderColor this.SetBorderColor
        member this.GetBorderImage world : Image AssetTag = this.Get (nameof this.BorderImage) world
        member this.SetBorderImage (value : Image AssetTag) world = this.Set (nameof this.BorderImage) value world
        member this.BorderImage = lens (nameof this.BorderImage) this this.GetBorderImage this.SetBorderImage

/// Augments an entity with fill bar behavior.
type FillBarFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.SliceMargin Constants.Gui.SliceMarginDefault
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.Fill 0.0f
         define Entity.FillInset 0.0f
         define Entity.FillDirection FillFromLeft
         define Entity.FillColor Color.Red
         define Entity.FillImage Assets.Default.White
         define Entity.BorderColor Color.White
         define Entity.BorderImage Assets.Default.Border]

    override this.Render (_, entity, world) =

        // border sprite
        let mutable transform = entity.GetTransform world
        let pipelineName = entity.GetPipelineName world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let sliceMargin = entity.GetSliceMargin world
        let elevation = transform.Elevation + 0.5f
        let color = if transform.Enabled then Color.White else entity.GetColorDisabled world
        let borderImageColor = entity.GetBorderColor world * color
        let borderImage = entity.GetBorderImage world
        World.renderGuiSpriteSliced transform.Absolute transform.Perimeter sliceMargin borderImage pipelineName transform.Offset elevation borderImageColor userDefinedSettings world

        // fill sprite
        let perimeter = transform.Perimeter.Absolute // absolute to support mirroring
        let fillInset = perimeter.Size.X * entity.GetFillInset world * 0.5f
        let fill = entity.GetFill world |> min 1.0f |> max 0.0f
        let innerMin = v3 (perimeter.Min.X + fillInset) (perimeter.Min.Y + fillInset) perimeter.Center.Z
        let innerSize = v3 (perimeter.Size.X - fillInset * 2.0f) (perimeter.Size.Y - fillInset * 2.0f) 0.0f
        let fillPerimeter =
            match entity.GetFillDirection world with
            | FillFromLeft ->
                box3 innerMin (v3 (innerSize.X * fill) innerSize.Y 0.0f)
            | FillFromRight ->
                let fillWidth = innerSize.X * fill
                box3 (innerMin + v3 (innerSize.X - fillWidth) 0.0f 0.0f) (v3 fillWidth innerSize.Y 0.0f)
            | FillFromBottom ->
                box3 innerMin (v3 innerSize.X (innerSize.Y * fill) 0.0f)
            | FillFromTop ->
                let fillHeight = innerSize.Y * fill
                box3 (innerMin + v3 0.0f (innerSize.Y - fillHeight) 0.0f) (v3 innerSize.X fillHeight 0.0f)
        let fillImageColor = entity.GetFillColor world * color
        let fillImage = entity.GetFillImage world
        World.renderGuiSpriteSliced transform.Absolute fillPerimeter sliceMargin fillImage pipelineName transform.Offset transform.Elevation fillImageColor userDefinedSettings world

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetTextureSizeF (entity.GetBorderImage world) with
        | ValueSome size -> AttributesInferred.important (size.WithZ 0.0f) v3Zero
        | ValueNone -> AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module FeelerFacetExtensions =
    type Entity with
        member this.GetTouched world : bool = this.Get (nameof this.Touched) world
        member this.SetTouched (value : bool) world = this.Set (nameof this.Touched) value world
        member this.Touched = lens (nameof this.Touched) this this.GetTouched this.SetTouched
        member this.TouchEvent = Events.TouchEvent --> this
        member this.TouchingEvent = Events.TouchingEvent --> this
        member this.UntouchEvent = Events.UntouchEvent --> this

/// Augments an entity with feeler behavior, acting as little invisible pane that produces touch events in response
/// to left mouse input.
type FeelerFacet () =
    inherit Facet (false)

    static let handleMouseLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let data = evt.Data : MouseButtonData
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled then
                    entity.SetTouched true world
                    let eventTrace = EventTrace.debug "FeelerFacet" "handleMouseLeftDown" "" EventTrace.empty
                    World.publishPlus data.Position entity.TouchEvent eventTrace entity true false world
                    Resolve
                else Resolve
            else Cascade
        else Cascade

    static let handleMouseLeftUp (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let data = evt.Data : MouseButtonData
        let wasTouched = entity.GetTouched world
        entity.SetTouched false world
        if entity.GetVisible world then
            if entity.GetEnabled world && wasTouched then
                let eventTrace = EventTrace.debug "FeelerFacet" "handleMouseLeftDown" "" EventTrace.empty
                World.publishPlus data.Position entity.UntouchEvent eventTrace entity true false world
                Resolve
            else Cascade
        else Cascade

    static let handleIncoming (evt : Event<unit, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if  World.isMouseButtonDown MouseLeft world &&
            entity.GetVisible world &&
            entity.GetEnabled world then
            let mousePosition = World.getMousePosition world
            entity.SetTouched true world
            let eventTrace = EventTrace.debug "FeelerFacet" "handleIncoming" "" EventTrace.empty
            World.publishPlus mousePosition entity.TouchEvent eventTrace entity true false world
            Resolve
        else Cascade

    static let handleOutgoing (evt : Event<unit, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        entity.SetTouched false world
        Cascade

    static member Properties =
        [define Entity.Touched false]

    override this.Register (entity, world) =
        World.sense (nameof handleMouseLeftDown) Nu.Game.Handle.MouseLeftDownEvent entity (nameof FeelerFacet) world
        World.sense (nameof handleMouseLeftUp) Nu.Game.Handle.MouseLeftUpEvent entity (nameof FeelerFacet) world
        World.sense (nameof handleIncoming) entity.Screen.IncomingFinishEvent entity (nameof FeelerFacet) world
        World.sense (nameof handleOutgoing) entity.Screen.OutgoingStartEvent entity (nameof FeelerFacet) world

    override this.Update (entity, world) =
        if entity.GetEnabled world then
            if entity.GetTouched world then
                let mousePosition = World.getMousePosition world
                let eventTrace = EventTrace.debug "FeelerFacet" "Update" "" EventTrace.empty
                World.publishPlus mousePosition entity.TouchingEvent eventTrace entity true false world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module TextBoxFacetExtensions =
    type Entity with
        member this.GetTextCapacity world : int = this.Get (nameof this.TextCapacity) world
        member this.SetTextCapacity (value : int) world = this.Set (nameof this.TextCapacity) value world
        member this.TextCapacity = lens (nameof this.TextCapacity) this this.GetTextCapacity this.SetTextCapacity
        member this.GetFocused world : bool = this.Get (nameof this.Focused) world
        member this.SetFocused (value : bool) world = this.Set (nameof this.Focused) value world
        member this.Focused = lens (nameof this.Focused) this this.GetFocused this.SetFocused
        member this.GetCaret world : int = this.Get (nameof this.Caret) world
        member this.SetCaret (value : int) world = this.Set (nameof this.Caret) value world
        member this.Caret = lens (nameof this.Caret) this this.GetCaret this.SetCaret
        member this.TextEditEvent = Events.TextEditEvent --> this
        member this.FocusEvent = Events.FocusEvent --> this

/// Augments an entity with text box behavior.
type TextBoxFacet () =
    inherit Facet (false)

    static let handleMouseLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if world.TimeAdvancing && entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then
                if transform.Enabled && not (entity.GetFocused world) then
                    let eventTrace = EventTrace.debug "TextBoxFacet" "handleMouseLeftDown" "" EventTrace.empty
                    World.publishPlus () entity.FocusEvent eventTrace entity true false world
                    Resolve
                else Resolve
            else Cascade
        else Cascade

    static let handleKeyboardKeyChange (evt : Event<KeyboardKeyData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let data = evt.Data : KeyboardKeyData
        let caret = entity.GetCaret world
        let text = entity.GetText world
        if  world.TimeAdvancing &&
            entity.GetVisible world &&
            entity.GetEnabled world &&
            entity.GetFocused world &&
            text.Length < entity.GetTextCapacity world then
            if data.Down then
                if data.KeyboardKey = KeyboardKey.Left then 
                    if caret > 0 then
                        let caret = dec caret
                        entity.SetCaret caret world
                        let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                        World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
                elif data.KeyboardKey = KeyboardKey.Right then
                    if caret < text.Length then
                        let caret = inc caret
                        let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                        World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
                elif data.KeyboardKey = KeyboardKey.Home || data.KeyboardKey = KeyboardKey.Up then
                    let caret = 0
                    entity.SetCaret caret world
                    let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                    World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
                elif data.KeyboardKey = KeyboardKey.End || data.KeyboardKey = KeyboardKey.Down then
                    let caret = text.Length
                    entity.SetCaret caret world
                    let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                    World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
                elif data.KeyboardKey = KeyboardKey.Backspace then
                    if caret > 0 && text.Length > 0 then
                        let text = String.take (dec caret) text + String.skip caret text
                        let caret = dec caret
                        entity.SetText text world
                        entity.SetCaret caret world
                        let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                        World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
                elif data.KeyboardKey = KeyboardKey.Delete then
                    let text = entity.GetText world
                    if caret >= 0 && caret < text.Length then
                        let text = String.take caret text + String.skip (inc caret) text
                        entity.SetText text world
                        let eventTrace = EventTrace.debug "TextBoxFacet" "handleKeyboardKeyChange" "" EventTrace.empty
                        World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
            Resolve
        else Cascade

    static let handleTextInput (evt : Event<TextInputData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let caret = entity.GetCaret world
        let text = entity.GetText world
        if  world.TimeAdvancing &&
            entity.GetVisible world &&
            entity.GetEnabled world &&
            entity.GetFocused world &&
            text.Length < entity.GetTextCapacity world then
            let text =
                if caret < 0 || caret >= text.Length
                then text + string evt.Data.TextInput
                else String.take caret text + string evt.Data.TextInput + String.skip caret text
            let caret = inc caret
            entity.SetText text world
            if caret >= 0 then entity.SetCaret caret world
            let eventTrace = EventTrace.debug "TextBoxFacet" "handleTextInput" "" EventTrace.empty
            World.publishPlus { Text = text; Caret = caret } entity.TextEditEvent eventTrace entity true false world
            Resolve
        else Cascade

    static member Properties =
        [define Entity.Text ""
         define Entity.Font Assets.Default.Font
         define Entity.FontSizing None
         define Entity.FontStyling Set.empty
         define Entity.TextMargin (v2 2.0f 0.0f)
         define Entity.TextColor Color.White
         define Entity.TextColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.TextOffset v2Zero
         define Entity.TextShift Constants.Gui.TextShiftDefault
         define Entity.TextCapacity 14
         define Entity.Focused false
         nonPersistent Entity.Caret 0]

    override this.Register (entity, world) =
        World.sense (nameof handleMouseLeftDown) Game.MouseLeftDownEvent entity (nameof TextBoxFacet) world
        World.sense (nameof handleKeyboardKeyChange) Game.KeyboardKeyChangeEvent entity (nameof TextBoxFacet) world
        World.sense (nameof handleTextInput) Game.TextInputEvent entity (nameof TextBoxFacet) world
        entity.SetCaret (entity.GetText world).Length world

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let enabled = transform.Enabled
        let absolute = transform.Absolute
        let perimeter = transform.Perimeter
        let offset = (entity.GetTextOffset world).V3
        let elevation = transform.Elevation
        let shift = entity.GetTextShift world
        let clipOpt = ValueSome transform.Bounds2d.Box2
        let pipelineName = entity.GetTextPipelineName world
        let text = entity.GetText world
        let margin = (entity.GetTextMargin world).V3
        let font = entity.GetFont world
        let fontSizing = entity.GetFontSizing world
        let fontStyling = entity.GetFontStyling world
        let color = if enabled then entity.GetTextColor world else entity.GetTextColorDisabled world
        let justification = Justified (JustifyLeft, JustifyMiddle)
        let focused = entity.GetFocused world
        let caretOpt = if enabled && focused then Some (entity.GetCaret world) else None
        let userDefinedSettings = entity.GetTextUserDefinedSettings world
        World.renderGuiText
            absolute perimeter offset elevation shift clipOpt pipelineName text margin
            font fontSizing fontStyling color justification 1.0f caretOpt userDefinedSettings world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.EntityGuiSizeDefault v3Zero

[<AutoOpen>]
module EffectFacetExtensions =
    type Entity with
        member this.GetRunMode world : RunMode = this.Get (nameof this.RunMode) world
        member this.SetRunMode (value : RunMode) world = this.Set (nameof this.RunMode) value world
        member this.RunMode = lens (nameof this.RunMode) this this.GetRunMode this.SetRunMode
        member this.GetEffectSymbolOpt world : Symbol AssetTag option = this.Get (nameof this.EffectSymbolOpt) world
        member this.SetEffectSymbolOpt (value : Symbol AssetTag option) world = this.Set (nameof this.EffectSymbolOpt) value world
        member this.EffectSymbolOpt = lens (nameof this.EffectSymbolOpt) this this.GetEffectSymbolOpt this.SetEffectSymbolOpt
        member this.GetEffectTime world : GameTime = this.Get (nameof this.EffectTime) world
        member this.SetEffectTime (value : GameTime) world = this.Set (nameof this.EffectTime) value world
        member this.EffectTime = lens (nameof this.EffectTime) this this.GetEffectTime this.SetEffectTime
        member this.GetEffectDefinitions world : Effects.Definitions = this.Get (nameof this.EffectDefinitions) world
        member this.SetEffectDefinitions (value : Effects.Definitions) world = this.Set (nameof this.EffectDefinitions) value world
        member this.EffectDefinitions = lens (nameof this.EffectDefinitions) this this.GetEffectDefinitions this.SetEffectDefinitions
        member this.GetEffectDescriptor world : Effects.EffectDescriptor = this.Get (nameof this.EffectDescriptor) world
        /// When RunMode is set to RunEarly, call this AFTER setting the rest of the entity's properties. This
        /// is because setting the effect descriptor in RunEarly mode will immediately run the first frame of the
        /// effect due to a semantic limitation in Nu.
        member this.SetEffectDescriptor (value : Effects.EffectDescriptor) world = this.Set (nameof this.EffectDescriptor) value world
        member this.EffectDescriptor = lens (nameof this.EffectDescriptor) this this.GetEffectDescriptor this.SetEffectDescriptor
        member this.GetEffectOffset world : Vector3 = this.Get (nameof this.EffectOffset) world
        member this.SetEffectOffset (value : Vector3) world = this.Set (nameof this.EffectOffset) value world
        member this.EffectOffset = lens (nameof this.EffectOffset) this this.GetEffectOffset this.SetEffectOffset
        member this.GetEffectCastShadow world : bool = this.Get (nameof this.EffectCastShadow) world
        member this.SetEffectCastShadow (value : bool) world = this.Set (nameof this.EffectCastShadow) value world
        member this.EffectCastShadow = lens (nameof this.EffectCastShadow) this this.GetEffectCastShadow this.SetEffectCastShadow
        member this.GetEffectClipOpt world : Box2 option = this.Get (nameof this.EffectClipOpt) world
        member this.SetEffectClipOpt (value : Box2 option) world = this.Set (nameof this.EffectClipOpt) value world
        member this.EffectClipOpt = lens (nameof this.EffectClipOpt) this this.GetEffectClipOpt this.SetEffectClipOpt
        member this.GetEffectShadowOffset world : single = this.Get (nameof this.EffectShadowOffset) world
        member this.SetEffectShadowOffset (value : single) world = this.Set (nameof this.EffectShadowOffset) value world
        member this.EffectShadowOffset = lens (nameof this.EffectShadowOffset) this this.GetEffectShadowOffset this.SetEffectShadowOffset
        member this.GetEffectRenderType world : RenderType = this.Get (nameof this.EffectRenderType) world
        member this.SetEffectRenderType (value : RenderType) world = this.Set (nameof this.EffectRenderType) value world
        member this.EffectRenderType = lens (nameof this.EffectRenderType) this this.GetEffectRenderType this.SetEffectRenderType
        member this.GetEffectHistoryMax world : GameTime = this.Get (nameof this.EffectHistoryMax) world
        member this.SetEffectHistoryMax (value : GameTime) world = this.Set (nameof this.EffectHistoryMax) value world
        member this.EffectHistoryMax = lens (nameof this.EffectHistoryMax) this this.GetEffectHistoryMax this.SetEffectHistoryMax
        member this.GetEffectHistory world : Effects.Slice Deque = this.Get (nameof this.EffectHistory) world
        member this.EffectHistory = lensReadOnly (nameof this.EffectHistory) this this.GetEffectHistory
        member this.GetEffectTagTokens world : Map<string, Effects.Slice> = this.Get (nameof this.EffectTagTokens) world
        member this.SetEffectTagTokens (value : Map<string, Effects.Slice>) world = this.Set (nameof this.EffectTagTokens) value world
        member this.EffectTagTokens = lens (nameof this.EffectTagTokens) this this.GetEffectTagTokens this.SetEffectTagTokens
        member this.GetEffectDataToken world : DataToken = this.Get (nameof this.EffectDataToken) world
        member this.SetEffectDataToken (value : DataToken) world = this.Set (nameof this.EffectDataToken) value world
        member this.EffectDataToken = lens (nameof this.EffectDataToken) this this.GetEffectDataToken this.SetEffectDataToken

        /// Get the time that passes on the entity's effect time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetEffectDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with an effect.
type EffectFacet () =
    inherit Facet (false)

    static let setEffect effectSymbolOpt (entity : Entity) world =
        match effectSymbolOpt with
        | Some effectSymbol ->
            let symbolLoadMetadata = { ImplicitDelimiters = false; StripCsvHeader = false }
            match World.assetTagToValueOpt<Effects.EffectDescriptor> effectSymbol symbolLoadMetadata world with
            | Some effect -> entity.SetEffectDescriptor effect world
            | None -> ()
        | None -> ()

    static let run (entity : Entity) world =

        // make effect
        let effect =
            Effect.makePlus
                (entity.GetEffectOffset world)
                (entity.GetTransform world)
                (entity.GetEffectClipOpt world)
                (entity.GetEffectShadowOffset world)
                (entity.GetEffectRenderType world)
                (entity.GetParticleSystem world)
                (entity.GetEffectHistoryMax world)
                (entity.GetEffectHistory world)
                (entity.GetEffectDefinitions world)
                (entity.GetEffectDescriptor world)

        // run effect, optionally destroying upon exhaustion
        let (alive, effect, dataToken) = Effect.run (entity.GetEffectDelta world) (entity.GetEffectTime world) effect world
        entity.SetParticleSystem effect.ParticleSystem world
        entity.SetEffectTagTokens effect.TagTokens world
        entity.SetEffectDataToken dataToken world
        if not alive && entity.GetSelfDestruct world then
            World.destroyEntity entity world

    static let handleEffectDescriptorChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if entity.GetEnabled world then
            match entity.GetRunMode world with
            | RunEarly -> run entity world
            | _ -> ()
        Cascade

    static let handleEffectsChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        setEffect (entity.GetEffectSymbolOpt world) entity world
        Cascade

    static let handleAssetsReload (evt : Event<unit, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        setEffect (entity.GetEffectSymbolOpt world) entity world
        Cascade

    static member Properties =
        [define Entity.ParticleSystem Particles.ParticleSystem.empty
         define Entity.SelfDestruct false
         define Entity.RunMode RunLate
         define Entity.EffectSymbolOpt None
         define Entity.EffectTime GameTime.zero
         define Entity.EffectDefinitions Map.empty
         define Entity.EffectDescriptor Effects.EffectDescriptor.empty
         define Entity.EffectOffset v3Zero
         define Entity.EffectCastShadow true
         define Entity.EffectClipOpt None
         define Entity.EffectShadowOffset Constants.Engine.ParticleShadowOffsetDefault
         define Entity.EffectRenderType (ForwardRenderType (0.0f, 0.0f))
         define Entity.EffectHistoryMax (GameTime.ofSeconds Constants.Effects.EffectHistoryMaxSecondsDefault)
         variable Entity.EffectHistory (fun _ -> Deque<Effects.Slice> ())
         nonPersistent Entity.EffectTagTokens Map.empty
         nonPersistent Entity.EffectDataToken DataToken.empty]

    override this.Register (entity, world) =
        World.sense (nameof handleEffectDescriptorChange) entity.EffectDescriptor.ChangeEvent entity (nameof EffectFacet) world
        World.sense (nameof handleEffectsChange) entity.EffectSymbolOpt.ChangeEvent entity (nameof EffectFacet) world
        World.sense (nameof handleAssetsReload) Nu.Game.Handle.AssetsReloadEvent entity (nameof EffectFacet) world

    override this.PreUpdate (entity, world) =
        entity.SetEffectTime (entity.GetEffectTime world + entity.GetEffectDelta world) world
        if entity.GetEnabled world then
            match entity.GetRunMode world with
            | RunEarly -> run entity world
            | _ -> ()

    override this.PostUpdate (entity, world) =
        if entity.GetEnabled world then
            match entity.GetRunMode world with
            | RunLate -> run entity world
            | _ -> ()

    override this.Render (renderPass, entity, world) =

        // ensure rendering is applicable for this pass
        let castShadow = entity.GetEffectCastShadow world
        let shadowObstructs = castShadow && entity.GetShadowObstructs world
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then

            // render effect data token
            let effectTime = entity.GetEffectTime world
            let dataToken = entity.GetEffectDataToken world
            World.renderDataToken renderPass (entity.GetBounds world) dataToken world

            // render particles
            let presence = entity.GetPresence world
            let particleSystem = entity.GetParticleSystem world
            let descriptors = ParticleSystem.toParticlesDescriptors effectTime particleSystem
            for descriptor in descriptors do
                match descriptor with
                | SpriteParticlesDescriptor descriptor ->
                    let message =
                        { Elevation = descriptor.Elevation
                          Horizon = descriptor.Horizon
                          AssetTag = descriptor.Image
                          RenderOperation2d = RenderSpriteParticles descriptor }
                    World.enqueueLayeredOperation2d message world
                | BillboardParticlesDescriptor descriptor ->
                    let message =
                        RenderBillboardParticles
                            { CastShadow = castShadow
                              Presence = presence
                              Material = descriptor.Material
                              MaterialProperties = descriptor.MaterialProperties
                              ShadowOffset = descriptor.ShadowOffset
                              Particles = descriptor.Particles
                              RenderType = descriptor.RenderType
                              RenderPass = renderPass }
                    World.enqueueRenderMessage3d message world

    override this.RayCast (ray, entity, world) =
        let intersectionOpt = ray.Intersects (entity.GetBounds world)
        [|Intersection.ofNullable intersectionOpt|]

[<AutoOpen>]
module RigidBodyFacetExtensions =
    type Entity with
        member this.GetBodyEnabled world : bool = this.Get (nameof this.BodyEnabled) world
        member this.SetBodyEnabled (value : bool) world = this.Set (nameof this.BodyEnabled) value world
        member this.BodyEnabled = lens (nameof this.BodyEnabled) this this.GetBodyEnabled this.SetBodyEnabled
        member this.GetBodyFrozen world : bool = this.Get (nameof this.BodyFrozen) world
        member this.SetBodyFrozen (value : bool) world = this.Set (nameof this.BodyFrozen) value world
        member this.BodyFrozen = lens (nameof this.BodyFrozen) this this.GetBodyFrozen this.SetBodyFrozen
        member this.GetBodyType world : BodyType = this.Get (nameof this.BodyType) world
        member this.SetBodyType (value : BodyType) world = this.Set (nameof this.BodyType) value world
        member this.BodyType = lens (nameof this.BodyType) this this.GetBodyType this.SetBodyType
        member this.GetBodyShape world : BodyShape = this.Get (nameof this.BodyShape) world
        member this.SetBodyShape (value : BodyShape) world = this.Set (nameof this.BodyShape) value world
        member this.BodyShape = lens (nameof this.BodyShape) this this.GetBodyShape this.SetBodyShape
        member this.GetSleepingAllowed world : bool = this.Get (nameof this.SleepingAllowed) world
        member this.SetSleepingAllowed (value : bool) world = this.Set (nameof this.SleepingAllowed) value world
        member this.SleepingAllowed = lens (nameof this.SleepingAllowed) this this.GetSleepingAllowed this.SetSleepingAllowed
        member this.GetFriction world : single = this.Get (nameof this.Friction) world
        member this.SetFriction (value : single) world = this.Set (nameof this.Friction) value world
        member this.Friction = lens (nameof this.Friction) this this.GetFriction this.SetFriction
        member this.GetRestitution world : single = this.Get (nameof this.Restitution) world
        member this.SetRestitution (value : single) world = this.Set (nameof this.Restitution) value world
        member this.Restitution = lens (nameof this.Restitution) this this.GetRestitution this.SetRestitution
        member this.GetLinearVelocity world : Vector3 = this.Get (nameof this.LinearVelocity) world
        member this.SetLinearVelocity (value : Vector3) world = this.Set (nameof this.LinearVelocity) value world
        member this.LinearVelocity = lens (nameof this.LinearVelocity) this this.GetLinearVelocity this.SetLinearVelocity
        member this.GetLinearDamping world : single = this.Get (nameof this.LinearDamping) world
        member this.SetLinearDamping (value : single) world = this.Set (nameof this.LinearDamping) value world
        member this.LinearDamping = lens (nameof this.LinearDamping) this this.GetLinearDamping this.SetLinearDamping
        member this.GetAngularVelocity world : Vector3 = this.Get (nameof this.AngularVelocity) world
        member this.SetAngularVelocity (value : Vector3) world = this.Set (nameof this.AngularVelocity) value world
        member this.AngularVelocity = lens (nameof this.AngularVelocity) this this.GetAngularVelocity this.SetAngularVelocity
        member this.GetAngularDamping world : single = this.Get (nameof this.AngularDamping) world
        member this.SetAngularDamping (value : single) world = this.Set (nameof this.AngularDamping) value world
        member this.AngularDamping = lens (nameof this.AngularDamping) this this.GetAngularDamping this.SetAngularDamping
        member this.GetAngularFactor world : Vector3 = this.Get (nameof this.AngularFactor) world
        member this.SetAngularFactor (value : Vector3) world = this.Set (nameof this.AngularFactor) value world
        member this.AngularFactor = lens (nameof this.AngularFactor) this this.GetAngularFactor this.SetAngularFactor
        member this.GetKinematicPushLimitOpt world : single option = this.Get (nameof this.KinematicPushLimitOpt) world
        member this.SetKinematicPushLimitOpt (value : single option) world = this.Set (nameof this.KinematicPushLimitOpt) value world
        member this.KinematicPushLimitOpt = lens (nameof this.KinematicPushLimitOpt) this this.GetKinematicPushLimitOpt this.SetKinematicPushLimitOpt
        member this.GetSubstance world : Substance = this.Get (nameof this.Substance) world
        member this.SetSubstance (value : Substance) world = this.Set (nameof this.Substance) value world
        member this.Substance = lens (nameof this.Substance) this this.GetSubstance this.SetSubstance
        member this.GetGravity world : Gravity = this.Get (nameof this.Gravity) world
        member this.SetGravity (value : Gravity) world = this.Set (nameof this.Gravity) value world
        member this.Gravity = lens (nameof this.Gravity) this this.GetGravity this.SetGravity
        member this.GetCharacterProperties world : CharacterProperties = this.Get (nameof this.CharacterProperties) world
        member this.SetCharacterProperties (value : CharacterProperties) world = this.Set (nameof this.CharacterProperties) value world
        member this.CharacterProperties = lens (nameof this.CharacterProperties) this this.GetCharacterProperties this.SetCharacterProperties
        member this.GetVehicleProperties world : VehicleProperties = this.Get (nameof this.VehicleProperties) world
        member this.SetVehicleProperties (value : VehicleProperties) world = this.Set (nameof this.VehicleProperties) value world
        member this.VehicleProperties = lens (nameof this.VehicleProperties) this this.GetVehicleProperties this.SetVehicleProperties
        member this.GetCollisionDetection world : CollisionDetection = this.Get (nameof this.CollisionDetection) world
        member this.SetCollisionDetection (value : CollisionDetection) world = this.Set (nameof this.CollisionDetection) value world
        member this.CollisionDetection = lens (nameof this.CollisionDetection) this this.GetCollisionDetection this.SetCollisionDetection
        member this.GetCollisionGroup world : int = this.Get (nameof this.CollisionGroup) world
        member this.SetCollisionGroup (value : int) world = this.Set (nameof this.CollisionGroup) value world
        member this.CollisionGroup = lens (nameof this.CollisionGroup) this this.GetCollisionGroup this.SetCollisionGroup
        member this.GetCollisionCategories world : string = this.Get (nameof this.CollisionCategories) world
        member this.SetCollisionCategories (value : string) world = this.Set (nameof this.CollisionCategories) value world
        member this.CollisionCategories = lens (nameof this.CollisionCategories) this this.GetCollisionCategories this.SetCollisionCategories
        member this.GetCollisionMask world : string = this.Get (nameof this.CollisionMask) world
        member this.SetCollisionMask (value : string) world = this.Set (nameof this.CollisionMask) value world
        member this.CollisionMask = lens (nameof this.CollisionMask) this this.GetCollisionMask this.SetCollisionMask
        member this.GetMotionType world : MotionType = this.Get (nameof this.MotionType) world
        member this.SetMotionType (value : MotionType) world = this.Set (nameof this.MotionType) value world
        member this.MotionType = lens (nameof this.MotionType) this this.GetMotionType this.SetMotionType
        member this.GetSensor world : bool = this.Get (nameof this.Sensor) world
        member this.SetSensor (value : bool) world = this.Set (nameof this.Sensor) value world
        member this.Sensor = lens (nameof this.Sensor) this this.GetSensor this.SetSensor
        member this.GetAwakeTimeStamp world : int64 = this.Get (nameof this.AwakeTimeStamp) world
        member this.SetAwakeTimeStamp (value : int64) world = this.Set (nameof this.AwakeTimeStamp) value world
        member this.AwakeTimeStamp = lens (nameof this.AwakeTimeStamp) this this.GetAwakeTimeStamp this.SetAwakeTimeStamp
        member this.GetAwake world : bool = this.Get (nameof this.Awake) world
        member this.Awake = lensReadOnly (nameof this.Awake) this this.GetAwake
        member this.GetBodyId world : BodyId = this.Get (nameof this.BodyId) world
        member this.BodyId = lensReadOnly (nameof this.BodyId) this this.GetBodyId

/// Augments an entity with a physics-driven rigid body.
/// For two bodies, whether a collision can occur is determined as follows:
/// when no body has BodyType Dynamic/DynamicCharacter/Vehicle: not collide;
/// else when both bodies have CollisionGroup equal and not 0: positive CollisionGroup -> collide, negative CollisionGroup -> not collide;
/// else when CollisionCategories and CollisionMask bit-overlaps for both directions: collide;
/// else: not collide
type RigidBodyFacet () =
    inherit Facet (true)

    static let getBodyShape (entity : Entity) world =
        let scalar = entity.GetScale world * entity.GetSize world
        let bodyShape = entity.GetBodyShape world
        if entity.GetIs2d world
        then World.localizePrimitiveBodyShape scalar bodyShape
        else bodyShape // NOTE: localization does not apply to 3D bodies.

    static let propagatePhysicsCenter (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        if entity.GetMotionType world <> ManualMotion then
            let bodyId = entity.GetBodyId world
            let center = if entity.GetIs2d world then entity.GetPerimeterCenter world else entity.GetPosition world
            World.setBodyCenter center bodyId world
            Cascade
        else Cascade

    static let propagatePhysicsRotation (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        if entity.GetMotionType world <> ManualMotion then
            let bodyId = entity.GetBodyId world
            let rotation = evt.Data.Value :?> Quaternion
            World.setBodyRotation rotation bodyId world
            Cascade
        else Cascade

    static let propagatePhysicsLinearVelocity (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        if entity.GetMotionType world <> ManualMotion then
            let bodyId = entity.GetBodyId world
            let linearVelocity = evt.Data.Value :?> Vector3
            World.setBodyLinearVelocity linearVelocity bodyId world
            Cascade
        else Cascade

    static let propagatePhysicsAngularVelocity (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        if entity.GetMotionType world <> ManualMotion then
            let bodyId = entity.GetBodyId world
            let angularVelocity = evt.Data.Value :?> Vector3
            World.setBodyAngularVelocity angularVelocity bodyId world
            Cascade
        else Cascade

    static let propagatePhysicsAffected (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        if evt.Data.Name = nameof Entity.BodyType && not (evt.Data.Value :?> BodyType).IsStatic then entity.SetStatic false world
        entity.PropagatePhysics world
        Cascade

    static let unsubscribePhysicsPropagation (entity : Entity) world =
        World.unsubscribeFacet5 (nameof propagatePhysicsCenter) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof RigidBodyFacet) world
        World.unsubscribeFacet5 (nameof propagatePhysicsRotation) (entity.ChangeEvent (nameof entity.Rotation)) entity (nameof RigidBodyFacet) world
        World.unsubscribeFacet5 (nameof propagatePhysicsLinearVelocity) (entity.ChangeEvent (nameof entity.LinearVelocity)) entity (nameof RigidBodyFacet) world
        World.unsubscribeFacet5 (nameof propagatePhysicsAngularVelocity) (entity.ChangeEvent (nameof entity.AngularVelocity)) entity (nameof RigidBodyFacet) world
        World.unsubscribeFacet5 (nameof propagatePhysicsAffected) (entity.ChangeEvent "BodyPropertiesAffecting") entity (nameof RigidBodyFacet) world

    static member Properties =
        [define Entity.BodyEnabled true
         define Entity.BodyFrozen false
         define Entity.BodyType Static
         define Entity.BodyShape (BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None })
         define Entity.SleepingAllowed true
         define Entity.Friction Constants.Physics.FrictionDefault
         define Entity.Restitution 0.0f
         define Entity.LinearVelocity v3Zero
         define Entity.LinearDamping 0.0f
         define Entity.AngularVelocity v3Zero
         define Entity.AngularDamping Constants.Physics.AngularDampingDefault
         define Entity.AngularFactor v3One
         define Entity.KinematicPushLimitOpt None
         define Entity.Substance (Mass 1.0f)
         define Entity.Gravity GravityWorld
         define Entity.CharacterProperties (StairSteppingCharacterProperties StairSteppingCharacterProperties.defaultProperties)
         define Entity.VehicleProperties (VehiclePropertiesJolt WheeledVehicleProperties.defaultProperties)
         define Entity.CollisionDetection Discrete
         define Entity.CollisionGroup 0
         define Entity.CollisionCategories "1"
         define Entity.CollisionMask Constants.Physics.CollisionWildcard
         define Entity.MotionType PhysicsMotion
         define Entity.Sensor false
         nonPersistent Entity.AwakeTimeStamp 0L
         computed Entity.Awake (fun (entity : Entity) world -> entity.GetAwakeTimeStamp world = world.UpdateTime) None
         computed Entity.BodyId (fun (entity : Entity) _ -> { BodySource = entity; BodyIndex = Constants.Physics.InternalIndex }) None]

    override this.Register (entity, world) =

        // OPTIMIZATION: using manual unsubscription (in Unregister, which also runs when the facet is removed) in
        // order to use less live objects for subscriptions.
        // OPTIMIZATION: using special BodyPropertiesAffecting change event to reduce subscription count.
        World.subscribeFacetPlus Gen.id64 (nameof propagatePhysicsCenter) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof RigidBodyFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof propagatePhysicsRotation) (entity.ChangeEvent (nameof entity.Rotation)) entity (nameof RigidBodyFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof propagatePhysicsLinearVelocity) (entity.ChangeEvent (nameof entity.LinearVelocity)) entity (nameof RigidBodyFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof propagatePhysicsAngularVelocity) (entity.ChangeEvent (nameof entity.AngularVelocity)) entity (nameof RigidBodyFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof propagatePhysicsAffected) (entity.ChangeEvent "BodyPropertiesAffecting") entity (nameof RigidBodyFacet) world |> ignore
        entity.SetAwakeTimeStamp world.UpdateTime world

    override this.Unregister (entity, world) =
        unsubscribePhysicsPropagation entity world

    override this.RegisterPhysics (entity, world) =
        let frozen = entity.GetBodyFrozen world
        if not frozen then
            let is2d = entity.GetIs2d world
            let bodyId = entity.GetBodyId world
            let mutable transform = entity.GetTransform world
            let vehicleProperties =
                match entity.GetBodyType world with
                | Vehicle ->
                    match entity.GetVehicleProperties world with
                    | VehiclePropertiesAbsent -> if is2d then VehiclePropertiesBox2d else VehiclePropertiesJolt WheeledVehicleProperties.defaultProperties
                    | _ as properties -> properties
                | _ -> VehiclePropertiesAbsent
            let bodyProperties =
                { Enabled = entity.GetBodyEnabled world
                  Center = if entity.GetIs2d world then transform.PerimeterCenter else transform.Position
                  Rotation = transform.Rotation
                  Scale = transform.Scale
                  BodyShape = getBodyShape entity world
                  BodyType = entity.GetBodyType world
                  SleepingAllowed = entity.GetSleepingAllowed world
                  Friction = entity.GetFriction world
                  Restitution = entity.GetRestitution world
                  LinearVelocity = entity.GetLinearVelocity world
                  LinearDamping = entity.GetLinearDamping world
                  AngularVelocity = entity.GetAngularVelocity world
                  AngularDamping = entity.GetAngularDamping world
                  AngularFactor = entity.GetAngularFactor world
                  KinematicPushLimitOpt = entity.GetKinematicPushLimitOpt world
                  Substance = entity.GetSubstance world
                  Gravity = entity.GetGravity world
                  CharacterProperties = entity.GetCharacterProperties world
                  VehicleProperties = vehicleProperties
                  CollisionDetection = entity.GetCollisionDetection world
                  CollisionGroup = entity.GetCollisionGroup world
                  CollisionCategories = Physics.categorizeCollisionMask (entity.GetCollisionCategories world)
                  CollisionMask = Physics.categorizeCollisionMask (entity.GetCollisionMask world)
                  Sensor = entity.GetSensor world
                  BodyIndex = bodyId.BodyIndex }
            if entity.GetIs2d world
            then World.createBody2d bodyId bodyProperties world
            else World.createBody3d bodyId bodyProperties world

    override this.UnregisterPhysics (entity, world) =
        if entity.GetIs2d world
        then World.destroyBody2d (entity.GetBodyId world) world
        else World.destroyBody3d (entity.GetBodyId world) world

    override this.Edit (op, entity, world) =
        match (op, entity.GetBodyType world) with
        | (ViewportOverlay _, Vehicle) ->
            let bodyId = entity.GetBodyId world
            let wheelsCount =
                match entity.GetVehicleProperties world with
                | VehiclePropertiesJolt properties -> properties.VehicleWheels.Length
                | VehiclePropertiesAbsent -> WheeledVehicleProperties.defaultProperties.VehicleWheels.Length
                | VehiclePropertiesBox2d -> 0
            for i in 0 .. dec wheelsCount do
                let wheelModelMatrix = World.getBodyWheelModelMatrix v3Right v3Up i bodyId world
                World.imGuiCircle3d wheelModelMatrix.Translation 5.0f false Color.Yellow world
        | (_, _) -> ()

[<AutoOpen>]
module BodyJointFacetExtensions =
    type Entity with
        member this.GetBodyJoint world : BodyJoint = this.Get (nameof this.BodyJoint) world
        member this.SetBodyJoint (value : BodyJoint) world = this.Set (nameof this.BodyJoint) value world
        member this.BodyJoint = lens (nameof this.BodyJoint) this this.GetBodyJoint this.SetBodyJoint
        member this.GetBodyJointTarget world : Entity Address = this.Get (nameof this.BodyJointTarget) world
        member this.SetBodyJointTarget (value : Entity Address) world = this.Set (nameof this.BodyJointTarget) value world
        member this.BodyJointTarget = lens (nameof this.BodyJointTarget) this this.GetBodyJointTarget this.SetBodyJointTarget
        member this.GetBodyJointTarget2 world : Entity Address = this.Get (nameof this.BodyJointTarget2) world
        member this.SetBodyJointTarget2 (value : Entity Address) world = this.Set (nameof this.BodyJointTarget2) value world
        member this.BodyJointTarget2 = lens (nameof this.BodyJointTarget2) this this.GetBodyJointTarget2 this.SetBodyJointTarget2
        member this.GetBodyJointEnabled world : bool = this.Get (nameof this.BodyJointEnabled) world
        member this.SetBodyJointEnabled (value : bool) world = this.Set (nameof this.BodyJointEnabled) value world
        member this.BodyJointEnabled = lens (nameof this.BodyJointEnabled) this this.GetBodyJointEnabled this.SetBodyJointEnabled
        member this.GetBreakingPointOpt world : single option = this.Get (nameof this.BreakingPointOpt) world
        member this.SetBreakingPointOpt (value : single option) world = this.Set (nameof this.BreakingPointOpt) value world
        member this.BreakingPointOpt = lens (nameof this.BreakingPointOpt) this this.GetBreakingPointOpt this.SetBreakingPointOpt
        member this.GetBroken world : bool = this.Get (nameof this.Broken) world
        member this.SetBroken (value : bool) world = this.Set (nameof this.Broken) value world
        member this.Broken = lens (nameof this.Broken) this this.GetBroken this.SetBroken
        member this.GetCollideConnected world : bool = this.Get (nameof this.CollideConnected) world
        member this.SetCollideConnected (value : bool) world = this.Set (nameof this.CollideConnected) value world
        member this.CollideConnected = lens (nameof this.CollideConnected) this this.GetCollideConnected this.SetCollideConnected
        member this.GetBodyJointId world : BodyJointId = this.Get (nameof this.BodyJointId) world
        member this.BodyJointId = lensReadOnly (nameof this.BodyJointId) this this.GetBodyJointId
        member this.BodyJointBreakEvent = Events.BodyJointBreakEvent --> this

/// Augments an entity with a physics-driven joint.
type BodyJointFacet () =
    inherit Facet (true)

    static let tryGetBodyTargetIds (entity : Entity) world =
        match (tryResolve (entity.GetBodyJointTarget world) entity, tryResolve (entity.GetBodyJointTarget2 world) entity) with
        | (Some target, Some target2) ->
            let targetId = { BodySource = target; BodyIndex = Constants.Physics.InternalIndex }
            let target2Id = { BodySource = target2; BodyIndex = Constants.Physics.InternalIndex }
            Some (targetId, target2Id)
        | _ -> None

    static let handlePropagatePhysics (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.PropagatePhysics world
        Cascade

    static member Properties =
        [define Entity.BodyJoint EmptyJoint
         define Entity.BodyJointTarget Address.parent
         define Entity.BodyJointTarget2 Address.empty
         define Entity.BodyJointEnabled true
         define Entity.BreakingPointOpt None
         define Entity.Broken false
         define Entity.CollideConnected true
         computed Entity.BodyJointId (fun (entity : Entity) _ -> { BodyJointSource = entity; BodyJointIndex = Constants.Physics.InternalIndex }) None]

    override this.Register (entity, world) =
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyJoint)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyJointTarget)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyJointTarget2)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyJointEnabled)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BreakingPointOpt)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Broken)) entity (nameof BodyJointFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollideConnected)) entity (nameof BodyJointFacet) world

    override this.RegisterPhysics (entity, world) =
        match tryGetBodyTargetIds entity world with
        | Some (targetId, target2Id) ->
            let bodyJointProperties =
                { BodyJoint = entity.GetBodyJoint world
                  BodyJointTarget = targetId
                  BodyJointTarget2 = target2Id
                  BodyJointEnabled = entity.GetBodyJointEnabled world
                  BreakingPointOpt = entity.GetBreakingPointOpt world
                  Broken = entity.GetBroken world
                  CollideConnected = entity.GetCollideConnected world
                  BodyJointIndex = (entity.GetBodyJointId world).BodyJointIndex }
            if entity.GetIs2d world
            then World.createBodyJoint2d entity bodyJointProperties world
            else World.createBodyJoint3d entity bodyJointProperties world
        | None -> ()

    override this.UnregisterPhysics (entity, world) =
        match tryGetBodyTargetIds entity world with
        | Some (targetId, target2IdOpt) ->
            if entity.GetIs2d world
            then World.destroyBodyJoint2d targetId target2IdOpt (entity.GetBodyJointId world) world
            else World.destroyBodyJoint3d targetId target2IdOpt (entity.GetBodyJointId world) world
        | None -> ()

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

[<AutoOpen>]
module FluidEmitter2dFacetExtensions =
    type Entity with
        member this.GetFluidEnabled world : bool = this.Get (nameof Entity.FluidEnabled) world
        member this.SetFluidEnabled (value : bool) world = this.Set (nameof Entity.FluidEnabled) value world
        member this.FluidEnabled = lens (nameof Entity.FluidEnabled) this this.GetFluidEnabled this.SetFluidEnabled
        member this.GetFluidMessagesEnabled world : bool = this.Get (nameof Entity.FluidMessagesEnabled) world
        member this.SetFluidMessagesEnabled (value : bool) world = this.Set (nameof Entity.FluidMessagesEnabled) value world
        member this.FluidMessagesEnabled = lens (nameof Entity.FluidMessagesEnabled) this this.GetFluidMessagesEnabled this.SetFluidMessagesEnabled
        member this.GetFluidParticles world : FluidParticle SArray = this.Get (nameof Entity.FluidParticles) world
        member this.SetFluidParticles (value : FluidParticle SArray) world = this.Set (nameof Entity.FluidParticles) value world
        member this.FluidParticles = lens (nameof Entity.FluidParticles) this this.GetFluidParticles this.SetFluidParticles
        member this.GetFluidParticlesMax world : int = this.Get (nameof Entity.FluidParticlesMax) world
        member this.SetFluidParticlesMax (value : int) world = this.Set (nameof Entity.FluidParticlesMax) value world
        member this.FluidParticlesMax = lens (nameof Entity.FluidParticlesMax) this this.GetFluidParticlesMax this.SetFluidParticlesMax
        member this.GetFluidCellSize world : single = this.Get (nameof Entity.FluidCellSize) world
        member this.SetFluidCellSize (value : single) world = this.Set (nameof Entity.FluidCellSize) value world
        member this.FluidCellSize = lens (nameof Entity.FluidCellSize) this this.GetFluidCellSize this.SetFluidCellSize
        member this.GetFluidEmitterId world : FluidEmitterId = this.Get (nameof Entity.FluidEmitterId) world
        member this.FluidEmitterId = lensReadOnly (nameof Entity.FluidEmitterId) this this.GetFluidEmitterId
        member this.FluidEmitterEvent = Events.FluidEmitterEvent --> this

/// Augments an entity with the behavior of fluid emission.
type FluidEmitter2dFacet () =
    inherit Facet (false)

    static let makeFluidEmitterDescriptor (entity : Entity) (world : World) =
        match world.Subsystems.PhysicsEngine2d with
        | :? Box2dNetPhysicsEngine ->
            Box2dNetFluidEmitterDescriptor
                { Box2dNetFluidEmitterDescriptor.defaultDescriptor with
                    ParticlesMax = entity.GetFluidParticlesMax world
                    MessagesEnabled = entity.GetFluidMessagesEnabled world
                    CellSize = entity.GetFluidCellSize world
                    Enabled = entity.GetFluidEnabled world
                    SimulationBounds = (entity.GetBounds world).Box2
                    Gravity = entity.GetGravity world }
        | _ -> failwithumf ()

    static let handleDescriptorChange (event : Event<ChangeData, Entity>) (world : World) =
        let updateEmitter =
            UpdateFluidEmitterMessage
                { FluidEmitterId = event.Subscriber.GetFluidEmitterId world
                  FluidEmitterDescriptor = makeFluidEmitterDescriptor event.Subscriber world }
        World.handlePhysicsMessage2d updateEmitter world
        Cascade

    static let handleFluidParticlesChange (event : Event<ChangeData, Entity>) (world : World) =
        let fluidParticles = event.Subscriber.GetFluidParticles world
        let fluidEmitterId = event.Subscriber.GetFluidEmitterId world
        World.setFluidParticles fluidParticles fluidEmitterId world
        Cascade

    static member Properties =
        [define Entity.FluidEnabled true
         define Entity.FluidMessagesEnabled true
         define Entity.FluidParticles SArray.empty
         define Entity.FluidParticlesMax 20000
         define Entity.FluidCellSize 20.0f
         define Entity.Gravity GravityWorld
         computed Entity.FluidEmitterId (fun (entity : Entity) _ -> { FluidEmitterSource = entity }) None]

    override this.Register (emitter, world) =

        // update fluid emitter when any of the descriptor properties is set
        for event in
            [emitter.FluidEnabled.ChangeEvent
             emitter.FluidMessagesEnabled.ChangeEvent
             emitter.FluidParticlesMax.ChangeEvent
             emitter.FluidCellSize.ChangeEvent
             emitter.Bounds.ChangeEvent
             emitter.Gravity.ChangeEvent] do
            World.sense (nameof handleDescriptorChange) event emitter (nameof FluidEmitter2dFacet) world

        // set particles upon change
        World.sense (nameof handleFluidParticlesChange) emitter.FluidParticles.ChangeEvent emitter (nameof FluidEmitter2dFacet) world

    override this.RegisterPhysics (emitter, world) =
        let createMessage =
            CreateFluidEmitterMessage
                { FluidEmitterId = emitter.GetFluidEmitterId world
                  FluidParticles = emitter.GetFluidParticles world
                  FluidEmitterDescriptor = makeFluidEmitterDescriptor emitter world }
        World.handlePhysicsMessage2d createMessage world

    override this.UnregisterPhysics (emitter, world) =
        let destroyMessage = DestroyFluidEmitterMessage { FluidEmitterId = emitter.GetFluidEmitterId world }
        World.handlePhysicsMessage2d destroyMessage world

[<AutoOpen>]
module TileMapFacetExtensions =
    type Entity with
        member this.GetTileLayerClearance world : single = this.Get (nameof this.TileLayerClearance) world
        member this.SetTileLayerClearance (value : single) world = this.Set (nameof this.TileLayerClearance) value world
        member this.TileLayerClearance = lens (nameof this.TileLayerClearance) this this.GetTileLayerClearance this.SetTileLayerClearance
        member this.GetTileSizeDivisor world : int = this.Get (nameof this.TileSizeDivisor) world
        member this.SetTileSizeDivisor (value : int) world = this.Set (nameof this.TileSizeDivisor) value world
        member this.TileSizeDivisor = lens (nameof this.TileSizeDivisor) this this.GetTileSizeDivisor this.SetTileSizeDivisor
        member this.GetTileIndexOffset world : int = this.Get (nameof this.TileIndexOffset) world
        member this.SetTileIndexOffset (value : int) world = this.Set (nameof this.TileIndexOffset) value world
        member this.TileIndexOffset = lens (nameof this.TileIndexOffset) this this.GetTileIndexOffset this.SetTileIndexOffset
        member this.GetTileIndexOffsetRange world : int * int = this.Get (nameof this.TileIndexOffsetRange) world
        member this.SetTileIndexOffsetRange (value : int * int) world = this.Set (nameof this.TileIndexOffsetRange) value world
        member this.TileIndexOffsetRange = lens (nameof this.TileIndexOffsetRange) this this.GetTileIndexOffsetRange this.SetTileIndexOffsetRange
        member this.GetTileMap world : TileMap AssetTag = this.Get (nameof this.TileMap) world
        member this.SetTileMap (value : TileMap AssetTag) world = this.Set (nameof this.TileMap) value world
        member this.TileMap = lens (nameof this.TileMap) this this.GetTileMap this.SetTileMap
        member this.GetTileMapTime world : GameTime = this.Get (nameof this.TileMapTime) world
        member this.SetTileMapTime (value : GameTime) world = this.Set (nameof this.TileMapTime) value world
        member this.TileMapTime = lens (nameof this.TileMapTime) this this.GetTileMapTime this.SetTileMapTime

        /// Get the time that passes on the entity's tile map time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetTileMapDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with a asset-defined tile map.
type TileMapFacet () =
    inherit Facet (true)

    static let handlePropagatePhysics (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.PropagatePhysics world
        Cascade

    static let handleTileMapChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        let attributes = entity.GetAttributesInferred world
        if not attributes.Unimportant then
            let mutable transform = entity.GetTransform world
            transform.Size <- attributes.SizeInferred
            transform.Offset <- attributes.OffsetInferred
            World.setEntityTransformByRefWithoutEvent (&transform, World.getEntityState entity world, entity, world)
            entity.PropagatePhysics world
        Cascade

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.BodyEnabled true
         define Entity.Friction 0.0f
         define Entity.Restitution 0.0f
         define Entity.CollisionDetection Discrete
         define Entity.CollisionCategories "1"
         define Entity.CollisionMask Constants.Physics.CollisionWildcard
         define Entity.MotionType PhysicsMotion
         define Entity.ClipOpt None
         define Entity.Color Color.One
         define Entity.Emission Color.Zero
         define Entity.TileLayerClearance 2.0f
         define Entity.TileSizeDivisor 1
         define Entity.TileIndexOffset 0
         define Entity.TileIndexOffsetRange (0, 0)
         define Entity.TileMap Assets.Default.TileMap
         define Entity.TileMapTime GameTime.zero
         nonPersistent Entity.AwakeTimeStamp 0L
         computed Entity.Awake (fun (entity : Entity) world -> entity.GetAwakeTimeStamp world = world.UpdateTime) None
         computed Entity.BodyId (fun (entity : Entity) _ -> { BodySource = entity; BodyIndex = 0 }) None]

    override this.Register (entity, world) =
        entity.AutoBounds world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyEnabled)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Friction)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Restitution)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionDetection)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionCategories)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionMask)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.TileSizeDivisor)) entity (nameof TileMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.TileMap)) entity (nameof TileMapFacet) world
        World.sense (nameof handleTileMapChange) (entity.ChangeEvent (nameof entity.TileMap)) entity (nameof TileMapFacet) world

    override this.RegisterPhysics (entity, world) =
        match TmxMap.tryGetTileMap (entity.GetTileMap world) with
        | Some tileMap ->
            let mutable transform = entity.GetTransform world
            let perimeterUnscaled = transform.PerimeterUnscaled // tile map currently ignores rotation and scale
            let tileMapPosition = perimeterUnscaled.Min.V2
            let tileSizeDivisor = entity.GetTileSizeDivisor world
            let tileMapDescriptor = TmxMap.getDescriptor tileMapPosition tileSizeDivisor tileMap
            let bodyProperties =
                TmxMap.getBodyProperties
                    transform.Enabled
                    (entity.GetFriction world)
                    (entity.GetRestitution world)
                    (entity.GetCollisionDetection world)
                    (entity.GetCollisionCategories world)
                    (entity.GetCollisionMask world)
                    (entity.GetBodyId world).BodyIndex
                    tileMapDescriptor
            if entity.GetIs2d world
            then World.createBody2d (entity.GetBodyId world) bodyProperties world
            else World.createBody3d (entity.GetBodyId world) bodyProperties world
        | None -> ()

    override this.UnregisterPhysics (entity, world) =
        if entity.GetIs2d world
        then World.destroyBody2d (entity.GetBodyId world) world
        else World.destroyBody3d (entity.GetBodyId world) world

    override this.PreUpdate (entity, world) =
        entity.SetTileMapTime (entity.GetTileMapTime world + entity.GetTileMapDelta world) world

    override this.Render (_, entity, world) =
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let tileMapAsset = entity.GetTileMap world
        match TmxMap.tryGetTileMap tileMapAsset with
        | Some tileMap ->
            let mutable transform = entity.GetTransform world
            let perimeterUnscaled = transform.PerimeterUnscaled // tile map currently ignores rotation and scale
            let viewBounds = World.getViewBounds2dRelative world
            let tileMapMessages =
                TmxMap.getLayeredMessages2d
                    (entity.GetTileMapTime world)
                    transform.Absolute
                    viewBounds
                    perimeterUnscaled.Min.V2
                    transform.Elevation
                    (entity.GetClipOpt world |> Option.toValueOption)
                    (entity.GetPipelineName world)
                    (entity.GetColor world)
                    (entity.GetEmission world)
                    userDefinedSettings
                    (entity.GetTileLayerClearance world)
                    (entity.GetTileSizeDivisor world)
                    (entity.GetTileIndexOffset world)
                    (entity.GetTileIndexOffsetRange world)
                    tileMapAsset.PackageName
                    tileMap
            World.enqueueLayeredOperations2d tileMapMessages world
        | None -> ()

    override this.GetAttributesInferred (entity, world) =
        match TmxMap.tryGetTileMap (entity.GetTileMap world) with
        | Some tileMap -> TmxMap.getAttributesInferred (entity.GetTileSizeDivisor world) tileMap
        | None -> AttributesInferred.important Constants.Engine.Entity2dSizeDefault v3Zero

[<AutoOpen>]
module TmxMapFacetExtensions =
    type Entity with
        member this.GetTmxMap world : TmxMap = this.Get (nameof this.TmxMap) world
        member this.SetTmxMap (value : TmxMap) world = this.Set (nameof this.TmxMap) value world
        member this.TmxMap = lens (nameof this.TmxMap) this this.GetTmxMap this.SetTmxMap
        member this.GetTmxMapTime world : GameTime = this.Get (nameof this.TmxMapTime) world
        member this.SetTmxMapTime (value : GameTime) world = this.Set (nameof this.TmxMapTime) value world
        member this.TmxMapTime = lens (nameof this.TmxMapTime) this this.GetTmxMapTime this.SetTmxMapTime

        /// Get the time that passes on the entity's tmx map time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetTmxMapDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with a user-defined tile map.
type TmxMapFacet () =
    inherit Facet (true)

    static let handlePropagatePhysics (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.PropagatePhysics world
        Cascade

    static let handleTmxMapChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        let attributes = entity.GetAttributesInferred world
        if not attributes.Unimportant then
            let mutable transform = entity.GetTransform world
            transform.Size <- attributes.SizeInferred
            transform.Offset <- attributes.OffsetInferred
            World.setEntityTransformByRefWithoutEvent (&transform, World.getEntityState entity world, entity, world)
            entity.PropagatePhysics world
        Cascade

    static member Properties =
        [define Entity.UserDefinedSettings UserDefinedSettings.defaultSettings
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.BodyEnabled true
         define Entity.Friction 0.0f
         define Entity.Restitution 0.0f
         define Entity.CollisionDetection Discrete
         define Entity.CollisionCategories "1"
         define Entity.CollisionMask Constants.Physics.CollisionWildcard
         define Entity.MotionType PhysicsMotion
         define Entity.ClipOpt None
         define Entity.Color Color.One
         define Entity.Emission Color.Zero
         define Entity.TileLayerClearance 2.0f
         define Entity.TileSizeDivisor 1
         define Entity.TileIndexOffset 0
         define Entity.TileIndexOffsetRange (0, 0)
         nonPersistent Entity.TmxMap (TmxMap.makeDefault ())
         define Entity.TmxMapTime GameTime.zero
         nonPersistent Entity.AwakeTimeStamp 0L
         computed Entity.Awake (fun (entity : Entity) world -> entity.GetAwakeTimeStamp world = world.UpdateTime) None
         computed Entity.BodyId (fun (entity : Entity) _ -> { BodySource = entity; BodyIndex = 0 }) None]

    override this.Register (entity, world) =
        entity.AutoBounds world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyEnabled)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Friction)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Restitution)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionDetection)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionCategories)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionMask)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.TileSizeDivisor)) entity (nameof TmxMapFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.TmxMap)) entity (nameof TmxMapFacet) world
        World.sense (nameof handleTmxMapChange) (entity.ChangeEvent (nameof entity.TmxMap)) entity (nameof TmxMapFacet) world

    override this.RegisterPhysics (entity, world) =
        let mutable transform = entity.GetTransform world
        let perimeterUnscaled = transform.PerimeterUnscaled // tmx map currently ignores rotation and scale
        let tileSizeDivisor = entity.GetTileSizeDivisor world
        let tmxMap = entity.GetTmxMap world
        let tmxMapPosition = perimeterUnscaled.Min.V2
        let tmxMapDescriptor = TmxMap.getDescriptor tmxMapPosition tileSizeDivisor tmxMap
        let bodyProperties =
            TmxMap.getBodyProperties
                transform.Enabled
                (entity.GetFriction world)
                (entity.GetRestitution world)
                (entity.GetCollisionDetection world)
                (entity.GetCollisionCategories world)
                (entity.GetCollisionMask world)
                (entity.GetBodyId world).BodyIndex
                tmxMapDescriptor
        if entity.GetIs2d world
        then World.createBody2d (entity.GetBodyId world) bodyProperties world
        else World.createBody3d (entity.GetBodyId world) bodyProperties world

    override this.UnregisterPhysics (entity, world) =
        if entity.GetIs2d world
        then World.destroyBody2d (entity.GetBodyId world) world
        else World.destroyBody3d (entity.GetBodyId world) world

    override this.PreUpdate (entity, world) =
        entity.SetTmxMapTime (entity.GetTmxMapTime world + entity.GetTmxMapDelta world) world

    override this.Render (_, entity, world) =
        let mutable transform = entity.GetTransform world
        let perimeterUnscaled = transform.PerimeterUnscaled // tile map currently ignores rotation and scale
        let viewBounds = World.getViewBounds2dRelative world
        let userDefinedSettings = entity.GetUserDefinedSettings world
        let tmxMap = entity.GetTmxMap world
        let tmxPackage = if tmxMap.TmxDirectory = "" then Assets.Default.PackageName else PathF.GetFileName tmxMap.TmxDirectory // really folder name, but whatever...
        let tmxMapMessages =
            TmxMap.getLayeredMessages2d
                (entity.GetTmxMapTime world)
                transform.Absolute
                viewBounds
                perimeterUnscaled.Min.V2
                transform.Elevation
                (entity.GetClipOpt world |> Option.toValueOption)
                (entity.GetPipelineName world)
                (entity.GetColor world)
                (entity.GetEmission world)
                userDefinedSettings
                (entity.GetTileLayerClearance world)
                (entity.GetTileSizeDivisor world)
                (entity.GetTileIndexOffset world)
                (entity.GetTileIndexOffsetRange world)
                tmxPackage
                tmxMap
        World.enqueueLayeredOperations2d tmxMapMessages world

    override this.GetAttributesInferred (entity, world) =
        let tmxMap = entity.GetTmxMap world
        TmxMap.getAttributesInferred (entity.GetTileSizeDivisor world) tmxMap

[<AutoOpen>]
module CircleContour2dExtensions =
    type Entity with
        member this.GetFillWinding world : ContourWinding = this.Get (nameof Entity.FillWinding) world
        member this.SetFillWinding (value : ContourWinding) world = this.Set (nameof Entity.FillWinding) value world
        member this.FillWinding = lens (nameof Entity.FillWinding) this this.GetFillWinding this.SetFillWinding
        member this.GetStrokeColor world : Color = this.Get (nameof Entity.StrokeColor) world
        member this.SetStrokeColor (value : Color) world = this.Set (nameof Entity.StrokeColor) value world
        member this.StrokeColor = lens (nameof Entity.StrokeColor) this this.GetStrokeColor this.SetStrokeColor
        member this.GetStrokeThickness world : single = this.Get (nameof Entity.StrokeThickness) world
        member this.SetStrokeThickness (value : single) world = this.Set (nameof Entity.StrokeThickness) value world
        member this.StrokeThickness = lens (nameof Entity.StrokeThickness) this this.GetStrokeThickness this.SetStrokeThickness

/// Augments an entity with the behavior of a 2d circle contour.
type CircleContour2dFacet () =
    inherit Facet (false)

    // create a circle using cubic bezier curves. Uses a magic number for circle approximation with bezier curves in
    // [-1,1] space: 4/3 * (sqrt(2) - 1) = 0.5522847498, divided by 2 to account for radius of 0.5 in normalized space.
    static let K = 0.5522847498f * 0.5f
        
    // define circle in normalized space from -0.5 to 0.5
    static let Commands =
        [|MoveTo (v2 0.5f 0.0f)                                     // begin at right
          CubicCurveTo (v2 0.5f K, v2 K 0.5f, v2 0.0f 0.5f)         // top arc
          CubicCurveTo (v2 -K 0.5f, v2 -0.5f K, v2 -0.5f 0.0f)      // left arc
          CubicCurveTo (v2 -0.5f -K, v2 -K -0.5f, v2 0.0f -0.5f)    // bottom arc
          CubicCurveTo (v2 K -0.5f, v2 0.5f -K, v2 0.5f 0.0f)       // right arc
          CloseContour|]                                            // closing the contour is optional, but can test our implementation

    static let updateOverflow (entity : Entity) world =
        entity.SetOverflow (entity.GetStrokeThickness world) world
        Cascade

    static let handleOverflowChange (evt : Event<ChangeData, Entity>) (world : World) =
        updateOverflow evt.Subscriber world

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.ClipOpt None
         define Entity.FillColor Color.Black
         define Entity.FillWinding ContourWinding.NonZero
         define Entity.StrokeColor Color.White
         define Entity.StrokeThickness 1.0f]

    override this.Register (entity, world) =
        for propertyName in [nameof Entity.Size; nameof Entity.Scale; nameof Entity.StrokeThickness] do
            World.sense (nameof handleOverflowChange) (entity.ChangeEvent propertyName) entity (nameof CircleContour2dFacet) world
        updateOverflow entity world |> ignore<Handling>

    override this.Render (_, entity, world) =
        let fill = ContourFill.ofColorWinding (entity.GetFillColor world) (entity.GetFillWinding world)
        let stroke = ContourStroke.ofColorThickness (entity.GetStrokeColor world) (entity.GetStrokeThickness world)
        let prepared = Contour.make fill stroke Commands (entity.GetSize world * entity.GetScale world).V2
        World.renderContour
            { Transform = entity.GetTransform world
              ClipOpt = entity.GetClipOpt world |> Option.toValueOption
              Contour = prepared } world
   
/// Augments an entity with the behavior of a 2d rectangle contour.
type RectangleContour2dFacet () =
    inherit Facet (false)

    static let Commands =
        [|MoveTo (v2 0.5f 0.5f)
          LineTo (v2 -0.5f 0.5f)
          LineTo (v2 -0.5f -0.5f)
          LineTo (v2 0.5f -0.5f)
          CloseContour|]

    static let updateOverflow (entity : Entity) world =
        entity.SetOverflow (entity.GetStrokeThickness world) world
        Cascade

    static let handleOverflowChange (evt : Event<ChangeData, Entity>) (world : World) =
        updateOverflow evt.Subscriber world

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.ClipOpt None
         define Entity.FillColor Color.Black
         define Entity.FillWinding ContourWinding.NonZero
         define Entity.StrokeColor Color.White
         define Entity.StrokeThickness 1.0f]

    override this.Register (entity, world) =
        for propertyName in [nameof Entity.Size; nameof Entity.Scale; nameof Entity.StrokeThickness] do
            World.sense (nameof handleOverflowChange) (entity.ChangeEvent propertyName) entity (nameof RectangleContour2dFacet) world
        updateOverflow entity world |> ignore<Handling>

    override this.Render (_, entity, world) =
        let fill = ContourFill.ofColorWinding (entity.GetFillColor world) (entity.GetFillWinding world)
        let stroke = ContourStroke.ofColorThickness (entity.GetStrokeColor world) (entity.GetStrokeThickness world)
        let prepared = Contour.make fill stroke Commands (entity.GetSize world * entity.GetScale world).V2
        World.renderContour
            { Transform = entity.GetTransform world
              ClipOpt = entity.GetClipOpt world |> Option.toValueOption
              Contour = prepared } world

module [<AutoOpen>] SpiralContour2dExtensions =
    type Entity with
        member this.GetTurns world : single = this.Get (nameof Entity.Turns) world
        member this.SetTurns (value : single) world = this.Set (nameof Entity.Turns) value world
        member this.Turns = lens (nameof Entity.Turns) this this.GetTurns this.SetTurns
        member this.GetSpacing world : single = this.Get (nameof Entity.Spacing) world
        member this.SetSpacing (value : single) world = this.Set (nameof Entity.Spacing) value world
        member this.Spacing = lens (nameof Entity.Spacing) this this.GetSpacing this.SetSpacing
        member this.GetPointsPerTurn world : single = this.Get (nameof Entity.PointsPerTurn) world
        member this.SetPointsPerTurn (value : single) world = this.Set (nameof Entity.PointsPerTurn) value world
        member this.PointsPerTurn = lens (nameof Entity.PointsPerTurn) this this.GetPointsPerTurn this.SetPointsPerTurn

/// Augments an entity with the behavior of a 2d polygon spiral contour.
type SpiralContour2dFacet () =
    inherit Facet (false)

    // compute a polygonal spiral
    static let computeSpiralCommands (turns : single) (spacing : single) (pointsPerTurn : single) =

        // handle whole steps
        let angleIncrement = MathF.TWO_PI / pointsPerTurn
        let totalSteps = turns * pointsPerTurn
        let wholeSteps = MathF.Floor totalSteps
        let commands = List ()
        for i in 0 .. int wholeSteps do
            let angle = single i * angleIncrement
            let struct (sin, cos) = MathF.SinCos angle
            let radius = spacing * angle / MathF.TWO_PI
            let point = radius * v2 cos sin
            if i = 0 then commands.Add (MoveTo point)
            else commands.Add (LineTo point)

        // handle final partial step
        if totalSteps > wholeSteps then
            let angle = (wholeSteps + 1.0f) * angleIncrement // next angle
            let struct (sin, cos) = MathF.SinCos angle
            let radius = spacing * angle / MathF.TWO_PI
            let point = radius * v2 cos sin
            let weightedPoint = 
                let t = totalSteps - wholeSteps
                let struct (sinW, cosW) = MathF.SinCos (angle - angleIncrement) // previous angle
                let radiusW = spacing * (angle - angleIncrement) / MathF.TWO_PI
                let pointW = radiusW * v2 cosW sinW
                (1.0f - t) * pointW + t * point // weighted average
            commands.Add (LineTo weightedPoint)
        commands

    static let updateOverflow (entity : Entity) world =
        entity.SetOverflow (entity.GetStrokeThickness world) world
        Cascade

    static let handleOverflowChange (evt : Event<ChangeData, Entity>) (world : World) =
        updateOverflow evt.Subscriber world

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.ClipOpt None
         define Entity.FillColor Color.Black
         define Entity.FillWinding ContourWinding.NonZero
         define Entity.StrokeColor Color.White
         define Entity.StrokeThickness 1.0f
         define Entity.Turns 5.0f
         define Entity.Spacing 0.1f
         define Entity.PointsPerTurn 50.0f]

    override this.Register (entity, world) =
        for propertyName in
            [nameof Entity.Size; nameof Entity.Scale
             nameof Entity.StrokeThickness
             nameof Entity.Turns; nameof Entity.Spacing; nameof Entity.PointsPerTurn] do
            World.sense (nameof handleOverflowChange) (entity.ChangeEvent propertyName) entity (nameof SpiralContour2dFacet) world
        updateOverflow entity world |> ignore<Handling>

    override this.Render (_, entity, world) =
        let fill = ContourFill.ofColorWinding (entity.GetFillColor world) (entity.GetFillWinding world)
        let stroke = ContourStroke.ofColorThickness (entity.GetStrokeColor world) (entity.GetStrokeThickness world)
        let prepared =
            Contour.make
                fill
                stroke
                (computeSpiralCommands (entity.GetTurns world) (entity.GetSpacing world) (entity.GetPointsPerTurn world))
                (entity.GetSize world * entity.GetScale world).V2
        World.renderContour
            { Transform = entity.GetTransform world
              ClipOpt = entity.GetClipOpt world |> Option.toValueOption
              Contour = prepared } world

[<AutoOpen>]
module WedgeContour2dExtensions =
    type Entity with
        member this.GetAngleBegin world : single = this.Get (nameof Entity.AngleBegin) world
        member this.SetAngleBegin (value : single) world = this.Set (nameof Entity.AngleBegin) value world
        member this.AngleBegin = lens (nameof Entity.AngleBegin) this this.GetAngleBegin this.SetAngleBegin
        member this.GetAngleEnd world : single = this.Get (nameof Entity.AngleEnd) world
        member this.SetAngleEnd (value : single) world = this.Set (nameof Entity.AngleEnd) value world
        member this.AngleEnd = lens (nameof Entity.AngleEnd) this this.GetAngleEnd this.SetAngleEnd

/// Augments an entity with the behavior of a 2d wedge (pie slice) contour.
type WedgeContour2dFacet () =
    inherit Facet (false)

    static let computeWedgeCommands (angleBegin : single) (angleEnd : single) (radius : single) =

        // normalize angles to [0, 2π)
        let normalizeAngle angle = 
            let angle = angle % MathF.TWO_PI
            if angle < 0.0f then angle + MathF.TWO_PI else angle

        // compute wedge commands
        let commands = List<ContourCommand> ()
        let angleBegin = normalizeAngle angleBegin
        let angleEnd = normalizeAngle angleEnd
        let angleSpan = if angleEnd >= angleBegin then angleEnd - angleBegin else MathF.TWO_PI - angleBegin + angleEnd
        if angleSpan >= 0.001f then

            // begin at center
            commands.Add (MoveTo v2Zero)

            // move to arc begin
            let struct (sinBegin, cosBegin) = MathF.SinCos angleBegin
            let arcBegin = v2 (cosBegin * radius) (sinBegin * radius)
            commands.Add (LineTo arcBegin)
            
            // compute number of ≤90° segments needed
            let segmentCount = int (MathF.Ceiling (angleSpan / (MathF.PI / 2.0f)))
            let anglePerSegment = angleSpan / single segmentCount
                
            // control point distance formula
            let controlPointDistance = radius * (4.0f / 3.0f) * MathF.Tan (anglePerSegment / 4.0f)
            
            // generate Bézier curves for each segment
            for i in 0 .. segmentCount - 1 do
                let angle1 = angleBegin + single i * anglePerSegment
                let angle2 = angleBegin + single (i + 1) * anglePerSegment
                let struct (sin1, cos1) = MathF.SinCos angle1
                let struct (sin2, cos2) = MathF.SinCos angle2

                // begin point (on circle)
                let p0 = v2 (cos1 * radius) (sin1 * radius)

                // end point (on circle)
                let p3 = v2 (cos2 * radius) (sin2 * radius)

                // control point 1: from p0 in tangent direction (perpendicular to radius)
                // tangent direction at angle θ is (-sin θ, cos θ)
                let p1 = p0 + controlPointDistance * v2 (-sin1) cos1

                // control point 2: from p3 in reverse tangent direction
                // reverse tangent at angle θ is (sin θ, -cos θ)
                let p2 = p3 + controlPointDistance * v2 sin2 (-cos2)

                // fin
                commands.Add (CubicCurveTo (p1, p2, p3))

            // fin
            commands.Add CloseContour

        // fin
        commands

    static let updateOverflow (entity : Entity) world =
        entity.SetOverflow (entity.GetStrokeThickness world) world
        Cascade

    static let handleOverflowChange (evt : Event<ChangeData, Entity>) (world : World) =
        updateOverflow evt.Subscriber world

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.ClipOpt None
         define Entity.FillColor Color.Black
         define Entity.FillWinding ContourWinding.NonZero
         define Entity.StrokeColor Color.White
         define Entity.StrokeThickness 1.0f
         define Entity.AngleBegin 0.0f
         define Entity.AngleEnd MathF.PI]

    override this.Register (entity, world) =
        for propertyName in [nameof Entity.Size; nameof Entity.Scale; nameof Entity.StrokeThickness] do
            World.sense (nameof handleOverflowChange) (entity.ChangeEvent propertyName) entity (nameof WedgeContour2dFacet) world
        updateOverflow entity world |> ignore<Handling>

    override this.Render (_, entity, world) =
        let fill = ContourFill.ofColorWinding (entity.GetFillColor world) (entity.GetFillWinding world)
        let stroke = ContourStroke.ofColorThickness (entity.GetStrokeColor world) (entity.GetStrokeThickness world)
        let prepared =
            Contour.make
                fill
                stroke
                (computeWedgeCommands (entity.GetAngleBegin world) (entity.GetAngleEnd world) 0.5f)
                (entity.GetSize world * entity.GetScale world).V2
        World.renderContour
            { Transform = entity.GetTransform world
              ClipOpt = entity.GetClipOpt world |> Option.toValueOption
              Contour = prepared } world

[<AutoOpen>]
module RectangleRoundedContour2dExtensions =
    type Entity with
        member this.GetCornerRadius world : single = this.Get (nameof Entity.CornerRadius) world
        member this.SetCornerRadius (value : single) world = this.Set (nameof Entity.CornerRadius) value world
        member this.CornerRadius = lens (nameof Entity.CornerRadius) this this.GetCornerRadius this.SetCornerRadius

/// Augments an entity with the behavior of a 2d rounded rectangle contour.
type RectangleRoundedContour2dFacet () =
    inherit Facet (false)

    static let K = 0.5522847498f // magic constant for circle approximation with cubic Bézier: 4/3 * tan(π/8) ≈ 0.5522847498

    static let computeRoundedRectCommands (radius : single) (size : Vector2) =

        // compute radius in normalized space relative to each dimension
        // this ensures circular corners regardless of aspect ratio
        let radiusX = radius / abs size.X |> min 0.49999f // HACK: if this is 0.5, the stroke will be missing a small section at the top/bottom/left/right points for a large corner radius approximating an ellipse.
        let radiusY = radius / abs size.Y |> min 0.49999f
        let kx = radiusX * K // control point offset for X
        let ky = radiusY * K // control point offset for Y
    
        [|// top-left corner
          MoveTo (v2 (-0.5f + radiusX) 0.5f)
          CubicCurveTo (v2 (-0.5f + radiusX - kx) 0.5f, v2 -0.5f (0.5f - radiusY + ky), v2 -0.5f (0.5f - radiusY))
    
          // bottom-left corner
          LineTo (v2 -0.5f (-0.5f + radiusY))
          CubicCurveTo (v2 -0.5f (-0.5f + radiusY - ky), v2 (-0.5f + radiusX - kx) -0.5f, v2 (-0.5f + radiusX) -0.5f)

          // bottom-right corner
          LineTo (v2 (0.5f - radiusX) -0.5f)
          CubicCurveTo (v2 (0.5f - radiusX + kx) -0.5f, v2 0.5f (-0.5f + radiusY - ky), v2 0.5f (-0.5f + radiusY))
    
          // top-right corner
          LineTo (v2 0.5f (0.5f - radiusY))
          CubicCurveTo (v2 0.5f (0.5f - radiusY + ky), v2 (0.5f - radiusX + kx) 0.5f, v2 (0.5f - radiusX) 0.5f)
    
          // fin
          CloseContour|]

    static let updateOverflow (entity : Entity) world =
        entity.SetOverflow (entity.GetStrokeThickness world) world
        Cascade

    static let handleOverflowChange (evt : Event<ChangeData, Entity>) (world : World) =
        updateOverflow evt.Subscriber world

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.ClipOpt None
         define Entity.FillColor Color.Black
         define Entity.FillWinding ContourWinding.NonZero
         define Entity.StrokeColor Color.White
         define Entity.StrokeThickness 1.0f
         define Entity.CornerRadius 4.0f]

    override this.Register (entity, world) =
        for propertyName in [nameof Entity.Size; nameof Entity.Scale; nameof Entity.CornerRadius; nameof Entity.StrokeThickness] do
            World.sense (nameof handleOverflowChange) (entity.ChangeEvent propertyName) entity (nameof RectangleRoundedContour2dFacet) world
        updateOverflow entity world |> ignore<Handling>

    override this.Render (_, entity, world) =
        let size = (entity.GetSize world * entity.GetScale world).V2
        let fill = ContourFill.ofColorWinding (entity.GetFillColor world) (entity.GetFillWinding world)
        let stroke = ContourStroke.ofColorThickness (entity.GetStrokeColor world) (entity.GetStrokeThickness world)
        let prepared = Contour.make fill stroke (computeRoundedRectCommands (entity.GetCornerRadius world) size) size
        World.renderContour
            { Transform = entity.GetTransform world
              ClipOpt = entity.GetClipOpt world |> Option.toValueOption
              Contour = prepared } world

[<AutoOpen>]
module LayoutFacetExtensions =
    type Entity with
        member this.GetLayout world : Layout = this.Get (nameof this.Layout) world
        member this.SetLayout (value : Layout) world = this.Set (nameof this.Layout) value world
        member this.Layout = lens (nameof this.Layout) this this.GetLayout this.SetLayout
        member this.GetLayoutMargin world : Vector2 = this.Get (nameof this.LayoutMargin) world
        member this.SetLayoutMargin (value : Vector2) world = this.Set (nameof this.LayoutMargin) value world
        member this.LayoutMargin = lens (nameof this.LayoutMargin) this this.GetLayoutMargin this.SetLayoutMargin
        member this.GetLayoutOrder world : int = this.Get (nameof this.LayoutOrder) world
        member this.SetLayoutOrder (value : int) world = this.Set (nameof this.LayoutOrder) value world
        member this.LayoutOrder = lens (nameof this.LayoutOrder) this this.GetLayoutOrder this.SetLayoutOrder
        member this.GetDockType world : DockType = this.Get (nameof this.DockType) world
        member this.SetDockType (value : DockType) world = this.Set (nameof this.DockType) value world
        member this.DockType = lens (nameof this.DockType) this this.GetDockType this.SetDockType
        member this.GetGridPosition world : Vector2i = this.Get (nameof this.GridPosition) world
        member this.SetGridPosition (value : Vector2i) world = this.Set (nameof this.GridPosition) value world
        member this.GridPosition = lens (nameof this.GridPosition) this this.GetGridPosition this.SetGridPosition

/// Augments an entity with the capability to perform layout transformations on its children.
type LayoutFacet () =
    inherit Facet (false)

    static let rec flowRightward
        reentry leftX (margin : Vector2) wrapLimit (offsetX : single byref) (offsetY : single byref) (maximum : single byref) (child : Entity) world =
        let childPerimeter = (child.GetPerimeter world).Absolute // gui currently ignores rotation
        let childHalfWidth = childPerimeter.Width * 0.5f
        let childHalfHeight = childPerimeter.Height * 0.5f
        let childCenter = v2 offsetX offsetY + v2 margin.X -margin.Y + v2 childHalfWidth -childHalfHeight
        let childRightX = childCenter.X + childHalfWidth + margin.X
        offsetX <- childCenter.X + childHalfWidth
        if childRightX > leftX + wrapLimit then
            offsetX <- leftX
            offsetY <- offsetY + -margin.Y + -maximum
            maximum <- 0.0f
            if not reentry
            then flowRightward true leftX margin wrapLimit &offsetX &offsetY &maximum child world
            else child.SetPerimeterCenterLocal childCenter.V3 world
        else child.SetPerimeterCenterLocal childCenter.V3 world
        if childPerimeter.Height > maximum then maximum <- childPerimeter.Height

    static let rec flowDownward
        reentry topY (margin : Vector2) wrapLimit (offsetX : single byref) (offsetY : single byref) (maximum : single byref) (child : Entity) world =
        let childPerimeter = (child.GetPerimeter world).Absolute // gui currently ignores rotation
        let childHalfWidth = childPerimeter.Width * 0.5f
        let childHalfHeight = childPerimeter.Height * 0.5f
        let childCenter = v2 offsetX offsetY + v2 margin.X -margin.Y + v2 childHalfWidth -childHalfHeight
        let childBottomY = childCenter.Y + -childHalfHeight + -margin.Y
        offsetY <- childCenter.Y + -childHalfHeight
        if childBottomY < topY + -wrapLimit then
            offsetX <- offsetX + margin.X + maximum
            offsetY <- topY
            maximum <- 0.0f
            if not reentry
            then flowDownward true topY margin wrapLimit &offsetX &offsetY &maximum child world
            else child.SetPerimeterCenterLocal childCenter.V3 world
        else child.SetPerimeterCenterLocal childCenter.V3 world
        if childPerimeter.Width > maximum then maximum <- childPerimeter.Width

    static let flowLayout (perimeter : Box2) margin flowDirection flowLimit children world =
        let leftX = perimeter.Width * -0.5f
        let topY = perimeter.Height * 0.5f
        let mutable offsetX = leftX
        let mutable offsetY = topY
        let mutable maximum = 0.0f
        match flowDirection with
        | FlowRightward ->
            let wrapLimit =
                match flowLimit with
                | FlowParent -> perimeter.Width
                | FlowUnlimited -> Single.MaxValue
                | FlowTo limit -> limit
            for child in children do
                flowRightward false leftX margin wrapLimit &offsetX &offsetY &maximum child world
        | FlowDownward ->
            let wrapLimit =
                match flowLimit with
                | FlowParent -> perimeter.Height
                | FlowUnlimited -> Single.MaxValue
                | FlowTo limit -> limit
            for child in children do
                flowDownward false topY margin wrapLimit &offsetX &offsetY &maximum child world
        | FlowLeftward ->
            Log.warnOnce "FlowLeftward not yet implemented." // TODO: P1: implement.
        | FlowUpward ->
            Log.warnOnce "FlowUpward not yet implemented." // TODO: P1: implement.

    static let dockLayout (perimeter : Box2) margin (margins : Vector4) (children : Entity array) world =
        let perimeterWidthHalf = perimeter.Width * 0.5f
        let perimeterHeightHalf = perimeter.Height * 0.5f
        for child in children do
            if child.Has<LayoutFacet> world then
                match child.GetDockType world with
                | DockCenter ->
                    let size =
                        v2
                            (perimeter.Width - margins.X - margins.Z)
                            (perimeter.Height - margins.Y - margins.W) -
                        margin
                    let position =
                        v2
                            ((margins.X - margins.Z) * 0.5f)
                            ((margins.W - margins.Y) * 0.5f) // y is up, so the top margin lowers the center
                    child.SetPositionLocal position.V3 world
                    child.SetSize size.V3 world
                | DockTop ->
                    let size = v2 perimeter.Width margins.Y - margin
                    let position = v2 0.0f (perimeterHeightHalf - margins.Y * 0.5f)
                    child.SetPositionLocal position.V3 world
                    child.SetSize size.V3 world
                | DockRight ->
                    let size = v2 margins.Z (perimeter.Height - margins.Y - margins.W) - margin
                    let position = v2 (perimeterWidthHalf - margins.Z * 0.5f) ((margins.W - margins.Y) * 0.5f)
                    child.SetPositionLocal position.V3 world
                    child.SetSize size.V3 world
                | DockBottom ->
                    let size = v2 perimeter.Width margins.W - margin
                    let position = v2 0.0f (-perimeterHeightHalf + margins.W * 0.5f)
                    child.SetPositionLocal position.V3 world
                    child.SetSize size.V3 world
                | DockLeft ->
                    let size = v2 margins.X (perimeter.Height - margins.Y - margins.W) - margin
                    let position = v2 (-perimeterWidthHalf + margins.X * 0.5f) ((margins.W - margins.Y) * 0.5f)
                    child.SetPositionLocal position.V3 world
                    child.SetSize size.V3 world

    static let gridLayout (perimeter : Box2) margin (dims : Vector2i) flowDirectionOpt resizeChildren (children : Entity array) world =
        let perimeterWidthHalf = perimeter.Width * 0.5f
        let perimeterHeightHalf = perimeter.Height * 0.5f
        let cellSize = v2 (perimeter.Width / single dims.X) (perimeter.Height / single dims.Y)
        let cellWidthHalf = cellSize.X * 0.5f
        let cellHeightHalf = cellSize.Y * 0.5f
        let childSize = cellSize - margin
        let mutable n = 0
        for child in children do
            let (i, j) =
                match flowDirectionOpt with
                | Some flowDirection ->
                    match flowDirection with
                    | FlowRightward -> (n % dims.Y, n / dims.Y)
                    | FlowDownward -> (n / dims.Y, n % dims.Y)
                    | FlowLeftward -> (dec dims.Y - n % dims.Y, dec dims.Y - n / dims.Y)
                    | FlowUpward -> (dec dims.Y - n / dims.Y, dec dims.Y - n % dims.Y)
                | None ->
                    if child.Has<LayoutFacet> world then
                        let gridPosition = child.GetGridPosition world
                        (gridPosition.X, gridPosition.Y)
                    else (0, 0)
            let childPosition =
                v2
                    (-perimeterWidthHalf + single i * cellSize.X + cellWidthHalf)
                    (perimeterHeightHalf - single j * cellSize.Y - cellHeightHalf)
            child.SetPositionLocal childPosition.V3 world
            if resizeChildren then child.SetSize childSize.V3 world
            n <- inc n

    static let performLayout (entity : Entity) world =
        match entity.GetLayout world with
        | Manual -> () // OPTIMIZATION: early exit.
        | layout ->
            let children =
                World.getEntityMounters entity world
                |> Array.ofSeq // array for sorting
                |> Array.map (fun child ->
                    let layoutOrder =
                        if child.Has<LayoutFacet> world
                        then child.GetLayoutOrder world
                        else 0
                    let order = child.GetOrder world
                    (layoutOrder :> IComparable, order :> IComparable, child)) // OPTIMIZATION: boxing here to avoid it downstream.
                |> Array.sortBy ab_
                |> Array.map __c
            let perimeter = (entity.GetPerimeter world).Box2.Absolute // gui currently ignores rotation
            let margin = entity.GetLayoutMargin world
            match layout with
            | Flow (flowDirection, flowLimit) ->
                flowLayout perimeter margin flowDirection flowLimit children world
            | Dock (margins, percentageBased, resizeChildren) ->
                ignore (percentageBased, resizeChildren) // TODO: P1: implement using these values.
                dockLayout perimeter margin margins children world
            | Grid (dims, flowDirectionOpt, resizeChildren) ->
                gridLayout perimeter margin dims flowDirectionOpt resizeChildren children world
            | Manual -> ()

    static let performLayoutPlus (entity : Entity) world =

        // a flowing layout's placements depend on its children's sizes, so when a child's size or order changes, every
        // flowing layout it's nested in must be performed again - innermost first, so each outer layout sees its
        // children as the inner layouts leave them. Performing only the outermost would leave any flowing layout
        // nested inside it with its children where it first placed them, as at their default sizes before their real
        // sizes arrived.
        let mutable top = entity
        let mutable climbing = true
        let mutable climbed = false
        while climbing do
            match top.GetMountOpt world with
            | Some mount ->
                let mountAddress = Address.resolve mount top.EntityAddress
                if mountAddress.Names.Length > 3 then
                    let mountee = Nu.Entity mountAddress
                    if  mountee.GetExists world &&
                        mountee.Has<LayoutFacet> world then
                        match mountee.GetLayout world with
                        | Flow _ | Grid (_, Some _, _) ->
                            performLayout mountee world
                            top <- mountee
                            climbed <- true
                        | Dock _ | Grid (_, None, _) | Manual -> climbing <- false
                    else climbing <- false
                else climbing <- false
            | None -> climbing <- false
        if not climbed then performLayout entity world

    static let handleLayout (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        performLayout entity world
        Cascade

    static let handleLayoutPropertiesAffecting (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let propertyName = evt.Data.Name
        if propertyName = nameof Entity.Size || propertyName = nameof Entity.LayoutOrder
        then performLayoutPlus entity world
        else performLayout entity world
        Cascade

    static let unsubscribeMounterChanges (entity : Entity) (mounter : Entity) world =
        World.unsubscribeFacet5 (nameof handleLayout) (Entity.Order.ChangeEvent --> mounter) entity (nameof LayoutFacet) world
        World.unsubscribeFacet5 (nameof handleLayout) (Entity.LayoutOrder.ChangeEvent --> mounter) entity (nameof LayoutFacet) world
        World.unsubscribeFacet5 (nameof handleLayout) (Entity.DockType.ChangeEvent --> mounter) entity (nameof LayoutFacet) world
        World.unsubscribeFacet5 (nameof handleLayout) (Entity.GridPosition.ChangeEvent --> mounter) entity (nameof LayoutFacet) world

    static let unsubscribeMountersChanges (entity : Entity) world =
        for mounter in World.getEntityMounters entity world do
            unsubscribeMounterChanges entity mounter world

    static let handleMount (evt : Event<MountData, Entity>) (world : World) =

        // re-perform layout whenever the mounter's place in it changes - these subscriptions must be made now, applied
        // to the world, so they're in effect from the mounting on, and undone on unmounting
        let entity = evt.Subscriber
        let mounter = evt.Data.Mounter
        World.subscribeFacetPlus Gen.id64 (nameof handleLayout) (Entity.Order.ChangeEvent --> mounter) entity (nameof LayoutFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof handleLayout) (Entity.LayoutOrder.ChangeEvent --> mounter) entity (nameof LayoutFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof handleLayout) (Entity.DockType.ChangeEvent --> mounter) entity (nameof LayoutFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof handleLayout) (Entity.GridPosition.ChangeEvent --> mounter) entity (nameof LayoutFacet) world |> ignore
        performLayout entity world
        Cascade

    static let handleUnmount (evt : Event<MountData, Entity>) (world : World) =

        // on the mounter's unmounting, undo its subscriptions so none pile up on the layout
        let entity = evt.Subscriber
        unsubscribeMounterChanges entity evt.Data.Mounter world
        performLayout entity world
        Cascade

    static let unsubscribeLayout (entity : Entity) world =
        unsubscribeMountersChanges entity world
        World.unsubscribeFacet5 (nameof handleMount) entity.MountEvent entity (nameof LayoutFacet) world
        World.unsubscribeFacet5 (nameof handleUnmount) entity.UnmountEvent entity (nameof LayoutFacet) world
        World.unsubscribeFacet5 (nameof handleLayoutPropertiesAffecting) (entity.ChangeEvent "LayoutPropertiesAffecting") entity (nameof LayoutFacet) world

    static member Properties =
        [define Entity.Layout Manual
         define Entity.LayoutMargin v2Zero
         define Entity.LayoutOrder 0
         define Entity.DockType DockCenter
         define Entity.GridPosition v2iZero]

    override this.Register (entity, world) =

        // OPTIMIZATION: using manual unsubscription (in Unregister, which also runs when the facet is removed) in
        // order to use less live objects for subscriptions.
        // OPTIMIZATION: using special LayoutPropertiesAffecting change event to reduce subscription count.
        performLayout entity world
        World.subscribeFacetPlus Gen.id64 (nameof handleMount) entity.MountEvent entity (nameof LayoutFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof handleUnmount) entity.UnmountEvent entity (nameof LayoutFacet) world |> ignore
        World.subscribeFacetPlus Gen.id64 (nameof handleLayoutPropertiesAffecting) (entity.ChangeEvent "LayoutPropertiesAffecting") entity (nameof LayoutFacet) world |> ignore

    override this.Unregister (entity, world) =
        unsubscribeLayout entity world

[<AutoOpen>]
module SkyBoxFacetExtensions =
    type Entity with
        member this.GetAmbientColor world : Color = this.Get (nameof this.AmbientColor) world
        member this.SetAmbientColor (value : Color) world = this.Set (nameof this.AmbientColor) value world
        member this.AmbientColor = lens (nameof this.AmbientColor) this this.GetAmbientColor this.SetAmbientColor
        member this.GetAmbientBrightness world : single = this.Get (nameof this.AmbientBrightness) world
        member this.SetAmbientBrightness (value : single) world = this.Set (nameof this.AmbientBrightness) value world
        member this.AmbientBrightness = lens (nameof this.AmbientBrightness) this this.GetAmbientBrightness this.SetAmbientBrightness
        member this.GetLightMappingType world : LightMappingType = this.Get (nameof this.LightMappingType) world
        member this.SetLightMappingType (value : LightMappingType) world = this.Set (nameof this.LightMappingType) value world
        member this.LightMappingType = lens (nameof this.LightMappingType) this this.GetLightMappingType this.SetLightMappingType
        member this.GetLightMapCutoff world : single = this.Get (nameof this.LightMapCutoff) world
        member this.SetLightMapCutoff (value : single) world = this.Set (nameof this.LightMapCutoff) value world
        member this.LightMapCutoff = lens (nameof this.LightMapCutoff) this this.GetLightMapCutoff this.SetLightMapCutoff
        member this.GetLightMapOriginOverride world : Vector3 option = this.Get (nameof this.LightMapOriginOverride) world
        member this.SetLightMapOriginOverride (value : Vector3 option) world = this.Set (nameof this.LightMapOriginOverride) value world
        member this.LightMapOriginOverride = lens (nameof this.LightMapOriginOverride) this this.GetLightMapOriginOverride this.SetLightMapOriginOverride
        member this.GetLightMapTemporal world : bool = this.Get (nameof this.LightMapTemporal) world
        member this.SetLightMapTemporal (value : bool) world = this.Set (nameof this.LightMapTemporal) value world
        member this.LightMapTemporal = lens (nameof this.LightMapTemporal) this this.GetLightMapTemporal this.SetLightMapTemporal
        member this.GetLightMapFacesPerFrame world : int = this.Get (nameof this.LightMapFacesPerFrame) world
        member this.SetLightMapFacesPerFrame (value : int) world = this.Set (nameof this.LightMapFacesPerFrame) value world
        member this.LightMapFacesPerFrame = lens (nameof this.LightMapFacesPerFrame) this this.GetLightMapFacesPerFrame this.SetLightMapFacesPerFrame
        member this.GetBrightness world : single = this.Get (nameof this.Brightness) world
        member this.SetBrightness (value : single) world = this.Set (nameof this.Brightness) value world
        member this.Brightness = lens (nameof this.Brightness) this this.GetBrightness this.SetBrightness
        member this.GetCubeMap world : CubeMap AssetTag = this.Get (nameof this.CubeMap) world
        member this.SetCubeMap (value : CubeMap AssetTag) world = this.Set (nameof this.CubeMap) value world
        member this.CubeMap = lens (nameof this.CubeMap) this this.GetCubeMap this.SetCubeMap
        member this.GetTimeOfDay world : single = this.Get (nameof this.TimeOfDay) world
        member this.SetTimeOfDay (value : single) world = this.Set (nameof this.TimeOfDay) value world
        member this.TimeOfDay = lens (nameof this.TimeOfDay) this this.GetTimeOfDay this.SetTimeOfDay
        member this.GetDayOfYear world : single = this.Get (nameof this.DayOfYear) world
        member this.SetDayOfYear (value : single) world = this.Set (nameof this.DayOfYear) value world
        member this.DayOfYear = lens (nameof this.DayOfYear) this this.GetDayOfYear this.SetDayOfYear
        member this.GetLatitude world : single = this.Get (nameof this.Latitude) world
        member this.SetLatitude (value : single) world = this.Set (nameof this.Latitude) value world
        member this.Latitude = lens (nameof this.Latitude) this this.GetLatitude this.SetLatitude
        member this.GetNorthYaw world : single = this.Get (nameof this.NorthYaw) world
        member this.SetNorthYaw (value : single) world = this.Set (nameof this.NorthYaw) value world
        member this.NorthYaw = lens (nameof this.NorthYaw) this this.GetNorthYaw this.SetNorthYaw
        member this.GetMoonPhase world : single = this.Get (nameof this.MoonPhase) world
        member this.SetMoonPhase (value : single) world = this.Set (nameof this.MoonPhase) value world
        member this.MoonPhase = lens (nameof this.MoonPhase) this this.GetMoonPhase this.SetMoonPhase
        member this.GetSunColor world : Color = this.Get (nameof this.SunColor) world
        member this.SetSunColor (value : Color) world = this.Set (nameof this.SunColor) value world
        member this.SunColor = lens (nameof this.SunColor) this this.GetSunColor this.SetSunColor
        member this.GetSunBrightness world : single = this.Get (nameof this.SunBrightness) world
        member this.SetSunBrightness (value : single) world = this.Set (nameof this.SunBrightness) value world
        member this.SunBrightness = lens (nameof this.SunBrightness) this this.GetSunBrightness this.SetSunBrightness
        member this.GetMoonBrightness world : single = this.Get (nameof this.MoonBrightness) world
        member this.SetMoonBrightness (value : single) world = this.Set (nameof this.MoonBrightness) value world
        member this.MoonBrightness = lens (nameof this.MoonBrightness) this this.GetMoonBrightness this.SetMoonBrightness
        member this.GetNightColor world : Color = this.Get (nameof this.NightColor) world
        member this.SetNightColor (value : Color) world = this.Set (nameof this.NightColor) value world
        member this.NightColor = lens (nameof this.NightColor) this this.GetNightColor this.SetNightColor
        member this.GetNightBrightness world : single = this.Get (nameof this.NightBrightness) world
        member this.SetNightBrightness (value : single) world = this.Set (nameof this.NightBrightness) value world
        member this.NightBrightness = lens (nameof this.NightBrightness) this this.GetNightBrightness this.SetNightBrightness
        member this.GetDuskColor world : Color = this.Get (nameof this.DuskColor) world
        member this.SetDuskColor (value : Color) world = this.Set (nameof this.DuskColor) value world
        member this.DuskColor = lens (nameof this.DuskColor) this this.GetDuskColor this.SetDuskColor
        member this.GetSun world : Entity Address = this.Get (nameof this.Sun) world
        member this.SetSun (value : Entity Address) world = this.Set (nameof this.Sun) value world
        member this.Sun = lens (nameof this.Sun) this this.GetSun this.SetSun
        member this.GetMoon world : Entity Address = this.Get (nameof this.Moon) world
        member this.SetMoon (value : Entity Address) world = this.Set (nameof this.Moon) value world
        member this.Moon = lens (nameof this.Moon) this this.GetMoon this.SetMoon
        
        /// Compute the directions toward the sun and the moon and the rotation of the stars at a time of day in hours, a
        /// day of the year, a latitude and a north yaw, and a phase of the moon.
        member this.ComputeCelestials world =
            Celestial.compute
                (this.GetTimeOfDay world)
                (this.GetDayOfYear world)
                (this.GetLatitude world)
                (this.GetNorthYaw world)
                (this.GetMoonPhase world)

        /// Drive the light standing in for the sun from its direction, tinting it by its transmittance, and shining it
        /// from no lower than the least light elevation so that its shadows stay short enough for what casts them to
        /// lie within its shadow's reach, showing it only while the sun is up.
        member this.DriveSunLight
            (sunDirection : Vector3)
            (sunColor : Color)
            (sunOpt : Entity option)
            (sunBrightness : single)
            (computeTransmittance : Vector3 -> Vector3) world =
            match sunOpt with
            | Some sun when sun.GetExists world ->
                let (color, brightness) = Celestial.computeLightColorAndBrightness sunColor sunBrightness (computeTransmittance sunDirection)
                sun.SetRotation (Celestial.computeLightRotation -(Celestial.clampLightElevation Constants.Environment.LightElevationMin sunDirection)) world
                sun.SetColor color world
                sun.SetBrightness brightness world
                sun.SetVisibleLocal (sunDirection.Y >= 0.0f) world
            | Some _ | None -> ()

        /// Drive the light standing in for the moon from its direction, tinting it by its transmittance and the
        /// fraction of it that is lit by the sun, and shining it from no lower than the least light elevation so that
        /// its shadows stay short enough for what casts them to lie within its shadow's reach, showing it only while
        /// the sun is down and the moon is up.
        member this.DriveMoonLight
            (sunDirection : Vector3)
            (moonDirection : Vector3)
            (moonBrightness : single)
            (moonOpt : Entity option)
            (computeTransmittance : Vector3 -> Vector3) world =
            match moonOpt with
            | Some moon when moon.GetExists world ->
                let litFraction = 0.5f * (1.0f - Vector3.Dot (sunDirection, moonDirection))
                let (color, brightness) = Celestial.computeLightColorAndBrightness Color.White (moonBrightness * litFraction) (computeTransmittance moonDirection)
                moon.SetRotation (Celestial.computeLightRotation -(Celestial.clampLightElevation Constants.Environment.LightElevationMin moonDirection)) world
                moon.SetColor color world
                moon.SetBrightness brightness world
                moon.SetVisibleLocal (sunDirection.Y < 0.0f && moonDirection.Y >= 0.0f) world
            | Some _ | None -> ()

/// Augments an entity with a sky box that dims and tints with its time of day and drives its sun and moon lights.
/// NOTE: where no light probe applies, the scene is lit by the light map of the sky alone with BakedLightMapping. With
/// StaticLightMapping, that's replaced with one of the sky and the static entities within LightMapCutoff of the eye,
/// or of any LightMapOriginOverride. With DynamicLightMapping, the non-static entities there are included as well.
/// Either captures LightMapFacesPerFrame of the light map's faces each frame, filtering it once all six are captured,
/// then fading it in, or replacing the previous one at once without LightMapTemporal. This costs time on every frame,
/// more so with more faces, though the light map then follows changes sooner. Counts that don't divide six evenly
/// capture only what's left of the six on the last frame. A count of 6 updates the light map entirely each frame,
/// leaving nothing to blend. A count of 0 captures it once, then holds it as is, however far the eye moves.
type SkyBoxFacet () =
    inherit Facet (false)

    // drive the sun and moon lights, tinting them through a default atmosphere since a sky box has none of its own
    static let driveLights (entity : Entity) world =
        let (sunDirection, moonDirection, _) = entity.ComputeCelestials world
        let properties = AtmosphereProperties.defaultProperties
        let computeTransmittance direction = AtmosphereProperties.computeTransmittance properties.GroundAltitude direction properties
        entity.DriveSunLight sunDirection (entity.GetSunColor world) (tryResolve (entity.GetSun world) entity) (entity.GetSunBrightness world) computeTransmittance world
        entity.DriveMoonLight sunDirection moonDirection (entity.GetMoonBrightness world) (tryResolve (entity.GetMoon world) entity) computeTransmittance world

    // compute the tint and brightness that daylight gives the sky box, warmest near the horizon at dusk and dawn
    static let computeDaylight (entity : Entity) world =
        let (sunDirection, _, _) = entity.ComputeCelestials world
        let smoothstep edge0 edge1 (x : single) =
            let t = Math.Clamp ((x - edge0) / (edge1 - edge0), 0.0f, 1.0f)
            t * t * (3.0f - 2.0f * t)
        let lerpColor (x : Color) (y : Color) (t : single) =
            Color (x.R + (y.R - x.R) * t, x.G + (y.G - x.G) * t, x.B + (y.B - x.B) * t, x.A + (y.A - x.A) * t)
        let daylight = smoothstep Constants.Environment.SkyBoxTwilightBegin Constants.Environment.SkyBoxTwilightEnd sunDirection.Y
        let dusk = 1.0f - smoothstep 0.0f Constants.Environment.SkyBoxDuskWidth (abs sunDirection.Y)
        let tint = lerpColor (lerpColor (entity.GetNightColor world) Color.White daylight) (entity.GetDuskColor world) dusk
        let nightBrightness = entity.GetNightBrightness world
        (tint, nightBrightness + (1.0f - nightBrightness) * daylight)

    static let handleSkyBoxChange (evt : Event<ChangeData, Entity>) world =
        driveLights evt.Subscriber world
        Cascade

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.AmbientColor Color.White
         define Entity.AmbientBrightness 1.0f
         define Entity.LightMappingType BakedLightMapping
         define Entity.LightMapCutoff Constants.Render.LightMapCutoffDefault
         define Entity.LightMapOriginOverride (None : Vector3 option)
         define Entity.LightMapTemporal true // whether the light map blends into each update over multiple frames
         define Entity.LightMapFacesPerFrame 1 // up to 6, with 0 holding the light map as is
         define Entity.Color Color.White
         define Entity.Brightness 1.0f
         define Entity.CubeMap Assets.Default.SkyBoxMap
         define Entity.TimeOfDay 10.0f // in hours, from 0 to 24
         define Entity.DayOfYear 172.0f // in days, from 0 to 365, with 172 being the northern summer solstice
         define Entity.Latitude 0.61086524f // from -pi/2 to pi/2
         define Entity.NorthYaw 0.0f // from -Z
         define Entity.MoonPhase 0.5f // from 0 to 1, with 0 being a new moon and 0.5 being a full moon
         define Entity.SunColor Color.White
         define Entity.SunBrightness Constants.Environment.SunBrightnessDefault
         define Entity.MoonBrightness Constants.Environment.MoonBrightnessDefault
         define Entity.NightColor (Color (0.35f, 0.45f, 0.75f, 1.0f)) // tints the sky box at night
         define Entity.NightBrightness Constants.Environment.NightBrightnessDefault
         define Entity.DuskColor (Color (1.0f, 0.55f, 0.35f, 1.0f)) // tints the sky box at dusk and dawn
         define Entity.Sun (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Sun"|])
         define Entity.Moon (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Moon"|])]

    override this.Register (entity, world) =
        World.sense (nameof handleSkyBoxChange) entity.TimeOfDay.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.DayOfYear.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.Latitude.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.NorthYaw.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.MoonPhase.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.SunColor.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.SunBrightness.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.MoonBrightness.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.Sun.ChangeEvent entity (nameof SkyBoxFacet) world
        World.sense (nameof handleSkyBoxChange) entity.Moon.ChangeEvent entity (nameof SkyBoxFacet) world

        // drive lights once the frame's entities have registered since the lights may register after this entity
        World.defer (fun world -> if entity.GetExists world then driveLights entity world) entity world

    override this.Update (entity, world) =

        // drive lights since their relations may resolve to lights created later
        driveLights entity world

    override this.Render (renderPass, entity, world) =
        let (tint, scalar) = computeDaylight entity world
        let color = entity.GetColor world
        World.enqueueRenderMessage3d
            (RenderSkyBox
                { AmbientColor = entity.GetAmbientColor world
                  AmbientBrightness = entity.GetAmbientBrightness world
                  CubeMapColor = Color (color.R * tint.R, color.G * tint.G, color.B * tint.B, color.A)
                  CubeMapBrightness = entity.GetBrightness world * scalar
                  CubeMap = entity.GetCubeMap world
                  RenderPass = renderPass })
            world

[<AutoOpen>]
module AtmosphereFacetExtensions =
    type Entity with
        member this.GetAtmosphereProperties world : AtmosphereProperties = this.Get (nameof this.AtmosphereProperties) world
        member this.SetAtmosphereProperties (value : AtmosphereProperties) world = this.Set (nameof this.AtmosphereProperties) value world
        member this.AtmosphereProperties = lens (nameof this.AtmosphereProperties) this this.GetAtmosphereProperties this.SetAtmosphereProperties
        member this.GetSunAngularRadius world : single = this.Get (nameof this.SunAngularRadius) world
        member this.SetSunAngularRadius (value : single) world = this.Set (nameof this.SunAngularRadius) value world
        member this.SunAngularRadius = lens (nameof this.SunAngularRadius) this this.GetSunAngularRadius this.SetSunAngularRadius
        member this.GetMoonAngularRadius world : single = this.Get (nameof this.MoonAngularRadius) world
        member this.SetMoonAngularRadius (value : single) world = this.Set (nameof this.MoonAngularRadius) value world
        member this.MoonAngularRadius = lens (nameof this.MoonAngularRadius) this this.GetMoonAngularRadius this.SetMoonAngularRadius
        member this.GetCloudCoverage world : single = this.Get (nameof this.CloudCoverage) world
        member this.SetCloudCoverage (value : single) world = this.Set (nameof this.CloudCoverage) value world
        member this.CloudCoverage = lens (nameof this.CloudCoverage) this this.GetCloudCoverage this.SetCloudCoverage
        member this.GetCloudVelocity world : Vector3 = this.Get (nameof this.CloudVelocity) world
        member this.SetCloudVelocity (value : Vector3) world = this.Set (nameof this.CloudVelocity) value world
        member this.CloudVelocity = lens (nameof this.CloudVelocity) this this.GetCloudVelocity this.SetCloudVelocity
        member this.GetCloudOffset world : Vector3 = this.Get (nameof this.CloudOffset) world
        member this.SetCloudOffset (value : Vector3) world = this.Set (nameof this.CloudOffset) value world
        member this.CloudOffset = lens (nameof this.CloudOffset) this this.GetCloudOffset this.SetCloudOffset
        member this.GetGroundHeight world : single = this.Get (nameof this.GroundHeight) world
        member this.SetGroundHeight (value : single) world = this.Set (nameof this.GroundHeight) value world
        member this.GroundHeight = lens (nameof this.GroundHeight) this this.GetGroundHeight this.SetGroundHeight

/// Augments an entity with a physically-based atmosphere that draws the sky, sun, moon, and stars in place of any sky
/// box, fogs the scene with aerial perspective, and drives its sun and moon lights as its time of day passes.
/// NOTE: see SkyBoxFacet for what LightMappingType, LightMapCutoff, LightMapOriginOverride, LightMapTemporal, and
/// LightMapFacesPerFrame do. With BakedLightMapping, its light map is rendered from the entity's position, or from any
/// LightMapOriginOverride.
type AtmosphereFacet () =
    inherit Facet (false)

    static let driveLights (entity : Entity) world =
        let (sunDirection, moonDirection, _) = entity.ComputeCelestials world
        let properties = AtmosphereProperties.defaultProperties
        let computeTransmittance direction = AtmosphereProperties.computeTransmittance properties.GroundAltitude direction properties
        entity.DriveSunLight sunDirection (entity.GetSunColor world) (tryResolve (entity.GetSun world) entity) (entity.GetSunBrightness world) computeTransmittance world
        entity.DriveMoonLight sunDirection moonDirection (entity.GetMoonBrightness world) (tryResolve (entity.GetMoon world) entity) computeTransmittance world

    static let handleAtmosphereChange (evt : Event<ChangeData, Entity>) world =
        driveLights evt.Subscriber world
        Cascade

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.AmbientColor Color.White // tints the atmosphere's light map, lighting where no probe applies
         define Entity.AmbientBrightness 1.0f // scales the atmosphere's light map, lighting where no probe applies
         define Entity.LightMappingType BakedLightMapping
         define Entity.LightMapCutoff Constants.Render.LightMapCutoffDefault
         define Entity.LightMapOriginOverride (None : Vector3 option)
         define Entity.LightMapTemporal true // whether the light map blends into each update over multiple frames
         define Entity.LightMapFacesPerFrame 1 // up to 6, with 0 holding the light map as is
         define Entity.AtmosphereProperties AtmosphereProperties.defaultProperties
         define Entity.TimeOfDay 10.0f // in hours, from 0 to 24
         define Entity.DayOfYear 172.0f // in days, from 0 to 365, with 172 being the northern summer solstice
         define Entity.Latitude 0.61086524f // from -pi/2 to pi/2
         define Entity.NorthYaw 0.0f // from -Z
         define Entity.MoonPhase 0.5f // from 0 to 1, with 0 being a new moon and 0.5 being a full moon
         define Entity.SunColor Color.White
         define Entity.SunBrightness Constants.Environment.SunBrightnessDefault
         define Entity.SunAngularRadius 0.01f // slightly above the real sun's for visibility
         define Entity.MoonBrightness Constants.Environment.MoonBrightnessDefault
         define Entity.MoonAngularRadius 0.01f
         define Entity.CloudCoverage 0.3f // from 0 to 1
         define Entity.CloudVelocity (v3 12.0f 9.0f 6.0f) // y evolving their shapes
         define Entity.CloudOffset v3Zero // how far the clouds have drifted along each axis
         define Entity.GroundHeight 0.0f // the scene height at which the atmosphere's ground lies
         define Entity.Sun (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Sun"|])
         define Entity.Moon (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Moon"|])]

    override this.Register (entity, world) =
        World.sense (nameof handleAtmosphereChange) entity.AtmosphereProperties.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.TimeOfDay.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.DayOfYear.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.Latitude.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.NorthYaw.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.MoonPhase.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.SunColor.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.SunBrightness.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.MoonBrightness.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.Sun.ChangeEvent entity (nameof AtmosphereFacet) world
        World.sense (nameof handleAtmosphereChange) entity.Moon.ChangeEvent entity (nameof AtmosphereFacet) world

        // drive lights once the frame's entities have registered since the lights may register after this entity
        World.defer (fun world -> if entity.GetExists world then driveLights entity world) entity world

    override this.PreUpdate (entity, world) =

        // drift the clouds by their velocity
        if entity.GetEnabled world then
            let gameDelta = if entity.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta
            entity.SetCloudOffset (entity.GetCloudOffset world + entity.GetCloudVelocity world * gameDelta.SecondsF) world

    override this.Update (entity, world) =

        // drive lights since their relations may resolve to lights created later
        driveLights entity world

    override this.Render (renderPass, entity, world) =
        let (sunDirection, moonDirection, starRotation) = entity.ComputeCelestials world
        let origin =
            match entity.GetLightMapOriginOverride world with
            | Some origin -> origin
            | None ->
                match entity.GetLightMappingType world with
                | BakedLightMapping -> entity.GetPosition world
                | StaticLightMapping | DynamicLightMapping -> World.getEye3dCenter world
        World.enqueueRenderMessage3d
            (RenderAtmosphere
                { Origin = origin
                  AmbientColor = entity.GetAmbientColor world
                  AmbientBrightness = entity.GetAmbientBrightness world
                  AtmosphereProperties = entity.GetAtmosphereProperties world
                  SunDirection = sunDirection
                  SunColor = entity.GetSunColor world
                  SunBrightness = entity.GetSunBrightness world
                  SunAngularRadius = entity.GetSunAngularRadius world
                  MoonDirection = moonDirection
                  MoonBrightness = entity.GetMoonBrightness world
                  MoonAngularRadius = entity.GetMoonAngularRadius world
                  StarRotation = starRotation
                  CloudCoverage = entity.GetCloudCoverage world
                  CloudOffset = entity.GetCloudOffset world
                  GroundHeight = entity.GetGroundHeight world
                  RenderPass = renderPass })
            world

[<AutoOpen>]
module RenderCacheExtensions =
    type Entity with

        // the variant and the group file path of an entity's cached render results, such as a light probe's light map or
        // a cascaded light's vista shadow, which aren't cached when it has no group file path
        member this.GetVariantName world : string = this.Get (nameof this.VariantName) world
        member this.SetVariantName (value : string) world = this.Set (nameof this.VariantName) value world
        member this.VariantName = lens (nameof this.VariantName) this this.GetVariantName this.SetVariantName
        member this.GetGroupFilePathOpt world : string option = this.Get (nameof this.GroupFilePathOpt) world
        member this.SetGroupFilePathOpt (value : string option) world = this.Set (nameof this.GroupFilePathOpt) value world
        member this.GroupFilePathOpt = lens (nameof this.GroupFilePathOpt) this this.GetGroupFilePathOpt this.SetGroupFilePathOpt

        /// Get the file path of the entity's cached render result in raw form for the given variant name, or None when
        /// the entity has no group file path and so isn't cached.
        member this.GetCacheFilePathOpt (variantName : string) world =
            match this.GetGroupFilePathOpt world with
            | Some groupFilePath -> Some (World.getCacheResourceFilePath groupFilePath this variantName)
            | None -> None

        /// Check that the entity's render result is cached in an existing file for its variant name.
        member this.GetCacheFileExists world =
            match this.GetCacheFilePathOpt (this.GetVariantName world) world with
            | Some filePath -> File.Exists filePath
            | None -> false

[<AutoOpen>]
module LightProbeFacetExtensions =
    type Entity with

        member this.GetExcludeGlobalLights world : bool = this.Get (nameof this.ExcludeGlobalLights) world
        member this.SetExcludeGlobalLights (value : bool) world = this.Set (nameof this.ExcludeGlobalLights) value world
        member this.ExcludeGlobalLights = lens (nameof this.ExcludeGlobalLights) this this.GetExcludeGlobalLights this.SetExcludeGlobalLights
        member this.GetProbeBounds world : Box3 = this.Get (nameof this.ProbeBounds) world
        member this.SetProbeBounds (value : Box3) world = this.Set (nameof this.ProbeBounds) value world
        member this.ProbeBounds = lens (nameof this.ProbeBounds) this this.GetProbeBounds this.SetProbeBounds
        member this.GetProbeBoundsCoupled world : bool = this.Get (nameof this.ProbeBoundsCoupled) world
        member this.SetProbeBoundsCoupled (value : bool) world = this.Set (nameof this.ProbeBoundsCoupled) value world
        member this.ProbeBoundsCoupled = lens (nameof this.ProbeBoundsCoupled) this this.GetProbeBoundsCoupled this.SetProbeBoundsCoupled
        member this.GetProbeStale world : bool = this.Get (nameof this.ProbeStale) world
        member this.SetProbeStale (value : bool) world = this.Set (nameof this.ProbeStale) value world
        member this.ProbeStale = lens (nameof this.ProbeStale) this this.GetProbeStale this.SetProbeStale

        /// Reset probe bounds around current probe position.
        member this.ResetProbeBounds world =
            let bounds =
                box3
                    (v3Dup Constants.Render.LightProbeSizeDefault * -0.5f + this.GetPosition world)
                    (v3Dup Constants.Render.LightProbeSizeDefault)
            this.SetProbeBounds bounds world

        /// Center probe position within its current bounds.
        member this.RecenterInProbeBounds world =
            let probeBounds = this.GetProbeBounds world
            if Option.isSome (this.GetMountOpt world)
            then this.SetPositionLocal probeBounds.Center world
            else this.SetPosition probeBounds.Center world
            this.SetProbeBounds probeBounds world // keep the bounds in place even when coupled

/// Augments an entity with a light probe.
type LightProbeFacet () =
    inherit Facet (false)

    static let handleProbeStaleChange (evt : Event<ChangeData, Entity>) world =
        if evt.Data.Value :?> bool then World.requestLightMapRender world
        Cascade

    static let handlePositionChange (evt : Event<ChangeData, Entity>) world =
        // NOTE: coupled bounds follow every probe move. uncoupled bounds still follow moves made by the probe's mount,
        // which are found by subscribing to the mount's position, rotation, and scale changes. each of those computes
        // the probe's resulting move from its mount's old and new value since the probe's position is computed as
        // rotation * (scale * positionLocal) + position. when rotation and scale change at once, the result is off by
        // the second-order term (rotationNew - rotationOld) * (scaleNew - scaleOld) * positionLocal. This kludge is
        // due to the unavailability of a previous value in a Transform change event.
        let entity = evt.Subscriber
        if entity.GetProbeBoundsCoupled world then
            let delta = (evt.Data.Value :?> Vector3) - (evt.Data.Previous :?> Vector3)
            entity.ProbeBounds.Map (fun bounds -> bounds.Translate delta) world
        Cascade

    static let handleMountPositionChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        if not (entity.GetProbeBoundsCoupled world) then
            let delta = (evt.Data.Value :?> Vector3) - (evt.Data.Previous :?> Vector3)
            entity.ProbeBounds.Map (fun bounds -> bounds.Translate delta) world
        Cascade

    static let handleMountRotationChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        if not (entity.GetProbeBoundsCoupled world) then
            match evt.Publisher with
            | :? Entity as mount ->
                let scaled = mount.GetScale world * entity.GetPositionLocal world
                let delta = scaled.Transform (evt.Data.Value :?> Quaternion) - scaled.Transform (evt.Data.Previous :?> Quaternion)
                entity.ProbeBounds.Map (fun bounds -> bounds.Translate delta) world
            | _ -> ()
        Cascade

    static let handleMountScaleChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        if not (entity.GetProbeBoundsCoupled world) then
            match evt.Publisher with
            | :? Entity as mount ->
                let rotation = mount.GetRotation world
                let positionLocal = entity.GetPositionLocal world
                let delta = ((evt.Data.Value :?> Vector3) * positionLocal).Transform rotation - ((evt.Data.Previous :?> Vector3) * positionLocal).Transform rotation
                entity.ProbeBounds.Map (fun bounds -> bounds.Translate delta) world
            | _ -> ()
        Cascade

    static let subscribeMount (entity : Entity) (mountOpt : Entity Address option) world =
        match Option.bind (flip tryResolve entity) mountOpt with
        | Some (mount : Entity) ->
            World.subscribeFacetPlus Gen.id64 (nameof handleMountPositionChange) mount.Position.ChangeEvent entity (nameof LightProbeFacet) world |> ignore
            World.subscribeFacetPlus Gen.id64 (nameof handleMountRotationChange) mount.Rotation.ChangeEvent entity (nameof LightProbeFacet) world |> ignore
            World.subscribeFacetPlus Gen.id64 (nameof handleMountScaleChange) mount.Scale.ChangeEvent entity (nameof LightProbeFacet) world |> ignore
        | None -> ()

    static let unsubscribeMount (entity : Entity) (mountOpt : Entity Address option) world =
        match Option.bind (flip tryResolve entity) mountOpt with
        | Some (mount : Entity) ->
            World.unsubscribeFacet5 (nameof handleMountPositionChange) mount.Position.ChangeEvent entity (nameof LightProbeFacet) world
            World.unsubscribeFacet5 (nameof handleMountRotationChange) mount.Rotation.ChangeEvent entity (nameof LightProbeFacet) world
            World.unsubscribeFacet5 (nameof handleMountScaleChange) mount.Scale.ChangeEvent entity (nameof LightProbeFacet) world
        | None -> ()

    static let handleMountOptChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        unsubscribeMount entity (evt.Data.Previous :?> Entity Address option) world
        subscribeMount entity (evt.Data.Value :?> Entity Address option) world
        Cascade

    static member Properties =
        [define Entity.Size (v3Dup 0.25f)
         define Entity.Presence Omnipresent
         define Entity.Static true
         define Entity.CastShadow false
         define Entity.AmbientColor Color.White
         define Entity.AmbientBrightness 1.0f
         define Entity.ExcludeGlobalLights false
         define Entity.ProbeBoundsCoupled false
         define Entity.ProbeBounds (box3 (v3Dup Constants.Render.LightProbeSizeDefault * -0.5f) (v3Dup Constants.Render.LightProbeSizeDefault))
         define Entity.ProbeStale true
         define Entity.VariantName ""
         define Entity.GroupFilePathOpt (None : string option)]

    override this.Register (entity, world) =
        World.sense (nameof handleProbeStaleChange) entity.ProbeStale.ChangeEvent entity (nameof LightProbeFacet) world
        World.sense (nameof handlePositionChange) entity.Position.ChangeEvent entity (nameof LightProbeFacet) world
        World.sense (nameof handleMountOptChange) entity.MountOpt.ChangeEvent entity (nameof LightProbeFacet) world
        subscribeMount entity (entity.GetMountOpt world) world // NOTE: unsubscribed in Unregister.
        if not (entity.GetCacheFileExists world) then entity.SetProbeStale true world
        if entity.GetProbeStale world then World.requestLightMapRender world

    override this.Unregister (entity, world) =
        unsubscribeMount entity (entity.GetMountOpt world) world

    override this.Render (renderPass, entity, world) =
        if not renderPass.IsShadowPass && not renderPass.IsObstructionPass then // a light probe never casts a shadow
            let id = entity.GetId world
            let enabled = entity.GetEnabled world
            let position = entity.GetPosition world
            let ambientColor = entity.GetAmbientColor world
            let ambientBrightness = entity.GetAmbientBrightness world
            let bounds = entity.GetProbeBounds world
            let lightMapFilePathOpt = entity.GetCacheFilePathOpt (entity.GetVariantName world) world
            let renderLightProbe =
                { LightProbeId = id
                  LightMapFilePathOpt = lightMapFilePathOpt
                  Enabled = enabled
                  Origin = position
                  AmbientColor = ambientColor
                  AmbientBrightness = ambientBrightness
                  Bounds = bounds
                  RenderPass = renderPass }
            World.enqueueRenderMessage3d (RenderLightProbe renderLightProbe) world

    override this.RayCast (ray, entity, world) =
        let intersectionOpt = ray.Intersects (entity.GetBounds world)
        [|Intersection.ofNullable intersectionOpt|]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 0.25f) v3Zero

    override this.Edit (op, entity, world) =
        match op with
        | AppendProperties append ->
            if ImGui.Button "Rerender Light Map" then entity.SetProbeStale true world // this isn't undoable
            if ImGui.Button "Recenter in Probe Bounds" then
                append.EditContext.Snapshot RencenterInProbeBounds world
                entity.RecenterInProbeBounds world
            if ImGui.Button "Reset Probe Bounds" then
                append.EditContext.Snapshot ResetProbeBounds world
                entity.ResetProbeBounds world
        | _ -> ()

/// 3D light operations.
[<RequireQualifiedAccess>]
module Light3dModule =

    /// Compute the origin for a directional light's shadow map, snapping it to texel-sized increments and offsetting
    /// it by its forward offset scalar.
    let getDirectionalLightOrigin (lightRotation : Quaternion) lightCutoff offsetForwardScalar (world : World) =

        // https://learn.microsoft.com/en-us/windows/win32/dxtecharts/common-techniques-to-improve-shadow-depth-maps?redirectedfrom=MSDN#moving-the-light-in-texel-sized-increments
        let shadowOrigin = world.Eye3dCenter
        let shadowForward = lightRotation.Down
        let shadowUp = shadowForward.OrthonormalUp
        let shadowView = Matrix4x4.CreateLookAt (v3Zero, shadowForward, shadowUp)
        let shadowWidth = max lightCutoff (Constants.Render.NearPlaneDistanceInterior * 2.0f) * 2.0f
        let shadowTexelSize = shadowWidth / single world.GeometryViewport.ShadowTextureResolution.X
        let originShadow = shadowOrigin + world.Eye3dRotation.Forward * offsetForwardScalar
        let originShadow = originShadow.Transform shadowView
        let originShadow =
            v3
                (floor (originShadow.X / shadowTexelSize) * shadowTexelSize)
                (floor (originShadow.Y / shadowTexelSize) * shadowTexelSize)
                originShadow.Z
        originShadow.Transform shadowView.Inverted

[<AutoOpen>]
module Light3dFacetExtensions =
    type Entity with
        member this.GetAttenuationLinear world : single = this.Get (nameof this.AttenuationLinear) world
        member this.SetAttenuationLinear (value : single) world = this.Set (nameof this.AttenuationLinear) value world
        member this.AttenuationLinear = lens (nameof this.AttenuationLinear) this this.GetAttenuationLinear this.SetAttenuationLinear
        member this.GetAttenuationQuadratic world : single = this.Get (nameof this.AttenuationQuadratic) world
        member this.SetAttenuationQuadratic (value : single) world = this.Set (nameof this.AttenuationQuadratic) value world
        member this.AttenuationQuadratic = lens (nameof this.AttenuationQuadratic) this this.GetAttenuationQuadratic this.SetAttenuationQuadratic
        member this.GetAutoAttenuate world : bool = this.Get (nameof this.AutoAttenuate) world
        member this.SetAutoAttenuate (value : bool) world = this.Set (nameof this.AutoAttenuate) value world
        member this.AutoAttenuate = lens (nameof this.AutoAttenuate) this this.GetAutoAttenuate this.SetAutoAttenuate
        member this.GetSpecularity world : single = this.Get (nameof this.Specularity) world
        member this.SetSpecularity (value : single) world = this.Set (nameof this.Specularity) value world
        member this.Specularity = lens (nameof this.Specularity) this this.GetSpecularity this.SetSpecularity
        member this.GetLightCutoff world : single = this.Get (nameof this.LightCutoff) world
        member this.SetLightCutoff (value : single) world = this.Set (nameof this.LightCutoff) value world
        member this.LightCutoff = lens (nameof this.LightCutoff) this this.GetLightCutoff this.SetLightCutoff
        member this.GetLightType world : LightType = this.Get (nameof this.LightType) world
        member this.SetLightType (value : LightType) world = this.Set (nameof this.LightType) value world
        member this.LightType = lens (nameof this.LightType) this this.GetLightType this.SetLightType
        member this.GetShadowingType world : ShadowingType = this.Get (nameof this.ShadowingType) world
        member this.SetShadowingType (value : ShadowingType) world = this.Set (nameof this.ShadowingType) value world
        member this.ShadowingType = lens (nameof this.ShadowingType) this this.GetShadowingType this.SetShadowingType
        member this.GetDesireFog world : bool = this.Get (nameof this.DesireFog) world
        member this.SetDesireFog (value : bool) world = this.Set (nameof this.DesireFog) value world
        member this.DesireFog = lens (nameof this.DesireFog) this this.GetDesireFog this.SetDesireFog
        member this.GetOcclusionFade world : bool = this.Get (nameof this.OcclusionFade) world
        member this.SetOcclusionFade (value : bool) world = this.Set (nameof this.OcclusionFade) value world
        member this.OcclusionFade = lens (nameof this.OcclusionFade) this this.GetOcclusionFade this.SetOcclusionFade
        member this.GetTerrain world : Entity Address = this.Get (nameof this.Terrain) world
        member this.SetTerrain (value : Entity Address) world = this.Set (nameof this.Terrain) value world
        member this.Terrain = lens (nameof this.Terrain) this this.GetTerrain this.SetTerrain
        member this.GetVistaBounds world : Box3 = this.Get (nameof this.VistaBounds) world
        member this.SetVistaBounds (value : Box3) world = this.Set (nameof this.VistaBounds) value world
        member this.VistaBounds = lens (nameof this.VistaBounds) this this.GetVistaBounds this.SetVistaBounds
        member this.GetVistaShadowsStale world : bool = this.Get (nameof this.VistaShadowsStale) world
        member this.SetVistaShadowsStale (value : bool) world = this.Set (nameof this.VistaShadowsStale) value world
        member this.VistaShadowsStale = lens (nameof this.VistaShadowsStale) this this.GetVistaShadowsStale this.SetVistaShadowsStale

        /// Compute the origin from which the light shines and casts its shadow. Directional and cascaded lights are
        /// centered about the eye rather than their entity's position.
        member this.ComputeLightOrigin world =
            match this.GetLightType world with
            | PointLight _ | SpotLight (_, _, _) -> this.GetPosition world
            | DirectionalLight offsetForwardScalar ->
                Light3dModule.getDirectionalLightOrigin (this.GetRotation world) (this.GetLightCutoff world) offsetForwardScalar world
            | CascadedLight -> world.Eye3dCenter

        member this.ComputeShadowView world =
            match this.GetLightType world with
            | PointLight _ ->
                Matrix4x4.CreateTranslation (-this.ComputeLightOrigin world)
            | SpotLight (_, _, _) | DirectionalLight _ | CascadedLight ->
                let shadowOrigin = this.ComputeLightOrigin world
                let shadowRotation = this.GetRotation world
                let shadowForward = shadowRotation.Down
                let shadowUp = shadowForward.OrthonormalUp
                let shadowView = Matrix4x4.CreateLookAt (shadowOrigin, shadowOrigin + shadowForward, shadowUp)
                shadowView

        member this.ComputeShadowProjection world =
            match this.GetLightType world with
            | PointLight _ ->
                let shadowCutoff = max (this.GetLightCutoff world) (Constants.Render.NearPlaneDistanceInterior * 2.0f)
                Matrix4x4.CreateOrthographic (shadowCutoff * 2.0f, shadowCutoff * 2.0f, -shadowCutoff, shadowCutoff)
            | SpotLight (_, _, coneOuter) ->
                let shadowFov = max (min coneOuter Constants.Render.ShadowFovMax) 0.01f
                let shadowCutoff = max (this.GetLightCutoff world) (Constants.Render.NearPlaneDistanceInterior * 2.0f)
                Matrix4x4.CreatePerspectiveFieldOfView (shadowFov, 1.0f, Constants.Render.NearPlaneDistanceInterior, shadowCutoff)
            | DirectionalLight _ | CascadedLight ->
                let shadowCutoff = max (this.GetLightCutoff world) (Constants.Render.NearPlaneDistanceInterior * 2.0f)
                Matrix4x4.CreateOrthographic (shadowCutoff * 2.0f, shadowCutoff * 2.0f, -shadowCutoff, shadowCutoff)

        member this.ComputeShadowFrustum world =
            let shadowView = this.ComputeShadowView world
            let shadowProjection = this.ComputeShadowProjection world
            Frustum (shadowView * shadowProjection)

        /// Compute the frustum of a cone of the given outer angle shining from the light, as a spot light's shadow
        /// frustum would be.
        member this.ComputeConeFrustum (coneOuter : single) world =
            let coneOrigin = this.ComputeLightOrigin world
            let coneForward = (this.GetRotation world).Down
            let coneView = Matrix4x4.CreateLookAt (coneOrigin, coneOrigin + coneForward, coneForward.OrthonormalUp)
            let coneFov = max (min coneOuter Constants.Render.ShadowFovMax) 0.01f
            let coneCutoff = max (this.GetLightCutoff world) (Constants.Render.NearPlaneDistanceInterior * 2.0f)
            let coneProjection = Matrix4x4.CreatePerspectiveFieldOfView (coneFov, 1.0f, Constants.Render.NearPlaneDistanceInterior, coneCutoff)
            Frustum (coneView * coneProjection)

        /// Compute the view, projection, and cull frustum of a cascaded light's vista shadow, which covers the given bounds
        /// as seen along the light. The cull frustum reaches toward the light as far as the exterior can be seen so that
        /// casters between the light and the bounds are gathered, then pancaked onto the near plane.
        member this.ComputeVistaShadow (vistaBounds : Box3) world =
            let vistaForward = (this.GetRotation world).Down
            let vistaUp = vistaForward.OrthonormalUp
            let vistaCenter = vistaBounds.Center
            let vistaView = Matrix4x4.CreateLookAt (vistaCenter, vistaCenter + vistaForward, vistaUp)
            let mutable vistaMin = v3Dup Single.MaxValue
            let mutable vistaMax = v3Dup Single.MinValue
            for corner in vistaBounds.Corners do
                let cornerView = corner.Transform vistaView
                vistaMin <- Vector3.Min (vistaMin, cornerView)
                vistaMax <- Vector3.Max (vistaMax, cornerView)
            let vistaDepthNear = -vistaMax.Z // the view looks down negative z
            let vistaDepthFar = // keeping some depth for flat bounds seen straight along the light
                max (-vistaMin.Z) (vistaDepthNear + Constants.Render.NearPlaneDistanceInterior)
            let vistaProjection = Matrix4x4.CreateOrthographicOffCenter (vistaMin.X, vistaMax.X, vistaMin.Y, vistaMax.Y, vistaDepthNear, vistaDepthFar)
            let vistaCullProjection =
                Matrix4x4.CreateOrthographicOffCenter
                    (vistaMin.X, vistaMax.X, vistaMin.Y, vistaMax.Y, vistaDepthNear - Constants.Render.FarPlaneDistanceExterior, vistaDepthFar)
            struct (vistaView, vistaProjection, Frustum (vistaView * vistaCullProjection))

        /// Set a light's attenuation so that it falls off to its cutoff in proportion to its brightness.
        member this.NormalizeAttenuation world =
            let brightness = this.GetBrightness world
            let lightCutoff = this.GetLightCutoff world
            if brightness > 0.0f && lightCutoff > 0.0f then
                this.SetAttenuationLinear (1.0f / (brightness * lightCutoff)) world
                this.SetAttenuationQuadratic (1.0f / (brightness * lightCutoff * lightCutoff)) world

/// Augments an entity with a 3d light.
/// NOTE: a cascaded light that's shadowing renders a vista shadow from static casters, covering its terrain's vista
/// bounds override or else its terrain's whole extent, or its own vista bounds only when it has no terrain, when it's
/// created and otherwise only upon request (such as by Rerender Vista Shadows in Gaia, which changing any of those
/// bounds or the lighting config's vista shadow exponent also calls for), shadowing a static scene past its cascades so
/// that its light cutoff can be small. A vista shadow is rendered and used only while the renderer config and lighting
/// config both enable it.
type Light3dFacet () =
    inherit Facet (false)

    static let handleLightingChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let brightness = entity.GetBrightness world
        let lightCutoff = entity.GetLightCutoff world
        let world =
            if entity.GetAutoAttenuate world && brightness > 0.0f && lightCutoff > 0.0f then
                entity.SetAttenuationLinear (1.0f / (brightness * lightCutoff)) world
                entity.SetAttenuationQuadratic (1.0f / (brightness * lightCutoff * lightCutoff)) world
                world
            else world
        let size = v3Dup (lightCutoff * 2.0f)
        entity.SetSize size world
        Cascade

    static let handleLightTypeChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        match entity.GetLightType world with
        | DirectionalLight _ ->
            entity.SetPresence Omnipresent world
            entity.SetStatic true world
        | CascadedLight ->
            entity.SetPresence Omnipresent world
            entity.SetStatic true world
            entity.SetVistaShadowsStale true world
            World.requestVistaShadowRender world // requested directly since its vista shadows may already be stale
        | PointLight _ | SpotLight (_, _, _) -> ()
        Cascade

    static let handleShadowingTypeChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        let shadowingType = entity.GetShadowingType world
        if  shadowingType.IsShadowing &&
            (entity.GetLightType world).IsCascadedLight &&
            entity.GetVistaShadowsStale world then
            World.requestVistaShadowRender world // its vista shadow is left stale while it isn't shadowing
        Cascade

    static let handleVisibleChange (evt : Event<ChangeData, Entity>) world =
        let entity = evt.Subscriber
        if evt.Data.Value :?> bool && (entity.GetLightType world).IsCascadedLight then
            entity.SetVistaShadowsStale true world
            World.requestVistaShadowRender world // requested directly since its vista shadows may already be stale
        Cascade

    static let handleVistaShadowsStaleChange (evt : Event<ChangeData, Entity>) world =
        if evt.Data.Value :?> bool then World.requestVistaShadowRender world
        Cascade

    static member Properties =
        [define Entity.Size (v3Dup (Constants.Render.LightCutoffDefault * 2.0f))
         define Entity.Static true
         define Entity.CastShadow false
         define Entity.Color Color.White
         define Entity.Brightness Constants.Render.BrightnessDefault
         define Entity.AttenuationLinear Constants.Render.AttenuationLinearDefault
         define Entity.AttenuationQuadratic Constants.Render.AttenuationQuadraticDefault
         define Entity.AutoAttenuate true
         define Entity.Specularity 1.0f
         define Entity.LightCutoff Constants.Render.LightCutoffDefault
         define Entity.LightType (PointLight (0.0f, None))
         define Entity.ShadowingType NoShadowing
         define Entity.DesireFog false
         define Entity.OcclusionFade true
         define Entity.Terrain (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Terrain"|])
         define Entity.VistaBounds Constants.Render.VistaBoundsDefault
         define Entity.VistaShadowsStale true
         define Entity.VariantName ""
         define Entity.GroupFilePathOpt (None : string option)]

    override this.Register (entity, world) =
        World.sense (nameof handleLightingChange) entity.Brightness.ChangeEvent entity (nameof Light3dFacet) world
        World.sense (nameof handleLightingChange) entity.LightCutoff.ChangeEvent entity (nameof Light3dFacet) world
        World.sense (nameof handleLightTypeChange) entity.LightType.ChangeEvent entity (nameof Light3dFacet) world
        World.sense (nameof handleShadowingTypeChange) entity.ShadowingType.ChangeEvent entity (nameof Light3dFacet) world
        World.sense (nameof handleVisibleChange) entity.Visible.ChangeEvent entity (nameof Light3dFacet) world
        World.sense (nameof handleVistaShadowsStaleChange) entity.VistaShadowsStale.ChangeEvent entity (nameof Light3dFacet) world
        if (entity.GetLightType world).IsCascadedLight then
            if not (entity.GetCacheFileExists world) then entity.SetVistaShadowsStale true world
            if entity.GetVistaShadowsStale world then World.requestVistaShadowRender world

    override this.Render (renderPass, entity, world) =
        if not renderPass.IsShadowPass && not renderPass.IsObstructionPass then // a light never casts a shadow
            let lightId = entity.GetId world
            let rotation = entity.GetRotation world
            let lightCutoff = entity.GetLightCutoff world
            let lightType = entity.GetLightType world
            let origin = entity.ComputeLightOrigin world
            let direction = rotation.Down
            let color = entity.GetColor world
            let brightness = entity.GetBrightness world
            let attenuationLinear = entity.GetAttenuationLinear world
            let attenuationQuadratic = entity.GetAttenuationQuadratic world
            let specularity = entity.GetSpecularity world
            let shadowingType = entity.GetShadowingType world
            let desireFog = entity.GetDesireFog world
            let vistaShadowFilePathOpt = if lightType.IsCascadedLight then entity.GetCacheFilePathOpt (entity.GetVariantName world) world else None

            // when occlusion fading in the normal pass, fade the light's brightness from the start of the fade to nothing
            // at its presence's limit distance from the eye, so that it dims out rather than popping out when culled
            let fade =
                match renderPass with
                | NormalPass when entity.GetOcclusionFade world ->
                    let limitDistanceOpt =
                        match entity.GetPresence world with
                        | Interior -> ValueSome Constants.Render.FarPlaneDistanceInterior
                        | Exterior -> ValueSome Constants.Render.FarPlaneDistanceExterior
                        | Omnipresent -> ValueNone
                    match limitDistanceOpt with
                    | ValueSome limitDistance when limitDistance > 0.0f ->
                        let fadeStart = limitDistance * Constants.Render.LightOcclusionFadeStart
                        let distance = (origin - world.Eye3dCenter).Magnitude
                        if distance <= fadeStart then 1.0f
                        elif distance >= limitDistance then 0.0f
                        else (limitDistance - distance) / (limitDistance - fadeStart)
                    | ValueSome _ | ValueNone -> 1.0f
                | _ -> 1.0f

            // render unless faded out
            if fade > 0.0f then
                World.enqueueRenderMessage3d
                    (RenderLight3d
                        { LightId = lightId
                          Origin = origin
                          Rotation = rotation
                          Direction = direction
                          Color = color
                          Brightness = brightness * fade
                          AttenuationLinear = attenuationLinear
                          AttenuationQuadratic = attenuationQuadratic
                          Specularity = specularity
                          LightCutoff = lightCutoff
                          LightType = lightType
                          ShadowingType = shadowingType
                          DesireFog = desireFog
                          VistaShadowFilePathOpt = vistaShadowFilePathOpt
                          RenderPass = renderPass })
                    world

    override this.RayCast (ray, entity, world) =
        let boundsSize = v3Dup 0.25f
        let bounds = box3 (entity.GetPosition world - boundsSize * 0.5f) boundsSize
        let intersectionOpt = ray.Intersects bounds
        [|Intersection.ofNullable intersectionOpt|]

    override this.GetAttributesInferred (entity, world) =
        let lightCutoff = entity.GetLightCutoff world
        let size = v3Dup (lightCutoff * 2.0f)
        AttributesInferred.important size v3Zero

    override this.Edit (op, entity, world) =
        match op with
        | AppendProperties ap ->
            if (entity.GetLightType world).IsLocalLight && ImGuiNET.ImGui.Button "Normalize Attenutation" then
                ap.EditContext.Snapshot NormalizeAttenuation world
                entity.NormalizeAttenuation world
            if (entity.GetLightType world).IsCascadedLight && ImGuiNET.ImGui.Button "Rerender Vista Shadows" then
                entity.SetVistaShadowsStale true world // this isn't undoable
        | ViewportOverlay _ ->
            let frustum =
                match entity.GetLightType world with
                | PointLight (_, Some (_, coneOuter)) -> entity.ComputeConeFrustum coneOuter world
                | PointLight (_, None) | SpotLight (_, _, _) | DirectionalLight _ | CascadedLight -> entity.ComputeShadowFrustum world
            for segment in frustum.Segments do
                World.imGuiSegment3d segment 1.0f Color.Yellow world
        | _ -> ()

[<AutoOpen>]
module StaticBillboardFacetExtensions =
    type Entity with
        member this.GetMaterial world : Material = this.Get (nameof this.Material) world
        member this.SetMaterial (value : Material) world = this.Set (nameof this.Material) value world
        member this.Material = lens (nameof this.Material) this this.GetMaterial this.SetMaterial
        member this.GetMaterialProperties world : MaterialProperties = this.Get (nameof this.MaterialProperties) world
        member this.SetMaterialProperties (value : MaterialProperties) world = this.Set (nameof this.MaterialProperties) value world
        member this.MaterialProperties = lens (nameof this.MaterialProperties) this this.GetMaterialProperties this.SetMaterialProperties
        member this.GetRenderStyle world : RenderStyle = this.Get (nameof this.RenderStyle) world
        member this.SetRenderStyle (value : RenderStyle) world = this.Set (nameof this.RenderStyle) value world
        member this.RenderStyle = lens (nameof this.RenderStyle) this this.GetRenderStyle this.SetRenderStyle
        member this.GetShadowOffset world : single = this.Get (nameof this.ShadowOffset) world
        member this.SetShadowOffset (value : single) world = this.Set (nameof this.ShadowOffset) value world
        member this.ShadowOffset = lens (nameof this.ShadowOffset) this this.GetShadowOffset this.SetShadowOffset
        member this.GetOrientUp world : bool = this.Get(nameof this.OrientUp) world
        member this.SetOrientUp (value : bool) world = this.Set(nameof this.OrientUp) value world
        member this.OrientUp = lens (nameof this.OrientUp) this this.GetOrientUp this.SetOrientUp
        member this.GetPlanar world : bool = this.Get(nameof this.Planar) world
        member this.SetPlanar (value : bool) world = this.Set(nameof this.Planar) value world
        member this.Planar = lens (nameof this.Planar) this this.GetPlanar this.SetPlanar

/// Augments an entity with a static billboard.
type StaticBillboardFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.InsetOpt None
         define Entity.Material Material.defaultMaterial
         define Entity.MaterialProperties MaterialProperties.defaultProperties
         define Entity.RenderStyle Deferred
         define Entity.ShadowOffset Constants.Engine.BillboardShadowOffsetDefault
         define Entity.OrientUp true
         define Entity.Planar true]

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        let shadowObstructs = castShadow && transform.ShadowObstructs
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let affineMatrix = transform.AffineMatrix
            let static_ = transform.Static
            let presence = transform.Presence
            let insetOpt = entity.GetInsetOpt world
            let material = entity.GetMaterial world
            let properties = entity.GetMaterialProperties world
            let shadowOffset = entity.GetShadowOffset world
            let orientUp = entity.GetOrientUp world
            let planar = entity.GetPlanar world
            let renderType =
                match entity.GetRenderStyle world with
                | Deferred -> DeferredRenderType
                | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            World.renderBillboardFast (&affineMatrix, castShadow, static_, presence, ValueOption.ofOption insetOpt, orientUp, planar, material, properties, shadowOffset, renderType, renderPass, world)

    override this.RayCast (ray, entity, world) =
        // TODO: P1: intersect against oriented quad rather than bounds.
        let bounds = entity.GetBounds world
        let intersectionOpt = ray.Intersects bounds
        [|Intersection.ofNullable intersectionOpt|]

[<AutoOpen>]
module StaticDecalFacetExtensions =
    type Entity with
        member this.GetAlbedoEnabled world : bool = this.Get (nameof this.AlbedoEnabled) world
        member this.SetAlbedoEnabled (value : bool) world = this.Set (nameof this.AlbedoEnabled) value world
        member this.AlbedoEnabled = lens (nameof this.AlbedoEnabled) this this.GetAlbedoEnabled this.SetAlbedoEnabled
        member this.GetMaterialEnabled world : bool = this.Get (nameof this.MaterialEnabled) world
        member this.SetMaterialEnabled (value : bool) world = this.Set (nameof this.MaterialEnabled) value world
        member this.MaterialEnabled = lens (nameof this.MaterialEnabled) this this.GetMaterialEnabled this.SetMaterialEnabled
        member this.GetNormalEnabled world : bool = this.Get (nameof this.NormalEnabled) world
        member this.SetNormalEnabled (value : bool) world = this.Set (nameof this.NormalEnabled) value world
        member this.NormalEnabled = lens (nameof this.NormalEnabled) this this.GetNormalEnabled this.SetNormalEnabled
        member this.GetDecalSort world : int = this.Get (nameof this.DecalSort) world
        member this.SetDecalSort (value : int) world = this.Set (nameof this.DecalSort) value world
        member this.DecalSort = lens (nameof this.DecalSort) this this.GetDecalSort this.SetDecalSort

/// Augments an entity with a static decal, projected along its box's local -z onto the static surfaces within the box.
type StaticDecalFacet () =
    inherit Facet (false)

    static let getBoundsMatrix (entity : Entity) world =
        let mutable transform = entity.GetTransform world
        Matrix4x4.CreateScale transform.Size * Matrix4x4.CreateTranslation transform.Offset * transform.AffineMatrix

    static member Properties =
        [define Entity.Size Constants.Engine.DecalSizeDefault
         define Entity.InsetOpt None
         define Entity.Material
            { Material.empty with
                AlbedoImageOpt = ValueSome Assets.Default.DecalAlbedo
                RoughnessImageOpt = ValueSome Assets.Default.DecalRoughness
                NormalImageOpt = ValueSome Assets.Default.DecalNormal }
         define Entity.MaterialProperties MaterialProperties.defaultProperties
         define Entity.AlbedoEnabled true
         define Entity.MaterialEnabled true
         define Entity.NormalEnabled true
         define Entity.DecalSort 0]

    override this.Render (renderPass, entity, world) =
        if not renderPass.IsShadowPass && not renderPass.IsObstructionPass then
            World.enqueueRenderMessage3d
                (RenderDecal
                    { ModelMatrix = getBoundsMatrix entity world
                      Presence = entity.GetPresence world
                      InsetOpt = entity.GetInsetOpt world
                      Material = entity.GetMaterial world
                      MaterialProperties = entity.GetMaterialProperties world
                      AlbedoEnabled = entity.GetAlbedoEnabled world
                      MaterialEnabled = entity.GetMaterialEnabled world
                      NormalEnabled = entity.GetNormalEnabled world
                      DecalSort = entity.GetDecalSort world
                      RenderPass = renderPass })
                world

    override this.RayCast (ray, entity, world) =
        let boundsMatrix = getBoundsMatrix entity world
        let rayBounds = ray.Transform (Matrix4x4.Invert boundsMatrix |> snd)
        let intersectionOpt = rayBounds.Intersects (box3 (v3Dup -0.5f) v3One)
        if intersectionOpt.HasValue then
            let pointBounds = rayBounds.Origin + rayBounds.Direction * intersectionOpt.Value
            let point = pointBounds.Transform boundsMatrix
            [|Hit (point - ray.Origin).Magnitude|]
        else [|Miss|]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.DecalSizeDefault v3Zero

    override this.Edit (op, entity, world) =
        match op with
        | ViewportOverlay _ ->
            let boundsMatrix = getBoundsMatrix entity world
            for segment in (box3 (v3Dup -0.5f) v3One).Segments do
                let segment = segment3 (segment.A.Transform boundsMatrix) (segment.B.Transform boundsMatrix)
                World.imGuiSegment3d segment 1.0f Color.Yellow world
        | _ -> ()

/// Augments an entity with an animated decal, projected along its box's local -z onto the static surfaces within the
/// box.
type AnimatedDecalFacet () =
    inherit Facet (false)

    static let getBoundsMatrix (entity : Entity) world =
        let mutable transform = entity.GetTransform world
        Matrix4x4.CreateScale transform.Size * Matrix4x4.CreateTranslation transform.Offset * transform.AffineMatrix

    static member Properties =
        [define Entity.Size Constants.Engine.DecalSizeDefault
         define Entity.CelSize (Vector2 (32.0f, 32.0f))
         define Entity.CelCount 16
         define Entity.CelRun 4
         define Entity.AnimationTime GameTime.zero
         define Entity.AnimationDelay (GameTime.ofSeconds (1.0 / 15.0))
         define Entity.AnimationStride 1
         define Entity.Material
            { Material.empty with
                AlbedoImageOpt = ValueSome Assets.Default.DecalAlbedo
                RoughnessImageOpt = ValueSome Assets.Default.DecalRoughness
                NormalImageOpt = ValueSome Assets.Default.DecalNormal }
         define Entity.MaterialProperties MaterialProperties.defaultProperties
         define Entity.AlbedoEnabled true
         define Entity.MaterialEnabled true
         define Entity.NormalEnabled true
         define Entity.DecalSort 0]

    override this.PreUpdate (entity, world) =
        entity.SetAnimationTime (entity.GetAnimationTime world + entity.GetAnimationDelta world) world

    override this.Render (renderPass, entity, world) =
        if not renderPass.IsShadowPass && not renderPass.IsObstructionPass then
            World.enqueueRenderMessage3d
                (RenderDecal
                    { ModelMatrix = getBoundsMatrix entity world
                      Presence = entity.GetPresence world
                      InsetOpt = entity.TryComputeCelInset world
                      Material = entity.GetMaterial world
                      MaterialProperties = entity.GetMaterialProperties world
                      AlbedoEnabled = entity.GetAlbedoEnabled world
                      MaterialEnabled = entity.GetMaterialEnabled world
                      NormalEnabled = entity.GetNormalEnabled world
                      DecalSort = entity.GetDecalSort world
                      RenderPass = renderPass })
                world

    override this.RayCast (ray, entity, world) =
        let boundsMatrix = getBoundsMatrix entity world
        let rayBounds = ray.Transform (Matrix4x4.Invert boundsMatrix |> snd)
        let intersectionOpt = rayBounds.Intersects (box3 (v3Dup -0.5f) v3One)
        if intersectionOpt.HasValue then
            let pointBounds = rayBounds.Origin + rayBounds.Direction * intersectionOpt.Value
            let point = pointBounds.Transform boundsMatrix
            [|Hit (point - ray.Origin).Magnitude|]
        else [|Miss|]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.DecalSizeDefault v3Zero

    override this.Edit (op, entity, world) =
        match op with
        | ViewportOverlay _ ->
            let boundsMatrix = getBoundsMatrix entity world
            for segment in (box3 (v3Dup -0.5f) v3One).Segments do
                let segment = segment3 (segment.A.Transform boundsMatrix) (segment.B.Transform boundsMatrix)
                World.imGuiSegment3d segment 1.0f Color.Yellow world
        | _ -> ()

/// Augments an entity with an animated billboard.
type AnimatedBillboardFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.ShadowObstructs false
         define Entity.CelSize (Vector2 (32.0f, 32.0f))
         define Entity.CelCount 16
         define Entity.CelRun 4
         define Entity.AnimationTime GameTime.zero
         define Entity.AnimationDelay (GameTime.ofSeconds (1.0 / 15.0))
         define Entity.AnimationStride 1
         define Entity.Material Material.defaultMaterial
         define Entity.MaterialProperties MaterialProperties.defaultProperties
         define Entity.RenderStyle Deferred
         define Entity.ShadowOffset Constants.Engine.BillboardShadowOffsetDefault
         define Entity.OrientUp true
         define Entity.Planar true]

    override this.PreUpdate (entity, world) =
        entity.SetAnimationTime (entity.GetAnimationTime world + entity.GetAnimationDelta world) world

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        let shadowObstructs = castShadow && transform.ShadowObstructs
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let affineMatrix = transform.AffineMatrix
            let static_ = transform.Static
            let presence = transform.Presence
            let insetOpt = entity.TryComputeCelInset world
            let material = entity.GetMaterial world
            let properties = entity.GetMaterialProperties world
            let shadowOffset = entity.GetShadowOffset world
            let orientUp = entity.GetOrientUp world
            let planar = entity.GetPlanar world
            let renderType =
                match entity.GetRenderStyle world with
                | Deferred -> DeferredRenderType
                | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            World.renderBillboardFast (&affineMatrix, castShadow, static_, presence, ValueOption.ofOption insetOpt, orientUp, planar, material, properties, shadowOffset, renderType, renderPass, world)

    override this.RayCast (ray, entity, world) =
        // TODO: P1: intersect against oriented quad rather than bounds.
        let bounds = entity.GetBounds world
        let intersectionOpt = ray.Intersects bounds
        [|Intersection.ofNullable intersectionOpt|]

[<AutoOpen>]
module BasicStaticBillboardEmitterFacetExtensions =
    type Entity with
        member this.GetEmitterMaterial world : Material = this.Get (nameof this.EmitterMaterial) world
        member this.SetEmitterMaterial (value : Material) world = this.Set (nameof this.EmitterMaterial) value world
        member this.EmitterMaterial = lens (nameof this.EmitterMaterial) this this.GetEmitterMaterial this.SetEmitterMaterial
        member this.GetEmitterMaterialProperties world : MaterialProperties = this.Get (nameof this.EmitterMaterialProperties) world
        member this.SetEmitterMaterialProperties (value : MaterialProperties) world = this.Set (nameof this.EmitterMaterialProperties) value world
        member this.EmitterMaterialProperties = lens (nameof this.EmitterMaterialProperties) this this.GetEmitterMaterialProperties this.SetEmitterMaterialProperties
        member this.GetEmitterCastShadow world : bool = this.Get (nameof this.EmitterCastShadow) world
        member this.SetEmitterCastShadow (value : bool) world = this.Set (nameof this.EmitterCastShadow) value world
        member this.EmitterCastShadow = lens (nameof this.EmitterCastShadow) this this.GetEmitterCastShadow this.SetEmitterCastShadow
        member this.GetEmitterShadowOffset world : single = this.Get (nameof this.EmitterShadowOffset) world
        member this.SetEmitterShadowOffset (value : single) world = this.Set (nameof this.EmitterShadowOffset) value world
        member this.EmitterShadowOffset = lens (nameof this.EmitterShadowOffset) this this.GetEmitterShadowOffset this.SetEmitterShadowOffset
        member this.GetEmitterRenderStyle world : RenderStyle = this.Get (nameof this.EmitterRenderStyle) world
        member this.SetEmitterRenderStyle (value : RenderStyle) world = this.Set (nameof this.EmitterRenderStyle) value world
        member this.EmitterRenderStyle = lens (nameof this.EmitterRenderStyle) this this.GetEmitterRenderStyle this.SetEmitterRenderStyle

/// Augments an entity with basic static billboard emitter.
type BasicStaticBillboardEmitterFacet () =
    inherit Facet (false)

    static let tryMakeEmitter (entity : Entity) (world : World) =
        World.tryMakeEmitter
            (entity.GetEmitterTime world)
            (entity.GetEmitterLifeTimeOpt world)
            (entity.GetParticleLifeTimeMaxOpt world)
            (entity.GetParticleRate world)
            (entity.GetParticleMax world)
            (entity.GetEmitterStyle world)
            world
        |> Option.map cast<Particles.BasicStaticBillboardEmitter>

    static let makeEmitter entity world =
        match tryMakeEmitter entity world with
        | Some emitter ->
            let mutable transform = entity.GetTransform world
            let renderType = match entity.GetEmitterRenderStyle world with Deferred -> DeferredRenderType | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            { emitter with
                Body =
                    { Position = transform.Position
                      Scale = transform.Scale
                      Angles = transform.Angles
                      LinearVelocity = v3Zero
                      AngularVelocity = v3Zero
                      Restitution = Constants.Particles.RestitutionDefault }
                Absolute = transform.Absolute
                Material = entity.GetEmitterMaterial world
                ParticleSeed = entity.GetBasicParticleSeed world
                Constraint = entity.GetEmitterConstraint world
                RenderType = renderType }
        | None ->
            Particles.BasicStaticBillboardEmitter.makeEmpty
                (entity.GetEmitterTime world)
                (entity.GetEmitterLifeTimeOpt world)
                (entity.GetParticleLifeTimeMaxOpt world)
                (entity.GetParticleRate world)
                (entity.GetParticleMax world)

    static let mapParticleSystem mapper (entity : Entity) world =
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = mapper particleSystem
        entity.SetParticleSystem particleSystem world

    static let mapEmitter mapper (entity : Entity) world =
        mapParticleSystem (fun particleSystem ->
            match Map.tryFind typeof<Particles.BasicStaticBillboardEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticBillboardEmitter as emitter) ->
                let emitter = mapper emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticBillboardEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem)
            entity world

    static let rec processOutput output entity world =
        match output with
        | Particles.OutputEmitter (name, emitter) -> mapParticleSystem (fun ps -> { ps with Emitters = Map.add name emitter ps.Emitters }) entity world
        | Particles.Outputs outputs -> for output in outputs do processOutput output entity world

    static let handleEmitterMaterialChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterMaterial = evt.Data.Value :?> Material
        mapEmitter (fun emitter -> if emitter.Material <> emitterMaterial then { emitter with Material = emitterMaterial } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterMaterialPropertiesChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterMaterialProperties = evt.Data.Value :?> MaterialProperties
        mapEmitter (fun emitter -> if emitter.MaterialProperties <> emitterMaterialProperties then { emitter with MaterialProperties = emitterMaterialProperties } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterShadowOffsetChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterShadowOffset = evt.Data.Value :?> single
        mapEmitter (fun emitter -> if emitter.ShadowOffset <> emitterShadowOffset then { emitter with ShadowOffset = emitterShadowOffset } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterRenderStyleChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterRenderStyle = evt.Data.Value :?> RenderStyle
        let emitterRenderType = match emitterRenderStyle with Deferred -> DeferredRenderType | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
        mapEmitter (fun emitter -> if emitter.RenderType <> emitterRenderType then { emitter with RenderType = emitterRenderType } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterLifeTimeOptChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterLifeTimeOpt = evt.Data.Value :?> GameTime
        mapEmitter (fun emitter -> if emitter.Life.LifeTimeOpt <> emitterLifeTimeOpt then { emitter with Life = { emitter.Life with LifeTimeOpt = emitterLifeTimeOpt }} else emitter) evt.Subscriber world
        Cascade

    static let handleParticleLifeTimeMaxOptChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleLifeTimeMaxOpt = evt.Data.Value :?> GameTime
        mapEmitter (fun emitter -> if emitter.ParticleLifeTimeMaxOpt <> particleLifeTimeMaxOpt then { emitter with ParticleLifeTimeMaxOpt = particleLifeTimeMaxOpt } else emitter) evt.Subscriber world
        Cascade

    static let handleParticleRateChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleRate = evt.Data.Value :?> single
        mapEmitter (fun emitter -> if emitter.ParticleRate <> particleRate then { emitter with ParticleRate = particleRate } else emitter) evt.Subscriber world
        Cascade

    static let handleParticleMaxChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleMax = evt.Data.Value :?> int
        mapEmitter (fun emitter -> if emitter.ParticleRing.Length <> particleMax then Particles.BasicStaticBillboardEmitter.resize particleMax emitter else emitter) evt.Subscriber world
        Cascade

    static let handleBasicParticleSeedChange (evt : Event<ChangeData, Entity>) (world : World) =
        let particleSeed = evt.Data.Value :?> Particles.BasicParticle
        mapEmitter (fun emitter -> if emitter.ParticleSeed <> particleSeed then { emitter with ParticleSeed = particleSeed } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterConstraintChange (evt : Event<ChangeData, Entity>) (world : World) =
        let emitterConstraint = evt.Data.Value :?> Particles.Constraint
        mapEmitter (fun emitter -> if emitter.Constraint <> emitterConstraint then { emitter with Constraint = emitterConstraint } else emitter) evt.Subscriber world
        Cascade

    static let handleEmitterStyleChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let emitter = makeEmitter entity world
        mapEmitter (constant emitter) entity world
        Cascade

    static let handlePositionChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let particleSystem = entity.GetParticleSystem world
        let particleSystem =
            match Map.tryFind typeof<Particles.BasicStaticBillboardEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticBillboardEmitter as emitter) ->
                let position = entity.GetPosition world
                let emitter =
                    if emitter.Body.Position <> position
                    then { emitter with Body = { emitter.Body with Position = position }}
                    else emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticBillboardEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem
        entity.SetParticleSystem particleSystem world
        Cascade

    static let handleRotationChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let particleSystem = entity.GetParticleSystem world
        let particleSystem =
            match Map.tryFind typeof<Particles.BasicStaticBillboardEmitter>.Name particleSystem.Emitters with
            | Some (:? Particles.BasicStaticBillboardEmitter as emitter) ->
                let angles = entity.GetAngles world
                let emitter =
                    if emitter.Body.Angles <> angles
                    then { emitter with Body = { emitter.Body with Angles = angles }}
                    else emitter
                { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticBillboardEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
            | _ -> particleSystem
        entity.SetParticleSystem particleSystem world
        Cascade

    static member Properties =
        [define Entity.SelfDestruct false
         define Entity.EmitterMaterial Material.defaultMaterial
         define Entity.EmitterMaterialProperties MaterialProperties.defaultProperties
         define Entity.EmitterTime GameTime.zero
         define Entity.EmitterLifeTimeOpt GameTime.zero
         define Entity.ParticleLifeTimeMaxOpt (GameTime.ofSeconds 1.0)
         define Entity.ParticleRate (match Constants.GameTime.DesiredFrameRate with DynamicFrameRate _ -> 60.0f | StaticFrameRate _ -> 1.0f)
         define Entity.ParticleMax 60
         define Entity.BasicParticleSeed { Life = Particles.Life.make GameTime.zero (GameTime.ofSeconds 1.0); Body = Particles.Body.defaultBody; Size = v3Dup 0.25f; Offset = v3Zero; Inset = box2Zero; Color = Color.One; Emission = Color.Zero; Flip = Unflipped }
         define Entity.EmitterConstraint Particles.Constraint.empty
         define Entity.EmitterStyle "BasicStaticBillboardEmitter"
         define Entity.EmitterRenderStyle Deferred
         define Entity.EmitterCastShadow true
         define Entity.EmitterShadowOffset Constants.Engine.ParticleShadowOffsetDefault
         nonPersistent Entity.ParticleSystem Particles.ParticleSystem.empty]

    override this.Register (entity, world) =
        let emitter = makeEmitter entity world
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = { particleSystem with Emitters = Map.add typeof<Particles.BasicStaticBillboardEmitter>.Name (emitter :> Particles.Emitter) particleSystem.Emitters }
        entity.SetParticleSystem particleSystem world
        World.sense (nameof handlePositionChange) entity.Position.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleRotationChange) entity.Rotation.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterMaterialChange) entity.EmitterMaterial.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterMaterialPropertiesChange) entity.EmitterMaterialProperties.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterShadowOffsetChange) entity.EmitterShadowOffset.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterRenderStyleChange) entity.EmitterRenderStyle.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterLifeTimeOptChange) entity.EmitterLifeTimeOpt.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleParticleLifeTimeMaxOptChange) entity.ParticleLifeTimeMaxOpt.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleParticleRateChange) entity.ParticleRate.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleParticleMaxChange) entity.ParticleMax.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleBasicParticleSeedChange) entity.BasicParticleSeed.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterConstraintChange) entity.EmitterConstraint.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world
        World.sense (nameof handleEmitterStyleChange) entity.EmitterStyle.ChangeEvent entity (nameof BasicStaticBillboardEmitterFacet) world

    override this.Unregister (entity, world) =
        let particleSystem = entity.GetParticleSystem world
        let particleSystem = { particleSystem with Emitters = Map.remove typeof<Particles.BasicStaticBillboardEmitter>.Name particleSystem.Emitters }
        entity.SetParticleSystem particleSystem world

    override this.PreUpdate (entity, world) =
        entity.SetEmitterTime (entity.GetEmitterTime world + entity.GetEmitterDelta world) world

    override this.Update (entity, world) =
        if entity.GetEnabled world then
            let emitterTime = entity.GetEmitterTime world
            let emitterDelta = entity.GetEmitterDelta world
            let particleSystem = entity.GetParticleSystem world
            let (particleSystem, output) = Particles.ParticleSystem.run emitterDelta emitterTime particleSystem
            entity.SetParticleSystem particleSystem world
            processOutput output entity world

    override this.Render (renderPass, entity, world) =
        let castShadow = entity.GetEmitterCastShadow world
        let shadowObstructs = castShadow && entity.GetShadowObstructs world
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let emitterTime = entity.GetEmitterTime world
            let presence = entity.GetPresence world
            let particleSystem = entity.GetParticleSystem world
            let particlesMessages =
                particleSystem
                |> Particles.ParticleSystem.toParticlesDescriptors emitterTime
                |> List.map (fun descriptor ->
                    match descriptor with
                    | Particles.BillboardParticlesDescriptor descriptor ->
                        let emitterMaterial = entity.GetEmitterMaterial world
                        let material =
                            { AlbedoImageOpt = match emitterMaterial.AlbedoImageOpt with ValueSome albedoImage -> ValueSome albedoImage | ValueNone -> descriptor.Material.AlbedoImageOpt
                              RoughnessImageOpt = match emitterMaterial.RoughnessImageOpt with ValueSome roughnessImage -> ValueSome roughnessImage | ValueNone -> descriptor.Material.RoughnessImageOpt
                              MetallicImageOpt = match emitterMaterial.MetallicImageOpt with ValueSome metallicImage -> ValueSome metallicImage | ValueNone -> descriptor.Material.MetallicImageOpt
                              AmbientOcclusionImageOpt = match emitterMaterial.AmbientOcclusionImageOpt with ValueSome ambientOcclusionImage -> ValueSome ambientOcclusionImage | ValueNone -> descriptor.Material.AmbientOcclusionImageOpt
                              EmissionImageOpt = match emitterMaterial.EmissionImageOpt with ValueSome emissionImage -> ValueSome emissionImage | ValueNone -> descriptor.Material.EmissionImageOpt
                              NormalImageOpt = match emitterMaterial.NormalImageOpt with ValueSome normalImage -> ValueSome normalImage | ValueNone -> descriptor.Material.NormalImageOpt
                              SubdermalImageOpt = match emitterMaterial.SubdermalImageOpt with ValueSome subdermalImage -> ValueSome subdermalImage | ValueNone -> descriptor.Material.SubdermalImageOpt
                              FinenessImageOpt = match emitterMaterial.FinenessImageOpt with ValueSome finenessImage -> ValueSome finenessImage | ValueNone -> descriptor.Material.FinenessImageOpt
                              ScatterImageOpt = match emitterMaterial.ScatterImageOpt with ValueSome scatterImage -> ValueSome scatterImage | ValueNone -> descriptor.Material.ScatterImageOpt
                              SharedImage0Opt = match emitterMaterial.SharedImage0Opt with ValueSome sharedImage0 -> ValueSome sharedImage0 | ValueNone -> descriptor.Material.SharedImage0Opt
                              SharedImage1Opt = match emitterMaterial.SharedImage1Opt with ValueSome sharedImage1 -> ValueSome sharedImage1 | ValueNone -> descriptor.Material.SharedImage1Opt
                              SharedImage2Opt = match emitterMaterial.SharedImage2Opt with ValueSome sharedImage2 -> ValueSome sharedImage2 | ValueNone -> descriptor.Material.SharedImage2Opt
                              UserDefinedImage0Opt = match emitterMaterial.UserDefinedImage0Opt with ValueSome userDefinedImage -> ValueSome userDefinedImage | ValueNone -> descriptor.Material.UserDefinedImage0Opt
                              UserDefinedImage1Opt = match emitterMaterial.UserDefinedImage1Opt with ValueSome userDefinedImage -> ValueSome userDefinedImage | ValueNone -> descriptor.Material.UserDefinedImage1Opt
                              UserDefinedImage2Opt = match emitterMaterial.UserDefinedImage2Opt with ValueSome userDefinedImage -> ValueSome userDefinedImage | ValueNone -> descriptor.Material.UserDefinedImage2Opt
                              CullModeOpt = match emitterMaterial.CullModeOpt with ValueSome cullMode -> ValueSome cullMode | ValueNone -> descriptor.Material.CullModeOpt
                              ClippedOpt = match emitterMaterial.ClippedOpt with ValueSome clipped -> ValueSome clipped | ValueNone -> descriptor.Material.ClippedOpt
                              DepthTestOpt = match emitterMaterial.DepthTestOpt with ValueSome depthTest -> ValueSome depthTest | ValueNone -> descriptor.Material.DepthTestOpt
                              DepthWriteOpt = match emitterMaterial.DepthWriteOpt with ValueSome depthWrite -> ValueSome depthWrite | ValueNone -> descriptor.Material.DepthWriteOpt
                              BlendOpt = match emitterMaterial.BlendOpt with ValueSome blend -> ValueSome blend | ValueNone -> descriptor.Material.BlendOpt
                              PipelineNameOpt = match emitterMaterial.PipelineNameOpt with ValueSome pipelineName -> ValueSome pipelineName | ValueNone -> descriptor.Material.PipelineNameOpt }
                        let emitterProperties = entity.GetEmitterMaterialProperties world
                        let properties =
                            { AlbedoOpt = match emitterProperties.AlbedoOpt with ValueSome albedo -> ValueSome albedo | ValueNone -> descriptor.MaterialProperties.AlbedoOpt
                              RoughnessOpt = match emitterProperties.RoughnessOpt with ValueSome roughness -> ValueSome roughness | ValueNone -> descriptor.MaterialProperties.RoughnessOpt
                              MetallicOpt = match emitterProperties.MetallicOpt with ValueSome metallic -> ValueSome metallic | ValueNone -> descriptor.MaterialProperties.MetallicOpt
                              AmbientOcclusionOpt = match emitterProperties.AmbientOcclusionOpt with ValueSome ambientOcclusion -> ValueSome ambientOcclusion | ValueNone -> descriptor.MaterialProperties.AmbientOcclusionOpt
                              EmissionOpt = match emitterProperties.EmissionOpt with ValueSome emission -> ValueSome emission | ValueNone -> descriptor.MaterialProperties.EmissionOpt
                              IgnoreLightMapsOpt = match emitterProperties.IgnoreLightMapsOpt with ValueSome ignoreLightMaps -> ValueSome ignoreLightMaps | ValueNone -> descriptor.MaterialProperties.IgnoreLightMapsOpt
                              AnisotropyOpt = match emitterProperties.AnisotropyOpt with ValueSome anisotropy -> ValueSome anisotropy | ValueNone -> descriptor.MaterialProperties.AnisotropyOpt
                              OpaqueDistanceOpt = ValueNone
                              FinenessOffsetOpt = match emitterProperties.FinenessOffsetOpt with ValueSome finenessOffset -> ValueSome finenessOffset | ValueNone -> descriptor.MaterialProperties.FinenessOffsetOpt
                              ScatterTypeOpt = match emitterProperties.ScatterTypeOpt with ValueSome scatterType -> ValueSome scatterType | ValueNone -> descriptor.MaterialProperties.ScatterTypeOpt
                              SpecularScalarOpt = match emitterProperties.SpecularScalarOpt with ValueSome specularScalar -> ValueSome specularScalar | ValueNone -> descriptor.MaterialProperties.SpecularScalarOpt
                              SubsurfaceCutoffOpt = match emitterProperties.SubsurfaceCutoffOpt with ValueSome subsurfaceCutoff -> ValueSome subsurfaceCutoff | ValueNone -> descriptor.MaterialProperties.SubsurfaceCutoffOpt
                              SubsurfaceCutoffMarginOpt = match emitterProperties.SubsurfaceCutoffMarginOpt with ValueSome subsurfaceCutoffMargin -> ValueSome subsurfaceCutoffMargin | ValueNone -> descriptor.MaterialProperties.SubsurfaceCutoffMarginOpt
                              RefractiveIndexOpt = match emitterProperties.RefractiveIndexOpt with ValueSome refractiveIndex -> ValueSome refractiveIndex | ValueNone -> descriptor.MaterialProperties.RefractiveIndexOpt
                              SharedSetting0Opt = match emitterProperties.SharedSetting0Opt with ValueSome sharedSetting0 -> ValueSome sharedSetting0 | ValueNone -> descriptor.MaterialProperties.SharedSetting0Opt
                              SharedSetting1Opt = match emitterProperties.SharedSetting1Opt with ValueSome sharedSetting1 -> ValueSome sharedSetting1 | ValueNone -> descriptor.MaterialProperties.SharedSetting1Opt
                              SharedSetting2Opt = match emitterProperties.SharedSetting2Opt with ValueSome sharedSetting2 -> ValueSome sharedSetting2 | ValueNone -> descriptor.MaterialProperties.SharedSetting2Opt
                              SharedSetting3Opt = match emitterProperties.SharedSetting3Opt with ValueSome sharedSetting3 -> ValueSome sharedSetting3 | ValueNone -> descriptor.MaterialProperties.SharedSetting3Opt
                              SharedSetting4Opt = match emitterProperties.SharedSetting4Opt with ValueSome sharedSetting4 -> ValueSome sharedSetting4 | ValueNone -> descriptor.MaterialProperties.SharedSetting4Opt
                              SharedSetting5Opt = match emitterProperties.SharedSetting5Opt with ValueSome sharedSetting5 -> ValueSome sharedSetting5 | ValueNone -> descriptor.MaterialProperties.SharedSetting5Opt
                              SharedSetting6Opt = match emitterProperties.SharedSetting6Opt with ValueSome sharedSetting6 -> ValueSome sharedSetting6 | ValueNone -> descriptor.MaterialProperties.SharedSetting6Opt
                              SharedSetting7Opt = match emitterProperties.SharedSetting7Opt with ValueSome sharedSetting7 -> ValueSome sharedSetting7 | ValueNone -> descriptor.MaterialProperties.SharedSetting7Opt
                              UserDefinedSetting0Opt = match emitterProperties.UserDefinedSetting0Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting0Opt
                              UserDefinedSetting1Opt = match emitterProperties.UserDefinedSetting1Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting1Opt
                              UserDefinedSetting2Opt = match emitterProperties.UserDefinedSetting2Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting2Opt
                              UserDefinedSetting3Opt = match emitterProperties.UserDefinedSetting3Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting3Opt
                              UserDefinedSetting4Opt = match emitterProperties.UserDefinedSetting4Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting4Opt
                              UserDefinedSetting5Opt = match emitterProperties.UserDefinedSetting5Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting5Opt
                              UserDefinedSetting6Opt = match emitterProperties.UserDefinedSetting6Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting6Opt
                              UserDefinedSetting7Opt = match emitterProperties.UserDefinedSetting7Opt with ValueSome userDefinedSetting -> ValueSome userDefinedSetting | ValueNone -> descriptor.MaterialProperties.UserDefinedSetting7Opt }
                        Some
                            (RenderBillboardParticles
                                { CastShadow = castShadow
                                  Presence = presence
                                  Material = material
                                  MaterialProperties = properties
                                  ShadowOffset = descriptor.ShadowOffset
                                  Particles = descriptor.Particles
                                  RenderType = descriptor.RenderType
                                  RenderPass = renderPass })
                    | _ -> None)
                |> List.definitize
            World.enqueueRenderMessages3d particlesMessages world

    override this.RayCast (ray, entity, world) =
        let intersectionOpt = ray.Intersects (entity.GetBounds world)
        [|Intersection.ofNullable intersectionOpt|]

[<AutoOpen>]
module StaticModelFacetExtensions =
    type Entity with
        member this.GetStaticModel world : StaticModel AssetTag = this.Get (nameof this.StaticModel) world
        member this.SetStaticModel (value : StaticModel AssetTag) world = this.Set (nameof this.StaticModel) value world
        member this.StaticModel = lens (nameof this.StaticModel) this this.GetStaticModel this.SetStaticModel

/// Augments an entity with a static model.
type StaticModelFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.InsetOpt None
         define Entity.Material Material.empty
         define Entity.MaterialProperties MaterialProperties.empty
         define Entity.RenderStyle Deferred
         define Entity.StaticModel Assets.Default.StaticModel]

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        let shadowObstructs = castShadow && transform.ShadowObstructs
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let affineMatrix = transform.AffineMatrix
            let static_ = transform.Static
            let presence = transform.Presence
            let bounds = transform.Bounds3d
            let insetOpt = ValueOption.ofOption (entity.GetInsetOpt world)
            let material = entity.GetMaterial world
            let properties = entity.GetMaterialProperties world
            let staticModel = entity.GetStaticModel world
            let renderType =
                match entity.GetRenderStyle world with
                | Deferred -> DeferredRenderType
                | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            World.renderStaticModelFast (&affineMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, staticModel, renderType, renderPass, world)

    override this.GetAttributesInferred (entity, world) =
        let staticModel = entity.GetStaticModel world
        match Metadata.tryGetStaticModelMetadata staticModel with
        | ValueSome staticModelMetadata ->
            let bounds = staticModelMetadata.Bounds
            AttributesInferred.important bounds.Size bounds.Center
        | ValueNone -> base.GetAttributesInferred (entity, world)

    override this.RayCast (ray, entity, world) =
        let affineMatrix = entity.GetAffineMatrix world
        let inverseMatrix = Matrix4x4.Invert affineMatrix |> snd
        let rayEntity = ray.Transform inverseMatrix
        match Metadata.tryGetStaticModelMetadata (entity.GetStaticModel world) with
        | ValueSome staticModelMetadata ->
            let intersectionses =
                Array.map (fun (surface : Vulkan.PhysicallyBasedSurface) ->
                    let geometry = surface.PhysicallyBasedGeometry
                    let (_, inverse) = Matrix4x4.Invert surface.SurfaceMatrix
                    let raySurface = rayEntity.Transform inverse
                    let boundsIntersectionOpt = raySurface.Intersects geometry.Bounds
                    if boundsIntersectionOpt.HasValue then
                        let intersections = raySurface.Intersects (geometry.Indices, geometry.Vertices)
                        if Seq.notEmpty intersections then
                            intersections
                            |> Seq.map snd'
                            |> Seq.map (fun intersectionEntity -> rayEntity.Origin + rayEntity.Direction * intersectionEntity)
                            |> Seq.map (fun pointEntity -> pointEntity.Transform affineMatrix)
                            |> Seq.map (fun point -> Hit (point - ray.Origin).Magnitude)
                            |> Seq.toArray
                        else [|Miss|]
                    else [|Miss|])
                    staticModelMetadata.Surfaces
            Array.concat intersectionses
        | ValueNone -> [|Miss|]

[<AutoOpen>]
module StaticModelSurfaceFacetExtensions =
    type Entity with
        member this.GetSurfaceIndex world : int = this.Get (nameof this.SurfaceIndex) world
        member this.SetSurfaceIndex (value : int) world = this.Set (nameof this.SurfaceIndex) value world
        member this.SurfaceIndex = lens (nameof this.SurfaceIndex) this this.GetSurfaceIndex this.SetSurfaceIndex

/// Augments an entity with an indexed static model surface.
type StaticModelSurfaceFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.InsetOpt None
         define Entity.Material Material.empty
         define Entity.MaterialProperties MaterialProperties.defaultProperties
         define Entity.RenderStyle Deferred
         define Entity.StaticModel Assets.Default.StaticModel
         define Entity.SurfaceIndex 0]

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        let shadowObstructs = castShadow && transform.ShadowObstructs
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let affineMatrix = transform.AffineMatrix
            let static_ = transform.Static
            let presence = transform.Presence
            let bounds = transform.Bounds3d
            let insetOpt = Option.toValueOption (entity.GetInsetOpt world)
            let material = entity.GetMaterial world
            let properties = entity.GetMaterialProperties world
            let staticModel = entity.GetStaticModel world
            let surfaceIndex = entity.GetSurfaceIndex world
            let renderType =
                match entity.GetRenderStyle world with
                | Deferred -> DeferredRenderType
                | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            World.renderStaticModelSurfaceFast (&affineMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, staticModel, surfaceIndex, renderType, renderPass, world)

    override this.GetAttributesInferred (entity, world) =
        match Metadata.tryGetStaticModelMetadata (entity.GetStaticModel world) with
        | ValueSome staticModelMetadata ->
            let surfaceIndex = entity.GetSurfaceIndex world
            if surfaceIndex > -1 && surfaceIndex < staticModelMetadata.Surfaces.Length then
                let bounds = staticModelMetadata.Surfaces[surfaceIndex].SurfaceBounds
                AttributesInferred.important bounds.Size bounds.Center
            else base.GetAttributesInferred (entity, world)
        | ValueNone -> base.GetAttributesInferred (entity, world)

    override this.RayCast (ray, entity, world) =
        let rayEntity = ray.Transform (Matrix4x4.Invert (entity.GetAffineMatrix world) |> snd)
        match Metadata.tryGetStaticModelMetadata (entity.GetStaticModel world) with
        | ValueSome staticModelMetadata ->
            let surfaceIndex = entity.GetSurfaceIndex world
            if surfaceIndex < staticModelMetadata.Surfaces.Length then
                let surface = staticModelMetadata.Surfaces[surfaceIndex]
                let geometry = surface.PhysicallyBasedGeometry
                let boundsIntersectionOpt = rayEntity.Intersects geometry.Bounds
                if boundsIntersectionOpt.HasValue then
                    let intersections = Array.ofSeq (rayEntity.Intersects (geometry.Indices, geometry.Vertices))
                    if Array.notEmpty intersections
                    then Array.map (snd' >> Hit) intersections
                    else [|Miss|]
                else [|Miss|]
            else [|Miss|]
        | ValueNone -> [|Miss|]

[<AutoOpen>]
module StaticModelSurfaceFacetExtensions2 =

    type Entity with

        /// Attempt to get the currently assigned albedo image, looking it up from metadata when unassigned.
        member this.TryGetAlbedoImage world =
            if this.Has<StaticModelSurfaceFacet> world then
                let material = this.GetMaterial world
                match material.AlbedoImageOpt with
                | ValueSome _ as albedoImageOpt -> albedoImageOpt
                | ValueNone ->
                    let staticModel = this.GetStaticModel world
                    match Metadata.tryGetStaticModelMetadata staticModel with
                    | ValueSome metadata ->
                        let surfaceIndex = this.GetSurfaceIndex world
                        let surface = metadata.Surfaces[surfaceIndex]
                        match Metadata.tryGetStaticModelAlbedoImage surface.SurfaceMaterialIndex staticModel with
                        | ValueSome _ as albedoImageOpt -> albedoImageOpt
                        | ValueNone -> ValueNone
                    | ValueNone -> ValueNone
            else ValueNone

        /// Attempt to get the currently assigned albedo image asset name, looking it up from metadata when unassigned.
        /// Useful in editor because oftentimes the only useful identifying information about a static model surface is
        /// its material assets, particularly its albedo image like so -
        /// <code>
        /// for entity in World.getEntities SelectedGroup world do
        ///     match entity.TryGetAlbedoImageAssetName world with
        ///     | ValueSome name when name.Contains "Glass" ->
        ///         entity.SetRenderStyle (Forward (0.0f, 0.0f)) world
        ///     | _ -> ()
        /// </code>
        member this.TryGetAlbedoImageAssetName world =
            match this.TryGetAlbedoImage world with
            | ValueSome albedoImage -> ValueSome albedoImage.AssetName
            | ValueNone -> ValueNone

[<AutoOpen>]
module AnimatedModelFacetExtensions =
    type Entity with

        member this.GetAnimation world : Animation = this.Get (nameof this.Animation) world
        member this.SetAnimation (value : Animation) world = this.Set (nameof this.Animation) value world
        member this.Animation = lens (nameof this.Animation) this this.GetAnimation this.SetAnimation
        member this.GetAnimatedModel world : AnimatedModel AssetTag = this.Get (nameof this.AnimatedModel) world
        member this.SetAnimatedModel (value : AnimatedModel AssetTag) world = this.Set (nameof this.AnimatedModel) value world
        member this.AnimatedModel = lens (nameof this.AnimatedModel) this this.GetAnimatedModel this.SetAnimatedModel
        member this.GetSubsortOffsets world : Map<int, single> = this.Get (nameof this.SubsortOffsets) world
        member this.SetSubsortOffsets (value : Map<int, single>) world = this.Set (nameof this.SubsortOffsets) value world
        member this.SubsortOffsets = lens (nameof this.SubsortOffsets) this this.GetSubsortOffsets this.SetSubsortOffsets
        member this.GetDualRenderedSurfaces world : Map<int, MaterialProperties option> = this.Get (nameof this.DualRenderedSurfaces) world
        member this.SetDualRenderedSurfaces (value : Map<int, MaterialProperties option>) world = this.Set (nameof this.DualRenderedSurfaces) value world
        member this.DualRenderedSurfaces = lens (nameof this.DualRenderedSurfaces) this this.GetDualRenderedSurfaces this.SetDualRenderedSurfaces
        member this.GetMorphTargetWeightOverrides world : Map<string, single> = this.Get (nameof this.MorphTargetWeightOverrides) world
        member this.SetMorphTargetWeightOverrides (value : Map<string, single>) world = this.Set (nameof this.MorphTargetWeightOverrides) value world
        member this.MorphTargetWeightOverrides = lens (nameof this.MorphTargetWeightOverrides) this this.GetMorphTargetWeightOverrides this.SetMorphTargetWeightOverrides
        member this.GetClipNotifications world : Map<string, ClipNotification array> = this.Get (nameof this.ClipNotifications) world
        member this.SetClipNotifications (value : Map<string, ClipNotification array>) world = this.Set (nameof this.ClipNotifications) value world
        member this.ClipNotifications = lens (nameof this.ClipNotifications) this this.GetClipNotifications this.SetClipNotifications
        member this.GetMorphTargetWeightsOpt world : single array option = this.Get (nameof this.MorphTargetWeightsOpt) world
        member this.SetMorphTargetWeightsOpt (value : single array option) world = this.Set (nameof this.MorphTargetWeightsOpt) value world
        member this.MorphTargetWeightsOpt = lens (nameof this.MorphTargetWeightsOpt) this this.GetMorphTargetWeightsOpt this.SetMorphTargetWeightsOpt
        member this.GetBoneIdsOpt world : Dictionary<string, int> option = this.Get (nameof this.BoneIdsOpt) world
        member this.SetBoneIdsOpt (value : Dictionary<string, int> option) world = this.Set (nameof this.BoneIdsOpt) value world
        member this.BoneIdsOpt = lens (nameof this.BoneIdsOpt) this this.GetBoneIdsOpt this.SetBoneIdsOpt
        member this.GetBoneParentIdsOpt world : int array option = this.Get (nameof this.BoneParentIdsOpt) world
        member this.SetBoneParentIdsOpt (value : int array option) world = this.Set (nameof this.BoneParentIdsOpt) value world
        member this.BoneParentIdsOpt = lens (nameof this.BoneParentIdsOpt) this this.GetBoneParentIdsOpt this.SetBoneParentIdsOpt
        member this.GetBoneOffsetsOpt world : Matrix4x4 array option = this.Get (nameof this.BoneOffsetsOpt) world
        member this.SetBoneOffsetsOpt (value : Matrix4x4 array option) world = this.Set (nameof this.BoneOffsetsOpt) value world
        member this.BoneOffsetsOpt = lens (nameof this.BoneOffsetsOpt) this this.GetBoneOffsetsOpt this.SetBoneOffsetsOpt
        member this.GetBoneTransformsOpt world : Matrix4x4 array option = this.Get (nameof this.BoneTransformsOpt) world
        member this.SetBoneTransformsOpt (value : Matrix4x4 array option) world = this.Set (nameof this.BoneTransformsOpt) value world
        member this.BoneTransformsOpt = lens (nameof this.BoneTransformsOpt) this this.GetBoneTransformsOpt this.SetBoneTransformsOpt
        member this.GetUseJobGraph world : bool = this.Get (nameof this.UseJobGraph) world
        member this.SetUseJobGraph (value : bool) world = this.Set (nameof this.UseJobGraph) value world
        member this.UseJobGraph = lens (nameof this.UseJobGraph) this this.GetUseJobGraph this.SetUseJobGraph
        member this.BonesAnimatedEvent = Events.BonesAnimatedEvent --> this
        member this.ClipNotifiedEvent = Events.ClipNotifiedEvent --> this

        /// Set the morph target weights via a fast path.
        /// OPTIMIZATION: like SetBoneTransformsFast, this sets the property without comparison or events.
        member this.SetMorphTargetWeightsFast (morphTargetWeights : single array) world =
            let entityState = World.getEntityState this world
            let entityState = EntityState.setProperty (nameof Entity.MorphTargetWeightsOpt) { PropertyType = typeof<single array option>; PropertyValue = Some morphTargetWeights } entityState
            World.setEntityState entityState this world

        /// Set the bone transforms via a fast path.
        /// OPTIMIZATION: this function sets these properties without comparison or events. Unfortunately, F# forces
        /// array value equality on us. Because this function elides change detection and thus the equality check, it
        /// runs much faster than setting the BoneOffsets and BoneTransform properties normally.
        member this.SetBoneTransformsFast boneIds boneParentIds boneOffsets boneTransforms world =
            let entityState = World.getEntityState this world
            let entityState = EntityState.setProperty (nameof Entity.BoneIdsOpt) { PropertyType = typeof<Dictionary<string, int> option>; PropertyValue = Some boneIds } entityState
            let entityState = EntityState.setProperty (nameof Entity.BoneParentIdsOpt) { PropertyType = typeof<int array option>; PropertyValue = Some boneParentIds } entityState
            let entityState = EntityState.setProperty (nameof Entity.BoneOffsetsOpt) { PropertyType = typeof<Matrix4x4 array option>; PropertyValue = Some boneOffsets } entityState
            let entityState = EntityState.setProperty (nameof Entity.BoneTransformsOpt) { PropertyType = typeof<Matrix4x4 array option>; PropertyValue = Some boneTransforms } entityState
            World.setEntityState entityState this world

        /// Attempt to get the bone ids, offsets, and transforms from an entity that supports boned models.
        member this.TryGetBoneTransformByName boneName world =
            match this.GetBoneIdsOpt world with
            | Some ids ->
                match ids.TryGetValue boneName with
                | (true, boneIndex) -> this.TryGetBoneTransformByIndex boneIndex world
                | (false, _) -> None
            | None -> None

        /// Attempt to get the bone ids, offsets, and transforms from an entity that supports boned models.
        member this.TryGetBoneTransformByIndex boneIndex world =
            match (this.GetBoneOffsetsOpt world, this.GetBoneTransformsOpt world) with
            | (Some offsets, Some transforms) ->
                let transform =
                    offsets[boneIndex].Inverted *
                    transforms[boneIndex] *
                    this.GetAffineMatrix world
                Some transform
            | (_, _) -> None

        /// Attempt to get the transform of a bone relative to its parent bone, or to the model when it has none.
        member this.TryGetBoneLocalTransformByName boneName world =
            match this.GetBoneIdsOpt world with
            | Some ids ->
                match ids.TryGetValue boneName with
                | (true, boneIndex) -> this.TryGetBoneLocalTransformByIndex boneIndex world
                | (false, _) -> None
            | None -> None

        /// Attempt to get the transform of a bone relative to its parent bone, or to the model when it has none.
        member this.TryGetBoneLocalTransformByIndex boneIndex world =
            match (this.GetBoneParentIdsOpt world, this.GetBoneOffsetsOpt world, this.GetBoneTransformsOpt world) with
            | (Some parentIds, Some offsets, Some transforms) when boneIndex >= 0 && boneIndex < transforms.Length ->
                let transform = offsets[boneIndex].Inverted * transforms[boneIndex]
                let parentId = parentIds[boneIndex]
                if parentId >= 0
                then Some (transform * (offsets[parentId].Inverted * transforms[parentId]).Inverted)
                else Some transform
            | (_, _, _) -> None

        /// Attempt to get the scene of the entity's animated model and the animation skeleton of its first mesh.
        member this.TryGetAnimationSkeleton world =
            match Metadata.tryGetAnimatedModelMetadata (this.GetAnimatedModel world) with
            | ValueSome model ->
                match model.SceneOpt with
                | Some scene when scene.Meshes.Count > 0 -> Some (scene, scene.GetAnimationSkeleton scene.Meshes[0])
                | Some _ | None -> None
            | ValueNone -> None

        /// Attempt to capture the model's pose that the entity's bone transforms and morph target weights give now as a
        /// Pose animation, such as to hold or to blend from.
        member this.TryCapturePose world =
            match this.TryGetAnimationSkeleton world with
            | Some (scene, skeleton) ->
                let nodeTransforms =
                    match this.GetBoneTransformsOpt world with
                    | Some boneTransforms -> skeleton.CaptureNodeTransforms (skeleton.ComputePose boneTransforms)
                    | None -> Map.empty
                let morphTargetWeights =
                    match this.GetMorphTargetWeightsOpt world with
                    | Some morphTargetWeights -> scene.CaptureMorphTargetWeights morphTargetWeights
                    | None -> Map.empty
                Some (Pose (nodeTransforms, morphTargetWeights))
            | None -> None

        /// Attempt to compute the time in seconds that each clip of the entity's animation plays at its animation
        /// time.
        member this.TryComputeClipTimes world =
            let animationTime = this.GetAnimationTime world
            match Metadata.tryGetAnimatedModelMetadata (this.GetAnimatedModel world) with
            | ValueSome model ->
                match model.SceneOpt with
                | Some scene -> Some (scene.ComputeClipTimes (animationTime, this.GetAnimation world))
                | None -> None
            | ValueNone -> None

        /// Attempt to compute the morph target weights of each mesh using the given time, animation and overrides.
        member this.TryComputeMorphTargetWeights time animation overrides (sceneOpt : Assimp.Scene option) =
            match sceneOpt with
            | Some scene -> Some (scene.ComputeMorphTargetWeights (time, animation, overrides))
            | None -> None

        /// Attempt to compute the bone transforms (and related data) using the given time and animation.
        member this.TryComputeBoneTransforms time animation (sceneOpt : Assimp.Scene option) =
            match sceneOpt with
            | Some scene when scene.Meshes.Count > 0 -> Some (scene.ComputeBoneTransforms (time, animation, scene.Meshes[0]))
            | Some _ | None -> None

        /// Attempt to compute the clip notifications that the given animation's clips raise from the given delta before
        /// the given time up to it.
        member this.TryComputeClipNotifications time delta animation clipNotifications (sceneOpt : Assimp.Scene option) =
            match sceneOpt with
            | Some scene -> Some (scene.ComputeClipNotifications (time, delta, animation, clipNotifications))
            | None -> None

        /// Compute the entity's morph target weights from its animation at its animation time and its overrides and set
        /// them, doing nothing when its animated model isn't loaded.
        member this.AnimateMorphTargets (world : World) =
            let animationTime = this.GetAnimationTime world
            let animation = this.GetAnimation world
            let overrides = this.GetMorphTargetWeightOverrides world
            let animatedModel = this.GetAnimatedModel world
            let sceneOpt = match Metadata.tryGetAnimatedModelMetadata animatedModel with ValueSome model -> model.SceneOpt | ValueNone -> None
            match this.TryComputeMorphTargetWeights animationTime animation overrides sceneOpt with
            | Some morphTargetWeights -> this.SetMorphTargetWeightsFast morphTargetWeights world
            | None -> ()

        /// Compute the entity's bone transforms from its animation at its animation time and set them, then raise
        /// BonesAnimatedEvent, doing nothing when its animated model isn't loaded or has no meshes.
        member this.AnimateBones (world : World) =
            let animationTime = this.GetAnimationTime world
            let animation = this.GetAnimation world
            let animatedModel = this.GetAnimatedModel world
            let sceneOpt = match Metadata.tryGetAnimatedModelMetadata animatedModel with ValueSome model -> model.SceneOpt | ValueNone -> None
            match this.TryComputeBoneTransforms animationTime animation sceneOpt with
            | Some (boneIds, boneParentIds, boneOffsets, boneTransforms) ->
                this.SetBoneTransformsFast boneIds boneParentIds boneOffsets boneTransforms world
                let eventTrace = EventTrace.debug "AnimatedModelFacet" "AnimateBones" "" EventTrace.empty
                World.publishPlus () this.BonesAnimatedEvent eventTrace this false false world
            | None -> ()

/// Augments an entity with an animated model.
type AnimatedModelFacet () =
    inherit Facet (false)

    static let computeAnimation (entity : Entity) animationTime animation overrides sceneOpt =
        (entity.TryComputeMorphTargetWeights animationTime animation overrides sceneOpt,
         entity.TryComputeBoneTransforms animationTime animation sceneOpt)

    static let animate (entity : Entity) world =
        entity.AnimateMorphTargets world
        entity.AnimateBones world

    static let handleAnimationChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        let disabled = not (entity.GetEnabled world)
        let notUpdated = entity.GetStatic world && not (entity.GetAlwaysUpdate world) // so the world doesn't update it
        let notUpdating = world.TimeHalted || notUpdated || disabled
        if notUpdating then animate entity world
        Cascade

    static let handleAnimatedModelChange (evt : Event<ChangeData, Entity>) (world : World) =
        animate evt.Subscriber world
        Cascade

    static let handleAssetsReload (evt : Event<unit, Entity>) (world : World) =
        animate evt.Subscriber world
        Cascade

    static member Properties =
        [define Entity.ShadowObstructs false
         define Entity.InsetOpt None
         define Entity.Material Material.empty
         define Entity.MaterialProperties MaterialProperties.empty
         define Entity.Animation Animation.defaultAnimation
         define Entity.AnimatedModel Assets.Default.AnimatedModel
         define Entity.SubsortOffsets Map.empty
         define Entity.DualRenderedSurfaces Map.empty
         define Entity.RenderStyle Deferred
         define Entity.AnimationTime GameTime.zero
         define Entity.MorphTargetWeightOverrides Map.empty
         define Entity.ClipNotifications Map.empty
         nonPersistent Entity.MorphTargetWeightsOpt None
         nonPersistent Entity.BoneIdsOpt None
         nonPersistent Entity.BoneParentIdsOpt None
         nonPersistent Entity.BoneOffsetsOpt None
         nonPersistent Entity.BoneTransformsOpt None
         define Entity.UseJobGraph true]

    override this.Register (entity, world) =
        animate entity world
        World.sense (nameof handleAnimationChange) (entity.ChangeEvent (nameof entity.Animation)) entity (nameof AnimatedModelFacet) world
        World.sense (nameof handleAnimationChange) (entity.ChangeEvent (nameof entity.AnimationTime)) entity (nameof AnimatedModelFacet) world
        World.sense (nameof handleAnimationChange) (entity.ChangeEvent (nameof entity.MorphTargetWeightOverrides)) entity (nameof AnimatedModelFacet) world
        World.sense (nameof handleAnimatedModelChange) (entity.ChangeEvent (nameof entity.AnimatedModel)) entity (nameof AnimatedModelFacet) world
        World.sense (nameof handleAssetsReload) Game.AssetsReloadEvent entity (nameof AnimatedModelFacet) world

    override this.PreUpdate (entity, world) =
        entity.SetAnimationTime (entity.GetAnimationTime world + entity.GetAnimationDelta world) world

    override this.Update (entity, world) =
        if entity.GetEnabled world then

            // submit a job to compute the animation when the entity is using the job graph, otherwise compute it immediately
            let animationTime = entity.GetAnimationTime world
            let animationDelta = entity.GetAnimationDelta world
            let animation = entity.GetAnimation world
            let overrides = entity.GetMorphTargetWeightOverrides world
            let clipNotifications = entity.GetClipNotifications world
            let animatedModel = entity.GetAnimatedModel world
            let sceneOpt = match Metadata.tryGetAnimatedModelMetadata animatedModel with ValueSome model -> model.SceneOpt | ValueNone -> None
            let resultOpt =
                if entity.GetUseJobGraph world then
                    let resultOpt =
                        match World.tryAwaitJob (world.DateTime + TimeSpan.FromSeconds 0.001) (entity, nameof AnimatedModelFacet) world with
                        | Some (JobCompletion (_, _, (:? (single array option * (Dictionary<string, int> * int array * Matrix4x4 array * Matrix4x4 array) option) as result))) -> Some result
                        | _ -> None
                    let job = Job.make (entity, nameof AnimatedModelFacet) (fun () -> box (computeAnimation entity animationTime animation overrides sceneOpt))
                    World.enqueueJob 1.0f job world
                    resultOpt
                else Some (computeAnimation entity animationTime animation overrides sceneOpt)
            match resultOpt with
            | Some (morphTargetWeightsOpt, boneTransformsOpt) ->
                match morphTargetWeightsOpt with
                | Some morphTargetWeights -> entity.SetMorphTargetWeightsFast morphTargetWeights world
                | None -> ()
                match boneTransformsOpt with
                | Some (boneIds, boneParentIds, boneOffsets, boneTransforms) ->
                    entity.SetBoneTransformsFast boneIds boneParentIds boneOffsets boneTransforms world
                    let eventTrace = EventTrace.debug "AnimatedModelFacet" "Update" "" EventTrace.empty
                    World.publishPlus () entity.BonesAnimatedEvent eventTrace entity false false world
                | None -> ()
            | None -> ()

            // raise clip notifications on the main thread since a job result can be superseded and lost
            match entity.TryComputeClipNotifications animationTime animationDelta animation clipNotifications sceneOpt with
            | Some clipNotificationDatas ->
                for clipNotificationData in clipNotificationDatas do
                    let eventTrace = EventTrace.debug "AnimatedModelFacet" "Update" "" EventTrace.empty
                    World.publishPlus clipNotificationData entity.ClipNotifiedEvent eventTrace entity false false world
            | None -> ()

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        let shadowObstructs = castShadow && transform.ShadowObstructs
        if (not renderPass.IsShadowPass || castShadow) && (not renderPass.IsObstructionPass || shadowObstructs) then
            let affineMatrix = transform.AffineMatrix
            let static_ = transform.Static
            let presence = transform.Presence
            let bounds = transform.Bounds3d
            let insetOpt = Option.toValueOption (entity.GetInsetOpt world)
            let material = entity.GetMaterial world
            let properties = entity.GetMaterialProperties world
            let animatedModel = entity.GetAnimatedModel world
            let subsortOffsets = entity.GetSubsortOffsets world
            let dualRenderedSurfaces = entity.GetDualRenderedSurfaces world
            let renderType =
                match entity.GetRenderStyle world with
                | Deferred -> DeferredRenderType
                | Forward (subsort, sort) -> ForwardRenderType (subsort, sort)
            let morphTargetWeights = Option.defaultValue Array.empty (entity.GetMorphTargetWeightsOpt world)
            match entity.GetBoneTransformsOpt world with
            | Some boneTransforms ->
                World.renderAnimatedModelFast (&affineMatrix, castShadow, static_, presence, bounds, insetOpt, material, properties, morphTargetWeights, boneTransforms, animatedModel, subsortOffsets, dualRenderedSurfaces, renderType, renderPass, world)
            | None -> ()

    override this.GetAttributesInferred (entity, world) =
        let animatedModel = entity.GetAnimatedModel world
        match Metadata.tryGetAnimatedModelMetadata animatedModel with
        | ValueSome animatedModelMetadata ->
            let bounds = animatedModelMetadata.Bounds
            AttributesInferred.important bounds.Size bounds.Center
        | ValueNone -> base.GetAttributesInferred (entity, world)

    override this.RayCast (ray, entity, world) =
        let affineMatrix = entity.GetAffineMatrix world
        let inverseMatrix = Matrix4x4.Invert affineMatrix |> snd
        let rayEntity = ray.Transform inverseMatrix
        match Metadata.tryGetAnimatedModelMetadata (entity.GetAnimatedModel world) with
        | ValueSome animatedModelMetadata ->
            let intersectionses =
                Array.map (fun (surface : Vulkan.PhysicallyBasedSurface) ->
                    let geometry = surface.PhysicallyBasedGeometry
                    let (_, inverse) = Matrix4x4.Invert surface.SurfaceMatrix
                    let raySurface = rayEntity.Transform inverse
                    let boundsIntersectionOpt = raySurface.Intersects geometry.Bounds
                    if boundsIntersectionOpt.HasValue then
                        let intersections = raySurface.Intersects (geometry.Indices, geometry.Vertices)
                        if Seq.notEmpty intersections then
                            intersections
                            |> Seq.map snd'
                            |> Seq.map (fun intersectionEntity -> rayEntity.Origin + rayEntity.Direction * intersectionEntity)
                            |> Seq.map (fun pointEntity -> pointEntity.Transform affineMatrix)
                            |> Seq.map (fun point -> Hit (point - ray.Origin).Magnitude)
                            |> Seq.toArray
                        else [|Miss|]
                    else [|Miss|])
                    animatedModelMetadata.Surfaces
            Array.concat intersectionses
        | ValueNone -> [|Miss|]

    override this.Edit (op, entity, world) =
        match op with
        | ViewportOverlay _ ->
            match (entity.GetBoneOffsetsOpt world, entity.GetBoneTransformsOpt world) with
            | (Some offsets, Some transforms) ->
                let affineMatrix = entity.GetAffineMatrix world
                for i in 0 .. dec offsets.Length do
                    let offset = offsets[i]
                    let transform = transforms[i]
                    World.imGuiCircle3d (offset.Inverted * transform * affineMatrix).Translation 2.0f false Color.Yellow world
            | (_, _) -> ()
        | _ -> ()

[<AutoOpen>]
module TerrainFacetExtensions =
    type Entity with

        member this.GetTerrainMaterial world : TerrainMaterial = this.Get (nameof this.TerrainMaterial) world
        member this.SetTerrainMaterial (value : TerrainMaterial) world = this.Set (nameof this.TerrainMaterial) value world
        member this.TerrainMaterial = lens (nameof this.TerrainMaterial) this this.GetTerrainMaterial this.SetTerrainMaterial
        member this.GetTerrainMaterialProperties world : TerrainMaterialProperties = this.Get (nameof this.TerrainMaterialProperties) world
        member this.SetTerrainMaterialProperties (value : TerrainMaterialProperties) world = this.Set (nameof this.TerrainMaterialProperties) value world
        member this.TerrainMaterialProperties = lens (nameof this.TerrainMaterialProperties) this this.GetTerrainMaterialProperties this.SetTerrainMaterialProperties
        member this.GetTintImageOpt world : Image AssetTag option = this.Get (nameof this.TintImageOpt) world
        member this.SetTintImageOpt (value : Image AssetTag option) world = this.Set (nameof this.TintImageOpt) value world
        member this.TintImageOpt = lens (nameof this.TintImageOpt) this this.GetTintImageOpt this.SetTintImageOpt
        member this.GetNormalImageOpt world : Image AssetTag option = this.Get (nameof this.NormalImageOpt) world
        member this.SetNormalImageOpt (value : Image AssetTag option) world = this.Set (nameof this.NormalImageOpt) value world
        member this.NormalImageOpt = lens (nameof this.NormalImageOpt) this this.GetNormalImageOpt this.SetNormalImageOpt
        member this.GetTiles world : Vector2 = this.Get (nameof this.Tiles) world
        member this.SetTiles (value : Vector2) world = this.Set (nameof this.Tiles) value world
        member this.Tiles = lens (nameof this.Tiles) this this.GetTiles this.SetTiles
        member this.GetHeightMap world : HeightMap = this.Get (nameof this.HeightMap) world
        member this.SetHeightMap (value : HeightMap) world = this.Set (nameof this.HeightMap) value world
        member this.HeightMap = lens (nameof this.HeightMap) this this.GetHeightMap this.SetHeightMap
        member this.GetVistaBoundsOverride world : Box3 option = this.Get (nameof this.VistaBoundsOverride) world
        member this.SetVistaBoundsOverride (value : Box3 option) world = this.Set (nameof this.VistaBoundsOverride) value world
        member this.VistaBoundsOverride = lens (nameof this.VistaBoundsOverride) this this.GetVistaBoundsOverride this.SetVistaBoundsOverride

        /// Attempt to get the resolution of the terrain.
        member this.TryGetTerrainResolution world =
            match this.GetHeightMap world with
            | ImageHeightMap map ->
                match Metadata.tryGetTextureSize map with
                | ValueSome textureSize -> Some textureSize.V2i
                | ValueNone -> None
            | RawHeightMap map -> Some map.Resolution

        /// Attempt to get the size of each terrain quad.
        member this.TryGetTerrainQuadSize world =
            let bounds = this.GetBounds world
            match this.TryGetTerrainResolution world with
            | Some resolution -> Some (v2 (bounds.Size.X / single (dec resolution.X)) (bounds.Size.Z / single (dec resolution.Y)))
            | None -> None

/// Augments an entity with a rigid 3d terrain.
type TerrainFacet () =
    inherit Facet (true)

    static let handlePropagatePhysics (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.PropagatePhysics world
        Cascade

    static member Properties =
        [define Entity.Size (v3 512.0f 128.0f 512.0f)
         define Entity.ShadowObstructs false
         define Entity.AlwaysRender true
         define Entity.Presence Omnipresent
         define Entity.Static true
         define Entity.BodyEnabled true
         define Entity.Friction Constants.Physics.FrictionDefault
         define Entity.Restitution 0.0f
         define Entity.CollisionDetection Discrete
         define Entity.CollisionCategories "1"
         define Entity.CollisionMask Constants.Physics.CollisionWildcard
         define Entity.InsetOpt None
         define Entity.TerrainMaterial
            (BlendMaterial
                { TerrainLayers =
                    [|{ AlbedoImage = Assets.Default.TerrainLayer0Albedo
                        RoughnessImage = Assets.Default.TerrainLayer0Roughness
                        AmbientOcclusionImage = Assets.Default.TerrainLayer0AmbientOcclusion
                        NormalImage = Assets.Default.TerrainLayer0Normal
                        UserDefinedImage = Assets.Default.TerrainLayer0UserDefinedImage }
                      { AlbedoImage = Assets.Default.TerrainLayer1Albedo
                        RoughnessImage = Assets.Default.TerrainLayer1Roughness
                        AmbientOcclusionImage = Assets.Default.TerrainLayer1AmbientOcclusion
                        NormalImage = Assets.Default.TerrainLayer1Normal
                        UserDefinedImage = Assets.Default.TerrainLayer1UserDefinedImage }|]
                  BlendMap =
                      RedsMap
                        [|Assets.Default.TerrainLayer0Blend
                          Assets.Default.TerrainLayer1Blend|]
                  UserDefinedImage0 = Assets.Default.UserDefinedImage0
                  UserDefinedImage1 = Assets.Default.UserDefinedImage1
                  PipelineName = Constants.Render.PipelineNameDefault })
         define Entity.TerrainMaterialProperties TerrainMaterialProperties.defaultProperties
         define Entity.TintImageOpt None
         define Entity.NormalImageOpt None
         define Entity.Tiles (v2 256.0f 256.0f)
         define Entity.HeightMap (RawHeightMap { Resolution = v2i 513 513; RawFormat = RawUInt16 LittleEndian; RawAsset = Assets.Default.HeightMap })
         define Entity.VistaBoundsOverride (None : Box3 option)
         nonPersistent Entity.AwakeTimeStamp 0L
         computed Entity.Awake (fun (entity : Entity) world -> entity.GetAwakeTimeStamp world = world.UpdateTime) None
         computed Entity.BodyId (fun (entity : Entity) _ -> { BodySource = entity; BodyIndex = 0 }) None]

    override this.Register (entity, world) =
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.BodyEnabled)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Friction)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.Restitution)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionCategories)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.CollisionMask)) entity (nameof TerrainFacet) world
        World.sense (nameof handlePropagatePhysics) (entity.ChangeEvent (nameof entity.HeightMap)) entity (nameof TerrainFacet) world
        entity.SetAwakeTimeStamp world.UpdateTime world

    override this.RegisterPhysics (entity, world) =
        match entity.TryGetTerrainResolution world with
        | Some resolution ->
            let bodyId = entity.GetBodyId world
            let mutable transform = entity.GetTransform world
            let terrainShape =
                { Resolution = resolution
                  Bounds = transform.Bounds3d
                  HeightMap = entity.GetHeightMap world
                  TransformOpt = None
                  PropertiesOpt = None }
            let bodyProperties =
                { Enabled = entity.GetBodyEnabled world
                  Center = if entity.GetIs2d world then transform.PerimeterCenter else transform.Position
                  Rotation = transform.Rotation
                  Scale = transform.Scale
                  BodyShape = TerrainShape terrainShape
                  BodyType = Static
                  SleepingAllowed = true
                  Friction = entity.GetFriction world
                  Restitution = entity.GetRestitution world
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
                  CollisionDetection = entity.GetCollisionDetection world
                  CollisionGroup = 0
                  CollisionCategories = Physics.categorizeCollisionMask (entity.GetCollisionCategories world)
                  CollisionMask = Physics.categorizeCollisionMask (entity.GetCollisionMask world)
                  Sensor = false
                  BodyIndex = bodyId.BodyIndex }
            World.createBody3d bodyId bodyProperties world
        | None -> ()

    override this.UnregisterPhysics (entity, world) =
        World.destroyBody3d (entity.GetBodyId world) world

    override this.Render (renderPass, entity, world) =
        let mutable transform = entity.GetTransform world
        let castShadow = transform.CastShadow
        if (not renderPass.IsShadowPass || castShadow) && not renderPass.IsObstructionPass then // NOTE: a height map can't overhang, so it can't obstruct.
            let terrainDescriptor =
                { Bounds = transform.Bounds3d
                  CastShadow = castShadow
                  Static = transform.Static
                  InsetOpt = entity.GetInsetOpt world
                  Material = entity.GetTerrainMaterial world
                  MaterialProperties = entity.GetTerrainMaterialProperties world
                  TintImageOpt = entity.GetTintImageOpt world
                  NormalImageOpt = entity.GetNormalImageOpt world
                  Tiles = entity.GetTiles world
                  HeightMap = entity.GetHeightMap world }
            World.enqueueRenderMessage3d
                (RenderTerrain
                    { Visible = transform.Visible
                      TerrainDescriptor = terrainDescriptor
                      RenderPass = renderPass })
                world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

    override this.RayCast (_, _, _) =
        [|Miss|]

[<AutoOpen>]
module FoliageFacetExtensions =
    type Entity with
        member this.GetPresenceConferred world : Presence = this.Get (nameof this.PresenceConferred) world
        member this.SetPresenceConferred (value : Presence) world = this.Set (nameof this.PresenceConferred) value world
        member this.PresenceConferred = lens (nameof this.PresenceConferred) this this.GetPresenceConferred this.SetPresenceConferred
        member this.GetControlImageOpt world : Image AssetTag option = this.Get (nameof this.ControlImageOpt) world
        member this.SetControlImageOpt (value : Image AssetTag option) world = this.Set (nameof this.ControlImageOpt) value world
        member this.ControlImageOpt = lens (nameof this.ControlImageOpt) this this.GetControlImageOpt this.SetControlImageOpt
        member this.GetDensity world : single = this.Get (nameof this.Density) world
        member this.SetDensity (value : single) world = this.Set (nameof this.Density) value world
        member this.Density = lens (nameof this.Density) this this.GetDensity this.SetDensity
        member this.GetCellSize world : single = this.Get (nameof this.CellSize) world
        member this.SetCellSize (value : single) world = this.Set (nameof this.CellSize) value world
        member this.CellSize = lens (nameof this.CellSize) this this.GetCellSize this.SetCellSize
        member this.GetDrawDistance world : single = this.Get (nameof this.DrawDistance) world
        member this.SetDrawDistance (value : single) world = this.Set (nameof this.DrawDistance) value world
        member this.DrawDistance = lens (nameof this.DrawDistance) this this.GetDrawDistance this.SetDrawDistance
        member this.GetLayers world : int = this.Get (nameof this.Layers) world
        member this.SetLayers (value : int) world = this.Set (nameof this.Layers) value world
        member this.Layers = lens (nameof this.Layers) this this.GetLayers this.SetLayers
        member this.GetLayerDrawDistanceScalar world : single = this.Get (nameof this.LayerDrawDistanceScalar) world
        member this.SetLayerDrawDistanceScalar (value : single) world = this.Set (nameof this.LayerDrawDistanceScalar) value world
        member this.LayerDrawDistanceScalar = lens (nameof this.LayerDrawDistanceScalar) this this.GetLayerDrawDistanceScalar this.SetLayerDrawDistanceScalar
        member this.GetLodScreenSize world : single = this.Get (nameof this.LodScreenSize) world
        member this.SetLodScreenSize (value : single) world = this.Set (nameof this.LodScreenSize) value world
        member this.LodScreenSize = lens (nameof this.LodScreenSize) this this.GetLodScreenSize this.SetLodScreenSize
        member this.GetImpostor world : bool = this.Get (nameof this.Impostor) world
        member this.SetImpostor (value : bool) world = this.Set (nameof this.Impostor) value world
        member this.Impostor = lens (nameof this.Impostor) this this.GetImpostor this.SetImpostor
        member this.GetHeightRange world : Vector2 = this.Get (nameof this.HeightRange) world
        member this.SetHeightRange (value : Vector2) world = this.Set (nameof this.HeightRange) value world
        member this.HeightRange = lens (nameof this.HeightRange) this this.GetHeightRange this.SetHeightRange
        member this.GetWidthScalar world : single = this.Get (nameof this.WidthScalar) world
        member this.SetWidthScalar (value : single) world = this.Set (nameof this.WidthScalar) value world
        member this.WidthScalar = lens (nameof this.WidthScalar) this this.GetWidthScalar this.SetWidthScalar
        member this.GetLeanMax world : single = this.Get (nameof this.LeanMax) world
        member this.SetLeanMax (value : single) world = this.Set (nameof this.LeanMax) value world
        member this.LeanMax = lens (nameof this.LeanMax) this this.GetLeanMax this.SetLeanMax
        member this.GetLeanFromTerrain world : single = this.Get (nameof this.LeanFromTerrain) world
        member this.SetLeanFromTerrain (value : single) world = this.Set (nameof this.LeanFromTerrain) value world
        member this.LeanFromTerrain = lens (nameof this.LeanFromTerrain) this this.GetLeanFromTerrain this.SetLeanFromTerrain
        member this.GetSlopeMax world : single = this.Get (nameof this.SlopeMax) world
        member this.SetSlopeMax (value : single) world = this.Set (nameof this.SlopeMax) value world
        member this.SlopeMax = lens (nameof this.SlopeMax) this this.GetSlopeMax this.SetSlopeMax
        member this.GetSlopeFade world : single = this.Get (nameof this.SlopeFade) world
        member this.SetSlopeFade (value : single) world = this.Set (nameof this.SlopeFade) value world
        member this.SlopeFade = lens (nameof this.SlopeFade) this this.GetSlopeFade this.SetSlopeFade
        member this.GetVariationTileSize world : single = this.Get (nameof this.VariationTileSize) world
        member this.SetVariationTileSize (value : single) world = this.Set (nameof this.VariationTileSize) value world
        member this.VariationTileSize = lens (nameof this.VariationTileSize) this this.GetVariationTileSize this.SetVariationTileSize
        member this.GetDensityVariation world : single = this.Get (nameof this.DensityVariation) world
        member this.SetDensityVariation (value : single) world = this.Set (nameof this.DensityVariation) value world
        member this.DensityVariation = lens (nameof this.DensityVariation) this this.GetDensityVariation this.SetDensityVariation
        member this.GetHeightVariation world : single = this.Get (nameof this.HeightVariation) world
        member this.SetHeightVariation (value : single) world = this.Set (nameof this.HeightVariation) value world
        member this.HeightVariation = lens (nameof this.HeightVariation) this this.GetHeightVariation this.SetHeightVariation
        member this.GetBrightnessVariation world : single = this.Get (nameof this.BrightnessVariation) world
        member this.SetBrightnessVariation (value : single) world = this.Set (nameof this.BrightnessVariation) value world
        member this.BrightnessVariation = lens (nameof this.BrightnessVariation) this this.GetBrightnessVariation this.SetBrightnessVariation
        member this.GetTint world : Color = this.Get (nameof this.Tint) world
        member this.SetTint (value : Color) world = this.Set (nameof this.Tint) value world
        member this.Tint = lens (nameof this.Tint) this this.GetTint this.SetTint
        member this.GetTintVariation world : single = this.Get (nameof this.TintVariation) world
        member this.SetTintVariation (value : single) world = this.Set (nameof this.TintVariation) value world
        member this.TintVariation = lens (nameof this.TintVariation) this this.GetTintVariation this.SetTintVariation
        member this.GetSeed world : int = this.Get (nameof this.Seed) world
        member this.SetSeed (value : int) world = this.Set (nameof this.Seed) value world
        member this.Seed = lens (nameof this.Seed) this this.GetSeed this.SetSeed
        member this.GetWindDirection world : Vector2 = this.Get (nameof this.WindDirection) world
        member this.SetWindDirection (value : Vector2) world = this.Set (nameof this.WindDirection) value world
        member this.WindDirection = lens (nameof this.WindDirection) this this.GetWindDirection this.SetWindDirection
        member this.GetWindStrength world : single = this.Get (nameof this.WindStrength) world
        member this.SetWindStrength (value : single) world = this.Set (nameof this.WindStrength) value world
        member this.WindStrength = lens (nameof this.WindStrength) this this.GetWindStrength this.SetWindStrength
        member this.GetWindSpeed world : single = this.Get (nameof this.WindSpeed) world
        member this.SetWindSpeed (value : single) world = this.Set (nameof this.WindSpeed) value world
        member this.WindSpeed = lens (nameof this.WindSpeed) this this.GetWindSpeed this.SetWindSpeed
        member this.GetFlutterStrength world : single = this.Get (nameof this.FlutterStrength) world
        member this.SetFlutterStrength (value : single) world = this.Set (nameof this.FlutterStrength) value world
        member this.FlutterStrength = lens (nameof this.FlutterStrength) this this.GetFlutterStrength this.SetFlutterStrength
        member this.GetFoliageBodySurfaceIndices world : int Set = this.Get (nameof this.FoliageBodySurfaceIndices) world
        member this.SetFoliageBodySurfaceIndices (value : int Set) world = this.Set (nameof this.FoliageBodySurfaceIndices) value world
        member this.FoliageBodySurfaceIndices = lens (nameof this.FoliageBodySurfaceIndices) this this.GetFoliageBodySurfaceIndices this.SetFoliageBodySurfaceIndices
        member this.GetFoliageFieldOpt world : FoliageField option = this.Get (nameof this.FoliageFieldOpt) world
        member this.SetFoliageFieldOpt (value : FoliageField option) world = this.Set (nameof this.FoliageFieldOpt) value world
        member this.FoliageFieldOpt = lens (nameof this.FoliageFieldOpt) this this.GetFoliageFieldOpt this.SetFoliageFieldOpt
        member this.GetFoliageTime world : GameTime = this.Get (nameof this.FoliageTime) world
        member this.SetFoliageTime (value : GameTime) world = this.Set (nameof this.FoliageTime) value world
        member this.FoliageTime = lens (nameof this.FoliageTime) this this.GetFoliageTime this.SetFoliageTime
        member this.GetGustOffset world : Vector2 = this.Get (nameof this.GustOffset) world
        member this.SetGustOffset (value : Vector2) world = this.Set (nameof this.GustOffset) value world
        member this.GustOffset = lens (nameof this.GustOffset) this this.GetGustOffset this.SetGustOffset

        /// Get the time that passes on the entity's foliage time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetFoliageDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with wind-blown foliage covering a terrain.
/// NOTE: a static model whose name ends in 0 is the finest of its levels of detail, with coarser levels named by the
/// digits after it (Tree0, Tree1, Tree2...), an instance using the first coarser level once it looks shorter than the
/// lod screen size, a fraction of the viewport's height, and the next one each time it looks half as tall again. Levels
/// are picked by distance from the eye rather than by depth, so that turning the eye in place never changes them. When
/// rendered normally or into shadows, each instance cross-fades between levels by its own distance with an ordered
/// dither, fading in across the band before its level and out across the band that ends it, its last level fading out
/// at the draw distance. Otherwise, such as for light maps, a cell renders the level for the nearest point of its
/// footprint, its grid square over the terrain's heights, so that foliage of the same terrain and cell size changes
/// levels together. Levels coarser than the one reached at the draw distance go unused. The levels should share the
/// finest level's bounds, since instances are sized by it. A static model whose name ends otherwise is used at every
/// distance. Foliage always renders with alpha clipping, whatever its material's clipped setting, since its
/// cross-fading dither discards anyway.
/// NOTE: the instances are shared at random among layers in proportion, the first layer drawing to the draw distance
/// and each next one to the layer draw distance scalar times the previous one's, so that density steps down with
/// distance as each layer fades away in turn.
/// NOTE: with an impostor, an octahedral impostor is baked from the coarsest level of detail when the field generates,
/// looking at the level from directions spread over the whole sphere into atlases of its albedo, normals, depths,
/// roughness, and scatter, and drawn as one more level after it, its card facing the eye or light and blending the
/// frames nearest to the direction it's seen from, each of its pixels moved to the depth of the leaf it shows so that
/// it shadows and is shadowed where its leaves were. A vista shadow uses the coarsest level instead. Impostors don't
/// sway in the wind.
/// NOTE: the optional control image is sampled across the terrain with its first row at the terrain's minimum z and
/// its first column at the terrain's minimum x. Its RG channels are a lean in x and z encoded like a normal map, B is
/// density, and A is height. It should be uncompressed, such as by giving its name a _u suffix.
/// NOTE: when the foliage body surface indices name any surfaces of the finest level of detail, each cell's instances
/// are given a static body, indexed by the cell, made of a convex hull of each named surface for every instance, so
/// that the broad phase culls them by cell. With bodies, the field generates when physics registers rather than when
/// the foliage first renders, and the bodies are rebuilt whenever a property they depend on changes.
type FoliageFacet () =
    inherit Facet (true)

    // attempt to get the terrain that this foliage covers
    static let tryGetTerrain (entity : Entity) world =
        match tryResolve (entity.GetTerrain world) entity with
        | Some terrain when terrain.GetExists world && terrain.Has<TerrainFacet> world -> Some terrain
        | Some _ | None -> None

    // find the levels of detail of a static model, finest first, the coarser ones being named by suffixing the finest's
    // name with +1 to +9, the finest having no suffix or +0
    static let findLods (staticModel : StaticModel AssetTag) =
        let name = staticModel.AssetName
        let suffixed = name.Length >= 2 && name[name.Length - 2] = '+' && Char.IsDigit name[name.Length - 1]
        if not suffixed || name.EndsWith "+0" then
            let stem = if suffixed then name.Substring (0, name.Length - 2) else name
            let coarser =
                Seq.init (dec Constants.Foliage.LodsMax) (fun i -> stem + "+" + string (inc i))
                |> Seq.map (asset<StaticModel> staticModel.PackageName)
                |> Seq.takeWhile (Metadata.tryGetStaticModelMetadata >> ValueOption.isSome)
            Array.ofSeq (Seq.append [staticModel] coarser)
        else [|staticModel|]

    // decode octahedral coordinates in [0, 1] as a direction on the whole sphere, up being +y (must match the impostor
    // shaders)
    static let decodeOctahedron (coords : Vector2) =
        let signNotZero (value : single) = if value >= 0.0f then 1.0f else -1.0f
        let p = coords * 2.0f - v2One
        let y = 1.0f - abs p.X - abs p.Y
        if y >= 0.0f
        then (v3 p.X y p.Y).Normalized
        else (v3 ((1.0f - abs p.Y) * signNotZero p.X) y ((1.0f - abs p.X) * signNotZero p.Y)).Normalized

    // compute the right and up axes of an impostor frame looking back along the given direction (must match the
    // impostor shaders)
    static let computeImpostorFrameAxes (direction : Vector3) =
        let reference = if abs direction.Y < 0.999f then v3Up else v3 0.0f 0.0f 1.0f
        let right = (Vector3.Cross (reference, direction)).Normalized
        struct (right, Vector3.Cross (direction, right))

    // sample an image's pixels at texture coordinates, nearest and wrapped
    static let sampleImpostorSource (resolution : Vector2i, pixels : Vector4 array) (texCoords : Vector2) =
        let x = Math.WrapI (int (floor (texCoords.X * single resolution.X)), resolution.X)
        let y = Math.WrapI (int (floor (texCoords.Y * single resolution.Y)), resolution.Y)
        pixels[y * resolution.X + x]

    // bake the atlases of an octahedral impostor of the given surfaces, each its vertex data, its index data, and its
    // albedo, normal, roughness, and scatter images' pixels, by looking at them orthographically from the direction of
    // each frame at the given bounding sphere. Each frame is drawn with supersampling, the albedo clipped by its alpha
    // and tinted by the vertex colors, the normals turned into object space as the foliage fragment shader turns them
    // into world space, and the depths taken toward the frame's direction from the sphere's center as a fraction of its
    // radius, held in the normal atlas's alpha. Each atlas texel takes the coverage of its samples as its alpha and the
    // average of its covered samples as its values, which then spread into uncovered texels so that mipmaps don't
    // darken edges. The atlases are bgra bytes, row by row from the top.
    static let bakeImpostor
        (surfaces : struct (single array * int array * (Vector2i * Vector4 array) * (Vector2i * Vector4 array) option * (Vector2i * Vector4 array) option * (Vector2i * Vector4 array) option) array)
        (center : Vector3)
        (radius : single) =

        // allocate atlases
        let frames = Constants.Foliage.ImpostorFrames
        let frameResolution = Constants.Foliage.ImpostorFrameResolution
        let supersampling = Constants.Foliage.ImpostorSupersampling
        let atlasResolution = frames * frameResolution
        let albedos = Array.zeroCreate<byte> (atlasResolution * atlasResolution * 4)
        let normals = Array.zeroCreate<byte> (atlasResolution * atlasResolution * 4)
        let roughnesses = Array.zeroCreate<byte> (atlasResolution * atlasResolution * 4)
        let scatters = Array.zeroCreate<byte> (atlasResolution * atlasResolution * 4)

        // bake each frame
        Array.Parallel.iter (fun frameIndex ->

            // compute how to project object space positions to samples across and depth toward the frame's direction
            let frameX = frameIndex % frames
            let frameY = frameIndex / frames
            let direction = decodeOctahedron (v2 ((single frameX + 0.5f) / single frames) ((single frameY + 0.5f) / single frames))
            let struct (right, up) = computeImpostorFrameAxes direction
            let sampleResolution = frameResolution * supersampling
            let scale = single sampleResolution / (radius * 2.0f)
            let project (position : Vector3) =
                let offset = position - center
                v3 ((Vector3.Dot (offset, right) + radius) * scale) ((radius - Vector3.Dot (offset, up)) * scale) (Vector3.Dot (offset, direction))

            // draw each triangle, keeping the values of its nearest unclipped fragment in each sample
            let sampleCount = sampleResolution * sampleResolution
            let depths = Array.create sampleCount Single.NegativeInfinity
            let sampleAlbedos = Array.zeroCreate<Vector3> sampleCount
            let sampleNormals = Array.zeroCreate<Vector3> sampleCount
            let sampleRoughnesses = Array.zeroCreate<single> sampleCount
            let sampleScatters = Array.zeroCreate<Vector4> sampleCount
            let edge (a : Vector3) (b : Vector3) (x : single) (y : single) = (b.X - a.X) * (y - a.Y) - (b.Y - a.Y) * (x - a.X)
            let fieldCount = Vulkan.PhysicallyBased.StaticVertexFieldCount
            for struct (vertexData, indexData, albedoImage, normalImageOpt, roughnessImageOpt, scatterImageOpt) in surfaces do
                let vertex (index : int) =
                    let v = index * fieldCount
                    struct
                        (v3 vertexData[v] vertexData[v+1] vertexData[v+2],
                         v2 vertexData[v+3] vertexData[v+4],
                         v3 vertexData[v+9] vertexData[v+10] vertexData[v+11],
                         v4 vertexData[v+12] vertexData[v+13] vertexData[v+14] vertexData[v+15],
                         v4 vertexData[v+16] vertexData[v+17] vertexData[v+18] vertexData[v+19])
                for triangle in 0 .. dec (indexData.Length / 3) do
                    let struct (positionA, texCoordsA, normalA, tangentA, colorA) = vertex indexData[triangle * 3]
                    let struct (positionB, texCoordsB, normalB, tangentB, colorB) = vertex indexData[triangle * 3 + 1]
                    let struct (positionC, texCoordsC, normalC, tangentC, colorC) = vertex indexData[triangle * 3 + 2]
                    let a = project positionA
                    let b = project positionB
                    let c = project positionC
                    let area = edge a b c.X c.Y
                    if abs area > 0.000001f then
                        let backFacing = Vector3.Dot (normalA + normalB + normalC, direction) < 0.0f // gl_FrontFacing
                        let xMin = max 0 (int (floor (min a.X (min b.X c.X))))
                        let xMax = min (dec sampleResolution) (int (floor (max a.X (max b.X c.X))))
                        let yMin = max 0 (int (floor (min a.Y (min b.Y c.Y))))
                        let yMax = min (dec sampleResolution) (int (floor (max a.Y (max b.Y c.Y))))
                        for y in yMin .. yMax do
                            for x in xMin .. xMax do
                                let sampleX = single x + 0.5f
                                let sampleY = single y + 0.5f
                                let weightA = edge b c sampleX sampleY / area
                                let weightB = edge c a sampleX sampleY / area
                                let weightC = 1.0f - weightA - weightB
                                if weightA >= 0.0f && weightB >= 0.0f && weightC >= 0.0f then
                                    let s = y * sampleResolution + x
                                    let depth = a.Z * weightA + b.Z * weightB + c.Z * weightC
                                    if depth > depths[s] then
                                        let texCoords = texCoordsA * weightA + texCoordsB * weightB + texCoordsC * weightC
                                        let albedo = sampleImpostorSource albedoImage texCoords
                                        if albedo.W >= Constants.Foliage.AlbedoAlphaMin then

                                            // compute albedo tinted by vertex colors, whose alpha is zero only when
                                            // the model has none
                                            let color = colorA * weightA + colorB * weightB + colorC * weightC
                                            let albedo =
                                                if color.W > 0.0f then
                                                    let linear = Vector3.Multiply (Vector3.Pow (albedo.V3, v3Dup 2.2f), color.V3)
                                                    Vector3.Pow (linear, v3Dup (1.0f / 2.2f))
                                                else albedo.V3

                                            // compute normal in object space, a back face facing the opposite way
                                            let normal = (normalA * weightA + normalB * weightB + normalC * weightC).Normalized
                                            let tangentPlus = tangentA * weightA + tangentB * weightB + tangentC * weightC
                                            let tangent = tangentPlus.V3.Normalized
                                            let binormal = (Vector3.Cross (normal, tangent)).Normalized * tangentPlus.W
                                            let sign = if backFacing then -1.0f else 1.0f
                                            let normal =
                                                match normalImageOpt with
                                                | Some normalImage ->
                                                    let encoded = sampleImpostorSource normalImage texCoords
                                                    let xy = v2 (encoded.X * 2.0f - 1.0f) (encoded.Y * 2.0f - 1.0f)
                                                    let z = sqrt (max 0.0f (1.0f - Vector2.Dot (xy, xy)))
                                                    ((tangent * xy.X + binormal * xy.Y + normal * z) * sign).Normalized
                                                | None -> normal * sign

                                            // write sample
                                            depths[s] <- depth
                                            sampleAlbedos[s] <- albedo
                                            sampleNormals[s] <- normal
                                            sampleRoughnesses[s] <- match roughnessImageOpt with Some image -> (sampleImpostorSource image texCoords).X | None -> 1.0f
                                            sampleScatters[s] <- match scatterImageOpt with Some image -> sampleImpostorSource image texCoords | None -> v4Zero

            // resolve the samples of each texel
            let texelCount = frameResolution * frameResolution
            let coverages = Array.zeroCreate<single> texelCount
            let texelAlbedos = Array.zeroCreate<Vector3> texelCount
            let texelNormals = Array.zeroCreate<Vector3> texelCount
            let texelRoughnesses = Array.zeroCreate<single> texelCount
            let texelScatters = Array.zeroCreate<Vector4> texelCount
            let texelDepths = Array.zeroCreate<single> texelCount
            for texelY in 0 .. dec frameResolution do
                for texelX in 0 .. dec frameResolution do
                    let mutable covered = 0
                    let mutable albedo = v3Zero
                    let mutable normal = v3Zero
                    let mutable roughness = 0.0f
                    let mutable scatter = v4Zero
                    let mutable depth = 0.0f
                    for j in 0 .. dec supersampling do
                        for i in 0 .. dec supersampling do
                            let s = (texelY * supersampling + j) * sampleResolution + texelX * supersampling + i
                            if depths[s] > Single.NegativeInfinity then
                                covered <- inc covered
                                albedo <- albedo + sampleAlbedos[s]
                                normal <- normal + sampleNormals[s]
                                roughness <- roughness + sampleRoughnesses[s]
                                scatter <- scatter + sampleScatters[s]
                                depth <- depth + depths[s]
                    let t = texelY * frameResolution + texelX
                    if covered > 0 then
                        let scalar = 1.0f / single covered
                        coverages[t] <- single covered / single (supersampling * supersampling)
                        texelAlbedos[t] <- albedo * scalar
                        texelNormals[t] <- if normal.MagnitudeSquared > 0.0f then normal.Normalized else direction
                        texelRoughnesses[t] <- roughness * scalar
                        texelScatters[t] <- scatter * scalar
                        texelDepths[t] <- depth * scalar / radius

            // spread the values of covered texels into uncovered ones a ring at a time, as many rings as mipmaps blend
            let filled = Array.map (fun coverage -> coverage > 0.0f) coverages
            for _ in 1 .. Constants.Foliage.ImpostorSpreadRings do
                let filledPrevious = Array.copy filled
                for texelY in 0 .. dec frameResolution do
                    for texelX in 0 .. dec frameResolution do
                        let t = texelY * frameResolution + texelX
                        if not filledPrevious[t] then
                            let n =
                                if texelX > 0 && filledPrevious[t - 1] then t - 1
                                elif texelX < dec frameResolution && filledPrevious[t + 1] then t + 1
                                elif texelY > 0 && filledPrevious[t - frameResolution] then t - frameResolution
                                elif texelY < dec frameResolution && filledPrevious[t + frameResolution] then t + frameResolution
                                else -1
                            if n >= 0 then
                                texelAlbedos[t] <- texelAlbedos[n]
                                texelNormals[t] <- texelNormals[n]
                                texelRoughnesses[t] <- texelRoughnesses[n]
                                texelScatters[t] <- texelScatters[n]
                                texelDepths[t] <- texelDepths[n]
                                filled[t] <- true

            // write the frame's texels into the atlases as bgra bytes
            let toByte (value : single) = byte (Math.Clamp (value, 0.0f, 1.0f) * 255.0f + 0.5f)
            for texelY in 0 .. dec frameResolution do
                for texelX in 0 .. dec frameResolution do
                    let t = texelY * frameResolution + texelX
                    let a = ((frameY * frameResolution + texelY) * atlasResolution + frameX * frameResolution + texelX) * 4
                    let albedo = texelAlbedos[t]
                    let normal = texelNormals[t] * 0.5f + v3Dup 0.5f
                    let roughness = toByte texelRoughnesses[t]
                    let scatter = texelScatters[t]
                    albedos[a] <- toByte albedo.Z; albedos[a+1] <- toByte albedo.Y; albedos[a+2] <- toByte albedo.X; albedos[a+3] <- toByte coverages[t]
                    normals[a] <- toByte normal.Z; normals[a+1] <- toByte normal.Y; normals[a+2] <- toByte normal.X
                    normals[a+3] <- toByte (texelDepths[t] * 0.5f + 0.5f)
                    roughnesses[a] <- roughness; roughnesses[a+1] <- roughness; roughnesses[a+2] <- roughness; roughnesses[a+3] <- 255uy
                    scatters[a] <- toByte scatter.Z; scatters[a+1] <- toByte scatter.Y; scatters[a+2] <- toByte scatter.X; scatters[a+3] <- toByte scatter.W)
            [|0 .. dec (frames * frames)|]

        // fin
        struct (v2i atlasResolution atlasResolution, [|albedos; normals; roughnesses; scatters|])

    // attempt to read the pixels of an image as colors in [0, 1], decompressing it when it's a compressed dds
    static let tryReadImage (image : Image AssetTag) =
        Option.bind Vulkan.TextureData.tryGetPixels (Metadata.tryGetFilePath image)

    // compute the vertex normals of a terrain the same way the renderer does
    static let computeTerrainNormals (resolution : Vector2i) (positions : Vector3 array) normalImageOpt =
        let normalsOpt =
            match normalImageOpt with
            | Some normalImage ->
                match tryReadImage normalImage with
                | Some (imageResolution, pixels) when imageResolution = resolution ->
                    pixels
                    |> Array.map (fun pixel ->
                        let tangent = (v3 pixel.X pixel.Y pixel.Z * 2.0f - v3One).Normalized
                        v3 tangent.X tangent.Z -tangent.Y)
                    |> Some
                | Some _ | None -> None
            | None -> None
        match normalsOpt with
        | Some normals -> normals
        | None ->
            [|for y in 0 .. dec resolution.Y do
                for x in 0 .. dec resolution.X do
                    if x > 0 && y > 0 && x < dec resolution.X && y < dec resolution.Y then
                        let v  = positions[resolution.X * y + x]
                        let n  = positions[resolution.X * dec y + x]
                        let ne = positions[resolution.X * dec y + inc x]
                        let e  = positions[resolution.X * y + inc x]
                        let s  = positions[resolution.X * inc y + x]
                        let sw = positions[resolution.X * inc y + dec x]
                        let w  = positions[resolution.X * y + dec x]
                        let normalSum =
                            Vector3.Cross (ne - v, n - v) +
                            Vector3.Cross (e - v,  ne - v) +
                            Vector3.Cross (s - v,  e - v) +
                            Vector3.Cross (sw - v, s - v) +
                            Vector3.Cross (w - v,  sw - v) +
                            Vector3.Cross (n - v,  w - v)
                        normalSum.Normalized
                    else v3Up|]

    // generate a tileable texture of smooth noise with an independent pattern in each channel
    static let generateVariation (seed : int) =
        let resolution = Constants.Foliage.VariationResolution
        let period = Constants.Foliage.VariationPeriod
        let random = System.Random seed
        let gradients = Array.init (4 * period * period) (fun _ -> let a = random.NextSingle () * MathF.Tau in v2 (cos a) (sin a))
        let noise channel (x : single) (y : single) =
            let x0 = int (floor x)
            let y0 = int (floor y)
            let fx = x - single x0
            let fy = y - single y0
            let dot ix iy dx dy =
                let gradient = gradients[(channel * period + iy % period) * period + ix % period]
                gradient.X * dx + gradient.Y * dy
            let sx = fx * fx * fx * (fx * (fx * 6.0f - 15.0f) + 10.0f)
            let sy = fy * fy * fy * (fy * (fy * 6.0f - 15.0f) + 10.0f)
            let n0 = Math.Lerp (dot x0 y0 fx fy, dot (inc x0) y0 (fx - 1.0f) fy, sx)
            let n1 = Math.Lerp (dot x0 (inc y0) fx (fy - 1.0f), dot (inc x0) (inc y0) (fx - 1.0f) (fy - 1.0f), sx)
            Math.Lerp (n0, n1, sy)
        let scale = single period / single resolution
        Array.init (resolution * resolution) (fun i ->
            let x = (single (i % resolution) + 0.5f) * scale
            let y = (single (i / resolution) + 0.5f) * scale
            let channel c = Math.Clamp (noise c x y * 0.75f + 0.5f, 0.0f, 1.0f)
            v4 (channel 0) (channel 1) (channel 2) (channel 3))

    // sample the variation texture bilinearly at texture coordinates, wrapping it
    static let sampleVariationTexture (variation : Vector4 array) (u : single) (v : single) =
        let resolution = Constants.Foliage.VariationResolution
        let u = u * single resolution - 0.5f
        let v = v * single resolution - 0.5f
        let u0 = int (floor u)
        let v0 = int (floor v)
        let fu = u - single u0
        let fv = v - single v0
        let iu0 = Math.WrapI (u0, resolution)
        let iu1 = Math.WrapI (inc u0, resolution)
        let iv0 = Math.WrapI (v0, resolution) * resolution
        let iv1 = Math.WrapI (inc v0, resolution) * resolution
        let near = Vector4.Lerp (variation[iv0 + iu0], variation[iv0 + iu1], fu)
        let far = Vector4.Lerp (variation[iv1 + iu0], variation[iv1 + iu1], fu)
        Vector4.Lerp (near, far, fv)

    // sample the variation texture at a world position, wrapping it, with a second octave at a non-integer ratio
    // to hide repetition
    static let sampleVariation (variation : Vector4 array) (tileSize : single) (x : single) (z : single) =
        let tileSize = max tileSize 0.01f
        let octave0 = sampleVariationTexture variation (x / tileSize) (z / tileSize)
        let octaveRatio = Constants.Foliage.VariationOctaveRatio
        let octave1 = sampleVariationTexture variation (x * octaveRatio / tileSize) (z * octaveRatio / tileSize)
        let mixed = octave0 * 0.65f + octave1 * 0.35f
        Vector4.Clamp ((mixed - v4Dup 0.5f) * 1.5f + v4Dup 0.5f, v4Zero, v4One)

    // sample the control image at a world position, defaulting to no lean, full density, and full height
    // NOTE: a control image's RG = lean, B = density, and A = height, as with the variation texture.
    static let sampleControl (bounds : Box3) (controlOpt : (Vector2i * Vector4 array) option) (x : single) (z : single) =
        match controlOpt with
        | Some (resolution, pixels) ->
            let u = Math.Clamp ((x - bounds.Min.X) / bounds.Size.X, 0.0f, 1.0f) * single (dec resolution.X)
            let v = Math.Clamp ((z - bounds.Min.Z) / bounds.Size.Z, 0.0f, 1.0f) * single (dec resolution.Y)
            let u0 = min (int u) (resolution.X - 2 |> max 0)
            let v0 = min (int v) (resolution.Y - 2 |> max 0)
            let u1 = min (inc u0) (dec resolution.X)
            let v1 = min (inc v0) (dec resolution.Y)
            let fu = u - single u0
            let fv = v - single v0
            let texel iu iv = pixels[iv * resolution.X + iu]
            Vector4.Lerp (Vector4.Lerp (texel u0 v0, texel u1 v0, fu), Vector4.Lerp (texel u0 v1, texel u1 v1, fu), fv)
        | None -> v4 0.5f 0.5f 1.0f 1.0f

    // sample the terrain's height and interpolated normal at a world position, interpolating within the same
    // triangles that the renderer splits each quad into
    static let sampleTerrain (bounds : Box3) (resolution : Vector2i) (positions : Vector3 array) (normals : Vector3 array) (x : single) (z : single) =
        let gx = (x - bounds.Min.X) / bounds.Size.X * single (dec resolution.X)
        let gz = (z - bounds.Min.Z) / bounds.Size.Z * single (dec resolution.Y)
        let ix = int (floor gx) |> max 0 |> min (resolution.X - 2)
        let iz = int (floor gz) |> max 0 |> min (resolution.Y - 2)
        let fx = Math.Clamp (gx - single ix, 0.0f, 1.0f)
        let fz = Math.Clamp (gz - single iz, 0.0f, 1.0f)
        let i00 = resolution.X * iz + ix
        let i10 = i00 + 1
        let i01 = i00 + resolution.X
        let i11 = i01 + 1
        let (ia, ib, ic, wa, wb, wc) =
            if fx + fz <= 1.0f
            then (i00, i10, i01, 1.0f - fx - fz, fx, fz) // (x, z), (x + 1, z), (x, z + 1)
            else (i11, i10, i01, fx + fz - 1.0f, 1.0f - fz, 1.0f - fx) // (x + 1, z + 1), (x + 1, z), (x, z + 1)
        let height = positions[ia].Y * wa + positions[ib].Y * wb + positions[ic].Y * wc
        let normal = (normals[ia] * wa + normals[ib] * wb + normals[ic] * wc).Normalized
        struct (height, normal)

    // attempt to create a foliage field covering its terrain
    static let tryCreateField (entity : Entity) (terrain : Entity) world =

        // gather the inputs to generation, all up front since cells are generated in parallel
        let terrainBounds = terrain.GetBounds world
        let heightMap = terrain.GetHeightMap world
        let normalImageOpt = terrain.GetNormalImageOpt world
        let presenceConferred = entity.GetPresenceConferred world
        let static_ = entity.GetStatic world
        let castShadow = entity.GetCastShadow world
        let shadowObstructs = entity.GetShadowObstructs world
        let staticModel = entity.GetStaticModel world
        let material = entity.GetMaterial world
        let materialProperties = entity.GetMaterialProperties world
        let controlImageOpt = entity.GetControlImageOpt world
        let density = entity.GetDensity world
        let cellSize = max (entity.GetCellSize world) 1.0f
        let heightRange = entity.GetHeightRange world
        let widthScalar = entity.GetWidthScalar world
        let leanMaxAngle = entity.GetLeanMax world
        let leanFromTerrain = entity.GetLeanFromTerrain world
        let slopeMax = entity.GetSlopeMax world
        let slopeFade = entity.GetSlopeFade world
        let variationTileSize = entity.GetVariationTileSize world
        let densityVariation = entity.GetDensityVariation world
        let heightVariation = entity.GetHeightVariation world
        let brightnessVariation = entity.GetBrightnessVariation world
        let tint = entity.GetTint world
        let tintVariation = entity.GetTintVariation world
        let seed = entity.GetSeed world
        let layers = max (entity.GetLayers world) 1
        let impostor = entity.GetImpostor world

        // attempt to create field
        match HeightMap.tryGetMetadata Metadata.tryGetFilePath terrainBounds v2One heightMap with
        | ValueSome heightMapMetadata ->
            match Metadata.tryGetStaticModelMetadata staticModel with
            | ValueSome model ->
                let resolution = heightMapMetadata.Resolution
                let positions = Array.map fst' heightMapMetadata.PositionsAndTexCoordses
                let normals = computeTerrainNormals resolution positions normalImageOpt
                let variation = generateVariation seed
                let controlOpt = Option.bind tryReadImage controlImageOpt
                let lods =
                    findLods staticModel
                    |> Array.map (fun lod -> struct (lod, (Metadata.getStaticModelMetadata lod).Surfaces.Length))

                // bake the impostor of the coarsest level of detail when desired, gathering each of its surfaces'
                // vertex data, index data, and images, a surface's mesh found by the order that its node's meshes
                // become surfaces in, then bounding its vertices by a sphere around their box's center. It doesn't
                // bake when an albedo can't be read, since its alpha shapes the leaves.
                let impostorBakeOpt =
                    let struct (lodLast, _) = Array.last lods
                    let model = Metadata.getStaticModelMetadata lodLast
                    match model.SceneOpt with
                    | Some scene when impostor ->
                        let meshOrdinals = Dictionary<Assimp.Node, int> HashIdentity.Reference
                        let materialDefault = Material.defaultMaterial
                        let image tryGetImage materialIndex (imageDefault : Image AssetTag) (imageOverrideOpt : Image AssetTag voption) =
                            match imageOverrideOpt with
                            | ValueSome image -> image
                            | ValueNone ->
                                match tryGetImage materialIndex lodLast with
                                | ValueSome image -> image
                                | ValueNone -> imageDefault
                        let surfaceOpts =
                            model.Surfaces |> Array.map (fun surface ->
                                let meshOrdinal = match meshOrdinals.TryGetValue surface.SurfaceNode with (true, ordinal) -> ordinal | (false, _) -> 0
                                meshOrdinals[surface.SurfaceNode] <- inc meshOrdinal
                                let meshIndex = surface.SurfaceNode.MeshIndices[meshOrdinal]
                                let indexDataEntry = scene.Metadata["IndexData" + string meshIndex]
                                let indexData = indexDataEntry.Data :?> int array
                                let (vertexData, indexData, _) = Vulkan.PhysicallyBased.createPhysicallyBasedStaticMesh indexData scene.Meshes[meshIndex]
                                let materialIndex = surface.SurfaceMaterialIndex
                                let albedoOpt = tryReadImage (image Metadata.tryGetStaticModelAlbedoImage materialIndex materialDefault.AlbedoImage material.AlbedoImageOpt)
                                let normalOpt = tryReadImage (image Metadata.tryGetStaticModelNormalImage materialIndex materialDefault.NormalImage material.NormalImageOpt)
                                let roughnessOpt = tryReadImage (image Metadata.tryGetStaticModelRoughnessImage materialIndex materialDefault.RoughnessImage material.RoughnessImageOpt)
                                let scatterOpt = tryReadImage (image Metadata.tryGetStaticModelScatterImage materialIndex materialDefault.ScatterImage material.ScatterImageOpt)
                                match albedoOpt with
                                | Some albedo -> Some struct (vertexData, indexData, albedo, normalOpt, roughnessOpt, scatterOpt)
                                | None -> None)
                        if surfaceOpts.Length > 0 && Array.forall Option.isSome surfaceOpts then
                            let surfaces = Array.map Option.get surfaceOpts
                            let fieldCount = Vulkan.PhysicallyBased.StaticVertexFieldCount
                            let positions =
                                [|for struct (vertexData, _, _, _, _, _) in surfaces do
                                    for v in 0 .. dec (vertexData.Length / fieldCount) do
                                        v3 vertexData[v * fieldCount] vertexData[v * fieldCount + 1] vertexData[v * fieldCount + 2]|]
                            let positionMin = Array.fold (fun (min : Vector3) position -> Vector3.Min (min, position)) positions[0] positions
                            let positionMax = Array.fold (fun (max : Vector3) position -> Vector3.Max (max, position)) positions[0] positions
                            let center = (positionMin + positionMax) * 0.5f
                            let radius = positions |> Array.fold (fun radius position -> max radius (position - center).Magnitude) 0.001f
                            let struct (atlasResolution, atlases) = bakeImpostor surfaces center radius
                            let impostor =
                                { StaticModel = asset Assets.Default.PackageName ("FoliageImpostor" + string Gen.id)
                                  Images = Array.init atlases.Length (fun _ -> asset Assets.Default.PackageName ("FoliageImpostorAtlas" + string Gen.id))
                                  Center = center
                                  Radius = radius }
                            let surfaceDescriptor =
                                { Positions = [|v3 -1.0f -1.0f 0.0f; v3 1.0f -1.0f 0.0f; v3 1.0f 1.0f 0.0f; v3 -1.0f 1.0f 0.0f|]
                                  TexCoordses = [|v2 0.0f 1.0f; v2 1.0f 1.0f; v2 1.0f 0.0f; v2 0.0f 0.0f|]
                                  TexCoordses2 = Array.create 4 v2Zero
                                  TexCoordses3 = Array.create 4 v2Zero
                                  Normals = Array.create 4 (v3 0.0f 0.0f 1.0f)
                                  Tangents = Array.create 4 (v4 1.0f 0.0f 0.0f 1.0f)
                                  Colors = Array.create 4 colorZero
                                  Indices = [|0; 1; 2; 0; 2; 3|]
                                  ModelMatrix = m4Identity
                                  Bounds = box3 (center - v3Dup radius) (v3Dup (radius * 2.0f))
                                  MaterialProperties = model.Surfaces[0].SurfaceMaterialProperties
                                  IgnoreLightMaps = model.Surfaces[0].SurfaceMaterialProperties.IgnoreLightMaps
                                  AlbedoImage = impostor.Images[0]
                                  RoughnessImage = impostor.Images[2]
                                  MetallicImage = materialDefault.MetallicImage
                                  AmbientOcclusionImage = materialDefault.AmbientOcclusionImage
                                  EmissionImage = materialDefault.EmissionImage
                                  NormalImage = impostor.Images[1]
                                  HeightImage = asset Assets.Default.PackageName Assets.Default.BlackName // unused
                                  SubdermalImage = materialDefault.SubdermalImage
                                  FinenessImage = materialDefault.FinenessImage
                                  ScatterImage = impostor.Images[3]
                                  SharedImage0 = materialDefault.SharedImage0
                                  SharedImage1 = materialDefault.SharedImage1
                                  SharedImage2 = materialDefault.SharedImage2
                                  UserDefinedImage0 = materialDefault.UserDefinedImage0
                                  UserDefinedImage1 = materialDefault.UserDefinedImage1
                                  UserDefinedImage2 = materialDefault.UserDefinedImage2
                                  CullMode = CullNone
                                  Clipped = true
                                  DepthTest = LessThanTest
                                  DepthWrite = true
                                  Blend = Transparent
                                  PipelineName = Constants.Render.PipelineNameFoliageImpostor }
                            Some struct (impostor, atlasResolution, atlases, surfaceDescriptor)
                        else
                            Log.infoOnce ("Cannot bake an impostor of foliage '" + scstring staticModel + "' with an unreadable albedo.")
                            None
                    | Some _ | None -> None
                let lods =
                    match impostorBakeOpt with
                    | Some struct (impostor, _, _, _) -> Array.append lods [|struct (impostor.StaticModel, 1)|]
                    | None -> lods
                let modelHeight = max model.Bounds.Max.Y 0.01f

                // generate the instances of a cell
                let generateCell (cellX : int) (cellZ : int) =

                    // compute cell extent and candidate spacing
                    let bounds = terrainBounds
                    let cellMin = v2 (bounds.Min.X + single cellX * cellSize) (bounds.Min.Z + single cellZ * cellSize)
                    let candidatesPerAxis = cellSize * sqrt (max density 0.0f) |> ceil |> int |> max 1
                    let spacing = cellSize / single candidatesPerAxis
                    let random = System.Random ((seed * 92821 + cellX) * 68917 + cellZ)

                    // compute placement constants
                    let leanMax = sin (Math.Clamp (leanMaxAngle, 0.0f, MathF.PI_OVER_2))
                    let modelBounds = model.Bounds
                    let modelRadius = [|modelBounds.Min.X; modelBounds.Max.X; modelBounds.Min.Z; modelBounds.Max.Z|] |> Array.map abs |> Array.max
                    let albedo = materialProperties.Albedo

                    // generate instances, assigning each to a random layer from a stream apart from placement's so
                    // that the layers share the instances in proportion without changing where they're placed
                    let layerRandom = System.Random ((seed * 48611 + cellX) * 75307 + cellZ)
                    let itemsByLayer = Array.init layers (fun _ -> List<StaticModelSurfacePreBatchItem> ())
                    for j in 0 .. dec candidatesPerAxis do
                        for i in 0 .. dec candidatesPerAxis do

                            // draw every random value up front so that each candidate consumes the same randomness
                            let jitterX = random.NextSingle ()
                            let jitterZ = random.NextSingle ()
                            let acceptance = random.NextSingle ()
                            let yaw = random.NextSingle () * MathF.Tau
                            let heightRandom = random.NextSingle ()
                            let leanRandom = v2 (random.NextSingle () * 2.0f - 1.0f) (random.NextSingle () * 2.0f - 1.0f)
                            let colorRandom = v2 (random.NextSingle ()) (random.NextSingle ())

                            // place candidate within the terrain
                            let x = cellMin.X + (single i + jitterX) * spacing
                            let z = cellMin.Y + (single j + jitterZ) * spacing
                            if x >= bounds.Min.X && x <= bounds.Max.X && z >= bounds.Min.Z && z <= bounds.Max.Z then

                                // compute density from control, variation, and slope
                                let control = sampleControl bounds controlOpt x z
                                let variation = sampleVariation variation variationTileSize x z
                                let struct (height, terrainNormal) = sampleTerrain bounds resolution positions normals x z
                                let slope = acos (Math.Clamp (terrainNormal.Y, -1.0f, 1.0f))
                                let slopeDensity =
                                    if slope <= slopeMax then 1.0f
                                    elif slopeFade > 0.0f then max 0.0f (1.0f - (slope - slopeMax) / slopeFade)
                                    else 0.0f
                                let density = control.Z * Math.Lerp (1.0f, variation.Z, Math.Clamp (densityVariation, 0.0f, 1.0f)) * slopeDensity
                                if acceptance < density then

                                    // compute lean from control, variation, and randomness relative to world up, then
                                    // blend it toward the terrain normal
                                    let leanControl = v2 (control.X * 2.0f - 1.0f) (control.Y * 2.0f - 1.0f)
                                    let leanVariation = v2 (variation.X * 2.0f - 1.0f) (variation.Y * 2.0f - 1.0f) * leanMax
                                    let lean = leanControl + leanVariation + leanRandom * leanMax * 0.35f
                                    let lean = if lean.Magnitude > 0.95f then lean.Normalized * 0.95f else lean
                                    let up = v3 lean.X (sqrt (1.0f - lean.MagnitudeSquared)) lean.Y
                                    let up = (Vector3.Lerp (up, terrainNormal, Math.Clamp (leanFromTerrain, 0.0f, 1.0f))).Normalized

                                    // compute height
                                    let heightScalar = control.W * (1.0f + Math.Clamp (heightVariation, 0.0f, 1.0f) * (variation.W * 2.0f - 1.0f))
                                    let instanceHeight = Math.Lerp (heightRange.X, heightRange.Y, heightRandom) * max heightScalar 0.1f / modelHeight

                                    // compute transform
                                    let tilt =
                                        let axis = Vector3.Cross (v3Up, up)
                                        if axis.MagnitudeSquared > 0.000001f
                                        then Quaternion.CreateFromAxisAngle (axis.Normalized, acos (Math.Clamp (up.Y, -1.0f, 1.0f)))
                                        else Quaternion.Identity
                                    let rotation = tilt * Quaternion.CreateFromAxisAngle (v3Up, yaw)
                                    let scale = v3 (instanceHeight * widthScalar) instanceHeight (instanceHeight * widthScalar)
                                    let position = v3 x height z
                                    let modelMatrix = Matrix4x4.CreateScale scale * Matrix4x4.CreateFromQuaternion rotation * Matrix4x4.CreateTranslation position

                                    // compute bounds generously enough to cover lean and wind
                                    let height = modelHeight * instanceHeight
                                    let radius = modelRadius * scale.X + height * 0.75f
                                    let instanceBounds = box3 (position - v3 radius (height * 0.25f) radius) (v3 (radius * 2.0f) (height * 1.25f) (radius * 2.0f))

                                    // compute material properties, varying the entity's albedo by darkening it and
                                    // tinting it toward the tint color by random amounts
                                    let brightness = 1.0f - Math.Clamp (brightnessVariation, 0.0f, 1.0f) * colorRandom.X
                                    let tintAmount = Math.Clamp (tintVariation, 0.0f, 1.0f) * colorRandom.Y
                                    let albedoVariation =
                                        color
                                            (brightness * Math.Lerp (1.0f, tint.R, tintAmount))
                                            (brightness * Math.Lerp (1.0f, tint.G, tintAmount))
                                            (brightness * Math.Lerp (1.0f, tint.B, tintAmount))
                                            1.0f
                                    let properties = { materialProperties with AlbedoOpt = ValueSome (albedo * albedoVariation) }

                                    // add instance to a random layer
                                    let layer = min (int (layerRandom.NextSingle () * single layers)) (dec layers)
                                    itemsByLayer[layer].Add
                                        { ModelMatrix = modelMatrix
                                          CastShadow = castShadow
                                          Static = static_
                                          ShadowObstructs = shadowObstructs
                                          Presence = presenceConferred
                                          Inset = box2Zero
                                          MaterialProperties = properties
                                          Bounds = instanceBounds }
                    let itemsByLayer = itemsByLayer |> Array.map (fun items -> items.ToArray ())

                    // compute cell footprint, bounds and vertical scale range covering every layer, and pre-batch ids
                    let items = Array.concat itemsByLayer
                    let cellFootprint =
                        let gridIndex (value : single) (start : single) (size : single) (count : int) =
                            int ((value - start) / size * single (dec count)) |> max 0 |> min (dec count)
                        let ix0 = gridIndex cellMin.X bounds.Min.X bounds.Size.X resolution.X
                        let ix1 = gridIndex (cellMin.X + cellSize) bounds.Min.X bounds.Size.X resolution.X
                        let iz0 = gridIndex cellMin.Y bounds.Min.Z bounds.Size.Z resolution.Y
                        let iz1 = gridIndex (cellMin.Y + cellSize) bounds.Min.Z bounds.Size.Z resolution.Y
                        let mutable heightMin = Single.MaxValue
                        let mutable heightMax = Single.MinValue
                        for iz in iz0 .. min (inc iz1) (dec resolution.Y) do
                            for ix in ix0 .. min (inc ix1) (dec resolution.X) do
                                let height = positions[resolution.X * iz + ix].Y
                                heightMin <- min heightMin height
                                heightMax <- max heightMax height
                        box3 (v3 cellMin.X heightMin cellMin.Y) (v3 cellSize (heightMax - heightMin) cellSize)
                    let cellBounds =
                        if items.Length > 0
                        then items |> Array.fold (fun (bounds : Box3) item -> bounds.Combine item.Bounds) items[0].Bounds
                        else box3 (v3 cellMin.X bounds.Min.Y cellMin.Y) (v3 cellSize bounds.Size.Y cellSize)
                    let cellVerticalScaleRange =
                        if items.Length > 0 then
                            let verticalScales =
                                items |> Array.map (fun item ->
                                    (v3 item.ModelMatrix.M21 item.ModelMatrix.M22 item.ModelMatrix.M23).Magnitude)
                            v2 (Array.min verticalScales) (Array.max verticalScales)
                        else v2One
                    let preBatchIds =
                        itemsByLayer |> Array.map (fun _ ->
                            lods |> Array.map (fun struct (_, surfaceCount) -> Array.init surfaceCount (fun _ -> Gen.id)))
                    { Bounds = cellBounds
                      Footprint = cellFootprint
                      Items = itemsByLayer
                      VerticalScaleRange = cellVerticalScaleRange
                      PreBatchIds = preBatchIds }

                // generate every cell of the terrain, in parallel since each cell is seeded independently
                let cellsX = terrainBounds.Size.X / cellSize |> ceil |> int |> max 1
                let cellsZ = terrainBounds.Size.Z / cellSize |> ceil |> int |> max 1
                let cells = Array.Parallel.init (cellsX * cellsZ) (fun cellIndex -> generateCell (cellIndex % cellsX) (cellIndex / cellsX))
                let impostorCreationOpt = Option.map (fun struct (_, atlasResolution, atlases, surfaceDescriptor) -> struct (atlasResolution, atlases, surfaceDescriptor)) impostorBakeOpt

                // fin, keeping only what outlives generation since what's sampled during it grows with the terrain
                let field =
                    { Bounds = terrainBounds
                      ModelHeight = modelHeight
                      Lods = lods
                      ImpostorOpt = Option.map (fun struct (impostor, _, _, _) -> impostor) impostorBakeOpt
                      Cells = cells }
                Some (field, impostorCreationOpt)

            | ValueNone -> Log.infoOnce ("Could not find foliage model '" + scstring staticModel + "'."); None
        | ValueNone -> None

    // compute the shapes of each cell's body, a convex hull of each named surface of the finest level of detail for
    // every instance in the cell, each surface placed as the renderer places it
    static let computeCellBodyShapes (field : FoliageField) (surfaceIndices : int Set) =
        let struct (staticModel, _) = field.Lods[0]
        match Metadata.tryGetStaticModelMetadata staticModel with
        | ValueSome model ->
            let surfaceIndices = surfaceIndices |> Seq.filter (fun i -> i >= 0 && i < model.Surfaces.Length) |> Array.ofSeq
            field.Cells |> Array.map (fun cell ->
                [for items in cell.Items do
                    for item in items do
                        for surfaceIndex in surfaceIndices do
                            let surface = model.Surfaces[surfaceIndex]
                            let surfaceMatrix = if surface.SurfaceMatrixIsIdentity then item.ModelMatrix else surface.SurfaceMatrix * item.ModelMatrix
                            StaticModelSurfaceShape
                                { StaticModel = staticModel
                                  SurfaceIndex = surfaceIndex
                                  Profile = Convex
                                  TransformOpt = Some (Affine.makeFromMatrix surfaceMatrix)
                                  PropertiesOpt = None }])
        | ValueNone -> Array.create field.Cells.Length []

    // destroy the bodies of a field's cells, which is harmless for cells that have no body
    static let destroyCellBodies (entity : Entity) (field : FoliageField) world =
        let bodyIds = [for cellIndex in 0 .. dec field.Cells.Length -> { BodySource = entity; BodyIndex = cellIndex }]
        World.destroyBodies3d bodyIds world

    // discard the generated field, destroying its cells' bodies and its impostor's static model and images, so that the
    // next render regenerates them
    static let discardField (entity : Entity) world =
        match entity.GetFoliageFieldOpt world with
        | Some field ->
            destroyCellBodies entity field world
            match field.ImpostorOpt with
            | Some impostor ->
                World.destroyUserDefinedStaticModel impostor.StaticModel world
                for image in impostor.Images do World.destroyUserDefinedImage3d image world
            | None -> ()
            entity.SetFoliageFieldOpt None world
        | None -> ()

    // recreate the bodies from their changed properties
    static let handlePropagatePhysics (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.PropagatePhysics world
        Cascade

    // generate the field if it was discarded, creating its impostor's images and static model
    static let tryEnsureField (entity : Entity) world =
        match entity.GetFoliageFieldOpt world with
        | Some _ as fieldOpt -> fieldOpt
        | None ->
            match tryGetTerrain entity world with
            | Some terrain ->
                match tryCreateField entity terrain world with
                | Some (field, impostorCreationOpt) ->
                    match (field.ImpostorOpt, impostorCreationOpt) with
                    | (Some impostor, Some struct (atlasResolution, atlases, surfaceDescriptor)) ->
                        for (image, atlas) in Array.zip impostor.Images atlases do
                            World.createUserDefinedImage3d atlasResolution atlas image world
                        World.createUserDefinedStaticModel [|surfaceDescriptor|] surfaceDescriptor.Bounds impostor.StaticModel world
                    | (_, _) -> ()
                    entity.SetFoliageFieldOpt (Some field) world
                    Some field
                | None -> None
            | None -> None

    // discard the generated field so that it regenerates from its current inputs, rebuilding the bodies made of it
    static let regenerateField (entity : Entity) world =
        discardField entity world
        entity.PropagatePhysics world

    // regenerate the field from its changed inputs
    static let handleGenerationChange (evt : Event<ChangeData, Entity>) (world : World) =
        regenerateField evt.Subscriber world
        Cascade

    // regenerate the field from the reloaded assets, rebaking its impostor from its reloaded model and images
    static let handleAssetsReload (evt : Event<unit, Entity>) (world : World) =
        regenerateField evt.Subscriber world
        Cascade

    // watch the terrain's inputs to generation
    // NOTE: using manual unsubscription (in Unregister, which also runs when the facet is removed, and when the terrain
    // address changes) since the terrain can change during the life of the facet.
    static let subscribeTerrain (entity : Entity) world =
        match tryGetTerrain entity world with
        | Some terrain ->
            World.subscribeFacetPlus Gen.id64 (nameof handleGenerationChange) (terrain.ChangeEvent (nameof terrain.Transform)) entity (nameof FoliageFacet) world |> ignore
            World.subscribeFacetPlus Gen.id64 (nameof handleGenerationChange) terrain.HeightMap.ChangeEvent entity (nameof FoliageFacet) world |> ignore
            World.subscribeFacetPlus Gen.id64 (nameof handleGenerationChange) terrain.NormalImageOpt.ChangeEvent entity (nameof FoliageFacet) world |> ignore
        | None -> ()

    // stop watching the terrain at the given address, which may no longer exist
    static let unsubscribeTerrain (terrainAddress : Entity Address) (entity : Entity) world =
        match tryResolve terrainAddress entity with
        | Some terrain ->
            World.unsubscribeFacet5 (nameof handleGenerationChange) (terrain.ChangeEvent (nameof terrain.Transform)) entity (nameof FoliageFacet) world
            World.unsubscribeFacet5 (nameof handleGenerationChange) terrain.HeightMap.ChangeEvent entity (nameof FoliageFacet) world
            World.unsubscribeFacet5 (nameof handleGenerationChange) terrain.NormalImageOpt.ChangeEvent entity (nameof FoliageFacet) world
        | None -> ()

    // move the terrain subscriptions from the previously addressed terrain to the newly addressed one and discard the
    // field generated for the old one
    static let handleTerrainChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        unsubscribeTerrain (evt.Data.Previous :?> Entity Address) entity world
        subscribeTerrain entity world
        regenerateField entity world
        Cascade

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.PresenceConferred Exterior
         define Entity.Static true
         define Entity.AlwaysUpdate true // so that its time advances while it's static
         define Entity.CastShadow false
         define Entity.ShadowObstructs false
         define Entity.StaticModel Assets.Default.FoliageModel
         define Entity.Material { Material.empty with SharedImage0Opt = ValueSome Assets.Default.FoliageWindUncompressed }
         define Entity.MaterialProperties { MaterialProperties.empty with ScatterTypeOpt = ValueSome FoliageScatter }
         define Entity.ControlImageOpt None
         define Entity.Density 1.0f // instances per square meter at full density
         define Entity.CellSize 64.0f // edge length of the square cells that instances generate in
         define Entity.DrawDistance 256.0f // distance at which instances have fully faded away
         define Entity.Layers 1 // layers sharing the instances at random, each drawing less far than the last
         define Entity.LayerDrawDistanceScalar 0.5f // multiple of the previous layer's draw distance a layer draws to
         define Entity.LodScreenSize 0.1f // fraction of the viewport height below which instances use coarser detail
         define Entity.Impostor false // whether an impostor baked from the coarsest level of detail draws after it
         define Entity.HeightRange (v2 0.5f 1.5f) // range of instance heights before height variation
         define Entity.WidthScalar 1.0f // horizontal scale of instances as a multiple of their height
         define Entity.LeanMax 0.34906585f // maximum generated lean
         define Entity.LeanFromTerrain 0.5f // portion of lean taken from the terrain normal, from 0 to 1
         define Entity.SlopeMax 0.61086524f // steepest terrain slope with full density
         define Entity.SlopeFade 0.17453293f // span of slope beyond the maximum over which density fades out
         define Entity.VariationTileSize 64.0f // span covered by one tile of the generated variation texture
         define Entity.DensityVariation 0.5f // how much the variation texture thins density, from 0 to 1
         define Entity.HeightVariation 0.5f // how much the variation texture scales height, from 0 to 1
         define Entity.BrightnessVariation 0.25f // how much instances darken at random, from 0 to 1
         define Entity.Tint (color 1.0f 0.8f 0.35f 1.0f) // color that instances are tinted toward at random
         define Entity.TintVariation 0.25f // how far instances are tinted toward the tint at most, from 0 to 1
         define Entity.Seed 0 // seed of instance placement and of the generated variation texture
         define Entity.WindDirection (v2 1.0f 0.5f) // horizontal direction (x, z) that the wind blows toward
         define Entity.WindStrength 0.25f // how far gusts bend instances
         define Entity.WindSpeed 6.0f // how fast gusts travel
         define Entity.FlutterStrength 0.05f // how far flutter shakes instances
         define Entity.BodyEnabled true
         define Entity.Friction Constants.Physics.FrictionDefault
         define Entity.Restitution 0.0f
         define Entity.CollisionDetection Discrete
         define Entity.CollisionCategories "1"
         define Entity.CollisionMask Constants.Physics.CollisionWildcard
         define Entity.FoliageBodySurfaceIndices Set.empty // finest level surfaces each instance has a body shape of
         define Entity.Terrain (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Terrain"|])
         nonPersistent Entity.FoliageFieldOpt None
         define Entity.FoliageTime GameTime.zero
         define Entity.GustOffset v2Zero // how far the wind has carried gusts along each axis
         nonPersistent Entity.AwakeTimeStamp 0L
         computed Entity.Awake (fun (entity : Entity) world -> entity.GetAwakeTimeStamp world = world.UpdateTime) None]

    override this.Register (entity, world) =
        World.sense (nameof handleGenerationChange) entity.PresenceConferred.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Static.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.CastShadow.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.ShadowObstructs.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.StaticModel.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Material.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.MaterialProperties.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.ControlImageOpt.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Density.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Layers.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Impostor.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.CellSize.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.HeightRange.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.WidthScalar.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.LeanMax.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.LeanFromTerrain.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.SlopeMax.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.SlopeFade.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.VariationTileSize.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.DensityVariation.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.HeightVariation.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.BrightnessVariation.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Tint.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.TintVariation.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleGenerationChange) entity.Seed.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleTerrainChange) entity.Terrain.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handleAssetsReload) Game.AssetsReloadEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.BodyEnabled.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.Friction.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.Restitution.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.CollisionDetection.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.CollisionCategories.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.CollisionMask.ChangeEvent entity (nameof FoliageFacet) world
        World.sense (nameof handlePropagatePhysics) entity.FoliageBodySurfaceIndices.ChangeEvent entity (nameof FoliageFacet) world
        subscribeTerrain entity world
        entity.SetAwakeTimeStamp world.UpdateTime world

    override this.Unregister (entity, world) =
        unsubscribeTerrain (entity.GetTerrain world) entity world
        discardField entity world

    override this.RegisterPhysics (entity, world) =
        let surfaceIndices = entity.GetFoliageBodySurfaceIndices world
        match (if surfaceIndices.IsEmpty then None else tryEnsureField entity world) with
        | Some field ->
            let cellBodyShapes = computeCellBodyShapes field surfaceIndices
            let bodiesProperties =
                [for (cellIndex, bodyShapes) in Array.indexed cellBodyShapes do
                    if not bodyShapes.IsEmpty then
                        { Enabled = entity.GetBodyEnabled world
                          Center = v3Zero
                          Rotation = quatIdentity
                          Scale = v3One
                          BodyShape = BodyShapes bodyShapes
                          BodyType = Static
                          SleepingAllowed = true
                          Friction = entity.GetFriction world
                          Restitution = entity.GetRestitution world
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
                          CollisionDetection = entity.GetCollisionDetection world
                          CollisionGroup = 0
                          CollisionCategories = Physics.categorizeCollisionMask (entity.GetCollisionCategories world)
                          CollisionMask = Physics.categorizeCollisionMask (entity.GetCollisionMask world)
                          Sensor = false
                          BodyIndex = cellIndex }]
            if not bodiesProperties.IsEmpty then World.createBodies3d entity bodiesProperties world
        | None -> ()

    override this.UnregisterPhysics (entity, world) =
        match entity.GetFoliageFieldOpt world with
        | Some field -> destroyCellBodies entity field world
        | None -> ()

    override this.PreUpdate (entity, world) =
        if entity.GetEnabled world then
            let foliageDelta = entity.GetFoliageDelta world
            let windDirection = entity.GetWindDirection world
            let direction = if windDirection.MagnitudeSquared > 0.0f then windDirection.Normalized else v2 1.0f 0.0f
            entity.SetFoliageTime (entity.GetFoliageTime world + foliageDelta) world
            entity.SetGustOffset (entity.GetGustOffset world + direction * entity.GetWindSpeed world * foliageDelta.SecondsF) world

    override this.Render (renderPass, entity, world) =

        // generate the field if it was discarded, doing so when rendering rather than updating so that foliage can be
        // static, and so that, without bodies, it's generated only when it's rendered, then render it
        match tryEnsureField entity world with
        | Some field when field.Cells.Length > 0 ->

            // determine how the render pass renders the field - the point to render cells nearest first from, which
            // cells to render, the draw distance that fades them away, whether that draw distance also culls them,
            // whether levels cross-fade, and whether the impostor is used, which a vista shadow uses the coarsest level
            // in place of. Draw distances are to the nearest point of a cell's bounds in 3d, matching the shader's
            // fading by each instance's root distance, so no instance is culled before it fades away. A vista shadow
            // covers its whole terrain however far it is from the eye, so its draw distance is infinite, and it's
            // rendered from its own origin at its terrain's center rather than from the eye so that it comes out the
            // same wherever the eye is when it's rendered. Light maps are rendered from their light probe's origin,
            // which isn't known here, so their cells are found by the light map's bounds alone, leaving the shader to
            // fade away the instances beyond the draw distance from that origin.
            let eyeCenter = World.getEye3dCenter world
            let drawDistance = max (entity.GetDrawDistance world) 0.0f
            let passOpt =
                match renderPass with
                | NormalPass ->
                    let presenceConferred = entity.GetPresenceConferred world
                    let interiorOpt = ValueSome (World.getEye3dFrustumInterior world)
                    let exterior = World.getEye3dFrustumExterior world
                    let intersects (cell : FoliageCell) = Presence.intersects3d interiorOpt exterior presenceConferred cell.Bounds
                    Some struct (eyeCenter, intersects, drawDistance, true, true, true)
                | ShadowPass (_, shadowFaceInfoOpt, shadowLightType, _, _, shadowFrustum) ->
                    if entity.GetCastShadow world then
                        let intersects (cell : FoliageCell) = shadowFrustum.Intersects cell.Bounds
                        match (shadowLightType, shadowFaceInfoOpt) with
                        | (CascadedLight, Some (shadowLevel, shadowView, _)) when shadowLevel = Constants.Render.ShadowVistaLevel ->
                            let vistaOrigin = shadowView.Inverted.Translation
                            Some struct (vistaOrigin, intersects, Single.PositiveInfinity, false, false, false)
                        | (_, _) -> Some struct (eyeCenter, intersects, drawDistance, true, true, true)
                    else None
                | ObstructionPass (_, _, _, obstructionFrustum) ->
                    if entity.GetCastShadow world && entity.GetShadowObstructs world then
                        let intersects (cell : FoliageCell) = obstructionFrustum.Intersects cell.Bounds
                        Some struct (eyeCenter, intersects, drawDistance, true, false, true)
                    else None
                | LightMapPass (_, lightMapBounds) ->
                    let intersects (cell : FoliageCell) = lightMapBounds.Intersects cell.Bounds
                    Some struct (lightMapBounds.Center, intersects, drawDistance, false, false, true)
                | ReflectionPass (_, _) -> None
            match passOpt with
            | Some struct (sortCenter, intersects, drawDistance, drawDistanceCulls, lodsCrossFade, impostorUsed) ->

                // find how far the wind has carried gusts, wrapped over the tile that the gust noise repeats over
                let foliageTime = entity.GetFoliageTime world
                let windDirection = entity.GetWindDirection world
                let direction = if windDirection.MagnitudeSquared > 0.0f then windDirection.Normalized else v2 1.0f 0.0f
                let gustOffset = entity.GetGustOffset world
                let gustTileSize = Constants.Foliage.GustTileSize
                let gustOffset = v2 (Math.WrapF (gustOffset.X, gustTileSize)) (Math.WrapF (gustOffset.Y, gustTileSize))

                // compute wind settings as an override of the items' shared settings, leaving the fade settings to each
                // pre-batch
                let cycle = Constants.Foliage.WindCycle
                let phase = single ((foliageTime.Seconds / float cycle) % 1.0)
                let windProperties =
                    { MaterialProperties.empty with
                        SharedSetting0Opt = ValueSome phase
                        SharedSetting1Opt = ValueSome (entity.GetWindStrength world)
                        SharedSetting2Opt = ValueSome gustOffset.X
                        SharedSetting3Opt = ValueSome gustOffset.Y
                        SharedSetting4Opt = ValueSome (atan2 direction.Y direction.X)
                        SharedSetting7Opt = ValueSome (entity.GetFlutterStrength world) }

                // collect the visible cells, nearest first so that they render first and occlude what's behind them
                let distanceSquared (center : Vector3) (bounds : Box3) = // to the nearest point
                    let dx = max (max (bounds.Min.X - center.X) (center.X - bounds.Max.X)) 0.0f
                    let dy = max (max (bounds.Min.Y - center.Y) (center.Y - bounds.Max.Y)) 0.0f
                    let dz = max (max (bounds.Min.Z - center.Z) (center.Z - bounds.Max.Z)) 0.0f
                    dx * dx + dy * dy + dz * dz
                let cellsVisible =
                    field.Cells
                    |> Array.filter (fun cell ->
                        intersects cell &&
                        (not drawDistanceCulls || distanceSquared eyeCenter cell.Bounds <= drawDistance * drawDistance))
                    |> Array.sortBy (fun cell -> Vector3.DistanceSquared (cell.Bounds.Center, sortCenter))

                // build pre-batches of the visible cells from their cached items. Each layer draws to its own draw
                // distance, the first to the pass's, and uses no level coarser than its shortest instance reaches at
                // it. Where levels cross-fade, each instance changes level by its own height and distance from the eye,
                // so a cell renders every level that any of its instances may show at, conservatively taking its tallest
                // to stand at its footprint's nearest point and its shortest to stand its footprint's diagonal past
                // that. Otherwise, a cell renders the level that its tallest instance would show at its footprint's
                // nearest point to where they render nearest first from, its instances only fading away at its layer's
                // draw distance.
                let material = entity.GetMaterial world
                let lodDistance = // distance per vertical scale at which instances look as tall as the lod screen size
                    let screenSpan = 2.0f * tan (World.getEye3dFieldOfView world * 0.5f) * entity.GetLodScreenSize world
                    if screenSpan > 0.0f then field.ModelHeight / screenSpan else 0.0f
                let lodLast = // the impostor's level when used, otherwise the coarsest model level
                    match field.ImpostorOpt with
                    | Some _ when not impostorUsed -> field.Lods.Length - 2
                    | Some _ | None -> dec field.Lods.Length
                let lodImpostorOpt = Option.map (fun _ -> dec field.Lods.Length) field.ImpostorOpt
                let lodBand = Constants.Foliage.LodBand
                let lodsCrossFade = lodsCrossFade && lodDistance > 0.0f
                let computeLodFractional verticalScale distance = // continuous, coarser by one each doubling
                    if lodDistance > 0.0f && verticalScale > 0.0f
                    then MathF.Log2 (max distance 0.0001f / (lodDistance * verticalScale)) + 1.0f
                    else 0.0f
                let computeLod (lodFractional : single) lodMax = // clamped before converting so infinite distances work
                    int (Math.Clamp (floor lodFractional, 0.0f, single lodMax))
                let layerDrawDistanceScalar = Math.Clamp (entity.GetLayerDrawDistanceScalar world, 0.01f, 1.0f)
                let layerDrawDistances = Array.init field.Cells[0].Items.Length (fun layer -> drawDistance * pown layerDrawDistanceScalar layer)
                let preBatches = List<FoliagePreBatch> ()
                for cell in cellsVisible do
                    let cellDistanceSquared = distanceSquared eyeCenter cell.Bounds
                    let cellDistanceNearest = sqrt (distanceSquared sortCenter cell.Footprint)
                    let cellLodNearest = computeLodFractional cell.VerticalScaleRange.Y cellDistanceNearest
                    let cellLodFarthest = computeLodFractional cell.VerticalScaleRange.X (cellDistanceNearest + cell.Footprint.Size.Magnitude)
                    for layer in 0 .. dec cell.Items.Length do
                        let layerDrawDistance = layerDrawDistances[layer]
                        let items = cell.Items[layer]
                        if  items.Length > 0 &&
                            (not drawDistanceCulls || cellDistanceSquared <= layerDrawDistance * layerDrawDistance) then
                            let lodLastReached = computeLod (computeLodFractional cell.VerticalScaleRange.X layerDrawDistance) lodLast
                            let lodFirst = computeLod cellLodNearest lodLastReached
                            let lodFinal = if lodsCrossFade then computeLod (cellLodFarthest + lodBand) lodLastReached else lodFirst
                            for lod in lodFirst .. lodFinal do
                                let lodEnd = // distance per vertical scale that the level ends at, negated for the last
                                    if lodsCrossFade then
                                        let lodEnd = lodDistance * single (1 <<< lod)
                                        if lod < lodLastReached then lodEnd else -lodEnd
                                    else Single.NegativeInfinity
                                let lodDrawDistance = // the layer's draw distance, negated for the first level
                                    if lodsCrossFade && lod > 0
                                    then layerDrawDistance
                                    else -layerDrawDistance
                                let (material, properties) =
                                    match field.ImpostorOpt with
                                    | Some impostor when Some lod = lodImpostorOpt ->
                                        let properties = // the impostor's settings in place of the wind's
                                            { MaterialProperties.empty with
                                                SharedSetting0Opt = ValueSome (single Constants.Foliage.ImpostorFrames)
                                                SharedSetting1Opt = ValueSome impostor.Radius
                                                SharedSetting2Opt = ValueSome impostor.Center.X
                                                SharedSetting3Opt = ValueSome impostor.Center.Y
                                                SharedSetting4Opt = ValueSome impostor.Center.Z
                                                SharedSetting5Opt = ValueSome lodEnd
                                                SharedSetting6Opt = ValueSome lodDrawDistance }
                                        (Material.empty, properties) // so the entity's material can't replace atlases
                                    | Some _ | None ->
                                        let properties =
                                            { windProperties with
                                                SharedSetting5Opt = ValueSome lodEnd
                                                SharedSetting6Opt = ValueSome lodDrawDistance }
                                        (material, properties)
                                let struct (staticModel, surfaceCount) = field.Lods[lod]
                                for surfaceIndex in 0 .. dec surfaceCount do
                                    preBatches.Add
                                        { PreBatchId = cell.PreBatchIds[layer].[lod].[surfaceIndex]
                                          PreBatchItems = items
                                          Bounds = cell.Bounds
                                          Material = material
                                          MaterialPropertiesOverride = ValueSome properties
                                          StaticModel = staticModel
                                          SurfaceIndex = surfaceIndex }

                // render pre-batches with the foliage pipelines
                if preBatches.Count > 0 then
                    World.enqueueRenderMessage3d
                        (RenderFoliage
                            { FoliagePreBatches = preBatches.ToArray ()
                              RenderPass = renderPass })
                        world

            | None -> ()
        | Some _ | None -> ()

[<AutoOpen>]
module WaterFacetExtensions =
    type Entity with
        member this.GetWaveDirection world : Vector2 = this.Get (nameof this.WaveDirection) world
        member this.SetWaveDirection (value : Vector2) world = this.Set (nameof this.WaveDirection) value world
        member this.WaveDirection = lens (nameof this.WaveDirection) this this.GetWaveDirection this.SetWaveDirection
        member this.GetWaveHeight world : single = this.Get (nameof this.WaveHeight) world
        member this.SetWaveHeight (value : single) world = this.Set (nameof this.WaveHeight) value world
        member this.WaveHeight = lens (nameof this.WaveHeight) this this.GetWaveHeight this.SetWaveHeight
        member this.GetWaveChoppiness world : single = this.Get (nameof this.WaveChoppiness) world
        member this.SetWaveChoppiness (value : single) world = this.Set (nameof this.WaveChoppiness) value world
        member this.WaveChoppiness = lens (nameof this.WaveChoppiness) this this.GetWaveChoppiness this.SetWaveChoppiness
        member this.GetWaterTime world : GameTime = this.Get (nameof this.WaterTime) world
        member this.SetWaterTime (value : GameTime) world = this.Set (nameof this.WaterTime) value world
        member this.WaterTime = lens (nameof this.WaterTime) this this.GetWaterTime this.SetWaterTime
        member this.GetShoreChangeTime world : GameTime = this.Get (nameof this.ShoreChangeTime) world
        member this.SetShoreChangeTime (value : GameTime) world = this.Set (nameof this.ShoreChangeTime) value world
        member this.ShoreChangeTime = lens (nameof this.ShoreChangeTime) this this.GetShoreChangeTime this.SetShoreChangeTime
        member this.GetShorePeriodSource world : GameTime = this.Get (nameof this.ShorePeriodSource) world
        member this.SetShorePeriodSource (value : GameTime) world = this.Set (nameof this.ShorePeriodSource) value world
        member this.ShorePeriodSource = lens (nameof this.ShorePeriodSource) this this.GetShorePeriodSource this.SetShorePeriodSource
        member this.GetShorePeriod world : GameTime = this.Get (nameof this.ShorePeriod) world
        member this.SetShorePeriod (value : GameTime) world = this.Set (nameof this.ShorePeriod) value world
        member this.ShorePeriod = lens (nameof this.ShorePeriod) this this.GetShorePeriod this.SetShorePeriod
        member this.GetShoreChangePhase world : single = this.Get (nameof this.ShoreChangePhase) world
        member this.SetShoreChangePhase (value : single) world = this.Set (nameof this.ShoreChangePhase) value world
        member this.ShoreChangePhase = lens (nameof this.ShoreChangePhase) this this.GetShoreChangePhase this.SetShoreChangePhase
        member this.GetShoreMapOpt world : WaterShoreMap option = this.Get (nameof this.ShoreMapOpt) world
        member this.SetShoreMapOpt (value : WaterShoreMap option) world = this.Set (nameof this.ShoreMapOpt) value world
        member this.ShoreMapOpt = lens (nameof this.ShoreMapOpt) this this.GetShoreMapOpt this.SetShoreMapOpt

        /// Get the time that passes on the entity's water time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetWaterDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with a body of water whose surface follows the eye out to the horizon. Its height is the water
/// level, its waves travel and steepen with the wind, and its shallows, shoreline, and foam are measured from the depth
/// of the water above the terrain that it surrounds.
type WaterFacet () =
    inherit Facet (false)

    // attempt to get the terrain that this water surrounds
    static let tryGetTerrain (entity : Entity) world =
        match tryResolve (entity.GetTerrain world) entity with
        | Some terrain when terrain.GetExists world && terrain.Has<TerrainFacet> world -> Some terrain
        | Some _ | None -> None

    // carry times from a grid's cells that already have them onward to its others, each taking the soonest that waves
    // reach it at the shallow-water speed of the depths between, land being crossed as the shallowest water is. Waves
    // pass between cells of the depths that the given function allows, and cells are settled in order of time.
    static let propagateTimes
        (passing : single -> single -> bool)
        (settle : int -> unit)
        (times : single array)
        (depths : single array)
        (resolution : Vector2i)
        (cellSize : Vector2) =
        let timing = PriorityQueue<int, single> ()
        for i in 0 .. dec times.Length do
            if times[i] < Single.MaxValue then timing.Enqueue (i, times[i])
        let mutable i = 0
        let mutable time = 0.0f
        while timing.TryDequeue (&i, &time) do
            if time = times[i] then
                settle i
                let x = i % resolution.X
                let y = i / resolution.X
                for neighborY in max 0 (dec y) .. min (dec resolution.Y) (inc y) do
                    for neighborX in max 0 (dec x) .. min (dec resolution.X) (inc x) do
                        let neighbor = neighborY * resolution.X + neighborX
                        if neighbor <> i && passing depths[i] depths[neighbor] then
                            let step = (v2 (single (neighborX - x)) (single (neighborY - y)) * cellSize).Magnitude
                            let depth = max ((depths[i] + depths[neighbor]) * 0.5f) Constants.Water.ShoreShallowDepthMin
                            let neighborTime = time + step / sqrt (Constants.Physics.GravityDefault.Magnitude * depth)
                            if neighborTime < times[neighbor] then
                                times[neighbor] <- neighborTime
                                timing.Enqueue (neighbor, neighborTime)

    // box blur lines of a grid's cells in place, each line of the given length starting a line stride after the last
    // and stepping by a stride, summing the cells within a radius of each
    static let blurCells (cells : double array) lines lineStride length stride radius =
        let line = Array.zeroCreate<double> length
        for l in 0 .. dec lines do
            let start = l * lineStride
            for k in 0 .. dec length do line[k] <- cells[start + k * stride]
            let mutable sum = 0.0
            for k in 0 .. dec (min radius length) do sum <- sum + line[k]
            for k in 0 .. dec length do
                if k + radius < length then sum <- sum + line[k + radius]
                if k - radius - 1 >= 0 then sum <- sum - line[k - radius - 1]
                cells[start + k * stride] <- sum

    // average a grid's values over a distance about each cell by repeated box blurs, counting only the included cells
    static let averageCells
        (distance : single)
        (passes : int)
        (included : bool array)
        (values : single array)
        (resolution : Vector2i)
        (cellSize : Vector2) =
        let sums = Array.map2 (fun incl value -> if incl then double value else 0.0) included values
        let counts = Array.map (fun incl -> if incl then 1.0 else 0.0) included
        let radiusX = max 1 (int (round (distance / cellSize.X)))
        let radiusY = max 1 (int (round (distance / cellSize.Y)))
        for _ in 0 .. dec passes do
            for cells in [|sums; counts|] do
                blurCells cells resolution.Y resolution.X resolution.X 1 radiusX
                blurCells cells resolution.X 1 resolution.Y resolution.X radiusY
        Array.mapi (fun i sum -> if included[i] then single (sum / counts[i]) else 0.0f) sums

    // settle when waves arrive at a grid's cell once its time is settled, water taking that time and land the average
    // of the arrivals at the neighbors timed before it, weighted by their nearness
    static let settleArrival (arrivals : single array) (times : single array) (depths : single array) (resolution : Vector2i) (cellSize : Vector2) i =
        if depths[i] <= 0.0f then
            let x = i % resolution.X
            let y = i / resolution.X
            let mutable arrivalSum = 0.0f
            let mutable weightSum = 0.0f
            for neighborY in max 0 (dec y) .. min (dec resolution.Y) (inc y) do
                for neighborX in max 0 (dec x) .. min (dec resolution.X) (inc x) do
                    let arrival = arrivals[neighborY * resolution.X + neighborX]
                    if arrival >= 0.0f then
                        let step = (v2 (single (neighborX - x)) (single (neighborY - y)) * cellSize).Magnitude
                        arrivalSum <- arrivalSum + arrival / step
                        weightSum <- weightSum + 1.0f / step
            arrivals[i] <- arrivalSum / weightSum
        else arrivals[i] <- times[i]

    // whether waves arriving pass from a cell of a depth to a neighbor of another, never crossing land back into water
    static let passingArrival depth depthNeighbor =
        depth > 0.0f || depthNeighbor <= 0.0f

    // whether waves timed to the waterline pass to a neighbor of a depth, which they do only through water
    static let passingShore (_ : single) depthNeighbor =
        depthNeighbor > 0.0f

    // sample a grid's depth at a cell, clamping the cell to the grid
    static let sampleDepth (depths : single array) (resolution : Vector2i) x y =
        depths[Math.Clamp (y, 0, dec resolution.Y) * resolution.X + Math.Clamp (x, 0, dec resolution.X)]

    // compute when waves arrive at each cell of a grid. Waves set out together from water deep enough that the shore
    // doesn't slow them and from the grid's edges, beyond which deep water is assumed, and take the quickest way over
    // the water at its shallow-water speed, turning to face the shore as they near it so that they reach neighboring
    // stretches of the waterline together. Land takes about the time that waves arrive at the waterline nearest it, so
    // that the water's edge runs up and down it as one. Water that waves can't reach, and land beside it, never sees
    // them arrive, marked by a negative time.
    static let computeArrivals (depths : single array) (resolution : Vector2i) (cellSize : Vector2) =

        // time waves outward from deep water, the waves of deep water arriving at once, never letting them cross land
        // back into water. Waves arrive at land as they do on average at the neighbors timed before it.
        let arrivals = Array.create depths.Length -1.0f
        let times =
            Array.init depths.Length (fun i ->
                let x = i % resolution.X
                let y = i / resolution.X
                if  depths[i] >= Constants.Water.ShoreDeepDepth ||
                    depths[i] > 0.0f && (x = 0 || y = 0 || x = dec resolution.X || y = dec resolution.Y)
                then 0.0f
                else Single.MaxValue)
        propagateTimes passingArrival (settleArrival arrivals times depths resolution cellSize) times depths resolution cellSize

        // time waves from the water to the waterline nearest it, starting from the water beside land, whose distance
        // from the waterline is found from its depth and slope since the waterline runs between cells
        let shoreTimes =
            Array.init depths.Length (fun i ->
                let x = i % resolution.X
                let y = i / resolution.X
                let mutable beside = false
                if depths[i] > 0.0f then
                    for neighborY in dec y .. inc y do
                        for neighborX in dec x .. inc x do
                            if sampleDepth depths resolution neighborX neighborY <= 0.0f then beside <- true
                if beside then
                    let slopeX = (sampleDepth depths resolution (inc x) y - sampleDepth depths resolution (dec x) y) / (2.0f * cellSize.X)
                    let slopeY = (sampleDepth depths resolution x (inc y) - sampleDepth depths resolution x (dec y)) / (2.0f * cellSize.Y)
                    let slope = max (v2 slopeX slopeY).Magnitude 0.0001f
                    let depth = max (depths[i] * 0.5f) Constants.Water.ShoreShallowDepthMin
                    min (depths[i] / slope) cellSize.Magnitude / sqrt (Constants.Physics.GravityDefault.Magnitude * depth)
                else Single.MaxValue)
        propagateTimes passingShore ignore shoreTimes depths resolution cellSize

        // find how much later waves should arrive near shore to reach neighboring stretches of the waterline together,
        // from when they'd reach the waterline averaged along it, letting them as they come further from shore
        let nearing =
            Array.init depths.Length (fun i ->
                arrivals[i] >= 0.0f &&
                if depths[i] > 0.0f
                then shoreTimes[i] < Constants.Water.ShoreFacingSecondsMax
                else depths[i] > -Constants.Water.ShoreFacingLandHeight)
        let landings = Array.init depths.Length (fun i -> if nearing[i] && depths[i] > 0.0f then arrivals[i] + shoreTimes[i] else arrivals[i])
        let landingsAveraged = averageCells Constants.Water.ShoreFacingDistance 3 nearing landings resolution cellSize
        let delays =
            Array.init depths.Length (fun i ->
                if nearing[i] then
                    let facing =
                        if depths[i] > 0.0f
                        then 1.0f - Math.SmoothStepF (Constants.Water.ShoreFacingSecondsMin, Constants.Water.ShoreFacingSecondsMax, shoreTimes[i])
                        else 1.0f
                    (landingsAveraged[i] - landings[i]) * facing
                else 0.0f)

        // delay waves so, evenly further from shore so that their crests stay unbroken there
        let reached = Array.map (fun arrival -> arrival >= 0.0f) arrivals
        let delaysAveraged = averageCells (Constants.Water.ShoreFacingDistance * 0.5f) 2 reached delays resolution cellSize
        Array.init depths.Length (fun i ->
            if reached[i] then
                let evening = if depths[i] > 0.0f then Math.SmoothStepF (1.0f, 4.0f, shoreTimes[i]) else 0.0f
                max (arrivals[i] + delays[i] + (delaysAveraged[i] - delays[i]) * evening) 0.0f
            else -1.0f)

    // attempt to measure the depth of the water and when waves arrive across the terrain, sampling the terrain's
    // height at each texel's center
    static let tryCreateShoreMap (entity : Entity) (terrain : Entity) world =
        let terrainBounds = terrain.GetBounds world
        let waterLevel = (entity.GetPosition world).Y
        match HeightMap.tryGetMetadata Metadata.tryGetFilePath terrainBounds v2One (terrain.GetHeightMap world) with
        | ValueSome heightMapMetadata when heightMapMetadata.Resolution.X > 1 && heightMapMetadata.Resolution.Y > 1 ->

            // sample the terrain's height bilinearly at a fraction across it
            let heightResolution = heightMapMetadata.Resolution
            let positions = heightMapMetadata.PositionsAndTexCoordses
            let sampleHeight (u : single) (v : single) =
                let x = Math.Clamp (u, 0.0f, 1.0f) * single (dec heightResolution.X)
                let y = Math.Clamp (v, 0.0f, 1.0f) * single (dec heightResolution.Y)
                let x0 = min (int x) (heightResolution.X - 2)
                let y0 = min (int y) (heightResolution.Y - 2)
                let tx = x - single x0
                let ty = y - single y0
                let height i j = (fst' positions[(y0 + j) * heightResolution.X + x0 + i]).Y
                let top = height 0 0 + (height 1 0 - height 0 0) * tx
                let bottom = height 0 1 + (height 1 1 - height 0 1) * tx
                top + (bottom - top) * ty

            // measure depths, where land has a negative depth
            let resolution = v2i Constants.Water.ShoreMapResolution Constants.Water.ShoreMapResolution
            let depths =
                Array.init (resolution.X * resolution.Y) (fun i ->
                    let u = (single (i % resolution.X) + 0.5f) / single resolution.X
                    let v = (single (i / resolution.X) + 0.5f) / single resolution.Y
                    waterLevel - sampleHeight u v)

            // measure when waves arrive
            let cellSize = v2 (terrainBounds.Size.X / single resolution.X) (terrainBounds.Size.Z / single resolution.Y)
            let times = computeArrivals depths resolution cellSize

            // fin
            Some
                { Bounds = box2 (v2 terrainBounds.Min.X terrainBounds.Min.Z) (v2 terrainBounds.Size.X terrainBounds.Size.Z)
                  Resolution = resolution
                  Texels = Array.map2 (fun depth time -> v2 depth time) depths times }

        | ValueSome _ | ValueNone -> None

    // discard the measured shore map so that the next render measures it again from its changed inputs
    static let handleShoreChange (evt : Event<ChangeData, Entity>) (world : World) =
        evt.Subscriber.SetShoreMapOpt None world
        Cascade

    // discard the measured shore map so that the next render measures it again from the reloaded height map
    static let handleAssetsReload (evt : Event<unit, Entity>) (world : World) =
        evt.Subscriber.SetShoreMapOpt None world
        Cascade

    // watch the terrain's inputs to the shore map
    // NOTE: using manual unsubscription (in Unregister, which also runs when the facet is removed, and when the terrain
    // address changes) since the terrain can change during the life of the facet.
    static let subscribeTerrain (entity : Entity) world =
        match tryGetTerrain entity world with
        | Some terrain ->
            World.subscribeFacetPlus Gen.id64 (nameof handleShoreChange) (terrain.ChangeEvent (nameof terrain.Transform)) entity (nameof WaterFacet) world |> ignore
            World.subscribeFacetPlus Gen.id64 (nameof handleShoreChange) terrain.HeightMap.ChangeEvent entity (nameof WaterFacet) world |> ignore
        | None -> ()

    // stop watching the terrain at the given address, which may no longer exist
    static let unsubscribeTerrain (terrainAddress : Entity Address) (entity : Entity) world =
        match tryResolve terrainAddress entity with
        | Some terrain ->
            World.unsubscribeFacet5 (nameof handleShoreChange) (terrain.ChangeEvent (nameof terrain.Transform)) entity (nameof WaterFacet) world
            World.unsubscribeFacet5 (nameof handleShoreChange) terrain.HeightMap.ChangeEvent entity (nameof WaterFacet) world
        | None -> ()

    // move the terrain subscriptions from the previously addressed terrain to the newly addressed one and discard the
    // shore map measured from the old one
    static let handleTerrainChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        unsubscribeTerrain (evt.Data.Previous :?> Entity Address) entity world
        subscribeTerrain entity world
        entity.SetShoreMapOpt None world
        Cascade

    // compute how far the wave leaving deep water at a water time is through its period, given how far one was when
    // the period last changed at a change time
    static let computeShorePhase (changePhase : single) (changeTime : GameTime) (period : GameTime) (waterTime : GameTime) =
        let waves = double changePhase + GameTime.toSeconds (waterTime - changeTime) / GameTime.toSeconds period
        single (waves - floor waves)

    // when the period of the waves that come ashore changes, note how far the wave leaving deep water then was through
    // the previous period so that they carry on unbroken, waves already on their way keeping the period they left with
    static let handleShorePeriodChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let periodPrevious = max (evt.Data.Previous :?> GameTime) (GameTime.ofSeconds Constants.Water.ShorePeriodSecondsMin)
        let waterTime = entity.GetWaterTime world
        let changePhase = computeShorePhase (entity.GetShoreChangePhase world) (entity.GetShoreChangeTime world) periodPrevious waterTime
        entity.SetShoreChangePhase changePhase world
        entity.SetShoreChangeTime waterTime world
        entity.SetShorePeriodSource periodPrevious world
        Cascade

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.Static true
         define Entity.AlwaysUpdate true // so that its time advances while it's static
         define Entity.CastShadow false
         define Entity.Material { Material.empty with NormalImageOpt = ValueSome Assets.Default.WaterNormal }
         define Entity.MaterialProperties
            { MaterialProperties.empty with
                AlbedoOpt = ValueSome (Color (0.02f, 0.12f, 0.15f, 1.0f)) // color of light scattered within the water
                RoughnessOpt = ValueSome 0.05f
                RefractiveIndexOpt = ValueSome 0.75f } // the ratio of the refractive indices of air and water
         define Entity.WaveDirection (v2 1.0f 0.5f) // horizontal direction (x, z) that waves travel toward
         define Entity.WaveHeight 0.4f // from trough to crest of the largest waves
         define Entity.WaveChoppiness 0.35f // from 0 to 1, how steep and sharp-crested waves become
         define Entity.WaterTime GameTime.zero
         nonPersistent Entity.ShoreChangeTime GameTime.zero // when the waves' period last changed, in water time
         nonPersistent Entity.ShorePeriodSource (GameTime.ofSeconds 8.0) // time between the waves before that change
         define Entity.ShorePeriod (GameTime.ofSeconds 8.0) // time between the waves that come ashore after that change
         nonPersistent Entity.ShoreChangePhase 0.0f // from 0 to 1, the shore phase at that change
         define Entity.Terrain (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Terrain"|])
         nonPersistent Entity.ShoreMapOpt None]

    override this.Register (entity, world) =
        World.sense (nameof handleShoreChange) (entity.ChangeEvent (nameof entity.Transform)) entity (nameof WaterFacet) world
        World.sense (nameof handleTerrainChange) entity.Terrain.ChangeEvent entity (nameof WaterFacet) world
        World.sense (nameof handleAssetsReload) Game.AssetsReloadEvent entity (nameof WaterFacet) world
        World.sense (nameof handleShorePeriodChange) entity.ShorePeriod.ChangeEvent entity (nameof WaterFacet) world
        entity.SetShoreChangeTime (entity.GetWaterTime world) world
        entity.SetShorePeriodSource (max (entity.GetShorePeriod world) (GameTime.ofSeconds Constants.Water.ShorePeriodSecondsMin)) world
        entity.SetShoreChangePhase 0.0f world
        subscribeTerrain entity world

    override this.Unregister (entity, world) =
        unsubscribeTerrain (entity.GetTerrain world) entity world

    override this.PreUpdate (entity, world) =
        entity.SetWaterTime (entity.GetWaterTime world + entity.GetWaterDelta world) world

    override this.Render (renderPass, entity, world) =
        match renderPass with
        | NormalPass | LightMapPass (_, _) ->

            // measure the shore map if it was discarded, doing so when rendering rather than updating so that water can
            // be static
            if (entity.GetShoreMapOpt world).IsNone then
                match tryGetTerrain entity world with
                | Some terrain -> entity.SetShoreMapOpt (tryCreateShoreMap entity terrain world) world
                | None -> ()

            // render water, its waves through their cycle by its water time
            let waterTime = entity.GetWaterTime world
            let wavePhase = single ((waterTime.Seconds / float Constants.Water.WaveCycle) % 1.0)
            let shoreChangeTime = entity.GetShoreChangeTime world
            let shorePeriodSource = entity.GetShorePeriodSource world
            let shorePeriod = max (entity.GetShorePeriod world) (GameTime.ofSeconds Constants.Water.ShorePeriodSecondsMin)
            let shorePhase = computeShorePhase (entity.GetShoreChangePhase world) shoreChangeTime shorePeriod waterTime
            let waveDirection = entity.GetWaveDirection world
            World.enqueueRenderMessage3d
                (RenderWater
                    { WaterId = entity.GetId world
                      WaterLevel = (entity.GetPosition world).Y
                      WaveDirection = if waveDirection.MagnitudeSquared > 0.0f then waveDirection.Normalized else v2 1.0f 0.0f
                      WaveHeight = max (entity.GetWaveHeight world) 0.0f
                      WaveChoppiness = Math.Clamp (entity.GetWaveChoppiness world, 0.0f, 1.0f)
                      WavePhase = wavePhase
                      ShoreChangeTime = shoreChangeTime - waterTime
                      ShorePeriodSource = shorePeriodSource
                      ShorePeriod = shorePeriod
                      ShorePhase = shorePhase
                      ShoreMapOpt = entity.GetShoreMapOpt world
                      Material = entity.GetMaterial world
                      MaterialProperties = entity.GetMaterialProperties world
                      RenderPass = renderPass })
                world

        | _ -> ()

[<AutoOpen>]
module WeatherFacetExtensions =
    type Entity with
        member this.GetWindVelocity world : Vector2 = this.Get (nameof this.WindVelocity) world
        member this.SetWindVelocity (value : Vector2) world = this.Set (nameof this.WindVelocity) value world
        member this.WindVelocity = lens (nameof this.WindVelocity) this this.GetWindVelocity this.SetWindVelocity
        member this.GetWeatherTime world : GameTime = this.Get (nameof this.WeatherTime) world
        member this.SetWeatherTime (value : GameTime) world = this.Set (nameof this.WeatherTime) value world
        member this.WeatherTime = lens (nameof this.WeatherTime) this this.GetWeatherTime this.SetWeatherTime
        member this.GetWindOffset world : Vector2 = this.Get (nameof this.WindOffset) world
        member this.SetWindOffset (value : Vector2) world = this.Set (nameof this.WindOffset) value world
        member this.WindOffset = lens (nameof this.WindOffset) this this.GetWindOffset this.SetWindOffset
        member this.GetRain world : single = this.Get (nameof this.Rain) world
        member this.SetRain (value : single) world = this.Set (nameof this.Rain) value world
        member this.Rain = lens (nameof this.Rain) this this.GetRain this.SetRain
        member this.GetRainColor world : Color = this.Get (nameof this.RainColor) world
        member this.SetRainColor (value : Color) world = this.Set (nameof this.RainColor) value world
        member this.RainColor = lens (nameof this.RainColor) this this.GetRainColor this.SetRainColor
        member this.GetRainWidth world : single = this.Get (nameof this.RainWidth) world
        member this.SetRainWidth (value : single) world = this.Set (nameof this.RainWidth) value world
        member this.RainWidth = lens (nameof this.RainWidth) this this.GetRainWidth this.SetRainWidth
        member this.GetSnow world : single = this.Get (nameof this.Snow) world
        member this.SetSnow (value : single) world = this.Set (nameof this.Snow) value world
        member this.Snow = lens (nameof this.Snow) this this.GetSnow this.SetSnow
        member this.GetSnowColor world : Color = this.Get (nameof this.SnowColor) world
        member this.SetSnowColor (value : Color) world = this.Set (nameof this.SnowColor) value world
        member this.SnowColor = lens (nameof this.SnowColor) this this.GetSnowColor this.SetSnowColor
        member this.GetSnowSize world : single = this.Get (nameof this.SnowSize) world
        member this.SetSnowSize (value : single) world = this.Set (nameof this.SnowSize) value world
        member this.SnowSize = lens (nameof this.SnowSize) this this.GetSnowSize this.SetSnowSize
        member this.GetCelestialLight world : Color = this.Get (nameof this.CelestialLight) world
        member this.SetCelestialLight (value : Color) world = this.Set (nameof this.CelestialLight) value world
        member this.CelestialLight = lens (nameof this.CelestialLight) this this.GetCelestialLight this.SetCelestialLight
        member this.GetPrecipitationCeilingOpt world : Vector2 option = this.Get (nameof this.PrecipitationCeilingOpt) world
        member this.SetPrecipitationCeilingOpt (value : Vector2 option) world = this.Set (nameof this.PrecipitationCeilingOpt) value world
        member this.PrecipitationCeilingOpt = lens (nameof this.PrecipitationCeilingOpt) this this.GetPrecipitationCeilingOpt this.SetPrecipitationCeilingOpt
        member this.GetPrecipitationAccumulating world : bool = this.Get (nameof this.PrecipitationAccumulating) world
        member this.SetPrecipitationAccumulating (value : bool) world = this.Set (nameof this.PrecipitationAccumulating) value world
        member this.PrecipitationAccumulating = lens (nameof this.PrecipitationAccumulating) this this.GetPrecipitationAccumulating this.SetPrecipitationAccumulating
        member this.GetWetness world : single = this.Get (nameof this.Wetness) world
        member this.SetWetness (value : single) world = this.Set (nameof this.Wetness) value world
        member this.Wetness = lens (nameof this.Wetness) this this.GetWetness this.SetWetness
        member this.GetAccumulatedWetness world : single = this.Get (nameof this.AccumulatedWetness) world
        member this.SetAccumulatedWetness (value : single) world = this.Set (nameof this.AccumulatedWetness) value world
        member this.AccumulatedWetness = lens (nameof this.AccumulatedWetness) this this.GetAccumulatedWetness this.SetAccumulatedWetness
        member this.GetWettingTime world : GameTime = this.Get (nameof this.WettingTime) world
        member this.SetWettingTime (value : GameTime) world = this.Set (nameof this.WettingTime) value world
        member this.WettingTime = lens (nameof this.WettingTime) this this.GetWettingTime this.SetWettingTime
        member this.GetDryingTime world : GameTime = this.Get (nameof this.DryingTime) world
        member this.SetDryingTime (value : GameTime) world = this.Set (nameof this.DryingTime) value world
        member this.DryingTime = lens (nameof this.DryingTime) this this.GetDryingTime this.SetDryingTime
        member this.GetSnowCover world : single = this.Get (nameof this.SnowCover) world
        member this.SetSnowCover (value : single) world = this.Set (nameof this.SnowCover) value world
        member this.SnowCover = lens (nameof this.SnowCover) this this.GetSnowCover this.SetSnowCover
        member this.GetAccumulatedSnowCover world : single = this.Get (nameof this.AccumulatedSnowCover) world
        member this.SetAccumulatedSnowCover (value : single) world = this.Set (nameof this.AccumulatedSnowCover) value world
        member this.AccumulatedSnowCover = lens (nameof this.AccumulatedSnowCover) this this.GetAccumulatedSnowCover this.SetAccumulatedSnowCover
        member this.GetSnowingTime world : GameTime = this.Get (nameof this.SnowingTime) world
        member this.SetSnowingTime (value : GameTime) world = this.Set (nameof this.SnowingTime) value world
        member this.SnowingTime = lens (nameof this.SnowingTime) this this.GetSnowingTime this.SetSnowingTime
        member this.GetMeltingTime world : GameTime = this.Get (nameof this.MeltingTime) world
        member this.SetMeltingTime (value : GameTime) world = this.Set (nameof this.MeltingTime) value world
        member this.MeltingTime = lens (nameof this.MeltingTime) this this.GetMeltingTime this.SetMeltingTime
        member this.GetObstructionEnabled world : bool = this.Get (nameof this.ObstructionEnabled) world
        member this.SetObstructionEnabled (value : bool) world = this.Set (nameof this.ObstructionEnabled) value world
        member this.ObstructionEnabled = lens (nameof this.ObstructionEnabled) this this.GetObstructionEnabled this.SetObstructionEnabled
        member this.GetLightningFrequency world : single = this.Get (nameof this.LightningFrequency) world
        member this.SetLightningFrequency (value : single) world = this.Set (nameof this.LightningFrequency) value world
        member this.LightningFrequency = lens (nameof this.LightningFrequency) this this.GetLightningFrequency this.SetLightningFrequency
        member this.GetLightningColor world : Color = this.Get (nameof this.LightningColor) world
        member this.SetLightningColor (value : Color) world = this.Set (nameof this.LightningColor) value world
        member this.LightningColor = lens (nameof this.LightningColor) this this.GetLightningColor this.SetLightningColor
        member this.GetLightningBrightness world : single = this.Get (nameof this.LightningBrightness) world
        member this.SetLightningBrightness (value : single) world = this.Set (nameof this.LightningBrightness) value world
        member this.LightningBrightness = lens (nameof this.LightningBrightness) this this.GetLightningBrightness this.SetLightningBrightness
        member this.GetLightningDistance world : Vector2 = this.Get (nameof this.LightningDistance) world
        member this.SetLightningDistance (value : Vector2) world = this.Set (nameof this.LightningDistance) value world
        member this.LightningDistance = lens (nameof this.LightningDistance) this this.GetLightningDistance this.SetLightningDistance
        member this.GetLightningStrikeTime world : GameTime = this.Get (nameof this.LightningStrikeTime) world
        member this.SetLightningStrikeTime (value : GameTime) world = this.Set (nameof this.LightningStrikeTime) value world
        member this.LightningStrikeTime = lens (nameof this.LightningStrikeTime) this this.GetLightningStrikeTime this.SetLightningStrikeTime
        member this.GetLightningStrikeOpt world : LightningStrike option = this.Get (nameof this.LightningStrikeOpt) world
        member this.SetLightningStrikeOpt (value : LightningStrike option) world = this.Set (nameof this.LightningStrikeOpt) value world
        member this.LightningStrikeOpt = lens (nameof this.LightningStrikeOpt) this this.GetLightningStrikeOpt this.SetLightningStrikeOpt
        member this.LightningStrikeEvent = Events.LightningStrikeEvent --> this

        /// Get the time that passes on the entity's weather time each frame (scaled or unscaled per TimeScaled), zero
        /// while the entity is disabled.
        member this.GetWeatherDelta (world : World) =
            if this.GetEnabled world then
                if this.GetTimeScaled world
                then world.ScaledDelta
                else world.UnscaledDelta
            else GameTime.zero

/// Augments an entity with weather that renders rain and snow, wets surfaces and covers them in snow, and strikes
/// lightning. An environment drives its precipitation, wind, surfaces, and lightning from its weather state along with
/// the light that its precipitation scatters and the ceiling that its precipitation falls from, which are otherwise set
/// directly.
type WeatherFacet () =
    inherit Facet (false)

    // choose a strike's few return strokes, each as when it begins and how strongly it flashes
    static let chooseLightningStrokes () =
        let strokeCount = 1 + Gen.random1 Constants.Environment.LightningStrokesMax
        let mutable delay = GameTime.zero
        [|for i in 0 .. dec strokeCount do
            let strengthMin = Constants.Environment.LightningStrokeStrengthMin
            let strength = if i = 0 then 1.0f else strengthMin + (1.0f - strengthMin) * Gen.randomf
            yield { LightningStrokeDelay = delay; LightningStrokeStrength = strength }
            delay <- delay + GameTime.ofSeconds Constants.Environment.LightningStrokeIntervalSeconds * (1.0f + Constants.Environment.LightningStrokeIntervalVariance * Gen.randomf)|]

    // compute how brightly a strike flickers at a time after it began, each of its return strokes flashing and decaying
    static let computeLightningFlicker (localTime : GameTime) (strokes : LightningStroke array) =
        let mutable flicker = 0.0f
        for stroke in strokes do
            if localTime >= stroke.LightningStrokeDelay then
                let strokeTime = localTime - stroke.LightningStrokeDelay
                let decay = single (strokeTime.Seconds / Constants.Environment.LightningStrokeDecaySeconds)
                flicker <- flicker + stroke.LightningStrokeStrength * exp -decay
        min flicker 1.0f

    // compute the brightness of the flash of the current strike, if any, while it flickers
    static let computeLightningBrightness (entity : Entity) world =
        match entity.GetLightningStrikeOpt world with
        | Some strike ->
            computeLightningFlicker (entity.GetLightningStrikeTime world) strike.LightningStrikeStrokes * entity.GetLightningBrightness world
        | None -> 0.0f

    // strike lightning at a random place around the eye, from the ceiling down to the ground beneath it, publishing the
    // strike so that games can sound its thunder
    static let strikeLightning (entity : Entity) world =
        let eyeCenter = World.getEye3dCenter world
        let distanceRange = entity.GetLightningDistance world
        let distanceMin = max distanceRange.X 0.0f
        let distanceMax = max distanceRange.Y distanceMin
        let angle = Gen.randomf * MathF.Tau
        let distanceRandom = Gen.randomf // spread evenly over the ring's area rather than its radius
        let distance = sqrt (distanceMin * distanceMin + distanceRandom * (distanceMax * distanceMax - distanceMin * distanceMin))
        let ceiling =
            match entity.GetPrecipitationCeilingOpt world with
            | Some weatherCeiling -> weatherCeiling.X
            | None -> eyeCenter.Y + Constants.Environment.LightningCeiling
        let top = v3 (eyeCenter.X + cos angle * distance) ceiling (eyeCenter.Z + sin angle * distance)
        let ray = ray3 top (v3Down * Constants.Environment.LightningGroundSearch)
        let bottom =
            match World.rayCastBodies3d ray UInt64.MaxValue UInt64.MaxValue true world |> Array.tryHead with
            | Some intersection -> intersection.Position
            | None -> v3 top.X (eyeCenter.Y - Constants.Environment.LightningGroundFallback) top.Z
        let strike =
            { LightningStrikeTop = top
              LightningStrikeBottom = bottom
              LightningStrikeSeed = Gen.random
              LightningStrikeStrokes = chooseLightningStrokes () }
        entity.SetLightningStrikeTime GameTime.zero world
        entity.SetLightningStrikeOpt (Some strike) world
        let lightningDistance = (bottom - eyeCenter).Magnitude
        let eventData = { LightningTop = top; LightningBottom = bottom; LightningDistance = lightningDistance; ThunderDelay = GameTime.ofSeconds (double (lightningDistance / Constants.Audio.SpeedOfSound)) }
        let eventTrace = EventTrace.debug "WeatherFacet" "strikeLightning" "" EventTrace.empty
        World.publishPlus eventData entity.LightningStrikeEvent eventTrace entity false false world

    // advance an accumulation toward its target by a delta, rising from 0 to 1 over one span or falling from 1 to 0
    // over another
    static let advanceAccumulation value target (riseTime : GameTime) (fallTime : GameTime) (delta : GameTime) =
        if target >= value then
            if riseTime > GameTime.zero
            then min target (value + delta.SecondsF / riseTime.SecondsF)
            else target
        else
            if fallTime > GameTime.zero
            then max target (value - delta.SecondsF / fallTime.SecondsF)
            else target

    /// Settle the weather's accumulations of wetness and snow cover at their targets.
    static member settleAccumulations (entity : Entity) world =
        entity.SetAccumulatedWetness (entity.GetWetness world) world
        entity.SetAccumulatedSnowCover (entity.GetSnowCover world) world

    /// Compute the light that the weather's precipitation scatters, which an environment also lights its fog with, from
    /// its celestial light and the flash of any current strike of lightning.
    static member computeLight (entity : Entity) world =
        let celestialLight = (entity.GetCelestialLight world).V3
        let flash = (entity.GetLightningColor world).V3 * computeLightningBrightness entity world
        celestialLight + flash * Constants.Environment.WeatherLightScalar

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.WeatherTime GameTime.zero
         define Entity.WindVelocity (v2 5.0f 2.0f) // horizontally along x and z, carrying precipitation
         define Entity.WindOffset v2Zero // how far the wind has carried precipitation along each axis
         define Entity.Rain 0.0f // from 0 to 1
         define Entity.RainColor (Color (0.6f, 0.6f, 0.6f, 0.25f)) // the albedo of rain, with alpha as its opacity
         define Entity.RainWidth 0.012f // the width of a rain streak
         define Entity.Snow 0.0f // from 0 to 1
         define Entity.SnowColor (Color (0.9f, 0.9f, 0.9f, 0.9f)) // albedo, alpha as opacity, also of settled snow
         define Entity.SnowSize 0.03f // the size of a snowflake
         define Entity.CelestialLight Color.White // light from the sun and moon that precipitation scatters evenly
         define Entity.PrecipitationCeilingOpt None // where it fades
         define Entity.PrecipitationAccumulating true // whether wetness and snow accumulate, costing a pass
         define Entity.Wetness 0.0f // from 0 to 1, the wetness that surfaces accumulate toward
         define Entity.AccumulatedWetness 0.0f // from 0 to 1, the wetness that surfaces have accumulated
         define Entity.WettingTime (GameTime.ofSeconds 15.0) // for accumulated wetness to rise from dry to soaked
         define Entity.DryingTime (GameTime.ofSeconds 30.0) // for accumulated wetness to fall from soaked to dry
         define Entity.SnowCover 0.0f // from 0 to 1, the snow cover that surfaces accumulate toward
         define Entity.AccumulatedSnowCover 0.0f // from 0 to 1, the snow cover that surfaces have accumulated
         define Entity.SnowingTime (GameTime.ofSeconds 30.0) // for accumulated snow to rise from bare to deepest
         define Entity.MeltingTime (GameTime.ofSeconds 60.0) // for accumulated snow to fall from deepest to bare
         define Entity.ObstructionEnabled true // whether to check for shelter, which costs an extra depth pass
         define Entity.LightningFrequency 0.0f // in strikes per minute
         define Entity.LightningColor (color 0.8f 0.85f 1.0f 1.0f)
         define Entity.LightningBrightness 30.0f // brightness of a strike's flash at its brightest
         define Entity.LightningDistance (v2 400.0f 3000.0f) // how far from the eye strikes land
         nonPersistent Entity.LightningStrikeTime GameTime.zero // time since the strike in progress began
         nonPersistent Entity.LightningStrikeOpt None] // the strike in progress, if any

    override this.Register (entity, world) =

        // start accumulations at their targets rather than accumulating from nothing
        WeatherFacet.settleAccumulations entity world

    override this.PreUpdate (entity, world) =

        // advance the weather's time, carry precipitation with the wind, and accumulate wetness and snow cover toward
        // their targets
        let weatherDelta = entity.GetWeatherDelta world
        entity.SetWeatherTime (entity.GetWeatherTime world + weatherDelta) world
        entity.SetWindOffset (entity.GetWindOffset world + entity.GetWindVelocity world * weatherDelta.SecondsF) world
        let accumulatedWetness = entity.GetAccumulatedWetness world
        let accumulatedSnowCover = entity.GetAccumulatedSnowCover world
        entity.SetAccumulatedWetness (advanceAccumulation accumulatedWetness (entity.GetWetness world) (entity.GetWettingTime world) (entity.GetDryingTime world) weatherDelta) world
        entity.SetAccumulatedSnowCover (advanceAccumulation accumulatedSnowCover (entity.GetSnowCover world) (entity.GetSnowingTime world) (entity.GetMeltingTime world) weatherDelta) world

        // advance the current strike's time
        match entity.GetLightningStrikeOpt world with
        | Some _ -> entity.SetLightningStrikeTime (entity.GetLightningStrikeTime world + weatherDelta) world
        | None -> ()

    override this.Update (entity, world) =

        // end the current strike once it's flickered out, then strike at random as often as its frequency in strikes
        // per minute
        match entity.GetLightningStrikeOpt world with
        | Some _ ->
            let lightningStrikeTime = entity.GetLightningStrikeTime world
            if lightningStrikeTime.Seconds >= Constants.Environment.LightningDurationSeconds then entity.SetLightningStrikeOpt None world
        | None -> ()
        let weatherDelta = entity.GetWeatherDelta world
        let delta = weatherDelta.SecondsF
        let strikeChance = 1.0f - exp (-entity.GetLightningFrequency world / 60.0f * delta)
        if delta > 0.0f && Gen.randomf < strikeChance then strikeLightning entity world

    override this.Render (renderPass, entity, world) =
        match renderPass with
        | NormalPass ->

            // request the obstruction map while anything falls or has accumulated so that places sheltered from it
            // stay dry
            let rain = entity.GetRain world
            let snow = entity.GetSnow world
            let weatherTime = entity.GetWeatherTime world
            let wetness = entity.GetAccumulatedWetness world
            let snowCover = entity.GetAccumulatedSnowCover world
            let accumulated = entity.GetPrecipitationAccumulating world && (wetness > 0.0f || snowCover > 0.0f)
            if  entity.GetObstructionEnabled world &&
                (rain > 0.0f || snow > 0.0f || accumulated) then
                World.requestObstructionRender Constants.Render.ObstructionSpan Constants.Render.ObstructionHeight world

            // render precipitation falling from beneath the ceiling, how far the wind has carried it and how far it
            // has fallen each wrapped over a span after which it repeats so that the wrap is seamless
            if rain > 0.0f || snow > 0.0f then
                let skyLight = WeatherFacet.computeLight entity world
                let wind = entity.GetWindVelocity world
                let windOffset = entity.GetWindOffset world
                let windWrap = Constants.Environment.PrecipitationWindWrap
                let rainFall = Math.WrapF (Constants.Environment.PrecipitationRainFallSpeed * single weatherTime.Seconds, Constants.Environment.PrecipitationRainFallWrap)
                let snowFall = Math.WrapF (Constants.Environment.PrecipitationSnowFallSpeed * single weatherTime.Seconds, Constants.Environment.PrecipitationSnowFallWrap)
                let sway = Math.WrapF (single weatherTime.Seconds, Constants.Environment.PrecipitationSwayWrap)
                World.enqueueRenderMessage3d
                    (RenderPrecipitation
                        { Wind = v3 wind.X 0.0f wind.Y
                          WindOffset = v2 (Math.WrapF (windOffset.X, windWrap)) (Math.WrapF (windOffset.Y, windWrap))
                          Rain = rain
                          RainColor = entity.GetRainColor world
                          RainWidth = entity.GetRainWidth world
                          Snow = snow
                          SnowColor = entity.GetSnowColor world
                          SnowSize = entity.GetSnowSize world
                          FallOffsets = v2 rainFall snowFall
                          SwayOffset = sway
                          SkyLight = Color (skyLight.X, skyLight.Y, skyLight.Z, 1.0f)
                          CeilingOpt = entity.GetPrecipitationCeilingOpt world
                          RenderPass = renderPass })
                    world

            // wet surfaces and cover them in snow as much as has accumulated where they're open to the sky
            if accumulated then
                World.enqueueRenderMessage3d
                    (RenderSurfaceWeather
                        { Wetness = wetness
                          SnowCover = snowCover
                          SnowColor = entity.GetSnowColor world
                          RenderPass = renderPass })
                    world

            // flash the strike's light over the scene from where its bolt leaves the sky, and render its bolt and the
            // glow of the clouds it leaves, placing the light at the eye so that it's never sorted out of the lights
            let lightningColor = entity.GetLightningColor world
            let lightningBrightness = computeLightningBrightness entity world
            match entity.GetLightningStrikeOpt world with
            | Some strike when lightningBrightness > 0.0f ->
                let eyeCenter = World.getEye3dCenter world
                let top = strike.LightningStrikeTop
                let toEye = eyeCenter - top
                let direction = if toEye.MagnitudeSquared > 0.0f then toEye.Normalized else v3Down
                World.enqueueRenderMessage3d
                    (RenderLight3d
                        { LightId = entity.GetId world
                          Origin = eyeCenter
                          Rotation = Celestial.computeLightRotation direction
                          Direction = direction
                          Color = lightningColor
                          Brightness = lightningBrightness
                          AttenuationLinear = 0.0f
                          AttenuationQuadratic = 0.0f
                          Specularity = 1.0f
                          LightCutoff = Constants.Render.LightCutoffDefault
                          LightType = DirectionalLight 0.0f
                          ShadowingType = NoShadowing
                          DesireFog = false
                          VistaShadowFilePathOpt = None
                          RenderPass = renderPass })
                    world
                World.enqueueRenderMessage3d
                    (RenderLightning
                        { LightningColor = lightningColor
                          LightningBrightness = lightningBrightness
                          LightningTop = top
                          LightningBottom = strike.LightningStrikeBottom
                          LightningSeed = strike.LightningStrikeSeed
                          RenderPass = renderPass })
                    world
            | Some _ | None -> ()

        | _ -> ()

[<AutoOpen>]
module TraversalInterpolatedFacetExtensions =

    type Entity with

        member this.GetPositionHistory world : FQueue<struct (GameTime * Vector3)> = this.Get (nameof this.PositionHistory) world
        member this.SetPositionHistory (value : FQueue<struct (GameTime * Vector3)>) world = this.Set (nameof this.PositionHistory) value world
        member this.PositionHistory = lens (nameof this.PositionHistory) this this.GetPositionHistory this.SetPositionHistory
        member this.GetRotationHistory world : FQueue<struct (GameTime * Quaternion)> = this.Get (nameof this.RotationHistory) world
        member this.SetRotationHistory (value : FQueue<struct (GameTime * Quaternion)>) world = this.Set (nameof this.RotationHistory) value world
        member this.RotationHistory = lens (nameof this.RotationHistory) this this.GetRotationHistory this.SetRotationHistory
        member this.GetLinearVelocityHistory world : FQueue<struct (GameTime * Vector3)> = this.Get (nameof this.LinearVelocityHistory) world
        member this.SetLinearVelocityHistory (value : FQueue<struct (GameTime * Vector3)>) world = this.Set (nameof this.LinearVelocityHistory) value world
        member this.LinearVelocityHistory = lens (nameof this.LinearVelocityHistory) this this.GetLinearVelocityHistory this.SetLinearVelocityHistory
        member this.GetAngularVelocityHistory world : FQueue<struct (GameTime * Vector3)> = this.Get (nameof this.AngularVelocityHistory) world
        member this.SetAngularVelocityHistory (value : FQueue<struct (GameTime * Vector3)>) world = this.Set (nameof this.AngularVelocityHistory) value world
        member this.AngularVelocityHistory = lens (nameof this.AngularVelocityHistory) this this.GetAngularVelocityHistory this.SetAngularVelocityHistory
        member this.GetTraversalHistoryMax world : GameTime = this.Get (nameof this.TraversalHistoryMax) world
        member this.SetTraversalHistoryMax (value : GameTime) world = this.Set (nameof this.TraversalHistoryMax) value world
        member this.TraversalHistoryMax = lens (nameof this.TraversalHistoryMax) this this.GetTraversalHistoryMax this.SetTraversalHistoryMax
        member this.GetTraversalTime world : GameTime = this.Get (nameof this.TraversalTime) world
        member this.SetTraversalTime (value : GameTime) world = this.Set (nameof this.TraversalTime) value world
        member this.TraversalTime = lens (nameof this.TraversalTime) this this.GetTraversalTime this.SetTraversalTime

        /// Get the time that passes on the entity's traversal time each frame (scaled or unscaled per TimeScaled).
        member this.GetTraversalDelta (world : World) =
            if this.GetTimeScaled world
            then world.ScaledDelta
            else world.UnscaledDelta

        /// Get the time that the current values are as of. During updates, those of a physics motion are still as of the
        /// latest history since physics is yet to be processed, whereas those of a manual motion are as of the traversal
        /// time.
        member private this.GetTraversalLatestTime (history : FQueue<struct (GameTime * 'a)>) world =
            match this.GetMotionType world with
            | PhysicsMotion -> FQueue.fold (fun _ (struct (time : GameTime, _ : 'a)) -> time) GameTime.zero history
            | ManualMotion -> this.GetTraversalTime world

        member private this.InterpolateVector3 (history : FQueue<struct (GameTime * Vector3)>) (groundVelocity : Vector3) current world =
            if FQueue.notEmpty history then

                // the time-averaged position is defined as the integral of the position over time divided by the total
                // time duration. for discrete data points, this involves assuming a linear interpolation between
                // points and computing the integral as the sum of areas under the curve (trapezoids). The integral is
                // taken of the deviation from the current value so that an unchanging value averages to exactly
                // itself rather than to a rounding of it that varies with the durations between data points. Each
                // past value is first carried along with the given ground velocity up to the latest one.
                // OPTIMIZATION: folds with a struct accumulator rather than enumerating, and treats the current value of
                // a manual motion as a virtual last data point rather than conjoining it, so that interpolating
                // allocates no history, enumerators or accumulators.
                let latestTime = this.GetTraversalLatestTime history world
                let struct (sum, totalTime, previousFound, previousTime, previousDeviation) =
                    FQueue.fold
                        (fun (struct (sum, totalTime, previousFound, previousTime : GameTime, previousDeviation)) (struct (time : GameTime, value : Vector3)) ->
                            let localTime = latestTime - time
                            let value = if groundVelocity <> v3Zero then value + groundVelocity * localTime.SecondsF else value
                            let deviation = value - current
                            let deltaTime = time - previousTime
                            let deltaTime = deltaTime.SecondsF
                            if previousFound && deltaTime > 0.0f
                            then struct (sum + 0.5f * (previousDeviation + deviation) * deltaTime, totalTime + deltaTime, true, time, deviation)
                            else struct (sum, totalTime, true, time, deviation))
                        (struct (v3Zero, 0.0f, false, GameTime.zero, v3Zero))
                        history

                // close with the current value when it's later than the history, deviating from itself by nothing
                let deltaTime = latestTime - previousTime
                let deltaTime = deltaTime.SecondsF
                let struct (sum, totalTime) =
                    if previousFound && deltaTime > 0.0f
                    then struct (sum + 0.5f * previousDeviation * deltaTime, totalTime + deltaTime)
                    else struct (sum, totalTime)
                if totalTime > 0.0f && sum <> Vector3.Zero then current + sum / totalTime else current

            else current

        member this.GetPositionInterpolated world =

            // when standing on moving ground, such as a moving platform, carry each past position along with the
            // ground's motion since then so that interpolation smooths only the entity's own motion rather than
            // making it trail behind the ground
            let groundVelocity =
                if this.Has<RigidBodyFacet> world then
                    let bodyId = this.GetBodyId world
                    if World.getBodyExists bodyId world then World.getBodyGroundVelocity bodyId world else v3Zero
                else v3Zero
            this.InterpolateVector3 (this.GetPositionHistory world) groundVelocity (this.GetPosition world) world

        member this.GetLinearVelocityInterpolated world =
            this.InterpolateVector3 (this.GetLinearVelocityHistory world) v3Zero (this.GetLinearVelocity world) world

        member this.GetAngularVelocityInterpolated world =
            this.InterpolateVector3 (this.GetAngularVelocityHistory world) v3Zero (this.GetAngularVelocity world) world

        member this.GetRotationInterpolated world =
            let rotation = this.GetRotation world
            let rotationHistory = this.GetRotationHistory world
            if FQueue.notEmpty rotationHistory then

                // interpolate rotation using time-weighted slerp between all pairs, summing the midpoints' deviations
                // from the current rotation so that an unchanging rotation averages to exactly itself
                // NOTE: q and -q describe the same rotation, so each one is first brought into the current rotation's
                // hemisphere since summing midpoints of opposite signs would partially cancel them out.
                // OPTIMIZATION: folds with a struct accumulator rather than enumerating, and treats the current
                // rotation of a manual motion as a virtual last data point rather than conjoining it, so that
                // interpolating allocates no history, enumerators or accumulators.
                let latestTime = this.GetTraversalLatestTime rotationHistory world
                let current = rotation
                let struct (sum, totalTime, previousFound, previousTime, previousRotation) =
                    FQueue.fold
                        (fun (struct (sum, totalTime, previousFound, previousTime : GameTime, previousRotation)) (struct (time : GameTime, rotation : Quaternion)) ->
                            let rotation = if Quaternion.Dot (rotation, current) < 0.0f then -rotation else rotation
                            let deltaTime = time - previousTime
                            let deltaTime = deltaTime.SecondsF
                            if previousFound && deltaTime > 0.0f then
                                let midpoint = Quaternion.Slerp (previousRotation, rotation, 0.5f)
                                struct (sum + (midpoint - current) * deltaTime, totalTime + deltaTime, true, time, rotation)
                            else struct (sum, totalTime, true, time, rotation))
                        (struct (Quaternion.Zero, 0.0f, false, GameTime.zero, Quaternion.Identity))
                        rotationHistory

                // close with the current rotation when it's later than the history
                let deltaTime = latestTime - previousTime
                let deltaTime = deltaTime.SecondsF
                let struct (sum, totalTime) =
                    if previousFound && deltaTime > 0.0f then
                        let midpoint = Quaternion.Slerp (previousRotation, current, 0.5f)
                        struct (sum + (midpoint - current) * deltaTime, totalTime + deltaTime)
                    else struct (sum, totalTime)
                if totalTime > 0.0f && sum <> Quaternion.Zero
                then (current + sum * (1.0f / totalTime)).Normalized // normalize to guard against floating point drift.
                else rotation

            else rotation

/// Tracks interpolated values typically used for traversal. Requires LinearVelocity and AngularVelocity properties,
/// for example from RigidBodyFacet. MotionType should be PhysicsMotion when the entity is moved by code rather than by
/// physics so that its current values are interpolated as of the current time.
type TraversalInterpolatedFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.MotionType PhysicsMotion
         nonPersistent Entity.PositionHistory FQueue.empty
         nonPersistent Entity.RotationHistory FQueue.empty
         nonPersistent Entity.LinearVelocityHistory FQueue.empty
         nonPersistent Entity.AngularVelocityHistory FQueue.empty
         define Entity.TraversalHistoryMax (GameTime.ofUpdates 4)
         nonPersistent Entity.TraversalTime GameTime.zero]

    override this.PreUpdate (entity, world) =

        // record the values that the previous frame ended with before advancing past the time that they're as of. By
        // then, both the updates and the physics of that frame have been processed, so this time is right for a value
        // whether it was set by code, by physics, or by a mount.
        let traversalTime = entity.GetTraversalTime world
        let historyMax = entity.GetTraversalHistoryMax world
        let record value (history : FQueue<struct (GameTime * 'a)>) =
            let history =
                if FQueue.notEmpty history then
                    let (head, tail) = FQueue.uncons history
                    let struct (headTime, _) = head
                    let latestTime = FQueue.fold (fun _ (struct (time : GameTime, _ : 'a)) -> time) headTime history
                    if latestTime = traversalTime then // no time has passed, so replace the latest item
                        FQueue.filter (fun (struct (time : GameTime, _ : 'a)) -> time < traversalTime) history
                    elif latestTime - headTime >= historyMax then tail // OPTIMIZATION: only filter oldest item instead of all items.
                    else history
                else history
            FQueue.conj (struct (traversalTime, value)) history
        entity.PositionHistory.Map (record (entity.GetPosition world)) world
        entity.RotationHistory.Map (record (entity.GetRotation world)) world
        entity.LinearVelocityHistory.Map (record (entity.GetLinearVelocity world)) world
        entity.AngularVelocityHistory.Map (record (entity.GetAngularVelocity world)) world

        // advance traversal time
        entity.SetTraversalTime (traversalTime + entity.GetTraversalDelta world) world

    override this.Edit (op, entity, world) =

        // ensure position history isn't stale when editing, leaving it be when it isn't so the entity is unchanged
        match op with
        | ViewportOverlay _ when world.TimeHalted ->
            let position = entity.GetPosition world
            if Seq.exists (fun struct (_, positionPast) -> positionPast <> position) (entity.GetPositionHistory world) then
                let positionHistory = FQueue.singleton (struct (entity.GetTraversalTime world, position))
                entity.SetPositionHistory positionHistory world
        | _ -> ()

[<AutoOpen>]
module NavBodyFacetExtensions =
    type Entity with
        member this.GetNavShape world : NavShape = this.Get (nameof this.NavShape) world
        member this.SetNavShape (value : NavShape) world = this.Set (nameof this.NavShape) value world
        member this.NavShape = lens (nameof this.NavShape) this this.GetNavShape this.SetNavShape
        member this.GetNavEnabled world : bool = this.Get (nameof this.NavEnabled) world
        member this.SetNavEnabled (value : bool) world = this.Set (nameof this.NavEnabled) value world
        member this.NavEnabled = lens (nameof this.NavEnabled) this this.GetNavEnabled this.SetNavEnabled

/// Augments an entity with a 3d navigation body.
type NavBodyFacet () =
    inherit Facet (false)

    static let propagateNavBody (entity : Entity) world =
        let navId = { NavIndex = -1; NavEntity = entity }
        match entity.GetNavShape world with
        | EmptyNavShape ->
            if entity.GetIs2d world
            then () // TODO: implement for 2d navigation when it's available.
            else World.setNav3dBodyOpt None navId world
        | shape ->
            if entity.GetIs2d world
            then () // TODO: implement for 2d navigation when it's available.
            else
                if entity.GetNavEnabled world then
                    let bounds = entity.GetBounds world
                    let affineMatrix = entity.GetAffineMatrix world
                    match entity.TryGet<FoliageField option> (nameof Entity.FoliageFieldOpt) world with
                    | ValueSome fieldOpt ->

                        // foliage navigates by its instances' body surfaces, only while they have bodies
                        let surfaceIndices = entity.GetFoliageBodySurfaceIndices world
                        match fieldOpt with
                        | Some field when entity.GetBodyEnabled world && not surfaceIndices.IsEmpty ->
                            let struct (staticModel, _) = field.Lods[0]
                            let instanceMatrices =
                                [|for cell in field.Cells do
                                    for items in cell.Items do
                                        for item in items do
                                            item.ModelMatrix|]
                            let navBody = StaticModelInstancesNavBody (staticModel, surfaceIndices, instanceMatrices)
                            World.setNav3dBodyOpt (Some (field.Bounds, m4Identity, navBody, shape)) navId world
                        | Some _ | None -> World.setNav3dBodyOpt None navId world

                    | ValueNone ->
                        match (entity.TryGet (nameof Entity.StaticModel) world, entity.TryGet (nameof Entity.SurfaceIndex) world) with
                        | (ValueSome staticModel, ValueNone) ->
                            World.setNav3dBodyOpt (Some (bounds, affineMatrix, StaticModelNavBody staticModel, shape)) navId world
                        | (ValueSome staticModel, ValueSome surfaceIndex) ->
                            World.setNav3dBodyOpt (Some (bounds, affineMatrix, StaticModelSurfaceNavBody (staticModel, surfaceIndex), shape)) navId world
                        | (_, _) ->
                            match entity.TryGet (nameof Entity.HeightMap) world with
                            | ValueSome heightMap -> World.setNav3dBodyOpt (Some (bounds, affineMatrix, HeightMapNavBody heightMap, shape)) navId world
                            | ValueNone -> World.setNav3dBodyOpt None navId world
                else World.setNav3dBodyOpt None navId world

    static let handlePropagateNavBody (evt : Event<ChangeData, Entity>) (world : World) =
        propagateNavBody evt.Subscriber world
        Cascade

    static let subscribeBoundsChange (entity : Entity) world =
        World.subscribeFacetPlus Gen.id64 (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.Bounds)) entity (nameof NavBodyFacet) world |> ignore

    static let unsubscribeBoundsChange (entity : Entity) world =
        World.unsubscribeFacet5 (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.Bounds)) entity (nameof NavBodyFacet) world

    static let handleNavShapeChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        let previous = evt.Data.Previous :?> NavShape
        let value = evt.Data.Value :?> NavShape
        let navEnabled = entity.GetNavEnabled world
        if not previous.IsEmptyNavShape || navEnabled then unsubscribeBoundsChange entity world
        if not value.IsEmptyNavShape || navEnabled then subscribeBoundsChange entity world
        propagateNavBody entity world
        Cascade

    static let handleNavEnabledChange (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber
        let previous = evt.Data.Previous :?> bool
        let value = evt.Data.Value :?> bool
        let navShape = entity.GetNavShape world
        if not navShape.IsEmptyNavShape || previous then unsubscribeBoundsChange entity world
        if not navShape.IsEmptyNavShape || value then subscribeBoundsChange entity world
        propagateNavBody entity world
        Cascade

    static member Properties =
        [define Entity.NavShape ContourNavShape
         define Entity.NavEnabled true]

    override this.Register (entity, world) =

        // OPTIMIZATION: conditionally subscribe to bounds change event (unsubscribed in Unregister).
        match entity.GetNavShape world with
        | EmptyNavShape -> ()
        | _ -> subscribeBoundsChange entity world
        World.sense (nameof handleNavShapeChange) (entity.ChangeEvent (nameof entity.NavShape)) entity (nameof NavBodyFacet) world
        World.sense (nameof handleNavEnabledChange) (entity.ChangeEvent (nameof entity.NavEnabled)) entity (nameof NavBodyFacet) world

        // unconditional registration behavior
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.StaticModel)) entity (nameof NavBodyFacet) world
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.SurfaceIndex)) entity (nameof NavBodyFacet) world
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.HeightMap)) entity (nameof NavBodyFacet) world
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.FoliageFieldOpt)) entity (nameof NavBodyFacet) world
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.FoliageBodySurfaceIndices)) entity (nameof NavBodyFacet) world
        World.sense (nameof handlePropagateNavBody) (entity.ChangeEvent (nameof entity.BodyEnabled)) entity (nameof NavBodyFacet) world
        propagateNavBody entity world

    override this.Unregister (entity, world) =
        unsubscribeBoundsChange entity world
        let navId = { NavIndex = -1; NavEntity = entity }
        if entity.GetIs2d world
        then () // TODO: implement for 2d navigation when it's available.
        else World.setNav3dBodyOpt None navId world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

[<AutoOpen>]
module NavObstacleFacetExtensions =
    type Entity with
        member this.GetNavObstacleRadius world : single = this.Get (nameof this.NavObstacleRadius) world
        member this.SetNavObstacleRadius (value : single) world = this.Set (nameof this.NavObstacleRadius) value world
        member this.NavObstacleRadius = lens (nameof this.NavObstacleRadius) this this.GetNavObstacleRadius this.SetNavObstacleRadius

/// Augments an entity as something that others may avoid while navigating (currently for 3D entities only). It's found
/// at the entity's position, moving at the entity's linear velocity when it has a rigid body. A radius of zero makes it
/// nothing to avoid.
type NavObstacleFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.NavObstacleRadius 0.4f] // slightly beyond the default radius of a character's capsule so that it avoids bumping into others

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

[<AutoOpen>]
module FollowerFacetExtensions =
    type Entity with
        member this.GetFollowing world : bool = this.Get (nameof this.Following) world
        member this.SetFollowing (value : bool) world = this.Set (nameof this.Following) value world
        member this.Following = lens (nameof this.Following) this this.GetFollowing this.SetFollowing
        member this.GetFollowMoveSpeed world : single = this.Get (nameof this.FollowMoveSpeed) world
        member this.SetFollowMoveSpeed (value : single) world = this.Set (nameof this.FollowMoveSpeed) value world
        member this.FollowMoveSpeed = lens (nameof this.FollowMoveSpeed) this this.GetFollowMoveSpeed this.SetFollowMoveSpeed
        member this.GetFollowTurnSpeed world : single = this.Get (nameof this.FollowTurnSpeed) world
        member this.SetFollowTurnSpeed (value : single) world = this.Set (nameof this.FollowTurnSpeed) value world
        member this.FollowTurnSpeed = lens (nameof this.FollowTurnSpeed) this this.GetFollowTurnSpeed this.SetFollowTurnSpeed
        member this.GetFollowDistanceMinOpt world : single option = this.Get (nameof this.FollowDistanceMinOpt) world
        member this.SetFollowDistanceMinOpt (value : single option) world = this.Set (nameof this.FollowDistanceMinOpt) value world
        member this.FollowDistanceMinOpt = lens (nameof this.FollowDistanceMinOpt) this this.GetFollowDistanceMinOpt this.SetFollowDistanceMinOpt
        member this.GetFollowDistanceMaxOpt world : single option = this.Get (nameof this.FollowDistanceMaxOpt) world
        member this.SetFollowDistanceMaxOpt (value : single option) world = this.Set (nameof this.FollowDistanceMaxOpt) value world
        member this.FollowDistanceMaxOpt = lens (nameof this.FollowDistanceMaxOpt) this this.GetFollowDistanceMaxOpt this.SetFollowDistanceMaxOpt
        member this.GetFollowAvoiding world : bool = this.Get (nameof this.FollowAvoiding) world
        member this.SetFollowAvoiding (value : bool) world = this.Set (nameof this.FollowAvoiding) value world
        member this.FollowAvoiding = lens (nameof this.FollowAvoiding) this this.GetFollowAvoiding this.SetFollowAvoiding
        member this.GetFollowTargetOpt world : Entity option = this.Get (nameof this.FollowTargetOpt) world
        member this.SetFollowTargetOpt (value : Entity option) world = this.Set (nameof this.FollowTargetOpt) value world
        member this.FollowTargetOpt = lens (nameof this.FollowTargetOpt) this this.GetFollowTargetOpt this.SetFollowTargetOpt

        member this.GetNav3dObstacles (ignored : Entity Set) (position : Vector3) (world : World) =
            let entitiesIgnored = Set.add this ignored
            [|for group in World.getGroups this.Screen world do
                for entity in World.getEntitiesWith<NavObstacleFacet> group world do
                    let obstaclePosition = entity.GetPosition world
                    if obstaclePosition.Distance position < Constants.Nav.ObstacleCrowdDistanceMax && not (entitiesIgnored.Contains entity) then
                        let radius = entity.GetNavObstacleRadius world
                        if radius > 0.0f then
                            { NavObstaclePosition = obstaclePosition
                              NavObstacleVelocity = if entity.Has<RigidBodyFacet> world then entity.GetLinearVelocity world else v3Zero
                              NavObstacleRadius = radius }|]

/// Enables an entity to follow another entity (currently for 3D entities only).
type FollowerFacet () =
    inherit Facet (false)

    static member Properties =
        [define Entity.Following true
         define Entity.FollowMoveSpeed 1.0f
         define Entity.FollowTurnSpeed 3.0f
         define Entity.FollowDistanceMinOpt None
         define Entity.FollowDistanceMaxOpt None
         define Entity.FollowAvoiding true
         define Entity.FollowTargetOpt None]

    override this.Update (entity, world) =
        if entity.GetFollowing world then
            let targetOpt = entity.GetFollowTargetOpt world
            match targetOpt with
            | Some target when target.GetExists world ->
                let moveSpeed = entity.GetFollowMoveSpeed world
                let turnSpeed = entity.GetFollowTurnSpeed world
                let distanceMinOpt = entity.GetFollowDistanceMinOpt world
                let distanceMaxOpt = entity.GetFollowDistanceMaxOpt world
                let position = entity.GetPosition world
                let destination = target.GetPosition world
                let distance = (destination - position).Magnitude
                let rotation = entity.GetRotation world
                if  (distanceMinOpt.IsNone || distance > distanceMinOpt.Value) &&
                    (distanceMaxOpt.IsNone || distance <= distanceMaxOpt.Value) then
                    if entity.GetIs2d world
                    then () // TODO: implement for 2d navigation when it's available.
                    else
                        // TODO: consider doing an offset physics ray cast to align nav position with near
                        // ground. Additionally, consider removing the CellHeight offset in the above query so
                        // that we don't need to do an offset here at all.
                        let hasLinearVelocity =
                            match entity.TryGetProperty (nameof entity.LinearVelocity) world with
                            | Some property -> property.PropertyType = typeof<Vector3>
                            | None -> false
                        let hasAngularVelocity =
                            match entity.TryGetProperty (nameof entity.AngularVelocity) world with
                            | Some property -> property.PropertyType = typeof<Vector3>
                            | None -> false
                        let velocity =
                            if hasLinearVelocity
                            then entity.GetLinearVelocity world
                            else rotation.Forward * moveSpeed
                        let obstacles =
                            if entity.GetFollowAvoiding world
                            then entity.GetNav3dObstacles (Set.singleton target) position world
                            else [||]
                        let followOutput =
                            World.nav3dFollow distanceMinOpt distanceMaxOpt moveSpeed turnSpeed position rotation velocity destination obstacles entity.Screen world
                        if hasLinearVelocity && hasAngularVelocity then
                            entity.SetLinearVelocity followOutput.NavLinearVelocity world
                            entity.SetAngularVelocity followOutput.NavAngularVelocity world
                            entity.SetRotation followOutput.NavRotation world
                        else
                            entity.SetPosition followOutput.NavPosition world
                            entity.SetRotation followOutput.NavRotation world
            | _ -> ()

[<AutoOpen>]
module WorldLighting =

    /// World extensions.
    type World with

        static member private getEntitiesInSelectedScreen (getEntities : Group -> World -> Entity seq) predicate world =
            match World.getSelectedScreenOpt world with
            | Some screen ->
                [|for group in World.getGroups screen world do
                    for entity in getEntities group world do
                        if predicate entity then entity|] :> Entity seq
            | None -> Seq.empty

        static member private getEntityVisibleInView (entity : Entity) world =
            entity.GetVisible world || entity.GetAlwaysRender world

        static member private getEntityInFrustum (frustum : Frustum) (entity : Entity) world =
            let presence = entity.GetPresence world
            presence.IsOmnipresent || frustum.Intersects (entity.GetBounds world)

        /// Get all the light probes in a group.
        static member getLightProbes (group : Group) (world : World) : Entity seq =
            World.getEntitiesWith<LightProbeFacet> group world

        /// Get all the sky boxes and atmospheres in a group.
        static member getSkies (group : Group) (world : World) : Entity seq =
            Seq.append
                (World.getEntitiesWith<SkyBoxFacet> group world)
                (World.getEntitiesWith<AtmosphereFacet> group world)

        /// Get all the 3d lights in a group.
        static member getLights3d (group : Group) (world : World) : Entity seq =
            World.getEntitiesWith<Light3dFacet> group world

        /// Get all viewable light probe entities in the given view frustum, including all uncullable light probes.
        static member getLightProbesInViewFrustum frustum world =
            World.getEntitiesInSelectedScreen World.getLightProbes (fun entity ->
                World.getEntityVisibleInView entity world &&
                World.getEntityInFrustum frustum entity world)
                world

        /// Get all viewable light probe entities in the current 3d view, including all uncullable light probes.
        static member getLightProbesInView world =
            World.getEntitiesInSelectedScreen World.getLightProbes (fun entity ->
                World.getEntityVisibleInView entity world)
                world

        /// Get all viewable sky box and atmosphere entities.
        static member getSkiesInView world =
            World.getEntitiesInSelectedScreen World.getSkies (fun entity ->
                World.getEntityVisibleInView entity world)
                world

        /// Get all light probe entities in the given frustum, including all uncullable light probes.
        static member getLightProbesInFrustum frustum world =
            World.getEntitiesInSelectedScreen World.getLightProbes (fun entity ->
                World.getEntityInFrustum frustum entity world)
                world

        /// Get all viewable 3d light entities in the given view frustum, including all uncullable lights.
        static member getLights3dInViewFrustum frustum world =
            World.getEntitiesInSelectedScreen World.getLights3d (fun entity ->
                World.getEntityVisibleInView entity world &&
                World.getEntityInFrustum frustum entity world)
                world

        /// Get all viewable 3d light entities in the current 3d view, including all uncullable lights.
        static member getLights3dInView (world : World) =
            World.getEntitiesInSelectedScreen World.getLights3d (fun entity ->
                World.getEntityVisibleInView entity world &&
                (World.getEntityInFrustum world.Eye3dFrustumInterior entity world ||
                 World.getEntityInFrustum world.Eye3dFrustumExterior entity world))
                world

        /// Get all 3d light entities in the given frustum, including all uncullable lights.
        static member getLights3dInFrustum frustum world =
            World.getEntitiesInSelectedScreen World.getLights3d (fun entity ->
                World.getEntityInFrustum frustum entity world)
                world
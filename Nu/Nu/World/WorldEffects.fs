// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.ComponentModel
open System.Numerics
open Prime
open Nu
open Nu.Effects
open Nu.Particles

/// Effect abstract data type module.
[<RequireQualifiedAccess>]
module Effect =

    /// Converts effects, always providing an empty effect when converting from Symbol.
    type EffectConverter () =
        inherit TypeConverter ()

        override this.CanConvertTo (_, destType) =
            destType = typeof<Symbol> ||
            destType = typeof<Effect>

        override this.ConvertTo (_, _, source, destType) =
            if destType = typeof<Symbol> then Symbol.Symbols ([], ValueNone)
            elif destType = typeof<Effect> then source
            else failconv "Invalid EffectConverter conversion to source." None

        override this.CanConvertFrom (_, sourceType) =
            sourceType = typeof<Symbol> ||
            sourceType = typeof<GameTime>

        override this.ConvertFrom (_, _, source) =
            match source with
            | :? Symbol -> WorldModuleInternal.getEmptyEffect ()
            | :? Effect -> source
            | _ -> failconv "Invalid EffectConverter conversion from source." None

    /// A time-based effect.
    and [<ReferenceEquality; NoComparison; TypeConverter (typeof<EffectConverter>)>] Effect =
        private
            { PerimeterCentered_ : bool
              Offset_ : Vector3
              Transform_ : Transform
              ClipOpt_ : Box2 option
              ShadowOffset_ : single
              RenderType_ : RenderType
              ParticleSystem_ : ParticleSystem
              HistoryMax_ : GameTime
              History_ : Effects.Slice System.Collections.Generic.Deque
              Definitions_ : Definitions
              TagTokens_ : Map<string, Slice>
              Descriptor_ : EffectDescriptor }

        member this.Transform = this.Transform_
        member this.ClipOpt = this.ClipOpt_
        member this.ShadowOffset = this.ShadowOffset_
        member this.RenderType = this.RenderType_
        member this.ParticleSystem = this.ParticleSystem_
        member this.HistoryMax = this.HistoryMax_
        member this.History = this.History_
        member this.Definitions = this.Definitions_
        member this.TagTokens = this.TagTokens_
        member this.Descriptor = this.Descriptor_

    let rec private processParticleSystemOutput output effect world =
        match output with
        | OutputEmitter (name, emitter) ->
            let particleSystem = { effect.ParticleSystem_ with Emitters = Map.add name emitter effect.ParticleSystem_.Emitters }
            let effect = { effect with ParticleSystem_ = particleSystem }
            effect
        | Outputs outputs ->
            SArray.fold (fun effect output ->
                processParticleSystemOutput output effect world)
                effect outputs

    let private getAlive (time : GameTime) effect =
        let particleSystem = effect.ParticleSystem_
        let effectDescriptor = effect.Descriptor_
        match effectDescriptor.LifeTimeOpt with
        | Some lifeTime ->
            if time <= lifeTime then true
            else ParticleSystem.getAlive time particleSystem
        | None -> true

    /// Run an effect at the given time, the given delta having passed since it last ran, returning any resulting
    /// requests as data tokens.
    let run (delta : GameTime) (time : GameTime) effect (world : World) : bool * Effect * DataToken =

        // run when alive
        if getAlive time effect then
        
            // forget slices from further back than the history max, as well as any from after the delta began, such as
            // those left by undoing in Gaia, since history is updated in-place
            let history = effect.History_
            while history.Count > 0 && time - history[dec history.Count].SliceTime > effect.HistoryMax_ do
                history.RemoveFromBack () |> ignore
            while history.Count > 0 && history[0].SliceTime > time - delta do
                history.RemoveFromFront () |> ignore

            // set up effect system to evaluate effect
            let mutable transform = effect.Transform_
            let effectSlice =
                { SliceDelta = delta
                  SliceTime = time
                  Position = transform.Position
                  Scale = transform.Scale
                  Angles = transform.Angles
                  Elevation = transform.Elevation
                  Offset = effect.Offset_
                  Size = transform.Size
                  Inset = Box2.Zero
                  Color = Color.One
                  Blend = Transparent
                  Emission = Color.Zero
                  IgnoreLightMaps = false
                  Anisotropy = 0.0f
                  Flip = Unflipped
                  Brightness = Constants.Render.BrightnessDefault
                  Specularity = 1.0f
                  LightCutoff = Constants.Render.LightCutoffDefault
                  Volume = Constants.Audio.SoundVolumeDefault
                  PerimeterCentered = effect.PerimeterCentered_
                  Enabled = true
                  UserDefinedSettings = UserDefinedSettings.defaultSettings }
            let effectSystem = EffectSystem.make time transform.Absolute transform.CastShadow transform.Presence effect.ClipOpt_ effect.ShadowOffset_ effect.RenderType_ effect.Definitions_

            // evaluate effect with effect system
            let (dataToken, _) = EffectSystem.eval effect.Descriptor_ effectSlice history effectSystem

            // convert token to sequence for storing tag tokens and spawning emitters
            let dataTokens = DataToken.toSeq dataToken

            // extract tag tokens
            let tagTokens =
                dataTokens
                |> Seq.choose (function TagToken (name, value) -> Some (name, value :?> Slice) | _ -> None)
                |> Map.ofSeq

            // spawn emitters via tokens
            let particleSystem =
                dataTokens
                |> Seq.choose (function EmitterToken (name, descriptorObj) -> Some (name, descriptorObj) | _ -> None)
                |> Seq.choose (fun (name : string, descriptorObj : Particles.EmitterDescriptor) ->
                    match descriptorObj with
                    | :? BasicSpriteEmitterDescriptor as descriptor ->
                        match World.tryMakeEmitter time descriptor.LifeTimeOpt descriptor.ParticleLifeTimeMaxOpt descriptor.ParticleRate descriptor.ParticleMax descriptor.Style world with
                        | Some (:? BasicStaticSpriteEmitter as emitter) ->
                            let emitter =
                                { emitter with
                                    Body = descriptor.Body
                                    Blend = descriptor.Blend
                                    Image = descriptor.Image
                                    ParticleSeed = descriptor.ParticleSeed
                                    Constraint = descriptor.Constraint }
                            Some (name, emitter :> Emitter)
                        | _ -> None
                    | :? BasicBillboardEmitterDescriptor as descriptor ->
                        match World.tryMakeEmitter time descriptor.LifeTimeOpt descriptor.ParticleLifeTimeMaxOpt descriptor.ParticleRate descriptor.ParticleMax descriptor.Style world with
                        | Some (:? BasicStaticBillboardEmitter as emitter) ->
                            let emitter =
                                { emitter with
                                    Body = descriptor.Body
                                    Material = descriptor.Material
                                    RenderType = emitter.RenderType
                                    ParticleSeed = descriptor.ParticleSeed
                                    Constraint = descriptor.Constraint }
                            Some (name, emitter :> Emitter)
                        | _ -> None
                    | _ -> None)
                |> Seq.fold (fun particleSystem (name, emitter) ->
                    ParticleSystem.add name emitter particleSystem)
                    effect.ParticleSystem_

            // update effect history in-place, skipping slices over which no time has passed since they emit nothing
            if delta.NotZero then
                history.AddToFront effectSlice

            // update tag tokens
            let effect = { effect with TagTokens_ = tagTokens }

            // run particles
            let (particleSystem, output) = ParticleSystem.run delta time particleSystem
            let effect = { effect with ParticleSystem_ = particleSystem }
            let effect = processParticleSystemOutput output effect world

            // fin
            (true, effect, dataToken)

        // dead
        else (false, effect, DataToken.empty)

    /// Make an effect.
    let makePlus perimeterCentered offset transform clipOpt shadowOffset renderType particleSystem historyMax history definitions descriptor =
        { PerimeterCentered_ = perimeterCentered
          Offset_ = offset
          Transform_ = transform
          ClipOpt_ = clipOpt
          ShadowOffset_ = shadowOffset
          RenderType_ = renderType
          ParticleSystem_ = particleSystem
          HistoryMax_ = historyMax
          History_ = history
          Definitions_ = definitions
          TagTokens_ = Map.empty
          Descriptor_ = descriptor }

    /// Make an effect.
    let make offset transform clipOpt shadowOffset renderType descriptor =
        makePlus true offset transform clipOpt shadowOffset renderType ParticleSystem.empty (GameTime.ofSeconds Constants.Effects.EffectHistoryMaxSecondsDefault) (System.Collections.Generic.Deque ()) Map.empty descriptor

    /// The empty effect.
    let empty =
        make v3Zero (Transform.makeEmpty ()) None 0.0f DeferredRenderType EffectDescriptor.empty
        
/// A time-based effect.
type Effect = Effect.Effect
// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open ImGuiNET
open Prime
open Nu

/// A 2d entity dispatcher.
type Entity2dDispatcher (physical) =
    inherit EntityDispatcher (true, physical)

    static member Properties =
        [define Entity.Size Constants.Engine.Entity2dSizeDefault]

/// A 2d contour dispatcher.
type Contour2dDispatcher (physical) =
    inherit EntityDispatcher (true, physical)

    static member Properties =
        [define Entity.OverflowAbsolute true
         define Entity.Size Constants.Engine.Entity2dSizeDefault
         define Entity.ClipOpt None]

/// A gui entity dispatcher.
type GuiDispatcher () =
    inherit EntityDispatcher (true, false)

    static member Facets =
        [typeof<LayoutFacet>]

    static member Properties =
        [define Entity.Absolute true
         define Entity.Size Constants.Engine.EntityGuiSizeDefault
         define Entity.Presence Omnipresent
         define Entity.TimeScaled false
         define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
         define Entity.Layout Manual
         define Entity.LayoutMargin v2Zero
         define Entity.LayoutOrder 0
         define Entity.DockType DockCenter
         define Entity.GridPosition v2iZero]

/// A 3d entity dispatcher.
type Entity3dDispatcher (physical) =
    inherit EntityDispatcher (false, physical)

    static member Properties =
        [define Entity.Size Constants.Engine.Entity3dSizeDefault]

/// A vui dispatcher (gui in 3d).
type VuiDispatcher () =
    inherit EntityDispatcher (false, false)

    static member Properties =
        [define Entity.Size Constants.Engine.EntityVuiSizeDefault
         define Entity.TimeScaled false]

/// Gives an entity the base behavior of a static sprite.
type StaticSpriteDispatcher () =
    inherit Entity2dDispatcher (false)

    static member Facets =
        [typeof<StaticSpriteFacet>]

/// Gives an entity the base behavior of an animated sprite.
type AnimatedSpriteDispatcher () =
    inherit Entity2dDispatcher (false)

    static member Facets =
        [typeof<AnimatedSpriteFacet>]

/// Gives an entity the base behavior of a 2d circle contour.
type CircleContour2dDispatcher () =
    inherit Contour2dDispatcher (false)

    static member Facets =
        [typeof<CircleContour2dFacet>]

/// Gives an entity the base behavior of a 2d rectangle contour.
type RectangleContour2dDispatcher () =
    inherit Contour2dDispatcher (false)

    static member Facets =
        [typeof<RectangleContour2dFacet>]

/// Gives an entity the base behavior of a 2d rounded rectangle contour.
type RectangleRoundedContour2dDispatcher () =
    inherit Contour2dDispatcher (false)

    static member Facets =
        [typeof<RectangleRoundedContour2dFacet>]

/// Gives an entity the base behavior of a 2d spiral contour.
type SpiralContour2dDispatcher () =
    inherit Contour2dDispatcher (false)

    static member Facets =
        [typeof<SpiralContour2dFacet>]

/// Gives an entity the base behavior of a 2d wedge (pie slice) contour.
type WedgeContour2dDispatcher () =
    inherit Contour2dDispatcher (false)

    static member Facets =
        [typeof<WedgeContour2dFacet>]

/// Gives an entity the base behavior of a gui text control.
type TextDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<BackdroppableFacet>
         typeof<TextFacet>]

/// Gives an entity the base behavior of a gui label.
type LabelDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<BackdroppableFacet>
         typeof<TextFacet>]

    static member Properties =
        [define Entity.Justification (Justified (JustifyLeft, JustifyMiddle))]

/// Gives an entity the base behavior of a gui button.
type ButtonDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<TextFacet>
         typeof<ButtonFacet>]

/// Gives an entity the base behavior of gui toggle button.
type ToggleButtonDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<TextFacet>
         typeof<ToggleButtonFacet>]

/// Gives an entity the base behavior of a gui radio button.
type RadioButtonDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<TextFacet>
         typeof<RadioButtonFacet>]

/// Gives an entity the base behavior of gui fill bar.
type FillBarDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<FillBarFacet>]

/// Gives an entity the base behavior of gui feeler (an invisible control that only takes mouse input).
type FeelerDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<BackdroppableFacet>
         typeof<FeelerFacet>]

/// Gives an entity the base behavior of a gui text box control.
type TextBoxDispatcher () =
    inherit GuiDispatcher ()

    static member Facets =
        [typeof<BackdroppableFacet>
         typeof<TextBoxFacet>]

    static member Properties =
        [define Entity.BackdropImageOpt (Some Assets.Default.Label)]

[<AutoOpen>]
module FpsDispatcherExtensions =
    type Entity with
        member this.GetStartUpdateTime world : int64 = this.Get (nameof this.StartUpdateTime) world
        member this.SetStartUpdateTime (value : int64) world = this.Set (nameof this.StartUpdateTime) value world
        member this.StartUpdateTime = lens (nameof this.StartUpdateTime) this this.GetStartUpdateTime this.SetStartUpdateTime
        member this.GetStartDateTime world : DateTimeOffset = this.Get (nameof this.StartDateTime) world
        member this.SetStartDateTime (value : DateTimeOffset) world = this.Set (nameof this.StartDateTime) value world
        member this.StartDateTime = lens (nameof this.StartDateTime) this this.GetStartDateTime this.SetStartDateTime

/// Gives an entity the base behavior of a gui FPS counter.
type FpsDispatcher () =
    inherit TextDispatcher ()

    static let resetIntermittent (entity : Entity) world =
        let startDateTime = entity.GetStartDateTime world
        let currentDateTime = DateTimeOffset.Now
        let elapsedDateTime = currentDateTime - startDateTime
        if elapsedDateTime.TotalSeconds >= 5.0 then
            entity.SetStartUpdateTime world.UpdateTime world
            entity.SetStartDateTime currentDateTime world

    static member Properties =
        [nonPersistent Entity.StartUpdateTime 0L
         nonPersistent Entity.StartDateTime DateTimeOffset.Now]

    override this.Update (entity, world) =
        if entity.GetEnabled world then
            resetIntermittent entity world
            let startDateTime = entity.GetStartDateTime world
            let currentDateTime = DateTimeOffset.Now
            let elapsedDateTime = currentDateTime - startDateTime
            let time = double (world.UpdateTime - entity.GetStartUpdateTime world)
            let frames = time / elapsedDateTime.TotalSeconds
            if not (Double.IsNaN frames) then
                let framesStr = "FPS: " + String.Format ("{0:f2}", frames)
                entity.SetText framesStr world

/// Gives an entity the base behavior of a gui panel.
type PanelDispatcher () =
    inherit GuiDispatcher ()

    static let handlePanelLeftDown (evt : Event<MouseButtonData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        if entity.GetVisible world then
            let mutable transform = entity.GetTransform world
            let perimeter = transform.Perimeter.Box2.Absolute // gui currently ignores rotation
            let mousePositionWorld = World.getMousePosition2dWorld transform.Absolute world
            if perimeter.Intersects mousePositionWorld then Resolve
            else Cascade
        else Cascade

    static member Facets =
        [typeof<BackdroppableFacet>]

    static member Properties =
        [define Entity.Size (v3 Constants.Engine.EntityGuiSizeDefault.X Constants.Engine.EntityGuiSizeDefault.X 0.0f)
         define Entity.BackdropImageOpt (Some Assets.Default.Panel)]

    override this.Register (entity, world) =
        World.monitor (nameof handlePanelLeftDown) Nu.Game.Handle.MouseLeftDownEvent entity world

[<AutoOpen>]
module CursorDispatcherExtensions =
    type Entity with
        member this.GetCursorType world : CursorType = this.Get (nameof this.CursorType) world
        member this.SetCursorType (value : CursorType) world = this.Set (nameof this.CursorType) value world
        member this.CursorType = lens (nameof this.CursorType) this this.GetCursorType this.SetCursorType

/// Gives an entity the base behavior of a cursor.
type CursorDispatcher () =
    inherit GuiDispatcher ()

    static member Properties =
        [define Entity.CursorType DefaultCursor]

    override this.Update (entity, world) =
        if entity.GetEnabled world then
            let absolute = entity.GetAbsolute world
            let position = World.getMousePosition2dWorld absolute world
            entity.SetPosition position.V3 world
            World.setCursorType (entity.GetCursorType world) world
            World.setCursorVisible (entity.GetVisible world) world

/// Gives an entity the base behavior of basic static sprite emitter.
type BasicStaticSpriteEmitterDispatcher () =
    inherit Entity2dDispatcher (false)

    static member Facets =
        [typeof<BasicStaticSpriteEmitterFacet>]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of a 2d effect.
type Effect2dDispatcher () =
    inherit Entity2dDispatcher (false)

    static member Facets =
        [typeof<EffectFacet>]

    static member Properties =
        [define Entity.EffectDescriptor (scvalue "[[EffectName Effect] [LifeTimeOpt None] [Definitions []] [Content [Contents [Shift 0] [[StaticSprite [Resource Default Image] Default [] Nil]]]]]")]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of a 2d block body using Static physics.
type BlockBody2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticSpriteFacet>]

    static member Properties =
        [define Entity.StaticImage Assets.Default.Box]

/// Gives an entity the base behavior of a 2d box body using Dynamic physics.
type BoxBody2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticSpriteFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.BodyShape (BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None })
         define Entity.StaticImage Assets.Default.Box]

/// Gives an entity the base behavior of a 2d orb body using Static physics.
type OrbBody2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticSpriteFacet>]

    static member Properties =
        [define Entity.BodyShape (SphereShape { Radius = 0.5f; TransformOpt = None; PropertiesOpt = None })
         define Entity.StaticImage Assets.Default.Ball]

/// Gives an entity the base behavior of a 2d ball body using Dynamic physics.
type BallBody2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticSpriteFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.BodyShape (SphereShape { Radius = 0.5f; TransformOpt = None; PropertiesOpt = None })
         define Entity.StaticImage Assets.Default.Ball]

[<AutoOpen>]
module Character2dDispatcherExtensions =
    type Entity with
        member this.GetCharacter2dTime world : GameTime = this.Get (nameof this.Character2dTime) world
        member this.SetCharacter2dTime (value : GameTime) world = this.Set (nameof this.Character2dTime) value world
        member this.Character2dTime = lens (nameof this.Character2dTime) this this.GetCharacter2dTime this.SetCharacter2dTime
        member this.GetCharacter2dIdleImage world : Image AssetTag = this.Get (nameof this.Character2dIdleImage) world
        member this.SetCharacter2dIdleImage (value : Image AssetTag) world = this.Set (nameof this.Character2dIdleImage) value world
        member this.Character2dIdleImage = lens (nameof this.Character2dIdleImage) this this.GetCharacter2dIdleImage this.SetCharacter2dIdleImage
        member this.GetCharacter2dJumpImage world : Image AssetTag = this.Get (nameof this.Character2dJumpImage) world
        member this.SetCharacter2dJumpImage (value : Image AssetTag) world = this.Set (nameof this.Character2dJumpImage) value world
        member this.Character2dJumpImage = lens (nameof this.Character2dJumpImage) this this.GetCharacter2dJumpImage this.SetCharacter2dJumpImage
        member this.GetCharacter2dWalkSheet world : Image AssetTag = this.Get (nameof this.Character2dWalkSheet) world
        member this.SetCharacter2dWalkSheet (value : Image AssetTag) world = this.Set (nameof this.Character2dWalkSheet) value world
        member this.Character2dWalkSheet = lens (nameof this.Character2dWalkSheet) this this.GetCharacter2dWalkSheet this.SetCharacter2dWalkSheet
        member this.GetCharacter2dFacingLeft world : bool = this.Get (nameof this.Character2dFacingLeft) world
        member this.SetCharacter2dFacingLeft (value : bool) world = this.Set (nameof this.Character2dFacingLeft) value world
        member this.Character2dFacingLeft = lens (nameof this.Character2dFacingLeft) this this.GetCharacter2dFacingLeft this.SetCharacter2dFacingLeft

        /// Get the time that passes on the character each frame (scaled or unscaled per TimeScaled).
        member this.GetCharacter2dDelta (world : World) =
            if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta

/// Gives an entity the base behavior of 2d physics-driven character in a platformer.
type Character2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static let computeWalkCelInset time delay (celSize : Vector2) (celRun : int) =
        let compressedTime =
            match (time, delay) with
            | (TickTime time, TickTime delay) -> time / delay
            | (UpdateTime time, UpdateTime delay) -> time / delay
            | (_, _) -> failwith "Cannot operate on incompatible GameTime values."
        let frame = compressedTime % int64 celRun
        let i = single (frame % 3L)
        let j = single (frame / 3L)
        let offset = v2 (i * celSize.X) (j * celSize.Y) 
        box2 offset celSize

    static member Facets =
        [typeof<RigidBodyFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.PipelineName Constants.Render.PipelineNameDefault
         define Entity.CelSize (v2 28.0f 28.0f)
         define Entity.CelRun 8
         define Entity.AnimationDelay (GameTime.ofSeconds (1.0 / 15.0))
         define Entity.BodyType Dynamic
         define Entity.AngularFactor v3Zero
         define Entity.SleepingAllowed true
         define Entity.Gravity (GravityScale 3.0f)
         define Entity.BodyShape (CapsuleShape { Height = 0.5f; Radius = 0.25f; TransformOpt = None; PropertiesOpt = None })
         define Entity.Character2dTime GameTime.zero
         define Entity.Character2dIdleImage Assets.Default.Character2dIdle
         define Entity.Character2dJumpImage Assets.Default.Character2dJump
         define Entity.Character2dWalkSheet Assets.Default.Character2dWalk
         define Entity.Character2dFacingLeft false]

    override this.PreUpdate (entity, world) =
        entity.SetCharacter2dTime (entity.GetCharacter2dTime world + entity.GetCharacter2dDelta world) world

    override this.Update (entity, world) =

        // we have to use a bit of hackery to remember whether the character is facing left or
        // right when there is no velocity
        let facingLeft = entity.GetCharacter2dFacingLeft world
        let velocity = World.getBodyLinearVelocity (entity.GetBodyId world) world
        if facingLeft && velocity.X > 1.0f then entity.SetCharacter2dFacingLeft false world
        elif not facingLeft && velocity.X < -1.0f then entity.SetCharacter2dFacingLeft true world

    override this.Render (_, entity, world) =
        let bodyId = entity.GetBodyId world
        let facingLeft = entity.GetCharacter2dFacingLeft world
        let velocity = entity.GetLinearVelocity world
        let celSize = entity.GetCelSize world
        let celRun = entity.GetCelRun world
        let animationDelay = entity.GetAnimationDelay world
        let mutable transform = entity.GetTransform world
        let struct (insetOpt, image) =
            if not (World.getBodyGrounded bodyId world) then
                let image = entity.GetCharacter2dJumpImage world
                struct (ValueNone, image)
            elif velocity.X < 5.0f && velocity.X > -5.0f then
                let image = entity.GetCharacter2dIdleImage world
                struct (ValueNone, image)
            else
                let image = entity.GetCharacter2dWalkSheet world
                struct (ValueSome (computeWalkCelInset (entity.GetCharacter2dTime world) animationDelay celSize celRun), image)
        let userDefinedSettings = entity.GetUserDefinedSettings world
        World.enqueueLayeredOperation2d
            { Elevation = transform.Elevation
              Horizon = transform.Horizon
              AssetTag = image
              RenderOperation2d =
                RenderSprite
                    { Transform = transform
                      InsetOpt = insetOpt
                      ClipOpt = ValueNone
                      Image = image
                      UserDefinedImages = UserDefinedImages.defaultImages
                      PipelineName = entity.GetPipelineName world
                      Color = Color.One
                      Blend = Transparent
                      Emission = Color.Zero
                      Flip = if facingLeft then Horizontal else Unflipped
                      UserDefinedSettings = userDefinedSettings }}
            world

/// Gives an entity the base behavior of a physics-driven 2d joint.
type BodyJoint2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<BodyJointFacet>]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.BodyJoint2dSizeDefault v3Zero

[<AutoOpen>]
module FluidEmitterDispatcherExtensions =
    type Entity with
        member this.GetFluidParticleRenders world : Map<string, SpriteDescriptor> = this.Get (nameof Entity.FluidParticleRenders) world
        member this.SetFluidParticleRenders (value : Map<string, SpriteDescriptor>) world = this.Set (nameof Entity.FluidParticleRenders) value world
        member this.FluidParticleRenders = lens (nameof Entity.FluidParticleRenders) this this.GetFluidParticleRenders this.SetFluidParticleRenders

/// Gives an entity the base behavior of fluid emission.
type FluidEmitter2dDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<FluidEmitter2dFacet>]

    static member Properties =
        let fluidSize = v3 31.0f 31.0f 0.0f // NOTE: these have to be hard-coded since Metadata isn't necessarily available here.
        let smokeSize = v3 96.0f 96.0f 0.0f // NOTE: these have to be hard-coded since Metadata isn't necessarily available here.
        let particleRender =
            { Transform = Transform.makeEmpty ()
              InsetOpt = ValueNone
              ClipOpt = ValueNone
              Image = Assets.Default.Image
              UserDefinedImages = UserDefinedImages.defaultImages
              PipelineName = Constants.Render.PipelineNameDefault
              Color = colorOne
              Blend = Transparent
              Emission = colorZero
              Flip = Unflipped
              UserDefinedSettings = UserDefinedSettings.defaultSettings }
        [define Entity.FluidParticleRenders
            (Map.ofList
                [("Water", { particleRender with Transform = Transform.makeIntuitive false v3Zero v3One v3Zero fluidSize v3Zero -0.03f; Image = Assets.Default.Fluid; Color = colorPacked 0x0094FFFFu })
                 ("Sand", { particleRender with Transform = Transform.makeIntuitive false v3Zero v3One v3Zero fluidSize v3Zero -0.01f; Image = Assets.Default.Fluid; Color = Color.Yellow })
                 ("Smoke", { particleRender with Transform = Transform.makeIntuitive false v3Zero v3One v3Zero smokeSize v3Zero 0.0f; Image = Assets.Default.Gas; Color = colorOne })
                 ("Oil", { particleRender with Transform = Transform.makeIntuitive false v3Zero v3One v3Zero fluidSize v3Zero -0.02f; Image = Assets.Default.Fluid; Color = Color.color 0.36862746f 0.22352941f 0.039215688f 1.0f })])]

    override this.Render (_, emitter, world) =
        let mutable transform = emitter.GetTransform world
        let renders = emitter.GetFluidParticleRenders world
        for particle in emitter.GetFluidParticles world do
            let mutable render = Unchecked.defaultof<_>
            if not (Map.tryGetValue (particle.FluidParticleConfig, renders, &render)) then render <- renders["Water"]
            let mutable transform = Transform.makeIntuitive false (render.Transform.Position + particle.FluidParticlePosition) (render.Transform.Scale * transform.Scale) (render.Transform.Offset + transform.Offset) render.Transform.Size (render.Transform.Angles + transform.Angles) (render.Transform.Elevation + transform.Elevation)
            World.enqueueRenderMessage2d (LayeredOperation2d { Elevation = transform.Elevation; Horizon = transform.Horizon; AssetTag = render.Image; RenderOperation2d = RenderSprite { render with Transform = transform } }) world

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of an asset-defined tile map.
type TileMapDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<TileMapFacet>]

/// Gives an entity the base behavior of a user-defined tile map.
type TmxMapDispatcher () =
    inherit Entity2dDispatcher (true)

    static member Facets =
        [typeof<TmxMapFacet>]

/// Gives an entity the base behavior of sky box.
type SkyBoxDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<SkyBoxFacet>]

/// Gives an entity the base behavior of a physically-based atmosphere.
type AtmosphereDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<AtmosphereFacet>]

/// Gives an entity the base behavior of weather.
type WeatherDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<WeatherFacet>]

[<AutoOpen>]
module Lighting3dConfigDispatcherExtensions =
    type Entity with
        member this.GetLighting3dConfig world : Lighting3dConfig = this.Get (nameof this.Lighting3dConfig) world
        member this.SetLighting3dConfig (value : Lighting3dConfig) world = this.Set (nameof this.Lighting3dConfig) value world
        member this.Lighting3dConfig = lens (nameof this.Lighting3dConfig) this this.GetLighting3dConfig this.SetLighting3dConfig

/// Gives an entity the base behavior of a 3d lighting configuration.
type Lighting3dConfigDispatcher () =
    inherit Entity3dDispatcher (false)

    // rerender vista shadows when their exponent changes since it's baked into them when they render
    static let handleLighting3dConfigChange (evt : Event<ChangeData, Entity>) world =
        let config = evt.Data.Value :?> Lighting3dConfig
        let configPrevious = evt.Data.Previous :?> Lighting3dConfig
        if config.LightShadowExponents.W <> configPrevious.LightShadowExponents.W then
            for light in World.getLights3dInView world do
                if (light.GetLightType world).IsCascadedLight then
                    light.SetVistaShadowsStale true world
        Cascade
    
    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.Lighting3dConfig Lighting3dConfig.defaultConfig]

    override this.Register (entity, world) =
        World.monitor (nameof handleLighting3dConfigChange) entity.Lighting3dConfig.ChangeEvent entity world

    override this.Render (_, entity, world) =
        let config = entity.GetLighting3dConfig world
        World.enqueueRenderMessage3d (ConfigureLighting3d config) world

        // request the obstruction map while distance fog is obstructed so that it gathers only in air open to the sky
        if config.DistanceFogEnabled && config.DistanceFogObstructing then
            World.requestObstructionRender Constants.Render.ObstructionSpan Constants.Render.ObstructionHeight world

[<AutoOpen>]
module EnvironmentDispatcherExtensions =
    type Entity with
        member this.GetDayLengthOpt world : GameTime option = this.Get (nameof this.DayLengthOpt) world
        member this.SetDayLengthOpt (value : GameTime option) world = this.Set (nameof this.DayLengthOpt) value world
        member this.DayLengthOpt = lens (nameof this.DayLengthOpt) this this.GetDayLengthOpt this.SetDayLengthOpt
        member this.GetSkyBrightness world : single = this.Get (nameof this.SkyBrightness) world
        member this.SetSkyBrightness (value : single) world = this.Set (nameof this.SkyBrightness) value world
        member this.SkyBrightness = lens (nameof this.SkyBrightness) this this.GetSkyBrightness this.SetSkyBrightness
        member this.GetStarBrightness world : single = this.Get (nameof this.StarBrightness) world
        member this.SetStarBrightness (value : single) world = this.Set (nameof this.StarBrightness) value world
        member this.StarBrightness = lens (nameof this.StarBrightness) this this.GetStarBrightness this.SetStarBrightness
        member this.GetStarDensity world : single = this.Get (nameof this.StarDensity) world
        member this.SetStarDensity (value : single) world = this.Set (nameof this.StarDensity) value world
        member this.StarDensity = lens (nameof this.StarDensity) this this.GetStarDensity this.SetStarDensity
        member this.GetWeatherState world : WeatherState = this.Get (nameof this.WeatherState) world
        member this.SetWeatherState (value : WeatherState) world = this.Set (nameof this.WeatherState) value world
        member this.WeatherState = lens (nameof this.WeatherState) this this.GetWeatherState this.SetWeatherState
        member this.GetWeatherTarget world : WeatherState = this.Get (nameof this.WeatherTarget) world
        member this.SetWeatherTarget (value : WeatherState) world = this.Set (nameof this.WeatherTarget) value world
        member this.WeatherTarget = lens (nameof this.WeatherTarget) this this.GetWeatherTarget this.SetWeatherTarget
        member this.GetWeatherTransitionTime world : GameTime = this.Get (nameof this.WeatherTransitionTime) world
        member this.SetWeatherTransitionTime (value : GameTime) world = this.Set (nameof this.WeatherTransitionTime) value world
        member this.WeatherTransitionTime = lens (nameof this.WeatherTransitionTime) this this.GetWeatherTransitionTime this.SetWeatherTransitionTime
        member this.GetWeatherTransitionLifeTimeOpt world : GameTime = this.Get (nameof this.WeatherTransitionLifeTimeOpt) world
        member this.SetWeatherTransitionLifeTimeOpt (value : GameTime) world = this.Set (nameof this.WeatherTransitionLifeTimeOpt) value world
        member this.WeatherTransitionLifeTimeOpt = lens (nameof this.WeatherTransitionLifeTimeOpt) this this.GetWeatherTransitionLifeTimeOpt this.SetWeatherTransitionLifeTimeOpt
        member this.GetWeatherTransitionSource world : WeatherState = this.Get (nameof this.WeatherTransitionSource) world
        member this.SetWeatherTransitionSource (value : WeatherState) world = this.Set (nameof this.WeatherTransitionSource) value world
        member this.WeatherTransitionSource = lens (nameof this.WeatherTransitionSource) this this.GetWeatherTransitionSource this.SetWeatherTransitionSource
        member this.GetCloudWindScalar world : single = this.Get (nameof this.CloudWindScalar) world
        member this.SetCloudWindScalar (value : single) world = this.Set (nameof this.CloudWindScalar) value world
        member this.CloudWindScalar = lens (nameof this.CloudWindScalar) this this.GetCloudWindScalar this.SetCloudWindScalar
        member this.GetFoggingVarianceOffset world : Vector3 = this.Get (nameof this.FoggingVarianceOffset) world
        member this.SetFoggingVarianceOffset (value : Vector3) world = this.Set (nameof this.FoggingVarianceOffset) value world
        member this.FoggingVarianceOffset = lens (nameof this.FoggingVarianceOffset) this this.GetFoggingVarianceOffset this.SetFoggingVarianceOffset
        member this.GetWeather world : Entity Address = this.Get (nameof this.Weather) world
        member this.SetWeather (value : Entity Address) world = this.Set (nameof this.Weather) value world
        member this.Weather = lens (nameof this.Weather) this this.GetWeather this.SetWeather
        member this.GetAtmosphere world : Entity Address = this.Get (nameof this.Atmosphere) world
        member this.SetAtmosphere (value : Entity Address) world = this.Set (nameof this.Atmosphere) value world
        member this.Atmosphere = lens (nameof this.Atmosphere) this this.GetAtmosphere this.SetAtmosphere
        member this.GetAtmosphereAmbientColor world : Color = this.Get (nameof this.AtmosphereAmbientColor) world
        member this.SetAtmosphereAmbientColor (value : Color) world = this.Set (nameof this.AtmosphereAmbientColor) value world
        member this.AtmosphereAmbientColor = lens (nameof this.AtmosphereAmbientColor) this this.GetAtmosphereAmbientColor this.SetAtmosphereAmbientColor
        member this.GetAtmosphereAmbientBrightness world : single = this.Get (nameof this.AtmosphereAmbientBrightness) world
        member this.SetAtmosphereAmbientBrightness (value : single) world = this.Set (nameof this.AtmosphereAmbientBrightness) value world
        member this.AtmosphereAmbientBrightness = lens (nameof this.AtmosphereAmbientBrightness) this this.GetAtmosphereAmbientBrightness this.SetAtmosphereAmbientBrightness
        member this.GetLighting3dConfigEntity world : Entity Address = this.Get (nameof this.Lighting3dConfigEntity) world
        member this.SetLighting3dConfigEntity (value : Entity Address) world = this.Set (nameof this.Lighting3dConfigEntity) value world
        member this.Lighting3dConfigEntity = lens (nameof this.Lighting3dConfigEntity) this this.GetLighting3dConfigEntity this.SetLighting3dConfigEntity
        member this.GetSkyBox world : Entity Address = this.Get (nameof this.SkyBox) world
        member this.SetSkyBox (value : Entity Address) world = this.Set (nameof this.SkyBox) value world
        member this.SkyBox = lens (nameof this.SkyBox) this this.GetSkyBox this.SetSkyBox
        member this.GetFoliages world : Entity Address list = this.Get (nameof this.Foliages) world
        member this.SetFoliages (value : Entity Address list) world = this.Set (nameof this.Foliages) value world
        member this.Foliages = lens (nameof this.Foliages) this this.GetFoliages this.SetFoliages
        member this.GetWater world : Entity Address = this.Get (nameof this.Water) world
        member this.SetWater (value : Entity Address) world = this.Set (nameof this.Water) value world
        member this.Water = lens (nameof this.Water) this this.GetWater this.SetWater

        /// Begin transitioning from the current weather state to the given one over the given life time, with
        /// GameTime.zero being infinite.
        member this.TransitionWeather (target : WeatherState) (lifeTimeOpt : GameTime) world =
            this.SetWeatherTransitionLifeTimeOpt lifeTimeOpt world
            this.SetWeatherTarget target world

/// Gives an entity the base behavior of an environment that controls a time of day and a weather state. It drives its
/// time of day and the look of its sky, sun, moon, and stars into its atmosphere and sky box, its ground height into
/// its atmosphere and fog, and its ambient lighting and whether its light map is dynamic into its atmosphere,
/// transitions its weather state toward a target state, and drives from its weather state the precipitation, wind,
/// surfaces, and lightning of its weather, the clouds and haze of its atmosphere, its fog, its sky box, the wind of its
/// foliages, and the waves of its water, along with the light that its weather's precipitation scatters and the ceiling
/// that it falls from.
type EnvironmentDispatcher () =
    inherit Entity3dDispatcher (false)

    // compute how far the weather state is through its transition toward the target, zero while its life time is
    // infinite
    static let computeWeatherTransitionProgress (entity : Entity) world =
        let lifeTimeOpt = entity.GetWeatherTransitionLifeTimeOpt world
        if lifeTimeOpt.NotZero
        then min (single (entity.GetWeatherTransitionTime world / lifeTimeOpt)) 1.0f
        else 0.0f

    // attempt to get the environment's weather
    static let tryGetWeather (entity : Entity) world =
        match tryResolve (entity.GetWeather world) entity with
        | Some weather when weather.GetExists world && weather.Has<WeatherFacet> world -> Some weather
        | Some _ | None -> None

    // attempt to get the environment's atmosphere
    static let tryGetAtmosphere (entity : Entity) world =
        match tryResolve (entity.GetAtmosphere world) entity with
        | Some atmosphere when atmosphere.GetExists world && atmosphere.Has<AtmosphereFacet> world -> Some atmosphere
        | Some _ | None -> None

    // attempt to get the environment's lighting configuration entity
    static let tryGetLighting3dConfig (entity : Entity) world =
        match tryResolve (entity.GetLighting3dConfigEntity world) entity with
        | Some lighting3dConfig when
            lighting3dConfig.GetExists world &&
            lighting3dConfig.Is<Lighting3dConfigDispatcher> world ->
            Some lighting3dConfig
        | Some _ | None -> None

    // attempt to get the environment's sky box
    static let tryGetSkyBox (entity : Entity) world =
        match tryResolve (entity.GetSkyBox world) entity with
        | Some skyBox when skyBox.GetExists world && skyBox.Has<SkyBoxFacet> world -> Some skyBox
        | Some _ | None -> None

    // attempt to get the environment's water
    static let tryGetWater (entity : Entity) world =
        match tryResolve (entity.GetWater world) entity with
        | Some water when water.GetExists world && water.Has<WaterFacet> world -> Some water
        | Some _ | None -> None

    // compute the light from the sun and moon of the atmosphere, otherwise of the sky box, that precipitation and fog
    // scatter evenly, otherwise plain light when there's neither to find them by
    static let computeCelestialLight (entity : Entity) world =
        let lightAddressesOpt =
            match tryGetAtmosphere entity world with
            | Some atmosphere -> Some (atmosphere, atmosphere.GetSun world, atmosphere.GetMoon world)
            | None ->
                match tryGetSkyBox entity world with
                | Some skyBox -> Some (skyBox, skyBox.GetSun world, skyBox.GetMoon world)
                | None -> None
        match lightAddressesOpt with
        | Some (relative, sunAddress, moonAddress) ->
            let computeLight (lightAddress : Entity Address) =
                match tryResolve lightAddress relative with
                | Some light when light.GetExists world -> (light.GetColor world).V3 * light.GetBrightness world
                | Some _ | None -> v3Zero
            let sun = computeLight sunAddress
            let moon = computeLight moonAddress
            (sun + moon) * Constants.Environment.WeatherLightScalar + v3Dup Constants.Environment.WeatherLightMin
        | None -> v3One

    // compute the light that distance fog scatters, as the weather's precipitation scatters it when there's a weather,
    // flashes of lightning included, otherwise as the sun and moon light it
    static let computeFogLight (entity : Entity) world =
        match tryGetWeather entity world with
        | Some weather -> WeatherFacet.computeLight weather world
        | None -> computeCelestialLight entity world

    // compute the given lighting configuration with the weather state's distance fog and the volumetric fog that lights
    // scatter through, lighting the distance fog with the state's fog color as its albedo
    // compute how fast fog's variance drifts - with the wind while it evolves by rising through its noise
    static let computeFoggingVarianceVelocity (state : WeatherState) =
        -(v3 state.WindVelocity.X state.FoggingVarianceEvolution state.WindVelocity.Y)

    static let computeLighting3dConfig (entity : Entity) (config : Lighting3dConfig) world =
        let state = entity.GetWeatherState world
        let albedo = state.DistanceFogColor
        let light = computeFogLight entity world
        let fogOffset = entity.GetFoggingVarianceOffset world
        let fogScale = state.FoggingVarianceScale
        let fogOffset =
            if fogScale > 0.0f
            then v3 (Math.WrapF (fogOffset.X, fogScale)) (Math.WrapF (fogOffset.Y, fogScale)) (Math.WrapF (fogOffset.Z, fogScale))
            else fogOffset
        { config with
            FoggingVariance = state.FoggingVariance
            FoggingVarianceScale = state.FoggingVarianceScale
            FoggingVarianceOffset = fogOffset
            FoggingBaseHeight = entity.GetGroundHeight world
            FoggingThickness = state.FoggingThickness
            DistanceFogEnabled = state.DistanceFogColor.A > 0.0f
            DistanceFogType = state.DistanceFogType
            DistanceFogStart = state.DistanceFogStart
            DistanceFogFinish = state.DistanceFogFinish
            DistanceFogDensity = state.DistanceFogDensity
            DistanceFogColor = Color (albedo.R * light.X, albedo.G * light.Y, albedo.B * light.Z, albedo.A)
            SsvfEnabled = state.SsvfIntensity > 0.0f
            SsvfIntensity = state.SsvfIntensity }

    // attempt to compute the heights between which precipitation fades out as it rises into the base of the
    // clouds of the atmosphere
    static let tryComputePrecipitationCeiling (entity : Entity) world =
        match tryGetAtmosphere entity world with
        | Some atmosphere ->
            let properties = atmosphere.GetAtmosphereProperties world
            if properties.CloudsEnabled then
                let toSceneHeight altitude = altitude - properties.GroundAltitude + atmosphere.GetGroundHeight world
                let thickness = max (properties.CloudAltitudeTop - properties.CloudAltitudeBottom) 10.0f
                let bottom = properties.CloudAltitudeBottom
                Some (v2 (toSceneHeight bottom) (toSceneHeight (bottom + thickness * Constants.Environment.PrecipitationCeilingPortion)))
            else None
        | None -> None

    // drive the environment's time of day, the color and brightness of its sun, and the brightness of its moon into
    // its atmosphere and sky box, along with the brightness of its sky, the brightness and density of its stars, the
    // ground height, the ambient lighting, and whether the light map is dynamic into its atmosphere, and its night
    // brightness into its sky box, which keep their own for when they stand alone
    static let driveTimeOfDay (entity : Entity) world =
        let timeOfDay = entity.GetTimeOfDay world
        let dayOfYear = entity.GetDayOfYear world
        let latitude = entity.GetLatitude world
        let northYaw = entity.GetNorthYaw world
        let moonPhase = entity.GetMoonPhase world
        let sunColor = entity.GetSunColor world
        let sunBrightness = entity.GetSunBrightness world
        let moonBrightness = entity.GetMoonBrightness world
        match tryGetAtmosphere entity world with
        | Some atmosphere ->
            atmosphere.SetTimeOfDay timeOfDay world
            atmosphere.SetDayOfYear dayOfYear world
            atmosphere.SetLatitude latitude world
            atmosphere.SetNorthYaw northYaw world
            atmosphere.SetMoonPhase moonPhase world
            atmosphere.SetSunColor sunColor world
            atmosphere.SetSunBrightness sunBrightness world
            atmosphere.SetMoonBrightness moonBrightness world
            let skyBrightness = entity.GetSkyBrightness world
            let starBrightness = entity.GetStarBrightness world
            let starDensity = entity.GetStarDensity world
            let properties = atmosphere.GetAtmosphereProperties world
            if  properties.SkyBrightness <> skyBrightness ||
                properties.StarBrightness <> starBrightness ||
                properties.StarDensity <> starDensity then
                let properties =
                    { properties with
                        SkyBrightness = skyBrightness
                        StarBrightness = starBrightness
                        StarDensity = starDensity }
                atmosphere.SetAtmosphereProperties properties world
            atmosphere.SetGroundHeight (entity.GetGroundHeight world) world
            atmosphere.SetAmbientColor (entity.GetAtmosphereAmbientColor world) world
            atmosphere.SetAmbientBrightness (entity.GetAtmosphereAmbientBrightness world) world
            atmosphere.SetLightMapDynamic (entity.GetLightMapDynamic world) world
        | None -> ()
        match tryGetSkyBox entity world with
        | Some skyBox ->
            skyBox.SetTimeOfDay timeOfDay world
            skyBox.SetDayOfYear dayOfYear world
            skyBox.SetLatitude latitude world
            skyBox.SetNorthYaw northYaw world
            skyBox.SetMoonPhase moonPhase world
            skyBox.SetSunColor sunColor world
            skyBox.SetSunBrightness sunBrightness world
            skyBox.SetMoonBrightness moonBrightness world
            skyBox.SetNightBrightness (entity.GetNightBrightness world) world
        | None -> ()

    // drive from the weather state the clouds and haze of the atmosphere, then the weather's precipitation, wind,
    // surfaces, and lightning along with the light that its precipitation scatters and the ceiling that it falls from,
    // then the fog, sky box, foliages, and water
    static let driveWeather (entity : Entity) world =

        let state = entity.GetWeatherState world

        // drive atmosphere before weather since precipitation falls from the altitude of its clouds
        let wind = state.WindVelocity
        match tryGetAtmosphere entity world with
        | Some atmosphere ->
            let cloudWind = wind * entity.GetCloudWindScalar world
            atmosphere.SetCloudCoverage state.CloudCoverage world
            atmosphere.SetCloudVelocity (v3 cloudWind.X state.CloudEvolution cloudWind.Y) world
            let properties = atmosphere.GetAtmosphereProperties world
            if  properties.AerialPerspectiveDistanceScalar <> state.AerialPerspectiveDistanceScalar ||
                properties.CloudAltitudeBottom <> state.CloudAltitudeBottom ||
                properties.CloudAltitudeTop <> state.CloudAltitudeTop ||
                properties.CloudDensity <> state.CloudDensity ||
                properties.CloudDiffusion <> state.CloudDiffusion then
                let properties =
                    { properties with
                        AerialPerspectiveDistanceScalar = state.AerialPerspectiveDistanceScalar
                        CloudAltitudeBottom = state.CloudAltitudeBottom
                        CloudAltitudeTop = state.CloudAltitudeTop
                        CloudDensity = state.CloudDensity
                        CloudDiffusion = state.CloudDiffusion }
                atmosphere.SetAtmosphereProperties properties world
        | None -> ()

        // drive weather
        match tryGetWeather entity world with
        | Some weather ->
            let celestialLight = computeCelestialLight entity world
            weather.SetWindVelocity state.WindVelocity world
            weather.SetRain state.Rain world
            weather.SetRainWidth state.RainWidth world
            weather.SetSnow state.Snow world
            weather.SetSnowSize state.SnowSize world
            weather.SetCelestialLight (Color (celestialLight.X, celestialLight.Y, celestialLight.Z, 1.0f)) world
            weather.SetPrecipitationCeilingOpt (tryComputePrecipitationCeiling entity world) world
            weather.SetWetness state.Wetness world
            weather.SetSnowCover state.SnowCover world
            weather.SetLightningFrequency state.LightningFrequency world
            weather.SetLightningBrightness state.LightningBrightness world
            weather.SetLightningDistance state.LightningDistance world
        | None -> ()

        // drive the fog of the lighting configuration entity, if any, otherwise leaving rendering to configure lighting
        match tryGetLighting3dConfig entity world with
        | Some lighting3dConfig ->
            let config = computeLighting3dConfig entity (lighting3dConfig.GetLighting3dConfig world) world
            lighting3dConfig.SetLighting3dConfig config world
        | None -> ()

        // drive sky box
        match tryGetSkyBox entity world with
        | Some skyBox ->
            skyBox.SetAmbientColor state.SkyBoxAmbientColor world
            skyBox.SetAmbientBrightness state.SkyBoxAmbientBrightness world
            skyBox.SetColor state.SkyBoxColor world
            skyBox.SetBrightness state.SkyBoxBrightness world
        | None -> ()

        // drive foliages
        let windSpeed = wind.Magnitude
        for foliageAddress in entity.GetFoliages world do
            match tryResolve foliageAddress entity with
            | Some foliage when foliage.GetExists world && foliage.Has<FoliageFacet> world ->
                let windDirection = if windSpeed > 0.0f then wind / windSpeed else foliage.GetWindDirection world
                foliage.SetWindDirection windDirection world
                foliage.SetWindSpeed windSpeed world
                foliage.SetWindStrength state.WindStrength world
            | Some _ | None -> ()

        // drive water
        match tryGetWater entity world with
        | Some water ->
            if windSpeed > 0.0f then water.SetWaveDirection (wind / windSpeed) world
            water.SetWaveHeight state.WaveHeight world
            water.SetWaveChoppiness state.WaveChoppiness world
            let shorePeriod =
                if computeWeatherTransitionProgress entity world < 0.5f
                then (entity.GetWeatherTransitionSource world).ShorePeriod
                else (entity.GetWeatherTarget world).ShorePeriod
            water.SetShorePeriod shorePeriod world
        | None -> ()

    static let beginWeatherTransition (entity : Entity) world =
        entity.SetWeatherTransitionSource (entity.GetWeatherState world) world
        entity.SetWeatherTransitionTime GameTime.zero world

    static let handleWeatherTransitionChange (evt : Event<ChangeData, Entity>) world =
        beginWeatherTransition evt.Subscriber world
        Cascade

    static let handleTimeOfDayDriveChange (evt : Event<ChangeData, Entity>) (world : World) =
        if world.TimeHalted then driveTimeOfDay evt.Subscriber world // else driven by update
        Cascade

    static let handleWeatherDriveChange (evt : Event<ChangeData, Entity>) (world : World) =
        if world.TimeHalted then driveWeather evt.Subscriber world // else driven by update
        Cascade

    static member Properties =
        [define Entity.Presence Omnipresent
         define Entity.TimeOfDay 10.0f // in hours, from 0 to 24
         define Entity.DayOfYear 172.0f // in days, from 0 to 365, 172 being the northern summer solstice
         define Entity.Latitude 0.61086524f // from -pi/2 to pi/2
         define Entity.NorthYaw 0.0f // from -Z
         define Entity.MoonPhase 0.5f // from 0 to 1, with 0 being a new moon and 0.5 being a full moon
         define Entity.DayLengthOpt None // per day, with none halting time of day
         define Entity.SkyBrightness Constants.Environment.SkyBrightnessDefault
         define Entity.SunColor Color.White
         define Entity.SunBrightness Constants.Environment.SunBrightnessDefault
         define Entity.MoonBrightness Constants.Environment.MoonBrightnessDefault
         define Entity.StarBrightness Constants.Environment.StarBrightnessDefault
         define Entity.StarDensity Constants.Environment.StarDensityDefault
         define Entity.NightBrightness Constants.Environment.NightBrightnessDefault
         define Entity.GroundHeight 0.0f // the ground's scene height for fog, sky, and clouds
         define Entity.WeatherState WeatherState.cloudy
         define Entity.WeatherTarget WeatherState.cloudy
         nonPersistent Entity.WeatherTransitionTime GameTime.zero // time spent transitioning toward the weather target
         define Entity.WeatherTransitionLifeTimeOpt (GameTime.ofSeconds 10.0) // with GameTime.zero being infinite
         nonPersistent Entity.WeatherTransitionSource WeatherState.cloudy
         define Entity.CloudWindScalar 2.0f // how much faster clouds drift than the wind near the ground
         define Entity.FoggingVarianceOffset v3Zero // how far fog's variance has drifted along each axis
         define Entity.Weather (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Weather"|])
         define Entity.Atmosphere (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Atmosphere"|])
         define Entity.AtmosphereAmbientColor Color.White // tints the atmosphere's light map where no probe applies
         define Entity.AtmosphereAmbientBrightness 0.5f // scales the atmosphere's light map where no probe applies
         define Entity.LightMapDynamic false // whether the atmosphere's light map is dynamic
         define Entity.Lighting3dConfigEntity (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Lighting3dConfig"|])
         define Entity.SkyBox (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "SkyBox"|])
         define Entity.Foliages ([] : Entity Address list)
         define Entity.Water (Address.makeFromArray<Entity> [|Constants.Address.ParentName; "Water"|])]

    override this.Register (entity, world) =

        // begin transitioning toward the weather target whenever it changes
        World.monitor (nameof handleWeatherTransitionChange) entity.WeatherTarget.ChangeEvent entity world

        // while time is halted for editing, push property changes to what they drive right away since no update will;
        // otherwise leave it to update, which drives every frame anyway
        World.monitor (nameof handleTimeOfDayDriveChange) entity.TimeOfDay.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.DayOfYear.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.Latitude.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.NorthYaw.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.MoonPhase.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.SkyBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.SunColor.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.SunBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.MoonBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.StarBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.StarDensity.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.NightBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.GroundHeight.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.Atmosphere.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.AtmosphereAmbientColor.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.AtmosphereAmbientBrightness.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.LightMapDynamic.ChangeEvent entity world
        World.monitor (nameof handleTimeOfDayDriveChange) entity.SkyBox.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.GroundHeight.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.WeatherState.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.CloudWindScalar.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.Weather.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.Atmosphere.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.Lighting3dConfigEntity.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.SkyBox.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.Foliages.ChangeEvent entity world
        World.monitor (nameof handleWeatherDriveChange) entity.Water.ChangeEvent entity world

        // begin transitioning and drive once the frame's entities have registered since what this controls and drives
        // may register after this entity, starting the weather's accumulations at the state's rather than accumulating
        // from nothing
        World.defer (fun world ->
            if entity.GetExists world then
                beginWeatherTransition entity world
                driveTimeOfDay entity world
                driveWeather entity world
                match tryGetWeather entity world with
                | Some weather -> WeatherFacet.settleAccumulations weather world
                | None -> ())
            entity world

    override this.PreUpdate (entity, world) =

        // advance time of day along with the day of the year and the phase of the moon
        let gameDelta = if entity.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta
        match entity.GetDayLengthOpt world with
        | Some dayLength when dayLength > GameTime.zero ->
            let (timeOfDay, dayOfYear, moonPhase) =
                Celestial.advance
                    (entity.GetTimeOfDay world) (entity.GetDayOfYear world) (entity.GetMoonPhase world)
                    gameDelta.SecondsF dayLength.SecondsF
            entity.SetTimeOfDay timeOfDay world
            entity.SetDayOfYear dayOfYear world
            entity.SetMoonPhase moonPhase world
        | Some _ | None -> ()

        // drift fog's variance with the wind while it evolves
        let foggingVarianceVelocity = computeFoggingVarianceVelocity (entity.GetWeatherState world)
        entity.SetFoggingVarianceOffset (entity.GetFoggingVarianceOffset world + foggingVarianceVelocity * gameDelta.SecondsF) world

        // advance the weather state's transition time
        entity.SetWeatherTransitionTime (entity.GetWeatherTransitionTime world + gameDelta) world

    override this.Update (entity, world) =

        // drive time of day
        driveTimeOfDay entity world

        // transition the weather state toward the target
        let state = entity.GetWeatherState world
        let target = entity.GetWeatherTarget world
        if state <> target then
            let progress = computeWeatherTransitionProgress entity world
            let state = if progress < 1.0f then WeatherState.lerp (entity.GetWeatherTransitionSource world) target progress else target
            entity.SetWeatherState state world

        // drive what the weather state drives every frame since the light that the weather's precipitation and fog
        // scatter changes with the time of day
        driveWeather entity world

    override this.Render (renderPass, entity, world) =

        // configure lighting directly with the weather state's fog over the default configuration when there's no
        // lighting configuration entity to drive
        match renderPass with
        | NormalPass ->
            match tryGetLighting3dConfig entity world with
            | None ->
                let config = computeLighting3dConfig entity Lighting3dConfig.defaultConfig world
                World.enqueueRenderMessage3d (ConfigureLighting3d config) world
            | Some _ -> ()
        | _ -> ()

    override this.Edit (op, entity, world) =
        match op with
        | AppendProperties append ->

            // apply a preset as the target
            if ImGui.BeginCombo (ImGui.LabelLeft "Apply Weather Preset", "Select...", ImGuiComboFlags.HeightRegular) then
                for (presetName, preset) in WeatherState.presets do
                    if ImGui.Selectable presetName then
                        append.EditContext.Snapshot (ChangeProperty (None, nameof Entity.WeatherTarget)) world
                        entity.SetWeatherTarget preset world
                ImGui.EndCombo ()

            // drive the time of day at once, then sync the weather's state to the target, which skips the rest of the
            // transition, and drive what the state drives, all at once since time may be halted while editing
            if ImGui.Button "Sync Environment" then
                append.EditContext.Snapshot (ChangeProperty (None, nameof Entity.WeatherState)) world
                driveTimeOfDay entity world
                let target = entity.GetWeatherTarget world
                entity.SetWeatherState target world
                driveWeather entity world
                match tryGetWeather entity world with
                | Some weather -> WeatherFacet.settleAccumulations weather world
                | None -> ()

        | _ -> ()

/// Gives an entity the base behavior of a light probe.
type LightProbeDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<LightProbeFacet>]

    static member Properties =
        [define Entity.CastShadow false]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 0.25f) v3Zero

/// Gives an entity the base behavior of a 3d light.
type Light3dDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<Light3dFacet>]

    static member Properties =
        [define Entity.CastShadow false]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important (v3Dup 0.25f) v3Zero

/// Gives an entity the base behavior of a static billboard.
type StaticBillboardDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<StaticBillboardFacet>]

/// Gives an entity the base behavior of a static decal.
type StaticDecalDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Properties =
        [define Entity.CastShadow false
         define Entity.ShadowObstructs false]

    static member Facets =
        [typeof<StaticDecalFacet>]

/// Gives an entity the base behavior of an animated decal.
type AnimatedDecalDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Properties =
        [define Entity.CastShadow false
         define Entity.ShadowObstructs false]

    static member Facets =
        [typeof<AnimatedDecalFacet>]

/// Gives an entity the base behavior of an animated billboard.
type AnimatedBillboardDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Properties =
        [define Entity.ShadowObstructs false]

    static member Facets =
        [typeof<AnimatedBillboardFacet>]

/// Gives an entity the base behavior of a static model.
type StaticModelDispatcher () =
    inherit Entity3dDispatcher (false)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let staticModelPrevious = evt.Data.Previous :?> StaticModel AssetTag
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata -> (staticModelMetadata.Bounds.Size, staticModelMetadata.Bounds.Center)
            | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static member Facets =
        [typeof<StaticModelFacet>]

    override this.Register (entity, world) =
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world

/// Gives an entity the base behavior of an animated model.
type AnimatedModelDispatcher () =
    inherit Entity3dDispatcher (false)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let animatedModelPrevious = evt.Data.Previous :?> AnimatedModel AssetTag
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetAnimatedModelMetadata animatedModelPrevious with
            | ValueSome animatedModelMetadata -> (animatedModelMetadata.Bounds.Size, animatedModelMetadata.Bounds.Center)
            | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static member Properties =
        [define Entity.ShadowObstructs false]

    static member Facets =
        [typeof<AnimatedModelFacet>]

    override this.Register (entity, world) =
        World.monitor (nameof updateBounds) entity.AnimatedModel.ChangeEvent entity world

/// Gives an entity the base behavior of physics-driven sensor model.
type SensorModelDispatcher () =
    inherit Entity3dDispatcher (true)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let staticModelPrevious = evt.Data.Previous :?> StaticModel AssetTag
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata -> (staticModelMetadata.Bounds.Size, staticModelMetadata.Bounds.Center)
            | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static let synchronizeBodyShape (entity : Entity) world =
        let bodyShape = entity.GetBodyShape world
        let staticModel = entity.GetStaticModel world
        match bodyShape with
        | StaticModelShape staticModelShape ->
            if staticModelShape.StaticModel <> staticModel then
                let staticModelShape =
                    { StaticModel = staticModel
                      Profile = staticModelShape.Profile
                      TransformOpt = staticModelShape.TransformOpt
                      PropertiesOpt = staticModelShape.PropertiesOpt }
                entity.SetBodyShape (StaticModelShape staticModelShape) world
        | _ -> ()

    static let updateBodyShape (evt : Event<ChangeData, Entity>) (world : World) =
        synchronizeBodyShape evt.Subscriber world
        Cascade

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>]

    static member Properties =
        [define Entity.Visible false
         define Entity.BodyShape (StaticModelShape { StaticModel = Assets.Default.StaticModel; Profile = Convex; TransformOpt = None; PropertiesOpt = None })
         define Entity.Sensor true
         define Entity.NavShape EmptyNavShape]

    override this.Register (entity, world) =
        match entity.GetBodyShape world with
        | StaticModelShape staticModelShape when staticModelShape.StaticModel = Assets.Default.StaticModel ->
            synchronizeBodyShape entity world // HACK: a default body shape, as from changing dispatchers, takes the model.
        | _ -> ()
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.BodyShape.ChangeEvent entity world

/// Gives an entity the base behavior of physics-driven rigid model.
type RigidModelDispatcher () =
    inherit Entity3dDispatcher (true)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let staticModelPrevious = evt.Data.Previous :?> StaticModel AssetTag
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata -> (staticModelMetadata.Bounds.Size, staticModelMetadata.Bounds.Center)
            | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static let synchronizeBodyShape (entity : Entity) world =
        let bodyShape = entity.GetBodyShape world
        let staticModel = entity.GetStaticModel world
        match bodyShape with
        | StaticModelShape staticModelShape ->
            if staticModelShape.StaticModel <> staticModel then
                let staticModelShape =
                    { StaticModel = staticModel
                      Profile = staticModelShape.Profile
                      TransformOpt = staticModelShape.TransformOpt
                      PropertiesOpt = staticModelShape.PropertiesOpt }
                entity.SetBodyShape (StaticModelShape staticModelShape) world
        | _ -> ()

    static let updateBodyShape (evt : Event<ChangeData, Entity>) (world : World) =
        synchronizeBodyShape evt.Subscriber world
        Cascade

    static let updateNavShape (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        match entity.GetBodyType world with
        | Static -> entity.SetNavShape BoundsNavShape world
        | Kinematic | KinematicCharacter | Dynamic | DynamicCharacter | Vehicle -> entity.SetNavShape EmptyNavShape world
        Cascade

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (StaticModelShape { StaticModel = Assets.Default.StaticModel; Profile = Convex; TransformOpt = None; PropertiesOpt = None })
         define Entity.NavShape ContourNavShape]

    override this.Register (entity, world) =
        match entity.GetBodyShape world with
        | StaticModelShape staticModelShape when staticModelShape.StaticModel = Assets.Default.StaticModel ->
            synchronizeBodyShape entity world // HACK: a default body shape, as from changing dispatchers, takes the model.
        | _ -> ()
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.BodyShape.ChangeEvent entity world
        World.monitor (nameof updateNavShape) entity.BodyType.ChangeEvent entity world

/// Gives an entity the base behavior of an indexed static model.
type StaticModelSurfaceDispatcher () =
    inherit Entity3dDispatcher (false)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let (staticModelPrevious, surfaceIndexPrevious) =
            if evt.Data.Name = nameof Entity.StaticModel
            then (evt.Data.Previous :?> StaticModel AssetTag, entity.GetSurfaceIndex world)
            else (entity.GetStaticModel world, evt.Data.Previous :?> int)
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata when surfaceIndexPrevious > -1 && surfaceIndexPrevious < staticModelMetadata.Surfaces.Length ->
                let bounds = staticModelMetadata.Surfaces[surfaceIndexPrevious].SurfaceBounds
                (bounds.Size, bounds.Center)
            | ValueSome _ | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static member Facets =
        [typeof<StaticModelSurfaceFacet>]

    override this.Register (entity, world) =
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBounds) entity.SurfaceIndex.ChangeEvent entity world

/// Gives an entity the base behavior of an indexed, physics-driven sensor model.
type SensorModelSurfaceDispatcher () =
    inherit Entity3dDispatcher (true)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let (staticModelPrevious, surfaceIndexPrevious) =
            if evt.Data.Name = nameof Entity.StaticModel
            then (evt.Data.Previous :?> StaticModel AssetTag, entity.GetSurfaceIndex world)
            else (entity.GetStaticModel world, evt.Data.Previous :?> int)
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata when surfaceIndexPrevious > -1 && surfaceIndexPrevious < staticModelMetadata.Surfaces.Length ->
                let bounds = staticModelMetadata.Surfaces[surfaceIndexPrevious].SurfaceBounds
                (bounds.Size, bounds.Center)
            | ValueSome _ | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static let synchronizeBodyShape (entity : Entity) world =
        let bodyShape = entity.GetBodyShape world
        let staticModel = entity.GetStaticModel world
        let surfaceIndex = entity.GetSurfaceIndex world
        match bodyShape with
        | StaticModelSurfaceShape staticModelSurfaceShape ->
            if staticModelSurfaceShape.StaticModel <> staticModel || staticModelSurfaceShape.SurfaceIndex <> surfaceIndex then
                let staticModelShape =
                    { StaticModel = staticModel
                      SurfaceIndex = surfaceIndex
                      Profile = staticModelSurfaceShape.Profile
                      TransformOpt = staticModelSurfaceShape.TransformOpt
                      PropertiesOpt = staticModelSurfaceShape.PropertiesOpt }
                entity.SetBodyShape (StaticModelSurfaceShape staticModelShape) world
        | _ -> ()

    static let updateBodyShape (evt : Event<ChangeData, Entity>) (world : World) =
        synchronizeBodyShape evt.Subscriber world
        Cascade

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelSurfaceFacet>]

    static member Properties =
        [define Entity.Visible false
         define Entity.BodyShape (StaticModelSurfaceShape { StaticModel = Assets.Default.StaticModel; SurfaceIndex = 0; Profile = Convex; TransformOpt = None; PropertiesOpt = None })
         define Entity.Sensor true
         define Entity.NavShape EmptyNavShape]

    override this.Register (entity, world) =
        match entity.GetBodyShape world with
        | StaticModelSurfaceShape staticModelSurfaceShape when staticModelSurfaceShape.StaticModel = Assets.Default.StaticModel ->
            synchronizeBodyShape entity world // HACK: a default body shape, as from changing dispatchers, takes the model.
        | _ -> ()
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBounds) entity.SurfaceIndex.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.SurfaceIndex.ChangeEvent entity world

/// Gives an entity the base behavior of an indexed, physics-driven rigid model.
type RigidModelSurfaceDispatcher () =
    inherit Entity3dDispatcher (true)

    static let updateBounds (evt : Event<ChangeData, Entity>) (world : World) =
        let entity = evt.Subscriber : Entity
        let (staticModelPrevious, surfaceIndexPrevious) =
            if evt.Data.Name = nameof Entity.StaticModel
            then (evt.Data.Previous :?> StaticModel AssetTag, entity.GetSurfaceIndex world)
            else (entity.GetStaticModel world, evt.Data.Previous :?> int)
        let (sizePrevious, offsetPrevious) =
            match Metadata.tryGetStaticModelMetadata staticModelPrevious with
            | ValueSome staticModelMetadata when surfaceIndexPrevious > -1 && surfaceIndexPrevious < staticModelMetadata.Surfaces.Length ->
                let bounds = staticModelMetadata.Surfaces[surfaceIndexPrevious].SurfaceBounds
                (bounds.Size, bounds.Center)
            | ValueSome _ | ValueNone -> (Constants.Engine.Entity3dSizeDefault, v3Zero)
        let size = entity.GetSize world
        let offset = entity.GetOffset world
        let boundsPrevious = size = sizePrevious && offset = offsetPrevious // NOTE: bounds that still fit the previous model weren't set by hand.
        let boundsDefault = size = Constants.Engine.Entity3dSizeDefault && offset = v3Zero
        if boundsPrevious || boundsDefault then entity.AutoBounds world
        Cascade

    static let synchronizeBodyShape (entity : Entity) world =
        let bodyShape = entity.GetBodyShape world
        let staticModel = entity.GetStaticModel world
        let surfaceIndex = entity.GetSurfaceIndex world
        match bodyShape with
        | StaticModelSurfaceShape staticModelSurfaceShape ->
            if staticModelSurfaceShape.StaticModel <> staticModel || staticModelSurfaceShape.SurfaceIndex <> surfaceIndex then
                let staticModelShape =
                    { StaticModel = staticModel
                      SurfaceIndex = surfaceIndex
                      Profile = staticModelSurfaceShape.Profile
                      TransformOpt = staticModelSurfaceShape.TransformOpt
                      PropertiesOpt = staticModelSurfaceShape.PropertiesOpt }
                entity.SetBodyShape (StaticModelSurfaceShape staticModelShape) world
        | _ -> ()

    static let updateBodyShape (evt : Event<ChangeData, Entity>) (world : World) =
        synchronizeBodyShape evt.Subscriber world
        Cascade

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelSurfaceFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (StaticModelSurfaceShape { StaticModel = Assets.Default.StaticModel; SurfaceIndex = 0; Profile = Convex; TransformOpt = None; PropertiesOpt = None })
         define Entity.NavShape ContourNavShape]

    override this.Register (entity, world) =
        match entity.GetBodyShape world with
        | StaticModelSurfaceShape staticModelSurfaceShape when staticModelSurfaceShape.StaticModel = Assets.Default.StaticModel ->
            synchronizeBodyShape entity world // HACK: a default body shape, as from changing dispatchers, takes the model.
        | _ -> ()
        World.monitor (nameof updateBounds) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBounds) entity.SurfaceIndex.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.StaticModel.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.SurfaceIndex.ChangeEvent entity world
        World.monitor (nameof updateBodyShape) entity.BodyShape.ChangeEvent entity world

/// Gives an entity the base behavior of basic static billboard emitter.
type BasicStaticBillboardEmitterDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<BasicStaticBillboardEmitterFacet>]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of a 3d effect.
type Effect3dDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Facets =
        [typeof<EffectFacet>]

    static member Properties =
        [define Entity.EffectDescriptor (scvalue "[[EffectName Effect] [LifeTimeOpt None] [Definitions []] [Content [Contents [Shift 0] [[Billboard [[AlbedoOpt [Some [Default Albedo]]]] [] [] Nil]]]]]")]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of a 3d block body using Static physics.
type BlockBody3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.StaticModel Assets.Default.BoxModel]

/// Gives an entity the base behavior of a 3d box body using Dynamic physics.
type BoxBody3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.StaticModel Assets.Default.BoxModel]

/// Gives an entity the base behavior of a 3d orb body using Static physics.
type OrbBody3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.BodyShape (SphereShape { Radius = 0.5f; TransformOpt = None; PropertiesOpt = None })
         define Entity.StaticModel Assets.Default.BallModel]

/// Gives an entity the base behavior of a 3d ball body using Dynamic physics.
type BallBody3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticModelFacet>
         typeof<NavBodyFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.BodyShape (SphereShape { Radius = 0.5f; TransformOpt = None; PropertiesOpt = None })
         define Entity.StaticModel Assets.Default.BallModel]

/// Gives an entity the base behavior of a 3d character.
type Character3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<AnimatedModelFacet>]

    static member Properties =
        [define Entity.MountOpt None
         define Entity.BodyType KinematicCharacter
         define Entity.BodyShape (CapsuleShape { Height = 1.0f; Radius = 0.35f; TransformOpt = Some (Affine.makeTranslation (v3 0.0f 0.85f 0.0f)); PropertiesOpt = None })]

    override this.Update (entity, world) =
        let rotation = entity.GetRotation world
        let linearVelocity = entity.GetLinearVelocity world
        let angularVelocity = entity.GetAngularVelocity world
        let forwardness = linearVelocity.Dot rotation.Forward
        let backness = linearVelocity.Dot -rotation.Forward
        let rightness = linearVelocity.Dot rotation.Right
        let leftness = linearVelocity.Dot -rotation.Right
        let turnRightness = if angularVelocity.Y < 0.0f then -angularVelocity.Y * 0.5f else 0.0f
        let turnLeftness = if angularVelocity.Y > 0.0f then angularVelocity.Y * 0.5f else 0.0f
        let animationTime = entity.GetAnimationTime world
        let animation =
            Animation.makeMix
                [|(1.0f, Animation.makeFrame "Idle" animationTime Loop)
                  if forwardness >= 0.01f then (max 0.025f forwardness, Animation.makeFrame "WalkForward" animationTime Loop)
                  elif backness >= 0.01f then (max 0.025f backness, Animation.makeFrame "WalkBack" animationTime Loop)
                  if rightness >= 0.01f then (max 0.025f rightness, Animation.makeFrame "WalkRight" animationTime Loop)
                  elif leftness >= 0.01f then (max 0.025f leftness, Animation.makeFrame "WalkLeft" animationTime Loop)
                  if turnRightness >= 0.01f then (max 0.025f turnRightness, Animation.makeFrame "TurnRight" animationTime Loop)
                  elif turnLeftness >= 0.01f then (max 0.025f turnLeftness, Animation.makeFrame "TurnLeft" animationTime Loop)|]
        entity.SetAnimation animation world

/// Gives an entity the base behavior of a physics-driven 3d joint.
type BodyJoint3dDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<BodyJointFacet>]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.important Constants.Engine.BodyJoint3dSizeDefault v3Zero

    override this.RayCast (ray, entity, world) =
        let intersectionOpt = ray.Intersects (entity.GetBounds world)
        [|Intersection.ofNullable intersectionOpt|]

/// Gives an entity the base behavior of a 3d terrain body.
type TerrainDispatcher () =
    inherit Entity3dDispatcher (true)

    static member Facets =
        [typeof<TerrainFacet>]

    override this.GetAttributesInferred (_, _) =
        AttributesInferred.unimportant

/// Gives an entity the base behavior of wind-blown foliage covering a terrain.
type FoliageDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Properties =
        [define Entity.CastShadow false]

    static member Facets =
        [typeof<FoliageFacet>]

/// Gives an entity the base behavior of a body of water surrounding a terrain.
type WaterDispatcher () =
    inherit Entity3dDispatcher (false)

    static member Properties =
        [define Entity.CastShadow false]

    static member Facets =
        [typeof<WaterFacet>]

[<AutoOpen>]
module Nav3dConfigDispatcherExtensions =
    type Entity with
        member this.GetNav3dConfig world : Nav3dConfig = this.Get (nameof this.Nav3dConfig) world
        member this.SetNav3dConfig (value : Nav3dConfig) world = this.Set (nameof this.Nav3dConfig) value world
        member this.Nav3dConfig = lens (nameof this.Nav3dConfig) this this.GetNav3dConfig this.SetNav3dConfig

/// Gives an entity the base behavior of a navigation mesh.
type Nav3dConfigDispatcher () =
    inherit Entity3dDispatcher (false)

    static let propagateNav3dConfig (entity : Entity) world =
        let config = entity.GetNav3dConfig world
        World.setNav3dConfig config entity.Screen world

    static let handleNav3dConfigChange (evt : Event<ChangeData, Entity>) (world : World) =
        propagateNav3dConfig evt.Subscriber world
        Cascade

    static member Properties =
        [define Entity.Nav3dConfig Nav3dConfig.defaultConfig]

    override this.Register (entity, world) =
        World.monitor (nameof handleNav3dConfigChange) (entity.ChangeEvent (nameof entity.Nav3dConfig)) entity world
        propagateNav3dConfig entity world

    override this.Edit (op, entity, world) =
        match op with
        | ViewportOverlay _ ->
            let nav3d = World.getScreenNav3d entity.Screen world
            match nav3d.Nav3dMeshOpt with
            | Some (_, navDataCached, _, _) ->
                World.renderTriangles3d navDataCached.NavTriangles world
                World.renderSegments3d navDataCached.NavBorders world
            | None -> ()
        | _ -> ()
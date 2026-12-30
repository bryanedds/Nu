namespace Metrics
open System
open System.IO
open System.Numerics
open Prime
open Nu

type MetricsEntityDispatcher () =
    inherit Entity3dDispatcher<StaticModel AssetTag, Message, Command> (false, Assets.Default.StaticModel)

#if !MMCC
    override this.Update (entity, world) =
        let degrees = world.ScaledTime.SecondsF * 60.0f % 360.0f // 60 degrees a second
        let rotation = Quaternion.CreateFromAxisAngle ((v3 1.0f 0.75f 0.5f).Normalized, degToRadF degrees)
        entity.SetRotation rotation world
#endif

    override this.Render (renderPass, entity, world) =
        let staticModel = entity.GetModelGeneric world
        let mutable transform = entity.GetTransform world
        let affineMatrix = transform.AffineMatrix
        let castShadow = transform.CastShadow
        let presence = transform.Presence
        let bounds = transform.Bounds3d
        World.renderStaticModelFast (&affineMatrix, castShadow, transform.Static, presence, bounds, ValueNone, Material.empty, MaterialProperties.empty, staticModel, DeferredRenderType, renderPass, world)

    override this.GetAttributesInferred (entity, world) =
        let staticModel = entity.GetModelGeneric world
        let bounds = (Metadata.getStaticModelMetadata staticModel).Bounds
        AttributesInferred.important bounds.Size bounds.Center

#if MMCC
type [<ReferenceEquality>] Ints =
    { Ints : Map<int, int> }
    static member init n =
        { Ints = Seq.init n (fun a -> (a, a)) |> Map.ofSeq }
    static member inc ints =
        { Ints = ints.Ints |> Map.map (fun _ v -> inc v) }

type [<ReferenceEquality>] Intss =
    { Intss : Map<int, Ints> }
    static member init n =
        { Intss = Seq.init n (fun a -> (a, Ints.init n)) |> Map.ofSeq }
    static member inc intss =
        { Intss = intss.Intss |> Map.map (fun k v -> if k % 1 = 0 then Ints.inc v else v) }

type MmccGameMessage =
    | Inc
    interface Message

type MmccGameDispatcher () =
    inherit GameDispatcher<Intss, MmccGameMessage, Command> (Intss.init 111) // 12,321 entities

    override this.Definitions (_, _) =
        [Game.UpdateEvent => Inc]

    override this.Message (intss, message, _, _) =
        match message with
        | Inc -> just (Intss.inc intss)

    override this.Content (intss, _) =
        [Content.screen "Screen" true Vanilla []
            [for (i, ints) in intss.Intss.Pairs' do
                Content.group (string i) []
                    [for (j, int) in ints.Ints.Pairs' do
                        Content.entity<MetricsEntityDispatcher> (string j)
                            [Entity.Presence == Omnipresent
                             Entity.Position == v3 (single i * 5.0f - 275.0f) (single j * 2.75f - 150.0f) -275.0f
                             Entity.Scale := v3Dup (single (int % 10)) * 0.5f]]
             Content.group "Other" []
                [Content.skyBox "SkyBox" []
                 Content.fps "Fps" [Entity.Position := v3 134.0f -168.0f 0.0f]]]]

    override this.Update (game, world) =

        // call base
        base.Update (game, world)

        // handle Alt+F4 when not in editor
        if  World.isKeyboardAltDown world &&
            World.isKeyboardKeyDown KeyboardKey.F4 world &&
            world.Unaccompanied then
            World.exit world
#else
type MyGameDispatcher () =
#if IMSIM
    inherit GameDispatcherImSim ()

    static let Positions = // 12,500 entities
        [|for i in 0 .. dec 50 do
            for j in 0 .. dec 50 do
                for k in 0 .. dec 5 do
                    yield v3 (single i * 0.5f) (single j * 0.5f) (single k * 0.5f)|]

    override this.Process (_, world) =
        World.beginScreen "Screen" true Vanilla [] world |> ignore
        World.beginGroup "Group" [] world
        World.doFps "Fps" [Entity.Position .= v3 134.0f -168.0f 0.0f] world
        World.doSkyBox "SkyBox" [] world
        for i in 0 .. dec Positions.Length do
            let position = Positions[i]
            World.doEntity<MetricsEntityDispatcher> (string i)
                [Entity.Presence .= Omnipresent
                 Entity.Position .= position + v3 -12.5f -12.5f -20.0f
                 Entity.Scale .= v3Dup 0.1f] world
        World.endGroup world
        World.endScreen world
#else
    inherit GameDispatcher ()

    static let Positions = // 25,000 entities
        [|for i in 0 .. dec 50 do
            for j in 0 .. dec 50 do
                for k in 0 .. dec 10 do
                    yield v3 (single i * 0.5f) (single j * 0.5f) (single k * 0.5f)|]

    override this.Register (_, world) =
        let screen = World.createScreen (Some "Screen") world
        let group = World.createGroup (Some "Group") screen world
        let fps = World.createEntity<FpsDispatcher> None DefaultOverlay (Some [|"Fps"|]) group world
        fps.SetPosition (v3 134.0f -168.0f 0.0f) world
        World.createEntity<SkyBoxDispatcher> None DefaultOverlay None group world |> ignore<Entity>
        for position in Positions do
            let entity = World.createEntity<MetricsEntityDispatcher> None NoOverlay (Some [|string Gen.id64|]) group world
            entity.SetPresence Omnipresent world
            entity.SetPosition (position + v3 -12.5f -12.5f -20.0f) world
            entity.SetScale (v3Dup 0.1f) world
        World.selectScreen (IdlingState world.UnscaledTime) screen world
#endif

    override this.Update (game, world) =

        // when not in editor, handle close window button or Alt+F4
        if world.Unaccompanied then
            if  World.doSubscriptionAny "Exit" game.ExitRequestEvent world ||
                World.isKeyboardAltDown world && World.isKeyboardKeyDown KeyboardKey.F4 world then
                World.exit world
#endif

type MetricsPlugin () =
    inherit NuPlugin ()

/// This program exists to take metrics on Nu's performance.
module Program =

    let [<EntryPoint; STAThread>] main _ =
        Directory.SetCurrentDirectory AppContext.BaseDirectory
        Nu.init ()
        let sdlWindowConfig = { SdlWindowConfig.defaultConfig with WindowTitle = "Metrics" }
        let sdlConfig = { SdlConfig.defaultConfig with WindowConfig = sdlWindowConfig }
        let worldConfig = { WorldConfig.defaultConfig with SdlConfig = sdlConfig }
        World.run ignore worldConfig (MetricsPlugin ())
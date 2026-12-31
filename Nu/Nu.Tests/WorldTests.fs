// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.Diagnostics
open NUnit.Framework
open Prime
open Nu
open Nu.Tests
module WorldTests =

    let [<Test>] ``Run empty frame then clean up.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true } (TestPlugin ())
        let result = World.runWithCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Scaled game time advances by the time scalar, and unscaled game time regardless.`` () =
        Nu.init ()
        let tickDeltaOverride = Stopwatch.Frequency / 10L // a tenth of a second per frame
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        World.setTimeScalar 0.5f world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 10L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (GameTime.ofSeconds 1.0, world.UnscaledTime)
        Assert.Equal (GameTime.ofSeconds 0.5, world.ScaledTime)
        World.setTimeScalar 0.0f world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 15L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (GameTime.ofSeconds 1.5, world.UnscaledTime)
        Assert.Equal (GameTime.ofSeconds 0.5, world.ScaledTime)
        Assert.Equal (GameTime.zero, world.ScaledDelta)
        World.cleanUp world

    let [<Test>] ``With a tick delta override, each frame advances time by exactly it, faster than real time.`` () =
        Nu.init ()
        let tickDeltaOverride = Stopwatch.Frequency // a whole second per frame
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let stopwatch = Stopwatch.StartNew ()
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 10L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (tickDeltaOverride, world.TickDelta)
        Assert.Equal (tickDeltaOverride * 10L, world.TickTime)
        Assert.Equal (10.0f, world.ClockTime)
        Assert.IsTrue (stopwatch.Elapsed.TotalSeconds < 10.0)
        World.cleanUp world

    let [<Test>] ``Simulated keyboard keys are pressed, held and released without a window.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true } (TestPlugin ())
        let changes = Collections.Generic.List ()
        World.monitorLambda (fun event _ -> changes.Add (event.Data.KeyboardKey, event.Data.Down); Cascade) Game.KeyboardKeyChangeEvent Game world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        World.simulateKeyboardKeyChange KeyboardKey.W true world
        World.simulateKeyboardKeyChange KeyboardKey.LShift true world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 2L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyPressed KeyboardKey.W world)
        Assert.IsTrue (World.isKeyboardShiftDown world)
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 3L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyDown KeyboardKey.W world)
        Assert.IsFalse (World.isKeyboardKeyPressed KeyboardKey.W world)
        World.releaseSimulatedInput world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 4L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyReleased KeyboardKey.W world)
        Assert.IsFalse (World.isKeyboardShiftDown world)
        Assert.AreEqual (4, changes.Count)
        Assert.AreEqual ([(KeyboardKey.W, true); (KeyboardKey.LShift, true)], changes |> Seq.take 2 |> List.ofSeq)
        Assert.AreEqual (set [(KeyboardKey.W, false); (KeyboardKey.LShift, false)], changes |> Seq.skip 2 |> Set.ofSeq)
        World.cleanUp world

    let private withIntegrationWorld action =
        Nu.init ()
        let worldConfig = { WorldConfig.defaultConfig with Accompanied = true }
        let windowSize = Constants.Render.DisplayVirtualResolution * Globals.Render.DisplayScalar
        match SdlDeps.tryMake worldConfig.SdlConfig false windowSize with
        | Right sdlDeps ->
            use _ = sdlDeps // bind explicitly to dispose automatically
            let windowViewport = Viewport.makeWindow1 windowSize
            let geometryViewport = Viewport.makeGeometry windowViewport.Bounds.Size
            let world = World.make (constant None) sdlDeps worldConfig windowSize geometryViewport windowViewport (TestPlugin ())
            action world
        | Left _ -> Assert.Fail ()

    let [<Test; Category "Integration">] ``Clean up integration world before first submission.`` () =
        withIntegrationWorld World.cleanUp

    let [<Test; Category "Integration">] ``Run integration frame then clean up.`` () =
        withIntegrationWorld (fun world ->
            let result = World.runWithCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world
            Assert.Equal (Constants.Engine.ExitCodeSuccess, result))

    let [<Test; Category "Integration">] ``Run integration frame then clean up - three times.`` () =
        for _ in 0 .. dec 3 do
            ``Run integration frame then clean up.`` ()
// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.Collections.Generic
open System.Diagnostics
open NUnit.Framework
open Prime
open Nu
open Nu.Tests
module CoroutineTests =

    let private tickDeltaOverride = Stopwatch.Frequency / 120L + 1L // an update per frame, rounded up

    let [<Test>] ``Coroutine can run absolute.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 10L
        let perProcess (world : World) =
            if world.UpdateTime = 0 then
                coroutine world.LauncherScaled {
                    numbers.Add world.UpdateTime
                    numbers.Add world.UpdateTime
                    do! Coroutine.sleep (GameTime.ofUpdates 1L)
                    numbers.Add world.UpdateTime
                    do! Coroutine.pass
                    numbers.Add world.UpdateTime
                    do! Coroutine.sleep (GameTime.ofUpdates 2L)
                    numbers.Add world.UpdateTime
                    do! Coroutine.cancel
                    numbers.Add world.UpdateTime }
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([0; 0; 1; 2; 4], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Time scaled coroutine sleeps by scaled game time.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        World.setTimeScalar 0.5f world
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 10L
        let perProcess (world : World) =
            if world.UpdateTime = 0 then
                coroutine world.LauncherScaled {
                    numbers.Add world.UpdateTime
                    do! Coroutine.sleep (GameTime.ofUpdates 2L)
                    numbers.Add world.UpdateTime }
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([0; 4], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Coroutine can run relative.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 10L
        let perProcess (world : World) =
            if world.UpdateTime = 1L then
                coroutine world.LauncherScaled {
                    numbers.Add world.UpdateTime
                    do! Coroutine.sleep (GameTime.ofUpdates 1L)
                    numbers.Add world.UpdateTime
                    do! Coroutine.sleep (GameTime.ofUpdates 2L)
                    numbers.Add world.UpdateTime
                    do! Coroutine.cancel
                    numbers.Add world.UpdateTime }
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([1; 2; 4], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Coroutine can recurse.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 10L
        let perProcess (world : World) =
            if world.UpdateTime = 0 then
                let rec c () =
                    coroutine world.LauncherScaled {
                        numbers.Add world.UpdateTime
                        c () }
                c ()
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([0; 1; 2; 3; 4; 5; 6; 7; 8; 9], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)
    
    let [<Test>] ``Coroutine can cancel even when sleeping.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 15L
        let perProcess (world : World) =
            if world.UpdateTime = 2 then
                coroutine (world.LauncherScaledWhile (fun () -> world.UpdateTime <> 10L)) {
                    while true do
                        numbers.Add world.UpdateTime
                        do! Coroutine.sleep (GameTime.ofUpdates 3L) }
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([2; 5; 8], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Coroutine can contain loops.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let numbers = List<_> ()
        let runWhile (world : World) = world.UpdateTime < 20L
        let perProcess (world : World) =
            if world.UpdateTime = 3 then
                coroutine (world.LauncherScaledWhile (fun () -> world.UpdateTime < 12L)) {
                    numbers.Add world.UpdateTime
                    for n in [3L; 4L; 5L] do
                        numbers.Add (world.UpdateTime - n)
                        do! Coroutine.pass
                    numbers.Add world.UpdateTime
                    while true do
                        numbers.Add world.UpdateTime
                        do! Coroutine.sleep (GameTime.ofUpdates 2L)
                    Assert.Fail () }
        let result = World.runWithCleanUp runWhile ignore perProcess ignore ignore ignore (Some ignore) world
        CollectionAssert.AreEqual ([3; 0; 0; 0; 6; 6; 8; 10], numbers)
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

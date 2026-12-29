// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.Diagnostics
open System.Numerics
open NUnit.Framework
open Prime
open Nu
open Nu.Tests

[<DefaultFloatingPointTolerance 1e-6>]
module TraversalInterpolatedFacetTests =

    let private tickDeltaOverride = Stopwatch.Frequency / 120L + 1L // an update per frame, rounded up

    // Use the same rounded tick delta as the world so that seeded and recorded samples share a clock.
    let private timeAtUpdate updates =
        match Constants.GameTime.DesiredFrameRate with
        | DynamicFrameRate _ -> TickTime (updates * tickDeltaOverride)
        | StaticFrameRate _ -> UpdateTime updates

    // Get the update that the latest recorded values are as of, which is the previous one.
    let private getTraversalUpdate (world : World) =
        world.UpdateTime - 1L

    [<TestCase
        ([|0.0f; 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f|],
         [|0.0f; 0.5f; 1.0f; 1.5f; 2.0f; 3.0f; 4.0f|]);
      TestCase
        ([|10.0f; 9.0f; 8.0f; 7.0f; 6.0f; 5.0f; 4.0f|],
         [|10.0f; 9.5f; 9.0f; 8.5f; 8.0f; 7.0f; 6.0f|]);
      TestCase
        ([|5.0f; -5.0f; 4.0f; -4.0f; 3.0f; -3.0f; 2.0f|],
         [|5.0f; 0.0f; -1.0f / 4.0f; -1.0f / 6.0f; -1.0f / 4.0f; -1.0f / 4.0f; -1.0f / 4.0f|]);
      TestCase
        ([|0.0f; 10.0f; 0.0f; 0.0f; 0.0f; -10.0f; 0.0f; 0.0f|],
         [|0.0f; 10.0f / 2.0f; 10.0f / 2.0f; 10.0f / 3.0f; 10.0f / 4.0f; 0.0f; -10.0f / 4.0f; -10.0f / 4.0f|]);
      TestCase
        ([|1.0f; 10.0f; 1.0f; 1.0f; 1.0f; -10.0f; 1.0f; 1.0f|],
         [|1.0f; 11.0f / 2.0f; 11.0f / 2.0f; 12.0f / 3.0f; 13.0f / 4.0f; 3.0f / 4.0f; -7.0f / 4.0f; -7.0f / 4.0f|])>]
    let ``Interpolation should be interpolate latest 5 values by default.`` (inputs : single array, expected : single array) =

        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let runWhile (world : World) = getTraversalUpdate world < inputs.LongLength
        let entity = Nu.Game.Handle / "A" / "B" / "C"
        let preProcess (world : World) =

            // NOTE: using preProcess instead of perProcess is needed to declare entities before facets update.
            World.beginGame [] world
            World.beginScreen "A" true Vanilla [] world |> ignore
            World.beginGroup "B" [] world
            World.doEntity "C" [Entity.FacetNames .= Set.ofList [nameof RigidBodyFacet; nameof TraversalInterpolatedFacet]] world |> ignore
            World.endGroup world
            World.endScreen world
            World.endGame world

            // set values to be recorded by the facet's pre-update
            let input = inputs[int (max 0L (getTraversalUpdate world))]
            entity.SetPosition (v3 input 0.0f 0.0f) world
            entity.SetLinearVelocity (v3 input 0.0f 0.0f) world
            entity.SetAngularVelocity (v3 input 0.0f 0.0f) world
            entity.SetRotation (Quaternion.CreateFromAngle2d (input / 10.0f)) world // divide by 10 to operate within 0 to 1 range for angle2d

        let perProcess (world : World) =
            let update = int (getTraversalUpdate world)
            if update >= 0 then // no update precedes the first
                let input = inputs[update]
                let expected = expected[update]

                // position
                let actual = entity.GetPositionInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // linear velocity
                let actual = entity.GetLinearVelocityInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // angular velocity
                let actual = entity.GetAngularVelocityInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // rotation
                let actual = entity.GetRotationInterpolated world
                if expected = 10.0f / 3.0f then Assert.AreEqual (0.333721161f, actual.Angle2d) // floating point imprecision
                elif input = 1.0f && expected = 12.0f / 3.0f then Assert.AreEqual (0.400282443f, actual.Angle2d)
                elif input = -10.0f && expected = 3.0f / 4.0f then Assert.AreEqual (0.0753947347f, actual.Angle2d)
                else Assert.AreEqual (expected / 10.0f, actual.Angle2d)
                Assert.AreEqual (1.0f, actual.W ** 2.0f + actual.Z ** 2.0f) // Is a unit quaternion
                Assert.AreEqual (0.0f, actual.X)
                Assert.AreEqual (0.0f, actual.Y)

        let result = World.runWithCleanUp runWhile preProcess perProcess ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    [<TestCase true; TestCase false; DefaultFloatingPointTolerance 1e-5>] // a time-averaged 61.05 rounds within an ulp
    let ``Interpolation should work with a different history and history size.`` (testOutOfRangeHistory : bool) =

        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let runWhile (world : World) = getTraversalUpdate world <= 20L
        let preProcess (world : World) =
            
            // NOTE: using preProcess instead of perProcess is needed to declare entities before facets update.
            World.beginGame [] world
            World.beginScreen "A" true Vanilla [] world |> ignore
            World.beginGroup "B" [] world
            World.doEntity "C"
                [Entity.FacetNames .= Set.ofList [nameof RigidBodyFacet; nameof TraversalInterpolatedFacet]
                 Entity.TraversalHistoryMax .= timeAtUpdate 10L
                 Entity.Position @= v3 30.0f 0.0f 0.0f
                 Entity.LinearVelocity @= v3 30.0f 0.0f 0.0f
                 Entity.AngularVelocity @= v3 30.0f 0.0f 0.0f
                 Entity.Rotation @= Quaternion.CreateFromAngle2d 0.3f] world |> ignore
            let c = world.DeclaredEntity

            if getTraversalUpdate world = 19L then
                let input =
                    [if testOutOfRangeHistory then (9L, 999999.0f) // should be filtered away by history max
                     (10L, 99.0f)]
                c.SetPositionHistory (Prime.FQueue.ofList [for (t, x) in input do timeAtUpdate t, v3 x 0.0f 0.0f]) world
                c.SetLinearVelocityHistory (Prime.FQueue.ofList [for (t, x) in input do timeAtUpdate t, v3 x 0.0f 0.0f]) world
                c.SetAngularVelocityHistory (Prime.FQueue.ofList [for (t, x) in input do timeAtUpdate t, v3 x 0.0f 0.0f]) world
                c.SetRotationHistory (Prime.FQueue.ofList [for (t, x) in input do timeAtUpdate t, Quaternion.CreateFromAngle2d (x / 100f)]) world

            // fin
            World.endGroup world
            World.endScreen world
            World.endGame world

        let perProcess (world : World) =
            if getTraversalUpdate world = 20L then
                let c = Nu.Game.Handle / "A" / "B" / "C"

                (*
                There are 3 points: (t=10, x=99), (t=19, x=30), (t=20, x=30)
                Total time duration: t_n - t_1 = 20 - 10 = 10
                Interval from t = 10 to t = 19:
                - Time difference: Δt_1 = 19 - 10 = 9
                - Average position: (x_1 + x_2)/2 = (99 + 30)/2 = 64.5
                - Integral contribution: 64.5 * 9 = 580.5
                Interval from t = 19 to t = 20:
                - Time difference: Δt_2 = 20 - 19 = 1
                - Average position: (x_2 + x_3)/2 = (30 + 30)/2 = 30
                - Integral contribution: 30 * 1 = 30
                Total integral: 580.5 + 30 = 610.5
                Time-averaged position: 610.5/10 = 61.05
                *)

                // common expected value
                let expected = 61.05f

                // position
                let actual = c.GetPositionInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // linear velocity
                let actual = c.GetLinearVelocityInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // angular velocity
                let actual = c.GetAngularVelocityInterpolated world
                Assert.AreEqual (expected, actual.X)
                Assert.AreEqual (0.0f, actual.Y)
                Assert.AreEqual (0.0f, actual.Z)

                // rotation - divide by 100 to operate within 0 to 1 range for angle2d
                let actual = c.GetRotationInterpolated world
                Assert.AreEqual (0.610623121f, actual.Angle2d) // floating point imprecision
                Assert.AreEqual (1.0f, actual.W ** 2.0f + actual.Z ** 2.0f) // is a unit quaternion
                Assert.AreEqual (0.0f, actual.X)
                Assert.AreEqual (0.0f, actual.Y)

        let result = World.runWithCleanUp runWhile preProcess perProcess ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    [<Test>]
    let ``Interpolation of an unchanging value should be exactly that value.`` () =

        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let runWhile (world : World) = world.UpdateTime <= 13L
        let value = v3 0.1f 3.3f -7.3f // values whose time-weighted sums don't divide back out exactly
        let rotation = Quaternion.CreateFromAngle2d 0.1f
        let preProcess (world : World) =

            // NOTE: using preProcess instead of perProcess is needed to declare entities before facets update.
            World.beginGame [] world
            World.beginScreen "A" true Vanilla [] world |> ignore
            World.beginGroup "B" [] world
            World.doEntity "C"
                [Entity.FacetNames .= Set.ofList [nameof RigidBodyFacet; nameof TraversalInterpolatedFacet]
                 Entity.TraversalHistoryMax .= timeAtUpdate 20L
                 Entity.Position @= value
                 Entity.LinearVelocity @= value
                 Entity.AngularVelocity @= value
                 Entity.Rotation @= rotation] world |> ignore
            let c = world.DeclaredEntity

            if world.UpdateTime = 13L then

                // a history of the same value at uneven times
                let times = [1L; 2L; 5L; 6L; 11L]
                c.SetPositionHistory (Prime.FQueue.ofList [for t in times do timeAtUpdate t, value]) world
                c.SetLinearVelocityHistory (Prime.FQueue.ofList [for t in times do timeAtUpdate t, value]) world
                c.SetAngularVelocityHistory (Prime.FQueue.ofList [for t in times do timeAtUpdate t, value]) world
                c.SetRotationHistory (Prime.FQueue.ofList [for t in times do timeAtUpdate t, rotation]) world

                // exact comparisons, which the default floating point tolerance doesn't apply to
                Assert.True ((c.GetPositionInterpolated world = value))
                Assert.True ((c.GetLinearVelocityInterpolated world = value))
                Assert.True ((c.GetAngularVelocityInterpolated world = value))
                Assert.True ((c.GetRotationInterpolated world = rotation))

            // fin
            World.endGroup world
            World.endScreen world
            World.endGame world

        let result = World.runWithCleanUp runWhile preProcess ignore ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    [<Test; DefaultFloatingPointTolerance 1e-5>]
    let ``History should record values with the time they're as of no matter what sets them.`` () =

        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let runWhile (world : World) = world.UpdateTime < 40L
        let group = Nu.Game.Handle / "A" / "B"
        let (simulated, mounted, coded, unscaled) = (group / "Simulated", group / "Simulated" / "Mounted", group / "Coded", group / "Unscaled")
        let preProcess (world : World) =

            // make scaled deltas uneven, with a pause
            let timeScalar = if world.UpdateTime >= 15L && world.UpdateTime < 25L then 0.0f else single (world.UpdateTime % 3L + 1L) * 0.5f
            World.setTimeScalar timeScalar world

            // NOTE: using preProcess instead of perProcess is needed to declare entities before facets update.
            let facetNames = Set.ofList [nameof TraversalInterpolatedFacet]
            World.beginGame [] world
            World.beginScreen "A" true Vanilla [] world |> ignore
            World.beginGroup "B" [] world
            World.beginEntity "Simulated" [Entity.FacetNames .= Set.add (nameof RigidBodyFacet) facetNames] world
            World.doEntity "Mounted" [Entity.FacetNames .= facetNames; Entity.LinearVelocity .= v3Zero; Entity.AngularVelocity .= v3Zero] world
            World.endEntity world
            World.doEntity "Coded" [Entity.FacetNames .= facetNames; Entity.MotionType .= ManualMotion; Entity.LinearVelocity .= v3Zero; Entity.AngularVelocity .= v3Zero] world
            World.doEntity "Unscaled" [Entity.FacetNames .= facetNames; Entity.MotionType .= ManualMotion; Entity.TimeScaled .= false; Entity.LinearVelocity .= v3Zero; Entity.AngularVelocity .= v3Zero] world
            World.endGroup world
            World.endScreen world
            World.endGame world

        let perProcess (world : World) =

            // move code-driven entities during the frame, at one unit per second on each one's own clock
            coded.SetPosition (v3 world.ScaledTime.SecondsF 0.0f 0.0f) world
            unscaled.SetPosition (v3 world.UnscaledTime.SecondsF 0.0f 0.0f) world

            // ensure each value was recorded once with the time at which it was reached
            for (entity : Entity, gameTime : GameTime) in [(simulated, world.ScaledTime); (mounted, world.ScaledTime); (coded, world.ScaledTime); (unscaled, world.UnscaledTime)] do
                let history = Prime.FQueue.toArray (entity.GetPositionHistory world)
                let times = Array.map (fun struct (time : GameTime, _ : Vector3) -> time) history
                Assert.AreEqual (gameTime, entity.GetTraversalTime world)
                Assert.AreEqual (Array.distinct times, times)
                for struct (time, position) in history do
                    Assert.AreEqual (time.SecondsF, position.X)

                // values moving at a constant rate average to the middle of the interpolated time no matter how uneven,
                // which reaches the current time only for manual motion since physics is yet to be processed
                let latestTime = if entity.GetMotionType world = ManualMotion then gameTime else Array.last times
                if latestTime > Array.head times then
                    let expected = ((Array.head times).SecondsF + latestTime.SecondsF) * 0.5f
                    Assert.AreEqual (expected, (entity.GetPositionInterpolated world).X)

        let imGuiPostProcess (world : World) =

            // move simulated entity at the end of the frame, which is where physics is processed
            simulated.SetPosition (v3 world.ScaledTime.SecondsF 0.0f 0.0f) world

        let result = World.runWithCleanUp runWhile preProcess perProcess ignore ignore imGuiPostProcess (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)
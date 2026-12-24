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
open Nu.Effects
module EffectTests =

    let private keyFrame value length : Tween3KeyFrame =
        { TweenValue = value; TweenLength = GameTime.ofUpdates length }

    /// A straight line from the origin to the given end over 61 updates.
    let private line ending =
        PositionLocals (Sum, Linear, Once, [|keyFrame v3Zero 61L; keyFrame ending 0L|])

    let private makeSlice time =
        { SliceDelta = GameTime.ofUpdates 1L
          SliceTime = GameTime.ofUpdates time
          Position = v3Zero
          Scale = v3One
          Offset = v3Zero
          Size = v3One
          Angles = v3Zero
          Elevation = 0.0f
          Inset = box2Zero
          Color = Color.One
          Blend = Transparent
          Emission = Color.Zero
          IgnoreLightMaps = false
          Anisotropy = 0.0f
          Flip = Unflipped
          Brightness = 1.0f
          Specularity = 1.0f
          LightCutoff = 1.0f
          Volume = 1.0f
          PerimeterCentered = true
          Enabled = true
          UserDefinedSettings = UserDefinedSettings.defaultSettings }

    /// Run an effect for the given number of updates from an effect source at the origin, keeping its history as
    /// Effect.run does, and return the tags the last update produced, by name, along with the history.
    let private run updates descriptor =
        let history = System.Collections.Generic.Deque<Slice> ()
        let historyMax = GameTime.ofSeconds Constants.Effects.EffectHistoryMaxSecondsDefault
        let mutable tags = [||]
        for time in 1L .. updates do
            let slice = makeSlice time
            while history.Count > 0 && slice.SliceTime - history[dec history.Count].SliceTime > historyMax do
                history.RemoveFromBack () |> ignore
            let effectSystem =
                EffectSystem.make (GameTime.ofUpdates time) false false Exterior None 0.0f DeferredRenderType Map.empty
            let (dataToken, _) = EffectSystem.eval descriptor slice history effectSystem
            tags <-
                dataToken
                |> DataToken.toSeq
                |> Seq.choose (function TagToken (name, slice) -> Some (name, (slice :?> Slice).Position) | _ -> None)
                |> Array.ofSeq
            history.AddToFront slice
        (tags, history)

    /// Parents emitted upward that each emit children drifting rightward, as in issue #141. Rates are per second.
    let private nestedEmitDescriptor childEmitterAspects =
        let child =
            Emit (Shift 0.0f, Rate 24.0, childEmitterAspects, [|line (v3 100.0f 0.0f 0.0f)|], Tag ("Child", [||], Nil))
        let parent =
            let content = Contents (Shift 0.0f, [|Tag ("Parent", [||], Nil); child|])
            Emit (Shift 0.0f, Rate 12.0, [||], [|line (v3 0.0f 100.0f 0.0f)|], content)
        EffectDescriptor.make "NestedEmit" None Map.empty parent

    let private positionsOf name tags =
        tags |> Array.filter (fst >> (=) name) |> Array.map snd

    [<Test>]
    let ``An emitter in an emission emits from that emission rather than from the effect's source.`` () =
        Nu.init ()
        let (tags, _) = run 90L (nestedEmitDescriptor [||])
        let parents = positionsOf "Parent" tags
        let children = positionsOf "Child" tags
        Assert.That (parents, Is.Not.Empty)
        Assert.That (children, Is.Not.Empty)
        // every child starts on a parent's upward path, so none is left at the source's height
        for child in children do Assert.That (child.Y, Is.GreaterThan 0.0f)
        // each child is emitted once, not once for every parent emission
        Assert.Equal (children.Length, (Array.distinct children).Length)

    [<Test>]
    let ``An emitter without emitter aspects emits as one whose aspects change nothing.`` () =
        Nu.init ()
        let (plainTags, _) = run 90L (nestedEmitDescriptor [||])
        let (identityTags, _) = run 90L (nestedEmitDescriptor [|Degrees v3Zero|])
        Assert.Equal (plainTags, identityTags)

    /// Run an effect entity for the given number of updates, each taking the given fraction of a second, preparing it
    /// before each and returning its effect time and the times in its history, latest first.
    let private runEntity updates updatesPerSecond prepare =
        let mutable effectTime = GameTime.zero
        let mutable historyTimes = [||]
        let tickDeltaOverride = Some (Stopwatch.Frequency / updatesPerSecond)
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = tickDeltaOverride } (TestPlugin ())
        let runWhile (world : World) = world.UpdateTime < updates
        let preProcess (world : World) =
            World.beginGame [] world
            World.beginScreen "Screen" true Vanilla [] world |> ignore
            World.beginGroup "Group" [] world
            World.doEntity<Effect2dDispatcher> "Effect" [Entity.AlwaysUpdate .= true; Entity.TimeScaled .= true] world
            let entity = world.DeclaredEntity
            prepare entity world
            effectTime <- entity.GetEffectTime world
            historyTimes <- entity.GetEffectHistory world |> Seq.map (fun slice -> slice.SliceTime) |> Array.ofSeq
            World.endGroup world
            World.endScreen world
            World.endGame world
        let result = World.runWithCleanUp runWhile preProcess ignore ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)
        (effectTime, historyTimes)

    [<TestCase 30L; TestCase 60L; TestCase 120L>]
    let ``An effect's history goes as far back in time whatever the frame rate.`` updatesPerSecond =
        Nu.init ()
        let (effectTime, historyTimes) = runEntity (updatesPerSecond * 2L) updatesPerSecond (fun _ _ -> ())
        Assert.Equal (effectTime, historyTimes[0])
        Assert.That ((effectTime - Array.last historyTimes).Seconds, Is.EqualTo(1.0).Within (1.5 / double updatesPerSecond))
        Assert.That (historyTimes.Length, Is.EqualTo(int updatesPerSecond).Within 1)

    [<Test>]
    let ``An effect's history is kept while its time is held still.`` () =
        Nu.init ()
        let (effectTime, historyTimes) =
            runEntity 300L 120L (fun _ world -> if world.UpdateTime = 60L then World.setTimeScalar 0.0f world)
        Assert.That (effectTime.Seconds, Is.EqualTo(0.5).Within 0.01)
        Assert.Equal (effectTime, historyTimes[0])
        Assert.That (historyTimes, Is.Unique)
        Assert.That (historyTimes.Length, Is.EqualTo(60).Within 1)

    [<Test>]
    let ``An effect's history forgets what its time has been rewound past.`` () =
        Nu.init ()
        let (effectTime, historyTimes) =
            runEntity 70L 120L (fun entity world -> if world.UpdateTime = 60L then entity.SetEffectTime GameTime.zero world)
        Assert.That (effectTime.Seconds, Is.LessThan 0.1)
        Assert.Equal (effectTime, historyTimes[0])
        Assert.That (historyTimes, Is.Unique)
        Assert.That (historyTimes, Is.Ordered.Descending)

    [<Test>]
    let ``A delayed emitter emits nothing from before its delay elapses.`` () =
        Nu.init ()
        let descriptor =
            let content = Emit (Shift 0.0f, Rate 11.0, [||], [||], Tag ("Emission", [||], Nil)) // emits between updates
            EffectDescriptor.make "DelayedEmit" None Map.empty (Delay (GameTime.ofUpdates 60L, content))
        let (tagsAtDelay, _) = run 61L descriptor
        let (tagsAfterDelay, _) = run 85L descriptor
        Assert.That (positionsOf "Emission" tagsAtDelay, Is.Empty)
        Assert.Equal (2, (positionsOf "Emission" tagsAfterDelay).Length)

    [<Test>]
    let ``Evaluating an effect leaves its history unchanged.`` () =
        Nu.init ()
        let (_, history) = run 90L (nestedEmitDescriptor [|Degrees (v3 0.0f 0.0f 45.0f)|])
        for slice in history do
            Assert.Equal (v3Zero, slice.Position)
            Assert.Equal (v3Zero, slice.Angles)

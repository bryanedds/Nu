// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.IO
open System.Numerics
open NUnit.Framework
open Prime
open Nu

/// Tests of animation composition, sampled from AnimationTests.gltf. Its skeleton is a Root bone at the origin with a
/// Child bone 1 unit above it, a LeftArm bone 1 unit to its +x, and a RightArm bone 1 unit to its -x, and its mesh has
/// the morph targets Tall, Wide, SmileLeft, and SmileRight, each 0 by default, on both of its primitives. It also has a
/// Prop mesh with the morph target Other. Its clips are:
///   SlideA - Root moving from (0, 0, 0) to (2, 0, 4) over 2 seconds.
///   SlideB - Root moving from (0, 0, 0) to (-2, 0, 0) over 2 seconds.
///   Lift - Child moving from (0, 1, 0) to (0, 2, 0) over 1 second.
///   Turn - Root turning about +y from 0 to 90 degrees over 1 second.
///   Bend - Child turning about +z from 0 to 90 degrees over 1 second.
///   RaiseLeft - LeftArm moving from (1, 0, 0) to (1, 1, 0) over 1 second.
///   MorphTall - Tall weighing from 0 to 1 over 1 second.
///   MorphWide - Wide weighing from 0 to 1 over 1 second.
///   SmileLeft - SmileLeft weighing from 0 to 1 over 1 second.
[<DefaultFloatingPointTolerance 1e-4>]
module AnimationTests =

    let private scene =
        lazy
            (Nu.init ()
             match AssimpContext.TryGetScene (Path.Combine (AppContext.BaseDirectory, "Assets/Test/AnimationTests.gltf")) with
             | Right scene -> scene
             | Left error -> failwith error)

    let private assertNear (expected : Vector3) (actual : Vector3) =
        Assert.AreEqual (expected.X, actual.X)
        Assert.AreEqual (expected.Y, actual.Y)
        Assert.AreEqual (expected.Z, actual.Z)

    let private seconds (seconds : double) =
        GameTime.ofSeconds seconds

    let private clip name =
        Animation.loop GameTime.zero None name

    let private clipIn syncGroup name =
        Animation.makeClip GameTime.zero None 1.0f (Some syncGroup) name Loop

    let private computePose time animation =
        let scene = scene.Force ()
        let struct (skeleton, pose, _, _) = scene.ComputePose (seconds time, GameTime.zero, animation, scene.Meshes[0])
        (skeleton, pose)

    let private rootTranslation time animation =
        let (skeleton, pose) = computePose time animation
        pose.Translations[skeleton.NodeIndices["Root"]]

    let private childTranslation time animation =
        let (skeleton, pose) = computePose time animation
        pose.Translations[skeleton.NodeIndices["Child"]]

    let private morphTargetWeights time animation overrides =
        let scene = scene.Force ()
        scene.ComputeMorphTargetWeights (seconds time, animation, overrides)

    let private clipNotifications time delta animation notifications =
        let scene = scene.Force ()
        scene.ComputeClipNotifications (seconds time, seconds delta, animation, Map.ofList notifications)
        |> Array.map (fun data -> (data.ClipNotificationName, data.ClipName, data.ClipWeight))

    [<Test>]
    let ``Clip time scales the time since the clip started by its rate.`` () =
        Assert.AreEqual (4.0, Animation.computeClipTime (seconds 3.0) (seconds 1.0) 2.0f)
        Assert.AreEqual (0.0, Animation.computeClipTime (seconds 0.5) (seconds 1.0) 2.0f)

    [<Test>]
    let ``Clip time is only had while the clip's lifetime lasts.`` () =
        Assert.AreEqual (ValueSome 1.0, Animation.tryComputeClipTime (seconds 1.5) (seconds 0.5) (Some (seconds 2.0)) 1.0f)
        Assert.True ((Animation.tryComputeClipTime (seconds 3.0) (seconds 0.5) (Some (seconds 2.0)) 1.0f).IsNone)
        Assert.AreEqual (ValueSome 9.5, Animation.tryComputeClipTime (seconds 10.0) (seconds 0.5) None 1.0f)

    [<Test>]
    let ``Finding a clip reads mixes in order and layers base first.`` () =
        let animation =
            Animation.makeMix
                [|(1.0f, Animation.makeLayer (clip "A") (clip "B") None None OverrideBlend 1.0f)
                  (1.0f, RootMotion (true, true, clip "C"))|]
        let names = [for name in ["A"; "B"; "C"] do match Animation.tryFindClip (function Clip (_, _, _, _, name', _) -> name' = name | _ -> false) animation with ValueSome _ -> name | ValueNone -> ()]
        Assert.AreEqual (["A"; "B"; "C"], names)
        match Animation.tryFindClip tautology animation with
        | ValueSome (Clip (_, _, _, _, name, _)) -> Assert.AreEqual ("A", name)
        | _ -> Assert.Fail ()

    [<Test>]
    let ``Mapping clips maps every clip and keeps the expression's structure.`` () =
        let animation = Animation.makeLayer (Animation.makeMix [|(0.5f, clip "A")|]) (RootMotion (true, true, clip "B")) None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 0.25f
        let rename = function Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, name, playback) -> Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, name + "2", playback) | animation -> animation
        let expected = Animation.makeLayer (Animation.makeMix [|(0.5f, clip "A2")|]) (RootMotion (true, true, clip "B2")) None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 0.25f
        Assert.AreEqual (expected, Animation.mapClips rename animation)

    [<Test>]
    let ``Animations round trip through their symbolic form.`` () =
        Nu.init ()
        let animation =
            Animation.makeLayer
                (Animation.makeMix [|(0.5f, clipIn "Walk" "SlideA"); (0.5f, Animation.once (seconds 1.0) (Some (seconds 2.0)) "SlideB")|])
                (RootMotion (true, true, clip "Lift"))
                (Some (MorphTargetWeightMap (Map.ofList [("Tall", 0.5f)])))
                (Some (BoneSubtrees (Set.ofList ["Root"], 2)))
                (MeshAdditiveBlend (ReferenceAnimation (Mirror (Snapshot (Map.ofList [("Root", Affine.make v3One quatIdentity v3One)], Map.ofList [("Tall", 0.5f)])))))
                0.75f
        Assert.AreEqual (animation, scvalue<Animation> (scstring animation))
        Assert.AreEqual (Animation.defaultAnimation, scvalue<Animation> "[Clip 0 None 1 None \"\" Loop]")

    [<Test>]
    let ``A clip samples its clip at its clip time.`` () =
        assertNear (v3 0.5f 0.0f 1.0f) (rootTranslation 0.5 (clip "SlideA"))
        assertNear (v3 0.0f 1.5f 0.0f) (childTranslation 0.5 (clip "Lift"))

    [<Test>]
    let ``A clip's start time and rate set its clip time.`` () =
        assertNear (v3 1.0f 0.0f 2.0f) (rootTranslation 1.5 (Animation.makeClip (seconds 1.0) None 2.0f None "SlideA" Once))

    [<Test>]
    let ``Playback wraps, holds, or reverses a clip past its end.`` () =
        Assert.AreEqual (0.5f, (rootTranslation 2.5 (Animation.makeClip GameTime.zero None 1.0f None "SlideA" Loop)).X)
        Assert.AreEqual (2.0f, (rootTranslation 2.5 (Animation.makeClip GameTime.zero None 1.0f None "SlideA" Once)).X)
        Assert.AreEqual (1.5f, (rootTranslation 2.5 (Animation.makeClip GameTime.zero None 1.0f None "SlideA" Bounce)).X)

    [<Test>]
    let ``A clip past its lifetime or missing from the model contributes nothing.`` () =
        let (skeleton, pose) = computePose 1.0 (Animation.makeClip GameTime.zero (Some (seconds 0.5)) 1.0f None "SlideA" Loop)
        Assert.False (Array.exists id pose.Animated)
        assertNear (v3Zero) (pose.Translations[skeleton.NodeIndices["Root"]])
        let (_, pose) = computePose 1.0 (clip "Missing")
        Assert.False (Array.exists id pose.Animated)

    [<Test>]
    let ``A mix normalizes its weights over the animations that contribute.`` () =
        Assert.AreEqual (-0.5f, (rootTranslation 1.0 (Animation.makeMix [|(1.0f, clip "SlideA"); (3.0f, clip "SlideB")|])).X)
        Assert.AreEqual (-0.5f, (rootTranslation 1.0 (Animation.makeMix [|(0.25f, clip "SlideA"); (0.75f, clip "SlideB")|])).X)
        Assert.AreEqual (1.0f, (rootTranslation 1.0 (Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Missing")|])).X)
        Assert.AreEqual (1.0f, (rootTranslation 1.0 (Animation.makeMix [|(1.0f, clip "SlideA"); (0.0f, clip "SlideB"); (-1.0f, clip "SlideB")|])).X)

    [<Test>]
    let ``A bone that a mixed animation doesn't drive counts as its bind transform.`` () =
        let animation = Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift")|]
        assertNear (v3 0.5f 0.0f 1.0f) (rootTranslation 1.0 animation)
        assertNear (v3 0.0f 1.25f 0.0f) (childTranslation 0.5 animation)

    [<Test>]
    let ``An override layer blends from its base toward its top by its weight.`` () =
        assertNear (v3 0.0f 0.0f 1.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "SlideB") None None OverrideBlend 0.5f))
        assertNear (v3 -1.0f 0.0f 0.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "SlideB") None None OverrideBlend 2.0f))
        assertNear (v3 -0.5f 0.0f 0.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "Missing") (clip "SlideB") None None OverrideBlend 0.5f))

    [<Test>]
    let ``An additive layer adds its top's change from its reference time.`` () =
        assertNear (v3 0.0f 0.0f 2.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "SlideB") None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 1.0f))
        assertNear (v3 0.5f 0.0f 2.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "SlideB") None None (AdditiveBlend (ReferenceTime (seconds 0.5))) 1.0f))
        assertNear (v3 0.5f 0.0f 2.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "SlideB") None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 0.5f))

    [<Test>]
    let ``A layer whose top contributes nothing leaves its base as it is.`` () =
        let expired = Animation.makeClip GameTime.zero (Some (seconds 0.5)) 1.0f None "SlideB" Loop
        assertNear (v3 1.0f 0.0f 2.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") expired None None OverrideBlend 1.0f))
        assertNear (v3 1.0f 0.0f 2.0f) (rootTranslation 1.0 (Animation.makeLayer (clip "SlideA") (clip "Missing") None None OverrideBlend 1.0f))

    [<Test>]
    let ``A layer's bone filter limits it to the bones it selects.`` () =
        let animation = Animation.makeLayer (clip "Lift") (clip "SlideB") None (Some (BoneSet (Set.singleton "Child"))) OverrideBlend 1.0f
        assertNear (v3Zero) (rootTranslation 1.0 animation)
        let animation = Animation.makeLayer (clip "SlideA") (clip "SlideB") None (Some (BoneWeightMap (Map.ofList [("Root", 0.25f)]))) OverrideBlend 1.0f
        assertNear (v3 0.5f 0.0f 1.5f) (rootTranslation 1.0 animation)

    [<Test>]
    let ``Bone filters give each node its weight.`` () =
        let scene = scene.Force ()
        let skeleton = scene.GetAnimationSkeleton scene.Meshes[0]
        let weightOf filter name = (skeleton.ComputeNodeWeights filter)[skeleton.NodeIndices[name]]
        Assert.AreEqual (0.5f, weightOf (BoneSubtrees (Set.singleton "Root", 1)) "Root")
        Assert.AreEqual (1.0f, weightOf (BoneSubtrees (Set.singleton "Root", 1)) "Child")
        Assert.AreEqual (1.0f, weightOf (BoneSubtrees (Set.singleton "Root", 0)) "Root")
        Assert.AreEqual (0.0f, weightOf (BoneSubtrees (Set.singleton "Child", 0)) "Root")
        Assert.AreEqual (1.0f, weightOf (BoneSet (Set.singleton "Root")) "Root")
        Assert.AreEqual (0.0f, weightOf (BoneSet (Set.singleton "Root")) "Child")
        Assert.AreEqual (0.3f, weightOf (BoneWeightMap (Map.ofList [("Child", 0.3f)])) "Child")

    [<Test>]
    let ``Clips of a sync group play at the phase of its leader.`` () =
        let synced = Animation.makeMix [|(1.0f, clipIn "G" "SlideA"); (1.0f, clipIn "G" "Lift")|]
        assertNear (v3 0.0f 1.375f 0.0f) (childTranslation 1.5 synced)
        let unsynced = Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift")|]
        assertNear (v3 0.0f 1.25f 0.0f) (childTranslation 1.5 unsynced)

    [<Test>]
    let ``Sync groups reach the tops of layers.`` () =
        Assert.AreEqual (1.75f, (childTranslation 1.5 (Animation.makeLayer (clipIn "G" "SlideA") (clipIn "G" "Lift") None None OverrideBlend 1.0f)).Y)
        Assert.AreEqual (1.5f, (childTranslation 1.5 (Animation.makeLayer (clipIn "G" "SlideA") (clip "Lift") None None OverrideBlend 1.0f)).Y)

    [<Test>]
    let ``A sync group's leader is its first clip with a known duration.`` () =
        let animation = Animation.makeLayer (Animation.makeMix [|(1.0f, clipIn "G" "Missing"); (1.0f, clipIn "G" "SlideA")|]) (clipIn "G" "Lift") None None OverrideBlend 1.0f
        Assert.AreEqual (1.75f, (childTranslation 1.5 animation).Y)
        let leader = Animation.makeMix [|(0.0f, Animation.makeClip GameTime.zero None 2.0f (Some "G") "Lift" Loop); (1.0f, clipIn "G" "SlideA")|]
        assertNear (v3 1.0f 0.0f 2.0f) (rootTranslation 0.25 leader)

    [<Test>]
    let ``Clip times follow sync groups.`` () =
        let scene = scene.Force ()
        let animation = Animation.makeLayer (clipIn "G" "SlideA") (Animation.makeMix [|(1.0f, clipIn "G" "Lift"); (1.0f, clip "MorphTall")|]) None None OverrideBlend 1.0f
        let clipTimes = scene.ComputeClipTimes (seconds 1.5, animation)
        Assert.AreEqual ([|("SlideA", 1.5); ("Lift", 0.75); ("MorphTall", 1.5)|], clipTimes)

    [<Test>]
    let ``Root motion moves the entity by the root's travel and holds the root in place.`` () =
        let scene = scene.Force ()
        let struct (skeleton, pose, motion, yaw) = scene.ComputePose (seconds 1.0, seconds 0.1, RootMotion (true, true, clip "SlideA"), scene.Meshes[0])
        assertNear (v3 0.1f 0.0f 0.2f) (motion)
        Assert.AreEqual (0.0f, yaw)
        assertNear (v3Zero) (pose.Translations[skeleton.NodeIndices["Root"]])
        let struct (_, _, motion, _) = scene.ComputePose (seconds 2.05, seconds 0.1, RootMotion (true, true, clip "SlideA"), scene.Meshes[0])
        assertNear (v3 0.1f 0.0f 0.2f) (motion)
        let struct (_, pose, motion, _) = scene.ComputePose (seconds 1.0, seconds 0.1, clip "SlideA", scene.Meshes[0])
        assertNear (v3Zero) (motion)
        assertNear (v3 1.0f 0.0f 2.0f) (pose.Translations[skeleton.NodeIndices["Root"]])

    [<Test>]
    let ``Root motion blends like the pose.`` () =
        let scene = scene.Force ()
        let rootMotion time animation = let struct (_, _, motion, _) = scene.ComputePose (seconds time, seconds 0.1, animation, scene.Meshes[0]) in motion
        assertNear (v3 0.05f 0.0f 0.1f) (rootMotion 1.0 (Animation.makeRootMotion true true (Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift")|])))
        assertNear (v3 0.05f 0.0f 0.1f) (rootMotion 1.0 (Animation.makeMix [|(1.0f, RootMotion (true, true, clip "SlideA")); (1.0f, clip "Lift")|]))
        assertNear (v3 0.025f 0.0f 0.05f) (rootMotion 1.0 (Animation.makeLayer (clip "Lift") (RootMotion (true, true, clip "SlideA")) None None OverrideBlend 0.25f))

    [<Test>]
    let ``Bone transforms are the same however often the pose pool is reused.`` () =
        let scene = scene.Force ()
        let animation = Animation.makeLayer (Animation.makeMix [|(0.3f, clipIn "G" "SlideA"); (0.7f, clipIn "G" "SlideB")|]) (clip "Lift") None (Some (BoneSubtrees (Set.singleton "Root", 1))) (AdditiveBlend (ReferenceTime (seconds 0.2))) 0.8f
        let (_, _, _, transforms, _) = scene.ComputeBoneTransforms (seconds 1.0, GameTime.zero, animation, scene.Meshes[0])
        for i in 0 .. 9 do scene.ComputeBoneTransforms (seconds (0.1 * double i), GameTime.zero, animation, scene.Meshes[0]) |> ignore
        let (_, _, _, transforms', _) = scene.ComputeBoneTransforms (seconds 1.0, GameTime.zero, animation, scene.Meshes[0])
        Assert.AreEqual (transforms, transforms')

    [<Test>]
    let ``Bone transforms skin with the model transforms of the pose.`` () =
        let scene = scene.Force ()
        let (boneIds, boneParentIds, _, transforms, _) = scene.ComputeBoneTransforms (seconds 0.5, GameTime.zero, Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift")|], scene.Meshes[0])
        Assert.AreEqual ([|-1; boneIds["Root"]|], [|boneParentIds[boneIds["Root"]]; boneParentIds[boneIds["Child"]]|])
        assertNear (v3 0.25f 0.0f 0.5f) (transforms[boneIds["Root"]].Translation)
        assertNear (v3 0.25f 1.25f 0.5f) (transforms[boneIds["Child"]].Translation)

    [<Test>]
    let ``Morph target weights compose like the pose.`` () =
        Assert.AreEqual ([|0.25f; 0.0f; 0.0f; 0.0f|], morphTargetWeights 0.25 (clip "MorphTall") Map.empty)
        Assert.AreEqual ([|0.25f; 0.25f; 0.0f; 0.0f|], morphTargetWeights 0.5 (Animation.makeMix [|(1.0f, clip "MorphTall"); (1.0f, clip "MorphWide")|]) Map.empty)
        Assert.AreEqual ([|0.25f; 0.5f; 0.0f; 0.0f|], morphTargetWeights 0.5 (Animation.makeLayer (clip "MorphWide") (clip "MorphTall") (Some (MorphTargetWeightMap (Map.ofList [("Tall", 0.5f)]))) None OverrideBlend 1.0f) Map.empty)
        Assert.AreEqual ([|0.0f; 0.5f; 0.0f; 0.0f|], morphTargetWeights 0.5 (Animation.makeLayer (clip "MorphWide") (clip "MorphTall") (Some (MorphTargetSet Set.empty)) None OverrideBlend 1.0f) Map.empty)
        Assert.AreEqual ([|0.5f; 0.5f; 0.0f; 0.0f|], morphTargetWeights 0.5 (Animation.makeLayer (clip "MorphWide") (clip "MorphTall") None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 1.0f) Map.empty)

    [<Test>]
    let ``A clip raises each notification it plays through once per pass.`` () =
        let notifications = [("SlideA", [|ClipNotification.make "Step" (seconds 0.5)|])]
        Assert.AreEqual ([|("Step", "SlideA", 1.0f)|], clipNotifications 0.6 0.2 (clip "SlideA") notifications)
        Assert.AreEqual ([||], clipNotifications 0.8 0.2 (clip "SlideA") notifications)
        Assert.AreEqual ([|("Step", "SlideA", 1.0f)|], clipNotifications 2.6 0.7 (clip "SlideA") notifications)
        Assert.AreEqual ([|("Step", "SlideA", 1.0f); ("Step", "SlideA", 1.0f)|], clipNotifications 4.4 4.0 (clip "SlideA") notifications)
        Assert.AreEqual ([||], clipNotifications 0.6 0.2 (clip "SlideB") notifications)

    [<Test>]
    let ``A clip raises a notification at its start on its first frame only.`` () =
        let notifications = [("SlideA", [|ClipNotification.make "Start" (seconds 0.0)|])]
        Assert.AreEqual ([|("Start", "SlideA", 1.0f)|], clipNotifications 0.1 0.2 (clip "SlideA") notifications)
        Assert.AreEqual ([||], clipNotifications 0.3 0.2 (clip "SlideA") notifications)

    [<Test>]
    let ``Once and bounce clips raise notifications as they play.`` () =
        let notifications = [("Lift", [|ClipNotification.make "Step" (seconds 0.25)|])]
        Assert.AreEqual ([||], clipNotifications 1.35 0.2 (Animation.once GameTime.zero None "Lift") notifications)
        Assert.AreEqual ([|("Step", "Lift", 1.0f)|], clipNotifications 1.35 0.2 (Animation.loop GameTime.zero None "Lift") notifications)
        Assert.AreEqual ([||], clipNotifications 1.35 0.2 (Animation.bounce GameTime.zero None "Lift") notifications)
        Assert.AreEqual ([|("Step", "Lift", 1.0f)|], clipNotifications 1.8 0.1 (Animation.bounce GameTime.zero None "Lift") notifications)

    [<Test>]
    let ``Clip notifications carry their clip's weight in the animation.`` () =
        let notifications = [("SlideA", [|ClipNotification.make "StepA" (seconds 0.5)|]); ("SlideB", [|ClipNotification.make "StepB" (seconds 0.5)|])]
        let mix = Animation.makeMix [|(1.0f, clip "SlideA"); (3.0f, clip "SlideB")|]
        Assert.AreEqual ([|("StepA", "SlideA", 0.25f); ("StepB", "SlideB", 0.75f)|], clipNotifications 0.6 0.2 mix notifications)
        let layer = Animation.makeLayer (clip "SlideA") (clip "SlideB") None None OverrideBlend 0.25f
        Assert.AreEqual ([|("StepA", "SlideA", 0.75f); ("StepB", "SlideB", 0.25f)|], clipNotifications 0.6 0.2 layer notifications)
        let filtered = Animation.makeLayer (clip "SlideA") (clip "SlideB") None (Some (BoneSet (Set.singleton "Root"))) OverrideBlend 0.25f
        Assert.AreEqual ([|("StepA", "SlideA", 1.0f); ("StepB", "SlideB", 0.25f)|], clipNotifications 0.6 0.2 filtered notifications)
        let missing = Animation.makeMix [|(1.0f, clip "Missing"); (1.0f, clip "SlideA")|]
        Assert.AreEqual ([|("StepA", "SlideA", 1.0f)|], clipNotifications 0.6 0.2 missing notifications)

    [<Test>]
    let ``Additive references don't raise clip notifications.`` () =
        let notifications = [("SlideA", [|ClipNotification.make "Step" (seconds 0.5)|])]
        let animation = Animation.makeLayer (clip "SlideB") (clip "Lift") None None (AdditiveBlend (ReferenceAnimation (clip "SlideA"))) 1.0f
        Assert.AreEqual ([||], clipNotifications 0.6 0.2 animation notifications)

    [<Test>]
    let ``Mirrored clips raise mirrored clip notifications.`` () =
        let notifications = [("SlideA", [|ClipNotification.make "StepLeft" (seconds 0.5)|])]
        Assert.AreEqual ([|("StepRight", "SlideA", 1.0f)|], clipNotifications 0.6 0.2 (Mirror (clip "SlideA")) notifications)
        Assert.AreEqual ([|("StepLeft", "SlideA", 1.0f)|], clipNotifications 0.6 0.2 (Mirror (Mirror (clip "SlideA"))) notifications)

    [<Test>]
    let ``Clip notifications follow sync groups.`` () =
        let notifications = [("Lift", [|ClipNotification.make "Step" (seconds 0.5)|])]
        let synced = Animation.makeMix [|(1.0f, clipIn "G" "SlideA"); (1.0f, clipIn "G" "Lift")|]
        Assert.AreEqual ([|("Step", "Lift", 0.5f)|], clipNotifications 1.1 0.2 synced notifications)
        let unsynced = Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift")|]
        Assert.AreEqual ([||], clipNotifications 1.1 0.2 unsynced notifications)

    [<Test>]
    let ``Meshes share the morph targets of the first mesh when theirs are named the same.`` () =
        let scene = scene.Value
        Assert.AreEqual (3, scene.Meshes.Count)
        Assert.IsTrue (scene.SharesMorphTargets 0)
        Assert.IsTrue (scene.SharesMorphTargets 1)
        Assert.IsFalse (scene.SharesMorphTargets 2)

    [<Test>]
    let ``Morph target weight overrides replace what the animation gives.`` () =
        Assert.AreEqual ([|0.25f; 0.7f; 0.0f; 0.0f|], morphTargetWeights 0.25 (clip "MorphTall") (Map.ofList [("Wide", 0.7f)]))
        Assert.AreEqual ([|0.9f; 0.0f; 0.0f; 0.0f|], morphTargetWeights 0.25 (clip "MorphTall") (Map.ofList [("Tall", 0.9f)]))


    [<Test>]
    let ``An additive layer can measure its change from another animation.`` () =
        let animation = Animation.makeLayer (clip "SlideA") (clip "SlideB") None None (AdditiveBlend (ReferenceAnimation (clip "SlideA"))) 1.0f
        assertNear (v3 -1.0f 0.0f 0.0f) (rootTranslation 1.0 animation)
        let animation = Animation.makeLayer (clip "Lift") (clip "SlideB") None None (AdditiveBlend (ReferenceAnimation (clip "Missing"))) 1.0f
        assertNear v3Zero (rootTranslation 1.0 animation)

    [<Test>]
    let ``A mesh additive layer changes rotations in model space.`` () =
        let rotation (pose : AnimationSkeleton * AnimationPose) name =
            let (skeleton, pose) = pose
            let mutable scale = v3One
            let mutable rotation = quatIdentity
            let mutable translation = v3Zero
            Matrix4x4.Decompose (skeleton.ComputeModelTransform (pose, skeleton.NodeIndices[name]), &scale, &rotation, &translation) |> ignore<bool>
            rotation
        let assertRotation (expected : Quaternion) (actual : Quaternion) = Assert.AreEqual (1.0f, abs (Quaternion.Dot (expected, actual)))
        let turn = Quaternion.CreateFromAxisAngle (v3Up, MathF.PI / 4.0f)
        let bend = Quaternion.CreateFromAxisAngle (v3Back, MathF.PI / 4.0f)
        let local = computePose 0.5 (Animation.makeLayer (clip "Turn") (clip "Bend") None None (AdditiveBlend (ReferenceTime (seconds 0.0))) 1.0f)
        assertRotation (turn * bend) (rotation local "Child")
        let mesh = computePose 0.5 (Animation.makeLayer (clip "Turn") (clip "Bend") None None (MeshAdditiveBlend (ReferenceTime (seconds 0.0))) 1.0f)
        assertRotation (bend * turn) (rotation mesh "Child")
        let parent = computePose 0.5 (Animation.makeLayer (clip "Lift") (clip "Turn") None None (MeshAdditiveBlend (ReferenceTime (seconds 0.0))) 1.0f)
        assertRotation turn (rotation parent "Root")
        assertRotation turn (rotation parent "Child")

    [<Test>]
    let ``Root motion extracts only the parts asked for.`` () =
        let scene = scene.Force ()
        let rootMotion translational rotational name =
            let struct (skeleton, pose, motion, yaw) = scene.ComputePose (seconds 0.5, seconds 0.1, Animation.makeRootMotion translational rotational (clip name), scene.Meshes[0])
            let root = skeleton.NodeIndices["Root"]
            (motion, yaw, pose.Translations[root], pose.Rotations[root])
        let (motion, yaw, translation, _) = rootMotion true false "SlideA"
        assertNear (v3 0.1f 0.0f 0.2f) motion
        Assert.AreEqual (0.0f, yaw)
        assertNear v3Zero translation
        let (motion, yaw, translation, _) = rootMotion false true "SlideA"
        assertNear v3Zero motion
        Assert.AreEqual (0.0f, yaw)
        assertNear (v3 0.5f 0.0f 1.0f) translation
        let (motion, yaw, _, rotation) = rootMotion false true "Turn"
        assertNear v3Zero motion
        Assert.AreEqual (MathF.PI / 20.0f, yaw)
        Assert.AreEqual (1.0f, abs (Quaternion.Dot (quatIdentity, rotation)))
        let (_, yaw, _, rotation) = rootMotion true false "Turn"
        Assert.AreEqual (0.0f, yaw)
        Assert.AreEqual (1.0f, abs (Quaternion.Dot (Quaternion.CreateFromAxisAngle (v3Up, MathF.PI / 4.0f), rotation)))

    [<Test>]
    let ``Mirror names pair left and right.`` () =
        Assert.AreEqual ("mixamorig:RightArm", AnimationSkeleton.mirrorName "mixamorig:LeftArm")
        Assert.AreEqual ("mixamorig:LeftArm", AnimationSkeleton.mirrorName "mixamorig:RightArm")
        Assert.AreEqual ("upper_arm_R", AnimationSkeleton.mirrorName "upper_arm_L")
        Assert.AreEqual ("hand.l", AnimationSkeleton.mirrorName "hand.r")
        Assert.AreEqual ("L_Foot", AnimationSkeleton.mirrorName "R_Foot")
        Assert.AreEqual ("Spine", AnimationSkeleton.mirrorName "Spine")

    [<Test>]
    let ``A mirrored animation moves each bone as its counterpart moves, mirrored.`` () =
        let (skeleton, pose) = computePose 0.5 (Mirror (clip "RaiseLeft"))
        assertNear (v3 -1.0f 0.5f 0.0f) pose.Translations[skeleton.NodeIndices["RightArm"]]
        assertNear (v3 1.0f 0.0f 0.0f) pose.Translations[skeleton.NodeIndices["LeftArm"]]
        Assert.False pose.Animated[skeleton.NodeIndices["LeftArm"]]
        assertNear (v3 -1.0f 0.0f 2.0f) (rootTranslation 1.0 (Mirror (clip "SlideA")))
        let (skeleton, pose) = computePose 0.5 (Mirror (clip "Turn"))
        Assert.AreEqual (1.0f, abs (Quaternion.Dot (Quaternion.CreateFromAxisAngle (v3Up, -MathF.PI / 4.0f), pose.Rotations[skeleton.NodeIndices["Root"]])))
        Assert.AreEqual ([|0.0f; 0.0f; 0.0f; 0.25f|], morphTargetWeights 0.25 (Mirror (clip "SmileLeft")) Map.empty)

    [<Test>]
    let ``A mirrored animation mirrors its root motion.`` () =
        let scene = scene.Force ()
        let struct (_, _, motion, _) = scene.ComputePose (seconds 1.0, seconds 0.1, Mirror (Animation.makeRootMotion true true (clip "SlideA")), scene.Meshes[0])
        assertNear (v3 -0.1f 0.0f 0.2f) motion
        let struct (_, _, _, yaw) = scene.ComputePose (seconds 0.5, seconds 0.1, Mirror (Animation.makeRootMotion true true (clip "Turn")), scene.Meshes[0])
        Assert.AreEqual (-MathF.PI / 20.0f, yaw)

    [<Test>]
    let ``A snapshot poses the nodes and morph targets it names.`` () =
        let snapshot = Snapshot (Map.ofList [("Root", Affine.make (v3 3.0f 0.0f 0.0f) quatIdentity v3One)], Map.ofList [("Wide", 0.4f)])
        assertNear (v3 3.0f 0.0f 0.0f) (rootTranslation 0.0 snapshot)
        assertNear (v3 2.0f 0.0f 1.0f) (rootTranslation 1.0 (Animation.makeLayer snapshot (clip "SlideA") None None OverrideBlend 0.5f))
        Assert.AreEqual ([|0.0f; 0.4f; 0.0f; 0.0f|], morphTargetWeights 0.0 snapshot Map.empty)
        let (_, pose) = computePose 0.0 (Snapshot (Map.ofList [("Missing", Affine.make v3Zero quatIdentity v3One)], Map.empty))
        Assert.False (Array.exists id pose.Animated)

    [<Test>]
    let ``A snapshot captured from bone transforms reproduces their pose.`` () =
        let scene = scene.Force ()
        let animation = Animation.makeMix [|(1.0f, clip "SlideA"); (1.0f, clip "Lift"); (1.0f, clip "Turn")|]
        let (_, _, _, boneTransforms, _) = scene.ComputeBoneTransforms (seconds 0.5, GameTime.zero, animation, scene.Meshes[0])
        let skeleton = scene.GetAnimationSkeleton scene.Meshes[0]
        let snapshot = Snapshot (skeleton.CaptureNodeTransforms (skeleton.ComputePose boneTransforms), Map.empty)
        let (_, _, _, boneTransforms', _) = scene.ComputeBoneTransforms (seconds 0.0, GameTime.zero, snapshot, scene.Meshes[0])
        for i in 0 .. dec boneTransforms.Length do
            assertNear boneTransforms[i].Translation boneTransforms'[i].Translation
            Assert.AreEqual (boneTransforms[i].M11, boneTransforms'[i].M11)
            Assert.AreEqual (boneTransforms[i].M13, boneTransforms'[i].M13)
        Assert.AreEqual (Map.ofList [("SmileLeft", 0.0f); ("SmileRight", 0.3f); ("Tall", 0.1f); ("Wide", 0.2f)], scene.CaptureMorphTargetWeights [|0.1f; 0.2f; 0.0f; 0.3f|])
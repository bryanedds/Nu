// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Numerics
open System.Reflection
open System.Threading
open Prime

/// Determines how an animated behavior is executed.
type [<Struct>] Playback =
    | Once
    | Loop
    | Bounce

/// Represents different repetition modes for an animated behavior.
type [<DefaultValue "[Cycle 1]">] Repetition =
    | Cycle of Cycles : int
    | Iterate of Iterations : int

/// Selects the morph targets a layer drives and how strongly, by morph target name.
type MorphTargetFilter =

    /// Exactly the named morph targets, each at full weight.
    | MorphTargetSet of MorphTargets : string Set

    /// The named morph targets, each at its given weight.
    | MorphTargetWeightMap of MorphTargetWeights : Map<string, single>

/// Selects the bones (and other nodes) of a model that a layer drives and how strongly.
type BoneFilter =

    /// Exactly the named bones, each at full weight.
    | BoneSet of Bones : string Set

    /// The named bones and all of their descendants, their weight ramping from the root down over the given number
    /// of hierarchy levels (0 for full weight from the root).
    | BoneSubtrees of Roots : string Set * FalloffDepth : int

    /// The named bones, each at its given weight.
    | BoneWeightMap of BoneWeights : Map<string, single>

/// A notification that a clip raises each time it plays through the given time into the clip.
type [<SymbolicExpansion>] ClipNotification =
    { ClipNotificationName : string
      ClipTime : GameTime }

    /// Make a clip notification value.
    static member make clipNotificationName clipTime =
        { ClipNotificationName = clipNotificationName
          ClipTime = clipTime }

/// The data of a clip notification that was raised, with the weight its clip has in the animation that played it,
/// such as for a handler to ignore the notifications of clips that barely contribute.
type ClipNotificationData =
    { ClipNotificationName : string // mirrored as the bones are when its clip plays mirrored
      ClipName : string
      ClipWeight : single }

/// Describes the animation of an animated model as an expression that composes clips into a pose, starting from the
/// bind pose wherever nothing in the expression drives a bone or morph target.
type [<DefaultValue "[Clip 0 None 1 None \"\" Loop]">] Animation =

    /// A clip of the model, played by name from its start time at its rate. In a sync group, the group's leader (its
    /// first clip with a known duration, reading mixes in order and layers base first, then top, then reference) plays
    /// on its own time and sets the phase that every other clip of the group plays at, in proportion to its own
    /// duration. Contributes nothing once its lifetime ends.
    | Clip of StartTime : GameTime * LifeTimeOpt : GameTime option * Rate : single * SyncGroupOpt : string option * Name : string * Playback : Playback

    /// A pose captured at one moment, as the local transforms of its nodes and the weights of its morph targets, by
    /// name, such as one to blend from when leaving a pose that physics or code set.
    | Snapshot of NodeTransforms : Map<string, Affine> * MorphTargetWeights : Map<string, single>

    /// A mix of animations, each with its weight, the weights normalized to sum to 1 over those contributing, where a
    /// bone or morph target that one doesn't drive counts as its bind transform or default weight.
    | Mix of Animations : (single * Animation) array

    /// An animation layered onto a base animation by blend and weight, driving only the morph targets and bones that
    /// its filters select (all of them when None). A layer that contributes nothing leaves its base as it is.
    | Layer of Base : Animation * Layer : Animation * MorphTargetFilterOpt : MorphTargetFilter option * BoneFilterOpt : BoneFilter option * Blend : AnimationBlend * Weight : single

    /// An animation mirrored across the model's left and right, each bone taking its counterpart's motion from the
    /// bind pose (see AnimationSkeleton.NodeMirrorIndices), along with its root motion.
    | Mirror of Animation

    /// An animation whose skeleton root's horizontal translation (when translational) and yaw (when rotational) move
    /// the entity rather than the pose.
    | RootMotion of Translational : bool * Rotational : bool * Animation : Animation

    /// Compute how far into its clip a clip of the given start time and rate has played at the given time, in seconds,
    /// whether or not it's still playing.
    static member computeClipTime (time : GameTime) (startTime : GameTime) (rate : single) =
        let localTime = time - startTime
        let localTime = max 0.0 localTime.Seconds
        localTime * double rate

    /// Compute how far into its clip a clip of the given start time, lifetime, and rate has played at the given time,
    /// in seconds, if it's still playing.
    static member tryComputeClipTime (time : GameTime) (startTime : GameTime) (lifeTimeOpt : GameTime option) (rate : single) =
        let localTime = time - startTime
        let localTime = max 0.0 localTime.Seconds
        let playing = match lifeTimeOpt with Some lifeTime -> localTime < lifeTime.Seconds | None -> true
        if playing then ValueSome (Animation.computeClipTime time startTime rate) else ValueNone

    /// Attempt to find the first clip in an animation that satisfies the given predicate, reading mixes in order and
    /// layers base first, then top, then reference.
    static member tryFindClip (predicate : Animation -> bool) (animation : Animation) =
        match animation with
        | Clip _ -> if predicate animation then ValueSome animation else ValueNone
        | Snapshot _ -> ValueNone
        | Mix animations ->
            let mutable found = ValueNone
            let mutable i = 0
            while found.IsNone && i < animations.Length do
                found <- Animation.tryFindClip predicate (snd animations[i])
                i <- inc i
            found
        | Layer (baseAnimation, layerAnimation, _, _, blend, _) ->
            match Animation.tryFindClip predicate baseAnimation with
            | ValueSome clip -> ValueSome clip
            | ValueNone ->
                match Animation.tryFindClip predicate layerAnimation with
                | ValueSome clip -> ValueSome clip
                | ValueNone ->
                    match blend with
                    | AdditiveBlend (ReferenceAnimation referenceAnimation)
                    | MeshAdditiveBlend (ReferenceAnimation referenceAnimation) -> Animation.tryFindClip predicate referenceAnimation
                    | OverrideBlend | AdditiveBlend (ReferenceTime _) | MeshAdditiveBlend (ReferenceTime _) -> ValueNone
        | Mirror animation -> Animation.tryFindClip predicate animation
        | RootMotion (_, _, animation) -> Animation.tryFindClip predicate animation

    /// Map each clip in an animation.
    static member mapClips (mapper : Animation -> Animation) (animation : Animation) =
        let mapReference reference =
            match reference with
            | ReferenceTime _ -> reference
            | ReferenceAnimation referenceAnimation -> ReferenceAnimation (Animation.mapClips mapper referenceAnimation)
        match animation with
        | Clip _ -> mapper animation
        | Snapshot _ -> animation
        | Mix animations -> Mix (Array.map (fun (weight, animation) -> (weight, Animation.mapClips mapper animation)) animations)
        | Layer (baseAnimation, layerAnimation, morphTargetFilterOpt, boneFilterOpt, blend, weight) ->
            let blend =
                match blend with
                | OverrideBlend -> OverrideBlend
                | AdditiveBlend reference -> AdditiveBlend (mapReference reference)
                | MeshAdditiveBlend reference -> MeshAdditiveBlend (mapReference reference)
            Layer (Animation.mapClips mapper baseAnimation, Animation.mapClips mapper layerAnimation, morphTargetFilterOpt, boneFilterOpt, blend, weight)
        | Mirror animation -> Mirror (Animation.mapClips mapper animation)
        | RootMotion (translational, rotational, animation) -> RootMotion (translational, rotational, Animation.mapClips mapper animation)

    /// Make a clip animation value.
    static member makeClip startTime lifeTimeOpt rate syncGroupOpt name playback =
        Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, name, playback)

    /// Make a snapshot animation value.
    static member makeSnapshot nodeTransforms morphTargetWeights =
        Snapshot (nodeTransforms, morphTargetWeights)

    /// Make a mix animation value.
    static member makeMix animations =
        Mix animations

    /// Make a layer animation value.
    static member makeLayer baseAnimation layerAnimation morphTargetFilterOpt boneFilterOpt blend weight =
        Layer (baseAnimation, layerAnimation, morphTargetFilterOpt, boneFilterOpt, blend, weight)

    /// Make a mirror animation value.
    static member makeMirror animation =
        Mirror animation

    /// Make a root motion animation value.
    static member makeRootMotion translational rotational animation =
        RootMotion (translational, rotational, animation)

    /// The default animation value, a loop of the unnamed clip at rate 1.
    static member defaultAnimation =
        Animation.makeClip GameTime.zero None 1.0f None "" Loop

    /// Make a play-once clip animation value outside any sync group.
    static member once startTime lifeTimeOpt name =
        Animation.makeClip startTime lifeTimeOpt 1.0f None name Once

    /// Make a looping clip animation value outside any sync group.
    static member loop startTime lifeTimeOpt name =
        Animation.makeClip startTime lifeTimeOpt 1.0f None name Loop

    /// Make a bouncing clip animation value outside any sync group.
    static member bounce startTime lifeTimeOpt name =
        Animation.makeClip startTime lifeTimeOpt 1.0f None name Bounce

/// Determines how a layer combines with its base.
and AnimationBlend =

    /// Blends from the base's pose toward the layer's pose by its weight, so a weight of 1 replaces it.
    | OverrideBlend

    /// Adds the layer's change from its reference to the base's pose, scaled by its weight, in each bone's local
    /// space.
    | AdditiveBlend of Reference : AdditiveReference

    /// Adds the layer's change from its reference to the base's pose, scaled by its weight, with rotations in the
    /// model's space, so that a change such as an aim keeps its direction whatever the base's pose. Translations and
    /// scalings add in each bone's local space.
    | MeshAdditiveBlend of Reference : AdditiveReference

/// The pose that an additive layer's change is measured from.
and AdditiveReference =

    /// The layer's own pose at the given time into its clips (0 for their first key frames).
    | ReferenceTime of ClipTime : GameTime

    /// The pose of the given animation, such as a centered aim for a set of aim poses.
    | ReferenceAnimation of Animation : Animation

/// The morph target weights of an animated model's first mesh (applying to every mesh sharing its morph targets), along
/// with which of them are animated, where an unanimated weight keeps its morph target's default.
type [<NoEquality; NoComparison>] MorphTargetPose =
    { Weights : single array
      Animated : bool array }

    /// Copy a morph target pose.
    static member copy (pose : MorphTargetPose) =
        { Weights = Array.copy pose.Weights
          Animated = Array.copy pose.Animated }

    /// Blend a source pose onto a target pose as the next part of a normalized mix, moving every weight toward the
    /// source's by the given share (the part's weight over the total weight of the parts so far), an unanimated weight
    /// counting as its morph target's default.
    static member blendMix (share : single) (source : MorphTargetPose) (target : MorphTargetPose) =
        for i in 0 .. dec target.Weights.Length do
            target.Weights[i] <- target.Weights[i] + (source.Weights[i] - target.Weights[i]) * share
            if source.Animated[i] then target.Animated[i] <- true

    /// Blend the animated weights of a source pose onto a target pose, moving each toward the source's by the given
    /// weight times its morph target's weight (all 1 when the morph target weights are null), at most fully.
    static member blendOverride (weight : single) (morphTargetWeights : single array) (source : MorphTargetPose) (target : MorphTargetPose) =
        for i in 0 .. dec target.Weights.Length do
            if source.Animated[i] then
                let influence = if isNull morphTargetWeights then weight else weight * morphTargetWeights[i]
                if influence > 0.0f then
                    let influence = min 1.0f influence
                    target.Weights[i] <- target.Weights[i] + (source.Weights[i] - target.Weights[i]) * influence
                    target.Animated[i] <- true

    /// Blend the animated weights of a source pose onto a target pose, adding each one's change from the reference pose
    /// (such as the layer's pose at its reference time) scaled by the given weight times its morph target's weight
    /// (all 1 when the morph target weights are null).
    static member blendAdditive (weight : single) (morphTargetWeights : single array) (source : MorphTargetPose) (reference : MorphTargetPose) (target : MorphTargetPose) =
        for i in 0 .. dec target.Weights.Length do
            if source.Animated[i] then
                let influence = if isNull morphTargetWeights then weight else weight * morphTargetWeights[i]
                if influence <> 0.0f then
                    target.Weights[i] <- target.Weights[i] + (source.Weights[i] - reference.Weights[i]) * influence
                    target.Animated[i] <- true

/// The local transforms of an animation skeleton's nodes as translations, rotations, and scalings, along with which of
/// them are animated, where an unanimated node keeps its exact bind transform.
type [<NoEquality; NoComparison>] AnimationPose =
    { Translations : Vector3 array
      Rotations : Quaternion array
      Scalings : Vector3 array
      Animated : bool array }

    /// Copy a pose.
    static member copy (pose : AnimationPose) =
        { Translations = Array.copy pose.Translations
          Rotations = Array.copy pose.Rotations
          Scalings = Array.copy pose.Scalings
          Animated = Array.copy pose.Animated }

    /// Copy a source pose into a target pose of the same skeleton.
    static member copyTo (source : AnimationPose) (target : AnimationPose) =
        Array.blit source.Translations 0 target.Translations 0 source.Translations.Length
        Array.blit source.Rotations 0 target.Rotations 0 source.Rotations.Length
        Array.blit source.Scalings 0 target.Scalings 0 source.Scalings.Length
        Array.blit source.Animated 0 target.Animated 0 source.Animated.Length

    /// Blend a source pose onto a target pose as the next part of a normalized mix, moving every node toward the
    /// source's by the given share (the part's weight over the total weight of the parts so far), an unanimated node
    /// counting as its bind transform.
    static member blendMix (share : single) (source : AnimationPose) (target : AnimationPose) =
        for i in 0 .. dec target.Animated.Length do
            target.Translations[i] <- Vector3.Lerp (target.Translations[i], source.Translations[i], share)
            target.Rotations[i] <- Quaternion.Slerp (target.Rotations[i], source.Rotations[i], share)
            target.Scalings[i] <- Vector3.Lerp (target.Scalings[i], source.Scalings[i], share)
            if source.Animated[i] then target.Animated[i] <- true

    /// Blend the animated nodes of a source pose onto a target pose, moving each toward the source's by the given
    /// weight times its node's weight (all 1 when the node weights are null), at most fully.
    static member blendOverride (weight : single) (nodeWeights : single array) (source : AnimationPose) (target : AnimationPose) =
        for i in 0 .. dec target.Animated.Length do
            if source.Animated[i] then
                let influence = if isNull nodeWeights then weight else weight * nodeWeights[i]
                if influence > 0.0f then
                    let influence = min 1.0f influence
                    target.Translations[i] <- Vector3.Lerp (target.Translations[i], source.Translations[i], influence)
                    target.Rotations[i] <- Quaternion.Slerp (target.Rotations[i], source.Rotations[i], influence)
                    target.Scalings[i] <- Vector3.Lerp (target.Scalings[i], source.Scalings[i], influence)
                    target.Animated[i] <- true

    /// Blend the animated nodes of a source pose onto a target pose, adding each one's change from the reference pose
    /// (such as the layer's pose at its reference time) scaled by the given weight times its node's weight (all 1 when
    /// the node weights are null).
    static member blendAdditive (weight : single) (nodeWeights : single array) (source : AnimationPose) (reference : AnimationPose) (target : AnimationPose) =
        for i in 0 .. dec target.Animated.Length do
            if source.Animated[i] then
                let influence = if isNull nodeWeights then weight else weight * nodeWeights[i]
                if influence <> 0.0f then
                    let rotationChange = Quaternion.Normalize (source.Rotations[i] * Quaternion.Conjugate reference.Rotations[i])
                    let scalingReference = reference.Scalings[i]
                    let scalingChange =
                        v3
                            (if scalingReference.X <> 0.0f then source.Scalings[i].X / scalingReference.X else 1.0f)
                            (if scalingReference.Y <> 0.0f then source.Scalings[i].Y / scalingReference.Y else 1.0f)
                            (if scalingReference.Z <> 0.0f then source.Scalings[i].Z / scalingReference.Z else 1.0f)
                    target.Translations[i] <- target.Translations[i] + (source.Translations[i] - reference.Translations[i]) * influence
                    target.Rotations[i] <- Quaternion.Normalize (Quaternion.Slerp (quatIdentity, rotationChange, influence) * target.Rotations[i])
                    target.Scalings[i] <- target.Scalings[i] * Vector3.Lerp (v3One, scalingChange, influence)
                    target.Animated[i] <- true

    /// Blend the animated nodes of a source pose onto a target pose, adding each one's change from the reference pose
    /// (such as the layer's pose at its reference time) scaled by the given weight times its node's weight (all 1 when
    /// the node weights are null), with rotations changed in model space through the given node parent indices (each
    /// node coming after its parent), and translations and scalings changed in each node's local space.
    static member blendAdditiveMesh (weight : single) (nodeWeights : single array) (nodeParentIndices : int array) (source : AnimationPose) (reference : AnimationPose) (target : AnimationPose) =
        let nodeCount = target.Animated.Length
        let sourceRotations = Array.zeroCreate<Quaternion> nodeCount // in model space, as are those below
        let referenceRotations = Array.zeroCreate<Quaternion> nodeCount
        let targetRotations = Array.zeroCreate<Quaternion> nodeCount
        let targetRotationsBlended = Array.zeroCreate<Quaternion> nodeCount
        for i in 0 .. dec nodeCount do
            let parentIndex = nodeParentIndices[i]
            let parentRotation (rotations : Quaternion array) = if parentIndex >= 0 then rotations[parentIndex] else quatIdentity
            sourceRotations[i] <- parentRotation sourceRotations * source.Rotations[i]
            referenceRotations[i] <- parentRotation referenceRotations * reference.Rotations[i]
            targetRotations[i] <- parentRotation targetRotations * target.Rotations[i]
            let influence = if not source.Animated[i] then 0.0f elif isNull nodeWeights then weight else weight * nodeWeights[i]
            if influence <> 0.0f then
                let rotationChange = Quaternion.Normalize (sourceRotations[i] * Quaternion.Conjugate referenceRotations[i])
                targetRotationsBlended[i] <- Quaternion.Normalize (Quaternion.Slerp (quatIdentity, rotationChange, influence) * targetRotations[i])
                let scalingReference = reference.Scalings[i]
                let scalingChange =
                    v3
                        (if scalingReference.X <> 0.0f then source.Scalings[i].X / scalingReference.X else 1.0f)
                        (if scalingReference.Y <> 0.0f then source.Scalings[i].Y / scalingReference.Y else 1.0f)
                        (if scalingReference.Z <> 0.0f then source.Scalings[i].Z / scalingReference.Z else 1.0f)
                target.Translations[i] <- target.Translations[i] + (source.Translations[i] - reference.Translations[i]) * influence
                target.Rotations[i] <- Quaternion.Normalize (Quaternion.Conjugate (parentRotation targetRotationsBlended) * targetRotationsBlended[i])
                target.Scalings[i] <- target.Scalings[i] * Vector3.Lerp (v3One, scalingChange, influence)
                target.Animated[i] <- true
            else targetRotationsBlended[i] <- parentRotation targetRotationsBlended * target.Rotations[i]

/// The node hierarchy of an animated model's mesh and the bones among its nodes, in which each node comes after its
/// parent.
type [<NoEquality; NoComparison>] AnimationSkeleton =
    { NodeNames : string array
      NodeIndices : Dictionary<string, int>
      NodeParentIndices : int array // -1 for the root node
      NodeMirrorIndices : int array // the node on the other side of the model, or the node itself (see mirrorName)
      NodeTransforms : Matrix4x4 array // the bind transform of each node, relative to its parent
      NodeModelTransforms : Matrix4x4 array // the bind transform of each node in model space
      BindPose : AnimationPose // the bind transforms decomposed, none of them animated
      BoneIds : Dictionary<string, int>
      BoneNodeIndices : int array
      BoneParentIds : int array // -1 for a skeleton's root bone
      BoneOffsets : Matrix4x4 array
      NodeWeightsCached : ConcurrentDictionary<BoneFilter, single array>
      PosesPooled : ConcurrentBag<AnimationPose> }

    /// Make a pose of the skeleton in its bind pose, none of its nodes animated.
    member this.MakePose () =
        AnimationPose.copy this.BindPose

    /// Rent a pose of the skeleton in its bind pose, none of its nodes animated, from its pool of poses, to give back
    /// with ReturnPose once done with it.
    /// Thread-safe.
    member this.RentPose () =
        let mutable pose = Unchecked.defaultof<_>
        if this.PosesPooled.TryTake &pose then
            AnimationPose.copyTo this.BindPose pose
            pose
        else this.MakePose ()

    /// Return a rented pose to the skeleton's pool of poses.
    /// Thread-safe.
    member this.ReturnPose (pose : AnimationPose) =
        this.PosesPooled.Add pose

    /// Compute the weight of each node that a bone filter gives.
    /// Thread-safe.
    member this.ComputeNodeWeights (boneFilter : BoneFilter) =
        this.NodeWeightsCached.GetOrAdd (boneFilter, fun boneFilter ->
            let nodeWeights = Array.zeroCreate<single> this.NodeNames.Length
            match boneFilter with
            | BoneSet bones ->
                for i in 0 .. dec nodeWeights.Length do
                    if bones.Contains this.NodeNames[i] then nodeWeights[i] <- 1.0f
            | BoneSubtrees (roots, falloffDepth) ->
                let depths = Array.create nodeWeights.Length -1 // depth below the nearest root, -1 outside any subtree
                for i in 0 .. dec nodeWeights.Length do
                    let parentIndex = this.NodeParentIndices[i]
                    depths[i] <-
                        if parentIndex >= 0 && depths[parentIndex] >= 0 then inc depths[parentIndex]
                        elif roots.Contains this.NodeNames[i] then 0
                        else -1
                    if depths[i] >= 0 then
                        nodeWeights[i] <- if falloffDepth > 0 then min 1.0f (single (inc depths[i]) / single (inc falloffDepth)) else 1.0f
            | BoneWeightMap boneWeights ->
                for i in 0 .. dec nodeWeights.Length do
                    match boneWeights.TryGetValue this.NodeNames[i] with
                    | (true, weight) -> nodeWeights[i] <- weight
                    | (false, _) -> ()
            nodeWeights)

    /// Compute the transform of the given node relative to its parent in the given pose.
    member this.ComputeLocalTransform (pose : AnimationPose, nodeIndex : int) =
        if pose.Animated[nodeIndex] then
            Matrix4x4.CreateScale pose.Scalings[nodeIndex] *
            Matrix4x4.CreateFromQuaternion pose.Rotations[nodeIndex] *
            Matrix4x4.CreateTranslation pose.Translations[nodeIndex]
        else this.NodeTransforms[nodeIndex]

    /// Compute the model space transform of the given node in the given pose.
    member this.ComputeModelTransform (pose : AnimationPose, nodeIndex : int) =
        let mutable modelTransform = m4Identity
        let mutable i = nodeIndex
        while i >= 0 do
            modelTransform <- modelTransform * this.ComputeLocalTransform (pose, i)
            i <- this.NodeParentIndices[i]
        modelTransform

    /// Compute the model space transform of each node in the given pose.
    member this.ComputeModelTransforms (pose : AnimationPose) =
        let modelTransforms = Array.zeroCreate<Matrix4x4> this.NodeNames.Length
        for i in 0 .. dec modelTransforms.Length do
            let localTransform = this.ComputeLocalTransform (pose, i)
            let parentIndex = this.NodeParentIndices[i]
            modelTransforms[i] <- if parentIndex >= 0 then localTransform * modelTransforms[parentIndex] else localTransform
        modelTransforms

    /// Compute the skinning transform of each bone in the given pose, ready to render.
    member this.ComputeBoneTransforms (pose : AnimationPose) =
        let modelTransforms = this.ComputeModelTransforms pose
        Array.init this.BoneOffsets.Length (fun boneId -> this.BoneOffsets[boneId] * modelTransforms[this.BoneNodeIndices[boneId]])

    /// Compute the pose whose bones give the given skinning transforms (such as those that physics or code set), its
    /// other nodes keeping their bind transforms.
    member this.ComputePose (boneTransforms : Matrix4x4 array) =
        let pose = this.MakePose ()
        let modelTransforms = Array.copy this.NodeModelTransforms
        for boneId in 0 .. dec (min boneTransforms.Length this.BoneOffsets.Length) do
            let mutable boneOffsetInverse = m4Identity
            if Matrix4x4.Invert (this.BoneOffsets[boneId], &boneOffsetInverse) then
                modelTransforms[this.BoneNodeIndices[boneId]] <- boneOffsetInverse * boneTransforms[boneId]
        for boneId in 0 .. dec (min boneTransforms.Length this.BoneOffsets.Length) do
            let nodeIndex = this.BoneNodeIndices[boneId]
            let parentIndex = this.NodeParentIndices[nodeIndex]
            let mutable parentTransformInverse = m4Identity
            if parentIndex < 0 || Matrix4x4.Invert (modelTransforms[parentIndex], &parentTransformInverse) then
                let localTransform = if parentIndex >= 0 then modelTransforms[nodeIndex] * parentTransformInverse else modelTransforms[nodeIndex]
                let mutable scaling = v3One
                let mutable rotation = quatIdentity
                let mutable translation = v3Zero
                if Matrix4x4.Decompose (localTransform, &scaling, &rotation, &translation) then
                    pose.Translations[nodeIndex] <- translation
                    pose.Rotations[nodeIndex] <- rotation
                    pose.Scalings[nodeIndex] <- scaling
                    pose.Animated[nodeIndex] <- true
        pose

    /// Capture the local transforms of the animated nodes of the given pose, by node name.
    member this.CaptureNodeTransforms (pose : AnimationPose) =
        let mutable nodeTransforms = Map.empty
        for i in 0 .. dec this.NodeNames.Length do
            if pose.Animated[i] then
                nodeTransforms <- Map.add this.NodeNames[i] (Affine.make pose.Translations[i] pose.Rotations[i] pose.Scalings[i]) nodeTransforms
        nodeTransforms

    /// Attempt to apply the given local transforms of nodes, by name, to a pose, marking the nodes it sets as
    /// animated, returning whether it set any.
    member this.TryApplyNodeTransforms (nodeTransforms : Map<string, Affine>, pose : AnimationPose) =
        let mutable applied = false
        for entry in nodeTransforms do
            match this.NodeIndices.TryGetValue entry.Key with
            | (true, nodeIndex) ->
                pose.Translations[nodeIndex] <- entry.Value.Translation
                pose.Rotations[nodeIndex] <- entry.Value.Rotation
                pose.Scalings[nodeIndex] <- entry.Value.Scale
                pose.Animated[nodeIndex] <- true
                applied <- true
            | (false, _) -> ()
        applied

    /// Mirror a pose across the model's left and right (its x axis in model space) in place, each node taking its
    /// mirror node's change from the bind pose in model space, mirrored.
    member this.MirrorPose (pose : AnimationPose) =
        let sourceModelTransforms = this.ComputeModelTransforms pose
        let sourceAnimated = Array.copy pose.Animated
        let mirroredModelTransforms = Array.zeroCreate<Matrix4x4> this.NodeNames.Length
        for i in 0 .. dec this.NodeNames.Length do
            let mirrorIndex = this.NodeMirrorIndices[i]
            let parentIndex = this.NodeParentIndices[i]
            let parentTransform = if parentIndex >= 0 then mirroredModelTransforms[parentIndex] else m4Identity
            if sourceAnimated[mirrorIndex] then

                // mirror the mirror node's change from the bind pose in model space onto this node's bind transform
                let decompose (transform : Matrix4x4) =
                    let mutable scaling = v3One
                    let mutable rotation = quatIdentity
                    let mutable translation = v3Zero
                    Matrix4x4.Decompose (transform, &scaling, &rotation, &translation) |> ignore<bool>
                    struct (scaling, rotation, translation)
                let struct (scaling, rotationMirror, translationMirror) = decompose sourceModelTransforms[mirrorIndex]
                let struct (_, rotationMirrorBind, translationMirrorBind) = decompose this.NodeModelTransforms[mirrorIndex]
                let struct (_, rotationBind, translationBind) = decompose this.NodeModelTransforms[i]
                let rotationChange = rotationMirror * Quaternion.Conjugate rotationMirrorBind
                let rotationChangeMirrored = Quaternion (rotationChange.X, -rotationChange.Y, -rotationChange.Z, rotationChange.W)
                let rotation = Quaternion.Normalize (rotationChangeMirrored * rotationBind)
                let translationChange = translationMirror - translationMirrorBind
                let translation = translationBind + translationChange.WithX -translationChange.X
                let modelTransform = Matrix4x4.CreateScale scaling * Matrix4x4.CreateFromQuaternion rotation * Matrix4x4.CreateTranslation translation
                mirroredModelTransforms[i] <- modelTransform

                // convert it back to a local transform
                let mutable parentTransformInverse = m4Identity
                Matrix4x4.Invert (parentTransform, &parentTransformInverse) |> ignore<bool>
                let struct (scalingLocal, rotationLocal, translationLocal) = decompose (modelTransform * parentTransformInverse)
                pose.Translations[i] <- translationLocal
                pose.Rotations[i] <- rotationLocal
                pose.Scalings[i] <- scalingLocal
                pose.Animated[i] <- true

            else

                // a node whose mirror node is unanimated takes its bind transform
                pose.Translations[i] <- this.BindPose.Translations[i]
                pose.Rotations[i] <- this.BindPose.Rotations[i]
                pose.Scalings[i] <- this.BindPose.Scalings[i]
                pose.Animated[i] <- false
                mirroredModelTransforms[i] <- this.NodeTransforms[i] * parentTransform

    /// The name of the node or morph target on the other side of a model from the named one, found by swapping Left
    /// and Right (in any case), or else the side suffixes _L and _R, .L and .R, and the side prefixes L_ and R_ (in
    /// either case), or else the name itself.
    static member mirrorName (name : string) =
        let swap (left : string) (right : string) =
            if name.Contains left then ValueSome (name.Replace (left, right))
            elif name.Contains right then ValueSome (name.Replace (right, left))
            else ValueNone
        let swapEnd (left : string) (right : string) =
            if name.EndsWith left then ValueSome (name.Substring (0, name.Length - left.Length) + right)
            elif name.EndsWith right then ValueSome (name.Substring (0, name.Length - right.Length) + left)
            else ValueNone
        let swapStart (left : string) (right : string) =
            if name.StartsWith left then ValueSome (right + name.Substring left.Length)
            elif name.StartsWith right then ValueSome (left + name.Substring right.Length)
            else ValueNone
        let swaps =
            [|fun () -> swap "Left" "Right"
              fun () -> swap "left" "right"
              fun () -> swap "LEFT" "RIGHT"
              fun () -> swapEnd "_L" "_R"
              fun () -> swapEnd "_l" "_r"
              fun () -> swapEnd ".L" ".R"
              fun () -> swapEnd ".l" ".r"
              fun () -> swapStart "L_" "R_"
              fun () -> swapStart "l_" "r_"|]
        let mutable mirrored = ValueNone
        let mutable i = 0
        while mirrored.IsNone && i < swaps.Length do
            mirrored <- swaps[i] ()
            i <- inc i
        match mirrored with
        | ValueSome mirrored -> mirrored
        | ValueNone -> name

/// Specifies the type of desired fragment depth testing.
type [<Struct>] DepthTest =
    | LessThanTest
    | LessThanOrEqualTest
    | EqualTest
    | GreaterThanOrEqualTest
    | GreaterThanTest
    | NeverPassTest
    | AlwaysPassTest

/// The type of rendering used on a surface (for use by the higher-level engine API).
type RenderStyle =
    | Deferred
    | Forward of Subsort : single * Sort : single

/// The shape of a navigation body (includes both 2d and 3d representations, with some cases unsupported depending on
/// the dimensionality of the system utilizing it).
type [<Struct>] NavShape =
    | EmptyNavShape
    | BoundsNavShape
    | ContourNavShape

/// Additional assimp functionality.
/// Intentionally prevents the original Assimp namespace from being opened.
[<RequireQualifiedAccess>]
module Assimp =

    /// Convert a matrix from an Assimp representation to Nu's.
    let ExportMatrix (m : Assimp.Matrix4x4) =
        Matrix4x4
            (m.A1, m.B1, m.C1, m.D1,
             m.A2, m.B2, m.C2, m.D2,
             m.A3, m.B3, m.C3, m.D3,
             m.A4, m.B4, m.C4, m.D4)

    let internal ComputeMorphTargetKeyFrameIndex (animationTime : double, keys : Assimp.MeshMorphKey array) =
        let last = dec keys.Length
        let mutable low = 0
        let mutable high = last
        let mutable found = false
        let mutable i = 0
        while low <= high && not found do
            let mid = (low + high) / 2
            if mid < last then
                let midTime = keys[inc mid].Time
                if animationTime < midTime then high <- mid - 1
                elif animationTime > midTime then low <- mid + 1
                else found <- true; i <- mid
            else found <- true; i <- last
        if not found then
            i <- if animationTime < keys[inc low].Time then low else dec low
        i

    let internal ComputePositionKeyFrameIndex (animationTime : double, keys : Assimp.VectorKey array) =
        let last = dec keys.Length
        let mutable low = 0
        let mutable high = last
        let mutable found = false
        let mutable i = 0
        while low <= high && not found do
            let mid = (low + high) / 2
            if mid < last then
                let midTime = keys[inc mid].Time
                if animationTime < midTime then high <- mid - 1
                elif animationTime > midTime then low <- mid + 1
                else found <- true; i <- mid
            else found <- true; i <- last
        if not found then
            i <- if animationTime < keys[inc low].Time then low else dec low
        i

    let internal ComputeRotationKeyFrameIndex (animationTime : double, keys : Assimp.QuaternionKey array) =
        let last = dec keys.Length
        let mutable low = 0
        let mutable high = last
        let mutable found = false
        let mutable i = 0
        while low <= high && not found do
            let mid = (low + high) / 2
            if mid < last then
                let midTime = keys[inc mid].Time
                if animationTime < midTime then high <- mid - 1
                elif animationTime > midTime then low <- mid + 1
                else found <- true; i <- mid
            else found <- true; i <- last
        if not found then
            i <- if animationTime < keys[inc low].Time then low else dec low
        i

    let internal ComputeScalingKeyFrameIndex (animationTime : double, keys : Assimp.VectorKey array) =
        let last = dec keys.Length
        let mutable low = 0
        let mutable high = last
        let mutable found = false
        let mutable i = 0
        while low <= high && not found do
            let mid = (low + high) / 2
            if mid < last then
                let midTime = keys[inc mid].Time
                if animationTime < midTime then high <- mid - 1
                elif animationTime > midTime then low <- mid + 1
                else found <- true; i <- mid
            else found <- true; i <- last
        if not found then
            i <- if animationTime < keys[inc low].Time then low else dec low
        i

    /// Compute the index of the key frame after the given one, wrapping from the last to the first when wrapping, and
    /// otherwise holding the last.
    let private ComputeKeyFrameIndexNext (keyIndex : int, keyCount : int, wrap : bool) =
        if keyIndex < dec keyCount then inc keyIndex
        elif wrap then 0
        else keyIndex

    /// Compute how far the given animation time lies from one key frame toward the next, from 0 to 1, where a next key
    /// frame that's earlier than the current one is reached by wrapping around the animation's duration.
    let private ComputeKeyFrameProgress (animationTime : double, keyTime : double, keyTimeNext : double, duration : double) =
        let deltaTime = if keyTimeNext > keyTime then keyTimeNext - keyTime else duration - keyTime + keyTimeNext
        if deltaTime > 0.0
        then (animationTime - keyTime) / deltaTime |> max 0.0 |> min 1.0
        else 0.0

    /// Interpolate the weights of the morph targets that the given keys animate into the given weights.
    let internal InterpolateMorphTargetWeights (animationTime : double, duration : double, wrap : bool, morphKeys : Assimp.MeshMorphKey array, weights : single array) =
        let morphIndex = if morphKeys.Length <> 1 then ComputeMorphTargetKeyFrameIndex (animationTime, morphKeys) else 0
        let morphIndexNext = if morphKeys.Length <> 1 then ComputeKeyFrameIndexNext (morphIndex, morphKeys.Length, wrap) else 0
        let morphKey = morphKeys[morphIndex]
        let morphKeyNext = morphKeys[morphIndexNext]
        let factor = ComputeKeyFrameProgress (animationTime, morphKey.Time, morphKeyNext.Time, duration)
        Array.fill weights 0 weights.Length 0.0f
        for i in 0 .. dec morphKey.Values.Count do
            let target = int morphKey.Values[i]
            if target < weights.Length then weights[target] <- single (double morphKey.Weights[i] * (1.0 - factor))
        for i in 0 .. dec morphKeyNext.Values.Count do
            let target = int morphKeyNext.Values[i]
            if target < weights.Length then weights[target] <- weights[target] + single (double morphKeyNext.Weights[i] * factor)

    let internal InterpolatePosition (animationTime : double, duration : double, wrap : bool, positionKeys : Assimp.VectorKey array) =
        if positionKeys.Length <> 1 then
            let positionIndex = ComputePositionKeyFrameIndex (animationTime, positionKeys)
            let positionIndexNext = ComputeKeyFrameIndexNext (positionIndex, positionKeys.Length, wrap)
            let positionKey = positionKeys[positionIndex]
            let positionKeyNext = positionKeys[positionIndexNext]
            let factor = ComputeKeyFrameProgress (animationTime, positionKey.Time, positionKeyNext.Time, duration)
            let start = positionKey.Value
            let stop = positionKeyNext.Value
            let delta = stop - start
            start + single factor * delta
        else positionKeys[0].Value

    let internal InterpolateRotation (animationTime : double, duration : double, wrap : bool, rotationKeys : Assimp.QuaternionKey array) =
        if rotationKeys.Length <> 1 then
            let rotationIndex = ComputeRotationKeyFrameIndex (animationTime, rotationKeys)
            let rotationIndexNext = ComputeKeyFrameIndexNext (rotationIndex, rotationKeys.Length, wrap)
            let rotationKey = rotationKeys[rotationIndex]
            let rotationKeyNext = rotationKeys[rotationIndexNext]
            let factor = ComputeKeyFrameProgress (animationTime, rotationKey.Time, rotationKeyNext.Time, duration)
            let startRotation = rotationKey.Value
            let stopRotation = rotationKeyNext.Value
            let result = Assimp.Quaternion.Slerp (startRotation, stopRotation, single factor)
            result.Normalize ()
            result
        else rotationKeys[0].Value

    let internal InterpolateScaling (animationTime : double, duration : double, wrap : bool, scalingKeys : Assimp.VectorKey array) =
        if scalingKeys.Length <> 1 then
            let scalingIndex = ComputeScalingKeyFrameIndex (animationTime, scalingKeys)
            let scalingIndexNext = ComputeKeyFrameIndexNext (scalingIndex, scalingKeys.Length, wrap)
            let scalingKey = scalingKeys[scalingIndex]
            let scalingKeyNext = scalingKeys[scalingIndexNext]
            let factor = ComputeKeyFrameProgress (animationTime, scalingKey.Time, scalingKeyNext.Time, duration)
            let start = scalingKey.Value
            let stop = scalingKeyNext.Value
            let delta = stop - start
            start + single factor * delta
        else scalingKeys[0].Value

    /// Count how many times a clip of the given duration and playback plays through the given clip time as its
    /// (unwrapped) clip time goes from the previous one to the current one, counting a crossing at the previous clip
    /// time but not at the current one so that each crossing counts in exactly one of a run of consecutive spans.
    let internal CountClipTimeCrossings (clipTimePrevious : double, clipTime : double, notificationClipTime : double, duration : double, playback : Playback) =
        let countCrossings (notificationTime : double) (period : double) =
            if period > 0.0 then
                if clipTime >= clipTimePrevious
                then int (ceil ((clipTime - notificationTime) / period) - ceil ((clipTimePrevious - notificationTime) / period))
                else int (floor ((clipTimePrevious - notificationTime) / period) - floor ((clipTime - notificationTime) / period))
            elif clipTime >= clipTimePrevious then
                if clipTimePrevious <= notificationTime && notificationTime < clipTime then 1 else 0
            elif clipTime < notificationTime && notificationTime <= clipTimePrevious then 1 else 0
        if duration > 0.0 then
            match playback with
            | Once -> countCrossings notificationClipTime 0.0
            | Loop -> countCrossings notificationClipTime duration
            | Bounce ->
                let returnCrossings = if notificationClipTime > 0.0 && notificationClipTime < duration then countCrossings (2.0 * duration - notificationClipTime) (2.0 * duration) else 0
                countCrossings notificationClipTime (2.0 * duration) + returnCrossings
        else countCrossings notificationClipTime 0.0

[<AutoOpen>]
module AssimpExtensions =

    let private NodeEmpty =
        Assimp.Node ()

    type MaterialPropertyComparer<'e when 'e : equality> () =
        interface struct (Assimp.Material * string) IEqualityComparer with
            member this.Equals (struct (leftMaterial, leftPropertyName), struct (rightMaterial, rightPropertyName)) =
                leftMaterial = rightMaterial &&
                leftPropertyName = rightPropertyName
            member this.GetHashCode struct (material, propertyName) =
                material.GetHashCode () ^^^
                propertyName.GetHashCode ()

    let private MaterialPropertyCached =
        ConcurrentDictionary<_, _> (MaterialPropertyComparer ())

    type [<NoEquality; NoComparison; Struct>] private MorphTargetChannel =
        { MorphTargetsDriven : int array // the morph targets that any of its keys weights
          MorphKeys : Assimp.MeshMorphKey array
          TicksPerSecond : double // the rate of its animation's key times
          Duration : double } // the duration of its animation, in ticks

        static member make morphKeys ticksPerSecond duration =
            let morphTargetsDriven =
                morphKeys
                |> Seq.collect (fun (morphKey : Assimp.MeshMorphKey) -> Seq.map int morphKey.Values)
                |> Seq.distinct
                |> Array.ofSeq
            { MorphTargetsDriven = morphTargetsDriven
              MorphKeys = morphKeys
              TicksPerSecond = ticksPerSecond
              Duration = duration }

    type [<NoEquality; NoComparison; Struct>] private AnimationChannel =
        { TranslationKeys : Assimp.VectorKey array
          RotationKeys : Assimp.QuaternionKey array
          ScalingKeys : Assimp.VectorKey array
          TicksPerSecond : double // the rate of its animation's key times
          Duration : double } // the duration of its animation, in ticks

        static member make translationKeys rotationKeys scalingKeys ticksPerSecond duration =
            { TranslationKeys = translationKeys
              RotationKeys = rotationKeys
              ScalingKeys = scalingKeys
              TicksPerSecond = ticksPerSecond
              Duration = duration }

    type [<Struct; CustomEquality; NoComparison>] private AnimationChannelKey =
        { AnimationName : string
          NodeName : string
          HashCode : int }

        static member equals left right =
            left.AnimationName = right.AnimationName &&
            left.NodeName = right.NodeName

        static member hash key =
            key.HashCode

        static member make animationName nodeName =
            let hashCode = hash animationName ^^^ hash nodeName
            { AnimationName = animationName
              NodeName = nodeName
              HashCode = hashCode }

        override this.Equals thatObj =
            match thatObj with
            | :? AnimationChannelKey as that -> AnimationChannelKey.equals this that
            | _ -> false

        override this.GetHashCode () =
            AnimationChannelKey.hash this

    type private AnimationChannelKeyComparer<'e when 'e : equality> () =
        interface AnimationChannelKey IEqualityComparer with
            member this.Equals (leftKey, rightKey) = AnimationChannelKey.equals leftKey rightKey
            member this.GetHashCode key = AnimationChannelKey.hash key

    let private ClipDurationsCached =
        ConcurrentDictionary<Assimp.Scene, Dictionary<string, double>> HashIdentity.Reference

    let private MorphTargetChannelsCached =
        ConcurrentDictionary<_, _> HashIdentity.Reference

    let private MorphTargetFilterWeightsCached =
        ConcurrentDictionary<Assimp.Scene, ConcurrentDictionary<MorphTargetFilter, single array>> HashIdentity.Reference

    let private AnimationChannelsCached =
        ConcurrentDictionary<_, _> HashIdentity.Reference

    let private AnimationSkeletonsCached =
        ConcurrentDictionary<Assimp.Mesh, AnimationSkeleton> HashIdentity.Reference

    /// Material extensions.
    type Assimp.Material with

        member this.TryGetMaterialProperty propertyName =
            let key = struct (this, propertyName)
            let mutable property = Unchecked.defaultof<_>
            if not (MaterialPropertyCached.TryGetValue (key, &property)) then
                let propertyOpt = ValueOption.ofObj (this.GetNonTextureProperty propertyName)
                MaterialPropertyCached[key] <- propertyOpt
                propertyOpt
            else property

        member this.RenderStyleOpt =
            match this.TryGetMaterialProperty Constants.Assimp.RenderStylePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<RenderStyle> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.PresenceOpt =
            match this.TryGetMaterialProperty Constants.Assimp.PresencePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<Presence> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.IgnoreLightMapsOpt =
            match this.TryGetMaterialProperty Constants.Assimp.IgnoreLightMapsPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<bool> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.AnisotropyOpt =
            match this.TryGetMaterialProperty Constants.Assimp.AnisotropyPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.OpaqueDistanceOpt =
            match this.TryGetMaterialProperty Constants.Assimp.OpaqueDistancePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.FinenessOffsetOpt =
            match this.TryGetMaterialProperty Constants.Assimp.FinenessOffsetPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.ScatterTypeOpt =
            match this.TryGetMaterialProperty Constants.Assimp.ScatterTypePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<ScatterType> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.SpecularScalarOpt =
            match this.TryGetMaterialProperty Constants.Assimp.SpecularScalarPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.SubsurfaceCutoffOpt =
            match this.TryGetMaterialProperty Constants.Assimp.SubsurfaceCutoffPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.SubsurfaceCutoffMarginOpt =
            match this.TryGetMaterialProperty Constants.Assimp.SubsurfaceCutoffMarginPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.RefractiveIndexOpt =
            match this.TryGetMaterialProperty Constants.Assimp.RefractiveIndexPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.ClearCoatOpt =
            match this.TryGetMaterialProperty Constants.Assimp.ClearCoatPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.ClearCoatRoughnessOpt =
            match this.TryGetMaterialProperty Constants.Assimp.ClearCoatRoughnessPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.UserDefinedSettingOpt index =
            let propertyName =
                if index = 0
                then Constants.Assimp.UserDefinedSettingPropertyName
                else Constants.Assimp.UserDefinedSettingPropertyName + string (inc index)
            match this.TryGetMaterialProperty propertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                else ValueNone
            | ValueNone -> ValueNone

        member this.CullModeOpt =
            match this.TryGetMaterialProperty Constants.Assimp.CullModePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<CullMode> |> ValueSome
                    with _ -> ValueNone
                else ValueSome CullBack
            | ValueNone -> ValueNone

        member this.ClippedOpt =
            match this.TryGetMaterialProperty Constants.Assimp.ClippedPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<bool> |> ValueSome
                    with _ -> ValueNone
                else ValueSome false
            | ValueNone -> ValueNone

        member this.DepthTestOpt =
            match this.TryGetMaterialProperty Constants.Assimp.DepthTestPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<DepthTest> |> ValueSome
                    with _ -> ValueNone
                else ValueSome LessThanOrEqualTest
            | ValueNone -> ValueNone

        member this.DepthWriteOpt =
            match this.TryGetMaterialProperty Constants.Assimp.DepthWritePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<bool> |> ValueSome
                    with _ -> ValueNone
                else ValueSome true
            | ValueNone -> ValueNone

        member this.BlendOpt =
            match this.TryGetMaterialProperty Constants.Assimp.BlendPropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<Blend> |> ValueSome
                    with _ -> ValueNone
                else ValueSome Transparent
            | ValueNone -> ValueNone

        member this.PipelineNameOpt =
            match this.TryGetMaterialProperty Constants.Assimp.PipelineNamePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try match property.GetStringValue () with
                        | "" -> ValueSome Constants.Render.PipelineNameDefault // NOTE: replace empty name with default.
                        | str -> ValueSome str
                    with _ -> ValueNone
                else ValueSome Constants.Render.PipelineNameDefault
            | ValueNone -> ValueNone

        member this.NavShapeOpt =
            match this.TryGetMaterialProperty Constants.Assimp.NavShapePropertyName with
            | ValueSome property ->
                if property.PropertyType = Assimp.PropertyType.String then
                    try property.GetStringValue () |> scvalueMemo<NavShape> |> ValueSome
                    with _ -> ValueNone
                else ValueSome EmptyNavShape
            | ValueNone -> ValueNone

    /// Node extensions.
    type Assimp.Node with

        /// The empty assimp node.
        /// NOTE: Do NOT modify this as it is a globally shared stand-in for unavailble assimp nodes!
        static member Empty = NodeEmpty

        /// Get the world transform of the node.
        member this.TransformWorld =
            let mutable parentOpt = this.Parent
            let mutable transform = this.Transform
            while notNull parentOpt do
                transform <- transform * parentOpt.Transform
                parentOpt <- parentOpt.Parent
            transform

        /// Collect all the child nodes of a node, including the node itself.
        member this.CollectNodes () =
            [|this
              for child in this.Children do
                yield! child.CollectNodes ()|]

        /// Collect all the child nodes and transforms of a node, including the node itself.
        member this.CollectNodesAndTransforms (unitType, parentTransform : Matrix4x4) =
            [|let localTransform = Assimp.ExportMatrix this.Transform
              let worldTransform = localTransform * parentTransform
              yield (this, worldTransform)
              for child in this.Children do
                yield! child.CollectNodesAndTransforms (unitType, worldTransform)|]

        /// Map to a TreeNode.
        member this.Map<'a> (parentNames : string array, parentTransform : Matrix4x4, mapper : Assimp.Node -> string array -> Matrix4x4 -> 'a array TreeNode) : 'a array TreeNode =
            let localName = this.Name
            let localTransform = Assimp.ExportMatrix this.Transform
            let worldNames = Array.append parentNames [|localName|]
            let worldTransform = localTransform * parentTransform
            let node = mapper this worldNames worldTransform
            for child in this.Children do
                let child = child.Map<'a> (worldNames, worldTransform, mapper)
                node.Add child
            node

        member this.RenderStyleOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (nameof RenderStyle, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<RenderStyle> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.PresenceOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (nameof Presence, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<Presence> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.IgnoreLightMapsOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.IgnoreLightMapsName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<bool> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.AnisotropyOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.AnisotropyName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.OpaqueDistanceOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.OpaqueDistanceName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.FinenessOffsetOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.FinenessOffsetName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.ScatterTypeOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.ScatterTypeName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<ScatterType> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.SpecularScalarOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.SpecularScalarName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.SubsurfaceCutoffOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.SubsurfaceCutoffName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.SubsurfaceCutoffMarginOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.SubsurfaceCutoffMarginName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.RefractiveIndexOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.RefractiveIndexName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.ClearCoatOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.ClearCoatName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.ClearCoatRoughnessOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.ClearCoatRoughnessName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.UserDefinedSettingOpt index =
            let propertyName =
                if index = 0
                then Constants.Render.UserDefinedSettingName
                else Constants.Render.UserDefinedSettingName + string (inc index)
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (propertyName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<single> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

        member this.NavShapeOpt =
            let mutable entry = Unchecked.defaultof<_>
            if this.Metadata.TryGetValue (Constants.Render.NavShapeName, &entry) then
                match entry.DataType with
                | Assimp.MetaDataType.String ->
                    try entry.Data :?> string |> scvalueMemo<NavShape> |> ValueSome
                    with _ -> ValueNone
                | _ -> ValueNone
            else ValueNone

    /// Scene extensions.
    type Assimp.Scene with

        member this.IndexDatasToMetadata () =
            for i in 0 .. dec this.Meshes.Count do
                let mesh = this.Meshes[i]
                let indices = mesh.GetIndices ()
                this.Metadata.Add ("IndexData" + string i, Assimp.Metadata.Entry (Assimp.MetaDataType.Int32, indices))
                mesh.Faces.Clear ()
                mesh.Faces.Capacity <- 0

        member this.ClearUnusedMeshData () =

            // TODO: P1: see if we can prevent this discarded data from being generated in the first place.
            for i in 0 .. dec this.Meshes.Count do
                let mesh = this.Meshes[i]
                let m_colorsField = (getType mesh).GetField ("m_colors", BindingFlags.Instance ||| BindingFlags.NonPublic)
                m_colorsField.SetValue (mesh, Array.empty<Assimp.Color4D List>)
                // NOTE: morph targets keep their positions, normals and tangents.
                for attachment in mesh.MeshAnimationAttachments do
                    let m_texCoordsField = (getType attachment).GetField ("m_texCoords", BindingFlags.Instance ||| BindingFlags.NonPublic)
                    m_texCoordsField.SetValue (attachment, Array.empty<Assimp.Vector3D List>)
                    let m_colorsField = (getType attachment).GetField ("m_colors", BindingFlags.Instance ||| BindingFlags.NonPublic)
                    m_colorsField.SetValue (attachment, Array.empty<Assimp.Color4D List>)

        member this.TryFindNode (meshIndex, node : Assimp.Node) =
            let nodes =
                [for i in 0 .. dec node.MeshCount do
                    if node.MeshIndices[i] = meshIndex then
                        node]
            match nodes with
            | node :: _ -> Some node
            | _ ->
                let nodes =
                    [for child in node.Children do
                        match this.TryFindNode (meshIndex, child) with
                        | Some node -> node
                        | None -> ()]
                List.tryHead nodes

        /// Attempt to get the duration of the named clip, in seconds.
        /// Thread-safe.
        member this.TryGetClipDuration (clipName : string) =
            let clipDurations =
                ClipDurationsCached.GetOrAdd (this, fun _ ->
                    let clipDurations = dictPlus StringComparer.Ordinal []
                    for animation in this.Animations do // NOTE: the last clip of a name wins.
                        let ticksPerSecond =
                            if animation.TicksPerSecond > 0.0
                            then animation.TicksPerSecond
                            else Constants.Render.AnimatedModelTicksPerSecondDefault
                        clipDurations[animation.Name] <- animation.DurationInTicks / ticksPerSecond
                    clipDurations)
            match clipDurations.TryGetValue clipName with
            | (true, duration) -> ValueSome duration
            | (false, _) -> ValueNone

        /// Compute how far into a channel a clip has played at the given clip time in seconds, in ticks.
        static member private ComputeClipTicks (clipTime : double, playback : Playback, ticksPerSecond : double, duration : double) =
            let ticks = clipTime * ticksPerSecond
            if duration > 0.0 then
                match playback with
                | Once -> min (max 0.0 ticks) duration // hold the last pose once played through
                | Loop -> ((ticks % duration) + duration) % duration
                | Bounce ->
                    let remainingTicks = ((ticks % duration) + duration) % duration
                    if int (floor (ticks / duration)) % 2 <> 0
                    then duration - remainingTicks
                    else remainingTicks
            else 0.0

        /// The morph targets of the scene's first mesh, whose weights animate every mesh that shares its morph targets.
        member private this.MorphTargets =
            if this.Meshes.Count > 0 then this.Meshes[0].MeshAnimationAttachments else List ()

        /// Check that a mesh has morph targets named the same as those of the scene's first mesh, in the same order,
        /// such that the first mesh's morph target weights animate it.
        member this.SharesMorphTargets (meshIndex : int) =
            let morphTargets = this.MorphTargets
            let morphTargets' = this.Meshes[meshIndex].MeshAnimationAttachments
            morphTargets'.Count > 0 &&
            morphTargets'.Count = morphTargets.Count &&
            Seq.forall2 (fun (morphTarget : Assimp.MeshAnimationAttachment) (morphTarget' : Assimp.MeshAnimationAttachment) ->
                morphTarget.Name = morphTarget'.Name)
                morphTargets morphTargets'

        /// Pre-compute the morph target channels of each clip that drive the meshes sharing the morph targets of the
        /// scene's first mesh, each finding its meshes through the node of its name or else by mesh name.
        member private this.GetMorphTargetChannels () =
            let mutable morphTargetChannels = Unchecked.defaultof<_>
            if not (MorphTargetChannelsCached.TryGetValue (this, &morphTargetChannels)) then
                let morphTargetsDisagree =
                    Seq.exists (fun meshIndex ->
                        this.Meshes[meshIndex].MeshAnimationAttachmentCount > 0 &&
                        not (this.SharesMorphTargets meshIndex))
                        [0 .. dec this.Meshes.Count]
                if morphTargetsDisagree then
                    Log.warn
                        ("Assimp scene '" + this.Name + "' has meshes whose morph targets differ from those of its first mesh. Since " +
                         "an animated model's morph targets animate with one set of weights, those meshes' morph targets will keep " +
                         "their default weights.")
                morphTargetChannels <- dictPlus StringComparer.Ordinal []
                for animation in this.Animations do
                    let ticksPerSecond =
                        if animation.TicksPerSecond > 0.0
                        then animation.TicksPerSecond
                        else Constants.Render.AnimatedModelTicksPerSecondDefault
                    let channels =
                        [|for channel in animation.MeshMorphAnimationChannels do
                            let morphKeys = Array.ofSeq channel.MeshMorphKeys
                            if morphKeys.Length > 0 then
                                let drivesSharedMorphTargets =
                                    match this.RootNode.FindNode channel.Name with
                                    | null ->
                                        Seq.exists (fun meshIndex ->
                                            this.Meshes[meshIndex].Name = channel.Name &&
                                            this.SharesMorphTargets meshIndex)
                                            [0 .. dec this.Meshes.Count]
                                    | node -> Seq.exists this.SharesMorphTargets node.MeshIndices
                                if drivesSharedMorphTargets then
                                    let duration =
                                        if animation.DurationInTicks > 0.0
                                        then animation.DurationInTicks
                                        else morphKeys[dec morphKeys.Length].Time
                                    yield MorphTargetChannel.make morphKeys ticksPerSecond duration|]
                    morphTargetChannels[animation.Name] <- channels
                MorphTargetChannelsCached[this] <- morphTargetChannels
            morphTargetChannels

        /// Make a morph target pose of the scene's first mesh at its morph targets' default weights, none animated.
        member this.MakeMorphTargetPose () =
            let morphTargets = this.MorphTargets
            { Weights = Array.init morphTargets.Count (fun i -> morphTargets[i].Weight)
              Animated = Array.zeroCreate morphTargets.Count }

        /// Compute the weight of each morph target of the scene's first mesh that a morph target filter gives.
        /// Thread-safe.
        member this.ComputeMorphTargetFilterWeights (morphTargetFilter : MorphTargetFilter) =
            let weightsByFilter = MorphTargetFilterWeightsCached.GetOrAdd (this, fun _ -> ConcurrentDictionary HashIdentity.Structural)
            weightsByFilter.GetOrAdd (morphTargetFilter, fun morphTargetFilter ->
                let morphTargets = this.MorphTargets
                Array.init morphTargets.Count $ fun i ->
                    let morphTargetName = morphTargets[i].Name
                    match morphTargetFilter with
                    | MorphTargetSet morphTargets -> if morphTargets.Contains morphTargetName then 1.0f else 0.0f
                    | MorphTargetWeightMap morphTargetWeights ->
                        match morphTargetWeights.TryGetValue morphTargetName with
                        | (true, weight) -> weight
                        | (false, _) -> 0.0f)

        /// Sample the morph target weights the named clip gives at the given clip time in seconds into a morph target
        /// pose, marking those it drives as animated, returning whether the clip drives any.
        /// Thread-safe.
        member this.TrySampleMorphTargetClip (clipTime : double, clipName : string, playback : Playback, pose : MorphTargetPose) =
            let mutable channels = Unchecked.defaultof<_>
            if (this.GetMorphTargetChannels ()).TryGetValue (clipName, &channels) && channels.Length > 0 then
                for channel in channels do
                    let localTicksPlayed = Assimp.Scene.ComputeClipTicks (clipTime, playback, channel.TicksPerSecond, channel.Duration)
                    let channelWeights = Array.zeroCreate<single> pose.Weights.Length
                    Assimp.InterpolateMorphTargetWeights (localTicksPlayed, channel.Duration, playback.IsLoop, channel.MorphKeys, channelWeights)
                    for morphTarget in channel.MorphTargetsDriven do
                        if morphTarget < pose.Weights.Length then
                            pose.Weights[morphTarget] <- channelWeights[morphTarget]
                            pose.Animated[morphTarget] <- true
                true
            else false

        /// Mirror a morph target pose across the model's left and right in place, each morph target taking the weight
        /// of its mirror morph target (see AnimationSkeleton.mirrorName).
        member this.MirrorMorphTargetPose (pose : MorphTargetPose) =
            let morphTargets = this.MorphTargets
            let weights = Array.copy pose.Weights
            let animated = Array.copy pose.Animated
            for i in 0 .. dec morphTargets.Count do
                let mirrorName = AnimationSkeleton.mirrorName morphTargets[i].Name
                let mutable mirrorIndex = i
                for j in 0 .. dec morphTargets.Count do
                    if morphTargets[j].Name = mirrorName then mirrorIndex <- j
                pose.Weights[i] <- if animated[mirrorIndex] then weights[mirrorIndex] else morphTargets[i].Weight
                pose.Animated[i] <- animated[mirrorIndex]

        /// Capture the given weights of the morph targets of the scene's first mesh, by morph target name.
        member this.CaptureMorphTargetWeights (morphTargetWeights : single array) =
            let morphTargets = this.MorphTargets
            let mutable captured = Map.empty
            for i in 0 .. dec (min morphTargetWeights.Length morphTargets.Count) do
                captured <- Map.add morphTargets[i].Name morphTargetWeights[i] captured
            captured

        /// Pre-compute the node channels of each clip.
        member private this.GetAnimationChannels () =
            let mutable animationChannels = Unchecked.defaultof<_>
            if not (AnimationChannelsCached.TryGetValue (this, &animationChannels)) then
                animationChannels <- dictPlus (AnimationChannelKeyComparer ()) []
                for animation in this.Animations do
                    let ticksPerSecond =
                        if animation.TicksPerSecond > 0.0
                        then animation.TicksPerSecond
                        else Constants.Render.AnimatedModelTicksPerSecondDefault
                    for channel in animation.NodeAnimationChannels do
                        let rotationKeys = Array.ofSeq channel.RotationKeys
                        let duration =
                            if animation.DurationInTicks > 0.0 then animation.DurationInTicks
                            elif rotationKeys.Length > 0 then rotationKeys[dec rotationKeys.Length].Time
                            else 0.0
                        let animationChannel = AnimationChannel.make (Array.ofSeq channel.PositionKeys) rotationKeys (Array.ofSeq channel.ScalingKeys) ticksPerSecond duration
                        animationChannels[AnimationChannelKey.make animation.Name channel.NodeName] <- animationChannel
                AnimationChannelsCached[this] <- animationChannels
            animationChannels

        /// Get the animation skeleton of the given mesh of the scene.
        /// Thread-safe.
        member this.GetAnimationSkeleton (mesh : Assimp.Mesh) =
            AnimationSkeletonsCached.GetOrAdd (mesh, fun mesh ->

                // flatten the node hierarchy so that each node comes after its parent
                let nodes = List ()
                let nodeParentIndices = List ()
                let rec flatten (node : Assimp.Node) parentIndex =
                    let nodeIndex = nodes.Count
                    nodes.Add node
                    nodeParentIndices.Add parentIndex
                    for i in 0 .. dec node.ChildCount do flatten node.Children[i] nodeIndex
                flatten this.RootNode -1
                let nodeNames = nodes |> Seq.map (fun node -> node.Name) |> Array.ofSeq
                let nodeIndices = dictPlus StringComparer.Ordinal []
                for i in dec nodeNames.Length .. -1 .. 0 do // NOTE: the first node of a name wins.
                    nodeIndices[nodeNames[i]] <- i
                let nodeTransforms = nodes |> Seq.map (fun node -> Assimp.ExportMatrix node.Transform) |> Array.ofSeq

                // decompose the bind pose
                let bindPose =
                    { Translations = Array.zeroCreate nodeTransforms.Length
                      Rotations = Array.create nodeTransforms.Length quatIdentity
                      Scalings = Array.create nodeTransforms.Length v3One
                      Animated = Array.zeroCreate nodeTransforms.Length }
                for i in 0 .. dec nodeTransforms.Length do
                    let mutable scaling = v3One
                    let mutable rotation = quatIdentity
                    let mutable translation = v3Zero
                    if Matrix4x4.Decompose (nodeTransforms[i], &scaling, &rotation, &translation) then
                        bindPose.Translations[i] <- translation
                        bindPose.Rotations[i] <- rotation
                        bindPose.Scalings[i] <- scaling
                    else bindPose.Translations[i] <- nodeTransforms[i].Translation

                // find the bones among the nodes and their parent bones
                if mesh.Bones.Count >= Constants.Render.BonesMax then
                    Log.warn ("Assimp mesh bone count exceeded currently supported number of bones in scene '" + this.Name + "'.")
                let bonesDisagree =
                    Seq.exists (fun (mesh' : Assimp.Mesh) ->
                        mesh'.Bones.Count > 0 &&
                        (mesh'.Bones.Count <> mesh.Bones.Count || Seq.exists2 (fun (bone : Assimp.Bone) (bone' : Assimp.Bone) -> bone.Name <> bone'.Name) mesh.Bones mesh'.Bones))
                        this.Meshes
                if bonesDisagree then
                    Log.warn
                        ("Assimp scene '" + this.Name + "' has skinned meshes whose bones differ from those of mesh '" + mesh.Name + "'. " +
                         "Since an animated model is skinned with one set of bone transforms, those meshes will be skinned incorrectly.")
                let boneIds = dictPlus StringComparer.Ordinal []
                let boneNodeIndices = Array.zeroCreate mesh.Bones.Count
                let boneOffsets = Array.zeroCreate<Matrix4x4> mesh.Bones.Count
                for boneId in 0 .. dec mesh.Bones.Count do
                    let bone = mesh.Bones[boneId]
                    boneIds[bone.Name] <- boneId
                    boneNodeIndices[boneId] <- match nodeIndices.TryGetValue bone.Name with (true, i) -> i | (false, _) -> 0
                    boneOffsets[boneId] <- Assimp.ExportMatrix bone.OffsetMatrix
                let boneParentIds =
                    boneNodeIndices |> Array.map (fun nodeIndex ->
                        let mutable ancestorIndex = nodeParentIndices[nodeIndex]
                        let mutable boneParentId = -1
                        while ancestorIndex >= 0 && boneParentId = -1 do
                            match boneIds.TryGetValue nodeNames[ancestorIndex] with
                            | (true, boneId) -> boneParentId <- boneId
                            | (false, _) -> ancestorIndex <- nodeParentIndices[ancestorIndex]
                        boneParentId)

                // find each node's mirror node and model space bind transform
                let nodeParentIndices = nodeParentIndices.ToArray ()
                let nodeMirrorIndices =
                    nodeNames |> Array.mapi (fun i nodeName ->
                        match nodeIndices.TryGetValue (AnimationSkeleton.mirrorName nodeName) with
                        | (true, mirrorIndex) -> mirrorIndex
                        | (false, _) -> i)
                let nodeModelTransforms = Array.zeroCreate<Matrix4x4> nodeTransforms.Length
                for i in 0 .. dec nodeTransforms.Length do
                    let parentIndex = nodeParentIndices[i]
                    nodeModelTransforms[i] <- if parentIndex >= 0 then nodeTransforms[i] * nodeModelTransforms[parentIndex] else nodeTransforms[i]

                // fin
                { NodeNames = nodeNames
                  NodeIndices = nodeIndices
                  NodeParentIndices = nodeParentIndices
                  NodeMirrorIndices = nodeMirrorIndices
                  NodeTransforms = nodeTransforms
                  NodeModelTransforms = nodeModelTransforms
                  BindPose = bindPose
                  BoneIds = boneIds
                  BoneNodeIndices = boneNodeIndices
                  BoneParentIds = boneParentIds
                  BoneOffsets = boneOffsets
                  NodeWeightsCached = ConcurrentDictionary HashIdentity.Structural
                  PosesPooled = ConcurrentBag () })

        /// Attempt to sample the local translation, rotation, and scaling that the named clip gives the named node at
        /// the given clip time in seconds, if the clip drives it.
        /// Thread-safe.
        member this.TrySampleClipNode (clipTime : double, nodeName : string, clipName : string, playback : Playback) =
            let mutable channel = Unchecked.defaultof<_>
            if (this.GetAnimationChannels ()).TryGetValue (AnimationChannelKey.make clipName nodeName, &channel) then
                let localTicksPlayed = Assimp.Scene.ComputeClipTicks (clipTime, playback, channel.TicksPerSecond, channel.Duration)
                let wrap = playback.IsLoop // NOTE: only a loop interpolates past its last key back to its first.
                let translation = Assimp.InterpolatePosition (localTicksPlayed, channel.Duration, wrap, channel.TranslationKeys)
                let rotation = Assimp.InterpolateRotation (localTicksPlayed, channel.Duration, wrap, channel.RotationKeys)
                let scaling = Assimp.InterpolateScaling (localTicksPlayed, channel.Duration, wrap, channel.ScalingKeys)
                ValueSome struct
                    (Vector3 (translation.X, translation.Y, translation.Z),
                     Quaternion (rotation.X, rotation.Y, rotation.Z, rotation.W),
                     Vector3 (scaling.X, scaling.Y, scaling.Z))
            else ValueNone

        /// Sample the local transforms the named clip gives the skeleton's nodes at the given clip time in seconds into
        /// a pose, marking those it drives as animated, returning whether the clip drives any.
        /// Thread-safe.
        member this.TrySampleClip (clipTime : double, skeleton : AnimationSkeleton, clipName : string, playback : Playback, pose : AnimationPose) =
            let mutable sampled = false
            for i in 0 .. dec skeleton.NodeNames.Length do
                match this.TrySampleClipNode (clipTime, skeleton.NodeNames[i], clipName, playback) with
                | ValueSome struct (translation, rotation, scaling) ->
                    pose.Translations[i] <- translation
                    pose.Rotations[i] <- rotation
                    pose.Scalings[i] <- scaling
                    pose.Animated[i] <- true
                    sampled <- true
                | ValueNone -> ()
            sampled

        /// Extract the root motion of a clip from its sampled pose (see TrySampleClip) between the previous and
        /// current clip times in seconds, holding the horizontal translation (when translational) and yaw (when
        /// rotational) of the skeleton's root bones in the pose at those of the clip's first key frame, and returning
        /// the horizontal translation and yaw (in radians) that the root would have made since the previous clip time,
        /// both in model space, each being zero when not extracted.
        /// Thread-safe.
        member this.ExtractRootMotion (clipTime : double, clipTimePrevious : double, skeleton : AnimationSkeleton, clipName : string, playback : Playback, translational : bool, rotational : bool, pose : AnimationPose) =
            let mutable motion = v3Zero
            let mutable yawDelta = 0.0f
            for boneId in 0 .. dec skeleton.BoneParentIds.Length do
                let nodeIndex = skeleton.BoneNodeIndices[boneId]
                if skeleton.BoneParentIds[boneId] = -1 && pose.Animated[nodeIndex] then

                    // compute the root's model space position and yaw for local translations and rotations
                    let parentIndex = skeleton.NodeParentIndices[nodeIndex]
                    let parentTransform = if parentIndex >= 0 then skeleton.ComputeModelTransform (pose, parentIndex) else m4Identity
                    let mutable parentScale = v3One
                    let mutable parentRotation = quatIdentity
                    let mutable parentTranslation = v3Zero
                    Matrix4x4.Decompose (parentTransform, &parentScale, &parentRotation, &parentTranslation) |> ignore<bool>
                    let mutable parentTransformInverse = m4Identity
                    Matrix4x4.Invert (parentTransform, &parentTransformInverse) |> ignore<bool>
                    let position (translation : Vector3) = Vector3.Transform (translation, parentTransform)
                    let yaw (rotation : Quaternion) =
                        let rotation = parentRotation * rotation
                        2.0f * atan2 rotation.Y rotation.W
                    let wrapAngle (angle : single) =
                        let angle = angle % MathF.Tau
                        if angle > MathF.PI then angle - MathF.Tau elif angle < -MathF.PI then angle + MathF.Tau else angle
                    let sampleWith clipTime playback =
                        match this.TrySampleClipNode (clipTime, skeleton.NodeNames[nodeIndex], clipName, playback) with
                        | ValueSome struct (translation, rotation, _) -> struct (translation, rotation)
                        | ValueNone -> struct (pose.Translations[nodeIndex], pose.Rotations[nodeIndex])
                    let sample clipTime = sampleWith clipTime playback

                    // hold the pose's horizontal translation and yaw at those of the first key frame
                    let translation = pose.Translations[nodeIndex]
                    let rotation = pose.Rotations[nodeIndex]
                    let struct (translationFirst, rotationFirst) = sample 0.0
                    let positionCurrent = position translation
                    let positionFirst = position translationFirst
                    let yawFromFirst = wrapAngle (yaw rotation - yaw rotationFirst)
                    let yawRemoval = Quaternion.CreateFromAxisAngle (v3Up, -yawFromFirst)
                    if translational then pose.Translations[nodeIndex] <- Vector3.Transform (v3 positionFirst.X positionCurrent.Y positionFirst.Z, parentTransformInverse)
                    if rotational then pose.Rotations[nodeIndex] <- Quaternion.Normalize (Quaternion.Conjugate parentRotation * yawRemoval * parentRotation * rotation)

                    // compute the root's horizontal motion and yaw since the previous clip time, crossing the end of a
                    // loop if it wrapped around
                    if clipTimePrevious < clipTime then
                        let struct (translationPrevious, rotationPrevious) = sample clipTimePrevious
                        match (playback, this.TryGetClipDuration clipName) with
                        | (Loop, ValueSome duration) when duration > 0.0 && floor (clipTime / duration) > floor (clipTimePrevious / duration) ->
                            let struct (translationLast, rotationLast) = sampleWith duration Once
                            motion <- motion + position translationLast - position translationPrevious + positionCurrent - positionFirst
                            yawDelta <- yawDelta + wrapAngle (yaw rotationLast - yaw rotationPrevious) + yawFromFirst
                        | (_, _) ->
                            motion <- motion + positionCurrent - position translationPrevious
                            yawDelta <- yawDelta + wrapAngle (yaw rotation - yaw rotationPrevious)

            // fin
            let motion = if translational then motion.WithY 0.0f else v3Zero
            let yawDelta = if rotational then yawDelta else 0.0f
            struct (motion, yawDelta)

        /// Compute the phase of each sync group in an animation at the given time and at the given delta before it,
        /// being how many times the group's leader (its first clip with a known duration) has played through.
        member private this.ComputeSyncPhases (time : GameTime, delta : GameTime, animation : Animation) =
            let phases = dictPlus StringComparer.Ordinal []
            let rec computeSyncPhases animation =
                match animation with
                | Clip (startTime, _, rate, Some syncGroup, clipName, _) when not (phases.ContainsKey syncGroup) ->
                    match this.TryGetClipDuration clipName with
                    | ValueSome duration when duration > 0.0 ->
                        let phase = Animation.computeClipTime time startTime rate / duration
                        let phasePrevious = Animation.computeClipTime (time - delta) startTime rate / duration
                        phases[syncGroup] <- struct (phase, phasePrevious)
                    | ValueSome _ | ValueNone -> ()
                | Clip _ | Snapshot _ -> ()
                | Mix animations -> for (_, animation) in animations do computeSyncPhases animation
                | Layer (baseAnimation, layerAnimation, _, _, blend, _) ->
                    computeSyncPhases baseAnimation
                    computeSyncPhases layerAnimation
                    match blend with
                    | AdditiveBlend (ReferenceAnimation referenceAnimation)
                    | MeshAdditiveBlend (ReferenceAnimation referenceAnimation) -> computeSyncPhases referenceAnimation
                    | OverrideBlend | AdditiveBlend (ReferenceTime _) | MeshAdditiveBlend (ReferenceTime _) -> ()
                | Mirror animation -> computeSyncPhases animation
                | RootMotion (_, _, animation) -> computeSyncPhases animation
            computeSyncPhases animation
            phases

        /// Attempt to compute the clip times of a clip at the given time and at the given delta before it, in seconds,
        /// being the given reference time when computing a layer's reference, else those at its sync group's phases,
        /// else those of the clip's own time, if the clip is still playing.
        member private this.TryComputeClipTimes (time : GameTime, delta : GameTime, startTime : GameTime, lifeTimeOpt : GameTime option, rate : single, syncGroupOpt : string option, clipName : string, phases : Dictionary<string, struct (double * double)>, referenceTimeOpt : double voption) =
            match Animation.tryComputeClipTime time startTime lifeTimeOpt rate with
            | ValueSome clipTime ->
                match referenceTimeOpt with
                | ValueSome referenceTime -> ValueSome struct (referenceTime, referenceTime)
                | ValueNone ->
                    let mutable groupPhases = Unchecked.defaultof<_>
                    match syncGroupOpt with
                    | Some syncGroup when phases.TryGetValue (syncGroup, &groupPhases) ->
                        let struct (phase, phasePrevious) = groupPhases
                        let duration = match this.TryGetClipDuration clipName with ValueSome duration -> duration | ValueNone -> 0.0
                        if duration > 0.0 then ValueSome struct (phase * duration, phasePrevious * duration)
                        else ValueSome struct (clipTime, clipTime)
                    | Some _ | None ->
                        match Animation.tryComputeClipTime (time - delta) startTime lifeTimeOpt rate with
                        | ValueSome clipTimePrevious -> ValueSome struct (clipTime, clipTimePrevious)
                        | ValueNone -> ValueSome struct (clipTime, clipTime)
            | ValueNone -> ValueNone

        /// Attempt to compute the morph target pose that an animation gives at the given time, if any of it
        /// contributes.
        member private this.TryComputeMorphTargetPose (time : GameTime, animation : Animation, phases : Dictionary<string, struct (double * double)>, referenceTimeOpt : double voption) =
            match animation with
            | Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, playback) ->
                match this.TryComputeClipTimes (time, GameTime.zero, startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, phases, referenceTimeOpt) with
                | ValueSome struct (clipTime, _) ->
                    let pose = this.MakeMorphTargetPose ()
                    if this.TrySampleMorphTargetClip (clipTime, clipName, playback, pose)
                    then ValueSome pose
                    else ValueNone
                | ValueNone -> ValueNone
            | Snapshot (_, morphTargetWeights) ->
                let morphTargets = this.MorphTargets
                let pose = this.MakeMorphTargetPose ()
                let mutable posed = false
                for i in 0 .. dec morphTargets.Count do
                    match morphTargetWeights.TryGetValue morphTargets[i].Name with
                    | (true, weight) ->
                        pose.Weights[i] <- weight
                        pose.Animated[i] <- true
                        posed <- true
                    | (false, _) -> ()
                if posed then ValueSome pose else ValueNone
            | Mix animations ->
                let pose = this.MakeMorphTargetPose ()
                let mutable weightTotal = 0.0f
                for (weight, animation) in animations do
                    if weight > 0.0f then
                        match this.TryComputeMorphTargetPose (time, animation, phases, referenceTimeOpt) with
                        | ValueSome animationPose ->
                            weightTotal <- weightTotal + weight
                            MorphTargetPose.blendMix (weight / weightTotal) animationPose pose
                        | ValueNone -> ()
                if weightTotal > 0.0f then ValueSome pose else ValueNone
            | Layer (baseAnimation, layerAnimation, morphTargetFilterOpt, _, blend, weight) ->
                let baseOpt = this.TryComputeMorphTargetPose (time, baseAnimation, phases, referenceTimeOpt)
                match this.TryComputeMorphTargetPose (time, layerAnimation, phases, referenceTimeOpt) with
                | ValueSome layerPose ->
                    let pose = match baseOpt with ValueSome pose -> pose | ValueNone -> this.MakeMorphTargetPose ()
                    let morphTargetWeights =
                        match morphTargetFilterOpt with
                        | Some morphTargetFilter -> this.ComputeMorphTargetFilterWeights morphTargetFilter
                        | None -> null
                    match blend with
                    | OverrideBlend -> MorphTargetPose.blendOverride weight morphTargetWeights layerPose pose
                    | AdditiveBlend reference | MeshAdditiveBlend reference -> // NOTE: morph target weights have no space to add in but their own.
                        let referencePoseOpt =
                            match reference with
                            | ReferenceTime referenceTime -> this.TryComputeMorphTargetPose (time, layerAnimation, phases, ValueSome referenceTime.Seconds)
                            | ReferenceAnimation referenceAnimation -> this.TryComputeMorphTargetPose (time, referenceAnimation, phases, referenceTimeOpt)
                        match referencePoseOpt with
                        | ValueSome referencePose -> MorphTargetPose.blendAdditive weight morphTargetWeights layerPose referencePose pose
                        | ValueNone -> ()
                    ValueSome pose
                | ValueNone -> baseOpt
            | Mirror animation ->
                match this.TryComputeMorphTargetPose (time, animation, phases, referenceTimeOpt) with
                | ValueSome pose ->
                    this.MirrorMorphTargetPose pose
                    ValueSome pose
                | ValueNone -> ValueNone
            | RootMotion (_, _, animation) -> this.TryComputeMorphTargetPose (time, animation, phases, referenceTimeOpt)

        /// Attempt to compute the pose that an animation gives the skeleton at the given time, rented from the
        /// skeleton's pool of poses, if any of the animation contributes, along with the root motion that its root
        /// motion clips give since the given delta before that time, if any of them contributes, where the given root
        /// motion parts are the translational and rotational parts that the animation's clips extract.
        member private this.TryComputeAnimationPose (time : GameTime, delta : GameTime, skeleton : AnimationSkeleton, animation : Animation, phases : Dictionary<string, struct (double * double)>, referenceTimeOpt : double voption, rootMotionPartsOpt : struct (bool * bool) voption) =
            match animation with
            | Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, playback) ->
                match this.TryComputeClipTimes (time, delta, startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, phases, referenceTimeOpt) with
                | ValueSome struct (clipTime, clipTimePrevious) ->
                    let pose = skeleton.RentPose ()
                    if this.TrySampleClip (clipTime, skeleton, clipName, playback, pose) then
                        match rootMotionPartsOpt with
                        | ValueSome struct (translational, rotational) ->
                            let motion = this.ExtractRootMotion (clipTime, clipTimePrevious, skeleton, clipName, playback, translational, rotational, pose)
                            let motionOpt = if referenceTimeOpt.IsNone then ValueSome motion else ValueNone // NOTE: a reference holds its root, but moves nothing.
                            ValueSome struct (pose, motionOpt)
                        | ValueNone -> ValueSome struct (pose, ValueNone)
                    else
                        skeleton.ReturnPose pose
                        ValueNone
                | ValueNone -> ValueNone
            | Snapshot (nodeTransforms, _) ->
                let pose = skeleton.RentPose ()
                if skeleton.TryApplyNodeTransforms (nodeTransforms, pose)
                then ValueSome struct (pose, ValueNone)
                else
                    skeleton.ReturnPose pose
                    ValueNone
            | Mix animations ->
                let mutable poseOpt = ValueNone
                let mutable weightTotal = 0.0f
                let mutable motion = v3Zero
                let mutable yaw = 0.0f
                let mutable moved = false
                for (weight, animation) in animations do
                    if weight > 0.0f then
                        match this.TryComputeAnimationPose (time, delta, skeleton, animation, phases, referenceTimeOpt, rootMotionPartsOpt) with
                        | ValueSome struct (animationPose, animationMotionOpt) ->
                            weightTotal <- weightTotal + weight
                            let share = weight / weightTotal
                            match poseOpt with
                            | ValueSome pose ->
                                AnimationPose.blendMix share animationPose pose
                                skeleton.ReturnPose animationPose
                            | ValueNone -> poseOpt <- ValueSome animationPose // NOTE: the first part is the whole mix so far.
                            let struct (animationMotion, animationYaw) =
                                match animationMotionOpt with
                                | ValueSome animationMotion -> moved <- true; animationMotion
                                | ValueNone -> struct (v3Zero, 0.0f) // NOTE: an animation without root motion contributes standing still.
                            motion <- Vector3.Lerp (motion, animationMotion, share)
                            yaw <- yaw + (animationYaw - yaw) * share
                        | ValueNone -> ()
                match poseOpt with
                | ValueSome pose ->
                    let motionOpt = if moved then ValueSome struct (motion, yaw) else ValueNone
                    ValueSome struct (pose, motionOpt)
                | ValueNone -> ValueNone
            | Layer (baseAnimation, layerAnimation, _, boneFilterOpt, blend, weight) ->
                let baseOpt = this.TryComputeAnimationPose (time, delta, skeleton, baseAnimation, phases, referenceTimeOpt, rootMotionPartsOpt)
                match this.TryComputeAnimationPose (time, delta, skeleton, layerAnimation, phases, referenceTimeOpt, rootMotionPartsOpt) with
                | ValueSome struct (layerPose, layerMotionOpt) ->

                    // blend the layer's pose onto the base's
                    let struct (pose, motionOpt) = match baseOpt with ValueSome result -> result | ValueNone -> struct (skeleton.RentPose (), ValueNone)
                    let nodeWeights =
                        match boneFilterOpt with
                        | Some boneFilter -> skeleton.ComputeNodeWeights boneFilter
                        | None -> null
                    let tryComputeReferencePose reference =
                        match reference with
                        | ReferenceTime referenceTime -> this.TryComputeAnimationPose (time, delta, skeleton, layerAnimation, phases, ValueSome referenceTime.Seconds, rootMotionPartsOpt)
                        | ReferenceAnimation referenceAnimation -> this.TryComputeAnimationPose (time, delta, skeleton, referenceAnimation, phases, referenceTimeOpt, rootMotionPartsOpt)
                    match blend with
                    | OverrideBlend -> AnimationPose.blendOverride weight nodeWeights layerPose pose
                    | AdditiveBlend reference ->
                        match tryComputeReferencePose reference with
                        | ValueSome struct (referencePose, _) ->
                            AnimationPose.blendAdditive weight nodeWeights layerPose referencePose pose
                            skeleton.ReturnPose referencePose
                        | ValueNone -> ()
                    | MeshAdditiveBlend reference ->
                        match tryComputeReferencePose reference with
                        | ValueSome struct (referencePose, _) ->
                            AnimationPose.blendAdditiveMesh weight nodeWeights skeleton.NodeParentIndices layerPose referencePose pose
                            skeleton.ReturnPose referencePose
                        | ValueNone -> ()
                    skeleton.ReturnPose layerPose

                    // blend the layer's root motion onto the base's
                    let motionOpt =
                        match layerMotionOpt with
                        | ValueSome struct (layerMotion, layerYaw) ->
                            let struct (motion, yaw) = match motionOpt with ValueSome motion -> motion | ValueNone -> struct (v3Zero, 0.0f)
                            match blend with
                            | OverrideBlend ->
                                let influence = Math.Clamp (weight, 0.0f, 1.0f)
                                ValueSome struct (Vector3.Lerp (motion, layerMotion, influence), yaw + (layerYaw - yaw) * influence)
                            | AdditiveBlend _ | MeshAdditiveBlend _ -> ValueSome struct (motion + layerMotion * weight, yaw + layerYaw * weight)
                        | ValueNone -> motionOpt
                    ValueSome struct (pose, motionOpt)

                | ValueNone -> baseOpt
            | Mirror animation ->
                match this.TryComputeAnimationPose (time, delta, skeleton, animation, phases, referenceTimeOpt, rootMotionPartsOpt) with
                | ValueSome struct (pose, motionOpt) ->
                    skeleton.MirrorPose pose
                    let motionOpt = ValueOption.map (fun struct (motion : Vector3, yaw) -> struct (motion.WithX -motion.X, -yaw)) motionOpt
                    ValueSome struct (pose, motionOpt)
                | ValueNone -> ValueNone
            | RootMotion (translational, rotational, animation) ->
                this.TryComputeAnimationPose (time, delta, skeleton, animation, phases, referenceTimeOpt, ValueSome struct (translational, rotational))

        /// Compute the time in seconds that each clip of the given animation plays at at the given time, following its
        /// sync groups, for each clip still playing.
        /// Thread-safe.
        member this.ComputeClipTimes (time : GameTime, animation : Animation) =
            let phases = this.ComputeSyncPhases (time, GameTime.zero, animation)
            let clipTimes = List ()
            let rec computeClipTimes animation =
                match animation with
                | Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, _) ->
                    match this.TryComputeClipTimes (time, GameTime.zero, startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, phases, ValueNone) with
                    | ValueSome struct (clipTime, _) -> clipTimes.Add (clipName, clipTime)
                    | ValueNone -> ()
                | Snapshot _ -> ()
                | Mix animations -> for (_, animation) in animations do computeClipTimes animation
                | Layer (baseAnimation, layerAnimation, _, _, blend, _) ->
                    computeClipTimes baseAnimation
                    computeClipTimes layerAnimation
                    match blend with
                    | AdditiveBlend (ReferenceAnimation referenceAnimation)
                    | MeshAdditiveBlend (ReferenceAnimation referenceAnimation) -> computeClipTimes referenceAnimation
                    | OverrideBlend | AdditiveBlend (ReferenceTime _) | MeshAdditiveBlend (ReferenceTime _) -> ()
                | Mirror animation -> computeClipTimes animation
                | RootMotion (_, _, animation) -> computeClipTimes animation
            computeClipTimes animation
            clipTimes.ToArray ()

        /// Compute the notifications that the clips of an animation raise from the given delta before the given time up
        /// to it, by clip name, each clip raising those it plays through. Clips that only serve as additive references
        /// don't raise any.
        /// Thread-safe.
        member this.ComputeClipNotifications (time : GameTime, delta : GameTime, animation : Animation, clipNotifications : Map<string, ClipNotification array>) =

            // early-out when no clip has notifications
            if Map.isEmpty clipNotifications then [||]
            else

                // determine whether an animation contributes to the pose, as its evaluation does
                let rec contributes animation =
                    match animation with
                    | Clip (startTime, lifeTimeOpt, rate, _, clipName, _) ->
                        ValueOption.isSome (Animation.tryComputeClipTime time startTime lifeTimeOpt rate) &&
                        ValueOption.isSome (this.TryGetClipDuration clipName)
                    | Snapshot _ -> true
                    | Mix animations -> Array.exists (fun (weight, animation) -> weight > 0.0f && contributes animation) animations
                    | Layer (baseAnimation, layerAnimation, _, _, _, _) -> contributes baseAnimation || contributes layerAnimation
                    | Mirror animation -> contributes animation
                    | RootMotion (_, _, animation) -> contributes animation

                // raise the notifications of each contributing clip, weighing each clip as the pose does
                let phases = this.ComputeSyncPhases (time, delta, animation)
                let clipNotificationDatas = List ()
                let rec computeClipNotifications animation (weight : single) mirrored =
                    match animation with
                    | Clip (startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, playback) ->
                        match clipNotifications.TryGetValue clipName with
                        | (true, notifications) when weight > 0.0f && contributes animation ->
                            match this.TryComputeClipTimes (time, delta, startTime, lifeTimeOpt, rate, syncGroupOpt, clipName, phases, ValueNone) with
                            | ValueSome struct (clipTime, clipTimePrevious) ->
                                let duration = match this.TryGetClipDuration clipName with ValueSome duration -> duration | ValueNone -> 0.0
                                for notification in notifications do
                                    let firings =
                                        Assimp.CountClipTimeCrossings (clipTimePrevious, clipTime, notification.ClipTime.Seconds, duration, playback)
                                    for _ in 1 .. firings do
                                        clipNotificationDatas.Add
                                            { ClipNotificationName = if mirrored then AnimationSkeleton.mirrorName notification.ClipNotificationName else notification.ClipNotificationName
                                              ClipName = clipName
                                              ClipWeight = weight }
                            | ValueNone -> ()
                        | (_, _) -> ()
                    | Snapshot _ -> ()
                    | Mix animations ->
                        let mutable weightTotal = 0.0f
                        for (weight', animation) in animations do
                            if weight' > 0.0f && contributes animation then weightTotal <- weightTotal + weight'
                        for (weight', animation) in animations do
                            if weight' > 0.0f && contributes animation then
                                computeClipNotifications animation (weight * weight' / weightTotal) mirrored
                    | Layer (baseAnimation, layerAnimation, morphTargetFilterOpt, boneFilterOpt, blend, weight') ->
                        if contributes layerAnimation then
                            let weight' = Math.Clamp (weight', 0.0f, 1.0f)
                            let replacesBase = blend.IsOverrideBlend && morphTargetFilterOpt.IsNone && boneFilterOpt.IsNone
                            computeClipNotifications baseAnimation (if replacesBase then weight * (1.0f - weight') else weight) mirrored
                            computeClipNotifications layerAnimation (weight * weight') mirrored
                        else computeClipNotifications baseAnimation weight mirrored
                    | Mirror animation -> computeClipNotifications animation weight (not mirrored)
                    | RootMotion (_, _, animation) -> computeClipNotifications animation weight mirrored
                computeClipNotifications animation 1.0f false
                clipNotificationDatas.ToArray ()

        /// Compute the weights of the morph targets of the scene's first mesh that the given animation gives at the
        /// given time, starting from the default weights, then replace the weights of the morph targets that the
        /// overrides name. A scene whose first mesh has no morph targets gets no weights at all.
        /// Thread-safe.
        member this.ComputeMorphTargetWeights (time : GameTime, animation : Animation, overrides : Map<string, single>) =

            // early-out when the first mesh has no morph targets
            let morphTargets = this.MorphTargets
            if morphTargets.Count = 0 then Array.empty
            else

                // compute the animation's weights
                let pose =
                    let phases = this.ComputeSyncPhases (time, GameTime.zero, animation)
                    match this.TryComputeMorphTargetPose (time, animation, phases, ValueNone) with
                    | ValueSome pose -> pose
                    | ValueNone -> this.MakeMorphTargetPose ()

                // apply the overrides
                if overrides.Count > 0 then
                    for i in 0 .. dec morphTargets.Count do
                        match overrides.TryGetValue morphTargets[i].Name with
                        | (true, weight) -> pose.Weights[i] <- weight
                        | (false, _) -> ()
                pose.Weights

        /// Compute the pose of the given mesh's skeleton that the given animation gives at the given time, starting
        /// from the bind pose, along with the root motion of its root motion clips since the given delta before that
        /// time, as a horizontal translation and a yaw in radians, both in model space.
        /// Thread-safe.
        member this.ComputePose (time : GameTime, delta : GameTime, animation : Animation, mesh : Assimp.Mesh) =
            let skeleton = this.GetAnimationSkeleton mesh
            let phases = this.ComputeSyncPhases (time, delta, animation)
            match this.TryComputeAnimationPose (time, delta, skeleton, animation, phases, ValueNone, ValueNone) with
            | ValueSome struct (pose, motionOpt) ->
                let struct (rootMotion, rootYaw) = match motionOpt with ValueSome motion -> motion | ValueNone -> struct (v3Zero, 0.0f)
                struct (skeleton, pose, rootMotion, rootYaw)
            | ValueNone -> struct (skeleton, skeleton.MakePose (), v3Zero, 0.0f)

        /// Compute the bone ids, parent bone ids (-1 for a skeleton's root bone), offsets, and skinning transforms of
        /// the given mesh's bones that the given animation gives at the given time (see ComputePose), along with their
        /// root motion as a horizontal translation and a yaw in radians, both in model space.
        /// Thread-safe.
        member this.ComputeBoneTransforms (time : GameTime, delta : GameTime, animation : Animation, mesh : Assimp.Mesh) =
            let struct (skeleton, pose, rootMotion, rootYaw) = this.ComputePose (time, delta, animation, mesh)
            let boneTransforms = skeleton.ComputeBoneTransforms pose
            skeleton.ReturnPose pose
            (skeleton.BoneIds, skeleton.BoneParentIds, skeleton.BoneOffsets, boneTransforms, struct (rootMotion, rootYaw))

/// Assimp context operations.
[<RequireQualifiedAccess>]
module AssimpContext =

    let private AssimpContext =
        new ThreadLocal<_> (fun () -> new Assimp.AssimpContext ())

    let private AssimpScenesCached =
        ConcurrentDictionary<string, Assimp.Scene> ()

    let private LoadScene (filePath : string) =
        let scene = AssimpContext.Value.ImportFile (filePath, Constants.Assimp.PostProcessSteps)
        scene.IndexDatasToMetadata () // avoid polluting memory with face data
        scene.ClearUnusedMeshData () // avoid polluting memory with unused mesh data
        scene

    /// Attempt to load an assimp scene from the given file path, using an existing one if already loaded.
    /// Thread-safe.
    let TryGetScene filePath =
        try let scene = AssimpScenesCached.GetOrAdd (filePath, LoadScene)
            Right scene
        with exn ->
            Left ("Could not load assimp scene from '" + filePath + "' due to: " + scstring exn)

    /// Clear the assimp scene cache.
    /// Thread-safe.
    let Wipe () =
        AssimpScenesCached.Clear ()
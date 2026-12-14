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

/// Describes an animation.
type [<SymbolicExpansion; DefaultValue "[[StartTime 0] [LifeTimeOpt None] [Name \"\"] [Playback Loop] [Rate 1] [Weight 1] [BoneFilterOpt None]]">] Animation =
    { StartTime : GameTime
      LifeTimeOpt : GameTime option
      Name : string
      Playback : Playback
      Rate : single
      Weight : single
      BoneFilterOpt : string Set option }

    /// Make an animation value.
    static member make startTime lifeTimeOpt name playback rate weight boneFilterOpt =
        { StartTime = startTime; LifeTimeOpt = lifeTimeOpt; Name = name; Playback = playback; Rate = rate; Weight = weight; BoneFilterOpt = boneFilterOpt }

    /// Make an play-once animation value.
    static member once startTime lifeTimeOpt name =
        Animation.make startTime lifeTimeOpt name Once 1.0f 1.0f None

    /// Make an looping animation value.
    static member loop startTime lifeTimeOpt name =
        Animation.make startTime lifeTimeOpt name Loop 1.0f 1.0f None

    /// Make an bouncing animation value.
    static member bounce startTime lifeTimeOpt name =
        Animation.make startTime lifeTimeOpt name Bounce 1.0f 1.0f None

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

    type [<Struct>] private BoneInfo =
        { BoneOffset : Assimp.Matrix4x4
          mutable BoneTransform : Assimp.Matrix4x4 }

        static member make offset =
            { BoneOffset = offset
              BoneTransform = Unchecked.defaultof<_> }

    type [<NoEquality; NoComparison; Struct>] private MorphTargetChannel =
        { MeshIndices : int array // the meshes whose morph target weights the channel animates
          MorphKeys : Assimp.MeshMorphKey array
          TicksPerSecond : double // the rate of its animation's key times
          Duration : double } // the duration of its animation, in ticks

        static member make meshIndices morphKeys ticksPerSecond duration =
            { MeshIndices = meshIndices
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

    type [<Struct; NoEquality; NoComparison>] AnimationDecomposition =
        { Translation : Assimp.Vector3D
          Rotation : Assimp.Quaternion
          Scaling : Assimp.Vector3D
          Weight : single }

        static member make translation rotation scaling weight =
            { Translation = translation
              Rotation = rotation
              Scaling = scaling
              Weight = weight }

    let private MorphTargetChannelsCached =
        ConcurrentDictionary<_, _> HashIdentity.Reference

    let private AnimationChannelsCached =
        ConcurrentDictionary<_, _> HashIdentity.Reference

    type Assimp.Quaternion with
        
        member this.Scale (scalar : single) =
            Assimp.Quaternion (this.W * scalar, this.X * scalar, this.Y * scalar, this.Z * scalar)

        member this.Add (that : Assimp.Quaternion) =
            Assimp.Quaternion (this.W + that.W, this.X + that.X, this.Y + that.Y, this.Z + that.Z)

        member this.Abs =
            if this.W < 0.0f then this.Scale -1.0f else this

        member this.Dot (q2 : Assimp.Quaternion) =
            this.W * q2.W + this.X * q2.X + this.Y * q2.Y + this.Z * q2.Z

        member this.Normalized =
            let mutable copy = this
            this.Normalize ()
            copy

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

        /// Compute the ticks into its channel that an animation has played at the given time, if it's still playing.
        static member private TryComputeAnimationTicks (time : double, animation : Animation, ticksPerSecond : double, duration : double) =
            let localTime = max 0.0 (time - animation.StartTime.Seconds)
            let playing = match animation.LifeTimeOpt with Some lifeTime -> localTime < lifeTime.Seconds | None -> true
            if playing then
                let localTicks = localTime * double animation.Rate * ticksPerSecond
                let localTicksPlayed =
                    if duration > 0.0 then
                        match animation.Playback with
                        | Once -> min localTicks duration // hold the last pose once played through
                        | Loop -> localTicks % duration
                        | Bounce ->
                            let remainingTicks = localTicks % duration
                            if int (localTicks / duration) % 2 = 1
                            then duration - remainingTicks
                            else remainingTicks
                    else 0.0
                ValueSome localTicksPlayed
            else ValueNone

        /// Compute the weights of each mesh's morph targets, by mesh and then by morph target, as the given animations
        /// drive them, then as the given overrides replace them by morph target name. A morph target that no animation
        /// drives keeps its default weight, and a scene without morph targets gets no weights at all.
        /// Thread-safe.
        member this.ComputeMorphTargetWeights (time : GameTime, animations : Animation array, overrides : Map<string, single>) =

            // early-out when no mesh has morph targets
            if Seq.forall (fun (mesh : Assimp.Mesh) -> mesh.MeshAnimationAttachmentCount = 0) this.Meshes then Array.empty
            else

                // pre-compute morph target channels, each finding its meshes through the node of its name or else by
                // mesh name
                let mutable morphTargetChannels = Unchecked.defaultof<_>
                if not (MorphTargetChannelsCached.TryGetValue (this, &morphTargetChannels)) then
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
                                    let meshIndices =
                                        match this.RootNode.FindNode channel.Name with
                                        | null -> [|for i in 0 .. dec this.Meshes.Count do if this.Meshes[i].Name = channel.Name then i|]
                                        | node -> Array.ofSeq node.MeshIndices
                                    let duration =
                                        if animation.DurationInTicks > 0.0
                                        then animation.DurationInTicks
                                        else morphKeys[dec morphKeys.Length].Time
                                    yield (channel.Name, MorphTargetChannel.make meshIndices morphKeys ticksPerSecond duration)|]
                        morphTargetChannels[animation.Name] <- channels
                    MorphTargetChannelsCached[this] <- morphTargetChannels

                // accumulate the weights the animations drive, by each animation's weight
                let weightses = Array.init this.Meshes.Count (fun i -> Array.zeroCreate<single> this.Meshes[i].MeshAnimationAttachmentCount)
                let weightsAccumulated = Array.zeroCreate<single> this.Meshes.Count
                for animation in animations do
                    let mutable channels = Unchecked.defaultof<_>
                    if morphTargetChannels.TryGetValue (animation.Name, &channels) then
                        for (nodeName, channel) in channels do
                            if (match animation.BoneFilterOpt with Some boneFilter -> boneFilter.Contains nodeName | None -> true) then
                                match Assimp.Scene.TryComputeAnimationTicks (time.Seconds, animation, channel.TicksPerSecond, channel.Duration) with
                                | ValueSome localTicksPlayed ->
                                    for meshIndex in channel.MeshIndices do
                                        let weights = weightses[meshIndex]
                                        let channelWeights = Array.zeroCreate<single> weights.Length
                                        Assimp.InterpolateMorphTargetWeights (localTicksPlayed, channel.Duration, animation.Playback.IsLoop, channel.MorphKeys, channelWeights)
                                        for i in 0 .. dec weights.Length do weights[i] <- weights[i] + channelWeights[i] * animation.Weight
                                        weightsAccumulated[meshIndex] <- weightsAccumulated[meshIndex] + animation.Weight
                                | ValueNone -> ()

                // normalize the driven weights, default the undriven ones, then apply the overrides
                for meshIndex in 0 .. dec this.Meshes.Count do
                    let mesh = this.Meshes[meshIndex]
                    let weights = weightses[meshIndex]
                    let weightAccumulated = weightsAccumulated[meshIndex]
                    for i in 0 .. dec weights.Length do
                        let morphTarget = mesh.MeshAnimationAttachments[i]
                        weights[i] <-
                            match overrides.TryGetValue morphTarget.Name with
                            | (true, weight) -> weight
                            | (false, _) -> if weightAccumulated > 0.0f then weights[i] / weightAccumulated else morphTarget.Weight
                weightses

        static member private UpdateBoneTransforms
            (time : double,
             boneIds : Dictionary<string, int>,
             boneInfos : BoneInfo array,
             boneWrites : int ref, // OPTIMIZATION: bone writes counter prevents us from traversing nodes in the hierarchy that would be redundant (once per duplicated armature).
             animationChannels : Dictionary<AnimationChannelKey, AnimationChannel>,
             animations : Animation array,
             node : Assimp.Node,
             parentTransform : Assimp.Matrix4x4,
             scene : Assimp.Scene) =

            // compute animation decompositions of the current node.
            let mutable nodeTransform = node.Transform // NOTE: if the node is animated, its transform is replaced by that animation entirely.
            let decompositions = List ()
            for animation in animations do
                let mutable animationChannel = Unchecked.defaultof<_>
                if  animationChannels.TryGetValue (AnimationChannelKey.make animation.Name node.Name, &animationChannel) &&
                    (match animation.BoneFilterOpt with Some boneFilter -> boneFilter.Contains node.Name | None -> true) then
                    let duration = animationChannel.Duration
                    match Assimp.Scene.TryComputeAnimationTicks (time, animation, animationChannel.TicksPerSecond, duration) with
                    | ValueSome localTicksPlayed ->
                        // only a loop interpolates past its last key back to its first
                        let wrap = animation.Playback.IsLoop
                        let translation = Assimp.InterpolatePosition (localTicksPlayed, duration, wrap, animationChannel.TranslationKeys)
                        let rotation = Assimp.InterpolateRotation (localTicksPlayed, duration, wrap, animationChannel.RotationKeys)
                        let scaling = Assimp.InterpolateScaling (localTicksPlayed, duration, wrap, animationChannel.ScalingKeys)
                        decompositions.Add (AnimationDecomposition.make translation rotation scaling animation.Weight)
                    | ValueNone -> ()

            // compute local transform from said decompositions
            // TODO: consider using the more accurate approach discussed here -
            // https://theorangeduck.com/page/quaternion-weighted-average
            if decompositions.Count > 0 then
                let mutable translationAccumulated = Assimp.Vector3D 0.0f
                let mutable rotationAccumulated = Assimp.Quaternion (0.0f, 0.0f, 0.0f, 0.0f)
                let mutable scalingAccumulated = Assimp.Vector3D 0.0f
                let mutable weightAccumulated = 0.0f
                for decomposition in decompositions do
                    translationAccumulated <- translationAccumulated + decomposition.Translation * decomposition.Weight
                    rotationAccumulated <-
                        if rotationAccumulated.Dot decomposition.Rotation < 0.0f
                        then rotationAccumulated.Add (decomposition.Rotation.Scale -decomposition.Weight)
                        else rotationAccumulated.Add (decomposition.Rotation.Scale +decomposition.Weight)
                    scalingAccumulated <- scalingAccumulated + decomposition.Scaling * decomposition.Weight
                    weightAccumulated <- weightAccumulated + decomposition.Weight
                scalingAccumulated <- scalingAccumulated / weightAccumulated
                rotationAccumulated <- rotationAccumulated.Scale (1.0f / weightAccumulated)
                rotationAccumulated <- rotationAccumulated.Abs.Normalized
                translationAccumulated <- translationAccumulated / weightAccumulated
                nodeTransform <- // TODO: see if there's a faster way to construct a TRS matrix here.
                    Assimp.Matrix4x4.FromScaling scalingAccumulated *
                    Assimp.Matrix4x4 (rotationAccumulated.GetMatrix ()) *
                    Assimp.Matrix4x4.FromTranslation translationAccumulated

            // compute current transform and assign the final bone transform where applicable
            let accumulatedTransform = nodeTransform * parentTransform
            let mutable boneId = Unchecked.defaultof<_>
            if boneIds.TryGetValue (node.Name, &boneId) then
                let boneOffset = boneInfos[boneId].BoneOffset
                boneInfos[boneId].BoneTransform <- boneOffset * accumulatedTransform
                boneWrites.Value <- inc boneWrites.Value

            // recur if there are still bones left to write
            if boneWrites.Value < boneInfos.Length then
                for i in 0 .. dec node.ChildCount do
                    let child = node.Children[i]
                    Assimp.Scene.UpdateBoneTransforms (time, boneIds, boneInfos, boneWrites, animationChannels, animations, child, accumulatedTransform, scene)

        /// Compute the bone ids, offsets, and animated transforms of the mesh's bones in the given scene.
        /// Thread-safe.
        member this.ComputeBoneTransforms (time : GameTime, animations : Animation array, mesh : Assimp.Mesh) =

            // pre-compute animation channels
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

            // log if there are more bones than we currently support
            if mesh.Bones.Count >= Constants.Render.BonesMax then
                Log.warn ("Assimp mesh bone count exceeded currently supported number of bones in scene '" + this.Name + "'.")

            // pre-compute bone id dict and bone info storage (these should probably persist outside of this function and be reused)
            let boneIds = dictPlus StringComparer.Ordinal []
            let boneInfos = Array.zeroCreate<_> mesh.Bones.Count
            for boneId in 0 .. dec mesh.Bones.Count do
                let bone = mesh.Bones[boneId]
                let boneName = bone.Name
                boneIds[boneName] <- boneId
                boneInfos[boneId] <- BoneInfo.make bone.OffsetMatrix

            // write bone transforms to bone infos array
            Assimp.Scene.UpdateBoneTransforms (time.Seconds, boneIds, boneInfos, ref 0, animationChannels, animations, this.RootNode, Assimp.Matrix4x4.Identity, this)

            // convert bone info transforms to Nu's m4 representation
            let boneOffsets = Array.zeroCreate boneInfos.Length
            let boneTransforms = Array.zeroCreate boneInfos.Length
            for i in 0 .. dec boneInfos.Length do
                let boneInfo = &boneInfos[i]
                boneOffsets[i] <- Assimp.ExportMatrix boneInfo.BoneOffset
                boneTransforms[i] <- Assimp.ExportMatrix boneInfo.BoneTransform
            (boneIds, boneOffsets, boneTransforms)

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
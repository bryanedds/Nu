// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open Prime

/// Describes the form of an element's presence.
type [<StructuralEquality; StructuralComparison; Struct>] Presence =

    /// An interior element so you have to be closer to see them.
    | Interior

    /// An exterior element so you can see them from a distance.
    | Exterior

    /// Always visible.
    | Omnipresent

    /// Determine the equality of presence values.
    static member equals (left : Presence) (right : Presence) =
        match left with
        | Interior -> right.IsInterior
        | Exterior -> right.IsExterior
        | Omnipresent -> right.IsOmnipresent

    /// Determines the highest override in the context of the given presence configuration.
    static member highestOverride2 override_ (overrides : Presence voption array) =
        let mutable highest = override_
        for override_ in overrides do
            if override_ > highest then highest <- override_
        highest

    /// Determines the highest override in the context of the given presence configuration.
    static member highestOverride (overrides : Presence voption array) =
        Presence.highestOverride2 ValueNone overrides

    /// Determines if a bounds intersection is taking place in the context of the given presence configuration.
    static member intersects3d (frustumInteriorOpt : Frustum voption) (frustumExterior : Frustum) (lightProbe : bool) presence (bounds : Box3) =
        if not lightProbe then
            match presence with
            | Interior -> match frustumInteriorOpt with ValueSome frustumInterior -> frustumInterior.Intersects bounds | ValueNone -> false
            | Exterior -> frustumExterior.Intersects bounds || (match frustumInteriorOpt with ValueSome frustumInterior -> frustumInterior.Intersects bounds | ValueNone -> false)
            | Omnipresent -> true
        else true
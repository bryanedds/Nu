// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open Prime
open Nu

/// A ring menu's selected item, which the ring turns to bring to the top.
type RingSelection =
    { RingItemOpt : string option
      RingSpin : single // which way it last turned, 1 clockwise, -1 counterclockwise, for breaking the tie of a half turn
      RingRotation : single }

type CharacterInputState =
    | NoInput
    | RegularMenu of RingSelection
    | TechMenu of RingSelection
    | ItemMenu of RingSelection
    | AimReticles of string * AimType * CharacterIndex option

    member this.AimType =
        match this with
        | NoInput | RegularMenu _ | TechMenu _ | ItemMenu _ -> NoAim
        | AimReticles (_, aimType, _) -> aimType
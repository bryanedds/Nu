// Zombie Game.
// Copyright (C) Bryan Edds.

namespace ZombieGame
open System.Numerics
open Prime
open Nu

/// The keys that mean the same thing in play and on the screens over it.
[<RequireQualifiedAccess>]
module Input =

    /// Check that acting was just pressed - examining, opening, taking, firing, paging on or confirming.
    let isActPressed world =
        World.isKeyboardKeyPressed KeyboardKey.Space world ||
        World.isKeyboardKeyPressed KeyboardKey.Enter world

    /// Get the move just pressed through a menu, x across and y down.
    let getMovePressed world =
        v2i
            ((if World.isKeyboardKeyPressed KeyboardKey.D world then 1 else 0) - (if World.isKeyboardKeyPressed KeyboardKey.A world then 1 else 0))
            ((if World.isKeyboardKeyPressed KeyboardKey.S world then 1 else 0) - (if World.isKeyboardKeyPressed KeyboardKey.W world then 1 else 0))
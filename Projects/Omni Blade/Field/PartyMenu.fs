// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open Prime
open Nu

/// What can be selected in the party menu.
type PartySelection =
    | PartyTeammate of int
    | PartyMember of int
    | PartyConfirm

type PartyMenuState =
    | PartyMenuOpened of PartySelection
    | PartyMenuClosed

type [<SymbolicExpansion>] PartyMenu =
    { PartyMenuState : PartyMenuState
      PartyMenuSelections : int list }
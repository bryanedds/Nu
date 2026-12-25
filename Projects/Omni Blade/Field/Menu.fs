// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open Prime
open Nu

/// TODO: rename this to something more general since this is also used for current equip info display.
type MenuUse =
    { MenuUseSelection : int * ItemType
      MenuUseLine1 : string
      MenuUseLine2 : string
      MenuUseLine3 : string
      MenuUseTeammateOpt : int option }

    static member make selection line1 line2 line3 =
        { MenuUseSelection = selection
          MenuUseLine1 = line1
          MenuUseLine2 = line2
          MenuUseLine3 = line3
          MenuUseTeammateOpt = match snd selection with Consumable _ -> Some 0 | _ -> None }

    static member makeFromConsumableData selection (cd : ConsumableData) =
        let prompt = "Use " + cd.ConsumableType.Name + " on whom?"
        let effect = "Effect: " + cd.Description
        MenuUse.make selection prompt effect ""

    static member makeFromWeaponData selection (wd : WeaponData) =
        let prompt = wd.WeaponType.Name
        let stats = "(Pow: " + string wd.PowerBase + " | Mag: " + string wd.MagicBase + ")"
        let description = "Description: " + wd.Description
        MenuUse.make selection prompt stats description

    static member makeFromArmorData selection (ad : ArmorData) =
        let prompt = ad.ArmorType.Name
        let stats = "(Edr: " + string ad.EnduranceBaseDisplay + " | Mnd: " + string ad.MindBaseDisplay + ")"
        let description = "Description: " + ad.Description
        MenuUse.make selection prompt stats description

    static member makeFromAccessoryData selection (ad : AccessoryData) =
        let prompt = ad.AccessoryType.Name
        let effect = "Effect: " + ad.Description
        MenuUse.make selection prompt effect ""

    static member tryMakeFromSelection selection =
        match snd selection with
        | Consumable ty ->
            match Map.tryFind ty Data.Value.Consumables with
            | Some cd -> MenuUse.makeFromConsumableData selection cd |> Some
            | None -> None
        | Equipment ty ->
            match ty with
            | WeaponType name ->
                match Map.tryFind name Data.Value.Weapons with
                | Some wd -> MenuUse.makeFromWeaponData selection wd |> Some
                | None -> None
            | ArmorType name ->
                match Map.tryFind name Data.Value.Armors with
                | Some ad -> MenuUse.makeFromArmorData selection ad |> Some
                | None -> None
            | AccessoryType name ->
                match Map.tryFind name Data.Value.Accessories with
                | Some ad -> MenuUse.makeFromAccessoryData selection ad |> Some
                | None -> None
        | KeyItem keyItem ->
            let description = // TODO: pull this from key item data.
                match keyItem with
                | NonExistentKey -> "No man may hold this."
                | BrassKey -> "A polished brass key adorned with a lamb's head."
                | IronKey -> "A slightly rusted iron key adorned with goat horns."
                | CopperKey -> "A brass key adorned with a green eye."
                | AluminumKey -> "A cheap looking key."
                | PewterKey -> "A weathered key. It looks bent but usable."
                | SteelKey -> "A key made of steel adorned with a crown."
            Some (MenuUse.make selection keyItem.Name "(Key Item)" description)
        | Stash _ -> None

type EquipType =
    | EquipWeapon of WeaponType option
    | EquipArmor of ArmorType option
    | EquipAccessory of AccessoryType option

    member this.ItemName =
        match this with
        | EquipWeapon weaponTypeOpt -> weaponTypeOpt |> Option.map _.Name |> Option.defaultValue "None"
        | EquipArmor armorTypeOpt -> armorTypeOpt |> Option.map _.Name |> Option.defaultValue "None"
        | EquipAccessory accessoryTypeOpt -> accessoryTypeOpt |> Option.map _.Name |> Option.defaultValue "None"

/// What can be selected when equipping.
type EquipSelection =
    | EquipItem of int
    | EquipCurrent
    | EquipClose

type Equip =
    { EquipType : EquipType
      EquipPage : int
      EquipSelection : EquipSelection
      EquipMenuUseOpt : MenuUse option }

    /// Whether an item's been chosen that isn't what the teammate has equipped.
    static member isChanging (teammate : Teammate) equip =
        match equip.EquipType with
        | EquipWeapon weaponTypeOpt -> teammate.WeaponOpt <> weaponTypeOpt
        | EquipArmor armorTypeOpt -> teammate.ArmorOpt <> armorTypeOpt
        | EquipAccessory accessoryTypeOpt -> teammate.Accessories <> Option.toList accessoryTypeOpt

    /// The type of equipment being chosen, as what the teammate has equipped.
    static member getCurrentType (teammate : Teammate) equip =
        match equip.EquipType with
        | EquipWeapon _ -> EquipWeapon teammate.WeaponOpt
        | EquipArmor _ -> EquipArmor teammate.ArmorOpt
        | EquipAccessory _ -> EquipAccessory (List.tryHead teammate.Accessories)

    /// Whether there's a button for what's equipped now or for the item chosen to replace it.
    static member hasCurrent teammate equip =
        Equip.isChanging teammate equip || (Equip.getCurrentType teammate equip).ItemName <> "None"

/// What can be selected in the team menu.
type TeamSelection =
    | TeamTeammate
    | TeamAutoMap
    | TeamWeapon
    | TeamArmor
    | TeamAccessory

type MenuTeam =
    { TeamIndex : int
      TeamIndices : int list
      TeamSelectionOpt : TeamSelection option
      TeamEquipOpt : Equip option }

    static member make selectionOpt (team : Map<int, Teammate>) =
        { TeamIndex = 0
          TeamIndices = Map.toKeyList team
          TeamSelectionOpt = selectionOpt
          TeamEquipOpt = None }

    static member tryGetTeammate (team : Map<int, Teammate>) menuTeam =
        Map.tryFind menuTeam.TeamIndex team

    static member tryGetTeammateAndCharacterData team menuTeam =
        match MenuTeam.tryGetTeammate team menuTeam with
        | Some teammate ->
            match Map.tryFind teammate.CharacterType Data.Value.Characters with
            | Some characterData -> Some (teammate, characterData)
            | None -> None
        | None -> None

    static member tryGetCharacterData team menuTeam =
        let tacdOpt = MenuTeam.tryGetTeammateAndCharacterData team menuTeam
        Option.map snd tacdOpt

type MenuInventory =
    { InventoryPage : int
      InventorySelectionOpt : int option }

    static member initial =
        { InventoryPage = 0
          InventorySelectionOpt = None }

/// What can be selected in the techs menu.
type TechsSelection =
    | TechsTeammate
    | TechsTech of int

type MenuTechs =
    { TeamIndex : int
      TechsSelectionOpt : TechsSelection option
      TechIndexOpt : int option }

    static member initial =
        { TeamIndex = 0
          TechsSelectionOpt = None
          TechIndexOpt = None }

type MenuKeyItems =
    { KeyItemsPage : int
      KeyItemsSelectionOpt : int option }

    static member initial =
        { KeyItemsPage = 0
          KeyItemsSelectionOpt = None }

/// What can be selected in the options menu.
type OptionsSelection =
    | OptionsBattleSpeed of BattleSpeed
    | OptionsSongVolumeDown
    | OptionsSongVolumeUp
    | OptionsFullScreen
    | OptionsHardcoreMode
    | OptionsQuit

type MenuOptions =
    { OptionsSelectionOpt : OptionsSelection option
      OptionsQuitPromptOpt : bool option } // when asking whether to quit, whether quitting's selected

    static member initial =
        { OptionsSelectionOpt = None
          OptionsQuitPromptOpt = None }

type MenuState =
    | MenuTeam of MenuTeam
    | MenuAutoMap of bool // whether closing the menu's selected rather than going back to the team
    | MenuInventory of MenuInventory
    | MenuTechs of MenuTechs
    | MenuKeyItems of MenuKeyItems
    | MenuOptions of MenuOptions
    | MenuCloseSelected of MenuState // the sidebar's close button selected, over the menu to go back to, shown empty
    | MenuClosed

type [<SymbolicExpansion>] Menu =
    { MenuState : MenuState
      MenuUseOpt : MenuUse option }
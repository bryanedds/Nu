// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open System.IO
open System.Numerics
open Prime
open Nu
open CueSystem

type FieldMessage =
    | Update
    | UpdateFieldTransition
    | AdvanceTime
    | UpdateAvatarBodyTracking
    | AvatarBodyTransform of BodyTransformData
    | AvatarBodyPenetration of BodyPenetrationData
    | AvatarBodySeparationExplicit of BodySeparationExplicitData
    | AvatarBodySeparationImplicit of BodySeparationImplicitData
    | ScreenTransitioning of bool
    | ScreenDeselecting
    | FinishQuitting
    | TryCommencingBattle of BattleType * Advent Set
    | MenuTeamOpen
    | MenuTeamAlly of int
    | MenuTeamEquip of EquipType
    | MenuTeamEquipMenuUseOpen
    | MenuTeamEquipMenuUseClose
    | MenuTeamEquipPageUp
    | MenuTeamEquipPageDown
    | MenuTeamEquipSelect of int * (ItemType * int Option)
    | MenuTeamEquipDeselect
    | MenuTeamEquipConfirm
    | MenuTeamEquipCancel
    | MenuAutoMapOpen
    | MenuInventoryOpen
    | MenuInventoryPageUp
    | MenuInventoryPageDown
    | MenuInventorySelect of int * (ItemType * int Option)
    | MenuInventoryUse of int
    | MenuInventoryCancel
    | MenuTechsOpen
    | MenuTechsAlly of int
    | MenuTechsSelect of int
    | MenuTechClose
    | MenuKeyItemsOpen
    | MenuKeyItemsPageUp
    | MenuKeyItemsPageDown
    | MenuKeyItemsSelect of int * (ItemType * int Option)
    | MenuOptionsOpen
    | MenuOptionsSelectBattleSpeed of BattleSpeed
    | MenuOptionsHardcoreModeToggle
    | MenuOptionsQuitPrompt
    | MenuOptionsQuitConfirm
    | MenuOptionsQuitCancel
    | MenuOptionsSongVolumeDown
    | MenuOptionsSongVolumeUp
    | MenuEnter
    | MenuExit
    | MenuToggle
    | MenuPageUp
    | MenuPageDown
    | MenuClose
    | PartyMenuOpen
    | PartyMenuSelect of int
    | PartyMenuDeselect of int
    | PartyMenuClose
    | ShopBuy
    | ShopSell
    | ShopPageUp
    | ShopPageDown
    | ShopSelect of int * (ItemType * int Option)
    | ShopConfirmAccept
    | ShopConfirmDecline
    | ShopLeave
    | PromptLeft
    | PromptRight
    | Interact
    | SkipDialog
    | MoveCursor of Direction
#if DEV
    | ReloadProps
#endif
    interface Message

type FieldCommand =
    | Click of Entity
    | ProcessKeyInput
    | ProcessTouchInput of Vector2
    | UpdateEye
    | WarpAvatar of Vector3
    | StartPlaying
    | StartQuitting
    | CommencingBattle of BattleData
    | CommenceBattle of BattleData * PrizePool
    | MenuOptionsToggleFullScreen
    | Nop
    interface Command

type [<SymbolicExpansion>] Options =
    { BattleSpeed : BattleSpeed
      HardcoreMode : bool
      SongVolume : single }

type FieldState =
    | Playing
    | Battling of BattleData * PrizePool
    | Quit

type FieldTransition =
    { FieldType : FieldType
      FieldDestination : Vector3
      FieldDirection : Direction
      FieldTransitionTime : int64 }

[<RequireQualifiedAccess>]
module Field =

    type [<ReferenceEquality; SymbolicExpansion>] Field =
        private
            { FieldTime_ : int64
              FieldState_ : FieldState
              SaveSlot_ : SaveSlot
              OmniSeedState_ : OmniSeedState
              Avatar_ : Avatar
              AvatarCollidedPropIds_ : int list
              AvatarSeparatedPropIds_ : int list
              AvatarIntersectedPropIds_ : int list
              Team_ : Map<int, Teammate>
              SpiritRate_ : single
              SpiritActivity_ : single
              Spirits_ : Spirit array
              Advents_ : Advent Set
              Props_ : Map<int, Prop>
              Inventory_ : Inventory
              Menu_ : Menu
              PartyMenu_ : PartyMenu
              ShopOpt_ : Shop option
              Options_ : Options
              CueDefinitions_ : CueSystem.CueDefinitions
              CueDefinitionsOriginal_ : CueSystem.CueDefinitions
              Cue_ : CueSystem.Cue
              Tint_ : Color
              ScreenTransitioning_ : bool
              FieldTransitionOpt_ : FieldTransition option
              DialogOpt_ : Dialog option
              FieldSongTimeOpt_ : int64 option
              AutoMaps_ : Map<FieldType, Vector2i Set>
              FieldType_ : FieldType }

        (* Local Properties *)
        member this.FieldTime = this.FieldTime_
        member this.FieldState = this.FieldState_
        member this.OmniSeedState = this.OmniSeedState_
        member this.Avatar = this.Avatar_
        member this.AvatarCollidedPropIds = this.AvatarCollidedPropIds_
        member this.AvatarSeparatedPropIds = this.AvatarSeparatedPropIds_
        member this.AvatarIntersectedPropIds = this.AvatarIntersectedPropIds_
        member this.Team = this.Team_
        member this.SpiritActivity = this.SpiritActivity_
        member this.Spirits = this.Spirits_
        member this.Advents = this.Advents_
        member this.Props = this.Props_
        member this.Inventory = this.Inventory_
        member this.Menu = this.Menu_
        member this.PartyMenu = this.PartyMenu_
        member this.ShopOpt = this.ShopOpt_
        member this.Options = this.Options_
        member this.CueDefinitions = this.CueDefinitions_
        member this.CueDefinitionsOriginal = this.CueDefinitionsOriginal_
        member this.Cue = this.Cue_
        member this.Tint = this.Tint_
        member this.ScreenTransitioning = this.ScreenTransitioning_
        member this.FieldTransitionOpt = this.FieldTransitionOpt_
        member this.DialogOpt = this.DialogOpt_
        member this.FieldSongTimeOpt = this.FieldSongTimeOpt_
        member this.AutoMaps = this.AutoMaps_
        member this.FieldType = this.FieldType_

    (* Low-Level Operations *)

    let private ChecksumToken =
        "\n[H3CK$UM:"

    let private makePropState time propDescriptor =
        match propDescriptor.PropData with
        | Sprite (_, image, color, blend, emission, flip, visible) -> SpriteState (image, color, blend, emission, flip, visible)
        | Door _ -> DoorState false
        | Switch (_, _, _, _, _) -> NilState
        | Character (characterType, direction, _, _, _, _) ->
            let animationSheet =
                match Data.Value.Characters.TryGetValue characterType with
                | (true, characterData) -> characterData.AnimationSheet
                | (false, _) -> Assets.Field.JinnAnimationSheet
            let characterAnimationState =
                { StartTime = time
                  AnimationSheet = animationSheet
                  CharacterAnimationType = IdleAnimation
                  MaterializationOpt = None
                  Direction = direction }
            CharacterState (Color.One, characterAnimationState)
        | Portal _ | Chest _ | Sensor _ | Npc _ | NpcBranching _ | Shopkeep _ | Seal _ | Flame _ | SavePoint | ChestSpawn | PortalSpawn | EmptyProp -> NilState

    let private makeProps time fieldType omniSeedState =
        match Map.tryFind fieldType Data.Value.Fields with
        | Some fieldData ->
            FieldData.getPropDescriptors omniSeedState fieldData |>
            Map.ofListBy (fun propDescriptor ->
                let propState = makePropState time propDescriptor
                let prop = Prop.make propDescriptor.PropPerimeter propDescriptor.PropElevation propDescriptor.PropData propState propDescriptor.PropId
                (propDescriptor.PropId, prop))
        | None -> Map.empty

    let private makeBattleFromTeam hardcoreMode battleSpeed inventory (team : Map<int, Teammate>) prizePool battleData =
        let party = team |> Map.toList |> List.tryTake 3
        let allyPositions =
            if List.length party < 3
            then List.take 2 battleData.BattleAllyPositions
            else List.take 1 battleData.BattleAllyPositions @ List.skip 2 battleData.BattleAllyPositions
        let party =
            List.mapi
                (fun index (teamIndex, teammate) ->
                    match Map.tryFind teammate.CharacterType Data.Value.Characters with
                    | Some characterData ->
                        // TODO: bounds checking
                        let size = Constants.Gameplay.CharacterSize
                        let celSize = Constants.Gameplay.CharacterCelSize
                        let position = if party.Length = 1 then allyPositions[teamIndex] + Constants.Battle.CharacterOffset else allyPositions[teamIndex]
                        let bounds = box3 position size
                        let characterIndex = AllyIndex teamIndex
                        let characterType = characterData.CharacterType
                        let boss = characterData.Boss
                        let animationSheet = characterData.AnimationSheet
                        let direction = Direction.ofVector3 -bounds.Bottom
                        let actionTime = 1000.0f - Constants.Battle.AllyActionTimeSpacing * single index
                        let characterState = CharacterState.make characterData teammate.HitPoints teammate.TechPoints teammate.ExpPoints teammate.WeaponOpt teammate.ArmorOpt teammate.Accessories
                        let conjureChargeRemainder = teammate.ConjureChargeRemainder
                        let character = Character.make bounds characterIndex 0 characterType boss animationSheet celSize direction characterState conjureChargeRemainder None actionTime
                        character
                    | None -> failwith ("Could not find CharacterData for '" + scstring teammate.CharacterType + "'."))
                party
        Battle.makeFromParty hardcoreMode inventory party prizePool battleSpeed battleData

    let rec detokenize (field : Field) (text : string) =
        text
            .Replace("$FEE", scstring (getRecruitmentFee field))
            .Replace("$GOLD", scstring field.Inventory.Gold)

    and getRecruitmentFee (field : Field) =
        let advents = Set.ofArray [|ShadeRecruited; MaelRecruited; RiainRecruited; PericRecruited|]
        let recruiteds = Set.intersect advents field.Advents
        let recruited = Set.count recruiteds
        match Array.tryItem recruited Constants.Field.RecruitmentFees with
        | Some recruitmentFee -> recruitmentFee
        | None -> 0

    let hasAutoMap field =
        match Data.Value.Fields.TryGetValue field.FieldType_ with
        | (true, fieldData) ->
            match FieldData.tryGetTileMap field.OmniSeedState_ fieldData with
            | Some (Choice3Of4 (_, _, _)) -> true
            | Some _ | None -> false
        | (false, _) -> false

    let getParty field =
        field.Team_ |>
        Map.filter (fun _ teammate -> Option.isSome teammate.PartyIndexOpt) |>
        Map.toSeq |>
        Seq.tryTake 3 |>
        Map.ofSeq

    let getFieldSongOpt field =
        match Data.Value.Fields.TryGetValue field.FieldType_ with
        | (true, fieldData) -> fieldData.FieldSongOpt
        | (false, _) -> None

    let getProp propId field =
        field.Props_[propId]

    let getChests field =
        field.Props_ |>
        Map.toValueArray |>
        Array.choose (fun prop ->
            match prop.PropData with
            | Chest (_, _, id, _, _, _) -> Some (Chest.make prop.Perimeter (field.Advents.Contains (Opened id)))
            | _ -> None)

    let getNonWarpPortals field =
        field.Props_ |>
        Map.toValueArray |>
        Array.choose (fun prop ->
            match prop.PropData with
            | Portal (portalType, _, _, _, _, _, requirements) when portalType <> WarpPortal -> Some (Portal.make prop.Perimeter (field.Advents.IsSupersetOf requirements))
            | _ -> None)

    let getNarratives field =
        field.Props_ |>
        Map.toValueArray |>
        Array.choose (fun prop ->
            let activeOpt =
                match prop.PropData with
                | Character (_, _, _, _, _, requirements) -> Some (field.Advents.IsSupersetOf requirements)
                | Npc (npcType, _, _, requirements) -> Some (field.Advents.IsSupersetOf requirements && NpcType.exists field.Advents npcType)
                | NpcBranching (npcType, _, _, requirements) -> Some (field.Advents.IsSupersetOf requirements && NpcType.exists field.Advents npcType)
                | _ -> None
            match activeOpt with
            | Some active -> Some (Narrative.make prop.Perimeter active)
            | None -> None)

    let getShowUnopenedChests (field : Field) =
        match Map.tryFind field.FieldType Data.Value.Fields with
        | Some fieldData -> fieldData.ShowUnopenedChests
        | None -> true

    let tryGetFacingInteraction (prop : Prop) (field : Field) =
        match prop.PropData with
        | Sprite _ -> None
        | Portal (_, _, _, _, _, _, _) -> None
        | Door _ -> Some "Open"
        | Chest (_, _, chestId, _, _, _) -> if Set.contains (Opened chestId) field.Advents then None else Some "Open"
        | Switch (_, _, _, _, _) -> Some "Use"
        | Sensor (_, _, _, _, _) -> None
        | Character (_, _, _, isRising, _, _) ->
            if isRising then
                if prop.Perimeter.Bottom.Y - field.Avatar_.Perimeter.Bottom.Y > 40.0f // NOTE: just a bit of hard-coding to ensure player is interacting with the character from the south.
                then Some "Talk"
                else None
            else Some "Talk"
        | Npc _ | NpcBranching _ -> Some "Talk"
        | Shopkeep _ -> Some "Shop"
        | Seal _ -> Some "Touch"
        | Flame _ | SavePoint | ChestSpawn | PortalSpawn | EmptyProp -> None

    let facingProp propId (field : Field) =
        match field.Props_.TryGetValue propId with
        | (true, prop) ->
            let v = prop.Perimeter.Bottom - field.Avatar_.Perimeter.Bottom
            let direction = Direction.ofVector3 v
            direction <> field.Avatar_.Direction.Opposite
        | (false, _) -> false

    let getFacingProps (field : Field) =
        List.filter
            (fun propId -> facingProp propId field)
            field.AvatarIntersectedPropIds

    let tryGetFacingProp (field : Field) =
        match getFacingProps field with
        | head :: _ -> Some (field.Props_[head])
        | [] -> None

    // NOTE: I really don't like the need to do these inefficient reverse map look-ups as a matter of course. Perhaps
    // there's an elegant alternative that is more performant.
    let tryGetPropIdByData predicate field =
        Map.tryFindKey (fun _ (prop : Prop) ->
            predicate prop.PropData)
            field.Props_

    let touchingSavePoint (field : Field) =
        List.exists (fun propId ->
            match field.Props_.TryGetValue propId with
            | (true, prop) -> prop.PropData = SavePoint
            | (false, _) -> false)
            field.AvatarIntersectedPropIds

    let tryGetInteraction (field : Field) =
        match field.DialogOpt with
        | Some dialog ->
            if  Dialog.canAdvance (detokenize field) dialog &&
                not
                    (Dialog.isExhausted (detokenize field) dialog &&
                     Option.isSome dialog.DialogPromptOpt)
            then Some "Next"
            else None
        | None ->
            if touchingSavePoint field then
                Some "Save"
            else
                match tryGetFacingProp field with
                | Some prop -> tryGetFacingInteraction prop field
                | None -> None

    let tryGetTouchingPortal (field : Field) =
        field.AvatarIntersectedPropIds |>
        List.choose (fun propId ->
            match field.Props_.TryGetValue propId with
            | (true, prop) ->
                match prop.PropData with
                | Portal (portalType, _, _, fieldType, portalIndex, _, requirements) ->
                    if field.Advents.IsSupersetOf requirements then
                        match Map.tryFind fieldType Data.Value.Fields with
                        | Some fieldData ->
                            match FieldData.tryGetPortal field.OmniSeedState portalIndex fieldData with
                            | Some portal ->
                                match portal.PropData with
                                | Portal (_, _, direction, _, _, extended, _) ->
                                    let destination =
                                        match direction with
                                        | Upward -> portal.PropPerimeter.Top + v3 0.0f 8.0f 0.0f + if extended then v3 0.0f 48.0f 0.0f else v3Zero
                                        | Rightward -> portal.PropPerimeter.Right + v3 32.0f 0.0f 0.0f + if extended then v3 48.0f 0.0f 0.0f else v3Zero
                                        | Downward -> portal.PropPerimeter.Bottom + v3 0.0f -54.0f 0.0f - if extended then v3 0.0f 48.0f 0.0f else v3Zero
                                        | Leftward -> portal.PropPerimeter.Left + v3 -32.0f 0.0f 0.0f - if extended then v3 48.0f 0.0f 0.0f else v3Zero
                                    let isWarp =
                                        match portalType with
                                        | AirPortal | StairsPortal (_, false) -> false
                                        | WarpPortal | StairsPortal (_, true) -> true
                                    Some (fieldType, destination, direction, isWarp)
                                | _ -> None
                            | None -> None
                        | None -> None
                    else None
                | _ -> None
            | _ -> None) |>
        List.tryHead

    let getTouchedSensors (field : Field) =
        List.choose (fun propId ->
            match field.Props_.TryGetValue propId with
            | (true, prop) ->
                match prop.PropData with
                | Sensor (sensorType, _, cue, _, requirements) -> Some (sensorType, cue, requirements)
                | _ -> None
            | (false, _) -> None)
            field.AvatarCollidedPropIds

    let getUntouchedSensors (field : Field) =
        List.choose (fun propId ->
            match field.Props_.TryGetValue propId with
            | (true, prop) ->
                match prop.PropData with
                | Sensor (sensorType, _, cue, _, requirements) -> Some (sensorType, cue, requirements)
                | _ -> None
            | (false, _) -> None)
            field.AvatarSeparatedPropIds

    let hasEncounters (field : Field) =
        match Data.Value.Fields.TryGetValue field.FieldType with
        | (true, fieldData) -> Option.isSome fieldData.EncounterTypeOpt
        | (false, _) -> false

    let setFieldType time fieldType field =
        match Map.tryFind fieldType Data.Value.Fields with
        | Some fieldData ->
            { field with
                FieldType_ = fieldType
                SpiritRate_ = fieldData.EncounterRate
                SpiritActivity_ = 0.0f
                Spirits_ = [||]
                Props_ = makeProps time fieldType field.OmniSeedState_
                FieldSongTimeOpt_ = None }
        | None -> field

    let mapAvatar mapper field =
        let avatar = mapper field.Avatar_
        if avatar =/= field.Avatar_
        then { field with Avatar_ = avatar }
        else field

    let mapAvatarCollidedPropIds mapper field =
        let propIds = mapper field.AvatarCollidedPropIds_
        if propIds =/= field.AvatarCollidedPropIds_
        then { field with AvatarCollidedPropIds_ = propIds }
        else field

    let mapAvatarSeparatedPropIds mapper field =
        let propIds = mapper field.AvatarSeparatedPropIds_
        if propIds =/= field.AvatarSeparatedPropIds_
        then { field with AvatarSeparatedPropIds_ = propIds }
        else field

    let mapAvatarIntersectedPropIds mapper field =
        let propIds = mapper field.AvatarIntersectedPropIds_
        if propIds =/= field.AvatarIntersectedPropIds_
        then { field with AvatarIntersectedPropIds_ = propIds }
        else field

    let mapTeam mapper field =
        { field with Team_ = mapper field.Team_ }

    let mapParty mapper field =
        let party = getParty field
        mapTeam (Map.map (fun teamIndex teammate ->
            if Map.containsKey teamIndex party
            then mapper teammate
            else teammate))
            field

    let mapBench mapper field =
        let party = getParty field
        mapTeam (Map.map (fun teamIndex teammate ->
            if not (Map.containsKey teamIndex party)
            then mapper teammate
            else teammate))
            field

    let mapTeammate mapper teamIndex field =
        mapTeam (fun team ->
            match Map.tryFind teamIndex team with
            | Some teammate -> Map.add teamIndex (mapper teammate) team
            | None -> team)
            field

    let mapAdvents mapper field =
        let advents = mapper field.Advents_
        if advents =/= field.Advents_ then { field with Advents_ = advents }
        else field

    let mapProps mapper field =
        { field with Props_ = mapper field.Props_ }

    let mapProp mapper propId field =
        match Map.tryFind propId field.Props_ with
        | Some prop -> mapProps (Map.add propId (mapper prop)) field
        | None -> field
    
    let mapPropState mapper propId field =
        mapProp (Prop.mapPropState mapper) propId field

    let mapInventory mapper field =
        { field with Inventory_ = mapper field.Inventory_ }

    let mapMenu mapper field =
        { field with Menu_ = mapper field.Menu_ }

    let mapMenuState mapper field =
        mapMenu (fun menu -> { menu with MenuState = mapper menu.MenuState }) field

    let mapPartyMenu mapper field =
        { field with PartyMenu_ = mapper field.PartyMenu_ }

    let mapShopOpt mapper field =
        { field with ShopOpt_ = mapper field.ShopOpt_ }

    let mapOptions mapper field =
        { field with Options_ = mapper field.Options_ }

    let setCueDefinitions definitions field =
        { field with CueDefinitions_ = definitions }

    let setCue cue field =
        { field with Cue_ = cue }

    let setTint tint field =
        { field with Tint_ = tint }

    let setScreenTransitioning screenTransitioning field =
        { field with ScreenTransitioning_ = screenTransitioning }

    let setFieldTransitionOpt transitionOpt field =
        { field with FieldTransitionOpt_ = transitionOpt }

    let setDialogOpt dialogOpt field =
        { field with DialogOpt_ = dialogOpt }

    let setFieldSongTimeOpt songTimeOpt field =
        { field with FieldSongTimeOpt_ = songTimeOpt }

    (* Mid-Level Operations *)

    let clearSpirits field =
        { field with SpiritActivity_ = 0.0f; Spirits_ = [||] }

    let recruit allyType (field : Field) =
        let highestLevel = field.Team |> Map.toValueList |> List.map _.Level |> Seq.sortDescending |> Seq.headOrDefault 1
        let level = max 1 highestLevel
        let index = Map.count field.Team
        let teammate = Teammate.make level index allyType
        mapTeam (Map.add index teammate) field

    let arrangeTeam (order : int list) field =
        let (_, team) =
            Map.fold (fun (lastIndex, team) teamIndex (teammate : Teammate) ->
                match List.tryFindIndex ((=) teamIndex) order with
                | Some orderIndex -> (lastIndex, Map.add orderIndex { teammate with TeamIndex = orderIndex } team)
                | None -> (inc lastIndex, Map.add lastIndex { teammate with TeamIndex = lastIndex } team))
                (order.Length, Map.empty) field.Team_
        { field with Team_ = team }

    let restoreTeam field =
        { field with Team_ = Map.map (fun _ -> Teammate.restore) field.Team_ }

    let synchronizeTeamFromAllies allies field =
        Map.foldi (fun i field _ (ally : Character) ->
            mapTeammate (fun teammate ->
                { teammate with
                    HitPoints = ally.HitPoints
                    TechPoints = ally.TechPoints
                    ExpPoints = ally.ExpPoints
                    ConjureChargeRemainder = Option.defaultValue 0 ally.ConjureChargeOpt })
                i field)
            field allies

    let synchronizeFromBattle consequents battle field =
        let allies = Battle.getAllies battle
        let field = synchronizeTeamFromAllies allies field
        let field = mapInventory (constant battle.Inventory) field
        let field = mapAdvents (Set.union consequents) field
        let field = mapAvatarIntersectedPropIds (constant []) field
        field

    let commencingBattle battleData prizePool field =
        let field = { field with FieldState_ = Battling (battleData, prizePool) }
        field

    let commenceBattle songTime battleData prizePool (field : Field) =
        let battle = makeBattleFromTeam field.Options.HardcoreMode field.Options.BattleSpeed field.Inventory field.Team prizePool battleData
        let field = setFieldSongTimeOpt (Some songTime) field
        (battle, field)

    let concludeBattle (prizePool : PrizePool) battle field =
        let field = synchronizeFromBattle prizePool.Consequents battle field
        let field = // award half exp to bench, restoring any who level up
            mapBench (fun teammate ->
                let level = teammate.Level
                let teammate = { teammate with ExpPoints = teammate.ExpPoints + prizePool.Exp / Constants.Gameplay.BenchExpDivisor }
                if teammate.Level > level then Teammate.restore teammate else teammate)
                field
        let field = clearSpirits field
        let field = { field with FieldState_ = Playing }
        field

    let private toSavable field =
        { field with
            FieldTime_ = 0L
            Avatar_ = field.Avatar_
            AvatarCollidedPropIds_ = []
            AvatarSeparatedPropIds_ = []
            AvatarIntersectedPropIds_ = []
            Props_ = Map.empty
            FieldSongTimeOpt_ = None }

    let private computeChecksum (str : string) =
        let mutable checksum = 13L
        for c in str do checksum <- checksum + (int64 c <<< (int checksum % 64))
        checksum

    let save field =
        let saveFilePath =
            match field.SaveSlot_ with
            | Slot1 -> Assets.User.SaveFilePath1
            | Slot2 -> Assets.User.SaveFilePath2
            | Slot3 -> Assets.User.SaveFilePath3
        let fieldSavable = toSavable field
        let fieldSymbol = valueToSymbol fieldSavable
        let fieldStr = PrettyPrinter.prettyPrintSymbol fieldSymbol PrettyPrinter.defaultPrinter
        let checksumStr = string (computeChecksum fieldStr)
        try File.WriteAllText (saveFilePath, fieldStr + ChecksumToken + checksumStr) with _ -> ()

    let truncate field =
        { field with
            Spirits_ = [||]
            Advents_ = field.Advents_ |> Set.filter (fun value -> not value.IsOpened) }

    let untruncate current incoming =
        { incoming with
            Spirits_ = current.Spirits_
            Advents_ = current.Advents_ }

    (* Input *)

    let private equipmentItems equipmentType archetypeType (inventory : Inventory) =
        let filter (equipment, _) =
            match (equipmentType, equipment) with
            | (EquipWeapon _, Equipment (WeaponType weaponType)) ->
                match Map.tryFind weaponType Data.Value.Weapons with
                | Some weaponData ->
                    match Map.tryFind archetypeType Data.Value.Archetypes with
                    | Some archetypeData -> weaponData.WeaponSubtype = archetypeData.WeaponSubtype
                    | None -> false
                | None -> false
            | (EquipArmor _, Equipment (ArmorType armorType)) ->
                match Map.tryFind armorType Data.Value.Armors with
                | Some armorData ->
                    match Map.tryFind archetypeType Data.Value.Archetypes with
                    | Some archetypeData -> armorData.ArmorSubtype = archetypeData.ArmorSubtype
                    | None -> false
                | None -> false
            | (EquipAccessory _, Equipment (AccessoryType _)) -> true
            | _ -> false
        inventory.Items |>
        Map.toArray |>
        Array.filter filter |>
        Array.map (function (Equipment _ as equipment, count) -> Some (equipment, count) | _ -> None) |>
        Array.definitize |>
        Map.ofArray

    let private pageItems5 pageSize pageIndex filter sort (items : Map<ItemType, int>) =
        let items =
            items |>
            Map.toSeq |>
            (fun items -> if filter then ItemType.filterSellableItems items else items) |>
            (fun items -> if sort then ItemType.sortItems items else items)
        let itemsPaged =
            items |>
            Seq.indexed |>
            Seq.chunkBySize pageSize |>
            Seq.trySkip pageIndex |>
            Seq.map List.ofArray |>
            Seq.tryHead |>
            Option.defaultValue [] |>
            Seq.indexed |>
            Map.ofSeq |>
            Map.map (fun _ (i, (item, count)) -> (i, (item, Some count)))
        let pageUp =
            if itemsPaged.Count <> 0 then
                let firstItemPaged = Seq.head itemsPaged
                fst (snd firstItemPaged.Value) <> fst (Seq.head items)
            else false
        let pageDown =
            if itemsPaged.Count <> 0 then
                let lastItemPaged = Seq.last itemsPaged
                fst (snd lastItemPaged.Value) <> fst (Seq.last items)
            else false
        (pageUp, pageDown, itemsPaged)

    let pageItems pageSize (field : Field) =
        match field.Menu.MenuState with
        | MenuTeam menuTeam ->
            match menuTeam.TeamEquipOpt with
            | Some equip ->
                match Map.tryFind menuTeam.TeamIndex field.Team with
                | Some teammate ->
                    let items = equipmentItems equip.EquipType teammate.ArchetypeType field.Inventory
                    pageItems5 pageSize equip.EquipPage false true items
                | None -> (false, false, Map.empty)
            | None -> (false, false, Map.empty)
        | MenuInventory inventory ->
            let items = Inventory.getNonKeyItems field.Inventory
            pageItems5 pageSize inventory.InventoryPage false true items
        | MenuKeyItems keyItems ->
            let items = Inventory.getKeyItems field.Inventory
            pageItems5 pageSize keyItems.KeyItemsPage false true items
        | _ ->
            match field.ShopOpt with
            | Some shop ->
                match shop.ShopState with
                | ShopBuying ->
                    let shopItems = ShopType.getShopBuyItems field.Advents shop.ShopType
                    pageItems5 pageSize shop.ShopPage false false (Map.ofListBy (flip Pair.make 1) shopItems)
                | ShopSelling ->
                    let items = Inventory.getNonKeyItems field.Inventory
                    pageItems5 pageSize shop.ShopPage true true items
            | None -> (false, false, Map.empty)

    /// Whether the player is free to walk about and open the menu.
    let isExploring (field : Field) =
        field.FieldState = Playing &&
        field.Menu.MenuState = MenuClosed &&
        field.PartyMenu.PartyMenuState = PartyMenuClosed &&
        not field.ScreenTransitioning &&
        CueSystem.Cue.notInterrupting field.Inventory field.Advents field.Cue &&
        Option.isNone field.DialogOpt &&
        Option.isNone field.ShopOpt &&
        Option.isNone field.FieldTransitionOpt

    let canOpenParty (field : Field) =
        field.FieldState = Playing &&
        field.Menu.MenuState = MenuClosed &&
        field.PartyMenu.PartyMenuState = PartyMenuClosed &&
        not field.ScreenTransitioning &&
        (CueSystem.Cue.notInterrupting field.Inventory field.Advents field.Cue || Option.isSome field.DialogOpt) &&
        Option.isNone field.DialogOpt &&
        Option.isNone field.ShopOpt &&
        Option.isNone field.FieldTransitionOpt &&
        touchingSavePoint field &&
        field.Team.Count >= 3

    /// Whether the menu's sidebar is where the player's selecting, rather than the menu it opened or a panel over that.
    let isInSidebar (field : Field) =
        field.ShopOpt.IsNone &&
        field.PartyMenu.PartyMenuState = PartyMenuClosed &&
        field.Menu.MenuUseOpt.IsNone &&
        match field.Menu.MenuState with
        | MenuTeam menuTeam -> menuTeam.TeamSelectionOpt.IsNone && menuTeam.TeamEquipOpt.IsNone
        | MenuInventory inventory -> inventory.InventorySelectionOpt.IsNone
        | MenuTechs techs -> techs.TechsSelectionOpt.IsNone && techs.TechIndexOpt.IsNone
        | MenuKeyItems keyItems -> keyItems.KeyItemsSelectionOpt.IsNone
        | MenuOptions options -> options.OptionsSelectionOpt.IsNone && options.OptionsQuitPromptOpt.IsNone
        | MenuCloseSelected _ -> true
        | MenuAutoMap _ | MenuClosed -> false

    let canSkipDialog (field : Field) =
        match field.DialogOpt with
        | Some dialog ->
            not (Dialog.canAdvance (detokenize field) dialog) &&
            dialog.DialogSkippableWhenNotTombSealed &&
            not (field.Advents.Contains TombSealed)
        | None -> false

    /// Keep an item's place on a page that may have become shorter, or none when the page is empty.
    let private tryBoundIndex (_ : bool, _ : bool, items : Map<int, int * (ItemType * int option)>) index =
        if items.Count > 0 then Some (min index (dec items.Count)) else None

    let private mapInventoryMenu mapper field =
        mapMenuState (function MenuInventory inventory -> MenuInventory (mapper inventory) | state -> state) field

    let private mapTechsMenu mapper field =
        mapMenuState (function MenuTechs techs -> MenuTechs (mapper techs) | state -> state) field

    let private mapKeyItemsMenu mapper field =
        mapMenuState (function MenuKeyItems keyItems -> MenuKeyItems (mapper keyItems) | state -> state) field

    let private mapOptionsMenu mapper field =
        mapMenuState (function MenuOptions options -> MenuOptions (mapper options) | state -> state) field

    let private mapTeamMenu mapper field =
        mapMenuState (function MenuTeam menuTeam -> MenuTeam (mapper menuTeam) | state -> state) field

    let private mapEquip mapper field =
        mapTeamMenu (fun menuTeam -> { menuTeam with TeamEquipOpt = Option.map mapper menuTeam.TeamEquipOpt }) field

    let private mapShop mapper field =
        mapShopOpt (Option.map mapper) field

    /// Keep what's selected in the inventory on something that's there, as when the last of an item's been used.
    let boundInventorySelection field =
        let page = pageItems 10 field
        mapInventoryMenu (fun inventory -> { inventory with InventorySelectionOpt = Option.bind (tryBoundIndex page) inventory.InventorySelectionOpt }) field

    /// Keep what's selected in the key items on something that's there.
    let boundKeyItemsSelection field =
        let page = pageItems 10 field
        mapKeyItemsMenu (fun keyItems -> { keyItems with KeyItemsSelectionOpt = Option.bind (tryBoundIndex page) keyItems.KeyItemsSelectionOpt }) field

    /// Keep what's selected when equipping on something that's there, as when an item's been equipped.
    let boundEquipSelection (field : Field) =
        match field.Menu.MenuState with
        | MenuTeam { TeamIndex = teamIndex; TeamEquipOpt = Some equip } when field.Team.ContainsKey teamIndex ->
            let teammate = field.Team[teamIndex]
            let hasCurrent = Equip.hasCurrent teammate equip
            let itemOpt index = Option.map EquipItem (tryBoundIndex (pageItems 3 field) index)
            let selection =
                match equip.EquipSelection with
                | EquipItem index -> Option.defaultValue (if hasCurrent then EquipCurrent else EquipClose) (itemOpt index)
                | EquipCurrent -> if hasCurrent then EquipCurrent else Option.defaultValue EquipClose (itemOpt 0)
                | EquipClose -> EquipClose
            mapEquip (fun equip -> { equip with EquipSelection = selection }) field
        | _ -> field

    /// Keep what's selected in the shop on something that's there, as when the last of an item's been sold.
    let boundShopSelection (field : Field) =
        mapShop (fun shop ->
            match shop.ShopSelection with
            | ShopItem index ->
                let itemOpt = Option.map ShopItem (tryBoundIndex (pageItems (Shop.getPageSize shop) field) index)
                { shop with ShopSelection = Option.defaultValue ShopTrade itemOpt }
            | ShopTrade | ShopExit -> shop)
            field

    let private getSidebarRow menuState =
        match menuState with
        | MenuTeam _ | MenuAutoMap _ | MenuClosed -> 0
        | MenuInventory _ -> 1
        | MenuTechs _ -> 2
        | MenuKeyItems _ -> 3
        | MenuOptions _ -> 4
        | MenuCloseSelected _ -> 5

    /// Move through the sidebar, opening each menu as it's selected, or right into the one that's open.
    let moveSidebarCursor direction (field : Field) =
        match direction with
        | Upward | Downward ->
            let row = Selection.wrap (Selection.rowDelta direction) 6 (getSidebarRow field.Menu.MenuState)
            let state =
                match (field.Menu.MenuState, row) with
                | (MenuCloseSelected state, _) when getSidebarRow state = row -> state
                | (_, 0) -> MenuTeam (MenuTeam.make None field.Team)
                | (_, 1) -> MenuInventory MenuInventory.initial
                | (_, 2) -> MenuTechs MenuTechs.initial
                | (_, 3) -> MenuKeyItems MenuKeyItems.initial
                | (_, 4) -> MenuOptions MenuOptions.initial
                | (state, _) -> MenuCloseSelected state
            mapMenuState (constant state) field
        | Rightward ->
            match field.Menu.MenuState with
            | MenuTeam _ -> mapTeamMenu (fun menuTeam -> { menuTeam with TeamSelectionOpt = Some TeamTeammate }) field
            | MenuInventory _ -> field |> mapInventoryMenu (fun inventory -> { inventory with InventorySelectionOpt = Some 0 }) |> boundInventorySelection
            | MenuTechs _ -> mapTechsMenu (fun techs -> { techs with TechsSelectionOpt = Some TechsTeammate }) field
            | MenuKeyItems _ -> field |> mapKeyItemsMenu (fun keyItems -> { keyItems with KeyItemsSelectionOpt = Some 0 }) |> boundKeyItemsSelection
            | MenuOptions _ -> mapOptionsMenu (fun options -> { options with OptionsSelectionOpt = Some (OptionsBattleSpeed WaitSpeed) }) field
            | MenuCloseSelected _ -> mapMenuState (constant MenuClosed) field
            | MenuAutoMap _ | MenuClosed -> field
        | Leftward -> field

    let confirmSidebarCursor field world =
        Selection.playAffirm world
        moveSidebarCursor Rightward field

    let cancelSidebarCursor field world =
        Selection.playAffirm world
        mapMenuState (constant MenuClosed) field

    /// Move through the teammates with the auto map beneath them, left of whom is the sidebar, or through the selected
    /// teammate's equipment to the right of them.
    let moveTeamCursor direction (field : Field) =
        match field.Menu.MenuState with
        | MenuTeam ({ TeamSelectionOpt = Some selection } as menuTeam) ->
            let select selectionOpt = mapMenuState (constant (MenuTeam { menuTeam with TeamSelectionOpt = selectionOpt })) field
            let teamCount = field.Team.Count
            match (selection, direction) with
            | ((TeamTeammate | TeamAutoMap), (Upward | Downward)) ->
                let count = if hasAutoMap field then inc teamCount else teamCount
                let row = if selection = TeamAutoMap then teamCount else menuTeam.TeamIndex
                let row = Selection.wrap (Selection.rowDelta direction) count row
                if row = teamCount
                then select (Some TeamAutoMap)
                else mapTeamMenu (fun menuTeam -> { menuTeam with TeamIndex = row; TeamSelectionOpt = Some TeamTeammate }) field
            | ((TeamTeammate | TeamAutoMap), Leftward) -> select None
            | (TeamTeammate, Rightward) -> select (Some TeamWeapon)
            | (TeamWeapon, Downward) | (TeamAccessory, Upward) -> select (Some TeamArmor)
            | (TeamArmor, Downward) | (TeamWeapon, Upward) -> select (Some TeamAccessory)
            | (TeamAccessory, Downward) | (TeamArmor, Upward) -> select (Some TeamWeapon)
            | ((TeamWeapon | TeamArmor | TeamAccessory), Leftward) -> select (Some TeamTeammate)
            | ((TeamAutoMap | TeamWeapon | TeamArmor | TeamAccessory), Rightward) -> field
        | _ -> field

    /// Go into the selected teammate's equipment, or the auto map.
    let confirmTeamCursor (field : Field) world =
        match field.Menu.MenuState with
        | MenuTeam { TeamSelectionOpt = Some TeamAutoMap } ->
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.AutoMapSound world
            mapMenuState (constant (MenuAutoMap false)) field
        | _ ->
            Selection.playAffirm world
            moveTeamCursor Rightward field

    /// Go back from the selected teammate's equipment to the teammates, or from them to the sidebar.
    let cancelTeamCursor field world =
        Selection.playAffirm world
        moveTeamCursor Leftward field

    let moveAutoMapCursor direction (field : Field) =
        match (field.Menu.MenuState, direction) with
        | (MenuAutoMap _, (Leftward | Rightward)) -> mapMenuState (constant (MenuAutoMap (direction = Rightward))) field
        | (_, _) -> field

    /// Move through the page of items, left of which is what's equipped now or the button to equip the item chosen, and
    /// right of which is the close button.
    let moveEquipCursor direction (field : Field) =
        match field.Menu.MenuState with
        | MenuTeam { TeamEquipOpt = Some equip } ->
            let items = __c (pageItems 3 field)
            let select selection = mapEquip (fun equip -> { equip with EquipSelection = selection }) field |> boundEquipSelection
            match (equip.EquipSelection, direction) with
            | (EquipItem index, (Upward | Downward)) -> select (EquipItem (Selection.wrap (Selection.rowDelta direction) items.Count index))
            | (EquipItem _, Leftward) -> select EquipCurrent
            | (EquipItem _, Rightward) -> select EquipClose
            | (EquipCurrent, Rightward) -> if items.Count > 0 then select (EquipItem 0) else select EquipClose
            | (EquipClose, Leftward) -> select (EquipItem 0)
            | (EquipCurrent, (Upward | Downward | Leftward)) | (EquipClose, (Upward | Downward | Rightward)) -> field
        | _ -> field

    /// Move an item's place through a page of ten, two columns of five.
    let private moveItemIndex direction count index =
        let (column, row) = (index / 5, index % 5)
        match direction with
        | Upward | Downward -> column * 5 + Selection.wrap (Selection.rowDelta direction) (min 5 (count - column * 5)) row
        | Leftward -> if column = 1 then index - 5 else index
        | Rightward -> if column = 0 && count > 5 then min (index + 5) (dec count) else index

    /// Move through the inventory's page of items, left of which is the sidebar.
    let moveInventoryCursor direction field =
        let items = __c (pageItems 10 field)
        mapInventoryMenu (fun inventory ->
            let selectionOpt =
                match inventory.InventorySelectionOpt with
                | Some index when direction = Leftward && index < 5 -> None
                | selectionOpt -> Option.map (moveItemIndex direction items.Count) selectionOpt
            { inventory with InventorySelectionOpt = selectionOpt })
            field

    let cancelInventoryCursor field world =
        Selection.playAffirm world
        mapInventoryMenu (fun inventory -> { inventory with InventorySelectionOpt = None }) field

    /// Move through the key items' page of items, left of which is the sidebar.
    let moveKeyItemsCursor direction field =
        let items = __c (pageItems 10 field)
        mapKeyItemsMenu (fun keyItems ->
            let selectionOpt =
                match keyItems.KeyItemsSelectionOpt with
                | Some index when direction = Leftward && index < 5 -> None
                | selectionOpt -> Option.map (moveItemIndex direction items.Count) selectionOpt
            { keyItems with KeyItemsSelectionOpt = selectionOpt })
            field

    let cancelKeyItemsCursor field world =
        Selection.playAffirm world
        mapKeyItemsMenu (fun keyItems -> { keyItems with KeyItemsSelectionOpt = None }) field

    /// Move through the teammates to use an item on, in columns of three, right of the last of which is the close
    /// button.
    let moveUseCursor direction (field : Field) =
        match field.Menu.MenuUseOpt with
        | Some ({ MenuUseSelection = (_, Consumable _) } as menuUse) ->
            let select teammateOpt = mapMenu (fun menu -> { menu with MenuUseOpt = Some { menuUse with MenuUseTeammateOpt = teammateOpt }}) field
            let count = field.Team.Count
            let lastColumn = dec count / 3
            match menuUse.MenuUseTeammateOpt with
            | Some index ->
                let (column, row) = (index / 3, index % 3)
                match direction with
                | Upward | Downward -> select (Some (column * 3 + Selection.wrap (Selection.rowDelta direction) (min 3 (count - column * 3)) row))
                | Leftward -> if column > 0 then select (Some (index - 3)) else field
                | Rightward -> if column < lastColumn then select (Some (min (index + 3) (dec count))) else select None
            | None -> if direction = Leftward then select (Some (lastColumn * 3)) else field
        | Some _ | None -> field

    /// Move through the teammates, left of whom is the sidebar, or through the selected teammate's techs to the right
    /// of them.
    let moveTechsCursor direction (field : Field) =
        match field.Menu.MenuState with
        | MenuTechs ({ TechsSelectionOpt = Some selection } as techs) ->
            let select selectionOpt = mapMenuState (constant (MenuTechs { techs with TechsSelectionOpt = selectionOpt })) field
            let techCount = Seq.length field.Team[techs.TeamIndex].Techs
            match (selection, direction) with
            | (TechsTeammate, (Upward | Downward)) ->
                let teamIndex = Selection.wrap (Selection.rowDelta direction) field.Team.Count techs.TeamIndex
                mapTechsMenu (fun techs -> { techs with TeamIndex = teamIndex }) field
            | (TechsTeammate, Leftward) -> select None
            | (TechsTeammate, Rightward) -> select (Some (TechsTech 0))
            | (TechsTech index, (Upward | Downward)) -> select (Some (TechsTech (Selection.wrap (Selection.rowDelta direction) techCount index)))
            | (TechsTech _, Leftward) -> select (Some TechsTeammate)
            | (TechsTech _, Rightward) -> field
        | _ -> field

    /// Go into the selected teammate's techs.
    let confirmTechsCursor field world =
        Selection.playAffirm world
        moveTechsCursor Rightward field

    /// Go back from the selected teammate's techs to the teammates, or from them to the sidebar.
    let cancelTechsCursor field world =
        Selection.playAffirm world
        moveTechsCursor Leftward field

    /// Move through the options as they're laid out - the battle speeds across the top, the song volume's down and up
    /// beneath them, then full screen, play mode and quit down the middle - up or down into a row landing on its
    /// leftmost and left past a row's leftmost going to the sidebar.
    let moveOptionsCursor direction (field : Field) =
        match field.Menu.MenuState with
        | MenuOptions ({ OptionsSelectionOpt = Some selection } as options) ->
            let selectionOpt =
                match (selection, direction) with
                | (OptionsBattleSpeed _, Upward) -> Some OptionsQuit
                | (OptionsBattleSpeed _, Downward) -> Some OptionsSongVolumeDown
                | (OptionsBattleSpeed WaitSpeed, Leftward) -> None
                | (OptionsBattleSpeed WaitSpeed, Rightward) -> Some (OptionsBattleSpeed PacedSpeed)
                | (OptionsBattleSpeed PacedSpeed, Leftward) -> Some (OptionsBattleSpeed WaitSpeed)
                | (OptionsBattleSpeed PacedSpeed, Rightward) -> Some (OptionsBattleSpeed SwiftSpeed)
                | (OptionsBattleSpeed SwiftSpeed, Leftward) -> Some (OptionsBattleSpeed PacedSpeed)
                | ((OptionsSongVolumeDown | OptionsSongVolumeUp), Upward) -> Some (OptionsBattleSpeed WaitSpeed)
                | ((OptionsSongVolumeDown | OptionsSongVolumeUp), Downward) -> Some OptionsFullScreen
                | (OptionsSongVolumeDown, Rightward) -> Some OptionsSongVolumeUp
                | (OptionsSongVolumeUp, Leftward) -> Some OptionsSongVolumeDown
                | (OptionsFullScreen, Upward) -> Some OptionsSongVolumeDown
                | (OptionsFullScreen, Downward) -> Some OptionsHardcoreMode
                | (OptionsHardcoreMode, Upward) -> Some OptionsFullScreen
                | (OptionsHardcoreMode, Downward) -> Some OptionsQuit
                | (OptionsQuit, Upward) -> Some OptionsHardcoreMode
                | (OptionsQuit, Downward) -> Some (OptionsBattleSpeed WaitSpeed)
                | ((OptionsSongVolumeDown | OptionsFullScreen | OptionsHardcoreMode | OptionsQuit), Leftward) -> None
                | (_, Rightward) -> Some selection
            mapMenuState (constant (MenuOptions { options with OptionsSelectionOpt = selectionOpt })) field
        | _ -> field

    /// Choose the selected battle speed, whose buttons dial rather than click.
    let confirmOptionsCursor (field : Field) world =
        match field.Menu.MenuState with
        | MenuOptions { OptionsSelectionOpt = Some (OptionsBattleSpeed battleSpeed) } ->
            Selection.playAffirm world
            mapOptions (fun options -> { options with BattleSpeed = battleSpeed }) field
        | _ -> field

    let cancelOptionsCursor field world =
        Selection.playAffirm world
        mapOptionsMenu (fun options -> { options with OptionsSelectionOpt = None }) field

    let moveQuitCursor direction (field : Field) =
        match (field.Menu.MenuState, direction) with
        | (MenuOptions ({ OptionsQuitPromptOpt = Some _ } as options), (Leftward | Rightward)) ->
            mapMenuState (constant (MenuOptions { options with OptionsQuitPromptOpt = Some (direction = Leftward) })) field
        | (_, _) -> field

    /// Move through the teammates to choose from, those chosen to the right of them, and confirming to the right of
    /// those.
    let movePartyCursor direction (field : Field) =
        match field.PartyMenu.PartyMenuState with
        | PartyMenuOpened selection ->
            let teamIndices = Map.toKeyArray field.Team
            let count = field.PartyMenu.PartyMenuSelections.Length
            let selection =
                match (selection, direction) with
                | (PartyTeammate teamIndex, (Upward | Downward)) ->
                    PartyTeammate teamIndices[Selection.wrap (Selection.rowDelta direction) teamIndices.Length (Array.IndexOf (teamIndices, teamIndex))]
                | (PartyTeammate teamIndex, Rightward) ->
                    if count > 0 then PartyMember (min (Array.IndexOf (teamIndices, teamIndex)) (dec count)) else PartyConfirm
                | (PartyMember index, (Upward | Downward)) -> PartyMember (Selection.wrap (Selection.rowDelta direction) count index)
                | (PartyMember index, Leftward) -> PartyTeammate teamIndices[min index (dec teamIndices.Length)]
                | (PartyMember _, Rightward) -> PartyConfirm
                | (PartyConfirm, Leftward) -> if count > 0 then PartyMember 0 else PartyTeammate teamIndices[0]
                | (PartyTeammate _, Leftward) | (PartyConfirm, (Upward | Downward | Rightward)) -> selection
            mapPartyMenu (fun partyMenu -> { partyMenu with PartyMenuState = PartyMenuOpened selection }) field
        | PartyMenuClosed -> field

    /// Move through the page of items, in two columns, or the buttons across the top of them.
    let moveShopCursor direction (field : Field) =
        match field.ShopOpt with
        | Some shop ->
            let pageSize = Shop.getPageSize shop
            let items = __c (pageItems pageSize field)
            let select selection = mapShopOpt (constant (Some { shop with ShopSelection = selection })) field |> boundShopSelection
            let count = items.Count
            let rows = pageSize / 2
            match (shop.ShopSelection, direction) with
            | (ShopItem index, _) ->
                let (column, row) = (index / rows, index % rows)
                match direction with
                | Upward -> if row = 0 then select ShopTrade else select (ShopItem (dec index))
                | Downward -> if row = dec rows || index = dec count then select (if column = 0 then ShopTrade else ShopExit) else select (ShopItem (inc index))
                | Leftward -> if column = 1 then select (ShopItem (index - rows)) else field
                | Rightward -> if column = 0 && count > rows then select (ShopItem (index + rows)) else field
            | (_, Leftward) -> select ShopTrade
            | (_, Rightward) -> select ShopExit
            | (_, _) when count = 0 -> field
            | (ShopExit, Downward) when count > rows -> select (ShopItem rows)
            | (_, Downward) -> select (ShopItem 0)
            | (ShopTrade, Upward) -> select (ShopItem (dec (min rows count)))
            | (ShopExit, Upward) -> select (ShopItem (dec count))
        | None -> field

    let moveShopConfirmCursor direction (field : Field) =
        match (field.ShopOpt, direction) with
        | (Some ({ ShopConfirmOpt = Some shopConfirm } as shop), (Leftward | Rightward)) ->
            mapShopOpt (constant (Some { shop with ShopConfirmOpt = Some { shopConfirm with ShopConfirmDeclineSelected = direction = Rightward }})) field
        | (_, _) -> field

    let movePromptCursor direction (field : Field) =
        match (field.DialogOpt, direction) with
        | (Some dialog, (Leftward | Rightward)) -> setDialogOpt (Some { dialog with DialogPromptRightSelected = direction = Rightward }) field
        | (_, _) -> field

#if DEV
    let reloadProps field =
        FieldData.clearMemoized ()
        let props = makeProps field.FieldTime_ field.FieldType_ field.OmniSeedState_
        { field with Props_ = props }
#endif

    (* High-Level Operations (signal-producing) *)

    let hardcoreModeToggle field =
        { field with Options_ = { field.Options with HardcoreMode = not field.Options_.HardcoreMode }}

    let quitPrompt field =
        match field.Menu_.MenuState with
        | MenuOptions options -> mapMenuState (constant (MenuOptions { options with OptionsQuitPromptOpt = Some false })) field
        | _ -> field

    let quitCancel field =
        match field.Menu_.MenuState with
        | MenuOptions options -> mapMenuState (constant (MenuOptions { options with OptionsQuitPromptOpt = None })) field
        | _ -> field

    let private interactDialog dialog field =
        match Dialog.tryAdvance (detokenize field) dialog with
        | (true, dialog) ->
            let field = setDialogOpt (Some dialog) field
            just field
        | (false, dialog) ->
            let field = setDialogOpt None field
            match dialog.DialogBattleOpt with
            | Some (battleType, consequence) -> withSignal (TryCommencingBattle (battleType, consequence)) field
            | None -> just field

    let private interactChest itemType chestId battleTypeOpt cue requirements (prop : Prop) (field : Field) world =
        if field.Advents_.IsSupersetOf requirements then
            let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
            let field = mapAdvents (Set.add (Opened chestId)) field
            let field = mapInventory (Inventory.tryAddItem field.Options.HardcoreMode itemType >> snd) field
            let field =
                match battleTypeOpt with
                | Some battleType -> setDialogOpt (Some (Dialog.makePlus DialogThin ("Found " + itemType.Name + "!^But something approaches!") None (Some (battleType, Set.empty)) false)) field
                | None -> setDialogOpt (Some (Dialog.make DialogThin ("Found " + itemType.Name + "!") false)) field
            let field = setCue cue field
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.ChestOpenSound world |> ignore
            just field
        else
            let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
            let field = setDialogOpt (Some (Dialog.make DialogThin "Locked!" false)) field
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.ChestLockedSound world |> ignore
            just field

    let private interactDoor keyItemTypeOpt cue requirements (prop : Prop) (field : Field) world =
        match prop.PropState with
        | DoorState false ->
            if  field.Advents_.IsSupersetOf requirements &&
                Option.mapOrDefaultValue (fun keyItemType -> Map.containsKey (KeyItem keyItemType) field.Inventory_.Items) true keyItemTypeOpt then
                let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
                let field = setCue cue field
                let field = mapPropState (constant (DoorState true)) prop.PropId field
                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.DoorOpenSound world |> ignore
                just field
            else
                let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
                let field = setDialogOpt (Some (Dialog.make DialogThin "Locked!" false)) field
                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.DoorLockedSound world |> ignore
                just field
        | _ -> failwithumf ()

    let private interactSwitch cue cue2 onRequirements requirements (prop : Prop) (field : Field) world =
        let on = field.Advents_.IsSupersetOf onRequirements
        if field.Advents_.IsSupersetOf requirements then
            let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
            let field = setCue (if on then cue2 else cue) field
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.SwitchUseSound world |> ignore
            just field
        else
            let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
            let field = setDialogOpt (Some (Dialog.make DialogThin "Won't budge!" false)) field
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.SwitchStuckSound world |> ignore
            just field

    let private interactCharacter cue (prop : Prop) (field : Field) world =
        let field = mapAvatar (Avatar.lookAt prop.Perimeter.BottomOffset5) field
        let field = setCue cue field
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.AffirmSound world |> ignore
        just field

    let private interactNpc branches requirements (prop : Prop) (field : Field) world =
        if field.Advents_.IsSupersetOf requirements then
            let field = mapAvatar (Avatar.lookAt prop.Perimeter.BottomOffset5) field
            let branchesFiltered = branches |> List.choose (fun (branch : CueSystem.CueBranch) -> if field.Advents_.IsSupersetOf branch.Requirements then Some branch.Cue else None) |> List.rev
            let branchCue = match List.tryHead branchesFiltered with Some cue -> cue | None -> CueSystem.Dialog ("...", false, false)
            let field = setCue branchCue field
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.AffirmSound world |> ignore
            just field
        else just field

    let private interactShopkeep shopType (prop : Prop) (field : Field) world =
        let field = mapAvatar (Avatar.lookAt prop.Perimeter.BottomOffset5) field
        let shop = { ShopType = shopType; ShopState = ShopBuying; ShopPage = 0; ShopSelection = ShopItem 0; ShopConfirmOpt = None }
        let field = mapShopOpt (constant (Some shop)) field
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.AffirmSound world |> ignore
        just field

    let private interactSeal cue (prop : Prop) (field : Field) world =
        let field = mapAvatar (Avatar.lookAt prop.Perimeter.Center) field
        let field = setCue cue field
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.SealedSound world |> ignore
        just field

    let private interactSavePoint (field : Field) world =
        let field = restoreTeam field
        save field
        let field = setDialogOpt (Some (Dialog.make DialogThin "Recovered strength and saved game." false)) field
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.SlotSound world |> ignore
        just field

    let interact (field : Field) world =
        match field.DialogOpt with
        | None ->
            if touchingSavePoint field then
                interactSavePoint field world
            else
                match tryGetFacingProp field with
                | Some prop ->
                    match prop.PropData with
                    | Sprite _ -> just field
                    | Portal _ -> just field
                    | Door (_, keyItemTypeOpt, cue, _, requirements) -> interactDoor keyItemTypeOpt cue requirements prop field world
                    | Chest (_, itemType, chestId, battleTypeOpt, cue, requirements) -> interactChest itemType chestId battleTypeOpt cue requirements prop field world
                    | Switch (_, cue, cue2, onRequirements, requirements) -> interactSwitch cue cue2 onRequirements requirements prop field world
                    | Sensor _ -> just field
                    | Character (_, _, _, _, cue, _) -> interactCharacter cue prop field world
                    | Npc (_, _, cue, requirements) -> interactNpc [{ CueSystem.Cue = cue; CueSystem.Requirements = Set.empty }] requirements prop field world
                    | NpcBranching (_, _, branches, requirements) -> interactNpc branches requirements prop field world
                    | Shopkeep (_, _, shopType, _) -> interactShopkeep shopType prop field world
                    | Seal (_, cue, _) -> interactSeal cue prop field world
                    | Flame _ -> just field
                    | SavePoint -> just field
                    | ChestSpawn -> just field
                    | PortalSpawn -> just field
                    | EmptyProp -> just field
                | None -> just field
        | Some dialog ->
            interactDialog dialog field

    let rec private updateCue (cue : Cue) (definitions : CueDefinitions) (field : Field) world :
        Cue * CueDefinitions * (Signal list * Field) =

        match cue with
        | Fin ->
            (cue, definitions, just field)

        | PlaySound (volume, sound) ->
            World.playSound 0.0f 0.0f volume sound world
            (Fin, definitions, just field)

        | PlaySong (fadeIn, fadeOut, start, volume, song) ->
            // TODO: update this cue and all data to include repeat limit opt.
            World.playSong fadeIn fadeOut start None volume song world
            (Fin, definitions, just field)

        | FadeOutSong fade ->
            World.fadeOutSong fade world
            (Fin, definitions, just field)

        | Face (target, direction) ->
            match target with
            | AvatarTarget ->
                let field = mapAvatar (Avatar.setDirection direction) field
                (Fin, definitions, just field)
            | CharacterTarget characterType ->
                let propIdOpt =
                    tryGetPropIdByData
                        (function
                         | Character (characterType2, _, _, _, _, requirements) -> characterType = characterType2 && field.Advents_.IsSupersetOf requirements
                         | _ -> false)
                        field
                match propIdOpt with
                | Some propId ->
                    let field =
                        mapPropState
                            (function
                             | CharacterState (color, animationState) ->
                                let animationState = CharacterAnimationState.face direction animationState
                                CharacterState (color, animationState)
                             | propState -> propState)
                            propId
                            field
                    (Fin, definitions, just field)
                | None ->
                    (Fin, definitions, just field)
            | NpcTarget _ | ShopkeepTarget _ | CharacterIndexTarget _ | SpriteTarget _ ->
                (Fin, definitions, just field)

        | ClearSpirits ->
            let field = clearSpirits field
            (Fin, definitions, just field)

        | Recruit allyType ->
            let fee = getRecruitmentFee field
            if field.Inventory_.Gold >= fee then
                let advent =
                    match allyType with
                    | Jinn -> failwithumf ()
                    | Shade -> ShadeRecruited
                    | Mael -> MaelRecruited
                    | Riain -> RiainRecruited
                    | Peric -> PericRecruited
                let field = recruit allyType field
                let field = mapAdvents (Set.add advent) field
                let field = mapInventory (Inventory.removeGold fee) field
                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.PurchaseSound world |> ignore
                (Fin, definitions, just field)
            else
                updateCue
                    (Parallel
                        [Cue.Dialog ("You don't have enough...", false, false)
                         PlaySound (Constants.Audio.SoundVolumeDefault, Assets.Gui.MistakeSound)]) definitions field
                    world

        | AddItem itemType ->
            (Fin, definitions, just (mapInventory (Inventory.tryAddItem field.Options.HardcoreMode itemType >> snd) field))

        | RemoveItem itemType ->
            (Fin, definitions, just (mapInventory (Inventory.tryRemoveItem itemType >> snd) field))

        | AddAdvent advent ->
            (Fin, definitions, just (mapAdvents (Set.add advent) field))

        | RemoveAdvent advent ->
            (Fin, definitions, just (mapAdvents (Set.remove advent) field))

        | ReplaceAdvent (remove, add) ->
            (Fin, definitions, just (mapAdvents (Set.remove remove >> Set.add add) field))

        | Wait time ->
            (WaitState (field.FieldTime_ + time), definitions, just field)

        | WaitState time ->
            if field.FieldTime_ < time
            then (cue, definitions, just field)
            else (Fin, definitions, just field)

        | Tint (length, colorStart, colorStop) ->
            (TintState (field.FieldTime_, length, colorStart, colorStop), definitions, just field)

        | TintState (startTime, length, colorStart, colorStop) ->
            let time = field.FieldTime_
            let localTime = time - startTime
            let progress = single localTime / single length
            let tint = colorStart * (1.0f - progress) + colorStop * progress
            let field = setTint tint field
            if progress >= 1.0f
            then (Fin, definitions, just field)
            else (cue, definitions, just field)

        | Fade (target, length, fadeIn) ->
            (FadeState (field.FieldTime_, target, length, fadeIn), definitions, just field)

        | FadeState (startTime, target, length, fadeIn) ->
            let time = field.FieldTime_
            let localTime = time - startTime
            let progress = single localTime / single length
            let progress = if fadeIn then progress else 1.0f - progress
            let field =
                match target with
                | CharacterTarget characterType ->
                    let propIdOpt =
                        tryGetPropIdByData
                            (function
                             | Character (characterType2, _, _, _, _, requirements) -> characterType = characterType2 && field.Advents_.IsSupersetOf requirements
                             | _ -> false)
                            field
                    match propIdOpt with
                    | Some propId ->
                        mapPropState
                            (function
                             | CharacterState (_, animationState) -> CharacterState (Color.One.MapA ((*) progress), animationState)
                             | propState -> propState)
                            propId
                            field
                    | None -> field
                | SpriteTarget spriteName ->
                    match tryGetPropIdByData (function Sprite (spriteName2, _, _, _, _, _, _) -> spriteName = spriteName2 | _ -> false) field with
                    | Some propId ->
                        mapProp
                            (fun prop ->
                                match prop.PropData with
                                | Sprite (_, _, color, _, _, _, _) ->
                                    Prop.mapPropState
                                        (function
                                         | SpriteState (image, _, blend, emission, flip, _) -> SpriteState (image, color.MapA ((*) progress), blend, emission, flip, true)
                                         | propState -> propState)
                                        prop
                                | _ -> prop)
                            propId
                            field
                    | None -> field
                | _ -> field
            if  fadeIn && progress >= 1.0f ||
                not fadeIn && progress <= 0.0f then
                (Fin, definitions, just field)
            else (cue, definitions, just field)

        | Animate (target, characterAnimationType, wait) ->
            match target with
            | AvatarTarget ->
                let field = mapAvatar (Avatar.animate field.FieldTime_ characterAnimationType) field
                match wait with
                | Timed 0L | NoWait -> (Fin, definitions, just field)
                | CueWait.Wait | Timed _ -> (AnimateState (field.FieldTime_, wait), definitions, just field)
            | CharacterTarget characterType ->
                let propIdOpt =
                    tryGetPropIdByData
                        (function
                         | Character (characterType2, _, _, _, _, requirements) -> characterType = characterType2 && field.Advents_.IsSupersetOf requirements
                         | _ -> false)
                        field
                match propIdOpt with
                | Some propId ->
                    let field =
                        mapPropState
                            (function
                             | CharacterState (color, animationState) ->
                                let animationState = CharacterAnimationState.setCharacterAnimationType field.FieldTime_ characterAnimationType animationState
                                CharacterState (color, animationState)
                             | propState -> propState)
                            propId
                            field
                    (Fin, definitions, just field)
                | None ->
                    (Fin, definitions, just field)
            | NpcTarget _ | ShopkeepTarget _ | CharacterIndexTarget _ | SpriteTarget _ ->
                (Fin, definitions, just field)

        | AnimateState (startTime, wait) ->
            let time = field.FieldTime_
            match wait with
            | CueWait.Wait ->
                if Avatar.getAnimationFinished time field.Avatar_
                then (Fin, definitions, just field)
                else (cue, definitions, just field)
            | Timed waitTime ->
                let localTime = time - startTime
                if localTime < waitTime
                then (cue, definitions, just field)
                else (Fin, definitions, just field)
            | NoWait ->
                (Fin, definitions, just field)

        | Move (target, destination, moveType) ->
            match target with
            | AvatarTarget ->
                let cue = MoveState (field.FieldTime_, target, field.Avatar_.Perimeter.Bottom, destination, moveType)
                (cue, definitions, just field)
            | CharacterTarget characterType ->
                let propIdOpt =
                    tryGetPropIdByData
                        (function
                         | Character (characterType2, _, _, _, _, requirements) -> characterType = characterType2 && field.Advents_.IsSupersetOf requirements
                         | _ -> false)
                        field
                match propIdOpt with
                | Some propId ->
                    let prop = getProp propId field
                    let cue = MoveState (field.FieldTime_, target, prop.Perimeter.Bottom, destination, moveType)
                    (cue, definitions, just field)
                | None -> (Fin, definitions, just field)
            | NpcTarget _ | ShopkeepTarget _ | CharacterIndexTarget _ | SpriteTarget _ ->
                (Fin, definitions, just field)

        | MoveState (startTime, target, origin, translation, moveType) ->
            match target with
            | AvatarTarget ->
                let time = field.FieldTime_
                let localTime = time - startTime
                let (step, stepCount) = CueMovement.computeStepAndStepCount translation moveType
                let totalTime = int64 (dec stepCount)
                if localTime < totalTime then
                    let bottom = field.Avatar_.Perimeter.Bottom + step
                    let field = mapAvatar (fun avatar -> { avatar with Perimeter = avatar.Perimeter.WithBottom bottom }) field
                    (cue, definitions, withSignal (WarpAvatar bottom) field)
                else
                    let bottom = origin + translation
                    let field = mapAvatar (fun avatar -> { avatar with Perimeter = avatar.Perimeter.WithBottom bottom }) field
                    (Fin, definitions, withSignal (WarpAvatar bottom) field)
            | CharacterTarget characterType ->
                let propIdOpt =
                    tryGetPropIdByData
                        (function
                         | Character (characterType2, _, _, _, _, requirements) -> characterType = characterType2 && field.Advents_.IsSupersetOf requirements
                         | _ -> false)
                        field
                match propIdOpt with
                | Some propId ->
                    let time = field.FieldTime_
                    let localTime = time - startTime
                    let (step, stepCount) = CueMovement.computeStepAndStepCount translation moveType
                    let finishTime = int64 (dec stepCount)
                    if localTime < finishTime then
                        let field = mapProp (fun prop -> { prop with Perimeter = prop.Perimeter.Translate step }) propId field
                        (cue, definitions, just field)
                    else
                        let field = mapProp (fun prop -> { prop with Perimeter = prop.Perimeter.WithBottom (origin + translation) }) propId field
                        (Fin, definitions, just field)
                | None -> (Fin, definitions, just field)
            | NpcTarget _ | ShopkeepTarget _ | CharacterIndexTarget _ | SpriteTarget _ ->
                (Fin, definitions, just field)

        | Warp (fieldType, fieldDestination, fieldDirection) ->
            match field.FieldTransitionOpt_ with
            | Some _ ->
                (cue, definitions, just field)
            | None ->
                let fieldTransition =
                    { FieldType = fieldType
                      FieldDestination = fieldDestination
                      FieldDirection = fieldDirection
                      FieldTransitionTime = field.FieldTime_ + Constants.Field.TransitionTime }
                let field = setFieldTransitionOpt (Some fieldTransition) field
                (WarpState, definitions, just field)

        | WarpState ->
            match field.FieldTransitionOpt_ with
            | Some _ -> (cue, definitions, just field)
            | None -> (Fin, definitions, just field)

        | Dialog (text, isNarration, skippableWhenNotTombSealed) ->
            match field.DialogOpt_ with
            | Some _ ->
                (cue, definitions, just field)
            | None ->
                let dialogForm = if isNarration then DialogNarration else DialogThick
                let dialog = Dialog.make dialogForm text skippableWhenNotTombSealed
                let field = setDialogOpt (Some dialog) field
                (DialogState, definitions, just field)

        | DialogState ->
            match field.DialogOpt_ with
            | None -> (Fin, definitions, just field)
            | Some _ -> (cue, definitions, just field)

        | Prompt (text, leftPrompt, rightPrompt) ->
            match field.DialogOpt_ with
            | Some _ ->
                (cue, definitions, just field)
            | None ->
                let dialog = Dialog.makePrompt DialogThick text (leftPrompt, rightPrompt)
                let field = setDialogOpt (Some dialog) field
                (PromptState, definitions, just field)

        | PromptState ->
            match field.DialogOpt_ with
            | None -> (Fin, definitions, just field)
            | Some _ -> (cue, definitions, just field)

        | Battle (battleType, consequents) ->
            (BattleState, definitions, withSignal (TryCommencingBattle (battleType, consequents)) field)

        | BattleState ->
            match field.FieldState_ with
            | Playing -> (Fin, definitions, just field)
            | _ -> (cue, definitions, just field)

        | If (p, c, a) ->
            match p with
            | Gold gold -> if field.Inventory_.Gold >= gold then (c, definitions, just field) else (a, definitions, just field)
            | Item itemType -> if Inventory.containsItem itemType field.Inventory_ then (c, definitions, just field) else (a, definitions, just field)
            | Items itemTypes -> if Inventory.containsItems itemTypes field.Inventory_ then (c, definitions, just field) else (a, definitions, just field)
            | Advent advent -> if field.Advents_.Contains advent then (c, definitions, just field) else (a, definitions, just field)
            | Advents advents -> if field.Advents_.IsSupersetOf advents then (c, definitions, just field) else (a, definitions, just field)

        | Not (p, c, a) ->
            match p with
            | Gold gold -> if field.Inventory_.Gold < gold then (c, definitions, just field) else (a, definitions, just field)
            | Item itemType -> if not (Inventory.containsItem itemType field.Inventory_) then (c, definitions, just field) else (a, definitions, just field)
            | Items itemTypes -> if not (Inventory.containsItems itemTypes field.Inventory_) then (c, definitions, just field) else (a, definitions, just field)
            | Advent advent -> if not (field.Advents_.Contains advent) then (c, definitions, just field) else (a, definitions, just field)
            | Advents advents -> if not (field.Advents_.IsSupersetOf advents) then (c, definitions, just field) else (a, definitions, just field)

        | Define (name, body) ->
            if not (Map.containsKey name definitions) then
                (Fin, Map.add name body definitions, just field)
            else
                Log.error ("Cue definition '" + name + "' already found.")
                (Fin, definitions, just field)

        | Assign (name, body) ->
            if Map.containsKey name definitions then
                (Fin, Map.add name body definitions, just field)
            else
                Log.error ("Cue definition '" + name + "' not found.")
                (Fin, definitions, just field)

        | Expand name ->
            match Map.tryFind name definitions with
            | Some body ->
                updateCue body definitions field world
            | None ->
                Log.error ("Cue definition '" + name + "' not found.")
                (Fin, definitions, ([], field))

        | Parallel cues ->
            let (cues, definitions, (signals, field)) =
                List.fold (fun (cues, definitions, (signals, field)) cue ->
                    let (cue, definitions, (signals2, field)) = updateCue cue definitions field world
                    if Cue.isFin cue
                    then (cues, definitions, (signals @ signals2, field))
                    else (cues @ [cue], definitions, (signals @ signals2, field)))
                    ([], definitions, ([], field))
                    cues
            match cues with
            | _ :: _ -> (Parallel cues, definitions, (signals, field))
            | [] -> (Fin, definitions, (signals, field))

        | Sequence cues ->
            let (_, haltedCues, definitions, (signals, field)) =
                List.fold (fun (halted, haltedCues, definitions, (signals, field)) cue ->
                    if halted
                    then (halted, haltedCues @ [cue], definitions, (signals, field))
                    else
                        let (cue, definitions, (signals2, field)) = updateCue cue definitions field world
                        if Cue.isFin cue
                        then (false, [], definitions, (signals @ signals2, field))
                        else (true, [cue], definitions, (signals @ signals2, field)))
                    (false, [], definitions, ([], field))
                    cues
            match haltedCues with
            | _ :: _ -> (Sequence haltedCues, definitions, (signals, field))
            | [] -> (Fin, definitions, (signals, field))

    let private updateSpirits (field : Field) =
        match field.FieldTransitionOpt with
        | None ->
            let field =
                { field with
                    SpiritActivity_ = field.SpiritActivity_ + field.SpiritRate_ }
            let field =
                { field with
                    Spirits_ =
                        Array.map (Spirit.update field.FieldTime_ field.Avatar_.Perimeter.Center) field.Spirits_ }
            let field =
                { field with
                    Spirits_ =
                        Array.filter (fun (spirit : Spirit) ->
                            let delta = field.Avatar_.Perimeter.Bottom - spirit.Perimeter.Center
                            let distance = delta.Magnitude
                            distance < Constants.Field.SpiritRadius * 1.25f)
                            field.Spirits }
            let field =
                let spiritsNeeded = int (field.SpiritActivity_ / single Constants.Field.SpiritActivityThreshold)
                let spiritsDeficient = spiritsNeeded - Array.length field.Spirits_
                let spiritsSpawned =
                    match Data.Value.Fields.TryGetValue field.FieldType_ with
                    | (true, fieldData) ->
                        [|0 .. spiritsDeficient - 1|] |>
                        Array.map (fun _ ->
                            let spiritPattern =
                                if spiritsNeeded >= Constants.Field.SpiritActivityAggressionThreshold
                                then SpiritPattern.generate ()
                                else SpiritPattern.Confused
                            match FieldData.tryGetSpiritType field.OmniSeedState_ field.Avatar_.Perimeter.Bottom fieldData with
                            | Some spiritType ->
                                let spiritMovement = SpiritPattern.toSpiritMovement spiritPattern
                                let spirit = Spirit.spawn field.FieldTime_ field.Avatar_.Perimeter.Bottom spiritType spiritMovement
                                Some spirit
                            | None -> None) |>
                        Array.definitize
                    | (false, _) -> [||]
                { field with Spirits_ = Array.append field.Spirits_ spiritsSpawned }
            match Array.tryFind (fun (spirit : Spirit) -> Vector3.Distance (field.Avatar_.Perimeter.LowerCenter, spirit.Perimeter.Bottom) < Constants.Field.SpiritCollisionRadius) field.Spirits_ with
            | Some spirit ->
                match Data.Value.Fields.TryGetValue field.FieldType_ with
                | (true, fieldData) ->
                    match fieldData.EncounterTypeOpt with
                    | Some encounterType ->
                        match Data.Value.Encounters.TryGetValue encounterType with
                        | (true, encounterData) ->
                            let battleType =
                                // TODO: toughen up this code.
                                match spirit.SpiritType with
                                | WeakSpirit -> encounterData.BattleTypes[Gen.random2 0 3]
                                | NormalSpirit -> encounterData.BattleTypes[Gen.random2 3 6]
                                | StrongSpirit -> encounterData.BattleTypes[Gen.random2 6 9]
                            match Data.Value.Battles.TryGetValue battleType with
                            | (true, battleData) -> Left (battleData, field)
                            | (false, _) -> Right field
                        | (false, _) -> Right field
                    | None -> Right field
                | (false, _) -> Right field
            | None -> Right field
        | Some _ -> Right field

    let update avatarIntersectedPropIds field world =

        // ensure we're playing
        match field.FieldState_ with
        | Playing ->

            // update avater intersected prop IDs
            let field =
                { field with AvatarIntersectedPropIds_ = avatarIntersectedPropIds }

            // update dialog
            let field =
                match field.DialogOpt_ with
                | Some dialog ->
                    let dialog = Dialog.update (detokenize field) field.FieldTime_ dialog
                    setDialogOpt (Some dialog) field
                | None -> field

            // update cue
            let (cue, definitions, (signals, field)) = updateCue field.Cue_ field.CueDefinitions_ field world

            // reset cue definitions if finished
            let field =
                match cue with
                | CueSystem.Fin -> setCueDefinitions field.CueDefinitionsOriginal_ field
                | _ -> setCueDefinitions definitions field
            let field = setCue cue field

            // update portal
            let field =
                match field.FieldTransitionOpt_ with
                | None ->
                    match tryGetTouchingPortal field with
                    | Some (fieldType, destination, direction, isWarp) ->
                        let transition =
                            { FieldType = fieldType
                              FieldDestination = destination
                              FieldDirection = direction
                              FieldTransitionTime = field.FieldTime_ + Constants.Field.TransitionTime }
                        let field = setFieldTransitionOpt (Some transition) field
                        if isWarp
                        then World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.StepWarpSound world
                        else World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.StepStairSound world
                        field
                    | None -> field
                | Some _ -> field

            // update sensor
            let field =
                match field.FieldTransitionOpt_ with
                | None ->
                    let sensors = getTouchedSensors field
                    List.fold (fun (field : Field) (sensorType, cue, requirements) ->
                        if field.Advents_.IsSupersetOf requirements then
                            let field = setCue cue field
                            match sensorType with
                            | AirSensor -> field
                            | HiddenSensor | StepPlateSensor ->
                                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Field.StepPlateSound world |> ignore
                                field
                        else field)
                        field sensors
                | Some _ -> field

            // update auto maps
            let field =
                match Data.Value.Fields.TryGetValue field.FieldType_ with
                | (true, fieldData) ->
                    match FieldData.tryGetTileMap field.OmniSeedState_ fieldData with
                    | Some (Choice3Of4 (_, _, _)) ->
                        let index = (field.Avatar_.Perimeter.BottomOffset5.V2 / Constants.Field.RoomSize.V2 / Constants.Gameplay.TileSize.V2).V2i
                        let autoMap = match field.AutoMaps_.TryGetValue fieldData.FieldType with (true, autoMap) -> autoMap | (false, _) -> Set.empty
                        if  index.X >= 0 && index.X < Constants.Field.RandomMapSize.X &&
                            index.Y >= 0 && index.Y < Constants.Field.RandomMapSize.Y then
                            let autoMap = Set.add index autoMap
                            { field with AutoMaps_ = Map.add fieldData.FieldType autoMap field.AutoMaps_ }
                        else field
                    | Some _ | None -> field
                | (false, _) -> field

            // update spirits
            let (signals : Signal list, field) =
                if  field.Menu_.MenuState = MenuClosed &&
                    CueSystem.Cue.notInterrupting field.Inventory_ field.Advents_ field.Cue_ &&
                    Option.isNone field.DialogOpt_ &&
                    Option.isNone field.ShopOpt_ &&
                    Option.isNone field.FieldTransitionOpt_ then
                    match updateSpirits field with
                    | Left (battleData, field) ->
                        let prizePool = { Consequents = Set.empty; Items = []; Gold = 0; Exp = 0 }
                        let field = commencingBattle battleData prizePool field
                        (signal (CommencingBattle battleData) :: signals, field)
                    | Right field -> (signals, field)
                else (signals, field)

            // fin
            (signals, field)

        // fin
        | _ -> just field

    let advanceTime field =
        let field = { field with FieldTime_ = inc field.FieldTime_ }
        just field

    let make time fieldType saveSlot randSeedState (avatar : Avatar) team advents inventory =
        let (spiritRate, debugAdvents, debugKeyItems, cueDefinitions) =
            match Data.Value.Fields.TryGetValue fieldType with
            | (true, fieldData) -> (fieldData.EncounterRate, fieldData.FieldDebugAdvents, fieldData.FieldDebugKeyItems, fieldData.Definitions)
            | (false, _) -> (1.0f, Set.empty, List.empty, Map.empty)
        let options =
            { BattleSpeed = WaitSpeed
              HardcoreMode = false
              SongVolume = Constants.Gameplay.SongVolumeDefault }
        let (advents, inventory) =
            match fieldType with
            | DebugField -> (debugAdvents, snd (Inventory.tryAddItems options.HardcoreMode (List.map KeyItem debugKeyItems) inventory))
            | _ -> (advents, inventory)
        let omniSeedState = OmniSeedState.makeFromSeedState randSeedState
        let props = makeProps time fieldType omniSeedState
        { FieldTime_ = 0L
          FieldState_ = Playing
          SaveSlot_ = saveSlot
          OmniSeedState_ = omniSeedState
          Avatar_ = avatar
          AvatarCollidedPropIds_ = []
          AvatarSeparatedPropIds_ = []
          AvatarIntersectedPropIds_ = []
          SpiritRate_ = spiritRate
          SpiritActivity_ = 0.0f
          Spirits_ = [||]
          Team_ = team
          Advents_ = advents
          Props_ = props
          Inventory_ = inventory
          Menu_ = { MenuState = MenuClosed; MenuUseOpt = None }
          PartyMenu_ = { PartyMenuState = PartyMenuClosed; PartyMenuSelections = [] }
          ShopOpt_ = None
          Options_ = options
          CueDefinitions_ = cueDefinitions
          CueDefinitionsOriginal_ = cueDefinitions
          Cue_ = CueSystem.Fin
          Tint_ = Color.Zero
          ScreenTransitioning_ = false
          FieldTransitionOpt_ = None
          DialogOpt_ = None
          FieldSongTimeOpt_ = None
          AutoMaps_ = Map.empty
          FieldType_ = fieldType }

    let empty =
        { FieldTime_ = 0L
          FieldState_ = Quit
          SaveSlot_ = Slot1
          OmniSeedState_ = OmniSeedState.make ()
          Avatar_ = Avatar.empty
          AvatarCollidedPropIds_ = []
          AvatarSeparatedPropIds_ = []
          AvatarIntersectedPropIds_ = []
          SpiritRate_ = 1.0f
          SpiritActivity_ = 0.0f
          Spirits_ = [||]
          Team_ = Map.empty
          Advents_ = Advents.empty
          Props_ = Map.empty
          Inventory_ = Inventory.initial
          Menu_ = { MenuState = MenuClosed; MenuUseOpt = None }
          PartyMenu_ = { PartyMenuState = PartyMenuClosed; PartyMenuSelections = [] }
          ShopOpt_ = None
          Options_ = { BattleSpeed = WaitSpeed; HardcoreMode = false; SongVolume = Constants.Gameplay.SongVolumeDefault }
          CueDefinitions_ = Map.empty
          CueDefinitionsOriginal_ = Map.empty
          Cue_ = CueSystem.Fin
          Tint_ = Color.Zero
          ScreenTransitioning_ = false
          FieldTransitionOpt_ = None
          DialogOpt_ = None
          FieldSongTimeOpt_ = None
          AutoMaps_ = Map.empty
          FieldType_ = EmptyField }

    let initial time saveSlot =
        make time TombOuter saveSlot (max 1UL Gen.randomul) Avatar.initial (Map.singleton 0 (Teammate.make 3 0 Jinn)) Advents.initial Inventory.initial

    let debug time =
        make time DebugField Slot1 Constants.Gameplay.SeedStateDefault Avatar.empty (Map.singleton 0 (Teammate.make 3 0 Jinn)) Advents.initial Inventory.initial

    let tryLoad time saveSlot =
        try let saveFilePath =
                match saveSlot with
                | Slot1 -> Assets.User.SaveFilePath1
                | Slot2 -> Assets.User.SaveFilePath2
                | Slot3 -> Assets.User.SaveFilePath3
            let fileStr = File.ReadAllText saveFilePath
            match fileStr.Split ChecksumToken with
            | [|fieldStr; checksumStr|] ->
                let checksumExpected = computeChecksum fieldStr
                let mutable checksumFound = 0L
                if Int64.TryParse (checksumStr, &checksumFound) then
                    let saveValidated =
#if !DEBUG
                        checksumFound = checksumExpected
#else
                        ignore checksumExpected; true
#endif
                    if saveValidated then
                        let field = scvalue<Field> fieldStr
                        let props = makeProps time field.FieldType_ field.OmniSeedState_
                        Some { field with Props_ = props }
                    else Log.error "Failed to load save file due to invalid checksum."; None
                else Log.error "Failed to load save file due to unparsable checksum."; None
            | _ -> Log.error "Failed to load save file due to missing checksum or invalid format."; None
        with exn -> Log.error ("Failed to load save file due to: " + scstring exn); None

    let loadOrInitial time saveSlot =
        match tryLoad time saveSlot with
        | Some field -> field
        | None -> initial time saveSlot

type Field = Field.Field
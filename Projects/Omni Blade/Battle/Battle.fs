// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open System.Numerics
open Prime
open Nu
open BattleInteractionSystem

/// The battle menu the cursor is in.
type BattleCursorMenu =
    | NoBattleMenu
    | RegularRing
    | TechRing
    | ConsumableRing
    | TargetAim
    | ResultChoice

/// Where the battle's cursor is, for the gamepad and keyboard - whose input it's in, which of their menus, and what
/// it's on.
type BattleCursor =
    { CursorAllyOpt : CharacterIndex option
      CursorMenu : BattleCursorMenu
      CursorIndex : int
      CursorParents : (BattleCursorMenu * int) list } // the menus under this one and what the cursor was on in each

    static member initial =
        { CursorAllyOpt = None
          CursorMenu = NoBattleMenu
          CursorIndex = 0
          CursorParents = [] }

/// How an ally's ring menu is turned - the item it turns to bring to the top, which way it last turned, for breaking
/// the tie of a half turn, and how far it's turned now.
type BattleRing =
    { RingFocus : string
      RingSpin : single // 1 clockwise, -1 counterclockwise
      RingRotation : single }

/// What the battle's pointer points at.
type BattlePointed =
    | RingItemPointed of CharacterIndex * BattleCursorMenu * string
    | TargetPointed of CharacterIndex
    | RetryPointed
    | DialogPointed

type BattleMessage =
    | Update
    | UpdateRideTokens of Map<string, Effects.Slice>
    | AdvanceTime
    | InteractDialog
    | Retry
    | RegularItemSelect of CharacterIndex * string
    | RegularItemCancel of CharacterIndex
    | ConsumableItemSelect of CharacterIndex * string
    | ConsumableItemCancel of CharacterIndex
    | TechItemSelect of CharacterIndex * string
    | TechItemCancel of CharacterIndex
    | ReticlesSelect of CharacterIndex * CharacterIndex
    | ReticlesCancel of CharacterIndex
    | ProcessInput
    | FollowInput
#if DEV
    | Win
#endif
    | Nop
    interface Message

type BattleCommand =
    | UpdateEye
    | Concluding
    | Conclude
    | ScheduleSound of int64 * single * Sound AssetTag
    | DisplayHop of Vector3 * Vector3
    | DisplayCircle of Vector3 * single
    | DisplayFade of int64 * int64 * int64 * int64 * Color
    | DisplayHitPointsChange of CharacterIndex * int
    | DisplayCriticalMessage of CharacterIndex
    | DisplayCancelMessage of CharacterIndex
    | DisplayCut of int64 * bool * CharacterIndex
    | DisplayCritical of int64 * CharacterIndex
    | DisplayPowerCritical of int64 * CharacterIndex
    | DisplayPoisonCut of int64 * CharacterIndex
    | DisplayPowerCut of int64 * CharacterIndex
    | DisplayDispelCut of int64 * CharacterIndex
    | DisplayDoubleCut of int64 * CharacterIndex
    | DisplaySlashSpike of int64 * Vector3 * CharacterIndex
    | DisplaySlashTwister of int64 * Vector3 * CharacterIndex
    | DisplayCycloneBlur of int64 * CharacterIndex * single
    | DisplayBuff of int64 * StatusType * CharacterIndex
    | DisplayDebuff of int64 * StatusType * CharacterIndex
    | DisplayImpactSplash of int64 * CharacterIndex
    | DisplayHolyCast of int64 * CharacterIndex
    | DisplayDimensionalCast of int64 * CharacterIndex
    | DisplayGenericCast of int64 * CharacterIndex
    | DisplayFire of int64 * CharacterIndex * CharacterIndex
    | DisplayFlame of int64 * CharacterIndex * CharacterIndex
    | DisplayIce of int64 * CharacterIndex
    | DisplaySnowball of int64 * CharacterIndex
    | DisplayBolt of int64 * CharacterIndex
    | DisplayCure of int64 * CharacterIndex
    | DisplayProtect of int64 * CharacterIndex
    | DisplayPurify of int64 * CharacterIndex
    | DisplaySilk of int64 * CharacterIndex
    | DisplayInferno of int64
    | DisplayScatterBolt of int64
    interface Command

type Positioning =
    | Position of Vector3
    | Center of Vector3
    | Bottom of Vector3

type Layering =
    | Under
    | Over

type BattleSpeed =
    | WaitSpeed
    | PacedSpeed
    | SwiftSpeed

type BattleState =
    | BattleReadying of int64 * bool
    | BattleRunning
    | BattleResult of int64 * BattleOutcome
    | BattleConcluding of int64 * BattleOutcome
    | BattleConclude

type ActionCommand =
    { Action : ActionType
      SourceIndex : CharacterIndex
      TargetIndexOpt : CharacterIndex option
      ObserverIndexOpt : CharacterIndex option }

    static member make action sourceIndex targetIndexOpt observerIndexOpt =
        { Action = action
          SourceIndex = sourceIndex
          TargetIndexOpt = targetIndexOpt
          ObserverIndexOpt = observerIndexOpt }

type CurrentCommand =
    { StartTime : int64
      ActionCommand : ActionCommand }

    static member make startTime actionCommand =
        { StartTime = startTime; ActionCommand = actionCommand }

[<RequireQualifiedAccess>]
module Battle =

    type [<ReferenceEquality; SymbolicExpansion>] Battle =
        private
            { BattleTime_ : int64
              BattleState_ : BattleState
              HardcoreMode_ : bool
              Inventory_ : Inventory
              Characters_ : Map<CharacterIndex, Character>
              PrizePool_ : PrizePool
              BattleData_ : BattleData
              TileMap_ : TileMap AssetTag
              TileIndexOffset_ : int
              TileIndexOffsetRange_ : int * int
              BattleSongOpt_ : Song AssetTag option
              CurrentCommandOpt_ : CurrentCommand option
              ActionCommands_ : ActionCommand FQueue
              MessageOpt_ : (int64 * int64 * Dialog) option
              DialogOpt_ : Dialog option
              BattleSpeed_ : BattleSpeed
              BattleCursor_ : BattleCursor
              BattleRings_ : Map<CharacterIndex * BattleCursorMenu, BattleRing> // each shown ring menu's turn
              BattlePointerShown_ : bool
              BattleIntent_ : Intent }

        (* Local Properties *)
        member this.BattleTime = this.BattleTime_
        member this.BattleState = this.BattleState_
        member this.Inventory = this.Inventory_
        member this.Characters = this.Characters_
        member this.PrizePool = this.PrizePool_
        member this.HardcoreMode = this.HardcoreMode_
        member this.BattleData = this.BattleData_
        member this.TileMap = this.TileMap_
        member this.TileIndexOffset = this.TileIndexOffset_
        member this.TileIndexOffsetRange = this.TileIndexOffsetRange_
        member this.BattleSongOpt = this.BattleSongOpt_
        member this.CurrentCommandOpt = this.CurrentCommandOpt_
        member this.ActionCommands = this.ActionCommands_
        member this.MessageOpt = this.MessageOpt_
        member this.DialogOpt = this.DialogOpt_
        member this.BattleSpeed = this.BattleSpeed_
        member this.BattleCursor = this.BattleCursor_
        member this.BattleRings = this.BattleRings_
        member this.BattlePointerShown = this.BattlePointerShown_
        member this.BattleIntent = this.BattleIntent_

    (* Low-Level Operations *)

    let private setBattleState battleState battle =
        { battle with BattleState_ = battleState }

    let private setInventory inventory battle =
        { battle with Inventory_ = inventory }

    let private setMessageOpt messageOpt field =
        { field with MessageOpt_ = messageOpt }

    let setDialogOpt dialogOpt field =
        { field with DialogOpt_ = dialogOpt }

    let setBattleCursor cursor battle =
        { battle with BattleCursor_ = cursor }

    let setBattleRings rings battle =
        { battle with BattleRings_ = rings }

    let setBattlePointerShown pointerShown battle =
        { battle with BattlePointerShown_ = pointerShown }

    let setBattleIntent intent battle =
        { battle with BattleIntent_ = intent }

    let setCurrentCommandOpt currentCommandOpt battle =
        { battle with CurrentCommandOpt_ = currentCommandOpt }

    let setActionCommands actionCommands battle =
        { battle with ActionCommands_ = actionCommands }

    let private sortActionCommands battle =
        let actionCommands = Array.ofSeq battle.ActionCommands_
        let actionCommandsSorted = Array.sortStableBy (fun command -> match command.Action with Wound -> 0 | Consequence _ -> 1 | _ -> 2) actionCommands
        { battle with ActionCommands_ = FQueue.ofSeq actionCommandsSorted }

    let appendActionCommand command battle =
        { battle with ActionCommands_ = FQueue.conj command battle.ActionCommands_ }

    let prependActionCommand command battle =
        { battle with ActionCommands_ = FQueue.rev battle.ActionCommands_ |> FQueue.conj command |> FQueue.rev }

    (* Multi-Character Operations *)

    let getCharacters battle =
        battle.Characters_

    let getCharactersIf pred battle =
        battle.Characters_ |>
        Map.filter pred

    let getCharactersHealthy battle =
        getCharacters battle |>
        Map.filter (fun _ character -> character.Healthy)

    let getCharactersWounded battle =
        getCharacters battle |>
        Map.filter (fun _ character -> character.Wounded)

    let getCharactersHudded battle =
        getCharactersIf (fun _ (character : Character) ->
            character.Ally ||
            (character.Enemy && character.Standing && character.MaterializationOpt.IsNone))
            battle

    let getAllies battle =
        battle.Characters_ |> Map.toSeq |> Seq.filter (function (AllyIndex _, _) -> true | _ -> false) |> Map.ofSeq

    let getAlliesHealthy battle =
        getAllies battle |>
        Map.filter (fun _ character -> character.Healthy)

    let getAlliesWounded battle =
        getAllies battle |>
        Map.filter (fun _ character -> character.Wounded)

    let getJinnInParty battle =
        getAllies battle |>
        Seq.exists (fun entry -> entry.Value.CharacterType = Ally Jinn)

    let getEnemies battle =
        battle.Characters_ |> Map.toSeq |> Seq.filter (function (EnemyIndex _, _) -> true | _ -> false) |> Map.ofSeq

    let getEnemiesHealthy battle =
        getEnemies battle |>
        Map.filter (fun _ character -> character.Healthy)

    let getEnemiesWounded battle =
        getEnemies battle |>
        Map.filter (fun _ character -> character.Wounded)

    let getEnemiesStanding battle =
        battle.Characters_ |> Map.toSeq |> Seq.filter (function (EnemyIndex _, enemy) -> enemy.Standing | _ -> false) |> Map.ofSeq

    let getEnemiesSwooning battle =
        battle.Characters_ |> Map.toSeq |> Seq.filter (function (EnemyIndex _, enemy) -> enemy.Swooning | _ -> false) |> Map.ofSeq

    let getFriendlies ally battle =
        if ally then getAllies battle else getEnemies battle

    let getFriendliesHealthy ally battle =
        if ally then getAlliesHealthy battle else getEnemiesHealthy battle

    let getFriendliesWounded ally battle =
        if ally then getAlliesWounded battle else getEnemiesWounded battle

    let getUnfriendlies ally battle =
        if ally then getEnemies battle else getAllies battle

    let getUnfriendliesHealthy ally battle =
        if ally then getEnemiesHealthy battle else getAlliesHealthy battle

    let getUnfriendliesWounded ally battle =
        if ally then getEnemiesWounded battle else getAlliesWounded battle

    let getTargets aimType battle =
        match aimType with
        | EnemyAim _ ->
            getEnemiesStanding battle
        | AllyAim healthy ->
            if healthy
            then getAlliesHealthy battle
            else getAlliesWounded battle
        | AnyAim healthy ->
            let allies =
                if healthy
                then getAlliesHealthy battle
                else getAlliesWounded battle
            let enemies =
                if healthy
                then getEnemiesStanding battle
                else getEnemiesSwooning battle
            let characters = allies @@ enemies
            characters
        | NoAim -> Map.empty

    let getAllyIndices battle =
        getAllies battle |>
        Map.toKeyList

    let getEnemyIndices battle =
        getEnemies battle |>
        Map.toKeyList

    let nextEnemyIndex battle =
        let mutable lastIndex = 0
        for entry in getEnemies battle do
            if entry.Key.Subindex > lastIndex then
                lastIndex <- entry.Key.Subindex
        let enemySubindex = inc lastIndex
        EnemyIndex enemySubindex

    let getAlliesHealthyIndices battle =
        getAlliesHealthy battle |>
        Map.toKeyList

    let getAlliesWoundedIndices battle =
        getAlliesWounded battle |>
        Map.toKeyList

    let mapCharactersIf pred mapper battle =
        { battle with Characters_ = Map.map (fun i c -> if pred i c then mapper c else c) battle.Characters_ }

    let mapCharacters mapper battle =
        mapCharactersIf tautology2 mapper battle

    let mapCharactersHealthy mapper battle =
        mapCharactersIf (fun _ character -> character.Healthy) mapper battle

    let mapCharactersWounded mapper battle =
        mapCharactersIf (fun _ character -> character.Wounded) mapper battle

    let foldCharactersIf pred folder battle =
        let filtered = Map.filter (fun key value -> pred key value) (getCharacters battle)
        Seq.fold (fun battle (characterIndex, character) -> folder battle characterIndex character) battle filtered.Pairs

    let foldCharacters folder battle =
        foldCharactersIf tautology2 folder battle

    let mapAlliesIf pred mapper battle =
        mapCharactersIf (fun i c -> pred i c && match i with AllyIndex _ -> true | _ -> false) mapper battle

    let mapAllies mapper battle =
        mapAlliesIf tautology2 mapper battle

    let mapAlliesHealthy mapper battle =
        mapAlliesIf (fun _ character -> character.Healthy) mapper battle

    let foldAllies folder battle =
        foldCharactersIf (fun index _ -> index.Ally) folder battle

    let mapEnemiesIf pred mapper battle =
        mapCharactersIf (fun i c -> pred i c && match i with EnemyIndex _ -> true | _ -> false) mapper battle

    let mapEnemies mapper battle =
        mapEnemiesIf tautology2 mapper battle

    let foldEnemies folder battle =
        foldCharactersIf (fun index _ -> index.Enemy) folder battle

    let private finalizeMaterializations battle =
        mapCharacters (fun character ->
            match character.MaterializationOpt with
            | Some Materializing -> Character.materialized battle.BattleTime_ character
            | Some _ | None -> character)
            battle

    let private populateAlliesConjureCharges battle =
        mapAllies (fun ally ->
            if Character.hasConjureTechs ally
            then Character.setConjureChargeOpt (Some ally.ConjureChargeRemainder) ally
            else ally)
            battle

    let private autoBattleEnemies battle =
        let jinnInParty = getJinnInParty battle
        let alliesHealthy = getAlliesHealthy battle
        let alliesWounded = getAlliesWounded battle
        let enemiesStanding = getEnemiesStanding battle
        let enemiesSwooning = getEnemiesSwooning battle
        mapEnemies (Character.autoBattle jinnInParty alliesHealthy alliesWounded enemiesStanding enemiesSwooning) battle

    (* Individual Character Operations *)

    let addCharacter index character battle =
        { battle with Characters_ = Map.add index character battle.Characters_ }

    let removeCharacter index battle =
        { battle with Characters_ = Map.remove index battle.Characters_ }

    let containsCharacter characterIndex battle =
        Map.containsKey characterIndex battle.Characters_

    let containsCharacterHealthy characterIndex battle =
        match battle.Characters_.TryGetValue characterIndex with
        | (true, character) -> character.Healthy
        | (false, _) -> false

    let containsCharacterWounded characterIndex battle =
        match battle.Characters_.TryGetValue characterIndex with
        | (true, character) -> character.Wounded
        | (false, _) -> false

    let containsCharacterStanding characterIndex battle =
        match battle.Characters_.TryGetValue characterIndex with
        | (true, character) -> character.Standing
        | (false, _) -> false

    let containsCharacterSwooning characterIndex battle =
        match battle.Characters_.TryGetValue characterIndex with
        | (true, character) -> character.Swooning
        | (false, _) -> false

    let tryGetCharacter characterIndex battle =
        Map.tryFind characterIndex battle.Characters_

    let tryGetCharacterBy by characterIndex battle =
        match Map.tryFind characterIndex battle.Characters_ with
        | Some character -> Some (by character)
        | None -> None

    let getCharacter characterIndex battle =
        tryGetCharacter characterIndex battle |> Option.get

    let getCharacterBy by characterIndex battle =
        tryGetCharacter characterIndex battle |> Option.get |> by

    let getCharacterHealthy characterIndex battle =
        (getCharacter characterIndex battle).Healthy

    let getCharacterWounded characterIndex battle =
        (getCharacter characterIndex battle).Wounded

    let getCharacterStanding characterIndex battle =
        (getCharacter characterIndex battle).Standing

    let getCharacterSwooning characterIndex battle =
        (getCharacter characterIndex battle).Swooning

    let getCharacterStatuses characterIndex battle =
        (getCharacter characterIndex battle).Statuses

    let getCharacterPerimeterOriginal characterIndex battle =
        (getCharacter characterIndex battle).PerimeterOriginal

    let getCharacterPerimeter characterIndex battle =
        (getCharacter characterIndex battle).Perimeter

    let getCharacterActionTime characterIndex battle =
        getCharacterBy (fun character -> character.ActionTime) characterIndex battle

    let getCharacterAnimationFinished characterIndex battle =
        getCharacterBy (Character.getAnimationFinished battle.BattleTime_) characterIndex battle

    let getCharacterArchetypeType characterIndex battle =
        (getCharacter characterIndex battle).ArchetypeType

    let getCharacterVulnerabilities characterIndex battle =
        (getCharacter characterIndex battle).Vulnerabilities

    let getCharacterAppendedActionCommand characterIndex battle =
        seq battle.ActionCommands_ |>
        Seq.exists (fun command -> command.SourceIndex = characterIndex)

    let shouldCharacterCounter sourceIndex targetIndex battle =
        if CharacterIndex.unfriendly sourceIndex targetIndex
        then getCharacterBy Character.shouldCounter sourceIndex battle
        else false

    let private tryWithCharacter mapper characterIndex battle =
        match tryGetCharacter characterIndex battle with
        | Some character ->
            let character = mapper character
            { battle with Characters_ = Map.add characterIndex character battle.Characters_ }
        | None -> battle

    let private mapCharacter mapper characterIndex battle =
        let character = getCharacter characterIndex battle
        let character = mapper character
        { battle with Characters_ = Map.add characterIndex character battle.Characters_ }

    let setCharacterInputState inputState characterIndex battle =
        mapCharacter (Character.setCharacterInputState inputState) characterIndex battle

    let setCharacterActionStunned actionStunned characterIndex battle =
        mapCharacter (Character.setActionStunned actionStunned) characterIndex battle

    let setCharacterActionTime actionTime characterIndex battle =
        mapCharacter (Character.setActionTime actionTime) characterIndex battle

    let setCharacterTechChargeOpt techChargeOpt characterIndex battle =
        mapCharacter (Character.setTechChargeOpt techChargeOpt) characterIndex battle

    let setCharacterAutoBattleOpt autoBattleOpt characterIndex battle =
        mapCharacter (Character.setAutoBattleOpt autoBattleOpt) characterIndex battle

    let setCharacterAutoTechOpt techTypeOpt characterIndex battle =
        mapCharacter (fun character ->
            let autoBattleOpt =
                match character.AutoBattleOpt with
                | Some autoBattle -> Some { autoBattle with AutoTechOpt = techTypeOpt; ChargeTech = techTypeOpt.IsSome }
                | None -> None
            Character.setAutoBattleOpt autoBattleOpt character)
            characterIndex
            battle

    let setCharacterBottom bottom characterIndex battle =
        mapCharacter (Character.setBottom bottom) characterIndex battle

    let modifyCharacterHitPoints directAction affectsWounded cancelDataOpt hitPointsChange characterIndex battle =
        let character = getCharacter characterIndex battle
        let character = Character.modifyHitPoints affectsWounded cancelDataOpt (character.HitPoints + hitPointsChange) character
        let character = if directAction then Character.setStatuses (Map.remove StatusType.Sleep character.Statuses) character else character
        mapCharacter (constant character) characterIndex battle

    let modifyCharacterTechPoints techPointsChange characterIndex battle =
        mapCharacter (fun character -> Character.setTechPoints (character.TechPoints + techPointsChange) character) characterIndex battle

    let applyCharacterStatuses added removed characterIndex battle =
        mapCharacter (Character.applyStatusChanges added removed) characterIndex battle

    let applyCharacterVulnerabilities added removed characterIndex battle =
        mapCharacter (Character.applyVulnerabilityChanges added removed) characterIndex battle

    let addCharacterInteraction interaction characterIndex battle =
        mapCharacter (Character.addInteraction interaction) characterIndex battle

    let clearCharacterInteractions characterIndex battle =
        mapCharacter Character.clearInteractions characterIndex battle

    let chargeCharacter chargeAmount characterIndex battle =
        mapCharacter
            (fun character ->
                let techChargeOpt =
                    match character.TechChargeOpt with
                    | Some (chargeRate, chargeAmount', techType) -> Some (chargeRate, max 0 (min Constants.Battle.ChargeMax (chargeAmount + chargeAmount')), techType)
                    | None -> None
                Character.setTechChargeOpt techChargeOpt character)
            characterIndex
            battle

    let defendCharacter characterIndex battle =
        mapCharacter Character.defend characterIndex battle

    let undefendCharacter characterIndex battle =
        mapCharacter Character.undefend characterIndex battle

    let materializeCharacter characterIndex battle =
        mapCharacter (Character.materialize battle.BattleTime_) characterIndex battle

    let dematerializeCharacter characterIndex battle =
        mapCharacter (Character.dematerialize battle.BattleTime_) characterIndex battle

    let faceCharacter direction characterIndex battle =
        mapCharacter (Character.face direction) characterIndex battle

    let faceCharacterAtAutoTarget characterIndex battle =
        let character = getCharacter characterIndex battle
        match character.AutoBattleOpt with
        | Some autoBattle ->
            let target = getCharacter autoBattle.AutoTarget battle
            let sourceToTarget = target.Perimeter.Bottom - character.Perimeter.Bottom
            let direction = if sourceToTarget.X >= 0.0f then Rightward else Leftward // only two directions in this game
            let source = Character.face direction character
            mapCharacter (constant source) characterIndex battle
        | None -> battle

    let animateCharacter animation characterIndex battle =
        mapCharacter (Character.animate battle.BattleTime_ animation) characterIndex battle

    let animationCharacterPoise characterIndex battle =
        mapCharacter (fun character ->
            let poiseType = Character.getPoiseType character
            let character = Character.animate battle.BattleTime_ (PoiseAnimation poiseType) character
            character)
            characterIndex
            battle

    let animateCharacterWound characterIndex battle =
        mapCharacter (fun character ->
            let character =
                if character.Ally
                then Character.setCharacterInputState NoInput character
                else character
            let character = Character.animate battle.BattleTime_ WoundAnimation character
            character)
            characterIndex
            battle

    let animateCharactersCelebrate outcome battle =
        if outcome
        then mapAlliesIf (fun _ ally -> ally.Healthy) (Character.animate battle.BattleTime_ CelebrateAnimation) battle
        else mapEnemiesIf (fun _ enemy -> enemy.Healthy) (Character.animate battle.BattleTime_ CelebrateAnimation) battle

    let animateAlliesReady battle =
        mapAlliesHealthy (Character.animate battle.BattleTime_ ReadyAnimation) battle

    let animateAlliesPoised battle =
        mapAlliesHealthy (Character.animate battle.BattleTime_ (PoiseAnimation Poising)) battle

    let animateEnemiesPoised battle =
        mapEnemies (Character.animate battle.BattleTime_ (PoiseAnimation Poising)) battle

    let animateCharactersPoised battle =
        mapCharactersHealthy (fun character ->
            let poiseType = Character.getPoiseType character
            let character = Character.animate battle.BattleTime_ (PoiseAnimation poiseType) character
            character)
            battle

    let characterCounterAttack sourceIndex targetIndex battle =
        let battle = prependActionCommand (ActionCommand.make Attack sourceIndex (Some targetIndex) None) battle
        let battle = prependActionCommand (ActionCommand.make (ActionType.Message ("Counter!", 45L)) sourceIndex (Some targetIndex) None) battle
        battle

    let halveCharacterActionTime characterIndex battle =
        mapCharacter (fun character ->
            let actionTime = min (character.ActionTime * 0.5f) (Constants.Battle.ActionTime * 0.5f)
            Character.setActionTime actionTime character)
            characterIndex
            battle

    let resetCharacterAction characterIndex battle =
        let battle = setCharacterActionStunned false characterIndex battle
        let battle = setCharacterActionTime 0.0f characterIndex battle
        battle

    let resetCharacterInput (characterIndex : CharacterIndex) battle =
        let battle =
            if characterIndex.Ally
            then setCharacterInputState NoInput characterIndex battle
            else setCharacterAutoBattleOpt None characterIndex battle
        battle

    let resetCharacterTechCharge characterIndex battle =
        mapCharacter Character.resetTechCharge characterIndex battle

    let resetCharacterConjureCharge characterIndex battle =
        mapCharacter Character.resetConjureCharge characterIndex battle

    let updateCharacterConjureCharge characterIndex battle =
        mapCharacter Character.updateConjureCharge characterIndex battle

    let updateCharacterStatusBurndown burndownTime characterIndex battle =
        mapCharacter (Character.burndownStatuses burndownTime) characterIndex battle

    let abortCharacterInteraction characterIndex battle =
        let battle =
            // HACK: tries to infer that this action is not coming from a battle interaction consequence when AT = 0.
            // There are some cases where this isn't the correct inference, tho.
            if getCharacterActionTime characterIndex battle = 0.0f
            then updateCharacterConjureCharge characterIndex battle
            else battle
        let battle = setCharacterAutoBattleOpt None characterIndex battle
        let battle = resetCharacterAction characterIndex battle
        let battle = animationCharacterPoise characterIndex battle
        let battle = resetCharacterInput characterIndex battle
        let battle = setCurrentCommandOpt None battle
        battle

    let finishCharacterInteraction characterIndex battle =
        let battle =
            // HACK: tries to infer that this action is not coming from a battle interaction consequence when AT = 0.
            // There are some cases where this isn't the correct inference, tho.
            if getCharacterActionTime characterIndex battle = 0.0f
            then updateCharacterConjureCharge characterIndex battle
            else battle
        let battle = faceCharacterAtAutoTarget characterIndex battle
        battle

    let cancelCharacterInput characterIndex battle =
        tryWithCharacter (fun character ->
            match Character.getActionTypeOpt character with
            | Some actionType ->
                let inputState =
                    match actionType with
                    | Attack -> RegularMenu
                    | Defend -> RegularMenu
                    | Tech _ -> TechMenu
                    | Consume _ -> ItemMenu
                    | Consequence _ | ActionType.Message (_, _) | Wound -> failwithumf ()
                Character.setCharacterInputState inputState character
            | None -> character)
            characterIndex
            battle

    let confirmCharacterInput sourceIndex targetIndex battle =
        let source = getCharacter sourceIndex battle
        match Character.getActionTypeOpt source with
        | Some actionType ->
            let command = ActionCommand.make actionType sourceIndex (Some targetIndex) None
            appendActionCommand command battle
        | None -> battle

    let retargetCharacter sourceIndex targetIndex battle =
        match tryGetCharacter targetIndex battle with
        | Some target when target.Healthy ->
            tryWithCharacter (fun source ->
                if source.Healthy then
                    let autoBattleOpt =
                        match source.AutoBattleOpt with
                        | Some autoBattle -> Some { autoBattle with AutoTarget = targetIndex }
                        | None -> None
                    let source = Character.setAutoBattleOpt autoBattleOpt source
                    if source.PerimeterOriginal.Bottom.X < target.PerimeterOriginal.Bottom.X then Character.face Rightward source
                    elif source.PerimeterOriginal.Bottom.X > target.PerimeterOriginal.Bottom.X then Character.face Leftward source
                    else source
                else source)
                sourceIndex
                battle
        | Some _ | None -> battle

    (* Evaluation Operations *)

    let evalRetarget affectingWounded targetIndexOpt battle =
        match targetIndexOpt with
        | Some targetIndex ->
            if affectingWounded then
                match tryGetCharacterBy (fun (target : Character) -> target.Healthy) targetIndex battle with
                | Some true | None ->
                    match targetIndex with
                    | AllyIndex _ -> Gen.randomChoiceOpt (Map.toKeyList (Map.remove targetIndex (getAlliesWounded battle)))
                    | EnemyIndex _ -> Gen.randomChoiceOpt (Map.toKeyList (Map.remove targetIndex (getEnemiesSwooning battle)))
                | Some false -> targetIndexOpt
            else
                match tryGetCharacterBy (fun (target : Character) -> target.Wounded) targetIndex battle with
                | Some true | None ->
                    match targetIndex with
                    | AllyIndex _ -> Gen.randomChoiceOpt (Map.toKeyList (Map.remove targetIndex (getAlliesHealthy battle)))
                    | EnemyIndex _ -> Gen.randomChoiceOpt (Map.toKeyList (Map.remove targetIndex (getEnemiesStanding battle)))
                | Some false -> targetIndexOpt
        | None -> targetIndexOpt

    let evalAttack effectType sourceIndex targetIndex battle =
        let source = getCharacter sourceIndex battle
        let target = getCharacter targetIndex battle
        Character.evalAttack effectType source target

    let evalTechUnary splash targetCount techData sourceIndex targetIndex battle =
        let source = getCharacter sourceIndex battle
        let target = getCharacter targetIndex battle
        (techData.TechCost, Character.evalTechUnary splash targetCount techData source target)

    let evalTech sourceIndex targetIndex techType battle =
        match Map.tryFind techType Data.Value.Techs with
        | Some techData ->
            let source = getCharacter sourceIndex battle
            let target = getCharacter targetIndex battle
            let characters = getCharacters battle
            Triple.prepend techData.TechCost (Character.evalTech techData source target characters)
        | None -> (0, None, Map.empty)

    let rec private evalSingleTargetType targetType (source : Character) (target : Character) (observer : Character) battle =
        match targetType with
        | Self -> observer.CharacterIndex = target.CharacterIndex
        | Other -> observer.CharacterIndex <> target.CharacterIndex
        | SelfOrFriendly -> let friendlies = getFriendlies observer.Ally battle in Map.containsKey target.CharacterIndex friendlies
        | Friendly -> let friendlies = getFriendlies observer.Ally battle in observer.CharacterIndex <> target.CharacterIndex && Map.containsKey target.CharacterIndex friendlies
        | Unfriendly -> let unfriendlies = getUnfriendlies observer.Ally battle in Map.containsKey target.CharacterIndex unfriendlies
        | Type ty -> target.CharacterType = ty
        | BattleTargetType.Any targetTypes -> List.exists (fun targetType -> evalSingleTargetType targetType source target observer battle) targetTypes
        | BattleTargetType.All targetTypes -> List.forall (fun targetType -> evalSingleTargetType targetType source target observer battle) targetTypes

    let rec private evalAttackAffectType affectType (source : Character) (target : Character) (observer : Character) battle =
        match affectType with
        | Physical -> true
        | Touching -> source.ArchetypeType.AttackTouchingArchetype
        | Magical | Affinity _ | Item | OrbEmptied | OrbFilled | Cancelled | Uncancelled | Buffed | Debuffed -> false
        | Wounded -> target.Wounded
        | Random chance -> Gen.randomf < chance
        | HitPointsLessThanOrEqual ceiling -> target.Healthy && single target.HitPoints / single target.HitPointsMax <= ceiling
        | HitPointsGreaterThanOrEqual floor -> target.Healthy && single target.HitPoints / single target.HitPointsMax >= floor
        | TechPointsLessThanOrEqual ceiling -> single target.TechPoints / single target.TechPointsMax <= ceiling
        | TechPointsGreaterThanOrEqual floor -> single target.TechPoints / single target.TechPointsMax >= floor
        | Any affectTypes -> List.exists (fun affectType -> evalAttackAffectType affectType source target observer battle) affectTypes
        | All affectTypes -> List.forall (fun affectType -> evalAttackAffectType affectType source target observer battle) affectTypes

    let private evalAttackInteractions4 (source : Character) (target : Character) (observer : Character) battle =
        List.fold (fun consequences interaction ->
            let condition = interaction.BattleCondition
            let consequences' = interaction.BattleConsequences
            let satisfied =
                match condition with
                | LastSurviving ->
                    if observer.Healthy then
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendliesHealthy.Count = 1
                    else false
                | LastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesHealthyDifferent.Count = 0
                    else false
                | BecomeLastSurviving ->
                    if observer.Healthy then
                        let friendlies = getFriendlies observer.Ally battle
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendlies.Count > 1 && friendliesHealthy.Count = 1
                    else false
                | BecomeLastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesWoundedDifferent = battle |> getFriendliesWounded observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesWoundedDifferent.Count > 0 && friendliesHealthyDifferent.Count = 0
                    else false
                | AffectedTarget (affectType, targetType) ->
                    if observer.Healthy || (affectType = Wounded && source = target) then
                        evalAttackAffectType affectType source target observer battle &&
                        evalSingleTargetType targetType source target observer battle
                    else false
            if satisfied then consequences @ consequences' else consequences)
            [] observer.Interactions

    let evalAttackInteractions sourceIndex targetIndex battle =
        let source = getCharacter sourceIndex battle
        let target = getCharacter targetIndex battle
        let characters = getCharacters battle
        Seq.foldBack (fun (observerIndex, observer : Character) consequences ->
            let consequences' = evalAttackInteractions4 source target observer battle
            (sourceIndex, targetIndex, observerIndex, consequences') :: consequences)
            characters.Pairs []

    let rec private evalItemAffectType affectType (source : Character) (target : Character) (observer : Character) battle =
        match affectType with
        | Physical | Touching | Magical | Affinity _ | OrbEmptied | OrbFilled | Cancelled | Uncancelled | Buffed | Debuffed -> false
        | Item -> true
        | Wounded -> target.Wounded
        | Random chance -> Gen.randomf < chance
        | HitPointsLessThanOrEqual ceiling -> target.Healthy && single target.HitPoints / single target.HitPointsMax <= ceiling
        | HitPointsGreaterThanOrEqual floor -> target.Healthy && single target.HitPoints / single target.HitPointsMax >= floor
        | TechPointsLessThanOrEqual ceiling -> single target.TechPoints / single target.TechPointsMax <= ceiling
        | TechPointsGreaterThanOrEqual floor -> single target.TechPoints / single target.TechPointsMax >= floor
        | Any affectTypes -> List.exists (fun affectType -> evalItemAffectType affectType source target observer battle) affectTypes
        | All affectTypes -> List.forall (fun affectType -> evalItemAffectType affectType source target observer battle) affectTypes

    let private evalItemInteractions4 (source : Character) (target : Character) (observer : Character) battle =
        List.fold (fun consequences interaction ->
            let condition = interaction.BattleCondition
            let consequences' = interaction.BattleConsequences
            let satisfied =
                match condition with
                | LastSurviving ->
                    if observer.Healthy then
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendliesHealthy.Count = 1
                    else false
                | LastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesHealthyDifferent.Count = 0
                    else false
                | BecomeLastSurviving ->
                    if observer.Healthy then
                        let friendlies = getFriendlies observer.Ally battle
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendlies.Count > 1 && friendliesHealthy.Count = 1
                    else false
                | BecomeLastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesWoundedDifferent = battle |> getFriendliesWounded observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesWoundedDifferent.Count > 0 && friendliesHealthyDifferent.Count = 0
                    else false
                | AffectedTarget (affectType, targetType) ->
                    if observer.Healthy || (affectType = Wounded && source = target) then
                        evalItemAffectType affectType source target observer battle &&
                        evalSingleTargetType targetType source target observer battle
                    else false
            if satisfied then consequences @ consequences' else consequences)
            [] observer.Interactions

    let evalItemInteractions sourceIndex targetIndex battle =
        let source = getCharacter sourceIndex battle
        let target = getCharacter targetIndex battle
        let characters = getCharacters battle
        Seq.foldBack (fun (observerIndex, observer : Character) consequences ->
            let consequences' = evalItemInteractions4 source target observer battle
            (sourceIndex, targetIndex, observerIndex, consequences') :: consequences)
            characters.Pairs []

    let rec private evalTechAffectType affectType techType cancelled affectsWounded delta statusesAdded statusesRemoved (source : Character) (target : Character) (observer : Character) (battle : Battle) =
        match Data.Value.Techs.TryGetValue techType with
        | (true, tech) ->
            match affectType with
            | Physical -> tech.EffectType = EffectType.Physical
            | Magical -> tech.EffectType = EffectType.Magical
            | Touching -> tech.TechType.TouchingTech
            | Affinity affinity -> tech.AffinityOpt = Some affinity
            | Item -> false
            | OrbEmptied -> false
            | OrbFilled -> false
            | Cancelled -> cancelled
            | Uncancelled -> not cancelled && Option.isSome target.AutoBattleOpt
            | Debuffed -> Seq.exists (fun (s : StatusType) -> s.Debuff) statusesAdded
            | Buffed -> Seq.exists (fun (s : StatusType) -> s.Buff) statusesAdded
            | Wounded -> target.Wounded
            | Random chance -> Gen.randomf < chance
            | HitPointsLessThanOrEqual ceiling -> target.Healthy && single target.HitPoints / single target.HitPointsMax <= ceiling
            | HitPointsGreaterThanOrEqual floor -> target.Healthy && single target.HitPoints / single target.HitPointsMax >= floor
            | TechPointsLessThanOrEqual ceiling -> single target.TechPoints / single target.TechPointsMax <= ceiling
            | TechPointsGreaterThanOrEqual floor -> single target.TechPoints / single target.TechPointsMax >= floor
            | Any affectTypes -> List.exists (fun affectType -> evalTechAffectType affectType techType cancelled affectsWounded delta statusesAdded statusesRemoved source target observer battle) affectTypes
            | All affectTypes -> List.forall (fun affectType -> evalTechAffectType affectType techType cancelled affectsWounded delta statusesAdded statusesRemoved source target observer battle) affectTypes
        | (false, _) -> false

    let private evalTechInteractions4 (source : Character) (target : Character) (observer : Character) (techType : TechType) (techResults : Map<CharacterIndex, bool * bool * bool * int * StatusType Set * StatusType Set>) battle =
        List.fold (fun consequences interaction ->
            let condition = interaction.BattleCondition
            let consequences' = interaction.BattleConsequences
            let satisfied =
                match condition with
                | LastSurviving ->
                    if observer.Healthy then
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendliesHealthy.Count = 1
                    else false
                | LastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesHealthyDifferent.Count = 0
                    else false
                | BecomeLastSurviving ->
                    if observer.Healthy then
                        let friendlies = getFriendlies observer.Ally battle
                        let friendliesHealthy = getFriendliesHealthy observer.Ally battle
                        friendlies.Count > 1 && friendliesHealthy.Count = 1
                    else false
                | BecomeLastTypeSurviving ->
                    if observer.Healthy then
                        let friendliesWoundedDifferent = battle |> getFriendliesWounded observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        let friendliesHealthyDifferent = battle |> getFriendliesHealthy observer.Ally |> Map.filter (fun _ (ally : Character) -> ally.ArchetypeType <> observer.ArchetypeType)
                        friendliesWoundedDifferent.Count > 0 && friendliesHealthyDifferent.Count = 0
                    else false
                | AffectedTarget (affectType, targetType) ->
                    if observer.Healthy || (affectType = Wounded && source = target) then
                        techResults |>
                        Map.map (fun characterIndex result -> (result, tryGetCharacter characterIndex battle)) |>
                        Map.toValueList |>
                        List.exists (fun ((_, cancelled, affectsWounded, delta, statusesAdded, statusesRemoved), targetOpt) ->
                            match targetOpt with
                            | Some target ->
                                evalTechAffectType affectType techType cancelled affectsWounded delta statusesAdded statusesRemoved source target observer battle &&
                                evalSingleTargetType targetType source target observer battle
                            | None -> false)
                    else false
            if satisfied then consequences @ consequences' else consequences)
            [] observer.Interactions

    let evalTechInteractions sourceIndex targetIndex techType techResults battle =
        let source = getCharacter sourceIndex battle
        let target = getCharacter targetIndex battle
        let characters = getCharacters battle
        Seq.foldBack (fun (observerIndex, observer : Character) consequences ->
            let consequences' = evalTechInteractions4 source target observer techType techResults battle
            (sourceIndex, targetIndex, observerIndex, consequences') :: consequences)
            characters.Pairs []

    let evalConsequences consequences battle =
        let battle =
            (battle, consequences) ||> List.fold (fun battle (sourceIndex, targetIndex, observerIndex, consequences) ->
                (battle, consequences) ||> List.fold (fun battle consequence ->
                    appendActionCommand (ActionCommand.make (Consequence consequence) sourceIndex (Some targetIndex) (Some observerIndex)) battle))
        sortActionCommands battle

    (* Mid-Level Operations *)

    let rec private tryRandomizeEnemy attempts index enemy (layout : Either<unit, (int * StatureType * int * EnemyType) option> array array) =
        if attempts < 10000 then
            match Data.Value.Characters.TryFind (Enemy enemy) with
            | Some characterData ->
                match Data.Value.Archetypes.TryFind characterData.ArchetypeType with
                | Some archetypeData ->
                    let (w, h) = (layout.Length, layout[0].Length)
                    let (x, y) =
                        if index = 0 && characterData.Boss
                        then (w / 2, h / 2 - 1) // HACK: put boss enemy 0 in center.
                        else (Gen.random1 w, Gen.random1 h)
                    let enemyOrderRev = (w - 2) - (x - 1)
                    match archetypeData.Stature with
                    | SmallStature | NormalStature | LargeStature ->
                        if x > 0 && x < w - 1 && y < h - 1 then
                            match
                                (layout[x-1][y+1], layout[x+0][y+1], layout[x+1][y+1],
                                 layout[x-1][y+0], layout[x+0][y+0], layout[x+1][y+0]) with
                            |   (Left (), Left (), Left (),
                                 Left (), Left (), Left ()) ->
                                layout[x-1][y+1] <- Right None; layout[x+0][y+1] <- Right None; layout[x+1][y+1] <- Right None
                                layout[x-1][y+0] <- Right None; layout[x+0][y+0] <- Right (Some (index, archetypeData.Stature, enemyOrderRev, enemy)); layout[x+1][y+0] <- Right None
                            | _ -> tryRandomizeEnemy (inc attempts) index enemy layout
                        else tryRandomizeEnemy (inc attempts) index enemy layout
                    | BossStature ->
                        if x > 1 && x < w - 2 && y > 0 && y < h - 3 then
                            match
                                (layout[x-2][y+3], layout[x-1][y+3], layout[x+0][y+3], layout[x+1][y+3], layout[x+2][y+3],
                                 layout[x-2][y+2], layout[x-1][y+2], layout[x+0][y+2], layout[x+1][y+2], layout[x+2][y+2],
                                 layout[x-2][y+1], layout[x-1][y+1], layout[x+0][y+1], layout[x+1][y+1], layout[x+2][y+1],
                                 layout[x-2][y+0], layout[x-1][y+0], layout[x+0][y+0], layout[x+1][y+0], layout[x+2][y+0],
                                 layout[x-2][y-1], layout[x-1][y-1], layout[x+0][y-1], layout[x+1][y-1], layout[x+2][y-1]) with
                            |   (Left (), Left (), Left (), Left (), Left (),
                                 Left (), Left (), Left (), Left (), Left (),
                                 Left (), Left (), Left (), Left (), Left (),
                                 Left (), Left (), Left (), Left (), Left (),
                                 Left (), Left (), Left (), Left (), Left ()) ->
                                layout[x-2][y+3] <- Right None; layout[x-1][y+3] <- Right None; layout[x+0][y+3] <- Right None; layout[x+1][y+3] <- Right None; layout[x+2][y+3] <- Right None
                                layout[x-2][y+2] <- Right None; layout[x-1][y+2] <- Right None; layout[x+0][y+2] <- Right None; layout[x+1][y+2] <- Right None; layout[x+2][y+2] <- Right None
                                layout[x-2][y+1] <- Right None; layout[x-1][y+1] <- Right None; layout[x+0][y+1] <- Right None; layout[x+1][y+1] <- Right None; layout[x+2][y+1] <- Right None
                                layout[x-2][y+0] <- Right None; layout[x-1][y+0] <- Right None; layout[x+0][y+0] <- Right (Some (index, archetypeData.Stature, enemyOrderRev, enemy)); layout[x+1][y+0] <- Right None; layout[x+2][y+0] <- Right None
                                layout[x-2][y-1] <- Right None; layout[x-1][y-1] <- Right None; layout[x+0][y-1] <- Right None; layout[x+1][y-1] <- Right None; layout[x+2][y-1] <- Right None
                            | _ -> tryRandomizeEnemy (inc attempts) index enemy layout
                        else tryRandomizeEnemy (inc attempts) index enemy layout
                | None -> ()
            | None -> ()
        else Log.info ("No enemy fit found for '" + scstring enemy + "' in layout.")

    let private randomizeEnemyLayout w h (enemies : EnemyType list) =
        let layout = Array.init w (fun _ -> Array.init h (fun _ -> Left ()))
        layout[0][0] <- Left () // no one puts enemy in a corner
        layout[w-1][0] <- Left ()
        layout[0][h-1] <- Left ()
        layout[w-1][h-1] <- Left ()
        List.iteri (fun index enemy -> tryRandomizeEnemy 0 index enemy layout) enemies
        layout

    let private randomizeEnemies allyCount waitSpeed enemies =
        let origin = v2 -288.0f -240.0f // TODO: turn these duplicated vars into global consts.
        let tile = v2 48.0f 48.0f
        let (w, h) = (10, 8)
        let layout = randomizeEnemyLayout w h enemies
        let enemies =
            layout |>
            Array.mapi (fun x arr ->
                Array.mapi (fun y enemyOpt ->
                    match enemyOpt with
                    | Left () -> None
                    | Right None -> None
                    | Right (Some (enemyIndex, enemyStature, enemyOrder, enemy)) ->
                        let position =
                            match enemyStature with
                            | SmallStature | NormalStature | LargeStature -> v3 (origin.X + single x * tile.X) (origin.Y + single y * tile.Y) 0.0f
                            | BossStature -> v3 (origin.X + single x * tile.X - 90.0f) (origin.Y + single y * tile.Y) 0.0f
                        Character.tryMakeEnemy allyCount enemyIndex waitSpeed true position enemyOrder enemy)
                    arr) |>
            Array.concat |>
            Array.definitize |>
            Array.toList
        enemies

    let spawnEnemies spawnTypes battle =
        let origin = v2 -288.0f -240.0f // TODO: turn these duplicated vars into global consts.
        let tile = v2 48.0f 48.0f
        let (w, h) = (10, 8)
        let waitSpeed = battle.BattleSpeed_ = WaitSpeed
        let allyCount = battle |> getAllies |> Map.count
        let battle =
            List.fold (fun battle (spawnType : SpawnType) ->
                let mutable battle = battle
                let mutable spawned = false
                let mutable tries = 0
                while not spawned && tries < 256 do
                    let (i, j) = (Gen.random1 w, Gen.random1 h)
                    let position = v3 (origin.X + single i * tile.X) (origin.Y + single j * tile.Y) 0.0f
                    let bottom = position + v3 72.0f 0.f 0.0f // HACK: assume spawning character has 144.0f width since we only spawn non-large enemies in the game anyway.
                    let bottomsCentersAndStatures =
                        getEnemies battle |>
                        Map.toValueArray |>
                        Array.map (fun (enemy : Character) -> (enemy.PerimeterOriginal.Bottom, enemy.PerimeterOriginal.CenterOffset2, enemy.Stature))
                    let notOnSides = i <> 0 && i <> w - 1
                    let notOverlapping =
                        Array.notExists (fun (bottom', center, stature) ->
                            match stature with // HACK: this is kind of some bullshit code to make sure spawned enemies don't overlap too closely.
                            | SmallStature | NormalStature| LargeStature -> Vector3.Distance (bottom, bottom') < tile.X * 1.5f
                            | BossStature -> Vector3.Distance (bottom, center) < tile.X * 2.5f)
                            bottomsCentersAndStatures
                    if notOnSides && notOverlapping then
                        let enemyIndex = Option.mapOrDefaultValue EnemyIndex (nextEnemyIndex battle) spawnType.EnemyIndexOpt
                        let enemyPosition = Option.defaultValue position spawnType.PositionOpt
                        let enemyOrderRev = (w - 2) - (i - 1)
                        match Character.tryMakeEnemy allyCount enemyIndex.Subindex waitSpeed spawnType.ActionTimeAdvanced enemyPosition enemyOrderRev spawnType.EnemyType with
                        | Some enemy ->
                            let enemy =
                                match spawnType.SpawnEffectType with
                                | Materialize -> Character.materialize battle.BattleTime_ enemy
                                | Unearth -> Character.animate battle.BattleTime_ UnearthAnimation enemy
                                | Pop -> enemy
                            battle <- addCharacter enemyIndex enemy battle
                            spawned <- true
                        | None -> ()
                    tries <- inc tries
                battle)
                battle
                spawnTypes
        battle

    let spawnEnemy spawnType battle =
        spawnEnemies [spawnType] battle

    let retry battle =
        match battle.BattleState_ with
        | BattleResult (_, LoseBattle) ->
            { battle with
                BattleState_ = BattleConcluding (battle.BattleTime_, RetryBattle (battle.BattleData_, battle.PrizePool_))
                DialogOpt_ = None }
        | _ -> battle

#if DEV
    let win battle =
        setBattleState (BattleState.BattleResult (battle.BattleTime_, WinBattle)) battle
#endif

    (* Input *)

    let private isRing menu =
        match menu with
        | RegularRing | TechRing | ConsumableRing -> true
        | NoBattleMenu | TargetAim | ResultChoice -> false

    /// The menu an ally's input is in.
    let private getAllyMenu (ally : Character) =
        match ally.CharacterInputState with
        | RegularMenu -> RegularRing
        | TechMenu -> TechRing
        | ItemMenu -> ConsumableRing
        | AimReticles _ -> TargetAim
        | NoInput -> NoBattleMenu

    /// A ring menu's items as the ring lays them out, clockwise from the top, and whether each can be chosen.
    let private getRingItems menu (ally : Character) (battle : Battle) =
        let items =
            match menu with
            | RegularRing -> [("Attack", (0, true)); ("Tech", (1, true)); ("Consumable", (2, true)); ("Defend", (3, true))]
            | ConsumableRing ->
                battle.Inventory |> Inventory.getConsumables |> Seq.map (fun kvp -> (getCaseName kvp.Key, (getCaseTag kvp.Key, true))) |> List.ofSeq
            | TechRing ->
                [for tech in ally.Techs do
                    let affordable =
                        match Map.tryFind tech Data.Value.Techs with
                        | Some techData -> techData.TechCost <= ally.TechPoints && not (Map.containsKey Silence ally.Statuses)
                        | None -> false
                    let castable =
                        if tech.ConjureTech then
                            match ally.ConjureChargeOpt with
                            | Some conjureCharge -> conjureCharge >= Constants.Battle.ChargeMax
                            | None -> true
                        else true
                    (getCaseName tech, (getCaseTag tech, affordable && castable))]
            | NoBattleMenu | TargetAim | ResultChoice -> []
        items |> List.sortBy (fun (_, (tag, _)) -> tag) |> List.map (fun (name, (_, enabled)) -> (name, enabled)) |> Array.ofList

    /// The item a ring was left on, where it's been turned to one, else its first.
    let private getRingFocusIndex allyIndex menu (items : (string * bool) array) (battle : Battle) =
        match battle.BattleRings.TryFind (allyIndex, menu) with
        | Some ring -> items |> Array.tryFindIndex (fun (name, _) -> name = ring.RingFocus) |> Option.defaultValue 0
        | None -> 0

    /// The targets an aim can choose from in the order left steps through them - right to left across the
    /// battlefield, top to bottom down each column. Columns are by the corner a target's placed by, which lines up
    /// targets placed in the same column whatever their sizes.
    let private getInputTargets aimType (battle : Battle) =
        getTargets aimType battle |>
        Map.toArray |>
        Array.sortWith (fun (_, left : Character) (_, right : Character) ->
            let (leftCorner, rightCorner) = (left.Perimeter.Min, right.Perimeter.Min)
            if abs (leftCorner.X - rightCorner.X) >= Constants.Battle.TargetTieDistance then compare rightCorner.X leftCorner.X
            else compare right.Perimeter.Center.Y left.Perimeter.Center.Y) |>
        Array.map fst

    /// The ally whose input the cursor is in - one partway through choosing, else the one it was in while they can
    /// still choose, else the first that can.
    let private tryGetInputAlly (cursor : BattleCursor) (battle : Battle) =
        let allies = getCharactersHealthy battle |> Map.filter (fun index _ -> index.Ally)
        match allies |> Map.tryFindKey (fun _ ally -> match ally.CharacterInputState with TechMenu | ItemMenu | AimReticles _ -> true | _ -> false) with
        | Some allyIndex -> Some allyIndex
        | None ->
            let regular = allies |> Map.filter (fun _ ally -> ally.CharacterInputState = RegularMenu)
            match cursor.CursorAllyOpt with
            | Some allyIndex when regular.ContainsKey allyIndex -> Some allyIndex
            | _ -> regular |> Map.tryFindKey (fun _ _ -> true)

    /// Whether the battle's end offers retrying as well as quitting.
    let private isRetryable (battle : Battle) =
        not battle.HardcoreMode && match battle.BattleState with BattleResult (_, LoseBattle) -> true | _ -> false

    /// Move the cursor to the input the battle's in - back to what it was on when a menu opened over that one closes,
    /// otherwise each ring on the item it was left on, else its first, and the targets where aiming starts - or to the
    /// choice at the battle's end.
    let followInput (battle : Battle) (cursor : BattleCursor) =
        match battle.BattleState with
        | BattleRunning when battle.DialogOpt.IsNone ->
            match tryGetInputAlly cursor battle with
            | Some allyIndex ->
                let ally = (getAllies battle)[allyIndex]
                let menu = getAllyMenu ally
                if cursor.CursorAllyOpt <> Some allyIndex || cursor.CursorMenu <> menu then
                    let sameAlly = cursor.CursorAllyOpt = Some allyIndex
                    match cursor.CursorParents with
                    | (parent, index) :: parents when sameAlly && parent = menu ->
                        { cursor with CursorMenu = menu; CursorIndex = index; CursorParents = parents }
                    | _ ->
                        // the first in left's order, the top of the rightmost, allies and enemies alike
                        let index = if isRing menu then getRingFocusIndex allyIndex menu (getRingItems menu ally battle) battle else 0
                        let submenu =
                            match (cursor.CursorMenu, menu) with
                            | (RegularRing, (TechRing | ConsumableRing | TargetAim)) | ((TechRing | ConsumableRing), TargetAim) -> true
                            | (_, _) -> false
                        let parents = if sameAlly && submenu then (cursor.CursorMenu, cursor.CursorIndex) :: cursor.CursorParents else []
                        { cursor with CursorAllyOpt = Some allyIndex; CursorMenu = menu; CursorIndex = index; CursorParents = parents }
                else cursor
            | None -> cursor
        | _ ->
            match battle.DialogOpt with
            | Some dialog when Dialog.canAdvance id dialog ->
                let cursor =
                    if cursor.CursorMenu <> ResultChoice
                    then { cursor with CursorMenu = ResultChoice; CursorIndex = 0; CursorAllyOpt = None; CursorParents = [] }
                    else cursor
                { cursor with CursorIndex = if isRetryable battle then cursor.CursorIndex else 1 }
            | _ -> { cursor with CursorMenu = NoBattleMenu }

    /// The choice at the battle's end - retry or quit on a loss, otherwise just turning the page.
    let private updateInputResult (intent : Intent) (cursor : BattleCursor) (battle : Battle) world =
        if cursor.CursorMenu = ResultChoice then
            let index =
                match intent.Step with
                | Some (Leftward | Rightward) when isRetryable battle -> 1 - cursor.CursorIndex
                | _ -> cursor.CursorIndex
            let cursor = { cursor with CursorIndex = index }
            let signals =
                if intent.Confirm then
                    Selection.playAffirm world
                    [signal (if index = 0 then Retry else InteractDialog)]
                else []
            let pointed = if index = 0 then RetryPointed else DialogPointed
            (cursor, signals, Some pointed)
        else (cursor, [], None)

    /// Advance the cursor and act on what the player means this frame, returning the cursor, the signals for the
    /// battle, and what the pointer should point at.
    let updateInput (intent : Intent) (battle : Battle) (cursor : BattleCursor) world : BattleCursor * Signal list * BattlePointed option =
        let cursor = followInput battle cursor
        match battle.BattleState with
        | BattleRunning when battle.DialogOpt.IsNone ->
            match tryGetInputAlly cursor battle with
            | Some allyIndex ->
                let ally = (getAllies battle)[allyIndex]
                let menu = cursor.CursorMenu
                match ally.CharacterInputState with
                | RegularMenu | TechMenu | ItemMenu ->

                    // a turning ring menu
                    let items = getRingItems menu ally battle
                    let index = if items.Length = 0 then 0 else min cursor.CursorIndex (dec items.Length)
                    // right to the item clockwise of the top, so the ring turns counterclockwise to bring it up, left the
                    // other way, and down or up to the item at the bottom - of two nearest the bottom of an odd ring,
                    // down the one clockwise of it and up the one counterclockwise
                    let count = items.Length
                    let index =
                        match intent.Step with
                        | Some Rightward -> Selection.wrap 1 count index
                        | Some Leftward -> Selection.wrap -1 count index
                        | Some Downward -> Selection.wrap (count / 2) count index
                        | Some Upward -> Selection.wrap -(count / 2) count index
                        | None -> index
                    let cursor = { cursor with CursorIndex = index }

                    // switching between allies waiting on the regular menu, tab or start going to the next
                    let previous = intent.PageUp
                    let next = intent.PageDown || intent.Menu
                    let cursor =
                        if menu = RegularRing && (previous || next) then
                            let waiting = getCharactersHealthy battle |> Map.filter (fun i a -> i.Ally && a.CharacterInputState = RegularMenu) |> Map.toKeyArray
                            match Array.tryFindIndex ((=) allyIndex) waiting with
                            | Some i ->
                                // the next ally's menu picks up at the item its own ring was left on, else its first
                                let allyIndex' = waiting[Selection.wrap (if previous then -1 else 1) waiting.Length i]
                                if allyIndex' <> allyIndex then
                                    let index = getRingFocusIndex allyIndex' menu items battle
                                    { cursor with CursorAllyOpt = Some allyIndex'; CursorIndex = index; CursorParents = [] }
                                else cursor
                            | None -> cursor
                        else cursor
                    let signals =
                        if intent.Confirm && items.Length > 0 then
                            let (name, enabled) = items[index]
                            if enabled then
                                Selection.playAffirm world
                                match menu with
                                | RegularRing -> [signal (RegularItemSelect (allyIndex, name))]
                                | TechRing -> [signal (TechItemSelect (allyIndex, name))]
                                | _ -> [signal (ConsumableItemSelect (allyIndex, name))]
                            else Selection.playMistake world; []
                        elif intent.Cancel then
                            match menu with
                            | TechRing -> Selection.playAffirm world; [signal (TechItemCancel allyIndex)]
                            | ConsumableRing -> Selection.playAffirm world; [signal (ConsumableItemCancel allyIndex)]
                            | _ -> []
                        else []
                    let pointedOpt =
                        if items.Length > 0 && cursor.CursorAllyOpt = Some allyIndex
                        then Some (RingItemPointed (allyIndex, menu, fst items[index]))
                        else None
                    (cursor, signals, pointedOpt)

                | AimReticles (_, aimType) ->

                    // choosing a target
                    let targets = getInputTargets aimType battle
                    let index = if targets.Length = 0 then 0 else min cursor.CursorIndex (dec targets.Length)
                    let cursor =
                        match intent.Step with
                        | Some direction when targets.Length > 0 ->
                            // allies or enemies left through their order and right back, and down through rows top to
                            // bottom, each left to right, and up back, each wrapping round at the ends - rows by the
                            // corner a target's placed by, as columns are
                            let index =
                                match direction with
                                | Leftward -> Selection.wrap 1 targets.Length index
                                | Rightward -> Selection.wrap -1 targets.Length index
                                | Upward | Downward ->
                                    let corners =
                                        let characters = getCharacters battle
                                        targets |> Array.map (fun target -> characters[target].Perimeter.Min)
                                    let rows =
                                        [|0 .. dec corners.Length|] |>
                                        Array.sortWith (fun i j ->
                                            if abs (corners[i].Y - corners[j].Y) >= Constants.Battle.TargetTieDistance then compare corners[j].Y corners[i].Y
                                            else compare corners[i].X corners[j].X)
                                    let place = Array.findIndex ((=) index) rows
                                    let place = Selection.wrap (if direction = Downward then 1 else -1) rows.Length place
                                    rows[place]
                            { cursor with CursorIndex = index }
                        | _ -> { cursor with CursorIndex = index }
                    let index = cursor.CursorIndex
                    let signals =
                        if intent.Confirm && targets.Length > 0 then Selection.playAffirm world; [signal (ReticlesSelect (allyIndex, targets[index]))]
                        elif intent.Cancel then Selection.playAffirm world; [signal (ReticlesCancel allyIndex)]
                        else []
                    // the target itself, as its reticle hides
                    let pointedOpt = if targets.Length > 0 then Some (TargetPointed targets[index]) else None
                    (cursor, signals, pointedOpt)

                | NoInput -> (cursor, [], None)
            | None -> (cursor, [], None)
        | _ -> updateInputResult intent cursor battle world

    /// Turn the battle's ring menus. The one the cursor's in focuses the item the cursor's on - right turning it
    /// counterclockwise, left clockwise, down or up the way it last turned, and otherwise, as when it's shown again on
    /// coming back from a menu opened over it, being there at once. Then each turns a little further the short way
    /// round toward its focused item being at the top. Rings no longer shown are forgotten, starting over when shown.
    let updateRings (step : Direction option) (battle : Battle) =
        let allies = getAllies battle
        let shown (allyIndex, menu) =
            match allies.TryFind allyIndex with
            | Some ally -> getAllyMenu ally = menu
            | None -> false
        let tryGetFocusRotation (allyIndex, menu) focus =
            let items = getRingItems menu allies[allyIndex] battle
            match Array.tryFindIndex (fun (name, _) -> name = focus) items with
            | Some index -> Some (-(single index / single items.Length) * MathF.TWO_PI)
            | None -> None
        let rings = battle.BattleRings |> Map.filter (fun key _ -> shown key)
        let rings =
            let cursor = battle.BattleCursor
            match cursor.CursorAllyOpt with
            | Some allyIndex when isRing cursor.CursorMenu && shown (allyIndex, cursor.CursorMenu) ->
                let key = (allyIndex, cursor.CursorMenu)
                let items = getRingItems cursor.CursorMenu allies[allyIndex] battle
                if items.Length > 0 then
                    let focus = fst items[min cursor.CursorIndex (dec items.Length)]
                    match rings.TryFind key with
                    | Some ring when ring.RingFocus = focus -> rings
                    | ringOpt ->
                        let spin =
                            match (step, ringOpt) with
                            | (Some Rightward, _) -> -1.0f
                            | (Some Leftward, _) -> 1.0f
                            | (_, Some ring) -> ring.RingSpin
                            | (_, None) -> 1.0f
                        let rotation =
                            match (step, ringOpt) with
                            | (Some _, Some ring) -> ring.RingRotation
                            | (_, _) -> Option.defaultValue 0.0f (tryGetFocusRotation key focus)
                        Map.add key { RingFocus = focus; RingSpin = spin; RingRotation = rotation } rings
                else rings
            | _ -> rings
        let rings =
            rings |>
            Map.map (fun key ring ->
                match tryGetFocusRotation key ring.RingFocus with
                | Some target ->
                    let delta = target - ring.RingRotation
                    let delta = delta - MathF.Round (delta / MathF.TWO_PI) * MathF.TWO_PI
                    // a half turn's as short either way, so it goes the way the ring was turned
                    let delta =
                        if abs (abs delta - MathF.PI) < 0.01f
                        then (if ring.RingSpin < 0.0f then -MathF.PI else MathF.PI)
                        else delta
                    let rotation = if abs delta < 0.01f then target else ring.RingRotation + delta * Constants.Battle.RingMenuTurnRate
                    { ring with RingRotation = rotation }
                | None -> ring)
        setBattleRings rings battle

    /// How far an ally's ring menu is turned.
    let getRingRotation allyIndex menu (battle : Battle) =
        match battle.BattleRings.TryFind (allyIndex, menu) with
        | Some ring -> ring.RingRotation
        | None -> 0.0f

    (* High-Level Operations (signal-producing) *)

    let private updateAttack sourceIndex (targetIndexOpt : CharacterIndex option) localTime battle world =
        if getCharacterHealthy sourceIndex battle then
            match targetIndexOpt with
            | Some targetIndex ->
                if containsCharacter targetIndex battle then
                    match localTime with
                    | 0L ->
                        if getCharacterHealthy targetIndex battle then
                            let sourcePerimeter = getCharacterPerimeter sourceIndex battle
                            let targetPerimeter = getCharacterPerimeter targetIndex battle
                            let battle =
                                if sourcePerimeter.Bottom.X < targetPerimeter.Bottom.X then faceCharacter Rightward sourceIndex battle
                                elif sourcePerimeter.Bottom.X > targetPerimeter.Bottom.X then faceCharacter Leftward sourceIndex battle
                                else battle
                            let battle = animateCharacter AttackAnimation sourceIndex battle
                            just battle
                        else just (abortCharacterInteraction sourceIndex battle)
                    | 15L ->
                        let damage = evalAttack EffectType.Physical sourceIndex targetIndex battle
                        let battle = modifyCharacterHitPoints true false None -damage targetIndex battle
                        let battle = animateCharacter DamageAnimation targetIndex battle
                        let battle =
                            if getCharacterWounded targetIndex battle then
                                let battle = halveCharacterActionTime targetIndex battle
                                resetCharacterInput targetIndex battle
                            else battle
                        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.HitSound world
                        withSignal (DisplayHitPointsChange (targetIndex, -damage)) battle
                    | _ when localTime > 15L && getCharacterAnimationFinished targetIndex battle ->
                        if getCharacterHealthy targetIndex battle then
                            let battle = animationCharacterPoise sourceIndex battle
                            let battle = animationCharacterPoise targetIndex battle
                            let battle = finishCharacterInteraction sourceIndex battle
                            let battle = setCurrentCommandOpt None battle
                            let battle =
                                if shouldCharacterCounter targetIndex sourceIndex battle
                                then characterCounterAttack targetIndex sourceIndex battle
                                else battle
                            let consequences = evalAttackInteractions sourceIndex targetIndex battle
                            let battle = evalConsequences consequences battle
                            just battle
                        else
                            let woundCommand = CurrentCommand.make battle.BattleTime_ (ActionCommand.make Wound sourceIndex (Some targetIndex) None)
                            let battle = animationCharacterPoise sourceIndex battle
                            let battle = finishCharacterInteraction sourceIndex battle
                            let battle = setCurrentCommandOpt (Some woundCommand) battle
                            let consequences = evalAttackInteractions sourceIndex targetIndex battle
                            let battle = evalConsequences consequences battle
                            just battle
                    | _ -> just battle
                else just (abortCharacterInteraction sourceIndex battle)
            | None -> just (abortCharacterInteraction sourceIndex battle)
        else just (abortCharacterInteraction sourceIndex battle)

    let private updateDefend sourceIndex localTime battle =
        if getCharacterHealthy sourceIndex battle then
            match localTime with
            | 0L ->
                let battle =
                    battle |>
                    resetCharacterAction sourceIndex |>
                    resetCharacterInput sourceIndex |>
                    animateCharacter (PoiseAnimation Defending) sourceIndex |>
                    defendCharacter sourceIndex
                let battle = finishCharacterInteraction sourceIndex battle
                let battle = setCurrentCommandOpt None battle
                just battle
            | _ -> just battle
        else
            let battle = setCurrentCommandOpt None battle
            just battle

    let private updateConsume consumable sourceIndex (targetIndexOpt : CharacterIndex option) localTime battle world =
        if containsCharacterHealthy sourceIndex battle then
            match targetIndexOpt with
            | Some targetIndex ->
                if containsCharacter targetIndex battle then
                    match localTime with
                    | 0L ->
                        if getCharacterHealthy targetIndex battle || consumable = Revive then // TODO: pull from from ConsumableData.
                            let sourcePerimeter = getCharacterPerimeter sourceIndex battle
                            let targetPerimeter = getCharacterPerimeter targetIndex battle
                            let battle =
                                if sourcePerimeter.Bottom.X < targetPerimeter.Bottom.X then faceCharacter Rightward sourceIndex battle
                                elif sourcePerimeter.Bottom.X > targetPerimeter.Bottom.X then faceCharacter Leftward sourceIndex battle
                                else battle
                            let battle = animateCharacter CastAnimation sourceIndex battle
                            let battle = setInventory (Inventory.tryRemoveItem (Consumable consumable) battle.Inventory_ |> snd) battle
                            just battle
                        else just (abortCharacterInteraction sourceIndex battle)
                    | 30L ->
                        match Data.Value.Consumables.TryGetValue consumable with
                        | (true, consumableData) ->
                            if consumableData.Curative then
                                let healing0 = int consumableData.Scalar
                                let healing1 = if (getCharacterStatuses targetIndex battle).ContainsKey StatusType.Curse then 0 else healing0
                                let healing = max 0 healing1
                                let battle =
                                    if consumableData.Techative
                                    then modifyCharacterTechPoints healing targetIndex battle
                                    else modifyCharacterHitPoints true consumableData.Revive None healing targetIndex battle
                                let battle = applyCharacterStatuses consumableData.StatusesAdded consumableData.StatusesRemoved targetIndex battle
                                let battle = animateCharacter SpinAnimation targetIndex battle
                                let displayHitPointsChange = DisplayHitPointsChange (targetIndex, healing)
                                World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.HealSound world
                                withSignal displayHitPointsChange battle
                            else just battle // TODO: non-curative case
                        | (false, _) -> just battle
                    | _ when localTime > 30L && getCharacterAnimationFinished targetIndex battle ->
                        let battle = animationCharacterPoise sourceIndex battle
                        let battle = animationCharacterPoise targetIndex battle
                        let battle = finishCharacterInteraction sourceIndex battle
                        let battle = setCurrentCommandOpt None battle
                        let consequences = evalItemInteractions sourceIndex targetIndex battle
                        let battle = evalConsequences consequences battle
                        just battle
                    | _ -> just battle
                else just (abortCharacterInteraction sourceIndex battle)
            | None -> just (abortCharacterInteraction sourceIndex battle)
        else just (abortCharacterInteraction sourceIndex battle)

    let private updateMessage text lifeTime localTime battle =
        ignore<int64> localTime
        let dialog = Dialog.make DialogShort text false
        let battle = setMessageOpt (Some (battle.BattleTime_, lifeTime, dialog)) battle
        let battle = setCurrentCommandOpt None battle
        just battle

    let private updateTech techType sourceIndex (targetIndexOpt : CharacterIndex option) localTime battle =
        if containsCharacterHealthy sourceIndex battle then
            match targetIndexOpt with
            | Some targetIndex ->
                if containsCharacter targetIndex battle then
                    match (Map.tryFind techType Data.Value.Techs, Map.tryFind techType Data.Value.TechAnimations) with
                    | (Some techData, Some techAnimationData) ->
                        let affectingWounded = techData.TechType = Vita // TODO: pull from tech data.
                        if affectingWounded || getCharacterHealthy targetIndex battle then
                            let (sigs, battle) =
                                if localTime = techAnimationData.TechStart then
                                    let sourcePerimeter = getCharacterPerimeter sourceIndex battle
                                    let targetPerimeter = getCharacterPerimeter targetIndex battle
                                    let battle =
                                        if sourcePerimeter.Bottom.X < targetPerimeter.Bottom.X then faceCharacter Rightward sourceIndex battle
                                        elif sourcePerimeter.Bottom.X > targetPerimeter.Bottom.X then faceCharacter Leftward sourceIndex battle
                                        else battle
                                    let effectOpt =
                                        match techType with
                                        | Cyclone ->
                                            Left (DisplayHop (sourcePerimeter.Bottom, targetPerimeter.BottomOffset3))
                                        | DispelSlash ->
                                            // HACK: special cases since they're not considered touching since it would touch multiple enemies.
                                            // NOTE: we actually cannot combine these cases with the following case because F# incorrectly generates the code for the match condition.
                                            let hopDirection = Direction.ofVector3 (v3 (targetPerimeter.Bottom.X - sourcePerimeter.Bottom.X) 0.0f 0.0f)
                                            let hopStop = targetPerimeter.Bottom - Direction.toVector3 hopDirection * Constants.Battle.StrikingDistance
                                            Left (DisplayHop (sourcePerimeter.Bottom, hopStop))
                                        | _ when techType.TouchingTech ->
                                            let hopDirection = Direction.ofVector3 (v3 (targetPerimeter.Bottom.X - sourcePerimeter.Bottom.X) 0.0f 0.0f)
                                            let hopStop = targetPerimeter.Bottom - Direction.toVector3 hopDirection * Constants.Battle.StrikingDistance
                                            Left (DisplayHop (sourcePerimeter.Bottom, hopStop))
                                        | _ ->
                                            match getCharacterArchetypeType sourceIndex battle with
                                            | Cleric ->
                                                let playCharge = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ChargeHolySound)
                                                let displayCast = DisplayHolyCast (0L, sourceIndex)
                                                Right [signal playCharge; signal displayCast]
                                            | Wizard ->
                                                let playCharge = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ChargeDimensionSound)
                                                let displayCast = DisplayGenericCast (0L, sourceIndex)
                                                Right [playCharge; displayCast]
                                            | Conjuror ->
                                                let playCharge = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ChargeDimensionSound)
                                                let displayCast = DisplayDimensionalCast (0L, sourceIndex)
                                                Right [playCharge; displayCast]
                                            | _ ->
                                                let playCharge = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ChargeDimensionSound)
                                                let displayCast = DisplayGenericCast (0L, sourceIndex)
                                                Right [playCharge; displayCast]
                                    match effectOpt with
                                    | Left hopEffect ->
                                        let battle = animateCharacter (PoiseAnimation Poising) sourceIndex battle
                                        withSignal hopEffect battle
                                    | Right chargeEffects ->
                                        if affectingWounded || getCharacterHealthy targetIndex battle then
                                            let battle = animateCharacter (PoiseAnimation Charging) sourceIndex battle
                                            withSignals chargeEffects battle
                                        else just (abortCharacterInteraction sourceIndex battle)
                                elif localTime = techAnimationData.TechingStart then
                                    match techType with
                                    | Critical ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let critical = DisplayCritical (13L, targetIndex)
                                        let displayCut = DisplayCut (20L, true, targetIndex)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals [playHit; critical; displayCut] battle
                                    | Slash ->
                                        let playSlash = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.SlashSound)
                                        let playHit = ScheduleSound (60L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let perimeter = getCharacterPerimeter sourceIndex battle
                                        let slashSpike = DisplaySlashSpike (10L, perimeter.Bottom, targetIndex)
                                        let impactSplashes = evalTech sourceIndex targetIndex techType battle |> Triple.thd |> Map.toKeyList |> List.map (fun targetIndex -> DisplayImpactSplash (70L, targetIndex) |> signal)
                                        let battle = animateCharacter SlashAnimation sourceIndex battle
                                        withSignals (playSlash :: playHit :: slashSpike :: impactSplashes) battle
                                    | PowerCritical ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let powerCritical = DisplayPowerCritical (10L, targetIndex)
                                        let displayCut = DisplayCut (20L, true, targetIndex)
                                        let impactSplash = DisplayImpactSplash (34L, targetIndex)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals [playHit; powerCritical; displayCut; impactSplash] battle
                                    | Cyclone ->
                                        let radius = 64.0f
                                        let perimeter = getCharacterPerimeter sourceIndex battle
                                        let position = perimeter.Bottom
                                        let playHits =
                                            [ScheduleSound (20L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound) |> signal
                                             ScheduleSound (40L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                             ScheduleSound (60L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                             ScheduleSound (80L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)]
                                        let sigs =
                                            signal (DisplayCircle (position, radius)) ::
                                            signal (DisplayCycloneBlur (0L, sourceIndex, radius)) ::
                                            playHits
                                        let battle = animateCharacter WhirlAnimation sourceIndex battle
                                        withSignals sigs battle
                                    | CriticalSlash ->
                                        let playSlash = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.TwisterSound)
                                        let playHit = ScheduleSound (60L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let perimeter = getCharacterPerimeter sourceIndex battle
                                        let slashTwister = DisplaySlashTwister (10L, perimeter.Bottom, targetIndex)
                                        let impactSplashes = evalTech sourceIndex targetIndex techType battle |> Triple.thd |> Map.toKeyList |> List.map (fun targetIndex -> DisplayImpactSplash (70L, targetIndex) |> signal)
                                        let battle = animateCharacter SlashAnimation sourceIndex battle
                                        withSignals (playSlash :: playHit :: slashTwister :: impactSplashes) battle
                                    | PoisonCut ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let displayCut = DisplayCut (20L, false, targetIndex)
                                        let poisonCut = DisplayPoisonCut (25L, targetIndex)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals [playHit; displayCut; poisonCut] battle
                                    | PowerCut ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let displayCut = DisplayCut (20L, false, targetIndex)
                                        let powerCut = DisplayPowerCut (20L, targetIndex)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals [playHit; displayCut; powerCut] battle
                                    | DispelSlash ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let playDispelSlash = ScheduleSound (20L, Constants.Audio.SoundVolumeDefault, Assets.Battle.DispelSlashSound)
                                        let displayCut = DisplayCut (20L, false, targetIndex)
                                        let dispelCuts = evalTech sourceIndex targetIndex techType battle |> Triple.thd |> Map.toKeyList |> List.map (fun targetIndex -> DisplayDispelCut (10L, targetIndex) |> signal)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals (playHit :: playDispelSlash :: displayCut :: dispelCuts) battle
                                    | DoubleCut ->
                                        let playHit = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let playHit2 = ScheduleSound (20L, Constants.Audio.SoundVolumeDefault, Assets.Battle.HitSound)
                                        let displayCut = DisplayCut (20L, false, targetIndex)
                                        let doubleCut = DisplayDoubleCut (20L, targetIndex)
                                        let battle = animateCharacter AttackAnimation sourceIndex battle
                                        withSignals [playHit; playHit2; displayCut; doubleCut] battle
                                    | Fire ->
                                        let playFire = ScheduleSound (60L, Constants.Audio.SoundVolumeDefault, Assets.Battle.FireSound)
                                        let displayFire = DisplayFire (0L, sourceIndex, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playFire; displayFire] battle
                                    | TechType.Flame ->
                                        let playFlame = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.FlameSound)
                                        let displayFlame = DisplayFlame (0L, sourceIndex, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playFlame; displayFlame] battle
                                    | Ice ->
                                        let playIce = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.IceSound)
                                        let displayIce = DisplayIce (20L, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playIce; displayIce] battle
                                    | Snowball ->
                                        let playSnowball = ScheduleSound (20L, Constants.Audio.SoundVolumeDefault, Assets.Battle.SnowballSound)
                                        let displaySnowball = DisplaySnowball (0L, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playSnowball; displaySnowball] battle
                                    | Cure ->
                                        let playCure = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.CureSound)
                                        let displayCures = evalTech sourceIndex targetIndex techType battle |> Triple.thd |> Map.toKeyList |> List.map (fun targetIndex -> DisplayCure (0L, targetIndex) |> signal)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals (signal playCure :: displayCures) battle
                                    | Empower ->
                                        let playBuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.BuffSound)
                                        let displayBuff = DisplayBuff (0L, Power (true, true), targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playBuff; displayBuff] battle
                                    | Aura ->
                                        let playCure = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.CureSound)
                                        let displayCures = evalTech sourceIndex targetIndex techType battle |> Triple.thd |> Map.toKeyList |> List.map (fun targetIndex -> DisplayCure (0L, targetIndex) |> signal)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals (signal playCure :: displayCures) battle
                                    | Enlighten ->
                                        let playBuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.BuffSound)
                                        let displayBuff = DisplayBuff (0L, Magic (true, true), targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playBuff; displayBuff] battle
                                    | Protect ->
                                        let playBuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.BuffSound)
                                        let displayBuff = DisplayBuff (0L, Shield (true, true), targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playBuff; displayBuff] battle
                                    | Vita | Purify -> // HACK: just using purify effect for vita since it's unused in demo.
                                        let displayPurify = DisplayPurify (0L, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignal displayPurify battle
                                    | Muddle ->
                                        let playDebuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.DebuffSound)
                                        let displayDebuff = DisplayDebuff (0L, Magic (false, false), targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playDebuff; displayDebuff] battle
                                    | Weaken ->
                                        let playDebuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.DebuffSound)
                                        let displayDebuff = DisplayDebuff (0L, Power (false, false), targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playDebuff; displayDebuff] battle
                                    | Slow ->
                                        let playDebuff = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.DebuffSound)
                                        let displayDebuff = DisplayDebuff (0L, Time false, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playDebuff; displayDebuff] battle
                                    | Bolt ->
                                        let playSound = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ExplosionSound)
                                        let displayBolt = DisplayBolt (0L, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playSound; displayBolt] battle
                                    | ConjureRamuh ->
                                        let playThunders =
                                            [ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ThunderSound) |> signal
                                             ScheduleSound (15L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ExplosionSound)
                                             ScheduleSound (30L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ExplosionSound)
                                             ScheduleSound (45L, Constants.Audio.SoundVolumeDefault, Assets.Battle.ExplosionSound)]
                                        let displayScatterBolts =
                                            [for i in 0L .. 15L .. 45L do
                                                for j in 0L .. dec 2L do DisplayScatterBolt (i + j * 3L) |> signal]
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals (playThunders @ displayScatterBolts) battle
                                    | Inferno ->
                                        let playInferno = ScheduleSound (10L, Constants.Audio.SoundVolumeDefault, Assets.Battle.InfernoSound)
                                        let displayInferno = DisplayInferno 0L
                                        let displayRedFade = DisplayFade (0L, 20L, 40L, 20L, Color (1.0f, 0.0f, 0.0f, 0.3f))
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playInferno; displayRedFade; displayInferno] battle
                                    | Silk ->
                                        let playSilk = ScheduleSound (0L, Constants.Audio.SoundVolumeDefault, Assets.Battle.SilkSound)
                                        let displaySilk = DisplaySilk (0L, targetIndex)
                                        let battle = animateCharacter Cast2Animation sourceIndex battle
                                        withSignals [playSilk; displaySilk] battle
                                elif localTime = techAnimationData.AffectingStart then
                                    let (_, spawnOpt, results) = evalTech sourceIndex targetIndex techType battle
                                    let (battle, sigs) =
                                        Map.fold (fun (battle, sigs) characterIndex (critical, cancelled, _, hitPointsChange, _, _) ->
                                            if hitPointsChange < 0 && getCharacterHealthy characterIndex battle then
                                                let battle = animateCharacter DamageAnimation characterIndex battle
                                                let sigs =
                                                    if cancelled then signal (DisplayCancelMessage characterIndex) :: sigs
                                                    elif critical then signal (DisplayCriticalMessage characterIndex) :: sigs
                                                    else sigs
                                                (battle, sigs)
                                            else (battle, sigs))
                                            (battle, [])
                                            results
                                    let battle =
                                        match spawnOpt with
                                        | Some spawn -> spawnEnemies spawn battle
                                        | _ -> battle
                                    withSignals sigs battle
                                elif localTime = techAnimationData.TechingStop then
                                    let sourcePerimeterOriginal = getCharacterPerimeterOriginal sourceIndex battle
                                    let targetPerimeter = getCharacterPerimeter targetIndex battle
                                    let hopOpt =
                                        match techType with
                                        | Cyclone ->
                                            Some (targetPerimeter.BottomOffset3, sourcePerimeterOriginal.Bottom)
                                        | DispelSlash ->
                                            // HACK: special cases since they're not considered touching since it would touch multiple enemies.
                                            // NOTE: we actually cannot combine these cases with the following case because F# incorrectly generates the code for the match condition.
                                            let hopDirection = Direction.ofVector3 (v3 (targetPerimeter.Bottom.X - sourcePerimeterOriginal.Bottom.X) 0.0f 0.0f)
                                            let hopStart = targetPerimeter.Bottom - Direction.toVector3 hopDirection * Constants.Battle.StrikingDistance
                                            Some (hopStart, sourcePerimeterOriginal.Bottom)
                                        | _ when techType.TouchingTech ->
                                            let hopDirection = Direction.ofVector3 (v3 (targetPerimeter.Bottom.X - sourcePerimeterOriginal.Bottom.X) 0.0f 0.0f)
                                            let hopStart = targetPerimeter.Bottom - Direction.toVector3 hopDirection * Constants.Battle.StrikingDistance
                                            Some (hopStart, sourcePerimeterOriginal.Bottom)
                                        | _ -> None
                                    match hopOpt with
                                    | Some (hopStart, hopStop) -> withSignal (DisplayHop (hopStart, hopStop)) battle
                                    | None -> just battle
                                elif localTime > techAnimationData.TechStop then
                                    let battle = if techData.SpawnOpt.IsSome then finalizeMaterializations battle else battle
                                    let (techCost, _, results) = evalTech sourceIndex targetIndex techType battle
                                    let source = getCharacter sourceIndex battle
                                    let (battle, sigs) =
                                        Map.fold (fun (battle, sigs) characterIndex (_, cancelled, affectsWounded, hitPointsChange, added, removed) ->
                                            let cancelDataOpt = if cancelled then Some (source.PerimeterOriginal.Bottom, sourceIndex) else None
                                            let battle = modifyCharacterHitPoints true affectsWounded cancelDataOpt hitPointsChange characterIndex battle
                                            let vulnerabilities = getCharacterVulnerabilities characterIndex battle
                                            let randomizer = if sourceIndex.Ally then StatusType.randomizeStrong vulnerabilities else StatusType.randomizeWeak vulnerabilities
                                            let added = added |> Set.toSeq |> Seq.filter randomizer |> Set.ofSeq
                                            let battle = applyCharacterStatuses added removed characterIndex battle
                                            let wounded = getCharacterWounded characterIndex battle
                                            let battle =
                                                if wounded then
                                                    let battle = halveCharacterActionTime characterIndex battle
                                                    resetCharacterInput characterIndex battle
                                                else battle
                                            let sigs =
                                                if hitPointsChange < 0 || techData.Curative then
                                                    let displayHpc = DisplayHitPointsChange (characterIndex, hitPointsChange) |> signal
                                                    displayHpc :: sigs
                                                else sigs
                                            let (battle, sigs) =
                                                if wounded then
                                                    let woundCommand = ActionCommand.make Wound sourceIndex (Some characterIndex) None
                                                    let battle = prependActionCommand woundCommand battle
                                                    (battle, sigs)
                                                else
                                                    let battle = animationCharacterPoise characterIndex battle
                                                    (battle, sigs)
                                            (battle, sigs))
                                            (battle, [])
                                            results
                                    let battle = modifyCharacterTechPoints -techCost sourceIndex battle
                                    let battle = animationCharacterPoise sourceIndex battle
                                    let battle =
                                        match source.TechChargeOpt with
                                        | Some (_, _, chargeTechType) when techType = chargeTechType -> resetCharacterTechCharge sourceIndex battle
                                        | Some _ | None -> battle
                                    let battle =
                                        if techType.ConjureTech
                                        then resetCharacterConjureCharge sourceIndex battle
                                        else battle
                                    let battle = finishCharacterInteraction sourceIndex battle
                                    let battle = setCurrentCommandOpt None battle
                                    let battle =
                                        if shouldCharacterCounter targetIndex sourceIndex battle
                                        then characterCounterAttack targetIndex sourceIndex battle
                                        else battle
                                    let consequences = evalTechInteractions sourceIndex targetIndex techType results battle
                                    let battle = evalConsequences consequences battle
                                    withSignals sigs battle
                                else just battle
                            withSignals sigs battle
                        else just (abortCharacterInteraction sourceIndex battle)
                    | (_, _) -> just (abortCharacterInteraction sourceIndex battle)
                else just (abortCharacterInteraction sourceIndex battle)
            | None -> just (abortCharacterInteraction sourceIndex battle)
        else just (abortCharacterInteraction sourceIndex battle)

    let private updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt consequence messageOpt localTime battle =
        let messageTime = 45L
        match messageOpt with
        | Some message ->
            if localTime = 0L then
                let dialog = Dialog.make DialogShort message false
                let battle = setMessageOpt (Some (battle.BattleTime_, dec messageTime, dialog)) battle
                (false, battle)
            else
                let actionCommand = { Action = Consequence consequence; SourceIndex = sourceIndex; TargetIndexOpt = targetIndexOpt; ObserverIndexOpt = observerIndexOpt }
                let currentCommand = { StartTime = battle.BattleTime_; ActionCommand = actionCommand }
                let battle = setCurrentCommandOpt (Some currentCommand) battle
                (false, battle)
        | None -> (true, battle)

    let private updateConsequence sourceIndex targetIndexOpt observerIndexOpt consequence localTime battle =
        match (targetIndexOpt, observerIndexOpt) with
        | (Some targetIndex, Some observerIndex) ->
            match consequence with
            | Charge (chargeAmount, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (Charge (chargeAmount, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = chargeCharacter chargeAmount observerIndex battle
                        let battle =
                            match getCharacterBy (fun c -> c.TechChargeOpt) observerIndex battle with
                            | Some (_, chargeAmount, techType) when chargeAmount >= Constants.Battle.ChargeMax ->
                                let battle = setCharacterAutoTechOpt (Some techType) observerIndex battle
                                let battle = retargetCharacter observerIndex sourceIndex battle // TODO: make this target self if healing tech.
                                battle
                            | Some _ | None -> battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | AddVulnerability (vulnerabilityType, vulnerabilityRank, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (AddVulnerability (vulnerabilityType, vulnerabilityRank, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = applyCharacterVulnerabilities (Map.singleton vulnerabilityType vulnerabilityRank) Set.empty observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | RemoveVulnerability (vulnerabilityType, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (RemoveVulnerability (vulnerabilityType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = applyCharacterVulnerabilities Map.empty (Set.singleton vulnerabilityType) observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | AddStatus (statusType, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (AddStatus (statusType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = applyCharacterStatuses (Set.singleton statusType) Set.empty observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | RemoveStatus (statusType, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (RemoveStatus (statusType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = applyCharacterStatuses Set.empty (Set.singleton statusType) observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | CounterAttack messageOpt ->
                if containsCharacterHealthy sourceIndex battle && containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (CounterAttack None) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = prependActionCommand (ActionCommand.make Attack observerIndex (Some sourceIndex) None) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | CounterTech (techType, messageOpt) ->
                if containsCharacterHealthy sourceIndex battle && containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) && not ((getCharacter observerIndex battle).Statuses.ContainsKey Silence) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (CounterTech (techType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = prependActionCommand (ActionCommand.make (Tech techType) observerIndex (Some sourceIndex) None) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | CounterConsumable (consumableType, messageOpt) ->
                if containsCharacterHealthy sourceIndex battle && containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (CounterConsumable (consumableType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = prependActionCommand (ActionCommand.make (Consume consumableType) observerIndex (Some sourceIndex) None) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | AssistTech (techType, messageOpt) ->
                if containsCharacterHealthy targetIndex battle && containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (AssistTech (techType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = prependActionCommand (ActionCommand.make (Tech techType) observerIndex (Some targetIndex) None) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | AssistConsumable (consumableType, messageOpt) ->
                if containsCharacterHealthy targetIndex battle && containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (AssistConsumable (consumableType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = prependActionCommand (ActionCommand.make (Consume consumableType) observerIndex (Some targetIndex) None) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | PilferGold (gold, messageOpt) ->
                if containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (PilferGold (gold, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = setInventory (Inventory.removeGold gold battle.Inventory_) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | PilferConsumable (consumableType, messageOpt) ->
                if containsCharacterHealthy observerIndex battle && not ((getCharacter observerIndex battle).Statuses.ContainsKey StatusType.Sleep) then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (PilferConsumable (consumableType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = setInventory (Inventory.tryRemoveItem (Consumable consumableType) battle.Inventory_ |> snd) battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | RetargetToSource messageOpt ->
                if containsCharacterHealthy sourceIndex battle && containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (RetargetToSource None) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = retargetCharacter observerIndex sourceIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | RetargetFriendliesToSource messageOpt ->
                if containsCharacterHealthy sourceIndex battle && containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (RetargetFriendliesToSource None) messageOpt localTime battle with
                    | (true, battle) ->
                        let friendlies = getFriendlies observerIndex.Ally battle
                        let battle = Map.fold (fun battle friendlyIndex _ -> retargetCharacter friendlyIndex sourceIndex battle) battle friendlies
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | ChangeAction (techTypeOpt, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (ChangeAction (techTypeOpt, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = setCharacterAutoTechOpt techTypeOpt observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | ChangeFriendlyActions (techTypeOpt, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (ChangeFriendlyActions (techTypeOpt, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let friendlies = getFriendlies observerIndex.Ally battle
                        let battle = Map.fold (fun battle friendlyIndex _ -> setCharacterAutoTechOpt techTypeOpt friendlyIndex battle) battle friendlies
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | Duplicate messageOpt ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (Duplicate None) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle =
                            match (getCharacter observerIndex battle).CharacterType with
                            | Enemy enemyType -> spawnEnemies [{ EnemyType = enemyType; SpawnEffectType = Materialize; ActionTimeAdvanced = false; PositionOpt = None; EnemyIndexOpt = None }] battle
                            | Ally _ -> battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | AddBattleInteraction (interaction, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (AddBattleInteraction (interaction, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = addCharacterInteraction interaction observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | ClearBattleInteractions messageOpt ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (ClearBattleInteractions None) messageOpt localTime battle with
                    | (true, battle) ->
                        let battle = clearCharacterInteractions observerIndex battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | Replace (enemyType, messageOpt) ->
                if containsCharacterHealthy observerIndex battle then
                    match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (Replace (enemyType, None)) messageOpt localTime battle with
                    | (true, battle) ->
                        if localTime = 1L then // HACK: for some reason we can't get this on frame 0...
                            let battle = animateCharacter ReadyAnimation observerIndex battle
                            let battle = dematerializeCharacter observerIndex battle
                            just battle
                        elif localTime = Constants.Battle.CharacterDematerializeDuration then
                            let spawnPosition = (getCharacterPerimeter observerIndex battle).BottomLeft
                            let spawnType = { EnemyType = enemyType; SpawnEffectType = Materialize; ActionTimeAdvanced = false; PositionOpt = Some spawnPosition; EnemyIndexOpt = Some observerIndex.Subindex }
                            let battle = removeCharacter observerIndex battle
                            let battle = spawnEnemy spawnType battle
                            let battle = animateCharacter WalkAnimation observerIndex battle
                            let battle = faceCharacter Downward observerIndex battle
                            just battle
                        elif localTime = Constants.Battle.CharacterDematerializeDuration + Constants.Battle.CharacterMaterializeDuration then
                            let battle = animateCharacter (PoiseAnimation Poising) observerIndex battle
                            let battle = setCurrentCommandOpt None battle
                            just battle
                        else just battle
                    | (false, battle) -> just battle
                else just (setCurrentCommandOpt None battle)
            | Spawn (spawnTypes, messageOpt) ->
                match updateConsequenceMessageOpt sourceIndex targetIndexOpt observerIndexOpt (Spawn (spawnTypes, None)) messageOpt localTime battle with
                | (true, battle) ->
                    if localTime = 1L then // HACK: for some reason we can't get this on frame 0...
                        let battle = spawnEnemies spawnTypes battle
                        just battle
                    elif localTime = Constants.Battle.CharacterMaterializeDuration then
                        let battle = finalizeMaterializations battle
                        let battle = setCurrentCommandOpt None battle
                        just battle
                    else just battle
                | (false, battle) -> just battle
            | Message (text, lifeTime) ->
                let battle =
                    if containsCharacterHealthy observerIndex battle then 
                        let lifeTime = if lifeTime <= 0L then 60L else lifeTime
                        let dialog = Dialog.make DialogShort text false
                        setMessageOpt (Some (battle.BattleTime_, lifeTime, dialog)) battle
                    else battle
                let battle = setCurrentCommandOpt None battle
                just battle
        | (_, _) -> battle |> setCurrentCommandOpt None |> just

    let rec private updateWound targetIndexOpt battle world =
        match targetIndexOpt with
        | Some targetIndex ->
            let character = getCharacter targetIndex battle
            let (sigs, battle) =
                if character.Ally then
                    let battle =
                        match character.CharacterAnimationType with
                        | DamageAnimation ->
                            if Character.getAnimationFinished battle.BattleTime_ character then
                                let battle = animateCharacterWound targetIndex battle
                                let battle = setCurrentCommandOpt None battle
                                battle
                            else battle
                        | PoiseAnimation _ -> // allies don't have a wound animation state but rather return to poise state
                            let battle = animateCharacterWound targetIndex battle
                            let battle = setCurrentCommandOpt None battle
                            battle
                        | _ -> failwithumf ()
                    let battle =
                        foldEnemies (fun battle _ enemy ->
                            match enemy.AutoBattleOpt with
                            | Some autoBattle when autoBattle.AutoTarget = targetIndex ->
                                match Gen.randomChoiceOpt (Map.toList (Map.remove targetIndex (getAlliesHealthy battle))) with
                                | Some (allyIndex, _) -> retargetCharacter enemy.CharacterIndex allyIndex battle
                                | None -> battle
                            | Some _ | None -> battle)
                            battle
                    just battle
                else
                    match character.CharacterAnimationType with
                    | DamageAnimation ->
                        if Character.getAnimationFinished battle.BattleTime_ character then
                            let battle = animateCharacterWound targetIndex battle
                            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.BeastDeathSound world
                            just battle
                        else just battle
                    | WoundAnimation ->
                        if Character.getAnimationFinished battle.BattleTime_ character then
                            let battle = if targetIndex.Enemy then removeCharacter targetIndex battle else battle
                            let battle = setCurrentCommandOpt None battle
                            just battle
                        else just battle
                    | _ -> failwithumf ()
            let (sigs, battle) =
                match battle.CurrentCommandOpt_ with
                | None ->
                    let allies = battle |> getAllies |> Map.toValueList
                    let enemies = battle |> getEnemies |> Map.toValueList
                    if List.forall (fun (ally : Character) -> ally.CharacterAnimationType = WoundAnimation) allies then
                        // lost battle
                        let battle = animateCharactersCelebrate false battle
                        let battle = setBattleState (BattleResult (battle.BattleTime_, LoseBattle)) battle
                        let (sigs2, battle) = update battle world
                        (sigs @ sigs2, battle)
                    elif List.isEmpty enemies then
                        // won battle
                        let battle = animateCharactersCelebrate true battle
                        let battle = setBattleState (BattleResult (battle.BattleTime_, WinBattle)) battle
                        let (sigs2, battle) = update battle world
                        (sigs @ sigs2, battle)
                    else (sigs, battle)
                | Some _ -> (sigs, battle)
            withSignals sigs battle
        | None -> just battle

    and private updateWoundsInflicted battle world =
        match battle.BattleState_ with
        | BattleRunning when battle.MessageOpt_.IsNone ->
            match battle.CurrentCommandOpt_ with
            | Some currentCommand when currentCommand.ActionCommand.Action.IsWound ->
                let (signals, battle) = updateWound currentCommand.ActionCommand.TargetIndexOpt battle world
                if battle.CurrentCommandOpt_.IsNone then
                    let (signals2, battle) = updateWoundsInflicted battle world
                    (signals @ signals2, battle)
                else (signals, battle)
            | Some _ -> just battle
            | None ->
                match battle.ActionCommands_ with
                | FQueue.Cons (nextCommand, futureCommands) when nextCommand.Action.IsWound ->
                    let battle = setActionCommands futureCommands battle
                    let battle = setCurrentCommandOpt (Some (CurrentCommand.make battle.BattleTime_ nextCommand)) battle
                    updateWoundsInflicted battle world
                | _ -> just battle
        | _ -> just battle

    and private updateReadying startTime battle world =
        let localTime = battle.BattleTime_ - startTime
        if localTime = 0L then
            let battle = animateEnemiesPoised battle
            match battle.BattleSongOpt_ with
            | Some battleSong ->
                World.playSong 0L (GameTime.ofSeconds Constants.Audio.FadeOutTimeSecondsDefault) 0L None 0.5f battleSong world
                just battle
            | None -> just battle
        elif localTime = 36L then
            let battle = animateAlliesReady battle
            just battle
        elif localTime = 66L then
            World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.UnsheatheSound world
            just battle
        elif localTime = 114L then
            let battle = setBattleState BattleRunning battle
            let battle = animateAlliesPoised battle
            let battle = populateAlliesConjureCharges battle
            let battle = autoBattleEnemies battle
            just battle
        else just battle

    and private updateCurrentCommand currentCommand battle world =
        let localTime = battle.BattleTime_ - currentCommand.StartTime
        let sourceIndex = currentCommand.ActionCommand.SourceIndex
        let targetIndexOpt = currentCommand.ActionCommand.TargetIndexOpt
        let observerIndexOpt = currentCommand.ActionCommand.ObserverIndexOpt
        let (signals, battle) =
            match currentCommand.ActionCommand.Action with
            | Attack -> updateAttack sourceIndex targetIndexOpt localTime battle world
            | Defend -> updateDefend sourceIndex localTime battle
            | Tech techType -> updateTech techType sourceIndex targetIndexOpt localTime battle
            | Consume consumable -> updateConsume consumable sourceIndex targetIndexOpt localTime battle world
            | Consequence consequence -> updateConsequence sourceIndex targetIndexOpt observerIndexOpt consequence localTime battle
            | ActionType.Message (text, lifeTime) -> updateMessage text lifeTime localTime battle
            | Wound -> updateWound targetIndexOpt battle world
        if not currentCommand.ActionCommand.Action.IsWound then
            let (signals2, battle) = updateWoundsInflicted battle world
            (signals @ signals2, battle)
        else (signals, battle)

    and private updateNextCommand nextCommand futureCommands battle =
        let command = CurrentCommand.make battle.BattleTime_ nextCommand
        let sourceIndex = command.ActionCommand.SourceIndex
        let targetIndexOpt = command.ActionCommand.TargetIndexOpt
        let observerIndexOpt = command.ActionCommand.ObserverIndexOpt
        match tryGetCharacter sourceIndex battle with
        | Some source ->
            let battle =
                match command.ActionCommand.Action with
                | Attack | Defend ->
                    if source.Healthy && not (Map.containsKey StatusType.Sleep source.Statuses) then
                        let targetIndexOpt = evalRetarget false targetIndexOpt battle
                        let command = { command with ActionCommand = { command.ActionCommand with TargetIndexOpt = targetIndexOpt }}
                        setCurrentCommandOpt (Some command) battle
                    else battle
                | Consume consumableType ->
                    match Data.Value.Consumables.TryGetValue consumableType with
                    | (true, consumable) ->
                        if source.Healthy && not (Map.containsKey StatusType.Sleep source.Statuses) then
                            let targetIndexOpt = evalRetarget consumable.Revive targetIndexOpt battle
                            let command = { command with ActionCommand = { command.ActionCommand with TargetIndexOpt = targetIndexOpt }}
                            setCurrentCommandOpt (Some command) battle
                        else battle
                    | (false, _) -> battle
                | Tech techType ->
                    match Data.Value.Techs.TryGetValue techType with
                    | (true, _) ->
                        if  source.Healthy &&
                            not (Map.containsKey StatusType.Sleep source.Statuses) &&
                            (not (Map.containsKey Silence source.Statuses) || // NOTE: silence only blocks non-enemy, non-charge techs.
                             source.Enemy && match source.TechChargeOpt with Some (_, chargeAmount, _) -> chargeAmount >= Constants.Battle.ChargeMax | _ -> false) then
                            let affectingWounded = techType = Vita // TODO: pull from tech data.
                            let targetIndexOpt = evalRetarget affectingWounded targetIndexOpt battle
                            let command = { command with ActionCommand = { command.ActionCommand with TargetIndexOpt = targetIndexOpt }}
                            setCurrentCommandOpt (Some command) battle
                        else battle
                    | (false, _) -> battle
                | Consequence consequence ->
                    match observerIndexOpt with
                    | Some observerIndex ->
                        let observerOpt = tryGetCharacter observerIndex battle
                        match (consequence, observerOpt) with
                        | (Spawn _, _) ->
                            let command = { command with ActionCommand = { command.ActionCommand with TargetIndexOpt = targetIndexOpt }}
                            setCurrentCommandOpt (Some command) battle
                        | (_, Some observer) when observer.Healthy ->
                            let command = { command with ActionCommand = { command.ActionCommand with TargetIndexOpt = targetIndexOpt }}
                            setCurrentCommandOpt (Some command) battle
                        | (_, _) -> battle
                    | None -> battle
                | ActionType.Message (_, _) ->
                    setCurrentCommandOpt (Some command) battle
                | Wound ->
                    setCurrentCommandOpt (Some command) battle
            let battle = setActionCommands futureCommands battle
            update battle
        | None -> update battle // command invalidated; discard

    and private updateNoNextCommand battle world=
        let battle =
            Map.fold (fun battle allyIndex (ally : Character) ->
                if  ally.Healthy &&
                    ally.ActionTime >= Constants.Battle.ActionTime &&
                    ally.CharacterInputState = NoInput then
                    let battle = setCharacterInputState RegularMenu allyIndex battle
                    World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.ReadySound world
                    battle
                else battle)
                battle (getAllies battle)
        let battle =
            Map.fold (fun battle enemyIndex (enemy : Character) ->
                if  enemy.ActionTime >= Constants.Battle.ActionTime &&
                    not (getCharacterAppendedActionCommand enemyIndex battle) then
                    let battle =
                        match enemy.AutoBattleOpt with
                        | Some autoBattle when not enemy.ActionStunned ->
                            let actionCommand =
                                match autoBattle.AutoTechOpt with
                                | Some tech -> ActionCommand.make (Tech tech) enemyIndex (Some autoBattle.AutoTarget) None
                                | None -> ActionCommand.make Attack enemyIndex (Some autoBattle.AutoTarget) None
                            appendActionCommand actionCommand battle
                        | Some _ | None -> battle
                    let battle = resetCharacterAction enemyIndex battle
                    let battle = resetCharacterInput enemyIndex battle
                    battle
                else battle)
                battle
                (getEnemies battle)
        let battle =
            mapCharacters (fun character ->
                let actionTimeDelta =
                    if character.Ally || battle.BattleSpeed_ = WaitSpeed
                    then Constants.Battle.AllyActionTimeDelta
                    else Constants.Battle.EnemyActionTimeDelta
                let actionTimeDelta =
                    match Map.tryFindKey (function Time _ -> constant true | _ -> constant false) character.Statuses with
                    | Some (Time false) ->
                        let slowScalar =
                            if character.Ally then Constants.Battle.ActionTimeSlowScalar
                            elif character.Boss then Constants.Battle.ActionTimeSlowerScalar
                            else Constants.Battle.ActionTimeSlowestScalar
                        actionTimeDelta * slowScalar
                    | Some (Time true) -> actionTimeDelta * Constants.Battle.ActionTimeHasteScalar
                    | Some _ | None -> actionTimeDelta
                let actionTimeDelta =
                    let anyAlliesInputting = getAlliesHealthy battle |> Map.toValueList |> List.exists (fun ally -> ally.CharacterInputState <> CharacterInputState.NoInput)
                    if anyAlliesInputting then
                        match battle.BattleSpeed_ with
                        | WaitSpeed -> 0.0f
                        | PacedSpeed -> actionTimeDelta * Constants.Battle.PacedSpeedScalar
                        | SwiftSpeed -> actionTimeDelta * Constants.Battle.SwiftSpeedScalar
                    else actionTimeDelta * 1.0f
                let poisoning =
                    let actionTime = character.ActionTime + actionTimeDelta
                    Map.containsKey Poison character.Statuses &&
                    character.ActionTime % 500.0f < 250.0f &&
                    actionTime % 500.0f >= 250.0f
                let character =
                    if character.Healthy && not (Map.containsKey StatusType.Sleep character.Statuses)
                    then Character.setActionTime (character.ActionTime + actionTimeDelta) character
                    else character
                let character =
                    if character.Healthy
                    then Character.burndownStatuses actionTimeDelta character
                    else character
                let character =
                    if character.Healthy && poisoning then
                        let poisonDrainRate =
                            if character.Ally then Constants.Battle.PoisonDrainRateMedium
                            elif character.Boss then Constants.Battle.PoisonDrainRateSlow
                            else Constants.Battle.PoisonDrainRateFast
                        let damage = single character.HitPointsMax * poisonDrainRate |> max 1.0f |> int
                        Character.modifyHitPoints false None (max 1 (character.HitPoints - damage)) character
                    else character
                let character =
                    if character.Healthy && Character.readyForAutoBattle character then
                        let jinnInParty = getJinnInParty battle
                        let alliesHealthy = getAlliesHealthy battle
                        let alliesWounded = getAlliesWounded battle
                        let enemiesStanding = getEnemiesStanding battle
                        let enemiesSwooning = getEnemiesSwooning battle
                        Character.autoBattle jinnInParty alliesHealthy alliesWounded enemiesStanding enemiesSwooning character
                    else character
                character)
                battle
        just battle

    and private updateNoCurrentCommand battle world =
        match battle.ActionCommands_ with
        | FQueue.Cons (nextCommand, futureCommands) -> updateNextCommand nextCommand futureCommands battle world
        | FQueue.Nil -> updateNoNextCommand battle world

    and private updateRunning battle world =
        if battle.MessageOpt_.IsNone then
            match battle.CurrentCommandOpt_ with
            | Some currentCommand -> updateCurrentCommand currentCommand battle world
            | None -> updateNoCurrentCommand battle world
        else just battle

    and private updateResult startTime (outcome : BattleOutcome) battle world =
        let localTime = battle.BattleTime_ - startTime
        if outcome.IsWinBattle then
            if localTime = 0L then
                let alliesLevelingUp =
                    battle |> getAllies |> Map.toValueList |>
                    List.filter (fun ally -> ally.HitPoints > 0) |>
                    List.filter (fun ally -> Algorithms.expPointsRemainingForNextLevel ally.ExpPoints <= battle.PrizePool.Exp)
                let textA =
                    match alliesLevelingUp with
                    | _ :: _ -> "Level up for " + (alliesLevelingUp |> List.map (fun c -> c.Name) |> String.join ", ") + "!^"
                    | [] -> "Enemies defeated!^"
                let textB =
                    alliesLevelingUp |>
                    List.choose (fun ally ->
                        let techs = Algorithms.expPointsToTechs3 ally.ExpPoints battle.PrizePool_.Exp ally.ArchetypeType
                        if Set.notEmpty techs then Some (ally, techs) else None) |>
                    List.map (fun (ally, techs) ->
                        let text = techs |> Set.toList |> List.map _.Name |> String.join ", "
                        ally.Name + " learned " + text + "!") |>
                    function
                    | _ :: _ as texts -> String.join "\n" texts + "^"
                    | [] -> ""
                let textC = "Gained " + string battle.PrizePool_.Exp + " Exp!\nGained " + string battle.PrizePool_.Gold + " Gold!"
                let textD =
                    match battle.PrizePool_.Items with
                    | _ :: _ as items -> "^Found " + (items |> List.map (fun i -> i.Name) |> String.join ", ") + "!"
                    | [] -> ""
                let text = textA + textB + textC + textD
                let dialog = Dialog.make DialogThick text false
                let battle = setDialogOpt (Some dialog) battle
                let (sigs, battle) =
                    let battle = mapAllies (fun ally -> if ally.Healthy then Character.setExpPoints (ally.ExpPoints + battle.PrizePool_.Exp) ally else ally) battle
                    let battle =
                        mapAllies (fun ally ->
                            if List.exists (fun (ally' : Character) -> ally.CharacterIndex = ally'.CharacterIndex) alliesLevelingUp
                            then Character.restore ally
                            else ally)
                            battle
                    let battle = setInventory ({ battle.Inventory_ with Gold = battle.Inventory_.Gold + battle.PrizePool_.Gold }) battle
                    let battle = setInventory (Inventory.tryAddItems battle.HardcoreMode battle.PrizePool_.Items battle.Inventory_ |> snd) battle
                    if List.notEmpty alliesLevelingUp then World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Battle.GrowthSound world
                    just battle
                World.fadeOutSong 360L world
                (sigs, battle)
            else
                match battle.DialogOpt_ with
                | None ->
                    let battle = setBattleState (BattleConcluding (battle.BattleTime_, outcome)) battle
                    update battle world
                | Some _ -> just battle
        else
            if localTime = 0L then
                World.fadeOutSong 200L world
                just battle
            elif localTime = 200L then
                let referentStr = match getAllyIndices battle with [_] -> "his" | _ -> "their"
                let dialogStr = "And so eternal death became " + referentStr + " slumber..."
                let dialog = Dialog.make DialogNarration dialogStr false
                let battle = setDialogOpt (Some dialog) battle
                World.playSong 60L 0L 0L None 0.5f Assets.Battle.EternalSlumber world
                just battle
            elif localTime > 200L then
                match battle.DialogOpt_ with
                | None ->
                    let battle = setBattleState (BattleConcluding (battle.BattleTime_, outcome)) battle
                    let (sigs, battle) = update battle world
                    World.fadeOutSong 60L world
                    (sigs, battle)
                | Some _ -> just battle
            else just battle

    and private updateConcluding startTime battle =
        let localTime = battle.BattleTime_ - startTime
        if localTime = 0L
        then withSignal Concluding battle
        else just battle

    and update battle world =

        // update message
        let messageOpt =
            match battle.MessageOpt_ with
            | Some (startTime, lifeTime, message) when battle.BattleTime_ < startTime + lifeTime -> Some (startTime, lifeTime, Dialog.update id battle.BattleTime_ message)
            | Some _ | None -> None
        let battle = setMessageOpt messageOpt battle

        // update dialog
        let dialogOpt =
            match battle.DialogOpt_ with
            | Some dialog -> Some (Dialog.update id battle.BattleTime_ dialog)
            | None -> None
        let battle = setDialogOpt dialogOpt battle

        // update battle state
        let (signals, battle) =
            match battle.BattleState_ with
            | BattleReadying (startTime, _) -> updateReadying startTime battle world
            | BattleRunning -> updateRunning battle world
            | BattleResult (startTime, outcome) -> updateResult startTime outcome battle world
            | BattleConcluding (startTime, _) -> updateConcluding startTime battle
            | BattleConclude -> just battle

        // fin
        (signals, battle)

    let advanceTime field =
        let field = { field with BattleTime_ = inc field.BattleTime_ }
        just field

    let makeFromParty hardcoreMode inventory (party : Party) (prizePool : PrizePool) battleSpeed battleData =
        let (retry, enemies) =
            match battleData.BattleEnemyListDataForRetryOpt with
            | Some enemyDataList ->
                let enemies =
                    [for (enemyIndex, enemyPosition, enemyOrderRev, enemyType) in enemyDataList do
                        match Character.tryMakeEnemy party.Length enemyIndex (battleSpeed = WaitSpeed) true enemyPosition enemyOrderRev enemyType with
                        | Some enemy -> enemy
                        | None -> ()]
                (true, enemies)
            | None ->
                let enemies = randomizeEnemies party.Length (battleSpeed = WaitSpeed) battleData.BattleEnemies
                (false, enemies)
        let battleEnemeyDataForRetry =
            enemies
            |> List.mapi (fun enemyIndex enemy ->
                let enemyPosition = if party.Length = 1 then enemy.Perimeter.Min - Constants.Battle.CharacterOffset else enemy.Perimeter.Min
                let enemyOrderRev = enemy.CharacterOrderRev
                let enemyType = match enemy.CharacterType with | Enemy enemyType -> enemyType | _ -> failwithumf ()
                (enemyIndex, enemyPosition, enemyOrderRev, enemyType))
        let battleData = { battleData with BattleEnemyListDataForRetryOpt = Some battleEnemeyDataForRetry }
        let characters = party @ enemies |> Map.ofListBy (fun (character : Character) -> (character.CharacterIndex, character))
        let prizePool = { prizePool with Gold = List.fold (fun gold (enemy : Character) -> gold + enemy.GoldPrize) prizePool.Gold enemies }
        let prizePool = { prizePool with Exp = List.fold (fun exp (enemy : Character) -> exp + enemy.ExpPrize) prizePool.Exp enemies }
        let prizePool = { prizePool with Items = List.fold (fun items (enemy : Character) -> match enemy.ItemPrizeOpt with Some item -> item :: items | None -> items) prizePool.Items enemies }
        let tileMap = battleData.BattleTileMap
        let tileIndexOffset = battleData.BattleTileIndexOffset
        let tileIndexOffsetRange = battleData.BattleTileIndexOffsetRange
        { BattleTime_ = 0L
          BattleState_ = BattleReadying (1L, retry)
          HardcoreMode_ = hardcoreMode
          Inventory_ = inventory
          Characters_ = characters
          PrizePool_ = prizePool
          BattleData_ = battleData
          TileMap_ = tileMap
          TileIndexOffset_ = tileIndexOffset
          TileIndexOffsetRange_ = tileIndexOffsetRange
          BattleSongOpt_ = battleData.BattleSongOpt
          CurrentCommandOpt_ = None
          ActionCommands_ = FQueue.empty
          MessageOpt_ = None
          DialogOpt_ = None
          BattleSpeed_ = battleSpeed
          BattleCursor_ = BattleCursor.initial
          BattleRings_ = Map.empty
          BattlePointerShown_ = true
          BattleIntent_ = Intent.empty }

    let empty =
        match Map.tryFind EmptyBattle Data.Value.Battles with
        | Some battle ->
            { BattleTime_ = 0L
              BattleState_ = BattleConclude
              HardcoreMode_ = false
              Inventory_ = Inventory.empty
              Characters_ = Map.empty
              PrizePool_ = PrizePool.empty
              BattleData_ = BattleData.empty
              TileMap_ = battle.BattleTileMap
              TileIndexOffset_ = 0
              TileIndexOffsetRange_ = (0, 0)
              BattleSongOpt_ = None
              CurrentCommandOpt_ = None
              ActionCommands_ = FQueue.empty
              MessageOpt_ = None
              DialogOpt_ = None
              BattleSpeed_ = WaitSpeed
              BattleCursor_ = BattleCursor.initial
              BattleRings_ = Map.empty
              BattlePointerShown_ = true
              BattleIntent_ = Intent.empty }
        | None -> failwith "Expected data for DebugBattle to be available."

type Battle = Battle.Battle
// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open System.Numerics
open Prime
open Nu

[<AutoOpen>]
module BattleExtensions =
    type Screen with
        member this.GetBattle world = this.GetModelGeneric<Battle> world
        member this.SetBattle value world = this.SetModelGeneric<Battle> value world
        member this.Battle = this.ModelGeneric<Battle> ()
        member this.ConcludingBattleEvent = Events.ConcludingBattleEvent --> this
        member this.ConcludeBattleEvent = Events.ConcludeBattleEvent --> this

type BattleDispatcher () =
    inherit ScreenDispatcher<Battle, BattleMessage, BattleCommand> (Battle.empty : Battle)

    static let displayEffect (delay : int64) size positioning layering descriptor screen world =
        World.schedule true delay (fun world ->
            let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay None Simulants.BattleScene world
            entity.SetSize size world
            match positioning with
            | Position position -> entity.SetPosition position world
            | Center center -> entity.SetPerimeterCenter center world
            | Bottom bottom -> entity.SetPerimeterBottom bottom world
            match layering with
            | Under -> entity.SetElevation Constants.Battle.EffectElevationUnder world
            | Over -> entity.SetElevation Constants.Battle.EffectElevationOver world
            entity.SetSelfDestruct true world
            entity.SetEffectDescriptor descriptor world)
            screen world

    // the ally the player's choosing for, if any
    static let tryGetInputAlly (battle : Battle) =
        match battle.InputAllyOpt with
        | Some allyIndex when battle.BattleState.IsBattleRunning && battle.DialogOpt.IsNone -> Option.map (fun ally -> (allyIndex, ally)) (Battle.tryGetCharacter allyIndex battle)
        | Some _ | None -> None

    // the ring menu or reticles that an ally's input shows as
    static let getInputEntity allyIndex (ally : Character) =
        let inputs = Simulants.BattleScene / (CharacterIndex.toEntityName allyIndex + "+Input")
        match ally.CharacterInputState with
        | RegularMenu _ | NoInput -> inputs / "RegularMenu"
        | TechMenu _ -> inputs / "TechMenu"
        | ItemMenu _ -> inputs / "ConsumableMenu"
        | AimReticles (_, _, _) -> inputs / "Reticles"

    // the button for what a battle's end offers
    static let getResultButton (battle : Battle) =
        match battle.BattleState with
        | BattleResult (_, _, true) -> Simulants.BattleScene / "Retry"
        | _ -> Simulants.BattleScene / "DialogInteract"

    override this.Definitions (_, _) =
        [Screen.DirectionEvent =|> fun evt -> BattleMessage.MoveCursor evt.Data
         Screen.ConfirmEvent => MenuEnter
         Screen.CancelEvent => MenuExit
         Screen.PageUpEvent => SelectPreviousAlly
         Screen.PageDownEvent => SelectNextAlly
         Screen.MenuEvent => SelectNextAlly
         Screen.UpdateEvent => Update
         Screen.DeselectingEvent => Conclude
         Screen.PostUpdateEvent => UpdateEye
         Game.TimeAdvanceEvent => AdvanceTime
         Simulants.BattleRide.EffectTagTokens.ChangeEvent =|> fun evt -> UpdateRideTokens (evt.Data.Value :?> Map<string, Effects.Slice>)]

    override this.Message (battle, message, screen, world) =

        match message with
        | Update ->
            let battle = Battle.setBattlePointerShown (Game.GetPointerShown world) battle
            Battle.update battle world

        | UpdateRideTokens rideTokens ->
            match Map.tryFind "Tag" rideTokens with
            | Some rideToken ->
                match battle.CurrentCommandOpt with
                | Some command ->
                    let character = command.ActionCommand.SourceIndex
                    let battle = Battle.setCharacterBottom rideToken.Position character battle
                    just battle
                | None -> just battle
            | None -> just battle

        | AdvanceTime ->

            // update battle time while selected since the game advances time for every screen
            if screen.GetSelected world then Battle.advanceTime battle else just battle

        | InteractDialog ->
            match battle.DialogOpt with
            | Some dialog ->
                match Dialog.tryAdvance id dialog with
                | (true, dialog) ->
                    let battle = Battle.setDialogOpt (Some dialog) battle
                    just battle
                | (false, _) ->
                    let battle = Battle.setDialogOpt None battle
                    just battle
            | None -> just battle

        | Retry ->
            let battle = Battle.retry battle
            just battle

        | RegularItemSelect (characterIndex, regularStr) ->
            let battle =
                match regularStr with
                | nameof Attack ->
                    battle |>
                    Battle.openReticles regularStr (EnemyAim true) characterIndex |>
                    Battle.undefendCharacter characterIndex
                | nameof Defend ->
                    let battle = Battle.setCharacterInputState NoInput characterIndex battle
                    let command = ActionCommand.make Defend characterIndex None None
                    let battle = Battle.appendActionCommand command battle
                    battle
                | nameof Tech ->
                    battle |>
                    Battle.openTechMenu None characterIndex |>
                    Battle.undefendCharacter characterIndex
                | nameof Consumable ->
                    battle |>
                    Battle.openConsumableMenu None characterIndex |>
                    Battle.undefendCharacter characterIndex
                | _ -> failwithumf ()
            just battle

        | RegularItemCancel characterIndex ->
            let battle = Battle.openRegularMenu None characterIndex battle
            just battle

        | ConsumableItemSelect (characterIndex, consumableStr) ->
            let consumableType = scvalue<ConsumableType> consumableStr
            let aimType =
                match Data.Value.Consumables.TryGetValue consumableType with
                | (true, consumableData) -> consumableData.AimType
                | (false, _) -> NoAim
            let battle = Battle.openReticles consumableStr aimType characterIndex battle
            just battle

        | ConsumableItemCancel characterIndex ->
            let battle = Battle.openRegularMenu (Some (nameof Consumable)) characterIndex battle
            just battle

        | TechItemSelect (characterIndex, techStr) ->
            let techType = scvalue<TechType> techStr
            let aimType =
                match Data.Value.Techs.TryGetValue techType with
                | (true, techData) -> techData.AimType
                | (false, _) -> NoAim
            let battle = Battle.openReticles techStr aimType characterIndex battle
            just battle

        | TechItemCancel characterIndex ->
            let battle = Battle.openRegularMenu (Some (nameof Tech)) characterIndex battle
            just battle

        | ReticlesSelect (sourceIndex, targetIndex) ->
            match battle.BattleState with
            | BattleRunning ->
                let battle = Battle.confirmCharacterInput sourceIndex targetIndex battle
                let battle = Battle.resetCharacterAction sourceIndex battle
                let battle = Battle.resetCharacterInput sourceIndex battle
                just battle
            | _ -> just battle

        | ReticlesCancel characterIndex ->
            let battle = Battle.cancelCharacterInput characterIndex battle
            just battle

        | BattleMessage.MoveCursor direction ->
            match tryGetInputAlly battle with
            | Some (allyIndex, ally) ->
                match ally.CharacterInputState with
                | RegularMenu _ | TechMenu _ | ItemMenu _ -> just (Battle.moveRingCursor direction allyIndex battle)
                | AimReticles (_, _, _) -> just (Battle.moveTargetCursor direction allyIndex battle)
                | NoInput -> just battle
            | None ->
                match (battle.BattleState, battle.DialogOpt) with
                | (BattleResult (_, LoseBattle, _), Some dialog) when not battle.HardcoreMode && Dialog.canAdvance id dialog ->
                    just (Battle.moveResultCursor direction battle)
                | (_, _) -> just battle

        | MenuEnter ->
            match tryGetInputAlly battle with
            | Some (allyIndex, ally) ->
                match ally.CharacterInputState with
                | RegularMenu { RingItemOpt = Some item } | TechMenu { RingItemOpt = Some item } | ItemMenu { RingItemOpt = Some item } ->
                    withSignal (Click (getInputEntity allyIndex ally / item)) battle
                | AimReticles (_, _, Some targetIndex) ->
                    Selection.playAffirm world
                    withSignal (ReticlesSelect (allyIndex, targetIndex)) battle
                | _ -> just battle
            | None -> withSignal (Click (getResultButton battle)) battle

        | MenuExit ->
            match tryGetInputAlly battle with
            | Some (allyIndex, ally) ->
                match ally.CharacterInputState with
                | TechMenu _ -> Selection.playAffirm world; withSignal (TechItemCancel allyIndex) battle
                | ItemMenu _ -> Selection.playAffirm world; withSignal (ConsumableItemCancel allyIndex) battle
                | AimReticles (_, _, _) -> Selection.playAffirm world; withSignal (ReticlesCancel allyIndex) battle
                | RegularMenu _ | NoInput -> just battle
            | None -> just battle

        | SelectPreviousAlly ->
            just (Battle.selectPreviousAlly battle)

        | SelectNextAlly ->
            just (Battle.selectNextAlly battle)

#if DEV
        | Win ->
            let battle = Battle.win battle
            just battle
#endif

        | Nop -> just battle

    override this.Command (battle, command, screen, world) =

        match command with
        | Click button ->
            Selection.click button world

        | UpdateEye ->
            World.setEye2dCenter v2Zero world

        | Concluding ->
            match battle.BattleState with
            | BattleConcluding (_, outcome) ->
                World.publish outcome screen.ConcludingBattleEvent screen world
            | _ -> ()

        | Conclude ->
            match battle.BattleState with
            | BattleConcluding (_, outcome) ->
                World.publish (outcome, battle.PrizePool) screen.ConcludeBattleEvent screen world
            | _ -> ()

        | ScheduleSound (delay, volume, sound) ->
            World.schedule true delay (fun world -> World.playSound 0.0f 0.0f volume sound world) screen world

        | DisplayHop (hopStart, hopStop) ->
            let descriptor = EffectDescriptors.hop hopStart hopStop
            let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay (Some Simulants.BattleRide.Surnames) Simulants.BattleScene world
            entity.SetSelfDestruct true world
            entity.SetEffectDescriptor descriptor world

        | DisplayCircle (position, radius) ->
            let descriptor = EffectDescriptors.circle radius
            let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay (Some Simulants.BattleRide.Surnames) Simulants.BattleScene world
            entity.SetPosition position world
            entity.SetSelfDestruct true world
            entity.SetEffectDescriptor descriptor world

        | DisplayFade (delay, incoming, idle, outgoing, color) ->
            displayEffect delay v3Zero (Position v3Zero) Over (EffectDescriptors.fade incoming idle outgoing color) screen world

        | DisplayHitPointsChange (targetIndex, delta) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target ->
                let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay None Simulants.BattleScene world
                entity.SetPosition target.PerimeterOriginal.BottomOffset4 world
                entity.SetElevation Constants.Battle.GuiEffectElevation world
                entity.SetSelfDestruct true world
                entity.SetEffectDescriptor (EffectDescriptors.hitPointsChange delta) world
            | None -> ()

        | DisplayCriticalMessage targetIndex ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target ->
                let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay None Simulants.BattleScene world
                entity.SetPosition target.Perimeter.CenterOffset4 world
                entity.SetElevation (Constants.Battle.GuiEffectElevation + 1.0f) world
                entity.SetSelfDestruct true world
                entity.SetEffectDescriptor EffectDescriptors.criticalMessage world
            | None -> ()

        | DisplayCancelMessage targetIndex ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target ->
                let entity = World.createEntity<Effect2dDispatcher> (Some Address.parent) DefaultOverlay None Simulants.BattleScene world
                entity.SetPosition target.Perimeter.CenterOffset4 world
                entity.SetElevation (Constants.Battle.GuiEffectElevation + 1.0f) world
                entity.SetSelfDestruct true world
                entity.SetEffectDescriptor EffectDescriptors.cancelMessage world
            | None -> ()

        | DisplayCut (delay, light, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over (EffectDescriptors.cut light) screen world
            | None -> ()

        | DisplayCritical (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 144.0f 0.0f) (Bottom (target.Perimeter.Bottom + v3Up * 3.0f)) Over EffectDescriptors.critical screen world
            | None -> ()

        | DisplayPowerCritical (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.powerCritical screen world
            | None -> ()

        | DisplayPoisonCut (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.poisonCut screen world
            | None -> ()

        | DisplayPowerCut (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.powerCut screen world
            | None -> ()

        | DisplayDispelCut (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 96.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.dispelCut screen world
            | None -> ()

        | DisplayDoubleCut (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 96.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.doubleCut screen world
            | None -> ()

        | DisplaySlashSpike (delay, bottom, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target ->
                let projection = (target.Perimeter.Bottom - bottom).Normalized * single Constants.Render.DisplayVirtualResolution.X + target.Perimeter.Bottom
                displayEffect delay (v3 96.0f 96.0f 0.0f) (Bottom bottom) Over (EffectDescriptors.slashSpike bottom projection) screen world
            | None -> ()

        | DisplaySlashTwister (delay, bottom, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target ->
                let projection = (target.Perimeter.Bottom - bottom).Normalized * single Constants.Render.DisplayVirtualResolution.X + target.Perimeter.Bottom
                displayEffect delay (v3 96.0f 96.0f 0.0f) (Bottom bottom) Over (EffectDescriptors.slashWind bottom projection) screen world
            | None -> ()

        | DisplayCycloneBlur (delay, targetIndex, radius) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 234.0f 234.0f 0.0f) (Center target.Perimeter.Center) Over (EffectDescriptors.cycloneBlur radius) screen world
            | None -> ()

        | DisplayBuff (delay, statusType, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 44.0f 0.0f) (Bottom target.Perimeter.Bottom) Over (EffectDescriptors.buff statusType) screen world
            | None -> ()

        | DisplayDebuff (delay, statusType, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 44.0f 0.0f) (Bottom target.Perimeter.Bottom) Over (EffectDescriptors.debuff statusType) screen world
            | None -> ()

        | DisplayImpactSplash (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 192.0f 96.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.impactSplash screen world
            | None -> ()

        | DisplayHolyCast (delay, sourceIndex) ->
            match Battle.tryGetCharacter sourceIndex battle with
            | Some source -> displayEffect delay (v3 300.0f 300.0f 0.0f) (Bottom (source.Perimeter.Bottom - v3 0.0f 100.0f 0.0f)) Over EffectDescriptors.holyCast screen world
            | None -> ()

        | DisplayDimensionalCast (delay, sourceIndex) ->
            match Battle.tryGetCharacter sourceIndex battle with
            | Some source -> displayEffect delay (v3 48.0f 48.0f 0.0f) (Bottom source.Perimeter.Bottom) Over EffectDescriptors.dimensionalCast screen world
            | None -> ()

        | DisplayGenericCast (delay, sourceIndex) ->
            match Battle.tryGetCharacter sourceIndex battle with
            | Some source -> displayEffect delay (v3 98.0f 98.0f 0.0f) (Bottom source.Perimeter.Bottom) Over EffectDescriptors.genericCast screen world
            | None -> ()

        | DisplayFire (delay, sourceIndex, targetIndex) ->
            match Battle.tryGetCharacter sourceIndex battle with
            | Some source ->
                match Battle.tryGetCharacter targetIndex battle with
                | Some target ->
                    let descriptor = EffectDescriptors.fire (source.Perimeter.Bottom + v3 80.0f 80.0f 0.0f) (target.Perimeter.Bottom + v3 0.0f 20.0f 0.0f)
                    displayEffect delay (v3 100.0f 100.0f 0.0f) (Bottom (source.Perimeter.Bottom - v3 0.0f 50.0f 0.0f)) Over descriptor screen world
                | None -> ()
            | None -> ()

        | DisplayFlame (delay, sourceIndex, targetIndex) ->
            match Battle.tryGetCharacter sourceIndex battle with
            | Some source ->
                match Battle.tryGetCharacter targetIndex battle with
                | Some target ->
                    let (sourcePosition, targetPosition) =
                        match source.Stature with
                        | SmallStature | NormalStature -> (source.Perimeter.CenterOffset, target.Perimeter.CenterOffset)
                        | LargeStature -> (source.Perimeter.CenterOffset5, target.Perimeter.CenterOffset)
                        | BossStature -> (source.Perimeter.CenterOffset3, target.Perimeter.CenterOffset3)
                    let descriptor = EffectDescriptors.flame sourcePosition targetPosition
                    displayEffect delay (v3 144.0f 144.0f 0.0f) (Bottom source.Perimeter.Bottom) Over descriptor screen world
                | None -> ()
            | None -> ()

        | DisplayIce (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 72.0f 48.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.ice screen world
            | None -> ()

        | DisplaySnowball (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 288.0f 288.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.snowball screen world
            | None -> ()

        | DisplayBolt (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 192.0f 758.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.bolt screen world
            | None -> ()

        | DisplayCure (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 48.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.cure screen world
            | None -> ()
            
        | DisplayProtect (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 48.0f 48.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.protect screen world
            | None -> ()
            
        | DisplayPurify (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 192.0f 192.0f 0.0f) (Bottom (target.Perimeter.Bottom - v3 0.0f 100.0f 0.0f)) Over EffectDescriptors.purify screen world
            | None -> ()

        | DisplayInferno delay ->
            displayEffect delay (v3 48.0f 48.0f 0.0f) (Position (v3 0.0f 0.0f 0.0f)) Over EffectDescriptors.inferno screen world

        | DisplayScatterBolt delay ->
            let origin = v2 -288.0f -240.0f // TODO: turn these duplicated vars into global consts.
            let tile = v2 48.0f 48.0f
            let (w, h) = (14, 8)
            let position = v3 (origin.X + single (Gen.random1 w) * tile.X) (origin.Y + single (Gen.random1 h) * tile.Y) 0.0f
            displayEffect delay (v3 192.0f 758.0f 0.0f) (Bottom position) Over EffectDescriptors.bolt screen world

        | DisplaySilk (delay, targetIndex) ->
            match Battle.tryGetCharacter targetIndex battle with
            | Some target -> displayEffect delay (v3 144.0f 144.0f 0.0f) (Bottom target.Perimeter.Bottom) Over EffectDescriptors.silk screen world
            | None -> ()

    override this.Render (battle, renderPass, screen, world) =
        match renderPass with
        | NormalPass when screen.GetIdling world ->

            // a ring's item has arrows either side, a target's pointed at its center offset, as its reticle would be,
            // and a result's button from its left
            let shown = battle.BattlePointerShown
            match tryGetInputAlly battle with
            | Some (allyIndex, ally) ->
                match ally.CharacterInputState with
                | RegularMenu { RingItemOpt = Some item } | TechMenu { RingItemOpt = Some item } | ItemMenu { RingItemOpt = Some item } ->
                    RingArrows.render shown (getInputEntity allyIndex ally / item) battle.BattleTime world
                | AimReticles (_, _, Some targetIndex) ->
                    match Battle.tryGetCharacter targetIndex battle with
                    | Some target ->
                        let point = match target.Stature with BossStature -> target.Perimeter.CenterOffset2 | _ -> target.Perimeter.CenterOffset
                        Pointer.renderAt shown point (Simulants.BattleScene / CharacterIndex.toEntityName targetIndex) battle.BattleTime world
                    | None -> ()
                | _ -> ()
            | None -> Pointer.render shown (getResultButton battle) battle.BattleTime world

        | _ -> ()

    override this.Content (battle, _) =

        [// scene group
         Content.group Simulants.BattleScene.Name []

            [// tile map
             Content.tileMap "TileMap"
                [Entity.Position == v3 -480.0f -270.0f 0.0f
                 Entity.Elevation == Constants.Battle.BackgroundElevation
                 Entity.TileMap := battle.TileMap
                 Entity.TileIndexOffset := battle.TileIndexOffset
                 Entity.TileIndexOffsetRange := battle.TileIndexOffsetRange]

             // message
             yield! Content.dialog "Message"
                (Constants.Battle.GuiOutputElevation) Nop Nop id
                (match battle.MessageOpt with Some (_, _, dialog) -> Some dialog | None -> None)

             // dialog
             yield! Content.dialog "Dialog"
                (Constants.Battle.GuiOutputElevation) Nop Nop id
                (match battle.DialogOpt with Some dialog -> Some dialog | None -> None)

             // retry fade
             match battle.BattleState with
             | BattleReadying (startTime, retry) when retry ->
                let localTime = battle.BattleTime - startTime
                if localTime < 30L then
                    let progress = 1.0f - single localTime / single 30L
                    Content.staticSprite "RetryFade"
                        [Entity.Position == v3 -480.0f -270.0f 0.0f; Entity.Size == v3 960.0f 540.0f 0.0f; Entity.Elevation == Constants.Battle.RetryFadeElevation
                         Entity.Absolute == true
                         Entity.StaticImage == Assets.Default.Black
                         Entity.Color := Color.Black.WithA progress]
             | _ -> ()

             // death fade
             let deathFadeOpt =
                match battle.BattleState with
                | BattleResult (concludeTime, outcome, _) when not outcome.IsWinBattle ->
                    let localTime = battle.BattleTime - concludeTime
                    let progress =
                       if localTime < 360L then
                           0.0f
                       elif localTime < 600L then
                           let fadeTime = localTime - 360L
                           single fadeTime / single 240L
                       else 1.0f
                    Some progress
                | BattleConcluding (_, outcome) when not outcome.IsWinBattle -> Some 1.0f
                | _ -> None
             match deathFadeOpt with
             | Some deathFade ->
                Content.staticSprite "DeathFade"
                    [Entity.Position == v3 -480.0f -270.0f 0.0f; Entity.Size == v3 960.0f 540.0f 0.0f; Entity.Elevation == Constants.Battle.DeathFadeElevation
                     Entity.Absolute == true
                     Entity.StaticImage == Assets.Default.Black
                     Entity.Color := Color.Black.WithA deathFade]
             | None -> ()

             // dialog interact button
             Content.button "DialogInteract"
                [Entity.Position == v3 252.0f -240.0f 0.0f; Entity.Elevation == Constants.Field.GuiElevation; Entity.Size == v3 144.0f 48.0f 0.0f
                 Entity.UpImage == Assets.Gui.ButtonShortUpImage
                 Entity.DownImage == Assets.Gui.ButtonShortDownImage
                 Entity.Visible := match battle.DialogOpt with Some dialog -> Dialog.canAdvance id dialog | None -> false
                 Entity.Text := match battle.BattleState with BattleResult (_, outcome, _) -> (if outcome.IsWinBattle then "Next" else "Quit") | _ -> ""
                 Entity.ClickEvent => InteractDialog]

             // retry battle button
             Content.button "Retry"
                [Entity.Position == v3 78.0f -240.0f 0.0f; Entity.Elevation == Constants.Field.GuiElevation; Entity.Size == v3 144.0f 48.0f 0.0f
                 Entity.UpImage == Assets.Gui.ButtonShortUpImage
                 Entity.DownImage == Assets.Gui.ButtonShortDownImage
                 Entity.Visible :=
                    if not battle.HardcoreMode then
                        match battle.DialogOpt with
                        | Some dialog ->
                            Dialog.canAdvance id dialog &&
                            match battle.BattleState with
                            | BattleResult (_, LoseBattle, _) -> true
                            | _ -> false
                        | None -> false
                    else false
                 Entity.Text == "Retry"
                 Entity.ClickEvent => Retry]

             // characters
             for (index, character) in (Battle.getCharacters battle).Pairs do

                // character
                let characterPlus = CharacterPlus.make battle.BattleTime character
                Content.entity<CharacterDispatcher> (CharacterIndex.toEntityName index) [Entity.CharacterPlus := characterPlus]

#if DEV
             // win button
             match battle.BattleState with
             | BattleState.BattleRunning ->
                Content.button "Win"
                    [Entity.Size == v3 144.0f 48.0f 0.0f; Entity.Position == v3 -72.0f -24.0f 0.0f; Entity.Elevation == 10.0f
                     Entity.UpImage == Assets.Gui.ButtonShortUpImage
                     Entity.DownImage == Assets.Gui.ButtonShortDownImage
                     Entity.Text == "Win"
                     Entity.ClickEvent => Win]
             | _ -> ()
#endif

             // hud
             for (index, character) in (Battle.getCharactersHudded battle).Pairs do

                // bars
                Content.composite (CharacterIndex.toEntityName index + "+Hud") []

                    [// health bar
                     for i in 0 .. dec 2 do
                        Content.fillBar ("HealthBar+" + string i)
                            [Entity.MountOpt == None
                             Entity.Size == v3 48.0f 6.0f 0.0f
                             Entity.PerimeterCenter := character.PerimeterOriginal.BottomOffset
                             Entity.Elevation := if i = 0 then Constants.Battle.GuiBackgroundElevation else Constants.Battle.GuiForegroundElevation
                             Entity.Fill := single character.HitPoints / single character.HitPointsMax
                             Entity.FillInset := 1.0f / 12.0f
                             Entity.FillColor :=
                                (let pulseTime = battle.BattleTime % Constants.Battle.CharacterFillColorPulseDuration
                                 let pulseProgress = single pulseTime / single Constants.Battle.CharacterFillColorPulseDuration
                                 let pulseIntensity = byte (sin (pulseProgress * MathF.PI) * 127.0f) / byte 2 + byte 32
                                 match character.AutoBattleOpt with
                                 | Some autoBattle ->
                                    if autoBattle.AutoTechOpt.IsSome then Color.Red.WithA8 pulseIntensity
                                    elif autoBattle.ChargeTech then Color.Purple.WithA8 pulseIntensity
                                    elif character.Statuses.ContainsKey Poison then Color.LawnGreen.WithA8 pulseIntensity
                                    else Color.Red.WithA8 (byte 127)
                                 | None ->
                                    if character.Statuses.ContainsKey Poison
                                    then Color.LawnGreen.WithA8 pulseIntensity
                                    else Color.Red.WithA8 (byte 127))
                             Entity.BorderImage == Assets.Gui.HealthBorderImage
                             Entity.BorderColor := color8 (byte 60) (byte 60) (byte 60) (byte 191)] // TODO: use a constant.

                     // tech bar
                     for i in 0 .. dec 2 do
                        if character.Ally then
                            Content.fillBar ("TechBar+" + string i)
                                [Entity.MountOpt == None
                                 Entity.Size == v3 48.0f 6.0f 0.0f
                                 Entity.PerimeterCenter := character.PerimeterOriginal.BottomOffset2
                                 Entity.Elevation := if i = 0 then Constants.Battle.GuiBackgroundElevation else Constants.Battle.GuiForegroundElevation
                                 Entity.Fill := single character.TechPoints / single character.TechPointsMax
                                 Entity.FillInset := 1.0f / 12.0f
                                 Entity.FillColor == color8 (byte 74) (byte 91) (byte 255) (byte 191) // TODO: use a constant.
                                 Entity.BorderImage == Assets.Gui.TechBorderImage
                                 Entity.BorderColor == color8 (byte 60) (byte 60) (byte 60) (byte 191)]] // TODO: use a constant.

             // inputs while battle running
             if battle.BattleState.IsBattleRunning then

                // while the pointing hand shows, only the ring of the ally the player's choosing for is in use
                let inUse index =
                    match (if battle.BattlePointerShown then battle.InputAllyOpt else None) with
                    | Some allyIndex -> allyIndex = index
                    | None -> true

                // inputs
                for (index, ally) in (Battle.getCharactersHealthy battle).Pairs do

                   // input
                   Content.composite (CharacterIndex.toEntityName index + "+Input") []
                       [match ally.CharacterInputState with
                        | RegularMenu ring ->
                           Content.entity<RingMenuDispatcher> "RegularMenu"
                               [Entity.Position := ally.Perimeter.CenterOffset
                                Entity.Elevation == Constants.Battle.GuiInputElevation
                                Entity.Enabled :=
                                   // in use, and no ally partway through choosing
                                   inUse index &&
                                   Battle.getAllies battle |>
                                   Map.toValueList |>
                                   Seq.notExists (fun (ally : Character) -> match ally.CharacterInputState with NoInput | RegularMenu _ -> false | _ -> true)
                                Entity.RingMenu := { Items = Battle.getRegularItems (); Cancellable = false; Rotation = ring.RingRotation }
                                Entity.ItemSelectEvent =|> fun evt -> RegularItemSelect (index, evt.Data) |> signal
                                Entity.CancelEvent => RegularItemCancel index]

                        | ItemMenu ring ->
                           Content.entity<RingMenuDispatcher> "ConsumableMenu"
                               [Entity.Position := ally.Perimeter.CenterOffset
                                Entity.Elevation == Constants.Battle.GuiInputElevation
                                Entity.Enabled := inUse index
                                Entity.RingMenu := { Items = Battle.getConsumableItems battle; Cancellable = true; Rotation = ring.RingRotation }
                                Entity.ItemSelectEvent =|> fun evt -> ConsumableItemSelect (index, evt.Data) |> signal
                                Entity.CancelEvent => ConsumableItemCancel index]

                        | TechMenu ring ->
                           Content.entity<RingMenuDispatcher> "TechMenu"
                               [Entity.Position := ally.Perimeter.CenterOffset
                                Entity.Elevation == Constants.Battle.GuiInputElevation
                                Entity.Enabled := inUse index
                                Entity.RingMenu := { Items = Battle.getTechItems ally; Cancellable = true; Rotation = ring.RingRotation }
                                Entity.ItemSelectEvent =|> fun evt -> TechItemSelect (index, evt.Data) |> signal
                                Entity.CancelEvent => TechItemCancel index]

                        | AimReticles (actionStr, aimType, _) ->
                           let infoText = actionStr.Spaced
                           Content.text "Info"
                               [Entity.PositionLocal := ally.Perimeter.Center + v3 -270.0f 15.0f 0.0f
                                Entity.Size == v3 540.0f 81.0f 0.0f
                                Entity.Elevation == Constants.Battle.GuiBackgroundElevation
                                Entity.VisibleLocal := actionStr <> nameof Attack
                                Entity.BackdropImageOpt := Some (if infoText.Length <= 14 then Assets.Battle.InfoShortImage else Assets.Battle.InfoLongImage) // never more than 16 characters
                                Entity.Color == Color.White.WithA 0.8f
                                Entity.Text := infoText
                                Entity.TextColor == Color.White.WithA 0.7f
                                Entity.TextOffset == v2 2.0f -1.5f]
                           Content.entity<ReticlesDispatcher> "Reticles"
                               [Entity.Elevation == Constants.Battle.GuiInputElevation
                                Entity.Reticles :=
                                   { Targets =
                                       Battle.getTargets aimType battle |>
                                       Map.map (fun _ (target : Character) ->
                                           match target.Stature with
                                           | BossStature -> target.Perimeter.CenterOffset2
                                           | _ -> target.Perimeter.CenterOffset)
                                     Shown = not battle.BattlePointerShown }
                                Entity.TargetSelectEvent =|> fun evt -> ReticlesSelect (index, evt.Data) |> signal
                                Entity.CancelEvent => ReticlesCancel index]

                        | NoInput -> ()]]]
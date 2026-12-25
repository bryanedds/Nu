// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open Prime
open Nu

type OmniBlade =
    | Splash
    | Title
    | Credits
    | Pick of int * SaveSlot Set
    | Intro of SaveSlot
    | Field
    | Battle

type OmniBladeMessage =
    | ShowTitle
    | ShowCredits
    | ShowPick
    | ShowIntro of SaveSlot
    | ShowFieldInitial
    | TryLoad of SaveSlot
    | CommencingBattle
    | CommenceBattle of BattleData * PrizePool
    | ConcludingBattle of BattleOutcome
    | ConcludeBattle
    | MovePickCursor of Direction
    interface Message

type OmniBladeCommand =
    | ProcessKey of KeyboardKeyData
    | ProcessButton of GamepadButton
    | ProcessStick
    | HidePointer
    | Click of Entity
    | UpdatePicks
    | SetField of Field
    | FromFieldToBattle of BattleData * PrizePool
    | FromBattleToField of PrizePool
    | ConcludeCredits
    | SynchronizeSongVolume
    | ResetSongVolume
    | Exit
    interface Command

[<AutoOpen>]
module OmniBladeExtensions =
    type Game with
        member this.GetOmniBlade world = this.GetModelGeneric<OmniBlade> world
        member this.SetOmniBlade value world = this.SetModelGeneric<OmniBlade> value world
        member this.OmniBlade = this.ModelGeneric<OmniBlade> ()

type OmniBladeDispatcher () =
    inherit GameDispatcher<OmniBlade, OmniBladeMessage, OmniBladeCommand> (Splash)

    static let getPickButton selection (saves : SaveSlot Set) =
        match selection with
        | 0 -> if saves.Contains Slot1 then Simulants.PickLoadGame1 else Simulants.PickNewGame1
        | 1 -> if saves.Contains Slot2 then Simulants.PickLoadGame2 else Simulants.PickNewGame2
        | 2 -> if saves.Contains Slot3 then Simulants.PickLoadGame3 else Simulants.PickNewGame3
        | _ -> Simulants.PickBack

    static member Properties =
        [nonPersistent Game.PointerShown true
         nonPersistent Game.StickDirectionOpt None]

    override this.Register (game, world) =
        base.Register (game, world)
        World.setMasterSongVolume Constants.Gameplay.SongVolumeDefault world

    override this.Definitions (omniBlade, _) =
        [Game.KeyboardKeyDownEvent =|> fun evt -> ProcessKey evt.Data
         for index in 0u .. dec Constants.Input.GamepadsMax do
            Game.GamepadButtonDownEvent index =|> fun evt -> ProcessButton evt.Data.GamepadButton
            Game.GamepadAxisChangeEvent StickLeftX index => ProcessStick
            Game.GamepadAxisChangeEvent StickLeftY index => ProcessStick
         Game.MouseLeftDownEvent => HidePointer
         Game.MouseMiddleDownEvent => HidePointer
         Game.MouseRightDownEvent => HidePointer
         Game.MouseX1DownEvent => HidePointer
         Game.MouseX2DownEvent => HidePointer
         if omniBlade.IsSplash then Simulants.Splash.DeselectingEvent => ShowTitle
         Simulants.Pick.UpdateEvent => UpdatePicks
         match omniBlade with
         | Pick (selection, saves) ->
            Simulants.Pick.DirectionEvent =|> fun evt -> MovePickCursor evt.Data
            Simulants.Pick.ConfirmEvent => Click (getPickButton selection saves)
            Simulants.Pick.CancelEvent => Click Simulants.PickBack
         | _ -> ()
         Simulants.TitlePlay.ClickEvent => ShowPick
         Simulants.TitleCredits.ClickEvent => ShowCredits
         Simulants.TitleExit.ClickEvent => Exit
         Simulants.Credits.QuitCreditsEvent => ShowTitle
         Simulants.PickNewGame1.ClickEvent => ShowIntro Slot1
         Simulants.PickNewGame2.ClickEvent => ShowIntro Slot2
         Simulants.PickNewGame3.ClickEvent => ShowIntro Slot3
         Simulants.PickLoadGame1.ClickEvent => TryLoad Slot1
         Simulants.PickLoadGame2.ClickEvent => TryLoad Slot2
         Simulants.PickLoadGame3.ClickEvent => TryLoad Slot3
         Simulants.PickBack.ClickEvent => ShowTitle
         Simulants.Intro5.DeselectingEvent => ShowFieldInitial
         Simulants.Credits.DeselectingEvent => ConcludeCredits
         Simulants.Field.QuitFieldEvent => ShowTitle
         Simulants.Field.CommencingBattleEvent => CommencingBattle
         Simulants.Field.CommenceBattleEvent =|> fun evt -> CommenceBattle evt.Data
         Simulants.Field.SelectEvent => SynchronizeSongVolume
         Simulants.Title.SelectEvent => ResetSongVolume
         Simulants.Battle.ConcludingBattleEvent =|> fun evt -> ConcludingBattle evt.Data
         Simulants.Battle.ConcludeBattleEvent => ConcludeBattle]

    override this.Message (omniBlade, message, _, world) =

        // handle message
        match message with
        | ShowTitle ->
            just Title

        | ShowCredits ->
            just Credits

        | ShowPick ->
            just (Pick (0, Algorithms.getPickSaves ()))

        | ShowIntro slot ->
            just (Intro slot)

        | ShowFieldInitial ->
            let slot = match omniBlade with Intro slot -> slot | _ -> Slot1
            let field = Field.initial world.UpdateTime slot
            withSignals [SetField field; SynchronizeSongVolume] Field

        | TryLoad saveSlot ->
            match Field.tryLoad world.UpdateTime saveSlot with
            | Some field -> withSignals [SetField field; SynchronizeSongVolume] Field
            | None -> just omniBlade

        | CommencingBattle ->
            just Battle

        | CommenceBattle (battleData, prizePool) ->
            withSignal (FromFieldToBattle (battleData, prizePool)) Battle

        | ConcludingBattle outcome ->
            match outcome with
            | WinBattle -> just Field
            | LoseBattle -> just Title
            | RetryBattle (battleData, prizePool) -> withSignal (FromFieldToBattle (battleData, prizePool)) Battle

        | ConcludeBattle ->
            let battle = Simulants.Battle.GetBattle world
            match battle.BattleState with
            | BattleConcluding (_, outcome) ->
                match outcome with
                | WinBattle -> withSignal (FromBattleToField battle.PrizePool) Field
                | LoseBattle -> just Title
                | RetryBattle (_, _) -> just Battle
            | _ -> just omniBlade

        | MovePickCursor direction ->
            match omniBlade with
            | Pick (selection, saves) -> just (Pick (Selection.wrap (Selection.rowDelta direction) 4 selection, saves))
            | _ -> just omniBlade

    override this.Command (omniBlade, command, _, world) =

        match command with
        | ProcessKey keyboardKeyData ->

            // alt+enter toggles full screen
            if keyboardKeyData.KeyboardKey = KeyboardKey.Enter && World.isKeyboardAltDown world && world.Unaccompanied then
                match World.tryGetWindowFullScreen world with
                | Some fullScreen -> World.trySetWindowFullScreen (not fullScreen) world
                | None -> ()

            // raise what the key's for
            Input.processKey keyboardKeyData world

        | ProcessButton gamepadButton ->
            Input.processButton gamepadButton world

        | ProcessStick ->
            Input.processStick world

        | HidePointer ->
            Game.SetPointerShown false world

        | Click button ->
            Selection.click button world

        | UpdatePicks ->
            match omniBlade with
            | Pick (_, saves) when Simulants.Pick.GetSelected world ->
                Simulants.PickNewGame1.SetVisible (not (saves.Contains Slot1)) world
                Simulants.PickNewGame2.SetVisible (not (saves.Contains Slot2)) world
                Simulants.PickNewGame3.SetVisible (not (saves.Contains Slot3)) world
                Simulants.PickLoadGame1.SetVisible (saves.Contains Slot1) world
                Simulants.PickLoadGame2.SetVisible (saves.Contains Slot2) world
                Simulants.PickLoadGame3.SetVisible (saves.Contains Slot3) world
            | _ -> ()

        | SetField field ->
            Simulants.Field.SetField field world

        | FromFieldToBattle (battleData, prizePool) ->
            let field = Simulants.Field.GetField world
            let playTime = Option.defaultValue field.FieldTime field.FieldSongTimeOpt
            let songTime = field.FieldTime - playTime
            let (battle, field) = Field.commenceBattle songTime battleData prizePool field
            Simulants.Battle.SetBattle battle world
            Simulants.Field.SetField field world

        | FromBattleToField prizePool ->
            let battle = Simulants.Battle.GetBattle world
            let field = Simulants.Field.GetField world
            let field = Field.concludeBattle prizePool battle field
            Simulants.Battle.SetBattle Battle.empty world
            Simulants.Field.SetField field world

        | ConcludeCredits ->
            Simulants.Credits.SetCredits (Credits.make true) world

        | SynchronizeSongVolume ->
            let field = Simulants.Field.GetField world
            World.setMasterSongVolume field.Options.SongVolume world

        | ResetSongVolume ->
            World.setMasterSongVolume Constants.Gameplay.SongVolumeDefault world

        | Exit ->
            if world.Unaccompanied then
                World.exit world

    override this.Render (omniBlade, renderPass, _, world) =

        // point at the pick screen's selection
        match (omniBlade, renderPass) with
        | (Pick (selection, saves), NormalPass) when Simulants.Pick.GetSelected world && Simulants.Pick.GetIdling world ->
            Pointer.render (Game.GetPointerShown world) (getPickButton selection saves) world.UpdateTime world
        | _ -> ()

    override this.Content (omniBlade, _) =
        [Content.screen<ScreenDispatcher> Simulants.Splash.Name omniBlade.IsSplash (Slide (Constants.Gui.Dissolve, Constants.Gui.Splash, None, Simulants.Title)) [] []
         Content.screenWithGroupFromFile<TitleDispatcher> Simulants.Title.Name omniBlade.IsTitle (Dissolve (Constants.Gui.Dissolve, Some Assets.Gui.TitleSong)) Assets.Gui.TitleGroupFilePath [] []
         Content.screen<CreditsDispatcher> Simulants.Credits.Name omniBlade.IsCredits (Dissolve (Constants.Gui.Dissolve, None)) [] []
         Content.screenWithGroupFromFile Simulants.Pick.Name omniBlade.IsPick (Dissolve ({ Constants.Gui.Dissolve with OutgoingTime = 90L }, Some Assets.Gui.TitleSong)) Assets.Gui.PickGroupFilePath [] []
         Content.screenWithGroupFromFile Simulants.Intro.Name omniBlade.IsIntro (Slide (Constants.Intro.Dissolve, Constants.Intro.Splash, Some Assets.Gui.IntroSong, Simulants.Intro2)) Assets.Gui.IntroGroupFilePath [] []
         Content.screenWithGroupFromFile Simulants.Intro2.Name false (Slide (Constants.Intro.Dissolve, Constants.Intro.Splash, Some Assets.Gui.IntroSong, Simulants.Intro3)) Assets.Gui.Intro2GroupFilePath [] []
         Content.screenWithGroupFromFile Simulants.Intro3.Name false (Slide (Constants.Intro.Dissolve, Constants.Intro.Splash, Some Assets.Gui.IntroSong, Simulants.Intro4)) Assets.Gui.Intro3GroupFilePath [] []
         Content.screenWithGroupFromFile Simulants.Intro4.Name false (Slide (Constants.Intro.Dissolve, Constants.Intro.Splash, Some Assets.Gui.IntroSong, Simulants.Intro5)) Assets.Gui.Intro4GroupFilePath [] []
         Content.screenWithGroupFromFile Simulants.Intro5.Name false (Slide (Constants.Intro.Dissolve, Constants.Intro.Splash, Some Assets.Gui.IntroSong, Simulants.Field)) Assets.Gui.Intro5GroupFilePath [] []
         Content.screen<FieldDispatcher> Simulants.Field.Name omniBlade.IsField (Dissolve (Constants.Gui.Dissolve, None)) [] []
         Content.screen<BattleDispatcher> Simulants.Battle.Name omniBlade.IsBattle (Dissolve (Constants.Gui.Dissolve, None)) [] []]
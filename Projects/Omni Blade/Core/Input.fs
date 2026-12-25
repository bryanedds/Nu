// Nu Game Engine.
// Copyright (C) Bryan Edds, 2013-2023.

namespace OmniBlade
open System
open System.Numerics
open Prime
open Nu

[<AutoOpen>]
module InputExtensions =

    type Game with
        member this.GetPointerShown world : bool = this.Get (nameof this.PointerShown) world
        member this.SetPointerShown (value : bool) world = this.Set (nameof this.PointerShown) value world
        member this.PointerShown = lens (nameof this.PointerShown) this this.GetPointerShown this.SetPointerShown
        member this.GetStickDirectionOpt world : Direction option = this.Get (nameof this.StickDirectionOpt) world
        member this.SetStickDirectionOpt (value : Direction option) world = this.Set (nameof this.StickDirectionOpt) value world
        member this.StickDirectionOpt = lens (nameof this.StickDirectionOpt) this this.GetStickDirectionOpt this.SetStickDirectionOpt

    type Screen with
        member this.DirectionEvent = Events.DirectionEvent --> this
        member this.ConfirmEvent = Events.ConfirmEvent --> this
        member this.CancelEvent = Events.CancelEvent --> this
        member this.MenuEvent = Events.MenuEvent --> this
        member this.PartyEvent = Events.PartyEvent --> this
        member this.PageUpEvent = Events.PageUpEvent --> this
        member this.PageDownEvent = Events.PageDownEvent --> this

/// Turning the keyboard and gamepads into the game's own events, raised on the screen that's showing.
[<RequireQualifiedAccess>]
module Input =

    let private getStickAxis value =
        if value >= Constants.Input.StickDeadZone then 1.0f
        elif value <= -Constants.Input.StickDeadZone then -1.0f
        else 0.0f

    /// The direction a movement leans - horizontal first, as the field has always faced the avatar.
    let tryGetDirection (move : Vector3) =
        if move.X > 0.0f then Some Rightward
        elif move.X < 0.0f then Some Leftward
        elif move.Y > 0.0f then Some Upward
        elif move.Y < 0.0f then Some Downward
        else None

    /// Get the movement of the left stick of every gamepad together - each axis -1, 0 or 1.
    let getStickMove world =
        let stick =
            [for index in 0 .. dec (World.getGamepadCount world) do World.getStickLeft index world] |>
            List.fold (fun (sum : Vector2) stick -> sum + stick) v2Zero
        v3 (getStickAxis stick.X) -(getStickAxis stick.Y) 0.0f // stick y leans down

    /// Get the way the player's moving, from the keyboard and every gamepad together - each axis -1, 0 or 1.
    let getMove world =
        let isButtonDown button = Seq.exists (fun index -> World.isButtonDown index button world) (seq { 0 .. dec (World.getGamepadCount world) })
        let isDown direction =
            match direction with
            | Upward -> World.isKeyboardKeyDown KeyboardKey.Up world || World.isKeyboardKeyDown KeyboardKey.W world || isButtonDown ButtonUp
            | Downward -> World.isKeyboardKeyDown KeyboardKey.Down world || World.isKeyboardKeyDown KeyboardKey.S world || isButtonDown ButtonDown
            | Leftward -> World.isKeyboardKeyDown KeyboardKey.Left world || World.isKeyboardKeyDown KeyboardKey.A world || isButtonDown ButtonLeft
            | Rightward -> World.isKeyboardKeyDown KeyboardKey.Right world || World.isKeyboardKeyDown KeyboardKey.D world || isButtonDown ButtonRight
        let getAxis positive negative = (if isDown positive then 1.0f else 0.0f) - (if isDown negative then 1.0f else 0.0f)
        let move = v3 (getAxis Rightward Leftward) (getAxis Upward Downward) 0.0f + getStickMove world
        v3 (Math.Clamp (move.X, -1.0f, 1.0f)) (Math.Clamp (move.Y, -1.0f, 1.0f)) 0.0f

    /// Raise an event on the screen that's showing once it's idling, showing the pointer. It's raised hierarchically so
    /// that it only reaches what was listening beforehand, as what a screen does for it can change while it's handled.
    let private publish (data : 'a) (event : 'a Address) (world : World) =
        if world.TimeAdvancing then
            Game.SetPointerShown true world
            match World.getSelectedScreenOpt world with
            | Some screen when screen.GetIdling world -> World.publishPlus data (event --> screen) [] screen true false world
            | Some _ | None -> ()

    /// Raise what a key's for. Only a direction repeats while its key's held. Alt+enter toggles full screen, so it
    /// doesn't confirm, and shift+tab goes back as page up does rather than to the menu.
    let processKey (keyboardKeyData : KeyboardKeyData) world =
        match keyboardKeyData.KeyboardKey with
        | KeyboardKey.Up | KeyboardKey.W -> publish Upward Events.DirectionEvent world
        | KeyboardKey.Down | KeyboardKey.S -> publish Downward Events.DirectionEvent world
        | KeyboardKey.Left | KeyboardKey.A -> publish Leftward Events.DirectionEvent world
        | KeyboardKey.Right | KeyboardKey.D -> publish Rightward Events.DirectionEvent world
        | _ when keyboardKeyData.Repeated -> ()
        | KeyboardKey.Enter | KeyboardKey.Space -> if not (World.isKeyboardAltDown world) then publish () Events.ConfirmEvent world
        | KeyboardKey.Escape | KeyboardKey.Backspace -> publish () Events.CancelEvent world
        | KeyboardKey.Tab -> publish () (if World.isKeyboardShiftDown world then Events.PageUpEvent else Events.MenuEvent) world
        | KeyboardKey.P -> publish () Events.PartyEvent world
        | KeyboardKey.Q | KeyboardKey.PageUp -> publish () Events.PageUpEvent world
        | KeyboardKey.E | KeyboardKey.PageDown -> publish () Events.PageDownEvent world
        | _ -> ()

    /// Raise what a gamepad button's for.
    let processButton button world =
        match button with
        | ButtonUp -> publish Upward Events.DirectionEvent world
        | ButtonDown -> publish Downward Events.DirectionEvent world
        | ButtonLeft -> publish Leftward Events.DirectionEvent world
        | ButtonRight -> publish Rightward Events.DirectionEvent world
        | ButtonA -> publish () Events.ConfirmEvent world
        | ButtonB -> publish () Events.CancelEvent world
        | ButtonStart -> publish () Events.MenuEvent world
        | ButtonY -> publish () Events.PartyEvent world
        | ButtonL -> publish () Events.PageUpEvent world
        | ButtonR -> publish () Events.PageDownEvent world
        | _ -> ()

    /// Raise a direction each time the left stick's leant a new way.
    let processStick world =
        let directionOpt = tryGetDirection (getStickMove world)
        if directionOpt <> Game.GetStickDirectionOpt world then
            Game.SetStickDirectionOpt directionOpt world
            match directionOpt with
            | Some direction -> publish direction Events.DirectionEvent world
            | None -> ()

/// Moving a selection through a menu's rows and columns.
[<RequireQualifiedAccess>]
module Selection =

    /// Move an index through a count, wrapping at the ends.
    let wrap delta count index =
        if count <= 0 then 0 else ((index + delta) % count + count) % count

    /// How many rows a direction moves, down being forward through a list.
    let rowDelta direction =
        match direction with
        | Upward -> -1
        | Downward -> 1
        | Leftward | Rightward -> 0

    /// How many columns a direction moves.
    let columnDelta direction =
        match direction with
        | Leftward -> -1
        | Rightward -> 1
        | Upward | Downward -> 0

    /// Play the sound of choosing something.
    let playAffirm world =
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.AffirmSound world

    /// Play the sound of choosing something that can't be chosen.
    let playMistake world =
        World.playSound 0.0f 0.0f Constants.Audio.SoundVolumeDefault Assets.Gui.MistakeSound world

    /// Click a button as the mouse would, if it's showing.
    let click (button : Entity) world =
        if button.GetExists world && button.GetVisible world then
            if button.GetEnabled world then
                World.publishPlus () button.ClickEvent [] button true false world
                match button.GetClickSoundOpt world with
                | Some clickSound -> World.playSound 0.0f 0.0f (button.GetClickSoundVolume world) clickSound world
                | None -> ()
            else playMistake world
// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open FSharp.NativeInterop
open SDL
open Prime

/// Describes a mouse button.
type MouseButton =
    | MouseLeft
    | MouseMiddle
    | MouseRight
    | MouseX1
    | MouseX2

    /// Extract the respective event name identifying the given mouse button.
    static member toEventName this =
        match this with
        | MouseLeft -> "Left"
        | MouseMiddle -> "Middle"
        | MouseRight -> "Right"
        | MouseX1 -> "X1"
        | MouseX2 -> "X2"

    /// Extract the respective mouse button identified by the given event name.
    static member ofEventName eventName =
        match eventName with
        | "Left" -> MouseLeft
        | "Middle" -> MouseMiddle
        | "Right" -> MouseRight
        | "X1" -> MouseX1
        | "X2" -> MouseX2
        | _ -> failwithumf ()

/// Describes a source of axis-based input from a gamepad.
type GamepadAxis =
    | StickLeftX
    | StickLeftY
    | StickRightX
    | StickRightY
    | TriggerLeft
    | TriggerRight

    /// Extract the respective name identifying the given gamepad axis.
    static member toEventName this =
        match this with
        | StickLeftX -> nameof StickLeftX
        | StickLeftY -> nameof StickLeftY
        | StickRightX -> nameof StickRightX
        | StickRightY -> nameof StickRightY
        | TriggerLeft -> nameof TriggerLeft
        | TriggerRight -> nameof TriggerRight

    /// Extract the respective gamepad axis identified by the given name.
    static member ofEventName eventName =
        match eventName with
        | nameof StickLeftX -> StickLeftX
        | nameof StickLeftY -> StickLeftY
        | nameof StickRightX -> StickRightX
        | nameof StickRightY -> StickRightY
        | nameof TriggerLeft -> TriggerLeft
        | nameof TriggerRight -> TriggerRight
        | _ -> failwithumf ()

/// Describes a gamepad button.
type GamepadButton =
    | ButtonUp
    | ButtonLeft
    | ButtonDown
    | ButtonRight
    | ButtonA
    | ButtonB
    | ButtonX
    | ButtonY
    | ButtonL
    | ButtonR
    | ButtonSelect
    | ButtonStart

/// Exposes the ongoing state of the mouse.
[<RequireQualifiedAccess>]
module internal MouseState =

    let mutable private MouseButtonStatePrevious : SDL_MouseButtonFlags = LanguagePrimitives.EnumOfValue 0u
    let mutable private MouseButtonStateCurrent : SDL_MouseButtonFlags = LanguagePrimitives.EnumOfValue 0u
    let mutable private MouseButtonStateSimulated : SDL_MouseButtonFlags = LanguagePrimitives.EnumOfValue 0u
    let mutable internal MouseScrollStatePrevious = 0.0f
    let mutable internal MouseScrollStateCurrent = 0.0f

    /// Convert a MouseButton to SDL's representation.
    let internal toSdlButton mouseButton =
        match mouseButton with
        | MouseLeft -> SDLButton.SDL_BUTTON_LEFT
        | MouseMiddle -> SDLButton.SDL_BUTTON_MIDDLE
        | MouseRight -> SDLButton.SDL_BUTTON_RIGHT
        | MouseX1 -> SDLButton.SDL_BUTTON_X1
        | MouseX2 -> SDLButton.SDL_BUTTON_X2

    /// Convert SDL's representation of a mouse button to a MouseButton.
    let internal toNuButton mouseButton =
        match mouseButton with
        | SDLButton.SDL_BUTTON_LEFT -> MouseLeft
        | SDLButton.SDL_BUTTON_MIDDLE -> MouseMiddle
        | SDLButton.SDL_BUTTON_RIGHT -> MouseRight
        | SDLButton.SDL_BUTTON_X1 -> MouseX1
        | SDLButton.SDL_BUTTON_X2 -> MouseX2
        | _ -> failwith "Invalid SDL mouse button."

    /// Convert a MouseButton to SDL's representation.
    let private toSdlButtonFlags mouseButton =
        match mouseButton with
        | MouseLeft -> SDL_MouseButtonFlags.SDL_BUTTON_LMASK
        | MouseMiddle -> SDL_MouseButtonFlags.SDL_BUTTON_MMASK
        | MouseRight -> SDL_MouseButtonFlags.SDL_BUTTON_RMASK
        | MouseX1 -> SDL_MouseButtonFlags.SDL_BUTTON_X1MASK
        | MouseX2 -> SDL_MouseButtonFlags.SDL_BUTTON_X2MASK

    /// Update the current mouse state from SDL.
    let internal update () =
        
        // update button state
        MouseButtonStatePrevious <- MouseButtonStateCurrent
        let sdlMouseButtonState = SDL3.SDL_GetMouseState (NativePtr.nullPtr, NativePtr.nullPtr)
        MouseButtonStateCurrent <- sdlMouseButtonState ||| MouseButtonStateSimulated // NOTE: SDL omits pushed events.

        // update scroll state
        MouseScrollStatePrevious <- MouseScrollStateCurrent

    /// Get the position of the mouse in SDL terms (IE, not accounting for pixel density).
    let internal getPositionSdl () =
        let mutable x, y = 0.0f, 0.0f
        SDL3.SDL_GetMouseState (&&x, &&y) |> ignore<SDL_MouseButtonFlags>
        v2 x y

    /// Set the position of the mouse within the given window in SDL terms (IE, not accounting for pixel density).
    let internal setPositionSdl (window : SDL_Window nativeptr) (position : Vector2) =
        SDL3.SDL_WarpMouseInWindow (window, position.X, position.Y)

    /// Hold or release the given mouse button in simulation, as pushed to SDL's event queue, from the next update.
    let internal setButtonSimulated mouseButton down =
        let sdlMouseButton = toSdlButtonFlags mouseButton
        MouseButtonStateSimulated <-
            if down
            then MouseButtonStateSimulated ||| sdlMouseButton
            else MouseButtonStateSimulated &&& ~~~sdlMouseButton

    /// Get the mouse buttons held in simulation.
    let internal getButtonsSimulated () =
        [MouseLeft; MouseMiddle; MouseRight; MouseX1; MouseX2]
        |> List.filter (fun mouseButton -> MouseButtonStateSimulated &&& toSdlButtonFlags mouseButton <> LanguagePrimitives.EnumOfValue 0u)

    /// Get the scroll of the mouse.
    let internal getScroll () =
        MouseScrollStateCurrent

    /// Check that the given mouse button is down.
    let internal isButtonDown mouseButton =
        let sdlMouseButton = toSdlButtonFlags mouseButton
        MouseButtonStateCurrent &&& sdlMouseButton <> LanguagePrimitives.EnumOfValue 0u

    /// Check that the given mouse button is up.
    let internal isButtonUp mouseButton =
        not (isButtonDown mouseButton)

    /// Check that the given mouse button was just pressed.
    let internal isButtonPressed mouseButton =
        let sdlMouseButton = toSdlButtonFlags mouseButton
        (MouseButtonStatePrevious &&& sdlMouseButton = LanguagePrimitives.EnumOfValue 0u) &&
        (MouseButtonStateCurrent &&& sdlMouseButton <> LanguagePrimitives.EnumOfValue 0u)

    /// Check that the given mouse button was just released.
    let internal isButtonReleased mouseButton =
        let sdlMouseButton = toSdlButtonFlags mouseButton
        (MouseButtonStatePrevious &&& sdlMouseButton <> LanguagePrimitives.EnumOfValue 0u) &&
        (MouseButtonStateCurrent &&& sdlMouseButton = LanguagePrimitives.EnumOfValue 0u)

    /// Get how much the mouse has just scrolled.
    let internal getScrolled () =
        MouseScrollStateCurrent - MouseScrollStatePrevious

    /// Check that the mouse has just scrolled up.
    let internal isScrolledUp () =
        MouseScrollStateCurrent - MouseScrollStatePrevious > 0.0f

    /// Check that the mouse has just scrolled down.
    let internal isScrolledDown () =
        MouseScrollStateCurrent - MouseScrollStatePrevious < 0.0f

/// Exposes the ongoing state of the keyboard.
[<RequireQualifiedAccess>]
module internal KeyboardState =
    
    let mutable private KeysCount = 0
    let mutable private KeyboardStatePrevious = Array.empty
    let mutable private KeyboardStateCurrent = Array.empty
    let private KeysSimulated = Collections.Generic.HashSet<int> ()

    /// Update the current keyboard state from SDL.
    let internal update () =

        // move keyboard state current to previous
        if KeyboardStatePrevious.Length <> KeyboardStateCurrent.Length
        then KeyboardStatePrevious <- Array.copy KeyboardStateCurrent
        else KeyboardStateCurrent.CopyTo (KeyboardStatePrevious.AsSpan ())

        // get current keyboard state
        let oldKeysCount = KeysCount
        let keyboardStatePtr = SDL3.SDL_GetKeyboardState &&KeysCount
        if oldKeysCount <> KeysCount then KeyboardStateCurrent <- Array.zeroCreate KeysCount
        Span(NativePtr.toVoidPtr keyboardStatePtr, KeysCount).CopyTo(KeyboardStateCurrent.AsSpan ())

        // hold simulated keys since SDL's state omits pushed events
        for key in KeysSimulated do
            if key < KeysCount then
                KeyboardStateCurrent[key] <- true

    /// Hold or release the given keyboard key in simulation, as pushed to SDL's event queue, from the next update.
    let internal setKeySimulated (key : KeyboardKey) down =
        if down
        then KeysSimulated.Add (int key) |> ignore<bool>
        else KeysSimulated.Remove (int key) |> ignore<bool>

    /// Get the keyboard keys held in simulation.
    let internal getKeysSimulated () =
        [for key in KeysSimulated do enum<KeyboardKey> key]

    /// Get the modifier keys held in simulation in SDL's representation.
    let internal getModSimulated () =
        let mutable modState = SDL_Keymod.SDL_KMOD_NONE
        for key in KeysSimulated do
            match enum<KeyboardKey> key with
            | KeyboardKey.LCtrl -> modState <- modState ||| SDL_Keymod.SDL_KMOD_LCTRL
            | KeyboardKey.RCtrl -> modState <- modState ||| SDL_Keymod.SDL_KMOD_RCTRL
            | KeyboardKey.LShift -> modState <- modState ||| SDL_Keymod.SDL_KMOD_LSHIFT
            | KeyboardKey.RShift -> modState <- modState ||| SDL_Keymod.SDL_KMOD_RSHIFT
            | KeyboardKey.LAlt -> modState <- modState ||| SDL_Keymod.SDL_KMOD_LALT
            | KeyboardKey.RAlt -> modState <- modState ||| SDL_Keymod.SDL_KMOD_RALT
            | KeyboardKey.LGui -> modState <- modState ||| SDL_Keymod.SDL_KMOD_LGUI
            | KeyboardKey.RGui -> modState <- modState ||| SDL_Keymod.SDL_KMOD_RGUI
            | _ -> ()
        modState

    /// Get the modifier keys held, by the user or in simulation, in SDL's representation.
    let internal getModState () =
        SDL3.SDL_GetModState () ||| getModSimulated () // NOTE: SDL omits pushed events.

    /// Check that the given keyboard key is down.
    let internal isKeyDown (key : KeyboardKey) =
        match KeyboardStateCurrent with
        | [||] -> false
        | keyboardState -> keyboardState[int key]

    /// Check that the given keyboard key is up.
    let internal isKeyUp (key : KeyboardKey) =
        match KeyboardStateCurrent with
        | [||] -> false
        | keyboardState -> not keyboardState[int key]

    /// Check that the given keyboard key was just pressed.
    let internal isKeyPressed key =
        match KeyboardStateCurrent with
        | [||] -> false
        | keyboardState ->
            keyboardState[int key] &&
            match KeyboardStatePrevious with
            | [||] -> false
            | keyboardState -> not keyboardState[int key]

    /// Check that the given keyboard key was just released.
    let internal isKeyReleased key =
        match KeyboardStateCurrent with
        | [||] -> false
        | keyboardState ->
            not keyboardState[int key] &&
            match KeyboardStatePrevious with
            | [||] -> false
            | keyboardState -> keyboardState[int key]

    /// Check that either enter key is down.
    let internal isEnterDown () =
        isKeyDown KeyboardKey.KpEnter ||
        isKeyDown KeyboardKey.Enter

    /// Check that either enter key is up.
    let internal isEnterUp () =
        isKeyUp KeyboardKey.KpEnter ||
        isKeyUp KeyboardKey.Enter

    /// Check that either enter key was just pressed.
    let internal isEnterPressed () =
        isKeyPressed KeyboardKey.KpEnter ||
        isKeyPressed KeyboardKey.Enter

    /// Check that either enter key was just released.
    let internal isEnterReleased () =
        isKeyReleased KeyboardKey.KpEnter ||
        isKeyReleased KeyboardKey.Enter

    /// Check that either ctrl key is down.
    let internal isCtrlDown () =
        getModState () &&& SDL_Keymod.SDL_KMOD_CTRL <> SDL_Keymod.SDL_KMOD_NONE

    /// Check that both ctrl keys are up.
    let internal isCtrlUp () =
        not (isCtrlDown ())

    /// Check that either alt key is down.
    let internal isAltDown () =
        getModState () &&& SDL_Keymod.SDL_KMOD_ALT <> SDL_Keymod.SDL_KMOD_NONE

    /// Check that both alt keys are up.
    let internal isAltUp () =
        not (isAltDown ())

    /// Check that either shift key is down.
    let internal isShiftDown () =
        getModState () &&& SDL_Keymod.SDL_KMOD_SHIFT <> SDL_Keymod.SDL_KMOD_NONE

    /// Check that both shift keys are up.
    let internal isShiftUp () =
        not (isShiftDown ())

    /// Check that num lock is active.
    let internal isNumLocked () =
        SDL3.SDL_GetModState () &&& SDL_Keymod.SDL_KMOD_NUM <> SDL_Keymod.SDL_KMOD_NONE

/// Exposes the ongoing state of gamepads.
[<RequireQualifiedAccess>]
module GamepadState =

    let mutable private Gamepads : SDL_Gamepad nativeptr array = [||]
    let mutable private GamepadButtonStatesPrevious : uint array = [||] // a bit for each SDL button of each gamepad
    let mutable private GamepadButtonStatesCurrent : uint array = [||]

    /// Get the number of open gamepads.
    let internal getGamepadCount () =
        Array.length Gamepads

    /// Attempt to get the polling index of the open gamepad with the given SDL joystick instance id.
    let internal tryGetIndex (joystickId : SDL_JoystickID) =
        Array.tryFindIndex (fun gamepad -> SDL3.SDL_GetGamepadID gamepad = joystickId) Gamepads

    /// Open the gamepad with the given SDL joystick instance id, if it isn't already open.
    /// NOTE: SDL also reports gamepads that were connected at start up as added, hence the check.
    let internal add (joystickId : SDL_JoystickID) =
        if (tryGetIndex joystickId).IsNone then
            let gamepad = SDL3.SDL_OpenGamepad joystickId
            if NativePtr.notNullPtr gamepad then
                Gamepads <- Array.append Gamepads [|gamepad|]
                GamepadButtonStatesPrevious <- Array.append GamepadButtonStatesPrevious [|0u|]
                GamepadButtonStatesCurrent <- Array.append GamepadButtonStatesCurrent [|0u|]
            else Log.info ("Could not open gamepad due to: " + SDL3.SDL_GetError ())

    /// Close the gamepad with the given SDL joystick instance id, if it's open.
    /// NOTE: any gamepads after it move down an index.
    let internal remove (joystickId : SDL_JoystickID) =
        match tryGetIndex joystickId with
        | Some index ->
            SDL3.SDL_CloseGamepad Gamepads[index]
            Gamepads <- Array.removeAt index Gamepads
            GamepadButtonStatesPrevious <- Array.removeAt index GamepadButtonStatesPrevious
            GamepadButtonStatesCurrent <- Array.removeAt index GamepadButtonStatesCurrent
        | None -> ()

    /// Initialize gamepad state.
    let internal init () =
        Gamepads <- [||]
        GamepadButtonStatesPrevious <- [||]
        GamepadButtonStatesCurrent <- [||]
        use joystickIds = SDL3.SDL_GetGamepads ()
        for i in 0 .. dec joystickIds.Count do add joystickIds[i]

    /// Update the current gamepad button states from SDL.
    let internal update () =
        for i in 0 .. dec Gamepads.Length do
            let mutable buttonState = 0u
            for j in 0 .. dec (int SDL_GamepadButton.SDL_GAMEPAD_BUTTON_COUNT) do
                if SDL3.SDL_GetGamepadButton (Gamepads[i], enum<SDL_GamepadButton> j) |> SDLBool.op_Implicit then
                    buttonState <- buttonState ||| (1u <<< j)
            GamepadButtonStatesPrevious[i] <- GamepadButtonStatesCurrent[i]
            GamepadButtonStatesCurrent[i] <- buttonState

    /// Convert an SDL gamepad axis to a GamepadAxis.
    let internal toNuAxis axis =
        match axis with
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTX -> StickLeftX
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTY -> StickLeftY
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTX -> StickRightX
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTY -> StickRightY
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFT_TRIGGER -> TriggerLeft
        | SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHT_TRIGGER -> TriggerRight
        | _ -> failwith "Invalid SDL gamepad axis."

    /// Convert a GamepadAxis to SDL's representation.
    let internal toSdlAxis axis =
        match axis with
        | StickLeftX -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTX
        | StickLeftY -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTY
        | StickRightX -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTX
        | StickRightY -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTY
        | TriggerLeft -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFT_TRIGGER
        | TriggerRight -> SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHT_TRIGGER

    /// Convert a GamepadButton to SDL's representation.
    let internal toSdlButton gamepadButton =
        match gamepadButton with
        | ButtonUp -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_UP
        | ButtonRight -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_RIGHT
        | ButtonDown -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_DOWN
        | ButtonLeft -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_LEFT
        | ButtonA -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_SOUTH
        | ButtonB -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_EAST
        | ButtonX -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_WEST
        | ButtonY -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_NORTH
        | ButtonL -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_LEFT_SHOULDER
        | ButtonR -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER
        | ButtonSelect -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_BACK
        | ButtonStart -> SDL_GamepadButton.SDL_GAMEPAD_BUTTON_START

    /// Try to convert SDL's representation of a gamepad button to a GamepadButton.
    let internal tryToNuButton gamepadButton =
        match gamepadButton with
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_UP -> Some ButtonUp
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_RIGHT -> Some ButtonRight
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_DOWN -> Some ButtonDown
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_DPAD_LEFT -> Some ButtonLeft
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_SOUTH -> Some ButtonA
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_EAST -> Some ButtonB
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_WEST -> Some ButtonX
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_NORTH -> Some ButtonY
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_LEFT_SHOULDER -> Some ButtonL
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER -> Some ButtonR
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_BACK -> Some ButtonSelect
        | SDL_GamepadButton.SDL_GAMEPAD_BUTTON_START -> Some ButtonStart
        | _ -> None

    /// Convert an SDL gamepad axis value to a float in the range -1.0f to 1.0f.
    let internal toNuAxisValue (axisValue : int16) =
        if axisValue >= 0s
        then single axisValue / single Int16.MaxValue
        else single axisValue / single Int16.MinValue |> negate

    /// Get the given gamepad's left joystick axes.
    let internal getStickLeft index =
        match Array.tryItem index Gamepads with
        | Some gamepad ->
            let x = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTX)
            let y = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFTY)
            v2 (toNuAxisValue x) (toNuAxisValue y)
        | None -> v2Zero

    /// Get the given gamepad's right joystick axes.
    let internal getStickRight index =
        match Array.tryItem index Gamepads with
        | Some gamepad ->
            let x = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTX)
            let y = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHTY)
            v2 (toNuAxisValue x) (toNuAxisValue y)
        | None -> v2Zero

    /// Get the given gamepad's left trigger axis.
    let internal getTriggerLeft index =
        match Array.tryItem index Gamepads with
        | Some gamepad ->
            let value = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_LEFT_TRIGGER)
            toNuAxisValue value
        | None -> 0.0f

    /// Get the given gamepad's right trigger axis.
    let internal getTriggerRight index =
        match Array.tryItem index Gamepads with
        | Some gamepad ->
            let value = SDL3.SDL_GetGamepadAxis (gamepad, SDL_GamepadAxis.SDL_GAMEPAD_AXIS_RIGHT_TRIGGER)
            toNuAxisValue value
        | None -> 0.0f

    /// Check that the given gamepad's button is down.
    let internal isButtonDown index button =
        let sdlButton = toSdlButton button
        match Array.tryItem index Gamepads with
        | Some gamepad -> SDL3.SDL_GetGamepadButton (gamepad, sdlButton)
        | None -> false

    /// Check that the given gamepad's button was just pressed.
    let internal isButtonPressed index button =
        let buttonFlag = 1u <<< int (toSdlButton button)
        match (Array.tryItem index GamepadButtonStatesPrevious, Array.tryItem index GamepadButtonStatesCurrent) with
        | (Some previous, Some current) -> previous &&& buttonFlag = 0u && current &&& buttonFlag <> 0u
        | (_, _) -> false

    /// Check that the given gamepad's button was just released.
    let internal isButtonReleased index button =
        let buttonFlag = 1u <<< int (toSdlButton button)
        match (Array.tryItem index GamepadButtonStatesPrevious, Array.tryItem index GamepadButtonStatesCurrent) with
        | (Some previous, Some current) -> previous &&& buttonFlag <> 0u && current &&& buttonFlag = 0u
        | (_, _) -> false
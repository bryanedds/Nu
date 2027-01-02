// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Numerics
open System.Threading
open SDL
open ImGuiNET
open Prime

/// Internal function definitions for the world (2/2).
[<RequireQualifiedAccess>]
module internal WorldModuleInternal2 =

    (* Transition Values *)
    let internal ScreenTransitionMouseLeftId = Gen.id64
    let internal ScreenTransitionMouseMiddleId = Gen.id64
    let internal ScreenTransitionMouseRightId = Gen.id64
    let internal ScreenTransitionMouseX1Id = Gen.id64
    let internal ScreenTransitionMouseX2Id = Gen.id64
    let internal ScreenTransitionKeyboardKeyId = Gen.id64

    (* Cached Collections *)
    let internal EntitiesCached = List<Entity> ()
    let internal HashSet2dNormalCached = HashSet (QuadelementEqualityComparer ())
    let internal HashSet3dNormalCached = HashSet (OctelementEqualityComparer ())
    let internal HashSet3dCascadeCached = HashSet (OctelementEqualityComparer ())
    let internal HashSet3dShadowFaceCached = HashSet (OctelementEqualityComparer ())

    (* Shadow Cascades *)
    let internal ShadowCascadeRadii = Array.zeroCreate<single> (Constants.Render.ShadowCascadesMax * Constants.Render.ShadowCascadeLevels)

    (* Frame Pacing *)
    let mutable internal FramePaceIssues = 0
    let mutable internal FramePaceChecks = 0

    (* Cached ImSim Collections *)
    let internal ImSimSimulantComparer = Comparer<int64 * Simulant>.Create (fun (a, _) (b, _) -> a.CompareTo b)
    let internal ImSimSimulantsToDestroy = List ()

/// Universal function definitions for the world (2/4).
[<AutoOpen>]
module WorldModule2 =

    type World with
    
        /// Set whether world time is advancing (not halted).
        static member setTimeAdvancing advancing (world : World) =
            World.mapAmbientState (AmbientState.setTimeAdvancing advancing) world
    
        /// Set whether world time is halted (not advancing).
        static member setTimeHalted halted (world : World) =
            World.mapAmbientState (AmbientState.setTimeAdvancing (not halted)) world

        /// Get the override for the rate at which world time proceeds.
        static member getTickDeltaOverride (world : World) =
            AmbientState.getTickDeltaOverride world.AmbientState

        /// Set the override for the rate at which world time proceeds.
        static member setTickDeltaOverride tickDeltaOverride (world : World) =
            World.mapAmbientState (AmbientState.setTickDeltaOverride tickDeltaOverride) world

        /// Select the given screen without transitioning, even if another transition is taking place.
        static member internal selectScreenOpt transitionStateAndScreenOpt world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen ->
                let deselecting =
                    match transitionStateAndScreenOpt with
                    | Some (_, screen) when selectedScreen = screen -> false
                    | Some _ | None -> true
                if deselecting then
                    let eventTrace = EventTrace.debug "World" "selectScreen" "Deselecting" EventTrace.empty
                    World.publishPlus () selectedScreen.DeselectingEvent eventTrace selectedScreen false false world
            | None -> ()
            match transitionStateAndScreenOpt with
            | Some (transitionState, screen) ->
                match World.getSelectedScreenOpt world with
                | Some selectedScreen ->
                    let select =
                        match transitionStateAndScreenOpt with
                        | Some (_, screen) when selectedScreen = screen -> false
                        | Some _ | None -> true
                    if select then
                        World.setSelectedScreen screen world
                        let eventTrace = EventTrace.debug "World" "selectScreen" "Select" EventTrace.empty
                        World.publishPlus () screen.SelectEvent eventTrace screen false false world
                        let eventTrace = EventTrace.debug "World" "selectScreen" "PostSelect" EventTrace.empty
                        World.publishPlus (Some screen) Nu.Game.Handle.PostSelectEvent eventTrace screen false false world
                | None ->
                    World.setSelectedScreen screen world
                    let eventTrace = EventTrace.debug "World" "selectScreen" "Select" EventTrace.empty
                    World.publishPlus () screen.SelectEvent eventTrace screen false false world
                    let eventTrace = EventTrace.debug "World" "selectScreen" "PostSelect" EventTrace.empty
                    World.publishPlus (Some screen) Nu.Game.Handle.PostSelectEvent eventTrace screen false false world
                World.setScreenTransitionStatePlus transitionState screen world
            | None -> World.setSelectedScreenOpt None world

        /// Select the given screen without transitioning, even if another transition is taking place.
        static member selectScreen transitionState screen world =
            World.selectScreenOpt (Some (transitionState, screen)) world

        /// Try to check that the selected screen is idling; that is, neither transitioning in or out via another
        /// screen.
        static member tryGetSelectedScreenIdling world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen -> Some (selectedScreen.GetIdling world)
            | None -> None

        /// Try to check that the selected screen is transitioning.
        static member tryGetSelectedScreenTransitioning world =
            Option.map not (World.tryGetSelectedScreenIdling world)

        /// Check that the selected screen is idling; that is, neither transitioning in or out via another screen
        /// (failing with an exception if no screen is selected).
        static member getSelectedScreenIdling world =
            match World.tryGetSelectedScreenIdling world with
            | Some answer -> answer
            | None -> failwith "Cannot query state of non-existent selected screen."

        /// Check that the selected screen is transitioning (failing with an exception if no screen is selected).
        static member getSelectedScreenTransitioning world =
            not (World.getSelectedScreenIdling world)

        /// Set screen transition state, enabling or disabling input events respectively.
        static member private setScreenTransitionStatePlus (state : TransitionState) (screen : Screen) world =
            match state with
            | IncomingState _ | OutgoingState _ ->
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionMouseLeftId World.handleAsSwallow (stoa<MouseButtonData> ("Mouse/Left/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionMouseMiddleId World.handleAsSwallow (stoa<MouseButtonData> ("Mouse/Middle/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionMouseRightId World.handleAsSwallow (stoa<MouseButtonData> ("Mouse/Right/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionMouseX1Id World.handleAsSwallow (stoa<MouseButtonData> ("Mouse/X1/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionMouseX2Id World.handleAsSwallow (stoa<MouseButtonData> ("Mouse/X2/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
                World.subscribeLambdaPlus WorldModuleInternal2.ScreenTransitionKeyboardKeyId World.handleAsSwallow (stoa<KeyboardKeyData> ("KeyboardKey/" + Constants.Address.WildcardName + "/Event/Game")) Nu.Game.Handle world |> ignore
            | IdlingState _ -> ()
            screen.SetTransitionState state world
            match screen.GetTransitionState world with
            | IdlingState _ ->
                World.unsubscribe WorldModuleInternal2.ScreenTransitionMouseLeftId world
                World.unsubscribe WorldModuleInternal2.ScreenTransitionMouseMiddleId world
                World.unsubscribe WorldModuleInternal2.ScreenTransitionMouseRightId world
                World.unsubscribe WorldModuleInternal2.ScreenTransitionMouseX1Id world
                World.unsubscribe WorldModuleInternal2.ScreenTransitionMouseX2Id world
                World.unsubscribe WorldModuleInternal2.ScreenTransitionKeyboardKeyId world
            | IncomingState _ | OutgoingState _ -> ()

        static member private updateScreenTransition3 transitionType (selectedScreen : Screen) world =
            let transition =
                match transitionType with
                | Incoming -> selectedScreen.GetIncoming world
                | Outgoing -> selectedScreen.GetOutgoing world
            let transitionTime = (selectedScreen.GetTransitionState world).TransitionTime
            match (transitionTime, transition.TransitionLifeTime) with
            | (TickTime time, TickTime lifeTime) ->
                let localTime = world.TickTime - time
                localTime - world.TickDelta * 2L >= lifeTime
            | (UpdateTime time, UpdateTime lifeTime) ->
                let localTime = world.UpdateTime - time
                localTime - 2L >= lifeTime
            | (_, _) -> failwithumf ()

        static member private updateScreenIdling3 transitionTime slide (_ : Screen) (world : World) =
            match (transitionTime, slide.IdlingTime) with
            | (TickTime time, TickTime lifeTime) ->
                let localTime = world.TickTime - time
                localTime - world.TickDelta * 2L >= lifeTime
            | (UpdateTime time, UpdateTime lifeTime) ->
                let localTime = world.UpdateTime - time
                localTime - 2L >= lifeTime
            | (_, _) -> failwithumf ()

        static member private updateScreenIncoming transitionTime (selectedScreen : Screen) (world : World) =
            if world.Alive then
                if transitionTime = world.UnscaledTime then
                    let eventTrace = EventTrace.debug "World" "updateScreenIncoming" "IncomingStart" EventTrace.empty
                    World.publishPlus () selectedScreen.IncomingStartEvent eventTrace selectedScreen false false world
                    match (selectedScreen.GetIncoming world).SongOpt with
                    | Some playSong ->
                        match World.getSongOpt world with
                        | Some song when song.Song = playSong.Song -> () // do nothing when song is the same
                        | _ -> World.playSong playSong.FadeInTime playSong.FadeOutTime GameTime.zero playSong.RepeatLimitOpt playSong.Volume playSong.Song world // play song when song is different
                    | None -> ()
                if world.Alive then
                    if World.updateScreenTransition3 Incoming selectedScreen world then
                        let eventTrace = EventTrace.debug "World" "updateScreenIncoming" "IncomingFinish" EventTrace.empty
                        World.setScreenTransitionStatePlus (IdlingState world.UnscaledTime) selectedScreen world
                        World.publishPlus () selectedScreen.IncomingFinishEvent eventTrace selectedScreen false false world

        static member internal updateScreenIdling transitionTime (selectedScreen : Screen) (world : World) =
            if world.Alive then
                if world.Accompanied && world.TimeHalted && not world.TimeAdvancementCleared then // special case to play song when time halted in editor
                    match (selectedScreen.GetIncoming world).SongOpt with
                    | Some playSong ->
                        match World.getSongOpt world with
                        | Some song when song.Song = playSong.Song -> () // do nothing when song is the same
                        | _ -> World.playSong playSong.FadeInTime playSong.FadeOutTime GameTime.zero playSong.RepeatLimitOpt playSong.Volume playSong.Song world // play song when song is different
                    | None -> ()
                match selectedScreen.GetSlideOpt world with
                | Some slide ->
                    // slide-specific behavior currently has to ignore desired screen in order to work. However, we
                    // special case it here to pay attention to desired screen when it is a non-slide screen (IE, not
                    // executing a series of slides). Additionally, to keep this hack's implementation self-contained,
                    // we use a special case to quick cut when halted in the editor.
                    if World.updateScreenIdling3 transitionTime slide selectedScreen world then
                        let transitionTime = world.UnscaledTime
                        World.setScreenTransitionStatePlus (OutgoingState transitionTime) selectedScreen world
                        World.updateScreenOutgoing transitionTime selectedScreen world
                | None -> ()

        static member private updateScreenOutgoing transitionTime (selectedScreen : Screen) (world : World) =
            if transitionTime = world.UnscaledTime then
                let incoming = selectedScreen.GetIncoming world
                let outgoing = selectedScreen.GetOutgoing world
                match outgoing.SongOpt with
                | Some playSong ->
                    let destinationOpt =
                        match selectedScreen.GetSlideOpt world with
                        | Some slide -> Some slide.Destination
                        | None ->
                            match World.getScreenTransitionDestinationOpt world with
                            | Some destination -> Some destination
                            | None -> None
                    match destinationOpt with
                    | Some destination ->
                        match (incoming.SongOpt, (destination.GetIncoming world).SongOpt) with
                        | (Some song, Some song2) when song.Song = song2.Song -> () // do nothing when song is the same
                        | (None, None) -> () // do nothing when neither plays a song (allowing manual control)
                        | (_, _) -> World.fadeOutSong playSong.FadeOutTime world // fade out when song is different
                    | None ->
                        match incoming.SongOpt with
                        | Some _ -> World.fadeOutSong playSong.FadeOutTime world
                        | None -> ()
                | None -> ()
                let eventTrace = EventTrace.debug "World" "updateScreenTransition" "OutgoingStart" EventTrace.empty
                World.publishPlus () selectedScreen.OutgoingStartEvent eventTrace selectedScreen false false world
            if world.Alive then
                if World.updateScreenTransition3 Outgoing selectedScreen world then
                    let transitionTime = world.UnscaledTime
                    World.setScreenTransitionStatePlus (IdlingState transitionTime) selectedScreen world
                    World.updateScreenIdling transitionTime selectedScreen world
                    if world.Alive then
                        let eventTrace = EventTrace.debug "World" "updateScreenOutgoing" "OutgoingFinish" EventTrace.empty
                        World.publishPlus () selectedScreen.OutgoingFinishEvent eventTrace selectedScreen false false world
                    if world.Alive then
                        let destinationOpt =
                            match selectedScreen.GetSlideOpt world with
                            | Some slide -> Some slide.Destination
                            | None ->
                                match World.getScreenTransitionDestinationOpt world with
                                | Some destination -> Some destination
                                | None -> None
                        match destinationOpt with
                        | Some destination ->
                            if destination <> selectedScreen then
                                let transitionTime = world.UnscaledTime
                                World.selectScreen (IncomingState transitionTime) destination world
                                World.updateScreenIncoming transitionTime destination world
                        | None -> World.selectScreenOpt None world

        static member private updateScreenTransition world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen ->
                match selectedScreen.GetTransitionState world with
                | IncomingState transitionTime -> World.updateScreenIncoming transitionTime selectedScreen world
                | IdlingState transitionTime -> World.updateScreenIdling transitionTime selectedScreen world
                | OutgoingState transitionTime -> World.updateScreenOutgoing transitionTime selectedScreen world
            | None -> ()

        static member private updateScreenSongRequest world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen ->
                match World.getScreenSongRequest selectedScreen world with
                | RequestSong song ->
                    match World.getSongOpt world with
                    | Some current ->
                        if  current.FadeInTime <> song.FadeInTime ||
                            current.FadeOutTime <> song.FadeOutTime ||
                            current.StartTime <> song.StartTime ||
                            current.RepeatLimitOpt <> song.RepeatLimitOpt ||
                            current.Song <> song.Song then
                            World.playSong song.FadeInTime song.FadeOutTime song.StartTime song.RepeatLimitOpt song.Volume song.Song world
                        elif current.Volume <> song.Volume then
                            World.setSongVolume song.Volume world
                    | None -> World.playSong song.FadeInTime song.FadeOutTime song.StartTime song.RepeatLimitOpt song.Volume song.Song world
                | RequestFadeOut fadeOutTime -> if not (World.getSongFadingOut world) then World.fadeOutSong fadeOutTime world
                | RequestSilence -> World.stopSong world
                | RequestIgnore -> ()
            | None -> ()

        static member private processScreenTransitioning world =
            World.updateScreenTransition world
            World.updateScreenSongRequest world

        /// Try to transition to the given screen if no other transition is in progress.
        static member tryTransitionScreen destination world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen ->
                if  selectedScreen <> destination &&
                    not (World.getSelectedScreenTransitioning world) then
                    let transitionTime = world.UnscaledTime
                    World.setScreenTransitionDestinationOpt (Some destination) world
                    World.setScreenTransitionStatePlus (OutgoingState transitionTime) selectedScreen world
                    World.updateScreenOutgoing transitionTime selectedScreen world
                    true
                else false
            | None ->
                let transitionTime = world.UnscaledTime
                World.setScreenTransitionStatePlus (IncomingState transitionTime) destination world
                World.setSelectedScreen destination world
                let eventTrace = EventTrace.debug "World" "selectScreen" "Select" EventTrace.empty
                World.publishPlus () destination.SelectEvent eventTrace destination false false world
                let eventTrace = EventTrace.debug "World" "selectScreen" "PostSelect" EventTrace.empty
                World.publishPlus (Some destination) Nu.Game.Handle.PostSelectEvent eventTrace destination false false world
                World.updateScreenIncoming transitionTime destination world
                true

        /// Transition to the given screen.
        static member transitionScreen destination world =
            World.tryTransitionScreen destination world |> ignore<bool>

        static member internal beginScreenPlus10<'d, 'r when 'd :> ScreenDispatcher> (zero : 'r) init name select behavior groupFilePathOpt (args : Screen ArgImSim seq) (world : World) : SelectionEventData FQueue * 'r =
            Address.assertIdentifierName name
            if world.ContextImSim.Names.Length <> 1 then raise (InvalidOperationException "ImSim screen declared outside of valid ImSim context (must be called in a Game context).")
            let screenAddress = Address.makeFromArray (Array.add name world.ContextImSim.Names)
            World.setContext screenAddress world
            let screen = Nu.Screen screenAddress
            let screenCreation = not (screen.GetExists world)
            let initializing =
                match world.SimulantJournals.TryGetValue screen.ScreenAddress with
                | (true, screenImSim) -> World.utilizeSimulantInJournal screen.ScreenAddress screenImSim world; false
                | (false, _) ->

                    // init subscriptions _before_ potentially creating screen
                    World.addSimulantJournal screen.ScreenAddress { SimulantInitializing = true; SimulantUtilized = true; InitializationTime = Core.getTimeStampUnique (); Result = (FQueue.empty<SelectionEventData>, zero) } world
                    let mapFstResult (mapper : SelectionEventData FQueue -> SelectionEventData FQueue) world =
                        let mapScreenImSim screenImSim =
                            let (screenResult, userResult) = screenImSim.Result :?> SelectionEventData FQueue * 'r
                            { screenImSim with Result = (mapper screenResult, userResult) }
                        World.tryMapSimulantJournal mapScreenImSim screen.ScreenAddress world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj Select) world; Cascade) screen.SelectEvent screen world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj IncomingStart) world; Cascade) screen.IncomingStartEvent screen world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj IncomingFinish) world; Cascade) screen.IncomingFinishEvent screen world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj OutgoingStart) world; Cascade) screen.OutgoingStartEvent screen world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj OutgoingFinish) world; Cascade) screen.OutgoingFinishEvent screen world
                    World.monitorLambda (fun _ world -> mapFstResult (FQueue.conj Deselecting) world; Cascade) screen.DeselectingEvent screen world
                    let mapSndResult (mapper : 'r -> 'r) world =
                        let mapScreenImSim screenImSim =
                            let (screenResult, userResult) = screenImSim.Result :?> SelectionEventData FQueue * 'r
                            { screenImSim with Result = (screenResult, mapper userResult) }
                        World.tryMapSimulantJournal mapScreenImSim screen.ScreenAddress world
                    init mapSndResult screen world

                    // create screen only when needed
                    if screenCreation then
                        World.createScreen4 typeof<'d>.Name (Some name) world |> ignore<Screen>
                        match groupFilePathOpt with
                        | Some groupFilePath -> World.readGroupFromFile groupFilePath None screen world |> ignore<Group>
                        | None -> ()
                        World.setScreenProtection DeclarativeProtection screen world |> ignore<bool>

                    // fin
                    true
                    
            let initializing = initializing || Initializing
            let reinitializing = initializing || Reinitializing
            for arg in args do
                if (match arg.ArgType with
                    | InitializingArg -> initializing
                    | ReinitializingArg -> reinitializing
                    | DynamicArg -> true) && screen.GetExists world then
                    screen.TrySetProperty arg.ArgLens.Name { PropertyType = arg.ArgLens.Type; PropertyValue = arg.ArgValue } world |> ignore
            if reinitializing && screen.GetExists world then
                World.applyScreenBehavior World.setScreenSlide behavior screen world
            if screenCreation && screen.GetExists world then
                WorldModuleInternal.tryProcessScreen true screen world
            if screen.GetExists world && select && not (Option.contains screen (World.getSelectedScreenOpt world)) then
                if world.Accompanied && world.TimeHalted && not world.TimeAdvancementCleared then // special case to quick cut when time halted in the editor
                    World.defer (fun world ->
                        let transitionTime = world.UnscaledTime
                        World.selectScreen (IdlingState transitionTime) screen world
                        World.updateScreenIdling transitionTime screen world)
                        screen
                        world
                else World.transitionScreen screen world
            let (screenResult, userResult) = (World.getSimulantJournal screen.ScreenAddress world).Result :?> SelectionEventData FQueue * 'r
            World.mapSimulantJournal (fun simulantJournal -> { simulantJournal with Result = (FQueue.empty<SelectionEventData>, zero) }) screen.ScreenAddress world
            (screenResult, userResult)

        static member inline private beginScreen8<'d when 'd :> ScreenDispatcher> name select behavior groupFilePathOpt args world : SelectionEventData FQueue =
            World.beginScreenPlus10<'d, unit> () (fun _ _ _ -> ()) name select behavior groupFilePathOpt args world |> fst

        /// End the ImSim declaration of a screen.
        static member endScreen (world : World) =
            match world.ContextImSim with
            | :? (Screen Address) -> World.setContext Game.GameAddress world
            | _ -> raise (InvalidOperationException "World.beginScreen mismatch.")

        /// Begin the ImSim declaration of a screen with the given arguments using a child group read from the given file path.
        /// Note that changing the screen behavior and file path over time has no effect as only the first moment is used.
        static member beginScreenWithGroupFromFilePlus<'d, 'r when 'd :> ScreenDispatcher> (zero : 'r) init name select behavior groupFilePath args world =
            World.beginScreenPlus10<'d, 'r> zero init name select behavior (Some groupFilePath) args world

        /// Begin the ImSim declaration of a screen with the given arguments using a child group read from the given file path.
        /// Note that changing the screen behavior and file path over time has no effect as only the first moment is used.
        static member beginScreenWithGroupFromFile<'d when 'd :> ScreenDispatcher> name select behavior groupFilePath args world =
            World.beginScreen8<'d> name select behavior (Some groupFilePath) args world

        /// Begin the ImSim declaration of a screen with the given arguments.
        /// Note that changing the screen behavior over time has no effect as only the first moment is used.
        static member beginScreenPlus<'d, 'r when 'd :> ScreenDispatcher> zero init name select behavior args world =
            World.beginScreenPlus10<'d, 'r> zero init name select behavior None args world

        /// Begin the ImSim declaration of a screen with the given arguments.
        /// Note that changing the screen behavior over time has no effect as only the first moment is used.
        static member beginScreen<'d when 'd :> ScreenDispatcher> name select behavior args world =
            World.beginScreen8<'d> name select behavior None args world

        /// ImSim declare a screen with the given arguments using a child group read from the given file path.
        /// Note that changing the screen behavior and file path over time has no effect as only the first moment is used.
        static member doScreenWithGroupFromFilePlus<'d, 'r when 'd :> ScreenDispatcher> (zero : 'r) init name select behavior groupFilePath args world =
            let (result, userResult) = World.beginScreenPlus10<'d, 'r> zero init name select behavior (Some groupFilePath) args world
            World.endScreen world
            (result, userResult)

        /// ImSim declare a screen with the given arguments using a child group read from the given file path.
        /// Note that changing the screen behavior and file path over time has no effect as only the first moment is used.
        static member doScreenWithGroupFromFile<'d when 'd :> ScreenDispatcher> name select behavior groupFilePath args world =
            let result = World.beginScreen8<'d> name select behavior (Some groupFilePath) args world
            World.endScreen world
            result

        /// ImSim declare a screen with the given arguments.
        /// Note that changing the screen behavior over time has no effect as only the first moment is used.
        static member doScreenPlus<'d, 'r when 'd :> ScreenDispatcher> zero init name select behavior args world =
            let (result, userResult) = World.beginScreenPlus10<'d, 'r> zero init name select behavior None args world
            World.endScreen world
            (result, userResult)

        /// ImSim declare a screen with the given arguments.
        /// Note that changing the screen behavior over time has no effect as only the first moment is used.
        static member doScreen<'d when 'd :> ScreenDispatcher> name select behavior args world =
            let result = World.beginScreen8<'d> name select behavior None args world
            World.endScreen world
            result

        /// Set the slide aspects of a screen.
        static member setScreenSlide (slideDescriptor : SlideDescriptor) destination (screen : Screen) world =

            // destroy existing slide group if any
            let slideGroup = screen / "SlideGroup"
            let slideSprite = slideGroup / "SlideSprite"
            World.destroyGroupImmediate slideGroup world

            // create slide group
            screen.SetSlideOpt (Some { IdlingTime = slideDescriptor.IdlingTime; Destination = destination }) world
            World.createGroup<GroupDispatcher> (Some slideGroup.Name) screen world |> ignore<Group>
            World.setGroupProtection ManualProtection slideGroup world |> ignore<bool>
            slideGroup.SetPersistent false world

            // create slide sprite
            World.createEntity<StaticSpriteDispatcher> None DefaultOverlay (Some slideSprite.Surnames) slideGroup world |> ignore<Entity>
            World.setEntityProtection ManualProtection slideSprite world |> ignore<bool>
            slideSprite.SetPersistent false world
            slideSprite.SetSize world.Eye2dSize.V3 world
            slideSprite.SetAbsolute true world
            match slideDescriptor.SlideImageOpt with
            | Some slideImage ->
                slideSprite.SetStaticImage slideImage world
                slideSprite.SetVisible true world
            | None ->
                slideSprite.SetStaticImage Assets.Default.NuSlide world
                slideSprite.SetVisible false world

        /// Create a dissolve screen whose content is loaded from the given group file.
        static member createDissolveScreenFromGroupFile6 dispatcherName nameOpt dissolveDescriptor songOpt groupFilePath world =
            let dissolveScreen = World.createDissolveScreen5 dispatcherName nameOpt dissolveDescriptor songOpt world
            World.readGroupFromFile groupFilePath None dissolveScreen world |> ignore<Group>
            dissolveScreen

        /// Create a dissolve screen whose content is loaded from the given group file.
        static member createDissolveScreenFromGroupFile<'d when 'd :> ScreenDispatcher> nameOpt dissolveDescriptor songOpt groupFilePath world =
            World.createDissolveScreenFromGroupFile6 typeof<'d>.Name nameOpt dissolveDescriptor songOpt groupFilePath world

        /// Create a slide screen that transitions to the given destination upon completion.
        static member createSlideScreen6 dispatcherName nameOpt slideDescriptor destination world =
            let slideScreen = World.createDissolveScreen5 dispatcherName nameOpt slideDescriptor.DissolveDescriptor None world
            World.setScreenSlide slideDescriptor destination slideScreen world
            slideScreen

        /// Create a slide screen that transitions to the given destination upon completion.
        static member createSlideScreen<'d when 'd :> ScreenDispatcher> nameOpt slideDescriptor destination world =
            World.createSlideScreen6 typeof<'d>.Name nameOpt slideDescriptor destination world

        static member private mapEntityDescriptors entityDescriptors =
            entityDescriptors
            |> List.map (fun descriptor ->
                match descriptor.EntityProperties[Constants.Engine.NamePropertyName] with
                | Atom (entityName, _) | Text (entityName, _) -> (entityName, descriptor)
                | _ -> failwithumf ())
            |> Map.ofList

        static member private propagateEntityDescriptor previousDescriptor currentDescriptor targetDescriptor (currentEntityOpt : Entity option) world =

            // propagate dispatcher at this level
            let propagatedDescriptor =
                if String.notEmpty previousDescriptor.EntityDispatcherName then
                    if targetDescriptor.EntityDispatcherName = previousDescriptor.EntityDispatcherName
                    then { targetDescriptor with EntityDispatcherName = currentDescriptor.EntityDispatcherName }
                    else targetDescriptor
                else { targetDescriptor with EntityDispatcherName = currentDescriptor.EntityDispatcherName }

            // consider using current entity as propagation source at this level
            let propagatedDescriptor =
                let propagatedDescriptor = { propagatedDescriptor with EntityProperties = Map.remove "PropagatedDescriptorOpt" propagatedDescriptor.EntityProperties }
                let considerUsingCurrentEntityAsPropagationSource =
                    match currentDescriptor.EntityProperties.TryGetValue "PropagationSourceOpt" with
                    | (true, propagationSourceOptSymbol) -> propagationSourceOptSymbol |> symbolToValue<string option> |> Option.isNone
                    | (false, _) -> true
                if considerUsingCurrentEntityAsPropagationSource then
                    match currentEntityOpt with
                    | Some currentEntity ->
                        if currentEntity.GetExists world && currentEntity.HasPropagationTargets world
                        then { propagatedDescriptor with EntityProperties = Map.add "PropagationSourceOpt" (valueToSymbol (Some currentEntity)) propagatedDescriptor.EntityProperties }
                        else propagatedDescriptor
                    | None -> propagatedDescriptor
                else propagatedDescriptor

            // propagate properties at this level
            let propagatedDescriptor =
                Set.ofSeq currentDescriptor.EntityProperties.Keys
                |> Set.addMany propagatedDescriptor.EntityProperties.Keys
                |> Seq.fold (fun targetDescriptor propertyName ->
                    if  propertyName <> nameof Entity.Name &&
                        propertyName <> nameof Entity.Position &&
                        propertyName <> nameof Entity.Rotation &&
                        propertyName <> nameof Entity.Elevation &&
                        propertyName <> nameof Entity.PropagationSourceOpt &&
                        propertyName <> nameof Entity.PropagatedDescriptorOpt then
                        let currentPropertySymbolOpt =
                            match currentDescriptor.EntityProperties.TryGetValue propertyName with
                            | (true, currentPropertySymbol) -> Some currentPropertySymbol
                            | (false, _) ->
                                let overlayName =
                                    match currentDescriptor.EntityProperties.TryGetValue Constants.Engine.OverlayNameOptPropertyName with
                                    | (true, overlayNameOptSymbol) ->
                                        try let overlayNameOpt = symbolToValue<string option> overlayNameOptSymbol
                                            match overlayNameOpt with
                                            | Some overlayName -> overlayName
                                            | None -> Overlay.dispatcherNameToOverlayName currentDescriptor.EntityDispatcherName
                                        with _ -> Overlay.dispatcherNameToOverlayName currentDescriptor.EntityDispatcherName
                                    | (false, _) -> Overlay.dispatcherNameToOverlayName currentDescriptor.EntityDispatcherName
                                let facetNamesIntrinsic =
                                    let entityDispatchers = World.getEntityDispatchers world
                                    let currentDispatcher = entityDispatchers[currentDescriptor.EntityDispatcherName]
                                    currentDispatcher |> getType |> Reflection.getIntrinsicFacetNames
                                let facetNamesExtrinsic =
                                    match currentDescriptor.EntityProperties.TryGetValue Constants.Engine.FacetNamesPropertyName with
                                    | (true, facetNamesSymbol) -> symbolToValue<string Set> facetNamesSymbol
                                    | (false, _) -> Set.empty
                                let facetNames = Set.addMany facetNamesIntrinsic facetNamesExtrinsic
                                let overlayer = World.getOverlayer world
                                let overlaySymbols = Overlayer.getOverlaySymbols overlayName facetNames overlayer
                                match overlaySymbols.TryGetValue propertyName with
                                | (true, overlayPropertySymbol) -> Some overlayPropertySymbol
                                | (false, _) -> None
                        match currentPropertySymbolOpt with
                        | Some currentPropertySymbol ->
                            match previousDescriptor.EntityProperties.TryGetValue propertyName with
                            | (true, previousPropertySymbol) ->
                                match targetDescriptor.EntityProperties.TryGetValue propertyName with
                                | (true, targetPropertySymbol) ->
                                    if targetPropertySymbol = previousPropertySymbol
                                    then { targetDescriptor with EntityProperties = Map.add propertyName currentPropertySymbol targetDescriptor.EntityProperties }
                                    else targetDescriptor
                                | (false, _) -> { targetDescriptor with EntityProperties = Map.add propertyName currentPropertySymbol targetDescriptor.EntityProperties }
                            | (false, _) ->
                                match targetDescriptor.EntityProperties.TryGetValue propertyName with
                                | (true, targetPropertySymbol) ->
                                    let overlayName =
                                        match targetDescriptor.EntityProperties.TryGetValue Constants.Engine.OverlayNameOptPropertyName with
                                        | (true, overlayNameOptSymbol) ->
                                            try let overlayNameOpt = symbolToValue<string option> overlayNameOptSymbol
                                                match overlayNameOpt with
                                                | Some overlayName -> overlayName
                                                | None -> Overlay.dispatcherNameToOverlayName targetDescriptor.EntityDispatcherName
                                            with _ -> Overlay.dispatcherNameToOverlayName targetDescriptor.EntityDispatcherName
                                        | (false, _) -> Overlay.dispatcherNameToOverlayName targetDescriptor.EntityDispatcherName
                                    let facetNamesIntrinsic =
                                        let entityDispatchers = World.getEntityDispatchers world
                                        let targetDispatcher = entityDispatchers[targetDescriptor.EntityDispatcherName]
                                        targetDispatcher |> getType |> Reflection.getIntrinsicFacetNames
                                    let facetNamesExtrinsic =
                                        match targetDescriptor.EntityProperties.TryGetValue Constants.Engine.FacetNamesPropertyName with
                                        | (true, facetNamesSymbol) -> symbolToValue<string Set> facetNamesSymbol
                                        | (false, _) -> Set.empty
                                    let facetNames = Set.addMany facetNamesIntrinsic facetNamesExtrinsic
                                    let overlayer = World.getOverlayer world
                                    let overlaySymbols = Overlayer.getOverlaySymbols overlayName facetNames overlayer
                                    match overlaySymbols.TryGetValue propertyName with
                                    | (true, overlayPropertySymbol) ->
                                        if targetPropertySymbol = overlayPropertySymbol // property unchanged from default value
                                        then { targetDescriptor with EntityProperties = Map.add propertyName currentPropertySymbol targetDescriptor.EntityProperties }
                                        else targetDescriptor
                                    | (false, _) -> { targetDescriptor with EntityProperties = Map.add propertyName currentPropertySymbol targetDescriptor.EntityProperties }
                                | (false, _) -> { targetDescriptor with EntityProperties = Map.add propertyName currentPropertySymbol targetDescriptor.EntityProperties }
                        | None -> targetDescriptor
                    else targetDescriptor)
                    propagatedDescriptor

            // attempt to propagate entity descriptors
            let propagatedDescriptorOpts =
                let previousDescriptorMap = World.mapEntityDescriptors previousDescriptor.EntityDescriptors
                let currentDescriptorMap = World.mapEntityDescriptors currentDescriptor.EntityDescriptors
                let targetDescriptorMap = World.mapEntityDescriptors targetDescriptor.EntityDescriptors
                let keys = Set.ofSeq (previousDescriptorMap.Keys |> Seq.append currentDescriptorMap.Keys |> Seq.append targetDescriptorMap.Keys)
                let entityDescriptorOptsList = [for key in keys do (previousDescriptorMap.TryFind key, currentDescriptorMap.TryFind key, targetDescriptorMap.TryFind key)]
                List.map (fun (previousDescriptorOpt, currentDescriptorOpt, targetDescriptorOpt) ->
                    let currentEntityOpt =
                        match currentEntityOpt with
                        | Some currentEntity ->
                            match currentDescriptorOpt with
                            | Some currentDescriptor ->
                                match currentDescriptor.EntityProperties.TryGetValue Constants.Engine.NamePropertyName with
                                | (true, nameSymbol) ->
                                    match nameSymbol with
                                    | Atom (name, _) | Text (name, _) ->
                                        let currentEntity = currentEntity / name
                                        if currentEntity.GetExists world
                                        then Some currentEntity
                                        else None
                                    | _ -> None
                                | (false, _) -> None
                            | None -> None
                        | None -> None
                    match (previousDescriptorOpt, currentDescriptorOpt, targetDescriptorOpt) with
                    | (Some previousDescriptor, Some currentDescriptor, Some targetDescriptor) ->
                        Some (World.propagateEntityDescriptor previousDescriptor currentDescriptor targetDescriptor currentEntityOpt world)
                    | (Some previousDescriptor, Some currentDescriptor, None) ->
                        Some (World.propagateEntityDescriptor previousDescriptor currentDescriptor EntityDescriptor.empty currentEntityOpt world)
                    | (Some _, None, None) ->
                        None
                    | (Some _, None, Some _) ->
                        None
                    | (None, None, Some targetDescriptor) ->
                        Some targetDescriptor
                    | (None, Some currentDescriptor, None) ->
                        Some currentDescriptor
                    | (None, Some currentDescriptor, Some targetDescriptor) ->
                        Some (World.propagateEntityDescriptor EntityDescriptor.empty currentDescriptor targetDescriptor currentEntityOpt world)
                    | (None, None, None) -> None)
                    entityDescriptorOptsList

            // compose fully propagated descriptor in the order they are found in the current descriptor
            let currentDescriptorsOrder =
                currentDescriptor.EntityDescriptors
                |> Seq.mapi (fun i currentDescriptor ->
                    match currentDescriptor.EntityProperties[Constants.Engine.NamePropertyName] with
                    | Atom (entityName, _) | Text (entityName, _) -> (entityName, i)
                    | _ -> ("", Int32.MaxValue))
                |> Map.ofSeq
            let propagatedDescriptors =
                propagatedDescriptorOpts
                |> List.definitize
                |> List.filter (fun propagatedDescriptor -> String.notEmpty propagatedDescriptor.EntityDispatcherName)
                |> List.sortBy (fun propagatedDescriptor ->
                    match propagatedDescriptor.EntityProperties[Constants.Engine.NamePropertyName] with
                    | (Atom (entityName, _) | Text (entityName, _)) ->
                        match currentDescriptorsOrder.TryGetValue entityName with
                        | (true, order) -> order
                        | (false, _) -> Int32.MaxValue
                    | _ -> Int32.MaxValue)
            { propagatedDescriptor with EntityDescriptors = propagatedDescriptors }

        /// Propagate the structure of an entity to all other entities with it as their propagation source.
        /// TODO: expose this through Entity API.
        static member propagateEntityStructure (entity : Entity) world =

            // propagate entity
            let targets = entity.GetPropagationTargets world
            let targetsValid =
                targets
                |> Seq.filter (fun (target : Entity) ->
                    let targetToEntity = Address.relate target.EntityAddress entity.EntityAddress
                    let nameHeadOpt = Array.tryHead targetToEntity.Names
                    let nameLastOpt = Array.tryLast targetToEntity.Names
                    let valid =
                        not (nameHeadOpt = Some Constants.Address.ParentName && nameLastOpt = Some target.Name) && // propagation target is not descendent
                        Array.contains Constants.Address.ParentName targetToEntity.Names && // propagation target is not ancestor
                        nameLastOpt <> Some Constants.Address.CurrentName // propagation target is not self
                    // NOTE: dummying this out because it causes false negatives.
                    //if not valid then Log.warn ("Invalid propagation target '" + scstring target + "' from source '" + scstring entity + "'.")
                    valid)
                |> Array.ofSeq // copy references to avoid enumerator invalidation
            let currentDescriptor = World.writeEntity true true EntityDescriptor.empty entity world
            let previousDescriptor = Option.defaultValue EntityDescriptor.empty (entity.GetPropagatedDescriptorOpt world)
            for target in targetsValid do
                if World.getEntityExists target world then
                    let targetDescriptor = World.writeEntity true false EntityDescriptor.empty target world
                    let propagatedDescriptor = World.propagateEntityDescriptor previousDescriptor currentDescriptor targetDescriptor (Some entity) world
                    let order = World.getEntityOrder target world // NOTE: a target keeps its place among its siblings.
                    World.destroyEntityImmediate target world
                    let target = World.readEntity true false propagatedDescriptor (Some target.Name) target.Parent world
                    World.setEntityOrder order target world |> ignore<bool>
                    World.propagateEntityAffineMatrix target world
            let currentDescriptor = { currentDescriptor with EntityProperties = Map.remove (nameof Entity.PropagatedDescriptorOpt) currentDescriptor.EntityProperties }
            entity.SetPropagatedDescriptorOpt (Some currentDescriptor) world

            // propagate sourced ancestor entities
            seq {
                let targets = entity.GetPropagationTargets world
                let targetsValid =
                    Seq.filter (fun (target : Entity) ->
                        let targetToEntity = Address.relate target.EntityAddress entity.EntityAddress
                        let nameHeadOpt = Array.tryHead targetToEntity.Names
                        let nameLastOpt = Array.tryLast targetToEntity.Names
                        let valid =
                            not (nameHeadOpt = Some Constants.Address.ParentName && nameLastOpt = Some target.Name) && // propagation target is not descendent
                            Array.contains Constants.Address.ParentName targetToEntity.Names && // propagation target is not ancestor
                            nameLastOpt <> Some Constants.Address.CurrentName // propagation target is not self
                        // NOTE: dummying this out because it causes false negatives.
                        //if not valid then Log.warn ("Invalid propagation target '" + scstring target + "' from source '" + scstring entity + "'.")
                        valid)
                        targets
                for target in targetsValid do
                    if target.GetExists world then
                        for ancestor in World.getEntityAncestors target world do
                            if ancestor.GetExists world && ancestor.HasPropagationTargets world then
                                ancestor }
            |> Set.ofSeq // also copies references to avoid enumerator invalidation
            |> fun ancestors ->
                for ancestor in ancestors do
                    if ancestor.GetExists world && ancestor.HasPropagationTargets world then
                        World.propagateEntityStructure ancestor world

        /// Clear all propagation targets pointing back to the given entity.
        static member clearPropagationTargets (entity : Entity) world =
            for target in entity.GetPropagationTargets world do
                if World.getEntityExists target world then
                    target.SetPropagationSourceOpt None world

        static member internal makeIntrinsicOverlays facets entityDispatchers =
            let requiresFacetNames = fun sourceType -> sourceType = typeof<EntityDispatcher>
            let facets = facets |> Map.toValueList |> List.map box
            let entityDispatchers = entityDispatchers |> Map.toValueList |> List.map box
            let sources = facets @ entityDispatchers
            let sourceTypes = List.map (fun source -> source.GetType ()) sources
            Overlay.makeIntrinsicOverlays requiresFacetNames sourceTypes

        static member internal handleSubscribeAndUnsubscribeEvent subscribing (eventAddress : Address) (_ : Simulant) world =
            // here we need to update the event publish flags for entities based on whether there are subscriptions to
            // these events. These flags exists solely for efficiency reasons. We also look for subscription patterns
            // that these optimizations do not support, and warn the developer if they are invoked. Additionally, we
            // warn if the user attempts to subscribe to a Change event with a wildcard as doing so is not supported.
            let eventNames = eventAddress.Names
            let eventNamesLength = Array.length eventNames
            if eventNamesLength >= 6 then
                let eventFirstName = eventNames[0]
                match eventFirstName with
                | "PreUpdate" | "Update" | "PostUpdate" ->
#if DEBUG
                    if  Array.contains Constants.Address.WildcardName eventNames ||
                        Array.contains Constants.Address.EllipsisName eventNames then
                        Log.error
                            ("Subscribing to entity pre-update, update, or post-update events with a wildcard or ellipsis " +
                             "is not supported. This will cause a bug where some of these entity events are not published.")
#endif
                    let entity = Nu.Entity (Array.skip 2 eventNames)
                    World.updateEntityPublishUpdateFlags entity world |> ignore<bool>
                | _ -> ()
            if eventNamesLength >= 4 then
                match eventNames[0] with
                | "Change" when eventNames[1] <> Constants.Engine.FacetNamesPropertyName -> // facet names changes are always published
                    if eventNamesLength >= 7 then
                        let entityAddress = rtoa (Array.skip 3 eventNames)
                        let entity = Nu.Entity entityAddress
                        match World.tryGetKeyedValueFast<UMap<Entity Address, int>> (EntityChangeCountsKey, world) with
                        | (true, entityChangeCounts) ->
                            match entityChangeCounts.TryGetValue entityAddress with
                            | (true, entityChangeCount) ->
                                let entityChangeCount = if subscribing then inc entityChangeCount else dec entityChangeCount
                                let entityChangeCounts =
                                    if entityChangeCount = 0
                                    then UMap.remove entityAddress entityChangeCounts
                                    else UMap.add entityAddress entityChangeCount entityChangeCounts
                                if entity.GetExists world then
                                    if entityChangeCount = 0 then World.setEntityPublishChangeEvents false entity world |> ignore<bool>
                                    elif entityChangeCount = 1 then World.setEntityPublishChangeEvents true entity world |> ignore<bool>
                                World.mapKeyValueStore (SUMap.add EntityChangeCountsKey entityChangeCounts) world // no event
                            | (false, _) ->
                                if not subscribing then failwithumf ()
                                if entity.GetExists world then World.setEntityPublishChangeEvents true entity world |> ignore<bool>
                                World.mapKeyValueStore (SUMap.add EntityChangeCountsKey (UMap.add entityAddress 1 entityChangeCounts)) world // no event
                        | (false, _) ->
                            if not subscribing then failwithumf ()
                            let config = World.getCollectionConfig world
                            let entityChangeCounts = UMap.makeEmpty HashIdentity.Structural config
                            if entity.GetExists world then World.setEntityPublishChangeEvents true entity world |> ignore<bool>
                            World.mapKeyValueStore (SUMap.add EntityChangeCountsKey (UMap.add entityAddress 1 entityChangeCounts)) world // no event
                    if  Array.contains Constants.Address.WildcardName eventNames ||
                        Array.contains Constants.Address.EllipsisName eventNames then
                        Log.error "Subscribing to change events with a wildcard or ellipsis is not supported."
                | _ -> ()

        static member internal sortSubscriptionsByElevation subscriptions world =
            EventGraph.sortSubscriptionsBy
                (fun (simulant : Simulant) _ ->
                    match simulant with
                    | :? Entity as entity -> { SortElevation = entity.GetElevation world; SortHorizon = 0.0f; SortTarget = entity } :> IComparable
                    | :? Group as group -> { SortElevation = Constants.Engine.GroupSortPriority; SortHorizon = 0.0f; SortTarget = group } :> IComparable
                    | :? Screen as screen -> { SortElevation = Constants.Engine.ScreenSortPriority; SortHorizon = 0.0f; SortTarget = screen } :> IComparable
                    | :? Game | :? GlobalSimulantGeneralized -> { SortElevation = Constants.Engine.GameSortPriority; SortHorizon = 0.0f; SortTarget = Game } :> IComparable
                    | _ -> failwithumf ())
                subscriptions
                world

        static member internal admitScreenElements screen world =
            let entities = World.getGroups screen world |> Seq.map (flip World.getEntities world) |> Seq.concat |> SList.ofSeq
            let (entities2d, entities3d) = SList.partition (fun (entity : Entity) -> entity.GetIs2d world) entities
            for entity in entities2d do
                let entityState = World.getEntityState entity world
                let element = Quadelement.make entityState.VisibleInView entityState.Presence entityState.Bounds.Box2 entity
                Quadtree.addElement entityState.Presence entityState.Bounds.Box2 element world.Quadtree
            if SList.notEmpty entities3d then
                for entity in entities3d do
                    let entityState = World.getEntityState entity world
                    let element = Octelement.make entityState.Static entityState.VisibleInView entityState.CastShadow entityState.Presence entityState.Bounds entity
                    Octree.addElement entityState.Presence entityState.Bounds element world.Octree
            if SList.exists (fun (entity : Entity) -> entity.Has<LightProbeFacet> world && entity.GetProbeStale world) entities3d then
                World.requestLightMapRender world
            if SList.exists (fun (entity : Entity) -> entity.Has<Light3dFacet> world && entity.GetVistaShadowsStale world) entities3d then
                World.requestVistaShadowRender world
                
        static member internal evictScreenElements screen world =
            let entities = World.getGroups screen world |> Seq.map (flip World.getEntities world) |> Seq.concat |> SArray.ofSeq
            let (entities2d, entities3d) = SArray.partition (fun (entity : Entity) -> entity.GetIs2d world) entities
            for entity in entities2d do
                let entityState = World.getEntityState entity world
                let element = Quadelement.make entityState.VisibleInView entityState.Presence entityState.Bounds.Box2 entity
                Quadtree.removeElement entityState.Presence entityState.Bounds.Box2 element world.Quadtree
            if SArray.notEmpty entities3d then
                for entity in entities3d do
                    let entityState = World.getEntityState entity world
                    let element = Octelement.make entityState.Static entityState.VisibleInView entityState.CastShadow entityState.Presence entityState.Bounds entity
                    Octree.removeElement entityState.Presence entityState.Bounds element world.Octree

        static member internal registerScreenPhysics screen world =
            let entities =
                World.getGroups screen world
                |> Seq.map (flip World.getEntities world)
                |> Seq.concat
                |> SList.ofSeq
            for entity in entities do
                World.registerEntityPhysics entity world

        static member internal unregisterScreenPhysics screen world =
            let entities =
                World.getGroups screen world
                |> Seq.map (flip World.getEntities world)
                |> Seq.concat
                |> SList.ofSeq
            for entity in entities do
                World.unregisterEntityPhysics entity world

        static member private synchronizeViewports world =
            let windowSize = World.getWindowSizeOtherwiseViewportSize world
            let windowViewport = Viewport.makeWindow1 windowSize
            World.setWindowViewport windowViewport world
            World.setGeometryViewport (Viewport.makeGeometry windowViewport.Bounds.Size) world

        /// Try to reload the overlayer currently in use by the world.
        static member tryReloadOverlayer inputDirectory outputDirectory world =
            
            // attempt to reload overlay file
            let inputOverlayerFilePath = inputDirectory + "/" + Assets.Global.OverlayerFilePath
            let outputOverlayerFilePath = outputDirectory + "/" + Assets.Global.OverlayerFilePath
            try if File.Exists outputOverlayerFilePath then File.SetAttributes (outputOverlayerFilePath, FileAttributes.None)
                File.Copy (inputOverlayerFilePath, outputOverlayerFilePath, true)
                // NOTE: dummied out the following because it seems to be somehow responsible for the asset graph's file lock leaking when closing Gaia...
                //File.SetAttributes (outputOverlayerFilePath, FileAttributes.ReadOnly)

                // cache old overlayer and make new one
                let overlayerOld = World.getOverlayer world
                let entityDispatchers = World.getEntityDispatchers world
                let facets = World.getFacets world
                let intrinsicOverlays = World.makeIntrinsicOverlays facets entityDispatchers
                let overlayer = Overlayer.makeFromFileOpt intrinsicOverlays outputOverlayerFilePath

                // update and apply overlays to all entities
                World.setOverlayer overlayer world
                let entities = World.getEntities1 world
                for entity in entities do
                    World.applyEntityOverlay overlayerOld overlayer entity world
                Right overlayer

            // propagate errors
            with exn -> Left (scstring exn)

        /// Send a message to the subsystems to reload their existing assets.
        static member reloadExistingAssets world =
            World.reloadPhysicsAssets world
            World.reloadRenderAssets2d world
            World.reloadRenderAssets3d world
            World.reloadRenderAssetsImGui world
            World.reloadAudioAssets world
            World.reloadCursorAssets world
            World.reloadSymbols world

        /// Attempt to reload asset graph, build assets, then reload built assets.
        /// Currently does not support reloading of song assets, and possibly others that are
        /// locked by the engine's subsystems.
        static member tryReloadAssetGraph inputDirectory outputDirectory refinementDirectory blockCompression world =

            // attempt to reload asset graph file
            let inputAssetGraphFilePath = inputDirectory + "/" + Assets.Global.AssetGraphFilePath
            let outputAssetGraphFilePath = outputDirectory + "/" + Assets.Global.AssetGraphFilePath
            try if File.Exists outputAssetGraphFilePath then File.SetAttributes (outputAssetGraphFilePath, FileAttributes.None)
                File.Copy (inputAssetGraphFilePath, outputAssetGraphFilePath, true)
                // NOTE: dummied out the following because it seems to be somehow responsible for the asset graph's file lock leaking when closing Gaia...
                //File.SetAttributes (outputAssetGraphFilePath, FileAttributes.ReadOnly)

                // attempt to load asset graph
                let assetGraph = AssetGraph.makeFromFileOpt outputAssetGraphFilePath

                // rebuild assets
                AssetGraph.buildAssets inputDirectory outputDirectory refinementDirectory blockCompression false assetGraph

                // reload assets
                AssimpContext.Wipe ()
                Metadata.reloadMetadata ()
                World.reloadExistingAssets world
                World.publishPlus () Nu.Game.Handle.AssetsReloadEvent (EventTrace.debug "World" "tryReloadAssetGraph" "" EventTrace.empty) Nu.Game.Handle false false world
                Right assetGraph

            // propagate error
            with exn -> Left (scstring exn)

        /// Attempt to reload asset graph, build assets, then reload built assets.
        /// Currently does not support reloading of song assets, and possibly others that are
        /// locked by the engine's subsystems.
        static member tryReloadAssets world =
            let targetDir = AppDomain.CurrentDomain.BaseDirectory
            let assetSourceDir = PathF.GetFullPath (targetDir + "../../..")
            let refinementDir = Constants.Engine.RefinementDir
            let blockCompression = Constants.Render.TextureBlockCompression
            match World.tryReloadAssetGraph assetSourceDir targetDir refinementDir blockCompression world with
            | Right _ -> true
            | Left _ -> false

        /// Switch simulation to this world, resynchronizing the imperative subsystems with its current state.
        /// Needed when abandoning execution of the current world in favor of a previous world, such as in the case of
        /// an exception where the try expression resulted in a transformed world that is to be discarded.
        static member switch worldStateOld (world : World) =

            // wipe memoized named content
            Content.wipe ()

            // determine whether physics can be partially rebuilt, keeping the bodies of entities whose states the
            // switch leaves in place. NOTE: a switch of selected screen changes which entities have physics at all.
            let worldStateCurrent = world.WorldState
            let physicsRebuildPartial = world.Functional && worldStateOld.GameState.SelectedScreenOpt = worldStateCurrent.GameState.SelectedScreenOpt

            // unregister the physics of entities the switch changes or removes while their current states are in place
            if physicsRebuildPartial then
                match worldStateCurrent.GameState.SelectedScreenOpt with
                | Some screen ->
                    for group in World.getGroups screen world do
                        for entity in World.getEntities group world do
                            match (SUMap.tryFind entity worldStateCurrent.EntityStates, SUMap.tryFind entity worldStateOld.EntityStates) with
                            | (Some entityStateCurrent, Some entityStateOld) when refEq entityStateCurrent entityStateOld -> ()
                            | (_, _) -> World.unregisterEntityPhysics entity world
                | None -> ()

            // update world state
            world.WorldState <- worldStateOld

            // sync tick watch state to advancing
            World.switchAmbientState world

            // synchronize viewports in case they get out of sync, such as during an undo operation
            World.synchronizeViewports world

            // rebuild spatial trees
            Octree.clear world.Octree
            Quadtree.clear world.Quadtree
            match World.getSelectedScreenOpt world with
            | Some screen -> World.admitScreenElements screen world
            | None -> ()

            // rebuild physics states
            if physicsRebuildPartial then
                match worldStateCurrent.GameState.SelectedScreenOpt with
                | Some screen ->
                    for group in World.getGroups screen world do
                        for entity in World.getEntities group world do
                            match (SUMap.tryFind entity worldStateCurrent.EntityStates, SUMap.tryFind entity worldStateOld.EntityStates) with
                            | (Some entityStateCurrent, Some entityStateOld) when refEq entityStateCurrent entityStateOld -> ()
                            | (_, _) -> World.registerEntityPhysics entity world
                | None -> ()
            else
                let physics3d = World.getPhysicsEngine3d world in physics3d.ClearInternal ()
                let physics2d = World.getPhysicsEngine2d world in physics2d.ClearInternal ()
                match World.getSelectedScreenOpt world with
                | Some screen -> World.registerScreenPhysics screen world
                | None -> ()

        static member private processCoroutines (world : World) =
            if world.TimeAdvancing then
                let coroutines = World.getCoroutines world
                let coroutinesRemaining =
                    OMap.fold (fun coroutines id (scheduledTime, timeScaled, pred, coroutine) ->
                        if pred () then
                            if scheduledTime <= (if timeScaled then world.ScaledTime else world.UnscaledTime) then
                                match coroutine () with
                                | Sleep (duration, continuation) ->
                                    OMap.add id (scheduledTime + duration, timeScaled, pred, continuation) coroutines
                                | Cancel | Complete -> coroutines
                            else OMap.add id (scheduledTime, timeScaled, pred, coroutine) coroutines
                        else coroutines)
                        (OMap.makeEmpty (OMap.comparer coroutines) (OMap.config coroutines))
                        coroutines
                let coroutineKeys = coroutines |> SArray.ofSeq |> SArray.map fst
                let coroutinesAdded = OMap.removeMany coroutineKeys (World.getCoroutines world)
                World.setCoroutines (OMap.concat coroutinesRemaining coroutinesAdded) world

        static member private processTasklet simulant tasklet (taskletsNotRun : OMap<Simulant, World Tasklet UList>) (world : World) =
            let gameTime = if tasklet.ScheduledTimeScaled then world.ScaledTime else world.UnscaledTime
            let shouldRun = tasklet.ScheduledGameTime <= gameTime
            if shouldRun then
                tasklet.ScheduledOp world
                taskletsNotRun
            else
                match taskletsNotRun.TryGetValue simulant with
                | (true, taskletList) -> OMap.add simulant (UList.add tasklet taskletList) taskletsNotRun
                | (false, _) -> OMap.add simulant (UList.singleton (OMap.config taskletsNotRun) tasklet) taskletsNotRun

        static member private processTasklets (world : World) =
            let tasklets = World.getTasklets world
            World.clearTasklets world
            let taskletsNotRun =
                OMap.fold (fun taskletsNotRun simulant taskletList ->
                    UList.fold (fun taskletsNotRun tasklet ->
                        if World.getExists simulant world
                        then World.processTasklet simulant tasklet taskletsNotRun world
                        else taskletsNotRun)
                        taskletsNotRun
                        taskletList)
                    (OMap.makeEmpty HashIdentity.Structural (OMap.config tasklets))
                    tasklets
            let taskletsNotRun = OMap.filter (fun simulant _ -> World.getExists simulant world) taskletsNotRun
            World.restoreTasklets taskletsNotRun world

        static member private processImSim (world : World) =
            WorldImSim.Initializing <- false
            WorldImSim.Reinitializing <- false
            World.sweepSimulants world

        static member private destroySimulants world =
            for simulant in world |> World.getDestructionListRev |> List.rev do
                World.destroyImmediate simulant world
            if List.notEmpty (World.getDestructionListRev world) then
                World.destroySimulants world

        static member private toImGuiMouseButton mouseButton =
            match mouseButton with
            | MouseLeft -> 0
            | MouseRight -> 1
            | MouseMiddle -> 2
            | MouseX1 -> 3
            | MouseX2 -> 4

        static member private toImGuiKeys keyboardKey =
            match keyboardKey with
            | KeyboardKey.Space -> [ImGuiKey.Space]
            | KeyboardKey.Tab -> [ImGuiKey.Tab]
            | KeyboardKey.Left -> [ImGuiKey.LeftArrow]
            | KeyboardKey.Right -> [ImGuiKey.RightArrow]
            | KeyboardKey.Up -> [ImGuiKey.UpArrow]
            | KeyboardKey.Down -> [ImGuiKey.DownArrow]
            | KeyboardKey.PageUp -> [ImGuiKey.PageUp]
            | KeyboardKey.PageDown -> [ImGuiKey.PageDown]
            | KeyboardKey.Home -> [ImGuiKey.Home]
            | KeyboardKey.End -> [ImGuiKey.End]
            | KeyboardKey.Delete -> [ImGuiKey.Delete]
            | KeyboardKey.Backspace -> [ImGuiKey.Backspace]
            | KeyboardKey.Enter -> [ImGuiKey.Enter]
            | KeyboardKey.Escape -> [ImGuiKey.Escape]
            | KeyboardKey.LCtrl -> [ImGuiKey.LeftCtrl; ImGuiKey.ModCtrl]
            | KeyboardKey.RCtrl -> [ImGuiKey.RightCtrl; ImGuiKey.ModCtrl]
            | KeyboardKey.LGui -> [ImGuiKey.LeftSuper; ImGuiKey.ModSuper]
            | KeyboardKey.RGui -> [ImGuiKey.RightSuper; ImGuiKey.ModSuper]
            | KeyboardKey.LAlt -> [ImGuiKey.LeftAlt; ImGuiKey.ModAlt]
            | KeyboardKey.RAlt -> [ImGuiKey.RightAlt; ImGuiKey.ModAlt]
            | KeyboardKey.LShift -> [ImGuiKey.LeftShift; ImGuiKey.ModShift]
            | KeyboardKey.RShift -> [ImGuiKey.RightShift; ImGuiKey.ModShift]
            | KeyboardKey.KpPlus -> [ImGuiKey.KeypadAdd]
            | KeyboardKey.KpMinus -> [ImGuiKey.KeypadSubtract]
            | KeyboardKey.KpDecimal -> [ImGuiKey.KeypadDecimal]
            | KeyboardKey.KpEnter -> [ImGuiKey.KeypadEnter]
            | KeyboardKey.Kp0 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad0] else []
            | KeyboardKey.Kp1 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad1] else [ImGuiKey.End]
            | KeyboardKey.Kp2 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad2] else []
            | KeyboardKey.Kp3 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad3] else [ImGuiKey.PageDown]
            | KeyboardKey.Kp4 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad4] else []
            | KeyboardKey.Kp5 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad5] else []
            | KeyboardKey.Kp6 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad6] else []
            | KeyboardKey.Kp7 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad7] else [ImGuiKey.Home]
            | KeyboardKey.Kp8 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad8] else []
            | KeyboardKey.Kp9 -> if KeyboardState.isNumLocked () then [ImGuiKey.Keypad9] else [ImGuiKey.PageUp]
            | KeyboardKey.NumLockClear -> [ImGuiKey.NumLock] // NOTE: not sure if this is useful.
            | _ ->
                if keyboardKey >= KeyboardKey.Num1 && keyboardKey <= KeyboardKey.Num9 then ImGuiKey._1 + (keyboardKey - KeyboardKey.Num1 |> LanguagePrimitives.EnumToValue |> LanguagePrimitives.EnumOfValue) |> List.singleton
                elif keyboardKey >= KeyboardKey.A && keyboardKey <= KeyboardKey.Z then ImGuiKey.A + (keyboardKey - KeyboardKey.A |> LanguagePrimitives.EnumToValue |> LanguagePrimitives.EnumOfValue) |> List.singleton
                elif keyboardKey >= KeyboardKey.F1 && keyboardKey <= KeyboardKey.F12 then ImGuiKey.F1 + (keyboardKey - KeyboardKey.F1 |> LanguagePrimitives.EnumToValue |> LanguagePrimitives.EnumOfValue) |> List.singleton
                else []

        static member internal processWindowResize (world : World) =

            // ensure window size is a factor of display virtual resolution, going to full screen otherwise
            let windowSize = World.getWindowSizeOtherwiseViewportSize world
            let windowScalar =
                max (single windowSize.X / single Constants.Render.DisplayVirtualResolution.X |> ceil |> int |> max 1)
                    (single windowSize.Y / single Constants.Render.DisplayVirtualResolution.Y |> ceil |> int |> max 1)
            let windowSize' = windowScalar * Constants.Render.DisplayVirtualResolution
            World.trySetWindowSize windowSize' world
            let windowSize'' = World.getWindowSizeOtherwiseViewportSize world
            if windowSize''.X < windowSize'.X || windowSize''.Y < windowSize'.Y then
                World.trySetWindowFullScreen true world

            // synchronize display virtual scalar
            let windowSize'' = World.getWindowSizeOtherwiseViewportSize world
            let xScalar = windowSize''.X / Constants.Render.DisplayVirtualResolution.X
            let yScalar = windowSize''.Y / Constants.Render.DisplayVirtualResolution.Y
            Globals.Render.DisplayScalar <- min xScalar yScalar

            // synchronize view ports
            World.synchronizeViewports world

        static member internal processInput2 (evt : SDL_Event) (world : World) =
            match evt.Type with
            | SDL_EventType.SDL_EVENT_QUIT ->
                let eventTrace = EventTrace.debug "World" "processInput2" "ExitRequest" EventTrace.empty
                World.publishPlus () Nu.Game.Handle.ExitRequestEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED
            | SDL_EventType.SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED
            | SDL_EventType.SDL_EVENT_WINDOW_MINIMIZED
            | SDL_EventType.SDL_EVENT_WINDOW_RESTORED
            | SDL_EventType.SDL_EVENT_WINDOW_ENTER_FULLSCREEN
            | SDL_EventType.SDL_EVENT_WINDOW_LEAVE_FULLSCREEN ->
                World.processWindowResize world
            | SDL_EventType.SDL_EVENT_WINDOW_FOCUS_GAINED ->
                // NOTE: SDL clears key state on focus loss but not on focus gain, so a modifier pressed or released
                // while focus moved here (such as when alt-tabbing to a starting program) can read as stuck. Resetting
                // posts key up events for whatever SDL thinks is held, clearing ImGui's key state as well.
                SDL3.SDL_ResetKeyboard ()
                let io = ImGui.GetIO ()
                io.AddFocusEvent true
            | SDL_EventType.SDL_EVENT_WINDOW_FOCUS_LOST ->
                let io = ImGui.GetIO () // NOTE: lets imgui release the keys held as focus left, such as alt in alt-tab.
                io.AddFocusEvent false
            | SDL_EventType.SDL_EVENT_MOUSE_MOTION ->

                // share viewport pixel coordinates between ImGui and mouse events
                let io = ImGui.GetIO ()
                let pixelDensity = World.tryGetWindowPixelDensity world |> Option.defaultValue 1.0f
                let mousePosition =
                    v2 evt.motion.x evt.motion.y * pixelDensity -
                    world.WindowViewport.Bounds.Min.V2
                io.AddMousePosEvent (mousePosition.X, mousePosition.Y)
                if World.isMouseButtonDown MouseLeft world then
                    let eventTrace = EventTrace.debug "World" "processInput2" "MouseDrag" EventTrace.empty
                    World.publishPlus { MouseMoveData.Position = mousePosition } Nu.Game.Handle.MouseDragEvent eventTrace Nu.Game.Handle true true world
                let eventTrace = EventTrace.debug "World" "processInput2" "MouseMove" EventTrace.empty
                World.publishPlus { MouseMoveData.Position = mousePosition } Nu.Game.Handle.MouseMoveEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_MOUSE_BUTTON_DOWN ->
                let io = ImGui.GetIO ()
                let mouseButton = World.toNuMouseButton evt.button.Button
                io.AddMouseButtonEvent (World.toImGuiMouseButton mouseButton, true)
                if not io.WantCaptureMouseGlobal then
                    let mousePosition = World.getMousePosition world
                    let mouseButtonDownEvent = stoa<MouseButtonData> ("Mouse/" + MouseButton.toEventName mouseButton + "/Down/Event/" + Constants.Engine.GameName)
                    let mouseButtonChangeEvent = stoa<MouseButtonData> ("Mouse/" + MouseButton.toEventName mouseButton + "/Change/Event/" + Constants.Engine.GameName)
                    let eventData = { Position = mousePosition; Button = mouseButton; Down = true }
                    let eventTrace = EventTrace.debug "World" "processInput2" "MouseButtonDown" EventTrace.empty
                    World.publishPlus eventData mouseButtonDownEvent eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "MouseButtonChange" EventTrace.empty
                    World.publishPlus eventData mouseButtonChangeEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_MOUSE_BUTTON_UP ->
                let io = ImGui.GetIO ()
                let mouseButton = World.toNuMouseButton evt.button.Button
                io.AddMouseButtonEvent (World.toImGuiMouseButton mouseButton, false)
                if not io.WantCaptureMouseGlobal then
                    let mousePosition = World.getMousePosition world
                    let mouseButtonUpEvent = stoa<MouseButtonData> ("Mouse/" + MouseButton.toEventName mouseButton + "/Up/Event/" + Constants.Engine.GameName)
                    let mouseButtonChangeEvent = stoa<MouseButtonData> ("Mouse/" + MouseButton.toEventName mouseButton + "/Change/Event/" + Constants.Engine.GameName)
                    let eventData = { Position = mousePosition; Button = mouseButton; Down = false }
                    let eventTrace = EventTrace.debug "World" "processInput2" "MouseButtonUp" EventTrace.empty
                    World.publishPlus eventData mouseButtonUpEvent eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "MouseButtonChange" EventTrace.empty
                    World.publishPlus eventData mouseButtonChangeEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_MOUSE_WHEEL ->
                let imGui = World.getImGui world
                if evt.wheel.y <> 0.0f then
                    let flipped = evt.wheel.direction = SDL_MouseWheelDirection.SDL_MOUSEWHEEL_FLIPPED
                    let travel = evt.wheel.y * if flipped then -1.0f else 1.0f
                    MouseState.MouseScrollStateCurrent <- MouseState.MouseScrollStateCurrent + travel
                    imGui.HandleMouseScrollChange evt.wheel.y // NOTE: ImGui does its own platform-specific flipping according to le AI.
                    let io = ImGui.GetIO ()
                    if not io.WantCaptureMouseGlobal then
                        let eventData = { Travel = travel }
                        let eventTrace = EventTrace.debug "World" "processInput2" "MouseScroll" EventTrace.empty
                        World.publishPlus eventData Nu.Game.Handle.MouseScrollEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_TEXT_INPUT ->
                let io = ImGui.GetIO ()
                let imGui = World.getImGui world
                let textInput = evt.text.GetText ()
                imGui.HandleTextInput textInput
                if not io.WantCaptureKeyboardGlobal then
                    let eventData = { TextInput = textInput }
                    let eventTrace = EventTrace.debug "World" "processInput2" "TextInput" EventTrace.empty
                    World.publishPlus eventData Nu.Game.Handle.TextInputEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_KEY_DOWN ->
                let io = ImGui.GetIO ()
                let key = evt.key
                let keyboardKey = key.scancode |> LanguagePrimitives.EnumToValue |> LanguagePrimitives.EnumOfValue
                for imGuiKey in World.toImGuiKeys keyboardKey do
                    io.AddKeyEvent (imGuiKey, true)
                if not (io.WantCaptureKeyboardGlobal) then
                    let eventData = { KeyboardKey = keyboardKey; Repeated = key.repeat; Down = true }
                    let eventTrace = EventTrace.debug "World" "processInput2" "KeyboardKeyDown" EventTrace.empty
                    World.publishPlus eventData Nu.Game.Handle.KeyboardKeyDownEvent eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "KeyboardKeyChange" EventTrace.empty
                    World.publishPlus eventData Nu.Game.Handle.KeyboardKeyChangeEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_KEY_UP ->
                let io = ImGui.GetIO ()
                let key = evt.key
                let keyboardKey = key.scancode |> LanguagePrimitives.EnumToValue |> LanguagePrimitives.EnumOfValue
                for imGuiKey in World.toImGuiKeys keyboardKey do
                    io.AddKeyEvent (imGuiKey, false)
                if not (io.WantCaptureKeyboardGlobal) then
                    let eventData = { KeyboardKey = keyboardKey; Repeated = key.repeat; Down = false }
                    let eventTrace = EventTrace.debug "World" "processInput2" "KeyboardKeyUp" EventTrace.empty
                    World.publishPlus eventData Nu.Game.Handle.KeyboardKeyUpEvent eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "KeyboardKeyChange" EventTrace.empty
                    World.publishPlus eventData Nu.Game.Handle.KeyboardKeyChangeEvent eventTrace Nu.Game.Handle true true world
            | SDL_EventType.SDL_EVENT_GAMEPAD_ADDED ->
                GamepadState.add evt.gdevice.which
            | SDL_EventType.SDL_EVENT_GAMEPAD_REMOVED ->
                GamepadState.remove evt.gdevice.which
            | SDL_EventType.SDL_EVENT_GAMEPAD_AXIS_MOTION ->
                match GamepadState.tryGetIndex evt.gaxis.which with // NOTE: indexed as the polling functions are.
                | Some index ->
                    let index = uint index
                    let axis = evt.gaxis.axis |> int |> enum<SDL_GamepadAxis>
                    let value = evt.gaxis.value
                    let eventData = { GamepadAxis = GamepadState.toNuAxisValue value }
                    let eventTrace = EventTrace.debug "World" "processInput2" "GamepadAxisChange" EventTrace.empty
                    World.publishPlus eventData (Nu.Game.Handle.GamepadAxisChangeEvent (GamepadState.toNuAxis axis) index) eventTrace Nu.Game.Handle true true world
                | None -> ()
            | SDL_EventType.SDL_EVENT_GAMEPAD_BUTTON_DOWN ->
                let indexOpt = GamepadState.tryGetIndex evt.gbutton.which |> Option.map uint
                let button = evt.gbutton.button |> int |> enum<SDL_GamepadButton>
                match (indexOpt, GamepadState.tryToNuButton button) with
                | (Some index, Some button) ->
                    let eventData = { GamepadButton = button; Down = true }
                    let eventTrace = EventTrace.debug "World" "processInput2" "GamepadButtonDown" EventTrace.empty
                    World.publishPlus eventData (Nu.Game.Handle.GamepadButtonDownEvent index) eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "GamepadButtonChange" EventTrace.empty
                    World.publishPlus eventData (Nu.Game.Handle.GamepadButtonChangeEvent index) eventTrace Nu.Game.Handle true true world
                | (_, _) -> ()
            | SDL_EventType.SDL_EVENT_GAMEPAD_BUTTON_UP ->
                let indexOpt = GamepadState.tryGetIndex evt.gbutton.which |> Option.map uint
                let button = evt.gbutton.button |> int |> enum<SDL_GamepadButton>
                match (indexOpt, GamepadState.tryToNuButton button) with
                | (Some index, Some button) ->
                    let eventData = { GamepadButton = button; Down = false }
                    let eventTrace = EventTrace.debug "World" "processInput2" "GamepadButtonUp" EventTrace.empty
                    World.publishPlus eventData (Nu.Game.Handle.GamepadButtonUpEvent index) eventTrace Nu.Game.Handle true true world
                    let eventTrace = EventTrace.debug "World" "processInput2" "GamepadButtonChange" EventTrace.empty
                    World.publishPlus eventData (Nu.Game.Handle.GamepadButtonChangeEvent index) eventTrace Nu.Game.Handle true true world
                | (_, _) -> ()
            | _ -> ()

        static member private processIntegrationMessage integrationMessage (world : World) =
            if world.Alive then
                match integrationMessage with
                | BodyPenetrationMessage bodyPenetrationMessage ->
                    match bodyPenetrationMessage.BodyShapeSource.BodyId.BodySource with
                    | :? Entity as entity ->
                        if entity.GetExists world && entity.GetSelected world then
                            let penetrationData =
                                { BodyShapePenetrator = bodyPenetrationMessage.BodyShapeSource
                                  BodyShapePenetratee = bodyPenetrationMessage.BodyShapeTarget
                                  Normal = bodyPenetrationMessage.Normal }
                            let eventTrace = EventTrace.debug "World" "processIntegrationMessage" "" EventTrace.empty
                            World.publishPlus penetrationData entity.BodyPenetrationEvent eventTrace entity false false world
                    | _ -> ()
                | BodySeparationMessage bodySeparationMessage ->
                    match bodySeparationMessage.BodyShapeSource.BodyId.BodySource with
                    | :? Entity as entity ->
                        if entity.GetExists world && entity.GetSelected world then
                            let separationData =
                                { BodyShapeSeparator = bodySeparationMessage.BodyShapeSource
                                  BodyShapeSeparatee = bodySeparationMessage.BodyShapeTarget }
                            let eventTrace = EventTrace.debug "World" "processIntegrationMessage" "" EventTrace.empty
                            World.publishPlus separationData entity.BodySeparationExplicitEvent eventTrace entity false false world
                    | _ -> ()
                | BodyTransformMessage bodyTransformMessage ->
                    let bodyId = bodyTransformMessage.BodyId
                    match bodyId.BodySource with
                    | :? Entity as entity ->
                        if entity.GetExists world && entity.GetSelected world then
                            let center = bodyTransformMessage.Center
                            if not (Single.IsNaN center.X) then
                                entity.SetXtensionPropertyWithoutEvent "AwakeTimeStamp" world.UpdateTime world
                                if  (entity.GetMotionType world).IsManualMotion ||
                                    bodyId.BodyIndex <> Constants.Physics.InternalIndex then
                                    let transformData =
                                        { BodyId = bodyId
                                          BodyCenter = center
                                          BodyRotation = bodyTransformMessage.Rotation
                                          BodyLinearVelocity = bodyTransformMessage.LinearVelocity
                                          BodyAngularVelocity = bodyTransformMessage.AngularVelocity }
                                    let eventTrace = EventTrace.debug "World" "processIntegrationMessage" "" EventTrace.empty
                                    World.publishPlus transformData entity.BodyTransformEvent eventTrace entity false false world
                                else entity.Physics center bodyTransformMessage.Rotation bodyTransformMessage.LinearVelocity bodyTransformMessage.AngularVelocity world
                    | _ -> ()
                | BodyJointBreakMessage bodyJointBreakMessage ->
                    let bodyJointId = bodyJointBreakMessage.BodyJointId
                    match bodyJointId.BodyJointSource with
                    | :? Entity as entity ->
                        if entity.GetExists world && entity.GetSelected world then
                            entity.SetXtensionPropertyWithoutEvent "Broken" true world
                            let breakData =
                                { BodyJointId = bodyJointId
                                  BreakingPoint = bodyJointBreakMessage.BreakingPoint
                                  BreakingOverflow = bodyJointBreakMessage.BreakingOverflow }
                            let eventTrace = EventTrace.debug "World" "processIntegrationMessage" "" EventTrace.empty
                            World.publishPlus breakData entity.BodyJointBreakEvent eventTrace entity false false world
                    | _ -> ()
                | FluidEmitterMessage fluidEmitterMessage ->
                    match fluidEmitterMessage.FluidEmitterId.FluidEmitterSource with
                    | :? Entity as entity ->
                        if entity.GetExists world && entity.GetSelected world then
                            entity.SetXtensionPropertyWithoutEvent "FluidParticles" fluidEmitterMessage.FluidParticles world
                            let eventTrace = EventTrace.debug "World" "processIntegrationMessage" "" EventTrace.empty
                            World.publishPlus fluidEmitterMessage entity.FluidEmitterEvent eventTrace entity false false world
                    | _ -> ()

        /// Sweep the quadtree clean of all empty nodes.
        /// It can make sense to call this after loading a new level.
        static member sweepQuadtree (world : World) =
            Quadtree.sweep world.Quadtree

        /// Sweep the octree clean of all empty nodes.
        /// It can make sense to call this after loading a new level.
        static member sweepOctree (world : World) =
            Octree.sweep world.Octree

        /// Process ImSim for a single frame.
        /// HACK: needed only as a hack for Gaia and other accompanying programs to ensure ImGui simulants are created at a
        /// meaningful time. Do NOT call this in the course of normal operations!
        static member tryProcessSimulants zeroDelta (world : World) =

            // use a finally block to free cached values
            try

                // gather simulants
                world.Timers.UpdateGatherTimer.Restart ()
                let game = Nu.Game.Handle
                let screenOpt = World.getSelectedScreenOpt world
                let groups = World.getGroups1 world // unselected groups too as their Process may hold top-level logic
                match screenOpt with
                | Some screen ->
                    for group in World.getGroups screen world do
                        match world.EntitiesUpdatingOrProcessing.TryGetValue group with
                        | (true, entities) -> WorldModuleInternal2.EntitiesCached.AddRange entities
                        | (false, _) -> ()
                | None -> ()
                world.Timers.UpdateGatherTimer.Stop ()

                // attempt to process game
                world.Timers.UpdateGameTimer.Restart ()
                World.tryProcessGame zeroDelta game world
                world.Timers.UpdateGameTimer.Stop ()

                // attempt to process screen if any
                world.Timers.UpdateScreensTimer.Restart ()
                match screenOpt with
                | Some screen ->
                    if screen.GetExists world then
                        World.tryProcessScreen zeroDelta screen world
                | None -> ()
                world.Timers.UpdateScreensTimer.Stop ()

                // attempt to process groups
                world.Timers.UpdateGroupsTimer.Restart ()
                for group in groups do
                    if group.GetExists world then
                        World.tryProcessGroup zeroDelta group world
                world.Timers.UpdateGroupsTimer.Stop ()

                // attempt to process entities
                world.Timers.UpdateEntitiesTimer.Restart ()
                for entity in WorldModuleInternal2.EntitiesCached do
                    if entity.GetExists world then
                        World.tryProcessEntity zeroDelta entity world
                world.Timers.UpdateEntitiesTimer.Stop ()

            // free cached values
            finally
                WorldModuleInternal2.EntitiesCached.Clear ()

        static member internal sweepSimulants (world : World) =

            // update simulant bookkeeping, collecting simulants to destroy in the process
            for (simulantAddress, simulantJournal) in world.SimulantJournals do
                if not simulantJournal.SimulantUtilized then
                    let simulant = World.deriveFromAddress simulantAddress
                    WorldModuleInternal2.ImSimSimulantsToDestroy.Add (simulantJournal.InitializationTime, simulant)
                    World.setSimulantJournals (SUMap.remove simulantAddress world.SimulantJournals) world
                else
                    if world.Imperative then
                        simulantJournal.SimulantUtilized <- false
                        simulantJournal.SimulantInitializing <- false
                    else
                        let simulantsImSim = SUMap.add simulantAddress { simulantJournal with SimulantUtilized = false; SimulantInitializing = false } world.SimulantJournals
                        World.setSimulantJournals simulantsImSim world
            WorldModuleInternal2.ImSimSimulantsToDestroy.Sort WorldModuleInternal2.ImSimSimulantComparer

            // destroy simulants
            for (_, simulant) in WorldModuleInternal2.ImSimSimulantsToDestroy do World.destroy simulant world
            WorldModuleInternal2.ImSimSimulantsToDestroy.Clear ()

            // update subscription bookkeeping
            for (subscriptionKey, subscriptionJournal) in world.SubscriptionJournals do
                if not subscriptionJournal.SubscriptionUtilized then
                    World.unsubscribe subscriptionJournal.SubscriptionId world
                    World.setSubscriptionJournals (SUMap.remove subscriptionKey world.SubscriptionJournals) world
                else
                    if world.Imperative then
                        subscriptionJournal.SubscriptionUtilized <- false
                    else
                        let simulantsImSim = SUMap.add subscriptionKey { subscriptionJournal with SubscriptionUtilized = false } world.SubscriptionJournals
                        World.setSubscriptionJournals simulantsImSim world

        static member private preUpdateSimulants (world : World) =

            // use a finally block to free cached values
            try

                // gather simulants
                world.Timers.PreUpdateGatherTimer.Restart ()
                let game = Nu.Game.Handle
                let timeAdvancing = world.TimeAdvancing
                let screenOpt = World.getSelectedScreenOpt world
                let groups = match screenOpt with Some screen -> World.getGroups screen world | None -> Seq.empty
                for group in groups do
                    match world.EntitiesUpdatingOrProcessing.TryGetValue group with
                    | (true, entities) -> WorldModuleInternal2.EntitiesCached.AddRange entities
                    | (false, _) -> ()
                world.Timers.PreUpdateGatherTimer.Stop ()

                // pre-update game
                world.Timers.PreUpdateGameTimer.Restart ()
                if timeAdvancing then World.preUpdateGame game world
                world.Timers.PreUpdateGameTimer.Stop ()

                // pre-update screen if any
                world.Timers.PreUpdateScreensTimer.Restart ()
                match screenOpt with
                | Some screen ->
                    if timeAdvancing && screen.GetExists world then
                        World.preUpdateScreen screen world
                | None -> ()
                world.Timers.PreUpdateScreensTimer.Stop ()

                // pre-update groups
                world.Timers.PreUpdateGroupsTimer.Restart ()
                for group in groups do
                    if timeAdvancing && group.GetExists world then
                        World.preUpdateGroup group world
                world.Timers.PreUpdateGroupsTimer.Stop ()

                // pre-update entities
                world.Timers.PreUpdateEntitiesTimer.Restart ()
                for entity in WorldModuleInternal2.EntitiesCached do
                    if entity.GetExists world && (timeAdvancing && not (entity.GetStatic world) || entity.GetAlwaysUpdate world) then
                        World.preUpdateEntity entity world
                world.Timers.PreUpdateEntitiesTimer.Stop ()

            // free cached values
            finally
                WorldModuleInternal2.EntitiesCached.Clear ()

        static member private updateSimulants (world : World) =

            // use a finally block to free cached values
            try

                // gather simulants
                world.Timers.UpdateGatherTimer.Restart ()
                let game = Nu.Game.Handle
                let timeAdvancing = world.TimeAdvancing
                let screens = World.getScreens world
                let selectedScreenOpt = World.getSelectedScreenOpt world
                let groups = World.getGroups1 world // unselected groups too as their Process may hold top-level logic
                match selectedScreenOpt with
                | Some screen ->
                    for group in World.getGroups screen world do
                        match world.EntitiesUpdatingOrProcessing.TryGetValue group with
                        | (true, entities) -> WorldModuleInternal2.EntitiesCached.AddRange entities
                        | (false, _) -> ()
                | None -> ()
                world.Timers.UpdateGatherTimer.Stop ()

                // update game
                world.Timers.UpdateGameTimer.Restart ()
                if timeAdvancing then World.updateGame game world
                World.tryProcessGame false game world
                world.Timers.UpdateGameTimer.Stop ()

                // process screens
                world.Timers.UpdateScreensTimer.Restart ()
                for screen in screens do
                    if timeAdvancing && screen.GetExists world && Option.contains screen selectedScreenOpt then World.updateScreen screen world
                    if screen.GetExists world then World.tryProcessScreen false screen world
                world.Timers.UpdateScreensTimer.Stop ()

                // update groups
                world.Timers.UpdateGroupsTimer.Restart ()
                for group in groups do
                    if timeAdvancing && Option.contains group.Screen selectedScreenOpt && group.GetExists world then World.updateGroup group world
                    if group.GetExists world then World.tryProcessGroup false group world
                world.Timers.UpdateGroupsTimer.Stop ()

                // update entities
                world.Timers.UpdateEntitiesTimer.Restart ()
                for entity in WorldModuleInternal2.EntitiesCached do
                    if entity.GetExists world && (timeAdvancing && not (entity.GetStatic world) || entity.GetAlwaysUpdate world) then
                        World.updateEntity entity world
                    if entity.GetExists world then
                        World.tryProcessEntity false entity world
                world.Timers.UpdateEntitiesTimer.Stop ()

            // free cached values
            finally
                WorldModuleInternal2.EntitiesCached.Clear ()

        static member private postUpdateSimulants (world : World) =

            // use a finally block to free cached values
            try

                // gather simulants
                world.Timers.PostUpdateGatherTimer.Restart ()
                let game = Nu.Game.Handle
                let timeAdvancing = world.TimeAdvancing
                let screenOpt = World.getSelectedScreenOpt world
                let groups = match screenOpt with Some screen -> World.getGroups screen world | None -> []
                for group in groups do
                    match world.EntitiesUpdatingOrProcessing.TryGetValue group with
                    | (true, entities) -> WorldModuleInternal2.EntitiesCached.AddRange entities
                    | (false, _) -> ()
                world.Timers.PostUpdateGatherTimer.Stop ()

                // post-update game
                world.Timers.PostUpdateGameTimer.Restart ()
                if timeAdvancing then World.postUpdateGame game world
                world.Timers.PostUpdateGameTimer.Stop ()

                // post-update screen if any
                world.Timers.PostUpdateScreensTimer.Restart ()
                match screenOpt with
                | Some screen -> if timeAdvancing && screen.GetExists world then World.postUpdateScreen screen world
                | None -> ()
                world.Timers.PostUpdateScreensTimer.Stop ()

                // post-update groups
                world.Timers.PostUpdateGroupsTimer.Restart ()
                for group in groups do
                    if timeAdvancing && group.GetExists world then World.postUpdateGroup group world
                world.Timers.PostUpdateGroupsTimer.Stop ()

                // post-update entities
                world.Timers.PostUpdateEntitiesTimer.Restart ()
                for entity in WorldModuleInternal2.EntitiesCached do
                    if entity.GetExists world && (timeAdvancing && not (entity.GetStatic world) || entity.GetAlwaysUpdate world) then
                        World.postUpdateEntity entity world
                world.Timers.PostUpdateEntitiesTimer.Stop ()

            // free cached values
            finally
                WorldModuleInternal2.EntitiesCached.Clear ()

        static member private renderScreenTransition5 transitionTime (eyeSize : Vector2) renderPass transition (world : World) =
            match renderPass with
            | NormalPass ->
                match transition.DissolveImageOpt with
                | Some dissolveImage ->
                    let progress =
                        match (transitionTime, transition.TransitionLifeTime) with
                        | (TickTime time, TickTime lifeTime) ->
                            let localTime = world.TickTime - time
                            single localTime / single lifeTime
                        | (UpdateTime time, UpdateTime lifeTime) ->
                            let localTime = world.UpdateTime - time
                            single localTime / single lifeTime
                        | (_, _) -> failwithumf ()
                    let alpha = match transition.TransitionType with Incoming -> 1.0f - progress | Outgoing -> progress
                    let color = Color.One.WithA alpha
                    let size = eyeSize.V3
                    let mutable transform = Transform.makeDefault ()
                    transform.Size <- size
                    transform.Elevation <- Single.MaxValue
                    transform.Absolute <- true
                    World.enqueueLayeredOperation2d
                        { Elevation = transform.Elevation
                          Horizon = transform.Horizon
                          AssetTag = dissolveImage
                          RenderOperation2d =
                            RenderSprite
                                { Transform = transform
                                  InsetOpt = ValueNone
                                  ClipOpt = ValueNone
                                  Image = dissolveImage
                                  UserDefinedImages = UserDefinedImages.defaultImages
                                  PipelineName = Constants.Render.PipelineNameDefault
                                  Color = color
                                  Blend = Transparent
                                  Emission = Color.Zero
                                  Flip = Unflipped
                                  UserDefinedSettings = UserDefinedSettings.defaultSettings }}
                        world
                | None -> ()
            | _ -> ()

        static member private renderScreenTransition renderPass (screen : Screen) world =
            match screen.GetTransitionState world with
            | IncomingState transitionTime -> World.renderScreenTransition5 transitionTime world.Eye2dSize renderPass (screen.GetIncoming world) world
            | OutgoingState transitionTime -> World.renderScreenTransition5 transitionTime world.Eye2dSize renderPass (screen.GetOutgoing world) world
            | IdlingState _ -> ()

        /// Check that an element is gathered by a shadow - a visible shadow caster seen by its light, only a static one
        /// when its shadowing is static since then its shadow is kept rather than re-rendered.
        static member private getShadowCasting shadowInterior dynamicShadowing (element : Entity Octelement) =
            element.CastShadow &&
            Octelement.visibleInView shadowInterior true element &&
            (dynamicShadowing || element.Static)

        static member private renderSimulantsInternal8
            (game : Game)
            (screenOpt : Screen option)
            (groups : Group seq)
            (groupsInvisible : Group HashSet)
            (elements3d : Entity Octelement HashSet)
            (elements2d : Entity Quadelement HashSet)
            (renderPass : RenderPass)
            (world : World) =

            // register shadow pass so that it exists in the renderer even when no simulant renders into it, thus
            // ensuring that the renderer receives every shadow map face and shadow cascade level in numerical order
            match renderPass with
            | ShadowPass (_, _, _, _, _, _) | ObstructionPass (_, _, _, _) -> World.enqueueRenderMessage3d (RenderEmptyPass renderPass) world
            | LightMapPass (_, _) | ReflectionPass (_, _) | NormalPass -> ()

            // render game
            World.renderGame renderPass game world

            // render screens
            match screenOpt with
            | Some screen -> World.renderScreen renderPass screen world
            | None -> ()

            // render screen transition
            match World.getSelectedScreenOpt world with
            | Some selectedScreen -> World.renderScreenTransition renderPass selectedScreen world
            | None -> ()

            // render groups
            for group in groups do
                if not (groupsInvisible.Contains group) then
                    World.renderGroup renderPass group world

            // render entities
            world.Timers.RenderEntityMessagesTimer.Restart ()
            if world.Unaccompanied || groupsInvisible.Count = 0 then
                for element in elements3d do
                    if element.VisibleInView then
                        World.renderEntity renderPass element.Entry world
            else
                for element in elements3d do
                    if element.VisibleInView && not (groupsInvisible.Contains element.Entry.Group) then
                        World.renderEntity renderPass element.Entry world
            if world.Unaccompanied || groupsInvisible.Count = 0 then
                for element in elements2d do
                    if element.VisibleInView then
                        World.renderEntity renderPass element.Entry world
            else
                for element in elements2d do
                    if element.VisibleInView && not (groupsInvisible.Contains element.Entry.Group) then
                        World.renderEntity renderPass element.Entry world
            world.Timers.RenderEntityMessagesTimer.Stop ()

        static member private renderSimulantsInternal excludeGlobalLights dynamicLightMapping renderPass (world : World) =

            // use a finally block to free cached values
            try

                // gather simulants
                world.Timers.RenderGatherTimer.Restart ()
                let game = Nu.Game.Handle
                let screenOpt = World.getSelectedScreenOpt world
                let groups = match screenOpt with Some screen -> World.getGroups screen world | None -> Seq.empty
                let groupsInvisible =
                    if world.Accompanied
                    then hashSetPlus HashIdentity.Structural (Seq.filter (fun (group : Group) -> not (group.GetEditing world)) groups)
                    else hashSetPlus HashIdentity.Structural []
                match renderPass with
                | LightMapPass (_, lightMapBounds) ->
                    World.getElements3dInBounds
                        (fun element ->
                            element.VisibleInView &&
                            (dynamicLightMapping || element.Static) &&
                            not (excludeGlobalLights && element.Entry.Has<Light3dFacet> world && (element.Entry.GetLightType world).IsGlobalLight))
                        lightMapBounds WorldModuleInternal2.HashSet3dNormalCached world
                | ShadowPass (_, _, lightType, dynamicShadowing, _, shadowFrustum) ->
                    let shadowInterior = LightType.shouldShadowInterior lightType
                    let shadowCasting = World.getShadowCasting shadowInterior dynamicShadowing
                    World.getElements3dInFrustum shadowCasting shadowFrustum WorldModuleInternal2.HashSet3dNormalCached world
                | ObstructionPass (_, _, _, obstructionFrustum) ->
                    World.getElements3dInFrustum (fun element -> element.CastShadow && Octelement.visibleInView false true element) obstructionFrustum WorldModuleInternal2.HashSet3dNormalCached world
                | ReflectionPass (_, _) ->
                    () // nothing qualifies here yet
                | NormalPass ->
                    World.getElements3dInView WorldModuleInternal2.HashSet3dNormalCached world
                match renderPass with
                | LightMapPass (_, _) -> ()
                | ShadowPass (_, _, _, _, _, _) -> ()
                | ObstructionPass (_, _, _, _) -> ()
                | ReflectionPass (_, _) -> ()
                | NormalPass -> World.getElements2dInView WorldModuleInternal2.HashSet2dNormalCached world
                world.Timers.RenderGatherTimer.Stop ()

                // render simulants
                World.renderSimulantsInternal8
                    game screenOpt groups groupsInvisible
                    WorldModuleInternal2.HashSet3dNormalCached WorldModuleInternal2.HashSet2dNormalCached renderPass world

            // free cached values
            finally
                WorldModuleInternal2.HashSet3dNormalCached.Clear ()
                WorldModuleInternal2.HashSet2dNormalCached.Clear ()

        static member private renderSimulants lightMapRenderRequested vistaShadowRenderRequested world =

            // render simulants normally, doing so first since rendering them is what requests the obstruction pass
            // that this frame's light maps and surfaces need
            World.renderSimulantsInternal false false NormalPass world
            let obstructionRenderRequestOpt = World.getObstructionRenderRequestOpt world

            // render light maps
            if lightMapRenderRequested then
                let lightProbes = World.getLightProbesInView world
                let lightProbesStale = Seq.filter (fun (lightProbe : Entity) -> lightProbe.GetProbeStale world) lightProbes
                for lightProbe in lightProbesStale do
                    let id = lightProbe.GetId world
                    let excludeGlobalLights = lightProbe.GetExcludeGlobalLights world
                    let bounds = lightProbe.GetProbeBounds world
                    let boundsPlus = bounds.ScaleUniform 4.0f // TODO: allow user to specify bounds scalar?
                    let renderPass = LightMapPass (id, boundsPlus)
                    World.renderSimulantsInternal excludeGlobalLights false renderPass world

                    // render the probe's obstruction pass looking straight down over its capture bounds when
                    // surface weather wants obstruction so that what the probe captures is sheltered like the scene
                    match obstructionRenderRequestOpt with
                    | Some (_, obstructionHeight) ->
                        let obstructionCenter = boundsPlus.Center
                        let obstructionForward = v3Down
                        let obstructionUp = obstructionForward.OrthonormalUp
                        let obstructionSpan = max boundsPlus.Size.X boundsPlus.Size.Z
                        let obstructionView = Matrix4x4.CreateLookAt (obstructionCenter, obstructionCenter + obstructionForward, obstructionUp)
                        let obstructionProjection = Matrix4x4.CreateOrthographic (obstructionSpan, obstructionSpan, -obstructionHeight, obstructionHeight)
                        let obstructionFrustum = Frustum (obstructionView * obstructionProjection)
                        World.renderSimulantsInternal false false (ObstructionPass (Some id, obstructionView, obstructionProjection, obstructionFrustum)) world
                    | None -> ()

                    // render the light map
                    World.enqueueRenderMessage3d (RenderLightMap (RenderSkyBoxLightMap { LightProbeId = id; RenderPass = renderPass })) world
                    lightProbe.SetProbeStale false world

            // render the dynamic light map from simulants around the eye, or around any origin override, when a sky's
            // light mapping isn't baked, including only static ones when it's static, unless light mapping is disabled
            let lightMappingEnabled = (World.getRenderer3dConfig world).LightMappingEnabled
            let eyeCenter = World.getEye3dCenter world
            match Seq.tryFind (fun (sky : Entity) -> sky.GetLightMappingType world <> BakedLightMapping) (World.getSkiesInView world) with
            | Some sky when lightMappingEnabled ->
                let lightMapOrigin = Option.defaultValue eyeCenter (sky.GetLightMapOriginOverride world)
                let lightMapExtent = v3Dup (max 0.0f (sky.GetLightMapCutoff world))
                let lightMapBounds = box3 (lightMapOrigin - lightMapExtent) (lightMapExtent * 2.0f)
                let dynamicLightMapping = sky.GetLightMappingType world = DynamicLightMapping
                let renderPass = LightMapPass (sky.GetId world, lightMapBounds)
                World.renderSimulantsInternal false dynamicLightMapping renderPass world
                World.enqueueRenderMessage3d
                    (RenderLightMap
                        (RenderDynamicLightMap
                            { Origin = lightMapOrigin
                              Temporal = sky.GetLightMapTemporal world
                              FacesPerFrame = sky.GetLightMapFacesPerFrame world
                              RenderPass = renderPass }))
                    world
            | Some _ | None -> ()

            // create shadow pass descriptors, none when shadowing is disabled since the renderer wouldn't draw them
            let lightShadowingEnabled = (World.getRenderer3dConfig world).LightShadowingEnabled
            let lights = World.getLights3dInView world
            let shadowPassDescriptorsSortable =
                [|for light in lights do
                    let shadowingType = light.GetShadowingType world
                    if lightShadowingEnabled && shadowingType.IsShadowing then
                        let shadowFrustum =
                            light.ComputeShadowFrustum world
                        let shadowInView =
                            let frustumInterior = world.Eye3dFrustumInterior
                            let frustumExterior = world.Eye3dFrustumExterior
                            match light.GetPresence world with
                            | Interior -> frustumInterior.Intersects shadowFrustum
                            | Exterior -> frustumExterior.Intersects shadowFrustum || frustumInterior.Intersects shadowFrustum
                            | Omnipresent -> true
                        if shadowInView then
                            let distanceSquared = eyeCenter.DistanceSquared (light.ComputeLightOrigin world)
                            (distanceSquared :> IComparable, (shadowFrustum, light))|] // OPTIMIZATION: boxing here to avoid it downstream.

            // sort shadow pass descriptors
            let shadowPassDescriptors =
                shadowPassDescriptorsSortable
                |> Array.sortWith (fun (frustum, _) (frustum2, _) -> frustum.CompareTo frustum2)
                |> Array.map snd

            // render simulant shadows
            let staticShadowPasses = world.WorldExtension.StaticShadowPasses
            let mutable shadowTexturesCount = 0
            let mutable shadowMapsCount = 0
            let mutable shadowCascadesCount = 0
            for (shadowFrustum, light : Entity) in shadowPassDescriptors do
                let lightType = light.GetLightType world
                let shadowingType = light.GetShadowingType world
                match lightType with
                | PointLight _ ->
                    if shadowMapsCount < Constants.Render.ShadowMapsMax then

                        // grab light info
                        let lightId = light.GetId world
                        let shadowOrigin = light.GetPosition world
                        let shadowNearDistance = Constants.Render.NearPlaneDistanceInterior
                        let shadowFarDistance = max (light.GetLightCutoff world) (shadowNearDistance * 2.0f)

                        // construct eye rotations
                        let eyeRotations =
                            [|(v3Right, v3Down)     // (+x) right
                              (v3Left, v3Down)      // (-x) left
                              (v3Up, v3Back)        // (+y) top
                              (v3Down, v3Forward)   // (-y) bottom
                              (v3Back, v3Down)      // (+z) back
                              (v3Forward, v3Down)|] // (-z) front

                        // construct projection
                        let shadowProjection = Matrix4x4.CreatePerspectiveFieldOfView (MathF.PI_OVER_2, 1.0f, shadowNearDistance, shadowFarDistance)

                        // construct face passes
                        let shadowPasses =
                            Array.init 6 (fun i ->
                                let (eyeForward, eyeUp) = eyeRotations[i]
                                let shadowRotation = Quaternion.CreateLookAt (eyeForward, eyeUp)
                                let shadowView = Matrix4x4.CreateLookAt (shadowOrigin, shadowOrigin + eyeForward, eyeUp)
                                let shadowFrustum = Frustum (shadowView * shadowProjection)
                                ShadowPass (lightId, Some (i, shadowView, shadowProjection), lightType, shadowingType.IsDynamicShadowing, shadowRotation, shadowFrustum))

                        // send just the face passes of a static shadow whose casters the renderer keeps
                        let mutable shadowKept = not shadowingType.IsDynamicShadowing
                        if shadowKept then
                            for shadowPass in shadowPasses do
                                shadowKept <- staticShadowPasses.Send shadowPass && shadowKept
                        if shadowKept then
                            for shadowPass in shadowPasses do
                                World.enqueueRenderMessage3d (RenderKeptShadowPass shadowPass) world

                        // otherwise send the face passes with their casters, using a finally block to free cached
                        // values
                        else
                            try

                                // gather simulants for rendering
                                // OPTIMIZATION: gather simulants for all faces once over the cube the faces span,
                                // then cull them per face below.
                                world.Timers.RenderGatherTimer.Restart ()
                                let game = Nu.Game.Handle
                                let screenOpt = World.getSelectedScreenOpt world
                                let groups = match screenOpt with Some screen -> World.getGroups screen world | None -> Seq.empty
                                let groupsInvisible =
                                    if world.Accompanied
                                    then hashSetPlus HashIdentity.Structural (Seq.filter (fun (group : Group) -> not (group.GetEditing world)) groups)
                                    else hashSetPlus HashIdentity.Structural []
                                let shadowBox = box3 (shadowOrigin - v3Dup shadowFarDistance) (v3Dup (shadowFarDistance * 2.0f))
                                let shadowInterior = LightType.shouldShadowInterior lightType
                                World.getElements3dInBounds
                                    (World.getShadowCasting shadowInterior shadowingType.IsDynamicShadowing)
                                    shadowBox WorldModuleInternal2.HashSet3dNormalCached world
                                world.Timers.RenderGatherTimer.Stop ()

                                // render faces
                                for shadowPass in shadowPasses do

                                    // grab face frustum
                                    let shadowFrustum = match shadowPass with ShadowPass (_, _, _, _, _, frustum) -> frustum | _ -> failwithumf ()

                                    // cull the gathered casters to this face, keeping Omnipresent casters in every
                                    // face just as the gather above does since their bounds don't describe where
                                    // they render
                                    for element in WorldModuleInternal2.HashSet3dNormalCached do
                                        let presence = element.Presence
                                        if presence.IsOmnipresent || shadowFrustum.Intersects element.Bounds then
                                            WorldModuleInternal2.HashSet3dShadowFaceCached.Add element |> ignore<bool>

                                    // render
                                    World.renderSimulantsInternal8
                                        game screenOpt groups groupsInvisible
                                        WorldModuleInternal2.HashSet3dShadowFaceCached WorldModuleInternal2.HashSet2dNormalCached
                                        shadowPass world
                                    WorldModuleInternal2.HashSet3dShadowFaceCached.Clear ()

                            // free cached values
                            finally
                                WorldModuleInternal2.HashSet3dNormalCached.Clear ()
                                WorldModuleInternal2.HashSet3dShadowFaceCached.Clear ()

                        // fin
                        shadowMapsCount <- inc shadowMapsCount

                | SpotLight (_, _, _) ->
                    if shadowTexturesCount < Constants.Render.ShadowTexturesMax then

                        // send just the pass of a static shadow whose casters the renderer keeps, otherwise
                        // the pass with its casters
                        let shadowPass = ShadowPass (light.GetId world, None, lightType, shadowingType.IsDynamicShadowing, light.GetRotation world, shadowFrustum)
                        if not shadowingType.IsDynamicShadowing && staticShadowPasses.Send shadowPass
                        then World.enqueueRenderMessage3d (RenderKeptShadowPass shadowPass) world
                        else World.renderSimulantsInternal false false shadowPass world
                        shadowTexturesCount <- inc shadowTexturesCount

                | DirectionalLight _ ->
                    if shadowTexturesCount < Constants.Render.ShadowTexturesMax then
                        World.renderSimulantsInternal false false (ShadowPass (light.GetId world, None, lightType, shadowingType.IsDynamicShadowing, light.GetRotation world, shadowFrustum)) world
                        shadowTexturesCount <- inc shadowTexturesCount

                | CascadedLight ->
                    if shadowCascadesCount < Constants.Render.ShadowCascadesMax then

                        // compute shadow info
                        let lightId = light.GetId world
                        let shadowOrigin = world.Eye3dCenter
                        let shadowCutoff = light.GetLightCutoff world
                        let shadowRotation = light.GetRotation world
                        let shadowForward = shadowRotation.Down
                        let shadowUp = shadowForward.OrthonormalUp
                        let shadowNearDistance = Constants.Render.NearPlaneDistanceInterior
                        let shadowFarDistance = max shadowCutoff (shadowNearDistance * 2.0f)

                        // compute eye values
                        let eyeRotation = World.getEye3dRotation world
                        let eyeForward = eyeRotation.Forward
                        let eyeUp = eyeForward.OrthonormalUp
                        let eyeView = Matrix4x4.CreateLookAt (eyeCenter, eyeCenter + eyeForward, eyeUp)
                        let eyeFov = World.getEye3dFieldOfView world
                        let eyeAspectRatio = World.getEye3dAspectRatio world

                        // compute a bounding sphere for each cascade's section of the eye frustum so a cascade's size
                        // doesn't change as the eye rotates (which would make shadows swim and change resolution)
                        let shadowCascadeIndex = shadowCascadesCount
                        let sections =
                            [|for i in 0 .. dec Constants.Render.ShadowCascadeLevels do
                                let sectionNear =
                                    match i with
                                    | 0 -> Constants.Render.NearPlaneDistanceInterior
                                    | _ -> Math.ShadowCascadeSplit (Constants.Render.ShadowCascadeSplitLambda, Constants.Render.NearPlaneDistanceInterior, shadowFarDistance, dec i, Constants.Render.ShadowCascadeLevels)
                                let sectionFar = Math.ShadowCascadeSplit (Constants.Render.ShadowCascadeSplitLambda, Constants.Render.NearPlaneDistanceInterior, shadowFarDistance, i, Constants.Render.ShadowCascadeLevels)
                                let sectionProjection = Matrix4x4.CreatePerspectiveFieldOfView (eyeFov, eyeAspectRatio, sectionNear, sectionFar)
                                let sectionFrustum = Frustum (eyeView * sectionProjection)
                                let sectionCornersWorld = sectionFrustum.Corners
                                let sectionCenterWorld = Array.sum sectionCornersWorld / single sectionCornersWorld.Length
                                let mutable sectionRadius = 0.0f
                                for corner in sectionCornersWorld do
                                    sectionRadius <- max sectionRadius (corner - sectionCenterWorld).Magnitude

                                // keep the cascade's last radius while it fits, otherwise refitting it in coarse steps,
                                // since any change of radius resizes its texels, making every shadow edge in it jump.
                                // The eye's field of view may change every frame, such as with a vehicle's speed.
                                let radiusIndex = shadowCascadeIndex * Constants.Render.ShadowCascadeLevels + i
                                let radiusKept = WorldModuleInternal2.ShadowCascadeRadii[radiusIndex]
                                if sectionRadius > radiusKept || sectionRadius < radiusKept * Constants.Render.ShadowCascadeRadiusUsageMin then
                                    let steps = Constants.Render.ShadowCascadeRadiusSteps
                                    WorldModuleInternal2.ShadowCascadeRadii[radiusIndex] <- MathF.Pow (2.0f, ceil (MathF.Log2 sectionRadius * steps) / steps)
                                (sectionCenterWorld, WorldModuleInternal2.ShadowCascadeRadii[radiusIndex])|]

                        // compute cull frustum
                        // NOTE: cascade spheres reach past the cutoff at the frustum's far corners, so the cull volume reaches
                        // as far as they do, and further in depth to include casters toward the light (which get pancaked onto
                        // cascade near planes).
                        let cascadeDepthExtension = shadowFarDistance * Constants.Render.ShadowCascadeDepthExtension
                        let cullReach = sections |> Array.map (fun (center, radius) -> (center - shadowOrigin).Magnitude + radius) |> Array.max
                        let cullWidth = cullReach * 2.0f
                        let cullView = Matrix4x4.CreateLookAt (shadowOrigin, shadowOrigin + shadowForward, shadowUp)
                        let cullProjection = Matrix4x4.CreateOrthographic (cullWidth, cullWidth, -cascadeDepthExtension - cullReach, cascadeDepthExtension + cullReach)
                        let cullFrustum = Frustum (cullView * cullProjection)

                        // use a finally block to free cached values
                        try

                            // gather for all cascades for rendering once, then cull them per cascade below
                            world.Timers.RenderGatherTimer.Restart ()
                            let game = Nu.Game.Handle
                            let screenOpt = World.getSelectedScreenOpt world
                            let groups = match screenOpt with Some screen -> World.getGroups screen world | None -> Seq.empty
                            let groupsInvisible =
                                if world.Accompanied
                                then hashSetPlus HashIdentity.Structural (Seq.filter (fun (group : Group) -> not (group.GetEditing world)) groups)
                                else hashSetPlus HashIdentity.Structural []
                            let shadowInterior = LightType.shouldShadowInterior CascadedLight
                            World.getElements3dInFrustum (fun element -> element.CastShadow && Octelement.visibleInView shadowInterior true element) cullFrustum WorldModuleInternal2.HashSet3dNormalCached world
                            World.getElements2dInView WorldModuleInternal2.HashSet2dNormalCached world
                            world.Timers.RenderGatherTimer.Stop ()

                            // every cascade maps depth with the same scale so that exponential shadow depths (and thus
                            // shadow darkness) match across cascades; the scale spans the largest cascade plus the gather
                            // extent toward the light so that gathered casters keep their true depths rather than being
                            // pancaked onto a near plane right next to what they shadow (which would erase the depth
                            // difference that exponential shadows need)
                            let cascadeDiameterMax = sections |> Array.map (fun (_, radius) -> radius * 2.0f) |> Array.max
                            let cascadeDepthScale = cascadeDiameterMax + cascadeDepthExtension

                            // render cascades
                            for i in 0 .. dec Constants.Render.ShadowCascadeLevels do

                                // snap the section center to whole shadow texels in light space so that static shadows
                                // don't shimmer as the eye translates
                                // https://learn.microsoft.com/en-us/windows/win32/dxtecharts/common-techniques-to-improve-shadow-depth-maps
                                let (sectionCenterWorld, sectionRadius) = sections[i]
                                let shadowResolution = world.GeometryViewport.ShadowCascadeResolution
                                let shadowTexelSize = sectionRadius * 2.0f / single shadowResolution.X
                                let lightView = Matrix4x4.CreateLookAt (v3Zero, shadowForward, shadowUp)
                                let sectionCenterLight = sectionCenterWorld.Transform lightView
                                let sectionCenterLightSnapped =
                                    v3
                                        (floor (sectionCenterLight.X / shadowTexelSize) * shadowTexelSize)
                                        (floor (sectionCenterLight.Y / shadowTexelSize) * shadowTexelSize)
                                        sectionCenterLight.Z
                                let sectionCenterSnapped = sectionCenterLightSnapped.Transform lightView.Inverted

                                // compute ortho view and projection; depth starts at the light-facing end of the cascade's cull
                                // volume (the gather extent past its sphere's edge, as the view looks along the light) and spans
                                // the shared scale, so only casters beyond the gather extent would ever be pancaked
                                let sectionViewOrtho = Matrix4x4.CreateLookAt (sectionCenterSnapped, sectionCenterSnapped + shadowForward, shadowUp)
                                let sectionDepthNear = -sectionRadius - cascadeDepthExtension
                                let sectionProjectionOrtho =
                                    Matrix4x4.CreateOrthographicOffCenter
                                        (-sectionRadius, sectionRadius, -sectionRadius, sectionRadius, sectionDepthNear, sectionDepthNear + cascadeDepthScale)

                                // compute this cascade's cull frustum - its square in light space, reaching toward the light by
                                // the gather extent (since casters there can shadow it) and ending at the far side of its
                                // sphere (since nothing beyond can shadow inside it)
                                let cascadeCullProjection =
                                    Matrix4x4.CreateOrthographicOffCenter
                                        (-sectionRadius, sectionRadius, -sectionRadius, sectionRadius, -sectionRadius - cascadeDepthExtension, sectionRadius)
                                let cascadeCullFrustum = Frustum (sectionViewOrtho * cascadeCullProjection)

                                // cull the gathered casters to this cascade so smaller cascades don't draw everything, keeping
                                // Omnipresent casters in every cascade just as the gather above does since their bounds don't
                                // describe where they render
                                for element in WorldModuleInternal2.HashSet3dNormalCached do
                                    let presence = element.Presence
                                    if presence.IsOmnipresent || cascadeCullFrustum.Intersects element.Bounds then
                                        WorldModuleInternal2.HashSet3dCascadeCached.Add element |> ignore<bool>

                                // render
                                World.renderSimulantsInternal8
                                    game screenOpt groups groupsInvisible
                                    WorldModuleInternal2.HashSet3dCascadeCached WorldModuleInternal2.HashSet2dNormalCached
                                    (ShadowPass (lightId, Some (i, sectionViewOrtho, sectionProjectionOrtho), lightType, shadowingType.IsDynamicShadowing, shadowRotation, cascadeCullFrustum)) world
                                WorldModuleInternal2.HashSet3dCascadeCached.Clear ()

                        // free cached values
                        finally
                            WorldModuleInternal2.HashSet3dNormalCached.Clear ()
                            WorldModuleInternal2.HashSet3dCascadeCached.Clear ()
                            WorldModuleInternal2.HashSet2dNormalCached.Clear ()

                        // fin
                        shadowCascadesCount <- inc shadowCascadesCount

            // finish sending static shadow passes
            staticShadowPasses.Finish ()

            // render the vista shadows of cascaded lights as requested, each covering its terrain's vista bounds
            // override or else its terrain, or its own vista bounds when it has no terrain, as seen along the light
            // from static casters alone, so that a static scene stays shadowed past the light's cascades
            if vistaShadowRenderRequested then
                for light in lights do
                    if light.GetVistaShadowsStale world then
                        if (light.GetLightType world).IsCascadedLight then
                            let shadowingType = light.GetShadowingType world
                            if shadowingType.IsShadowing then // otherwise left stale until it's shadowing
                                let vistaBounds =
                                    match tryResolve (light.GetTerrain world) light with
                                    | Some terrain when terrain.GetExists world && terrain.Has<TerrainFacet> world ->
                                        match terrain.GetVistaBoundsOverride world with
                                        | Some vistaBoundsOverride -> vistaBoundsOverride
                                        | None -> terrain.GetBounds world
                                    | Some _ | None -> light.GetVistaBounds world
                                if vistaBounds.Size.X > 0.0f && vistaBounds.Size.Z > 0.0f then
                                    let lightId = light.GetId world
                                    let struct (vistaView, vistaProjection, vistaCullFrustum) = light.ComputeVistaShadow vistaBounds world
                                    let vistaFaceInfo = (Constants.Render.ShadowVistaLevel, vistaView, vistaProjection)
                                    let renderPass = ShadowPass (lightId, Some vistaFaceInfo, CascadedLight, false, light.GetRotation world, vistaCullFrustum)
                                    World.renderSimulantsInternal false false renderPass world
                                    World.enqueueRenderMessage3d (RenderShadowVista { LightId = lightId; RenderPass = renderPass }) world
                                light.SetVistaShadowsStale false world
                        else light.SetVistaShadowsStale false world

            // render the obstruction pass looking straight down when requested, centered ahead of the eye by a portion
            // of its span as the eye faces horizontally, leading less as it looks up or down, so that less of it is
            // wasted behind the eye, and snapping its center to its texels in its own plane so that what it shelters
            // doesn't shimmer as the eye moves
            match obstructionRenderRequestOpt with
            | Some (obstructionSpan, obstructionHeight) ->
                let obstructionForward = v3Down
                let obstructionUp = obstructionForward.OrthonormalUp
                let obstructionRight = (obstructionForward.Cross obstructionUp).Normalized
                let texelLength = obstructionSpan / single (max Constants.Render.ObstructionResolution 1)
                let snap (value : single) = MathF.Round (value / texelLength) * texelLength
                let eyeForward = world.Eye3dRotation.Forward
                let eyeFacing = v3 eyeForward.X 0.0f eyeForward.Z
                let leadCenter = world.Eye3dCenter + eyeFacing * (obstructionSpan * Constants.Render.ObstructionLead)
                let alongRight = leadCenter.Dot obstructionRight
                let alongUp = leadCenter.Dot obstructionUp
                let obstructionCenter = leadCenter + obstructionRight * (snap alongRight - alongRight) + obstructionUp * (snap alongUp - alongUp)
                let obstructionView = Matrix4x4.CreateLookAt (obstructionCenter, obstructionCenter + obstructionForward, obstructionUp)
                let obstructionProjection = Matrix4x4.CreateOrthographic (obstructionSpan, obstructionSpan, -obstructionHeight, obstructionHeight)
                let obstructionFrustum = Frustum (obstructionView * obstructionProjection)
                World.renderSimulantsInternal false false (ObstructionPass (None, obstructionView, obstructionProjection, obstructionFrustum)) world
            | None -> ()

            // acknowledge the obstruction pass request, doing so last since rendering any pass may request it again
            World.acknowledgeObstructionRenderRequest world

        static member private processInput (world : World) =
            if SDL3.SDL_WasInit SDL_InitFlags.SDL_INIT_EVENTS <> LanguagePrimitives.EnumOfValue 0u then
                SdlEvents.poll ()
            MouseState.update ()
            KeyboardState.update ()
            GamepadState.update ()
            let mutable alive = world.Alive
            let mutable polledEvent = SDL.SDL_Event ()
            while
                alive &&
                SdlEvents.tryConsume &polledEvent do
                World.processInput2 polledEvent world
                alive <- world.Alive
            if not alive then
                World.exit world

        static member private processPhysics2d world =
            let physicsEngine = World.getPhysicsEngine2d world
            match physicsEngine.TryIntegrate world.ScaledDelta with
            | Some integrationMessages ->
                let eventTrace = EventTrace.debug "World" "processPhysics2d" "" EventTrace.empty
                World.publishPlus { IntegrationMessages = integrationMessages } Nu.Game.Handle.IntegrationEvent eventTrace Nu.Game.Handle false false world
                for message in integrationMessages do
                    World.processIntegrationMessage message world
            | None -> ()

        static member private processPhysics3d world =
            let physicsEngine = World.getPhysicsEngine3d world
            match physicsEngine.TryIntegrate world.ScaledDelta with
            | Some integrationMessages ->
                let eventTrace = EventTrace.debug "World" "processPhysics3d" "" EventTrace.empty
                World.publishPlus { IntegrationMessages = integrationMessages } Nu.Game.Handle.IntegrationEvent eventTrace Nu.Game.Handle false false world
                for message in integrationMessages do
                    World.processIntegrationMessage message world
            | None -> ()

        static member private processPhysics world =
            World.processPhysics3d world
            World.processPhysics2d world

        /// Clean up the resources held by the world.
        static member cleanUp (world : World) =
            for screen in World.getScreens world do World.destroyScreen screen world
            world.WorldExtension.Plugin.CleanUp world
            world.WorldExtension.JobGraph.CleanUp ()
            World.unregisterGame Nu.Game.Handle world
            World.cleanUpSubsystems world |> ignore

        /// Run the game engine with the given handlers, but don't clean up at the end.
        static member runWithoutCleanUp runWhile preProcess perProcess postProcess imGuiProcess imGuiPostProcess firstFrameCallbackOpt (world : World) =

            // run loop if user-defined run-while predicate passes
            world.Timers.FrameTimer.Restart ()
            if world.Alive && runWhile world then

                // run user-defined pre-process callbacks
                world.Timers.PreProcessTimer.Restart ()
                World.preProcess world
                preProcess world
                world.Timers.PreProcessTimer.Stop ()
                if world.Alive then

                    // process screen transitioning
                    // NOTE: not bothering to do timing on this.
                    World.processScreenTransitioning world
                    if world.Alive then

                        // process HID inputs
                        world.Timers.InputTimer.Restart ()
                        World.processInput world
                        world.Timers.InputTimer.Stop ()
                        if world.Alive then

                            // pre-update simulants
                            world.Timers.PreUpdateTimer.Restart ()
                            World.preUpdateSimulants world
                            world.Timers.PreUpdateTimer.Stop ()
                            if world.Alive then

                                // update simulants
                                world.Timers.UpdateTimer.Restart ()
                                World.setUpdatingSimulants true world
                                World.updateSimulants world
                                World.setUpdatingSimulants false world
                                world.Timers.UpdateTimer.Stop ()
                                if world.Alive then

                                    // post-update simulants
                                    world.Timers.PostUpdateTimer.Restart ()
                                    World.postUpdateSimulants world
                                    world.Timers.PostUpdateTimer.Stop ()
                                    if world.Alive then

                                        // run user-defined per-process callbacks
                                        world.Timers.PerProcessTimer.Restart ()
                                        World.perProcess world
                                        perProcess world
                                        world.Timers.PerProcessTimer.Stop ()
                                        if world.Alive then

                                            // process coroutines
                                            world.Timers.CoroutinesTimer.Restart ()
                                            World.processCoroutines world
                                            world.Timers.CoroutinesTimer.Stop ()
                                            if world.Alive then

                                                // process tasklets that have been scheduled and are ready to run
                                                world.Timers.TaskletsTimer.Restart ()
                                                World.setEndFrameProcessingStarted true world
                                                World.processTasklets world
                                                World.setEndFrameProcessingStarted false world
                                                world.Timers.TaskletsTimer.Stop ()
                                                if world.Alive then

                                                    // destroy simulants that have been marked for destruction at the end of frame
                                                    world.Timers.DestructionTimer.Restart ()
                                                    World.processImSim world
                                                    World.destroySimulants world
                                                    world.Timers.DestructionTimer.Stop ()
                                                    if world.Alive then

                                                        // run engine and user-defined post-process callbacks
                                                        world.Timers.PostProcessTimer.Restart ()
                                                        World.postProcess world
                                                        postProcess world
                                                        world.Timers.PostProcessTimer.Stop ()
                                                        if world.Alive then

                                                            // render simulants, skipping culling upon request (like when a light probe needs to be rendered)
                                                            world.Timers.RenderMessagesTimer.Restart ()
                                                            let lightMapRenderRequested = World.getLightMapRenderRequested world
                                                            let vistaShadowRenderRequested = // left pending while disabled so it's fulfilled once enabled
                                                                World.getVistaShadowRenderRequested world &&
                                                                (World.getRenderer3dConfig world).LightShadowVistaEnabled
                                                            World.acknowledgeLightMapRenderRequest world
                                                            if vistaShadowRenderRequested then World.acknowledgeVistaShadowRenderRequest world
                                                            World.renderSimulants lightMapRenderRequested vistaShadowRenderRequested world
                                                            world.Timers.RenderMessagesTimer.Stop ()
                                                            if world.Alive then

                                                                // process audio
                                                                world.Timers.AudioTimer.Restart ()
                                                                if SDL3.SDL_WasInit SDL_InitFlags.SDL_INIT_AUDIO <> LanguagePrimitives.EnumOfValue 0u then
                                                                    let audioPlayer = World.getAudioPlayer world
                                                                    let audioMessages = audioPlayer.PopMessages ()
                                                                    audioPlayer.Play audioMessages
                                                                world.Timers.AudioTimer.Stop ()

                                                                // process main thread time recording
                                                                world.Timers.MainThreadTime <- world.Timers.MainThreadTimer.Elapsed

                                                                // process rendering (1/2)
                                                                let rendererProcess = World.getRendererProcess world
                                                                if Option.isNone firstFrameCallbackOpt then rendererProcess.RequestSwap ()

                                                                // process frame pacing mechanics unless the tick delta is overridden
                                                                if world.Timers.MainThreadTimer.IsRunning && world.TickDeltaOverride.IsNone then

                                                                    // automatically enable frame pacing when need is detected
                                                                    if not world.FramePacing then
                                                                        let frameTimeMinimum = GameTime.DesiredFrameTimeMinimum
                                                                        if world.Timers.MainThreadTimer.Elapsed.TotalSeconds < frameTimeMinimum * 0.9 then
                                                                            WorldModuleInternal2.FramePaceIssues <- inc WorldModuleInternal2.FramePaceIssues
                                                                        WorldModuleInternal2.FramePaceChecks <- inc WorldModuleInternal2.FramePaceChecks
                                                                        if WorldModuleInternal2.FramePaceIssues = 15 then World.setFramePacing true world
                                                                        if WorldModuleInternal2.FramePaceChecks % 30 = 0 then WorldModuleInternal2.FramePaceIssues <- 0

                                                                    // pace frame when enabled
                                                                    if world.FramePacing then
                                                                        let frameTimeMinimum = GameTime.DesiredFrameTimeMinimum
                                                                        GcStallProfiler.beginIdle ()
                                                                        while world.Timers.MainThreadTimer.Elapsed.TotalSeconds < frameTimeMinimum do
                                                                            let timeToSleep = frameTimeMinimum - world.Timers.MainThreadTimer.Elapsed.TotalSeconds
                                                                            if timeToSleep > 0.008 then Thread.Sleep 7
                                                                            elif timeToSleep > 0.004 then Thread.Sleep 3
                                                                            elif timeToSleep > 0.002 then Thread.Sleep 1
                                                                            else Thread.Yield () |> ignore<bool>
                                                                        GcStallProfiler.endIdle ()

                                                                // process main thread timer
                                                                world.Timers.MainThreadTimer.Restart ()

                                                                // process additional frame time recording
                                                                world.Timers.ImGuiTime <- world.Timers.ImGuiTimer.Elapsed

                                                                // process imgui frame
                                                                world.Timers.ImGuiTimer.Restart ()
                                                                let imGui = World.getImGui world
                                                                imGui.BeginFrame (single world.DateDelta.TotalSeconds)
                                                                World.imGuiProcess world
                                                                imGuiProcess world
                                                                imGui.InputFrame ()
                                                                let drawData = imGui.RenderFrame ()
                                                                World.clearEditDeferrals world
                                                                world.Timers.ImGuiTimer.Stop ()

                                                                // ensure window viewport is sensible before
                                                                // rendering since SDL's window resize callback can
                                                                // come in a frame late, computing the window
                                                                // properties again since the resize may change the
                                                                // window's size, which the renderer sizes its
                                                                // resolve texture by to fit the viewport
                                                                let windowProperties =
                                                                    let windowProperties = Option.defaultValue WindowProperties.empty (World.tryGetWindowProperties world)
                                                                    if  windowProperties.WidthPixels < world.WindowViewport.Outer.Width ||
                                                                        windowProperties.HeightPixels < world.WindowViewport.Outer.Height ||
                                                                        world.WindowViewport.Inner.Width > world.WindowViewport.Bounds.Width ||
                                                                        world.WindowViewport.Inner.Height > world.WindowViewport.Bounds.Height ||
                                                                        world.WindowViewport.Bounds.Width > world.WindowViewport.Outer.Width ||
                                                                        world.WindowViewport.Bounds.Height > world.WindowViewport.Outer.Height then
                                                                        World.processWindowResize world
                                                                        Option.defaultValue WindowProperties.empty (World.tryGetWindowProperties world)
                                                                    else windowProperties

                                                                // process rendering (2/2)
                                                                rendererProcess.SubmitMessages
                                                                    world.DateTime
                                                                    world.Eye3dFrustumInterior
                                                                    world.Eye3dFrustumExterior
                                                                    world.Eye3dCenter
                                                                    world.Eye3dRotation
                                                                    world.Eye3dFieldOfView
                                                                    world.Eye2dCenter
                                                                    world.Eye2dSize
                                                                    world.GeometryViewport
                                                                    world.WindowViewport
                                                                    windowProperties
                                                                    drawData

                                                                // post-process imgui frame
                                                                World.imGuiPostProcess world
                                                                imGuiPostProcess world

                                                                // signal that rendering is ready when appropriate
                                                                match firstFrameCallbackOpt with
                                                                | Some firstFrameCallback -> firstFrameCallback ()
                                                                | None -> ()

                                                                // process physics at the very end of the frame, just before time advances. It follows all
                                                                // updates so that it consumes what they requested while stepping by the same time delta
                                                                // that they used, and follows rendering and imgui so that everything in a frame is drawn
                                                                // from the poses that its updates saw. Coming after submission also keeps it from
                                                                // delaying the frame while overlapping it with the render thread.
                                                                world.Timers.PhysicsTimer.Restart ()
                                                                World.processPhysics world
                                                                world.Timers.PhysicsTimer.Stop ()

                                                                // process time and recur
                                                                world.Timers.FrameTimer.Stop ()
                                                                GcStallProfiler.endFrame world.Timers
                                                                World.processTime world
                                                                if world.TimeAdvancing then World.publish () (Events.TimeAdvanceEvent --> Game) Game world
                                                                World.runWithoutCleanUp runWhile preProcess perProcess postProcess imGuiProcess imGuiPostProcess None world

        /// Run the game engine using the given world and returning exit code upon termination.
        static member runWithCleanUp runWhile preProcess perProcess postProcess imGuiProcess imGuiPostProcess firstFrameCallbackOpt world =
            try World.runWithoutCleanUp runWhile preProcess perProcess postProcess imGuiProcess imGuiPostProcess firstFrameCallbackOpt world
                World.cleanUp world
                Constants.Engine.ExitCodeSuccess
            with exn ->
                Log.error (scstring exn)
                World.cleanUp world
                Constants.Engine.ExitCodeFailure

[<AutoOpen>]
module EntityDispatcherModule =

    /// The ImSim dispatcher for entities.
    type [<AbstractClass>] EntityDispatcherImSim (is2d, physical) =
        inherit EntityDispatcher (is2d, physical)

        override this.TryProcess (zeroDelta, entity, world) =
            let context = world.ContextImSim
            World.scopeEntity entity [] world
            if zeroDelta then
                let timeAdvancing = world.TimeAdvancing
                let updateDelta = world.UpdateDelta
                let clockDelta = world.ClockDelta
                let tickDelta = world.TickDelta
                if timeAdvancing then World.clearTimeAdvancement world
                this.Process (entity, world)
                if timeAdvancing then World.restoreTimeAdvancement timeAdvancing updateDelta clockDelta tickDelta world
            else this.Process (entity, world)
#if DEBUG
            if world.ContextImSim <> entity.EntityAddress then
                Log.warnOnce
                    ("ImSim context expected to be " +
                     scstring entity.EntityAddress + " but was " +
                     scstring world.ContextImSim + ". Did you forget to call the appropriate World.end function?")
#endif
            World.setContextAndDeclared context entity.EntityAddress world

        /// ImSim process an entity.
        abstract Process : entity : Entity * world : World -> unit
        default this.Process (_, _) = ()

    /// An ImSim 2d entity dispatcher.
    type [<AbstractClass>] Entity2dDispatcherImSim (physical) =
        inherit EntityDispatcherImSim (true, physical)

        static member Properties =
            [define Entity.Size Constants.Engine.Entity2dSizeDefault]

    /// An ImSim 2d contour dispatcher.
    type [<AbstractClass>] Contour2dDispatcherImSim (physical) =
        inherit EntityDispatcherImSim (true, physical)

        static member Properties =
            [define Entity.OverflowAbsolute true
             define Entity.Size Constants.Engine.Entity2dSizeDefault
             define Entity.ClipOpt None]

    /// An ImSim gui entity dispatcher.
    type [<AbstractClass>] GuiDispatcherImSim () =
        inherit EntityDispatcherImSim (true, false)

        static member Facets =
            [typeof<LayoutFacet>]

        static member Properties =
            [define Entity.Absolute true
             define Entity.Size Constants.Engine.EntityGuiSizeDefault
             define Entity.Presence Omnipresent
             define Entity.TimeScaled false
             define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
             define Entity.Layout Manual
             define Entity.LayoutMargin v2Zero
             define Entity.LayoutOrder 0
             define Entity.DockType DockCenter
             define Entity.GridPosition v2iZero]

    /// An ImSim 3d entity dispatcher.
    type [<AbstractClass>] Entity3dDispatcherImSim (physical) =
        inherit EntityDispatcherImSim (false, physical)

        static member Properties =
            [define Entity.Size Constants.Engine.Entity3dSizeDefault]

    /// An ImSim vui dispatcher (gui in 3d).
    type [<AbstractClass>] VuiDispatcherImSim () =
        inherit EntityDispatcherImSim (false, false)

        static member Properties =
            [define Entity.Size Constants.Engine.EntityVuiSizeDefault]

    type World with

        static member inline signalEntity<'model, 'message, 'command when 'message :> Message and 'command :> Command> (signal : Signal) (entity : Entity) world =
            match entity.GetDispatcher world with
            | :? EntityDispatcher<'model, 'message, 'command> as dispatcher ->
                Signal.processSignal dispatcher.Message dispatcher.Command (entity.ModelGeneric<'model> ()) signal entity world
            | _ ->
                Log.info "Failed to send signal to entity."

    and Entity with

        /// Send a signal to the entity, explicitly specifing MMCC types.
        member this.SignalPlus<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal world =
            World.signalEntity<'model, 'message, 'command> signal this world

    /// The MMCC dispatcher for entities.
    and [<AbstractClass>] EntityDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command>
        (is2d, physical, makeInitial : World -> 'model) =
        inherit EntityDispatcher (is2d, physical)

        new (is2d, physical, initial : 'model) =
            EntityDispatcher<'model, 'message, 'command> (is2d, physical, fun _ -> initial)

        /// Get the entity's model.
        member this.GetModel (entity : Entity) world : 'model =
            entity.GetModelGeneric<'model> world

        /// Set the entity's model.
        member this.SetModel (model : 'model) (entity : Entity) world =
            entity.SetModelGeneric<'model> model world

        /// The entity's model lens.
        member this.Model (entity : Entity) =
            lens (nameof this.Model) entity (this.GetModel entity) (flip this.SetModel entity)

        override this.Register (entity, world) =
            let property = World.getEntityModelProperty entity world
            let model =
                match property.DesignerValue with
                | _ when property.DesignerType = typeof<unit> -> makeInitial world
                | :? 'model as model -> model
                | null -> null :> obj :?> 'model
                | modelObj ->
                    try let model = modelObj |> valueToSymbol |> symbolToValue
                        property.DesignerType <- typeof<'model>
                        property.DesignerValue <- model
                        model
                    with _ ->
                        Log.warnOnce "Could not convert existing entity model to new type. Falling back on initial model value."
                        makeInitial world
            World.setEntityModelGeneric<'model> true false model entity world |> ignore<bool>

        override this.Physics (center, rotation, linearVelocity, angularVelocity, entity, world) =
            let model = this.GetModel entity world
            let (signals, model) = this.Physics (center, rotation, linearVelocity, angularVelocity, model, entity, world)
            this.SetModel model entity world
            for signal in signals do
                Signal.processSignal this.Message this.Command (this.Model entity) signal entity world

        override this.Render (renderPass, entity, world) =
            this.Render (this.GetModel entity world, renderPass, entity, world)

        override this.Edit (operation, entity, world) =
            let model = entity.GetModelGeneric<'model> world
            let (signals, model) = this.Edit (model, operation, entity, world)
            this.SetModel model entity world
            for signal in signals do
                Signal.processSignal this.Message this.Command (this.Model entity) signal entity world

        [<DebuggerHidden>]
        override this.Signal (signalObj : obj, entity, world) =
            match signalObj with
            | :? 'message as message -> World.signalEntity<'model, 'message, 'command> message entity world
            | :? 'command as command -> World.signalEntity<'model, 'message, 'command> command entity world
            | _ ->
                try let message = signalObj |> valueToSymbol |> symbolToValue : 'message
                    World.signalEntity<'model, 'message, 'command> message entity world
                with _ ->
                    try let command = signalObj |> valueToSymbol |> symbolToValue : 'command
                        World.signalEntity<'model, 'message, 'command> command entity world
                    with _ ->
                        Log.errorOnce
                            ("Incompatible signal type received by entity (signal = '" + scstring signalObj + "'; entity = '" + scstring entity + "').\n" +
                             "This may come about due to sending an incorrect signal type to the entity or due to too significant a change in the signal type when reloading code.")

        override this.TryGetFallbackModel<'a> (modelSymbol, entity, world) =
            this.GetFallbackModel (modelSymbol, entity, world) :> obj :?> 'a |> Some

        override this.TrySynchronize (initializing, reinitializing, entity, world) =
            let contentOld = World.getEntityContent entity world
            let model = this.GetModel entity world
            let definitions = this.Definitions (model, entity)
            let entities = this.Content (model, entity)
            let content = Content.composite entity.Name definitions entities
            Content.synchronizeEntity initializing reinitializing contentOld content entity entity world
            World.setEntityContent content entity world

        override this.TryTruncateModel<'a> (model : 'a) =
            match model :> obj with
            | :? 'model as model -> Some (this.TruncateModel model :> obj :?> 'a)
            | _ -> None

        override this.TryUntruncateModel<'a> (incoming : 'a, entity, world) =
            match incoming :> obj with
            | :? 'model as incoming ->
                let current = entity.GetModelGeneric<'model> world
                Some (this.UntruncateModel (current, incoming) :> obj :?> 'a)
            | _ -> None

        /// The fallback model value.
        abstract GetFallbackModel : modelSymbol : Symbol * entity : Entity * world : World -> 'model
        default this.GetFallbackModel (_, _, world) = makeInitial world

        /// The entity's own MMCC definitions.
        abstract Definitions : model : 'model * entity : Entity -> Entity DefinitionContent list
        default this.Definitions (_, _) = []

        /// The message handler of the MMCC programming model.
        abstract Message : model : 'model * message : 'message * entity : Entity * world : World -> Signal list * 'model
        default this.Message (model, _, _, _) = just model

        /// The physics application handler for the MMCC programming model.
        abstract Physics : center : Vector3 * rotation : Quaternion * linearVelocity : Vector3 * angularVelocity : Vector3 * model : 'model * entity : Entity * world : World -> Signal list * 'model
        default this.Physics (_, _, _, _, model, _, _) = just model

        /// Implements additional editing behavior for an entity via the ImGui API.
        abstract Edit : model : 'model * op : EditOperation * entity : Entity * world : World -> Signal list * 'model
        default this.Edit (model, _, _, _) = just model

        /// The command handler of the MMCC programming model.
        abstract Command : model : 'model * command : 'command * entity : Entity * world : World -> unit
        default this.Command (_, _, _, _) = ()

        /// The content specifier of the MMCC programming model.
        abstract Content : model : 'model * entity : Entity -> EntityContent list
        default this.Content (_, _) = []

        /// Render the entity using the given model.
        abstract Render : model : 'model * renderPass : RenderPass * entity : Entity * world : World -> unit
        default this.Render (_, _, _, _) = ()

        /// Truncate the given model.
        abstract TruncateModel : model : 'model -> 'model
        default this.TruncateModel model = model

        /// Untruncate the given model.
        abstract UntruncateModel : current : 'model * incoming : 'model -> 'model
        default this.UntruncateModel (_, incoming) = incoming

    /// A 2d entity dispatcher.
    type [<AbstractClass>] Entity2dDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (physical, makeInitial : World -> 'model) =
        inherit EntityDispatcher<'model, 'message, 'command> (true, physical, makeInitial)

        new (physical, initial : 'model) =
            Entity2dDispatcher<'model, 'message, 'command> (physical, fun _ -> initial)

        static member Properties =
            [define Entity.Size Constants.Engine.Entity2dSizeDefault]

    /// A 2d contour dispatcher.
    type [<AbstractClass>] Contour2dDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (physical, makeInitial : World -> 'model) =
        inherit EntityDispatcher<'model, 'message, 'command> (true, physical, makeInitial)

        new (physical, initial : 'model) =
            Contour2dDispatcher<'model, 'message, 'command> (physical, fun _ -> initial)

        static member Properties =
            [define Entity.OverflowAbsolute true
             define Entity.Size Constants.Engine.Entity2dSizeDefault
             define Entity.ClipOpt None]

    /// A gui entity dispatcher.
    type [<AbstractClass>] GuiDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (makeInitial : World -> 'model) =
        inherit EntityDispatcher<'model, 'message, 'command> (true, false, makeInitial)

        new (initial : 'model) =
            GuiDispatcher<'model, 'message, 'command> (fun _ -> initial)

        static member Facets =
            [typeof<LayoutFacet>]

        static member Properties =
            [define Entity.Absolute true
             define Entity.Size Constants.Engine.EntityGuiSizeDefault
             define Entity.Presence Omnipresent
             define Entity.TimeScaled false
             define Entity.ColorDisabled Constants.Gui.ColorDisabledDefault
             define Entity.Layout Manual
             define Entity.LayoutMargin v2Zero
             define Entity.LayoutOrder 0
             define Entity.DockType DockCenter
             define Entity.GridPosition v2iZero]

    /// A 3d entity dispatcher.
    type [<AbstractClass>] Entity3dDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (physical, makeInitial : World -> 'model) =
        inherit EntityDispatcher<'model, 'message, 'command> (false, physical, makeInitial)

        new (physical, initial : 'model) =
            Entity3dDispatcher<'model, 'message, 'command> (physical, fun _ -> initial)

        static member Properties =
            [define Entity.Size Constants.Engine.Entity3dSizeDefault]

    /// A vui dispatcher (gui in 3d).
    type [<AbstractClass>] VuiDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (makeInitial : World -> 'model) =
        inherit EntityDispatcher<'model, 'message, 'command> (false, false, makeInitial)

        static member Properties =
            [define Entity.Size Constants.Engine.EntityVuiSizeDefault]

/// Entity PropertyDescriptor functions.
[<RequireQualifiedAccess>]
module EntityPropertyDescriptor =

    /// Check that the described property exists for the given entity.
    let containsPropertyDescriptor propertyName (entity : Entity) world =
        propertyName = Constants.Engine.NamePropertyName ||
        PropertyDescriptor.containsPropertyDescriptor<EntityState> propertyName entity world

    /// Get the property descriptors for the given entity.
    let getPropertyDescriptors (entity : Entity) world =
        PropertyDescriptor.getPropertyDescriptors<EntityState> entity world
        |> Seq.map snd
        |> Seq.insertAt 0 { PropertyName = Constants.Engine.NamePropertyName; PropertyType = typeof<string> }

    /// Get the editor-categorized property descriptors for the given entity.
    let getCategorizedPropertyDescriptors (entity : Entity) world =
        PropertyDescriptor.getPropertyDescriptors<EntityState> entity world
        |> Seq.insertAt 0 (ValueNone, { PropertyName = Constants.Engine.NamePropertyName; PropertyType = typeof<string> })
        |> Seq.groupBy (fun (lateBindingsOpt, propertyDescriptor) ->
            match lateBindingsOpt with
            | ValueNone ->
                match propertyDescriptor.PropertyName with
                | Constants.Engine.NamePropertyName
                | Constants.Engine.SurnamesPropertyName
                | Constants.Engine.MountOptPropertyName
                | nameof Entity.PropagationSourceOpt
                | Constants.Engine.OverlayNameOptPropertyName -> (1, Left "Ambient")
                | Constants.Engine.ModelPropertyName -> (2, Left "Model")
                | nameof Entity.Degrees | nameof Entity.DegreesLocal
                | nameof Entity.Elevation | nameof Entity.ElevationLocal
                | nameof Entity.Offset | nameof Entity.Overflow
                | nameof Entity.Position | nameof Entity.PositionLocal
                | nameof Entity.Presence
                | nameof Entity.Rotation | nameof Entity.RotationLocal
                | nameof Entity.Scale | nameof Entity.ScaleLocal
                | nameof Entity.Size -> (3, Left "Transform")
                | _ -> (4, Left "Configuration")
            | ValueSome lateBindings ->
                match propertyDescriptor.PropertyName with
                | nameof Entity.Material -> (5, Left "Material")
                | nameof Entity.MaterialProperties -> (6, Left "Material Properties")
                | _ -> (Int32.MaxValue, Right lateBindings))
        |> Seq.sortBy (function ((i, Left name), _) -> (i, Left name) | ((i, Right (ty : Type)), _) -> (i, Right (not (ty.IsAssignableTo typeof<Dispatcher>), ty.Name)))
        |> Seq.map (fun ((_, category), descriptors) -> (category, Seq.map snd descriptors))

    /// Get whether the described property is editable.
    let getEditable propertyDescriptor =
        match propertyDescriptor.PropertyName with
        | Constants.Engine.OverlayNameOptPropertyName
        | Constants.Engine.FacetNamesPropertyName
        | nameof Entity.PropagatedDescriptorOpt
        | nameof Entity.Rotation
        | nameof Entity.RotationLocal
        | nameof Entity.Angles
        | nameof Entity.AnglesLocal
        | nameof Entity.PermafrozenPreBatches
        | nameof Entity.PermafrozenNavShapes
        | nameof Entity.PermafrozenBodyShapes -> false
        | nameof Entity.Degrees
        | nameof Entity.DegreesLocal -> true
        | propertyName -> not (Reflection.isPropertyNonPersistentByName propertyName)

    /// Get the value of the described property for the given entity.
    let getValue propertyDescriptor (entity : Entity) world : obj =
        match PropertyDescriptor.tryGetValue propertyDescriptor entity world with
        | Some value -> value
        | None -> null

    /// Attempt to set the value of the described property for the given entity.
    let trySetValue (value : obj) propertyDescriptor (entity : Entity) world =

        // pull string quotes out of string
        let value =
            match value with
            | :? string as str -> str.Replace ("\"", "") :> obj
            | _ -> value

        // change property
        match propertyDescriptor.PropertyName with

        // change the surnames property
        | nameof Entity.Surnames ->
            let surnames = value :?> string array
            if Array.forall (fun (name : string) -> name.IndexOfAny Symbol.IllegalNameCharsArray = -1) surnames then
                let target = Nu.Entity (entity.Group.GroupAddress <-- rtoa surnames)
                World.renameEntityImmediate entity target world
                Right ()
            else Left ("Invalid entity surnames '" + scstring surnames + "'.")

        // change the name property
        | Constants.Engine.NamePropertyName ->
            let name = value :?> string
            if name.IndexOfAny Symbol.IllegalNameCharsArray = -1 then
                let targetNames =
                    entity.Group.GroupAddress.Names
                    |> flip Array.append (Array.allButLast entity.Surnames)
                    |> Array.add name
                let target = Nu.Entity targetNames
                World.renameEntityImmediate entity target world
                Right ()
            else Left ("Invalid entity name '" + name + "'.")

        // change facet names
        | Constants.Engine.FacetNamesPropertyName ->
            let facetNames = value :?> string Set
            World.trySetEntityFacetNames facetNames entity world |> Either.mapRight ignore

        // change the property dynamically
        | _ ->
            match propertyDescriptor.PropertyName with
            | Constants.Engine.OverlayNameOptPropertyName ->
                World.trySetEntityOverlayNameOpt (value :?> string option) entity world
            | _ ->
                PropertyDescriptor.trySetValue propertyDescriptor value entity world |> ignore
                Right ()

[<AutoOpen>]
module GroupDispatcherModule =

    /// The ImSim dispatcher for groups.
    type [<AbstractClass>] GroupDispatcherImSim () =
        inherit GroupDispatcher ()

        override this.TryProcess (zeroDelta, group, world) =
            let context = world.ContextImSim
            World.scopeGroup group [] world
            if zeroDelta then
                let timeAdvancing = world.TimeAdvancing
                let updateDelta = world.UpdateDelta
                let clockDelta = world.ClockDelta
                let tickDelta = world.TickDelta
                if timeAdvancing then World.clearTimeAdvancement world
                this.Process (group, world)
                if timeAdvancing then World.restoreTimeAdvancement timeAdvancing updateDelta clockDelta tickDelta world
            else this.Process (group, world)
#if DEBUG
            if world.ContextImSim <> group.GroupAddress then
                Log.warnOnce
                    ("ImSim context expected to be " +
                     scstring group.GroupAddress + " but was " +
                     scstring world.ContextImSim + ". Did you forget to call the appropriate World.end function?")
#endif
            World.setContextAndDeclared context group.GroupAddress world

        /// ImSim process a group.
        abstract Process : group : Group * world : World -> unit
        default this.Process (_, _) = ()

    type World with

        static member inline signalGroup<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal (group : Group) world =
            match group.GetDispatcher world with
            | :? GroupDispatcher<'model, 'message, 'command> as dispatcher ->
                Signal.processSignal dispatcher.Message dispatcher.Command (group.ModelGeneric<'model> ()) signal group world
            | _ ->
                Log.info "Failed to send signal to group."

    and Group with

        /// Send a signal to the group, explicitly specifing MMCC types.
        member this.SignalPlus<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal world =
            World.signalGroup<'model, 'message, 'command> signal this world

    /// The MMCC dispatcher for groups.
    and [<AbstractClass>] GroupDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (makeInitial : World -> 'model) =
        inherit GroupDispatcher ()

        new (initial : 'model) =
            GroupDispatcher<'model, 'message, 'command> (fun _ -> initial)

        /// Get the group's model.
        member this.GetModel (group : Group) world : 'model =
            group.GetModelGeneric<'model> world

        /// Set the group's model.
        member this.SetModel (model : 'model) (group : Group) world =
            group.SetModelGeneric<'model> model world

        /// The group's model lens.
        member this.Model (group : Group) =
            lens (nameof this.Model) group (this.GetModel group) (flip this.SetModel group)

        override this.Register (group, world) =
            let property = World.getGroupModelProperty group world
            let model =
                match property.DesignerValue with
                | _ when property.DesignerType = typeof<unit> -> makeInitial world
                | :? 'model as model -> model
                | null -> null :> obj :?> 'model
                | modelObj ->
                    try let model = modelObj |> valueToSymbol |> symbolToValue
                        property.DesignerType <- typeof<'model>
                        property.DesignerValue <- model
                        model
                    with _ ->
                        Log.warnOnce "Could not convert existing group model to new type. Falling back on initial model value."
                        makeInitial world
            World.setGroupModelGeneric<'model> true false model group world |> ignore<bool>

        override this.Render (renderPass, group, world) =
            this.Render (this.GetModel group world, renderPass, group, world)

        override this.Edit (operation, group, world) =
            let model = group.GetModelGeneric<'model> world
            let (signals, model) = this.Edit (model, operation, group, world)
            this.SetModel model group world
            for signal in signals do
                Signal.processSignal this.Message this.Command (this.Model group) signal group world

        [<DebuggerHidden>]
        override this.Signal (signalObj : obj, group, world) =
            match signalObj with
            | :? 'message as message -> World.signalGroup<'model, 'message, 'command> message group world
            | :? 'command as command -> World.signalGroup<'model, 'message, 'command> command group world
            | _ ->
                try let message = signalObj |> valueToSymbol |> symbolToValue : 'message
                    World.signalGroup<'model, 'message, 'command> message group world
                with _ ->
                    try let command = signalObj |> valueToSymbol |> symbolToValue : 'command
                        World.signalGroup<'model, 'message, 'command> command group world
                    with _ ->
                        Log.errorOnce
                            ("Incompatible signal type received by group (signal = '" + scstring signalObj + "'; group = '" + scstring group + "').\n" +
                             "This may come about due to sending an incorrect signal type to the group or due to too significant a change in the signal type when reloading code.")

        override this.TryGetFallbackModel<'a> (modelSymbol, group, world) =
            this.GetFallbackModel (modelSymbol, group, world) :> obj :?> 'a |> Some

        override this.TrySynchronize (initializing, reinitializing, group, world) =
            let contentOld = World.getGroupContent group world
            let model = this.GetModel group world
            let definitions = this.Definitions (model, group)
            let entities = this.Content (model, group)
            let content = Content.group group.Name definitions entities
            Content.synchronizeGroup initializing reinitializing contentOld content group group world
            World.setGroupContent content group world

        override this.TryTruncateModel<'a> (model : 'a) =
            match model :> obj with
            | :? 'model as model -> Some (this.TruncateModel model :> obj :?> 'a)
            | _ -> None

        override this.TryUntruncateModel<'a> (incoming : 'a, group, world) =
            match incoming :> obj with
            | :? 'model as incoming ->
                let current = group.GetModelGeneric<'model> world
                Some (this.UntruncateModel (current, incoming) :> obj :?> 'a)
            | _ -> None

        /// The fallback model value.
        abstract GetFallbackModel : Symbol * Group * World -> 'model
        default this.GetFallbackModel (_, _, world) = makeInitial world

        /// The group's own MMCC definitions.
        abstract Definitions : model : 'model * group : Group -> Group DefinitionContent list
        default this.Definitions (_, _) = []

        /// The message handler of the MMCC programming model.
        abstract Message : model : 'model * message : 'message * group : Group * world : World -> Signal list * 'model
        default this.Message (model, _, _, _) = just model

        /// The command handler of the MMCC programming model.
        abstract Command : model : 'model * command : 'command * group : Group * world : World -> unit
        default this.Command (_, _, _, _) = ()

        /// The content specifier of the MMCC programming model.
        abstract Content : model : 'model * group : Group -> EntityContent list
        default this.Content (_, _) = []

        /// Render the group using the given model.
        abstract Render : model : 'model * renderPass : RenderPass * group : Group * world : World -> unit
        default this.Render (_, _, _, _) = ()

        /// Implements additional editing behavior for a group via the ImGui API.
        abstract Edit : model : 'model * op : EditOperation * group : Group * world : World -> Signal list * 'model
        default this.Edit (model, _, _, _) = just model

        /// Truncate the given model.
        abstract TruncateModel : model : 'model -> 'model
        default this.TruncateModel model = model

        /// Untruncate the given model.
        abstract UntruncateModel : current : 'model * incoming : 'model -> 'model
        default this.UntruncateModel (_, incoming) = incoming

/// Group PropertyDescriptor functions.
[<RequireQualifiedAccess>]
module GroupPropertyDescriptor =

    /// Check that the described property exists for the given group.
    let containsPropertyDescriptor propertyName (group : Group) world =
        PropertyDescriptor.containsPropertyDescriptor<GroupState> propertyName group world

    /// Get the property descriptors for the given group.
    let getPropertyDescriptors (group : Group) world =
        PropertyDescriptor.getPropertyDescriptors<GroupState> group world |> Seq.map snd

    /// Get the editor-categorized property descriptors for the given group.
    let getCategorizedPropertyDescriptors (group : Group) world =
        PropertyDescriptor.getPropertyDescriptors<GroupState> group world
        |> Seq.groupBy (fun (lateBindingsOpt, propertyDescriptor) ->
            match (lateBindingsOpt, propertyDescriptor.PropertyName) with
            | (ValueNone, Constants.Engine.NamePropertyName) -> (1, Left "Ambient")
            | (ValueNone, Constants.Engine.ModelPropertyName) -> (2, Left "Model")
            | (ValueNone, _) -> (3, Left "Built-In")
            | (ValueSome containing, _) -> (Int32.MaxValue, Right containing))
        |> Seq.sortBy (function ((i, Left name), _) -> (i, Left name) | ((i, Right ty), _) -> (i, Right ty.Name))
        |> Seq.map (fun ((_, category), descriptors) -> (category, Seq.map snd descriptors))

    /// Get whether the described property is editable.
    let getEditable propertyDescriptor =
        let propertyName = propertyDescriptor.PropertyName
        not (Reflection.isPropertyNonPersistentByName propertyName)

    /// Get the value of the described property for the given group.
    let getValue propertyDescriptor (group : Group) world : obj =
        match PropertyDescriptor.tryGetValue propertyDescriptor group world with
        | Some value -> value
        | None -> null

    /// Attempt to set the value of the described property for the given group.
    let trySetValue (value : obj) propertyDescriptor (group : Group) world =
        
        // pull string quotes out of string
        let value =
            match value with
            | :? string as str -> str.Replace ("\"", "") :> obj
            | _ -> value
            
        // change the name property
        match propertyDescriptor.PropertyName with
        | Constants.Engine.NamePropertyName ->
            Left "Changing the name of a group after it has been created is not yet implemented."

        // change the property dynamically
        | _ ->
            PropertyDescriptor.trySetValue propertyDescriptor value group world |> ignore
            Right ()

[<AutoOpen>]
module ScreenDispatcherModule =

    let private ScreenDispatcherImSimTryProcessSubscriptionName = string Gen.id

    /// The ImSim dispatcher for screens.
    type [<AbstractClass>] ScreenDispatcherImSim () =
        inherit ScreenDispatcher ()

        override this.TryProcess (zeroDelta, screen, world) =
            let context = world.ContextImSim
            World.scopeScreen screen [] world
            let results = World.doSubscriptionToSelectionEvents ScreenDispatcherImSimTryProcessSubscriptionName screen world
            if zeroDelta then
                let timeAdvancing = world.TimeAdvancing
                let updateDelta = world.UpdateDelta
                let clockDelta = world.ClockDelta
                let tickDelta = world.TickDelta
                if timeAdvancing then World.clearTimeAdvancement world
                this.Process (FQueue.ofSeq results, screen, world)
                if timeAdvancing then World.restoreTimeAdvancement timeAdvancing updateDelta clockDelta tickDelta world
            else this.Process (FQueue.ofSeq results, screen, world)
#if DEBUG
            if world.ContextImSim <> screen.ScreenAddress then
                Log.warnOnce
                    ("ImSim context expected to be " +
                     scstring screen.ScreenAddress + " but was " +
                     scstring world.ContextImSim + ". Did you forget to call World.endGroup?")
#endif
            World.setContextAndDeclared context screen.ScreenAddress world

        /// ImSim process a screen.
        abstract Process : selectionResults : SelectionEventData FQueue * screen : Screen * world : World -> unit
        default this.Process (_, _, _) = ()

    type World with

        static member inline signalScreen<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal (screen : Screen) world =
            match screen.GetDispatcher world with
            | :? ScreenDispatcher<'model, 'message, 'command> as dispatcher ->
                Signal.processSignal dispatcher.Message dispatcher.Command (screen.ModelGeneric<'model> ()) signal screen world
            | _ ->
                Log.info "Failed to send signal to screen."

    and Screen with

        /// Send a signal to the screen, explicitly specifing MMCC types.
        member this.SignalPlus<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal world =
            World.signalScreen<'model, 'message, 'command> signal this world

    /// The MMCC dispatcher for screens.
    and [<AbstractClass>] ScreenDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (makeInitial : World -> 'model) =
        inherit ScreenDispatcher ()

        new (initial : 'model) =
            ScreenDispatcher<'model, 'message, 'command> (fun _ -> initial)

        /// Get the screen's model.
        member this.GetModel (screen : Screen) world : 'model =
            screen.GetModelGeneric<'model> world

        /// Set the screen's model.
        member this.SetModel (model : 'model) (screen : Screen) world =
            screen.SetModelGeneric<'model> model world

        /// The screen's model lens.
        member this.Model (screen : Screen) =
            lens (nameof this.Model) screen (this.GetModel screen) (flip this.SetModel screen)

        override this.Register (screen, world) =
            let property = World.getScreenModelProperty screen world
            let model =
                match property.DesignerValue with
                | _ when property.DesignerType = typeof<unit> -> makeInitial world
                | :? 'model as model -> model
                | null -> null :> obj :?> 'model
                | modelObj ->
                    try let model = modelObj |> valueToSymbol |> symbolToValue
                        property.DesignerType <- typeof<'model>
                        property.DesignerValue <- model
                        model
                    with _ ->
                        Log.warnOnce "Could not convert existing screen model to new type. Falling back on initial model value."
                        makeInitial world
            World.setScreenModelGeneric<'model> true false model screen world |> ignore<bool>

        override this.Render (renderPass, screen, world) =
            this.Render (this.GetModel screen world, renderPass, screen, world)

        override this.Edit (operation, screen, world) =
            let model = screen.GetModelGeneric<'model> world
            let (signals, model) = this.Edit (model, operation, screen, world)
            this.SetModel model screen world
            for signal in signals do
                Signal.processSignal this.Message this.Command (this.Model screen) signal screen world

        [<DebuggerHidden>]
        override this.Signal (signalObj : obj, screen, world) =
            match signalObj with
            | :? 'message as message -> World.signalScreen<'model, 'message, 'command> message screen world
            | :? 'command as command -> World.signalScreen<'model, 'message, 'command> command screen world
            | _ ->
                try let message = signalObj |> valueToSymbol |> symbolToValue : 'message
                    World.signalScreen<'model, 'message, 'command> message screen world
                with _ ->
                    try let command = signalObj |> valueToSymbol |> symbolToValue : 'command
                        World.signalScreen<'model, 'message, 'command> command screen world
                    with _ ->
                        Log.errorOnce
                            ("Incompatible signal type received by screen (signal = '" + scstring signalObj + "'; screen = '" + scstring screen + "').\n" +
                             "This may come about due to sending an incorrect signal type to the screen or due to too significant a change in the signal type when reloading code.")

        override this.TryGetFallbackModel<'a> (modelSymbol, screen, world) =
            this.GetFallbackModel (modelSymbol, screen, world) :> obj :?> 'a |> Some

        override this.TrySynchronize (initializing, reinitializing, screen, world) =
            let contentOld = World.getScreenContent screen world
            let model = this.GetModel screen world
            let definitions = this.Definitions (model, screen)
            let groups = this.Content (model, screen)
            let content = Content.screen screen.Name false Vanilla definitions groups
            Content.synchronizeScreen initializing reinitializing contentOld content screen screen world
            World.setScreenContent content screen world

        override this.TryTruncateModel<'a> (model : 'a) =
            match model :> obj with
            | :? 'model as model -> Some (this.TruncateModel model :> obj :?> 'a)
            | _ -> None

        override this.TryUntruncateModel<'a> (incoming : 'a, screen, world) =
            match incoming :> obj with
            | :? 'model as incoming ->
                let current = screen.GetModelGeneric<'model> world
                Some (this.UntruncateModel (current, incoming) :> obj :?> 'a)
            | _ -> None

        /// The fallback model value.
        abstract GetFallbackModel : modelSymbol : Symbol * screen : Screen * world : World -> 'model
        default this.GetFallbackModel (_, _, world) = makeInitial world

        /// The screen's own MMCC definitions.
        abstract Definitions : model : 'model * screen : Screen -> Screen DefinitionContent list
        default this.Definitions (_, _) = []

        /// The message handler of the MMCC programming model.
        abstract Message : model : 'model * message : 'message * screen : Screen * world : World -> Signal list * 'model
        default this.Message (model, _, _, _) = just model

        /// The command handler of the MMCC programming model.
        abstract Command : model : 'model * command : 'command * screen : Screen * world : World -> unit
        default this.Command (_, _, _, _) = ()

        /// The content specifier of the MMCC programming model.
        abstract Content : model : 'model * screen : Screen -> GroupContent list
        default this.Content (_, _) = []

        /// Render the screen using the given model.
        abstract Render : model : 'model * renderPass : RenderPass * screen : Screen * world : World -> unit
        default this.Render (_, _, _, _) = ()

        /// Implements additional editing behavior for a screen via the ImGui API.
        abstract Edit : model : 'model * op :  EditOperation * screen : Screen * world : World -> Signal list * 'model
        default this.Edit (model, _, _, _) = just model

        /// Truncate the given model.
        abstract TruncateModel : model : 'model -> 'model
        default this.TruncateModel model = model

        /// Untruncate the given model.
        abstract UntruncateModel : current : 'model * incoming : 'model -> 'model
        default this.UntruncateModel (_, incoming) = incoming

/// Screen PropertyDescriptor functions.
[<RequireQualifiedAccess>]
module ScreenPropertyDescriptor =

    /// Check that the described property exists for the given screen.
    let containsPropertyDescriptor propertyName (screen : Screen) world =
        PropertyDescriptor.containsPropertyDescriptor<ScreenState> propertyName screen world

    /// Get the property descriptors for the given screen.
    let getPropertyDescriptors (screen : Screen) world =
        PropertyDescriptor.getPropertyDescriptors<ScreenState> screen world |> Seq.map snd

    /// Get the editor-categorized property descriptors for the given screen.
    let getCategorizedPropertyDescriptors (screen : Screen) world =
        PropertyDescriptor.getPropertyDescriptors<ScreenState> screen world
        |> Seq.groupBy (fun (containing, propertyDescriptor) ->
            match (containing, propertyDescriptor.PropertyName) with
            | (ValueNone, Constants.Engine.NamePropertyName) -> (1, Left "Ambient")
            | (ValueNone, Constants.Engine.ModelPropertyName) -> (2, Left "Model")
            | (ValueNone, _) -> (3, Left "Built-In")
            | (ValueSome containing, _) -> (Int32.MaxValue, Right containing))
        |> Seq.sortBy (function ((i, Left name), _) -> (i, Left name) | ((i, Right ty), _) -> (i, Right ty.Name))
        |> Seq.map (fun ((_, category), descriptors) -> (category, Seq.map snd descriptors))

    /// Get whether the described property is editable.
    let getEditable propertyDescriptor =
        let propertyName = propertyDescriptor.PropertyName
        not (Reflection.isPropertyNonPersistentByName propertyName)

    /// Get the value of the described property for the given screen.
    let getValue propertyDescriptor (screen : Screen) world : obj =
        match PropertyDescriptor.tryGetValue propertyDescriptor screen world with
        | Some value -> value
        | None -> null

    /// Attempt to set the value of the described property for the given screen.
    let trySetValue (value : obj) propertyDescriptor (screen : Screen) world =
        
        // pull string quotes out of string
        let value =
            match value with
            | :? string as str -> str.Replace ("\"", "") :> obj
            | _ -> value
            
        // change the name property
        match propertyDescriptor.PropertyName with
        | Constants.Engine.NamePropertyName ->
            Left "Changing the name of a screen after it has been created is not yet implemented."

        // change the property dynamically
        | _ ->
            PropertyDescriptor.trySetValue propertyDescriptor value screen world |> ignore
            Right ()

[<AutoOpen>]
module GameDispatcherModule =

    /// The ImSim dispatcher for games.
    type [<AbstractClass>] GameDispatcherImSim () =
        inherit GameDispatcher ()

        override this.TryProcess (zeroDelta, game, world) =
            let context = world.ContextImSim
            World.scopeGame [] world
            if zeroDelta then
                let timeAdvancing = world.TimeAdvancing
                let updateDelta = world.UpdateDelta
                let clockDelta = world.ClockDelta
                let tickDelta = world.TickDelta
                if timeAdvancing then World.clearTimeAdvancement world
                this.Process (game, world)
                if timeAdvancing then World.restoreTimeAdvancement timeAdvancing updateDelta clockDelta tickDelta world
            else this.Process (game, world)
#if DEBUG
            if world.ContextImSim <> game.GameAddress then
                Log.warnOnce
                    ("ImSim context expected to be " +
                     scstring game.GameAddress + " but was " +
                     scstring world.ContextImSim + ". Did you forget to call World.endScreen?")
#endif
            World.setContextAndDeclared context game.GameAddress world

        /// ImSim process a game.
        abstract Process : game : Game * world : World -> unit
        default this.Process (_, _) = ()

    type World with

        static member inline signalGame<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal (game : Game) world =
            match game.GetDispatcher world with
            | :? GameDispatcher<'model, 'message, 'command> as dispatcher ->
                Signal.processSignal dispatcher.Message dispatcher.Command (game.ModelGeneric<'model> ()) signal game world
            | _ -> Log.info "Failed to send signal to game."

    and Game with

        /// Send a signal to the game, explicitly specifing MMCC types.
        member this.SignalPlus<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal world =
            World.signalGame<'model, 'message, 'command> signal this world

    /// The MMCC dispatcher for games.
    and [<AbstractClass>] GameDispatcher<'model, 'message, 'command when 'message :> Message and 'command :> Command> (makeInitial : World -> 'model) =
        inherit GameDispatcher ()

        static let synchronize initializing reinitializing game world (this : GameDispatcher<'model, 'message, 'command>) =
            let contentOld = World.getGameContent game world
            let model = this.GetModel game world
            let definitions = this.Definitions (model, game)
            let screens = this.Content (model, game)
            let content = Content.game definitions screens
            let initialScreenOpt = Content.synchronizeGame World.selectScreen World.updateScreenIdling World.transitionScreen World.setScreenSlide initializing reinitializing contentOld content game game world
            World.setGameContent content game world
            initialScreenOpt

        new (initial : 'model) =
            GameDispatcher<'model, 'message, 'command> (fun _ -> initial)

        /// Get the game's model.
        member this.GetModel (game : Game) world : 'model =
            game.GetModelGeneric<'model> world

        /// Set the game's model.
        member this.SetModel (model : 'model) (game : Game) world =
            game.SetModelGeneric<'model> model world

        /// The game's model lens.
        member this.Model (game : Game) =
            lens (nameof this.Model) game (this.GetModel game) (flip this.SetModel game)

        override this.Register (game, world) =
            let property = World.getGameModelProperty game world
            let model =
                match property.DesignerValue with
                | _ when property.DesignerType = typeof<unit> -> makeInitial world
                | :? 'model as model -> model
                | null -> null :> obj :?> 'model
                | modelObj ->
                    try let model = modelObj |> valueToSymbol |> symbolToValue
                        property.DesignerType <- typeof<'model>
                        property.DesignerValue <- model
                        model
                    with _ ->
                        Log.warnOnce "Could not convert existing game model to new type. Falling back on initial model value."
                        makeInitial world
            World.setGameModelGeneric<'model> true false model game world |> ignore<bool>

        override this.Render (renderPass, game, world) =
            this.Render (this.GetModel game world, renderPass, game, world)

        override this.Edit (operation, game, world) =
            let model = game.GetModelGeneric<'model> world
            let (signals, model) = this.Edit (model, operation, game, world)
            this.SetModel model game world
            for signal in signals do
                Signal.processSignal this.Message this.Command (this.Model game) signal game world

        [<DebuggerHidden>]
        override this.Signal (signalObj : obj, game, world) =
            match signalObj with
            | :? 'message as message -> World.signalGame<'model, 'message, 'command> message game world
            | :? 'command as command -> World.signalGame<'model, 'message, 'command> command game world
            | _ ->
                try let message = signalObj |> valueToSymbol |> symbolToValue : 'message
                    World.signalGame<'model, 'message, 'command> message game world
                with _ ->
                    try let command = signalObj |> valueToSymbol |> symbolToValue : 'command
                        World.signalGame<'model, 'message, 'command> command game world
                    with _ ->
                        Log.errorOnce
                            ("Incompatible signal type received by game (signal = '" + scstring signalObj + "'; game = '" + scstring game + "').\n" +
                             "This may come about due to sending an incorrect signal type to the game or due to too significant a change in the signal type when reloading code.")

        override this.TryGetFallbackModel<'a> (modelSymbol, game, world) =
            this.GetFallbackModel (modelSymbol, game, world) :> obj :?> 'a |> Some

        override this.TrySynchronize (initializing, reinitializing, game, world) =
            synchronize initializing reinitializing game world this |> ignore<Screen option>

        override this.TryTruncateModel<'a> (model : 'a) =
            match model :> obj with
            | :? 'model as model -> Some (this.TruncateModel model :> obj :?> 'a)
            | _ -> None

        override this.TryUntruncateModel<'a> (incoming : 'a, game, world) =
            match incoming :> obj with
            | :? 'model as incoming ->
                let current = game.GetModelGeneric<'model> world
                Some (this.UntruncateModel (current, incoming) :> obj :?> 'a)
            | _ -> None

        /// The fallback model value.
        abstract GetFallbackModel : modelSymbol : Symbol * game : Game * world : World -> 'model
        default this.GetFallbackModel (_, _, world) = makeInitial world

        /// The game own MMCC definitions.
        abstract Definitions : model : 'model * game : Game -> Game DefinitionContent list
        default this.Definitions (_, _) = []

        /// The message handler of the MMCC programming model.
        abstract Message : model : 'model * message : 'message * game : Game * world : World -> Signal list * 'model
        default this.Message (model, _, _, _) = just model

        /// The command handler of the MMCC programming model.
        abstract Command : model : 'model * command : 'command * game : Game * world : World -> unit
        default this.Command (_, _, _, _) = ()

        /// The content specifier of the MMCC programming model.
        abstract Content : model : 'model * game : Game -> ScreenContent list
        default this.Content (_, _) = []

        /// Render the game using the given model.
        abstract Render : model : 'model * renderPass : RenderPass * game : Game * world : World -> unit
        default this.Render (_, _, _, _) = ()

        /// Implements additional editing behavior for a game via the ImGui API.
        abstract Edit : model : 'model * op : EditOperation * game : Game * world : World -> Signal list * 'model
        default this.Edit (model, _, _, _) = just model

        /// Truncate the given model.
        abstract TruncateModel : model : 'model -> 'model
        default this.TruncateModel model = model

        /// Untruncate the given model.
        abstract UntruncateModel : current : 'model * incoming : 'model -> 'model
        default this.UntruncateModel (_, incoming) = incoming

/// Game PropertyDescriptor functions.
[<RequireQualifiedAccess>]
module GamePropertyDescriptor =

    /// Check that the described property exists for the game.
    let containsPropertyDescriptor propertyName (game : Game) world =
        PropertyDescriptor.containsPropertyDescriptor<GameState> propertyName game world

    /// Get the property descriptors for the game.
    let getPropertyDescriptors (game : Game) world =
        PropertyDescriptor.getPropertyDescriptors<GameState> game world |> Seq.map snd

    /// Get the editor-categorized property descriptors for the game.
    let getCategorizedPropertyDescriptors (game : Game) world =
        PropertyDescriptor.getPropertyDescriptors<GameState> game world
        |> Seq.groupBy (fun (containing, propertyDescriptor) ->
            match (containing, propertyDescriptor.PropertyName) with
            | (ValueNone, Constants.Engine.NamePropertyName) -> (1, Left "Ambient")
            | (ValueNone, Constants.Engine.ModelPropertyName) -> (2, Left "Model")
            | (ValueNone, _) -> (3, Left "Built-In")
            | (ValueSome containing, _) -> (Int32.MaxValue, Right containing))
        |> Seq.sortBy (function ((i, Left name), _) -> (i, Left name) | ((i, Right ty), _) -> (i, Right ty.Name))
        |> Seq.map (fun ((_, category), descriptors) -> (category, Seq.map snd descriptors))

    /// Get whether the described property is editable.
    let getEditable propertyDescriptor =
        let propertyName = propertyDescriptor.PropertyName
        not (Reflection.isPropertyNonPersistentByName propertyName) &&
        not (propertyName.StartsWith "Eye2d") &&
        not (propertyName.StartsWith "Eye3d")

    /// Get the value of the described property for the game.
    let getValue propertyDescriptor (game : Game) world : obj =
        match PropertyDescriptor.tryGetValue propertyDescriptor game world with
        | Some value -> value
        | None -> null

    /// Attempt to set the value of the described property for the game.
    let trySetValue (value : obj) propertyDescriptor (game : Game) world =
        
        // pull string quotes out of string
        let value =
            match value with
            | :? string as str -> str.Replace ("\"", "") :> obj
            | _ -> value
            
        // change the name property
        match propertyDescriptor.PropertyName with
        | Constants.Engine.NamePropertyName ->
            Left "Changing the name of a game unsupported."

        // change the property dynamically
        | _ ->
            PropertyDescriptor.trySetValue propertyDescriptor value game world |> ignore
            Right ()

/// Simulant PropertyDescriptor functions.
[<RequireQualifiedAccess>]
module SimulantPropertyDescriptor =

    /// Check that the described property exists for the given simulant.
    let containsPropertyDescriptor propertyName (simulant : Simulant) world =
        match simulant with
        | :? Entity as entity -> EntityPropertyDescriptor.containsPropertyDescriptor propertyName entity world
        | :? Group as group -> GroupPropertyDescriptor.containsPropertyDescriptor propertyName group world
        | :? Screen as screen -> ScreenPropertyDescriptor.containsPropertyDescriptor propertyName screen world
        | :? Game as game -> GamePropertyDescriptor.containsPropertyDescriptor propertyName game world
        | _ -> failwithumf ()

    /// Get the property descriptors for the given simulant.
    let getPropertyDescriptors (simulant : Simulant) world =
        match simulant with
        | :? Entity as entity -> EntityPropertyDescriptor.getPropertyDescriptors entity world
        | :? Group as group -> GroupPropertyDescriptor.getPropertyDescriptors group world
        | :? Screen as screen -> ScreenPropertyDescriptor.getPropertyDescriptors screen world
        | :? Game as game -> GamePropertyDescriptor.getPropertyDescriptors game world
        | _ -> failwithumf ()

    /// Get the editor-categorized property descriptors for the given simulant.
    let getCategorizedPropertyDescriptors (simulant : Simulant) world =
        match simulant with
        | :? Entity as entity -> EntityPropertyDescriptor.getCategorizedPropertyDescriptors entity world
        | :? Group as group -> GroupPropertyDescriptor.getCategorizedPropertyDescriptors group world
        | :? Screen as screen -> ScreenPropertyDescriptor.getCategorizedPropertyDescriptors screen world
        | :? Game as game -> GamePropertyDescriptor.getCategorizedPropertyDescriptors game world
        | _ -> failwithumf ()

    /// Get whether the described property is editable.
    let getEditable propertyDesciptor (simulant : Simulant) =
        match simulant with
        | :? Entity -> EntityPropertyDescriptor.getEditable propertyDesciptor
        | :? Group -> GroupPropertyDescriptor.getEditable propertyDesciptor
        | :? Screen -> ScreenPropertyDescriptor.getEditable propertyDesciptor
        | :? Game -> GamePropertyDescriptor.getEditable propertyDesciptor
        | _ -> failwithumf ()

    /// Get the value of the described property for the given simulant.
    let getValue propertyDescriptor (simulant : Simulant) world =
        match simulant with
        | :? Entity as entity -> EntityPropertyDescriptor.getValue propertyDescriptor entity world
        | :? Group as group -> GroupPropertyDescriptor.getValue propertyDescriptor group world
        | :? Screen as screen -> ScreenPropertyDescriptor.getValue propertyDescriptor screen world
        | :? Game as game -> GamePropertyDescriptor.getValue propertyDescriptor game world
        | _ -> failwithumf ()

    /// Attempt to set the value of the described property for the given simulant.
    let trySetValue value propertyDescriptor (simulant : Simulant) world =
        match simulant with
        | :? Entity as entity -> EntityPropertyDescriptor.trySetValue value propertyDescriptor entity world
        | :? Group as group -> GroupPropertyDescriptor.trySetValue value propertyDescriptor group world
        | :? Screen as screen -> ScreenPropertyDescriptor.trySetValue value propertyDescriptor screen world
        | :? Game as game -> GamePropertyDescriptor.trySetValue value propertyDescriptor game world
        | _ -> failwithumf ()

/// Universal function definitions for the world (3/4).
[<AutoOpen>]
module WorldModule3 =

    type World with

        /// Send a signal to a simulant.
        static member inline signal (signal : Signal) (simulant : Simulant) world =
            match simulant with
            | :? Entity as entity -> (entity.GetDispatcher world).Signal (signal, entity, world)
            | :? Group as group -> (group.GetDispatcher world).Signal (signal, group, world)
            | :? Screen as screen -> (screen.GetDispatcher world).Signal (signal, screen, world)
            | :? Game as game -> (game.GetDispatcher world).Signal (signal, game, world)
            | _ -> failwithumf ()

        /// Send a signal to a simulant, explicitly specifing MMCC types.
        static member inline signalPlus<'model, 'message, 'command when 'message :> Message and 'command :> Command> signal (simulant : Simulant) world =
            match simulant with
            | :? Entity as entity -> World.signalEntity<'model, 'message, 'command> signal entity world
            | :? Group as group -> World.signalGroup<'model, 'message, 'command> signal group world
            | :? Screen as screen -> World.signalScreen<'model, 'message, 'command> signal screen world
            | :? Game as game -> World.signalGame<'model, 'message, 'command> signal game world
            | _ -> failwithumf ()

        static member internal updateLateBindings3 (lateBindings : LateBindings) (simulant : Simulant) world =
            match simulant with
            | :? Entity as entity ->
                let entityState = World.getEntityState entity world
                match lateBindings with
                | :? Facet as facet ->
                    match Array.tryFindIndex (fun (facet2 : Facet) -> getTypeName facet2 = getTypeName facet) entityState.Facets with
                    | Some index ->
                        let staticOld = entityState.Static
                        let visibleInViewOld = entityState.VisibleInView
                        let castShadowOld = entityState.CastShadow
                        let presenceOld = entityState.Presence
                        let boundsOld = entityState.Bounds
                        World.unregisterEntityIndex (getType entityState.Facets[index]) entity world
                        if world.Imperative then
                            entityState.Facets[index] <- facet
                        else
                            let facets = entityState.Facets.Clone () :?> Facet array
                            facets[index] <- facet
                            let entityState = { entityState with Facets = facets }
                            World.setEntityState entityState entity world
                        World.registerEntityIndex (getType facet) entity world
                        World.updateEntityInEntityTree staticOld visibleInViewOld castShadowOld presenceOld boundsOld entity world
                        World.attachEntityMissingProperties entity world
                        World.refreshEntityComputedProperties entity world
                    | None -> ()
                | :? EntityDispatcher as dispatcher ->
                    if getTypeName entityState.Dispatcher = getTypeName dispatcher then
                        let staticOld = entityState.Static
                        let visibleInViewOld = entityState.VisibleInView
                        let castShadowOld = entityState.CastShadow
                        let presenceOld = entityState.Presence
                        let boundsOld = entityState.Bounds
                        let intrinsicFacetNamesOld = World.getEntityIntrinsicFacetNames entityState
                        World.unregisterEntityIndex (getType entityState.Dispatcher) entity world
                        if world.Imperative then
                            entityState.Dispatcher <- dispatcher
                        else
                            let entityState = { entityState with Dispatcher = dispatcher }
                            World.setEntityState entityState entity world
                        World.registerEntityIndex (getType dispatcher) entity world
                        World.updateEntityUpdatingOrProcessing entity world
                        World.updateEntityInEntityTree staticOld visibleInViewOld castShadowOld presenceOld boundsOld entity world
                        let entityState = World.getEntityState entity world
                        let intrinsicFacetNamesNew = World.getEntityIntrinsicFacetNames entityState
                        let intrinsicFacetNamesAdded = Set.difference intrinsicFacetNamesNew intrinsicFacetNamesOld
                        let entityState = World.tryAddFacets intrinsicFacetNamesAdded entityState (Some entity) world |> Either.getRight
                        let intrinsicFacetNamesRemoved = Set.difference intrinsicFacetNamesOld intrinsicFacetNamesNew
                        let _ = World.tryRemoveFacets intrinsicFacetNamesRemoved entityState (Some entity) world |> Either.getRight
                        World.attachEntityMissingProperties entity world
                        World.refreshEntityComputedProperties entity world
                | _ -> ()
            | :? Group as group ->
                let groupState = World.getGroupState group world
                match lateBindings with
                | :? GroupDispatcher as dispatcher ->
                    if getTypeName groupState.Dispatcher = getTypeName dispatcher then
                        World.setGroupState { groupState with Dispatcher = dispatcher } group world
                        World.attachGroupMissingProperties group world
                        World.refreshGroupComputedProperties group world
                | _ -> ()
            | :? Screen as screen ->
                let screenState = World.getScreenState screen world
                match lateBindings with
                | :? ScreenDispatcher as dispatcher ->
                    if getTypeName screenState.Dispatcher = getTypeName dispatcher then
                        World.setScreenState { screenState with Dispatcher = dispatcher } screen world
                        World.attachScreenMissingProperties screen world
                        World.refreshScreenComputedProperties screen world
                | _ -> ()
            | :? Game as game ->
                let gameState = World.getGameState game world
                match lateBindings with
                | :? GameDispatcher as dispatcher ->
                    if getTypeName gameState.Dispatcher = getTypeName dispatcher then
                        World.setGameState { gameState with Dispatcher = dispatcher } game world
                        World.attachGameMissingProperties game world
                        World.refreshGameComputedProperties game world
                | _ -> ()
            | _ -> failwithumf ()
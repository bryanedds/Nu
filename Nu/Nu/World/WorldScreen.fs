// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.IO
open System.Numerics
open DotRecast.Core
open DotRecast.Core.Numerics
open DotRecast.Detour
open DotRecast.Detour.Crowd
open DotRecast.Detour.Io
open DotRecast.Recast
open DotRecast.Recast.Geom
open DotRecast.Recast.Toolset.Builder
open DotRecast.Recast.Toolset.Tools
open Prime

/// Screen functions for the world (2/2).
[<AutoOpen>]
module WorldScreenModule =

    type Screen with

        member this.GetDispatcher world = World.getScreenDispatcher this world
        member this.Dispatcher = lensReadOnly (nameof this.Dispatcher) this this.GetDispatcher
        member this.GetModelGeneric<'a> world = World.getScreenModelGeneric<'a> this world
        member this.SetModelGeneric<'a> value world = World.setScreenModelGeneric<'a> false false value this world |> ignore<bool>
        member this.ModelGeneric<'a> () = lens Constants.Engine.ModelPropertyName this this.GetModelGeneric<'a> this.SetModelGeneric<'a>
        member this.GetProtection world = World.getScreenProtection this world
        member this.SetProtection value world = World.setScreenProtection value this world |> ignore<bool>
        member this.Protection = lens (nameof this.Protection) this this.GetProtection this.SetProtection
        member this.GetTransitionState world = World.getScreenTransitionState this world
        member this.SetTransitionState value world = World.setScreenTransitionState value this world |> ignore<bool>
        member this.TransitionState = lens (nameof this.TransitionState) this this.GetTransitionState this.SetTransitionState
        member this.GetIncoming world = World.getScreenIncoming this world
        member this.SetIncoming value world = World.setScreenIncoming value this world |> ignore<bool>
        member this.Incoming = lens (nameof this.Incoming) this this.GetIncoming this.SetIncoming
        member this.GetOutgoing world = World.getScreenOutgoing this world
        member this.SetOutgoing value world = World.setScreenOutgoing value this world |> ignore<bool>
        member this.Outgoing = lens (nameof this.Outgoing) this this.GetOutgoing this.SetOutgoing
        member this.GetSongRequest world = World.getScreenSongRequest this world
        member this.SetSongRequest value world = World.setScreenSongRequest value this world |> ignore<bool>
        member this.SongRequest = lens (nameof this.SongRequest) this this.GetSongRequest this.SetSongRequest
        member this.GetSlideOpt world = World.getScreenSlideOpt this world
        member this.SetSlideOpt value world = World.setScreenSlideOpt value this world |> ignore<bool>
        member this.SlideOpt = lens (nameof this.SlideOpt) this this.GetSlideOpt this.SetSlideOpt
        member this.GetNav3d world = World.getScreenNav3d this world
        member this.Nav3d = lensReadOnly (nameof this.Nav3d) this this.GetNav3d
        member this.GetPersistent world = World.getScreenPersistent this world
        member this.SetPersistent value world = World.setScreenPersistent value this world |> ignore<bool>
        member this.Persistent = lens (nameof this.Persistent) this this.GetPersistent this.SetPersistent
        member this.GetDestroying world = World.getScreenDestroying this world
        member this.Destroying = lensReadOnly (nameof this.Destroying) this this.GetDestroying
        member this.GetOrder world = World.getScreenOrder this world
        member this.Order = lensReadOnly (nameof this.Order) this this.GetOrder
        member this.GetId world = World.getScreenId this world
        member this.Id = lensReadOnly (nameof this.Id) this this.GetId

        member this.RegisterEvent = Events.RegisterEvent --> this
        member this.UnregisteringEvent = Events.UnregisteringEvent --> this
        member this.ChangeEvent propertyName = Events.ChangeEvent propertyName --> this
        member this.PreUpdateEvent = Events.PreUpdateEvent --> this
        member this.UpdateEvent = Events.UpdateEvent --> this
        member this.PostUpdateEvent = Events.PostUpdateEvent --> this
        member this.SelectEvent = Events.SelectEvent --> this
        member this.DeselectingEvent = Events.DeselectingEvent --> this
        member this.IncomingStartEvent = Events.IncomingStartEvent --> this
        member this.IncomingFinishEvent = Events.IncomingFinishEvent --> this
        member this.OutgoingStartEvent = Events.OutgoingStartEvent --> this
        member this.OutgoingFinishEvent = Events.OutgoingFinishEvent --> this

        /// Try to get a property value and type.
        member this.TryGetProperty propertyName world =
            let mutable property = Unchecked.defaultof<_>
            let found = World.tryGetScreenProperty (propertyName, this, world, &property)
            if found then Some property else None

        /// Try to get an xtension property value.
        member this.TryGet<'a> propertyName world : 'a voption =
            World.tryGetScreenXtensionValue<'a> propertyName this world

        /// Get an xtension property value.
        member this.Get<'a> propertyName world : 'a =
            World.getScreenXtensionValue<'a> propertyName this world

        /// Try to set a property value with explicit type.
        member this.TrySetProperty propertyName property world =
            World.trySetScreenProperty propertyName property this world

        /// Set a property value with explicit type.
        member this.SetProperty propertyName property world =
            World.setScreenProperty propertyName property this world |> ignore<bool>

        /// To try set an xtension property value.
        member this.TrySet<'a> propertyName (value : 'a) world =
            World.trySetScreenXtensionValue propertyName value this world

        /// Set an xtension property value.
        member this.Set<'a> propertyName (value : 'a) world =
            World.setScreenXtensionValue<'a> propertyName value this world

        /// Try to map an xtension property value.
        member this.TryMap<'a> (mapper : 'a -> 'a) propertyName world =
            match this.TryGet<'a> propertyName world with
            | ValueSome value -> this.TrySet<'a> propertyName (mapper value) world
            | ValueNone -> struct (false, false)

        /// Map an xtension property value.
        member this.Map<'a> (mapper : 'a -> 'a) propertyName world =
            let value = this.Get<'a> propertyName world
            this.Set<'a> propertyName (mapper value) world

        /// Check that a screen is in an idling state (not transitioning in nor out).
        member this.GetIdling world =
            match this.GetTransitionState world with
            | IdlingState _ -> true
            | _ -> false

        /// Check that a screen exists in the world.
        member this.GetExists world = World.getScreenExists this world

        /// Check that a screen is selected.
        member this.GetSelected world = World.getScreenSelected this world

        /// Check that a screen dispatches in the same manner as the dispatcher with the given type.
        member this.Is (dispatcherType, world) = Reflection.dispatchesAs dispatcherType (this.GetDispatcher world)

        /// Check that a screen dispatches in the same manner as the dispatcher with the given type.
        member this.Is<'a when 'a :> ScreenDispatcher> world = this.Is (typeof<'a>, world)

        /// Send a signal to a screen.
        member this.Signal signal world = (this.GetDispatcher world).Signal (signal, this, world)

        /// Notify the engine that a screen's MMCC model has changed in some automatically undetectable way (such as being mutated directly by user code).
        member this.NotifyModelChange world = World.notifyScreenModelChange this world

    type World with

        static member internal preUpdateScreen (screen : Screen) world =

            // pre-update via dispatcher
            let dispatcher = World.getScreenDispatcher screen world
            dispatcher.PreUpdate (screen, world)

            // publish pre-update event
            let eventTrace = EventTrace.debug "World" "preUpdateScreen" "" EventTrace.empty
            World.publishPlus () screen.PreUpdateEvent eventTrace screen false false world

        static member internal updateScreen (screen : Screen) world =

            // update via dispatcher
            let dispatcher = World.getScreenDispatcher screen world
            dispatcher.Update (screen, world)

            // publish update event
            let eventTrace = EventTrace.debug "World" "updateScreen" "" EventTrace.empty
            World.publishPlus () screen.UpdateEvent eventTrace screen false false world

        static member internal postUpdateScreen (screen : Screen) world =

            // post-update via dispatcher
            let dispatcher = World.getScreenDispatcher screen world
            dispatcher.PostUpdate (screen, world)

            // publish post-update event
            let eventTrace = EventTrace.debug "World" "postUpdateScreen" "" EventTrace.empty
            World.publishPlus () screen.PostUpdateEvent eventTrace screen false false world

        static member internal renderScreen renderPass (screen : Screen) world =
            let dispatcher = screen.GetDispatcher world
            dispatcher.Render (renderPass, screen, world)

        /// Edit a screen with the given operation using the ImGui APIs.
        /// Intended only to be called by editors like Gaia.
        static member editScreen lateBindingsPredicate operation (screen : Screen) world =
            let dispatcher = screen.GetDispatcher world
            if lateBindingsPredicate (dispatcher :> LateBindings) then
                dispatcher.Edit (operation, screen, world)
                World.runEditDeferrals operation screen world

        /// Attempt to truncate a model.
        static member tryTruncateScreenModel<'model> (model : 'model) (screen : Screen) world =
            let dispatcher = screen.GetDispatcher world
            dispatcher.TryTruncateModel<'model> model

        /// Attempt to untruncate a model.
        static member tryUntruncateScreenModel<'model> (model : 'model) (screen : Screen) world =
            let dispatcher = screen.GetDispatcher world
            dispatcher.TryUntruncateModel<'model> (model, screen, world)

        /// Get all the screens in the world.
        static member getScreens (world : World) =
            match world.Simulants.TryGetValue (Game.Handle :> Simulant) with
            | (true, screensOpt) ->
                match screensOpt with
                | Some screens -> Seq.map cast<Screen> screens
                | None -> Seq.empty
            | (false, _) -> Seq.empty

        /// Set the dissolve aspects of a screen.
        static member setScreenDissolve dissolveDescriptor songOpt (screen : Screen) world =
            let dissolveImageOpt = Some dissolveDescriptor.DissolveImage
            screen.SetIncoming { Transition.make Incoming with TransitionLifeTime = dissolveDescriptor.IncomingTime; DissolveImageOpt = dissolveImageOpt; SongOpt = songOpt } world
            screen.SetOutgoing { Transition.make Outgoing with TransitionLifeTime = dissolveDescriptor.OutgoingTime; DissolveImageOpt = dissolveImageOpt; SongOpt = songOpt } world

        /// Destroy a screen in the world immediately. Can be dangerous if existing in-flight publishing depends on the
        /// screen's existence. Consider using World.destroyScreen instead.
        static member destroyScreenImmediate (screen : Screen) world =
            World.tryRemoveSimulantFromDestruction screen world
            EventGraph.cleanEventAddressCache screen.ScreenAddress
            if World.getScreenExists screen world then
                if World.getSelectedScreenOpt world = Some screen then World.setSelectedScreenOpt None world
                let groups = World.getGroups screen world
                World.unregisterScreen screen world
                World.removeTasklets screen world
                World.removeSimulantJournal screen world
                World.destroyGroupsImmediate groups world
                World.removeScreenState screen world

        /// Destroy a screen in the world at the end of the current update.
        static member destroyScreen (screen : Screen) world =
            World.addSimulantToDestruction screen world

        /// Create a screen and add it to the world.
        static member createScreen4 dispatcherName nameOpt world =

            // make the dispatcher
            let dispatchers = World.getScreenDispatchers world
            let dispatcher =
                match dispatchers.TryGetValue dispatcherName with
                | (true, dispatcher) -> dispatcher
                | (false, _) -> failwith ("Could not find ScreenDispatcher named '" + dispatcherName + "'.")

            // make the screen state and populate its properties
            let screenState = ScreenState.make world.UnscaledTime nameOpt dispatcher
            let screenState = Reflection.attachProperties ScreenState.copy screenState.Dispatcher screenState world
            let screen = Game.Handle / screenState.Name
            if World.getScreenExists screen world then
                if screen.GetDestroying world
                then World.destroyScreenImmediate screen world
                else failwith ("Screen '" + scstring screen + "' already exists and cannot be created.")

            // add the screen's state to the world
            World.addScreen false screenState screen world

            // unconditionally zero-process ImSim screen first time
            WorldModuleInternal.tryProcessScreen true screen world
            screen

        /// Create a screen and add it to the world.
        static member createScreen<'d when 'd :> ScreenDispatcher> nameOpt world =
            World.createScreen4 typeof<'d>.Name nameOpt world

        /// Create a screen with a dissolving transition, and add it to the world.
        static member createDissolveScreen5 dispatcherName nameOpt dissolveDescriptor songOpt world =
            let screen = World.createScreen4 dispatcherName nameOpt world
            World.setScreenDissolve dissolveDescriptor songOpt screen world
            screen
        
        /// Create a screen with a dissolving transition, and add it to the world.
        static member createDissolveScreen<'d when 'd :> ScreenDispatcher> nameOpt dissolveDescriptor songOpt world =
            World.createDissolveScreen5 typeof<'d>.Name nameOpt dissolveDescriptor songOpt world

        /// Write a screen to a screen descriptor.
        static member writeScreen (screenDescriptor : ScreenDescriptor) screen world =
            let screenState = World.getScreenState screen world
            let screenDispatcherName = getTypeName screenState.Dispatcher
            let screenDescriptor = { screenDescriptor with ScreenDispatcherName = screenDispatcherName }
            let getScreenProperties = Reflection.writePropertiesFromTarget (fun name _ _ -> name <> "Order") screenDescriptor.ScreenProperties screenState
            let screenDescriptor = { screenDescriptor with ScreenProperties = getScreenProperties }
            let groups = World.getGroups screen world
            { screenDescriptor with GroupDescriptors = World.writeGroups groups world }

        /// Write multiple screens to a game descriptor.
        static member writeScreens screens world =
            screens
            |> Seq.sortBy (fun (screen : Screen) -> screen.GetOrder world)
            |> Seq.filter (fun (screen : Screen) -> screen.GetPersistent world && screen.GetProtection world <> DeclarativeProtection)
            |> Seq.fold (fun screenDescriptors screen -> World.writeScreen ScreenDescriptor.empty screen world :: screenDescriptors) []
            |> Seq.rev
            |> Seq.toList

        /// Write a screen to a file.
        static member writeScreenToFile (filePath : string) screen world =
            let filePathTmp = filePath + ".tmp"
            let prettyPrinter = (SyntaxAttribute.defaultValue typeof<GameDescriptor>).PrettyPrinter
            let screenDescriptor = World.writeScreen ScreenDescriptor.empty screen world
            let screenDescriptorStr = scstring screenDescriptor
            let screenDescriptorPretty = PrettyPrinter.prettyPrint screenDescriptorStr prettyPrinter
            File.WriteAllText (filePathTmp, screenDescriptorPretty)
            File.Delete filePath
            File.Move (filePathTmp, filePath)

        /// Read a screen from a screen descriptor.
        static member readScreen screenDescriptor nameOpt world =

            // make the dispatcher
            let dispatcherName = screenDescriptor.ScreenDispatcherName
            let dispatchers = World.getScreenDispatchers world
            let dispatcher =
                match dispatchers.TryGetValue dispatcherName with
                | (true, dispatcher) -> dispatcher
                | (false, _) -> failwith ("Could not find a ScreenDispatcher named '" + dispatcherName + "'.")

            // make the screen state and populate its properties
            let screenState = ScreenState.make world.UnscaledTime None dispatcher
            let screenState = Reflection.attachProperties ScreenState.copy screenState.Dispatcher screenState world
            let screenState = Reflection.readPropertiesToTarget ScreenState.copy screenDescriptor.ScreenProperties screenState

            // apply the name if one is provided
            let screenState =
                match nameOpt with
                | Some name -> { screenState with Name = name }
                | None -> screenState

            // add the screen's state to the world
            let screen = Game.Handle / screenState.Name
            World.addScreen true screenState screen world
            
            // read the screen's groups
            World.readGroups screenDescriptor.GroupDescriptors screen world |> ignore<Group list>

            // unconditionally zero-process ImSim screen first time
            WorldModuleInternal.tryProcessScreen true screen world

            // fin
            screen

        /// Read multiple screens from a game descriptor.
        static member readScreens screenDescriptors world =
            [for screenDescriptor in screenDescriptors do
                let screenNameOpt = ScreenDescriptor.getNameOpt screenDescriptor
                World.readScreen screenDescriptor screenNameOpt world]

        /// Read a screen from a file.
        static member readScreenFromFile (filePath : string) nameOpt world =
            let screenDescriptorStr = File.ReadAllText filePath
            let screenDescriptor = scvalue<ScreenDescriptor> screenDescriptorStr
            World.readScreen screenDescriptor nameOpt world

        /// Apply a screen behavior to a screen.
        static member applyScreenBehavior setScreenSlide behavior (screen : Screen) world =
            match behavior with
            | Vanilla ->
                ()
            | Dissolve (dissolveDescriptor, songOpt) ->
                World.setScreenDissolve dissolveDescriptor songOpt screen world
            | Slide (dissolveDescriptor, slideDescriptor, songOpt, destination) ->
                World.setScreenDissolve dissolveDescriptor songOpt screen world
                setScreenSlide slideDescriptor destination screen world

        static member internal getNav3dInstanceSurfaces (navBounds : Box3) staticModel (surfaceIndices : int Set) instanceMatrices (affineMatrix : Matrix4x4) =
            match Metadata.tryGetStaticModelMetadata staticModel with
            | ValueSome physicallyBasedModel ->
                [for (instanceMatrix : Matrix4x4) in instanceMatrices do
                    let instanceMatrix = instanceMatrix * affineMatrix
                    for surfaceIndex in surfaceIndices do
                        if surfaceIndex >= 0 && surfaceIndex < physicallyBasedModel.Surfaces.Length then
                            let surface = physicallyBasedModel.Surfaces[surfaceIndex]
                            let surfaceMatrix = if surface.SurfaceMatrixIsIdentity then instanceMatrix else surface.SurfaceMatrix * instanceMatrix
                            let surfaceBounds = surface.SurfaceBounds.Transform surfaceMatrix
                            if navBounds.Intersects surfaceBounds then (surfaceBounds, surfaceMatrix, surface)]
            | ValueNone -> []

        static member internal getNav3dDescriptors (navBounds : Box3) contents =
            [for (bounds : Box3, affineMatrix : Matrix4x4, nav3dBody, content) in contents do
                if navBounds.Intersects bounds then
                    match content with
                    | EmptyNavShape -> ()
                    | BoundsNavShape ->
                        match nav3dBody with
                        | StaticModelInstancesNavBody (staticModel, surfaceIndices, instanceMatrices) ->
                            // each instance's surfaces get their own box rather than one spanning every instance
                            for (surfaceBounds, _, _) in World.getNav3dInstanceSurfaces navBounds staticModel surfaceIndices instanceMatrices affineMatrix do
                                Choice1Of3 surfaceBounds
                        | StaticModelNavBody _ | StaticModelSurfaceNavBody _ | HeightMapNavBody _ -> Choice1Of3 bounds
                    | ContourNavShape ->
                        match nav3dBody with
                        | StaticModelNavBody staticModel ->
                            match Metadata.tryGetStaticModelMetadata staticModel with
                            | ValueSome physicallyBasedModel ->
                                for surface in physicallyBasedModel.Surfaces do
                                    let surfaceMatrix = if surface.SurfaceMatrixIsIdentity then affineMatrix else surface.SurfaceMatrix * affineMatrix
                                    Choice2Of3 (bounds, surfaceMatrix, surface)
                            | ValueNone -> ()
                        | StaticModelSurfaceNavBody (staticModel, surfaceIndex) ->
                            match Metadata.tryGetStaticModelMetadata staticModel with
                            | ValueSome physicallyBasedModel ->
                                if surfaceIndex >= 0 && surfaceIndex < physicallyBasedModel.Surfaces.Length then
                                    Choice2Of3 (bounds, affineMatrix, physicallyBasedModel.Surfaces[surfaceIndex])
                            | ValueNone -> ()
                        | StaticModelInstancesNavBody (staticModel, surfaceIndices, instanceMatrices) ->
                            for instanceSurface in World.getNav3dInstanceSurfaces navBounds staticModel surfaceIndices instanceMatrices affineMatrix do
                                Choice2Of3 instanceSurface
                        | HeightMapNavBody heightMap ->
                            match HeightMap.tryGetMetadata Metadata.tryGetFilePath bounds v2One heightMap with
                            | ValueSome heightMap -> Choice3Of3 (bounds, heightMap)
                            | ValueNone -> ()]

        static member internal trySaveNav3dMesh (navDataCached : NavDataCached) dtNavMesh filePathOpt =
            try match filePathOpt with
                | Some filePath ->
                    if File.Exists filePath then File.SetAttributes (filePath, FileAttributes.None)
                    use file = new FileStream (filePath, FileMode.Create, FileAccess.Write)
                    use reader = new BinaryWriter (file)
                    let dtMeshSetReader = new DtMeshSetWriter ()
                    dtMeshSetReader.Write (reader, dtNavMesh, RcByteOrder.LITTLE_ENDIAN, true)
                    let prettyPrinter = (SyntaxAttribute.defaultValue typeof<NavDataCached>).PrettyPrinter
                    let filePathNbrd = PathF.ChangeExtension (filePath, ".nbrd")
                    if File.Exists filePathNbrd then File.SetAttributes (filePathNbrd, FileAttributes.None)
                    File.WriteAllText (filePathNbrd, PrettyPrinter.prettyPrint (scstring navDataCached) prettyPrinter)
                | None -> ()
            with exn -> Log.warn ("Failed to save nav mesh due to: " + scstring exn)

        static member internal tryBuildNav3dMesh filePathOpt contents (config : Nav3dConfig) =

            // attempt to create a 3d input geometry provider
            let navBounds = config.Bounds
            let geomProviderOpt =
                match World.getNav3dDescriptors navBounds contents with
                | [] -> None
                | descriptors ->

                    // attempt to compute bounds and vertices
                    let mutable boundsOpt = None
                    let vertices =
                        [|for descriptor in descriptors do
                            match descriptor with
                            | Choice1Of3 bounds ->
                                match boundsOpt with
                                | None -> boundsOpt <- Some bounds
                                | Some (bounds' : Box3) -> boundsOpt <- Some (bounds'.Combine bounds)
                                let corners = bounds.Corners
                                for corner in corners do
                                    corner.X; corner.Y; corner.Z
                            | Choice2Of3 (bounds, affineMatrix : Matrix4x4, surface) ->
                                let geometry = surface.PhysicallyBasedGeometry
                                match boundsOpt with
                                | None -> boundsOpt <- Some bounds
                                | Some (bounds' : Box3) -> boundsOpt <- Some (bounds'.Combine bounds)
                                if geometry.PrimitiveTopology = Vortice.Vulkan.Vulkan.VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST then
                                    for v in geometry.Vertices do
                                        let v' = v.Transform affineMatrix
                                        v'.X; v'.Y; v'.Z
                            | Choice3Of3 (bounds, heightMap) ->
                                match boundsOpt with
                                | None -> boundsOpt <- Some bounds
                                | Some (bounds' : Box3) -> boundsOpt <- Some (bounds'.Combine bounds)
                                for struct (p, _) in heightMap.PositionsAndTexCoordses do
                                    p.X; p.Y; p.Z|]

                    // compute indices
                    let mutable offset = 0
                    let indices =
                        [|for descriptor in descriptors do
                            match descriptor with
                            | Choice1Of3 _ ->
                                // as the corners are ordered in Box3.Corners, wound so that each face's normal,
                                // cross (v1 - v0, v2 - v0) as recast computes it, points outward...
                                //
                                //     6--------7
                                //    /|       /|
                                //   / |      / |
                                //  5--------4  |
                                //  |  0-----|--3
                                //  | /      | /
                                //  |/       |/
                                //  1--------2
                                //
                                yield offset + 2; yield offset + 3; yield offset + 7 // right
                                yield offset + 2; yield offset + 7; yield offset + 4
                                yield offset + 0; yield offset + 1; yield offset + 5 // left
                                yield offset + 0; yield offset + 5; yield offset + 6
                                yield offset + 4; yield offset + 6; yield offset + 5 // top
                                yield offset + 4; yield offset + 7; yield offset + 6
                                yield offset + 0; yield offset + 2; yield offset + 1 // bottom
                                yield offset + 0; yield offset + 3; yield offset + 2
                                yield offset + 0; yield offset + 7; yield offset + 3 // back
                                yield offset + 0; yield offset + 6; yield offset + 7
                                yield offset + 1; yield offset + 2; yield offset + 4 // front
                                yield offset + 1; yield offset + 4; yield offset + 5
                                offset <- offset + 8
                            | Choice2Of3 (_, affineMatrix, surface) ->
                                // mirroring reverses the winding of triangles, so restore it lest recast take their
                                // normals to point the opposite way
                                let geometry = surface.PhysicallyBasedGeometry
                                if geometry.PrimitiveTopology = Vortice.Vulkan.Vulkan.VK_PRIMITIVE_TOPOLOGY_TRIANGLE_LIST then
                                    let mirrored = affineMatrix.Mirrored
                                    for i in 0 .. 3 .. geometry.Indices.Length - 3 do
                                        yield offset + geometry.Indices[i]
                                        yield offset + geometry.Indices[if mirrored then i + 2 else i + 1]
                                        yield offset + geometry.Indices[if mirrored then i + 1 else i + 2]
                                offset <- offset + geometry.Vertices.Length
                            | Choice3Of3 (_, heightMap) ->
                                for y in 0 .. dec heightMap.Resolution.Y - 1 do
                                    for x in 0 .. dec heightMap.Resolution.X - 1 do
                                        yield offset + heightMap.Resolution.X * y + x
                                        yield offset + heightMap.Resolution.X * inc y + x
                                        yield offset + heightMap.Resolution.X * y + inc x
                                        yield offset + heightMap.Resolution.X * inc y + x
                                        yield offset + heightMap.Resolution.X * inc y + inc x
                                        yield offset + heightMap.Resolution.X * y + inc x
                                offset <- offset + heightMap.PositionsAndTexCoordses.Length|]

                    // attempt to create geometry provider
                    match boundsOpt with
                    | Some bounds when vertices.Length >= 3 && indices.Length >= 3 ->
                        let boundsClipped = bounds.Clip navBounds
                        let provider = Nav3dInputGeomProvider (vertices, indices, boundsClipped) :> IRcInputGeomProvider

                        // since recast rasterizes a box's faces rather than its volume, the ground enclosed by a box
                        // tall enough to stand in stays walkable, so mark the box's interior below standing height
                        // as unwalkable
                        for descriptor in descriptors do
                            match descriptor with
                            | Choice1Of3 bounds ->
                                let heightMin = bounds.Min.Y
                                let heightMax = bounds.Max.Y - config.AgentHeight
                                if heightMax > heightMin then
                                    let convexVolume = RcConvexVolume ()
                                    convexVolume.verts <-
                                        [|bounds.Min.X; heightMin; bounds.Min.Z
                                          bounds.Max.X; heightMin; bounds.Min.Z
                                          bounds.Max.X; heightMin; bounds.Max.Z
                                          bounds.Min.X; heightMin; bounds.Max.Z|]
                                    convexVolume.hmin <- heightMin
                                    convexVolume.hmax <- heightMax
                                    convexVolume.areaMod <- RcAreaModification RcRecast.RC_NULL_AREA
                                    provider.AddConvexVolume convexVolume
                            | Choice2Of3 _ | Choice3Of3 _ -> ()
                        Some provider
                    | Some _ | None -> None

            // attempt to execute 3d navigation mesh construction steps
            match geomProviderOpt with
            | Some geomProvider ->
                let rcConfig =
                    RcConfig
                        (config.PartitionType,
                         config.CellSize, config.CellHeight,
                         config.AgentSlopeMax, config.AgentHeight, config.AgentRadius, config.AgentClimbMax,
                         config.RegionSizeMin, config.RegionSizeMerge,
                         config.EdgeLengthMax, config.EdgeErrorMax,
                         config.VertsPerPolygon, config.DetailSampleDistance, config.DetailSampleErrorMax,
                         config.FilterLowHangingObstacles, config.FilterLedgeSpans, config.FilterWalkableLowHeightSpans,
                         SampleAreaModifications.SAMPLE_AREAMOD_WALKABLE, true)
                let rcBuilderConfig = RcBuilderConfig (rcConfig, geomProvider.GetMeshBoundsMin (), geomProvider.GetMeshBoundsMax ())
                let rcBuilder = RcBuilder ()
                let rcBuilderResultOpt =
                    try Some (rcBuilder.Build (geomProvider, rcBuilderConfig, false))
                    with exn ->
                        // NOTE: DotRecast throws on some conditions that Recast merely logs, such as a region with
                        // multiple outlines, which the LAYERS partition type is prone to producing.
                        Log.warn ("Failed to build nav mesh due to: " + scstring exn)
                        None
                match rcBuilderResultOpt with
                | Some rcBuilderResult when notNull rcBuilderResult.MeshDetail ->
                    let dtCreateParams = DemoNavMeshBuilder.GetNavMeshCreateParams (geomProvider, config.CellSize, config.CellHeight, config.AgentHeight, config.AgentRadius, config.AgentClimbMax, rcBuilderResult)
                    match DtNavMeshBuilder.CreateNavMeshData dtCreateParams with
                    | null -> None // some sort of argument issue
                    | dtMeshData ->
                        DemoNavMeshBuilder.UpdateAreaAndFlags dtMeshData |> ignore<DtMeshData> // ignoring flow-syntax
                        let dtNavMesh = DtNavMesh ()
                        if dtNavMesh.Init (dtMeshData, 6, 0) = DtStatus.DT_SUCCESS then // TODO: introduce constant?
                            let navDataCached = NavDataCached.make dtNavMesh
                            World.trySaveNav3dMesh navDataCached dtNavMesh filePathOpt
                            let dtQuery = DtNavMeshQuery dtNavMesh
                            Some (filePathOpt, navDataCached, dtNavMesh, dtQuery)
                        else None
                | Some _ | None -> None // null seems to be an indication of a nav mesh build failure

            // geometry not found
            | None -> None

        static member internal tryLoadNav3dMesh filePath (_ : World) =
            if File.Exists filePath then
                try use file = new FileStream (filePath, FileMode.Open, FileAccess.Read, FileShare.Read)
                    use reader = new BinaryReader (file)
                    let dtMeshSetReader = new DtMeshSetReader ()
                    let dtNavMesh = dtMeshSetReader.Read (reader, 6) // TODO: introduce constant?
                    let dtQuery = DtNavMeshQuery dtNavMesh
                    let filePathNbrd = PathF.ChangeExtension (filePath, ".nbrd")
                    let navDataCached = filePathNbrd |> File.ReadAllText |> scvalue<NavDataCached>
                    Some (Some filePath, navDataCached, dtNavMesh, dtQuery)
                with exn ->
                    Log.warn ("Failed to load nav mesh due to: " + scstring exn)
                    None
            else None

        static member internal setNav3dBodyOpt contentOpt (navId : NavId) world =
            let screen = navId.NavEntity.Screen
            let nav3d = World.getScreenNav3d screen world
            match (nav3d.Nav3dBodies.TryFind navId, contentOpt) with
            | (Some body, Some body') ->
                if body' <> body then // OPTIMIZATION: preserve map reference if no content changes detected.
                    let nav3d = { nav3d with Nav3dBodies = Map.add navId body' nav3d.Nav3dBodies }
                    World.setScreenNav3d nav3d screen world |> ignore<bool>
            | (None, Some body) ->
                let nav3d = { nav3d with Nav3dBodies = Map.add navId body nav3d.Nav3dBodies }
                World.setScreenNav3d nav3d screen world |> ignore<bool>
            | (Some _, None) ->
                let nav3d = { nav3d with Nav3dBodies = Map.remove navId nav3d.Nav3dBodies }
                World.setScreenNav3d nav3d screen world |> ignore<bool>
            | (None, None) -> ()

        /// Set the given screen's 3d navigation configuration.
        static member setNav3dConfig config screen world =
            let nav3d = World.getScreenNav3d screen world
            if config <> nav3d.Nav3dConfig then // OPTIMIZATION: preserve map reference if no content changes detected.
                let nav3d = { nav3d with Nav3dConfig = config }
                World.setScreenNav3d nav3d screen world |> ignore<bool>

        /// Get the file path of a 3d navigation mesh for the given variant name.
        static member internal getNav3dVariantFilePath variantName (filePath : string) =
            if not (String.IsNullOrEmpty variantName)
            then PathF.ChangeExtension (filePath, null) + "+" + variantName + PathF.GetExtensionMixed filePath
            else filePath

        /// Attempt to synchronize the given screen's 3d navigation information, using the file of the navigation
        /// configuration's variant when it names one, as Scene+Night.nav for Scene.nav.
        static member synchronizeNav3d forceRebuild filePathOpt screen world =
            let nav3d = World.getScreenNav3d screen world
            let rebuild =
                forceRebuild ||
                match (nav3d.Nav3dBodiesOldOpt, nav3d.Nav3dConfigOldOpt) with
                | (Some bodiesOld, Some configOld) -> nav3d.Nav3dBodies =/= bodiesOld || nav3d.Nav3dConfig =/= configOld
                | (None, Some _) | (Some _, None) -> Log.warn "Unexpected 3d navigation state; navigation rebuild declined."; false
                | (None, None) -> true // never built or didn't completed building
            if rebuild then
                let variantFilePathOpt = Option.map (World.getNav3dVariantFilePath nav3d.Nav3dConfig.VariantName) filePathOpt
                let navMeshOpt =
                    match variantFilePathOpt with
                    | Some variantFilePath when not forceRebuild ->
                        match World.tryLoadNav3dMesh variantFilePath world with
                        | Some navMesh -> Some navMesh
                        | None -> World.tryBuildNav3dMesh variantFilePathOpt nav3d.Nav3dBodies.Values nav3d.Nav3dConfig
                    | Some _ | None -> World.tryBuildNav3dMesh variantFilePathOpt nav3d.Nav3dBodies.Values nav3d.Nav3dConfig
                let nav3d =
                    match navMeshOpt with
                    | Some (_, navDataCached, dtNavMesh, dtQuery) ->
                        { nav3d with
                            Nav3dBodiesOldOpt = Some nav3d.Nav3dBodies
                            Nav3dConfigOldOpt = Some nav3d.Nav3dConfig
                            Nav3dMeshOpt = Some (filePathOpt, navDataCached, dtNavMesh, dtQuery) } // file path without its variant
                    | None -> nav3d
                World.setScreenNav3d nav3d screen world |> ignore<bool>

        /// Query the given screen's 3d navigation information if it exists.
        static member tryQueryNav3d query screen world =
            let nav3d = World.getScreenNav3d screen world
            match nav3d.Nav3dMeshOpt with
            | Some (_, _, dtNavMesh, dtQuery) -> Some (query nav3d.Nav3dConfig dtNavMesh dtQuery)
            | None -> None

        /// A nav3d query that attempts to compute navigation information that results in following the given destination.
        /// Returns the position reached by traveling moveSpeed along the path, the first path point ahead of the start
        /// position, which gives the direction in which to steer so that travel follows the path around corners, and
        /// the path's end, which is short of the destination when it can't be reached.
        static member tryNav3dFollowQuery moveSpeed (startPosition : Vector3) (endPosition : Vector3) navConfig (navMesh : DtNavMesh) (query : DtNavMeshQuery) =

            // attempt to compute start position information
            let mutable startRef = 0L
            let mutable startPosition = RcVec3f (startPosition.X, startPosition.Y, startPosition.Z)
            let mutable startIsOverPoly = false
            let mutable startStatus = DtStatus.DT_IN_PROGRESS
            let filter = DtQueryDefaultFilter (int SampleAreaModifications.SAMPLE_POLYFLAGS_ALL, int SampleAreaModifications.SAMPLE_POLYFLAGS_DISABLED, [||])
            while startStatus = DtStatus.DT_IN_PROGRESS do
                startStatus <- query.FindNearestPoly (startPosition, RcVec3f (2f, 4f, 2f), filter, &startRef, &startPosition, &startIsOverPoly)

            // attempt to compute end position information
            let mutable endRef = 0L
            let mutable endPosition = RcVec3f (endPosition.X, endPosition.Y, endPosition.Z)
            let mutable endIsOverPoly = false
            let mutable endStatus = DtStatus.DT_IN_PROGRESS
            while endStatus = DtStatus.DT_IN_PROGRESS do
                endStatus <- query.FindNearestPoly (endPosition, RcVec3f (2f, 4f, 2f), filter, &endRef, &endPosition, &endIsOverPoly)

            // attempt to compute path
            if startStatus = DtStatus.DT_SUCCESS && endStatus = DtStatus.DT_SUCCESS then
                let navMeshTool = RcTestNavMeshTool ()
                let polys = Array.zeroCreate<int64> 128 // NOTE: this was 256 in the example code.
                let path = Array.zeroCreate<RcVec3f> 1024 // NOTE: this was 2048 in the example code.
                let mutable pathCount = 0
                let mutable pathStatus = DtStatus.DT_IN_PROGRESS
                while pathStatus = DtStatus.DT_IN_PROGRESS do
                    pathStatus <- navMeshTool.FindFollowPath (navMesh, query, startRef, endRef, startPosition, endPosition, filter, true, polys.AsSpan (), ref 0, path.AsSpan (), &pathCount)
                if pathStatus = DtStatus.DT_SUCCESS && pathCount > 0 then

                    // walk the path up to moveSpeed, each substep going from the previous path point to the next
                    let mutable pathIndex = 0
                    let mutable travel = 0.0f
                    let mutable stepPosition = startPosition
                    while pathIndex < pathCount && travel < moveSpeed do
                        let substep = path[pathIndex] - stepPosition
                        let substepLength = substep.Length ()
                        if travel + substepLength > moveSpeed then
                            stepPosition <- stepPosition + RcVec3f.Normalize substep * (moveSpeed - travel)
                            travel <- moveSpeed
                        else
                            stepPosition <- path[pathIndex]
                            travel <- travel + substepLength
                            pathIndex <- inc pathIndex

                    // find the first path point meaningfully ahead of the start position to steer toward
                    let mutable steerIndex = 0
                    while steerIndex < dec pathCount && (path[steerIndex] - startPosition).Length () < 0.01f do
                        steerIndex <- inc steerIndex
                    let steerPosition = path[steerIndex]
                    let endPosition = path[dec pathCount]
                    Some struct
                        (v3 stepPosition.X (stepPosition.Y - navConfig.CellHeight) stepPosition.Z,
                         v3 steerPosition.X (steerPosition.Y - navConfig.CellHeight) steerPosition.Z,
                         v3 endPosition.X (endPosition.Y - navConfig.CellHeight) endPosition.Z)
                else None
            else None

        /// Compute rotation and angular velocity required to face navDirection.
        static member nav3dFace turnSpeed (rotation : Quaternion) (navDirection : Vector3) (world : World) =
            let deltaTime = let gameDelta = world.ScaledDelta in gameDelta.SecondsF
            if navDirection.LengthSquared () > 0.000001f && deltaTime > 0.0f then
                let currentForward = rotation.Forward.Normalized
                let desiredForward = navDirection.Normalized
                let signedAngle =
                    atan2
                        ((currentForward.Cross desiredForward).Y)
                        (Math.Clamp (currentForward.Dot desiredForward, -1.0f, 1.0f))
                let appliedAngle =
                    Math.Clamp (signedAngle, -turnSpeed * deltaTime, turnSpeed * deltaTime)
                let newRotation =
                    if abs signedAngle <= abs appliedAngle then
                        // NOTE: keeping the incoming rotation's sign since the constructed quaternion's sign
                        // flips as its angle wraps through zero, even though q and -q are the same rotation.
                        let snapRotation = Quaternion.CreateFromAxisAngle (v3Up, atan2 desiredForward.X desiredForward.Z + MathF.PI)
                        if Quaternion.Dot (snapRotation, rotation) < 0.0f then -snapRotation else snapRotation
                    else rotation * Quaternion.CreateFromAxisAngle (v3Up, appliedAngle)
                let angularVelocity =
                    v3 0.0f (appliedAngle / deltaTime) 0.0f
                (newRotation, angularVelocity)
            else (rotation, v3Zero)

        /// A nav3d query that computes the flat velocity nearest the desired one that avoids the given obstacles and
        /// the edges of the navigation mesh.
        static member nav3dAvoidQuery moveSpeed (position : Vector3) (velocity : Vector3) (velocityDesired : Vector3) (obstacles : NavObstacle array) navConfig (_ : DtNavMesh) (query : DtNavMeshQuery) =

            // add the nearest obstacles that are on the same level as the agent
            let avoidanceQuery = DtObstacleAvoidanceQuery (Constants.Nav.ObstaclesMax, Constants.Nav.ObstacleEdgesMax)
            let obstaclesNearest =
                obstacles
                |> Array.filter (fun obstacle ->
                    abs (obstacle.NavObstaclePosition.Y - position.Y) < navConfig.AgentHeight &&
                    (obstacle.NavObstaclePosition - position).WithY(0.0f).Magnitude < Constants.Nav.ObstacleDistanceMax)
                |> Array.sortBy (fun obstacle -> (obstacle.NavObstaclePosition - position).WithY(0.0f).MagnitudeSquared)
                |> Array.truncate Constants.Nav.ObstaclesMax
            for obstacle in obstaclesNearest do
                let obstaclePosition = RcVec3f (obstacle.NavObstaclePosition.X, 0.0f, obstacle.NavObstaclePosition.Z)
                let obstacleVelocity = RcVec3f (obstacle.NavObstacleVelocity.X, 0.0f, obstacle.NavObstacleVelocity.Z)
                avoidanceQuery.AddCircle (obstaclePosition, obstacle.NavObstacleRadius, obstacleVelocity, obstacleVelocity)

            // when there's anything to avoid, add the nav mesh edges that face the agent, then sample for a velocity
            if obstaclesNearest.Length > 0 then
                let mutable positionRef = 0L
                let mutable positionNearest = RcVec3f (position.X, position.Y, position.Z)
                let mutable positionIsOverPoly = false
                let filter = DtQueryDefaultFilter (int SampleAreaModifications.SAMPLE_POLYFLAGS_ALL, int SampleAreaModifications.SAMPLE_POLYFLAGS_DISABLED, [||])
                let status = query.FindNearestPoly (positionNearest, RcVec3f (2f, 4f, 2f), filter, &positionRef, &positionNearest, &positionIsOverPoly)
                if status = DtStatus.DT_SUCCESS && positionRef <> 0L then
                    let boundary = DtLocalBoundary ()
                    boundary.Update (positionRef, positionNearest, Constants.Nav.ObstacleDistanceMax, query, filter)
                    for i in 0 .. dec (boundary.GetSegmentCount ()) do
                        let segment = boundary.GetSegment i
                        if DtUtils.TriArea2D (positionNearest, segment[0], segment[1]) >= 0.0f then
                            avoidanceQuery.AddSegment (segment[0], segment[1])
                let avoidanceParams =
                    DtObstacleAvoidanceParams
                        (velBias = 0.4f, weightDesVel = 2.0f, weightCurVel = 0.75f, weightSide = 0.75f, weightToi = 2.5f,
                         horizTime = 2.5f, gridSize = 33, adaptiveDivs = 7, adaptiveRings = 2, adaptiveDepth = 3)
                let mutable velocityAvoiding = RcVec3f ()
                avoidanceQuery.SampleVelocityAdaptive
                    (RcVec3f (position.X, 0.0f, position.Z), navConfig.AgentRadius, moveSpeed,
                     RcVec3f (velocity.X, 0.0f, velocity.Z), RcVec3f (velocityDesired.X, 0.0f, velocityDesired.Z),
                     &velocityAvoiding, avoidanceParams, null) |> ignore<int>
                v3 velocityAvoiding.X 0.0f velocityAvoiding.Z
            else velocityDesired.WithY 0.0f

        /// Check that an agent is as near to the end of its path as obstacles let it get, being up against either one
        /// that's at the end or one that's nearer to it and held up likewise.
        static member private getNav3dCrowded (position : Vector3) (pathEnd : Vector3) (obstacles : NavObstacle array) navConfig =
            let checkeds = Array.zeroCreate<bool> obstacles.Length
            let rec getCrowded radius (position : Vector3) =
                let toPathEnd = (pathEnd - position).WithY 0.0f
                let distance = toPathEnd.Magnitude
                let mutable crowded = false
                let mutable i = 0
                while not crowded && i < obstacles.Length do
                    let obstacle = obstacles[i]
                    let toObstacle = obstacle.NavObstaclePosition - position
                    let toObstacleFlat = toObstacle.WithY 0.0f
                    if  not checkeds[i] &&
                        abs toObstacle.Y < navConfig.AgentHeight &&
                        toObstacleFlat.Magnitude < radius + obstacle.NavObstacleRadius + Constants.Nav.ObstacleContactDistance &&
                        toObstacleFlat.Dot toPathEnd > toObstacleFlat.Magnitude * distance * 0.5f then
                        let obstacleDistance = (pathEnd - obstacle.NavObstaclePosition).WithY(0.0f).Magnitude
                        if obstacleDistance < navConfig.AgentRadius + obstacle.NavObstacleRadius then crowded <- true
                        elif obstacleDistance < distance then
                            checkeds[i] <- true
                            crowded <- getCrowded obstacle.NavObstacleRadius obstacle.NavObstaclePosition
                    i <- inc i
                crowded
            getCrowded navConfig.AgentRadius position

        /// Compute navigation information that results in following the given destination while avoiding the given
        /// obstacles, if any. When there are obstacles, the edges of the navigation mesh are avoided as well, the given
        /// current velocity is eased into the avoiding one, and an agent stops to face its destination once obstacles
        /// gathered at the end of its path keep it from getting any nearer. This depends only on what's given to it, so
        /// nothing need be kept from frame to frame.
        /// NOTE: leave what's being followed out of the obstacles, otherwise the agent will steer around it.
        static member nav3dFollow distanceMinOpt distanceMaxOpt moveSpeed turnSpeed (position : Vector3) (rotation : Quaternion) (velocity : Vector3) (destination : Vector3) (obstacles : NavObstacle array) screen (world : World) =
            let deltaTime = let gameDelta = world.ScaledDelta in gameDelta.SecondsF
            let distance = (destination - position).Magnitude
            if  (Option.isNone distanceMinOpt || distance > distanceMinOpt.Value) &&
                (Option.isNone distanceMaxOpt || distance <= distanceMaxOpt.Value) then
                match World.tryQueryNav3d (World.tryNav3dFollowQuery moveSpeed position destination) screen world with
                | Some (Some struct (stepPosition, steerPosition, pathEnd)) ->

                    // TODO: consider doing an offset physics ray cast to align navPosition with near
                    // ground. Additionally, consider removing the CellHeight offset in the above query so
                    // that we don't need to do an offset here at all.
                    let stepDelta = stepPosition - position
                    let steerDirection = (steerPosition - position).WithY 0.0f
                    if stepDelta.WithY(0.0f).Magnitude < 0.0001f || steerDirection.Magnitude < 0.0001f then
                        let navDirection = destination - position
                        let (navRotation, navAngularVelocity) = World.nav3dFace turnSpeed rotation navDirection world
                        { NavPosition = position; NavRotation = navRotation; NavLinearVelocity = v3Zero; NavAngularVelocity = navAngularVelocity }
                    else

                        // NOTE: we steer toward the next path point rather than straight at the step position since
                        // the straight line to a step position around a corner would cut across that corner.
                        let navSpeed = stepDelta.WithY(0.0f).Magnitude
                        let navLinearVelocity = steerDirection.Normalized * navSpeed + v3Up * stepDelta.Y
                        let (navDirection, navLinearVelocity) =
                            if Array.notEmpty obstacles then

                                // stop when there's no getting nearer or when avoiding leaves nearly nowhere to go,
                                // needing more room to start from rest so as not to start and stop repeatedly
                                let velocityFlat = velocity.WithY 0.0f
                                let velocityDesired = navLinearVelocity.WithY 0.0f
                                let velocityAvoiding =
                                    if not (World.getNav3dCrowded position pathEnd obstacles (World.getScreenNav3d screen world).Nav3dConfig) then
                                        match World.tryQueryNav3d (World.nav3dAvoidQuery moveSpeed position velocity velocityDesired obstacles) screen world with
                                        | Some velocityAvoiding ->
                                            let resting = velocityFlat.Magnitude < moveSpeed * Constants.Nav.ObstacleStoppingScalar
                                            let scalar = if resting then Constants.Nav.ObstacleStartingScalar else Constants.Nav.ObstacleStoppingScalar
                                            if velocityAvoiding.Magnitude < moveSpeed * scalar then v3Zero else velocityAvoiding
                                        | None -> velocityDesired
                                    else v3Zero

                                // ease into the avoiding velocity since what's best to avoid with may flip from frame
                                // to frame, facing where the agent is going to the degree that it's moving and its
                                // destination to the degree that it isn't
                                let ease = 1.0f - MathF.Exp (-deltaTime / Constants.Nav.ObstacleReactionSeconds)
                                let velocityAvoiding = velocityFlat + (velocityAvoiding - velocityFlat) * ease
                                let moving = min 1.0f (velocityAvoiding.Magnitude / moveSpeed)
                                let toDestination = (destination - position).WithY 0.0f
                                let facing = toDestination * (moveSpeed / max 0.0001f toDestination.Magnitude)
                                let navDirection = Vector3.Lerp (facing, velocityDesired + velocityAvoiding, moving)
                                (navDirection, velocityAvoiding + v3Up * navLinearVelocity.Y)

                            // no obstacles, so just steer toward the destination
                            else (navLinearVelocity, navLinearVelocity)

                        // advance along the resulting velocity while turning toward the facing direction
                        let navPosition = position + navLinearVelocity * deltaTime
                        let (navRotation, navAngularVelocity) = World.nav3dFace turnSpeed rotation navDirection world
                        { NavPosition = navPosition; NavRotation = navRotation; NavLinearVelocity = navLinearVelocity; NavAngularVelocity = navAngularVelocity }

                | _ ->
                    let navDirection = destination - position
                    let (navRotation, navAngularVelocity) = World.nav3dFace turnSpeed rotation navDirection world
                    { NavPosition = position; NavRotation = navRotation; NavLinearVelocity = v3Zero; NavAngularVelocity = navAngularVelocity }
            elif Option.isNone distanceMaxOpt || distance <= distanceMaxOpt.Value then
                let navDirection = destination - position
                let (navRotation, navAngularVelocity) = World.nav3dFace turnSpeed rotation navDirection world
                { NavPosition = position; NavRotation = navRotation; NavLinearVelocity = v3Zero; NavAngularVelocity = navAngularVelocity }
            else { NavPosition = position; NavRotation = rotation; NavLinearVelocity = v3Zero; NavAngularVelocity = v3Zero }
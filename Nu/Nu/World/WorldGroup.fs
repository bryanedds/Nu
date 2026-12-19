// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.IO
open Prime

/// Group functions for the world (2/2).
[<AutoOpen>]
module WorldGroupModule =

    type Group with
    
        member this.GetDispatcher world = World.getGroupDispatcher this world
        member this.Dispatcher = lensReadOnly (nameof this.Dispatcher) this this.GetDispatcher
        member this.GetModelGeneric<'a> world = World.getGroupModelGeneric<'a> this world
        member this.SetModelGeneric<'a> value world = World.setGroupModelGeneric<'a> false false value this world |> ignore<bool>
        member this.ModelGeneric<'a> () = lens Constants.Engine.ModelPropertyName this this.GetModelGeneric<'a> this.SetModelGeneric<'a>
        member this.GetProtection world = World.getGroupProtection this world
        member this.SetProtection value world = World.setGroupProtection value this world |> ignore<bool>
        member this.Protection = lens (nameof this.Protection) this this.GetProtection this.SetProtection
        member this.GetEditing world = World.getGroupEditing this world
        member this.SetEditing value world = World.setGroupEditing value this world |> ignore<bool>
        member this.Editing = lens (nameof this.Editing) this this.GetEditing this.SetEditing
        member this.GetPersistent world = World.getGroupPersistent this world
        member this.SetPersistent value world = World.setGroupPersistent value this world |> ignore<bool>
        member this.Persistent = lens (nameof this.Persistent) this this.GetPersistent this.SetPersistent
        member this.GetDestroying world = World.getGroupDestroying this world
        member this.Destroying = lensReadOnly (nameof this.Destroying) this this.GetDestroying
        member this.GetOrder world = World.getGroupOrder this world
        member this.Order = lensReadOnly (nameof this.Order) this this.GetOrder
        member this.GetId world = World.getGroupId this world
        member this.Id = lensReadOnly (nameof this.Id) this this.GetId

        member this.RegisterEvent = Events.RegisterEvent --> this
        member this.UnregisteringEvent = Events.UnregisteringEvent --> this
        member this.ChangeEvent propertyName = Events.ChangeEvent propertyName --> this
        member this.PreUpdateEvent = Events.PreUpdateEvent --> this
        member this.UpdateEvent = Events.UpdateEvent --> this
        member this.PostUpdateEvent = Events.PostUpdateEvent --> this
        member this.TimeAdvanceEvent = Events.TimeAdvanceEvent --> this

        /// Try to get a property value and type.
        member this.TryGetProperty propertyName world =
            let mutable property = Unchecked.defaultof<_>
            let found = World.tryGetGroupProperty (propertyName, this, world, &property)
            if found then Some property else None

        /// Try to get an xtension property value.
        member this.TryGet<'a> propertyName world : 'a voption =
            World.tryGetGroupXtensionValue<'a> propertyName this world

        /// Get an xtension property value.
        member this.Get<'a> propertyName world : 'a =
            World.getGroupXtensionValue<'a> propertyName this world

        /// Try to set a property value with explicit type.
        member this.TrySetProperty propertyName property world =
            World.trySetGroupProperty propertyName property this world

        /// Set a property value with explicit type.
        member this.SetProperty propertyName property world =
            World.setGroupProperty propertyName property this world |> ignore<bool>

        /// To try set an xtension property value.
        member this.TrySet<'a> propertyName (value : 'a) world =
            World.trySetGroupXtensionValue propertyName value this world

        /// Set an xtension property value.
        member this.Set<'a> propertyName (value : 'a) world =
            World.setGroupXtensionValue<'a> propertyName value this world

        /// Try to map an xtension property value.
        member this.TryMap<'a> (mapper : 'a -> 'a) propertyName world =
            match this.TryGet<'a> propertyName world with
            | ValueSome value -> this.TrySet<'a> propertyName (mapper value) world
            | ValueNone -> struct (false, false)

        /// Map an xtension property value.
        member this.Map<'a> (mapper : 'a -> 'a) propertyName world =
            let value = this.Get<'a> propertyName world
            this.Set<'a> propertyName (mapper value) world

        /// Check that a group is selected.
        member this.GetSelected world = World.getGroupSelected this world

        /// Check that a group exists in the world.
        member this.GetExists world = World.getGroupExists this world

        /// Check that a group dispatches in the same manner as the dispatcher with the given type.
        member this.Is (dispatcherType, world) = Reflection.dispatchesAs dispatcherType (this.GetDispatcher world)

        /// Check that a group dispatches in the same manner as the dispatcher with the given type.
        member this.Is<'a when 'a :> GroupDispatcher> world = this.Is (typeof<'a>, world)

        /// Send a signal to a group.
        member this.Signal (signal : Signal) world = (this.GetDispatcher world).Signal (signal, this, world)

        /// Notify the engine that a group's MMCC model has changed in some automatically undetectable way (such as being mutated directly by user code).
        member this.NotifyModelChange world = World.notifyGroupModelChange this world

    type World with

        static member internal preUpdateGroup (group : Group) world =

            // pre-update via dispatcher
            let dispatcher = group.GetDispatcher world
            dispatcher.PreUpdate (group, world)

            // publish pre-update event
            let eventTrace = EventTrace.debug "World" "preUpdateGroup" "" EventTrace.empty
            World.publishPlus () group.PreUpdateEvent eventTrace group false false world

        static member internal updateGroup (group : Group) world =

            // update via dispatcher
            let dispatcher = group.GetDispatcher world
            dispatcher.Update (group, world)

            // publish update event
            let eventTrace = EventTrace.debug "World" "updateGroup" "" EventTrace.empty
            World.publishPlus () group.UpdateEvent eventTrace group false false world

        static member internal postUpdateGroup (group : Group) world =

            // post-update via dispatcher
            let dispatcher = group.GetDispatcher world
            dispatcher.PostUpdate (group, world)

            // publish post-update event
            let eventTrace = EventTrace.debug "World" "postUpdateGroup" "" EventTrace.empty
            World.publishPlus () group.PostUpdateEvent eventTrace group false false world

        static member internal renderGroup renderPass (group : Group) world =
            let dispatcher = group.GetDispatcher world
            dispatcher.Render (renderPass, group, world)

        /// Edit a game with the given operation using the ImGui APIs.
        /// Intended only to be called by editors like Gaia.
        static member editGroup lateBindingsPredicate operation (group : Group) world =
            let dispatcher = group.GetDispatcher world
            if lateBindingsPredicate (dispatcher :> LateBindings) then
                dispatcher.Edit (operation, group, world)
                World.runEditDeferrals operation group world

        /// Attempt to truncate a group model.
        static member tryTruncateGroupModel<'model> (model : 'model) (group : Group) world =
            let dispatcher = group.GetDispatcher world
            dispatcher.TryTruncateModel<'model> model

        /// Attempt to untruncate a group model.
        static member tryUntruncateGroupModel<'model> (model : 'model) (group : Group) world =
            let dispatcher = group.GetDispatcher world
            dispatcher.TryUntruncateModel<'model> (model, group, world)

        /// Get all the groups in a screen.
        static member getGroups (screen : Screen) (world : World) =
            match world.Simulants.TryGetValue (screen :> Simulant) with
            | (true, groupsOpt) ->
                match groupsOpt with
                | Some groups -> Seq.map cast<Group> groups
                | None -> Seq.empty
            | (false, _) -> Seq.empty

        /// Create a group and add it to the world.
        static member createGroup5 skipProcessing dispatcherName nameOpt (screen : Screen) world =
            let dispatchers = World.getGroupDispatchers world
            let dispatcher =
                match dispatchers.TryGetValue dispatcherName with
                | (true, dispatcher) -> dispatcher
                | (false, _) -> failwith ("Could not find a GroupDispatcher named '" + dispatcherName + "'.")
            let groupState = GroupState.make nameOpt dispatcher
            let groupState = Reflection.attachProperties GroupState.copy groupState.Dispatcher groupState world
            let group = Group (screen.ScreenAddress <-- ntoa<Group> groupState.Name)
            if World.getGroupExists group world then
                if group.GetDestroying world
                then World.destroyGroupImmediate group world
                else failwith ("Group '" + scstring group + "' already exists and cannot be created.")
            World.addGroup false groupState group world
            if not skipProcessing && World.getUpdatingSimulants world && group.GetSelected world then
                WorldModuleInternal.tryProcessGroup true group world
            group

        /// Create a group and add it to the world.
        static member createGroup<'d when 'd :> GroupDispatcher> nameOpt screen world =
            World.createGroup5 false typeof<'d>.Name nameOpt screen world

        /// Destroy a group in the world immediately. Can be dangerous if existing in-flight publishing depends on the
        /// group's existence. Consider using World.destroyGroup instead.
        static member destroyGroupImmediate (group : Group) world =
            World.tryRemoveSimulantFromDestruction group world
            EventGraph.cleanEventAddressCache group.GroupAddress
            if World.getGroupExists group world then
                let entities = World.getEntitiesSovereign group world
                World.unregisterGroup group world
                World.removeTasklets group world
                World.removeSimulantJournal group world
                World.destroyEntitiesImmediate entities world
                World.removeGroupState group world

        /// Destroy a group in the world at the end of the current update.
        static member destroyGroup (group : Group) world =
            World.addSimulantToDestruction group world

        /// Destroy multiple groups in the world immediately. Can be dangerous if existing in-flight publishing depends
        /// on any of the groups' existences. Consider using World.destroyGroups instead.
        static member destroyGroupsImmediate (groups : Group seq) world =
            for group in groups |> Seq.rev |> List.ofSeq do
                World.destroyGroupImmediate group world

        /// Destroy multiple groups from the world at the end of the current update.
        static member destroyGroups groups world =
            World.defer (World.destroyGroupsImmediate groups) Game.Handle world

        /// Rename a group. Note that since this destroys the renamed group immediately, you should not call this
        /// inside an event handler that involves the reassigned group itself. Note this also renames all of its
        /// descendents accordingly.
        static member renameGroupImmediate source (destination : Group) world =
            if World.getGroupExists source world then
                let groupState = World.getGroupState source world
                let groupState = { groupState with Id = Gen.id64; Name = destination.Name; Content = GroupContent.empty }
                let children = World.getEntitiesSovereign source world
                World.addGroup false groupState destination world
                for child in children do
                    let destination = destination / child.Name
                    World.renameEntityImmediate child destination world
                World.destroyGroupImmediate source world
                if World.getUpdatingSimulants world && source.GetSelected world then
                    WorldModuleInternal.tryProcessGroup true destination world

        /// Rename a group.
        static member renameGroup source destination world =
            World.defer (World.renameGroupImmediate source destination) Game.Handle world

        /// Write a group to a group descriptor.
        static member writeGroup (groupDescriptor : GroupDescriptor) group world =
            let groupState = World.getGroupState group world
            let groupDispatcherName = getTypeName groupState.Dispatcher
            let groupDescriptor = { groupDescriptor with GroupDispatcherName = groupDispatcherName }
            let getGroupProperties = Reflection.writePropertiesFromTarget (fun name _ _ -> name <> "Order") groupDescriptor.GroupProperties groupState
            let groupDescriptor = { groupDescriptor with GroupProperties = getGroupProperties }
            let entities = World.getEntitiesSovereign group world
            { groupDescriptor with EntityDescriptors = World.writeEntities false true entities world }

        /// Get the entities of a group, or of an entity's family, whose own written descriptors differ from those in
        /// the given world state, such as a snapshot taken earlier. An entity absent from the world state counts as
        /// differing, as does the parent entity of one absent from the world. Gives no entities in Imperative mode.
        static member getEntitiesDiffering (simulant : Simulant) (worldState : WorldState) (world : World) =
            let entitiesDiffering = HashSet<Entity> HashIdentity.Structural
            if world.Functional then
                let (parent, getEntities) =
                    match simulant with
                    | :? Group as group -> (group :> Simulant, fun world -> World.getEntitiesSovereign group world)
                    | :? Entity as entity -> (entity.Parent, fun world -> if entity.GetExists world then Seq.singleton entity else Seq.empty)
                    | _ -> failwith "Only a group or an entity can be compared with a previous world state."
                let entityDescriptors = World.writeEntities false true (getEntities world) world
                let entityDescriptorsPrevious =
                    let worldStateCurrent = world.WorldState
                    world.WorldState <- worldState // NOTE: in functional mode, entity states are found per world state.
                    try World.writeEntities false true (getEntities world) world
                    finally world.WorldState <- worldStateCurrent
                let rec diff (parent : Simulant) entityDescriptors entityDescriptorsPrevious =
                    let mapByName entityDescriptors =
                        entityDescriptors
                        |> List.choose (fun descriptor -> EntityDescriptor.getNameOpt descriptor |> Option.map (fun name -> (name, descriptor)))
                        |> Map.ofList
                    let descriptors = mapByName entityDescriptors
                    let descriptorsPrevious = mapByName entityDescriptorsPrevious
                    for name in Seq.distinct (Seq.append descriptors.Keys descriptorsPrevious.Keys) do
                        let entity = Entity (Array.add name parent.SimulantAddress.Names)
                        match (descriptors.TryFind name, descriptorsPrevious.TryFind name) with
                        | (Some descriptor, Some descriptorPrevious) ->
                            if { descriptor with EntityDescriptors = [] } <> { descriptorPrevious with EntityDescriptors = [] } then
                                entitiesDiffering.Add entity |> ignore<bool>
                            diff entity descriptor.EntityDescriptors descriptorPrevious.EntityDescriptors
                        | (Some descriptor, None) ->
                            entitiesDiffering.Add entity |> ignore<bool>
                            diff entity descriptor.EntityDescriptors []
                        | (None, Some _) ->
                            match parent with
                            | :? Entity as parent -> entitiesDiffering.Add parent |> ignore<bool>
                            | _ -> ()
                        | (None, None) -> ()
                diff parent entityDescriptors entityDescriptorsPrevious
            else Log.warn "Comparing entities with a previous world state is unsupported in Imperative mode."
            entitiesDiffering

        /// Get the given entities along with their ancestors.
        static member getEntityLineages (entities : Entity seq) =
            let lineages = HashSet<Entity> HashIdentity.Structural
            for entity in entities do
                let mutable entityOpt = Some entity
                while entityOpt.IsSome do
                    let entity = entityOpt.Value
                    entityOpt <-
                        if lineages.Add entity then // NOTE: an entity already added has its ancestors added as well.
                            match entity.Parent with
                            | :? Entity as parent -> Some parent
                            | _ -> None
                        else None
            lineages

        /// Get the entities of a group whose written descriptors differ from those in the given world state, such as a
        /// snapshot taken earlier, along with their ancestors. An entity absent from the world state counts as differing,
        /// as does the parent of one absent from the group. Gives no entities in Imperative mode.
        static member getEntitiesModified (group : Group) (worldState : WorldState) (world : World) =
            World.getEntityLineages (World.getEntitiesDiffering group worldState world)

        /// Write multiple groups to a screen descriptor.
        static member writeGroups groups world =
            groups
            |> Seq.sortBy (fun (group : Group) -> group.GetOrder world)
            |> Seq.filter (fun (group : Group) -> group.GetPersistent world && group.GetProtection world <> DeclarativeProtection)
            |> Seq.fold (fun groupDescriptors group -> World.writeGroup GroupDescriptor.empty group world :: groupDescriptors) []
            |> Seq.rev
            |> Seq.toList

        /// Write a group to a file.
        static member writeGroupToFile (filePath : string) group world =
            let filePathTmp = filePath + ".tmp"
            let prettyPrinter = (SyntaxAttribute.defaultValue typeof<GameDescriptor>).PrettyPrinter
            let groupDescriptor = World.writeGroup GroupDescriptor.empty group world
            let groupDescriptorStr = scstring groupDescriptor
            let groupDescriptorPretty = PrettyPrinter.prettyPrint groupDescriptorStr prettyPrinter
            File.WriteAllText (filePathTmp, groupDescriptorPretty)
            File.Delete filePath
            File.Move (filePathTmp, filePath)

        /// Read a group from a group descriptor.
        static member readGroup groupDescriptor nameOpt (screen : Screen) world =

            // make the dispatcher
            let dispatcherName = groupDescriptor.GroupDispatcherName
            let dispatchers = World.getGroupDispatchers world
            let dispatcher =
                match dispatchers.TryGetValue dispatcherName with
                | (true, dispatcher) -> dispatcher
                | (false, _) -> failwith ("Could not find a GroupDispatcher named '" + dispatcherName + "'.")

            // make the group state and populate its properties
            let groupState = GroupState.make None dispatcher
            let groupState = Reflection.attachProperties GroupState.copy groupState.Dispatcher groupState world
            let groupState = Reflection.readPropertiesToTarget GroupState.copy groupDescriptor.GroupProperties groupState

            // apply the name if one is provided
            let groupState =
                match nameOpt with
                | Some name -> { groupState with Name = name }
                | None -> groupState

            // add the group's state to the world
            let group = Group (screen.ScreenAddress <-- ntoa<Group> groupState.Name)
            World.addGroup true groupState group world

            // read the group's entities
            World.readEntities false true groupDescriptor.EntityDescriptors group world |> ignore<Entity list>

            // try to process ImSim group first time if in the middle of simulant update phase
            if World.getUpdatingSimulants world && group.GetSelected world then
                WorldModuleInternal.tryProcessGroup true group world

            // fin
            group

        /// Read multiple groups from a screen descriptor.
        static member readGroups groupDescriptors screen world =
            [for groupDescriptor in groupDescriptors do
                let groupNameOpt = GroupDescriptor.getNameOpt groupDescriptor
                World.readGroup groupDescriptor groupNameOpt screen world]

        /// Read a group from a file.
        static member readGroupFromFile (filePath : string) nameOpt screen world =
            let groupDescriptorStr = File.ReadAllText filePath
            let groupDescriptor = scvalue<GroupDescriptor> groupDescriptorStr
            World.readGroup groupDescriptor nameOpt screen world
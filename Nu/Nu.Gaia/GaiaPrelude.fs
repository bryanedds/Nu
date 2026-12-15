// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Collections.Generic
open System.ComponentModel
open System.Numerics
open Prime
open Nu
open Nu.Gaia

/// The visualization mode of the Gaia editor.
type ViewMode =
    | NormalMode
    | FreeMode
    | CaptureMode

/// The state of an entity drag operation in the Gaia editor.
type DragEntityState =
    | DragEntityPosition2d of DateTime : DateTimeOffset * Snapshotted : bool ref * MousePositionWorldOrig : Vector2 * EntityDragOffset : Vector2 * Entity : Entity
    | DragEntityRotation2d of DateTime : DateTimeOffset * Snapshotted : bool ref * MousePositionWorldOrig : Vector2 * EntityDragOffset : single * Entity : Entity
    | DragEntityDuplicate2d of DateTime : DateTimeOffset * MousePositionWorldOrig : Vector2 * Entity : Entity // a ctrl+click, till it's a drag
    | DragEntityInactive

/// The state of an eye drag operation in the Gaia editor.
type DragEyeState =
    | DragEye2dPan of Previous : Vector2
    | DragEye3dPan of DateTime : DateTimeOffset * Distance : single * Previous : Vector2
    | DragEye3dOrbit of DateTime : DateTimeOffset * Center : Vector3 * Pivot : Vector3 * Yaw : single * Pitch : single * Origin : Vector2
    | DragEye3dFreeLook of DateTime : DateTimeOffset * Yaw : single * Pitch : single * Origin : Vector2
    | DragEyeInactive

/// The modifications of a group's entities against its baseline in the Gaia editor.
type EntityModifications =
    { Group : Group
      EntitiesDiffering : Entity HashSet // the entities that differ from the baseline themselves
      EntitiesModified : Entity HashSet } // the differing entities along with their ancestors

/// The arguments of the Gaia editor's own MCP tools.
[<RequireQualifiedAccess>]
module McpArguments =

    /// The arguments of an MCP tool that addresses a simulant.
    type Address =
        { [<Description "The simulant's address, as Screen/Group/Entity.">] Address : string }

    /// The arguments of an MCP tool that addresses simulants.
    type Addresses =
        { [<Description "The simulants' addresses, as Screen/Group/Entity.">] Addresses : string list }

    /// The arguments of an MCP tool that addresses a simulant's property.
    type Property =
        { [<Description "The simulant's address, as Screen/Group/Entity.">] Address : string
          [<Description "The property's name.">] PropertyName : string }

    /// The arguments of an MCP tool that sets a simulant's property.
    type PropertySet =
        { [<Description "The simulant's address, as Screen/Group/Entity.">] Address : string
          [<Description "The property's name.">] PropertyName : string
          [<Description "The property's value in Nu symbolic text, as get_property gives it.">] Value : string }

    /// A property's value given to an MCP tool.
    type PropertyValue =
        { [<Description "The property's name.">] PropertyName : string
          [<Description "The property's value in Nu symbolic text, as get_property gives it.">] Value : string }

    /// The arguments of an MCP tool that creates an entity.
    type EntityCreation =
        { [<Description "The entity dispatcher's name, as list_dispatchers gives it.">] Dispatcher : string
          [<Description "The entity's name; one is generated when absent.">] Name : string option
          [<Description "The address of the group or entity to create it in; the selected group when absent.">] Parent : string option
          [<Description "The overlay's name; the dispatcher's default overlay when absent, none when empty.">] Overlay : string option
          [<Description "Properties to set on the entity once it's created.">] Properties : PropertyValue list option }

    /// The arguments of an MCP tool that applies several edits as one undo step.
    type Edits =
        { [<Description "Entities to create, first.">] Creations : EntityCreation list option
          [<Description "Properties to set, second.">] Sets : PropertySet list option
          [<Description "Addresses of entities to delete, last.">] Deletions : string list option }

    /// The arguments of an MCP tool that lists simulants.
    type ListSimulants =
        { [<Description "The address to list under; the screens when absent.">] Address : string option
          [<Description "How many levels deep to list; 1 when absent.">] Depth : int option
          [<Description "Text that a listed simulant's name or dispatcher name contains.">] Filter : string option
          [<Description "How many lines to skip, for paging.">] Offset : int option }

    /// The arguments of an MCP tool that finds entities.
    type FindEntities =
        { [<Description "Text that the entity's name contains.">] Name : string option
          [<Description "The entity dispatcher's name.">] Dispatcher : string option
          [<Description "The name of a facet the entity has.">] Facet : string option
          [<Description "The name of a property whose value text contains the value text.">] PropertyName : string option
          [<Description "Text that the named property's value text contains.">] Value : string option
          [<Description "How many matches to skip, for paging.">] Offset : int option }

    /// The arguments of an MCP tool that takes a viewport position.
    type Position =
        { [<Description "The position's horizontal pixel from the window's left.">] X : single
          [<Description "The position's vertical pixel from the window's top.">] Y : single }

    /// The arguments of an MCP tool that lists assets.
    type ListAssets =
        { [<Description "The package to list the assets of; the packages when absent.">] PackageName : string option }

    /// The arguments of an MCP tool that reads the log.
    type ReadLog =
        { [<Description "The cursor a previous read_log gave, to read only what was logged since.">] Cursor : int64 option }

    /// The arguments of an MCP tool that captures the viewport.
    type CaptureViewport =
        { [<Description "Whether to capture the whole window with Gaia's own windows rather than the viewport alone.">] IncludeEditor : bool option }

    /// The arguments of an MCP tool that renames an entity.
    type RenameEntity =
        { [<Description "The entity's address, as Screen/Group/Entity.">] Address : string
          [<Description "The entity's new name.">] Name : string }

    /// The arguments of an MCP tool that reparents an entity.
    type ReparentEntity =
        { [<Description "The entity's address, as Screen/Group/Entity.">] Address : string
          [<Description "The new parent entity's address; the entity's group when absent.">] Parent : string option }

    /// The arguments of an MCP tool that deletes entities.
    type DeleteEntities =
        { [<Description "The entities' addresses, as Screen/Group/Entity.">] Addresses : string list
          [<Description "Whether a deleted propagation source's targets stop propagating from it, rather than await a replacement source; required when one has targets.">] WipePropagationTargets : bool option }

    /// The arguments of an MCP tool that reorders an entity among its siblings.
    type ReorderEntity =
        { [<Description "The entity's address, as Screen/Group/Entity.">] Address : string
          [<Description "Whether to move it before its previous sibling rather than after its next one.">] Up : bool }

    /// The arguments of an MCP tool that changes an entity's dispatcher.
    type ChangeDispatcher =
        { [<Description "The entity's address, as Screen/Group/Entity.">] Address : string
          [<Description "The entity dispatcher's name, as list_dispatchers gives it.">] Dispatcher : string }

    /// The arguments of an MCP tool that saves an entity file.
    type SaveEntity =
        { [<Description "The entity's address, as Screen/Group/Entity.">] Address : string
          [<Description "The path of the .nuentity file; the entity's own file when absent.">] FilePath : string option }

    /// The arguments of an MCP tool that opens an entity file.
    type OpenEntity =
        { [<Description "The path of the .nuentity file, absolute or relative to Gaia's directory.">] FilePath : string
          [<Description "The address of an entity to replace, keeping its place; a new entity in the selected group, under the creation parent, when absent.">] Address : string option }

    /// The arguments of an MCP tool that lists the entities modified since their group was opened or saved.
    type ListModifiedEntities =
        { [<Description "The group's address; the selected group when absent.">] Address : string option
          [<Description "How many lines to skip, for paging.">] Offset : int option }

    /// The arguments of an MCP tool that freezes or thaws freezer entities.
    type SetFrozen =
        { [<Description "The freezer entities' addresses; every freezer of the selected screen that heeds global freezer commands when absent.">] Addresses : string list option
          [<Description "Whether to freeze rather than thaw.">] Frozen : bool }

    /// The arguments of an MCP tool that makes entity families static or not.
    type SetFamilyStatic =
        { [<Description "The addresses of the entities whose families to change, as Screen/Group/Entity.">] Addresses : string list
          [<Description "Whether to make them static rather than non-static.">] Static : bool }

    /// The arguments of an MCP tool that lists propagation sources.
    type ListPropagationSources =
        { [<Description "Text that a listed source's name contains.">] Filter : string option
          [<Description "How many lines to skip, for paging.">] Offset : int option }

    /// The arguments of an MCP tool that creates an entity propagated from a source.
    type PropagatedEntityCreation =
        { [<Description "The address of the entity to copy and propagate from.">] Source : string
          [<Description "The address of the group or entity to create it in; the source's group when absent.">] Parent : string option
          [<Description "Whether to place it at its parent entity's origin rather than in front of the eye; false when absent.">] AtLocalOrigin : bool option }

    /// The arguments of an MCP tool that imports an asset.
    type ImportAsset =
        { [<Description "An https URL, such as a generator's download link, or a local file path of a model such as a .glb, .gltf, .obj or .fbx, an image such as a .png or .jpg, or a .wav, .ogg or .mp3 sound. A model's side files, such as its buffers and textures, come with it.">] Source : string
          [<Description "The package to import it into, as list_assets gives them.">] PackageName : string
          [<Description "The asset's name; the source's file name without its extension when absent.">] AssetName : string option }

    /// The arguments of an MCP tool that sets the edit mode.
    type SetEditMode =
        { [<Description "The edit mode's name, as get_editor_state lists them.">] Name : string }

    /// The arguments of an MCP tool that undoes or redoes.
    type UndoRedo =
        { [<Description "How many steps to take; 1 when absent.">] Steps : int option }

    /// The arguments of an MCP tool that pages through a listing.
    type Page =
        { [<Description "How many lines to skip, for paging.">] Offset : int option }

    /// The arguments of an MCP tool that creates a group.
    type NewGroup =
        { [<Description "The group's name.">] Name : string
          [<Description "The group dispatcher's name; GroupDispatcher when absent.">] Dispatcher : string option }

    /// The arguments of an MCP tool that opens a group file.
    type OpenGroup =
        { [<Description "The path of the .nugroup file, absolute or relative to Gaia's directory.">] FilePath : string }

    /// The arguments of an MCP tool that saves a group file.
    type SaveGroup =
        { [<Description "The group's address; the selected group when absent.">] Address : string option
          [<Description "The path of the .nugroup file; the group's own file when absent.">] FilePath : string option }

    /// The arguments of an MCP tool that sets the eye.
    type SetEye =
        { [<Description "The 2d eye's center.">] Center2d : Vector2 option
          [<Description "The 3d eye's center in meters.">] Center3d : Vector3 option
          [<Description "The 3d eye's rotation.">] Rotation3d : Quaternion option }

    /// The arguments of an MCP tool that sets whether time advances.
    type SetTimeAdvancing =
        { [<Description "Whether time advances.">] Advancing : bool }

    /// The arguments of an MCP tool that steps frames.
    type StepFrames =
        { [<Description "How many frames to step.">] Frames : int
          [<Description "Properties to sample after each frame.">] Samples : Property list option }

    /// The arguments of an MCP tool that changes a mouse button.
    type MouseButtonChange =
        { [<Description "MouseLeft, MouseMiddle, MouseRight, MouseX1 or MouseX2.">] Button : MouseButton
          [<Description "Whether the button goes down or up; it's clicked when absent.">] Down : bool option }

    /// The arguments of an MCP tool that scrolls the mouse.
    type MouseScroll =
        { [<Description "How far to scroll, positive being up.">] Travel : single }

    /// The arguments of an MCP tool that changes a keyboard key.
    type KeyboardKeyChange =
        { [<Description "The key's KeyboardKey name, such as A, Space, Enter, Escape or Up.">] Key : KeyboardKey
          [<Description "Whether the key goes down or up; it's pressed and released when absent.">] Down : bool option }

    /// The arguments of an MCP tool that inputs text.
    type TextInput =
        { [<Description "The text to input.">] Text : string }

    /// The arguments of an MCP tool that reads the chat.
    type ReadChat =
        { [<Description "The cursor a previous read_chat gave, to read only what was said since.">] Cursor : int option }

    /// The arguments of an MCP tool that posts a message to the chat.
    type PostMessage =
        { [<Description "The message to post to Gaia's Chat window, where the user and Gaia's chat agent see it.">] Text : string }

    /// The arguments of an MCP tool that evaluates F# code.
    type Code =
        { [<Description "The F# code to evaluate; world, SelectedScreen, SelectedGroup and SelectedEntities are bound.">] Code : string }

/// The persistent state of the Gaia editor.
type [<SymbolicExpansion>] GaiaState =
    { ProjectDllPath : string
      ProjectEditModeOpt : string option
      ProjectFreshlyLoaded : bool
      ProjectImperativeExecution : bool
      DesiredEye2dCenter : Vector2
      DesiredEye3dCenter : Vector3
      DesiredEye3dRotation : Quaternion
      MasterSoundVolume : single
      MasterSongVolume : single
      Snaps2dSelected : bool
      Snaps2d : single * single * single
      Snaps3d : single * single * single
      CreationElevation : single
      CreationDistance : single
      OverlayMode : bool }

    /// Make a Gaia state.
    static member make
        dllPath editModeOpt freshlyLoaded imperativeExecution
        desiredEye2dCenter desiredEye3dCenter desiredEye3dRotation masterSoundVolume masterSongVolume
        snaps2dSelected snaps2d snaps3d creationElevation creationDistance overlayMode =
        { ProjectDllPath = dllPath
          ProjectEditModeOpt = editModeOpt
          ProjectFreshlyLoaded = freshlyLoaded
          ProjectImperativeExecution = imperativeExecution
          DesiredEye2dCenter = desiredEye2dCenter
          DesiredEye3dCenter = desiredEye3dCenter
          DesiredEye3dRotation = desiredEye3dRotation
          MasterSoundVolume = masterSoundVolume
          MasterSongVolume = masterSongVolume
          Snaps2dSelected = snaps2dSelected
          Snaps2d = snaps2d
          Snaps3d = snaps3d
          CreationElevation = creationElevation
          CreationDistance = creationDistance
          OverlayMode = overlayMode }

    /// The default Gaia state.
    static member val defaultState =
        GaiaState.make
            "" None false false
            v2Zero Constants.Engine.Eye3dCenterDefault quatIdentity Constants.Audio.SoundVolumeDefault Constants.Audio.SongVolumeDefault
            true Constants.Gaia.Snaps2dDefault Constants.Gaia.Snaps3dDefault 0.0f 2.0f false
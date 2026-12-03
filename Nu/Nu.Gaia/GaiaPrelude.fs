// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Collections.Generic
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
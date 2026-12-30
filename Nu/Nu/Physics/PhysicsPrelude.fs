// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open Prime

/// Identifies a body that can be found in a physics engine.
/// Note that this is an ephermeral type and not intended to be persisted.
type [<CustomEquality; CustomComparison>] BodyId =
    { BodySource : Simulant
      BodyIndex : int }

    /// Hash a BodyId.
    static member hash bid =
        bid.BodySource.SimulantAddress.GetHashCode () ^^^
        bid.BodyIndex.GetHashCode ()

    /// Equate BodyIds.
    static member equals bid bid2 =
        if  refEq bid.BodySource.SimulantAddress bid2.BodySource.SimulantAddress || // OPTIMIZATION: first check ref equality.
            bid.BodySource.SimulantAddress.HashCode = bid2.BodySource.SimulantAddress.HashCode && // OPTIMIZATION: check hash equality to bail as quickly as possible.
            String.equateManyBack bid.BodySource.SimulantAddress.Names bid2.BodySource.SimulantAddress.Names then // OPTIMIZATION: later names in an address tend to have higher variance.
            bid.BodyIndex = bid2.BodyIndex
        else false

    /// Compare BodyIds.
    static member compare bid bid2 =
        if  refEq bid.BodySource.SimulantAddress bid2.BodySource.SimulantAddress || // OPTIMIZATION: first check ref equality.
            bid.BodySource.SimulantAddress.HashCode = bid2.BodySource.SimulantAddress.HashCode && // OPTIMIZATION: check hash equality to bail as quickly as possible.
            String.equateManyBack bid.BodySource.SimulantAddress.Names bid2.BodySource.SimulantAddress.Names then // OPTIMIZATION: later names in an address tend to have higher variance.
            bid.BodyIndex.CompareTo bid2.BodyIndex
        else
            let result = String.compareMany bid.BodySource.SimulantAddress.Names bid2.BodySource.SimulantAddress.Names
            if result <> 0 then result
            else bid.BodyIndex.CompareTo bid2.BodyIndex

    interface BodyId IEquatable with
        member this.Equals that =
            BodyId.equals this that

    interface BodyId IComparable with
        member this.CompareTo that =
            BodyId.compare this that

    interface IComparable with
        member this.CompareTo that =
            match that with
            | :? BodyId as that -> BodyId.compare this that
            | _ -> -1

    override this.Equals that =
        match that with
        | :? BodyId as that -> BodyId.equals this that
        | _ -> false

    override this.GetHashCode () =
        BodyId.hash this

/// Identifies a body shape in a physics engine.
type BodyShapeIndex =
    { BodyId : BodyId
      BodyShapeIndex : int }

/// Describes body shape-specific properties.
type BodyShapeProperties =
    { BodyShapeIndex : int
      FrictionOpt : single option
      RestitutionOpt : single option
      CollisionGroupOpt : int option
      CollisionCategoriesOpt : uint64 option
      CollisionMaskOpt : uint64 option
      SensorOpt : bool option }

    /// The empty body shape properties value.
    static member val empty =
        { BodyShapeIndex = 0
          FrictionOpt = None
          RestitutionOpt = None
          CollisionGroupOpt = None
          CollisionCategoriesOpt = None
          CollisionMaskOpt = None
          SensorOpt = None }

    /// Check that the body shape properties are applicable for 3D physics.
    static member validateUtilization3d properties =
        properties.FrictionOpt.IsNone &&
        properties.RestitutionOpt.IsNone &&
        properties.CollisionCategoriesOpt.IsNone &&
        properties.CollisionMaskOpt.IsNone &&
        properties.SensorOpt.IsNone

/// Internal object that carries interstitial information between Nu and a physics engine.
type [<NoEquality; NoComparison>] BodyUserObject =
    { BodyId : BodyId
      Dispose : unit -> unit }

/// Describes the substantial nature of a body in terms of mass or density.
[<Syntax
    ("", "", "", "", "",
     Constants.PrettyPrinter.DefaultThresholdMin,
     Constants.PrettyPrinter.SimpleThresholdMax)>]
type Substance =

    /// Density is calculated from dividing constant mass by volume.
    | Mass of Mass : single

    /// Mass is calculated from multiplying constant density with volume (may be approximate).
    | Density of Density : single

/// Specifies a form of collision detection to use.
type CollisionDetection =

    /// Specifies discrete collision detection.
    /// This is the fastest form of collision detection, but fast-moving objects may tunnel through other
    /// objects without detecting a collision.
    | Discrete

    /// Specifies continuous collision detection.
    /// This form of collision detection is slower, but fast-moving objects will not tunnel through other
    /// objects without detecting a collision.
    | Continuous

/// Describes the physical profile of a complex body.
type Profile =

    /// A convex shape.
    /// This shape is defined by a body that forms a convex hull.
    /// Moderately efficient but accurate enough for many cases.
    | Convex

    /// A concave shape.
    /// This shape is defined by a body may form a concave hull.
    /// Least efficient but often more accurate.
    /// TODO: should this case be specified to require points to be formatted as groups of 3 to form triangles even for
    /// user-defined 2D and 3D engines?
    | Concave

    /// A simplified axis-aligned bounds.
    /// This shape is defined by a bounding box around a body.
    /// Most efficient but least accurate.
    | Bounds

/// The shape of a physics body box.
type BoxShape =
    { Size : Vector3
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }
    static member ofBox3 (box : Box3) =
        { Size = box.Size; TransformOpt = Some (Affine.makeTranslation box.Center); PropertiesOpt = None }

/// The shape of a physics body sphere.
type SphereShape =
    { Radius : single
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body capsule, where the radius is extrinsic to the height.
type CapsuleShape =
    { Height : single
      Radius : single
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body rounded box, where the radius is intrinsic to the box size.
type BoxRoundedShape =
    { Size : Vector3
      Radius : single
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }
      
/// The shape of a massless physics body in terms of one line segment.
/// Collision occurs at both its sides.
type EdgeShape =
    { Start : Vector3
      Stop : Vector3
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a massless physics body in terms of at least 4 points, each consecutive pair of points forming a link.
/// Collision occurs one-sided at the right hand side of each link (a counter-clockwise winding order orients the normal outwards
/// and a clockwise winding order orients the normal inwards). When closed, an additional link is implied between the last link and
/// the first. Otherwise, the first link and the last link provide no collision and are used to overlap another contour shape at its
/// second or second-to-last link.
type ContourShape =
    { Links : Vector3 array
      Closed : bool
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body defined by body-relative points.
type PointsShape =
    { Points : Vector3 array
      Profile : Profile
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body in terms of triangulated vertices that are not localized e.g. for tile sizes in a tile map.
type GeometryShape =
    { Vertices : Vector3 array
      Profile : Profile
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body in terms of a static model.
type StaticModelShape =
    { StaticModel : StaticModel AssetTag
      Profile : Profile
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body in terms of a static model surface.
type StaticModelSurfaceShape =
    { StaticModel : StaticModel AssetTag
      SurfaceIndex : int
      Profile : Profile
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body in terms of a terrain height map.
type TerrainShape =
    { Resolution : Vector2i
      Bounds : Box3
      HeightMap : HeightMap
      TransformOpt : Affine option
      PropertiesOpt : BodyShapeProperties option }

/// The shape of a physics body.
[<Syntax
    ("", "", "", "", "",
     Constants.PrettyPrinter.DefaultThresholdMin,
     Constants.PrettyPrinter.DetailedThresholdMax)>]
type BodyShape =
    | EmptyShape
    | BoxShape of BoxShape
    | SphereShape of SphereShape
    | CapsuleShape of CapsuleShape
    | BoxRoundedShape of BoxRoundedShape
    | EdgeShape of EdgeShape
    | ContourShape of ContourShape
    | PointsShape of PointsShape
    | GeometryShape of GeometryShape
    | StaticModelShape of StaticModelShape
    | StaticModelSurfaceShape of StaticModelSurfaceShape
    | TerrainShape of TerrainShape
    | BodyShapes of BodyShape list

    /// Get the shape's transform where it exists.
    member this.TransformOpt =
        match this with
        | EmptyShape -> None
        | BoxShape box -> box.TransformOpt
        | SphereShape sphere -> sphere.TransformOpt
        | CapsuleShape capsule -> capsule.TransformOpt
        | BoxRoundedShape boxRounded -> boxRounded.TransformOpt
        | EdgeShape edge -> edge.TransformOpt
        | ContourShape contour -> contour.TransformOpt
        | PointsShape points -> points.TransformOpt
        | GeometryShape geometry -> geometry.TransformOpt
        | StaticModelShape staticModel -> staticModel.TransformOpt
        | StaticModelSurfaceShape staticModelSurface -> staticModelSurface.TransformOpt
        | TerrainShape terrain -> terrain.TransformOpt
        | BodyShapes _ -> None

    /// Get the shape's properties where they exist.
    member this.PropertiesOpt =
        match this with
        | EmptyShape -> None
        | BoxShape box -> box.PropertiesOpt
        | SphereShape sphere -> sphere.PropertiesOpt
        | CapsuleShape capsule -> capsule.PropertiesOpt
        | BoxRoundedShape boxRounded -> boxRounded.PropertiesOpt
        | EdgeShape edge -> edge.PropertiesOpt
        | ContourShape contour -> contour.PropertiesOpt
        | PointsShape points -> points.PropertiesOpt
        | GeometryShape geometry -> geometry.PropertiesOpt
        | StaticModelShape staticModel -> staticModel.PropertiesOpt
        | StaticModelSurfaceShape staticModelSurface -> staticModelSurface.PropertiesOpt
        | TerrainShape terrain -> terrain.PropertiesOpt
        | BodyShapes _ -> None

    /// Whether a shape is considered a 'primitive', such as one that is entirely localized via
    /// Physics.localizePrimitiveBodyShape.
    member this.IsPrimitive =
        match this with
        | EmptyShape
        | BoxShape _
        | SphereShape _
        | CapsuleShape _
        | BoxRoundedShape _
        | EdgeShape _
        | ContourShape _
        | PointsShape _ -> true
        | GeometryShape _
        | StaticModelShape _
        | StaticModelSurfaceShape _
        | TerrainShape _ -> false
        | BodyShapes bodyShapes -> List.forall (fun (bodyShape : BodyShape) -> bodyShape.IsPrimitive) bodyShapes

    /// Check that a shape or any of its child shapes are sensors.
    member this.HasSensors =
        let isSensor =
            match this.PropertiesOpt with
            | Some properties ->
                match properties.SensorOpt with
                | Some sensor -> sensor
                | None -> false
            | None -> false
        if not isSensor then
            match this with
            | BodyShapes bodyShapes -> List.exists (fun (bodyShape : BodyShape) -> bodyShape.HasSensors) bodyShapes
            | _ -> false
        else true

/// Describes a physics body intersection, such as found from a ray cast.
type [<Struct>] BodyIntersection =
    { BodyShapeIntersected : BodyShapeIndex
      Progress : single
      Position : Vector3
      Normal : Vector3 }

    /// Make a ray intersesction value.
    static member make bodyShapeIntersected progress position normal =
        { BodyShapeIntersected = bodyShapeIntersected
          Progress = progress
          Position = position
          Normal = normal }

/// Describes where a vehicle's wheel touches the ground, in world space.
type [<Struct>] BodyWheelContact =
    { ContactBodyIdOpt : BodyId option
      ContactPosition : Vector3
      ContactNormal : Vector3
      ContactPointVelocity : Vector3 }

/// Describes the state of a vehicle's wheel.
type [<Struct>] BodyWheelState =
    { WheelRotationAngle : single
      WheelAngularVelocity : single
      WheelSteerAngle : single
      WheelSuspensionLength : single
      WheelLongitudinalSlip : single // the slip ratio along the wheel's direction of travel, as for wheel spin or lock
      WheelLateralSlip : single // the slip angle across the wheel's direction of travel in radians, as for skidding
      WheelContactOpt : BodyWheelContact option }

/// Describes the state of a vehicle as a whole, such as of its drivetrain.
type [<Struct>] BodyVehicleState =
    { VehicleWheelCount : int
      VehicleWheelSpeedAtClutch : single
      VehicleEngineRpm : single
      VehicleGear : int
      VehicleGearRatio : single
      VehicleGearSwitching : bool
      VehicleClutchFriction : single }

/// The type of a physics body.
[<Syntax
    ("", "", "", "", "",
     Constants.PrettyPrinter.DefaultThresholdMin,
     Constants.PrettyPrinter.SimpleThresholdMax)>]
type BodyType =

    /// Immovable body that does not respond to forces or collisions.
    | Static

    /// Movable body that does not respond to forces or collisions, but can be moved kinematically by the user.
    | Kinematic

    /// Movable character body that does not respond to forces or collisions, but can be moved kinematically by the
    /// user. Character bodies can follow special physics rules that give them additional capabilities, such as walking
    /// up stairs and slopes.
    | KinematicCharacter

    /// Movable body that responds to forces and collisions.
    | Dynamic

    /// Movable character body that responds to forces and collisions. Character bodies can follow special physics
    /// rules that give them additional capabilities, such as walking up stairs and slopes.
    | DynamicCharacter

    /// Movable vehicle body that responds to forces and collisions and can be driven by vehicle-specific constraints.
    | Vehicle

    /// Check that this body type is some sort of character.
    member this.IsCharacter =
        match this with
        | Static | Kinematic | Dynamic | Vehicle -> false
        | KinematicCharacter | DynamicCharacter -> true

/// The way in which an entity's motion is driven, either by the physics system or manually.
type MotionType =

    /// If a body transform message comes in from physics subsystem, the associated entity's transform will be set by
    /// the game engine. If an entity's transform is set by the user, the associated body's transform message will be
    /// sent to physics engine.
    | PhysicsMotion

    /// If a body transform message comes in from physics subsystem, the associated entity's transform will not be
    /// set by the game engine; instead an event will be published that can be handled manually. If an entity's
    /// set by the game engine; instead an event will be published that can be handled manually. If an entity's
    /// transform is set by the user, nothing will be sent to the physics engine.
    | ManualMotion

/// Identifies a joint in a physics engine.
type BodyJointId =
    { BodyJointSource : Simulant
      BodyJointIndex : int }

/// Identifies a fluid particle emitter.
type FluidEmitterId =
    { FluidEmitterSource : Simulant }

/// Describes what shape to cast from the bottom of the character shape to the ground for step detection. Circle
/// diameter scalar and segment width scalar are multiplied with character width (diameter for capsules). Note that a
/// scalar of 1 or higher may collide with vertical walls that the character only touches.
type PogoShapeCast =
    | PointPogoShapeCast
    | CirclePogoShapeCast of DiameterScalar : single
    | SegmentPogoShapeCast of WidthScalar : single

/// The properties specific to the modeling a character body with continuous ground contact using a spring-damper
/// system, more commonly used in organic or dynamic environments, with a more natural feeling on uneven surfaces.
/// RestLengthScalar is a multiplier of capsule cylinder height.
type [<SymbolicExpansion>] PogoSpringCharacterProperties =
    { PogoShapeCast : PogoShapeCast
      PogoRestLengthScalar : single
      PogoFrequency : single
      PogoDampingRatio : single
      AdditionalCollisionMask : uint64 }

    /// The default character properties.
    static member val defaultProperties =
        { PogoShapeCast = SegmentPogoShapeCast 0.9f
          PogoRestLengthScalar = 0.3f
          PogoFrequency = 5.0f
          PogoDampingRatio = 0.8f
          AdditionalCollisionMask = 0UL }

/// The properties specific to the modeling a character body with discrete stair-stepping and slope physics, more
/// commonly used in man-made, structured or grid-like environments with explicit stairs and slopes.
/// PushForceMax is the most force in newtons with which the character pushes the dynamic bodies it walks into.
/// Pushable is whether the character is moved by other characters that walk into it rather than holding its ground.
type [<SymbolicExpansion>] StairSteppingCharacterProperties =
    { CollisionPadding : single
      CollisionTolerance : single
      PushForceMax : single
      Pushable : bool
      SlopeMax : single
      StairStepUp : Vector3
      StairStepDownStickToFloor : Vector3
      StairStepDownExtra : Vector3
      StairStepForwardTest : single
      StairStepForwardMin : single
      StairCosAngleForwardContact : single }

    /// The default character properties.
    static member val defaultProperties =
        { CollisionPadding = 0.02f
          CollisionTolerance = 0.001f
          PushForceMax = 100.0f
          Pushable = false
          SlopeMax = degToRadF 45.0f
          StairStepUp = v3 0.0f 0.25f 0.0f
          StairStepDownStickToFloor = v3 0.0f -0.25f 0.0f
          StairStepDownExtra = v3Zero
          StairStepForwardTest = 0.15f
          StairStepForwardMin = 0.02f
          StairCosAngleForwardContact = cos (degToRadF 75.0f) }

/// The properties specific to the utilization of the character body types.
type CharacterProperties =
    | PogoSpringCharacterProperties of PogoSpringCharacterProperties
    | StairSteppingCharacterProperties of StairSteppingCharacterProperties

/// The spring of a vehicle wheel's suspension.
type VehicleSuspensionSpring =
    | FrequencyAndDampingSpring of Frequency : single * Damping : single
    | StiffnessAndDampingSpring of Stiffness : single * Damping : single

/// The properties of a wheel of a wheeled vehicle. Friction curves map slip (longitudinal slip ratio or lateral slip
/// angle in degrees) to a friction multiplier.
type [<SymbolicExpansion>] VehicleWheelProperties =
    { WheelPosition : Vector3
      WheelSuspensionForcePointOpt : Vector3 option
      WheelSuspensionDirection : Vector3
      WheelSteeringAxis : Vector3
      WheelUp : Vector3
      WheelForward : Vector3
      WheelSuspensionMinLength : single
      WheelSuspensionMaxLength : single
      WheelSuspensionPreloadLength : single
      WheelSuspensionSpring : VehicleSuspensionSpring
      WheelRadius : single
      WheelWidth : single
      WheelInertia : single
      WheelMaxSteerAngle : single
      WheelLongitudinalFriction : Vector2 array
      WheelLateralFriction : Vector2 array
      WheelMaxBrakeTorque : single
      WheelMaxHandBrakeTorque : single }

    /// The default wheel properties at the given position.
    static member make position =
        { WheelPosition = position
          WheelSuspensionForcePointOpt = None
          WheelSuspensionDirection = v3Down
          WheelSteeringAxis = v3Up
          WheelUp = v3Up
          WheelForward = v3Forward
          WheelSuspensionMinLength = 0.3f
          WheelSuspensionMaxLength = 0.5f
          WheelSuspensionPreloadLength = 0.0f
          WheelSuspensionSpring = FrequencyAndDampingSpring (1.5f, 0.5f)
          WheelRadius = 0.3f
          WheelWidth = 0.1f
          WheelInertia = 0.9f
          WheelMaxSteerAngle = degToRadF 70.0f
          WheelLongitudinalFriction = [|v2 0.0f 0.0f; v2 0.06f 1.2f; v2 0.2f 1.0f|]
          WheelLateralFriction = [|v2 0.0f 0.0f; v2 3.0f 1.2f; v2 20.0f 1.0f|]
          WheelMaxBrakeTorque = 1500.0f
          WheelMaxHandBrakeTorque = 4000.0f }

/// The properties of a wheeled vehicle's engine. The normalized torque curve maps normalized RPM (0 at min RPM, 1 at
/// max RPM) to a multiplier of max torque.
type [<SymbolicExpansion>] VehicleEngineProperties =
    { EngineMaxTorque : single
      EngineMinRpm : single
      EngineMaxRpm : single
      EngineNormalizedTorque : Vector2 array
      EngineInertia : single
      EngineAngularDamping : single }

    /// The default engine properties.
    static member val defaultProperties =
        { EngineMaxTorque = 500.0f
          EngineMinRpm = 1000.0f
          EngineMaxRpm = 6000.0f
          EngineNormalizedTorque = [|v2 0.0f 0.8f; v2 0.66f 1.0f; v2 1.0f 0.8f|]
          EngineInertia = 0.5f
          EngineAngularDamping = 0.2f }

/// The shifting mode of a wheeled vehicle's transmission.
type VehicleTransmissionMode =
    | AutomaticTransmission
    | ManualTransmission

/// The properties of a wheeled vehicle's transmission.
type [<SymbolicExpansion>] VehicleTransmissionProperties =
    { TransmissionMode : VehicleTransmissionMode
      TransmissionGearRatios : single array
      TransmissionReverseGearRatios : single array
      TransmissionSwitchTime : single
      TransmissionClutchReleaseTime : single
      TransmissionSwitchLatency : single
      TransmissionShiftUpRpm : single
      TransmissionShiftDownRpm : single
      TransmissionClutchStrength : single }

    /// The default transmission properties.
    static member val defaultProperties =
        { TransmissionMode = AutomaticTransmission
          TransmissionGearRatios = [|2.66f; 1.78f; 1.3f; 1.0f; 0.74f|]
          TransmissionReverseGearRatios = [|-2.9f|]
          TransmissionSwitchTime = 0.5f
          TransmissionClutchReleaseTime = 0.3f
          TransmissionSwitchLatency = 0.5f
          TransmissionShiftUpRpm = 4000.0f
          TransmissionShiftDownRpm = 2000.0f
          TransmissionClutchStrength = 10.0f }

/// The properties of a wheeled vehicle's differential, which distributes engine torque between two wheels. A wheel
/// index of -1 means no wheel.
type [<SymbolicExpansion>] VehicleDifferentialProperties =
    { DifferentialLeftWheel : int
      DifferentialRightWheel : int
      DifferentialRatio : single
      DifferentialLeftRightSplit : single
      DifferentialLimitedSlipRatio : single
      DifferentialEngineTorqueRatio : single }

    /// The default differential properties for the given wheels.
    static member make leftWheel rightWheel =
        { DifferentialLeftWheel = leftWheel
          DifferentialRightWheel = rightWheel
          DifferentialRatio = 3.42f
          DifferentialLeftRightSplit = 0.5f
          DifferentialLimitedSlipRatio = 1.4f
          DifferentialEngineTorqueRatio = 1.0f }

/// The properties of an anti-roll bar connecting two wheels of a wheeled vehicle.
type [<SymbolicExpansion>] VehicleAntiRollBarProperties =
    { AntiRollBarLeftWheel : int
      AntiRollBarRightWheel : int
      AntiRollBarStiffness : single }

/// How a vehicle's wheels detect the ground. Slope angles are in radians.
type VehicleCollisionTesterType =
    | CastCylinderCollisionTester of ConvexRadiusFraction : single
    | CastSphereCollisionTester of Radius : single * MaxSlopeAngle : single
    | RayCollisionTester of MaxSlopeAngle : single

/// The properties of a wheeled vehicle.
type [<SymbolicExpansion>] WheeledVehicleProperties =
    { VehicleUp : Vector3
      VehicleForward : Vector3
      VehicleMaxPitchRollAngle : single
      VehicleWheels : VehicleWheelProperties array
      VehicleAntiRollBars : VehicleAntiRollBarProperties array
      VehicleEngine : VehicleEngineProperties
      VehicleTransmission : VehicleTransmissionProperties
      VehicleDifferentials : VehicleDifferentialProperties array
      VehicleDifferentialLimitedSlipRatio : single
      VehicleCenterOfMassOffset : Vector3
      VehicleCollisionTester : VehicleCollisionTesterType }

    /// The default wheeled vehicle properties, describing a four-wheeled car with front-wheel steering, rear-wheel
    /// braking, hand brakes on all wheels and a front differential.
    static member val defaultProperties =
        let makeWheel front position =
            let wheel = VehicleWheelProperties.make position
            if front
            then { wheel with WheelMaxBrakeTorque = 0.0f; WheelMaxHandBrakeTorque = 4000.0f }
            else { wheel with WheelMaxBrakeTorque = 4000.0f; WheelMaxHandBrakeTorque = 4000.0f; WheelMaxSteerAngle = 0.0f }
        { VehicleUp = v3Up
          VehicleForward = v3Forward
          VehicleMaxPitchRollAngle = MathF.PI
          VehicleWheels =
            [|makeWheel true (v3 -0.8f -0.3f -3.0f) // front left
              makeWheel true (v3 0.8f -0.3f -3.0f) // front right
              makeWheel false (v3 -0.8f -0.3f 1.5f) // back left
              makeWheel false (v3 0.8f -0.3f 1.5f)|] // back right
          VehicleAntiRollBars = [||]
          VehicleEngine = VehicleEngineProperties.defaultProperties
          VehicleTransmission = VehicleTransmissionProperties.defaultProperties
          VehicleDifferentials = [|VehicleDifferentialProperties.make 0 1|]
          VehicleDifferentialLimitedSlipRatio = 1.4f
          VehicleCenterOfMassOffset = v3 0.0f -1.25f 0.0f
          VehicleCollisionTester = CastCylinderCollisionTester 1.0f }

/// The properties needed to describe the vehicle aspects of a body.
type VehicleProperties =
    | VehiclePropertiesAbsent
    | VehiclePropertiesBox2d
    | VehiclePropertiesJolt of WheeledVehicleProperties
    
/// Describes the gravitational property of a body.
type Gravity =
    | GravityWorld
    | GravityOverride of Vector3
    | GravityScale of single
    | GravityIgnore

    /// Compute local gravity based on the given world gravity.
    static member localize gravityWorld gravity =
        match gravity with
        | GravityWorld -> gravityWorld
        | GravityOverride gravity -> gravity
        | GravityScale scale -> gravityWorld * scale
        | GravityIgnore -> v3Zero

/// The properties needed to describe the physical part of a body.
type BodyProperties =
    { Enabled : bool
      Center : Vector3
      Rotation : Quaternion
      Scale : Vector3
      BodyType : BodyType
      BodyShape : BodyShape
      SleepingAllowed : bool
      Friction : single
      Restitution : single
      LinearVelocity : Vector3
      LinearDamping : single
      AngularVelocity : Vector3
      AngularDamping : single
      AngularFactor : Vector3
      KinematicPushLimitOpt : single option
      Substance : Substance
      Gravity : Gravity
      CharacterProperties : CharacterProperties
      VehicleProperties : VehicleProperties
      CollisionDetection : CollisionDetection
      CollisionGroup : int
      CollisionCategories : uint64
      CollisionMask : uint64
      Sensor : bool
      BodyIndex : int }

    /// Determine if a body or its shapes are sensors.
    member this.HasSensors =
        this.Sensor ||
        this.BodyShape.HasSensors

/// Allows users to create their own two-body Aether physics joints.
type AetherBodyJoint =
    { CreateBodyJoint : (single -> single) -> (Vector3 -> nkast.Aether.Physics2D.Common.Vector2) -> nkast.Aether.Physics2D.Dynamics.Body -> nkast.Aether.Physics2D.Dynamics.Body -> nkast.Aether.Physics2D.Dynamics.Joints.Joint }

/// Allows users to create their own two-body Box2dNet physics joints.
type Box2dNetBodyJoint =
    { CreateBodyJoint : Box2D.NET.B2BodyId -> Box2D.NET.B2BodyId -> Box2D.NET.B2WorldId -> Box2D.NET.B2JointId }

/// Allows users to create their own two-body Jolt physics joints.
type JoltBodyJoint =
    { CreateBodyJoint : JoltPhysicsSharp.Body -> JoltPhysicsSharp.Body -> JoltPhysicsSharp.TwoBodyConstraint }

/// A joint on physics bodies.
/// Because physics joints don't generalize well across 2D and 3D - or even across different 3D physics engines, we're
/// currently only providing joint creation via the user-defined cases.
[<Syntax
    ("", "", "", "", "",
     Constants.PrettyPrinter.DefaultThresholdMin,
     Constants.PrettyPrinter.DetailedThresholdMax)>]
type BodyJoint =

    /// The empty joint.
    | EmptyJoint

    /// In Aether, all 2D joints must be between two bodies. Even for attaching a body to a fixed world position,
    /// the target position must be represented by a body but it can be without shapes. Therefore, one-body 2D joints do not exist.
    | AetherBodyJoint of AetherBodyJoint

    /// In Box2D.NET, all 2D joints must be between two bodies. Even for attaching a body to a fixed world position,
    /// the target position must be represented by a body but it can be without shapes. Therefore, one-body 2D joints do not exist.
    | Box2dNetBodyJoint of Box2dNetBodyJoint

    /// According to https://jrouwe.github.io/JoltPhysics/class_constraint.html, Jolt Physics constraints are either vehicle or two-body.
    /// Vehicle constraints are not represented as body joints in Nu. Therefore, one-body 3D joints also do not exist.
    | JoltBodyJoint of JoltBodyJoint

/// Describes the universal properties of a body joint.
type BodyJointProperties =
    { BodyJoint : BodyJoint
      BodyJointTarget : BodyId
      BodyJointTarget2 : BodyId
      BodyJointEnabled : bool
      BreakingPointOpt : single option
      Broken : bool
      CollideConnected : bool
      BodyJointIndex : int }

/// Describes a particle used in a fluid simulation.
type [<Struct>] FluidParticle =
    { FluidParticlePosition : Vector3
      FluidParticleVelocity : Vector3
      FluidParticleConfig : string }

/// Configuration for a fluid particle in a particle-based fluid simulation.
/// See sfml-box2d-fluid: Game.cpp, Game::InitFluid
/// TODO: rename this and member vals from XxxConfig to XxxProperties?
/// NOTE: sfml-box2d-fluid is under rewrite, it is not recommended to tune for these parameters as a future update would change things up.
/// NOTE: The fluid interaction solver operates in virtual-pixel space (matching upstream behavior),
/// then impulses are converted back to Box2D meter space at application time.
type [<SymbolicExpansion>] FluidParticleConfig =

    { /// Virtual pixels; converted to Box2D meters on shape creation.
      Radius : single

      /// Physical Box2D 2D density, mass/area (kg/m^2) in meter-space simulation.
      Density : single

      /// Unitless material coefficient.
      Friction : single

      /// Unitless material coefficient.
      Restitution : single

      /// Box2D damping scalar, unitless.
      LinearDamping : single

      /// Unitless interaction radius scalar; range ~= Radius * Impact.
      Impact : single

      /// Heuristic solver-space magnitude; not strict SI force (N = kg*m/s^2).
      ForceMultiplier : single

      /// Heuristic solver-space surface-tension magnitude.
      ForceSurface : single

      /// Heuristic solver-space adhesion magnitude; currently unused.
      ForceAdhesion : single

      /// Heuristic shear/friction magnitude in solver space.
      ShearViscosity : single

      /// Heuristic viscosity magnitude in solver space.
      Viscosity : single

      /// Unitless multiplier for separating-particle viscosity behavior.
      ViscosityLeave : single

      /// Per-axis clamp magnitude in solver space.
      GetForceMax : single

      /// Max kernel force contribution in solver space.
      ForceMax : single

      /// Pseudo-density clamp minimum in heuristic fluid solver (not strict SI density).
      DensityMin : single

      /// Pseudo-density clamp maximum in heuristic fluid solver (not strict SI density).
      DensityMax : single

      /// Unitless damping coefficient on repulsion-derived term.
      ForceDamping : single

      /// Applies cross-fluid surface interaction when true.
      SurfaceWithOther : bool

      /// Box2D collision category bitfield.
      CollisionCategories : uint64

      /// Box2D collision mask bitfield.
      CollisionMask : uint64

      /// World/override/scale/ignore gravity mode.
      Gravity : Gravity }

    /// The default fluid particle configuration.
    static member val defaultConfig =
        { Radius = 4.0f
          Density = 2.5f
          Friction = 0.0f
          Restitution = 0.01f
          LinearDamping = 0.0f
          Impact = 5.0f
          ForceMultiplier = 45000.f
          ForceSurface = 50.f
          ForceAdhesion = 0.f
          ShearViscosity = 15.0f
          Viscosity = 0.0f
          ViscosityLeave = 0.0f
          GetForceMax = 1000.0f
          ForceMax = 187500.0f
          DensityMin = 0.25f
          DensityMax = 3.0f
          ForceDamping = 0.0025f
          SurfaceWithOther = true
          CollisionCategories = Box2D.NET.B2Constants.B2_DEFAULT_CATEGORY_BITS
          CollisionMask = Box2D.NET.B2Constants.B2_DEFAULT_MASK_BITS
          Gravity = GravityWorld }

    /// The fluid particle configuration for water.
    static member val waterConfig =
        FluidParticleConfig.defaultConfig

    /// The fluid particle configuration for sand.
    static member val sandConfig =
        { FluidParticleConfig.waterConfig with
            // see sfml-box2d-fluid: Game.cpp, Game::LoadResources
            Density = 5.5f
            Friction = 0.75f
            Restitution = 0.025f
            // see sfml-box2d-fluid: Game.cpp, Game::InitFluid
            ForceMultiplier = 50000.0f
            ForceSurface = 50.0f
            Viscosity = 60.0f
            ViscosityLeave = 0.5f
            ShearViscosity = 200.0f }

    /// The fluid particle configuration for smoke.
    static member val smokeConfig =
        { FluidParticleConfig.waterConfig with
            // see sfml-box2d-fluid: Game.cpp, Game::LoadResources
            Density = 0.5f
            Friction = 0.05f
            Restitution = 0.025f
            Gravity = GravityScale -0.25f
            // see sfml-box2d-fluid: Game.cpp, Game::InitFluid for Gas
            ForceMultiplier = 10000.f
            ForceSurface = 10.0f
            Viscosity = 20.0f
            DensityMin = 1.0f
            DensityMax = 1.0f
            GetForceMax = 43750.0f }

    /// The fluid particle configuration for oil.
    static member val oilConfig =
        { FluidParticleConfig.waterConfig with
            // see sfml-box2d-fluid: Game.cpp, Game::LoadResources
            Density = 1.5f
            Friction = 0.0f
            // see sfml-box2d-fluid: Game.cpp, Game::InitFluid
            ForceSurface = 1000.0f
            DensityMax = 1.5f
            SurfaceWithOther = false }

/// Describes a particle-based 2d fluid emitter for Box2D.NET.
type Box2dNetFluidEmitterDescriptor =
    { Enabled : bool
      MessagesEnabled : bool
      ParticlesMax : int
      CellSize : single
      Configs : Map<string, FluidParticleConfig>
      Gravity : Gravity
      SimulationBounds : Box2 }

    static member val defaultDescriptor =
        { Enabled = true
          MessagesEnabled = true
          ParticlesMax = 20000
          CellSize = 10.0f
          Configs =
            Map.ofList
                [("Water", FluidParticleConfig.waterConfig)
                 ("Sand", FluidParticleConfig.sandConfig)
                 ("Smoke", FluidParticleConfig.smokeConfig)
                 ("Oil", FluidParticleConfig.oilConfig)]
          Gravity = GravityWorld
          SimulationBounds = Box2 (-100.f, -100.f, 100.f, 100.f) }

/// Describes a particle-based fluid emitter.
type FluidEmitterDescriptor =
    | AetherFluidEmitterDescriptor
    | Box2dNetFluidEmitterDescriptor of Box2dNetFluidEmitterDescriptor
    | JoltFluidEmitterDescriptor

/// Miscellaneous physics operations.
[<RequireQualifiedAccess>]
module Physics =

    /// Convert a category mask to a value that represents collision categories.
    /// Examples -
    ///     * = MaxValue
    ///     0 = 0
    ///     1 = 1
    ///     10 = 2
    ///     2 = ERROR - input must be either * or a binary number!
    let categorizeCollisionMask categoryMask =
        match categoryMask with
        | Constants.Physics.CollisionWildcard -> UInt64.MaxValue
        | _ -> Convert.ToUInt64 (categoryMask, 2)

    /// Get the mirror of a scale, which is -1 along each axis that the scale mirrors and 1 along the others.
    let getMirror (scale : Vector3) =
        v3 (MathF.CopySign (1.0f, scale.X)) (MathF.CopySign (1.0f, scale.Y)) (MathF.CopySign (1.0f, scale.Z))

    /// Mirror a rotation by the given mirror.
    /// The handedness of the mirror is applied to the rotation's vector part, but not its scalar part.
    let mirrorRotation (mirror : Vector3) (rotation : Quaternion) =
        let handedness = mirror.X * mirror.Y * mirror.Z
        Quaternion
            (rotation.X * mirror.X * handedness,
             rotation.Y * mirror.Y * handedness,
             rotation.Z * mirror.Z * handedness,
             rotation.W)

    /// Combine the transform of a shape with one applied after it. When that skews the shape, which most shapes can't
    /// represent, the shape is placed where it belongs but scaled along its own axes instead.
    let combineShapeTransforms (transform : Affine) (transform2 : Affine) =
        if not transform.Rotation.IsIdentity && transform2.Scale <> v3One then
            let matrix = Affine.combineAsMatrix transform transform2
            let mutable (scale, rotation, translation) = (v3One, quatIdentity, v3Zero)
            if Matrix4x4.Decompose (matrix, &scale, &rotation, &translation)
            then Affine.make translation rotation scale
            else
                Log.warnOnce "Physics shape skewed by its scale. Approximating it without the skew."
                let mirror = getMirror transform2.Scale
                Affine.combine { transform with Rotation = mirrorRotation mirror transform.Rotation } transform2
        else Affine.combine transform transform2

    /// Localize a body shape's transform to a specific size, mirroring its rotation when the size is mirrored.
    let private localizeTransform (size : Vector3) (transformOpt : Affine option) =
        match transformOpt with
        | Some transform -> Some { transform with Translation = transform.Translation * size; Rotation = mirrorRotation (getMirror size) transform.Rotation }
        | None -> None

    /// Localize a primitive body shape to a specific size, typically used in tile maps.
    /// Non-primitive shapes are unaffected as they should be scaled independently.
    /// NOTE: size applies along a shape's own axes so a rotated shape never skews. A negative size mirrors a shape.
    let rec localizePrimitiveBodyShape (size : Vector3) bodyShape =
        match bodyShape with
        | EmptyShape -> EmptyShape
        | BoxShape boxShape -> BoxShape { boxShape with Size = Vector3.Multiply (size.Absolute, boxShape.Size); TransformOpt = localizeTransform size boxShape.TransformOpt }
        | SphereShape sphereShape -> SphereShape { sphereShape with Radius = abs size.X * sphereShape.Radius; TransformOpt = localizeTransform size sphereShape.TransformOpt }
        | CapsuleShape capsuleShape -> CapsuleShape { capsuleShape with Height = abs size.Y * capsuleShape.Height; Radius = abs size.Y * capsuleShape.Radius; TransformOpt = localizeTransform size capsuleShape.TransformOpt }
        | BoxRoundedShape boxRoundedShape -> BoxRoundedShape { boxRoundedShape with Size = Vector3.Multiply (size.Absolute, boxRoundedShape.Size); Radius = abs size.X * boxRoundedShape.Radius; TransformOpt = localizeTransform size boxRoundedShape.TransformOpt }
        | EdgeShape edgeShape -> EdgeShape { edgeShape with Start = edgeShape.Start * size; Stop = edgeShape.Stop * size; TransformOpt = localizeTransform size edgeShape.TransformOpt }
        | ContourShape contourShape ->
            // links collide only on their right-hand side, so reverse them when mirroring swaps their sides
            let links = Array.map (fun vertex -> size * vertex) contourShape.Links
            let links = if size.X * size.Y < 0.0f then Array.rev links else links
            ContourShape { contourShape with Links = links; TransformOpt = localizeTransform size contourShape.TransformOpt }
        | PointsShape pointsShape -> PointsShape { pointsShape with Points = Array.map (fun vertex -> size * vertex) pointsShape.Points; TransformOpt = localizeTransform size pointsShape.TransformOpt }
        | GeometryShape _ as geometryShape -> geometryShape
        (* NOTE: localization does not apply to 3D bodies. *)
        | StaticModelShape _ as staticModelShape -> staticModelShape
        | StaticModelSurfaceShape _ as staticModelSurfaceShape -> staticModelSurfaceShape
        | TerrainShape _ as terrainShape -> terrainShape
        | BodyShapes bodyShapes -> BodyShapes (List.map (localizePrimitiveBodyShape size) bodyShapes)
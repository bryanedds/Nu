// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open Prime

/// A message to the physics system to create a body.
type CreateBodyMessage =
    { BodyId : BodyId
      BodyProperties : BodyProperties }

/// A message to the physics system to create multiple bodies.
type CreateBodiesMessage =
    { BodySource : Simulant
      BodiesProperties : BodyProperties list }

/// A message to the physics system to destroy a body.
type DestroyBodyMessage =
    { BodyId : BodyId }

/// A message to the physics system to destroy multiple bodies.
type DestroyBodiesMessage =
    { BodyIds : BodyId list }

/// A message to the physics system to create a joint.
type CreateBodyJointMessage =
    { BodyJointSource : Simulant
      BodyJointProperties : BodyJointProperties }

/// A message to the physics system to destroy a joint.
type DestroyBodyJointMessage =
    { BodyJointId : BodyJointId
      BodyJointTarget : BodyId
      BodyJointTarget2 : BodyId }

/// A message to the physics system describing fluid emitter creation.
type CreateFluidEmitterMessage =
    { FluidEmitterId : FluidEmitterId
      FluidParticles : FluidParticle SArray
      FluidEmitterDescriptor : FluidEmitterDescriptor }

/// A message to the physics system describing fluid emitter destruction.
type DestroyFluidEmitterMessage =
    { FluidEmitterId : FluidEmitterId }

/// A message to the physics system to destroy a body.
type SetBodyEnabledMessage =
    { BodyId : BodyId
      BodyEnabled : bool }

/// A message to the physics system to set body center.
type SetBodyCenterMessage =
    { BodyId : BodyId
      Center : Vector3 }

/// A message to the physics system to set the rotation of a body.
type SetBodyRotationMessage =
    { BodyId : BodyId
      Rotation : Quaternion }

/// A message to the physics system to set the linear velocity of a body.
type SetBodyLinearVelocityMessage =
    { BodyId : BodyId
      LinearVelocity : Vector3 }

/// A message to the physics system to set the linear damping of a body.
type SetBodyLinearDampingMessage =
    { BodyId : BodyId
      LinearDamping : single }

/// A message to the physics system to set the angular velocity of a body.
type SetBodyAngularVelocityMessage =
    { BodyId : BodyId
      AngularVelocity : Vector3 }

/// A message to the physics system to set the angular damping of a body.
type SetBodyAngularDampingMessage =
    { BodyId : BodyId
      AngularDamping : single }

/// A message to the physics system to move a kinematic body to a center and rotation over the next step, giving it the
/// velocity to arrive there so that it carries and pushes what it touches.
type MoveBodyMessage =
    { BodyId : BodyId
      Center : Vector3
      Rotation : Quaternion }

/// A message to the physics system to set the forward input of a vehicle body.
type SetBodyVehicleForwardInputMessage =
    { BodyId : BodyId
      ForwardInput : single }

/// A message to the physics system to set the right input of a vehicle body.
type SetBodyVehicleRightInputMessage =
    { BodyId : BodyId
      RightInput : single }

/// A message to the physics system to set the brake input of a vehicle body.
type SetBodyVehicleBrakeInputMessage =
    { BodyId : BodyId
      BrakeInput : single }

/// A message to the physics system to set the brake input of a vehicle body.
type SetBodyVehicleHandBrakeInputMessage =
    { BodyId : BodyId
      HandBrakeInput : single }

/// A message to the physics system to set the friction curves of a wheel of a vehicle body.
type SetBodyWheelFrictionMessage =
    { BodyId : BodyId
      WheelIndex : int
      LongitudinalFriction : Vector2 array
      LateralFriction : Vector2 array }

/// A message to the physics system to set motor enabled state of a body joint.
type SetBodyJointMotorEnabledMessage =
    { BodyJointId : BodyJointId
      MotorEnabled : bool }

/// A message to the physics system to set motor speed of a body joint.
type SetBodyJointMotorSpeedMessage =
    { BodyJointId : BodyJointId
      MotorSpeed : single }

/// A message to the physics system to set the distance that a distance joint keeps its bodies apart.
type SetBodyJointDistanceMessage =
    { BodyJointId : BodyJointId
      Distance : single }

/// A message to the physics system to set spring enabled state of a body joint.
type SetBodyJointSpringEnabledMessage =
    { BodyJointId : BodyJointId
      SpringEnabled : bool }

/// A message to the physics system to set target angle of a body joint.
type SetBodyJointTargetAngleMessage =
    { BodyJointId : BodyJointId
      TargetAngle : single }

/// A message to the physics system to apply a linear impulse to a body.
type ApplyBodyLinearImpulseMessage =
    { BodyId : BodyId
      LinearImpulse : Vector3
      OriginWorldOpt : Vector3 option }

/// A message to the physics system to apply an angular impulse to a body.
type ApplyBodyAngularImpulseMessage =
    { BodyId : BodyId
      AngularImpulse : Vector3 }

/// A message to the physics system to apply a force to a body.
type ApplyBodyForceMessage =
    { BodyId : BodyId
      Force : Vector3
      OriginWorldOpt : Vector3 option }

/// A message to the physics system to apply torque to a body.
type ApplyBodyTorqueMessage =
    { BodyId : BodyId
      Torque : Vector3 }

/// A message to the physics system to apply an explosion to the physics bodies. When impulse is negative, this causes
/// an implosion.
type ApplyExplosionMessage =
    { Center : Vector3
      Radius : single
      Falloff : single
      Impulse : single
      CollisionMask : uint64 }

/// A message to the physics system to apply a jump motion to a body (KinematicCharacter only).
type JumpBodyMessage =
    { BodyId : BodyId
      CanJumpInAir : bool
      JumpSpeed : single }

/// A message from the physics system describing body penetration (begin touching) that took place.
/// Note that the normal points from source to target.
/// One instance of this message represents one direction of penetration; thus, two instances are generated per penetration event.
type BodyPenetrationMessage =
    { BodyShapeSource : BodyShapeIndex
      BodyShapeTarget : BodyShapeIndex
      Normal : Vector3 }

/// A message from the physics system describing body separation (end touching) that took place.
/// One instance of this message represents one direction of separation; thus, two instances are generated per separation event.
type BodySeparationMessage =
    { BodyShapeSource : BodyShapeIndex
      BodyShapeTarget : BodyShapeIndex }

/// A body's shape intersecting another body's shape, as found by querying the body's intersections.
type BodyShapeIntersection =
    { BodyShapeIntersector : BodyShapeIndex
      BodyShapeIntersectee : BodyShapeIndex }

/// A message from the physics system describing the updated transform of a body.
type BodyTransformMessage =
    { BodyId : BodyId
      Center : Vector3
      Rotation : Quaternion
      LinearVelocity : Vector3
      AngularVelocity : Vector3 }

/// A message from the physics system describing a body joint break.
type BodyJointBreakMessage =
    { BodyJointId : BodyJointId
      BreakingPoint : single
      BreakingOverflow : single }
      
/// A message from the physics system describing a fluid update.
type FluidEmitterMessage =
    { FluidEmitterId : FluidEmitterId
      FluidParticles : FluidParticle SArray
      OutOfBoundsParticles : FluidParticle SArray }

/// A message to the physics system to update the description of a fluid emitter.
type UpdateFluidEmitterMessage =
    { FluidEmitterId : FluidEmitterId
      FluidEmitterDescriptor : FluidEmitterDescriptor }

/// A message to the physics system describing the assignment of fluid particles.
type SetFluidParticlesMessage =
    { FluidEmitterId : FluidEmitterId
      FluidParticles : FluidParticle SArray }
      
/// A message to the physics system describing fluid particle emission.
type EmitFluidParticlesMessage =
    { FluidEmitterId : FluidEmitterId
      FluidParticles : FluidParticle SArray }
      
/// A message to the physics system describing fluid particle mapping.
type ChooseFluidParticlesMessage =
    { FluidEmitterId : FluidEmitterId
      FluidParticleDiscriminator : FluidParticle -> FluidParticle voption }

/// A message from the physics system.
type IntegrationMessage =
    | BodyPenetrationMessage of BodyPenetrationMessage
    | BodySeparationMessage of BodySeparationMessage
    | BodyTransformMessage of BodyTransformMessage
    | BodyJointBreakMessage of BodyJointBreakMessage
    | FluidEmitterMessage of FluidEmitterMessage

/// A message to the physics system.
type PhysicsMessage =
    | CreateBodyMessage of CreateBodyMessage
    | CreateBodiesMessage of CreateBodiesMessage
    | DestroyBodyMessage of DestroyBodyMessage
    | DestroyBodiesMessage of DestroyBodiesMessage
    | CreateBodyJointMessage of CreateBodyJointMessage
    | DestroyBodyJointMessage of DestroyBodyJointMessage
    | CreateFluidEmitterMessage of CreateFluidEmitterMessage
    | DestroyFluidEmitterMessage of DestroyFluidEmitterMessage
    | SetBodyEnabledMessage of SetBodyEnabledMessage
    | SetBodyCenterMessage of SetBodyCenterMessage
    | SetBodyRotationMessage of SetBodyRotationMessage
    | SetBodyLinearVelocityMessage of SetBodyLinearVelocityMessage
    | SetBodyLinearDampingMessage of SetBodyLinearDampingMessage
    | SetBodyAngularVelocityMessage of SetBodyAngularVelocityMessage
    | SetBodyAngularDampingMessage of SetBodyAngularDampingMessage
    | MoveBodyMessage of MoveBodyMessage
    | SetBodyVehicleForwardInputMessage of SetBodyVehicleForwardInputMessage
    | SetBodyVehicleRightInputMessage of SetBodyVehicleRightInputMessage
    | SetBodyVehicleBrakeInputMessage of SetBodyVehicleBrakeInputMessage
    | SetBodyVehicleHandBrakeInputMessage of SetBodyVehicleHandBrakeInputMessage
    | SetBodyWheelFrictionMessage of SetBodyWheelFrictionMessage
    | SetBodyJointMotorEnabledMessage of SetBodyJointMotorEnabledMessage
    | SetBodyJointMotorSpeedMessage of SetBodyJointMotorSpeedMessage
    | SetBodyJointDistanceMessage of SetBodyJointDistanceMessage
    | SetBodyJointSpringEnabledMessage of SetBodyJointSpringEnabledMessage
    | SetBodyJointTargetAngleMessage of SetBodyJointTargetAngleMessage
    | UpdateFluidEmitterMessage of UpdateFluidEmitterMessage
    | SetFluidParticlesMessage of SetFluidParticlesMessage
    | ChooseFluidParticlesMessage of ChooseFluidParticlesMessage
    | ClearFluidParticlesMessage of FluidEmitterId
    | EmitFluidParticlesMessage of EmitFluidParticlesMessage
    | ApplyBodyLinearImpulseMessage of ApplyBodyLinearImpulseMessage
    | ApplyBodyAngularImpulseMessage of ApplyBodyAngularImpulseMessage
    | ApplyBodyForceMessage of ApplyBodyForceMessage
    | ApplyBodyTorqueMessage of ApplyBodyTorqueMessage
    | ApplyExplosionMessage of ApplyExplosionMessage
    | JumpBodyMessage of JumpBodyMessage
    | SetGravityMessage of Vector3

/// Marker interface for a physics-engine-specific rendering context.
type PhysicsEngineRenderContext = interface end

/// Represents a physics engine in Nu.
/// TODO: investigate if we'll ever have to handle enough physics or integration messages to necessitate the use of
/// SList instead of List.
type PhysicsEngine =

    /// Get the global gravity used in the physics engine.
    abstract Gravity : Vector3

    /// Get the default global gravity used for the physics engine.
    abstract GravityDefault : Vector3
    
    /// Check that the physics engine contains the body with the given body id.
    abstract GetBodyExists : bodyId : BodyId -> bool
    
    /// Get the contact normals of the body with the given body id. Normals point towards the body.
    // TODO: Jolt's contact normals are defined as "direction along which to move body 2 out of collision along the shortest path".
    // is that definition is consistent with "point towards the body"? should we settle on "point towards the body"?
    abstract GetBodyContactNormals : bodyId : BodyId -> Vector3 array

    /// Get what intersects the shapes of the body with the given body id as of the last physics step - its touching
    /// contacts and what its sensors detect or what detects it - each intersector being one of the body's shapes.
    /// Unlike penetration and separation messages, which report changes, this reports the current state, so
    /// intersection state derived from it can't drift from the physics engine's.
    abstract GetBodyIntersections : bodyId : BodyId -> BodyShapeIntersection array
    
    /// Get the linear velocity of the body with the given body id.
    abstract GetBodyLinearVelocity : bodyId : BodyId -> Vector3
    
    /// Get the angular velocity of the body with the given body id.
    abstract GetBodyAngularVelocity : bodyId : BodyId -> Vector3
    
    /// Get the contact normals where the body with the given body id is touching the ground. Normals point towards the body.
    abstract GetBodyToGroundContactNormals : bodyId : BodyId -> Vector3 array
    
    /// Get a contact normal where the body with the given body id is touching the ground (if one exists). Normals point towards the body.
    abstract GetBodyToGroundContactNormalOpt : bodyId : BodyId -> Vector3 option
    
    /// Get a contact tangent where the body with the given body id is touching the ground (if one exists).
    abstract GetBodyToGroundContactTangentOpt : bodyId : BodyId -> Vector3 option
    
    /// Check that the body with the given body id is on the ground.
    abstract GetBodyGrounded : bodyId : BodyId -> bool

    /// Get the velocity of the ground where the body with the given body id is touching it (zero if not on ground).
    abstract GetBodyGroundVelocity : bodyId : BodyId -> Vector3

    /// Get the mass of the body with the given body id (0.0f if static or kinematic, though not a kinematic character).
    abstract GetBodyMass : bodyId : BodyId -> single
    
    /// Check that the body with the given body id is a sensor.
    abstract GetBodySensor : bodyId : BodyId -> bool
    
    /// Get the given wheel's model matrix (identity if not a wheeled vehicle or invalid wheel).
    abstract GetBodyWheelModelMatrix : wheelModelRight : Vector3 * wheelModelUp : Vector3 * wheelIndex : int * bodyId : BodyId -> Matrix4x4
    
    /// Get the given wheel's state (None if not a wheeled vehicle or invalid wheel).
    abstract GetBodyWheelStateOpt : wheelIndex : int * bodyId : BodyId -> BodyWheelState option

    /// Get the state of the vehicle as a whole, such as of its drivetrain (None if not a wheeled vehicle).
    abstract GetBodyVehicleStateOpt : bodyId : BodyId -> BodyVehicleState option
    
    /// Check that the physics engine contains the body with the given body id.
    abstract GetBodyJointExists : bodyJointId : BodyJointId -> bool

    /// Check that the body joint with the given body joint id is broken, whether it broke during simulation or was
    /// declared broken. A joint is whole again once it's created unbroken, as when it's re-declared or one of its
    /// bodies is re-created.
    abstract GetBodyJointBroken : bodyJointId : BodyJointId -> bool

    /// Get the motor speed of the body joint with the given body joint id.
    abstract GetBodyJointMotorSpeed : bodyJointId : BodyJointId -> single

    /// Check that the spring of the body joint with the given body joint id is enabled.
    abstract GetBodyJointSpringEnabled : bodyJointId : BodyJointId -> bool

    /// Get the target angle of the body joint with the given body joint id.
    abstract GetBodyJointTargetAngle : bodyJointId : BodyJointId -> single
    
    /// Check that the physics engine contains the fluid emitter with the given fluid emitter id.
    abstract GetFluidEmitterExists : fluidEmitterId : FluidEmitterId -> bool
    
    /// Check that the fluid with the given fluid emitter id is on the ground.
    abstract GetFluidEmitterFluidGrounded : fluidEmitterId : FluidEmitterId -> bool
    
    /// Cast a ray into the physics bodies. Collisions only occur when category overlaps mask for both ray -> body and body -> ray.
    abstract RayCast : ray : Ray3 * collisionCategory : uint64 * collisionMask : uint64 * closestOnly : bool -> BodyIntersection array
    
    /// Cast a shape into the physics bodies. Collisions only occur when category overlaps mask for both shape -> body and body -> shape.
    abstract ShapeCast : shape : BodyShape * transformOpt : Affine option * ray : Ray3 * shapeCategory : uint64 * collisionMask : uint64 * closestOnly : bool -> BodyIntersection array

    /// Handle a physics message from an external source.
    abstract HandleMessage : message : PhysicsMessage -> unit
    
    /// Attempt to integrate the physics system one step.
    abstract TryIntegrate : gameDelta : GameTime -> IntegrationMessage SArray option

    /// Attempt to render physics with the given physics-engine-specific render context.
    abstract TryRender : renderContext : PhysicsEngineRenderContext -> unit
    
    /// Clear the physics simulation. For internal use only.
    abstract ClearInternal : unit -> unit
    
    /// Handle physics clean up by freeing all created resources.
    abstract CleanUp : unit -> unit

/// The stub implementation of PhysicsEngine.
type [<ReferenceEquality>] StubPhysicsEngine =
    private
        { StubPhysicsEngine : unit }
    
    /// Make a StubPhysicsEngine.
    static member make () =
        { StubPhysicsEngine = () }
    
    interface PhysicsEngine with
        member physicsEngine.GravityDefault = v3Zero
        member physicsEngine.Gravity = v3Zero
        member physicsEngine.GetBodyExists _ = false
        member physicsEngine.GetBodyContactNormals _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyIntersections _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyLinearVelocity _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyAngularVelocity _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyToGroundContactNormals _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyToGroundContactNormalOpt _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyToGroundContactTangentOpt _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyGrounded _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyGroundVelocity _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyMass _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodySensor _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyWheelModelMatrix (_, _, _, _) = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyWheelStateOpt (_, _) = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyVehicleStateOpt _ = failwith "No bodies in StubPhysicsEngine"
        member physicsEngine.GetBodyJointExists _ = failwith "No body joints in StubPhysicsEngine"
        member physicsEngine.GetBodyJointBroken _ = failwith "No body joints in StubPhysicsEngine"
        member physicsEngine.GetBodyJointMotorSpeed _ = failwith "No body joints in StubPhysicsEngine"
        member physicsEngine.GetBodyJointSpringEnabled _ = failwith "No body joints in StubPhysicsEngine"
        member physicsEngine.GetBodyJointTargetAngle _ = failwith "No body joints in StubPhysicsEngine"
        member physicsEngine.GetFluidEmitterExists _ = failwith "No fluid emitters in StubPhysicsEngine"
        member physicsEngine.GetFluidEmitterFluidGrounded _ = failwith "No fluid emitters in StubPhysicsEngine"
        member physicsEngine.RayCast (_, _, _, _) = [||]
        member physicsEngine.ShapeCast (_, _, _, _, _, _) = [||]
        member physicsEngine.HandleMessage _ = ()
        member physicsEngine.TryIntegrate _ = None
        member physicsEngine.TryRender _ = ()
        member physicsEngine.ClearInternal () = ()
        member physicsEngine.CleanUp () = ()
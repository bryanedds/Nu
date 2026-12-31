// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open Prime

/// Physics functions for the world.
[<AutoOpen>]
module WorldPhysics =

    type World with

        static member internal getPhysicsEngine2d (world : World) =
            world.Subsystems.PhysicsEngine2d

        static member internal getPhysicsEngine3d (world : World) =
            world.Subsystems.PhysicsEngine3d

        static member internal getRendererPhysics3dOpt (world : World) =
            world.Subsystems.RendererPhysics3dOpt

        /// Localize a primitive body shape to a specific size; non-primitive body shapes are unaffected.
        static member localizePrimitiveBodyShape (size : Vector3) (bodyShape : BodyShape) =
            Physics.localizePrimitiveBodyShape size bodyShape

        /// Handle a 2d physics message in the world.
        static member handlePhysicsMessage2d (message : PhysicsMessage) world =
            match message with
            | CreateBodyMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage2d" "CreateBodyMessage" EventTrace.empty
                World.publishPlus message.BodyId Game.Handle.BodyAddingEvent eventTrace Game.Handle false false world
            | CreateBodiesMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage2d" "CreateBodiesMessage" EventTrace.empty
                for bodyProperties in message.BodiesProperties do
                    let bodyId = { BodySource = message.BodySource; BodyIndex = bodyProperties.BodyIndex }
                    World.publishPlus bodyId Game.Handle.BodyAddingEvent eventTrace Game.Handle false false world
            | DestroyBodyMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage2d" "DestroyBodyMessage" EventTrace.empty
                World.publishPlus { BodyId = message.BodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
                World.publishPlus message.BodyId Game.Handle.BodyRemovingEvent eventTrace Game.Handle false false world
            | DestroyBodiesMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage2d" "DestroyBodiesMessage" EventTrace.empty
                for bodyId in message.BodyIds do
                    World.publishPlus { BodyId = bodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
                    World.publishPlus bodyId Game.Handle.BodyRemovingEvent eventTrace Game.Handle false false world
            | SetBodyEnabledMessage message ->
                if not message.BodyEnabled then
                    let eventTrace = EventTrace.debug "World" "handlePhysicsMessage2d" "SetBodyEnabledMessage" EventTrace.empty
                    World.publishPlus { BodyId = message.BodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
            | _ -> ()
            (World.getPhysicsEngine2d world).HandleMessage message

        /// Send multiple 2d physics messages to the world.
        static member handlePhysicsMessages2d (messages : PhysicsMessage seq) world =
            for message in messages do
                World.handlePhysicsMessage2d message world

        /// Send a 3d physics message in the world.
        static member handlePhysicsMessage3d (message : PhysicsMessage) world =
            match message with
            | CreateBodyMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage3d" "CreateBodyMessage" EventTrace.empty
                World.publishPlus message.BodyId Game.Handle.BodyAddingEvent eventTrace Game.Handle false false world
            | CreateBodiesMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage3d" "CreateBodiesMessage" EventTrace.empty
                for bodyProperties in message.BodiesProperties do
                    let bodyId = { BodySource = message.BodySource; BodyIndex = bodyProperties.BodyIndex }
                    World.publishPlus bodyId Game.Handle.BodyAddingEvent eventTrace Game.Handle false false world
            | DestroyBodyMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage3d" "DestroyBodyMessage" EventTrace.empty
                World.publishPlus { BodyId = message.BodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
                World.publishPlus message.BodyId Game.Handle.BodyRemovingEvent eventTrace Game.Handle false false world
            | DestroyBodiesMessage message ->
                let eventTrace = EventTrace.debug "World" "handlePhysicsMessage3d" "DestroyBodiesMessage" EventTrace.empty
                for bodyId in message.BodyIds do
                    World.publishPlus { BodyId = bodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
                    World.publishPlus bodyId Game.Handle.BodyRemovingEvent eventTrace Game.Handle false false world
            | SetBodyEnabledMessage message ->
                if not message.BodyEnabled then
                    match message.BodyId.BodySource with
                    | :? Entity ->
                        let eventTrace = EventTrace.debug "World" "handlePhysicsMessage3d" "SetBodyEnabledMessage" EventTrace.empty
                        World.publishPlus { BodyId = message.BodyId } Game.Handle.BodySeparationImplicitEvent eventTrace Game.Handle false false world
                    | _ -> ()
            | _ -> ()
            (World.getPhysicsEngine3d world).HandleMessage message

        /// Send multiple 3d physics messages to the world.
        static member handlePhysicsMessages3d (messages : PhysicsMessage seq) world =
            for message in messages do
                World.handlePhysicsMessage3d message world

        /// Check that the world contains a body with the given body id.
        static member getBodyExists bodyId (world : World) =
            world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId ||
            world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId

        /// Get the contact normals of the body with the given body id.
        static member getBodyContactNormals bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyContactNormals bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyContactNormals bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                [||]

        /// Get what intersects the shapes of the body with the given body id as of the last physics step - its
        /// touching contacts and what its sensors detect or what detects it - each intersector being one of the body's
        /// shapes.
        static member getBodyIntersections bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyIntersections bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyIntersections bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                [||]

        /// Get the linear velocity of the body with the given body id.
        static member getBodyLinearVelocity bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyLinearVelocity bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyLinearVelocity bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                v3Zero

        /// Get the angular velocity of the body with the given body id.
        static member getBodyAngularVelocity bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyAngularVelocity bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyAngularVelocity bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                v3Zero

        /// Get the contact normals where the body with the given body id is touching the ground.
        static member getBodyToGroundContactNormals bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyToGroundContactNormals bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyToGroundContactNormals bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                [||]

        /// Get a contact normal where the body with the given body id is touching the ground (if one exists).
        static member getBodyToGroundContactNormalOpt bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyToGroundContactNormalOpt bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyToGroundContactNormalOpt bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                None

        /// Get a contact tangent where the body with the given body id is touching the ground (if one exists).
        static member getBodyToGroundContactTangentOpt bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyToGroundContactTangentOpt bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyToGroundContactTangentOpt bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                None

        /// Check that the body with the given body id is on the ground.
        static member getBodyGrounded bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyGrounded bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyGrounded bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                false

        /// Get the velocity of the ground where the body with the given body id is touching it (zero if not on
        /// ground), such as that of a moving platform. Kinematic characters already move with their ground, but custom
        /// controllers, such as those of dynamic bodies, can use this to do likewise.
        static member getBodyGroundVelocity bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyGroundVelocity bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyGroundVelocity bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                v3Zero

        /// Get the mass of the body with the given body id (0.0f if static or kinematic, though not a kinematic
        /// character).
        static member getBodyMass bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyMass bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyMass bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                0.0f

        /// Check that the body with the given body id is a sensor.
        static member getBodySensor bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodySensor bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodySensor bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                false

        /// Get the wheel model matrix of the vehicle body with the given body id.
        static member getBodyWheelModelMatrix wheelModelRight wheelModelUp wheelIndex bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyWheelModelMatrix (wheelModelRight, wheelModelUp, wheelIndex, bodyId)
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyWheelModelMatrix (wheelModelRight, wheelModelUp, wheelIndex, bodyId)
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                m4Identity

        /// Get the state of the given wheel of the vehicle body with the given body id.
        static member getBodyWheelStateOpt wheelIndex bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyWheelStateOpt (wheelIndex, bodyId)
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyWheelStateOpt (wheelIndex, bodyId)
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                None

        /// Get the state of the vehicle body with the given body id as a whole, such as of its drivetrain.
        static member getBodyVehicleStateOpt bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyVehicleStateOpt bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyVehicleStateOpt bodyId
            else
                Log.info ("Body for '" + scstring bodyId + "' not found.")
                None

        /// Check that the world contains a body joint with the given body joint id.
        static member getBodyJointExists bodyJointId (world : World) =
            world.Subsystems.PhysicsEngine3d.GetBodyJointExists bodyJointId ||
            world.Subsystems.PhysicsEngine2d.GetBodyJointExists bodyJointId

        /// Check that the body joint with the given body joint id is broken, whether it broke during simulation or
        /// was declared broken. A joint is whole again once it's created unbroken, as when it's re-declared or one of
        /// its bodies is re-created.
        static member getBodyJointBroken bodyJointId (world : World) =
            world.Subsystems.PhysicsEngine3d.GetBodyJointBroken bodyJointId ||
            world.Subsystems.PhysicsEngine2d.GetBodyJointBroken bodyJointId

        /// Get the motor speed of the body joint with the given body joint id.
        static member getBodyJointMotorSpeed bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyJointMotorSpeed bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyJointMotorSpeed bodyId
            else
                Log.info ("Body joint for '" + scstring bodyId + "' not found.")
                0.0f

        /// Check that the spring of the body joint with the given body joint id is enabled.
        static member getBodyJointSpringEnabled bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyJointSpringEnabled bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyJointSpringEnabled bodyId
            else
                Log.info ("Body joint for '" + scstring bodyId + "' not found.")
                false

        /// Get the target angle of the body joint with the given body joint id.
        static member getBodyJointTargetAngle bodyId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine3d.GetBodyJointTargetAngle bodyId
            elif world.Subsystems.PhysicsEngine2d.GetBodyJointExists bodyId then
                world.Subsystems.PhysicsEngine2d.GetBodyJointTargetAngle bodyId
            else
                Log.info ("Body joint for '" + scstring bodyId + "' not found.")
                0.0f

        /// Check that the fluid with the given fluid emitter id is on the ground.
        static member getFluidEmitterFluidGrounded fluidEmitterId (world : World) =
            if world.Subsystems.PhysicsEngine3d.GetFluidEmitterExists fluidEmitterId then
                world.Subsystems.PhysicsEngine3d.GetFluidEmitterFluidGrounded fluidEmitterId
            elif world.Subsystems.PhysicsEngine2d.GetFluidEmitterExists fluidEmitterId then
                world.Subsystems.PhysicsEngine2d.GetFluidEmitterFluidGrounded fluidEmitterId
            else
                Log.info ("Fluid emitter for '" + scstring fluidEmitterId + "' not found.")
                false

        /// Send a physics message to create a 2d physics body.
        static member createBody2d bodyId (bodyProperties : BodyProperties) world =
            let createBodyMessage = CreateBodyMessage { BodyId = bodyId; BodyProperties = bodyProperties }
            World.handlePhysicsMessage2d createBodyMessage world

        /// Send a physics message to create several 2d physics bodies.
        static member createBodies2d bodySource bodiesProperties world =
            let createBodiesMessage = CreateBodiesMessage { BodySource = bodySource; BodiesProperties = bodiesProperties }
            World.handlePhysicsMessage2d createBodiesMessage world

        /// Send a physics message to destroy a 2d physics body.
        static member destroyBody2d bodyId world =
            let destroyBodyMessage = DestroyBodyMessage { BodyId = bodyId }
            World.handlePhysicsMessage2d destroyBodyMessage world

        /// Send a physics message to destroy several 2d physics bodies.
        static member destroyBodies2d bodyIds world =
            let destroyBodiesMessage = DestroyBodiesMessage { BodyIds = bodyIds }
            World.handlePhysicsMessage2d destroyBodiesMessage world

        /// Send a physics message to create a 2d physics joint.
        static member createBodyJoint2d bodyJointSource bodyJointProperties world =
            let createBodyJointMessage = CreateBodyJointMessage { BodyJointSource = bodyJointSource; BodyJointProperties = bodyJointProperties }
            World.handlePhysicsMessage2d createBodyJointMessage world

        /// Send a physics message to destroy a 2d physics joint.
        static member destroyBodyJoint2d bodyJointTarget bodyJointTarget2 bodyJointId world =
            let destroyBodyJointMessage = DestroyBodyJointMessage { BodyJointId = bodyJointId; BodyJointTarget = bodyJointTarget; BodyJointTarget2 = bodyJointTarget2 }
            World.handlePhysicsMessage2d destroyBodyJointMessage world

        /// Send a physics message to create a 3d physics body.
        static member createBody3d bodyId (bodyProperties : BodyProperties) world =
            let createBodyMessage = CreateBodyMessage { BodyId = bodyId; BodyProperties = bodyProperties }
            World.handlePhysicsMessage3d createBodyMessage world

        /// Send a physics message to create several 3d physics bodies.
        static member createBodies3d bodySource bodiesProperties world =
            let createBodiesMessage = CreateBodiesMessage { BodySource = bodySource; BodiesProperties = bodiesProperties }
            World.handlePhysicsMessage3d createBodiesMessage world

        /// Send a physics message to destroy a 3d physics body.
        static member destroyBody3d bodyId world =
            let destroyBodyMessage = DestroyBodyMessage { BodyId = bodyId }
            World.handlePhysicsMessage3d destroyBodyMessage world

        /// Send a physics message to destroy several 3d physics bodies.
        static member destroyBodies3d bodyIds world =
            let destroyBodiesMessage = DestroyBodiesMessage { BodyIds = bodyIds }
            World.handlePhysicsMessage3d destroyBodiesMessage world

        /// Send a physics message to create a 3d physics joint.
        static member createBodyJoint3d bodyJointSource bodyJointProperties world =
            let createBodyJointMessage = CreateBodyJointMessage { BodyJointSource = bodyJointSource; BodyJointProperties = bodyJointProperties }
            World.handlePhysicsMessage3d createBodyJointMessage world

        /// Send a physics message to destroy a 3d physics joint.
        static member destroyBodyJoint3d bodyJointTarget bodyJointTarget2 bodyJointId world =
            let destroyBodyJointMessage = DestroyBodyJointMessage { BodyJointId = bodyJointId; BodyJointTarget = bodyJointTarget; BodyJointTarget2 = bodyJointTarget2 }
            World.handlePhysicsMessage3d destroyBodyJointMessage world

        /// Send a physics message to set the enabled-ness of a body with the given body id.
        static member setBodyEnabled bodyEnabled bodyId world =
            let setBodyEnabledMessage = SetBodyEnabledMessage { BodyId = bodyId; BodyEnabled = bodyEnabled }
            World.handlePhysicsMessage3d setBodyEnabledMessage world
            World.handlePhysicsMessage2d setBodyEnabledMessage world

        /// Send a physics message to set the position of a body with the given body id.
        static member setBodyCenter center bodyId world =
            let setBodyCenterMessage = SetBodyCenterMessage { BodyId = bodyId; Center = center }
            World.handlePhysicsMessage3d setBodyCenterMessage world
            World.handlePhysicsMessage2d setBodyCenterMessage world

        /// Send a physics message to set the rotation of a body with the given body id.
        static member setBodyRotation rotation bodyId world =
            let setBodyRotationMessage = SetBodyRotationMessage { BodyId = bodyId; Rotation = rotation }
            World.handlePhysicsMessage3d setBodyRotationMessage world
            World.handlePhysicsMessage2d setBodyRotationMessage world

        /// Send a physics message to set the linear velocity of a body with the given body id.
        static member setBodyLinearVelocity linearVelocity bodyId world =
            let setBodyLinearVelocityMessage = SetBodyLinearVelocityMessage { BodyId = bodyId; LinearVelocity = linearVelocity }
            World.handlePhysicsMessage3d setBodyLinearVelocityMessage world
            World.handlePhysicsMessage2d setBodyLinearVelocityMessage world

        /// Send a physics message to set the linear damping of a body with the given body id.
        static member setBodyLinearDamping linearDamping bodyId world =
            let setBodyLinearDampingMessage = SetBodyLinearDampingMessage { BodyId = bodyId; LinearDamping = linearDamping }
            World.handlePhysicsMessage3d setBodyLinearDampingMessage world
            World.handlePhysicsMessage2d setBodyLinearDampingMessage world

        /// Send a physics message to set the angular velocity of a body with the given body id.
        static member setBodyAngularVelocity angularVelocity bodyId world =
            let setBodyAngularVelocityMessage = SetBodyAngularVelocityMessage { BodyId = bodyId; AngularVelocity = angularVelocity }
            World.handlePhysicsMessage3d setBodyAngularVelocityMessage world
            World.handlePhysicsMessage2d setBodyAngularVelocityMessage world

        /// Send a physics message to set the angular damping of a body with the given body id.
        static member setBodyAngularDamping angularDamping bodyId world =
            let setBodyAngularDampingMessage = SetBodyAngularDampingMessage { BodyId = bodyId; AngularDamping = angularDamping }
            World.handlePhysicsMessage3d setBodyAngularDampingMessage world
            World.handlePhysicsMessage2d setBodyAngularDampingMessage world

        /// Send a physics message to move a kinematic body with the given body id to a center and rotation over the
        /// next step, giving it the velocity to arrive there so that it carries and pushes what it touches. Unlike
        /// setting its center or rotation, which teleports it, this is how to animate a body such as a moving platform
        /// by position. The body stops once it's no longer moved this way. Does nothing while time is halted.
        static member moveBody center rotation bodyId (world : World) =
            if world.TimeAdvancing then
                let moveBodyMessage = MoveBodyMessage { BodyId = bodyId; Center = center; Rotation = rotation }
                World.handlePhysicsMessage3d moveBodyMessage world
                World.handlePhysicsMessage2d moveBodyMessage world

        /// Send a physics message to set the forward input of a vehicle body with the given body id.
        static member setBodyVehicleForwardInput forwardInput bodyId world =
            let setBodyVehicleForwardInputMessage = SetBodyVehicleForwardInputMessage { BodyId = bodyId; ForwardInput = forwardInput }
            World.handlePhysicsMessage3d setBodyVehicleForwardInputMessage world
            World.handlePhysicsMessage2d setBodyVehicleForwardInputMessage world

        /// Send a physics message to set the right input of a vehicle body with the given body id.
        static member setBodyVehicleRightInput rightInput bodyId world =
            let setBodyVehicleRightInputMessage = SetBodyVehicleRightInputMessage { BodyId = bodyId; RightInput = rightInput }
            World.handlePhysicsMessage3d setBodyVehicleRightInputMessage world
            World.handlePhysicsMessage2d setBodyVehicleRightInputMessage world

        /// Send a physics message to set the brake input of a vehicle body with the given body id.
        static member setBodyVehicleBrakeInput brakeInput bodyId world =
            let setBodyVehicleBrakeInputMessage = SetBodyVehicleBrakeInputMessage { BodyId = bodyId; BrakeInput = brakeInput }
            World.handlePhysicsMessage3d setBodyVehicleBrakeInputMessage world
            World.handlePhysicsMessage2d setBodyVehicleBrakeInputMessage world

        /// Send a physics message to set the hand brake input of a vehicle body with the given body id.
        static member setBodyVehicleHandBrakeInput handBrakeInput bodyId world =
            let setBodyVehicleHandBrakeInputMessage = SetBodyVehicleHandBrakeInputMessage { BodyId = bodyId; HandBrakeInput = handBrakeInput }
            World.handlePhysicsMessage3d setBodyVehicleHandBrakeInputMessage world
            World.handlePhysicsMessage2d setBodyVehicleHandBrakeInputMessage world

        /// Send a physics message to set the friction curves of the given wheel of the vehicle body with the given body
        /// id, such as when it rolls onto a different surface. The curves are as in VehicleWheelProperties, and hold
        /// until set again or the body is recreated.
        static member setBodyWheelFriction longitudinalFriction lateralFriction wheelIndex bodyId world =
            let setBodyWheelFrictionMessage =
                SetBodyWheelFrictionMessage
                    { BodyId = bodyId
                      WheelIndex = wheelIndex
                      LongitudinalFriction = longitudinalFriction
                      LateralFriction = lateralFriction }
            World.handlePhysicsMessage3d setBodyWheelFrictionMessage world
            World.handlePhysicsMessage2d setBodyWheelFrictionMessage world

        /// Send a physics message to set the motor enabled state of a body joint with the given body joint id.
        static member setBodyJointMotorEnabled enabled bodyJointId world =
            let setBodyJointMotorEnabled = SetBodyJointMotorEnabledMessage { BodyJointId = bodyJointId; MotorEnabled = enabled }
            World.handlePhysicsMessage3d setBodyJointMotorEnabled world
            World.handlePhysicsMessage2d setBodyJointMotorEnabled world

        /// Send a physics message to set the motor speed of a body joint with the given body joint id.
        static member setBodyJointMotorSpeed motorSpeed bodyJointId world =
            let setBodyJointMotorSpeed = SetBodyJointMotorSpeedMessage { BodyJointId = bodyJointId; MotorSpeed = motorSpeed }
            World.handlePhysicsMessage3d setBodyJointMotorSpeed world
            World.handlePhysicsMessage2d setBodyJointMotorSpeed world

        /// Send a physics message to set the distance of a distance joint with the given body joint id.
        static member setBodyJointDistance distance bodyJointId world =
            let setBodyJointDistance = SetBodyJointDistanceMessage { BodyJointId = bodyJointId; Distance = distance }
            World.handlePhysicsMessage3d setBodyJointDistance world
            World.handlePhysicsMessage2d setBodyJointDistance world

        /// Send a physics message to set the spring enabled state of a body joint with the given body joint id.
        static member setBodyJointSpringEnabled enabled bodyJointId world =
            let setBodyJointSpringEnabled = SetBodyJointSpringEnabledMessage { BodyJointId = bodyJointId; SpringEnabled = enabled }
            World.handlePhysicsMessage3d setBodyJointSpringEnabled world
            World.handlePhysicsMessage2d setBodyJointSpringEnabled world

        /// Send a physics message to set the target angle of a body joint with the given body joint id.
        static member setBodyJointTargetAngle targetAngle bodyJointId world =
            let setBodyJointTargetAngle = SetBodyJointTargetAngleMessage { BodyJointId = bodyJointId; TargetAngle = targetAngle }
            World.handlePhysicsMessage3d setBodyJointTargetAngle world
            World.handlePhysicsMessage2d setBodyJointTargetAngle world

        /// Send a physics message to apply linear impulse to a body with the given body id.
        static member applyBodyLinearImpulse linearImpulse originWorldOpt bodyId world =
            let applyBodyLinearImpulseMessage = ApplyBodyLinearImpulseMessage { BodyId = bodyId; LinearImpulse = linearImpulse; OriginWorldOpt = originWorldOpt }
            World.handlePhysicsMessage3d applyBodyLinearImpulseMessage world
            World.handlePhysicsMessage2d applyBodyLinearImpulseMessage world

        /// Send a physics message to apply angular impulse to a body with the given body id.
        static member applyBodyAngularImpulse angularImpulse bodyId world =
            let applyBodyAngularImpulseMessage = ApplyBodyAngularImpulseMessage { BodyId = bodyId; AngularImpulse = angularImpulse }
            World.handlePhysicsMessage3d applyBodyAngularImpulseMessage world
            World.handlePhysicsMessage2d applyBodyAngularImpulseMessage world

        /// Send a physics message to apply force to a body with the given body id.
        static member applyBodyForce force originWorldOpt bodyId world =
            let applyBodyForceMessage = ApplyBodyForceMessage { BodyId = bodyId; Force = force; OriginWorldOpt = originWorldOpt }
            World.handlePhysicsMessage3d applyBodyForceMessage world
            World.handlePhysicsMessage2d applyBodyForceMessage world

        /// Send a physics message to apply torque to a body with the given body id.
        static member applyBodyTorque torque bodyId world =
            let applyBodyTorqueMessage = ApplyBodyTorqueMessage { BodyId = bodyId; Torque = torque }
            World.handlePhysicsMessage3d applyBodyTorqueMessage world
            World.handlePhysicsMessage2d applyBodyTorqueMessage world

        /// Send a physics message to create a 2d explosion.
        static member applyExplosion2d center radius falloff impulse collisionMask world =
            let applyExplosionMessage = ApplyExplosionMessage { Center = center; Radius = radius; Falloff = falloff; Impulse = impulse; CollisionMask = collisionMask }
            World.handlePhysicsMessage2d applyExplosionMessage world

        /// Send a physics message to create a 3d explosion.
        static member applyExplosion3d center radius falloff impulse collisionMask world =
            let applyExplosionMessage = ApplyExplosionMessage { Center = center; Radius = radius; Falloff = falloff; Impulse = impulse; CollisionMask = collisionMask }
            World.handlePhysicsMessage3d applyExplosionMessage world

        /// Send a physics message to jump to a body with the given body id.
        static member jumpBody canJumpInAir jumpSpeed bodyId world =
            let jumpBodyMessage = JumpBodyMessage { BodyId = bodyId; CanJumpInAir = canJumpInAir; JumpSpeed = jumpSpeed }
            World.handlePhysicsMessage3d jumpBodyMessage world
            World.handlePhysicsMessage2d jumpBodyMessage world

        /// Ray cast against 2d physics bodies.
        static member rayCastBodies2d ray collisionCategory collisionMask closestOnly (world : World) =
            world.Subsystems.PhysicsEngine2d.RayCast (ray, collisionCategory, collisionMask, closestOnly)

        /// Shape cast against 2d physics bodies.
        static member shapeCastBodies2d shape transformOpt ray collisionCategory collisionMask closestOnly (world : World) =
            world.Subsystems.PhysicsEngine2d.ShapeCast (shape, transformOpt, ray, collisionCategory, collisionMask, closestOnly)

        /// Retrieve the default global gravity of the 2d physics engine in world space.
        static member getGravityDefault2d world =
            (World.getPhysicsEngine2d world).GravityDefault

        /// Retrieve the global gravity of the 2d physics engine.
        static member getGravity2d world =
            (World.getPhysicsEngine2d world).Gravity

        /// Send a physics message to adjust the global gravity of the 2d physics engine.
        static member setGravity2d gravity world =
            let gravityPrevious = World.getGravity2d world
            if gravityPrevious <> gravity then
                World.handlePhysicsMessage2d (SetGravityMessage gravity) world
                let eventData = { Name = "Gravity2d"; Previous = gravityPrevious; Value = gravity }
                let eventTrace = EventTrace.debug "World" "setGravity2d" "change" EventTrace.empty
                World.publishPlus eventData Game.Handle.Gravity2dChangeEvent eventTrace Game.Handle false false world
                
        /// Ray cast against 3d physics bodies.
        static member rayCastBodies3d ray collisionCategory collisionMask closestOnly (world : World) =
            world.Subsystems.PhysicsEngine3d.RayCast (ray, collisionCategory, collisionMask, closestOnly)

        /// Shape cast against 3d physics bodies.
        static member shapeCastBodies3d shape transformOpt ray collisionCategory collisionMask closestOnly (world : World) =
            world.Subsystems.PhysicsEngine3d.ShapeCast (shape, transformOpt, ray, collisionCategory, collisionMask, closestOnly)

        /// Retrieve the default global gravity of the 3d physics engine in world space.
        static member getGravityDefault3d world =
            (World.getPhysicsEngine3d world).GravityDefault

        /// Retrieve the global gravity of the 2d physics engine.
        static member getGravity3d world =
            (World.getPhysicsEngine3d world).Gravity

        /// Send a physics message to adjust the global gravity of the 3d physics engine.
        static member setGravity3d gravity world =
            let gravityPrevious = World.getGravity3d world
            if gravityPrevious <> gravity then
                World.handlePhysicsMessage3d (SetGravityMessage gravity) world
                let eventData = { Name = "Gravity3d"; Previous = gravityPrevious; Value = gravity }
                let eventTrace = EventTrace.debug "World" "setGravity3d" "change" EventTrace.empty
                World.publishPlus eventData Game.Handle.Gravity3dChangeEvent eventTrace Game.Handle false false world

        /// Reregister all currently selected 3d physics.
        static member reregisterPhysics world =
            match World.getSelectedScreenOpt world with
            | Some selectedScreen ->
                WorldModuleInternal.unregisterScreenPhysics selectedScreen world
                WorldModuleInternal.registerScreenPhysics selectedScreen world
            | None -> ()

        /// Reload all currently selected physics assets.
        static member reloadPhysicsAssets world =
            World.reregisterPhysics world
            
        /// Emit fluid particles for a given emitter id.
        static member emitFluidParticles particles emitterId world =
            let message =
                EmitFluidParticlesMessage
                    { FluidEmitterId = emitterId
                      FluidParticles = particles }
            World.handlePhysicsMessage2d message world

        /// Set fluid particles for a given emitter id.
        static member setFluidParticles particles emitterId world =
            let message =
                SetFluidParticlesMessage
                    { FluidEmitterId = emitterId
                      FluidParticles = particles }
            World.handlePhysicsMessage2d message world
            
        /// Choose fluid particles for a given emitter id.
        static member chooseFluidParticles discriminator emitterId world =
            let message =
                ChooseFluidParticlesMessage
                    { FluidEmitterId = emitterId
                      FluidParticleDiscriminator = discriminator }
            World.handlePhysicsMessage2d message world
            
        /// Clear fluid particles for a given emitter id.
        static member clearFluidParticles emitterId world =
            let message = ClearFluidParticlesMessage emitterId
            World.handlePhysicsMessage2d message world
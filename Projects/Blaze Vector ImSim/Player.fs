namespace BlazeVector
open System
open System.Numerics
open Prime
open Nu
open BlazeVector

[<AutoOpen>]
module PlayerExtensions =
    type Entity with
        member this.GetLastTimeGrounded world : GameTime = this.Get (nameof this.LastTimeGrounded) world
        member this.SetLastTimeGrounded (value : GameTime) world = this.Set (nameof this.LastTimeGrounded) value world
        member this.LastTimeGrounded = lens (nameof this.LastTimeGrounded) this this.GetLastTimeGrounded this.SetLastTimeGrounded
        member this.GetLastTimeJump world : GameTime = this.Get (nameof this.LastTimeJump) world
        member this.SetLastTimeJump (value : GameTime) world = this.Set (nameof this.LastTimeJump) value world
        member this.LastTimeJump = lens (nameof this.LastTimeJump) this this.GetLastTimeJump this.SetLastTimeJump

type PlayerDispatcher () =
    inherit Entity2dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<AnimatedSpriteFacet>]

    static member Properties =
        [define Entity.Size (v3 24.0f 48.0f 0.0f)
         define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.BodyShape (CapsuleShape { Height = 0.5f; Radius = 0.25f; TransformOpt = None; PropertiesOpt = None })
         define Entity.Friction 0.0f
         define Entity.LinearDamping 3.0f
         define Entity.AngularFactor v3Zero
         define Entity.Gravity GravityIgnore
         define Entity.CelCount 16
         define Entity.CelRun 4
         define Entity.CelSize (v2 48.0f 96.0f)
         define Entity.AnimationDelay (GameTime.ofSeconds 0.05)
         define Entity.AnimationSheet Assets.Gameplay.PlayerImage
         define Entity.LastTimeGrounded GameTime.zero
         define Entity.LastTimeJump GameTime.zero]

    override this.Process (entity, world) =

        // process walking
        let bodyId = entity.GetBodyId world
        if world.TimeAdvancing then
            let groundTangentOpt = World.getBodyToGroundContactTangentOpt bodyId world
            let force =
                match groundTangentOpt with
                | Some groundTangent ->
                    let downForce = if groundTangent.Y > 0.25f then Constants.Gameplay.PlayerClimbForce else 0.0f
                    Vector3.Multiply (groundTangent, v3 Constants.Gameplay.PlayerWalkForce downForce 0.0f)
                | None -> v3 Constants.Gameplay.PlayerWalkForce Constants.Gameplay.PlayerFallForce 0.0f
            World.applyBodyForce force None bodyId world

        // process last time on ground
        if World.getBodyGrounded bodyId world then
            entity.SetLastTimeGrounded world.ScaledTime world

        // process shooting 12 times a second
        let fallen = (entity.GetPosition world).Y <= -320.0f
        if world.TimeAdvancing && not fallen && world.ScaledTime % GameTime.ofSeconds (1.0 / 12.0) < world.ScaledDelta then
            let bullet = World.createEntity<BulletDispatcher> None NoOverlay None entity.Group world // OPTIMIZATION: NoOverlay to avoid reflection.
            bullet.SetPosition (entity.GetPosition world + v3 16.0f 1.0f 0.0f) world
            bullet.SetElevation (entity.GetElevation world) world
            World.applyBodyLinearImpulse (v3 Constants.Gameplay.BulletImpulse 0.0f 0.0f) None (bullet.GetBodyId world) world
            World.playSound 0.0f 0.0f 1.0f Assets.Gameplay.ShotSound world

        // process jumping
        if  world.TimeAdvancing &&
            world.ScaledTime >= entity.GetLastTimeJump world + GameTime.ofSeconds 0.2 &&
            world.ScaledTime <= entity.GetLastTimeGrounded world + GameTime.ofSeconds 0.167 &&
            World.isKeyboardKeyPressed KeyboardKey.Space world then
            entity.SetLastTimeJump world.ScaledTime world
            World.applyBodyLinearImpulse (v3 0.0f Constants.Gameplay.PlayerJumpForce 0.0f) None (entity.GetBodyId world) world
            World.playSound 0.0f -0.5f 1.0f Assets.Gameplay.JumpSound world

        // process death
        if fallen then
            World.publish () entity.DeathEvent entity world
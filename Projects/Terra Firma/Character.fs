namespace TerraFirma
open System
open System.Numerics
open Prime
open Nu
open TerraFirma

type CharacterType =
    | Enemy
    | Player

    member this.HitPointsMax =
        match this with
        | Enemy -> 3
        | Player -> 5

    member this.WalkSpeed =
        match this with
        | Enemy -> 2.0f
        | Player -> 3.0f

    member this.TurnSpeed =
        match this with
        | Enemy -> 5.0f
        | Player -> 3.0f

    member this.InjuryTime =
        match this with
        | Enemy -> GameTime.ofSeconds 0.667
        | Player -> GameTime.ofSeconds 0.5

    member this.JumpSpeed =
        5.0f

type AttackState =
    { AttackTime : GameTime
      FollowUpBuffered : bool
      AttackedCharacters : Entity Set }

    static member make time =
        { AttackTime = time
          FollowUpBuffered = false
          AttackedCharacters = Set.empty }

type InjuryState =
    { InjuryTime : GameTime }

type WoundState =
    { WoundTime : GameTime }

type ActionState =
    | NormalState
    | AttackState of AttackState
    | InjuryState of InjuryState
    | WoundState of WoundState

[<AutoOpen>]
module CharacterExtensions =
    type Entity with
        member this.GetCharacterType world : CharacterType = this.Get (nameof this.CharacterType) world
        member this.SetCharacterType (value : CharacterType) world = this.Set (nameof this.CharacterType) value world
        member this.CharacterType = lens (nameof this.CharacterType) this this.GetCharacterType this.SetCharacterType
        member this.GetActionState world : ActionState = this.Get (nameof this.ActionState) world
        member this.SetActionState (value : ActionState) world = this.Set (nameof this.ActionState) value world
        member this.ActionState = lens (nameof this.ActionState) this this.GetActionState this.SetActionState
        member this.GetHitPoints world : int = this.Get (nameof this.HitPoints) world
        member this.SetHitPoints (value : int) world = this.Set (nameof this.HitPoints) value world
        member this.HitPoints = lens (nameof this.HitPoints) this this.GetHitPoints this.SetHitPoints
        member this.GetCharacterTime world : GameTime = this.Get (nameof this.CharacterTime) world
        member this.SetCharacterTime (value : GameTime) world = this.Set (nameof this.CharacterTime) value world
        member this.CharacterTime = lens (nameof this.CharacterTime) this this.GetCharacterTime this.SetCharacterTime
        member this.GetLastTimeGrounded world : GameTime = this.Get (nameof this.LastTimeGrounded) world
        member this.SetLastTimeGrounded (value : GameTime) world = this.Set (nameof this.LastTimeGrounded) value world
        member this.LastTimeGrounded = lens (nameof this.LastTimeGrounded) this this.GetLastTimeGrounded this.SetLastTimeGrounded
        member this.GetLastTimeJump world : GameTime = this.Get (nameof this.LastTimeJump) world
        member this.SetLastTimeJump (value : GameTime) world = this.Set (nameof this.LastTimeJump) value world
        member this.LastTimeJump = lens (nameof this.LastTimeJump) this this.GetLastTimeJump this.SetLastTimeJump
        member this.GetWeaponCollisions world : Entity Set = this.Get (nameof this.WeaponCollisions) world
        member this.SetWeaponCollisions (value : Entity Set) world = this.Set (nameof this.WeaponCollisions) value world
        member this.WeaponCollisions = lens (nameof this.WeaponCollisions) this this.GetWeaponCollisions this.SetWeaponCollisions
        member this.GetWeaponModel world : StaticModel AssetTag = this.Get (nameof this.WeaponModel) world
        member this.SetWeaponModel (value : StaticModel AssetTag) world = this.Set (nameof this.WeaponModel) value world
        member this.WeaponModel = lens (nameof this.WeaponModel) this this.GetWeaponModel this.SetWeaponModel
        member this.GetCharacterDelta (world : World) = if this.GetTimeScaled world then world.ScaledDelta else world.UnscaledDelta
        member this.AttackEvent = Events.AttackEvent --> this
        member this.DamageEvent = Events.DamageEvent --> this
        member this.DeathEvent = Events.DeathEvent --> this

type CharacterDispatcher () =
    inherit Entity3dDispatcherImSim (true)

    static let passed (mark : GameTime) (localTime : GameTime) (localDelta : GameTime) =
        localTime >= mark && localTime - localDelta < mark

    static let computeTraversalAnimation (entity : Entity) world =
        match entity.GetActionState world with
        | NormalState ->
            let rotation = entity.GetRotationInterpolated world
            let linearVelocity = entity.GetLinearVelocityInterpolated world
            let angularVelocity = entity.GetAngularVelocityInterpolated world
            let forwardness = linearVelocity.Dot rotation.Forward
            let backness = linearVelocity.Dot -rotation.Forward
            let rightness = linearVelocity.Dot rotation.Right
            let leftness = linearVelocity.Dot -rotation.Right
            let turnRightness = if angularVelocity.Y < 0.0f then -angularVelocity.Y * 0.5f else 0.0f
            let turnLeftness = if angularVelocity.Y > 0.0f then angularVelocity.Y * 0.5f else 0.0f
            let characterTime = entity.GetCharacterTime world
            Animation.makeMix
                [|(1.0f, Animation.makeFrame "Idle" characterTime Loop)
                  if forwardness >= 0.01f then (forwardness, Animation.makeFrame "WalkForward" characterTime Loop)
                  elif backness >= 0.01f then (backness, Animation.makeFrame "WalkBack" characterTime Loop)
                  if rightness >= 0.01f then (rightness, Animation.makeFrame "WalkRight" characterTime Loop)
                  elif leftness >= 0.01f then (leftness, Animation.makeFrame "WalkLeft" characterTime Loop)
                  if turnRightness >= 0.01f then (turnRightness, Animation.makeFrame "TurnRight" characterTime Loop)
                  elif turnLeftness >= 0.01f then (turnLeftness, Animation.makeFrame "TurnLeft" characterTime Loop)|]
        | _ -> Animation.defaultAnimation

    static let tryComputeActionAnimation animation (entity : Entity) world =
        match entity.GetActionState world with
        | NormalState ->
            (true, animation)
        | AttackState attack ->
            let localTime = entity.GetCharacterTime world - attack.AttackTime
            if passed (GameTime.ofSeconds 0.117) localTime (entity.GetCharacterDelta world) then
                World.playSound 0.0f 0.0f 1.0f Assets.Gameplay.SlashSound world
            if passed (GameTime.ofSeconds 1.117) localTime (entity.GetCharacterDelta world) then
                World.playSound 0.0f 0.0f 1.0f Assets.Gameplay.Slash2Sound world
            let animation =
                if localTime <= GameTime.ofSeconds 0.917
                then Animation.makeFrame "AttackVertical" localTime Once
                else Animation.makeFrame "AttackHorizontal" (localTime - GameTime.ofSeconds 0.917) Once
            (true, animation)
        | InjuryState injury ->
            let localTime = entity.GetCharacterTime world - injury.InjuryTime
            let animation = Animation.makeFrame "WalkBack" localTime Once
            (true, animation)
        | WoundState wound ->
            let localTime = entity.GetCharacterTime world - wound.WoundTime
            let visible = int (localTime.Seconds * 12.0) % 2 <> 0 // toggle 12 times a second
            let animation = Animation.makeFrame "WalkBack" localTime Loop
            (visible, animation)

    static let processEnemyInput (playerPosition : Vector3) (entity : Entity) world =

        // process attacking
        match entity.GetActionState world with
        | NormalState ->
            let position = entity.GetPosition world
            let positionFlat = position.WithY 0.0f
            let rotation = entity.GetRotation world
            let rotationForwardFlat = rotation.Forward.WithY(0.0f).Normalized
            let playerPositionFlat = playerPosition.WithY 0.0f
            if position.Y - playerPosition.Y >= 0.25f then // above player
                if  playerPositionFlat.Distance positionFlat < 1.15f && // must exceed the flat distance at which navigation stops, ~1.07f
                    rotationForwardFlat.AngleBetween (playerPositionFlat - positionFlat) < 0.1f then
                    entity.SetActionState (AttackState (AttackState.make (entity.GetCharacterTime world))) world
                    entity.SetLinearVelocity (entity.GetLinearVelocity world * v3Up) world
            elif playerPosition.Y - position.Y < 1.3f then // at or a bit below player
                if  playerPositionFlat.Distance positionFlat < 1.75f &&
                    rotationForwardFlat.AngleBetween (playerPositionFlat - positionFlat) < 0.15f then
                    entity.SetActionState (AttackState (AttackState.make (entity.GetCharacterTime world))) world
                    entity.SetLinearVelocity (entity.GetLinearVelocity world * v3Up) world
        | _ -> ()

        // process navigation
        let navSpeedsOpt =
            match entity.GetActionState world with
            | NormalState ->
                let walkSpeed = Enemy.WalkSpeed
                let turnSpeed = Enemy.TurnSpeed
                Some (walkSpeed, turnSpeed)
            | _ -> None
        match navSpeedsOpt with
        | Some (walkSpeed, turnSpeed) ->
            let position = entity.GetPosition world
            let rotation = entity.GetRotation world
            let sphere =
                if position.Y - playerPosition.Y >= 0.25f
                then Sphere (playerPosition, 0.1f) // when above player
                else Sphere (playerPosition, 0.7f) // when at or below player
            let nearest = sphere.Nearest position
            let velocity = entity.GetLinearVelocity world
            let obstacles = entity.GetNav3dObstacles Set.empty position world
            let followOutput = World.nav3dFollow (Some 1.0f) (Some 12.0f) walkSpeed turnSpeed position rotation velocity nearest obstacles Simulants.Gameplay world
            entity.SetLinearVelocity (followOutput.NavLinearVelocity.WithY 0.0f + velocity * v3Up) world
            entity.SetAngularVelocity followOutput.NavAngularVelocity world
            entity.SetRotation followOutput.NavRotation world
        | None -> ()

    static let processPlayerInput (entity : Entity) world =

        // process jumping
        let bodyId = entity.GetBodyId world
        let grounded = World.getBodyGrounded bodyId world
        if World.isKeyboardKeyPressed KeyboardKey.Space world then
            let actionState = entity.GetActionState world
            let sinceGrounded = entity.GetCharacterTime world - entity.GetLastTimeGrounded world
            let sinceJump = entity.GetCharacterTime world - entity.GetLastTimeJump world
            if sinceJump >= GameTime.ofSeconds 0.2 && sinceGrounded < GameTime.ofSeconds 0.167 && actionState = NormalState then
                entity.SetLinearVelocity (entity.GetLinearVelocity world + v3Up * Player.JumpSpeed) world
                entity.SetLastTimeJump (entity.GetCharacterTime world) world

        // process attacking
        elif World.isKeyboardKeyPressed KeyboardKey.RShift world then
            match entity.GetActionState world with
            | NormalState ->
                entity.SetActionState (AttackState (AttackState.make (entity.GetCharacterTime world))) world
                entity.SetLinearVelocity (entity.GetLinearVelocity world * v3Up) world
            | AttackState attack ->
                let localTime = entity.GetCharacterTime world - attack.AttackTime
                if localTime > GameTime.ofSeconds 0.167 && not attack.FollowUpBuffered then
                    entity.SetActionState (AttackState { attack with FollowUpBuffered = true }) world
            | InjuryState _ | WoundState _ -> ()

        // process movement - can move only when in normal state or in air
        match entity.GetActionState world with
        | AttackState _ when grounded ->

            // stop lateral movement
            entity.SetLinearVelocity (entity.GetLinearVelocity world * v3Up) world

        | actionState when actionState.IsNormalState || not grounded ->

            // compute new position
            let rotation = entity.GetRotation world
            let forward = rotation.Forward
            let right = rotation.Right
            let walkSpeed = Player.WalkSpeed * if grounded then 1.0f else 0.75f
            let walkVelocity =
                (if World.isKeyboardKeyDown KeyboardKey.W world || World.isKeyboardKeyDown KeyboardKey.Up world then forward * walkSpeed else v3Zero) +
                (if World.isKeyboardKeyDown KeyboardKey.S world || World.isKeyboardKeyDown KeyboardKey.Down world then -forward * walkSpeed else v3Zero) +
                (if World.isKeyboardKeyDown KeyboardKey.A world then -right * walkSpeed else v3Zero) +
                (if World.isKeyboardKeyDown KeyboardKey.D world then right * walkSpeed else v3Zero)

            // compute new rotation
            let turnSpeed = Player.TurnSpeed * if grounded then 1.0f else 0.75f
            let turnVelocity =
                (if World.isKeyboardKeyDown KeyboardKey.Right world then -turnSpeed else 0.0f) +
                (if World.isKeyboardKeyDown KeyboardKey.Left world then turnSpeed else 0.0f)
            let rotation = if turnVelocity <> 0.0f then rotation * Quaternion.CreateFromAxisAngle (v3Up, turnVelocity * (entity.GetCharacterDelta world).SecondsF) else rotation

            // apply changes
            entity.SetLinearVelocity (walkVelocity.WithY 0.0f + entity.GetLinearVelocity world * v3Up) world
            entity.SetAngularVelocity (v3 0.0f turnVelocity 0.0f) world
            entity.SetRotation rotation world

        | _ -> ()

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<TraversalInterpolatedFacet>]

    static member Properties =
        let characterType = Enemy
        [define Entity.Size (v3Dup 2.0f)
         define Entity.Offset (v3 0.0f 1.0f 0.0f)
         define Entity.MountOpt None
         define Entity.BodyType KinematicCharacter
         define Entity.BodyShape (CapsuleShape { Height = 1.0f; Radius = 0.35f; TransformOpt = Some (Affine.makeTranslation (v3 0.0f 0.85f 0.0f)); PropertiesOpt = None })
         define Entity.Substance (Mass 10.0f)
         define Entity.CharacterType characterType
         define Entity.ActionState NormalState
         define Entity.HitPoints characterType.HitPointsMax
         define Entity.CharacterTime GameTime.zero
         define Entity.LastTimeGrounded GameTime.zero
         define Entity.LastTimeJump GameTime.zero
         define Entity.WeaponCollisions Set.empty
         define Entity.WeaponModel Assets.Gameplay.GreatSwordModel]

    override this.PreUpdate (entity, world) =
        entity.SetCharacterTime (entity.GetCharacterTime world + entity.GetCharacterDelta world) world

    override this.Process (entity, world) =

        // process last time on ground
        let bodyId = entity.GetBodyId world
        if World.getBodyGrounded bodyId world then
            entity.SetLastTimeGrounded (entity.GetCharacterTime world) world

        // process input
        let characterType = entity.GetCharacterType world
        if world.TimeAdvancing && world.TimeScalar > 0.0f then
            match characterType with
            | Enemy -> processEnemyInput (Simulants.GameplayPlayer.GetPosition world) entity world
            | Player -> processPlayerInput entity world

        // process action state
        match entity.GetActionState world with
        | NormalState -> ()
        | AttackState attack ->
            let localTime = entity.GetCharacterTime world - attack.AttackTime
            let actionState =
                if localTime < GameTime.ofSeconds 0.917 || localTime < GameTime.ofSeconds 2.167 && attack.FollowUpBuffered
                then AttackState attack
                else NormalState
            entity.SetActionState actionState world
        | InjuryState injury ->
            let localTime = entity.GetCharacterTime world - injury.InjuryTime
            let injuryTime = characterType.InjuryTime
            let actionState = if localTime < injuryTime then InjuryState injury else NormalState
            entity.SetActionState actionState world
        | WoundState _ -> ()

        // declare animated model
        let material =
            match characterType with
            | Enemy -> { Material.empty with AlbedoImageOpt = ValueSome (asset Assets.Gameplay.PackageName "AmmoBox_Albedo") }
            | Player -> Material.empty
        let properties = { MaterialProperties.empty with ScatterTypeOpt = ValueSome SkinScatter }
        let animation = computeTraversalAnimation entity world
        let (visible, animation) = tryComputeActionAnimation animation entity world
        World.doEntity<AnimatedModelDispatcher> Constants.Gameplay.CharacterAnimatedModelName
            [Entity.Position @= entity.GetPositionInterpolated world
             Entity.Rotation @= entity.GetRotationInterpolated world
             Entity.Size .= entity.GetSize world
             Entity.Offset .= entity.GetOffset world
             Entity.MountOpt .= None
             Entity.Visible @= visible
             Entity.Pickable .= false
             Entity.Material .= material
             Entity.MaterialProperties .= properties
             Entity.Animation @= animation
             Entity.AnimatedModel .= Assets.Gameplay.JoanModel] world
        let animatedModel = world.DeclaredEntity

        // declare weapon
        let (_, results) =
            World.doRigidModel Constants.Gameplay.CharacterWeaponName
                [Entity.Offset .= v3 0.0f 0.5f 0.0f
                 Entity.MountOpt .= None
                 Entity.Visible @= visible
                 Entity.Pickable .= false
                 Entity.ShadowObstructs .= false
                 Entity.StaticModel @= entity.GetWeaponModel world
                 Entity.BodyType .= Static
                 Entity.BodyShape .= BoxShape { Size = v3 0.3f 1.2f 0.3f; TransformOpt = Some (Affine.makeTranslation (v3 0.0f 0.6f 0.0f)); PropertiesOpt = None }
                 Entity.Sensor .= true
                 Entity.NavShape .= EmptyNavShape] world
        let weapon = world.DeclaredEntity

        // update weapon transform in a deferred manner (after model animation has been applied)
        World.defer (fun world ->
            let weaponTransform =
                match animatedModel.TryGetBoneTransformByName Constants.Gameplay.CharacterWeaponHandBoneName world with
                | Some weaponHandBoneTransform ->
                    Matrix4x4.CreateTranslation (v3 -0.1f 0.0f 0.02f) *
                    Matrix4x4.CreateFromAxisAngle (v3Forward, MathF.PI_OVER_2) *
                    weaponHandBoneTransform
                | None -> m4Identity
            weapon.SetPosition weaponTransform.Translation world
            weapon.SetRotation weaponTransform.Rotation world)
            entity
            world

        // process weapon collisions
        for result in results do
            match result with
            | BodyPenetrationData penetration ->
                match penetration.BodyShapePenetratee.BodyId.BodySource with
                | :? Entity as penetratee when penetratee.Is<CharacterDispatcher> world && penetratee <> entity ->
                    if characterType <> penetratee.GetCharacterType world then
                        entity.WeaponCollisions.Map (Set.add penetratee) world
                | _ -> ()
            | BodySeparationExplicitData separation ->
                match separation.BodyShapeSeparatee.BodyId.BodySource with
                | :? Entity as separatee when separatee.Is<CharacterDispatcher> world && separatee <> entity ->
                    entity.WeaponCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodySeparationImplicitData separation ->
                match separation.BodyId.BodySource with
                | :? Entity as separatee -> entity.WeaponCollisions.Map (Set.remove separatee) world
                | _ -> ()
            | BodyTransformData _ -> ()

        // process attacks
        match entity.GetActionState world with
        | AttackState attack ->
            let localTime = entity.GetCharacterTime world - attack.AttackTime
            let attack =
                if passed (GameTime.ofSeconds 0.917) localTime (entity.GetCharacterDelta world)
                then { attack with AttackedCharacters = Set.empty } // reset attack tracking at start of buffered attack
                else attack
            if localTime >= GameTime.ofSeconds 0.333 && localTime < GameTime.ofSeconds 0.5 || localTime >= GameTime.ofSeconds 1.3 && localTime < GameTime.ofSeconds 1.467 then
                let weaponCollisions = entity.GetWeaponCollisions world
                let attackedCharacters = Set.difference weaponCollisions attack.AttackedCharacters
                entity.SetActionState (AttackState { attack with AttackedCharacters = Set.union attack.AttackedCharacters weaponCollisions }) world
                for character in attackedCharacters do
                    World.publish character entity.AttackEvent entity world
            else entity.SetActionState (AttackState attack) world
        | _ -> ()

        // declare player hearts
        match characterType with
        | Player ->
            let hitPoints = entity.GetHitPoints world
            for i in 0 .. dec characterType.HitPointsMax do
                World.doStaticSprite ("Heart+" + string i)
                    [Entity.Position .= v3 (-284.0f + single i * 32.0f) -144.0f 0.0f
                     Entity.Size .= v3 32.0f 32.0f 0.0f
                     Entity.Absolute .= true
                     Entity.MountOpt .= None
                     Entity.StaticImage @= if hitPoints >= inc i then Assets.Gameplay.HeartFullImage else Assets.Gameplay.HeartEmptyImage] world
        | Enemy -> ()

        // process death
        match entity.GetActionState world with
        | WoundState wound ->
            let localTime = entity.GetCharacterTime world - wound.WoundTime
            if passed (GameTime.ofSeconds 1.0) localTime (entity.GetCharacterDelta world) then
                World.publish () entity.DeathEvent entity world
        | _ -> ()

    // custom definition of ray cast to utilize animated model and weapon
    override this.RayCast (ray, entity, world) =
        let animatedModel = entity / Constants.Gameplay.CharacterAnimatedModelName
        match animatedModel.RayCast ray world with
        | [||] ->
            let weapon = entity / Constants.Gameplay.CharacterWeaponName
            weapon.RayCast ray world
        | intersections -> intersections

type EnemyDispatcher () =
    inherit CharacterDispatcher ()

    static member Facets =
        [typeof<NavObstacleFacet>]

    static member Properties =
        let characterType = Enemy
        [define Entity.CharacterType characterType
         define Entity.HitPoints characterType.HitPointsMax]

type PlayerDispatcher () =
    inherit CharacterDispatcher ()

    static member Properties =
        let characterType = Player
        [define Entity.CharacterType characterType
         define Entity.HitPoints characterType.HitPointsMax]
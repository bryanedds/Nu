namespace BlazeVector
open System
open System.Numerics
open Prime
open Nu
open BlazeVector

[<AutoOpen>]
module BulletExtensions =
    type Entity with
        member this.GetBulletTime world : GameTime = this.Get (nameof this.BulletTime) world
        member this.SetBulletTime (value : GameTime) world = this.Set (nameof this.BulletTime) value world
        member this.BulletTime = lens (nameof this.BulletTime) this this.GetBulletTime this.SetBulletTime

type BulletDispatcher () =
    inherit Entity2dDispatcherImSim (true)

    static member Facets =
        [typeof<RigidBodyFacet>
         typeof<StaticSpriteFacet>]

    static member Properties =
        [define Entity.Size (v3 16.0f 16.0f 0.0f)
         define Entity.MountOpt None
         define Entity.BodyType Dynamic
         define Entity.BodyShape (SphereShape { Radius = 0.5f; TransformOpt = None; PropertiesOpt = None })
         define Entity.Restitution 0.5f
         define Entity.LinearDamping 0.0f
         define Entity.Substance (Mass 0.02f)
         define Entity.CollisionDetection Continuous
         define Entity.Gravity GravityIgnore
         define Entity.CollisionDetection Continuous
         define Entity.Sensor true
         define Entity.StaticImage Assets.Gameplay.PlayerBulletImage
         define Entity.BulletTime GameTime.zero]

    override this.PreUpdate (entity, world) =
        entity.SetBulletTime (entity.GetBulletTime world + world.ScaledDelta) world

    override this.Process (entity, world) =

        // process impact
        let penetrated = World.doSubscriptionAny "Penetration" entity.BodyPenetrationEvent world
        if entity.GetBulletTime world >= Constants.Gameplay.BulletLifeTime || penetrated then
            World.destroyEntity entity world
// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Diagnostics
open System.Linq
open System.Numerics
open System.Runtime.InteropServices
open JoltPhysicsSharp
open Prime

type [<Struct>] private CharacterContactEvent =
    | CharacterContactAdded of Character : CharacterVirtual * Character2Identifier : ValueEither<CharacterID, BodyID> * SubShape2ID : SubShapeID * ContactPosition : Vector3 * ContactNormal : Vector3
    | CharacterContactRemoved of Character : CharacterVirtual * Character2Identifier : ValueEither<CharacterID, BodyID> * SubShape2ID : SubShapeID

module private JoltApiFixes =

    /// Binds JPH_CharacterVirtual_StickToFloor directly since JoltPhysicsSharp passes its layer by pointer rather
    /// than by value, crashing.
    [<DllImport "joltc">]
    extern [<return: MarshalAs (UnmanagedType.U1)>] bool JPH_CharacterVirtual_StickToFloor
        (nativeint character, Vector3& stepDown, uint layer, nativeint system, nativeint bodyFilter, nativeint shapeFilter)

    /// Binds JPH_CompoundShape_GetNumSubShapes since JoltPhysicsSharp doesn't expose it.
    [<DllImport "joltc">]
    extern uint JPH_CompoundShape_GetNumSubShapes (nativeint shape)

    /// Binds JPH_CompoundShape_GetSubShapeIndexFromID since JoltPhysicsSharp doesn't expose it.
    [<DllImport "joltc">]
    extern uint JPH_CompoundShape_GetSubShapeIndexFromID (nativeint shape, uint subShapeID, uint& remainder)

    /// Binds JPH_CompoundShape_GetSubShape since JoltPhysicsSharp doesn't expose it.
    [<DllImport "joltc">]
    extern void JPH_CompoundShape_GetSubShape
        (nativeint shape, uint index, nativeint& subShape, nativeint positionCOM, nativeint rotation, uint& userData)

type [<Struct>] private CharacterUserData =
    { CharacterBodyId : BodyId
      CharacterCollisionGroup : int
      CharacterCollisionCategories : uint64
      CharacterCollisionMask : uint64
      CharacterGravity : Gravity
      CharacterProperties : StairSteppingCharacterProperties
      CharacterGroundVelocity : Vector3 }

type [<Struct; CustomEquality; NoComparison>] private BodyContactEvent =
    | BodyContactAdded of BodyID : BodyID * Body2ID : BodyID * ContactNormal : Vector3
    | BodyContactRemoved of BodyID : BodyID * Body2ID : BodyID
    override this.Equals (that : obj) =
        match that with
        | :? BodyContactEvent as that ->
            match this, that with
            | BodyContactAdded (bodyID, body2ID, contactNormal), BodyContactAdded (bodyID2, body2ID2, contactNormal2) ->
                bodyID.ID = bodyID2.ID && body2ID.ID = body2ID2.ID && contactNormal = contactNormal2
            | BodyContactRemoved (bodyID, body2ID), BodyContactRemoved (bodyID2, body2ID2) ->
                bodyID.ID = bodyID2.ID && body2ID.ID = body2ID2.ID
            | _ -> false
        | _ -> false
    override this.GetHashCode () =
        match this with
        | BodyContactAdded (bodyID, body2ID, contactNormal) ->
            int bodyID.ID ^^^ int body2ID.ID * 131 ^^^ contactNormal.GetHashCode ()
        | BodyContactRemoved (bodyID, body2ID) ->
            int bodyID.ID ^^^ int body2ID.ID * 131

type [<Struct>] private BodyUserData =
    { BodyId : BodyId
      BodyEnabled : bool
      BodyCollisionGroup : int
      BodyCollisionCategories : uint64
      BodyCollisionMask : uint64 }

type private VehicleTireState =
    { VehicleController : WheeledVehicleController // NOTE: held so its tire callback stays registered.
      VehicleWheelSlips : Vector2 array } // the greatest longitudinal and lateral slip of each wheel during a step

type [<Struct>] private BodyConstraintEvent =
    | BodyConstraintBreak of BodyJointId : BodyJointId * BreakingPoint : single * BreakingOverflow : single

type private BodyFilterLambda (predicateBodyID, predicateBody) as this =
    inherit BodyFilter ()
    do this.OwnsHandle <- true
    override this.ShouldCollide bodyID = predicateBodyID bodyID
    override this.ShouldCollideLocked body = predicateBody body

type private BodyDrawFilterLambda (predicateBody) as this =
    inherit BodyDrawFilter ()
    do this.OwnsHandle <- true
    override this.ShouldDraw body = predicateBody body

type [<CustomEquality; NoComparison>] private UnscaledPointsKey =
    { HashCode : int
      Vertices : Vector3 array }

    static member hash chs =
        chs.HashCode

    static member equals left right =
        left.HashCode = right.HashCode &&
        Enumerable.SequenceEqual (left.Vertices, right.Vertices)

    static member comparer =
        HashIdentity.FromFunctions UnscaledPointsKey.hash UnscaledPointsKey.equals

    static member make (vertices : Vector3 array) =
        let hashCode =
            hash vertices.Length ^^^
            (if vertices.Length > 0 then vertices[0].GetHashCode () else 0) ^^^
            (if vertices.Length > 0 then vertices[vertices.Length / 2].GetHashCode () else 0) ^^^
            (if vertices.Length > 0 then vertices[vertices.Length - 1].GetHashCode () else 0)
        { HashCode = hashCode
          Vertices = vertices }

    interface UnscaledPointsKey IEquatable with
        member this.Equals that =
            UnscaledPointsKey.equals this that

    override this.Equals that =
        match that with
        | :? UnscaledPointsKey as that -> UnscaledPointsKey.equals this that
        | _ -> false

    override this.GetHashCode () =
        this.HashCode

/// The Jolt implementation of PhysicsEngineRenderContext.
type JoltPhysicsEngineRenderContext =
    { EyeCenter : Vector3
      EyeFrustum : Frustum
      DebugRenderer : DebugRenderer
      DrawSettings : DrawSettings
      RenderDistanceMax : single
      HeightFieldsRendered : bool }
    interface PhysicsEngineRenderContext

/// The Jolt implementation of PhysicsEngine.
and [<ReferenceEquality>] JoltPhysicsEngine =
    private
        { PhysicsContext : PhysicsSystem
          PhysicsContextSettings : PhysicsSystemSettings // NOTE: need to hold on to this to keep its references valid.
          JobSystem : JobSystemThreadPool
          UnscaledPointsCache : Dictionary<UnscaledPointsKey, Vector3 array>
          CharacterVsCharacterCollision : CharacterVsCharacterCollisionSimple
          CharacterContactLock : obj
          CharacterContactEvents : CharacterContactEvent HashSet
          CharacterCollisions : Dictionary<CharacterVirtual, Dictionary<SubShapeID, Vector3>>
          CharacterUserData : Dictionary<CharacterID, CharacterUserData>
          Characters : Dictionary<BodyId, CharacterVirtual>
          VehicleConstraints : Dictionary<BodyId, VehicleConstraint>
          VehicleTireStates : Dictionary<BodyId, VehicleTireState>
          mutable BodyUnoptimizedCreationCount : int
          BodyContactLock : obj
          BodyContactEvents : BodyContactEvent HashSet
          BodyCollisionsGround : Dictionary<BodyId, Dictionary<BodyId, Vector3>>
          BodyCollisionsAll : Dictionary<BodyId, Dictionary<BodyId, Vector3>>
          BodyIntersections : Dictionary<BodyId, BodyId HashSet> // NOTE: includes characters and sensors.
          BodyUserData : Dictionary<BodyID, BodyUserData>
          Bodies : Dictionary<BodyId, BodyID>
          BodyTargets : Dictionary<BodyId, struct (Vector3 * Quaternion)>
          BodiesTargeted : BodyId HashSet
          CreateBodyJointMessages : Dictionary<BodyId, CreateBodyJointMessage List>
          BodyConstraintEvents : BodyConstraintEvent List
          BodyConstraintBreakingPoints : Dictionary<BodyJointId, single>
          BodyConstraints : Dictionary<BodyJointId, TwoBodyConstraint>
          BodyConstraintsBroken : BodyJointId HashSet
          BodyConstraintsSpringEnabled : BodyJointId HashSet
          IntegrationMessages : IntegrationMessage List }

    static member private sanitizeHeight (height : single) =
        let height' = max height 0.1f // prevent having near zero or negative height
        if height' <> height then Log.infoOnce ("Jolt physics engine received height too near or less than zero. Using " + scstring height' + " instead.")
        height'

    static member private sanitizeRadius (radius : single) =
        let radius' = max radius 0.1f // prevent having near zero or negative radius
        if radius' <> radius then Log.infoOnce ("Jolt physics engine received radius too near or less than zero. Using " + scstring radius' + " instead.")
        radius'

    static member private sanitizeExtent extent =
        let extent' = Vector3.Max (extent, v3Dup 0.1f) // prevent having near zero or negative extent
        if extent' <> extent then Log.infoOnce ("Jolt physics engine received extent too near or less than zero. Using " + scstring extent' + " instead.")
        extent'

    static member private sanitizeScale scale =
        let scale' = Vector3.Max (scale, v3Dup 0.0001f) // prevent having near zero or negative scale
        if scale' <> scale then Log.infoOnce ("Jolt physics engine received scale too near or less than zero. Using " + scstring scale' + " instead.")
        scale'

    static member private validateBodyShape (bodyShape : BodyShape) =
        match bodyShape.PropertiesOpt with
        | Some properties ->
            if not (BodyShapeProperties.validateUtilization3d properties) then
                Log.warnOnce "Invalid utilization of BodyShape.PropertiesOpt in JoltPhysicsEngine. Only BodyShapeProperties.BodyShapeIndex can be utilized in the context of Jolt physics."
        | None -> ()

    static member private addBodyIntersection (bodyId : BodyId) (body2Id : BodyId) physicsEngine =
        match physicsEngine.BodyIntersections.TryGetValue bodyId with
        | (true, intersections) -> intersections.Add body2Id |> ignore<bool>
        | (false, _) -> physicsEngine.BodyIntersections[bodyId] <- hashSetPlus HashIdentity.Structural [body2Id]

    static member private removeBodyIntersection (bodyId : BodyId) (body2Id : BodyId) physicsEngine =
        match physicsEngine.BodyIntersections.TryGetValue bodyId with
        | (true, intersections) ->
            intersections.Remove body2Id |> ignore<bool>
            if intersections.Count = 0 then physicsEngine.BodyIntersections.Remove bodyId |> ignore<bool>
        | (false, _) -> ()

    /// Remove a body's intersections both ways, since a destroyed body's contacts are never reported as removed (its
    /// user data is gone by then).
    static member private removeBodyIntersections (bodyId : BodyId) physicsEngine =
        match physicsEngine.BodyIntersections.TryGetValue bodyId with
        | (true, intersections) ->
            for body2Id in intersections do JoltPhysicsEngine.removeBodyIntersection body2Id bodyId physicsEngine
            physicsEngine.BodyIntersections.Remove bodyId |> ignore<bool>
        | (false, _) -> ()

    static member private handleBodyPenetration (bodyId : BodyId) (body2Id : BodyId) (contactNormal : Vector3) physicsEngine =

        // construct body penetration message
        let bodyPenetrationMessage =
            { BodyShapeSource = { BodyId = bodyId; BodyShapeIndex = 0 }
              BodyShapeTarget = { BodyId = body2Id; BodyShapeIndex = 0 }
              Normal = contactNormal }
        let integrationMessage = BodyPenetrationMessage bodyPenetrationMessage
        physicsEngine.IntegrationMessages.Add integrationMessage

        // track body intersections
        JoltPhysicsEngine.addBodyIntersection bodyId body2Id physicsEngine

        // track body ground collisions
        let theta = contactNormal.Dot Vector3.UnitY |> max -1.0f |> min 1.0f |> acos
        if theta <= Constants.Physics.GroundAngleMax && contactNormal.Y > 0.0f then
            match physicsEngine.BodyCollisionsGround.TryGetValue bodyId with
            | (true, collisions) -> collisions[body2Id] <- contactNormal
            | (false, _) -> physicsEngine.BodyCollisionsGround[bodyId] <- dictPlus HashIdentity.Structural [(body2Id, contactNormal)]
            
        // track body collisions
        match physicsEngine.BodyCollisionsAll.TryGetValue bodyId with
        | (true, collisions) -> collisions[body2Id] <- contactNormal
        | (false, _) -> physicsEngine.BodyCollisionsAll[bodyId] <- dictPlus HashIdentity.Structural [(body2Id, contactNormal)]

    static member private handleBodySeparation (bodyId : BodyId) (body2Id : BodyId) physicsEngine =

        // construct body separation message
        let bodySeparationMessage =
            { BodyShapeSource = { BodyId = bodyId; BodyShapeIndex = 0 }
              BodyShapeTarget = { BodyId = body2Id; BodyShapeIndex = 0 }}
        let integrationMessage = BodySeparationMessage bodySeparationMessage
        physicsEngine.IntegrationMessages.Add integrationMessage

        // track body intersections
        JoltPhysicsEngine.removeBodyIntersection bodyId body2Id physicsEngine

        // track body ground collisions
        match physicsEngine.BodyCollisionsGround.TryGetValue bodyId with
        | (true, collisions) ->
            collisions.Remove body2Id |> ignore<bool>
            if collisions.Count = 0 then physicsEngine.BodyCollisionsGround.Remove bodyId |> ignore<bool>
        | (false, _) -> ()

        // track body collisions
        match physicsEngine.BodyCollisionsAll.TryGetValue bodyId with
        | (true, collisions) ->
            collisions.Remove body2Id |> ignore<bool>
            if collisions.Count = 0 then physicsEngine.BodyCollisionsGround.Remove bodyId |> ignore<bool>
        | (false, _) -> ()

    static member private handleCharacterPenetration (bodyId : BodyId) (body2Id : BodyId) (contactNormal : Vector3) physicsEngine =
        let bodyPenetrationMessage =
            { BodyShapeSource = { BodyId = bodyId; BodyShapeIndex = 0 }
              BodyShapeTarget = { BodyId = body2Id; BodyShapeIndex = 0 }
              Normal = contactNormal }
        let integrationMessage = BodyPenetrationMessage bodyPenetrationMessage
        physicsEngine.IntegrationMessages.Add integrationMessage
        JoltPhysicsEngine.addBodyIntersection bodyId body2Id physicsEngine

    static member private handleCharacterSeparation (bodyId : BodyId) (body2Id : BodyId) physicsEngine =
        let bodySeparationMessage =
            { BodyShapeSource = { BodyId = bodyId; BodyShapeIndex = 0 }
              BodyShapeTarget = { BodyId = body2Id; BodyShapeIndex = 0 }}
        let integrationMessage = BodySeparationMessage bodySeparationMessage
        physicsEngine.IntegrationMessages.Add integrationMessage
        JoltPhysicsEngine.removeBodyIntersection bodyId body2Id physicsEngine

    /// Store the body shape index of a body's sole shape as its body shape's user data since Jolt creates a compound
    /// shape of one sub-shape as just that sub-shape, losing the sub-shape's user data.
    static member private setBodyShapeUserData (bodyProperties : BodyProperties) (shape : Shape) =
        if shape.Type <> ShapeType.Compound then
            let rec tryGetBodyShapeIndex (bodyShape : BodyShape) =
                match bodyShape with
                | EmptyShape -> None
                | BodyShapes [bodyShape] -> tryGetBodyShapeIndex bodyShape
                | BodyShapes _ -> None
                | _ ->
                    match bodyShape.PropertiesOpt with
                    | Some properties -> Some properties.BodyShapeIndex
                    | None -> Some bodyProperties.BodyIndex
            let bodyShapeIndex = tryGetBodyShapeIndex bodyProperties.BodyShape |> Option.defaultValue Constants.Physics.InternalIndex
            shape.UserData <- uint64 (uint32 bodyShapeIndex)

    /// Recover the user-defined body shape index of the part of the given body that a sub-shape id refers to, which
    /// is stored as the user data of the sub-shape of the body's compound shape, or of the body's shape otherwise.
    static member private getBodyShapeIndex (body : Body) (subShapeID : uint) =
        let shape = body.Shape
        if shape.Type = ShapeType.Compound then
            let mutable remainder = 0u
            let index = JoltApiFixes.JPH_CompoundShape_GetSubShapeIndexFromID (shape.Handle, subShapeID, &remainder)
            if index < JoltApiFixes.JPH_CompoundShape_GetNumSubShapes shape.Handle then
                let mutable subShape = 0n
                let mutable userData = 0u
                JoltApiFixes.JPH_CompoundShape_GetSubShape (shape.Handle, index, &subShape, 0n, 0n, &userData)
                int userData
            else Constants.Physics.InternalIndex
        else int (uint32 shape.UserData)

    static member private tryCreateShape (shape : BodyShape) =
        match shape with
        | EmptyShape ->
            None
        | BoxShape boxShape ->
            let extent = boxShape.Size |> JoltPhysicsEngine.sanitizeExtent
            let halfExtent = extent * 0.5f
            use shapeSettings = new BoxShapeSettings (&halfExtent)
            let shape = new BoxShape (shapeSettings)
            Some (shape :> ConvexShape, boxShape.TransformOpt)
        | SphereShape sphereShape ->
            let radius = sphereShape.Radius |> JoltPhysicsEngine.sanitizeRadius
            use shapeSettings = new SphereShapeSettings (radius)
            let shape = new SphereShape (shapeSettings)
            Some (shape :> ConvexShape, sphereShape.TransformOpt)
        | CapsuleShape capsuleShape ->
            let height = capsuleShape.Height |> JoltPhysicsEngine.sanitizeHeight
            let halfHeight = height * 0.5f
            let radius = capsuleShape.Radius |> JoltPhysicsEngine.sanitizeRadius
            use shapeSettings = new CapsuleShapeSettings (halfHeight, radius)
            let shape = new CapsuleShape (shapeSettings)
            Some (shape :> ConvexShape, capsuleShape.TransformOpt)
        | BoxRoundedShape boxRoundedShape ->
            Log.info "Rounded box not yet implemented via JoltPhysicsEngine; creating a normal box instead."
            let boxShape = { Size = boxRoundedShape.Size; TransformOpt = boxRoundedShape.TransformOpt; PropertiesOpt = boxRoundedShape.PropertiesOpt }
            JoltPhysicsEngine.tryCreateShape (Nu.BoxShape boxShape)
        | EdgeShape _ ->
            None
        | ContourShape _ ->
            None
        | PointsShape _ ->
            None // TODO: implement.
        | GeometryShape _ ->
            None // TODO: implement.
        | StaticModelShape _ ->
            None // TODO: implement?
        | StaticModelSurfaceShape _ ->
            None // TODO: implement?
        | TerrainShape _ ->
            None
        | BodyShapes _ ->
            None // TODO: implement?

    static member private configureShapeDensity (bodyProperties : BodyProperties) (shapeSettings : ConvexShapeSettings) =
        match bodyProperties.Substance with
        | Density density -> shapeSettings.Density <- density
        | Mass _ -> () // the body's mass is given instead, its shapes' densities only distributing it

    // the mass properties of a body of the given substance and shape, as Jolt calculates them from the shape's convex
    // parts, or for a shape without any (Jolt can't calculate mass properties for meshes and height fields), as for a
    // solid box filling the shape's bounds
    static member private computeMassProperties (substance : Substance) (shape : Shape) =
        let mutable massProperties = shape.MassProperties
        if massProperties.Mass <= 0.0f then
            let mutable size = Vector3.Max (shape.LocalBounds.Max - shape.LocalBounds.Min, v3Dup 0.01f)
            let density = match substance with Density density -> density | Mass _ -> 1.0f
            massProperties.SetMassAndInertiaOfSolidBox (&size, density)
        match substance with
        | Mass mass -> massProperties.ScaleToMass mass
        | Density _ -> ()
        massProperties

    static member private attachBoxShape (bodyProperties : BodyProperties) (boxShape : Nu.BoxShape) (scShapeSettings : StaticCompoundShapeSettings) =
        let extent = boxShape.Size |> JoltPhysicsEngine.sanitizeExtent
        let halfExtent = extent * 0.5f
        use shapeSettings = new BoxShapeSettings (&halfExtent)
        JoltPhysicsEngine.configureShapeDensity bodyProperties shapeSettings
        let struct (center, rotation) =
            match boxShape.TransformOpt with
            | Some transform -> struct (transform.Translation, transform.Rotation)
            | None -> (v3Zero, quatIdentity)
        use shapeSettings =
            match boxShape.TransformOpt with
            | Some transform ->
                let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
            | None when bodyProperties.Scale <> v3One ->
                let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale)
            | None -> shapeSettings
        let bodyShapeId = match boxShape.PropertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
        scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachSphereShape (bodyProperties : BodyProperties) (sphereShape : Nu.SphereShape) (scShapeSettings : StaticCompoundShapeSettings) =
        let radius = sphereShape.Radius |> JoltPhysicsEngine.sanitizeRadius
        use shapeSettings = new SphereShapeSettings (radius)
        JoltPhysicsEngine.configureShapeDensity bodyProperties shapeSettings
        let struct (center, rotation) =
            match sphereShape.TransformOpt with
            | Some transform -> struct (transform.Translation, transform.Rotation)
            | None -> (v3Zero, quatIdentity)
        use shapeSettings =
            match sphereShape.TransformOpt with
            | Some transform ->
                let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
            | None when bodyProperties.Scale <> v3One ->
                let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale)
            | None -> shapeSettings
        let bodyShapeId = match sphereShape.PropertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
        scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachCapsuleShape (bodyProperties : BodyProperties) (capsuleShape : Nu.CapsuleShape) (scShapeSettings : StaticCompoundShapeSettings) =
        let height = capsuleShape.Height |> JoltPhysicsEngine.sanitizeHeight
        let halfHeight = height * 0.5f
        let radius = capsuleShape.Radius |> JoltPhysicsEngine.sanitizeRadius
        use shapeSettings = new CapsuleShapeSettings (halfHeight, radius)
        JoltPhysicsEngine.configureShapeDensity bodyProperties shapeSettings
        let struct (center, rotation) =
            match capsuleShape.TransformOpt with
            | Some transform -> struct (transform.Translation, transform.Rotation)
            | None -> (v3Zero, quatIdentity)
        use shapeSettings =
            match capsuleShape.TransformOpt with
            | Some transform ->
                let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
            | None when bodyProperties.Scale <> v3One ->
                let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale)
            | None -> shapeSettings
        let bodyShapeId = match capsuleShape.PropertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
        scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachBoxRoundedShape (bodyProperties : BodyProperties) (boxRoundedShape : Nu.BoxRoundedShape) (scShapeSettings : StaticCompoundShapeSettings) =
        Log.info "Rounded box not yet implemented via JoltPhysicsEngine; creating a normal box instead."
        let boxShape = { Size = boxRoundedShape.Size; TransformOpt = boxRoundedShape.TransformOpt; PropertiesOpt = boxRoundedShape.PropertiesOpt }
        JoltPhysicsEngine.attachBoxShape bodyProperties boxShape scShapeSettings

    static member private attachEdgeShape (bodyProperties : BodyProperties) (edgeShape : Nu.EdgeShape) (scShapeSettings : StaticCompoundShapeSettings) =
        // TODO: implement this.
        Log.warnOnce "Jolt edge shapes are currently unsupported. Degrading to a convex points shape."
        JoltPhysicsEngine.attachPointsShape bodyProperties { Points = [|edgeShape.Start; edgeShape.Stop|]; Profile = Convex; TransformOpt = edgeShape.TransformOpt; PropertiesOpt = edgeShape.PropertiesOpt } scShapeSettings

    static member private attachContourShape (bodyProperties : BodyProperties) (contourShape : Nu.ContourShape) (scShapeSettings : StaticCompoundShapeSettings) =
        // TODO: implement this. Untested AI attempt at implementation: https://github.com/bryanedds/Nu/pull/1113/commits/082ff7db1b05d691ebc6776ad32dd8965e7bbe4d#diff-7be7db6f2992557124644202960c26adb7192d0fb54ccacb3dcfc7b8d1a49deb
        Log.warnOnce "Jolt contour shapes are currently unsupported. Degrading to a convex points shape."
        JoltPhysicsEngine.attachPointsShape bodyProperties { Points = contourShape.Links; Profile = Convex; TransformOpt = contourShape.TransformOpt; PropertiesOpt = contourShape.PropertiesOpt } scShapeSettings

    static member private attachBodyConvexHullShape (bodyProperties : BodyProperties) (points : Vector3 array) (transformOpt : Affine option) (propertiesOpt : BodyShapeProperties option) (scShapeSettings : StaticCompoundShapeSettings) (physicsEngine : JoltPhysicsEngine) =
        let unscaledPointsKey = UnscaledPointsKey.make points
        let (optimized, unscaledPoints) =
            match physicsEngine.UnscaledPointsCache.TryGetValue unscaledPointsKey with
            | (true, unscaledVertices) -> (true, unscaledVertices)
            | (false, _) -> (false, points)
        let unscaledPoints =
            if not optimized then
                use hull = new BulletSharp.ConvexHullShape (unscaledPoints)
                hull.OptimizeConvexHull ()
                let unscaledPoints =
                    match hull.UnscaledPoints with
                    | null -> [|v3Zero|] // guarding against null
                    | unscaledPoints -> unscaledPoints |> Seq.map (fun p -> v3 p.X p.Y p.Z) |> Array.ofSeq
                physicsEngine.UnscaledPointsCache.Add (unscaledPointsKey, unscaledPoints)
                unscaledPoints
            else unscaledPoints
        use shapeSettings = new ConvexHullShapeSettings (unscaledPoints)
        JoltPhysicsEngine.configureShapeDensity bodyProperties shapeSettings
        let struct (center, rotation) =
            match transformOpt with
            | Some transform -> struct (transform.Translation, transform.Rotation)
            | None -> (v3Zero, quatIdentity)
        let shapeSettings =
            match transformOpt with
            | Some transform ->
                let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
            | None when bodyProperties.Scale <> v3One ->
                let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale)
            | None -> shapeSettings
        use shapeSettings = shapeSettings
        let bodyShapeId = match propertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
        scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachBodyBvhTriangles (bodyProperties : BodyProperties) (vertices : Vector3 array) (transformOpt : Affine option) (propertiesOpt : BodyShapeProperties option) (scShapeSettings : StaticCompoundShapeSettings) =
        if vertices.Length = 0 || vertices.Length % 3 <> 0 then
            Log.infoOnce ("Ignoring Jolt triangle mesh with incomplete or empty " + nameof vertices + ".")
        else
            // Jolt copies the span into native storage in the constructor. Avoid
            // one temporary array per triangle when admitting streamed meshes.
            let count = vertices.Length / 3
            let pool = System.Buffers.ArrayPool<Triangle>.Shared
            let triangles = pool.Rent count
            use shapeSettings =
                try for i in 0 .. dec count do
                        let j = i * 3
                        triangles[i] <- Triangle (&vertices[j], &vertices[j+1], &vertices[j+2])
                    new MeshShapeSettings (triangles.AsSpan (0, count))
                finally pool.Return triangles
            shapeSettings.Sanitize ()
            let struct (center, rotation) =
                match transformOpt with
                | Some transform -> struct (transform.Translation, transform.Rotation)
                | None -> (v3Zero, quatIdentity)
            let shapeSettings =
                match transformOpt with
                | Some transform ->
                    let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                    new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
                | None when bodyProperties.Scale <> v3One ->
                    let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                    new ScaledShapeSettings (shapeSettings, &shapeScale)
                | None -> shapeSettings
            use shapeSettings = shapeSettings
            let bodyShapeId = match propertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
            scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachBodyBoundsShape (bodyProperties : BodyProperties) (points : Vector3 array) (transformOpt : Affine option) (propertiesOpt : BodyShapeProperties option) (scShapeSettings : StaticCompoundShapeSettings) =
        let bounds = Box3.Enclose points
        use shapeSettings = new ConvexHullShapeSettings (bounds.Corners)
        JoltPhysicsEngine.configureShapeDensity bodyProperties shapeSettings
        let struct (center, rotation) =
            match transformOpt with
            | Some transform -> struct (transform.Translation, transform.Rotation)
            | None -> (v3Zero, quatIdentity)
        let shapeSettings =
            match transformOpt with
            | Some transform ->
                let shapeScale = bodyProperties.Scale * transform.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale) : ShapeSettings
            | None when bodyProperties.Scale <> v3One ->
                let shapeScale = bodyProperties.Scale |> JoltPhysicsEngine.sanitizeScale
                new ScaledShapeSettings (shapeSettings, &shapeScale)
            | None -> shapeSettings
        use shapeSettings = shapeSettings
        let bodyShapeId = match propertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
        scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)

    static member private attachPointsShape (bodyProperties : BodyProperties) (pointsShape : PointsShape) (scShapeSettings : StaticCompoundShapeSettings) physicsEngine =
        match pointsShape.Profile with
        | Convex -> JoltPhysicsEngine.attachBodyConvexHullShape bodyProperties pointsShape.Points pointsShape.TransformOpt pointsShape.PropertiesOpt scShapeSettings physicsEngine
        | Concave ->
            Log.warnOnce "Creating body bvh triangles with PointsShape; PointsShape generally specifies individual points rather than triangulated vertices, so unintended behavior may arise."
            JoltPhysicsEngine.attachBodyBvhTriangles bodyProperties pointsShape.Points pointsShape.TransformOpt pointsShape.PropertiesOpt scShapeSettings
        | Bounds -> JoltPhysicsEngine.attachBodyBoundsShape bodyProperties pointsShape.Points pointsShape.TransformOpt pointsShape.PropertiesOpt scShapeSettings

    static member private attachGeometryShape bodyProperties (geometryShape : GeometryShape) scShapeSettings physicsEngine =
        match geometryShape.Profile with
        | Convex -> JoltPhysicsEngine.attachBodyConvexHullShape bodyProperties geometryShape.Vertices geometryShape.TransformOpt geometryShape.PropertiesOpt scShapeSettings physicsEngine
        | Concave -> JoltPhysicsEngine.attachBodyBvhTriangles bodyProperties geometryShape.Vertices geometryShape.TransformOpt geometryShape.PropertiesOpt scShapeSettings
        | Bounds -> JoltPhysicsEngine.attachBodyBoundsShape bodyProperties geometryShape.Vertices geometryShape.TransformOpt geometryShape.PropertiesOpt scShapeSettings

    static member private attachStaticModelShape (bodyProperties : BodyProperties) (staticModelShape : StaticModelShape) (scShapeSettings : StaticCompoundShapeSettings) physicsEngine =
        match Metadata.tryGetStaticModelMetadata staticModelShape.StaticModel with
        | ValueSome staticModel ->
            for i in 0 .. dec staticModel.Surfaces.Length do
                let surface = staticModel.Surfaces[i]
                let transform =
                    match staticModelShape.TransformOpt with
                    | Some transform ->
                        Affine.make
                            (transform.Translation.Transform surface.SurfaceMatrix)
                            (transform.Rotation * surface.SurfaceMatrix.Rotation)
                            (transform.Scale.Transform surface.SurfaceMatrix)
                    | None -> Affine.makeFromMatrix surface.SurfaceMatrix
                let staticModelSurfaceShape = { StaticModel = staticModelShape.StaticModel; SurfaceIndex = i; Profile = staticModelShape.Profile; TransformOpt = Some transform; PropertiesOpt = staticModelShape.PropertiesOpt }
                match Metadata.tryGetStaticModelMetadata staticModelSurfaceShape.StaticModel with
                | ValueSome staticModel ->
                    if  staticModelSurfaceShape.SurfaceIndex > -1 &&
                        staticModelSurfaceShape.SurfaceIndex < staticModel.Surfaces.Length then
                        let geometry = staticModel.Surfaces[staticModelSurfaceShape.SurfaceIndex].PhysicallyBasedGeometry
                        let transformOpt = staticModelSurfaceShape.TransformOpt
                        let propertiesOpt = staticModelSurfaceShape.PropertiesOpt
                        match staticModelSurfaceShape.Profile with
                        | Convex -> JoltPhysicsEngine.attachBodyConvexHullShape bodyProperties geometry.Vertices transformOpt propertiesOpt scShapeSettings physicsEngine
                        | Concave -> JoltPhysicsEngine.attachBodyBvhTriangles bodyProperties geometry.Triangles transformOpt propertiesOpt scShapeSettings
                        | Bounds -> JoltPhysicsEngine.attachBodyBoundsShape bodyProperties geometry.Vertices transformOpt propertiesOpt scShapeSettings
                | ValueNone -> ()
        | ValueNone -> ()

    static member private attachStaticModelShapeSurface (bodyProperties : BodyProperties) (staticModelSurfaceShape : StaticModelSurfaceShape) (scShapeSettings : StaticCompoundShapeSettings) physicsEngine =
        match Metadata.tryGetStaticModelMetadata staticModelSurfaceShape.StaticModel with
        | ValueSome staticModel ->
            if  staticModelSurfaceShape.SurfaceIndex > -1 &&
                staticModelSurfaceShape.SurfaceIndex < staticModel.Surfaces.Length then
                let surface = staticModel.Surfaces[staticModelSurfaceShape.SurfaceIndex]
                let geometry = surface.PhysicallyBasedGeometry
                let transformOpt = staticModelSurfaceShape.TransformOpt
                let propertiesOpt = staticModelSurfaceShape.PropertiesOpt
                match staticModelSurfaceShape.Profile with
                | Convex -> JoltPhysicsEngine.attachBodyConvexHullShape bodyProperties geometry.Vertices transformOpt propertiesOpt scShapeSettings physicsEngine
                | Concave -> JoltPhysicsEngine.attachBodyBvhTriangles bodyProperties geometry.Triangles transformOpt propertiesOpt scShapeSettings
                | Bounds -> JoltPhysicsEngine.attachBodyBoundsShape bodyProperties geometry.Vertices transformOpt propertiesOpt scShapeSettings
        | ValueNone -> ()

    static member private attachTerrainShape (bodyProperties : BodyProperties) (terrainShape : TerrainShape) (scShapeSettings : StaticCompoundShapeSettings) =
        match HeightMap.tryGetMetadata Metadata.tryGetFilePath terrainShape.Bounds v2One terrainShape.HeightMap with
        | ValueSome heightMapMetadata ->
            if heightMapMetadata.Resolution = terrainShape.Resolution then
                if terrainShape.Resolution.X = terrainShape.Resolution.Y then
                    let heights = Array.zeroCreate heightMapMetadata.HeightsNormalized.Length
                    for i in 0 .. dec heightMapMetadata.HeightsNormalized.Length do
                        heights[i] <- heightMapMetadata.HeightsNormalized[i] * terrainShape.Bounds.Height
                    let struct (center, rotation) =
                        match terrainShape.TransformOpt with
                        | Some transform -> struct (transform.Translation, transform.Rotation)
                        | None -> (v3Zero, quatIdentity)
                    let size = v3 terrainShape.Bounds.Width terrainShape.Bounds.Height terrainShape.Bounds.Depth
                    let size = match terrainShape.TransformOpt with Some transform -> transform.Scale * size | None -> size
                    let offset = size * -0.5f
                    let tileSize = v3 (size.X / single (dec terrainShape.Resolution.X)) (size.Y / terrainShape.Bounds.Height) (size.Z / single (dec terrainShape.Resolution.Y))
                    use shapeSettings = new HeightFieldShapeSettings (heights.AsSpan (), &offset, &tileSize, uint terrainShape.Resolution.X)
                    let bodyShapeId = match terrainShape.PropertiesOpt with Some properties -> properties.BodyShapeIndex | None -> bodyProperties.BodyIndex
                    scShapeSettings.AddShape (&center, &rotation, shapeSettings, uint bodyShapeId)
                else Log.error ("Jolt Physics does not support non-square terrain resolution " + scstring terrainShape.Resolution + ".")
            else Log.error "Terrain shape resolution mismatch."
        | ValueNone -> ()

    static member private attachBodyShapes bodyProperties bodyShapes scShapeSettings physicsEngine =
        for bodyShape in bodyShapes do
            JoltPhysicsEngine.attachBodyShape bodyProperties bodyShape scShapeSettings physicsEngine

    static member private attachBodyShape bodyProperties bodyShape scShapeSettings physicsEngine =
        JoltPhysicsEngine.validateBodyShape bodyShape
        match bodyShape with
        | EmptyShape -> ()
        | BoxShape boxShape -> JoltPhysicsEngine.attachBoxShape bodyProperties boxShape scShapeSettings
        | SphereShape sphereShape -> JoltPhysicsEngine.attachSphereShape bodyProperties sphereShape scShapeSettings
        | CapsuleShape capsuleShape -> JoltPhysicsEngine.attachCapsuleShape bodyProperties capsuleShape scShapeSettings
        | BoxRoundedShape boxRoundedShape -> JoltPhysicsEngine.attachBoxRoundedShape bodyProperties boxRoundedShape scShapeSettings
        | EdgeShape edgeShape -> JoltPhysicsEngine.attachEdgeShape bodyProperties edgeShape scShapeSettings physicsEngine
        | ContourShape chainShape -> JoltPhysicsEngine.attachContourShape bodyProperties chainShape scShapeSettings physicsEngine
        | PointsShape pointsShape -> JoltPhysicsEngine.attachPointsShape bodyProperties pointsShape scShapeSettings physicsEngine
        | GeometryShape geometryShape -> JoltPhysicsEngine.attachGeometryShape bodyProperties geometryShape scShapeSettings physicsEngine
        | StaticModelShape staticModelShape -> JoltPhysicsEngine.attachStaticModelShape bodyProperties staticModelShape scShapeSettings physicsEngine
        | StaticModelSurfaceShape staticModelSurfaceShape -> JoltPhysicsEngine.attachStaticModelShapeSurface bodyProperties staticModelSurfaceShape scShapeSettings physicsEngine
        | TerrainShape terrainShape -> JoltPhysicsEngine.attachTerrainShape bodyProperties terrainShape scShapeSettings
        | BodyShapes bodyShapes -> JoltPhysicsEngine.attachBodyShapes bodyProperties bodyShapes scShapeSettings physicsEngine

    static member private createBodyNonCharacter layer motionType (shapeSettings : ShapeSettings) (bodyId : BodyId) (bodyProperties : BodyProperties) (physicsEngine : JoltPhysicsEngine) =
        use shape = shapeSettings.Create ()
        use mutable bodyCreationSettings = new BodyCreationSettings (shape, &bodyProperties.Center, &bodyProperties.Rotation, motionType, layer)
        bodyCreationSettings.AllowSleeping <- bodyProperties.SleepingAllowed
        bodyCreationSettings.Friction <- bodyProperties.Friction
        bodyCreationSettings.Restitution <- bodyProperties.Restitution
        bodyCreationSettings.LinearVelocity <- bodyProperties.LinearVelocity
        bodyCreationSettings.LinearDamping <- bodyProperties.LinearDamping
        bodyCreationSettings.AngularVelocity <- bodyProperties.AngularVelocity
        bodyCreationSettings.AngularDamping <- bodyProperties.AngularDamping
        bodyCreationSettings.AllowedDOFs <-
            (if bodyProperties.AngularFactor.X <> 0.0f then AllowedDOFs.RotationX else enum<_> 0) |||
            (if bodyProperties.AngularFactor.Y <> 0.0f then AllowedDOFs.RotationY else enum<_> 0) |||
            (if bodyProperties.AngularFactor.Z <> 0.0f then AllowedDOFs.RotationZ else enum<_> 0) |||
            AllowedDOFs.TranslationX ||| AllowedDOFs.TranslationY ||| AllowedDOFs.TranslationZ
        bodyCreationSettings.MassPropertiesOverride <- JoltPhysicsEngine.computeMassProperties bodyProperties.Substance shape
        bodyCreationSettings.OverrideMassProperties <- OverrideMassProperties.MassAndInertiaProvided
        bodyCreationSettings.GravityFactor <-
            match bodyProperties.Gravity with
            | GravityWorld -> 1.0f
            | GravityOverride gravity ->
                Log.warnOnce "Gravity override is unsupported in JoltPhysicsEngine; interpreting as a scale by magnitude instead."
                gravity.Magnitude
            | GravityScale scale -> scale
            | GravityIgnore -> 0.0f
        bodyCreationSettings.MotionQuality <-
            match bodyProperties.CollisionDetection with
            | Discrete -> MotionQuality.Discrete
            | Continuous -> MotionQuality.LinearCast
        bodyCreationSettings.IsSensor <- bodyProperties.Sensor
        let body = physicsEngine.PhysicsContext.BodyInterface.CreateBody bodyCreationSettings
        JoltPhysicsEngine.setBodyShapeUserData bodyProperties body.Shape
        let bodyUserData =
            { BodyId = bodyId
              BodyEnabled = bodyProperties.Enabled
              BodyCollisionGroup = bodyProperties.CollisionGroup
              BodyCollisionCategories = bodyProperties.CollisionCategories
              BodyCollisionMask = bodyProperties.CollisionMask }
        physicsEngine.PhysicsContext.BodyInterface.AddBody (&body, if bodyProperties.Enabled then Activation.Activate else Activation.DontActivate)
        physicsEngine.BodyUserData.Add (body.ID, bodyUserData)
        physicsEngine.Bodies.Add (bodyId, body.ID)
        (bodyId, body)

    static member private inferBodyType bodyId physicsEngine =
        match physicsEngine.Bodies.TryGetValue bodyId with
        | (true, body) ->
            match physicsEngine.PhysicsContext.BodyInterface.GetMotionType &body with
            | MotionType.Static -> Static
            | MotionType.Kinematic ->
                if physicsEngine.Characters.ContainsKey bodyId
                then KinematicCharacter
                else Kinematic
            | MotionType.Dynamic ->
                if physicsEngine.Characters.ContainsKey bodyId
                then DynamicCharacter
                else Dynamic
            | _ -> failwithumf ()
        | (false, _) ->
            match physicsEngine.VehicleConstraints.TryGetValue bodyId with
            | (true, _) -> Vehicle
            | (false, _) -> failwithumf ()

    static member private computeObjectLayer bodyEnabled (bodyType : Nu.BodyType) =
        if bodyEnabled then
            if bodyType.IsStatic
            then Constants.Physics.ObjectLayerNonMoving
            else Constants.Physics.ObjectLayerMoving
        else Constants.Physics.ObjectLayerDisabled

    static member private computeMotionType bodyEnabled (bodyType : Nu.BodyType) =
        match bodyType with
        | Static -> MotionType.Static
        | Kinematic -> if bodyEnabled then MotionType.Kinematic else MotionType.Static
        | KinematicCharacter -> if bodyEnabled then MotionType.Kinematic else MotionType.Static
        | Dynamic -> if bodyEnabled then MotionType.Dynamic else MotionType.Static
        | DynamicCharacter -> if bodyEnabled then MotionType.Dynamic else MotionType.Static
        | Vehicle -> if bodyEnabled then MotionType.Dynamic else MotionType.Static

    static member private computeRepresentationType (bodyType : Nu.BodyType) characterProperties vehicleProperties =
        match bodyType with
        | Static -> Choice1Of3 ()
        | Kinematic -> Choice1Of3 ()
        | KinematicCharacter -> Choice2Of3 characterProperties
        | Dynamic -> Choice1Of3 ()
        | DynamicCharacter -> Choice2Of3 characterProperties
        | Vehicle ->
            match vehicleProperties with
            | VehiclePropertiesJolt wheeledVehicleProperties -> Choice3Of3 wheeledVehicleProperties
            | _ -> Choice1Of3 ()

    static member private createLinearCurve (points : Vector2 array) =
        let curve = new LinearCurve ()
        for point in points do curve.AddPoint (point.X, point.Y)
        curve

    static member private createVehicleConstraintSettings (properties : WheeledVehicleProperties) =

        // wheels config
        let wheelSettings =
            [|for wheel in properties.VehicleWheels do
                let settings = new WheelSettingsWV ()
                settings.Position <- wheel.WheelPosition
                match wheel.WheelSuspensionForcePointOpt with
                | Some suspensionForcePoint ->
                    settings.EnableSuspensionForcePoint <- true
                    settings.SuspensionForcePoint <- suspensionForcePoint
                | None -> settings.EnableSuspensionForcePoint <- false
                settings.SuspensionDirection <- wheel.WheelSuspensionDirection
                settings.SteeringAxis <- wheel.WheelSteeringAxis
                settings.WheelUp <- wheel.WheelUp
                settings.WheelForward <- wheel.WheelForward
                settings.SuspensionMinLength <- wheel.WheelSuspensionMinLength
                settings.SuspensionMaxLength <- wheel.WheelSuspensionMaxLength
                settings.SuspensionPreloadLength <- wheel.WheelSuspensionPreloadLength
                let mutable spring = settings.SuspensionSpring
                match wheel.WheelSuspensionSpring with
                | FrequencyAndDampingSpring (frequency, damping) ->
                    spring.Mode <- SpringMode.FrequencyAndDamping
                    spring.FrequencyOrStiffness <- frequency
                    spring.Damping <- damping
                | StiffnessAndDampingSpring (stiffness, damping) ->
                    spring.Mode <- SpringMode.StiffnessAndDamping
                    spring.FrequencyOrStiffness <- stiffness
                    spring.Damping <- damping
                settings.SuspensionSpring <- spring
                settings.Radius <- wheel.WheelRadius
                settings.Width <- wheel.WheelWidth
                settings.Inertia <- wheel.WheelInertia
                settings.MaxSteerAngle <- wheel.WheelMaxSteerAngle
                settings.LongitudinalFriction <- JoltPhysicsEngine.createLinearCurve wheel.WheelLongitudinalFriction
                settings.LateralFriction <- JoltPhysicsEngine.createLinearCurve wheel.WheelLateralFriction
                settings.MaxBrakeTorque <- wheel.WheelMaxBrakeTorque
                settings.MaxHandBrakeTorque <- wheel.WheelMaxHandBrakeTorque
                settings :> WheelSettings|]

        // controller config
        let controllerSettings = new WheeledVehicleControllerSettings ()
        let mutable engineSettings = controllerSettings.Engine
        let engine = properties.VehicleEngine
        engineSettings.MaxTorque <- engine.EngineMaxTorque
        engineSettings.MinRPM <- engine.EngineMinRpm
        engineSettings.MaxRPM <- engine.EngineMaxRpm
        engineSettings.NormalizedTorque <- JoltPhysicsEngine.createLinearCurve engine.EngineNormalizedTorque
        engineSettings.Inertia <- engine.EngineInertia
        engineSettings.AngularDamping <- engine.EngineAngularDamping
        controllerSettings.Engine <- engineSettings
        let transmissionSettings = controllerSettings.Transmission
        let transmission = properties.VehicleTransmission
        transmissionSettings.Mode <-
            match transmission.TransmissionMode with
            | AutomaticTransmission -> TransmissionMode.Auto
            | ManualTransmission -> TransmissionMode.Manual
        transmissionSettings.GearRatios <- Span<single> transmission.TransmissionGearRatios
        transmissionSettings.ReverseGearRatios <- Span<single> transmission.TransmissionReverseGearRatios
        transmissionSettings.SwitchTime <- transmission.TransmissionSwitchTime
        transmissionSettings.ClutchReleaseTime <- transmission.TransmissionClutchReleaseTime
        transmissionSettings.SwitchLatency <- transmission.TransmissionSwitchLatency
        transmissionSettings.ShiftUpRPM <- transmission.TransmissionShiftUpRpm
        transmissionSettings.ShiftDownRPM <- transmission.TransmissionShiftDownRpm
        transmissionSettings.ClutchStrength <- transmission.TransmissionClutchStrength
        controllerSettings.Transmission <- transmissionSettings
        controllerSettings.DifferentialsCount <- properties.VehicleDifferentials.Length
        for i in 0 .. dec properties.VehicleDifferentials.Length do
            let differential = properties.VehicleDifferentials[i]
            let differentialSettings =
                VehicleDifferentialSettings
                    (LeftWheel = differential.DifferentialLeftWheel,
                     RightWheel = differential.DifferentialRightWheel,
                     DifferentialRatio = differential.DifferentialRatio,
                     LeftRightSplit = differential.DifferentialLeftRightSplit,
                     LimitedSlipRatio = differential.DifferentialLimitedSlipRatio,
                     EngineTorqueRatio = differential.DifferentialEngineTorqueRatio)
            controllerSettings.SetDifferential (i, differentialSettings)
        controllerSettings.DifferentialLimitedSlipRatio <- properties.VehicleDifferentialLimitedSlipRatio

        // constraint config
        let constraintSettings = new VehicleConstraintSettings ()
        constraintSettings.Up <- properties.VehicleUp
        constraintSettings.Forward <- properties.VehicleForward
        constraintSettings.MaxPitchRollAngle <- properties.VehicleMaxPitchRollAngle
        constraintSettings.Wheels <- wheelSettings
        if properties.VehicleAntiRollBars.Length > 0 then // NOTE: leaving unset when empty as jolt's default is null.
            constraintSettings.AntiRollBars <-
                [|for antiRollBar in properties.VehicleAntiRollBars do
                    VehicleAntiRollBar
                        (LeftWheel = antiRollBar.AntiRollBarLeftWheel,
                         RightWheel = antiRollBar.AntiRollBarRightWheel,
                         Stiffness = antiRollBar.AntiRollBarStiffness)|]
        constraintSettings.Controller <- controllerSettings
        constraintSettings

    static member private createVehicleCollisionTester objectLayer (properties : WheeledVehicleProperties) : JoltPhysicsSharp.VehicleCollisionTester =
        let mutable up = properties.VehicleUp
        match properties.VehicleCollisionTester with
        | CastCylinderCollisionTester convexRadiusFraction -> new VehicleCollisionTesterCastCylinder (objectLayer, convexRadiusFraction)
        | CastSphereCollisionTester (radius, maxSlopeAngle) -> new VehicleCollisionTesterCastSphere (objectLayer, radius, &up, maxSlopeAngle)
        | RayCollisionTester maxSlopeAngle -> new VehicleCollisionTesterRay (objectLayer, up, maxSlopeAngle)

    static member private createBody3 (bodyId : BodyId) (bodyProperties : BodyProperties) (physicsEngine : JoltPhysicsEngine) =

        // create either a character or a non-character body, ensuring we have at least one shape child in order to
        // avoid jolt error
        use scShapeSettings = new StaticCompoundShapeSettings ()
        JoltPhysicsEngine.attachBodyShape bodyProperties bodyProperties.BodyShape scShapeSettings physicsEngine
        if scShapeSettings.NumSubShapes = 0u then
            let position = v3Zero
            let rotation = quatIdentity
            let centerOfMass = v3Zero
            use emptyShapeSettings = new EmptyShapeSettings (&centerOfMass)
            scShapeSettings.AddShape (&position, &rotation, emptyShapeSettings)
        let objectLayer = JoltPhysicsEngine.computeObjectLayer bodyProperties.Enabled bodyProperties.BodyType
        let motionType = JoltPhysicsEngine.computeMotionType bodyProperties.Enabled bodyProperties.BodyType
        let characterProperties =
            match bodyProperties.CharacterProperties with
            | PogoSpringCharacterProperties _ -> StairSteppingCharacterProperties.defaultProperties
            | StairSteppingCharacterProperties characterProperties -> characterProperties
        let representationType = JoltPhysicsEngine.computeRepresentationType bodyProperties.BodyType characterProperties bodyProperties.VehicleProperties
        match representationType with
        | Choice1Of3 () ->

            // create body
            let (_, body) = JoltPhysicsEngine.createBodyNonCharacter objectLayer motionType scShapeSettings bodyId bodyProperties physicsEngine
            use body = body
            ()

        | Choice2Of3 characterProperties ->

            // character config
            let characterSettings = CharacterVirtualSettings ()
            characterSettings.CharacterPadding <- characterProperties.CollisionPadding
            characterSettings.CollisionTolerance <- characterProperties.CollisionTolerance
            characterSettings.MaxStrength <- characterProperties.PushForceMax
            characterSettings.EnhancedInternalEdgeRemoval <- true
            characterSettings.InnerBodyLayer <- objectLayer
            characterSettings.MaxSlopeAngle <- characterProperties.SlopeMax
            use characterShape = scShapeSettings.Create ()
            characterSettings.Shape <- characterShape
            characterSettings.Mass <- (JoltPhysicsEngine.computeMassProperties bodyProperties.Substance characterShape).Mass

            // accept supporting contacts that touch the character's lower sphere, as in Jolt's CharacterVirtualTest
            // sample, taking its bottom to be rounded as for a capsule
            let characterBounds = characterShape.LocalBounds
            let characterBottom = characterShape.CenterOfMass.Y + characterBounds.Min.Y
            let characterRadius = min characterBounds.Size.X characterBounds.Size.Z * 0.5f
            characterSettings.SupportingVolume <- Plane (v3Up, -(characterBottom + characterRadius))

            // inner shape config (must be set after Shape property)
            use scShapeSettingsInner = new StaticCompoundShapeSettings ()
            JoltPhysicsEngine.attachBodyShape bodyProperties bodyProperties.BodyShape scShapeSettingsInner physicsEngine
            use innerBodyShape = scShapeSettingsInner.Create ()
            JoltPhysicsEngine.setBodyShapeUserData bodyProperties innerBodyShape
            characterSettings.InnerBodyShape <- innerBodyShape

            // create actual character
            let character = new CharacterVirtual (characterSettings, &bodyProperties.Center, &bodyProperties.Rotation, 0UL, physicsEngine.PhysicsContext)
            let innerBodyID = character.InnerBodyID
            let bodyUserData =
                { BodyId = bodyId
                  BodyEnabled = bodyProperties.Enabled
                  BodyCollisionGroup = bodyProperties.CollisionGroup
                  BodyCollisionCategories = bodyProperties.CollisionCategories
                  BodyCollisionMask = bodyProperties.CollisionMask }
            if bodyProperties.Enabled then physicsEngine.CharacterVsCharacterCollision.Add character
            character.SetCharacterVsCharacterCollision physicsEngine.CharacterVsCharacterCollision
            physicsEngine.BodyUserData.Add (innerBodyID, bodyUserData)
            physicsEngine.Bodies.Add (bodyId, innerBodyID)

            // validate contact with group, category, and mask
            character.add_OnCharacterContactValidate (CharacterVirtual.CharacterContactValidateHandler (fun character contact ->
                let characterID = character.ID
                let character2ID = contact.CharacterIDB
                lock physicsEngine.CharacterContactLock $ fun () ->
                    // TODO: P1: optimize collision group, mask, and categories check with in-place body user data.
                    match physicsEngine.CharacterUserData.TryGetValue characterID with
                    | (true, characterUserData) ->
                        match physicsEngine.CharacterUserData.TryGetValue character2ID with
                        | (true, character2UserData) ->
                            if  characterUserData.CharacterCollisionGroup <> 0 &&
                                characterUserData.CharacterCollisionGroup = character2UserData.CharacterCollisionGroup then
                                characterUserData.CharacterCollisionGroup > 0
                            else
                                characterUserData.CharacterCollisionCategories &&& character2UserData.CharacterCollisionMask <> 0UL &&
                                characterUserData.CharacterCollisionMask &&& character2UserData.CharacterCollisionCategories <> 0UL
                        | (false, _) -> true
                    | (false, _) -> true))

            // validate contact with bodies by group, category, and mask, as bodies validate contact with each other
            let characterCollisionGroup = bodyProperties.CollisionGroup
            let characterCollisionCategories = bodyProperties.CollisionCategories
            let characterCollisionMask = bodyProperties.CollisionMask
            character.add_OnContactValidate (CharacterVirtual.ContactValidateHandler (fun _ contact ->
                let body2ID = contact.BodyB
                lock physicsEngine.BodyContactLock $ fun () ->
                    match physicsEngine.BodyUserData.TryGetValue body2ID with
                    | (true, body2UserData) ->
                        if  characterCollisionGroup <> 0 &&
                            characterCollisionGroup = body2UserData.BodyCollisionGroup then
                            characterCollisionGroup > 0
                        else
                            characterCollisionCategories &&& body2UserData.BodyCollisionMask <> 0UL &&
                            characterCollisionMask &&& body2UserData.BodyCollisionCategories <> 0UL
                    | (false, _) -> true))

            // see dynamic bodies as moving only linearly so the character isn't carried by their spin, which otherwise feeds
            // back into them as the character pushes them, as with a ball rolling underfoot
            character.add_OnAdjustBodyVelocity (CharacterVirtual.AdjustBodyVelocityHandler (fun _ body2 _ angularVelocity ->
                if body2.IsDynamic then angularVelocity <- v3Zero))

            // create character contact add events
            character.add_OnCharacterContactAdded (CharacterVirtual.CharacterContactAddedPersistedHandler (fun character contact _ ->
                let character2ID = contact.CharacterIDB
                let subShape2ID = contact.SubShapeIDB
                let contactPosition = contact.Position
                let contactNormal = contact.ContactNormal
                lock physicsEngine.CharacterContactLock $ fun () ->

                    // track character collision normals
                    match physicsEngine.CharacterCollisions.TryGetValue character with
                    | (true, collisions) -> collisions[subShape2ID] <- contactNormal
                    | (false, _) -> physicsEngine.CharacterCollisions[character] <- dictPlus HashIdentity.Structural [(subShape2ID, contactNormal)]
                            
                    // create character contact add event
                    let character2Identifier = ValueLeft character2ID
                    physicsEngine.CharacterContactEvents.Add (CharacterContactAdded (character, character2Identifier, subShape2ID, contactPosition, contactNormal)) |> ignore<bool>))

            // create character contact remove events
            character.add_OnCharacterContactRemoved (fun character character2ID subShape2ID ->
                lock physicsEngine.CharacterContactLock $ fun () ->

                    // track character collision normals
                    match physicsEngine.CharacterCollisions.TryGetValue character with
                    | (true, collisions) ->
                        collisions.Remove subShape2ID |> ignore<bool>
                        if collisions.Count = 0 then physicsEngine.CharacterCollisions.Remove character |> ignore<bool>
                    | (false, _) -> ()

                    // create character contact remove event
                    let character2Identifier = ValueLeft character2ID
                    physicsEngine.CharacterContactEvents.Add (CharacterContactRemoved (character, character2Identifier, subShape2ID)) |> ignore<bool>)

            // bookkeep character
            let characterUserData =
                { CharacterBodyId = bodyId
                  CharacterCollisionGroup = bodyProperties.CollisionGroup
                  CharacterCollisionCategories = bodyProperties.CollisionCategories
                  CharacterCollisionMask = bodyProperties.CollisionMask
                  CharacterGravity = bodyProperties.Gravity
                  CharacterProperties = characterProperties
                  CharacterGroundVelocity = v3Zero }
            physicsEngine.CharacterUserData.Add (character.ID, characterUserData)
            physicsEngine.Characters.Add (bodyId, character)

        | Choice3Of3 wheeledVehicleProperties ->

            // create vehicle offset COM shape
            let offset = wheeledVehicleProperties.VehicleCenterOfMassOffset
            use offsetComShapeSettings = new OffsetCenterOfMassShapeSettings (&offset, scShapeSettings)

            // create vehicle body, setting up body for disposal
            let (bodyId, body) = JoltPhysicsEngine.createBodyNonCharacter objectLayer motionType offsetComShapeSettings bodyId bodyProperties physicsEngine
            use body = body
            
            // create vehicle constraint
            let vehicleConstraintSettings = JoltPhysicsEngine.createVehicleConstraintSettings wheeledVehicleProperties
            let vehicleConstraint = new VehicleConstraint (body, vehicleConstraintSettings)
            vehicleConstraint.SetVehicleCollisionTester (JoltPhysicsEngine.createVehicleCollisionTester objectLayer wheeledVehicleProperties)
            physicsEngine.VehicleConstraints.Add (bodyId, vehicleConstraint)
            physicsEngine.PhysicsContext.AddConstraint vehicleConstraint

            // track tire slip through the tire impulse callback, which is the only place Jolt exposes it, computing
            // the same tire impulses as Jolt's default callback. since the callback is made several times per step
            // with slip that can vary between them, the greatest slip of the step is kept.
            let vehicleController = vehicleConstraint.GetController<WheeledVehicleController> ()
            let wheelSlips = Array.zeroCreate<Vector2> vehicleConstraint.WheelsCount
            let tireMaxImpulseCallback =
                WheeledVehicleController.TireMaxImpulseCallback (fun wheelIndex longitudinalImpulse lateralImpulse suspensionImpulse longitudinalFriction lateralFriction longitudinalSlip lateralSlip _ ->
                    longitudinalImpulse <- longitudinalFriction * suspensionImpulse
                    lateralImpulse <- lateralFriction * suspensionImpulse
                    let wheelSlip = wheelSlips[int wheelIndex]
                    wheelSlips[int wheelIndex] <- v2 (max wheelSlip.X (abs longitudinalSlip)) (max wheelSlip.Y (abs lateralSlip)))
            vehicleController.SetTireMaxImpulseCallback tireMaxImpulseCallback
            physicsEngine.VehicleTireStates.Add (bodyId, { VehicleController = vehicleController; VehicleWheelSlips = wheelSlips })

            // register step listener
            physicsEngine.PhysicsContext.AddStepListener vehicleConstraint

        // HACK: optimize broad phase if we've taken in a lot of bodies.
        // NOTE: Might cause some intemittent run-time pauses when adding bodies.
        physicsEngine.BodyUnoptimizedCreationCount <- inc physicsEngine.BodyUnoptimizedCreationCount
        if physicsEngine.BodyUnoptimizedCreationCount = Constants.Physics.Collision3dBodyUnoptimizedCreationMax then
            physicsEngine.PhysicsContext.OptimizeBroadPhase ()
            physicsEngine.BodyUnoptimizedCreationCount <- 0

    /// Get a wheel's world transform, mapping the given wheel model right and up vectors to the wheel's axle and up.
    /// NOTE: JoltPhysicsSharp returns this matrix in column-vector form (translation in M14, M24 and M34), so we
    /// transpose it to System.Numerics' row-vector form.
    static member private getWheelWorldTransform (vehicleConstraint : VehicleConstraint) wheelIndex wheelModelRight wheelModelUp =
        let mutable wheelModelRight = wheelModelRight
        let mutable wheelModelUp = wheelModelUp
        Matrix4x4.Transpose (vehicleConstraint.GetWheelWorldTransform (wheelIndex, &wheelModelRight, &wheelModelUp))

    /// Check that bounds are within the render distance of the eye and intersect its frustum.
    static member private getBoundsRenderable (renderer : JoltPhysicsEngineRenderContext) distanceMaxSquared (min : Vector3) (max : Vector3) =
        let eyeToBounds = Vector3.Clamp (renderer.EyeCenter, min, max) - renderer.EyeCenter
        eyeToBounds.MagnitudeSquared < distanceMaxSquared &&
        renderer.EyeFrustum.Intersects (Box3 (min, max - min))

    static member private renderVehicleWheels (renderer : JoltPhysicsEngineRenderContext) distanceMaxSquared physicsEngine =
        let debugRenderer = renderer.DebugRenderer
        let contactColor = JoltColor (0, 255, 0, 255)
        let airborneColor = JoltColor (255, 0, 0, 255)
        let contactPointColor = JoltColor (255, 255, 0, 255)
        let rimSegments = 16
        for vehicleConstraint in physicsEngine.VehicleConstraints.Values do
            let vehicleBounds = vehicleConstraint.VehicleBody.WorldSpaceBounds
            if JoltPhysicsEngine.getBoundsRenderable renderer distanceMaxSquared vehicleBounds.Min vehicleBounds.Max then
                for i in 0 .. dec vehicleConstraint.WheelsCount do

                    // compute wheel transform such that local x is the axle and the wheel spins in local yz
                    let wheel = vehicleConstraint.GetWheel i
                    let radius = wheel.Settings.Radius
                    let halfWidth = wheel.Settings.Width * 0.5f
                    let wheelTransform = JoltPhysicsEngine.getWheelWorldTransform vehicleConstraint i v3Right v3Up
                    let rimPoint side j =
                        let angle = single j / single rimSegments * MathF.TWO_PI
                        (v3 side (cos angle * radius) (sin angle * radius)).Transform wheelTransform

                    // draw rims, treads (which show spin and steering), and axle, colored by ground contact
                    let color = if wheel.HasContact then contactColor else airborneColor
                    for side in [|-halfWidth; halfWidth|] do
                        for j in 0 .. dec rimSegments do
                            let start = rimPoint side j
                            let stop = rimPoint side (inc j)
                            debugRenderer.DrawLine (&start, &stop, color)
                    for j in 0 .. rimSegments / 4 .. dec rimSegments do
                        let start = rimPoint -halfWidth j
                        let stop = rimPoint halfWidth j
                        debugRenderer.DrawLine (&start, &stop, color)
                    let axleStart = (v3 -halfWidth 0.0f 0.0f).Transform wheelTransform
                    let axleStop = (v3 halfWidth 0.0f 0.0f).Transform wheelTransform
                    debugRenderer.DrawLine (&axleStart, &axleStop, color)

                    // draw contact point
                    if wheel.HasContact then
                        let contactPosition = wheel.ContactPosition
                        let markerHalfSize = radius * 0.25f
                        for axis in [|v3Right; v3Up; v3Forward|] do
                            let start = contactPosition - axis * markerHalfSize
                            let stop = contactPosition + axis * markerHalfSize
                            debugRenderer.DrawLine (&start, &stop, contactPointColor)

    static member private createBody (createBodyMessage : CreateBodyMessage) physicsEngine =

        // attempt to create body
        let bodyId = createBodyMessage.BodyId
        let bodyProperties = createBodyMessage.BodyProperties
        JoltPhysicsEngine.createBody3 bodyId bodyProperties physicsEngine

        // attempt to run any related body joint creation functions
        match physicsEngine.CreateBodyJointMessages.TryGetValue bodyId with
        | (true, createBodyJointMessages) ->
            for createBodyJointMessage in createBodyJointMessages do
                let bodyJointId = { BodyJointSource = createBodyJointMessage.BodyJointSource; BodyJointIndex = createBodyJointMessage.BodyJointProperties.BodyJointIndex }
                JoltPhysicsEngine.destroyBodyJointInternal bodyJointId physicsEngine
                JoltPhysicsEngine.createBodyJointInternal createBodyJointMessage.BodyJointProperties bodyJointId physicsEngine
        | (false, _) -> ()

    static member private createBodies (createBodiesMessage : CreateBodiesMessage) physicsEngine =
        List.iter (fun (bodyProperties : BodyProperties) ->
            let createBodyMessage =
                { BodyId = { BodySource = createBodiesMessage.BodySource; BodyIndex = bodyProperties.BodyIndex }
                  BodyProperties = bodyProperties }
            JoltPhysicsEngine.createBody createBodyMessage physicsEngine)
            createBodiesMessage.BodiesProperties

    static member private destroyBody (destroyBodyMessage : DestroyBodyMessage) physicsEngine =

        // attempt to run any related body joint destruction functions but keep the messages themselves for body re-creation later
        let bodyId = destroyBodyMessage.BodyId
        match physicsEngine.CreateBodyJointMessages.TryGetValue bodyId with
        | (true, createBodyJointMessages) ->
            for createBodyJointMessage in createBodyJointMessages do
                let bodyJointId = { BodyJointSource = createBodyJointMessage.BodyJointSource; BodyJointIndex = createBodyJointMessage.BodyJointProperties.BodyJointIndex }
                JoltPhysicsEngine.destroyBodyJointInternal bodyJointId physicsEngine
        | (false, _) -> ()

        // forget body intersections
        JoltPhysicsEngine.removeBodyIntersections bodyId physicsEngine

        // attempt to destroy character
        match physicsEngine.Characters.TryGetValue bodyId with
        | (true, character) ->
            physicsEngine.Bodies.Remove bodyId |> ignore<bool>
            physicsEngine.BodyUserData.Remove character.InnerBodyID |> ignore<bool>
            physicsEngine.Characters.Remove bodyId |> ignore<bool>
            physicsEngine.CharacterUserData.Remove character.ID |> ignore<bool>
            physicsEngine.CharacterVsCharacterCollision.Remove character
            character.Dispose () // NOTE: this also removes and destroys the character's inner body.
        | (false, _) ->

            // attempt to destroy wheeled vehicle controller
            match physicsEngine.VehicleConstraints.TryGetValue bodyId with
            | (true, vehicleConstraint) ->
                physicsEngine.PhysicsContext.RemoveStepListener vehicleConstraint
                physicsEngine.PhysicsContext.RemoveConstraint vehicleConstraint
                physicsEngine.VehicleConstraints.Remove bodyId |> ignore<bool>
                physicsEngine.VehicleTireStates.Remove bodyId |> ignore<bool>
                vehicleConstraint.Dispose ()
            | (false, _) -> ()

            // attempt to destroy non-character body
            match physicsEngine.Bodies.TryGetValue bodyId with
            | (true, bodyID) ->
                physicsEngine.Bodies.Remove bodyId |> ignore<bool>
                physicsEngine.BodyTargets.Remove bodyId |> ignore<bool>
                physicsEngine.BodiesTargeted.Remove bodyId |> ignore<bool>
                physicsEngine.BodyUserData.Remove bodyID |> ignore<bool>
                physicsEngine.PhysicsContext.BodyInterface.RemoveAndDestroyBody &bodyID
            | (false, _) -> ()

    static member private destroyBodies (destroyBodiesMessage : DestroyBodiesMessage) physicsEngine =
        List.iter (fun bodyId ->
            JoltPhysicsEngine.destroyBody { BodyId = bodyId } physicsEngine)
            destroyBodiesMessage.BodyIds

    static member private warnConstraintMotorless (constrain : TwoBodyConstraint) =
        Log.warnOnce
            ("Body joint motors are supported for hinge and slider constraints in JoltPhysicsEngine, as returned typed " +
             "by their constructors (CreateConstraint returns them untyped), not for '" + scstring constrain.SubType + "'.")

    static member private tryGetConstraintMotorState (constrain : TwoBodyConstraint) =
        match constrain with
        | :? HingeConstraint as hinge -> ValueSome hinge.MotorState
        | :? SliderConstraint as slider -> ValueSome slider.MotorState
        | _ -> ValueNone

    static member private setConstraintMotorState motorState (constrain : TwoBodyConstraint) =
        match constrain with
        | :? HingeConstraint as hinge -> hinge.MotorState <- motorState
        | :? SliderConstraint as slider -> slider.MotorState <- motorState
        | _ -> JoltPhysicsEngine.warnConstraintMotorless constrain

    static member private wakeConstraintBodies (constrain : TwoBodyConstraint) physicsEngine =
        let mutable bodyID = constrain.Body1.ID
        let mutable body2ID = constrain.Body2.ID
        physicsEngine.PhysicsContext.BodyInterface.ActivateBody &bodyID
        physicsEngine.PhysicsContext.BodyInterface.ActivateBody &body2ID

    static member private createBodyJointInternal bodyJointProperties bodyJointId physicsEngine =

        // track whether the joint is broken, a joint created unbroken being whole until it breaks
        if bodyJointProperties.Broken
        then physicsEngine.BodyConstraintsBroken.Add bodyJointId |> ignore<bool>
        else physicsEngine.BodyConstraintsBroken.Remove bodyJointId |> ignore<bool>

        // attempt to create the joint
        match bodyJointProperties.BodyJoint with
        | EmptyJoint -> ()
        | JoltBodyJoint bodyJoint ->
            let bodyId = bodyJointProperties.BodyJointTarget
            let body2Id = bodyJointProperties.BodyJointTarget2
            match (physicsEngine.Bodies.TryGetValue bodyId, physicsEngine.Bodies.TryGetValue body2Id) with
            | ((true, bodyID), (true, body2ID)) ->
                let constrain =
                    // NOTE: the lock is released before the bodies are woken and the constraint added below since those
                    // go through the locking body interface, which would otherwise try to lock the bodies again.
                    use lockMultiWrite = physicsEngine.PhysicsContext.BodyLockInterface.LockMultiWrite ([|bodyID; body2ID|].AsSpan ()) // NOTE: assuming that jolt needs write capabilities for these.
                    let body = lockMultiWrite.GetBody 0u
                    let body2 = lockMultiWrite.GetBody 1u
                    bodyJoint.CreateBodyJoint body body2
                constrain.Enabled <- bodyJointProperties.BodyJointEnabled && not bodyJointProperties.Broken
                physicsEngine.PhysicsContext.BodyInterface.ActivateBody &bodyID // TODO: make sure we manually need to wake bodies acquiring constraints.
                physicsEngine.PhysicsContext.BodyInterface.ActivateBody &body2ID // TODO: make sure we manually need to wake bodies acquiring constraints.
                physicsEngine.PhysicsContext.AddConstraint constrain
                if physicsEngine.BodyConstraints.TryAdd (bodyJointId, constrain) then
                    match bodyJointProperties.BreakingPointOpt with
                    | Some breakingPoint -> physicsEngine.BodyConstraintBreakingPoints.Add (bodyJointId, breakingPoint)
                    | None -> ()
                    // a joint created driving its position has its spring enabled
                    if JoltPhysicsEngine.tryGetConstraintMotorState constrain = ValueSome MotorState.Position
                    then physicsEngine.BodyConstraintsSpringEnabled.Add bodyJointId |> ignore<bool>
                    else physicsEngine.BodyConstraintsSpringEnabled.Remove bodyJointId |> ignore<bool>
                else Log.warn ("Could not add body joint for '" + scstring bodyJointId + "'.")
            | _ -> ()
        | _ -> Log.warn ("Joint type '" + getCaseName bodyJointProperties.BodyJoint + "' not implemented for JoltPhysicsEngine.")

    static member private createBodyJoint (createBodyJointMessage : CreateBodyJointMessage) physicsEngine =

        // log creation message
        for bodyTarget in [|createBodyJointMessage.BodyJointProperties.BodyJointTarget; createBodyJointMessage.BodyJointProperties.BodyJointTarget2|] do
            match physicsEngine.CreateBodyJointMessages.TryGetValue bodyTarget with
            | (true, messages) -> messages.Add createBodyJointMessage
            | (false, _) -> physicsEngine.CreateBodyJointMessages.Add (bodyTarget, List [createBodyJointMessage])

        // attempt to add body joint
        let bodyJointId = { BodyJointSource = createBodyJointMessage.BodyJointSource; BodyJointIndex = createBodyJointMessage.BodyJointProperties.BodyJointIndex }
        JoltPhysicsEngine.createBodyJointInternal createBodyJointMessage.BodyJointProperties bodyJointId physicsEngine

    static member private destroyBodyJointInternal (bodyJointId : BodyJointId) physicsEngine =
        match physicsEngine.BodyConstraints.TryGetValue bodyJointId with
        | (true, joint) ->
            physicsEngine.BodyConstraints.Remove bodyJointId |> ignore
            physicsEngine.BodyConstraintBreakingPoints.Remove bodyJointId |> ignore
            physicsEngine.BodyConstraintsSpringEnabled.Remove bodyJointId |> ignore
            physicsEngine.PhysicsContext.RemoveConstraint joint
        | (false, _) -> ()

    static member private setBodyJointMotorEnabled (setBodyJointMotorEnabledMessage : SetBodyJointMotorEnabledMessage) physicsEngine =
        // A joint's motor drives its velocity at its motor speed and its spring drives it toward its target angle, as
        // Box2D's motor and spring do. Jolt drives either velocity or position, not both, so the motor takes
        // precedence while enabled, the joint's spring (the position drive of its motor settings) resuming once the
        // motor's disabled.
        let bodyJointId = setBodyJointMotorEnabledMessage.BodyJointId
        match physicsEngine.BodyConstraints.TryGetValue bodyJointId with
        | (true, constrain) ->
            let motorState =
                if setBodyJointMotorEnabledMessage.MotorEnabled then MotorState.Velocity
                elif physicsEngine.BodyConstraintsSpringEnabled.Contains bodyJointId then MotorState.Position
                else MotorState.Off
            JoltPhysicsEngine.setConstraintMotorState motorState constrain
            if setBodyJointMotorEnabledMessage.MotorEnabled then JoltPhysicsEngine.wakeConstraintBodies constrain physicsEngine
        | (false, _) -> ()

    static member private setBodyJointMotorSpeed (setBodyJointMotorSpeedMessage : SetBodyJointMotorSpeedMessage) physicsEngine =
        match physicsEngine.BodyConstraints.TryGetValue setBodyJointMotorSpeedMessage.BodyJointId with
        | (true, constrain) ->
            match constrain with
            | :? HingeConstraint as hinge -> hinge.TargetAngularVelocity <- setBodyJointMotorSpeedMessage.MotorSpeed
            | :? SliderConstraint as slider -> slider.TargetVelocity <- setBodyJointMotorSpeedMessage.MotorSpeed
            | _ -> JoltPhysicsEngine.warnConstraintMotorless constrain
            if setBodyJointMotorSpeedMessage.MotorSpeed <> 0.0f then JoltPhysicsEngine.wakeConstraintBodies constrain physicsEngine
        | (false, _) -> ()

    static member private setBodyJointSpringEnabled (setBodyJointSpringEnabledMessage : SetBodyJointSpringEnabledMessage) physicsEngine =
        let bodyJointId = setBodyJointSpringEnabledMessage.BodyJointId
        match physicsEngine.BodyConstraints.TryGetValue bodyJointId with
        | (true, constrain) ->
            match JoltPhysicsEngine.tryGetConstraintMotorState constrain with
            | ValueSome motorState ->
                let springEnabled = setBodyJointSpringEnabledMessage.SpringEnabled
                if springEnabled
                then physicsEngine.BodyConstraintsSpringEnabled.Add bodyJointId |> ignore<bool>
                else physicsEngine.BodyConstraintsSpringEnabled.Remove bodyJointId |> ignore<bool>
                if motorState <> MotorState.Velocity then // the motor takes precedence over the spring while enabled
                    let motorState = if springEnabled then MotorState.Position else MotorState.Off
                    JoltPhysicsEngine.setConstraintMotorState motorState constrain
                if springEnabled then JoltPhysicsEngine.wakeConstraintBodies constrain physicsEngine
            | ValueNone -> JoltPhysicsEngine.warnConstraintMotorless constrain
        | (false, _) -> ()

    static member private setBodyJointTargetAngle (setBodyJointTargetAngleMessage : SetBodyJointTargetAngleMessage) physicsEngine =
        match physicsEngine.BodyConstraints.TryGetValue setBodyJointTargetAngleMessage.BodyJointId with
        | (true, constrain) ->
            match constrain with
            | :? HingeConstraint as hinge -> hinge.TargetAngle <- setBodyJointTargetAngleMessage.TargetAngle
            | _ -> JoltPhysicsEngine.warnConstraintMotorless constrain
            JoltPhysicsEngine.wakeConstraintBodies constrain physicsEngine
        | (false, _) -> ()

    static member private destroyBodyJoint (destroyBodyJointMessage : DestroyBodyJointMessage) physicsEngine =

        // unlog creation message
        for bodyTarget in [|destroyBodyJointMessage.BodyJointTarget; destroyBodyJointMessage.BodyJointTarget2|] do
            match physicsEngine.CreateBodyJointMessages.TryGetValue bodyTarget with
            | (true, messages) ->
                messages.RemoveAll (fun message ->
                    message.BodyJointSource = destroyBodyJointMessage.BodyJointId.BodyJointSource &&
                    message.BodyJointProperties.BodyJointIndex = destroyBodyJointMessage.BodyJointId.BodyJointIndex)
                |> ignore<int>
            | (false, _) -> ()

        // attempt to destroy body joint
        physicsEngine.BodyConstraintsBroken.Remove destroyBodyJointMessage.BodyJointId |> ignore<bool>
        JoltPhysicsEngine.destroyBodyJointInternal destroyBodyJointMessage.BodyJointId physicsEngine

    static member private tryGetBodyID bodyId physicsEngine =
        match physicsEngine.Characters.TryGetValue bodyId with
        | (true, character) -> ValueSome character.InnerBodyID
        | (false, _) ->
            match physicsEngine.Bodies.TryGetValue bodyId with
            | (true, bodyID) -> ValueSome bodyID
            | (false, _) -> ValueNone

    static member private setBodyEnabled (setBodyEnabledMessage : SetBodyEnabledMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID setBodyEnabledMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            let bodyType = JoltPhysicsEngine.inferBodyType setBodyEnabledMessage.BodyId physicsEngine
            let mutable objectLayer = JoltPhysicsEngine.computeObjectLayer setBodyEnabledMessage.BodyEnabled bodyType
            let motionType = JoltPhysicsEngine.computeMotionType setBodyEnabledMessage.BodyEnabled bodyType
            physicsEngine.PhysicsContext.BodyInterface.SetObjectLayer (&bodyID, &objectLayer)
            physicsEngine.PhysicsContext.BodyInterface.SetMotionType (&bodyID, motionType, Activation.Activate)
            match physicsEngine.Characters.TryGetValue setBodyEnabledMessage.BodyId with
            | (true, character) when physicsEngine.BodyUserData[bodyID].BodyEnabled <> setBodyEnabledMessage.BodyEnabled ->
                if setBodyEnabledMessage.BodyEnabled
                then physicsEngine.CharacterVsCharacterCollision.Add character
                else physicsEngine.CharacterVsCharacterCollision.Remove character
            | (_, _) -> ()
            physicsEngine.BodyUserData[bodyID] <- { physicsEngine.BodyUserData[bodyID] with BodyEnabled = setBodyEnabledMessage.BodyEnabled }
        | ValueNone -> ()

    static member private untargetBody bodyId physicsEngine =
        physicsEngine.BodyTargets.Remove bodyId |> ignore<bool>
        physicsEngine.BodiesTargeted.Remove bodyId |> ignore<bool>

    static member private setBodyCenter (setBodyCenterMessage : SetBodyCenterMessage) physicsEngine =
        match physicsEngine.Characters.TryGetValue setBodyCenterMessage.BodyId with
        | (true, character) -> character.Position <- setBodyCenterMessage.Center
        | (false, _) ->
            match physicsEngine.Bodies.TryGetValue setBodyCenterMessage.BodyId with
            | (true, bodyID) ->
                JoltPhysicsEngine.untargetBody setBodyCenterMessage.BodyId physicsEngine
                physicsEngine.PhysicsContext.BodyInterface.SetPosition (&bodyID, &setBodyCenterMessage.Center, Activation.Activate) // force activation so that a transform message will be produced
            | (false, _) -> ()

    static member private setBodyRotation (setBodyRotationMessage : SetBodyRotationMessage) physicsEngine =
        match physicsEngine.Characters.TryGetValue setBodyRotationMessage.BodyId with
        | (true, character) -> character.Rotation <- setBodyRotationMessage.Rotation
        | (false, _) ->
            match physicsEngine.Bodies.TryGetValue setBodyRotationMessage.BodyId with
            | (true, bodyID) ->
                JoltPhysicsEngine.untargetBody setBodyRotationMessage.BodyId physicsEngine
                let rotation = setBodyRotationMessage.Rotation.Normalized // NOTE: Jolt expects this to be normalized.
                physicsEngine.PhysicsContext.BodyInterface.SetRotation (&bodyID, &rotation, Activation.Activate) // force activation so that a transform message will be produced
            | (false, _) -> ()

    static member private setBodyLinearVelocity (setBodyLinearVelocityMessage : SetBodyLinearVelocityMessage) physicsEngine =
        match physicsEngine.Characters.TryGetValue setBodyLinearVelocityMessage.BodyId with
        | (true, character) -> character.LinearVelocity <- setBodyLinearVelocityMessage.LinearVelocity
        | (false, _) ->
            match physicsEngine.Bodies.TryGetValue setBodyLinearVelocityMessage.BodyId with
            | (true, bodyID) ->
                JoltPhysicsEngine.untargetBody setBodyLinearVelocityMessage.BodyId physicsEngine
                physicsEngine.PhysicsContext.BodyInterface.SetLinearVelocity (&bodyID, &setBodyLinearVelocityMessage.LinearVelocity)
            | (false, _) -> ()

    static member private setBodyAngularVelocity (setBodyAngularVelocityMessage : SetBodyAngularVelocityMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID setBodyAngularVelocityMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            JoltPhysicsEngine.untargetBody setBodyAngularVelocityMessage.BodyId physicsEngine
            physicsEngine.PhysicsContext.BodyInterface.SetAngularVelocity (&bodyID, &setBodyAngularVelocityMessage.AngularVelocity)
        | ValueNone -> ()

    static member private updateCharacter stepTime (character : CharacterVirtual) physicsEngine =
        let characterLayer = Constants.Physics.ObjectLayerMoving
        let characterUserData = physicsEngine.CharacterUserData[character.ID]
        let characterGravityFactor =
            match characterUserData.CharacterGravity with
            | GravityWorld -> 1.0f
            | GravityOverride gravity ->
                Log.warnOnce "Gravity override is unsupported in JoltPhysicsEngine; interpreting as a scale by magnitude instead."
                gravity.Magnitude
            | GravityScale scale -> scale
            | GravityIgnore -> 0.0f
        let characterProperties = characterUserData.CharacterProperties
        let mutable characterUpdateSettings =
            ExtendedUpdateSettings
                (WalkStairsStepUp = characterProperties.StairStepUp,
                 StickToFloorStepDown = characterProperties.StairStepDownStickToFloor,
                 WalkStairsStepDownExtra = characterProperties.StairStepDownExtra,
                 WalkStairsStepForwardTest = characterProperties.StairStepForwardTest,
                 WalkStairsMinStepForward = characterProperties.StairStepForwardMin,
                 WalkStairsCosAngleForwardContact = characterProperties.StairCosAngleForwardContact)

        // compute the character's velocity as in Jolt's CharacterVirtualTest sample, where the character's vertical
        // velocity is absolute as is the sample's current vertical velocity while its horizontal velocity is that which
        // it desires relative to its ground as is the sample's desired velocity
        character.UpdateGroundVelocity ()
        let onGround = character.GroundState = GroundState.OnGround
        let groundVelocity = if onGround then character.GroundVelocity else v3Zero
        let characterGravity = physicsEngine.PhysicsContext.Gravity * characterGravityFactor
        let up = if characterGravity <> v3Zero then -characterGravity.Normalized else character.Up
        let horizontal (velocity : Vector3) = velocity - velocity.Dot up * up
        let verticalVelocity = character.LinearVelocity.Dot up * up
        let desiredVelocity = // keeping the horizontal motion of ground just left
            if not onGround && characterUserData.CharacterGroundVelocity <> v3Zero
            then horizontal character.LinearVelocity + horizontal characterUserData.CharacterGroundVelocity
            else horizontal character.LinearVelocity
        let movingTowardGround = (verticalVelocity - groundVelocity).Dot up < 0.1f
        let groundVelocityFollowed = onGround && movingTowardGround
        let linearVelocity =
            if groundVelocityFollowed
            then groundVelocity + desiredVelocity // unlike the sample, no gravity on ground to slide or snag on stairs
            else verticalVelocity + horizontal groundVelocity + characterGravity * stepTime + desiredVelocity

        // update character, carrying it with ground moving away from it after the physics update instead since the
        // ground is still in its way before it
        let groundVelocityDeferred =
            let groundSpeedToward = groundVelocity.Dot character.GroundNormal
            if groundVelocityFollowed && groundSpeedToward < 0.0f then groundSpeedToward * character.GroundNormal else v3Zero
        physicsEngine.CharacterUserData[character.ID] <- { characterUserData with CharacterGroundVelocity = groundVelocity }
        let position = character.Position
        character.LinearVelocity <- linearVelocity - groundVelocityDeferred
        character.ExtendedUpdate (stepTime, characterUpdateSettings, &characterLayer, physicsEngine.PhysicsContext)

        // keep vertical velocity, though only as much upward velocity as the character could actually rise with since
        // Jolt doesn't reduce its velocity when blocked, as by a ceiling, which would otherwise keep it pressed there
        let verticalSpeed = linearVelocity.Dot up
        let verticalSpeedActual = (character.Position - position).Dot up / stepTime
        let verticalSpeed =
            if not groundVelocityFollowed && verticalSpeed > 0.0f && verticalSpeedActual < verticalSpeed
            then verticalSpeedActual
            else verticalSpeed
        character.LinearVelocity <- verticalSpeed * up + desiredVelocity

    static member private moveBody (moveBodyMessage : MoveBodyMessage) physicsEngine =
        let bodyId = moveBodyMessage.BodyId
        match physicsEngine.Bodies.TryGetValue bodyId with
        | (true, bodyID) ->
            if  physicsEngine.PhysicsContext.BodyInterface.GetMotionType &bodyID = MotionType.Kinematic &&
                not (physicsEngine.Characters.ContainsKey bodyId) then
                physicsEngine.BodyTargets[bodyId] <- struct (moveBodyMessage.Center, moveBodyMessage.Rotation)
            else Log.warnOnce "Cannot move a body that isn't kinematic (kinematic characters excluded) to a target."
        | (false, _) -> ()

    static member private setBodyVehicleForwardInput (setBodyVehicleForwardInputMessage : SetBodyVehicleForwardInputMessage) physicsEngine =
        match physicsEngine.VehicleConstraints.TryGetValue setBodyVehicleForwardInputMessage.BodyId with
        | (true, vehicleConstraint) ->
            let wheeledVehicleController = vehicleConstraint.GetController<WheeledVehicleController> ()
            wheeledVehicleController.ForwardInput <- setBodyVehicleForwardInputMessage.ForwardInput
            if setBodyVehicleForwardInputMessage.ReleaseDrive then
                wheeledVehicleController.Transmission.Set (0, 0.0f)
        | (false, _) -> ()

    static member private setBodyVehicleRightInput (setBodyVehicleRightInputMessage : SetBodyVehicleRightInputMessage) physicsEngine =
        match physicsEngine.VehicleConstraints.TryGetValue setBodyVehicleRightInputMessage.BodyId with
        | (true, vehicleConstraint) ->
            let wheeledVehicleController = vehicleConstraint.GetController<WheeledVehicleController> ()
            wheeledVehicleController.RightInput <- setBodyVehicleRightInputMessage.RightInput
        | (false, _) -> ()

    static member private setBodyVehicleBrakeInput (setBodyVehicleBrakeInputMessage : SetBodyVehicleBrakeInputMessage) physicsEngine =
        match physicsEngine.VehicleConstraints.TryGetValue setBodyVehicleBrakeInputMessage.BodyId with
        | (true, vehicleConstraint) ->
            let wheeledVehicleController = vehicleConstraint.GetController<WheeledVehicleController> ()
            wheeledVehicleController.BrakeInput <- setBodyVehicleBrakeInputMessage.BrakeInput
        | (false, _) -> ()

    static member private setBodyVehicleHandBrakeInput (setBodyVehicleHandBrakeInputMessage : SetBodyVehicleHandBrakeInputMessage) physicsEngine =
        match physicsEngine.VehicleConstraints.TryGetValue setBodyVehicleHandBrakeInputMessage.BodyId with
        | (true, vehicleConstraint) ->
            let wheeledVehicleController = vehicleConstraint.GetController<WheeledVehicleController> ()
            wheeledVehicleController.HandBrakeInput <- setBodyVehicleHandBrakeInputMessage.HandBrakeInput
        | (false, _) -> ()

    static member private applyBodyLinearImpulse (applyBodyLinearImpulseMessage : ApplyBodyLinearImpulseMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID applyBodyLinearImpulseMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            if not (Single.IsNaN applyBodyLinearImpulseMessage.LinearImpulse.X) then
                let offset =
                    match applyBodyLinearImpulseMessage.OriginWorldOpt with
                    | Some originWorld -> physicsEngine.PhysicsContext.BodyInterface.GetPosition &bodyID - originWorld
                    | None -> v3Zero
                physicsEngine.PhysicsContext.BodyInterface.AddImpulse (&bodyID, &applyBodyLinearImpulseMessage.LinearImpulse, &offset)
            else Log.info ("Applying invalid linear impulse '" + scstring applyBodyLinearImpulseMessage.LinearImpulse + "'; this may destabilize Jolt Physics.")
        | ValueNone -> ()

    static member private applyBodyAngularImpulse (applyBodyAngularImpulseMessage : ApplyBodyAngularImpulseMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID applyBodyAngularImpulseMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            if not (Single.IsNaN applyBodyAngularImpulseMessage.AngularImpulse.X)
            then physicsEngine.PhysicsContext.BodyInterface.AddAngularImpulse (&bodyID, &applyBodyAngularImpulseMessage.AngularImpulse)
            else Log.info ("Applying invalid angular impulse '" + scstring applyBodyAngularImpulseMessage.AngularImpulse + "'; this may destabilize Jolt Physics.")
        | ValueNone -> ()

    static member private applyBodyForce (applyBodyForceMessage : ApplyBodyForceMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID applyBodyForceMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            if not (Single.IsNaN applyBodyForceMessage.Force.X) then
                let offset =
                    match applyBodyForceMessage.OriginWorldOpt with
                    | Some originWorld -> physicsEngine.PhysicsContext.BodyInterface.GetPosition &bodyID - originWorld
                    | None -> v3Zero
                physicsEngine.PhysicsContext.BodyInterface.AddForce (&bodyID, &applyBodyForceMessage.Force, &offset)
            else Log.info ("Applying invalid force '" + scstring applyBodyForceMessage.Force + "'; this may destabilize Jolt Physics.")
        | ValueNone -> ()

    static member private applyBodyTorque (applyBodyTorqueMessage : ApplyBodyTorqueMessage) physicsEngine =
        match JoltPhysicsEngine.tryGetBodyID applyBodyTorqueMessage.BodyId physicsEngine with
        | ValueSome bodyID ->
            if not (Single.IsNaN applyBodyTorqueMessage.Torque.X)
            then physicsEngine.PhysicsContext.BodyInterface.AddTorque (&bodyID, &applyBodyTorqueMessage.Torque)
            else Log.info ("Applying invalid torque '" + scstring applyBodyTorqueMessage.Torque + "'; this may destabilize Jolt Physics.")
        | ValueNone -> ()

    static member private jumpBody (jumpBodyMessage : JumpBodyMessage) physicsEngine =
        match physicsEngine.Characters.TryGetValue jumpBodyMessage.BodyId with
        | (true, character) ->
            if  jumpBodyMessage.CanJumpInAir ||
                character.GroundState = GroundState.OnGround then
                character.LinearVelocity <- character.LinearVelocity + v3Up * jumpBodyMessage.JumpSpeed
        | (false, _) ->
            match physicsEngine.Bodies.TryGetValue jumpBodyMessage.BodyId with
            | (true, bodyID) ->
                if  jumpBodyMessage.CanJumpInAir ||
                    physicsEngine.BodyCollisionsGround.ContainsKey jumpBodyMessage.BodyId then
                    let linearVelocity = physicsEngine.PhysicsContext.BodyInterface.GetLinearVelocity &bodyID + v3Up * jumpBodyMessage.JumpSpeed
                    physicsEngine.PhysicsContext.BodyInterface.SetLinearVelocity (&bodyID, &linearVelocity)
            | (false, _) -> ()

    static member private handlePhysicsMessage physicsEngine physicsMessage =
        match physicsMessage with
        | CreateBodyMessage createBodyMessage -> JoltPhysicsEngine.createBody createBodyMessage physicsEngine
        | CreateBodiesMessage createBodiesMessage -> JoltPhysicsEngine.createBodies createBodiesMessage physicsEngine
        | DestroyBodyMessage destroyBodyMessage -> JoltPhysicsEngine.destroyBody destroyBodyMessage physicsEngine
        | DestroyBodiesMessage destroyBodiesMessage -> JoltPhysicsEngine.destroyBodies destroyBodiesMessage physicsEngine
        | CreateBodyJointMessage createBodyJointMessage -> JoltPhysicsEngine.createBodyJoint createBodyJointMessage physicsEngine
        | DestroyBodyJointMessage destroyBodyJointMessage -> JoltPhysicsEngine.destroyBodyJoint destroyBodyJointMessage physicsEngine
        | CreateFluidEmitterMessage _ -> () // no fluid particle support
        | DestroyFluidEmitterMessage _ -> () // no fluid particle support
        | SetBodyEnabledMessage setBodyEnabledMessage -> JoltPhysicsEngine.setBodyEnabled setBodyEnabledMessage physicsEngine
        | SetBodyCenterMessage setBodyCenterMessage -> JoltPhysicsEngine.setBodyCenter setBodyCenterMessage physicsEngine
        | SetBodyRotationMessage setBodyRotationMessage -> JoltPhysicsEngine.setBodyRotation setBodyRotationMessage physicsEngine
        | SetBodyLinearVelocityMessage setBodyLinearVelocityMessage -> JoltPhysicsEngine.setBodyLinearVelocity setBodyLinearVelocityMessage physicsEngine
        | SetBodyAngularVelocityMessage setBodyAngularVelocityMessage -> JoltPhysicsEngine.setBodyAngularVelocity setBodyAngularVelocityMessage physicsEngine
        | MoveBodyMessage moveBodyMessage -> JoltPhysicsEngine.moveBody moveBodyMessage physicsEngine
        | SetBodyVehicleForwardInputMessage setBodyVehicleForwardInputMessage -> JoltPhysicsEngine.setBodyVehicleForwardInput setBodyVehicleForwardInputMessage physicsEngine
        | SetBodyVehicleRightInputMessage setBodyVehicleRightInputMessage -> JoltPhysicsEngine.setBodyVehicleRightInput setBodyVehicleRightInputMessage physicsEngine
        | SetBodyVehicleBrakeInputMessage setBodyVehicleBrakeInputMessage -> JoltPhysicsEngine.setBodyVehicleBrakeInput setBodyVehicleBrakeInputMessage physicsEngine
        | SetBodyVehicleHandBrakeInputMessage setBodyVehicleHandBrakeInputMessage -> JoltPhysicsEngine.setBodyVehicleHandBrakeInput setBodyVehicleHandBrakeInputMessage physicsEngine
        | SetBodyJointMotorEnabledMessage setBodyJointMotorEnabledMessage -> JoltPhysicsEngine.setBodyJointMotorEnabled setBodyJointMotorEnabledMessage physicsEngine
        | SetBodyJointMotorSpeedMessage setBodyJointMotorSpeedMessage -> JoltPhysicsEngine.setBodyJointMotorSpeed setBodyJointMotorSpeedMessage physicsEngine
        | SetBodyJointSpringEnabledMessage setBodyJointSpringEnabledMessage -> JoltPhysicsEngine.setBodyJointSpringEnabled setBodyJointSpringEnabledMessage physicsEngine
        | SetBodyJointTargetAngleMessage setBodyJointTargetAngleMessage -> JoltPhysicsEngine.setBodyJointTargetAngle setBodyJointTargetAngleMessage physicsEngine
        | ApplyBodyLinearImpulseMessage applyBodyLinearImpulseMessage -> JoltPhysicsEngine.applyBodyLinearImpulse applyBodyLinearImpulseMessage physicsEngine
        | ApplyBodyAngularImpulseMessage applyBodyAngularImpulseMessage -> JoltPhysicsEngine.applyBodyAngularImpulse applyBodyAngularImpulseMessage physicsEngine
        | ApplyBodyForceMessage applyBodyForceMessage -> JoltPhysicsEngine.applyBodyForce applyBodyForceMessage physicsEngine
        | ApplyBodyTorqueMessage applyBodyTorqueMessage -> JoltPhysicsEngine.applyBodyTorque applyBodyTorqueMessage physicsEngine
        | ApplyExplosionMessage _ -> Log.warnOnce "Explosions are not yet supported in JoltPhysicsEngine."
        | JumpBodyMessage jumpBodyMessage -> JoltPhysicsEngine.jumpBody jumpBodyMessage physicsEngine
        | UpdateFluidEmitterMessage _ -> () // no fluid particle support
        | EmitFluidParticlesMessage _ -> () // no fluid particle support
        | SetFluidParticlesMessage _ -> () // no fluid particle support
        | ChooseFluidParticlesMessage _ -> () // no fluid particle support
        | ClearFluidParticlesMessage _ -> () // no fluid particle support
        | SetGravityMessage gravity -> physicsEngine.PhysicsContext.Gravity <- gravity

    static member private createIntegrationMessages (physicsEngine : JoltPhysicsEngine) =

        // handle character body collision events
        lock physicsEngine.CharacterContactLock $ fun () ->
            for contactEvent in physicsEngine.CharacterContactEvents do
                match contactEvent with
                | CharacterContactAdded (character, character2Identifier, _, _, contactNormal) ->
                    let bodyId = (physicsEngine.CharacterUserData[character.ID]).CharacterBodyId
                    let body2IdOpt =
                        match character2Identifier with
                        | ValueLeft character2ID ->
                            match physicsEngine.CharacterUserData.TryGetValue character2ID with
                            | (true, characterUserData) -> ValueSome characterUserData.CharacterBodyId
                            | (false, _) -> ValueNone
                        | ValueRight body2ID ->
                            match physicsEngine.BodyUserData.TryGetValue body2ID with
                            | (true, bodyUserData) -> ValueSome bodyUserData.BodyId
                            | (false, _) -> ValueNone
                    match body2IdOpt with
                    | ValueSome body2Id ->
                        JoltPhysicsEngine.handleCharacterPenetration bodyId body2Id contactNormal physicsEngine
                        JoltPhysicsEngine.handleCharacterPenetration body2Id bodyId -contactNormal physicsEngine
                    | ValueNone -> ()
                | CharacterContactRemoved (character, character2Identifier, _) ->
                    let bodyId = physicsEngine.CharacterUserData[character.ID].CharacterBodyId
                    let body2IdOpt =
                        match character2Identifier with
                        | ValueLeft character2ID ->
                            match physicsEngine.CharacterUserData.TryGetValue character2ID with
                            | (true, characterUserData) -> ValueSome characterUserData.CharacterBodyId
                            | (false, _) -> ValueNone
                        | ValueRight body2ID ->
                            match physicsEngine.BodyUserData.TryGetValue body2ID with
                            | (true, bodyUserData) -> ValueSome bodyUserData.BodyId
                            | (false, _) -> ValueNone
                    match body2IdOpt with
                    | ValueSome body2Id ->
                        JoltPhysicsEngine.handleCharacterSeparation bodyId body2Id physicsEngine
                        JoltPhysicsEngine.handleCharacterSeparation body2Id bodyId physicsEngine
                    | ValueNone -> ()
            physicsEngine.CharacterContactEvents.Clear ()

        // handle non-character body collision events
        lock physicsEngine.BodyContactLock $ fun () ->
            for contactEvent in physicsEngine.BodyContactEvents do
                match contactEvent with
                | BodyContactAdded (bodyID, body2ID, contactNormal) ->
                    match physicsEngine.BodyUserData.TryGetValue bodyID with
                    | (true, bodyUserData) ->
                        match physicsEngine.BodyUserData.TryGetValue body2ID with
                        | (true, body2UserData) ->
                            JoltPhysicsEngine.handleBodyPenetration bodyUserData.BodyId body2UserData.BodyId contactNormal physicsEngine
                            JoltPhysicsEngine.handleBodyPenetration body2UserData.BodyId bodyUserData.BodyId -contactNormal physicsEngine
                        | (false, _) -> ()
                    | (false, _) -> ()
                | BodyContactRemoved (bodyID, body2ID) ->
                    match physicsEngine.BodyUserData.TryGetValue bodyID with
                    | (true, bodyUserData) ->
                        match physicsEngine.BodyUserData.TryGetValue body2ID with
                        | (true, body2UserData) ->
                            JoltPhysicsEngine.handleBodySeparation bodyUserData.BodyId body2UserData.BodyId physicsEngine
                            JoltPhysicsEngine.handleBodySeparation body2UserData.BodyId bodyUserData.BodyId physicsEngine
                        | (false, _) -> ()
                    | (false, _) -> ()
            physicsEngine.BodyContactEvents.Clear ()

        // submit body joint break messages
        for bodyConstraintEvent in physicsEngine.BodyConstraintEvents do
            match bodyConstraintEvent with
            | BodyConstraintBreak (bodyJointId, breakingPoint, breakingOverflow) ->
                let bodyJointBreakMessage = BodyJointBreakMessage { BodyJointId = bodyJointId; BreakingPoint = breakingPoint; BreakingOverflow = breakingOverflow }
                physicsEngine.IntegrationMessages.Add bodyJointBreakMessage
        physicsEngine.BodyConstraintEvents.Clear ()

        // submit character body transform messages
        let bodyInterface = physicsEngine.PhysicsContext.BodyInterface // OPTIMIZATION: cache property for efficiency.
        for characterEntry in physicsEngine.Characters do
            let bodyId = characterEntry.Key
            let character = characterEntry.Value
            let bodyUserData = physicsEngine.BodyUserData[character.InnerBodyID]
            if bodyUserData.BodyEnabled then
                let innerBodyId = character.InnerBodyID
                let bodyTransformMessage =
                    BodyTransformMessage
                        { BodyId = bodyId
                          Center = character.Position
                          Rotation = character.Rotation
                          LinearVelocity = character.LinearVelocity
                          AngularVelocity = bodyInterface.GetAngularVelocity &innerBodyId }
                physicsEngine.IntegrationMessages.Add bodyTransformMessage

        // submit non-character body transform messages
        for bodiesEntry in physicsEngine.Bodies do
            let bodyId = bodiesEntry.Key
            let bodyID = bodiesEntry.Value
            let bodyUserData = physicsEngine.BodyUserData[bodyID]
            if  bodyUserData.BodyEnabled &&
                bodyInterface.IsActive &bodyID &&
                not (physicsEngine.Characters.ContainsKey bodyId) then
                let bodyTransformMessage =
                    BodyTransformMessage
                        { BodyId = bodyId
                          Center = bodyInterface.GetPosition &bodyID
                          Rotation = bodyInterface.GetRotation &bodyID
                          LinearVelocity = bodyInterface.GetLinearVelocity &bodyID
                          AngularVelocity = bodyInterface.GetAngularVelocity &bodyID }
                physicsEngine.IntegrationMessages.Add bodyTransformMessage

    static member make (gravity : Vector3) =

        // initialize Jolt logging
        Foundation.SetTraceHandler (fun message -> Log.info message)
        Foundation.SetAssertFailureHandler (fun expression message file line ->
            Log.errorOnce (expression + " " + message + " in " + file + " on line " + string line + ".")
            Debugger.Break ()
            false)

        // initialize Jolt foundation layer
        if not (Foundation.Init false) then
            Log.fail "Could not initialize Jolt Physics."

        // setup multiphase physics pipeline.
        // we use 3 layers: one for non-moving objects, one for moving objects, and one for disabled objects.
        // we use a 1-to-1 mapping between object layers and broadphase layers.
        let layerCount = 3u
        let objectLayerPairFilter = new ObjectLayerPairFilterTable (layerCount)
        objectLayerPairFilter.EnableCollision (Constants.Physics.ObjectLayerNonMoving, Constants.Physics.ObjectLayerMoving)
        objectLayerPairFilter.EnableCollision (Constants.Physics.ObjectLayerMoving, Constants.Physics.ObjectLayerMoving)
        let broadPhaseLayerInterface = new BroadPhaseLayerInterfaceTable (layerCount, layerCount)
        broadPhaseLayerInterface.MapObjectToBroadPhaseLayer (Constants.Physics.ObjectLayerNonMoving, Constants.Physics.BroadPhaseLayerNonMoving)
        broadPhaseLayerInterface.MapObjectToBroadPhaseLayer (Constants.Physics.ObjectLayerMoving, Constants.Physics.BroadPhaseLayerMoving)
        let objectVsBroadPhaseLayerFilter = new ObjectVsBroadPhaseLayerFilterTable (broadPhaseLayerInterface, layerCount, objectLayerPairFilter, layerCount)

        // configure and create the Jolt physics system
        let mutable physicsSystemSettings = PhysicsSystemSettings ()
        physicsSystemSettings.ObjectLayerPairFilter <- objectLayerPairFilter
        physicsSystemSettings.BroadPhaseLayerInterface <- broadPhaseLayerInterface
        physicsSystemSettings.ObjectVsBroadPhaseLayerFilter <- objectVsBroadPhaseLayerFilter
        physicsSystemSettings.MaxBodies <- Constants.Physics.Collision3dBodiesMax
        physicsSystemSettings.MaxBodyPairs <- Constants.Physics.Collision3dBodyPairsMax
        physicsSystemSettings.MaxContactConstraints <- Constants.Physics.Collision3dContactConstraintsMax
        let physicsSystem = new PhysicsSystem (physicsSystemSettings)
        physicsSystem.Gravity <- gravity

        // create some physics engine bookkeeping fields that will be used by body contact handlers
        let bodyContactLock = obj ()
        let bodyContactEvents = HashSet ()
        let bodyUserData = dictPlus (HashIdentity.FromFunctions (fun (bodyID : BodyID) -> int bodyID.ID) (fun (bodyID : BodyID) (bodyID2 : BodyID) -> bodyID.ID = bodyID2.ID)) []

        // validate contact with category and mask
        physicsSystem.add_OnContactValidate (fun _ body body2 _ _ ->
            let bodyID = body.ID
            let body2ID = body2.ID
            lock bodyContactLock $ fun () ->
                // TODO: P1: optimize collision mask and categories check with in-place body user data.
                match bodyUserData.TryGetValue bodyID with
                | (true, bodyUserData_) ->
                    match bodyUserData.TryGetValue body2ID with
                    | (true, body2UserData) ->
                        if  bodyUserData_.BodyCollisionGroup <> 0 &&
                            bodyUserData_.BodyCollisionGroup = body2UserData.BodyCollisionGroup then
                            if bodyUserData_.BodyCollisionGroup > 0
                            then ValidateResult.AcceptAllContactsForThisBodyPair
                            else ValidateResult.RejectAllContactsForThisBodyPair
                        elif
                            bodyUserData_.BodyCollisionCategories &&& body2UserData.BodyCollisionMask <> 0UL &&
                            body2UserData.BodyCollisionCategories &&& bodyUserData_.BodyCollisionMask <> 0UL then
                            ValidateResult.AcceptAllContactsForThisBodyPair
                        else ValidateResult.RejectAllContactsForThisBodyPair
                    | (false, _) -> ValidateResult.AcceptContact
                | (false, _) -> ValidateResult.AcceptContact)

        // create body contact add event
        physicsSystem.add_OnContactAdded (fun _ body body2 manifold _ ->
            let bodyID = body.ID
            let body2ID = body2.ID
            let contactNormal = manifold.WorldSpaceNormal
            lock bodyContactLock $ fun () -> bodyContactEvents.Add (BodyContactAdded (bodyID, body2ID, contactNormal)) |> ignore<bool>)

        // create body contact remove event
        physicsSystem.add_OnContactRemoved (fun _ subShapeIDPair ->
            let bodyID = subShapeIDPair.Body1ID
            let body2ID = subShapeIDPair.Body2ID
            lock bodyContactLock $ fun () -> bodyContactEvents.Add (BodyContactRemoved (bodyID, body2ID)) |> ignore<bool>)

        // create job system
        let jobSystem =
            // TODO: P1: expose this from the wrapper and then uncomment.
            //if Constants.Engine.RunSynchronously
            //then new JobSystemSingleThreaded ()
            //else
                let mutable jobSystemConfig = JobSystemThreadPoolConfig ()
                jobSystemConfig.maxJobs <- uint Constants.Physics.Collision3dJobsMax
                jobSystemConfig.maxBarriers <- uint Constants.Physics.Collision3dBarriersMax
                jobSystemConfig.numThreads <- Constants.Physics.Collision3dThreads
                new JobSystemThreadPool (&jobSystemConfig)

        // make physics engine
        { PhysicsContext = physicsSystem
          PhysicsContextSettings = physicsSystemSettings
          JobSystem = jobSystem
          UnscaledPointsCache = dictPlus UnscaledPointsKey.comparer []
          CharacterVsCharacterCollision = new CharacterVsCharacterCollisionSimple ()
          CharacterContactLock = obj ()
          CharacterContactEvents = hashSetPlus HashIdentity.Structural []
          CharacterCollisions = dictPlus HashIdentity.Structural []
          CharacterUserData = dictPlus HashIdentity.Structural []
          Characters = dictPlus HashIdentity.Structural []
          VehicleConstraints = dictPlus HashIdentity.Structural []
          VehicleTireStates = dictPlus HashIdentity.Structural []
          BodyUnoptimizedCreationCount = 0
          BodyContactLock = bodyContactLock
          BodyContactEvents = bodyContactEvents
          BodyCollisionsGround = dictPlus HashIdentity.Structural []
          BodyCollisionsAll = dictPlus HashIdentity.Structural []
          BodyIntersections = dictPlus HashIdentity.Structural []
          BodyUserData = bodyUserData
          Bodies = dictPlus HashIdentity.Structural []
          BodyTargets = dictPlus HashIdentity.Structural []
          BodiesTargeted = hashSetPlus HashIdentity.Structural []
          CreateBodyJointMessages = dictPlus HashIdentity.Structural []
          BodyConstraintEvents = List ()
          BodyConstraintBreakingPoints = dictPlus HashIdentity.Structural []
          BodyConstraints = dictPlus HashIdentity.Structural []
          BodyConstraintsBroken = hashSetPlus HashIdentity.Structural []
          BodyConstraintsSpringEnabled = hashSetPlus HashIdentity.Structural []
          IntegrationMessages = List () }

    interface PhysicsEngine with

        member physicsEngine.GravityDefault =
            Constants.Physics.GravityDefault

        member physicsEngine.Gravity =
            physicsEngine.PhysicsContext.Gravity

        member physicsEngine.GetBodyExists bodyId = 
            physicsEngine.Characters.ContainsKey bodyId ||
            physicsEngine.Bodies.ContainsKey bodyId

        member physicsEngine.GetBodyContactNormals bodyId =
            [|match physicsEngine.Characters.TryGetValue bodyId with
              | (true, character) ->
                  match physicsEngine.CharacterCollisions.TryGetValue character with
                  | (true, collisions) -> yield! collisions.Values
                  | (false, _) -> ()
              | (false, _) ->
                  match physicsEngine.BodyCollisionsAll.TryGetValue bodyId with
                  | (true, collisions) -> for collision in collisions.Values do collision
                  | (false, _) -> ()|]

        member physicsEngine.GetBodyIntersections bodyId =
            [|match physicsEngine.BodyIntersections.TryGetValue bodyId with
              | (true, intersections) ->
                  for body2Id in intersections do
                      { BodyShapeIntersector = { BodyId = bodyId; BodyShapeIndex = 0 }
                        BodyShapeIntersectee = { BodyId = body2Id; BodyShapeIndex = 0 }}
              | (false, _) -> ()|]

        member physicsEngine.GetBodyLinearVelocity bodyId =
            match physicsEngine.Characters.TryGetValue bodyId with
            | (true, character) -> character.LinearVelocity
            | (false, _) ->
                match physicsEngine.Bodies.TryGetValue bodyId with
                | (true, bodyID) -> physicsEngine.PhysicsContext.BodyInterface.GetLinearVelocity &bodyID
                | (false, _) -> failwith ("No body with BodyId = " + scstring bodyId + ".")

        member physicsEngine.GetBodyAngularVelocity bodyId =
            match JoltPhysicsEngine.tryGetBodyID bodyId physicsEngine with
            | ValueSome bodyID -> physicsEngine.PhysicsContext.BodyInterface.GetAngularVelocity &bodyID
            | ValueNone -> failwith ("No body with BodyId = " + scstring bodyId + ".")

        member physicsEngine.GetBodyToGroundContactNormals bodyId =
            match physicsEngine.Characters.TryGetValue bodyId with
            | (true, character) ->
                if character.GroundState = GroundState.OnGround
                then [|character.GroundNormal|]
                else [||]
            | (false, _) ->
                match physicsEngine.BodyCollisionsGround.TryGetValue bodyId with
                | (true, collisions) -> Array.ofSeq collisions.Values
                | (false, _) -> [||]

        member physicsEngine.GetBodyToGroundContactNormalOpt bodyId =
            let groundNormals = (physicsEngine :> PhysicsEngine).GetBodyToGroundContactNormals bodyId
            match groundNormals with
            | [||] -> None
            | _ ->
                let averageNormal = Array.reduce (fun normal normal2 -> (normal + normal2) * 0.5f) groundNormals
                Some averageNormal

        member physicsEngine.GetBodyToGroundContactTangentOpt bodyId =
            match (physicsEngine :> PhysicsEngine).GetBodyToGroundContactNormalOpt bodyId with
            | Some normal -> Some (Vector3.Cross (v3Forward, normal))
            | None -> None

        member physicsEngine.GetBodyGrounded bodyId =
            match physicsEngine.Characters.TryGetValue bodyId with
            | (true, character) -> character.GroundState = GroundState.OnGround
            | (false, _) -> physicsEngine.BodyCollisionsGround.ContainsKey bodyId

        member physicsEngine.GetBodyGroundVelocity bodyId =
            match physicsEngine.Characters.TryGetValue bodyId with
            | (true, character) -> physicsEngine.CharacterUserData[character.ID].CharacterGroundVelocity
            | (false, _) ->
                match (physicsEngine.Bodies.TryGetValue bodyId, physicsEngine.BodyCollisionsGround.TryGetValue bodyId) with
                | ((true, bodyID), (true, collisions)) when collisions.Count > 0 ->
                    match physicsEngine.Bodies.TryGetValue (Seq.head collisions.Keys) with
                    | (true, groundBodyID) ->
                        let bodyInterface = physicsEngine.PhysicsContext.BodyInterface
                        let position = bodyInterface.GetPosition &bodyID
                        bodyInterface.GetPointVelocity (&groundBodyID, &position)
                    | (false, _) -> v3Zero
                | (_, _) -> v3Zero

        member physicsEngine.GetBodyMass bodyId =
            match physicsEngine.Characters.TryGetValue bodyId with
            | (true, character) -> character.Mass
            | (false, _) ->
                match JoltPhysicsEngine.tryGetBodyID bodyId physicsEngine with
                | ValueSome bodyID ->
                    let mutable bodyLockRead = BodyLockRead ()
                    try physicsEngine.PhysicsContext.BodyLockInterface.LockRead (&bodyID, &bodyLockRead)
                        if bodyLockRead.Succeeded then
                            let body = bodyLockRead.Body
                            if body.MotionType = MotionType.Dynamic then
                                let inverseMass = body.MotionProperties.InverseMassUnchecked
                                if inverseMass > 0.0f then 1.0f / inverseMass else 0.0f
                            else 0.0f
                        else Log.warnOnce "Failed to find expected body."; 0.0f
                    finally physicsEngine.PhysicsContext.BodyLockInterface.UnlockRead &bodyLockRead
                | ValueNone -> failwith ("No body with BodyId = " + scstring bodyId + ".")

        member physicsEngine.GetBodySensor bodyId =
            match JoltPhysicsEngine.tryGetBodyID bodyId physicsEngine with
            | ValueSome bodyID ->
                let mutable bodyLockRead = BodyLockRead ()
                try physicsEngine.PhysicsContext.BodyLockInterface.LockRead (&bodyID, &bodyLockRead)
                    if bodyLockRead.Succeeded
                    then bodyLockRead.Body.IsSensor
                    else Log.warnOnce "Failed to find expected body."; false
                finally physicsEngine.PhysicsContext.BodyLockInterface.UnlockRead &bodyLockRead
            | ValueNone -> failwith ("No body with BodyId = " + scstring bodyId + ".")

        member physicsEngine.GetBodyWheelModelMatrix (wheelModelRight, wheelModelUp, wheelIndex, bodyId) =
            match physicsEngine.VehicleConstraints.TryGetValue bodyId with
            | (true, vehicleConstraint) when wheelIndex >= 0 && wheelIndex < vehicleConstraint.WheelsCount ->
                JoltPhysicsEngine.getWheelWorldTransform vehicleConstraint wheelIndex wheelModelRight wheelModelUp
            | (_, _) -> m4Identity

        member physicsEngine.GetBodyWheelStateOpt (wheelIndex, bodyId) =
            match physicsEngine.VehicleConstraints.TryGetValue bodyId with
            | (true, vehicleConstraint) when wheelIndex >= 0 && wheelIndex < vehicleConstraint.WheelsCount ->
                let wheel = vehicleConstraint.GetWheel<WheelWV> wheelIndex
                let wheelSlip = // only meaningful while in contact since the tire callback is only made then
                    if wheel.HasContact
                    then physicsEngine.VehicleTireStates[bodyId].VehicleWheelSlips[wheelIndex]
                    else v2Zero
                let contactOpt =
                    if wheel.HasContact then
                        let contactBodyIdOpt =
                            match physicsEngine.BodyUserData.TryGetValue wheel.ContactBodyID with
                            | (true, bodyUserData) -> Some bodyUserData.BodyId
                            | (false, _) -> None
                        Some
                            { ContactBodyIdOpt = contactBodyIdOpt
                              ContactPosition = wheel.ContactPosition
                              ContactNormal = wheel.ContactNormal
                              ContactPointVelocity = wheel.ContactPointVelocity }
                    else None
                Some
                    { WheelRotationAngle = wheel.RotationAngle
                      WheelAngularVelocity = wheel.AngularVelocity
                      WheelSteerAngle = wheel.SteerAngle
                      WheelSuspensionLength = wheel.SuspensionLength
                      WheelLongitudinalSlip = wheelSlip.X
                      WheelLateralSlip = wheelSlip.Y
                      WheelContactOpt = contactOpt }
            | (_, _) -> None

        member physicsEngine.GetBodyVehicleStateOpt bodyId =
            match physicsEngine.VehicleConstraints.TryGetValue bodyId with
            | (true, vehicleConstraint) ->
                let controller = vehicleConstraint.GetController<WheeledVehicleController> ()
                let engine = controller.Engine
                let transmission = controller.Transmission
                Some
                    { VehicleWheelCount = vehicleConstraint.WheelsCount
                      VehicleWheelSpeedAtClutch = controller.WheelSpeedAtClutch
                      VehicleEngineRpm = engine.CurrentRPM
                      VehicleGear = transmission.CurrentGear
                      VehicleGearRatio = transmission.CurrentRatio
                      VehicleGearSwitching = transmission.IsSwitchingGear
                      VehicleClutchFriction = transmission.ClutchFriction }
            | (false, _) -> None

        member physicsEngine.GetBodyJointExists bodyJointId =
            physicsEngine.BodyConstraints.ContainsKey bodyJointId

        member physicsEngine.GetBodyJointBroken bodyJointId =
            physicsEngine.BodyConstraintsBroken.Contains bodyJointId

        member physicsEngine.GetBodyJointMotorSpeed bodyJointId =
            match physicsEngine.BodyConstraints.TryGetValue bodyJointId with
            | (true, constrain) ->
                match constrain with
                | :? HingeConstraint as hinge -> hinge.TargetAngularVelocity
                | :? SliderConstraint as slider -> slider.TargetVelocity
                | _ -> 0.0f
            | (false, _) -> 0.0f

        member physicsEngine.GetBodyJointSpringEnabled bodyJointId =
            physicsEngine.BodyConstraintsSpringEnabled.Contains bodyJointId

        member physicsEngine.GetBodyJointTargetAngle bodyJointId =
            match physicsEngine.BodyConstraints.TryGetValue bodyJointId with
            | (true, constrain) ->
                match constrain with
                | :? HingeConstraint as hinge -> hinge.TargetAngle
                | _ -> 0.0f
            | (false, _) -> 0.0f

        member physicsEngine.GetFluidEmitterExists _ =
            false // no fluid emitter support

        member physicsEngine.GetFluidEmitterFluidGrounded _ =
            false // no fluid emitter support

        member physicsEngine.RayCast (ray, collisionCategory, collisionMask, closestOnly) =
            let ray = Ray (&ray.Origin, &ray.Direction)
            let bodyFilterID bodyID =
                match physicsEngine.BodyUserData.TryGetValue bodyID with
                | (true, bodyUserData) ->
                    let objectLayer = physicsEngine.PhysicsContext.BodyInterface.GetObjectLayer &bodyID
                    let bodyEnabled = objectLayer <> Constants.Physics.ObjectLayerDisabled
                    bodyEnabled &&
                    bodyUserData.BodyCollisionMask &&& collisionCategory <> 0UL &&
                    bodyUserData.BodyCollisionCategories &&& collisionMask <> 0UL
                | (false, _) -> false
            let bodyFilterInstance (body : Body) = bodyFilterID body.ID
            use bodyFilter = new BodyFilterLambda (bodyFilterID, bodyFilterInstance)
            let rayCastResults =
                if closestOnly then
                    let mutable rayCastResult = Unchecked.defaultof<RayCastResult>
                    if physicsEngine.PhysicsContext.NarrowPhaseQuery.CastRay (&ray, &rayCastResult, null, null, bodyFilter)
                    then List [rayCastResult]
                    else List ()
                else
                    let rayCastSettings = RayCastSettings ()
                    let collectorType = CollisionCollectorType.AllHitSorted // TODO: consider allowing for unsorted hits.
                    let rayCastResults = List ()
                    physicsEngine.PhysicsContext.NarrowPhaseQuery.CastRay
                        (&ray, rayCastSettings, collectorType, rayCastResults, null, null, bodyFilter) |> ignore<bool>
                    rayCastResults
            [|for rayCastResult in rayCastResults do
                let bodyId = physicsEngine.BodyUserData[rayCastResult.BodyID].BodyId
                let subShapeID = SubShapeID rayCastResult.subShapeID2
                let position = ray.Position + ray.Direction * rayCastResult.Fraction
                let mutable bodyLockRead = BodyLockRead ()
                let struct (normal, bodyShapeIndex) =
                    try physicsEngine.PhysicsContext.BodyLockInterface.LockRead (&rayCastResult.BodyID, &bodyLockRead)
                        if bodyLockRead.Succeeded then
                            let body = bodyLockRead.Body
                            struct (body.GetWorldSpaceSurfaceNormal (&subShapeID, &position), JoltPhysicsEngine.getBodyShapeIndex body subShapeID.Value)
                        else Log.warnOnce "Failed to find expected body."; struct (v3Up, Constants.Physics.InternalIndex)
                    finally physicsEngine.PhysicsContext.BodyLockInterface.UnlockRead &bodyLockRead
                let bodyShapeIndex = { BodyId = bodyId; BodyShapeIndex = bodyShapeIndex }
                BodyIntersection.make bodyShapeIndex rayCastResult.Fraction position normal|]

        member physicsEngine.ShapeCast (shape, transformOpt, ray, collisionCategory, collisionMask, closestOnly) =
            match JoltPhysicsEngine.tryCreateShape shape with
            | Some (shape, shapeTransformOpt) ->

                // compose the shape's transform with the given one, starting from the ray's origin as with Box2D, and
                // transposing to the column-vector form that JoltPhysicsSharp expects
                use shape = shape
                let shapeAffine = Option.defaultValue Affine.Identity shapeTransformOpt
                let castAffine = Option.defaultValue Affine.Identity transformOpt
                let rotation = Quaternion.Multiply (shapeAffine.Rotation, castAffine.Rotation)
                let scale = shapeAffine.Scale * castAffine.Scale |> JoltPhysicsEngine.sanitizeScale
                let translation =
                    ray.Origin +
                    Vector3.Transform (shapeAffine.Translation * castAffine.Scale, castAffine.Rotation) +
                    castAffine.Translation
                let transformMatrix =
                    Matrix4x4.Transpose (Matrix4x4.CreateFromQuaternion rotation * Matrix4x4.CreateTranslation translation)
                use shapeScaledOpt = if scale <> v3One then new ScaledShape (shape, &scale) else null
                let shapeCast = if notNull shapeScaledOpt then shapeScaledOpt :> Shape else shape :> Shape
                let baseOffset = ray.Origin
                let collectionType =
                    if closestOnly
                    then CollisionCollectorType.ClosestHit
                    else CollisionCollectorType.AllHitSorted
                let bodyFilterID bodyID =
                    match physicsEngine.BodyUserData.TryGetValue bodyID with
                    | (true, bodyUserData) ->
                        let objectLayer = physicsEngine.PhysicsContext.BodyInterface.GetObjectLayer &bodyID
                        let bodyEnabled = objectLayer <> Constants.Physics.ObjectLayerDisabled
                        bodyEnabled &&
                        bodyUserData.BodyCollisionMask &&& collisionCategory <> 0UL &&
                        bodyUserData.BodyCollisionCategories &&& collisionMask <> 0UL
                    | (false, _) -> false
                let bodyFilterInstance (body : Body) = bodyFilterID body.ID
                use bodyFilter = new BodyFilterLambda (bodyFilterID, bodyFilterInstance)
                let rayCastResults = List ()
                physicsEngine.PhysicsContext.NarrowPhaseQuery.CastShape
                    (shapeCast, &transformMatrix, &ray.Direction, &baseOffset, collectionType, rayCastResults, null, null, bodyFilter, null) |> ignore<bool>
                [|for rayCastResult in rayCastResults do
                    let bodyID = rayCastResult.BodyID2 // second body since the first is the user-provided shape
                    let bodyId = physicsEngine.BodyUserData[bodyID].BodyId
                    let subShapeID = rayCastResult.SubShapeID2
                    let position = ray.Origin + ray.Direction * rayCastResult.Fraction
                    let mutable bodyLockRead = BodyLockRead ()
                    let struct (normal, bodyShapeIndex) =
                        try physicsEngine.PhysicsContext.BodyLockInterface.LockRead (&bodyID, &bodyLockRead)
                            if bodyLockRead.Succeeded then
                                let body = bodyLockRead.Body
                                struct (body.GetWorldSpaceSurfaceNormal (&subShapeID, &position), JoltPhysicsEngine.getBodyShapeIndex body subShapeID.Value)
                            else Log.warnOnce "Failed to find expected body."; struct (v3Up, Constants.Physics.InternalIndex)
                        finally physicsEngine.PhysicsContext.BodyLockInterface.UnlockRead &bodyLockRead
                    let bodyShapeIndex = { BodyId = bodyId; BodyShapeIndex = bodyShapeIndex }
                    BodyIntersection.make bodyShapeIndex rayCastResult.Fraction position normal|]
            | None ->
                let shapeCaseName = getCaseName shape
                Log.warnOnce ("ShapeCast does not support shape type '" + shapeCaseName + "'.")
                [||]

        member physicsEngine.HandleMessage physicsMessage =
            JoltPhysicsEngine.handlePhysicsMessage physicsEngine physicsMessage

        member physicsEngine.TryIntegrate gameDelta =

            // integrate only when time has passed
            let stepTime = gameDelta.SecondsF
            if stepTime > 0.0f then

                // stop bodies that are no longer being moved to targets
                for bodyId in physicsEngine.BodiesTargeted do
                    if not (physicsEngine.BodyTargets.ContainsKey bodyId) then
                        let bodyID = physicsEngine.Bodies[bodyId]
                        let zero = v3Zero
                        physicsEngine.PhysicsContext.BodyInterface.SetLinearAndAngularVelocity (&bodyID, &zero, &zero)
                physicsEngine.BodiesTargeted.Clear ()

                // move bodies to their targets over this step
                for KeyValue (bodyId, struct (center, rotation)) in physicsEngine.BodyTargets do
                    let bodyID = physicsEngine.Bodies[bodyId]
                    let rotation = rotation.Normalized // NOTE: Jolt expects this to be normalized.
                    physicsEngine.PhysicsContext.BodyInterface.MoveKinematic (&bodyID, &center, &rotation, stepTime)
                    physicsEngine.BodiesTargeted.Add bodyId |> ignore<bool>
                physicsEngine.BodyTargets.Clear ()

                // update characters before the physics update, as Jolt prescribes, so that they move with their
                // ground's velocity for this step as the physics update then moves that ground
                for character in physicsEngine.Characters.Values do
                    if physicsEngine.BodyUserData[character.InnerBodyID].BodyEnabled then
                        JoltPhysicsEngine.updateCharacter stepTime character physicsEngine

                // reset tire slips to be tracked anew during the physics update
                for vehicleTireState in physicsEngine.VehicleTireStates.Values do
                    Array.fill vehicleTireState.VehicleWheelSlips 0 vehicleTireState.VehicleWheelSlips.Length v2Zero

                // update non-character physics, logging on error (integration should still advance sim regardless of error)
                match physicsEngine.PhysicsContext.Update (stepTime, Constants.Physics.Collision3dSteps, physicsEngine.JobSystem) with
                | PhysicsUpdateError.ManifoldCacheFull as error ->
                    Log.warnOnce
                        ("Jolt Physics internal error: " + scstring error + ". Consider increasing Constants.Physics." +
                         nameof Constants.Physics.Collision3dContactConstraintsMax + ".")
                | PhysicsUpdateError.BodyPairCacheFull as error ->
                    Log.warnOnce
                        ("Jolt Physics internal error: " + scstring error + ". Consider increasing Constants.Physics." +
                         nameof Constants.Physics.Collision3dBodyPairsMax + ".")
                | PhysicsUpdateError.ContactConstraintsFull as error ->
                    Log.warnOnce
                        ("Jolt Physics internal error: " + scstring error + ". Consider increasing Constants.Physics." +
                         nameof Constants.Physics.Collision3dContactConstraintsMax + ".")
                | _ -> ()

                // carry characters with ground that moved away from them during the physics update, which characters
                // updated before it cannot follow since the ground was still in their way
                for character in physicsEngine.Characters.Values do
                    if physicsEngine.BodyUserData[character.InnerBodyID].BodyEnabled then
                        let groundVelocity = physicsEngine.CharacterUserData[character.ID].CharacterGroundVelocity
                        let groundSpeedAway = -(groundVelocity.Dot character.GroundNormal)
                        if character.GroundState = GroundState.OnGround && groundSpeedAway > 0.0f then
                            let characterLayer = Constants.Physics.ObjectLayerMoving
                            let mutable stepDown = -character.GroundNormal * groundSpeedAway * stepTime * 2.0f
                            JoltApiFixes.JPH_CharacterVirtual_StickToFloor
                                (character.Handle, &stepDown, characterLayer.Value, physicsEngine.PhysicsContext.Handle, 0n, 0n)
                            |> ignore<bool>

                // update constraints
                for bodyConstraintEntry in physicsEngine.BodyConstraintBreakingPoints do
                    let bodyJointId = bodyConstraintEntry.Key
                    let breakingPoint = bodyConstraintEntry.Value
                    let constrain = physicsEngine.BodyConstraints[bodyJointId]
                    let lambdaPositionOpt =
                        match constrain with
                        | :? HingeConstraint as constrain -> ValueSome constrain.TotalLambdaPosition.Magnitude
                        | :? DistanceConstraint as constrain -> ValueSome constrain.TotalLambdaPosition
                        | _ -> ValueNone
                    match lambdaPositionOpt with
                    | ValueSome lambdaPosition ->
                        // TODO: does this need to be divided by time step?
                        // See - https://github.com/jrouwe/JoltPhysics/discussions/1301
                        let breakingDelta = lambdaPosition - breakingPoint
                        if breakingDelta >= 0.0f && constrain.Enabled then
                            physicsEngine.BodyConstraintEvents.Add (BodyConstraintBreak (bodyJointId, breakingPoint, breakingDelta))
                            physicsEngine.BodyConstraintsBroken.Add bodyJointId |> ignore<bool>
                            constrain.Enabled <- false
                    | ValueNone -> ()

                // create integration messages
                JoltPhysicsEngine.createIntegrationMessages physicsEngine
                let integrationMessages = SArray.ofSeq physicsEngine.IntegrationMessages
                physicsEngine.IntegrationMessages.Clear ()
                Some integrationMessages

            // no time passed
            else None

        member physicsEngine.TryRender renderContext =
            match renderContext with
            | :? JoltPhysicsEngineRenderContext as renderer ->
                let distanceMaxSquared = renderer.RenderDistanceMax * renderer.RenderDistanceMax
                use drawBodyFilter =
                    new BodyDrawFilterLambda (fun body ->
                        // NOTE: height fields are optional since, without LOD, they're expensive to render.
                        let bounds = body.WorldSpaceBounds
                        (renderer.HeightFieldsRendered || body.Shape.Type <> ShapeType.HeightField) &&
                        JoltPhysicsEngine.getBoundsRenderable renderer distanceMaxSquared bounds.Min bounds.Max)
                let eyeCenter = renderer.EyeCenter
                renderer.DebugRenderer.SetCameraPosition &eyeCenter
                let drawSettings = renderer.DrawSettings
                physicsEngine.PhysicsContext.DrawBodies (&drawSettings, renderer.DebugRenderer, drawBodyFilter)
                JoltPhysicsEngine.renderVehicleWheels renderer distanceMaxSquared physicsEngine
            | _ -> ()

        member physicsEngine.ClearInternal () =

            // clear any in-flight character contacts
            lock physicsEngine.CharacterContactLock $ fun () ->
                physicsEngine.CharacterContactEvents.Clear ()

            // clear character collision tracking
            physicsEngine.CharacterCollisions.Clear ()

            // destroy characters
            physicsEngine.CharacterUserData.Clear ()
            for character in physicsEngine.Characters.Values do
                let innerBodyID = character.InnerBodyID
                let innerBodyId = physicsEngine.BodyUserData[innerBodyID].BodyId
                physicsEngine.CharacterVsCharacterCollision.Remove character
                physicsEngine.BodyUserData.Remove innerBodyID |> ignore<bool>
                physicsEngine.Bodies.Remove innerBodyId |> ignore<bool>
                character.Dispose () // NOTE: this also removes and destroys the character's inner body.
            physicsEngine.Characters.Clear ()

            // clear any in-flight body contacts
            lock physicsEngine.BodyContactLock $ fun () ->
                physicsEngine.BodyContactEvents.Clear ()

            // clear body collision tracking
            physicsEngine.BodyCollisionsGround.Clear ()
            physicsEngine.BodyCollisionsAll.Clear ()
            physicsEngine.BodyIntersections.Clear ()

            // destroy constraints
            for constrain in physicsEngine.BodyConstraints.Values do
                physicsEngine.PhysicsContext.RemoveConstraint constrain
            physicsEngine.BodyConstraints.Clear ()

            // destroy bodies
            for bodyID in physicsEngine.Bodies.Values do
                physicsEngine.PhysicsContext.BodyInterface.RemoveAndDestroyBody &bodyID
            physicsEngine.BodyUserData.Clear ()
            physicsEngine.Bodies.Clear ()
            physicsEngine.BodyTargets.Clear ()
            physicsEngine.BodiesTargeted.Clear ()

            // clear body joints
            physicsEngine.CreateBodyJointMessages.Clear ()
            physicsEngine.BodyConstraintEvents.Clear ()
            physicsEngine.BodyConstraintBreakingPoints.Clear ()
            physicsEngine.BodyConstraints.Clear ()
            physicsEngine.BodyConstraintsBroken.Clear ()
            physicsEngine.BodyConstraintsSpringEnabled.Clear ()

            // clear vehicle step listeners and constraints
            for vehicleConstraint in physicsEngine.VehicleConstraints.Values do
                physicsEngine.PhysicsContext.RemoveStepListener vehicleConstraint
                physicsEngine.PhysicsContext.RemoveConstraint vehicleConstraint
            physicsEngine.VehicleConstraints.Clear ()
            physicsEngine.VehicleTireStates.Clear ()

            // clear integration messages
            physicsEngine.IntegrationMessages.Clear ()

        member physicsEngine.CleanUp () =
            physicsEngine.JobSystem.Dispose ()
            physicsEngine.PhysicsContext.Dispose ()
            Foundation.Shutdown ()
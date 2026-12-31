// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace System.Numerics
open System
open System.ComponentModel
open System.Globalization
open System.Numerics
open FSharp.NativeInterop
open Prime
open Nu

[<AutoOpen>]
module Vector2 =

    type Vector2 with

        member inline this.V3 = Vector3 (this.X, this.Y, 0.0f)
        member inline this.V4 = Vector4 (this.X, this.Y, 0.0f, 0.0f)
        member inline this.V2i = Vector2i (int this.X, int this.Y)
        member inline this.V3i = Vector3i (int this.X, int this.Y, 0)
        member inline this.V4i = Vector4i (int this.X, int this.Y, 0, 0)
        member inline this.Normalized = Vector2.Normalize this
        member inline this.Magnitude = this.Length ()
        member inline this.MagnitudeSquared = this.LengthSquared ()
        member inline this.Distance that = Vector2.Distance (this, that)
        member inline this.DistanceSquared that = Vector2.DistanceSquared (this, that)
        member inline this.Absolute = Vector2 (abs this.X, abs this.Y)
        member inline this.MapX mapper = Vector2 (mapper this.X, this.Y)
        member inline this.MapY mapper = Vector2 (this.X, mapper this.Y)
        member inline this.WithX x = Vector2 (x, this.Y)
        member inline this.WithY y = Vector2 (this.X, y)
        member inline this.Dot that = Vector2.Dot (this, that)
        member inline this.Transform (m : Matrix4x4) = Vector2.Transform (this, m)
        member inline this.Transform (m : Matrix3x2) = Vector2.Transform (this, m)
        member inline this.Transform (q : Quaternion) = Vector2.Transform (this, q)

        /// Compute the wedge product of two vectors.
        member this.Wedge (that : Vector2) =
            this.X * that.Y - this.Y * that.X

        /// Rotate a vector by an angle in radians.
        member this.Rotate r =
            Vector2 (cos r * this.X - sin r * this.Y, sin r * this.X + cos r * this.Y)

        /// Compute angle between vectors.
        member this.AngleBetween (that : Vector2) =
            let a = this.Normalized
            let b = that.Normalized
            let c = a.Dot b
            c |> min 1.0f |> max 0.0f |> acos

        /// Compute power of vector components.
        static member Pow (a : Vector2, b : Vector2) =
            Vector2
                (single (Math.Pow (double a.X, double b.X)),
                 single (Math.Pow (double a.Y, double b.Y)))

        /// Compute modulo of vector components.
        static member Modulo (a : Vector2, b : Vector2) =
            Vector2
                (a.X % b.X,
                 a.Y % b.Y)

        /// Compute the wedge product of two vectors.
        static member inline Wedge (left : Vector2, right : Vector2) =
            left.Wedge right

        /// Rotate a vector by an angle in radians.
        static member inline Rotate (a : Vector2, r) =
            a.Rotate r

    let inline v2 x y = Vector2 (x, y)
    let v2EqApprox (v : Vector2) (v2 : Vector2) epsilon =
        Math.ApproximatelyEqual (v.X, v2.X, epsilon) &&
        Math.ApproximatelyEqual (v.Y, v2.Y, epsilon)
    let inline v2NeqApprox v v2 epsilon = not (v2EqApprox v v2 epsilon)
    let inline v2Dup (a : single) = v2 a a
    let v2One = Vector2.One
    let v2Zero = Vector2.Zero
    let v2UnitX = Vector2.UnitX
    let v2UnitY = Vector2.UnitY
    let v2Up = Vector2.UnitY
    let v2Down = -v2Up
    let v2Right = Vector2.UnitX
    let v2Left = -v2Right

/// Converts Vector2 types.
type Vector2Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector2>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v2 = source :?> Vector2
            Symbols
                ([Number (string v2.X, ValueNone)
                  Number (string v2.Y, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector2> then source
        else failconv "Invalid Vector2Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector2>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _)], _) -> Vector2 (Single.Parse x, Single.Parse y) :> obj
            | _ -> failconv "Invalid Vector2Converter conversion from source." (Some symbol)
        | :? Vector2 -> source
        | _ -> failconv "Invalid Vector2Converter conversion from source." None

[<AutoOpen>]
module Vector3 =

    type Vector3 with

        member inline this.V2 = Vector2 (this.X, this.Y)
        member inline this.V4 = Vector4 (this.X, this.Y, 0.0f, 0.0f)
        member inline this.V2i = Vector2i (int this.X, int this.Y)
        member inline this.V3i = Vector3i (int this.X, int this.Y, int this.Z)
        member inline this.V4i = Vector4i (int this.X, int this.Y, int this.Z, 0)
        member inline this.Normalized = Vector3.Normalize this
        member inline this.Magnitude = this.Length ()
        member inline this.MagnitudeSquared = this.LengthSquared ()
        member inline this.Distance that = Vector3.Distance (this, that)
        member inline this.DistanceSquared that = Vector3.DistanceSquared (this, that)
        member inline this.Absolute = Vector3 (abs this.X, abs this.Y, abs this.Z)
        member inline this.MapX mapper = Vector3 (mapper this.X, this.Y, this.Z)
        member inline this.MapY mapper = Vector3 (this.X, mapper this.Y, this.Z)
        member inline this.MapZ mapper = Vector3 (this.X, this.Y, mapper this.Z)
        member inline this.WithX x = Vector3 (x, this.Y, this.Z)
        member inline this.WithY y = Vector3 (this.X, y, this.Z)
        member inline this.WithZ z = Vector3 (this.X, this.Y, z)
        member inline this.Dot that = Vector3.Dot (this, that)
        member inline this.Cross that = Vector3.Cross (this, that)
        member inline this.Transform (m : Matrix4x4) = Vector3.Transform (this, m)
        member inline this.Transform (q : Quaternion) = Vector3.Transform (this, q)
        member inline this.YawPitchRoll = Math.YawPitchRoll &this

        /// Compute an up vector that is orthonormal to this.
        member this.OrthonormalUp =
            let up = Vector3.UnitY
            let right = this.Cross up
            let up = if right.MagnitudeSquared < 0.00001f then -Vector3.UnitZ else up
            let right = (this.Cross up).Normalized
            right.Cross this

        /// Pick an arbitrary up vector that is not collinear with this.
        member this.ArbitraryUp =
            let up = Vector3.UnitY
            if abs (this.Dot up) > 0.999f then -Vector3.UnitZ else up

        /// Compute angle between vectors.
        member this.AngleBetween (that : Vector3) =
            let a = this.Normalized
            let b = that.Normalized
            let c = a.Dot b
            c |> min 1.0f |> max 0.0f |> acos

        /// Compute the wedge product of two vectors.
        member this.Wedge (that : Vector3) =
            let e12 = this.X * that.Y - this.Y * that.X
            let e13 = this.X * that.Z - this.Z * that.X
            let e23 = this.Y * that.Z - this.Z * that.Y
            Vector3 (e12, e13, e23)

        /// Convert vector components from degrees to radians.
        member this.ToDegrees () =
            Vector3
                (this.X.ToDegrees (),
                 this.Y.ToDegrees (),
                 this.Z.ToDegrees ())

        /// Convert vector components from radians to degrees.
        member this.ToRadians () =
            Vector3
                (this.X.ToRadians (),
                 this.Y.ToRadians (),
                 this.Z.ToRadians ())

        /// Compute power of vector components.
        static member Pow (a : Vector3, b : Vector3) =
            Vector3
                (single (Math.Pow (double a.X, double b.X)),
                 single (Math.Pow (double a.Y, double b.Y)),
                 single (Math.Pow (double a.Z, double b.Z)))

        /// Compute modulo of vector components.
        static member Modulo (a : Vector3, b : Vector3) =
            Vector3
                (a.X % b.X,
                 a.Y % b.Y,
                 a.Z % b.Z)

        /// Project a vector onto a plane.
        static member Project (v : Vector3, p : Plane3) =
            let mutable dc = Unchecked.defaultof<_>
            p.DotCoordinate (&v, &dc)
            v - dc * p.Normal

        /// Reflect a vector on a plane.
        static member Reflect (v : Vector3, p : Plane3) =
            let mutable dc = Unchecked.defaultof<_>
            p.DotCoordinate (&v, &dc)
            v - 2.0f * dc * p.Normal

        /// Compute distance of a vector from the nearest point on a plane.
        static member Distance (v : Vector3, p : Plane3) =
            let mutable dc = Unchecked.defaultof<_>
            p.DotCoordinate (&v, &dc)
            let distance = dc + p.D
            abs (distance / p.Normal.Magnitude)

        /// Compute offset from a vector to the nearest point on a plane.
        static member ToPlane (v : Vector3, p : Plane3) =
            let mutable dc = Unchecked.defaultof<_>
            p.DotCoordinate (&v, &dc)
            let distance = dc + p.D
            -distance * p.Normal

        /// Compute offset to a vector from the nearest point on a plane.
        static member inline FromPlane (v : Vector3, p : Plane3) =
            -Vector3.ToPlane (v, p)

        /// Compute the wedge product of two vectors.
        static member inline Wedge (left : Vector3, right : Vector3) =
            left.Wedge right

    let inline v3 x y z = Vector3 (x, y, z)
    let v3EqApprox (v : Vector3) (v2 : Vector3) epsilon =
        Math.ApproximatelyEqual (v.X, v2.X, epsilon) &&
        Math.ApproximatelyEqual (v.Y, v2.Y, epsilon) &&
        Math.ApproximatelyEqual (v.Z, v2.Z, epsilon)
    let inline v3NeqApprox v v2 epsilon = not (v3EqApprox v v2 epsilon)
    let inline v3Dup (a : single) = v3 a a a
    let v3UncenteredOffset = v3Dup 0.5f
    let v3One = Vector3.One
    let v3Zero = Vector3.Zero
    let v3UnitX = Vector3.UnitX
    let v3UnitY = Vector3.UnitY
    let v3UnitZ = Vector3.UnitZ
    let v3Up = Vector3.UnitY
    let v3Down = -v3Up
    let v3Right = Vector3.UnitX
    let v3Left = -v3Right
    let v3Forward = -Vector3.UnitZ
    let v3Back = -v3Forward

/// Converts Vector3 types.
type Vector3Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector3>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v3 = source :?> Vector3
            Symbols
                ([Number (string v3.X, ValueNone)
                  Number (string v3.Y, ValueNone)
                  Number (string v3.Z, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector3> then source
        else failconv "Invalid Vector3Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector3>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _); Number (z, _)], _) ->
                Vector3 (Single.Parse x, Single.Parse y, Single.Parse z) :> obj
            | _ -> failconv "Invalid Vector3Converter conversion from source." (Some symbol)
        | :? Vector3 -> source
        | _ -> failconv "Invalid Vector3Converter conversion from source." None

[<AutoOpen>]
module Vector4 =

    type Vector4 with

        member inline this.V2 = Vector2 (this.X, this.Y)
        member inline this.V3 = Vector3 (this.X, this.Y, this.Z)
        member inline this.V2i = Vector2i (int this.X, int this.Y)
        member inline this.V3i = Vector3i (int this.X, int this.Y, int this.Z)
        member inline this.V4i = Vector4i (int this.X, int this.Y, int this.Z, int this.W)
        member inline this.Magnitude = this.Length ()
        member inline this.MagnitudeSquared = this.LengthSquared ()
        member inline this.Distance that = Vector4.Distance (this, that)
        member inline this.DistanceSquared that = Vector4.DistanceSquared (this, that)
        member inline this.Absolute = Vector4 (abs this.X, abs this.Y, abs this.Z, abs this.W)
        member inline this.MapX mapper = Vector4 (mapper this.X, this.Y, this.Z, this.W)
        member inline this.MapY mapper = Vector4 (this.X, mapper this.Y, this.Z, this.W)
        member inline this.MapZ mapper = Vector4 (this.X, this.Y, mapper this.Z, this.W)
        member inline this.MapW mapper = Vector4 (this.X, this.Y, this.Z, mapper this.W)
        member inline this.WithX x = Vector4 (x, this.Y, this.Z, this.W)
        member inline this.WithY y = Vector4 (this.X, y, this.Z, this.W)
        member inline this.WithZ z = Vector4 (this.X, this.Y, z, this.W)
        member inline this.WithW w = Vector4 (this.X, this.Y, this.Z, w)
        member inline this.Dot that = Vector4.Dot (this, that)
        member inline this.Transform (m : Matrix4x4) = Vector4.Transform (this, m)
        member inline this.Transform (q : Quaternion) = Vector4.Transform (this, q)

        static member Pow (a : Vector4, b : Vector4) =
            Vector4
                (single (Math.Pow (double a.X, double b.X)),
                 single (Math.Pow (double a.Y, double b.Y)),
                 single (Math.Pow (double a.Z, double b.Z)),
                 single (Math.Pow (double a.W, double b.W)))

        static member Modulo (a : Vector4, b : Vector4) =
            Vector4
                (a.X % b.X,
                 a.Y % b.Y,
                 a.Z % b.Z,
                 a.W % b.W)

    let inline v4 x y z w = Vector4 (x, y, z, w)
    let v4EqApprox (v : Vector4) (v2 : Vector4) epsilon =
        Math.ApproximatelyEqual (v.X, v2.X, epsilon) &&
        Math.ApproximatelyEqual (v.Y, v2.Y, epsilon) &&
        Math.ApproximatelyEqual (v.Z, v2.Z, epsilon) &&
        Math.ApproximatelyEqual (v.W, v2.W, epsilon)
    let inline v3NeqApprox v v2 epsilon = not (v3EqApprox v v2 epsilon)
    let inline v4Dup (a : single) = v4 a a a a
    let v4One = Vector4.One
    let v4Zero = Vector4.Zero
    let v4UnitX = Vector4.UnitX
    let v4UnitY = Vector4.UnitY
    let v4UnitZ = Vector4.UnitZ
    let v4UnitW = Vector4.UnitW

/// Converts Vector4 types.
type Vector4Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector4>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v4 = source :?> Vector4
            Symbols
                ([Number (string v4.X, ValueNone)
                  Number (string v4.Y, ValueNone)
                  Number (string v4.Z, ValueNone)
                  Number (string v4.W, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector4> then source
        else failconv "Invalid Vector4Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector4>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _); Number (z, _); Number (w, _)], _) ->
                Vector4 (Single.Parse x, Single.Parse y, Single.Parse z, Single.Parse w) :> obj
            | _ -> failconv "Invalid Vector4Converter conversion from source." (Some symbol)
        | :? Vector4 -> source
        | _ -> failconv "Invalid Vector4Converter conversion from source." None

[<AutoOpen>]
module Vector2i =

    type Vector2i with

        member inline this.V2 = Vector2 (single this.X, single this.Y)
        member inline this.V3 = Vector3 (single this.X, single this.Y, 0.0f)
        member inline this.V4 = Vector4 (single this.X, single this.Y, 0.0f, 0.0f)
        member inline this.V3i = Vector3i (this.X, this.Y, 0)
        member inline this.V4i = Vector4i (this.X, this.Y, 0, 0)
        member inline this.MapX mapper = Vector2i (mapper this.X, this.Y)
        member inline this.MapY mapper = Vector2i (this.X, mapper this.Y)
        member inline this.WithX x = Vector2i (x, this.Y)
        member inline this.WithY y = Vector2i (this.X, y)

        /// Compute the wedge product of two vectors.
        member this.Wedge (that : Vector2i) =
            this.X * that.Y - this.Y * that.X

        /// Compute power of vector components.
        static member Pow (a : Vector2i, b : Vector2i) =
            Vector2i
                (pown a.X b.X,
                 pown a.Y b.Y)

        /// Compute modulo of vector components.
        static member Modulo (a : Vector2i, b : Vector2i) =
            Vector2i
                (a.X % b.X,
                 a.Y % b.Y)

        /// Compute the wedge product of two vectors.
        static member inline Wedge (left : Vector2i, right : Vector2i) =
            left.Wedge right

    let inline v2i x y = Vector2i (x, y)
    let inline v2iDup (a : int) = v2i a a
    let v2iOne = Vector2i.One
    let v2iZero = Vector2i.Zero
    let v2iUnitX = Vector2i.UnitX
    let v2iUnitY = Vector2i.UnitY
    let v2iUp = Vector2i.Up
    let v2iRight = Vector2i.Right
    let v2iDown = Vector2i.Down
    let v2iLeft = Vector2i.Left

/// Converts Vector2i types.
type Vector2iConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector2i>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v2i = source :?> Vector2i
            Symbols ([Number (string v2i.X, ValueNone); Number (string v2i.Y, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector2i> then source
        else failconv "Invalid Vector2iConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector2i>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _)], _) -> Vector2i (Int32.Parse x, Int32.Parse y) :> obj
            | _ -> failconv "Invalid Vector2iConverter conversion from source." (Some symbol)
        | :? Vector2i -> source
        | _ -> failconv "Invalid Vector2iConverter conversion from source." None

[<AutoOpen>]
module Vector3i =

    type Vector3i with

        member inline this.V2 = Vector2 (single this.X, single this.Y)
        member inline this.V3 = Vector3 (single this.X, single this.Y, single this.Z)
        member inline this.V4 = Vector4 (single this.X, single this.Y, single this.Z, 0.0f)
        member inline this.V2i = Vector2i (this.X, this.Y)
        member inline this.V4i = Vector4i (this.X, this.Y, 0, 0)
        member inline this.MapX mapper = Vector3i (mapper this.X, this.Y, this.Z)
        member inline this.MapY mapper = Vector3i (this.X, mapper this.Y, this.Z)
        member inline this.MapZ mapper = Vector3i (this.X, this.Y, mapper this.Z)
        member inline this.WithX x = Vector3i (x, this.Y, this.Z)
        member inline this.WithY y = Vector3i (this.X, y, this.Z)
        member inline this.WithZ z = Vector3i (this.X, this.Y, z)

        /// Compute the wedge product of two vectors.
        member this.Wedge (that : Vector3i) =
            let e12 = this.X * that.Y - this.Y * that.X
            let e13 = this.X * that.Z - this.Z * that.X
            let e23 = this.Y * that.Z - this.Z * that.Y
            Vector3i (e12, e13, e23)

        /// Compute power of vector components.
        static member Pow (a : Vector3i, b : Vector3i) =
            Vector3i
                (pown a.X b.X,
                 pown a.Y b.Y,
                 pown a.Z b.Z)

        /// Compute modulo of vector components.
        static member Modulo (a : Vector3i, b : Vector3i) =
            Vector3i
                (a.X % b.X,
                 a.Y % b.Y,
                 a.Z % b.Z)

        /// Compute the wedge product of two vectors.
        static member inline Wedge (left : Vector3i, right : Vector3i) =
            left.Wedge right

    let inline v3i x y z = Vector3i (x, y, z)
    let inline v3iDup (a : int) = v3i a a a
    let v3iOne = Vector3i.One
    let v3iZero = Vector3i.Zero
    let v3iUnitX = Vector3i.UnitX
    let v3iUnitY = Vector3i.UnitY
    let v3iUnitZ = Vector3i.UnitZ
    let v3iUp = Vector3i.UnitY
    let v3iDown = -v3iUp
    let v3iRight = Vector3i.UnitX
    let v3iLeft = -v3iRight
    let v3iForward = -Vector3i.UnitZ
    let v3iBack = -v3iForward

/// Converts Vector3i types.
type Vector3iConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector3i>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v3i = source :?> Vector3i
            Symbols
                ([Number (string v3i.X, ValueNone)
                  Number (string v3i.Y, ValueNone)
                  Number (string v3i.Z, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector3i> then source
        else failconv "Invalid Vector3iConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector3i>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _); Number (z, _)], _) ->
                Vector3i (Int32.Parse x, Int32.Parse y, Int32.Parse z) :> obj
            | _ -> failconv "Invalid Vector3iConverter conversion from source." (Some symbol)
        | :? Vector3i -> source
        | _ -> failconv "Invalid Vector3iConverter conversion from source." None

[<AutoOpen>]
module Vector4i =

    type Vector4i with
    
        member inline this.V2 = Vector2 (single this.X, single this.Y)
        member inline this.V3 = Vector3 (single this.X, single this.Y, single this.Z)
        member inline this.V4 = Vector4 (single this.X, single this.Y, single this.Z, single this.W)
        member inline this.V2i = Vector2i (this.X, this.Y)
        member inline this.V3i = Vector3i (this.X, this.Y, this.Z)
        member inline this.MapX mapper = Vector4i (mapper this.X, this.Y, this.Z, this.W)
        member inline this.MapY mapper = Vector4i (this.X, mapper this.Y, this.Z, this.W)
        member inline this.MapZ mapper = Vector4i (this.X, this.Y, mapper this.Z, this.W)
        member inline this.MapW mapper = Vector4i (this.X, this.Y, this.Z, mapper this.W)
        member inline this.WithX x = Vector4i (x, this.Y, this.Z, this.W)
        member inline this.WithY y = Vector4i (this.X, y, this.Z, this.W)
        member inline this.WithZ z = Vector4i (this.X, this.Y, z, this.W)
        member inline this.WithW w = Vector4i (this.X, this.Y, this.Z, w)

        static member Pow (a : Vector4i, b : Vector4i) =
            Vector4i
                (pown a.X b.X,
                 pown a.Y b.Y,
                 pown a.Z b.Z,
                 pown a.W b.W)

        static member Modulo (a : Vector4i, b : Vector4i) =
            Vector4i
                (a.X % b.X,
                 a.Y % b.Y,
                 a.Z % b.Z,
                 a.W % b.W)

    let inline v4i x y z w = Vector4i (x, y, z, w)
    let inline v4iDup (a : int) = v4i a a a a
    let v4iOne = Vector4i.One
    let v4iZero = Vector4i.Zero
    let v4iUnitX = Vector4i.UnitX
    let v4iUnitY = Vector4i.UnitY
    let v4iUnitZ = Vector4i.UnitZ
    let v4iUnitW = Vector4i.UnitW

/// Converts Vector4i types.
type Vector4iConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Vector4i>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v4i = source :?> Vector4i
            Symbols
                ([Number (string v4i.X, ValueNone)
                  Number (string v4i.Y, ValueNone)
                  Number (string v4i.Z, ValueNone)
                  Number (string v4i.W, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Vector4i> then source
        else failconv "Invalid Vector4iConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Vector4i>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _); Number (z, _); Number (w, _)], _) ->
                Vector4i (Int32.Parse x, Int32.Parse y, Int32.Parse z, Int32.Parse w) :> obj
            | _ -> failconv "Invalid Vector4iConverter conversion from source." (Some symbol)
        | :? Vector4i -> source
        | _ -> failconv "Invalid Vector4iConverter conversion from source." None

[<AutoOpen>]
module Quaternion =

    type Quaternion with

        /// Read the 2d rotation from the yaw angle around the Z axis.
        member this.Angle2d =
            let sinYCosP = 2.0f * (this.W * this.Z + this.X * this.Y)
            let cosYCosP = 1.0f - 2.0f * (this.Y * this.Y + this.Z * this.Z)
            MathF.Atan2 (sinYCosP, cosYCosP)

        /// The 2d right vector of the quaternion.
        member inline this.Right2d =
            let struct (sin, cos) = MathF.SinCos this.Angle2d
            v2 cos sin

        /// The 2d left vector of the quaternion.
        member inline this.Left2d =
            -this.Right2d

        /// The up vector of the quaternion.
        member inline this.Up2d =
            let struct (sin, cos) = MathF.SinCos this.Angle2d
            v2 -sin cos

        /// The down vector of the quaternion.
        member inline this.Down2d =
            -this.Up2d

        /// The 2d right and up vectors.
        member inline this.RightUp2d =
            (this.Right2d, this.Up2d)

        /// The right vector of the quaternion.
        member inline this.Right =
            v3Right.Transform this

        /// The left vector of the quaternion.
        member inline this.Left =
            v3Left.Transform this

        /// The up vector of the quaternion.
        member inline this.Up =
            v3Up.Transform this

        /// The down vector of the quaternion.
        member inline this.Down =
            v3Down.Transform this

        /// The back vector of the quaternion.
        member inline this.Back =
            v3Back.Transform this

        /// The forward vector of the quaternion.
        member inline this.Forward =
            v3Forward.Transform this

        /// The right, up, and forward vectors.
        member inline this.RightUpForward =
            (this.Right, this.Up, this.Forward)

        /// Decompose the quaternion into angles about [x, y, z] as built by Vector3.YawPitchRoll.
        member this.YawPitchRoll =
            Math.YawPitchRoll &this

        /// Derive an axis angle from the quaternion.
        member this.AxisAngle =
            let w = this.W
            let angle = 2.0f * acos w
            let magnitude = sqrt (1.0f - w * w)
            let axis =
                if magnitude >= 0.0001f
                then v3 (this.X / magnitude) (this.Y / magnitude) (this.Z / magnitude)
                else v3Up // any unit vector can be chosen
            (axis, angle)

        /// Normalize the quaternion.
        member this.Normalized =
            Quaternion.Normalize this

        /// The inverted value of a quaternion.
        member inline this.Inverted =
            Quaternion.Inverse this

        /// Create from the 2d rotation, IE, the yaw angle around the Z axis.
        static member CreateFromAngle2d (angle : single) =
            let struct (sin, cos) = MathF.SinCos (angle * 0.5f)
            Quaternion (0.0f, 0.0f, sin, cos)

        /// Create a look-at rotation for 2d.
        static member CreateLookAt2d (direction : Vector2) =
            Quaternion.CreateFromAngle2d (MathF.Atan2 (direction.Y, direction.X))

        /// Create a look-at rotation.
        static member CreateLookAt (direction, up) =
            Quaternion.CreateFromRotationMatrix (Matrix4x4.CreateLookAt (v3Zero, direction, up))

    let quatIdentity = Quaternion.Identity
    let inline quat x y z w = Quaternion (x, y, z, w)
    let quatEqApprox (v : Quaternion) (v2 : Quaternion) epsilon =
        Math.ApproximatelyEqual (v.X, v2.X, epsilon) &&
        Math.ApproximatelyEqual (v.Y, v2.Y, epsilon) &&
        Math.ApproximatelyEqual (v.Z, v2.Z, epsilon) &&
        Math.ApproximatelyEqual (v.W, v2.W, epsilon)
    let inline quatNeqApprox v v2 epsilon = not (quatEqApprox v v2 epsilon)

/// Converts Quaternion types.
type QuaternionConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Quaternion>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let quat = source :?> Quaternion
            Symbols
                ([Number (string quat.X, ValueNone)
                  Number (string quat.Y, ValueNone)
                  Number (string quat.Z, ValueNone)
                  Number (string quat.W, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Quaternion> then source
        else failconv "Invalid QuaternionConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Quaternion>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([Number (x, _); Number (y, _); Number (z, _); Number (w, _)], _) ->
                Quaternion (Single.Parse x, Single.Parse y, Single.Parse z, Single.Parse w) :> obj
            | _ -> failconv "Invalid QuaternionConverter conversion from source." (Some symbol)
        | :? Quaternion -> source
        | _ -> failconv "Invalid QuaternionConverter conversion from source." None

[<AutoOpen>]
module Box2 =

    type Box2 with

        member this.Max = this.Min + this.Size
        member this.Extent = this.Size * 0.5f
        member this.Width = this.Size.X
        member this.Height = this.Size.Y
        member this.Center = this.Min + this.Extent
        member this.Top = v2 (this.Min.X + this.Size.X * 0.5f) (this.Min.Y + this.Size.Y)
        member this.Bottom = v2 (this.Min.X + this.Size.X * 0.5f) this.Min.Y
        member this.Right = v2 (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y * 0.5f)
        member this.Left = v2 this.Min.X (this.Min.Y + this.Size.Y * 0.5f)
        member this.TopLeft = v2 this.Min.X (this.Min.Y + this.Size.Y)
        member this.TopRight = v2 (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y)
        member this.BottomLeft = this.Min
        member this.BottomRight = v2 (this.Min.X + this.Size.X) this.Min.Y
        member this.Corners = [|this.TopLeft; this.TopRight; this.BottomLeft; this.BottomRight|] // TODO: move this into C# like Box3.
        member this.IsEmpty = this.Equals Box2.Zero
        member this.Absolute = Box2 (Vector2.Min (this.Min, this.Max), this.Size.Absolute)
        member this.Translate translation = Box2 (this.Min + translation, this.Size)
        member this.WithMin min = Box2 (min, this.Size)
        member this.WithCenter center = this.Translate (center - this.Center)
        member this.WithBottom bottom = this.Translate (bottom - this.Bottom)
        member this.WithBottomLeft bottomLeft = this.Translate (bottomLeft - this.BottomLeft)
        member this.WithSize size = Box2 (this.Min, size)
        member this.Box3 = Box3 (v3 this.Min.X this.Min.Y 0.0f, v3 this.Size.X this.Size.Y 0.0f)

    let box2Zero = Box2.Zero
    let inline box2 min size = Box2 (min, size)

    let box2Slice sliceIndex (sliceMargin : Vector2) (perimeter : Box2) =
        match sliceIndex with
        | 0 -> // center slice
            box2
                (v2 (perimeter.Left.X + sliceMargin.X) (perimeter.Bottom.Y + sliceMargin.Y))
                (v2 (perimeter.Width - sliceMargin.X - sliceMargin.X) (perimeter.Height - sliceMargin.Y - sliceMargin.Y))
        | 1 -> // top slice
            box2
                (v2 (perimeter.Left.X + sliceMargin.X) (perimeter.Top.Y - sliceMargin.Y))
                (v2 (perimeter.Width - sliceMargin.X - sliceMargin.X) sliceMargin.Y)
        | 2 -> // top right slice
            box2
                (v2 (perimeter.Right.X - sliceMargin.X) (perimeter.Top.Y - sliceMargin.Y))
                (v2 sliceMargin.X sliceMargin.Y)
        | 3 -> // right slice
            box2
                (v2 (perimeter.Right.X - sliceMargin.X) (perimeter.Bottom.Y + sliceMargin.Y))
                (v2 sliceMargin.X (perimeter.Height - sliceMargin.Y - sliceMargin.Y))
        | 4 -> // bottom right slice
            box2
                (v2 (perimeter.Right.X - sliceMargin.X) perimeter.Bottom.Y)
                (v2 sliceMargin.X sliceMargin.Y)
        | 5 -> // bottom slice
            box2
                (v2 (perimeter.Left.X + sliceMargin.X) perimeter.Bottom.Y)
                (v2 (perimeter.Width - sliceMargin.X - sliceMargin.X) sliceMargin.Y)
        | 6 -> // bottom left slice
            box2
                (v2 perimeter.Left.X perimeter.Bottom.Y)
                (v2 sliceMargin.X sliceMargin.Y)
        | 7 -> // left slice
            box2
                (v2 perimeter.Left.X (perimeter.Bottom.Y + sliceMargin.Y))
                (v2 sliceMargin.X (perimeter.Height - sliceMargin.Y - sliceMargin.Y))
        | 8 -> // top left slice
            box2
                (v2 perimeter.Left.X (perimeter.Top.Y - sliceMargin.Y))
                (v2 sliceMargin.X sliceMargin.Y)
        | _ -> failwithumf ()

    let box2SliceInverted sliceIndex sliceMargins perimeter =
        let slice = box2Slice sliceIndex sliceMargins perimeter
        box2
            (v2 slice.Min.X (perimeter.Top.Y - (slice.Min.Y - perimeter.Bottom.Y) - slice.Size.Y))
            (v2 slice.Size.X slice.Size.Y)

/// Converts Box2 types.
type Box2Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Box2>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let box2 = source :?> Box2
            Symbols
                ([Symbols ([Number (string box2.Min.X, ValueNone); Number (string box2.Min.Y, ValueNone)], ValueNone)
                  Symbols ([Number (string box2.Size.X, ValueNone); Number (string box2.Size.Y, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Box2> then source
        else failconv "Invalid Box2Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Box2>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (px, _); Number (py, _)], _), Symbols ([Number (sx, _); Number (sy, _)], _)) ->
                    Box2 (Single.Parse px, Single.Parse py, Single.Parse sx, Single.Parse sy) :> obj
                | _ -> failconv "Invalid Box2Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Box2Converter conversion from source." (Some symbol)
        | :? Box2 -> source
        | _ -> failconv "Invalid Box2Converter conversion from source." None

[<AutoOpen>]
module Box3 =

    type Box3 with

        member this.Max = this.Min + this.Size
        member this.Extent = this.Size * 0.5f
        member this.Width = this.Size.X
        member this.Height = this.Size.Y
        member this.Depth = this.Size.Z
        member this.Center = this.Min + this.Extent
        member this.Top = v3 (this.Min.X + this.Size.X * 0.5f) (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z * 0.5f)
        member this.Bottom = v3 (this.Min.X + this.Size.X * 0.5f) this.Min.Y (this.Min.Z + this.Size.Z * 0.5f)
        member this.Right = v3 (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y * 0.5f) (this.Min.Z + this.Size.Z * 0.5f)
        member this.Left = v3 this.Min.X (this.Min.Y + this.Size.Y * 0.5f) (this.Min.Z + this.Size.Z * 0.5f)
        member this.TopLeft = v3 this.Min.X (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z * 0.5f)
        member this.TopRight = v3 (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z * 0.5f)
        member this.BottomLeft = v3 this.Min.X this.Min.Y (this.Min.Z + this.Size.Z * 0.5f)
        member this.BottomRight = v3 (this.Min.X + this.Size.X) this.Min.Y (this.Min.Z + this.Size.Z * 0.5f)
        member this.IsEmpty = this.Equals Box3.Zero
        member this.Absolute = Box3 (Vector3.Min (this.Min, this.Max), this.Size.Absolute)
        member this.WithMin min = Box3 (min, this.Size)
        member this.WithCenter center = this.Translate (center - this.Center)
        member this.WithBottom bottom = this.Translate (bottom - this.Bottom)
        member this.WithBottomLeft bottomLeft = this.Translate (bottomLeft - this.BottomLeft)
        member this.WithSize size = Box3 (this.Min, size)
        member this.Box2 = Box2 (v2 this.Min.X this.Min.Y, v2 this.Size.X this.Size.Y)

        member this.Translate translation =
            Box3 (this.Min + translation, this.Size)

        /// The squared distance from the given point to the nearest point of the box, zero when it's inside the box.
        member this.DistanceSquared (point : Vector3) =
            let nearest = Vector3.Clamp (point, this.Min, this.Max)
            (point - nearest).MagnitudeSquared

        member this.Transform (transformation : Matrix4x4) =
            if not transformation.IsIdentity then
                let min = this.Min
                let max = this.Min + this.Size
                let corners = NativePtr.stackalloc<Vector3> 8 // OPTIMIZATION: computing corners on the stack.
                NativePtr.set corners 0 (Vector3 (min.X, min.Y, min.Z))
                NativePtr.set corners 1 (Vector3 (min.X, min.Y, max.Z))
                NativePtr.set corners 2 (Vector3 (max.X, min.Y, max.Z))
                NativePtr.set corners 3 (Vector3 (max.X, min.Y, min.Z))
                NativePtr.set corners 4 (Vector3 (max.X, max.Y, max.Z))
                NativePtr.set corners 5 (Vector3 (min.X, max.Y, max.Z))
                NativePtr.set corners 6 (Vector3 (min.X, max.Y, min.Z))
                NativePtr.set corners 7 (Vector3 (max.X, max.Y, min.Z))
                let mutable minX = Single.MaxValue
                let mutable minY = Single.MaxValue
                let mutable minZ = Single.MaxValue
                let mutable maxX = Single.MinValue
                let mutable maxY = Single.MinValue
                let mutable maxZ = Single.MinValue
                for i in 0 .. 8 - 1 do
                    let mutable corner = NativePtr.get corners i
                    corner <- corner.Transform transformation
                    minX <- Operators.min minX corner.X
                    minY <- Operators.min minY corner.Y
                    minZ <- Operators.min minZ corner.Z
                    maxX <- Operators.max maxX corner.X
                    maxY <- Operators.max maxY corner.Y
                    maxZ <- Operators.max maxZ corner.Z
                Box3 (minX, minY, minZ, maxX- minX, maxY - minY, maxZ - minZ)
            else this

    let box3Zero = Box3.Zero
    let inline box3 min size = Box3 (min, size)
    let box3Slice sliceIndex sliceMargins (perimeter : Box3) = (box2Slice sliceIndex sliceMargins perimeter.Box2).Box3
    let box3SliceInverted sliceIndex sliceMargins (perimeter : Box3) = (box2SliceInverted sliceIndex sliceMargins perimeter.Box2).Box3

/// Converts Box3 types.
type Box3Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Box3>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let box3 = source :?> Box3
            Symbols
                ([Symbols ([Number (string box3.Min.X, ValueNone); Number (string box3.Min.Y, ValueNone); Number (string box3.Min.Z, ValueNone)], ValueNone)
                  Symbols ([Number (string box3.Size.X, ValueNone); Number (string box3.Size.Y, ValueNone); Number (string box3.Size.Z, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Box3> then source
        else failconv "Invalid Box3Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Box3>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (px, _); Number (py, _); Number (pz, _)], _), Symbols ([Number (sx, _); Number (sy, _); Number (sz, _)], _)) ->
                    Box3 (Single.Parse px, Single.Parse py, Single.Parse pz, Single.Parse sx, Single.Parse sy, Single.Parse sz) :> obj
                | _ -> failconv "Invalid Box3Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Box3Converter conversion from source." (Some symbol)
        | :? Box2 -> source
        | _ -> failconv "Invalid Box3Converter conversion from source." None

[<AutoOpen>]
module Box2i =

    type Box2i with

        member this.Max = this.Min + this.Size
        member this.Extent = this.Size / 2
        member this.Width = this.Size.X
        member this.Height = this.Size.Y
        member this.Center = this.Min + this.Extent
        member this.Top = v2i (this.Min.X + this.Size.X / 2) (this.Min.Y + this.Size.Y)
        member this.Bottom = v2i (this.Min.X + this.Size.X / 2) this.Min.Y
        member this.Right = v2i (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y / 2)
        member this.Left = v2i this.Min.X (this.Min.Y + this.Size.Y / 2)
        member this.TopLeft = v2i this.Min.X (this.Min.Y + this.Size.Y)
        member this.TopRight = v2i (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y)
        member this.BottomLeft = this.Min
        member this.BottomRight = v2i (this.Min.X + this.Size.X) this.Min.Y
        member this.IsEmpty = this.Equals Box2i.Zero
        member this.Translate translation = Box2i (this.Min + translation, this.Size)
        member this.WithMin min = Box2i (min, this.Size)
        member this.WithCenter center = this.Translate (center - this.Center)
        member this.WithBottom bottom = this.Translate (bottom - this.Bottom)
        member this.WithBottomLeft bottomLeft = this.Translate (bottomLeft - this.BottomLeft)
        member this.WithSize size = Box2i (this.Min, size)

    let box2iZero = Box2i.Zero
    let inline box2i min size = Box2i (min, size)

/// Converts Box2i types.
type Box2iConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Box2i>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let box2i = source :?> Box2i
            Symbols
                ([Symbols ([Number (string box2i.Min.X, ValueNone); Number (string box2i.Min.Y, ValueNone)], ValueNone)
                  Symbols ([Number (string box2i.Size.X, ValueNone); Number (string box2i.Size.Y, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Box2i> then source
        else failconv "Invalid Box2iConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Box2i>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (px, _); Number (py, _)], _), Symbols ([Number (sx, _); Number (sy, _)], _)) ->
                    Box2i (Int32.Parse px, Int32.Parse py, Int32.Parse sx, Int32.Parse sy) :> obj
                | _ -> failconv "Invalid Box2iConverter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Box2iConverter conversion from source." (Some symbol)
        | :? Box2 -> source
        | _ -> failconv "Invalid Box2iConverter conversion from source." None

[<AutoOpen>]
module Box3i =

    type Box3i with

        member this.Max = this.Min + this.Size
        member this.Extent = this.Size / 2
        member this.Width = this.Size.X
        member this.Height = this.Size.Y
        member this.Depth = this.Size.Z
        member this.Center = this.Min + this.Extent
        member this.Top = v3i (this.Min.X + this.Size.X / 2) (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z / 2)
        member this.Bottom = v3i (this.Min.X + this.Size.X / 2) this.Min.Y (this.Min.Z + this.Size.Z / 2)
        member this.Right = v3i (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y / 2) (this.Min.Z + this.Size.Z / 2)
        member this.Left = v3i this.Min.X (this.Min.Y + this.Size.Y / 2) (this.Min.Z + this.Size.Z / 2)
        member this.TopLeft = v3i this.Min.X (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z / 2)
        member this.TopRight = v3i (this.Min.X + this.Size.X) (this.Min.Y + this.Size.Y) (this.Min.Z + this.Size.Z / 2)
        member this.BottomLeft = v3i this.Min.X this.Min.Y (this.Min.Z + this.Size.Z / 2)
        member this.BottomRight = v3i (this.Min.X + this.Size.X) this.Min.Y (this.Min.Z + this.Size.Z / 2)
        member this.IsEmpty = this.Equals Box3i.Zero
        member this.Translate translation = Box3i (this.Min + translation, this.Size)
        member this.WithMin min = Box3i (min, this.Size)
        member this.WithCenter center = this.Translate (center - this.Center)
        member this.WithBottom bottom = this.Translate (bottom - this.Bottom)
        member this.WithBottomLeft bottomLeft = this.Translate (bottomLeft - this.BottomLeft)
        member this.WithSize size = Box3i (this.Min, size)

    let box3iZero = Box3i.Zero
    let inline box3i min size = Box3i (min, size)

/// Converts Box3i types.
type Box3iConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Box3i>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let box3i = source :?> Box3i
            Symbols
                ([Symbols ([Number (string box3i.Min.X, ValueNone); Number (string box3i.Min.Y, ValueNone); Number (string box3i.Min.Z, ValueNone)], ValueNone)
                  Symbols ([Number (string box3i.Size.X, ValueNone); Number (string box3i.Size.Y, ValueNone); Number (string box3i.Size.Z, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Box3i> then source
        else failconv "Invalid Box3iConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Box3i>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (px, _); Number (py, _); Number (pz, _)], _), Symbols ([Number (sx, _); Number (sy, _); Number (sz, _)], _)) ->
                    Box3i (Int32.Parse px, Int32.Parse py, Int32.Parse pz, Int32.Parse sx, Int32.Parse sy, Int32.Parse sz) :> obj
                | _ -> failconv "Invalid Box3iConverter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Box3iConverter conversion from source." (Some symbol)
        | :? Box3 -> source
        | _ -> failconv "Invalid Box3iConverter conversion from source." None

/// Converts Matrix3x2 types.
type Matrix3x2Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Matrix3x2>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v3x2 = source :?> Matrix3x2
            Symbols
                ([Number (string v3x2.M11, ValueNone); Number (string v3x2.M12, ValueNone)
                  Number (string v3x2.M21, ValueNone); Number (string v3x2.M22, ValueNone)
                  Number (string v3x2.M31, ValueNone); Number (string v3x2.M32, ValueNone)],
                 ValueNone) :> obj
        elif destType = typeof<Matrix3x2> then source
        else failconv "Invalid Matrix3x2Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Matrix3x2>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols
                ([Number (m11, _); Number (m12, _)
                  Number (m21, _); Number (m22, _)
                  Number (m31, _); Number (m32, _)],
                 _) ->
                Matrix3x2
                    (Single.Parse m11, Single.Parse m12,
                     Single.Parse m21, Single.Parse m22,
                     Single.Parse m31, Single.Parse m32) :> obj
            | _ -> failconv "Invalid Matrix3x2Converter conversion from source." (Some symbol)
        | :? Matrix3x2 -> source
        | _ -> failconv "Invalid Matrix3x2Converter conversion from source." None

[<AutoOpen>]
module Matrix3x2 =

    type Matrix3x2 with

        member inline this.IsZero =
            this.M11 = 0.0f && this.M12 = 0.0f &&
            this.M21 = 0.0f && this.M22 = 0.0f &&
            this.M31 = 0.0f && this.M32 = 0.0f

        /// Create a matrix from an array of 16 single values.
        static member CreateFromArray (arr : single array) =
            Matrix3x2
                (arr[00], arr[01],
                 arr[02], arr[03],
                 arr[04], arr[05])

        /// Convert a Matrix3x2 to an array.
        member this.ToArray () =
            let value = Array.zeroCreate 6
            value[00] <- this.M11; value[01] <- this.M12
            value[02] <- this.M21; value[03] <- this.M22
            value[04] <- this.M31; value[05] <- this.M32
            value

        /// Convert a Matrix3x2 to an array.
        member this.ToArray (value : single array, offset) =
            value[offset+00] <- this.M11; value[offset+01] <- this.M12
            value[offset+02] <- this.M21; value[offset+03] <- this.M22
            value[offset+04] <- this.M31; value[offset+05] <- this.M32

    let inline m3x2 (r0 : Vector2) (r1 : Vector2) (r2 : Vector2) =
        Matrix3x2
            (r0.X, r0.Y,
             r1.X, r1.Y,
             r2.X, r2.Y)

    let m3x2Identity = Matrix3x2.Identity
    let m3x2Zero = Unchecked.defaultof<Matrix3x2>

/// Converts Matrix4x4 types.
type Matrix4x4Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Matrix4x4>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let v4 = source :?> Matrix4x4
            Symbols
                ([Number (string v4.M11, ValueNone); Number (string v4.M12, ValueNone); Number (string v4.M13, ValueNone); Number (string v4.M14, ValueNone)
                  Number (string v4.M21, ValueNone); Number (string v4.M22, ValueNone); Number (string v4.M23, ValueNone); Number (string v4.M24, ValueNone)
                  Number (string v4.M31, ValueNone); Number (string v4.M32, ValueNone); Number (string v4.M33, ValueNone); Number (string v4.M34, ValueNone)
                  Number (string v4.M41, ValueNone); Number (string v4.M42, ValueNone); Number (string v4.M43, ValueNone); Number (string v4.M44, ValueNone)],
                 ValueNone) :> obj
        elif destType = typeof<Matrix4x4> then source
        else failconv "Invalid Matrix4x4Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Matrix4x4>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols
                ([Number (m11, _); Number (m12, _); Number (m13, _); Number (m14, _)
                  Number (m21, _); Number (m22, _); Number (m23, _); Number (m24, _)
                  Number (m31, _); Number (m32, _); Number (m33, _); Number (m34, _)
                  Number (m41, _); Number (m42, _); Number (m43, _); Number (m44, _)],
                 _) ->
                Matrix4x4
                    (Single.Parse m11, Single.Parse m12, Single.Parse m13, Single.Parse m14,
                     Single.Parse m21, Single.Parse m22, Single.Parse m23, Single.Parse m24,
                     Single.Parse m31, Single.Parse m32, Single.Parse m33, Single.Parse m34,
                     Single.Parse m41, Single.Parse m42, Single.Parse m43, Single.Parse m44) :> obj
            | _ -> failconv "Invalid Matrix4x4Converter conversion from source." (Some symbol)
        | :? Matrix4x4 -> source
        | _ -> failconv "Invalid Matrix4x4Converter conversion from source." None

[<AutoOpen>]
module Matrix4x4 =

    type Matrix4x4 with

        /// The scale extracted from an affine matrix.
        member inline this.Scale =
            Vector3
                (Vector3(this.M11, this.M12, this.M13).Magnitude,
                 Vector3(this.M21, this.M22, this.M23).Magnitude,
                 Vector3(this.M31, this.M32, this.M33).Magnitude)

        /// The right vector of the matrix.
        member inline this.Right =
            v3 this.M11 this.M21 this.M31

        /// The up vector of the matrix.
        member inline this.Up =
            v3 this.M12 this.M22 this.M32

        /// The forward vector of the matrix.
        member inline this.Forward =
            v3 this.M13 this.M23 this.M33

        /// Right, up, and forward matrix vectors.
        member inline this.RightUpForward =
            (this.Right, this.Up, this.Forward)

        /// The rotation extracted from an affine matrix.
        member inline this.Rotation =
            let mutable (scale, rotation, position) = (v3One, quatIdentity, v3Zero)
            if Matrix4x4.Decompose (this, &scale, &rotation, &position) then rotation
            else quatIdentity

        /// Whether the matrix mirrors what it transforms, thereby reversing the winding of triangles.
        member inline this.Mirrored =
            this.GetDeterminant () < 0.0f

        /// The inverted value of a matrix.
        /// Throws if no determinant.
        member inline this.Inverted =
            let mutable result = Unchecked.defaultof<_>
            if not (Matrix4x4.Invert (this, &result)) then failwith "Failed to invert matrix."
            result

        /// The vulkan-flipped value of a matrix.
        member inline this.Flipped =
            let mutable result = this
            result.M22 <- -result.M22 // vulkan clip space has an inverted Y axis compared to the projection matrix produced by CreatePerspectiveFieldOfView
            result

        /// The vulkan-flipped value of a projection matrix with its depth reversed, mapping its near plane to a depth
        /// of 1 and its far plane to 0 so that a floating-point depth buffer keeps its precision out to the far plane.
        member inline this.FlippedReversed =
            let mutable result = this.Flipped
            result.M13 <- this.M14 - this.M13 // clip z becomes clip w minus clip z
            result.M23 <- this.M24 - this.M23
            result.M33 <- this.M34 - this.M33
            result.M43 <- this.M44 - this.M43
            result

        /// The transposed value of a matrix.
        member inline this.Transposed =
            Matrix4x4.Transpose this

        member inline this.IsZero =
            this.M11 = 0.0f && this.M12 = 0.0f && this.M13 = 0.0f && this.M13 = 0.0f &&
            this.M21 = 0.0f && this.M22 = 0.0f && this.M23 = 0.0f && this.M23 = 0.0f &&
            this.M31 = 0.0f && this.M32 = 0.0f && this.M33 = 0.0f && this.M33 = 0.0f &&
            this.M41 = 0.0f && this.M42 = 0.0f && this.M43 = 0.0f && this.M43 = 0.0f

        /// Create a matrix from an array of 16 single values.
        static member CreateFromArray (arr : single array) =
            Matrix4x4
                (arr[00], arr[01], arr[02], arr[03],
                 arr[04], arr[05], arr[06], arr[07],
                 arr[08], arr[09], arr[10], arr[11],
                 arr[12], arr[13], arr[14], arr[15])

        /// Convert a Matrix4x4 to an array.
        member this.ToArray () =
            let value = Array.zeroCreate 16
            value[00] <- this.M11; value[01] <- this.M12; value[02] <- this.M13; value[03] <- this.M14
            value[04] <- this.M21; value[05] <- this.M22; value[06] <- this.M23; value[07] <- this.M24
            value[08] <- this.M31; value[09] <- this.M32; value[10] <- this.M33; value[11] <- this.M34
            value[12] <- this.M41; value[13] <- this.M42; value[14] <- this.M43; value[15] <- this.M44
            value

        /// Convert a Matrix4x4 to an array.
        member this.ToArray (value : single array, offset) =
            value[offset+00] <- this.M11; value[offset+01] <- this.M12; value[offset+02] <- this.M13; value[offset+03] <- this.M14
            value[offset+04] <- this.M21; value[offset+05] <- this.M22; value[offset+06] <- this.M23; value[offset+07] <- this.M24
            value[offset+08] <- this.M31; value[offset+09] <- this.M32; value[offset+10] <- this.M33; value[offset+11] <- this.M34
            value[offset+12] <- this.M41; value[offset+13] <- this.M42; value[offset+14] <- this.M43; value[offset+15] <- this.M44

    let inline m4 (r0 : Vector4) (r1 : Vector4) (r2 : Vector4) (r3 : Vector4) =
        Matrix4x4
            (r0.X, r0.Y, r0.Z, r0.W,
             r1.X, r1.Y, r1.Z, r1.W,
             r2.X, r2.Y, r2.Z, r2.W,
             r3.X, r3.Y, r3.Z, r3.W)

    let m4Identity = Matrix4x4.Identity
    let m4Zero = Unchecked.defaultof<Matrix4x4>

    /// Create a rotation matrix from three orthogonal vectors.
    let CreateRotation (right : Vector3, up : Vector3, forward : Vector3) =
        Matrix4x4
            (right.X, up.X, forward.X, 0.0f,
             right.Y, up.Y, forward.Y, 0.0f,
             right.Z, up.Z, forward.Z, 0.0f,
             0.0f, 0.0f, 0.0f, 1.0f)

    /// Create an affine matrix from translation, rotation, and scale.
    let CreateAffine (translation, rotation, scale : Vector3) =
        let rotationMatrix = Matrix4x4.CreateFromQuaternion rotation
        let scaleMatrix = Matrix4x4.CreateScale scale
        let mutable affineMatrix = scaleMatrix * rotationMatrix
        affineMatrix.Translation <- translation
        affineMatrix

[<AutoOpen>]
module Color =

    type Color with

        member this.MapR mapper = Color (mapper this.R, this.G, this.B, this.A)
        member this.MapG mapper = Color (this.R, mapper this.G, this.B, this.A)
        member this.MapB mapper = Color (this.R, this.G, mapper this.B, this.A)
        member this.MapA mapper = Color (this.R, this.G, this.B, mapper this.A)
        member this.MapR8 mapper = Color (mapper this.R8, this.G8, this.B8, this.A8)
        member this.MapG8 mapper = Color (this.R8, mapper this.G8, this.B8, this.A8)
        member this.MapB8 mapper = Color (this.R8, this.G8, mapper this.B8, this.A8)
        member this.MapA8 mapper = Color (this.R8, this.G8, this.B8, mapper this.A8)
        member this.ScaleR scalar = Color (this.R * scalar, this.G, this.B, this.A)
        member this.ScaleG scalar = Color (this.R, this.G * scalar, this.B, this.A)
        member this.ScaleB scalar = Color (this.R, this.G, this.B * scalar, this.A)
        member this.ScaleA scalar = Color (this.R, this.G, this.B, this.A * scalar)
        member this.ScaleR8 scalar = Color (byte (single this.R8 * scalar), this.G8, this.B8, this.A8)
        member this.ScaleG8 scalar = Color (this.R8, byte (single this.G8 * scalar), this.B8, this.A8)
        member this.ScaleB8 scalar = Color (this.R8, this.G8, byte (single this.B * scalar), this.A8)
        member this.ScaleA8 scalar = Color (this.R8, this.G8, this.B8, byte (single this.A8 * scalar))
        member this.WithR r = Color (r, this.G, this.B, this.A)
        member this.WithG g = Color (this.R, g, this.B, this.A)
        member this.WithB b = Color (this.R, this.G, b, this.A)
        member this.WithA a = Color (this.R, this.G, this.B, a)
        member this.WithR8 r = Color (r, this.G8, this.B8, this.A8)
        member this.WithG8 g = Color (this.R8, g, this.B8, this.A8)
        member this.WithB8 b = Color (this.R8, this.G8, b, this.A8)
        member this.WithA8 a = Color (this.R8, this.G8, this.B8, a)

        static member Pow (a : Color, b : Color) =
            Color
                (single (Math.Pow (double a.R, double b.R)),
                 single (Math.Pow (double a.G, double b.G)),
                 single (Math.Pow (double a.B, double b.B)),
                 single (Math.Pow (double a.A, double b.A)))

        static member Modulo (a : Color, b : Color) =
            Color
                (a.R % b.R,
                 a.G % b.G,
                 a.B % b.B,
                 a.A % b.A)

    let inline color (r : single) (g : single) (b : single) (a : single) = Color (r, g, b, a)
    let inline colorDup (a : single) = color a a a a
    let inline color8 (r : byte) (g : byte) (b : byte) (a : byte) = Color (r, g, b, a)
    let inline color8Dup (a : byte) = color8 a a a a
    let inline colorPacked (u : uint) = Color u
    let colorZero = Color.Zero
    let colorOne = Color.One

/// Converts Color types.
type ColorConverter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Color>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let color = source :?> Color
            Symbols
                ([Number (string color.R, ValueNone)
                  Number (string color.G, ValueNone)
                  Number (string color.B, ValueNone)
                  Number (string color.A, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Color> then source
        else failconv "Invalid ColorConverter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Color>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Atom (str, _)
            | Text (str, _) -> // NOTE: can also come in as text from a csv file.
                let packed = match UInt32.TryParse (str.Substring 1, NumberStyles.HexNumber, CultureInfo.InvariantCulture) with (true, color) -> uint color | (false, _) -> 0u
                Color packed :> obj
            | Symbols ([Number (r, _); Number (g, _); Number (b, _); Number (a, _)], _) ->
                Color (Single.Parse r, Single.Parse g, Single.Parse b, Single.Parse a) :> obj
            | _ -> failconv "Invalid ColorConverter conversion from source." (Some symbol)
        | :? Color -> source
        | _ -> failconv "Invalid ColorConverter conversion from source." None

/// Converts Segment2 types.
type Segment2Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Segment2>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let segment2 = source :?> Segment2
            Symbols
                ([Symbols ([Number (string segment2.A.X, ValueNone); Number (string segment2.A.Y, ValueNone)], ValueNone)
                  Symbols ([Number (string segment2.B.X, ValueNone); Number (string segment2.B.Y, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Segment2> then source
        else failconv "Invalid Segment2Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Segment2>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (ax, _); Number (ay, _)], _), Symbols ([Number (bx, _); Number (by, _)], _)) ->
                    let a = Vector2 (Single.Parse ax, Single.Parse ay)
                    let b = Vector2 (Single.Parse bx, Single.Parse by)
                    Segment2 (a, b) :> obj
                | _ -> failconv "Invalid Segment2Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Segment2Converter conversion from source." (Some symbol)
        | :? Box2 -> source
        | _ -> failconv "Invalid Segment2Converter conversion from source." None

[<AutoOpen>]
module Segment2 =

    let inline segment2 (a : Vector2) (b : Vector2) = Segment2 (a, b)

    type Segment2 with
        member this.Magnitude = this.Length ()
        member this.MagnitudeSquared = this.LengthSquared ()

/// Converts Segment3 types.
type Segment3Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Segment3>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let segment3 = source :?> Segment3
            Symbols
                ([Symbols ([Number (string segment3.A.X, ValueNone); Number (string segment3.A.Y, ValueNone); Number (string segment3.A.Z, ValueNone)], ValueNone)
                  Symbols ([Number (string segment3.B.X, ValueNone); Number (string segment3.B.Y, ValueNone); Number (string segment3.B.Z, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Segment3> then source
        else failconv "Invalid Segment3Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Segment3>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([minSymbol; sizeSymbol], _) ->
                match (minSymbol, sizeSymbol) with
                | (Symbols ([Number (ax, _); Number (ay, _); Number (az, _)], _), Symbols ([Number (bx, _); Number (by, _); Number (bz, _)], _)) ->
                    let a = Vector3 (Single.Parse ax, Single.Parse ay, Single.Parse az)
                    let b = Vector3 (Single.Parse bx, Single.Parse by, Single.Parse bz)
                    Segment3 (a, b) :> obj
                | _ -> failconv "Invalid Segment3Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Segment3Converter conversion from source." (Some symbol)
        | :? Box2 -> source
        | _ -> failconv "Invalid Segment3Converter conversion from source." None

[<AutoOpen>]
module Segment3 =

    let inline segment3 (a : Vector3) (b : Vector3) = Segment3 (a, b)

    type Segment3 with
        member this.Magnitude = this.Length ()
        member this.MagnitudeSquared = this.LengthSquared ()

/// Converts Ray2 types.
type Ray2Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Ray2>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let ray2 = source :?> Ray2
            Symbols
                ([Symbols ([Number (string ray2.Origin.X, ValueNone); Number (string ray2.Origin.Y, ValueNone)], ValueNone)
                  Symbols ([Number (string ray2.Direction.X, ValueNone); Number (string ray2.Direction.Y, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Ray2> then source
        else failconv "Invalid Ray2Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Ray2>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([originSymbol; directionSymbol], _) ->
                match (originSymbol, directionSymbol) with
                | (Symbols ([Number (originX, _); Number (originY, _)], _), Symbols ([Number (directionX, _); Number (directionY, _)], _)) ->
                    let origin = Vector2 (Single.Parse originX, Single.Parse originY)
                    let direction = Vector2 (Single.Parse directionX, Single.Parse directionY)
                    Ray2 (origin, direction) :> obj
                | _ -> failconv "Invalid Ray2Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Ray2Converter conversion from source." (Some symbol)
        | :? Ray2 -> source
        | _ -> failconv "Invalid Ray2Converter conversion from source." None

[<AutoOpen>]
module Ray2 =

    let inline ray2 (origin : Vector2) (direction : Vector2) = Ray2 (origin, direction)

/// Converts Ray3 types.
type Ray3Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Ray3>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let ray3 = source :?> Ray3
            Symbols
                ([Symbols ([Number (string ray3.Origin.X, ValueNone); Number (string ray3.Origin.Y, ValueNone); Number (string ray3.Origin.Z, ValueNone)], ValueNone)
                  Symbols ([Number (string ray3.Direction.X, ValueNone); Number (string ray3.Direction.Y, ValueNone); Number (string ray3.Direction.Z, ValueNone)], ValueNone)], ValueNone) :> obj
        elif destType = typeof<Ray3> then source
        else failconv "Invalid Ray3Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Ray3>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([originSymbol; directionSymbol], _) ->
                match (originSymbol, directionSymbol) with
                | (Symbols ([Number (originX, _); Number (originY, _); Number (originZ, _)], _), Symbols ([Number (directionX, _); Number (directionY, _); Number (directionZ, _)], _)) ->
                    let origin = Vector3 (Single.Parse originX, Single.Parse originY, Single.Parse originZ)
                    let direction = Vector3 (Single.Parse directionX, Single.Parse directionY, Single.Parse directionZ)
                    Ray3 (origin, direction) :> obj
                | _ -> failconv "Invalid Ray3Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Ray3Converter conversion from source." (Some symbol)
        | :? Ray3 -> source
        | _ -> failconv "Invalid Ray3Converter conversion from source." None

[<AutoOpen>]
module Ray3 =

    let inline ray3 (origin : Vector3) (direction : Vector3) = Ray3 (origin, direction)

// TODO: P1: create symbolic converter for Plane3.
/// Converts Plane3 types.
type Plane3Converter () =
    inherit TypeConverter ()

    override this.CanConvertTo (_, destType) =
        destType = typeof<Symbol> ||
        destType = typeof<Plane3>

    override this.ConvertTo (_, _, source, destType) =
        if destType = typeof<Symbol> then
            let plane3 = source :?> Plane3
            Symbols
                ([Symbols ([Number (string plane3.Normal.X, ValueNone); Number (string plane3.Normal.Y, ValueNone); Number (string plane3.Normal.Z, ValueNone)], ValueNone)
                  Number (string plane3.D, ValueNone)], ValueNone) :> obj
        elif destType = typeof<Plane3> then source
        else failconv "Invalid Plane3Converter conversion to source." None

    override this.CanConvertFrom (_, sourceType) =
        sourceType = typeof<Symbol> ||
        sourceType = typeof<Plane3>

    override this.ConvertFrom (_, _, source) =
        match source with
        | :? Symbol as symbol ->
            match symbol with
            | Symbols ([normalSymbol; dSymbol], _) ->
                match (normalSymbol, dSymbol) with
                | (Symbols ([Number (nx, _); Number (ny, _); Number (nz, _)], _), Number (d, _)) ->
                    let normal = Vector3 (Single.Parse nx, Single.Parse ny, Single.Parse nz)
                    let d = Single.Parse d
                    Plane3 (normal, d) :> obj
                | _ -> failconv "Invalid Plane3Converter conversion from source." (Some symbol)
            | _ -> failconv "Invalid Plane3Converter conversion from source." (Some symbol)
        | :? Plane3 -> source
        | _ -> failconv "Invalid Plane3Converter conversion from source." None


[<AutoOpen>]
module Plane3 =

    let inline plane3 (pointOnPlane : Vector3) (normal : Vector3) = Plane3 (pointOnPlane, normal)
    let inline plane3Equation (normal : Vector3) (d : single) = Plane3 (normal, d)

    type Plane3 with

        /// Attempt to find the intersection of the given ray with the plane.
        member this.Intersection (ray : Ray3) = ray.Intersection this

/// Lossless composition of individual affine matrix components.
/// Transformations are applied as follows: Scale, then Rotation, then Translation.
type [<Struct>] Affine =
    { mutable Translation : Vector3
      mutable Rotation : Quaternion
      mutable Scale : Vector3 }

    /// Create an affine matrix (lossy).
    member this.Matrix =
        Matrix4x4.CreateAffine (this.Translation, this.Rotation, this.Scale)

    /// Create from components (lossless).
    static member make translation rotation scale =
        { Translation = translation; Rotation = rotation; Scale = scale }

    /// Create from affine matrix value (lossy).
    static member makeFromMatrix affineMatrix =
        let mutable scale = v3One
        let mutable rotation = quatIdentity
        let mutable translation = v3Zero
        if not (Matrix4x4.Decompose (affineMatrix, &scale, &rotation, &translation)) then
            Log.info "Matrix4x4.Decompose failed to find determinant. Using identity instead."
            Affine.Identity
        else Affine.make translation rotation scale

    /// Create from a translation and rotation value (lossless).
    static member makePose translation rotation =
        Affine.make translation rotation v3One

    /// Create from a translation value (lossless).
    static member makeTranslation translation =
        Affine.make translation quatIdentity v3One

    /// Create from a rotation value (lossless).
    static member makeRotation rotation =
        Affine.make v3Zero rotation v3One

    /// Create from a scale value (lossless).
    static member makeScale scale =
        Affine.make v3Zero quatIdentity scale

    /// The identity affine value (lossless).
    static member Identity =
        Affine.make v3Zero quatIdentity v3One

    /// Make a new affine transformation that applies affine1 followed by affine2.
    /// NOTE: this is exact only when affine2's scale is uniform or affine1 isn't rotated since an affine can't
    /// represent the skew that otherwise results.
    static member combine affine1 affine2 =
        Affine.make
            (Vector3.Transform (affine1.Translation * affine2.Scale, affine2.Rotation) + affine2.Translation)
            (Quaternion.Concatenate (affine1.Rotation, affine2.Rotation))
            (affine1.Scale * affine2.Scale)

    /// Make a new affine transformation that applies affine1 followed by affine2 as a matrix.
    static member combineAsMatrix affine1 affine2 =
        Matrix4x4.CreateAffine (affine1.Translation, affine1.Rotation, affine1.Scale) *
        Matrix4x4.CreateAffine (affine2.Translation, affine2.Rotation, affine2.Scale)

/// Math functions.
[<RequireQualifiedAccess>]
module Math =

    let mutable private Initialized = false

    /// Initializes the type converters found in Math.fs.
    let Init () =
        if not Initialized then
            assignTypeConverter<Vector2, Vector2Converter> ()
            assignTypeConverter<Vector3, Vector3Converter> ()
            assignTypeConverter<Vector4, Vector4Converter> ()
            assignTypeConverter<Vector2i, Vector2iConverter> ()
            assignTypeConverter<Vector3i, Vector3iConverter> ()
            assignTypeConverter<Vector4i, Vector4iConverter> ()
            assignTypeConverter<Quaternion, QuaternionConverter> ()
            assignTypeConverter<Box2, Box2Converter> ()
            assignTypeConverter<Box3, Box3Converter> ()
            assignTypeConverter<Box2i, Box2iConverter> ()
            assignTypeConverter<Box3i, Box3iConverter> ()
            assignTypeConverter<Matrix3x2, Matrix3x2Converter> ()
            assignTypeConverter<Matrix4x4, Matrix4x4Converter> ()
            assignTypeConverter<Color, ColorConverter> ()
            assignTypeConverter<Segment3, Segment3Converter> ()
            Initialized <- true

    /// Convert radians to degrees.
    let inline RadiansToDegreesF (radians : single) =
        radians.ToDegrees ()

    /// Convert radians to degrees.
    let inline RadiansToDegrees (radians : double) =
        radians.ToDegrees ()

    /// Convert radians to degrees in 3d.
    let inline RadiansToDegrees3d (radians : Vector3) =
        radians.ToDegrees ()

    /// Convert degrees to radians.
    let inline DegreesToRadiansF (degrees : single) =
        degrees.ToRadians ()

    /// Convert degrees to radians.
    let inline DegreesToRadians (degrees : double) =
        degrees.ToRadians ()

    /// Convert degrees to radians in 3d.
    let inline DegreesToRadians3d (degrees : Vector3) =
        degrees.ToRadians ()

    /// Snap an int value to an offset.
    let SnapI (offset, value : int) =
        if offset <> 0 then
            let (div, rem) = Math.DivRem (value, offset)
            let rem = if single rem < single offset * 0.5f then 0 else offset
            div * offset + rem
        else value

    /// Snap a single value to an offset.
    /// Has a minimum granularity of 0.01f.
    let SnapF (offset : single, value : single) =
        single (SnapI (int (round (offset * 100.0f)), int (round (value * 100.0f)))) / 100.0f

    /// Snap a double value to an offset.
    /// Has a minimum granularity of 0.01.
    let Snap (offset : double, value : double) =
        double (SnapI (int (round (offset * 100.0)), int (round (value * 100.0)))) / 100.0

    /// Snap a Vector3 value to an offset.
    /// Has a minimum granularity of 0.01f.
    let Snap3d (offset, v3 : Vector3) =
        Vector3 (SnapF (offset, v3.X), SnapF (offset, v3.Y), SnapF (offset, v3.Z))

    /// Snap a degree value to an offset.
    /// Has a minimum granularity of 1.0f.
    let SnapDegreeF (offset : single, value : single) =
        single (SnapI (int (round offset), int (round value)))

    /// Snap a degree value to an offset.
    /// Has a minimum granularity of 1.0.
    let SnapDegree (offset : single, value : double) =
        double (SnapI (int (round offset), int (round value)))

    /// Snap a degree value to an offset.
    /// Has a minimum granularity of 1.0f.
    let SnapDegree3d (offset, v3 : Vector3) =
        Vector3 (SnapDegreeF (offset, v3.X), SnapDegreeF (offset, v3.Y), SnapDegreeF (offset, v3.Z))

    /// Smoothly step a value from 0 to 1 as it goes from one edge to another, as GLSL's smoothstep does.
    let SmoothStepF (edge0 : single, edge1 : single, value : single) =
        let ratio = Math.Clamp ((value - edge0) / (edge1 - edge0), 0.0f, 1.0f)
        ratio * ratio * (3.0f - 2.0f * ratio)

    /// Smoothly step a value from 0 to 1 as it goes from one edge to another, as GLSL's smoothstep does.
    let SmoothStep (edge0 : double, edge1 : double, value : double) =
        let ratio = Math.Clamp ((value - edge0) / (edge1 - edge0), 0.0, 1.0)
        ratio * ratio * (3.0 - 2.0 * ratio)

    /// Wrap an int into the range from zero up to but excluding a count.
    let WrapI (value : int, count : int) =
        let remainder = value % count
        if remainder < 0 then remainder + count else remainder

    /// Wrap a value into the span from zero up to but excluding a given span, such as for one that repeats over it.
    let WrapF (value : single, span : single) =
        value - floor (value / span) * span

    /// Wrap a value into the span from zero up to but excluding a given span, such as for one that repeats over it.
    let Wrap (value : double, span : double) =
        value - floor (value / span) * span

    /// Find the union of a line segment and a frustum if one exists.
    let TryUnionSegmentAndFrustum (segment : Segment3, frustum : Frustum) : Segment3 option =
        let start = segment.A
        let extent = segment.B - start
        let mutable tStart = 0.0f
        let mutable tStop = 1.0f
        if frustum.TryClip (&start, &extent, &tStart, &tStop)
        then Some (Segment3 (start + extent * tStart, start + extent * tStop))
        else None

    /// Check that a is aligned on b.
    let Aligned (a, b) =
        if a = b then true
        elif a > b then a % b = 0
        else b % a = 0

    /// Compute the size of the stride.
    let Stride (alignment, size) =
        if size = 0 then size // just to prevent division by 0; size should be > 0
        elif alignment = 0 then size
        elif alignment = size then size
        elif size > alignment && size % alignment = 0 then size
        elif alignment % size = 0 then size
        else (size / alignment + 1) * alignment // stride = lowest multiple of alignment that contains size

    /// Compute the alignment offset.
    let AlignOffset (offset, alignment) =
        if alignment = 0 then offset // no alignment
        elif offset = 0 then offset // no offset to align
        elif Aligned (offset, alignment) then offset // offset already aligned
        else (offset / alignment + 1) * alignment // offset shifted forward to align

    /// Compute the minimum buffer size.
    let BufferSizeMin (offset, alignment, size, count) =
        let stride = Stride (alignment, size)
        let offset = AlignOffset (offset, alignment)
        offset + stride * count

    /// Compute the far view depth of the given cascade with the practical split scheme - a blend of logarithmic
    /// (lambda = 1) and uniform (lambda = 0) splits.
    /// NOTE: must match computeShadowCascadeSplit in shaders.
    let ShadowCascadeSplit (lambda, near : single, far : single, cascade : int, cascadeCount : int) =
        let t = single (inc cascade) / single cascadeCount
        let splitLog = near * MathF.Pow (far / near, t)
        let splitUniform = near + (far - near) * t
        lambda * splitLog + (1.0f - lambda) * splitUniform

/// Math operators.
[<AutoOpen>]
module MathOperators =

    /// Convert degrees to radians.
    let inline degToRadF (degrees : single) =
        degrees.ToRadians ()

    /// Convert degrees to radians.
    let inline degToRad (degrees : double) =
        degrees.ToRadians ()

    /// Convert degrees to radians in 3d.
    let inline degToRad3d (degrees : Vector3) =
        degrees.ToRadians ()

    /// Convert radians to degrees.
    let inline radToDegF (radians : single) =
        radians.ToDegrees ()

    /// Convert radians to degrees.
    let inline radToDeg (radians : double) =
        radians.ToDegrees ()

    /// Convert radians to degrees in 3d.
    let inline radToDeg3d (radians : Vector3) =
        radians.ToDegrees ()

namespace Nu
open System
open System.Numerics
open System.Runtime.InteropServices
open Prime

/// The single inhabitant type / value for use where unit / () won't suffice, such as for a dictionary key.
type Unit = Unit

/// The result of an intersection-detecting operation.
type [<Struct>] Intersection =
    | Hit of single
    | Miss

    /// Convert from nullable intersection value.
    static member ofNullable (intersection : single Nullable) =
        if intersection.HasValue
        then Hit intersection.Value
        else Miss

/// The type of block compression suited for the target platform.
type [<Struct>] BlockCompression =
    | BcCompression
    | AstcCompression

// The cull mode of a surface.
type [<Struct>] CullMode =
    | CullNone
    | CullFront
    | CullBack

    /// The cull mode that culls the opposite facing.
    member this.Inverted =
        match this with
        | CullNone -> CullNone
        | CullFront -> CullBack
        | CullBack -> CullFront

/// The blend mode of a sprite or surface.
type [<Struct>] Blend =
    | Unblended
    | Transparent
    | Additive
    | Overwrite

/// The flip-ness of an image.
type [<Struct>] Flip =
    | Unflipped
    | Horizontal
    | Vertical
    | Diagonal

/// User-defined settings.
type [<Struct; StructLayout (LayoutKind.Explicit, Size = 32); SymbolicExpansion>] UserDefinedSettings =
    { [<FieldOffset(0)>] mutable UserDefinedSetting0 : single
      [<FieldOffset(4)>] mutable UserDefinedSetting1 : single
      [<FieldOffset(8)>] mutable UserDefinedSetting2 : single
      [<FieldOffset(12)>] mutable UserDefinedSetting3 : single
      [<FieldOffset(16)>] mutable UserDefinedSetting4 : single
      [<FieldOffset(20)>] mutable UserDefinedSetting5 : single
      [<FieldOffset(24)>] mutable UserDefinedSetting6 : single
      [<FieldOffset(28)>] mutable UserDefinedSetting7 : single }

    /// The default user-defined settings.
    static member defaultSettings =
        Unchecked.defaultof<UserDefinedSettings>

/// Indicates the type of 2d rendering pipeline.
type Pipeline2dType =
    | SpriteSingletonPipeline
    | SpriteBatchPipeline

/// Describes a user-defined 2d rendering pipeline.
type UserDefinedPipeline2dDescriptor =
    { Pipeline2dType : Pipeline2dType
      PipelineName : string
      ShaderPath : string
      UserDefinedImageNames : string array
      UserDefinedSettingNames : string array }

/// Indicates the type of 3d rendering pipeline.
type Pipeline3dType =
    | DeferredStaticPipeline
    | DeferredStaticClippedPipeline
    | DeferredAnimatedPipeline
    | ForwardStaticPipeline
    | ForwardAnimatedPipeline
    | FoliagePipeline
    | TerrainPipeline
    | WaterPipeline

/// Describes a user-defined 3d rendering pipeline.
type UserDefinedPipeline3dDescriptor =
    { Pipeline3dType : Pipeline3dType
      PipelineName : string
      ShaderPath : string
      UserDefinedImageNames : string array
      UserDefinedSettingNames : string array }

/// The type of light mapping used by a sky box or atmosphere.
type [<Struct>] LightMappingType =
    | BakedLightMapping
    | StaticLightMapping
    | DynamicLightMapping

/// Type of light.
type [<DefaultValue "[PointLight 0 None]">] LightType =
    | PointLight of Radius : single * ConesOpt : (single * single) option
    | SpotLight of Radius : single * ConeInner : single * ConeOuter : single
    | DirectionalLight of OffsetForwardScalar : single
    | CascadedLight

    member this.IsLocalLight =
        match this with
        | PointLight _ | SpotLight _ -> true
        | DirectionalLight _ | CascadedLight -> false

    member this.IsGlobalLight =
        not this.IsLocalLight

    /// The names of the light types.
    /// TODO: generate these reflectively and memoized.
    static member Names =
        [|nameof PointLight
          nameof SpotLight
          nameof DirectionalLight
          nameof CascadedLight|]

    /// Convert to an int tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | PointLight _ -> 0
        | SpotLight (_, _, _) -> 1
        | DirectionalLight _ -> 2
        | CascadedLight -> 3

    member this.Radius =
        match this with
        | PointLight (radius, _) -> radius
        | SpotLight (radius, _, _) -> radius
        | DirectionalLight _ -> 0.0f
        | CascadedLight -> 0.0f

    /// Whether the shadows for this light render to a cube map.
    member this.ShadowsUseCubeMap =
        match this with
        | PointLight _ -> true
        | SpotLight (_, _, _) | DirectionalLight _ | CascadedLight -> false

    /// Check that the light should shadow interior surfaces with the given shadowIndexInfoOpt information.
    static member shouldShadowInterior lightType =
        match lightType with
        | PointLight _ | SpotLight (_, _, _) -> true
        | DirectionalLight _ | CascadedLight -> false

    /// Make a light type from an enumeration value that can be utilized by a shader.
    static member makeFromEnumeration enumeration =
        match enumeration with
        | 0 -> PointLight (0.0f, None)
        | 1 -> SpotLight (0.0f, 0.9f, 1.0f)
        | 2 -> DirectionalLight 0.0f
        | 3 -> CascadedLight
        | _ -> failwithumf ()

/// The type of shadowing used by a light.
type [<Struct>] ShadowingType =
    | NoShadowing
    | StaticShadowing
    | DynamicShadowing

    /// Whether shadowing is utilized in any form.
    member this.IsShadowing =
        not this.IsNoShadowing

/// The type of tone map used in tone mapping.
type [<Struct>] ToneMapType =
    | AgXToneMap
    | ReinhardToneMap
    | ReinhardExtendedToneMap
    | UnrealToneMap
    | AcesFittedToneMap
    | AcesFilmicToneMap
    | Uncharted2ToneMap
    | Uncharted2FilmicToneMap
    | LottesToneMap
    | KronosNeutralToneMap
    | PassThroughToneMap // NOTE: keep this case last.

    /// The names of the tone map types.
    /// TODO: generate these reflectively and memoized.
    static member Names =
        [|nameof AgXToneMap
          nameof ReinhardToneMap
          nameof ReinhardExtendedToneMap
          nameof UnrealToneMap
          nameof AcesFittedToneMap
          nameof AcesFilmicToneMap
          nameof Uncharted2ToneMap
          nameof Uncharted2FilmicToneMap
          nameof LottesToneMap
          nameof KronosNeutralToneMap
          nameof PassThroughToneMap|]

    /// Convert to an int tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | AgXToneMap -> 0
        | ReinhardToneMap -> 1
        | ReinhardExtendedToneMap -> 2
        | UnrealToneMap -> 3
        | AcesFittedToneMap -> 4
        | AcesFilmicToneMap -> 5
        | Uncharted2ToneMap -> 6
        | Uncharted2FilmicToneMap -> 7
        | LottesToneMap -> 8
        | KronosNeutralToneMap -> 9
        | PassThroughToneMap -> 10

    /// Make a tone map type from an enumeration value that can be utilized by a shader.
    static member makeFromEnumeration enumeration =
        match enumeration with
        | 0 -> AgXToneMap
        | 1 -> ReinhardToneMap
        | 2 -> ReinhardExtendedToneMap
        | 3 -> UnrealToneMap
        | 4 -> AcesFittedToneMap
        | 5 -> AcesFilmicToneMap
        | 6 -> Uncharted2ToneMap
        | 7 -> Uncharted2FilmicToneMap
        | 8 -> LottesToneMap
        | 9 -> KronosNeutralToneMap
        | 10 -> PassThroughToneMap
        | _ -> failwithumf ()

/// The type of distance fog to utilize.
type [<Struct>] DistanceFogType =

    /// Useful for a finite, user-specifiable visibility cutoff distance from DistanceFogStart to DistanceFogFinish.
    | LinearFog

    /// Useful for a pervasive fog that include 'foreground' and 'background' based on DistanceFogDensity.
    | ExponentialFog

    /// Useful for a distance for that mostly just includes 'background' based on DistanceFogDensity.
    | ExponentialSquaredFog

    /// The names of the distance fog types.
    /// TODO: generate these reflectively and memoized.
    static member Names =
        [|nameof LinearFog
          nameof ExponentialFog
          nameof ExponentialSquaredFog|]

    /// Convert to an int tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | LinearFog -> 0
        | ExponentialFog -> 1
        | ExponentialSquaredFog -> 2

    /// Make a distance fog type from an enumeration value that can be utilized by a shader.
    static member makeFromEnumeration enumeration =
        match enumeration with
        | 0 -> LinearFog
        | 1 -> ExponentialFog
        | 2 -> ExponentialSquaredFog
        | _ -> failwithumf ()

/// The type of subsurface scattering that a material utilizes.
type [<Struct; DefaultValue "NoScatter">] ScatterType =
    | NoScatter
    | SkinScatter
    | FoliageScatter
    | WaxScatter

    /// Convert to a float tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | NoScatter -> 0.0f
        | SkinScatter -> 0.1f
        | FoliageScatter -> 0.2f
        | WaxScatter -> 0.3f

/// The manner in which depth of field is computed.
type [<Struct>] FocalType =
    | StaticFocalDistance
    | DynamicFocalDistance

    /// The names of the focal depth types.
    static member Names =
        [|nameof StaticFocalDistance
          nameof DynamicFocalDistance|]

    /// Convert to an int tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | StaticFocalDistance -> 0
        | DynamicFocalDistance -> 1

    /// Make a focal depth type from an enumeration value that can be utilized by a shader.
    static member makeFromEnumeration enumeration =
        match enumeration with
        | 0 -> StaticFocalDistance
        | 1 -> DynamicFocalDistance
        | _ -> failwithumf ()

/// The manner in which smaa detects the edges it smooths.
type [<Struct>] SmaaEdgeDetection =

    /// Detects edges from contrast in luma, smoothing geometric, texture, and shading edges alike.
    | LumaEdgeDetection

    /// Detects edges from discontinuities in depth, smoothing only the silhouettes of geometry.
    | DepthEdgeDetection

    /// Detects edges from contrast in luma, favoring geometric edges by requiring more contrast away from
    /// discontinuities in depth and less at them.
    | PredicatedEdgeDetection

    /// The names of the smaa edge detections.
    static member Names =
        [|nameof LumaEdgeDetection
          nameof DepthEdgeDetection
          nameof PredicatedEdgeDetection|]

    /// Convert to an int tag that can be utilized by a shader.
    member this.Enumerate =
        match this with
        | LumaEdgeDetection -> 0
        | DepthEdgeDetection -> 1
        | PredicatedEdgeDetection -> 2

    /// Make an smaa edge detection from an enumeration value that can be utilized by a shader.
    static member makeFromEnumeration enumeration =
        match enumeration with
        | 0 -> LumaEdgeDetection
        | 1 -> DepthEdgeDetection
        | 2 -> PredicatedEdgeDetection
        | _ -> failwithumf ()

/// Computes where the sun, moon, and stars are over a day and drives the lights that stand in for the sun and moon, as
/// shared by the facets that keep a time of day.
[<RequireQualifiedAccess>]
module Celestial =

    /// Compute the directions toward the sun and the moon and the rotation of the stars at a time of day in hours, a
    /// day of the year, a latitude and a north yaw, and a phase of the moon.
    let compute (timeOfDay : single) (dayOfYear : single) (latitude : single) (northYaw : single) (moonPhase : single) =
        let northRotation = Quaternion.CreateFromAxisAngle (v3Up, northYaw)
        let north = Vector3.Transform (v3Forward, northRotation)
        let east = Vector3.Cross (north, v3Up)
        let computeDirection (hourAngle : single) (declination : single) =
            let east' = -cos declination * sin hourAngle
            let north' = cos latitude * sin declination - sin latitude * cos declination * cos hourAngle
            let up' = sin latitude * sin declination + cos latitude * cos declination * cos hourAngle
            (east * east' + north * north' + v3Up * up').Normalized
        let axialTilt = 23.44f.ToRadians ()
        let season = MathF.Tau / 365.0f * (dayOfYear + 10.0f)
        let sunHourAngle = MathF.Tau / 24.0f * (timeOfDay - 12.0f)
        let sunDirection = computeDirection sunHourAngle (-axialTilt * cos season)
        let moonHourAngle = sunHourAngle - MathF.Tau * moonPhase
        let moonDirection = computeDirection moonHourAngle (-axialTilt * cos (season + MathF.Tau * moonPhase))
        let pole = north * cos latitude + v3Up * sin latitude
        let siderealAngle = MathF.Tau * (timeOfDay / 24.0f + dayOfYear / 365.0f)
        let starRotation = Matrix4x4.CreateFromQuaternion (Quaternion.CreateFromAxisAngle (pole, siderealAngle))
        (sunDirection, moonDirection, starRotation)

    /// Advance a time of day by some clock time at a day's length in clock time, advancing the day of the year and the
    /// phase of the moon continuously by the same fraction of a day so that nothing jumps when the day wraps, each
    /// wrapped over the span that the computations above repeat over.
    let advance (timeOfDay : single) (dayOfYear : single) (moonPhase : single) (delta : single) (dayLength : single) =
        let days = delta / dayLength
        (Math.WrapF (timeOfDay + days * 24.0f, 24.0f), Math.WrapF (dayOfYear + days, 365.0f), Math.WrapF (moonPhase + days / 29.53f, 1.0f))

    /// Lift a direction toward a light to at least the given elevation above the horizon, keeping its azimuth.
    let clampLightElevation (elevationMin : single) (direction : Vector3) =
        let heightMin = sin elevationMin
        if direction.Y >= heightMin then direction
        else
            let horizontal = v3 direction.X 0.0f direction.Z
            let horizontal = if horizontal.MagnitudeSquared > 0.0f then horizontal.Normalized else v3Forward
            horizontal * cos elevationMin + v3Up * heightMin

    /// Compute the rotation of a light shining in a direction.
    let computeLightRotation (lightDirection : Vector3) =
        let cosAngle = Vector3.Dot (v3Down, lightDirection)
        if cosAngle > 0.9999f then quatIdentity
        elif cosAngle < -0.9999f then Quaternion.CreateFromAxisAngle (v3Right, MathF.PI)
        else Quaternion.CreateFromAxisAngle ((Vector3.Cross (v3Down, lightDirection)).Normalized, acos cosAngle)

    /// Compute a light's color and brightness as tinted by its transmittance through the atmosphere.
    let computeLightColorAndBrightness (color : Color) brightness (transmittance : Vector3) =
        let tinted = color.V3 * transmittance
        let scalar = max tinted.X (max tinted.Y tinted.Z)
        if scalar > 0.0f
        then (Color (tinted.X / scalar, tinted.Y / scalar, tinted.Z / scalar, 1.0f), brightness * scalar)
        else (color, 0.0f)

namespace System.Collections.Generic

/// Ordered dictionary extensions.
[<AutoOpen>]
module OrderedDictionaryExtensions =
    type OrderedDictionary<'k, 'v> with
        member this.IsEmpty = this.Count = 0
        member this.NotEmpty = this.Count > 0
        member this.Pairs = Seq.map (fun (kvp : KeyValuePair<'k, 'v>) -> (kvp.Key, kvp.Value)) this
        member this.Pairs' = Seq.map (fun (kvp : KeyValuePair<'k, 'v>) -> struct (kvp.Key, kvp.Value)) this

/// Ordered dictionary operations.
[<RequireQualifiedAccess>]
module OrderedDictionary =

    /// Dictionary pattern matching.
    let (|EmptyDictionary|NonEmptyDictionary|) (dict : OrderedDictionary<'k, 'v>) =
        if dict.IsEmpty
        then EmptyDictionary
        else NonEmptyDictionary dict

    /// Make a dictionary with a single entry.
    let inline singleton (comparer : 'k IEqualityComparer) key value =
        let dictionary = OrderedDictionary comparer
        dictionary.Add (key, value)
        dictionary

    /// Map over an ordered dictionary. A new ordered dictionary is produced.
    let map (mapper : KeyValuePair<'k, 'v> -> 'v) (dictionary : OrderedDictionary<'k, 'v>) =
        let result = OrderedDictionary<'k, 'v> dictionary.Comparer
        for kvp in dictionary do result.Add (kvp.Key, mapper kvp)
        result

    /// Fold over an ordered dictionary.
    let fold<'s, 'k, 'v> folder (state : 's) (dictionary : OrderedDictionary<'k, 'v>) =
        let folder = OptimizedClosures.FSharpFunc<_, _, _, _>.Adapt folder
        let mutable state = state
        let mutable enr = dictionary.GetEnumerator ()
        while enr.MoveNext () do
            let kvp = enr.Current
            state <- folder.Invoke (state, kvp.Key, kvp.Value)
        state
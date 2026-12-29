// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open System.Runtime.InteropServices
open System.Runtime.Intrinsics
open Prime

/// Operations on 8 rows of an occlusion buffer at a time.
[<RequireQualifiedAccess>]
module internal OcclusionRows =

    /// Get the least and greatest X that an edge reaches in each of 8 rows from the given one onward, being infinitely
    /// far apart the wrong way in rows that it isn't in.
    let inline getEdgeSpans
        (row : int) (edgeStart : int) (edgeFinish : int) (low : Vector4) (high : Vector4) (slope : single)
        (xMin : byref<Vector256<single>>) (xMax : byref<Vector256<single>>) =
        let rows = Vector256.Create (single row) + Vector256.Create (0.0f, 1.0f, 2.0f, 3.0f, 4.0f, 5.0f, 6.0f, 7.0f)
        let rowsNext = rows + Vector256<single>.One
        let lowXs = Vector256.Create low.X
        let lowYs = Vector256.Create low.Y
        let slopes = Vector256.Create slope
        let tolerance = Vector256.Create Constants.Render.OcclusionPixelTolerance
        let x = Vector256.ConditionalSelect (Vector256.LessThanOrEqual (rows, lowYs), lowXs, lowXs + (rows - lowYs) * slopes)
        let x2 =
            Vector256.ConditionalSelect
                (Vector256.GreaterThanOrEqual (rowsNext, Vector256.Create high.Y),
                 Vector256.Create high.X,
                 lowXs + (rowsNext - lowYs) * slopes)
        let active =
            Vector256.BitwiseAnd
                (Vector256.GreaterThanOrEqual (rows, Vector256.Create (single edgeStart)),
                 Vector256.LessThan (rows, Vector256.Create (single edgeFinish)))
        xMin <- Vector256.ConditionalSelect (active, Vector256.Min (x, x2) - tolerance, Vector256.Create Single.PositiveInfinity)
        xMax <- Vector256.ConditionalSelect (active, Vector256.Max (x, x2) + tolerance, Vector256.Create Single.NegativeInfinity)

    /// Get the first column that each of 8 rows reaches.
    let inline getColumnStarts (xMin : Vector256<single>, width : single) =
        Vector256.ConvertToInt32 (Vector256.Floor (Vector256.Min (Vector256.Max (xMin, Vector256<single>.Zero), Vector256.Create width)))

    /// Get the column that each of 8 rows ends before.
    let inline getColumnFinishes (xMax : Vector256<single>, width : single) =
        Vector256.ConvertToInt32 (Vector256.Ceiling (Vector256.Min (Vector256.Max (xMax, Vector256<single>.Zero), Vector256.Create width)))

/// A small depth buffer that occluders are drawn into on the CPU to find what they hide from an eye or a light.
///
/// What it finds hidden is conservative. A pixel that polygons joined by edges reach and that none of their outer
/// edges touch is one that they cover entirely, so only such pixels are drawn, each with the furthest depth in it of
/// any of the polygons reaching it. Bounds are hidden only when every pixel they touch holds something nearer.
///
/// Depths are greater the nearer they are and linear across the screen, with zero being empty. They're the reciprocal
/// of the distance along the eye's forward for a perspective projection and from 1 to 2 for an orthographic one.
///
/// Not thread-safe.
/// NOTE: nothing is allocated after construction except to grow for a polygon with more vertices than any before it.
type OcclusionBuffer (resolution : Vector2i) =

    let width = resolution.X
    let height = resolution.Y
    let depths = Array.zeroCreate<single> (width * height)
    let groupDepths = Array.create<single> (width * height) Single.PositiveInfinity // 0 at outer edges
    let rowMins = Array.zeroCreate<single> (height + 8) // the least X that the polygon being drawn reaches in each row, padded
    let rowMaxes = Array.zeroCreate<single> (height + 8) // the greatest X that the polygon being drawn reaches in each row
    let columnStarts = Array.zeroCreate<int> (height + 8) // the first column that the polygon being drawn reaches in each row
    let columnFinishes = Array.zeroCreate<int> (height + 8) // the column that the polygon being drawn ends before in each row
    let mutable vertices = Array.zeroCreate<Vector4> 64
    let mutable verticesClipped = Array.zeroCreate<Vector4> 64
    let mutable outers = Array.zeroCreate<bool> 64 // whether the edge that each vertex begins is an outer one
    let mutable outersClipped = Array.zeroCreate<bool> 64
    let mutable verticesCount = 0
    let mutable facings = Array.zeroCreate<single> 64 // which way each polygon being drawn faces, 0 when undrawn
    let mutable groupMin = v2iZero
    let mutable groupMax = v2iZero
    let mutable viewProjection = m4Identity
    let mutable orthographic = true
    let mutable empty = true

    // gets how far a vertex is inside of one of the planes that polygons are clipped to, those being the near plane and
    // planes past each side of the screen that keep screen coordinates small enough to be precise
    let getPlaneDistance plane (vertex : Vector4) =
        match plane with
        | 0 -> vertex.Z
        | 1 -> vertex.W * 2.0f - vertex.X
        | 2 -> vertex.W * 2.0f + vertex.X
        | 3 -> vertex.W * 2.0f - vertex.Y
        | _ -> vertex.W * 2.0f + vertex.Y

    let clipPolygon () =
        let mutable plane = 0
        while plane < 5 && verticesCount > 2 do
            let mutable count = 0
            for i in 0 .. dec verticesCount do
                let vertex = vertices[i]
                let next = vertices[inc i % verticesCount]
                let distance = getPlaneDistance plane vertex
                let distanceNext = getPlaneDistance plane next
                if distance > 0.0f then
                    verticesClipped[count] <- vertex
                    outersClipped[count] <- outers[i]
                    count <- inc count
                if (distance > 0.0f) <> (distanceNext > 0.0f) then
                    verticesClipped[count] <- Vector4.Lerp (vertex, next, distance / (distance - distanceNext))
                    outersClipped[count] <- distance > 0.0f || outers[i] // an edge left by clipping is an outer one
                    count <- inc count
            let temp = vertices
            vertices <- verticesClipped
            verticesClipped <- temp
            let temp = outers
            outers <- outersClipped
            outersClipped <- temp
            verticesCount <- count
            plane <- inc plane

    let projectVertex (vertex : Vector4) =
        let inverse = 1.0f / vertex.W
        Vector4
            ((vertex.X * inverse + 1.0f) * 0.5f * single width,
             (vertex.Y * inverse + 1.0f) * 0.5f * single height,
             (if orthographic then 2.0f - vertex.Z else inverse),
             1.0f)

    // lowers the group's depths along part of a row to those of a plane, though never below a minimum.
    // OPTIMIZATION: vectors are loaded and stored without bounds checks here and wherever else depths are gone through.
    let lowerSpan (start : int) (finish : int) (depthStart : single) (depthStep : single) (depthMin : single) =
        let mutable i = start
        if finish - start >= Vector<single>.Count then
            let groupDepthsRef = &MemoryMarshal.GetArrayDataReference groupDepths
            let mins = Vector<single> depthMin
            let steps = Vector<single> (depthStep * single Vector<single>.Count)
            let mutable spanDepths = Vector<single> depthStart + Vector<single>.Indices * depthStep
            while i <= finish - Vector<single>.Count do
                let current = Vector.LoadUnsafe (&groupDepthsRef, unativeint i)
                Vector.StoreUnsafe (Vector.Min (current, Vector.Max (spanDepths, mins)), &groupDepthsRef, unativeint i)
                spanDepths <- spanDepths + steps
                i <- i + Vector<single>.Count
        while i < finish do
            groupDepths[i] <- min groupDepths[i] (max (depthStart + depthStep * single (i - start)) depthMin)
            i <- inc i

    // finds which way a polygon must face to be drawn, 1 being toward the eye, -1 away from it, and 0 either
    let getFacing cullMode mirrored =
        match cullMode with
        | CullNone -> 0.0f
        | CullFront -> if mirrored then 1.0f else -1.0f
        | CullBack -> if mirrored then -1.0f else 1.0f

    // draws the current polygon, which is in screen space, into the group's depths
    let drawPolygon () =

        // compute the polygon's area normal, whose Z is twice its area on the screen
        let origin = vertices[0].V3
        let mutable normal = v3Zero
        let mutable polygonMin = origin
        let mutable polygonMax = origin
        for i in 1 .. dec verticesCount do
            let vertex = vertices[i].V3
            polygonMin <- Vector3.Min (polygonMin, vertex)
            polygonMax <- Vector3.Max (polygonMax, vertex)
            if i < dec verticesCount then
                normal <- normal + Vector3.Cross (vertex - origin, vertices[inc i].V3 - origin)

        // find what the polygon reaches in each row, going a little further to allow for rounding
        let rowStart = Math.Max (0, int (MathF.Floor (Math.Max (polygonMin.Y - Constants.Render.OcclusionPixelTolerance, 0.0f))))
        let rowFinish = int (MathF.Ceiling (Math.Min (polygonMax.Y + Constants.Render.OcclusionPixelTolerance, single height)))
        if rowStart < rowFinish && polygonMax.X > 0.0f && polygonMin.X < single width then
            let rowMinsRef = &MemoryMarshal.GetArrayDataReference rowMins
            let rowMaxesRef = &MemoryMarshal.GetArrayDataReference rowMaxes
            let columnStartsRef = &MemoryMarshal.GetArrayDataReference columnStarts
            let columnFinishesRef = &MemoryMarshal.GetArrayDataReference columnFinishes
            Array.Fill (rowMins, Single.PositiveInfinity, rowStart, rowFinish - rowStart)
            Array.Fill (rowMaxes, Single.NegativeInfinity, rowStart, rowFinish - rowStart)
            for i in 0 .. dec verticesCount do
                let vertex = vertices[i]
                let vertex2 = vertices[inc i % verticesCount]
                let low = if vertex.Y < vertex2.Y then vertex else vertex2
                let high = if vertex.Y < vertex2.Y then vertex2 else vertex
                let edgeStart = Math.Max (rowStart, int (MathF.Floor (Math.Max (low.Y - Constants.Render.OcclusionPixelTolerance, 0.0f))))
                let edgeFinish = Math.Min (rowFinish, int (MathF.Ceiling (Math.Min (high.Y + Constants.Render.OcclusionPixelTolerance, single height))))
                let slope = if high.Y > low.Y then (high.X - low.X) / (high.Y - low.Y) else 0.0f
                let mutable row = edgeStart
                while row < edgeFinish do

                    // widen what the polygon reaches by the part of the edge in each of the next 8 rows
                    let mutable xMin = Vector256<single>.Zero
                    let mutable xMax = Vector256<single>.Zero
                    OcclusionRows.getEdgeSpans row edgeStart edgeFinish low high slope &xMin &xMax
                    Vector256.Min(Vector256.LoadUnsafe (&rowMinsRef, unativeint row), xMin).StoreUnsafe (&rowMinsRef, unativeint row)
                    Vector256.Max(Vector256.LoadUnsafe (&rowMaxesRef, unativeint row), xMax).StoreUnsafe (&rowMaxesRef, unativeint row)

                    // mark the pixels an outer edge touches as empty
                    if outers[i] then
                        OcclusionRows.getColumnStarts(xMin, single width).StoreUnsafe (&columnStartsRef, unativeint row)
                        OcclusionRows.getColumnFinishes(xMax, single width).StoreUnsafe (&columnFinishesRef, unativeint row)
                        for row in row .. dec (Math.Min (row + 8, edgeFinish)) do
                            let columnStart = columnStarts[row]
                            let columnFinish = columnFinishes[row]
                            if columnStart < columnFinish then
                                Array.Clear (groupDepths, row * width + columnStart, columnFinish - columnStart)
                    row <- row + 8

            // compute how depth changes from the first vertex, staying small rather than going from the screen's
            // origin since that would lose precision for a polygon seen nearly edge-on. pixels take the depth of their
            // furthest corner, and of the vertex furthest behind the polygon's plane in case it isn't perfectly flat.
            let edgeOn = abs normal.Z <= (abs normal.X + abs normal.Y) * Constants.Render.OcclusionDepthTolerance
            let depthStepX = if edgeOn then 0.0f else -normal.X / normal.Z
            let depthStepY = if edgeOn then 0.0f else -normal.Y / normal.Z
            let mutable depthOffset = 0.0f
            for i in 1 .. dec verticesCount do
                let offset = vertices[i].V3 - origin
                depthOffset <- Math.Min (depthOffset, offset.Z - offset.X * depthStepX - offset.Y * depthStepY)
            let depthOrigin = origin.Z + depthOffset + Math.Min (depthStepX, 0.0f) + Math.Min (depthStepY, 0.0f)

            // lower the group's depth in every pixel that the polygon reaches
            let mutable row = rowStart
            while row < rowFinish do
                let xMin = Vector256.LoadUnsafe (&rowMinsRef, unativeint row)
                let xMax = Vector256.LoadUnsafe (&rowMaxesRef, unativeint row)
                OcclusionRows.getColumnStarts(xMin, single width).StoreUnsafe (&columnStartsRef, unativeint row)
                OcclusionRows.getColumnFinishes(xMax, single width).StoreUnsafe (&columnFinishesRef, unativeint row)
                row <- row + 8
            for row in rowStart .. dec rowFinish do
                let columnStart = columnStarts[row]
                let columnFinish = columnFinishes[row]
                if columnStart < columnFinish then
                    let depthStart = depthOrigin + (single columnStart - origin.X) * depthStepX + (single row - origin.Y) * depthStepY
                    lowerSpan (row * width + columnStart) (row * width + columnFinish) depthStart depthStepX polygonMin.Z
                    groupMin <- v2i (Math.Min (groupMin.X, columnStart)) (Math.Min (groupMin.Y, row))
                    groupMax <- v2i (Math.Max (groupMax.X, columnFinish)) (Math.Max (groupMax.Y, inc row))

    // begins a group of polygons
    let beginGroup () =
        groupMin <- v2i width height
        groupMax <- v2iZero

    // finishes a group of polygons, raising the buffer's depths to those of the group and emptying it
    let finishGroup () =
        let empties = Vector<single> Single.PositiveInfinity
        let depthsRef = &MemoryMarshal.GetArrayDataReference depths
        let groupDepthsRef = &MemoryMarshal.GetArrayDataReference groupDepths
        for row in groupMin.Y .. dec groupMax.Y do
            let mutable i = row * width + groupMin.X
            let finish = row * width + groupMax.X
            while i <= finish - Vector<single>.Count do
                let spanDepths = Vector.LoadUnsafe (&groupDepthsRef, unativeint i)
                let reached = Vector.LessThan (spanDepths, empties)
                let current = Vector.LoadUnsafe (&depthsRef, unativeint i)
                let raised = Vector.ConditionalSelect (reached, Vector.Max (current, spanDepths), current)
                Vector.StoreUnsafe (raised, &depthsRef, unativeint i)
                Vector.StoreUnsafe (empties, &groupDepthsRef, unativeint i)
                i <- i + Vector<single>.Count
            while i < finish do
                if groupDepths[i] < Single.PositiveInfinity then depths[i] <- max depths[i] groupDepths[i]
                groupDepths[i] <- Single.PositiveInfinity
                i <- inc i

    // projects bounds to the screen as the min and max of their X and Y and their nearest depth, which is infinite when
    // they cross the near plane since what they cover isn't then known
    let projectBounds (bounds : Box3) =
        let size = bounds.Size
        let x = Vector4 (viewProjection.M11, viewProjection.M12, viewProjection.M13, viewProjection.M14) * size.X
        let y = Vector4 (viewProjection.M21, viewProjection.M22, viewProjection.M23, viewProjection.M24) * size.Y
        let z = Vector4 (viewProjection.M31, viewProjection.M32, viewProjection.M33, viewProjection.M34) * size.Z
        let a = Vector4.Transform (bounds.Min, viewProjection)
        let b = a + x
        let c = a + y
        let d = b + y
        let e = a + z
        let f = b + z
        let g = c + z
        let h = d + z
        let nearest =
            Vector4.Min
                (Vector4.Min (Vector4.Min (a, b), Vector4.Min (c, d)),
                 Vector4.Min (Vector4.Min (e, f), Vector4.Min (g, h)))
        if nearest.Z > 0.0f then
            let a = projectVertex a
            let b = projectVertex b
            let c = projectVertex c
            let d = projectVertex d
            let e = projectVertex e
            let f = projectVertex f
            let g = projectVertex g
            let h = projectVertex h
            let min =
                Vector4.Min
                    (Vector4.Min (Vector4.Min (a, b), Vector4.Min (c, d)),
                     Vector4.Min (Vector4.Min (e, f), Vector4.Min (g, h)))
            let max =
                Vector4.Max
                    (Vector4.Max (Vector4.Max (a, b), Vector4.Max (c, d)),
                     Vector4.Max (Vector4.Max (e, f), Vector4.Max (g, h)))
            struct (v2 min.X min.Y, v2 max.X max.Y, max.Z)
        else struct (v2Zero, v2 (single width) (single height), Single.PositiveInfinity)

    /// The resolution of the buffer.
    member this.Resolution = resolution

    /// Clear the buffer to be drawn into and queried with the given view projection.
    member this.Clear (viewProjection' : Matrix4x4) =
        if not empty then Array.Clear depths
        empty <- true
        viewProjection <- viewProjection'
        orthographic <- viewProjection'.M14 = 0.0f && viewProjection'.M24 = 0.0f && viewProjection'.M34 = 0.0f

    /// Get the portion of the view that bounds cover, from 0 to 1.
    member this.GetCoverage bounds =
        let struct (screenMin, screenMax, _) = projectBounds bounds
        let limit = v2 (single width) (single height)
        let size = Vector2.Clamp (screenMax, v2Zero, limit) - Vector2.Clamp (screenMin, v2Zero, limit)
        size.X * size.Y / single (width * height)

    /// Estimate the portion of the view that each polygon of an occluder covers, from 0 to 1, being 0 for those that
    /// are culled.
    /// NOTE: this takes a polygon to be all at its center and doesn't account for how much of it is out of view.
    /// OPTIMIZATION: a vector's worth of polygons are gone through at a time, so coverages must have room for as many as
    /// Occluder.padPolygonCount gives.
    member this.GetPolygonCoverages (model : Matrix4x4 inref, occluder : Occluder, cullMode, mirrored, coverages : single array) =

        // find how an area maps to one on the screen
        let modelViewProjection = model * viewProjection
        let x = v3 modelViewProjection.M11 modelViewProjection.M21 modelViewProjection.M31
        let y = v3 modelViewProjection.M12 modelViewProjection.M22 modelViewProjection.M32
        let w = v3 modelViewProjection.M14 modelViewProjection.M24 modelViewProjection.M34
        let areaX = Vector3.Cross (y, w)
        let areaY = Vector3.Cross (w, x)
        let areaW = Vector3.Cross (x, y)

        // find the coverage of each polygon, using its distance rather than its depth when in perspective so that one
        // whose center is out of view is still ranked by how near it is
        let facing = getFacing cullMode mirrored
        let stride = occluder.PolygonCenters.Length / 3
        let centersRef = &MemoryMarshal.GetArrayDataReference occluder.PolygonCenters
        let areasRef = &MemoryMarshal.GetArrayDataReference occluder.PolygonAreas
        let mutable i = 0
        while i < stride do
            let centerX = Vector.LoadUnsafe (&centersRef, unativeint i)
            let centerY = Vector.LoadUnsafe (&centersRef, unativeint (stride + i))
            let centerZ = Vector.LoadUnsafe (&centersRef, unativeint (stride * 2 + i))
            let areaNormalX = Vector.LoadUnsafe (&areasRef, unativeint i)
            let areaNormalY = Vector.LoadUnsafe (&areasRef, unativeint (stride + i))
            let areaNormalZ = Vector.LoadUnsafe (&areasRef, unativeint (stride * 2 + i))
            let screenX = centerX * x.X + centerY * x.Y + centerZ * x.Z + Vector<single> modelViewProjection.M41
            let screenY = centerX * y.X + centerY * y.Y + centerZ * y.Z + Vector<single> modelViewProjection.M42
            let screenW = centerX * w.X + centerY * w.Y + centerZ * w.Z + Vector<single> modelViewProjection.M44
            let areaScreen =
                screenX * (areaNormalX * areaX.X + areaNormalY * areaX.Y + areaNormalZ * areaX.Z) +
                screenY * (areaNormalX * areaY.X + areaNormalY * areaY.Y + areaNormalZ * areaY.Z) +
                screenW * (areaNormalX * areaW.X + areaNormalY * areaW.Y + areaNormalZ * areaW.Z)
            let areaFacing = if facing = 0.0f then Vector.Abs areaScreen else areaScreen * facing
            let distanceCubed =
                if orthographic then Vector<single>.One
                else
                    let distanceSquared = screenX * screenX + screenY * screenY + screenW * screenW
                    distanceSquared * Vector.SquareRoot distanceSquared
            let coverage = areaFacing / (distanceCubed * 4.0f) // the view being 2 by 2
            Vector.Min(Vector.Max (coverage, Vector<single>.Zero), Vector<single>.One).CopyTo (coverages, i)
            i <- i + Vector<single>.Count

    /// Draw the chosen polygons of an occluder, whether each is chosen being given from an index onward.
    member this.DrawOccluder (model : Matrix4x4 inref, occluder : Occluder, cullMode, mirrored, polygonsChosen : bool array, polygonsIndex) =
        let modelViewProjection = model * viewProjection
        let facing = getFacing cullMode mirrored

        // find which way each chosen polygon faces from the eye, leaving out those culled or seen exactly edge-on.
        // NOTE: this is found from their planes in clip space so that it holds no matter how they cross the near plane.
        let polygons = occluder.PolygonLengths.Length
        if facings.Length < polygons then facings <- Array.zeroCreate<single> (polygons * 2)
        let mutable start = 0
        for i in 0 .. dec polygons do
            let length = occluder.PolygonLengths[i]
            if vertices.Length < length + 5 then // clipping to each plane may add a vertex
                vertices <- Array.zeroCreate<Vector4> ((length + 5) * 2)
                verticesClipped <- Array.zeroCreate<Vector4> ((length + 5) * 2)
                outers <- Array.zeroCreate<bool> ((length + 5) * 2)
                outersClipped <- Array.zeroCreate<bool> ((length + 5) * 2)
            let mutable area = 0.0f
            if polygonsChosen[polygonsIndex + i] then
                let origin = Vector4.Transform (occluder.PolygonVertices[start], modelViewProjection)
                for j in 1 .. length - 2 do
                    let a = Vector4.Transform (occluder.PolygonVertices[start + j], modelViewProjection)
                    let b = Vector4.Transform (occluder.PolygonVertices[start + inc j], modelViewProjection)
                    area <- area + Vector3.Dot (v3 origin.X origin.Y origin.W, Vector3.Cross (v3 a.X a.Y a.W, v3 b.X b.Y b.W))
            facings[i] <- if facing = 0.0f || area * facing > 0.0f then single (sign area) else 0.0f
            start <- start + length

        // draw polygons a group at a time
        let mutable polygon = 0
        start <- 0
        for i in 0 .. dec occluder.GroupLengths.Length do
            beginGroup ()
            for _ in 0 .. dec occluder.GroupLengths[i] do
                let length = occluder.PolygonLengths[polygon]
                if facings[polygon] <> 0.0f then
                    for j in 0 .. dec length do
                        vertices[j] <- Vector4.Transform (occluder.PolygonVertices[start + j], modelViewProjection)
                        let neighbor = occluder.PolygonNeighbors[start + j]
                        outers[j] <- neighbor < 0 || facings[neighbor] <> facings[polygon]
                    verticesCount <- length
                    clipPolygon ()
                    if verticesCount > 2 then
                        for j in 0 .. dec verticesCount do vertices[j] <- projectVertex vertices[j]
                        drawPolygon ()
                        empty <- false
                start <- start + length
                polygon <- inc polygon
            finishGroup ()

    /// Check that bounds are entirely hidden behind what's drawn in the buffer.
    member this.IsOccluded (bounds : Box3) =
        if empty then false
        else

            // find where the bounds are on the screen
            let struct (screenMin, screenMax, depthNearest) = projectBounds bounds
            if depthNearest <> Single.PositiveInfinity then
                let columnStart = max 0 (int (MathF.Floor (max (screenMin.X - Constants.Render.OcclusionPixelTolerance) 0.0f)))
                let columnFinish = int (MathF.Ceiling (min (screenMax.X + Constants.Render.OcclusionPixelTolerance) (single width)))
                let rowStart = max 0 (int (MathF.Floor (max (screenMin.Y - Constants.Render.OcclusionPixelTolerance) 0.0f)))
                let rowFinish = int (MathF.Ceiling (min (screenMax.Y + Constants.Render.OcclusionPixelTolerance) (single height)))
                if columnStart < columnFinish && rowStart < rowFinish then

                    // look for any pixel that doesn't hold something nearer
                    let depth = depthNearest * (1.0f + Constants.Render.OcclusionDepthTolerance)
                    let depthVector = Vector<single> depth
                    let depthsRef = &MemoryMarshal.GetArrayDataReference depths
                    let mutable occluded = true
                    let mutable row = rowStart
                    while occluded && row < rowFinish do
                        let mutable i = row * width + columnStart
                        let finish = row * width + columnFinish
                        while occluded && i <= finish - Vector<single>.Count do
                            if not (Vector.GreaterThanAll (Vector.LoadUnsafe (&depthsRef, unativeint i), depthVector)) then occluded <- false
                            i <- i + Vector<single>.Count
                        while occluded && i < finish do
                            if depths[i] <= depth then occluded <- false
                            i <- inc i
                        row <- inc row
                    occluded
                else false
            else false
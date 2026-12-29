// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Numerics
open Prime

/// Some of the flat, convex polygons of a surface along with which of them meet at an edge. They hide no more than the
/// surface does since they're part of it.
type Occluder =
    { PolygonVertices : Vector3 array // the vertices of each polygon in turn, each beginning the edge to the next
      PolygonNeighbors : int array // the polygon on the other side of each vertex's edge, or -1 when there is none
      PolygonLengths : int array // the number of vertices in each polygon
      PolygonCenters : single array // the average of each polygon's vertices, every X, then every Y, then every Z
      PolygonAreas : single array // the normal of each polygon scaled by its area, laid out like the centers
      GroupLengths : int array } // the number of polygons in each group of them that's joined by edges

/// Occluder functions.
[<RequireQualifiedAccess>]
module Occluder =

    /// Pad a number of polygons to fill whole vectors.
    let padPolygonCount count =
        (count + dec Vector<single>.Count) / Vector<single>.Count * Vector<single>.Count

    // lays out a vector of each polygon as every X, then every Y, then every Z, each padded to fill whole vectors
    let private layOutComponents (vectors : Vector3 array) =
        let stride = padPolygonCount vectors.Length
        let components = Array.zeroCreate<single> (stride * 3)
        for i in 0 .. dec vectors.Length do
            components[i] <- vectors[i].X
            components[stride + i] <- vectors[i].Y
            components[stride * 2 + i] <- vectors[i].Z
        components

    let private getNormal (polygon : int List) (vertices : Vector3 List) =
        let origin = vertices[polygon[0]]
        let mutable normal = v3Zero
        for i in 1 .. polygon.Count - 2 do
            normal <- normal + Vector3.Cross (vertices[polygon[i]] - origin, vertices[polygon[inc i]] - origin)
        normal

    // checks that a polygon is flat and convex to within tolerance
    let private isFlatAndConvex (polygon : int List) (vertices : Vector3 List) =
        let normal = getNormal polygon vertices
        let normalMagnitude = normal.Magnitude
        if polygon.Count > 2 && normalMagnitude > 0.0f then
            let normal = normal / normalMagnitude
            let origin = vertices[polygon[0]]
            let distanceMax = MathF.Sqrt normalMagnitude * Constants.Render.OccluderFlatnessTolerance
            let mutable result = true
            for i in 0 .. dec polygon.Count do
                let vertex = vertices[polygon[i]]
                let entering = vertex - vertices[polygon[(i + dec polygon.Count) % polygon.Count]]
                let leaving = vertices[polygon[inc i % polygon.Count]] - vertex
                let turn = Vector3.Dot (Vector3.Cross (entering, leaving), normal)
                let turnMin = -Constants.Render.OccluderFlatnessTolerance * entering.Magnitude * leaving.Magnitude
                if turn < turnMin || abs (Vector3.Dot (vertex - origin, normal)) > distanceMax then result <- false
            result
        else false

    // joins two polygons along an edge that runs from start to finish in the first and back in the second, yielding
    // nothing unless the polygon they form is flat and convex
    let private tryJoin start finish (polygon : int List) (polygon2 : int List) (vertices : Vector3 List) =
        let offset = polygon.IndexOf finish
        let offset2 = polygon2.IndexOf start
        if  offset >= 0 && polygon[(offset + dec polygon.Count) % polygon.Count] = start &&
            offset2 >= 0 && polygon2[(offset2 + dec polygon2.Count) % polygon2.Count] = finish &&
            Vector3.Dot (getNormal polygon vertices, getNormal polygon2 vertices) > 0.0f then

            // walk the first polygon from the edge's finish to its start, then the rest of the second one back
            let joined = List (polygon.Count + polygon2.Count)
            for i in 0 .. dec polygon.Count do joined.Add polygon[(offset + i) % polygon.Count]
            for i in 1 .. polygon2.Count - 2 do joined.Add polygon2[(offset2 + i) % polygon2.Count]

            // drop the vertices along any further edges that the polygons share
            let mutable i = 0
            while joined.Count > 2 && i < joined.Count do
                let next = inc i % joined.Count
                if joined[(i + dec joined.Count) % joined.Count] = joined[next] then
                    joined.RemoveAt (max i next)
                    joined.RemoveAt (min i next)
                    i <- 0
                else i <- inc i
            if isFlatAndConvex joined vertices then ValueSome joined else ValueNone

        else ValueNone

    // joins neighboring triangles into polygons, going by the longest edges first
    let private makePolygons (triangleVertices : Vector3 array) (triangleIndices : int array) (vertices : Vector3 List) =

        // make a polygon of each triangle, sharing the vertices that are in the same place
        let polygons = List<int List> ()
        let edges = Dictionary<struct (int * int), int> ()
        let vertexIndices = Dictionary<Vector3, int> ()
        for i in 0 .. dec (triangleIndices.Length / 3) do
            let polygon = List 3
            for j in 0 .. 2 do
                let vertex = triangleVertices[triangleIndices[i * 3 + j]]
                match vertexIndices.TryGetValue vertex with
                | (true, index) -> polygon.Add index
                | (false, _) ->
                    vertexIndices.Add (vertex, vertices.Count)
                    polygon.Add vertices.Count
                    vertices.Add vertex
            if (getNormal polygon vertices).MagnitudeSquared > 0.0f then
                for j in 0 .. 2 do edges[struct (polygon[j], polygon[inc j % 3])] <- polygons.Count
                polygons.Add polygon

        // order the edges that polygons share
        let edgesShared =
            [|for struct (start, finish) in edges.Keys do
                if start < finish && edges.ContainsKey struct (finish, start) then
                    struct (start, finish)|]
        Array.sortInPlaceBy (fun struct (start, finish) -> -Vector3.DistanceSquared (vertices[start], vertices[finish])) edgesShared

        // join polygons along each, keeping track of the polygon that each was joined into
        let owners = Array.init polygons.Count id
        for struct (start, finish) in edgesShared do
            let mutable index = edges[struct (start, finish)]
            while owners[index] <> index do index <- owners[index]
            let mutable index2 = edges[struct (finish, start)]
            while owners[index2] <> index2 do index2 <- owners[index2]
            if index <> index2 then
                match tryJoin start finish polygons[index] polygons[index2] vertices with
                | ValueSome joined ->
                    polygons[index] <- joined
                    owners[index2] <- index
                | ValueNone -> ()
        for i in 0 .. dec owners.Length do
            while owners[owners[i]] <> owners[i] do owners[i] <- owners[owners[i]]
        struct (polygons, owners, edges)

    /// Attempt to make an occluder from the triangle list geometry of a surface.
    let tryMake (vertices : Vector3 array) (indices : int array) =

        // choose the largest polygons
        let polygonVertices = List ()
        let struct (polygons, owners, edges) = makePolygons vertices indices polygonVertices
        let chosen =
            [|for i in 0 .. dec polygons.Count do
                if owners[i] = i then
                    let area = (getNormal polygons[i] polygonVertices).Magnitude * 0.5f
                    if area > 0.0f then struct (area, i)|]
            |> Array.sortBy (fun struct (area, _) -> -area)
            |> Array.truncate Constants.Render.OccluderPolygonsMax
            |> Array.map (fun struct (_, i) -> i)
        if Array.notEmpty chosen then

            // find the neighbor along each edge of the chosen polygons
            let positions = Dictionary<int, int> ()
            for i in 0 .. dec chosen.Length do positions[chosen[i]] <- i
            let neighbors =
                chosen |> Array.mapi (fun i polygonIndex ->
                    let polygon = polygons[polygonIndex]
                    Array.init polygon.Count (fun j ->
                        match edges.TryGetValue struct (polygon[inc j % polygon.Count], polygon[j]) with
                        | (true, triangle) ->
                            match positions.TryGetValue owners[triangle] with
                            | (true, position) when position <> i -> position
                            | (_, _) -> -1
                        | (false, _) -> -1))

            // group the polygons that are joined by edges
            let groups = Array.init chosen.Length id
            let mutable changed = true
            while changed do
                changed <- false
                for i in 0 .. dec chosen.Length do
                    for neighbor in neighbors[i] do
                        if neighbor >= 0 && groups[neighbor] <> groups[i] then
                            let group = min groups[neighbor] groups[i]
                            groups[neighbor] <- group
                            groups[i] <- group
                            changed <- true
            let order = Array.init chosen.Length id |> Array.sortBy (fun i -> groups[i])
            let orderInverse = Array.zeroCreate chosen.Length
            for i in 0 .. dec order.Length do orderInverse[order[i]] <- i

            // write polygons a group at a time, dropping vertices that lie along a side without a change of neighbor
            let occluderVertices = List ()
            let occluderNeighbors = List ()
            let polygonLengths = List ()
            for i in order do
                let polygon = polygons[chosen[i]]
                let start = occluderVertices.Count
                for j in 0 .. dec polygon.Count do
                    let previous = (j + dec polygon.Count) % polygon.Count
                    let vertex = polygonVertices[polygon[j]]
                    let entering = vertex - polygonVertices[polygon[previous]]
                    let leaving = polygonVertices[polygon[inc j % polygon.Count]] - vertex
                    let turnMax = Constants.Render.OccluderFlatnessTolerance * entering.Magnitude * leaving.Magnitude
                    if neighbors[i][j] <> neighbors[i][previous] || Vector3.Cross(entering, leaving).Magnitude > turnMax then
                        occluderVertices.Add vertex
                        occluderNeighbors.Add (if neighbors[i][j] >= 0 then orderInverse[neighbors[i][j]] else -1)
                polygonLengths.Add (occluderVertices.Count - start)
            let polygonCenters =
                order |> Array.map (fun i ->
                    let polygon = polygons[chosen[i]]
                    let mutable sum = v3Zero
                    for index in polygon do sum <- sum + polygonVertices[index]
                    sum / single polygon.Count)
            let polygonAreas = order |> Array.map (fun i -> getNormal polygons[chosen[i]] polygonVertices * 0.5f)
            ValueSome
                { PolygonVertices = occluderVertices.ToArray ()
                  PolygonNeighbors = occluderNeighbors.ToArray ()
                  PolygonLengths = polygonLengths.ToArray ()
                  PolygonCenters = layOutComponents polygonCenters
                  PolygonAreas = layOutComponents polygonAreas
                  GroupLengths = order |> Array.countBy (fun i -> groups[i]) |> Array.map snd }
        else ValueNone
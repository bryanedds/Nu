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

/// The heights of a terrain with which to find what it occludes.
type TerrainHeights =
    { HeightBounds : Box3
      HeightResolution : Vector2i // heights along each side
      Heights : single array // row by row
      LeastHeights : single array array } // the least height in each block of 2 by 2 cells, then of 4 by 4, and so on

    /// Get the number of blocks along each side in one of the arrays of least heights.
    static member getBlockCounts (resolution : Vector2i) index =
        let blockCells = 2 <<< index
        let cells = resolution - v2iOne
        v2i ((cells.X + dec blockCells) / blockCells) ((cells.Y + dec blockCells) / blockCells)

    /// Make terrain heights.
    static member make (bounds : Box3) (resolution : Vector2i) (heights : single array) =

        // find the least heights of the narrowest blocks from the heights along and inside of their edges
        let cells = resolution - v2iOne
        let counts = TerrainHeights.getBlockCounts resolution 0
        let least =
            Array.init (counts.X * counts.Y) (fun i ->
                let x = i % counts.X * 2
                let y = i / counts.X * 2
                let mutable height = Single.MaxValue
                for y in y .. min (y + 2) cells.Y do
                    for x in x .. min (x + 2) cells.X do
                        height <- min height heights[y * resolution.X + x]
                height)
        let leastHeights = List [least]

        // find those of each wider block from the blocks in it until one covers the terrain
        while leastHeights[dec leastHeights.Count].Length > 1 do
            let finer = leastHeights[dec leastHeights.Count]
            let finerCounts = TerrainHeights.getBlockCounts resolution (dec leastHeights.Count)
            let counts = TerrainHeights.getBlockCounts resolution leastHeights.Count
            leastHeights.Add
                (Array.init (counts.X * counts.Y) (fun i ->
                    let x = i % counts.X * 2
                    let y = i / counts.X * 2
                    let mutable height = Single.MaxValue
                    for y in y .. min (inc y) (dec finerCounts.Y) do
                        for x in x .. min (inc x) (dec finerCounts.X) do
                            height <- min height finer[y * finerCounts.X + x]
                    height))
        { HeightBounds = bounds; HeightResolution = resolution; Heights = heights; LeastHeights = leastHeights.ToArray () }

/// Finds what terrain hides from an eye that's above it, being how steeply terrain rises to a horizon in each direction
/// around the eye by each distance from it.
///
/// What it finds hidden is conservative. Terrain is taken to be no higher than the least of its heights around where a
/// horizon is found, reaching as far as the cells of the coarsest level of detail it may be rendered with there.
///
/// Not thread-safe.
type OcclusionHorizon () =

    let directions = Constants.Render.OcclusionHorizonDirections
    let distances = Constants.Render.OcclusionHorizonDistances
    let slopes = Array.create<single> (directions * distances) Single.NegativeInfinity // by direction and then distance
    let distanceValues =
        Array.init distances (fun i ->
            Constants.Render.OcclusionHorizonDistanceMin * pown Constants.Render.OcclusionHorizonDistanceScalar i)
    let distanceLeast = MathF.Cos (4.0f / single directions) // to a line across a direction, relative to its ends
    let mutable eye = v3Zero
    let mutable empty = true

    // directions are evenly spaced around a diamond rather than a circle since that's cheaper to find them by
    static let getDirection (x : single) (z : single) =
        let along = x / (abs x + abs z)
        if z >= 0.0f then 1.0f - along else 3.0f + along

    // each direction's start, with the last being the first again
    let directionStarts =
        Array.init (inc directions) (fun i ->
            let direction = single (i % directions) * 4.0f / single directions
            let x = if direction < 2.0f then 1.0f - direction else direction - 3.0f
            let z = if direction < 2.0f then 1.0f - abs x else abs x - 1.0f
            (v2 x z).Normalized)

    /// Clear the horizon and set the eye it's found from.
    member this.Clear eye' =
        if not empty then Array.Fill (slopes, Single.NegativeInfinity)
        eye <- eye'
        empty <- true

    /// Add the horizon of a terrain, or nothing when the eye isn't above the terrain.
    member this.AddTerrain (terrain : TerrainHeights) =

        // find where the eye is on the terrain's grid
        let bounds = terrain.HeightBounds
        let cells = terrain.HeightResolution - v2iOne
        let spacing = v2 (bounds.Size.X / single cells.X) (bounds.Size.Z / single cells.Y)
        let eyeGrid = v2 ((eye.X - bounds.Min.X) / spacing.X) ((eye.Z - bounds.Min.Z) / spacing.Y)
        if eyeGrid.X >= 0.0f && eyeGrid.Y >= 0.0f && eyeGrid.X < single cells.X && eyeGrid.Y < single cells.Y then

            // find the height of the terrain at the eye, the greater of that with its cell split along either diagonal
            let cellX = int eyeGrid.X
            let cellY = int eyeGrid.Y
            let x = eyeGrid.X - single cellX
            let y = eyeGrid.Y - single cellY
            let height00 = terrain.Heights[cellY * terrain.HeightResolution.X + cellX]
            let height10 = terrain.Heights[cellY * terrain.HeightResolution.X + inc cellX]
            let height01 = terrain.Heights[inc cellY * terrain.HeightResolution.X + cellX]
            let height11 = terrain.Heights[inc cellY * terrain.HeightResolution.X + inc cellX]
            let height =
                max
                    (if x > y
                     then height00 + (height10 - height00) * x + (height11 - height10) * y
                     else height00 + (height01 - height00) * y + (height11 - height01) * x)
                    (if x + y < 1.0f
                     then height00 + (height10 - height00) * x + (height01 - height00) * y
                     else height11 + (height01 - height11) * (1.0f - x) + (height10 - height11) * (1.0f - y))
            if eye.Y > height + Constants.Render.OcclusionHorizonEyeHeightMin then
                empty <- false

                // find each distance's block size, making blocks at least as wide as the cells of the coarsest level
                // of detail that may be used there once morphed onto the next level
                let cellSize = max spacing.X spacing.Y
                let eyeOffsetY = max (abs (eye.Y - terrain.LeastHeights[dec terrain.LeastHeights.Length][0])) (abs (eye.Y - bounds.Max.Y))
                let distanceFarthest =
                    max
                        (max (eye.X - bounds.Min.X) (bounds.Max.X - eye.X))
                        (max (eye.Z - bounds.Min.Z) (bounds.Max.Z - eye.Z)) * 1.4142136f
                let mutable i = 0
                while i < distances && distanceValues[i] <= distanceFarthest do
                    let distance = distanceValues[i]
                    let distanceMax = MathF.Sqrt (distance * distance + eyeOffsetY * eyeOffsetY) / cellSize
                    let mutable index = 0
                    while
                        index < dec terrain.LeastHeights.Length &&
                        Constants.Render.TerrainLevelRange * 0.5f * single (1 <<< inc index) < distanceMax do
                        index <- inc index
                    let least = terrain.LeastHeights[index]
                    let blockCells = 2 <<< index
                    let blockCounts = TerrainHeights.getBlockCounts terrain.HeightResolution index
                    let blockScale = v2 (1.0f / (spacing.X * single blockCells)) (1.0f / (spacing.Y * single blockCells))
                    let eyeBlock = v2 ((eye.X - bounds.Min.X) * blockScale.X) ((eye.Z - bounds.Min.Z) * blockScale.Y)
                    let blockMax = v2 (single cells.X / single blockCells) (single cells.Y / single blockCells)

                    // find how steeply terrain rises to the distance in each direction, along a line between where the
                    // direction starts and finishes
                    let mutable start = eyeBlock + directionStarts[0] * distance * blockScale
                    for j in 0 .. dec directions do
                        let finish = eyeBlock + directionStarts[inc j] * distance * blockScale
                        let lineMin = Vector2.Min (start, finish)
                        let lineMax = Vector2.Max (start, finish)
                        if lineMin.X >= 0.0f && lineMin.Y >= 0.0f && lineMax.X <= blockMax.X && lineMax.Y <= blockMax.Y then
                            let mutable height = Single.MaxValue
                            for blockY in int lineMin.Y .. min (int lineMax.Y) (dec blockCounts.Y) do
                                for blockX in int lineMin.X .. min (int lineMax.X) (dec blockCounts.X) do
                                    height <- min height least[blockY * blockCounts.X + blockX]
                            let rise = height - eye.Y
                            let slope = if rise > 0.0f then rise / distance else rise / (distance * distanceLeast)
                            let slopeIndex = j * distances + i
                            slopes[slopeIndex] <- max slopes[slopeIndex] slope
                        start <- finish
                    i <- inc i

    /// Finish adding terrains, after which hidden bounds may be found.
    member this.Finish () =
        if not empty then
            for j in 0 .. dec directions do
                for i in j * distances + 1 .. dec ((inc j) * distances) do
                    slopes[i] <- max slopes[i] slopes[dec i]

    /// Check that bounds are entirely hidden behind terrain.
    member this.IsOccluded (bounds : Box3) =
        if empty then false
        else

            // find the least and greatest distances to the bounds
            let xMin = bounds.Min.X - eye.X
            let xMax = bounds.Max.X - eye.X
            let zMin = bounds.Min.Z - eye.Z
            let zMax = bounds.Max.Z - eye.Z
            let xNear = if xMin > 0.0f then xMin elif xMax < 0.0f then -xMax else 0.0f
            let zNear = if zMin > 0.0f then zMin elif zMax < 0.0f then -zMax else 0.0f
            let nearSquared = xNear * xNear + zNear * zNear
            if nearSquared <= distanceValues[0] * distanceValues[0] then false
            else

                // find the slope to the top of the bounds and the last distance that comes before them
                let near = MathF.Sqrt nearSquared
                let rise = bounds.Max.Y - eye.Y
                let slope =
                    if rise > 0.0f then rise / near
                    else
                        let xFar = max (abs xMin) (abs xMax)
                        let zFar = max (abs zMin) (abs zMax)
                        rise / MathF.Sqrt (xFar * xFar + zFar * zFar)
                let mutable low = 0
                let mutable high = distances
                while high - low > 1 do
                    let middle = (low + high) / 2
                    if distanceValues[middle] <= near then low <- middle else high <- middle

                // find the directions that the bounds span, each corner's relative to the first's
                let first = getDirection xMin zMin
                let mutable spanMin = 0.0f
                let mutable spanMax = 0.0f
                for i in 1 .. 3 do
                    let offset = getDirection (if i &&& 1 = 0 then xMin else xMax) (if i &&& 2 = 0 then zMin else zMax) - first
                    let offset = if offset > 2.0f then offset - 4.0f elif offset < -2.0f then offset + 4.0f else offset
                    spanMin <- min spanMin offset
                    spanMax <- max spanMax offset

                // check that the horizon is above the bounds in all of those directions
                let scalar = single directions * 0.25f
                let start = int (MathF.Floor ((first + spanMin) * scalar - Constants.Render.OcclusionHorizonDirectionTolerance))
                let finish = int (MathF.Floor ((first + spanMax) * scalar + Constants.Render.OcclusionHorizonDirectionTolerance))
                let slopeMax = slope + Constants.Render.OcclusionHorizonSlopeTolerance
                let mutable occluded = true
                let mutable i = start
                while occluded && i <= finish do
                    let direction = ((i % directions) + directions) % directions
                    if slopes[direction * distances + low] <= slopeMax then occluded <- false
                    i <- inc i
                occluded
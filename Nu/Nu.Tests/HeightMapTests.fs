// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.IO
open System.Numerics
open NUnit.Framework
open Prime
open Nu

module HeightMapTests =

    let [<Test>] ``Raw heights respect byte order and row order.`` () =
        let path = Path.GetTempFileName ()
        try
            File.WriteAllBytes (path, [|0uy; 0uy; 1uy; 0uy; 0uy; 1uy; 255uy; 255uy|])
            let check order second third =
                let map = RawHeightMap { Resolution = v2i 2 2; RawFormat = RawUInt16 order; RawAsset = Assets.Default.HeightMap }
                match HeightMap.tryGetMetadata (fun _ -> Some path) (box3 v3Zero v3One) v2One map with
                | ValueSome data ->
                    Assert.Equal ([|0f; second / single UInt16.MaxValue; third / single UInt16.MaxValue; 1f|], data.HeightsNormalized)
                    let struct (position, texCoords) = data.PositionsAndTexCoordses[3]
                    Assert.Equal (v3One, position)
                    Assert.Equal (v2 0.5f 0.5f, texCoords)
                | ValueNone -> Assert.Fail "Expected a valid height map."
            check LittleEndian 1f 256f
            check BigEndian 256f 1f
        finally File.Delete path

    let [<Test>] ``Truncated or invalid raw height maps are ignored.`` () =
        let path = Path.GetTempFileName ()
        try
            File.WriteAllBytes (path, [|0uy; 1uy|])
            for resolution in [v2i 2 2; v2i 1 1; v2i Int32.MaxValue Int32.MaxValue] do
                let map = RawHeightMap { Resolution = resolution; RawFormat = RawUInt16 LittleEndian; RawAsset = Assets.Default.HeightMap }
                let result = HeightMap.tryGetMetadata (fun _ -> Some path) (box3 v3Zero v3One) v2One map
                Assert.IsTrue result.IsNone
        finally File.Delete path
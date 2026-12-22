// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System.Numerics
open NUnit.Framework
open Nu

module StaticGeometryTests =

    let [<Test>] ``CPU geometry keeps only the populated vertices and owns its data after upload storage is reused.`` () =
        let mesh = Assimp.Mesh ()
        mesh.Vertices.Add (Assimp.Vector3D (1f, 2f, 3f))
        mesh.Vertices.Add (Assimp.Vector3D (4f, 5f, 6f))
        mesh.Vertices.Add (Assimp.Vector3D (7f, 8f, 9f))
        let indices = [|0; 1; 2|]
        let create () = Vulkan.PhysicallyBased.createPhysicallyBasedStaticGeometryFromMesh indices mesh None
        let first = create ()
        mesh.Vertices[0] <- Assimp.Vector3D (10f, 11f, 12f)
        indices[0] <- 2
        let second = create ()
        Assert.Equal (3, first.Vertices.Length)
        Assert.Equal (v3 1f 2f 3f, first.Vertices[0])
        Assert.Equal (v3 10f 11f 12f, second.Vertices[0])
        Assert.Equal (0, first.Indices[0])
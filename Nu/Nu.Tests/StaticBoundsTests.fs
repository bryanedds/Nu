// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System.Numerics
open NUnit.Framework
open Nu

module StaticBoundsTests =

    let [<Test>] ``Static bounds exclude the origin when the mesh lies away from it.`` () =
        let mesh = Assimp.Mesh ()
        mesh.Vertices.Add (Assimp.Vector3D (3f, -8f, 5f))
        mesh.Vertices.Add (Assimp.Vector3D (5f, -4f, 1f))
        mesh.Vertices.Add (Assimp.Vector3D (4f, -6f, 3f))
        let (_, _, bounds) = Vulkan.PhysicallyBased.createPhysicallyBasedStaticMesh [|0; 1; 2|] mesh
        Assert.Equal (v3 3f (-8f) 1f, bounds.Min)
        Assert.Equal (v3 2f 4f 4f, bounds.Size)

    let [<Test>] ``An empty static mesh has zero bounds.`` () =
        let (_, _, bounds) = Vulkan.PhysicallyBased.createPhysicallyBasedStaticMesh Array.empty<int> (Assimp.Mesh ())
        Assert.Equal (v3Zero, bounds.Min)
        Assert.Equal (v3Zero, bounds.Size)
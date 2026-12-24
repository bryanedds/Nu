// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.Collections.Generic
open System.Numerics
open NUnit.Framework
open Prime
open Nu
open Nu.Tests
module OctreeTests =

    type [<CustomEquality; NoComparison>] TestElement = 
        { Id : int
          Name : string }

        override this.Equals(other) = 
            match other with 
            | :? TestElement as e -> this.Id = e.Id 
            | _ -> false

        override this.GetHashCode () =
            this.Id.GetHashCode ()

    let makeTestElement id name =
        { Id = id; Name = name }
    
    let makeTestOctelement id name static_ visibleInView castShadow presence bounds =
        let element = makeTestElement id name
        Octelement.make static_ visibleInView castShadow presence bounds element

    // Helper to create a standard test tree
    let makeTestTree depth size =
        Octree.make<TestElement> depth (v3 size size size)

    // Helper to collect elements from HashSet into list for easier testing
    let collectElements (set: TestElement Octelement HashSet) =
        set |> Seq.toList |> List.sortBy (fun e -> e.Entry.Id)

    // Helper to create test frustum
    let makeTestFrustum() =
        let view = Matrix4x4.CreateLookAt (v3 0.0f 0.0f 10.0f, v3 0.0f 0.0f 0.0f, v3 0.0f 1.0f 0.0f)
        let projection = Matrix4x4.CreatePerspectiveFieldOfView (MathF.PI / 4.0f, 1.0f, 1.0f, 100.0f)
        Frustum (view * projection)

    [<Test>]
    let ``Octree creation with valid parameters succeeds`` () =
        let tree = makeTestTree 3 16.0f
        Assert.Equal (3, Octree.getDepth tree)
        let bounds = Octree.getBounds tree
        Assert.Equal (v3 16.0f 16.0f 16.0f, bounds.Size)

    [<Test>]
    let ``Octree creation with power of two size succeeds`` () =
        let tree = Octree.make<TestElement> 4 (v3 32.0f 64.0f 128.0f)
        Assert.Equal (4, Octree.getDepth tree)
        let bounds = Octree.getBounds tree
        Assert.Equal (v3 32.0f 64.0f 128.0f, bounds.Size)

    [<Test>]
    let ``Octree creation with non-power-of-two size fails`` () =
        Assert.Throws<Exception> (fun () -> 
            Octree.make<TestElement> 3 (v3 15.0f 15.0f 15.0f) |> ignore) |> ignore

    [<Test>]
    let ``Octree leaf size calculation is correct`` () =
        let tree = makeTestTree 3 16.0f
        let leafSize = Octree.getLeafSize tree
        Assert.Equal (v3 2.0f 2.0f 2.0f, leafSize) // with depth 3, leaf size should be 16 / 2^3 = 2

    [<Test>]
    let ``Adding element to empty tree increases element count`` () =

        let tree = makeTestTree 3 16.0f
        let bounds = box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f)
        let element = makeTestOctelement 1 "test1" false true true Presence.Exterior bounds
        Octree.addElement Presence.Exterior bounds element tree
        
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (1, results.Count)

    [<Test>]
    let ``Adding multiple elements with different presence types`` () =
        
        let tree = makeTestTree 4 32.0f
        let element1 = makeTestOctelement 1 "exterior" false true true Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f))
        let element2 = makeTestOctelement 2 "interior" false true true Presence.Interior (box3 (v3 5.0f 5.0f 5.0f) (v3 2.0f 2.0f 2.0f))
        let element3 = makeTestOctelement 3 "omnipresent" false true true Presence.Omnipresent (box3 (v3 10.0f 10.0f 10.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f)) element1 tree
        Octree.addElement Presence.Interior (box3 (v3 5.0f 5.0f 5.0f) (v3 2.0f 2.0f 2.0f)) element2 tree
        Octree.addElement Presence.Omnipresent (box3 (v3 10.0f 10.0f 10.0f) (v3 1.0f 1.0f 1.0f)) element3 tree
        
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (3, results.Count)

    [<Test>]
    let ``Removing element from tree decreases element count`` () =
        
        // add then remove
        let tree = makeTestTree 3 16.0f
        let bounds = box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f)
        let element = makeTestOctelement 1 "test1" false true true Presence.Exterior bounds
        Octree.addElement Presence.Exterior bounds element tree
        Octree.removeElement Presence.Exterior bounds element tree
        
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (0, results.Count)

    [<Test>]
    let ``Updating element position works correctly`` () =
        
        // add element at initial position
        let tree = makeTestTree 4 32.0f
        let boundsOld = box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f)
        let boundsNew = box3 (v3 10.0f 10.0f 10.0f) (v3 2.0f 2.0f 2.0f)
        let element = makeTestOctelement 1 "moving" false true true Presence.Exterior boundsOld
        let elementNew = makeTestOctelement 1 "moving" false true true Presence.Exterior boundsNew
        Octree.addElement Presence.Exterior boundsOld element tree
        
        // update to new position
        Octree.updateElement Presence.Exterior boundsOld Presence.Exterior boundsNew elementNew tree
        
        // query at old position should return nothing
        let resultsOld = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 2.0f 2.0f 2.0f) resultsOld tree
        Assert.Equal (0, resultsOld.Count)
        
        // query at new position should return the element
        let resultsNew = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 11.0f 11.0f 11.0f) resultsNew tree
        Assert.Equal (1, resultsNew.Count)

    [<Test>]
    let ``Query at point returns correct elements`` () =
        
        let tree = makeTestTree 4 32.0f
        let element1 = makeTestOctelement 1 "at-origin" false true true Presence.Exterior (box3 (v3 -1.0f -1.0f -1.0f) (v3 2.0f 2.0f 2.0f))
        let element2 = makeTestOctelement 2 "far-away" false true true Presence.Exterior (box3 (v3 10.0f 10.0f 10.0f) (v3 2.0f 2.0f 2.0f))
        Octree.addElement Presence.Exterior (box3 (v3 -1.0f -1.0f -1.0f) (v3 2.0f 2.0f 2.0f)) element1 tree
        Octree.addElement Presence.Exterior (box3 (v3 10.0f 10.0f 10.0f) (v3 2.0f 2.0f 2.0f)) element2 tree
        
        // query at origin should return only first element
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 0.0f 0.0f 0.0f) results tree
        let elements = collectElements results
        Assert.Equal (1, elements.Length)
        Assert.Equal (1, elements[0].Entry.Id)

    [<Test>]
    let ``Query in bounds returns intersecting elements`` () =
        
        let tree = makeTestTree 4 32.0f
        let element1 = makeTestOctelement 1 "inside" false true true Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f))
        let element2 = makeTestOctelement 2 "outside" false true true Presence.Exterior (box3 (v3 20.0f 20.0f 20.0f) (v3 2.0f 2.0f 2.0f))
        let element3 = makeTestOctelement 3 "overlapping" false true true Presence.Exterior (box3 (v3 4.0f 4.0f 4.0f) (v3 2.0f 2.0f 2.0f))
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f)) element1 tree
        Octree.addElement Presence.Exterior (box3 (v3 12.0f 12.0f 12.0f) (v3 2.0f 2.0f 2.0f)) element2 tree
        Octree.addElement Presence.Exterior (box3 (v3 4.0f 4.0f 4.0f) (v3 2.0f 2.0f 2.0f)) element3 tree
        
        // query bounds that should intersect elements 1 and 3
        let queryBounds = box3 (v3 0.0f 0.0f 0.0f) (v3 5.0f 5.0f 5.0f)
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInBounds tautology queryBounds results tree
        let elements = collectElements results
        Assert.Equal (2, elements.Length)
        Assert.Equal (1, elements[0].Entry.Id)
        Assert.Equal (3, elements[1].Entry.Id)

    [<Test>]
    let ``Query in ray returns intersecting elements`` () =

        // create elements in relation to a ray going right from the origin
        let tree = makeTestTree 4 32.0f
        let boundsNear = box3 (v3 2.0f -1.0f -1.0f) (v3Dup 2.0f)
        let boundsFar = box3 (v3 10.0f -1.0f -1.0f) (v3Dup 2.0f)
        let boundsBehind = box3 (v3 -6.0f -1.0f -1.0f) (v3Dup 2.0f)
        let boundsBeside = box3 (v3 6.0f 4.0f 4.0f) (v3Dup 2.0f)
        let boundsOutside = box3 (v3 100.0f -1.0f -1.0f) (v3Dup 2.0f) // held by the ubiquitous fallback
        let boundsOutsideBeside = box3 (v3 100.0f 4.0f 4.0f) (v3Dup 2.0f) // held by the ubiquitous fallback
        Octree.addElement Presence.Exterior boundsNear (makeTestOctelement 1 "near" false true true Presence.Exterior boundsNear) tree
        Octree.addElement Presence.Exterior boundsFar (makeTestOctelement 2 "far" false true true Presence.Exterior boundsFar) tree
        Octree.addElement Presence.Exterior boundsBehind (makeTestOctelement 3 "behind" false true true Presence.Exterior boundsBehind) tree
        Octree.addElement Presence.Exterior boundsBeside (makeTestOctelement 4 "beside" false true true Presence.Exterior boundsBeside) tree
        Octree.addElement Presence.Exterior boundsOutside (makeTestOctelement 5 "outside" false true true Presence.Exterior boundsOutside) tree
        Octree.addElement Presence.Exterior boundsOutsideBeside (makeTestOctelement 6 "outside-beside" false true true Presence.Exterior boundsOutsideBeside) tree
        Octree.addElement Presence.Omnipresent boundsBeside (makeTestOctelement 7 "omnipresent" false true true Presence.Omnipresent boundsBeside) tree

        // query ray that should intersect elements 1, 2, and 5, with element 7 being found everywhere
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInRay tautology (ray3 v3Zero v3Right) results tree
        let ids = collectElements results |> List.map (fun element -> element.Entry.Id)
        Assert.Equal<int list> ([1; 2; 5; 7], ids)

    [<Test>]
    let ``Query in frustum returns intersecting elements`` () =
        
        let tree = makeTestTree 5 64.0f
        let element1 = makeTestOctelement 1 "in-frustum" false true true Presence.Exterior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f))
        let element2 = makeTestOctelement 2 "out-of-frustum" false true true Presence.Exterior (box3 (v3 50.0f 50.0f 50.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Exterior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f)) element1 tree
        Octree.addElement Presence.Exterior (box3 (v3 50.0f 50.0f 50.0f) (v3 1.0f 1.0f 1.0f)) element2 tree
        
        let frustum = makeTestFrustum()
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInFrustum tautology frustum results tree
        let elements = collectElements results
        Assert.True (elements.Length >= 1) // should contain at least the element near origin

    [<Test>]
    let ``Query in view box returns only visible elements`` () =

        let tree = makeTestTree 4 32.0f
        let element1 = makeTestOctelement 1 "visible" false true true Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f))
        let element2 = makeTestOctelement 2 "invisible" false false true Presence.Exterior (box3 (v3 3.0f 3.0f 3.0f) (v3 2.0f 2.0f 2.0f))
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 2.0f 2.0f 2.0f)) element1 tree
        Octree.addElement Presence.Exterior (box3 (v3 3.0f 3.0f 3.0f) (v3 2.0f 2.0f 2.0f)) element2 tree
        
        let queryBox = box3 (v3 0.0f 0.0f 0.0f) (v3 6.0f 6.0f 6.0f)
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInBounds _.VisibleInView queryBox results tree
        let elements = collectElements results
        Assert.Equal (1, elements.Length)
        Assert.Equal (1, elements[0].Entry.Id)

    [<Test>]
    let ``Query elements in view with frustums`` () =

        let tree = makeTestTree 5 64.0f
        let interiorElement = makeTestOctelement 1 "interior" false true true Presence.Interior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f))
        let exteriorElement = makeTestOctelement 2 "exterior" false true true Presence.Exterior (box3 (v3 2.0f 2.0f 2.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Interior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f)) interiorElement tree
        Octree.addElement Presence.Exterior (box3 (v3 2.0f 2.0f 2.0f) (v3 1.0f 1.0f 1.0f)) exteriorElement tree
        
        let frustumInterior = makeTestFrustum()
        let frustumExterior = makeTestFrustum()
        
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInFrustum (Octelement.visibleInView true false) frustumInterior results tree
        Octree.getElementsInFrustum (Octelement.visibleInView false true) frustumExterior results tree
        Assert.True (results.Count >= 1) // should find elements in view

    [<Test>]
    let ``Omnipresent elements appear in all queries`` () =

        let tree = makeTestTree 4 32.0f
        let element = makeTestOctelement 1 "omnipresent" false true true Presence.Omnipresent (box3 (v3 100.0f 100.0f 100.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Omnipresent (box3 (v3 100.0f 100.0f 100.0f) (v3 1.0f 1.0f 1.0f)) element tree
        
        // query at different locations should all return the omnipresent element
        let locations = [v3 0.0f 0.0f 0.0f; v3 15.0f 15.0f 15.0f; v3 -10.0f -10.0f -10.0f]
        for location in locations do
            let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
            Octree.getElementsAtPoint tautology location results tree
            Assert.Equal (1, results.Count)

    [<Test>]
    let ``Large elements go to ubiquitous fallback`` () =

        // create element larger than the magnitude threshold
        let tree = makeTestTree 4 32.0f
        let largeBounds = box3 (v3 0.0f 0.0f 0.0f) (v3 1000.0f 1000.0f 1000.0f)
        let element = makeTestOctelement 1 "large" false true true Presence.Exterior largeBounds
        Octree.addElement Presence.Exterior largeBounds element tree
        
        // should still be queryable
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 500.0f 500.0f 500.0f) results tree
        Assert.Equal (1, results.Count)

    [<Test>]
    let ``Elements outside tree bounds go to ubiquitous fallback`` () =

        // create element outside tree bounds
        let tree = makeTestTree 3 16.0f
        let bounds = Octree.getBounds tree
        let outsideBounds = box3 (v3 (bounds.Max.X + 10.0f) (bounds.Max.Y + 10.0f) (bounds.Max.Z + 10.0f)) (v3 2.0f 2.0f 2.0f)
        let element = makeTestOctelement 1 "outside" false true true Presence.Exterior outsideBounds
        Octree.addElement Presence.Exterior outsideBounds element tree
        
        // should still be queryable
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (1, results.Count)

    [<Test>]
    let ``Shadow casting query excludes non-shadow-casting elements`` () =

        let tree = makeTestTree 4 32.0f
        let caster = makeTestOctelement 1 "caster" false true true Presence.Exterior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f))
        let nonCaster = makeTestOctelement 2 "non-caster" false true false Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Exterior (box3 (v3 0.0f 0.0f 0.0f) (v3 1.0f 1.0f 1.0f)) caster tree
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)) nonCaster tree

        let queryBox = box3 (v3 -1.0f -1.0f -1.0f) (v3 5.0f 5.0f 5.0f)
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInBounds (fun element -> element.CastShadow && Octelement.visibleInView true true element) queryBox results tree
        let elements = collectElements results
        Assert.Equal (1, elements.Length)
        Assert.Equal (1, elements[0].Entry.Id)

    [<Test>]
    let ``Elements crossing tree bounds are found on both sides`` () =

        // create an element that crosses the right side of the tree, which is at 17
        let tree = makeTestTree 4 32.0f
        let boundsCrossing = box3 (v3 14.0f -1.0f -1.0f) (v3Dup 6.0f)
        let boundsInside = box3 (v3 2.0f -1.0f -1.0f) (v3Dup 6.0f)
        let boundsOutside = box3 (v3 24.0f -1.0f -1.0f) (v3Dup 6.0f)
        let pointInside = v3 15.0f 1.0f 1.0f
        let pointOutside = v3 19.0f 1.0f 1.0f
        let element = makeTestOctelement 1 "crossing" false true true Presence.Exterior boundsCrossing
        Octree.addElement Presence.Exterior boundsCrossing element tree

        // query each side of the element
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology pointInside results tree
        Assert.Equal (1, results.Count)
        results.Clear ()
        Octree.getElementsAtPoint tautology pointOutside results tree
        Assert.Equal (1, results.Count)
        results.Clear ()
        Octree.getElementsInBounds tautology (box3 pointOutside (v3Dup 0.5f)) results tree
        Assert.Equal (1, results.Count)
        results.Clear ()
        Octree.getElementsInRay tautology (ray3 pointOutside v3Up) results tree
        Assert.Equal (1, results.Count)

        // move element inside, back across, and then outside, making sure it's only ever found where it is
        let elementInside = makeTestOctelement 1 "crossing" false true true Presence.Exterior boundsInside
        Octree.updateElement Presence.Exterior boundsCrossing Presence.Exterior boundsInside elementInside tree
        results.Clear ()
        Octree.getElementsAtPoint tautology pointInside results tree
        Octree.getElementsAtPoint tautology pointOutside results tree
        Assert.Equal (0, results.Count)
        Octree.updateElement Presence.Exterior boundsInside Presence.Exterior boundsCrossing element tree
        Octree.getElementsAtPoint tautology pointOutside results tree
        Assert.Equal (1, results.Count)
        let elementOutside = makeTestOctelement 1 "crossing" false true true Presence.Exterior boundsOutside
        Octree.updateElement Presence.Exterior boundsCrossing Presence.Exterior boundsOutside elementOutside tree
        results.Clear ()
        Octree.getElementsAtPoint tautology pointInside results tree
        Octree.getElementsAtPoint tautology pointOutside results tree
        Assert.Equal (0, results.Count)

        // move element back across and then remove it, making sure it's gone from everywhere
        Octree.updateElement Presence.Exterior boundsOutside Presence.Exterior boundsCrossing element tree
        Octree.removeElement Presence.Exterior boundsCrossing element tree
        Octree.getElements tautology results tree
        Assert.Equal (0, results.Count)

    [<Test>]
    let ``Clear removes all elements`` () =
        
        // add multiple elements with different presences
        let tree = makeTestTree 4 32.0f
        let regular = makeTestOctelement 1 "regular" false true true Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f))
        let second = makeTestOctelement 2 "second" false true true Presence.Exterior (box3 (v3 2.0f 2.0f 2.0f) (v3 1.0f 1.0f 1.0f))
        let third = makeTestOctelement 3 "third" false true true Presence.Exterior (box3 (v3 3.0f 3.0f 3.0f) (v3 1.0f 1.0f 1.0f))
        let omnipresent = makeTestOctelement 4 "omnipresent" false true true Presence.Omnipresent (box3 (v3 4.0f 4.0f 4.0f) (v3 1.0f 1.0f 1.0f))
        
        // add elements to tree
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)) regular tree
        Octree.addElement Presence.Exterior (box3 (v3 2.0f 2.0f 2.0f) (v3 1.0f 1.0f 1.0f)) second tree
        Octree.addElement Presence.Exterior (box3 (v3 3.0f 3.0f 3.0f) (v3 1.0f 1.0f 1.0f)) third tree
        Octree.addElement Presence.Omnipresent (box3 (v3 4.0f 4.0f 4.0f) (v3 1.0f 1.0f 1.0f)) omnipresent tree
        
        // verify elements were added
        let resultsBefore = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology resultsBefore tree
        Assert.Equal (4, resultsBefore.Count)
        
        // clear tree
        Octree.clear tree
        
        // verify all elements removed
        let resultsAfter = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology resultsAfter tree
        Assert.Equal (0, resultsAfter.Count)

    [<Test>]
    let ``Sweep removes unused nodes`` () =
        
        // add element to create internal structure
        let tree = makeTestTree 4 32.0f
        let element = makeTestOctelement 1 "temporary" false true true Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f))
        Octree.addElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)) element tree
        
        // remove element to leave empty nodes
        Octree.removeElement Presence.Exterior (box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)) element tree
        
        // sweep should clean up unused nodes (this is mostly to ensure it doesn't crash)
        Octree.sweep tree
        
        // tree should still be functional
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (0, results.Count)

    [<Test>]
    let ``Adding same element multiple times handles correctly`` () =
        
        // add same element multiple times
        let tree = makeTestTree 4 32.0f
        let bounds = box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)
        let element = makeTestOctelement 1 "duplicate" false true true Presence.Exterior bounds
        Octree.addElement Presence.Exterior bounds element tree
        Octree.addElement Presence.Exterior bounds element tree
        Octree.addElement Presence.Exterior bounds element tree
        
        // should only appear once in results
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (1, results.Count)

    [<Test>]
    let ``Removing non-existent element handles gracefully`` () =
        
        // remove element that was never added
        let tree = makeTestTree 4 32.0f
        let bounds = box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)
        let element = makeTestOctelement 1 "nonexistent" false true true Presence.Exterior bounds
        Octree.removeElement Presence.Exterior bounds element tree
        
        // tree should still be functional
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (0, results.Count)

    [<Test>]
    let ``Updating element presence type`` () =
        
        // add as exterior
        let tree = makeTestTree 4 32.0f
        let bounds = box3 (v3 1.0f 1.0f 1.0f) (v3 1.0f 1.0f 1.0f)
        let elementExterior = makeTestOctelement 1 "changing" false true true Presence.Exterior bounds
        let elementOmnipresent = makeTestOctelement 1 "changing" false true true Presence.Omnipresent bounds
        Octree.addElement Presence.Exterior bounds elementExterior tree
        
        // update to omnipresent
        Octree.updateElement Presence.Exterior bounds Presence.Omnipresent bounds elementOmnipresent tree
        
        // should now be queryable everywhere
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 100.0f 100.0f 100.0f) results tree
        Assert.Equal (1, results.Count)

    [<Test>]
    let ``Stress test with many elements`` () =
        
        // add many elements with various properties
        let tree = makeTestTree 6 64.0f
        let elementCount = 100
        for i in 1 .. elementCount do
            let x = (single i % 60.0f) - 30.0f
            let y = (single (i * 7) % 60.0f) - 30.0f
            let z = (single (i * 13) % 60.0f) - 30.0f
            let bounds = box3 (v3 x y z) (v3 1.0f 1.0f 1.0f)
            let presence = if i % 20 = 0 then Presence.Omnipresent else Presence.Exterior
            let element = makeTestOctelement i ("stress" + string i) false true true presence bounds
            Octree.addElement presence bounds element tree
        
        // verify all elements were added
        let results = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElements tautology results tree
        Assert.Equal (elementCount, results.Count)
        
        // test various spatial queries still work
        let pointResults = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsAtPoint tautology (v3 0.0f 0.0f 0.0f) pointResults tree
        Assert.True (pointResults.Count >= 1) // should find omnipresent elements at minimum
        
        let boundsResults = HashSet<TestElement Octelement> (OctelementEqualityComparer<TestElement> ())
        Octree.getElementsInBounds tautology (box3 (v3 -5.0f -5.0f -5.0f) (v3 10.0f 10.0f 10.0f)) boundsResults tree
        Assert.True (boundsResults.Count > 0)
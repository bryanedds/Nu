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

/// Masks for Quadelement flags.
module QuadelementMasks =

    // OPTIMIZATION: Quadelement flag bit-masks for performance.
    let [<Literal>] VisibleInViewMask = 0b0001u
    let [<Literal>] StaticInPlayMask =  0b0010u

// NOTE: opening this in order to make the Quadelement property implementations reasonably succinct.
open QuadelementMasks

/// Quadelement abstract data type module.
[<RequireQualifiedAccess>]
module Quadelement =

    /// An element in an quadtree.
    /// NOTE: we intentionally use incomplete equality semantics here so these can be stored in a HashSet.
    type [<CustomEquality; NoComparison; Struct>] Quadelement<'e when 'e : equality> = 
        private
            { HashCode_ : int // OPTIMIZATION: cache hash code to increase look-up speed.
              Flags_ : uint
              Presence_ : Presence
              PresenceInPlay_ : Presence
              Bounds_ : Box2
              Entry_ : 'e }
        member this.VisibleInView = this.Flags_ &&& VisibleInViewMask <> 0u
        member this.StaticInPlay = this.Flags_ &&& StaticInPlayMask <> 0u
        member this.Presence = this.Presence_
        member this.PresenceInPlay = this.PresenceInPlay_
        member this.Bounds = this.Bounds_
        member this.Entry = this.Entry_
        override this.GetHashCode () = this.HashCode_
        override this.Equals that = match that with :? Quadelement<'e> as that -> this.Entry_.Equals that.Entry_ | _ -> false
        static member make visibleInView staticInPlay presence presenceInPlay bounds (entry : 'e) =
            let hashCode = entry.GetHashCode ()
            let flags =
                (if visibleInView then VisibleInViewMask else 0u) |||
                (if staticInPlay then StaticInPlayMask else 0u)
            { HashCode_ = hashCode; Flags_ = flags; Presence_ = presence; PresenceInPlay_ = presenceInPlay; Bounds_ = bounds; Entry_ = entry }

/// An element in a quadree.
type Quadelement<'e when 'e : equality> = Quadelement.Quadelement<'e>

/// Equality compares two quadelements.
type QuadelementEqualityComparer<'e when 'e : equality> () =
    interface 'e Quadelement IEqualityComparer with
        member this.Equals (left, right) = left.Entry = right.Entry // OPTIMIZATION: inline equality to avoid allocation.
        member this.GetHashCode element = element.GetHashCode ()

[<RequireQualifiedAccess>]
module internal Quadnode =

    type [<Struct>] internal Quadchildren<'e when 'e : equality> =
        | NoChildren
        | NodeChildren of NodeChildren : 'e Quadnode array
        | ElementChildren of ElementChildren : 'e Quadelement HashSet

    and internal Quadnode<'e when 'e : equality> =
        private
            { mutable ElementsCount_ : int // OPTIMIZATION: keeps track of total contained elements in order to get an early-out on queries.
              Id_ : uint64
              Depth_ : int
              Bounds_ : Box2
              mutable Children_ : 'e Quadchildren
              Comparer_ : 'e QuadelementEqualityComparer
              Leaves_ : Dictionary<Vector2, 'e Quadnode> }

        override this.ToString () = ""
        member this.Id = this.Id_

    let internal makeChildren<'e when 'e : equality> node =
        let childSize = node.Bounds_.Size * 0.5f
        let childDepth = dec node.Depth_
        if childDepth > 0 then
            let (nodeChildren : 'e Quadnode array) =
                [|for i in 0 .. dec 4 do
                    let childPosition = v2 node.Bounds_.Min.X node.Bounds_.Min.Y + v2 (childSize.X * single (i % 2)) (childSize.Y * single (i / 2))
                    let childBounds = box2 childPosition childSize
                    let child =
                        { ElementsCount_ = 0
                          Id_ = Gen.id64
                          Depth_ = childDepth
                          Bounds_ = childBounds
                          Children_ = NoChildren
                          Comparer_ = node.Comparer_
                          Leaves_ = node.Leaves_ }
                    if childDepth = 1 then node.Leaves_.Add (childBounds.Min, child)
                    child|]
            NodeChildren nodeChildren
        else
            let children = HashSet<'e Quadelement> node.Comparer_
            ElementChildren children

    let internal atPoint (point : Vector2) (node : 'e Quadnode) =
        node.Bounds_.Intersects point

    let internal isIntersectingBounds (bounds : Box2) (node : 'e Quadnode) =
        node.Bounds_.Intersects bounds

    let inline internal containsBoundsExclusive (bounds : Box2) (node : 'e Quadnode) =
        node.Bounds_.ContainsExclusive bounds = ContainmentType.Contains

    let rec internal addElement bounds (element : 'e Quadelement inref) (node : 'e Quadnode) : int =
        let delta =
            if isIntersectingBounds bounds node then
                match node.Children_ with
                | NoChildren ->
                    node.Children_ <- makeChildren node
                    addElement bounds &element node
                | NodeChildren nodes ->
                    let mutable delta = 0
                    for i in 0 .. dec nodes.Length do
                        let node = nodes[i]
                        delta <- delta + addElement bounds &element node
                    delta
                | ElementChildren elements ->
                    let removed = elements.Remove element
                    let added = elements.Add element
                    if removed
                    then (if not added then -1 else 0)
                    else (if not added then 0 else 1)
            else 0
        node.ElementsCount_ <- node.ElementsCount_ + delta
        delta

    let rec internal removeElement bounds (element : 'e Quadelement inref) (node : 'e Quadnode) =
        let delta =
            if isIntersectingBounds bounds node then
                match node.Children_ with
                | NoChildren ->
                    0
                | NodeChildren nodes ->
                    let mutable delta = 0
                    for i in 0 .. dec nodes.Length do
                        let node = nodes[i]
                        delta <- delta + removeElement bounds &element node
                    delta
                | ElementChildren elements ->
                    if elements.Remove element then -1 else 0
            else 0
        node.ElementsCount_ <- node.ElementsCount_ + delta
        delta

    let rec internal updateElement boundsOld boundsNew (element : 'e Quadelement inref) (node : 'e Quadnode) =
        let delta =
            match node.Children_ with
            | NoChildren ->
                if isIntersectingBounds boundsOld node || isIntersectingBounds boundsNew node then
                    node.Children_ <- makeChildren node
                    updateElement boundsOld boundsNew &element node
                else 0
            | NodeChildren nodes ->
                let mutable delta = 0
                for i in 0 .. dec nodes.Length do
                    let node = nodes[i]
                    if isIntersectingBounds boundsOld node || isIntersectingBounds boundsNew node then
                        delta <- delta + updateElement boundsOld boundsNew &element node
                delta
            | ElementChildren elements ->
                if isIntersectingBounds boundsNew node then
                    let removed = elements.Remove element
                    let added = elements.Add element
                    if removed
                    then (if not added then -1 else 0)
                    else (if not added then 0 else 1)
                elif isIntersectingBounds boundsOld node then
                    if elements.Remove element then -1 else 0
                else 0
        node.ElementsCount_ <- node.ElementsCount_ + delta
        delta

    let rec internal clearElements node =
        node.ElementsCount_ <- 0
        match node.Children_ with
        | NoChildren ->
            ()
        | NodeChildren nodes ->
            for i in 0 .. dec nodes.Length do
                let node = &nodes[i]
                clearElements node
        | ElementChildren children ->
            children.Clear ()

    let rec internal getElementsAtPoint (predicate : 'e Quadelement -> bool) point (set : 'e Quadelement HashSet) (node : 'e Quadnode) =
        match node.Children_ with
        | NoChildren ->
            ()
        | NodeChildren nodes ->
            for i in 0 .. dec nodes.Length do
                let node = &nodes[i]
                if node.ElementsCount_ > 0 && atPoint point node then
                    getElementsAtPoint predicate point set node
        | ElementChildren elements ->
            for element in elements do
                if predicate element then
                    let bounds = element.Bounds
                    if bounds.Intersects point then
                        set.Add element |> ignore<bool>

    let rec internal getElementsInBounds (predicate : 'e Quadelement -> bool) bounds (set : 'e Quadelement HashSet) (node : 'e Quadnode) =
        match node.Children_ with
        | NoChildren ->
            ()
        | NodeChildren nodes ->
            for i in 0 .. dec nodes.Length do
                let node = &nodes[i]
                if node.ElementsCount_ > 0 && isIntersectingBounds bounds node then
                    getElementsInBounds predicate bounds set node
        | ElementChildren elements ->
            for element in elements do
                if predicate element && bounds.Intersects element.Bounds then
                    set.Add element |> ignore<bool>

    let rec internal getElements (predicate : 'e Quadelement -> bool) (set : 'e Quadelement HashSet) (node : 'e Quadnode) =
        match node.Children_ with
        | NoChildren ->
            ()
        | NodeChildren nodes ->
            for i in 0 .. dec nodes.Length do
                let node = &nodes[i]
                if node.ElementsCount_ > 0 then
                    getElements predicate set node
        | ElementChildren elements ->
            for element in elements do
                if predicate element then
                    set.Add element |> ignore<bool>

    let rec internal sweep (node : 'e Quadnode) =
        if node.ElementsCount_ = 0 then
            match node.Children_ with
            | NoChildren ->
                ()
            | NodeChildren nodes ->
                for i in 0 .. dec nodes.Length do
                    let node = &nodes[i]
                    sweep node
            | ElementChildren _ ->
                node.Leaves_.Remove node.Bounds_.Min |> ignore<bool>
            node.Children_ <- NoChildren

    let internal make<'e when 'e : equality> comparer depth (bounds : Box2) (leaves : Dictionary<Vector2, 'e Quadnode>) : 'e Quadnode =
        if depth < 1 then failwith "Invalid depth for Quadnode. Expected value of at least 1."
        let node =
            { ElementsCount_ = 0
              Id_ = Gen.id64
              Depth_ = depth
              Bounds_ = bounds
              Children_ = NoChildren
              Comparer_ = comparer
              Leaves_ = leaves }
        node

type internal Quadnode<'e when 'e : equality> = Quadnode.Quadnode<'e>

/// Quadtree abstract data type module.
[<RequireQualifiedAccess>]
module Quadtree =

    /// A spatial structure that organizes elements on a 2d plane.
    type [<ReferenceEquality>] Quadtree<'e when 'e : equality> =
        private
            { Leaves : Dictionary<Vector2, 'e Quadnode>
              LeafSize : Vector2 // TODO: consider keeping the inverse of this to avoid divides.
              Ubiquitous : 'e Quadelement HashSet
              UbiquitousInPlayOnly : 'e Quadelement HashSet
              UbiquitousFallback : 'e Quadelement HashSet
              Node : 'e Quadnode
              Depth : int
              Bounds : Box2 }

    let private logOutOfBounds (element : 'e Quadelement) (tree : 'e Quadtree) =
        Log.warnOnce
            ("Element " + scstring element.Entry +
             " went out of spatial bounds " + scstring tree.Bounds +
             " and thereby added to ubiquitous fallback.")

    let private tryFindLeafFast (bounds : Box2) tree : 'e Quadnode option =
        let offset = -tree.Bounds.Min // use offset to bring div ops into positive space
        let divs = (bounds.Min + offset) / tree.LeafSize
        let evens = v2 (divs.X |> int |> single) (divs.Y |> int |> single)
        let leafKey = evens * tree.LeafSize - offset
        match tree.Leaves.TryGetValue leafKey with
        | (true, leaf) when Quadnode.containsBoundsExclusive bounds leaf -> Some leaf
        | (_, _) -> None

    /// Add an element with the given presence and bounds to the tree.
    let addElement (presence : Presence) (presenceInPlay : Presence) bounds element tree =

        // add to ubiquitous when appropriate
        let ubiquitous = presence.IsOmnipresent
        if ubiquitous then
            tree.Ubiquitous.Remove element |> ignore<bool>
            tree.Ubiquitous.Add element |> ignore<bool>

        // add to ubiquitous-in-play-only when appropriate
        let ubiquitousInPlayOnly =
            not presence.IsOmnipresent &&
            presenceInPlay.IsOmnipresent
        if ubiquitousInPlayOnly then
            tree.UbiquitousInPlayOnly.Remove element |> ignore<bool>
            tree.UbiquitousInPlayOnly.Add element |> ignore<bool>

        // add to node tree or ubiquitous fallback
        let outOfBounds = not (Quadnode.isIntersectingBounds bounds tree.Node)
        let tooLargeForNode = bounds.Size.Magnitude >= Constants.Engine.QuadtreeElementMagnitudeMax
        let inNode = not outOfBounds && not tooLargeForNode && not presence.IsOmnipresent
        if inNode then
            Quadnode.addElement bounds &element tree.Node |> ignore<int>
        else
            tree.UbiquitousFallback.Remove element |> ignore<bool>
            tree.UbiquitousFallback.Add element |> ignore<bool>

    /// Remove an element with the given presence and bounds from the tree.
    let removeElement (presence : Presence) (presenceInPlay : Presence) bounds element tree =

        // remove from ubiquitous when appropriate
        let ubiquitous = presence.IsOmnipresent
        if ubiquitous then
            tree.Ubiquitous.Remove element |> ignore<bool>

        // remove from ubiquitous-in-play-only when appropriate
        let ubiquitousInPlayOnly =
            not presence.IsOmnipresent &&
            presenceInPlay.IsOmnipresent
        if ubiquitousInPlayOnly then
            tree.UbiquitousInPlayOnly.Remove element |> ignore<bool>

        // remove from node tree or ubiquitous fallback
        let inNode =
            Quadnode.isIntersectingBounds bounds tree.Node &&
            bounds.Size.Magnitude < Constants.Engine.QuadtreeElementMagnitudeMax &&
            not presence.IsOmnipresent
        if inNode
        then Quadnode.removeElement bounds &element tree.Node |> ignore<int>
        else tree.UbiquitousFallback.Remove element |> ignore<bool>

    /// Update an existing element in the tree.
    let updateElement (presenceOld : Presence) (presenceInPlayOld : Presence) boundsOld (presenceNew : Presence) (presenceInPlayNew : Presence) boundsNew element tree =

        // update ubiquitous in play where appropriate
        let ubiquitousOld = presenceOld.IsOmnipresent
        let ubiquitousNew = presenceNew.IsOmnipresent
        if ubiquitousOld then tree.Ubiquitous.Remove element |> ignore<bool>
        if ubiquitousNew then tree.Ubiquitous.Add element |> ignore<bool>

        // update ubiquitous-in-play-only where appropriate
        let ubiquitousInPlayOnlyOld =
            not presenceOld.IsOmnipresent &&
            presenceInPlayOld.IsOmnipresent
        let ubiquitousInPlayOnlyNew =
            not presenceNew.IsOmnipresent &&
            presenceInPlayNew.IsOmnipresent
        if ubiquitousInPlayOnlyOld then tree.UbiquitousInPlayOnly.Remove element |> ignore<bool>
        if ubiquitousInPlayOnlyNew then tree.UbiquitousInPlayOnly.Add element |> ignore<bool>

        // update in node tree or ubiquitous fallback
        let wasOutOfBounds = not (Quadnode.isIntersectingBounds boundsOld tree.Node)
        let wasTooLargeForNode = boundsOld.Size.Magnitude >= Constants.Engine.QuadtreeElementMagnitudeMax
        let wasInNode = not wasOutOfBounds && not wasTooLargeForNode && not presenceOld.IsOmnipresent
        let isOutOfBounds = not (Quadnode.isIntersectingBounds boundsNew tree.Node)
        let isTooLargeForNode = boundsNew.Size.Magnitude >= Constants.Engine.QuadtreeElementMagnitudeMax
        let isInNode = not isOutOfBounds && not isTooLargeForNode && not presenceNew.IsOmnipresent
        if wasInNode then
            if isInNode then
                match tryFindLeafFast boundsOld tree with
                | Some leafOld ->
                    match tryFindLeafFast boundsNew tree with
                    | Some leafNew ->
                        if leafOld.Id = leafNew.Id
                        then Quadnode.updateElement boundsOld boundsNew &element leafNew |> ignore<int>
                        else Quadnode.updateElement boundsOld boundsNew &element tree.Node |> ignore<int>
                    | None -> Quadnode.updateElement boundsOld boundsNew &element tree.Node |> ignore<int>
                | None -> Quadnode.updateElement boundsOld boundsNew &element tree.Node |> ignore<int>
            else
                tree.UbiquitousFallback.Remove element |> ignore<bool>
                tree.UbiquitousFallback.Add element |> ignore<bool>
                Quadnode.removeElement boundsOld &element tree.Node |> ignore<int>
                if isOutOfBounds then logOutOfBounds element tree
        else
            if isInNode then
                tree.UbiquitousFallback.Remove element |> ignore<bool>
                Quadnode.addElement boundsNew &element tree.Node |> ignore<int>
            else
                tree.UbiquitousFallback.Remove element |> ignore<bool>
                tree.UbiquitousFallback.Add element |> ignore<bool>
                if isOutOfBounds then logOutOfBounds element tree

    /// Clear the contents of the tree.
    let clear tree =
        tree.Ubiquitous.Clear ()
        tree.UbiquitousInPlayOnly.Clear ()
        tree.UbiquitousFallback.Clear ()
        Quadnode.clearElements tree.Node

    /// Get the ubiquitous fallback elements that satisfy the predicate and are either omnipresent or intersected by a
    /// query. The fallback holds every omnipresent element as well as those out of bounds or too large for a node, the
    /// latter two of which are found only where the query intersects their bounds.
    let inline private getUbiquitousElements predicate ([<InlineIfLambda>] intersects : Box2 -> bool) (set : _ HashSet) tree =
        for ubiquitous in tree.UbiquitousFallback do
            let presence = ubiquitous.Presence
            if predicate ubiquitous && (presence.IsOmnipresent || intersects ubiquitous.Bounds) then
                set.Add ubiquitous |> ignore<bool>

    /// Get all of the elements in a tree at the given point that satisfy the predicate.
    let getElementsAtPoint predicate (point : Vector2) (set : _ HashSet) tree =
        getUbiquitousElements predicate (fun bounds -> bounds.Intersects point) set tree
        Quadnode.getElementsAtPoint predicate point set tree.Node

    /// Get all of the elements in a tree intersected by the given bounds that satisfy the predicate.
    let getElementsInBounds predicate (bounds : Box2) (set : _ HashSet) tree =
        getUbiquitousElements predicate (fun elementBounds -> elementBounds.Intersects bounds) set tree
        Quadnode.getElementsInBounds predicate bounds set tree.Node

    /// Get all of the elements in a tree that satisfy the predicate.
    let getElements predicate (set : _ HashSet) tree =
        getUbiquitousElements predicate (fun _ -> true) set tree
        Quadnode.getElements predicate set tree.Node

    /// Get all of the playing elements in a tree, being those ubiquitous in play, along with those intersected by the
    /// given play bounds that aren't static in play.
    let getElementsInPlay (bounds : Box2) (set : _ HashSet) tree =
        for ubiquitous in tree.Ubiquitous do
            set.Add ubiquitous |> ignore<bool>
        for ubiquitous in tree.UbiquitousInPlayOnly do
            set.Add ubiquitous |> ignore<bool>
        for ubiquitous in tree.UbiquitousFallback do
            if bounds.Intersects ubiquitous.Bounds then
                set.Add ubiquitous |> ignore<bool>
        Quadnode.getElementsInBounds (fun element -> not element.StaticInPlay) bounds set tree.Node

    /// Get the size of the tree's leaves.
    let getLeafSize tree =
        tree.LeafSize

    /// Get the depth of the tree.
    let getDepth tree =
        tree.Depth

    /// Get the bounds of the tree.
    let getBounds tree =
        tree.Bounds

    /// Remove all unused non-root nodes in the tree.
    let sweep tree =
        Quadnode.sweep tree.Node

    /// Create a Quadtree with the given depth and overall size.
    /// Size dimensions must be a power of two.
    let make<'e when 'e : equality> depth (size : Vector2) =
        if  not (Math.PowerOfTwo size.X) ||
            not (Math.PowerOfTwo size.Y) then
            failwith "Invalid size for Quadtree. Expected value whose components are a power of two."
        let leaves = dictPlus HashIdentity.Structural []
        let mutable leafSize = size
        for _ in 0 .. dec depth do leafSize <- leafSize * 0.5f
        let comparer = QuadelementEqualityComparer<'e> ()
        let min = size * -0.5f + leafSize * 0.5f // OPTIMIZATION: offset min by half leaf size to minimize margin hits at origin.
        let bounds = box2 min size
        { Leaves = leaves
          LeafSize = leafSize
          Ubiquitous = HashSet comparer
          UbiquitousInPlayOnly = HashSet comparer
          UbiquitousFallback = HashSet comparer
          Node = Quadnode.make<'e> comparer (inc depth) bounds leaves
          Depth = depth
          Bounds = bounds }

/// A spatial structure that organizes elements on a 2d plane.
type Quadtree<'e when 'e : equality> = Quadtree.Quadtree<'e>
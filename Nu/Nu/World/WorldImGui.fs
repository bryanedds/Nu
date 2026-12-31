// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections
open System.Collections.Generic
open System.ComponentModel
open System.Numerics
open System.Reflection
open FSharp.NativeInterop
open FSharp.Reflection
open DotRecast.Recast
open ImGuiNET
open Prime
#nowarn "52" // for use of Enumerate calls

/// ImGui functions for the world.
[<AutoOpen>]
module WorldImGui =

    type World with

        static member internal getImGui (world : World) =
            world.Subsystems.ImGui

        static member imGuiTryGetTextureId assetTag world =
            let rendererProcess = World.getRendererProcess world
            rendererProcess.TryGetImGuiTextureId assetTag

        /// Attempt to make a value of a type for the editor to start something new with - an option's contents as it's made
        /// Some, or an item added to a sequence - from the type's DefaultValueAttribute, else a default chosen for the editor,
        /// else the type's own default as Prime determines it.
        static member imGuiTryMakeDefaultValue (ty : Type) (context : EditContext) : obj option =
            match ty.TryGetDefaultValueFromAttribute () with
            | Some (:? string as valueStr) -> // NOTE: the attribute gives symbolic text.
                let converter = SymbolicConverter (false, None, ty, context.ToSymbolMemo, context.OfSymbolMemo)
                try Some (converter.ConvertFromString valueStr)
                with _ -> None
            | Some value ->
                Some value
            | None ->
                if ty = typeof<Color> then Some (colorOne :> obj)
                elif ty = typeof<Slide> then Some ({ IdlingTime = GameTime.zero; Destination = context.SelectedScreen } :> obj)
                elif ty = typeof<Image AssetTag> then Some (Assets.Default.Image :> obj)
                elif ty = typeof<Font AssetTag> then Some (Assets.Default.Font :> obj)
                elif ty = typeof<TileMap AssetTag> then Some (Assets.Default.TileMap :> obj)
                elif ty = typeof<CubeMap AssetTag> then Some (Assets.Default.SkyBoxMap :> obj)
                elif ty = typeof<Sound AssetTag> then Some (Assets.Default.Sound :> obj)
                elif ty = typeof<Song AssetTag> then Some (Assets.Default.Song :> obj)
                elif ty = typeof<StaticModel AssetTag> then Some (Assets.Default.StaticModel :> obj)
                elif ty = typeof<AnimatedModel AssetTag> then Some (Assets.Default.AnimatedModel :> obj)
                elif ty.IsGenericType && ty.GetGenericTypeDefinition () = typedefof<_ AssetTag> then
                    Some (Activator.CreateInstance (ty, [|""; ""|])) // an asset tag of any other kind
                elif ty = typeof<SoundDescriptor> then Some (SoundDescriptor.defaultDescriptor :> obj)
                elif ty = typeof<SongDescriptor> then Some (SongDescriptor.defaultDescriptor :> obj)
                elif ty.IsGenericType && ty.GetGenericTypeDefinition () = typedefof<_ Address> then
                    let makeFromStringFunction = ty.GetMethod ("makeFromString", BindingFlags.Static ||| BindingFlags.Public)
                    let makeFromStringFunctionGeneric = makeFromStringFunction.MakeGenericMethod ((ty.GetGenericArguments ())[0])
                    Some (makeFromStringFunctionGeneric.Invoke (null, [|"???"|]))
                elif ty = typeof<Entity> then Some (Nu.Entity (Array.add "???" context.SelectedGroup.Names) :> obj)
                elif FSharpType.isNullTrueValue ty then Some null
                else
                    try let converter = SymbolicConverter (false, None, ty, context.ToSymbolMemo, context.OfSymbolMemo)
                        match ty.TryGetDefaultValue () with
                        | Some (:? string as valueStr) when ty <> typeof<string> ->
                            Some (converter.ConvertFromString valueStr)
                        | Some value when not (isNull value) && ty.IsInstanceOfType value ->
                            if ty <> typeof<string> then converter.ConvertFromString (converter.ConvertToString value) |> ignore
                            Some value
                        | Some _ | None -> None
                    with _ -> None

        /// Render circles via ImGui in the current eye 2d space in the given color.
        static member imGuiCircles2d absolute (positions : Vector2 seq) radius filled (color : Color) (world : World) =
            let drawList = ImGui.GetBackgroundDrawList ()
            let radiusInner = ImGui.Size2dToInner (world.WindowViewport, v2Dup radius)
            for position in positions do
                let positionInner = ImGui.Position2dToInner (absolute, world.Eye2dCenter, world.Eye2dSize, world.WindowViewport, position)
                if filled
                then drawList.AddEllipseFilled (positionInner, radiusInner, color.Abgr)
                else drawList.AddEllipse (positionInner, radiusInner, color.Abgr)

        /// Render a circle via ImGui in the current eye 2d space.
        static member imGuiCircle2d absolute position radius filled color world =
            World.imGuiCircles2d absolute (SArray.singleton position) radius filled color world

        /// Render segments via ImGui in the current eye 2d space in the given color.
        static member imGuiSegments2d absolute (segments : struct (Vector2 * Vector2) seq) thickness (color : Color) (world : World) =
            let drawList = ImGui.GetBackgroundDrawList ()
            for struct (start, stop) in segments do
                let startInner = ImGui.Position2dToInner (absolute, world.Eye2dCenter, world.Eye2dSize, world.WindowViewport, start)
                let stopInner = ImGui.Position2dToInner (absolute, world.Eye2dCenter, world.Eye2dSize, world.WindowViewport, stop)
                drawList.AddLine (startInner, stopInner, color.Abgr, thickness)

        /// Render a segment via ImGui in the current eye 2d space.
        static member imGuiSegment2d absolute segment thickness color world =
            World.imGuiSegments2d absolute (SArray.singleton segment) thickness color world

        /// Render circles via ImGui in the current eye 3d space in the given color.
        static member imGuiCircles3d (positions : Vector3 seq) radius filled (color : Color) (world : World) =
            let drawList = ImGui.GetBackgroundDrawList ()
            let windowPosition = ImGui.GetWindowPos ()
            let windowSize = ImGui.GetWindowSize ()
            let view = Viewport.getView3d world.Eye3dCenter world.Eye3dRotation
            let projection = Viewport.getProjection3d world.Eye3dFieldOfView world.WindowViewport
            let viewProjection = view * projection
            let frustumView = world.Eye3dFrustumView
            let viewport = world.WindowViewport
            for position in positions do
                if frustumView.Contains position = ContainmentType.Contains then
                    let positionInner = ImGui.Position3dToInner (windowPosition, windowSize, viewProjection, viewport, position)
                    if filled
                    then drawList.AddCircleFilled (positionInner, radius, color.Abgr)
                    else drawList.AddCircle (positionInner, radius, color.Abgr)

        /// Render a circle via ImGui in the current eye 3d space.
        static member imGuiCircle3d position radius filled color world =
            World.imGuiCircles3d (SArray.singleton position) radius filled color world

        /// Render segments via ImGui in the current eye 3d space in the given color.
        static member imGuiSegments3d (segments : Segment3 seq) thickness (color : Color) (world : World) =
            let drawList = ImGui.GetBackgroundDrawList ()
            let windowPosition = ImGui.GetWindowPos ()
            let windowSize = ImGui.GetWindowSize ()
            let view = Viewport.getView3d world.Eye3dCenter world.Eye3dRotation
            let projection = Viewport.getProjection3d world.Eye3dFieldOfView world.WindowViewport
            let viewProjection = view * projection
            let frustumView = world.Eye3dFrustumView
            let viewport = world.WindowViewport
            for segment in segments do
                match Math.TryUnionSegmentAndFrustum (segment, frustumView) with
                | Some segment' ->
                    let startInner = ImGui.Position3dToInner (windowPosition, windowSize, viewProjection, viewport, segment'.A)
                    let stopInner = ImGui.Position3dToInner (windowPosition, windowSize, viewProjection, viewport, segment'.B)
                    drawList.AddLine (startInner, stopInner, color.Abgr, thickness)
                | None -> ()

        /// Render a segment via ImGui in the current eye 3d space.
        static member imGuiSegment3d segment thickness color world =
            World.imGuiSegments3d (SArray.singleton segment) thickness color world

        /// Render a box via ImGui in the current eye 3d space.
        static member imGuiBox3d (box : Box3) (color : Color) (world : World) =
            let drawList = ImGui.GetBackgroundDrawList ()
            let windowPosition = ImGui.GetWindowPos ()
            let windowSize = ImGui.GetWindowSize ()
            let eyeCenter = world.Eye3dCenter
            let eyeRotation = world.Eye3dRotation
            let eyeFieldOfView = world.Eye3dFieldOfView
            let viewport = world.WindowViewport
            let frustum = Viewport.getFrustum eyeCenter eyeRotation eyeFieldOfView viewport
            let view = Viewport.getView3d eyeCenter eyeRotation
            let projection = Viewport.getProjection3d eyeFieldOfView viewport
            let viewProjection = view * projection
            let viewport = world.WindowViewport
            let segments = box.Segments
            for segment in segments do
                match Math.TryUnionSegmentAndFrustum (segment, frustum) with
                | Some segment' ->
                    let aInner = ImGui.Position3dToInner (windowPosition, windowSize, viewProjection, viewport, segment'.A)
                    let bInner = ImGui.Position3dToInner (windowPosition, windowSize, viewProjection, viewport, segment'.B)
                    drawList.AddLine (aInner, bInner, color.Abgr)
                | None -> ()

        /// Edit a Box3 via ImGui in the current eye 3d space.
        static member imGuiEditBox3d snap box (world : World) =
            let mutable box = box
            let manipulationResult =
                ImGuizmo.ManipulateBox3
                    (world.Eye3dCenter,
                     world.Eye3dRotation,
                     world.Eye3dFieldOfView,
                     world.WindowViewport,
                     snap,
                     &box)
            (manipulationResult, box)

        /// Edit an array value via ImGui.
        static member imGuiEditPropertyArray<'a> (editItem : string -> 'a -> bool * bool * 'a) (defaultItemValue : 'a) itemsName (items : 'a array) context =
            let mutable promoted = false
            let mutable edited = false
            let items =
                if ImGui.SmallButton "+" then
                    edited <- true
                    Array.add defaultItemValue items
                else items
            if ImGui.IsItemFocused () then context.FocusProperty ()
            ImGui.Indent ()
            let itemOpts =
                let mutable i = 0
                [|for item in items do
                    let itemName = itemsName + "[" + string i + "]"
                    ImGui.PushID itemName
                    let itemOpt =
                        if not (ImGui.SmallButton "x") then
                            ImGui.SameLine ()
                            try let (promoted2, edited2, item) = editItem itemName item
                                if promoted2 then promoted <- true
                                if edited2 then edited <- true
                                if ImGui.IsItemFocused () then context.FocusProperty ()
                                Some item
                            with _ -> Some item
                        else edited <- true; None
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.PopID ()
                    i <- inc i
                    itemOpt|]
            let items = Array.definitize itemOpts
            ImGui.Unindent ()
            (promoted, edited, items)

        /// Edit a list value via ImGui.
        static member imGuiEditPropertyList<'a> (editItem : string -> 'a -> bool * bool * 'a) (defaultItemValue : 'a) itemsName (items : 'a list) context =
            let mutable promoted = false
            let mutable edited = false
            let items =
                if ImGui.SmallButton "+" then
                    edited <- true
                    items @ [defaultItemValue]
                else items
            if ImGui.IsItemFocused () then context.FocusProperty ()
            ImGui.Indent ()
            let itemOpts =
                let mutable i = 0
                [for item in items do
                    let itemName = itemsName + "[" + string i + "]"
                    ImGui.PushID itemName
                    let itemOpt =
                        if not (ImGui.SmallButton "x") then
                            ImGui.SameLine ()
                            try let (promoted2, edited2, item) = editItem itemName item
                                if promoted2 then promoted <- true
                                if edited2 then edited <- true
                                if ImGui.IsItemFocused () then context.FocusProperty ()
                                Some item
                            with _ -> Some item
                        else edited <- true; None
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.PopID ()
                    i <- inc i
                    itemOpt]
            let items = List.definitize itemOpts
            ImGui.Unindent ()
            (edited, items)

        /// Edit a record value via ImGui, optionally replacing the instructed fields.
        /// This function can also automatically promote user-defined types for code-reloading.
        static member imGuiEditPropertyRecordPlus tryReplaceField headered (name : string) (ty : Type) (value : obj) context world : bool * bool * obj =
            if headered then
                ImGui.Text name
                ImGui.Indent ()
            ImGui.PushID name
            let mutable promoted = false
            let mutable edited = false
            let value =
                let value' = objToObj ty value
                if refNeq value' value then promoted <- true
                value'
            let fields =
                FSharpType.GetRecordFields (ty, true)
                |> Array.zip (FSharpValue.GetRecordFields (value, true))
                |> Array.map (fun (field, fieldInfo : PropertyInfo) ->
                    match tryReplaceField fieldInfo field with
                    | Some (edited2, field) ->
                        if edited2 then edited <- true
                        field
                    | None ->
                        let fieldName =
                            if ty.IsDefined (typeof<SymbolicExpansionAttribute>, true) then
                                let expansionAttribute = ty.GetCustomAttribute<SymbolicExpansionAttribute> true
                                if expansionAttribute.PrettifyFieldNames then
                                    if fieldInfo.Name.EndsWith "_"
                                    then fieldInfo.Name.Substring (0, dec fieldInfo.Name.Length)
                                    else String.capitalize fieldInfo.Name
                                else fieldInfo.Name
                            else fieldInfo.Name
                        let (promoted2, edited2, field) =
                            // NOTE: a record with a converter of its own, such as an asset tag or an address, is edited as its text.
                            if  not (fieldInfo.PropertyType.IsDefined (typeof<TypeConverterAttribute>, true)) &&
                                (FSharpType.IsRecord fieldInfo.PropertyType || FSharpType.isRecordAbstract fieldInfo.PropertyType) then
                                World.imGuiEditPropertyRecord true fieldName fieldInfo.PropertyType field context world
                            else World.imGuiEditProperty fieldName fieldInfo.PropertyType field context world
                        if promoted2 then promoted <- true
                        if edited2 then edited <- true
                        field)
            let value = FSharpValue.MakeRecord (ty, fields, true)
            if headered then ImGui.Unindent ()
            ImGui.PopID ()
            (promoted, edited, value)

        /// Edit a record value via ImGui, optionally replacing the instructed fields.
        static member imGuiEditPropertyRecord headered name ty value context world : bool * bool * obj =
            World.imGuiEditPropertyRecordPlus (fun _ _ -> None) headered name ty value context world

        /// Select a case name from an F# union via ImGui.
        static member imGuiSelectCase name ty (value : 'a) context =
            let (promoted, value) =
                let value' = objToObj ty value :?> 'a
                (refNeq value' value, value')
            let cases = FSharpType.GetUnionCases ty
            let tag = getCaseTag value
            let case = cases[tag]
            let mutable caseNameEdited = false
            let mutable caseName = case.Name
            if ImGui.BeginCombo (ImGui.LabelLeft name, caseName) then
                for case' in cases do
                    let caseName' = case'.Name
                    if ImGui.Selectable (caseName', (caseName' = caseName)) then
                        if caseName <> caseName' then
                            caseNameEdited <- true
                            caseName <- caseName'
                ImGui.EndCombo ()
            if ImGui.IsItemFocused () then context.FocusProperty ()
            (promoted, caseNameEdited, caseName)

        /// Edit a simple (fieldless) F# union via ImGui.
        /// NOTE: there's no actual use for this function when you can just use imGuiEditProperty instead as it does
        /// all the same things that are done here.
        static member imGuiEditPropertyUnionSimple (name : string) ty (value : 'a) context =
            let (promoted, value) =
                let value' = objToObj ty value :?> 'a
                (refNeq value' value, value')
            let mutable index = getCaseTag value
            let (edited, value') =
                let cases = FSharpType.GetUnionCases ty
                if Array.exists (fun (case : UnionCaseInfo) -> case.GetFields().Length <> 0) cases then
                    failwith "ImGui editing of simple unions only supports fieldless cases."
                let names = cases |> Array.map _.Name
                if ImGui.Combo (ImGui.LabelLeft name, &index, names, names.Length)
                then (true, FSharpValue.MakeUnion (cases[index], null) :?> 'a)
                else (false, value)
            if ImGui.IsItemFocused () then context.FocusProperty ()
            (promoted, edited, value' :> obj)

        /// Edit a body shape via ImGui, a case at a time with its fields, its optional transform and properties, and the
        /// shapes it's made of when compound.
        static member imGuiEditBodyShape (name : string) (bodyShape : BodyShape) (context : EditContext) world : bool * bool * obj =

            // select the shape's case, switching to the new case's defaults while keeping the transform and properties
            ImGui.PushID name
            let (promoted, caseNameEdited, caseName) = World.imGuiSelectCase name typeof<BodyShape> bodyShape context
            let bodyShape =
                if caseNameEdited then
                    let transformOpt = bodyShape.TransformOpt
                    let propertiesOpt = bodyShape.PropertiesOpt
                    match caseName with
                    | nameof BodyShape.EmptyShape -> BodyShape.EmptyShape
                    | nameof BodyShape.BoxShape -> BodyShape.BoxShape { Size = v3One; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.SphereShape -> BodyShape.SphereShape { Radius = 0.5f; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.CapsuleShape -> BodyShape.CapsuleShape { Height = 0.5f; Radius = 0.25f; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.BoxRoundedShape -> BodyShape.BoxRoundedShape { Size = v3One; Radius = 0.1f; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.EdgeShape -> BodyShape.EdgeShape { Start = v3 -0.5f 0.0f 0.0f; Stop = v3 0.5f 0.0f 0.0f; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.ContourShape ->
                        let links = [|v3 -0.5f -0.5f 0.0f; v3 0.5f -0.5f 0.0f; v3 0.5f 0.5f 0.0f; v3 -0.5f 0.5f 0.0f|]
                        BodyShape.ContourShape { Links = links; Closed = true; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.PointsShape ->
                        let points = [|for x in [-0.5f; 0.5f] do for y in [-0.5f; 0.5f] do for z in [-0.5f; 0.5f] do v3 x y z|]
                        BodyShape.PointsShape { Points = points; Profile = Convex; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.GeometryShape -> BodyShape.GeometryShape { Vertices = [||]; Profile = Concave; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.StaticModelShape -> BodyShape.StaticModelShape { StaticModel = Assets.Default.StaticModel; Profile = Convex; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.StaticModelSurfaceShape ->
                        BodyShape.StaticModelSurfaceShape { StaticModel = Assets.Default.StaticModel; SurfaceIndex = 0; Profile = Convex; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.TerrainShape ->
                        let heightMap = RawHeightMap { Resolution = v2i 513 513; RawFormat = RawUInt16 LittleEndian; RawAsset = Assets.Default.HeightMap }
                        BodyShape.TerrainShape { Resolution = v2i 513 513; Bounds = box3 (v3Dup -0.5f) v3One; HeightMap = heightMap; TransformOpt = transformOpt; PropertiesOpt = propertiesOpt }
                    | nameof BodyShape.BodyShapes ->
                        // NOTE: the previous shape is kept as the first part.
                        BodyShape.BodyShapes (match bodyShape with BodyShape.EmptyShape -> [] | _ -> [bodyShape])
                    | _ -> failwithumf ()
                else bodyShape

            // edit fields of the given type with their own editors
            let edited = ref caseNameEdited
            let editField (fieldName : string) (value : 'a) =
                let (_, fieldEdited, value) = World.imGuiEditProperty fieldName typeof<'a> value context world
                if fieldEdited then edited.Value <- true
                value :?> 'a
            let editPoints (pointsName : string) (points : Vector3 array) =
                ImGui.Text pointsName
                ImGui.SameLine ()
                ImGui.PushID pointsName
                let editPoint (pointName : string) (point : Vector3) =
                    let (promoted, pointEdited, point) = World.imGuiEditProperty pointName typeof<Vector3> point context world
                    (promoted, pointEdited, point :?> Vector3)
                let (_, pointsEdited, points) = World.imGuiEditPropertyArray editPoint v3Zero pointsName points context
                ImGui.PopID ()
                if pointsEdited then edited.Value <- true
                points

            // edit the transform as a translation, rotation in degrees, and scale
            let editTransformOpt (transformOpt : Affine option) =
                let mutable transformEnabled = transformOpt.IsSome
                let transformOpt =
                    if ImGui.Checkbox (ImGui.LabelLeft "Transform", &transformEnabled) then
                        edited.Value <- true
                        if transformEnabled then Some Affine.Identity else None
                    else transformOpt
                if ImGui.IsItemFocused () then context.FocusProperty ()
                match transformOpt with
                | Some transform ->
                    ImGui.Indent ()
                    let mutable translation = transform.Translation
                    let mutable degrees = Math.RadiansToDegrees3d transform.Rotation.YawPitchRoll
                    let mutable scale = transform.Scale
                    let translationEdited = ImGui.DragFloat3 (ImGui.LabelLeft "Translation", &translation, context.SnapDrag)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    let degreesEdited = ImGui.DragFloat3 (ImGui.LabelLeft "Degrees", &degrees, context.SnapDrag)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    let scaleEdited = ImGui.DragFloat3 (ImGui.LabelLeft "Scale", &scale, context.SnapDrag)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.Unindent ()
                    if translationEdited || degreesEdited || scaleEdited then
                        edited.Value <- true
                        // NOTE: the rotation is only rebuilt from degrees when edited so it doesn't drift through the conversion.
                        let rotation = if degreesEdited then (Math.DegreesToRadians3d degrees).YawPitchRoll else transform.Rotation
                        Some (Affine.make translation rotation scale)
                    else transformOpt
                | None -> None

            // edit the shape's properties
            let editPropertiesOpt (propertiesOpt : BodyShapeProperties option) =
                let mutable propertiesEnabled = propertiesOpt.IsSome
                let propertiesOpt =
                    if ImGui.Checkbox (ImGui.LabelLeft "Properties", &propertiesEnabled) then
                        edited.Value <- true
                        if propertiesEnabled then Some BodyShapeProperties.empty else None
                    else propertiesOpt
                if ImGui.IsItemFocused () then context.FocusProperty ()
                match propertiesOpt with
                | Some properties ->
                    ImGui.Indent ()
                    let (_, propertiesEdited, properties) = World.imGuiEditPropertyRecord false "Properties" typeof<BodyShapeProperties> properties context world
                    ImGui.Unindent ()
                    if propertiesEdited then edited.Value <- true
                    Some (properties :?> BodyShapeProperties)
                | None -> None

            // edit the case's fields
            ImGui.Indent ()
            let bodyShape =
                match bodyShape with
                | BodyShape.EmptyShape -> BodyShape.EmptyShape
                | BodyShape.BoxShape box ->
                    let size = editField "Size" box.Size
                    BodyShape.BoxShape { Size = size; TransformOpt = editTransformOpt box.TransformOpt; PropertiesOpt = editPropertiesOpt box.PropertiesOpt }
                | BodyShape.SphereShape sphere ->
                    let radius = editField "Radius" sphere.Radius
                    BodyShape.SphereShape { Radius = radius; TransformOpt = editTransformOpt sphere.TransformOpt; PropertiesOpt = editPropertiesOpt sphere.PropertiesOpt }
                | BodyShape.CapsuleShape capsule ->
                    let height = editField "Height" capsule.Height
                    let radius = editField "Radius" capsule.Radius
                    BodyShape.CapsuleShape { Height = height; Radius = radius; TransformOpt = editTransformOpt capsule.TransformOpt; PropertiesOpt = editPropertiesOpt capsule.PropertiesOpt }
                | BodyShape.BoxRoundedShape boxRounded ->
                    let size = editField "Size" boxRounded.Size
                    let radius = editField "Radius" boxRounded.Radius
                    BodyShape.BoxRoundedShape { Size = size; Radius = radius; TransformOpt = editTransformOpt boxRounded.TransformOpt; PropertiesOpt = editPropertiesOpt boxRounded.PropertiesOpt }
                | BodyShape.EdgeShape edge ->
                    let start = editField "Start" edge.Start
                    let stop = editField "Stop" edge.Stop
                    BodyShape.EdgeShape { Start = start; Stop = stop; TransformOpt = editTransformOpt edge.TransformOpt; PropertiesOpt = editPropertiesOpt edge.PropertiesOpt }
                | BodyShape.ContourShape contour ->
                    let links = editPoints "Links" contour.Links
                    let closed = editField "Closed" contour.Closed
                    BodyShape.ContourShape { Links = links; Closed = closed; TransformOpt = editTransformOpt contour.TransformOpt; PropertiesOpt = editPropertiesOpt contour.PropertiesOpt }
                | BodyShape.PointsShape points ->
                    let profile = editField "Profile" points.Profile
                    let points' = editPoints "Points" points.Points
                    BodyShape.PointsShape { Points = points'; Profile = profile; TransformOpt = editTransformOpt points.TransformOpt; PropertiesOpt = editPropertiesOpt points.PropertiesOpt }
                | BodyShape.GeometryShape geometry ->
                    let profile = editField "Profile" geometry.Profile
                    let vertices = editPoints "Vertices" geometry.Vertices
                    BodyShape.GeometryShape { Vertices = vertices; Profile = profile; TransformOpt = editTransformOpt geometry.TransformOpt; PropertiesOpt = editPropertiesOpt geometry.PropertiesOpt }
                | BodyShape.StaticModelShape staticModel ->
                    let staticModel' = editField "Static Model" staticModel.StaticModel
                    let profile = editField "Profile" staticModel.Profile
                    BodyShape.StaticModelShape { StaticModel = staticModel'; Profile = profile; TransformOpt = editTransformOpt staticModel.TransformOpt; PropertiesOpt = editPropertiesOpt staticModel.PropertiesOpt }
                | BodyShape.StaticModelSurfaceShape surface ->
                    let staticModel = editField "Static Model" surface.StaticModel
                    let surfaceIndex = max 0 (editField "Surface Index" surface.SurfaceIndex)
                    let profile = editField "Profile" surface.Profile
                    BodyShape.StaticModelSurfaceShape
                        { StaticModel = staticModel; SurfaceIndex = surfaceIndex; Profile = profile
                          TransformOpt = editTransformOpt surface.TransformOpt; PropertiesOpt = editPropertiesOpt surface.PropertiesOpt }
                | BodyShape.TerrainShape terrain ->
                    let resolution = editField "Resolution" terrain.Resolution
                    let bounds = editField "Bounds" terrain.Bounds
                    let heightMap = editField "Height Map" terrain.HeightMap
                    BodyShape.TerrainShape
                        { Resolution = resolution; Bounds = bounds; HeightMap = heightMap
                          TransformOpt = editTransformOpt terrain.TransformOpt; PropertiesOpt = editPropertiesOpt terrain.PropertiesOpt }
                | BodyShape.BodyShapes bodyShapes ->
                    ImGui.Text "Shapes"
                    ImGui.SameLine ()
                    let editPart (partName : string) (part : BodyShape) =
                        let (promoted, partEdited, part) = World.imGuiEditBodyShape partName part context world
                        (promoted, partEdited, part :?> BodyShape)
                    let defaultPart = BodyShape.BoxShape { Size = v3One; TransformOpt = None; PropertiesOpt = None }
                    let (partsEdited, bodyShapes) = World.imGuiEditPropertyList editPart defaultPart "Shape" bodyShapes context
                    if partsEdited then edited.Value <- true
                    BodyShape.BodyShapes bodyShapes
            ImGui.Unindent ()
            ImGui.PopID ()
            (promoted, edited.Value, bodyShape :> obj)

        /// Edit a general value via ImGui, also automatically promoting user-defined types for code-reloading.
        static member imGuiEditPropertyGeneralized (name : string) (ty : Type) (value : obj) (context : EditContext) world : bool * bool * obj =
                
            // unspecialized type, so promotion is always possible here
            let (promoted, value) =
                let value' = objToObj ty value
                (refNeq value' value, value')

            // detect when combo box editing is appropriate
            let mutable combo = false
            let (edited, value) =
                if FSharpType.IsUnion ty then
                    let cases = FSharpType.GetUnionCases ty
                    if Array.forall (fun (case : UnionCaseInfo) -> Array.isEmpty (case.GetFields ())) cases then
                        combo <- true
                        let caseNames = Array.map (fun (case : UnionCaseInfo) -> case.Name) cases
                        let (unionCaseInfo, _) = FSharpValue.GetUnionFields (value, ty)
                        let mutable tag = unionCaseInfo.Tag
                        let (edited2, value) =
                            if ImGui.Combo (ImGui.LabelLeft name, &tag, caseNames, caseNames.Length)
                            then (true, FSharpValue.MakeUnion (cases[tag], [||]))
                            else (false, value)
                        if ImGui.IsItemFocused () then context.FocusProperty ()
                        (edited2, value)
                    else (false, value)
                else (false, value)

            // when not combo box editing
            if not combo then
                if  ty.IsGenericType &&
                    (ty.GetGenericTypeDefinition () = typedefof<_ option> || ty.GetGenericTypeDefinition () = typedefof<_ voption>) &&
                    (not ty.GenericTypeArguments[0].IsGenericType || ty.GenericTypeArguments[0].GetGenericTypeDefinition () <> typedefof<_ option>) &&
                    (not ty.GenericTypeArguments[0].IsGenericType || ty.GenericTypeArguments[0].GetGenericTypeDefinition () <> typedefof<_ voption>) &&
                    ty.GenericTypeArguments[0] <> typeof<Material> &&
                    ty.GenericTypeArguments[0] <> typeof<MaterialProperties> &&
                    (ty.GenericTypeArguments[0].IsValueType ||
                     ty.GenericTypeArguments[0] = typeof<string> ||
                     ty.GenericTypeArguments[0] = typeof<Slide> ||
                     ty.GenericTypeArguments[0] = typeof<Image AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<Font AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<TileMap AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<CubeMap AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<Sound AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<Song AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<StaticModel AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<AnimatedModel AssetTag> ||
                     ty.GenericTypeArguments[0] = typeof<SoundDescriptor> ||
                     ty.GenericTypeArguments[0] = typeof<SongDescriptor> ||
                     ty.GenericTypeArguments[0] = typeof<Entity> ||
                     ty.GenericTypeArguments[0].IsArray ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<_ Address>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<_ AssetTag>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<_ list>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<_ Set>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<_ FSet>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<Map<_, _>>) ||
                     (ty.GenericTypeArguments[0].IsGenericType && ty.GenericTypeArguments[0].GetGenericTypeDefinition () = typedefof<FMap<_, _>>) ||
                     ty.GenericTypeArguments[0].IsDefined (typeof<DefaultValueAttribute>, true) ||
                     FSharpType.isNullTrueValue ty.GenericTypeArguments[0]) then
                    let cases = FSharpType.GetUnionCases ty // None or ValueNone, then Some or ValueSome
                    let makeSome (contents : obj) = FSharpValue.MakeUnion (cases[1], [|contents|])
                    let mutable isSome = (fst (FSharpValue.GetUnionFields (value, ty))).Tag = 1
                    ImGui.LabelLeftText name
                    let (edited2, value) =
                        if ImGui.Checkbox ("##" + name, &isSome) then
                            if isSome then
                                match World.imGuiTryMakeDefaultValue ty.GenericTypeArguments[0] context with
                                | Some contents -> (true, makeSome contents)
                                | None -> isSome <- false; (false, value) // no default to be had, so it stays None
                            else (true, FSharpValue.MakeUnion (cases[0], [||]))
                        else (false, value)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    if isSome then
                        ImGui.PushID name
                        let contents = (snd (FSharpValue.GetUnionFields (value, ty)))[0]
                        let contentsType = ty.GenericTypeArguments[0]
                        let (promoted, edited3, contents) =
                            if  not (contentsType.IsDefined (typeof<TypeConverterAttribute>, true)) &&
                                (FSharpType.IsRecord contentsType || FSharpType.isRecordAbstract contentsType) then
                                ImGui.Indent () // NOTE: a record's fields go on the rows below, under its label.
                                let result = World.imGuiEditPropertyRecord false name contentsType contents context world
                                ImGui.Unindent ()
                                result
                            else
                                ImGui.SameLine ()
                                ImGui.SetNextItemWidth -1.0f
                                World.imGuiEditProperty ("##" + name) contentsType contents context world
                        ImGui.PopID ()
                        (promoted, edited || edited2 || edited3, makeSome contents)
                    else (false, edited || edited2, value)
                elif (ty.IsArray && ty.GetArrayRank () = 1 ||
                      ty.IsGenericType &&
                      (ty.IsDefined (typeof<DefaultValueAttribute>, true) && typeof<IEnumerable>.IsAssignableFrom ty && ty.GenericTypeArguments.Length = 1 ||
                       ty.GetGenericTypeDefinition () = typedefof<_ list> ||
                       ty.GetGenericTypeDefinition () = typedefof<_ Set> ||
                       ty.GetGenericTypeDefinition () = typedefof<_ FSet> ||
                       ty.GetGenericTypeDefinition () = typedefof<Map<_, _>> ||
                       ty.GetGenericTypeDefinition () = typedefof<FMap<_, _>>)) then

                    // a row per item, or per key and value of a map, each edited by its own type's editor
                    let mapping = ty.IsGenericType && (ty.GetGenericTypeDefinition () = typedefof<Map<_, _>> || ty.GetGenericTypeDefinition () = typedefof<FMap<_, _>>)
                    let sorted = mapping || ty.IsGenericType && (ty.GetGenericTypeDefinition () = typedefof<_ Set> || ty.GetGenericTypeDefinition () = typedefof<_ FSet>)
                    let itemTypes = if ty.IsArray then [|ty.GetElementType ()|] else ty.GenericTypeArguments
                    let rows =
                        match value with
                        | null -> [||] // an array field that was never set
                        | _ ->
                            [|for item in value :?> IEnumerable do
                                if mapping then
                                    let itemType = item.GetType ()
                                    [|itemType.GetProperty("Key").GetValue item; itemType.GetProperty("Value").GetValue item|]
                                else [|item|]|]
                    let mutable promoted2 = false
                    let mutable edited2 = false

                    // collapsed by default, so a closed sequence draws none of its rows
                    let treeNodeId = ImGui.GetID name
                    let opened = ImGui.TreeNodeEx (name, ImGuiTreeNodeFlags.AllowOverlap)
                    ImGui.SameLine ()
                    ImGui.PushID name

                    // a set's items and a map's keys re-sort as they're edited, so the row being edited is pinned to where it
                    // was until the edit ends, else its widget would go on to edit whichever entry sorted into its place
                    let storage = ImGui.GetStateStorage ()
                    let pinnedHashId = ImGui.GetID "PinnedHash"
                    let pinnedIndexId = ImGui.GetID "PinnedIndex"
                    let rows =
                        let pinnedIndex = storage.GetInt (pinnedIndexId, -1)
                        if sorted && pinnedIndex >= 0 then
                            if ImGui.IsAnyItemActive () then
                                let pinnedHash = storage.GetInt (pinnedHashId, 0)
                                match Array.tryFindIndex (fun (row : obj array) -> hash row[0] = pinnedHash) rows with
                                | Some index when index <> pinnedIndex && pinnedIndex < rows.Length ->
                                    let row = rows[index]
                                    Array.insertAt pinnedIndex row (Array.removeAt index rows)
                                | Some _ | None -> rows
                            else
                                storage.SetInt (pinnedIndexId, -1)
                                rows
                        else rows

                    // add
                    let rows =
                        if ImGui.SmallButton "+" then
                            let rowOpts = itemTypes |> Array.map (fun itemType -> World.imGuiTryMakeDefaultValue itemType context)
                            if Array.forall Option.isSome rowOpts then
                                edited2 <- true
                                storage.SetInt (treeNodeId, 1) // opens the sequence to show the added row
                                Array.add (Array.map Option.get rowOpts) rows
                            else rows
                        else rows
                    if ImGui.IsItemFocused () then context.FocusProperty ()

                    // edit and remove
                    let rows =
                        if not opened then rows else
                        [|for i in 0 .. dec rows.Length do
                            let itemName = name + "[" + string i + "]"
                            ImGui.PushID itemName
                            let removed = ImGui.SmallButton "x"
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            if not removed then
                                ImGui.SameLine ()
                                let row = Array.copy rows[i]
                                for j in 0 .. dec row.Length do
                                    let elementName = if not mapping then itemName elif j = 0 then itemName + " Key" else itemName + " Value"
                                    try let (promoted3, edited3, element) =
                                            if  not (itemTypes[j].IsDefined (typeof<TypeConverterAttribute>, true)) &&
                                                (FSharpType.IsRecord itemTypes[j] || FSharpType.isRecordAbstract itemTypes[j]) then
                                                World.imGuiEditPropertyRecord true elementName itemTypes[j] row[j] context world
                                            else World.imGuiEditProperty elementName itemTypes[j] row[j] context world
                                        if promoted3 then promoted2 <- true
                                        if edited3 then
                                            edited2 <- true
                                            if sorted && j = 0 then
                                                storage.SetInt (pinnedHashId, hash element)
                                                storage.SetInt (pinnedIndexId, i)
                                        row[j] <- element
                                    with _ -> ()
                                    if ImGui.IsItemFocused () then context.FocusProperty ()
                                yield row
                            else edited2 <- true
                            ImGui.PopID ()|]
                    ImGui.PopID ()
                    if opened then ImGui.TreePop ()

                    // rebuild the sequence only when an item's changed, keys that collide merging as a map's do
                    let value =
                        if edited2 || promoted2 then
                            let elements =
                                if mapping
                                then [for row in rows -> FSharpValue.MakeTuple (row, FSharpType.MakeTupleType itemTypes)]
                                else [for row in rows -> row[0]]
                            if ty.IsArray then Reflection.objsToArray ty elements
                            else
                                let definition = ty.GetGenericTypeDefinition ()
                                if definition = typedefof<_ list> then Reflection.objsToList ty elements
                                elif definition = typedefof<_ Set> then Reflection.objsToSet ty elements
                                elif definition = typedefof<_ FSet> then Reflection.objsToFSet ty elements
                                elif definition = typedefof<Map<_, _>> then Reflection.pairsToMap ty elements
                                elif definition = typedefof<FMap<_, _>> then Reflection.pairsToFMap ty elements
                                else
                                    try let itemConverter = SymbolicConverter (false, None, itemTypes[0], context.ToSymbolMemo, context.OfSymbolMemo)
                                        let symbols = [for element in elements -> itemConverter.ConvertTo (element, typeof<Symbol>) :?> Symbol]
                                        let converter = SymbolicConverter (false, None, ty, context.ToSymbolMemo, context.OfSymbolMemo)
                                        converter.ConvertFrom (Symbols (symbols, ValueNone))
                                    with _ -> value
                        else value

                    // fin
                    (promoted || promoted2, edited || edited2, value)

                elif ty.IsGenericType && ty.GetGenericTypeDefinition () = typedefof<_ AssetTag> then
                    let converter = SymbolicConverter (false, None, ty, context.ToSymbolMemo, context.OfSymbolMemo)                        
                    let mutable valueStr = converter.ConvertToString value
                    ImGui.LabelLeftText name
                    ImGui.SetNextItemWidth (-19.0f - ImGui.GetStyle().ItemSpacing.X) // NOTE: leaves room for the pick button.
                    let (edited2, value) =
                        if ImGui.InputText ("##text" + name, &valueStr, 4096u) then
                            try (true, converter.ConvertFromString valueStr)
                            with _ -> (false, value)
                        else (false, value)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    let (edited3, value) =
                        if ImGui.BeginDragDropTarget () then
                            let (edited4, value) =
                                if NativePtr.notNullPtr (ImGui.AcceptDragDropPayload "Asset").NativePtr then
                                    match context.DragDropPayloadOpt with
                                    | Some (DragDropAsset (assetTagStr, _)) ->
                                        try let valueStrEscaped = assetTagStr
                                            let valueStrUnescaped = String.unescape valueStrEscaped
                                            let value = converter.ConvertFromString valueStrUnescaped
                                            (true, value)
                                        with _ -> (false, value)
                                    | Some _ | None -> (false, value)
                                else (false, value)
                            ImGui.EndDragDropTarget ()
                            (edited4, value)
                        else (false, value)
                    ImGui.SameLine ()
                    ImGui.PushID ("##pickAsset" + name)
                    if ImGui.Button ("V", v2Dup 19.0f) then context.SearchAssetViewer ()
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.PopID ()
                    (false, edited || edited2 || edited3, value)
                else
                    let converter = SymbolicConverter (false, None, ty, context.ToSymbolMemo, context.OfSymbolMemo)                        
                    let valueStr = converter.ConvertToString value
                    let prettyPrinter = (SyntaxAttribute.defaultValue ty).PrettyPrinter
                    let mutable valueStrPretty = PrettyPrinter.prettyPrint valueStr prettyPrinter
                    let lines = valueStrPretty |> Seq.filter ((=) '\n') |> Seq.length |> inc
                    let (edited2, value) =
                        if lines = 1 then
                            let mutable valueStr = valueStr
                            if ImGui.InputText (ImGui.LabelLeft name, &valueStr, 131072u) then
                                try (true, converter.ConvertFromString valueStr)
                                with _ -> (false, value)
                            else (false, value)
                        else
                            ImGui.Text name
                            if ImGui.InputTextMultiline ("##" + name + "InputTextMultiline", &valueStrPretty, 131072u, v2 -1.0f (single (min 6 lines) * 13.0f + 7.0f)) then
                                try (true, converter.ConvertFromString valueStrPretty)
                                with _ -> (false, value)
                            else (false, value)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    (false, edited || edited2, value)

            // otherwise combo box editing
            else (promoted, edited, value)

        /// Edit the reference of an additive animation layer via ImGui.
        static member private imGuiEditAdditiveReference (reference : AdditiveReference) (context : EditContext) world =
            ImGui.Indent ()
            let (_, referenceCaseNameEdited, referenceCaseName) = World.imGuiSelectCase "Reference" (typeof<AdditiveReference>) reference context
            let reference =
                if referenceCaseNameEdited then
                    match referenceCaseName with
                    | nameof ReferenceTime -> ReferenceTime GameTime.zero
                    | nameof ReferenceAnimation -> ReferenceAnimation Animation.defaultAnimation
                    | _ -> failwithumf ()
                else reference
            let (referenceEdited, reference) =
                match reference with
                | ReferenceTime clipTime ->
                    let (_, clipTimeEdited, clipTime) = World.imGuiEditProperty "ClipTime" (typeof<GameTime>) clipTime context world
                    (referenceCaseNameEdited || clipTimeEdited, ReferenceTime (clipTime :?> GameTime))
                | ReferenceAnimation referenceAnimation ->
                    let (_, animationEdited, referenceAnimation) = World.imGuiEditProperty "Animation" (typeof<Animation>) referenceAnimation context world
                    (referenceCaseNameEdited || animationEdited, ReferenceAnimation (referenceAnimation :?> Animation))
            ImGui.Unindent ()
            (referenceEdited, reference)

        /// Edit the name of an animation's clip via ImGui, selecting it from the selected entity's animated model when
        /// there is one.
        static member private imGuiEditClipName (clipName : string) (context : EditContext) world =
            let clipNamesOpt =
                match Seq.tryExactlyOne context.SelectedEntities with
                | Some selectedEntity ->
                    match selectedEntity.TryGetProperty "AnimatedModel" world with // HACK: can only get related asset tag from selected entity's top-level.
                    | Some property when (property.PropertyValue :? AnimatedModel AssetTag) ->
                        let animatedModel = property.PropertyValue :?> AnimatedModel AssetTag
                        match Metadata.tryGetAnimatedModelMetadata animatedModel with
                        | ValueSome metadata when metadata.SceneOpt.IsSome ->
                            Some (metadata.SceneOpt.Value.Animations |> Seq.rev |> Seq.map _.Name) // NOTE: for some reason, Assimp seems to store animations in reverse order.
                        | ValueSome _ | ValueNone -> None
                    | Some _ | None -> None
                | None -> None
            match clipNamesOpt with
            | Some clipNames ->
                let mutable clipName = clipName
                let mutable clipNameEdited = false
                if ImGui.BeginCombo (ImGui.LabelLeft "Name", clipName) then
                    for clipName' in clipNames do
                        if String.notEmpty clipName' && ImGui.Selectable (clipName', (clipName' = clipName)) then
                            if clipName <> clipName' then
                                clipName <- clipName'
                                clipNameEdited <- true
                    ImGui.EndCombo ()
                if ImGui.IsItemFocused () then context.FocusProperty ()
                (clipNameEdited, clipName)
            | None ->
                let (_, clipNameEdited, clipName) = World.imGuiEditProperty "Name" (typeof<string>) clipName context world
                (clipNameEdited, clipName :?> string)

        /// Edit a value via ImGui, also automatically promoting user-defined types for code-reloading.
        static member imGuiEditProperty (name : string) (ty : Type) (value : obj) (context : EditContext) world : bool * bool * obj =
            match value with
            | :? bool as b -> let mutable b = b in (false, ImGui.Checkbox (ImGui.LabelLeft name, &b), b :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? int8 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), int8 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? uint8 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), uint8 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? int16 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), int16 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? uint16 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), uint16 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? int32 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), int32 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? uint32 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), uint32 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? int64 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), int64 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? uint64 as i -> let mutable i = int32 i in (false, ImGui.DragInt (ImGui.LabelLeft name, &i), uint64 i :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? single as f -> let mutable f = single f in (false, ImGui.DragFloat (ImGui.LabelLeft name, &f, context.SnapDrag), single f :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? double as f -> let mutable f = single f in (false, ImGui.DragFloat (ImGui.LabelLeft name, &f, context.SnapDrag), double f :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector2 as v -> let mutable v = v in (false, ImGui.DragFloat2 (ImGui.LabelLeft name, &v, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector3 as v -> let mutable v = v in (false, ImGui.DragFloat3 (ImGui.LabelLeft name, &v, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector4 as v -> let mutable v = v in (false, ImGui.DragFloat4 (ImGui.LabelLeft name, &v, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector2i as v -> let mutable v = v in (false, ImGui.DragInt2 (ImGui.LabelLeft name, &v.X, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector3i as v -> let mutable v = v in (false, ImGui.DragInt3 (ImGui.LabelLeft name, &v.X, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Vector4i as v -> let mutable v = v in (false, ImGui.DragInt4 (ImGui.LabelLeft name, &v.X, context.SnapDrag), v :> obj) |> fun result -> (if ImGui.IsItemFocused () then context.FocusProperty ()); result
            | :? Box2 as b ->
                ImGui.Text name
                ImGui.PushID name
                ImGui.Indent ()
                let mutable min = v2 b.Min.X b.Min.Y
                let mutable size = v2 b.Size.X b.Size.Y
                let minEdited = ImGui.DragFloat2 (ImGui.LabelLeft (nameof b.Min), &min, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let sizeEdited = ImGui.DragFloat2 (ImGui.LabelLeft (nameof b.Size), &size, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.Unindent ()
                ImGui.PopID ()
                (false, minEdited || sizeEdited, box2 min size :> obj)
            | :? Box3 as b ->
                ImGui.Text name
                ImGui.PushID name
                ImGui.Indent ()
                let mutable min = v3 b.Min.X b.Min.Y b.Min.Z
                let mutable size = v3 b.Size.X b.Size.Y b.Size.Z
                let minEdited = ImGui.DragFloat3 (ImGui.LabelLeft (nameof b.Min), &min, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let sizeEdited = ImGui.DragFloat3 (ImGui.LabelLeft (nameof b.Size), &size, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.Unindent ()
                ImGui.PopID ()
                (false, minEdited || sizeEdited, box3 min size :> obj)
            | :? Box2i as b ->
                ImGui.Text name
                ImGui.PushID name
                ImGui.Indent ()
                let mutable min = v2i b.Min.X b.Min.Y
                let mutable size = v2i b.Size.X b.Size.Y
                let minEdited = ImGui.DragInt2 (ImGui.LabelLeft (nameof b.Min), &min.X, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let sizeEdited = ImGui.DragInt2 (ImGui.LabelLeft (nameof b.Size), &size.X, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.Unindent ()
                ImGui.PopID ()
                (false, minEdited || sizeEdited, box2i min size :> obj)
            | :? Box3i as b ->
                ImGui.Text name
                ImGui.PushID name
                ImGui.Indent ()
                let mutable min = v3i b.Min.X b.Min.Y b.Min.Z
                let mutable size = v3i b.Size.X b.Size.Y b.Size.Z
                let minEdited = ImGui.DragInt3 (ImGui.LabelLeft (nameof b.Min), &min.X, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let sizeEdited = ImGui.DragInt3 (ImGui.LabelLeft (nameof b.Size), &size.X, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.Unindent ()
                ImGui.PopID ()
                (false, minEdited || sizeEdited, box3i min size :> obj)
            | :? Quaternion as q ->
                let mutable v = v4 q.X q.Y q.Z q.W
                let result = (false, ImGui.DragFloat4 (ImGui.LabelLeft name, &v, context.SnapDrag), quat v.X v.Y v.Z v.W :> obj)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                result
            | :? Frustum as frustum ->
                let mutable frustumStr = string frustum
                (false, ImGui.InputText (ImGui.LabelLeft name, &frustumStr, 4096u, ImGuiInputTextFlags.ReadOnly), frustum :> obj)
            | :? Color as c ->
                let mutable v = v4 c.R c.G c.B c.A
                let result = (false, ImGui.ColorEdit4 (ImGui.LabelLeft name, &v), color v.X v.Y v.Z v.W :> obj)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                result
            | :? Transition as transition ->
                World.imGuiEditPropertyRecord true name (typeof<Transition>) transition context world
            | :? Slide as slide ->
                World.imGuiEditPropertyRecord true name (typeof<Slide>) slide context world
            | :? RenderStyle as style ->
                let mutable index = match style with Deferred -> 0 | Forward _ -> 1
                let (edited, style) =
                    if ImGui.Combo (ImGui.LabelLeft name, &index, [|nameof Deferred; nameof Forward|], 2)
                    then (true, match index with 0 -> Deferred | 1 -> Forward (0.0f, 0.0f) | _ -> failwithumf ())
                    else (false, style)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let (edited, style) =
                    match index with
                    | 0 -> (edited, style)
                    | 1 ->
                        match style with
                        | Deferred -> failwithumf ()
                        | Forward (subsort, sort) ->
                            let mutable (subsort, sort) = (subsort, sort)
                            ImGui.Indent ()
                            let subsortEdited = ImGui.DragFloat (ImGui.LabelLeft ("Subsort via " + name), &subsort, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            let sortEdited = ImGui.DragFloat (ImGui.LabelLeft ("Sort via " + name), &sort, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            ImGui.Unindent ()
                            (edited || subsortEdited || sortEdited, Forward (subsort, sort))
                    | _ -> failwithumf ()
                (false, edited, style :> obj)
            | :? LightType as light ->
                let mutable index = light.Enumerate
                let (edited, light) =
                    let names = LightType.Names
                    if ImGui.Combo (ImGui.LabelLeft name, &index, names, names.Length)
                    then (true, LightType.makeFromEnumeration index)
                    else (false, light)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let (edited, light) =
                    match index with
                    | 0 ->
                        match light with
                        | PointLight (radius, conesOpt) ->
                            let mutable radius = radius
                            ImGui.Indent ()
                            let radiusEdited = ImGui.DragFloat (ImGui.LabelLeft ("Radius via " + name), &radius, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            let mutable conesEnabled = conesOpt.IsSome
                            let conesEnabledEdited = ImGui.Checkbox (ImGui.LabelLeft ("Cones via " + name), &conesEnabled)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            let (conesEdited, conesOpt) =
                                if conesEnabled then
                                    let mutable (innerCone, outerCone) = Option.defaultValue (0.9f, 1.0f) conesOpt
                                    let innerConeEdited = ImGui.DragFloat (ImGui.LabelLeft ("InnerCone via " + name), &innerCone, context.SnapDrag)
                                    if ImGui.IsItemFocused () then context.FocusProperty ()
                                    let outerConeEdited = ImGui.DragFloat (ImGui.LabelLeft ("OuterCone via " + name), &outerCone, context.SnapDrag)
                                    if ImGui.IsItemFocused () then context.FocusProperty ()
                                    (innerConeEdited || outerConeEdited, Some (innerCone, outerCone))
                                else (false, None)
                            ImGui.Unindent ()
                            (edited || radiusEdited || conesEnabledEdited || conesEdited, PointLight (radius, conesOpt))
                        | SpotLight (_, _, _) | DirectionalLight _ | CascadedLight -> failwithumf ()
                    | 1 ->
                        match light with
                        | SpotLight (radius, innerCone, outerCone) ->
                            let mutable (radius, innerCone, outerCone) = (radius, innerCone, outerCone)
                            ImGui.Indent ()
                            let radiusEdited = ImGui.DragFloat (ImGui.LabelLeft ("Radius via " + name), &radius, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            let innerConeEdited = ImGui.DragFloat (ImGui.LabelLeft ("InnerCone via " + name), &innerCone, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            let outerConeEdited = ImGui.DragFloat (ImGui.LabelLeft ("OuterCone via " + name), &outerCone, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            ImGui.Unindent ()
                            (edited || radiusEdited || innerConeEdited || outerConeEdited, SpotLight (radius, innerCone, outerCone))
                        | PointLight _ | DirectionalLight _ | CascadedLight -> failwithumf ()
                    | 2 ->
                        match light with
                        | DirectionalLight offsetForwardScalar ->
                            let mutable offsetForwardScalar = offsetForwardScalar
                            ImGui.Indent ()
                            let forwardOffsetScalarEdited = ImGui.DragFloat (ImGui.LabelLeft ("Forward Offset Scalar via " + name), &offsetForwardScalar, context.SnapDrag)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            ImGui.Unindent ()
                            (edited || forwardOffsetScalarEdited, DirectionalLight offsetForwardScalar)
                        | PointLight _ | SpotLight (_, _, _) | CascadedLight -> failwithumf ()
                    | 3 ->
                        match light with
                        | CascadedLight -> (edited, light)
                        | PointLight _ | SpotLight (_, _, _) | DirectionalLight _ -> failwithumf ()
                    | _ -> failwithumf ()
                (false, edited, light :> obj)
            | :? Substance as substance ->
                let mutable scalar = match substance with Mass m -> m | Density d -> d
                ImGui.LabelLeftText name
                ImGui.SetNextItemWidth (ImGui.GetContentRegionAvail().X * 0.5f)
                let edited = ImGui.DragFloat ("##scalar via " + name, &scalar, context.SnapDrag)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                let mutable index = match substance with Mass _ -> 0 | Density _ -> 1
                ImGui.SameLine ()
                ImGui.SetNextItemWidth -1.0f
                let (edited, substance) =
                    if ImGui.Combo ("##" + name, &index, [|nameof Mass; nameof Density|], 2) || edited then
                        let substance = match index with 0 -> Mass scalar | 1 -> Density scalar | _ -> failwithumf ()
                        (true, substance :> obj)
                    else (false, substance :> obj)
                if ImGui.IsItemFocused () then context.FocusProperty ()
                (false, edited, substance)
            | :? Animation as animation ->

                // select the animation's case, wrapping the animation in the new case or unwrapping its first clip
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty animation context
                let animation =
                    if caseNameEdited then
                        match caseName with
                        | nameof Clip ->
                            match Animation.tryFindClip tautology animation with
                            | ValueSome (Frame (clipName, _, playback)) -> Clip (clipName, GameTime.zero, None, 1.0f, playback)
                            | ValueSome clip -> clip
                            | ValueNone -> Animation.defaultAnimation
                        | nameof Frame ->
                            match Animation.tryFindClip tautology animation with
                            | ValueSome (Clip (clipName, _, _, _, playback)) -> Frame (clipName, GameTime.zero, playback)
                            | ValueSome clip -> clip
                            | ValueNone -> Frame ("", GameTime.zero, Loop)
                        | nameof Pose -> Pose (Map.empty, Map.empty)
                        | nameof Mix -> Mix [|(1.0f, animation)|]
                        | nameof Layer -> Layer (animation, Animation.defaultAnimation, None, None, OverrideBlend, 1.0f)
                        | nameof Mirror -> Mirror animation
                        | _ -> failwithumf ()
                    else animation

                // edit the animation's fields
                ImGui.Indent ()
                ImGui.PushID name
                let (edited, animation) =
                    match animation with
                    | Clip (clipName, startTime, lifeTimeOpt, rate, playback) ->
                        let (nameEdited, clipName) = World.imGuiEditClipName clipName context world
                        let (_, startTimeEdited, startTime) = World.imGuiEditProperty "StartTime" (typeof<GameTime>) startTime context world
                        let (_, lifeTimeEdited, lifeTimeOpt) = World.imGuiEditProperty "LifeTimeOpt" (typeof<GameTime option>) lifeTimeOpt context world
                        let (_, rateEdited, rate) = World.imGuiEditProperty "Rate" (typeof<single>) rate context world
                        let (_, playbackEdited, playback) = World.imGuiEditProperty "Playback" (typeof<Playback>) playback context world
                        let edited = caseNameEdited || nameEdited || startTimeEdited || lifeTimeEdited || rateEdited || playbackEdited
                        (edited, Clip (clipName, startTime :?> GameTime, lifeTimeOpt :?> GameTime option, rate :?> single, playback :?> Playback))
                    | Frame (clipName, frameTime, playback) ->
                        let (nameEdited, clipName) = World.imGuiEditClipName clipName context world
                        let (_, frameTimeEdited, frameTime) = World.imGuiEditProperty "FrameTime" (typeof<GameTime>) frameTime context world
                        let (_, playbackEdited, playback) = World.imGuiEditProperty "Playback" (typeof<Playback>) playback context world
                        let edited = caseNameEdited || nameEdited || frameTimeEdited || playbackEdited
                        (edited, Frame (clipName, frameTime :?> GameTime, playback :?> Playback))
                    | Mix animations ->
                        ImGui.Text "Animations"
                        ImGui.SameLine ()
                        ImGui.PushID "Animations"
                        let (_, animationsEdited, animations) =
                            World.imGuiEditPropertyArray
                                (fun animationName (weight, animation) ->
                                    let (_, weightEdited, weight) = World.imGuiEditProperty "Weight" (typeof<single>) weight context world
                                    let (_, animationEdited, animation) = World.imGuiEditProperty animationName (typeof<Animation>) animation context world
                                    (false, weightEdited || animationEdited, (weight :?> single, animation :?> Animation)))
                                (1.0f, Animation.defaultAnimation) "Animation" animations context
                        ImGui.PopID ()
                        (caseNameEdited || animationsEdited, Mix animations)
                    | Layer (baseAnimation, layerAnimation, morphTargetFilterOpt, boneFilterOpt, blend, weight) ->
                        let (_, baseEdited, baseAnimation) = World.imGuiEditProperty "Base" (typeof<Animation>) baseAnimation context world
                        let (_, layerEdited, layerAnimation) = World.imGuiEditProperty "Layer" (typeof<Animation>) layerAnimation context world
                        let (_, morphTargetFilterEdited, morphTargetFilterOpt) = World.imGuiEditProperty "MorphTargetFilterOpt" (typeof<MorphTargetFilter option>) morphTargetFilterOpt context world
                        let (_, boneFilterEdited, boneFilterOpt) = World.imGuiEditProperty "BoneFilterOpt" (typeof<BoneFilter option>) boneFilterOpt context world
                        let (_, blendCaseNameEdited, blendCaseName) = World.imGuiSelectCase "Blend" (typeof<AnimationBlend>) blend context
                        let blend =
                            if blendCaseNameEdited then
                                match blendCaseName with
                                | nameof OverrideBlend -> OverrideBlend
                                | nameof AdditiveBlend -> AdditiveBlend (ReferenceTime GameTime.zero)
                                | nameof MeshAdditiveBlend -> MeshAdditiveBlend (ReferenceTime GameTime.zero)
                                | _ -> failwithumf ()
                            else blend
                        let (blendEdited, blend) =
                            match blend with
                            | OverrideBlend -> (blendCaseNameEdited, blend)
                            | AdditiveBlend reference ->
                                let (referenceEdited, reference) = World.imGuiEditAdditiveReference reference context world
                                (blendCaseNameEdited || referenceEdited, AdditiveBlend reference)
                            | MeshAdditiveBlend reference ->
                                let (referenceEdited, reference) = World.imGuiEditAdditiveReference reference context world
                                (blendCaseNameEdited || referenceEdited, MeshAdditiveBlend reference)
                        let (_, weightEdited, weight) = World.imGuiEditProperty "Weight" (typeof<single>) weight context world
                        let edited = caseNameEdited || baseEdited || layerEdited || morphTargetFilterEdited || boneFilterEdited || blendEdited || weightEdited
                        (edited, Layer (baseAnimation :?> Animation, layerAnimation :?> Animation, morphTargetFilterOpt :?> MorphTargetFilter option, boneFilterOpt :?> BoneFilter option, blend, weight :?> single))
                    | Pose (nodeTransforms, morphTargetWeights) ->
                        let (_, nodeTransformsEdited, nodeTransforms) = World.imGuiEditProperty "NodeTransforms" (typeof<Map<string, Affine>>) nodeTransforms context world
                        let (_, morphTargetWeightsEdited, morphTargetWeights) = World.imGuiEditProperty "MorphTargetWeights" (typeof<Map<string, single>>) morphTargetWeights context world
                        let edited = caseNameEdited || nodeTransformsEdited || morphTargetWeightsEdited
                        (edited, Pose (nodeTransforms :?> Map<string, Affine>, morphTargetWeights :?> Map<string, single>))
                    | Mirror animation ->
                        let (_, edited, animation) = World.imGuiEditProperty "Animation" (typeof<Animation>) animation context world
                        (caseNameEdited || edited, Mirror (animation :?> Animation))
                ImGui.PopID ()
                ImGui.Unindent ()
                (false, edited, animation :> obj)

            | :? UserDefinedImages as images ->
                let tryReplaceUserDefinedImageOpt (fieldInfo : PropertyInfo) (field : obj) =
                    match Seq.tryExactlyOne context.SelectedEntities with
                    | Some selectedEntity ->
                        let userDefinedImageSubstring = "UserDefinedImage"
                        if fieldInfo.Name.StartsWith userDefinedImageSubstring then
                            let indexStr = fieldInfo.Name.Substring (userDefinedImageSubstring.Length, fieldInfo.Name.Length - userDefinedImageSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let pipelineName =
                                    match selectedEntity.TryGetProperty "PipelineName" world with
                                    | Some property when (property.PropertyValue :? string) -> property.PropertyValue :?> string
                                    | Some _ | None -> Constants.Render.PipelineNameDefault
                                let descriptors = World.getUserDefinedPipeline2dDescriptors world
                                match descriptors.TryGetValue pipelineName with
                                | (true, pipelineDescriptor) ->
                                    let imageNames = pipelineDescriptor.UserDefinedImageNames
                                    if index < imageNames.Length then
                                        ImGui.PushID name
                                        let mutable value = field
                                        let mutable valueStr = scstring value
                                        let valueEdited = ImGui.InputText (ImGui.LabelLeft (imageNames[index]), &valueStr, 4096u)
                                        if ImGui.IsItemFocused () then context.FocusProperty ()
                                        ImGui.PopID ()
                                        try let value = scvalue<Image AssetTag> valueStr
                                            Some (valueEdited, value :> obj)
                                        with _ -> Some (false, field)
                                    else Some (false, field)
                                | (false, _) -> Some (false, field)
                            | None -> Some (false, field)
                        else None
                    | None -> None
                World.imGuiEditPropertyRecordPlus tryReplaceUserDefinedImageOpt false name (typeof<UserDefinedImages>) images context world
            | :? UserDefinedSettings as settings ->
                let tryReplaceUserDefinedSettingOpt (fieldInfo : PropertyInfo) (field : obj) =
                    match Seq.tryExactlyOne context.SelectedEntities with
                    | Some selectedEntity ->
                        let userDefinedSettingSubstring = "UserDefinedSetting"
                        if fieldInfo.Name.StartsWith userDefinedSettingSubstring then
                            let indexStr = fieldInfo.Name.Substring (userDefinedSettingSubstring.Length, fieldInfo.Name.Length - userDefinedSettingSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let pipelineName =
                                    match selectedEntity.TryGetProperty "PipelineName" world with
                                    | Some property when (property.PropertyValue :? string) -> property.PropertyValue :?> string
                                    | Some _ | None -> Constants.Render.PipelineNameDefault
                                let descriptors = World.getUserDefinedPipeline2dDescriptors world
                                match descriptors.TryGetValue pipelineName with
                                | (true, pipelineDescriptor) ->
                                    let settingNames = pipelineDescriptor.UserDefinedSettingNames
                                    if index < settingNames.Length then
                                        ImGui.PushID name
                                        let mutable value = field :?> single
                                        let valueEdited = ImGui.DragFloat (ImGui.LabelLeft (settingNames[index]), &value, context.SnapDrag)
                                        if ImGui.IsItemFocused () then context.FocusProperty ()
                                        ImGui.PopID ()
                                        Some (valueEdited, value :> obj)
                                    else Some (false, field)
                                | (false, _) -> Some (false, field)
                            | None -> Some (false, field)
                        else None
                    | None -> None
                World.imGuiEditPropertyRecordPlus tryReplaceUserDefinedSettingOpt false name (typeof<UserDefinedSettings>) settings context world
            | :? TerrainMaterialProperties as tmps ->
                let tryReplaceUserDefinedSettingOpt (fieldInfo : PropertyInfo) (field : obj) =
                    match Seq.tryExactlyOne context.SelectedEntities with
                    | Some selectedEntity ->
                        let userDefinedSettingSubstring = "UserDefinedSetting"
                        let optSubstring = "Opt"
                        if fieldInfo.Name.StartsWith userDefinedSettingSubstring && fieldInfo.Name.EndsWith optSubstring then
                            let indexStr = fieldInfo.Name.Substring (userDefinedSettingSubstring.Length, fieldInfo.Name.Length - userDefinedSettingSubstring.Length - optSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let pipelineName =
                                    match selectedEntity.TryGetProperty "TerrainMaterial" world with
                                    | Some property when (property.PropertyValue :? TerrainMaterial) ->
                                        let material = property.PropertyValue :?> TerrainMaterial
                                        match material with
                                        | FlatMaterial material -> material.PipelineName
                                        | BlendMaterial material -> material.PipelineName
                                    | Some _ | None -> Constants.Render.PipelineNameDefault
                                let descriptors = World.getUserDefinedPipeline3dDescriptors world
                                match descriptors.TryGetValue pipelineName with
                                | (true, pipelineDescriptor) ->
                                    let settingNames = pipelineDescriptor.UserDefinedSettingNames
                                    if index < settingNames.Length then
                                        let mutable valueOpt = field :?> single option
                                        let mutable isSome = valueOpt.IsSome
                                        ImGui.LabelLeftText settingNames[index]
                                        let isSomeEdited = ImGui.Checkbox ("##" + settingNames[index], &isSome)
                                        if ImGui.IsItemFocused () then context.FocusProperty ()
                                        if isSomeEdited then
                                            if isSome
                                            then valueOpt <- Some 0.0f
                                            else valueOpt <- None
                                        match valueOpt with
                                        | Some value ->
                                            ImGui.SameLine ()
                                            ImGui.SetNextItemWidth -1.0f
                                            ImGui.PushID name
                                            let mutable value = value
                                            let valueEdited = ImGui.DragFloat ("##" + settingNames[index], &value, context.SnapDrag)
                                            if ImGui.IsItemFocused () then context.FocusProperty ()
                                            ImGui.PopID ()
                                            Some (isSomeEdited || valueEdited, Some value :> obj)
                                        | None -> Some (isSomeEdited, valueOpt :> obj)
                                    else Some (false, field)
                                | (false, _) -> Some (false, field)
                            | None -> Some (false, field)
                        else None
                    | None -> None
                World.imGuiEditPropertyRecordPlus tryReplaceUserDefinedSettingOpt true name (typeof<TerrainMaterialProperties>) tmps context world
            | :? TerrainMaterial as material ->

                // select the material's case, carrying its images over when it changes
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty material context
                let material =
                    if caseNameEdited then
                        match (caseName, material) with
                        | (nameof FlatMaterial, BlendMaterial blend) ->
                            let layer =
                                match Array.tryHead blend.TerrainLayers with
                                | Some layer -> layer
                                | None ->
                                    { AlbedoImage = Assets.Default.TerrainLayer0Albedo
                                      RoughnessImage = Assets.Default.TerrainLayer0Roughness
                                      AmbientOcclusionImage = Assets.Default.TerrainLayer0AmbientOcclusion
                                      NormalImage = Assets.Default.TerrainLayer0Normal
                                      UserDefinedImage = Assets.Default.TerrainLayer0UserDefinedImage }
                            FlatMaterial
                                { AlbedoImage = layer.AlbedoImage
                                  RoughnessImage = layer.RoughnessImage
                                  AmbientOcclusionImage = layer.AmbientOcclusionImage
                                  NormalImage = layer.NormalImage
                                  UserDefinedImage = layer.UserDefinedImage
                                  UserDefinedImage0 = blend.UserDefinedImage0
                                  UserDefinedImage1 = blend.UserDefinedImage1
                                  PipelineName = blend.PipelineName }
                        | (nameof BlendMaterial, FlatMaterial flat) ->
                            BlendMaterial
                                { TerrainLayers =
                                    [|{ AlbedoImage = flat.AlbedoImage
                                        RoughnessImage = flat.RoughnessImage
                                        AmbientOcclusionImage = flat.AmbientOcclusionImage
                                        NormalImage = flat.NormalImage
                                        UserDefinedImage = flat.UserDefinedImage }|]
                                  BlendMap = RedsMap [|Assets.Default.TerrainLayer0Blend|]
                                  UserDefinedImage0 = flat.UserDefinedImage0
                                  UserDefinedImage1 = flat.UserDefinedImage1
                                  PipelineName = flat.PipelineName }
                        | (_, _) -> material
                    else material

                // edit the case's fields, with a pipeline combo, a row per layer and a blend map editor in place of text
                let tryReplaceField (fieldInfo : PropertyInfo) (field : obj) =
                    match fieldInfo.Name with
                    | "PipelineName" ->
                        let mutable pipelineName = field :?> string
                        let mutable pipelineNameEdited = false
                        let descriptors = World.getUserDefinedPipeline3dDescriptors world
                        let pipelineNames =
                            seq { Constants.Render.PipelineNameDefault
                                  for kvp in descriptors do if kvp.Value.Pipeline3dType = TerrainPipeline then kvp.Key }
                        if ImGui.BeginCombo (ImGui.LabelLeft (fieldInfo.Name), pipelineName) then
                            for pipelineName' in pipelineNames do
                                if String.notEmpty pipelineName' && ImGui.Selectable (pipelineName', (pipelineName' = pipelineName)) then
                                    if pipelineName <> pipelineName' then
                                        pipelineName <- pipelineName'
                                        pipelineNameEdited <- true
                            ImGui.EndCombo ()
                        if ImGui.IsItemFocused () then context.FocusProperty ()
                        Some (pipelineNameEdited, pipelineName :> obj)
                    | "TerrainLayers" ->
                        let layers = field :?> TerrainLayer array
                        let layerDefault =
                            match Array.tryLast layers with
                            | Some layer -> layer
                            | None ->
                                { AlbedoImage = Assets.Default.TerrainLayer0Albedo
                                  RoughnessImage = Assets.Default.TerrainLayer0Roughness
                                  AmbientOcclusionImage = Assets.Default.TerrainLayer0AmbientOcclusion
                                  NormalImage = Assets.Default.TerrainLayer0Normal
                                  UserDefinedImage = Assets.Default.TerrainLayer0UserDefinedImage }
                        ImGui.Text fieldInfo.Name
                        ImGui.SameLine ()
                        ImGui.PushID fieldInfo.Name // NOTE: keeps the array's + button apart from the reds' + button.
                        let (_, layersEdited, layers) =
                            World.imGuiEditPropertyArray
                                (fun layerName layer ->
                                    let (promoted, edited, layer) = World.imGuiEditPropertyRecord true layerName (typeof<TerrainLayer>) layer context world
                                    (promoted, edited, layer :?> TerrainLayer))
                                layerDefault "Layer" layers context
                        ImGui.PopID ()
                        if layers.Length > Constants.Render.TerrainLayersMax then
                            ImGui.Text ("(more than " + string Constants.Render.TerrainLayersMax + " layers aren't supported)")
                        Some (layersEdited, layers :> obj)
                    | "BlendMap" ->
                        let blendMap = field :?> BlendMap
                        let (_, blendCaseNameEdited, blendCaseName) = World.imGuiSelectCase fieldInfo.Name (typeof<BlendMap>) blendMap context
                        let blendMap =
                            if blendCaseNameEdited then
                                match (blendCaseName, blendMap) with
                                | (nameof RgbaMap, RedsMap reds) -> RgbaMap (if Array.notEmpty reds then reds[0] else Assets.Default.TerrainLayer0Blend)
                                | (nameof RedsMap, RgbaMap rgba) -> RedsMap [|rgba|]
                                | (_, _) -> blendMap
                            else blendMap
                        let layerCount = match material with BlendMaterial blend -> blend.TerrainLayers.Length | FlatMaterial _ -> 0
                        ImGui.Indent ()
                        let (blendMapEdited, blendMap) =
                            match blendMap with
                            | RgbaMap rgba ->
                                let (_, rgbaEdited, rgba) = World.imGuiEditProperty "Rgba" (typeof<Image AssetTag>) rgba context world
                                ImGui.Text "(red, green, blue and alpha weigh layers 0 to 3)"
                                if layerCount > 4 then ImGui.Text ("(" + string layerCount + " layers, but an rgba map weighs only 4)")
                                (blendCaseNameEdited || rgbaEdited, RgbaMap (rgba :?> Image AssetTag))
                            | RedsMap reds ->
                                ImGui.Text "Reds"
                                ImGui.SameLine ()
                                ImGui.PushID "Reds"
                                let (_, redsEdited, reds) =
                                    World.imGuiEditPropertyArray
                                        (fun redName red ->
                                            let (promoted, edited, red) = World.imGuiEditProperty redName (typeof<Image AssetTag>) red context world
                                            (promoted, edited, red :?> Image AssetTag))
                                        Assets.Default.TerrainLayer0Blend "Red" reds context
                                ImGui.PopID ()
                                if reds.Length <> layerCount then
                                    ImGui.Text ("(" + string reds.Length + " reds for " + string layerCount + " layers; each layer takes one)")
                                (blendCaseNameEdited || redsEdited, RedsMap reds)
                        ImGui.Unindent ()
                        Some (blendMapEdited, blendMap :> obj)
                    | _ -> None
                
                // edit property
                ImGui.Indent ()
                let (edited, material) =
                    match material with
                    | FlatMaterial flat ->
                        let (_, edited, flat) = World.imGuiEditPropertyRecordPlus tryReplaceField false name (typeof<FlatMaterial>) flat context world
                        (caseNameEdited || edited, FlatMaterial (flat :?> FlatMaterial))
                    | BlendMaterial blend ->
                        let (_, edited, blend) = World.imGuiEditPropertyRecordPlus tryReplaceField false name (typeof<BlendMaterial>) blend context world
                        (caseNameEdited || edited, BlendMaterial (blend :?> BlendMaterial))
                ImGui.Unindent ()
                (false, edited, material :> obj)

            | :? Material as material ->
                let editImageOpt (imageName : string) (imageDefault : Image AssetTag) (field : obj) =
                    let mutable valueOpt = field :?> Image AssetTag voption
                    let mutable isSome = valueOpt.IsSome
                    ImGui.LabelLeftText imageName
                    let isSomeEdited = ImGui.Checkbox ("##" + imageName, &isSome)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    if isSomeEdited then
                        if isSome
                        then valueOpt <- ValueSome imageDefault
                        else valueOpt <- ValueNone
                    match valueOpt with
                    | ValueSome value ->
                        ImGui.SameLine ()
                        ImGui.SetNextItemWidth -1.0f
                        ImGui.PushID name
                        let mutable value = value
                        let mutable valueStr = scstring value
                        let valueEdited = ImGui.InputText ("##" + imageName, &valueStr, 4096u)
                        if ImGui.IsItemFocused () then context.FocusProperty ()
                        ImGui.PopID ()
                        try let value = scvalue<Image AssetTag> valueStr
                            (isSomeEdited || valueEdited, ValueSome value :> obj)
                        with _ -> (false, field)
                    | ValueNone -> (isSomeEdited, valueOpt :> obj)
                let tryReplaceImageOpt (fieldInfo : PropertyInfo) (field : obj) =
                    match Seq.tryExactlyOne context.SelectedEntities with
                    | Some selectedEntity ->
                        let sharedImageSubstring = "SharedImage"
                        let userDefinedImageSubstring = "UserDefinedImage"
                        let optSubstring = "Opt"
                        if fieldInfo.Name.StartsWith sharedImageSubstring && fieldInfo.Name.EndsWith optSubstring then
                            let indexStr = fieldInfo.Name.Substring (sharedImageSubstring.Length, fieldInfo.Name.Length - sharedImageSubstring.Length - optSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let imageNames =
                                    selectedEntity.GetFacets world
                                    |> Array.tryPick (fun facet -> Map.tryFind (getTypeName facet) Constants.Render.FacetSharedImageNames)
                                    |> Option.defaultValue [||]
                                if index < imageNames.Length then
                                    let imageDefault =
                                        match index with
                                        | 0 -> Assets.Default.SharedImage0
                                        | 1 -> Assets.Default.SharedImage1
                                        | 2 -> Assets.Default.SharedImage2
                                        | _ -> failwithumf ()
                                    Some (editImageOpt imageNames[index] imageDefault field)
                                else Some (false, field)
                            | None -> Some (false, field)
                        elif fieldInfo.Name.StartsWith userDefinedImageSubstring && fieldInfo.Name.EndsWith optSubstring then
                            let indexStr = fieldInfo.Name.Substring (userDefinedImageSubstring.Length, fieldInfo.Name.Length - userDefinedImageSubstring.Length - optSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let pipelineName =
                                    match material.PipelineNameOpt with
                                    | ValueSome pipelineName -> pipelineName
                                    | ValueNone ->
                                        let surfaceIndex =
                                            match selectedEntity.TryGetProperty "SurfaceIndex" world with
                                            | Some property when (property.PropertyValue :? int) -> property.PropertyValue :?> int
                                            | Some _ | None -> 0 // NOTE: hard-coding first surface.
                                        match selectedEntity.TryGetProperty "StaticModel" world with
                                        | Some property when (property.PropertyValue :? StaticModel AssetTag) ->
                                            let staticModel = property.PropertyValue :?> StaticModel AssetTag
                                            match Metadata.tryGetStaticModelPipelineName surfaceIndex staticModel with
                                            | ValueSome pipelineName -> pipelineName
                                            | ValueNone -> Constants.Render.PipelineNameDefault
                                        | Some _ | None ->
                                            match selectedEntity.TryGetProperty "AnimatedModel" world with
                                            | Some property when (property.PropertyValue :? AnimatedModel AssetTag) ->
                                                let animatedModel = property.PropertyValue :?> AnimatedModel AssetTag
                                                match Metadata.tryGetAnimatedModelPipelineName surfaceIndex animatedModel with
                                                | ValueSome pipelineName -> pipelineName
                                                | ValueNone -> Constants.Render.PipelineNameDefault
                                            | Some _ | None -> Constants.Render.PipelineNameDefault
                                let descriptors = World.getUserDefinedPipeline3dDescriptors world
                                match descriptors.TryGetValue pipelineName with
                                | (true, pipelineDescriptor) ->
                                    let imageNames = pipelineDescriptor.UserDefinedImageNames
                                    if index < imageNames.Length then
                                        let asset index : Image AssetTag =
                                            match index with
                                            | 0 -> Assets.Default.UserDefinedImage0
                                            | 1 -> Assets.Default.UserDefinedImage1
                                            | 2 -> Assets.Default.UserDefinedImage2
                                            | _ -> failwithumf ()
                                        Some (editImageOpt imageNames[index] (asset index) field)
                                    else Some (false, field)
                                | (false, _) -> Some (false, field)
                            | None -> Some (false, field)
                        elif fieldInfo.Name = nameof material.PipelineNameOpt then
                            let mutable pipelineNameOpt = field :?> string voption
                            let mutable isSome = pipelineNameOpt.IsSome
                            ImGui.LabelLeftText fieldInfo.Name
                            let isSomeEdited = ImGui.Checkbox ("##" + fieldInfo.Name, &isSome)
                            if ImGui.IsItemFocused () then context.FocusProperty ()
                            if isSomeEdited then
                                if isSome
                                then pipelineNameOpt <- ValueSome Constants.Render.PipelineNameDefault
                                else pipelineNameOpt <- ValueNone
                            match pipelineNameOpt with
                            | ValueSome pipelineName ->
                                ImGui.SameLine ()
                                ImGui.SetNextItemWidth -1.0f
                                ImGui.PushID name
                                let descriptors = World.getUserDefinedPipeline3dDescriptors world
                                let pipelineNames = seq { Constants.Render.PipelineNameDefault; yield! descriptors.Keys }
                                let mutable pipelineNameEdited = false
                                if ImGui.BeginCombo ("##" + fieldInfo.Name, pipelineName) then
                                    for pipelineName' in pipelineNames do
                                        if String.notEmpty pipelineName' && ImGui.Selectable (pipelineName', (pipelineName' = pipelineName)) then
                                            if pipelineName <> pipelineName' then
                                                pipelineNameOpt <- ValueSome pipelineName'
                                                pipelineNameEdited <- true
                                    ImGui.EndCombo ()
                                if ImGui.IsItemFocused () then context.FocusProperty ()
                                ImGui.PopID ()
                                Some (isSomeEdited || pipelineNameEdited, pipelineNameOpt :> obj)
                            | ValueNone -> Some (isSomeEdited, pipelineNameOpt :> obj)
                        else None
                    | None -> None
                World.imGuiEditPropertyRecordPlus tryReplaceImageOpt false name (typeof<Material>) material context world
            | :? MaterialProperties as properties ->
                let editSettingOpt (settingName : string) (field : obj) =
                    let mutable valueOpt = field :?> single voption
                    let mutable isSome = valueOpt.IsSome
                    ImGui.LabelLeftText settingName
                    let isSomeEdited = ImGui.Checkbox ("##" + settingName, &isSome)
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    if isSomeEdited then
                        if isSome
                        then valueOpt <- ValueSome 0.0f
                        else valueOpt <- ValueNone
                    match valueOpt with
                    | ValueSome value ->
                        ImGui.SameLine ()
                        ImGui.SetNextItemWidth -1.0f
                        ImGui.PushID name
                        let mutable value = value
                        let valueEdited = ImGui.DragFloat ("##" + settingName, &value, context.SnapDrag)
                        if ImGui.IsItemFocused () then context.FocusProperty ()
                        ImGui.PopID ()
                        (isSomeEdited || valueEdited, ValueSome value :> obj)
                    | ValueNone -> (isSomeEdited, valueOpt :> obj)
                let tryReplaceSettingOpt (fieldInfo : PropertyInfo) (field : obj) =
                    match Seq.tryExactlyOne context.SelectedEntities with
                    | Some selectedEntity ->
                        let sharedSettingSubstring = "SharedSetting"
                        let userDefinedSettingSubstring = "UserDefinedSetting"
                        let optSubstring = "Opt"
                        if fieldInfo.Name.StartsWith sharedSettingSubstring && fieldInfo.Name.EndsWith optSubstring then
                            let indexStr = fieldInfo.Name.Substring (sharedSettingSubstring.Length, fieldInfo.Name.Length - sharedSettingSubstring.Length - optSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let settingNames =
                                    selectedEntity.GetFacets world
                                    |> Array.tryPick (fun facet -> Map.tryFind (getTypeName facet) Constants.Render.FacetSharedSettingNames)
                                    |> Option.defaultValue [||]
                                if index < settingNames.Length
                                then Some (editSettingOpt settingNames[index] field)
                                else Some (false, field)
                            | None -> Some (false, field)
                        elif fieldInfo.Name.StartsWith userDefinedSettingSubstring && fieldInfo.Name.EndsWith optSubstring then
                            let indexStr = fieldInfo.Name.Substring (userDefinedSettingSubstring.Length, fieldInfo.Name.Length - userDefinedSettingSubstring.Length - optSubstring.Length)
                            let indexOpt =
                                match Int32.TryParse indexStr with
                                | (true, number) -> Some number
                                | (false, _) -> None
                            match indexOpt with
                            | Some index ->
                                let pipelineName =
                                    match selectedEntity.TryGetProperty "Material" world with
                                    | Some property when (property.PropertyValue :? Material) ->
                                        let material = property.PropertyValue :?> Material
                                        match material.PipelineNameOpt with
                                        | ValueSome pipelineName -> pipelineName
                                        | ValueNone ->
                                            let surfaceIndex =
                                                match selectedEntity.TryGetProperty "SurfaceIndex" world with
                                                | Some property when (property.PropertyValue :? int) -> property.PropertyValue :?> int
                                                | Some _ | None -> 0 // NOTE: hard-coding first surface.
                                            match selectedEntity.TryGetProperty "StaticModel" world with
                                            | Some property when (property.PropertyValue :? StaticModel AssetTag) ->
                                                let staticModel = property.PropertyValue :?> StaticModel AssetTag
                                                match Metadata.tryGetStaticModelPipelineName surfaceIndex staticModel with
                                                | ValueSome pipelineName -> pipelineName
                                                | ValueNone -> Constants.Render.PipelineNameDefault
                                            | Some _ | None ->
                                                match selectedEntity.TryGetProperty "AnimatedModel" world with
                                                | Some property when (property.PropertyValue :? AnimatedModel AssetTag) ->
                                                    let animatedModel = property.PropertyValue :?> AnimatedModel AssetTag
                                                    match Metadata.tryGetAnimatedModelPipelineName surfaceIndex animatedModel with
                                                    | ValueSome pipelineName -> pipelineName
                                                    | ValueNone -> Constants.Render.PipelineNameDefault
                                                | Some _ | None -> Constants.Render.PipelineNameDefault
                                    | Some _ | None -> Constants.Render.PipelineNameDefault
                                let descriptors = World.getUserDefinedPipeline3dDescriptors world
                                match descriptors.TryGetValue pipelineName with
                                | (true, pipelineDescriptor) ->
                                    let settingNames = pipelineDescriptor.UserDefinedSettingNames
                                    if index < settingNames.Length
                                    then Some (editSettingOpt settingNames[index] field)
                                    else Some (false, field)
                                | (false, _) -> Some (false, field)
                            | None -> Some (false, field)
                        else None
                    | None -> None
                World.imGuiEditPropertyRecordPlus tryReplaceSettingOpt false name (typeof<MaterialProperties>) properties context world
            | :? AtmosphereProperties as atmosphereProperties ->
                let mutable atmosphereEdited = false
                let mutable planetRadius = atmosphereProperties.PlanetRadius
                let mutable atmosphereHeight = atmosphereProperties.AtmosphereHeight
                let mutable rayleighScatteringPerKm = atmosphereProperties.RayleighScatteringPerKm
                let mutable rayleighScaleHeight = atmosphereProperties.RayleighScaleHeight
                let mutable mieScatteringPerKm = atmosphereProperties.MieScatteringPerKm
                let mutable mieAbsorptionPerKm = atmosphereProperties.MieAbsorptionPerKm
                let mutable mieScaleHeight = atmosphereProperties.MieScaleHeight
                let mutable mieAsymmetry = atmosphereProperties.MieAsymmetry
                let mutable ozoneAbsorptionPerKm = atmosphereProperties.OzoneAbsorptionPerKm
                let mutable ozoneCenterAltitude = atmosphereProperties.OzoneCenterAltitude
                let mutable ozoneWidth = atmosphereProperties.OzoneWidth
                let mutable aerialPerspectiveDistanceScalar = atmosphereProperties.AerialPerspectiveDistanceScalar
                let mutable groundAlbedo = let color = atmosphereProperties.GroundAlbedo in color.V4
                let mutable groundAltitude = atmosphereProperties.GroundAltitude
                let mutable skyBrightness = atmosphereProperties.SkyBrightness
                let mutable starBrightness = atmosphereProperties.StarBrightness
                let mutable starDensity = atmosphereProperties.StarDensity
                let mutable cloudsEnabled = atmosphereProperties.CloudsEnabled
                let mutable cloudAltitudeBottom = atmosphereProperties.CloudAltitudeBottom
                let mutable cloudAltitudeTop = atmosphereProperties.CloudAltitudeTop
                let mutable cloudDensity = atmosphereProperties.CloudDensity
                let mutable cloudScale = atmosphereProperties.CloudScale
                let mutable cloudDiffusion = atmosphereProperties.CloudDiffusion
                let mutable cloudAmbientBrightness = atmosphereProperties.CloudAmbientBrightness
                let mutable cloudGroundBounceBrightness = atmosphereProperties.CloudGroundBounceBrightness
                ImGui.PushID name
                if ImGui.CollapsingHeader "Planet" then
                    atmosphereEdited <- ImGui.InputFloat (ImGui.LabelLeft "Planet Radius", &planetRadius, 10000.0f, 100000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Atmosphere Height", &atmosphereHeight, 1000.0f, 200000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Rayleigh Scattering" then
                    atmosphereEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Rayleigh Scattering Per Km", &rayleighScatteringPerKm, 0.0f, 0.1f, "%.6f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Rayleigh Scale Height", &rayleighScaleHeight, 100.0f, 32000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Mie Scattering" then
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Mie Scattering Per Km", &mieScatteringPerKm, 0.0f, 0.1f, "%.6f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Mie Absorption Per Km", &mieAbsorptionPerKm, 0.0f, 0.1f, "%.6f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Mie Scale Height", &mieScaleHeight, 100.0f, 10000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Mie Asymmetry", &mieAsymmetry, 0.0f, 0.99f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Ozone" then
                    atmosphereEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Ozone Absorption Per Km", &ozoneAbsorptionPerKm, 0.0f, 0.01f, "%.6f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ozone Center Altitude", &ozoneCenterAltitude, 0.0f, 100000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ozone Width", &ozoneWidth, 0.0f, 100000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Aerial Perspective" then
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Aerial Perspective Distance Scalar", &aerialPerspectiveDistanceScalar, 0.0f, 10.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Ground" then
                    atmosphereEdited <- ImGui.ColorEdit4 (ImGui.LabelLeft "Ground Albedo", &groundAlbedo) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ground Altitude", &groundAltitude, 0.0f, 20000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Sky" then
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Sky Brightness", &skyBrightness, 0.0f, 10.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Star Brightness", &starBrightness, 0.0f, 10.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Star Density", &starDensity, 0.0f, 0.2f, "%.3f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Clouds" then
                    atmosphereEdited <- ImGui.Checkbox (ImGui.LabelLeft "Clouds Enabled", &cloudsEnabled) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Altitude Bottom", &cloudAltitudeBottom, 0.0f, 20000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Altitude Top", &cloudAltitudeTop, 0.0f, 20000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Density", &cloudDensity, 0.0f, 0.128f, "%.4f") || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Scale", &cloudScale, 100.0f, 100000.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Diffusion", &cloudDiffusion, 0.0f, 1.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Ambient Brightness", &cloudAmbientBrightness, 0.0f, 4.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    atmosphereEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Ground Bounce Brightness", &cloudGroundBounceBrightness, 0.0f, 1.0f) || atmosphereEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.PopID ()
                if atmosphereEdited then
                    let atmosphereProperties =
                        { PlanetRadius = planetRadius
                          AtmosphereHeight = atmosphereHeight
                          RayleighScatteringPerKm = rayleighScatteringPerKm
                          RayleighScaleHeight = rayleighScaleHeight
                          MieScatteringPerKm = mieScatteringPerKm
                          MieAbsorptionPerKm = mieAbsorptionPerKm
                          MieScaleHeight = mieScaleHeight
                          MieAsymmetry = mieAsymmetry
                          OzoneAbsorptionPerKm = ozoneAbsorptionPerKm
                          OzoneCenterAltitude = ozoneCenterAltitude
                          OzoneWidth = ozoneWidth
                          AerialPerspectiveDistanceScalar = aerialPerspectiveDistanceScalar
                          GroundAlbedo = Color groundAlbedo
                          GroundAltitude = groundAltitude
                          SkyBrightness = skyBrightness
                          StarBrightness = starBrightness
                          StarDensity = starDensity
                          CloudsEnabled = cloudsEnabled
                          CloudAltitudeBottom = cloudAltitudeBottom
                          CloudAltitudeTop = cloudAltitudeTop
                          CloudDensity = cloudDensity
                          CloudScale = cloudScale
                          CloudDiffusion = cloudDiffusion
                          CloudAmbientBrightness = cloudAmbientBrightness
                          CloudGroundBounceBrightness = cloudGroundBounceBrightness }
                    (false, true, atmosphereProperties)
                else (false, false, atmosphereProperties)
            | :? WeatherState as weatherState ->
                let mutable weatherEdited = false
                let mutable cloudCoverage = weatherState.CloudCoverage
                let mutable cloudAltitudeBottom = weatherState.CloudAltitudeBottom
                let mutable cloudAltitudeTop = weatherState.CloudAltitudeTop
                let mutable cloudDensity = weatherState.CloudDensity
                let mutable cloudDiffusion = weatherState.CloudDiffusion
                let mutable cloudEvolution = weatherState.CloudEvolution
                let mutable windVelocity = weatherState.WindVelocity
                let mutable windStrength = weatherState.WindStrength
                let mutable waveHeight = weatherState.WaveHeight
                let mutable waveChoppiness = weatherState.WaveChoppiness
                let mutable shorePeriodSeconds = weatherState.ShorePeriod.SecondsF
                let mutable rain = weatherState.Rain
                let mutable rainWidth = weatherState.RainWidth
                let mutable snow = weatherState.Snow
                let mutable snowSize = weatherState.SnowSize
                let mutable foggingVariance = weatherState.FoggingVariance
                let mutable foggingVarianceScale = weatherState.FoggingVarianceScale
                let mutable foggingVarianceEvolution = weatherState.FoggingVarianceEvolution
                let mutable foggingThickness = weatherState.FoggingThickness
                let mutable distanceFogType = weatherState.DistanceFogType.Enumerate
                let mutable distanceFogStart = weatherState.DistanceFogStart
                let mutable distanceFogFinish = weatherState.DistanceFogFinish
                let mutable distanceFogDensity = weatherState.DistanceFogDensity
                let mutable distanceFogColor = let color = weatherState.DistanceFogColor in color.V4
                let mutable ssvfIntensity = weatherState.SsvfIntensity
                let mutable aerialPerspectiveDistanceScalar = weatherState.AerialPerspectiveDistanceScalar
                let mutable wetness = weatherState.Wetness
                let mutable snowCover = weatherState.SnowCover
                let mutable lightningFrequency = weatherState.LightningFrequency
                let mutable lightningBrightness = weatherState.LightningBrightness
                let mutable lightningDistance = weatherState.LightningDistance
                let mutable skyBoxAmbientColor = let color = weatherState.SkyBoxAmbientColor in color.V4
                let mutable skyBoxAmbientBrightness = weatherState.SkyBoxAmbientBrightness
                let mutable skyBoxColor = let color = weatherState.SkyBoxColor in color.V4
                let mutable skyBoxBrightness = weatherState.SkyBoxBrightness
                ImGui.Text name
                ImGui.PushID name
                ImGui.Indent ()
                if ImGui.CollapsingHeader "Clouds" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Coverage", &cloudCoverage, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Altitude Bottom", &cloudAltitudeBottom, 0.0f, 20000.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Altitude Top", &cloudAltitudeTop, 0.0f, 20000.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Density", &cloudDensity, 0.0f, 0.128f, "%.4f") || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Diffusion", &cloudDiffusion, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Cloud Evolution", &cloudEvolution, 0.0f, 4.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Wind" then
                    weatherEdited <- ImGui.SliderFloat2 (ImGui.LabelLeft "Wind Velocity", &windVelocity, -32.0f, 32.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Wind Strength", &windStrength, 0.0f, 2.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Waves" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Wave Height", &waveHeight, 0.0f, 8.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Wave Choppiness", &waveChoppiness, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Shore Period", &shorePeriodSeconds, single Constants.Water.ShorePeriodSecondsMin, 16.0f, "%.1f") || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Precipitation" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Rain", &rain, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Rain Width", &rainWidth, 0.0f, 0.1f, "%.4f") || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Snow", &snow, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Snow Size", &snowSize, 0.0f, 0.1f, "%.4f") || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Fogging" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Fogging Variance", &foggingVariance, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Fogging Variance Scale", &foggingVarianceScale, 1.0f, 512.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Fogging Variance Evolution", &foggingVarianceEvolution, 0.0f, 4.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.InputFloat (ImGui.LabelLeft "Fogging Thickness", &foggingThickness, 1.0f, 10.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Distance Fog" then
                    weatherEdited <- ImGui.Combo (ImGui.LabelLeft "Distance Fog Type", &distanceFogType, DistanceFogType.Names, DistanceFogType.Names.Length) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    if distanceFogType = LinearFog.Enumerate then
                        weatherEdited <- ImGui.InputFloat (ImGui.LabelLeft "Distance Fog Start", &distanceFogStart, 1.0f, 10.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        weatherEdited <- ImGui.InputFloat (ImGui.LabelLeft "Distance Fog Finish", &distanceFogFinish, 1.0f, 10.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    else
                        weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Distance Fog Density", &distanceFogDensity, 0.0f, 0.1f, "%.4f") || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.ColorEdit4 (ImGui.LabelLeft "Distance Fog Color", &distanceFogColor) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Volumetric Fog" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssvf Intensity", &ssvfIntensity, 0.0f, 5.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Aerial Perspective" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Aerial Perspective Distance Scalar", &aerialPerspectiveDistanceScalar, 0.0f, 10.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Surfaces" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Wetness", &wetness, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Snow Cover", &snowCover, 0.0f, 1.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Lightning" then
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Lightning Frequency", &lightningFrequency, 0.0f, 20.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Lightning Brightness", &lightningBrightness, 0.0f, 100.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat2 (ImGui.LabelLeft "Lightning Distance", &lightningDistance, 0.0f, 10000.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Sky Box" then
                    weatherEdited <- ImGui.ColorEdit4 (ImGui.LabelLeft "Sky Box Ambient Color", &skyBoxAmbientColor) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Sky Box Ambient Brightness", &skyBoxAmbientBrightness, 0.0f, 2.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.ColorEdit4 (ImGui.LabelLeft "Sky Box Color", &skyBoxColor) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    weatherEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Sky Box Brightness", &skyBoxBrightness, 0.0f, 2.0f) || weatherEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.Unindent ()
                ImGui.PopID ()
                if weatherEdited then
                    let weatherState =
                        { CloudCoverage = cloudCoverage
                          CloudAltitudeBottom = cloudAltitudeBottom
                          CloudAltitudeTop = cloudAltitudeTop
                          CloudDensity = cloudDensity
                          CloudDiffusion = cloudDiffusion
                          CloudEvolution = cloudEvolution
                          WindVelocity = windVelocity
                          WindStrength = windStrength
                          WaveHeight = max waveHeight 0.0f
                          WaveChoppiness = waveChoppiness
                          ShorePeriod =
                            if shorePeriodSeconds <> weatherState.ShorePeriod.SecondsF
                            then max (GameTime.ofSeconds (double shorePeriodSeconds)) (GameTime.ofSeconds Constants.Water.ShorePeriodSecondsMin)
                            else weatherState.ShorePeriod
                          Rain = rain
                          RainWidth = rainWidth
                          Snow = snow
                          SnowSize = snowSize
                          FoggingVariance = foggingVariance
                          FoggingVarianceScale = foggingVarianceScale
                          FoggingVarianceEvolution = foggingVarianceEvolution
                          FoggingThickness = max foggingThickness 0.0f
                          DistanceFogType = DistanceFogType.makeFromEnumeration distanceFogType
                          DistanceFogStart = distanceFogStart
                          DistanceFogFinish = distanceFogFinish
                          DistanceFogDensity = distanceFogDensity
                          DistanceFogColor = Color distanceFogColor
                          SsvfIntensity = ssvfIntensity
                          AerialPerspectiveDistanceScalar = aerialPerspectiveDistanceScalar
                          Wetness = wetness
                          SnowCover = snowCover
                          LightningFrequency = lightningFrequency
                          LightningBrightness = lightningBrightness
                          LightningDistance = lightningDistance
                          SkyBoxAmbientColor = Color skyBoxAmbientColor
                          SkyBoxAmbientBrightness = skyBoxAmbientBrightness
                          SkyBoxColor = Color skyBoxColor
                          SkyBoxBrightness = skyBoxBrightness }
                    (false, true, weatherState)
                else (false, false, weatherState)
            | :? Justification as justification ->
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty justification context
                let justification =
                    if caseNameEdited then
                        match caseName with
                        | nameof Justified -> Justified (JustifyCenter, JustifyMiddle)
                        | nameof Unjustified -> Unjustified true
                        | _ -> failwithumf ()
                    else justification
                ImGui.Indent ()
                let (edited, justification) =
                    match justification with
                    | Unjustified wrapped ->
                        let (_, edited, wrapped) = World.imGuiEditProperty "Wrapped" (getType wrapped) wrapped context world
                        (caseNameEdited || edited, Unjustified (wrapped :?> bool))
                    | Justified (h, v) ->
                        let (_, edited, h) = World.imGuiEditProperty "JustificationH" (getType h) h context world
                        let (_, edited2, v) = World.imGuiEditProperty "JustificationV" (getType v) v context world
                        ImGui.Text "(wrapping unavailable when justified)"
                        (caseNameEdited || edited || edited2, Justified (h :?> JustificationHorizontal, v :?> JustificationVertical))
                ImGui.Unindent ()
                (false, edited, justification)
            | :? FlowLimit as limit ->
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty limit context
                let limit =
                    if caseNameEdited then
                        match caseName with
                        | nameof FlowParent -> FlowParent
                        | nameof FlowUnlimited -> FlowUnlimited
                        | nameof FlowTo -> FlowTo 32.0f
                        | _ -> failwithumf ()
                    else limit
                ImGui.Indent ()
                let (edited, value) =
                    match limit with
                    | FlowParent -> (caseNameEdited, limit)
                    | FlowUnlimited -> (caseNameEdited, limit)
                    | FlowTo limit ->
                        let (_, edited, limit) = World.imGuiEditProperty "Limit" (getType limit) limit context world
                        (caseNameEdited || edited, FlowTo (limit :?> single))
                ImGui.Unindent ()
                (false, edited, value)
            | :? BodyShape as bodyShape ->
                World.imGuiEditBodyShape name bodyShape context world
            | :? Gravity as gravity ->
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty gravity context
                let gravity =
                    if caseNameEdited then
                        match caseName with
                        | nameof GravityWorld -> GravityWorld
                        | nameof GravityOverride -> GravityOverride Constants.Physics.GravityDefault
                        | nameof GravityScale -> GravityScale 1.0f
                        | nameof GravityIgnore -> GravityIgnore
                        | _ -> failwithumf ()
                    else gravity
                ImGui.Indent ()
                let (edited, gravity) =
                    match gravity with
                    | GravityWorld -> (caseNameEdited, gravity)
                    | GravityOverride gravity ->
                        let (_, edited, gravity) = World.imGuiEditProperty "Gravity" (getType gravity) gravity context world
                        (caseNameEdited || edited, GravityOverride (gravity :?> Vector3))
                    | GravityScale scale ->
                        let (_, edited, scale) = World.imGuiEditProperty "Scale" (getType scale) scale context world
                        (caseNameEdited || edited, GravityScale (scale :?> single))
                    | GravityIgnore -> (caseNameEdited, gravity)
                ImGui.Unindent ()
                (false, edited, gravity)
            | :? Layout as layout ->
                let (_, caseNameEdited, caseName) = World.imGuiSelectCase name ty layout context
                let layout =
                    if caseNameEdited then
                        match caseName with
                        | nameof Flow -> Flow (FlowDownward, FlowParent)
                        | nameof Dock -> Dock (v4Dup 8.0f, false, true)
                        | nameof Grid -> Grid (v2iDup 2, None, true)
                        | nameof Manual -> Manual
                        | _ -> failwithumf ()
                    else layout
                ImGui.Indent ()
                let (edited, layout) =
                    match layout with // NOTE: we explicitly ignore any promotions that would take place here because we should be safe to presume there are none.
                    | Flow (direction, limit) ->
                        let (_, edited, direction) = World.imGuiEditProperty "FlowDirection" (getType direction) direction context world
                        if direction = FlowLeftward || direction = FlowUpward then ImGui.SameLine (); ImGui.Text "(not implemented)" // TODO: P1: remove this line when implemented.
                        let (_, edited2, limit) = World.imGuiEditProperty "FlowLimit" (getType limit) limit context world
                        (caseNameEdited || edited || edited2, Flow (direction :?> FlowDirection, limit :?> FlowLimit))
                    | Dock (margins, percentageBased, resizeChildren) ->
                        let (_, edited, margins) = World.imGuiEditProperty "Margins" (getType margins) margins context world
                        let (_, edited2, percentageBased) = World.imGuiEditProperty "PercentageBased" (getType percentageBased) percentageBased context world
                        ImGui.SameLine (); ImGui.Text "(not implemented)" // TODO: P1: remove this line when implemented.
                        let (_, edited3, resizeChildren) = World.imGuiEditProperty "ResizeChildren" (getType resizeChildren) resizeChildren context world
                        ImGui.SameLine (); ImGui.Text "(not implemented)" // TODO: P1: remove this line when implemented.
                        (caseNameEdited || edited || edited2 || edited3, Dock (margins :?> Vector4, percentageBased :?> bool, resizeChildren :?> bool))
                    | Grid (dims, flowDirectionOpt, resizeChildren) ->
                        let (_, edited, dims) = World.imGuiEditProperty "Dims" (getType dims) dims context world
                        let (_, edited2, flowDirectionOpt) = World.imGuiEditProperty "FlowDirectionOpt" (getType flowDirectionOpt) flowDirectionOpt context world
                        let (_, edited3, resizeChildren) = World.imGuiEditProperty "ResizeChildren" (getType resizeChildren) resizeChildren context world
                        (caseNameEdited || edited || edited2 || edited3, Grid (dims :?> Vector2i, flowDirectionOpt :?> FlowDirection option, resizeChildren :?> bool))
                    | Manual -> (caseNameEdited, layout)
                ImGui.Unindent ()
                (false, edited, layout)
            | :? Lighting3dConfig as lighting3dConfig ->
                let mutable lighting3dEdited = false
                let mutable occlusionCullingEnabled = lighting3dConfig.OcclusionCullingEnabled
                let mutable lightCutoffMargin = lighting3dConfig.LightCutoffMargin
                let mutable lightAmbientBoostCutoff = lighting3dConfig.LightAmbientBoostCutoff
                let mutable lightAmbientBoostIntensity = lighting3dConfig.LightAmbientBoostIntensity
                let mutable lightShadowSamples = lighting3dConfig.LightShadowSamples
                let mutable lightShadowBias = lighting3dConfig.LightShadowBias
                let mutable lightShadowSampleScalar = lighting3dConfig.LightShadowSampleScalar
                let mutable lightShadowExponents = lighting3dConfig.LightShadowExponents
                let mutable lightShadowVistaEnabled = lighting3dConfig.LightShadowVistaEnabled
                let mutable lightShadowRadius = lighting3dConfig.LightShadowRadius
                let mutable lightShadowDensity = lighting3dConfig.LightShadowDensity
                let mutable lightMapSingletonBlendMargin = lighting3dConfig.LightMapSingletonBlendMargin
                let mutable lightExposure = lighting3dConfig.LightExposure
                let mutable autoExposureEnabled = lighting3dConfig.AutoExposureEnabled
                let mutable autoExposureStrength = lighting3dConfig.AutoExposureStrength
                let mutable autoExposureReference = lighting3dConfig.AutoExposureReference
                let mutable autoExposureCenterWeighted = lighting3dConfig.AutoExposureCenterWeighted
                let mutable autoExposurePercentileMin = lighting3dConfig.AutoExposurePercentileMin
                let mutable autoExposurePercentileMax = lighting3dConfig.AutoExposurePercentileMax
                let mutable autoExposureScalarMin = lighting3dConfig.AutoExposureScalarMin
                let mutable autoExposureScalarMax = lighting3dConfig.AutoExposureScalarMax
                let mutable autoExposureLightAdaptationSpeed = lighting3dConfig.AutoExposureLightAdaptationSpeed
                let mutable autoExposureDarkAdaptationSpeed = lighting3dConfig.AutoExposureDarkAdaptationSpeed
                let mutable toneMapType = lighting3dConfig.ToneMapType.Enumerate
                let mutable toneMapSlope = lighting3dConfig.ToneMapSlope
                let mutable toneMapOffset = lighting3dConfig.ToneMapOffset
                let mutable toneMapPower = lighting3dConfig.ToneMapPower
                let mutable toneMapSaturation = lighting3dConfig.ToneMapSaturation
                let mutable toneMapWhitePoint = lighting3dConfig.ToneMapWhitePoint
                let mutable colorGradeStrength = lighting3dConfig.ColorGradeStrength
                let mutable colorGradeLut = lighting3dConfig.ColorGradeLut
                let mutable foggingVariance = lighting3dConfig.FoggingVariance
                let mutable foggingVarianceScale = lighting3dConfig.FoggingVarianceScale
                let mutable foggingBaseHeight = lighting3dConfig.FoggingBaseHeight
                let mutable foggingThickness = lighting3dConfig.FoggingThickness
                let mutable distanceFogEnabled = lighting3dConfig.DistanceFogEnabled
                let mutable distanceFogType = lighting3dConfig.DistanceFogType.Enumerate
                let mutable distanceFogStart = lighting3dConfig.DistanceFogStart
                let mutable distanceFogFinish = lighting3dConfig.DistanceFogFinish
                let mutable distanceFogDensity = lighting3dConfig.DistanceFogDensity
                let mutable distanceFogColor = let color = lighting3dConfig.DistanceFogColor in color.V4
                let mutable distanceFogObstructing = lighting3dConfig.DistanceFogObstructing
                let mutable decalsEnabled = lighting3dConfig.DecalsEnabled
                let mutable sssEnabled = lighting3dConfig.SssEnabled
                let mutable ssaoEnabled = lighting3dConfig.SsaoEnabled
                let mutable ssaoIntensity = lighting3dConfig.SsaoIntensity
                let mutable ssaoBias = lighting3dConfig.SsaoBias
                let mutable ssaoRadius = lighting3dConfig.SsaoRadius
                let mutable ssaoDistanceMax = lighting3dConfig.SsaoDistanceMax
                let mutable ssgiEnabled = lighting3dConfig.SsgiEnabled
                let mutable ssgiIntensity = lighting3dConfig.SsgiIntensity
                let mutable ssgiSteps = lighting3dConfig.SsgiSteps
                let mutable ssgiDistanceMax = lighting3dConfig.SsgiDistanceMax
                let mutable ssgiRayThickness = lighting3dConfig.SsgiRayThickness
                let mutable ssgiLuminanceMax = lighting3dConfig.SsgiLuminanceMax
                let mutable ssgiTemporal = lighting3dConfig.SsgiTemporal
                let mutable ssgiTemporalBlend = lighting3dConfig.SsgiTemporalBlend
                let mutable ssgiTemporalClipGamma = lighting3dConfig.SsgiTemporalClipGamma
                let mutable ssvfEnabled = lighting3dConfig.SsvfEnabled
                let mutable ssvfIntensity = lighting3dConfig.SsvfIntensity
                let mutable ssvfSteps = lighting3dConfig.SsvfSteps
                let mutable ssvfAsymmetry = lighting3dConfig.SsvfAsymmetry
                let mutable ssrlEnabled = lighting3dConfig.SsrlEnabled
                let mutable ssrlIntensity = lighting3dConfig.SsrlIntensity
                let mutable ssrlBoost = lighting3dConfig.SsrlBoost
                let mutable ssrlTemporal = lighting3dConfig.SsrlTemporal
                let mutable ssrlTemporalBlend = lighting3dConfig.SsrlTemporalBlend
                let mutable ssrlDetail = lighting3dConfig.SsrlDetail
                let mutable ssrlRefinementsMax = lighting3dConfig.SsrlRefinementsMax
                let mutable ssrlRayThickness = lighting3dConfig.SsrlRayThickness
                let mutable ssrlTowardEyeCutoff = lighting3dConfig.SsrlTowardEyeCutoff
                let mutable ssrlDistanceCutoff = lighting3dConfig.SsrlDistanceCutoff
                let mutable ssrlDistanceCutoffMargin = lighting3dConfig.SsrlDistanceCutoffMargin
                let mutable ssrlRoughnessCutoff = lighting3dConfig.SsrlRoughnessCutoff
                let mutable ssrlRoughnessCutoffMargin = lighting3dConfig.SsrlRoughnessCutoffMargin
                let mutable ssrlSlopeCutoff = lighting3dConfig.SsrlSlopeCutoff
                let mutable ssrlSlopeCutoffMargin = lighting3dConfig.SsrlSlopeCutoffMargin
                let mutable ssrlEdgeHorizontalMargin = lighting3dConfig.SsrlEdgeHorizontalMargin
                let mutable ssrlEdgeVerticalMargin = lighting3dConfig.SsrlEdgeVerticalMargin
                let mutable ssrrEnabled = lighting3dConfig.SsrrEnabled
                let mutable ssrrIntensity = lighting3dConfig.SsrrIntensity
                let mutable ssrrDetail = lighting3dConfig.SsrrDetail
                let mutable ssrrRefinementsMax = lighting3dConfig.SsrrRefinementsMax
                let mutable ssrrRayThickness = lighting3dConfig.SsrrRayThickness
                let mutable ssrrDistanceCutoff = lighting3dConfig.SsrrDistanceCutoff
                let mutable ssrrDistanceCutoffMargin = lighting3dConfig.SsrrDistanceCutoffMargin
                let mutable ssrrEdgeHorizontalMargin = lighting3dConfig.SsrrEdgeHorizontalMargin
                let mutable ssrrEdgeVerticalMargin = lighting3dConfig.SsrrEdgeVerticalMargin
                let mutable bloomEnabled = lighting3dConfig.BloomEnabled
                let mutable bloomIntensity = lighting3dConfig.BloomIntensity
                let mutable bloomThreshold = lighting3dConfig.BloomThreshold
                let mutable bloomKarisAverageEnabled = lighting3dConfig.BloomKarisAverageEnabled
                let mutable bloomFilterRadius = lighting3dConfig.BloomFilterRadius
                let mutable depthOfFieldEnabled = lighting3dConfig.DepthOfFieldEnabled
                let mutable depthOfFieldFocalType = lighting3dConfig.DepthOfFieldFocalType.Enumerate
                let mutable depthOfFieldBlurRadius = lighting3dConfig.DepthOfFieldBlurRadius
                let mutable depthOfFieldNearStrength = lighting3dConfig.DepthOfFieldNearStrength
                let mutable depthOfFieldFarStrength = lighting3dConfig.DepthOfFieldFarStrength
                let mutable depthOfFieldNearDistance = lighting3dConfig.DepthOfFieldNearDistance
                let mutable depthOfFieldFarDistance = lighting3dConfig.DepthOfFieldFarDistance
                let mutable depthOfFieldFocalDistance = lighting3dConfig.DepthOfFieldFocalDistance
                let mutable depthOfFieldAperture = lighting3dConfig.DepthOfFieldAperture
                let mutable depthOfFieldFocalPoint = lighting3dConfig.DepthOfFieldFocalPoint
                let mutable depthOfFieldFocalRadius = lighting3dConfig.DepthOfFieldFocalRadius
                let mutable depthOfFieldFocalAdaptationSpeed = lighting3dConfig.DepthOfFieldFocalAdaptationSpeed
                let mutable chromaticAberrationEnabled = lighting3dConfig.ChromaticAberrationEnabled
                let mutable chromaticAberrationChannelOffsets = lighting3dConfig.ChromaticAberrationChannelOffsets
                let mutable chromaticAberrationFocalPoint = lighting3dConfig.ChromaticAberrationFocalPoint
                ImGui.PushID name
                if ImGui.CollapsingHeader "Occlusion Culling" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Occlusion Culling Enabled", &occlusionCullingEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Light and Shadows" then
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Cutoff Margin", &lightCutoffMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Ambient Boost Cutoff", &lightAmbientBoostCutoff, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Ambient Boost Intensity", &lightAmbientBoostIntensity, 0.0f, 5.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderInt (ImGui.LabelLeft "Light Shadow Samples", &lightShadowSamples, 0, 5) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Shadow Bias", &lightShadowBias, 0.0f, 0.05f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Shadow Sample Scalar", &lightShadowSampleScalar, 0.0f, 0.05f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat4 (ImGui.LabelLeft "Light Shadow Exponents", &lightShadowExponents, 0.0f, 88.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Light Shadow Vista Enabled", &lightShadowVistaEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Shadow Radius", &lightShadowRadius, 0.0f, 5.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Shadow Density", &lightShadowDensity, 0.0f, 32.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Map Singleton Blend Margin", &lightMapSingletonBlendMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Exposure / Tone Mapping" then
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Light Exposure", &lightExposure, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Auto Exposure Enabled", &autoExposureEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Strength", &autoExposureStrength, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.LabelLeftText "Auto Exposure Reference"
                    ImGui.SetNextItemWidth (-19.0f - ImGui.GetStyle().ItemSpacing.X) // NOTE: leaves room for the capture button.
                    lighting3dEdited <- ImGui.SliderFloat ("##autoExposureReference", &autoExposureReference, 0.0f, 2.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.SameLine ()
                    ImGui.PushID "##captureAutoExposureReference"
                    let luminance3dAdaptedOpt = World.getLuminance3dAdaptedOpt world // NOTE: some only when adapting.
                    ImGui.BeginDisabled luminance3dAdaptedOpt.IsNone
                    if ImGui.Button ("@", v2Dup 19.0f) then
                        autoExposureReference <- luminance3dAdaptedOpt.Value // keeps the current look here
                        lighting3dEdited <- true
                    if ImGui.IsItemFocused () then context.FocusProperty ()
                    ImGui.EndDisabled ()
                    ImGui.PopID ()
                    if ImGui.IsItemHovered (ImGuiHoveredFlags.DelayNormal ||| ImGuiHoveredFlags.AllowWhenDisabled) && ImGui.BeginTooltip () then
                        ImGui.Text "Set the reference to the current luminance, so this view keeps its look."
                        ImGui.Text "Available while auto-exposure is running."
                        ImGui.EndTooltip ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Auto Exposure Center Weighted", &autoExposureCenterWeighted) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Percentile Min", &autoExposurePercentileMin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Percentile Max", &autoExposurePercentileMax, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Scalar Min", &autoExposureScalarMin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Scalar Max", &autoExposureScalarMax, 1.0f, 16.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Light Adaptation Speed", &autoExposureLightAdaptationSpeed, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Auto Exposure Dark Adaptation Speed", &autoExposureDarkAdaptationSpeed, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Combo (ImGui.LabelLeft "Tone Map Type", &toneMapType, ToneMapType.Names, ToneMapType.Names.Length) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    if toneMapType = AgXToneMap.Enumerate then
                        lighting3dEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Tone Map Slope", &toneMapSlope, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Tone Map Offset", &toneMapOffset, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Tone Map Power", &toneMapPower, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Tone Map Saturation", &toneMapSaturation, 0.0f, 2.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    if toneMapType = ReinhardExtendedToneMap.Enumerate then
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Tone Map White Point", &toneMapWhitePoint, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Color Grading" then
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Color Grade Strength", &colorGradeStrength, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    let (_, colorGradeLutEdited, colorGradeLut') = World.imGuiEditProperty "Color Grade Lut" typeof<Image AssetTag> colorGradeLut context world
                    if colorGradeLutEdited then
                        colorGradeLut <- colorGradeLut' :?> Image AssetTag
                        lighting3dEdited <- true
                if ImGui.CollapsingHeader "Fogging" then
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Fogging Variance", &foggingVariance, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Fogging Variance Scale", &foggingVarianceScale, 1.0f, 512.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.InputFloat (ImGui.LabelLeft "Fogging Base Height", &foggingBaseHeight, 1.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.InputFloat (ImGui.LabelLeft "Fogging Thickness", &foggingThickness, 1.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Distance Fog" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Distance Fog Enabled", &distanceFogEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Combo (ImGui.LabelLeft "Distance Fog Type", &distanceFogType, DistanceFogType.Names, DistanceFogType.Names.Length) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    if distanceFogType = LinearFog.Enumerate then
                        lighting3dEdited <- ImGui.InputFloat (ImGui.LabelLeft "Distance Fog Start", &distanceFogStart, 1.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.InputFloat (ImGui.LabelLeft "Distance Fog Finish", &distanceFogFinish, 1.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    else
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Distance Fog Density", &distanceFogDensity, 0.0f, 0.1f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.ColorEdit4 (ImGui.LabelLeft "Distance Fog Color", &distanceFogColor) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Distance Fog Obstructing", &distanceFogObstructing) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Decals" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Decals Enabled", &decalsEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Sub-Surface Scattering" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Sss Enabled", &sssEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Ambient Occlusion" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssao Enabled", &ssaoEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssao Intensity", &ssaoIntensity, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssao Bias", &ssaoBias, 0.0f, 0.1f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssao Radius", &ssaoRadius, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssao Distance Max", &ssaoDistanceMax, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Global Illumination" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssgi Enabled", &ssgiEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Intensity", &ssgiIntensity, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderInt (ImGui.LabelLeft "Ssgi Steps", &ssgiSteps, 1, Constants.Render.SsgiStepsMax) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Distance Max", &ssgiDistanceMax, 0.0f, 16.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Ray Thickness", &ssgiRayThickness, 0.0f, 2.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Luminance Max", &ssgiLuminanceMax, 0.0f, 16.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssgi Temporal", &ssgiTemporal) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Temporal Blend", &ssgiTemporalBlend, 0.01f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssgi Temporal Clip Gamma", &ssgiTemporalClipGamma, 0.0f, 16.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Volumetric Fog" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssvf Enabled", &ssvfEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssvf Intensity", &ssvfIntensity, 0.0f, 5.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderInt (ImGui.LabelLeft "Ssvf Steps", &ssvfSteps, 0, 128) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssvf Asymmetry", &ssvfAsymmetry, -1.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Reflection" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssrl Enabled", &ssrlEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Intensity", &ssrlIntensity, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Boost", &ssrlBoost, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssrl Temporal", &ssrlTemporal) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Temporal Blend", &ssrlTemporalBlend, 0.01f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Detail", &ssrlDetail, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderInt (ImGui.LabelLeft "Ssrl Refinements Max", &ssrlRefinementsMax, 0, 32) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Ray Thickness", &ssrlRayThickness, 0.0f, 0.1f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Toward Eye Cutoff", &ssrlTowardEyeCutoff, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Distance Cutoff", &ssrlDistanceCutoff, 0.0f, 128.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Distance Cutoff Margin", &ssrlDistanceCutoffMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Roughness Cutoff", &ssrlRoughnessCutoff, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Roughness Cutoff Margin", &ssrlRoughnessCutoffMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Slope Cutoff", &ssrlSlopeCutoff, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Slope Cutoff Margin", &ssrlSlopeCutoffMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Edge Horizontal Margin", &ssrlEdgeHorizontalMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrl Edge Vertical Margin", &ssrlEdgeVerticalMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Screen-Space Refraction" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Ssrr Enabled", &ssrrEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Intensity", &ssrrIntensity, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Detail", &ssrrDetail, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderInt (ImGui.LabelLeft "Ssrr Refinements Max", &ssrrRefinementsMax, 0, 32) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Ray Thickness", &ssrrRayThickness, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Distance Cutoff", &ssrrDistanceCutoff, 0.0f, 128.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Distance Cutoff Margin", &ssrrDistanceCutoffMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Edge Horizontal Margin", &ssrrEdgeHorizontalMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Ssrr Edge Vertical Margin", &ssrrEdgeVerticalMargin, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Bloom" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Bloom Enabled", &bloomEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Bloom Intensity", &bloomIntensity, 0.0f, 0.5f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Bloom Threshold", &bloomThreshold, 0.0f, 5.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Bloom Karis Average Enabled", &bloomKarisAverageEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Bloom Filter Radius", &bloomFilterRadius, 0.0f, 0.01f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Depth of Field" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Depth of Field Enabled", &depthOfFieldEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.Combo (ImGui.LabelLeft "Depth of Field Focal Type", &depthOfFieldFocalType, FocalType.Names, FocalType.Names.Length) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Blur Radius", &depthOfFieldBlurRadius, 0.0f, 20.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    if depthOfFieldFocalType = StaticFocalDistance.Enumerate then
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Near Strength", &depthOfFieldNearStrength, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Far Strength", &depthOfFieldFarStrength, 0.0f, 1.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Near Distance", &depthOfFieldNearDistance, 0.0f, 128.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Far Distance", &depthOfFieldFarDistance, 0.0f, 128.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Focal Distance", &depthOfFieldFocalDistance, 0.0f, 64.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    elif depthOfFieldFocalType = DynamicFocalDistance.Enumerate then
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Aperture", &depthOfFieldAperture, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat2 (ImGui.LabelLeft "Depth of Field Focal Point", &depthOfFieldFocalPoint, -0.5f, 0.5f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Focal Radius", &depthOfFieldFocalRadius, 0.0f, 0.5f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                        lighting3dEdited <- ImGui.SliderFloat (ImGui.LabelLeft "Depth of Field Focal Adaptation Speed", &depthOfFieldFocalAdaptationSpeed, 0.0f, 10.0f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.CollapsingHeader "Chromatic Aberration" then
                    lighting3dEdited <- ImGui.Checkbox (ImGui.LabelLeft "Chromatic Aberration Enabled", &chromaticAberrationEnabled) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat3 (ImGui.LabelLeft "Chromatic Aberration Channel Offsets", &chromaticAberrationChannelOffsets, -0.02f, 0.02f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                    lighting3dEdited <- ImGui.SliderFloat2 (ImGui.LabelLeft "Chromatic Aberration Focal Point", &chromaticAberrationFocalPoint, -0.5f, 0.5f) || lighting3dEdited; if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.PopID ()
                if lighting3dEdited then
                    let lighting3dConfig =
                        { OcclusionCullingEnabled = occlusionCullingEnabled
                          LightCutoffMargin = lightCutoffMargin
                          LightAmbientBoostCutoff = lightAmbientBoostCutoff
                          LightAmbientBoostIntensity = lightAmbientBoostIntensity
                          LightShadowSamples = lightShadowSamples
                          LightShadowBias = lightShadowBias
                          LightShadowSampleScalar = lightShadowSampleScalar
                          LightShadowExponents = lightShadowExponents
                          LightShadowVistaEnabled = lightShadowVistaEnabled
                          LightShadowRadius = lightShadowRadius
                          LightShadowDensity = lightShadowDensity
                          LightMapSingletonBlendMargin = lightMapSingletonBlendMargin
                          LightExposure = lightExposure
                          AutoExposureEnabled = autoExposureEnabled
                          AutoExposureStrength = autoExposureStrength
                          AutoExposureReference = autoExposureReference
                          AutoExposureCenterWeighted = autoExposureCenterWeighted
                          AutoExposurePercentileMin = autoExposurePercentileMin
                          AutoExposurePercentileMax = autoExposurePercentileMax
                          AutoExposureScalarMin = autoExposureScalarMin
                          AutoExposureScalarMax = autoExposureScalarMax
                          AutoExposureLightAdaptationSpeed = autoExposureLightAdaptationSpeed
                          AutoExposureDarkAdaptationSpeed = autoExposureDarkAdaptationSpeed
                          ToneMapType = ToneMapType.makeFromEnumeration toneMapType
                          ToneMapSlope = toneMapSlope
                          ToneMapOffset = toneMapOffset
                          ToneMapPower = toneMapPower
                          ToneMapSaturation = toneMapSaturation
                          ToneMapWhitePoint = toneMapWhitePoint
                          ColorGradeStrength = colorGradeStrength
                          ColorGradeLut = colorGradeLut
                          FoggingVariance = foggingVariance
                          FoggingVarianceScale = foggingVarianceScale
                          FoggingVarianceOffset = lighting3dConfig.FoggingVarianceOffset
                          FoggingBaseHeight = foggingBaseHeight
                          FoggingThickness = max foggingThickness 0.0f
                          DistanceFogEnabled = distanceFogEnabled
                          DistanceFogType = DistanceFogType.makeFromEnumeration distanceFogType
                          DistanceFogStart = distanceFogStart
                          DistanceFogFinish = distanceFogFinish
                          DistanceFogDensity = distanceFogDensity
                          DistanceFogColor = Color distanceFogColor
                          DistanceFogObstructing = distanceFogObstructing
                          DecalsEnabled = decalsEnabled
                          SssEnabled = sssEnabled
                          SsaoEnabled = ssaoEnabled
                          SsaoIntensity = ssaoIntensity
                          SsaoBias = ssaoBias
                          SsaoRadius = ssaoRadius
                          SsaoDistanceMax = ssaoDistanceMax
                          SsgiEnabled = ssgiEnabled
                          SsgiIntensity = ssgiIntensity
                          SsgiSteps = ssgiSteps
                          SsgiDistanceMax = ssgiDistanceMax
                          SsgiRayThickness = ssgiRayThickness
                          SsgiLuminanceMax = ssgiLuminanceMax
                          SsgiTemporal = ssgiTemporal
                          SsgiTemporalBlend = ssgiTemporalBlend
                          SsgiTemporalClipGamma = ssgiTemporalClipGamma
                          SsvfEnabled = ssvfEnabled
                          SsvfSteps = ssvfSteps
                          SsvfIntensity = ssvfIntensity
                          SsvfAsymmetry = ssvfAsymmetry
                          SsrlEnabled = ssrlEnabled
                          SsrlIntensity = ssrlIntensity
                          SsrlBoost = ssrlBoost
                          SsrlTemporal = ssrlTemporal
                          SsrlTemporalBlend = ssrlTemporalBlend
                          SsrlDetail = ssrlDetail
                          SsrlRefinementsMax = ssrlRefinementsMax
                          SsrlRayThickness = ssrlRayThickness
                          SsrlTowardEyeCutoff = ssrlTowardEyeCutoff
                          SsrlDistanceCutoff = ssrlDistanceCutoff
                          SsrlDistanceCutoffMargin = ssrlDistanceCutoffMargin
                          SsrlRoughnessCutoff = ssrlRoughnessCutoff
                          SsrlRoughnessCutoffMargin = ssrlRoughnessCutoffMargin
                          SsrlSlopeCutoff = ssrlSlopeCutoff
                          SsrlSlopeCutoffMargin = ssrlSlopeCutoffMargin
                          SsrlEdgeHorizontalMargin = ssrlEdgeHorizontalMargin
                          SsrlEdgeVerticalMargin = ssrlEdgeVerticalMargin
                          SsrrEnabled = ssrrEnabled
                          SsrrIntensity = ssrrIntensity
                          SsrrDetail = ssrrDetail
                          SsrrRefinementsMax = ssrrRefinementsMax
                          SsrrRayThickness = ssrrRayThickness
                          SsrrDistanceCutoff = ssrrDistanceCutoff
                          SsrrDistanceCutoffMargin = ssrrDistanceCutoffMargin
                          SsrrEdgeHorizontalMargin = ssrrEdgeHorizontalMargin
                          SsrrEdgeVerticalMargin = ssrrEdgeVerticalMargin
                          BloomEnabled = bloomEnabled
                          BloomIntensity = bloomIntensity
                          BloomThreshold = bloomThreshold
                          BloomKarisAverageEnabled = bloomKarisAverageEnabled
                          BloomFilterRadius = bloomFilterRadius
                          DepthOfFieldEnabled = depthOfFieldEnabled
                          DepthOfFieldFocalType = FocalType.makeFromEnumeration depthOfFieldFocalType
                          DepthOfFieldBlurRadius = depthOfFieldBlurRadius
                          DepthOfFieldNearStrength = depthOfFieldNearStrength
                          DepthOfFieldFarStrength = depthOfFieldFarStrength
                          DepthOfFieldNearDistance = depthOfFieldNearDistance
                          DepthOfFieldFarDistance = depthOfFieldFarDistance
                          DepthOfFieldFocalDistance = depthOfFieldFocalDistance
                          DepthOfFieldAperture = depthOfFieldAperture
                          DepthOfFieldFocalPoint = depthOfFieldFocalPoint
                          DepthOfFieldFocalRadius = depthOfFieldFocalRadius
                          DepthOfFieldFocalAdaptationSpeed = depthOfFieldFocalAdaptationSpeed
                          ChromaticAberrationEnabled = chromaticAberrationEnabled
                          ChromaticAberrationChannelOffsets = chromaticAberrationChannelOffsets
                          ChromaticAberrationFocalPoint = chromaticAberrationFocalPoint }
                    (false, true, lighting3dConfig)
                else (false, false, lighting3dConfig)
            | :? Nav3dConfig as nav3dConfig ->
                let mutable nav3dConfigEdited = false
                let mutable variantName = nav3dConfig.VariantName
                let mutable boundsMin = nav3dConfig.Bounds.Min
                let mutable boundsSize = nav3dConfig.Bounds.Size
                let mutable cellSize = nav3dConfig.CellSize
                let mutable cellHeight = nav3dConfig.CellHeight
                let mutable agentHeight = nav3dConfig.AgentHeight
                let mutable agentRadius = nav3dConfig.AgentRadius
                let mutable agentClimbMax = nav3dConfig.AgentClimbMax
                let mutable agentSlopeMax = nav3dConfig.AgentSlopeMax
                let mutable regionSizeMin = nav3dConfig.RegionSizeMin
                let mutable regionSizeMerge = nav3dConfig.RegionSizeMerge
                let mutable edgeLengthMax = nav3dConfig.EdgeLengthMax
                let mutable edgeErrorMax = nav3dConfig.EdgeErrorMax
                let mutable vertsPerPolygon = nav3dConfig.VertsPerPolygon
                let mutable detailSampleDistance = nav3dConfig.DetailSampleDistance
                let mutable detailSampleErrorMax = nav3dConfig.DetailSampleErrorMax
                let mutable filterLowHangingObstacles = nav3dConfig.FilterLowHangingObstacles
                let mutable filterLedgeSpans = nav3dConfig.FilterLedgeSpans
                let mutable filterWalkableLowHeightSpans = nav3dConfig.FilterWalkableLowHeightSpans
                let mutable partitionTypeStr = scstring nav3dConfig.PartitionType
                ImGui.PushID name
                if ImGui.InputText (ImGui.LabelLeft "VariantName", &variantName, 4096u) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.DragFloat3 (ImGui.LabelLeft "BoundsMin", &boundsMin, context.SnapDrag) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.DragFloat3 (ImGui.LabelLeft "BoundsSize", &boundsSize, context.SnapDrag) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "CellSize", &cellSize, 0.01f, 1.0f, "%.2f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "CellHeight", &cellHeight, 0.01f, 1.0f, "%.2f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "AgentHeight", &agentHeight, 0.1f, 5.0f, "%.2f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "AgentRadius", &agentRadius, 0.0f, 5.0f, "%.2f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "AgentClimbMax", &agentClimbMax, 0.1f, 5.0f, "%.2f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "AgentSlopeMax", &agentSlopeMax, 1.0f, 90.0f, "%.0f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderInt (ImGui.LabelLeft "RegionSizeMin", &regionSizeMin, 1, 150) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderInt (ImGui.LabelLeft "RegionSizeMerge", &regionSizeMerge, 1, 150) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "EdgeLengthMax", &edgeLengthMax, 0.0f, 50.0f, "%.1f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "EdgeErrorMax", &edgeErrorMax, 0.1f, 3f, "%.1f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderInt (ImGui.LabelLeft "VertPerPoly", &vertsPerPolygon, 3, 12) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "DetailSampleDistance", &detailSampleDistance, 0.0f, 16.0f, "%.1f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.SliderFloat (ImGui.LabelLeft "DetailSampleErrorMax", &detailSampleErrorMax, 0.0f, 16.0f, "%.1f") then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.Checkbox (ImGui.LabelLeft "FilterLowHangingObstacles", &filterLowHangingObstacles) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.Checkbox (ImGui.LabelLeft "FilterLedgeSpans", &filterLedgeSpans) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.Checkbox (ImGui.LabelLeft "FilterWalkableLowHeightSpans", &filterWalkableLowHeightSpans) then nav3dConfigEdited <- true; if ImGui.IsItemFocused () then context.FocusProperty ()
                if ImGui.BeginCombo (ImGui.LabelLeft "ParitionType", partitionTypeStr, ImGuiComboFlags.HeightLarge) then
                    let partitionTypeStrs = Array.map (fun (ptv : RcPartitionType) -> ptv.Name) RcPartitionType.Values
                    for partitionTypeStr' in partitionTypeStrs do
                        if ImGui.Selectable (partitionTypeStr', (partitionTypeStr' = partitionTypeStr)) then
                            if partitionTypeStr <> partitionTypeStr' then
                                partitionTypeStr <- partitionTypeStr'
                                nav3dConfigEdited <- true
                    ImGui.EndCombo ()
                if ImGui.IsItemFocused () then context.FocusProperty ()
                ImGui.PopID ()
                if nav3dConfigEdited then
                    let nav3dConfig =
                        { VariantName = variantName
                          Bounds = box3 boundsMin boundsSize
                          CellSize = cellSize
                          CellHeight = cellHeight
                          AgentHeight = agentHeight
                          AgentRadius = agentRadius
                          AgentClimbMax = agentClimbMax
                          AgentSlopeMax = agentSlopeMax
                          RegionSizeMin = regionSizeMin
                          RegionSizeMerge = regionSizeMerge
                          EdgeLengthMax = edgeLengthMax
                          EdgeErrorMax = edgeErrorMax
                          VertsPerPolygon = vertsPerPolygon
                          DetailSampleDistance = detailSampleDistance
                          DetailSampleErrorMax = detailSampleErrorMax
                          FilterLowHangingObstacles = filterLowHangingObstacles
                          FilterLedgeSpans = filterLedgeSpans
                          FilterWalkableLowHeightSpans = filterWalkableLowHeightSpans
                          PartitionType = scvalue partitionTypeStr }
                    (false, true, nav3dConfig)
                else (false, false, nav3dConfig)
            | :? (FontStyle Set) as fontStyling ->
                let promoted = false // NOTE: assuming no promotion since this is an engine type.
                let mutable bold = fontStyling.Contains Bold
                let mutable italic = fontStyling.Contains Italic
                let mutable underline = fontStyling.Contains Underline
                let mutable strikethrough = fontStyling.Contains Strikethrough
                ImGui.Text name
                ImGui.Indent ()
                ImGui.PushID name
                let editedBold = ImGui.Checkbox (ImGui.LabelLeft (nameof Bold), &bold)
                let editedItalic = ImGui.Checkbox (ImGui.LabelLeft (nameof Italic), &italic)
                let editedUnderline = ImGui.Checkbox (ImGui.LabelLeft (nameof Underline), &underline)
                let editedStrikethrough = ImGui.Checkbox (ImGui.LabelLeft (nameof Strikethrough), &strikethrough)
                let edited = editedBold || editedItalic || editedUnderline || editedStrikethrough
                ImGui.PopID ()
                ImGui.Unindent ()
                let fontStyling =
                    Set.empty
                    |> (fun s -> if bold then Set.add Bold s else s)
                    |> (fun s -> if italic then Set.add Italic s else s)
                    |> (fun s -> if underline then Set.add Underline s else s)
                    |> (fun s -> if strikethrough then Set.add Strikethrough s else s)
                (promoted, edited, fontStyling)
            | :? StairSteppingCharacterProperties when
                (match Seq.tryExactlyOne context.SelectedEntities with
                 | Some entity -> match entity.TryGet<Nu.BodyType> "BodyType" world with ValueSome bodyType -> not bodyType.IsCharacter | ValueNone -> false
                 | None -> false) ->
                (false, false, value) // hides character properties unless is character body type
            | _ -> World.imGuiEditPropertyGeneralized name ty value context world
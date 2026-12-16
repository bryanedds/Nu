// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Numerics
open Prime
open SDL
open Nu.Vulkan

/// Represents an aspect of font styling.
type [<Struct>] FontStyle =
    | Bold
    | Italic
    | Underline
    | Strikethrough

/// Horizontal justification.
type [<Struct>] JustificationHorizontal =
    | JustifyLeft
    | JustifyCenter
    | JustifyRight

/// Vertical justification.
type [<Struct>] JustificationVertical =
    | JustifyTop
    | JustifyMiddle
    | JustifyBottom

/// Justification (such as for text alignment).
/// Use `Unjustified true` in order to render line breaks.
type Justification =
    | Unjustified of Wrapped : bool
    | Justified of Horizontal : JustificationHorizontal * Vertical : JustificationVertical

/// The type of rendering used on a surface (for use by the lower-level renderer API).
type [<Struct>] RenderType =
    | DeferredRenderType
    | ForwardRenderType of Subsort : single * Sort : single

/// Describes the nature of the rendering that takes place.
type [<CustomEquality; NoComparison>] RenderPass =
    | LightMapPass of LightProbeId : uint64 * LightMapBounds : Box3
    | ShadowPass of LightId : uint64 * FaceInfoOpt : (int * Matrix4x4 * Matrix4x4) option * LightType : LightType * DynamicShadowing : bool * ShadowRotation : Quaternion * ShadowFrustum : Frustum
    | ObstructionPass of LightProbeIdOpt : uint64 option * ObstructionView : Matrix4x4 * ObstructionProjection : Matrix4x4 * ObstructionFrustum : Frustum
    | ReflectionPass of ReflectorId : int64 * ShadowFrustum : Frustum
    | NormalPass

    /// Check that a render pass should displace another.
    static member displaces renderPass renderPass2 =
        if renderPass <> renderPass2 then
            match (renderPass, renderPass2) with
            | (LightMapPass (id, _), LightMapPass (id2, _)) -> id = id2
            | (ShadowPass (id, indexInfoOpt, _, _, _, _), ShadowPass (id2, indexInfoOpt2, _, _, _, _)) ->
                id = id2 &&
                (match struct (indexInfoOpt, indexInfoOpt2) with
                 | struct (Some indexInfo, Some indexInfo2) -> Triple.fst indexInfo = Triple.fst indexInfo2
                 | struct (None, None) -> true
                 | struct (_, _) ->  false)
            | (ObstructionPass (idOpt, _, _, _), ObstructionPass (idOpt2, _, _, _)) -> idOpt = idOpt2
            | (ReflectionPass (id, _), ReflectionPass (id2, _)) -> id = id2
            | (NormalPass, NormalPass) -> failwithumf ()
            | (_, _) -> false
        else false

    /// Hash a render pass.
    /// OPTIMIZATION: we hash only certain parts of the render pass in order to make hashing cheaper.
    static member hash renderPass =
        match renderPass with
        | LightMapPass (id, _) -> hash id
        | ShadowPass (id, indexInfoOpt, _, dynamicShadowing, _, _) ->
            1 ^^^
            hash id ^^^
            (match indexInfoOpt with Some (index, _, _) -> hash index | None -> 0) ^^^
            hash dynamicShadowing
        | ObstructionPass (idOpt, _, _, _) -> 4 ^^^ hash idOpt
        | ReflectionPass (id, _) -> 2 ^^^ hash id
        | NormalPass -> 3

    /// Check that render passes are equal.
    static member equals left right =
        refEq left right ||
        match left with
        | LightMapPass (id, bounds) ->
            match right with
            | LightMapPass (id2, bounds2) -> id = id2 && bounds = bounds2
            | _ -> false
        | ShadowPass (id, indexInfoOpt, lightType, dynamicShadowing, rotation, frustum) ->
            match right with
            | ShadowPass (id2, indexInfoOpt2, lightType2, dynamicShadowing2, rotation2, frustum2) ->
                id = id2 &&
                (match indexInfoOpt with
                 | Some (index, view, projection) ->
                    match indexInfoOpt2 with
                    | Some (index2, view2, projection2) -> index = index2 && view = view2 && projection = projection2
                    | None -> false
                 | None -> indexInfoOpt2.IsNone) &&
                lightType = lightType2 &&
                dynamicShadowing = dynamicShadowing2 &&
                rotation = rotation2 &&
                frustum = frustum2
            | _ -> false
        | ObstructionPass (idOpt, view, projection, _) ->
            match right with
            | ObstructionPass (idOpt2, view2, projection2, _) -> idOpt = idOpt2 && view = view2 && projection = projection2
            | _ -> false
        | ReflectionPass (id, frustum) ->
            match right with
            | ReflectionPass (id2, frustum2) -> id = id2 && frustum = frustum2
            | _ -> false
        | NormalPass -> right.IsNormalPass

    override this.GetHashCode () =
        RenderPass.hash this

    override this.Equals that =
        match that with
        | :? RenderPass as that -> RenderPass.equals this that
        | _ -> false

    interface IEquatable<RenderPass> with
        member this.Equals that = RenderPass.equals this that

/// An asset that is used for rendering.
type RenderAsset =
    | RawAsset
    | TextureAsset of Texture : Texture
    | FontAsset of FontSizeDefault : single * Font : TTF_Font nativeptr
    | CubeMapAsset of FilePaths : CubeMapKey * CubeMap : Texture * IrradianceAndEnvironmentMapOptRef : (Texture * Texture) option ref
    | StaticModelAsset of UserDefined : bool * StaticModel : PhysicallyBasedModel
    | AnimatedModelAsset of AnimatedModel : PhysicallyBasedModel
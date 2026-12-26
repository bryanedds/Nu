// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.IO
open System.Numerics
open FSharp.NativeInterop
open Vortice.Vulkan
open SDL
open TiledSharp
open Prime
open Nu.Vulkan

/// User-defined images.
type [<Struct; SymbolicExpansion>] UserDefinedImages =
    { mutable UserDefinedImage0 : Image AssetTag
      mutable UserDefinedImage1 : Image AssetTag
      mutable UserDefinedImage2 : Image AssetTag }

    /// The default user-defined images.
    static member defaultImages =
        { UserDefinedImage0 = asset Assets.Default.PackageName Assets.Default.UserDefinedImage0Name
          UserDefinedImage1 = asset Assets.Default.PackageName Assets.Default.UserDefinedImage1Name
          UserDefinedImage2 = asset Assets.Default.PackageName Assets.Default.UserDefinedImage2Name }

/// A particle.
type [<Struct>] Particle =
    { mutable Transform : Transform
      mutable InsetOpt : Box2 ValueOption
      mutable Color : Color
      mutable Emission : Color
      mutable Flip : Flip
      mutable UserDefinedSettings : UserDefinedSettings }

    /// The default text value.
    static member defaultValue =
        Unchecked.defaultof<Particle>

/// A mutable sprite value.
type [<Struct>] SpriteValue =
    { mutable Transform : Transform
      mutable InsetOpt : Box2 voption
      mutable ClipOpt : Box2 voption
      mutable Image : Image AssetTag
      mutable UserDefinedImages : UserDefinedImages
      mutable PipelineName : string
      mutable Color : Color
      mutable Blend : Blend
      mutable Emission : Color
      mutable Flip : Flip
      mutable UserDefinedSettings : UserDefinedSettings }

    /// The default sprite value.
    static member defaultValue =
        { Unchecked.defaultof<SpriteValue> with
            UserDefinedImages = UserDefinedImages.defaultImages
            PipelineName = Constants.Render.PipelineNameDefault }

/// A mutable text value.
type [<Struct>] TextValue =
    { mutable Transform : Transform
      mutable ClipOpt : Box2 voption
      mutable PipelineName : string
      mutable Text : string
      mutable Font : Font AssetTag
      mutable FontSizing : single option
      mutable FontStyling : FontStyle Set
      mutable Color : Color
      mutable Justification : Justification
      mutable LineSpacing : single
      mutable CaretOpt : int option
      mutable UserDefinedSettings : UserDefinedSettings }

    /// The default text value.
    static member defaultValue =
        { Unchecked.defaultof<TextValue> with
            PipelineName = Constants.Render.PipelineNameDefault }

/// Describes how to render a sprite to a rendering subsystem.
type SpriteDescriptor =
    { mutable Transform : Transform
      InsetOpt : Box2 voption
      ClipOpt : Box2 voption
      Image : Image AssetTag
      UserDefinedImages : UserDefinedImages
      PipelineName : string
      Color : Color
      Blend : Blend
      Emission : Color
      Flip : Flip
      UserDefinedSettings : UserDefinedSettings }

/// Describes how to render multiple sprites to a rendering subsystem.
type [<NoEquality; NoComparison>] SpritesDescriptor =
    { Sprites : SpriteValue SArray }

/// Describes how to render multiple sprite descriptors to a rendering subsystem.
type [<NoEquality; NoComparison>] SpriteDescriptors =
    { SpriteDescriptors : SpriteDescriptor SList }

/// Describes an internally cached sprite used to avoid GC promotion of sprite descriptors.
type CachedSpriteDescriptor =
    { mutable CachedSprite : SpriteValue }

/// Describes how to render tile map tiles to the rendering system.
type [<NoEquality; NoComparison>] TilesDescriptor =
    { mutable Transform : Transform
      ClipOpt : Box2 voption
      Color : Color
      Emission : Color
      PipelineName : string
      UserDefinedSettings : UserDefinedSettings
      MapSize : Vector2i
      Tiles : TmxLayerTile SList
      TileSourceSize : Vector2i
      TileSize : Vector2
      TileAssets : struct (TmxTileset * Image AssetTag) array }

/// Describes sprite-based particles.
type [<NoEquality; NoComparison>] SpriteParticlesDescriptor =
    { Absolute : bool
      Elevation : single
      Horizon : single
      ClipOpt : Box2 voption
      Image : Image AssetTag
      UserDefinedImages : UserDefinedImages
      PipelineName : string
      Blend : Blend
      Particles : Particle SArray }

/// Describes how to render text to a rendering subsystem.
type TextDescriptor =
    { mutable Transform : Transform
      ClipOpt : Box2 voption
      PipelineName : string
      Text : string
      Font : Font AssetTag
      FontSizing : single option
      FontStyling : FontStyle Set
      Color : Color
      Justification : Justification
      LineSpacing : single
      CaretOpt : int option
      UserDefinedSettings : UserDefinedSettings }

/// Describes how to render a vector graphics contour to a rendering subsystem.
type [<NoEquality; NoComparison>] ContourDescriptor =
    { mutable Transform : Transform
      ClipOpt : Box2 voption
      Contour : Contour }

/// Describes a 2d point to render as a dot.
type [<Struct>] Point2d =
    { Position : Vector2
      Color : Color
      Size : single // the dot's diameter in pixels
      Elevation : single
      Absolute : bool }

/// Describes a 2d segment to render as a line.
type [<Struct>] Segment2d =
    { Segment : Segment2
      Color : Color
      Width : single // the line's width in pixels
      Elevation : single
      Absolute : bool }

/// Describes a 2d triangle to render in its color.
type [<Struct>] Triangle2d =
    { A : Vector2
      B : Vector2
      C : Vector2
      Color : Color
      Elevation : single
      Absolute : bool }

/// Describes 2d points to render, each as a dot, in one color or a color each.
type [<Struct>] Points2d =
    { Position : Vector2 array
      Color : Either<Color, Color array>
      Size : single // the dots' diameter in pixels
      Elevation : single
      Absolute : bool }

/// Describes 2d segments to render, each as a line, in one color or a color each.
type [<Struct>] Segments2d =
    { Segment : Segment2 array
      Color : Either<Color, Color array>
      Width : single // the lines' width in pixels
      Elevation : single
      Absolute : bool }

/// Describes 2d triangles to render, in one color or a color each.
type [<Struct>] Triangles2d =
    { Vertices : Vector2 array // every three vertices make a triangle
      Color : Either<Color, Color array>
      Elevation : single
      Absolute : bool }

/// Describes how to create a user-defined 2d rendering pipeline.
type CreateUserDefinedPipeline2d =
    { Pipeline2dDescriptor : UserDefinedPipeline2dDescriptor }

/// Describes a 2d rendering operation.
type RenderOperation2d =
    | RenderSprite of SpriteDescriptor
    | RenderSprites of SpritesDescriptor
    | RenderSpriteDescriptors of SpriteDescriptors
    | RenderSpriteParticles of SpriteParticlesDescriptor
    | RenderCachedSprite of CachedSpriteDescriptor
    | RenderText of TextDescriptor
    | RenderTiles of TilesDescriptor
    | RenderContour of ContourDescriptor
    | RenderPoint2d of Point2d
    | RenderPoints2d of Points2d
    | RenderSegment2d of Segment2d
    | RenderSegments2d of Segments2d
    | RenderTriangle2d of Triangle2d
    | RenderTriangles2d of Triangles2d

/// Describes a layered rendering operation to a 2d rendering subsystem.
/// NOTE: mutation is used only for internal caching.
type LayeredOperation2d =
    { mutable Elevation : single
      mutable Horizon : single
      mutable AssetTag : AssetTag
      mutable RenderOperation2d : RenderOperation2d }

/// A message to a 2d rendering subsystem.
type RenderMessage2d =
    | CreateUserDefinedPipeline2d of CreateUserDefinedPipeline2d
    | LayeredOperation2d of LayeredOperation2d
    | LoadRenderPackage2d of string
    | UnloadRenderPackage2d of string
    | ReloadRenderAssets2d

/// Compares layered 2d operations.
type private LayeredOperation2dComparer () =
    interface IComparer<LayeredOperation2d> with
        member this.Compare (left, right) =
            if left.Elevation < right.Elevation then -1
            elif left.Elevation > right.Elevation then 1
            elif left.Horizon > right.Horizon then -1
            elif left.Horizon < right.Horizon then 1
            else
                let assetNameCompare = strCmp left.AssetTag.AssetName right.AssetTag.AssetName
                if assetNameCompare <> 0 then assetNameCompare
                else strCmp left.AssetTag.PackageName right.AssetTag.PackageName

/// The internally used cached asset package.
type [<NoEquality; NoComparison>] private RenderPackageCached =
    { CachedPackageName : string
      CachedPackageAssets : Dictionary<string, DateTimeOffset * Asset * RenderAsset> }

/// The internally used cached asset descriptor.
/// OPTIMIZATION: allowing optional asset tag to reduce allocation of RenderAssetCached instances.
type [<NoEquality; NoComparison>] private RenderAssetCached =
    { mutable CachedAssetTagOpt : AssetTag
      mutable CachedRenderAsset : RenderAsset }

/// The 2d renderer. Represents a 2d rendering subsystem in Nu generally.
type Renderer2d =
    
    /// Pre-render a frame of the game.
    abstract PreRender : eyeCenter : Vector2 -> eyeSize : Vector2 -> viewport : Viewport -> renderMessages : RenderMessage2d List -> ImageFormat -> unit

    /// Render a frame of the game.
    abstract Render : eyeCenter : Vector2 -> eyeSize : Vector2 -> viewport : Viewport -> Texture -> unit

    /// Handle render clean up by freeing all loaded render assets.
    abstract CleanUp : unit -> unit

/// The stub implementation of Renderer2d.
type [<ReferenceEquality>] StubRenderer2d =
    private
        { StubRenderer2d : unit }

    /// Make a StubRenderer2d.
    static member make () =
        { StubRenderer2d = () }

    interface Renderer2d with
        member renderer.PreRender _ _ _ _ _ = ()
        member renderer.Render _ _ _ _ = ()
        member renderer.CleanUp () = ()

/// The Vulkan implementation of Renderer2d.
type [<ReferenceEquality>] VulkanRenderer2d =
    private
        { VulkanContext : VulkanContext
          mutable Viewport : Viewport
          TextQuad : VulkanBuffer * VulkanBuffer
          UnfilteredSampler : Sampler
          FilteredSampler : Sampler
          SpriteSingletonPipelines : Dictionary<string, VulkanBuffer * VulkanBuffer * Pipeline>
          SpriteBatchEnv : SpriteBatchEnv
          ContourPipeline : VulkanBuffer * VulkanBuffer * VulkanBuffer * VulkanBuffer * VulkanBuffer * Pipeline
          Segment2dPipeline : Segment2dStruct Primitive2dPipeline
          Triangle2dPipeline : Triangle2dStruct Primitive2dPipeline
          TextTextures : Dictionary<obj, bool ref * (int * int * Vector2 * Texture)>
          UserDefinedImage0Texture : Texture
          UserDefinedImage1Texture : Texture
          UserDefinedImage2Texture : Texture
          RenderPackages : Packages<RenderAsset, AssetClient>
          mutable RenderPackageCachedOpt : RenderPackageCached
          mutable RenderAssetCached : RenderAssetCached
          mutable ReloadAssetsRequested : bool
          LayeredOperations : LayeredOperation2d List
          TextureDumpster : Texture ResourceDumpster }

    static member private handleRenderAssetUnavailable (assetTag : AssetTag) (_ : VulkanRenderer2d) =
        let message =
            "Render asset " + assetTag.AssetName + " is not available from " + assetTag.PackageName + " package in a " + Constants.Associations.Render2d + " context. " +
            "Note that images from a " + Constants.Associations.Render3d + " context are usually not available in a " + Constants.Associations.Render2d + " context."
        Log.infoOnce message
        ValueNone

    static member private invalidateCaches renderer =
        renderer.RenderPackageCachedOpt <- Unchecked.defaultof<_>
        renderer.RenderAssetCached.CachedAssetTagOpt <- Unchecked.defaultof<_>
        renderer.RenderAssetCached.CachedRenderAsset <- RawAsset

    static member private freeRenderAsset renderAsset renderer =
        VulkanRenderer2d.invalidateCaches renderer
        match renderAsset with
        | RawAsset -> ()
        | TextureAsset texture -> ResourceDumpster<_>.toss texture renderer.TextureDumpster
        | FontAsset (_, font) -> SDL3_ttf.TTF_CloseFont font
        | CubeMapAsset _ -> ()
        | StaticModelAsset _ -> ()
        | AnimatedModelAsset _ -> ()

    static member private tryLoadRenderAsset (assetClient : AssetClient) (asset : Asset) renderer =
        VulkanRenderer2d.invalidateCaches renderer
        match PathF.GetExtensionLower asset.FilePath with
        | ImageExtension _ ->
            let textureEir =
                if Hl.inferTextureFiltered2d asset.FilePath
                then assetClient.TextureClient.TryCreateTextureFiltered false Uncompressed asset.FilePath RenderThread renderer.VulkanContext
                else assetClient.TextureClient.TryCreateTextureUnfiltered false asset.FilePath RenderThread renderer.VulkanContext
            match textureEir with
            | Right texture ->
                Some (TextureAsset texture)
            | Left error ->
                Log.infoOnce ("Could not load texture '" + asset.FilePath + "' due to '" + error + "'.")
                None
        | FontExtension _ ->
            let fileFirstName = PathF.GetFileNameWithoutExtension asset.FilePath
            let fileFirstNameLength = String.length fileFirstName
            let fontSizeDefault =
                if fileFirstNameLength >= 3 then
                    let fontSizeText = fileFirstName.Substring (fileFirstNameLength - 3, 3)
                    match Single.TryParse fontSizeText with
                    | (true, fontSize) -> fontSize
                    | (false, _) -> Constants.Render.FontSizeDefault
                else Constants.Render.FontSizeDefault
            let fontSize = fontSizeDefault * single renderer.Viewport.DisplayScalar
            let filePathSdl = PathF.GetFullPath asset.FilePath
            let fontOpt = SDL3_ttf.TTF_OpenFont (filePathSdl, fontSize)
            if fontOpt <> NativePtr.nullPtr
            then Some (FontAsset (fontSizeDefault, fontOpt))
            else Log.info ("Could not load font due to '" + SDL3.SDL_GetError () + "'."); None
        | _ -> None

    static member private tryLoadRenderPackage packageName renderer =

        // attempt to make new asset graph and load its assets
        let assetGraph = AssetGraph.makeFromFileOpt Assets.Global.AssetGraphFilePath
        match AssetGraph.tryCollectAssetsFromPackage (Some Constants.Associations.Render2d) packageName assetGraph with
        | Right assetsCollected ->

            // find or create render package
            let renderPackage =
                match Dictionary.tryFind packageName renderer.RenderPackages with
                | Some renderPackage -> renderPackage
                | None ->
                    let assetClient =
                        AssetClient
                            (TextureClient None,
                             CubeMapClient (),
                             PhysicallyBasedSceneClient ())
                    let renderPackage = { Assets = dictPlus StringComparer.Ordinal []; PackageState = assetClient }
                    renderer.RenderPackages[packageName] <- renderPackage
                    renderPackage

            // categorize existing assets based on the required action
            let assetsExisting = renderPackage.Assets
            let assetsToFree = Dictionary ()
            let assetsToKeep = Dictionary ()
            for assetEntry in assetsExisting do
                let assetName = assetEntry.Key
                let (lastWriteTime, asset, renderAsset) = assetEntry.Value
                let lastWriteTime' =
                    try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                    with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                if lastWriteTime < lastWriteTime'
                then assetsToFree.Add (assetName, (asset.FilePath, renderAsset))
                else assetsToKeep.Add (assetName, (lastWriteTime, asset, renderAsset))

            // free assets and their memo entries, removing them from the package since reloading them may fail
            for assetEntry in assetsToFree do
                let assetName = assetEntry.Key
                let (filePath, renderAsset) = assetEntry.Value
                match renderAsset with
                | RawAsset -> ()
                | TextureAsset _ -> renderPackage.PackageState.TextureClient.Textures.Remove filePath |> ignore<bool>
                | FontAsset _ -> ()
                | CubeMapAsset (cubeMapKey, _, _) -> renderPackage.PackageState.CubeMapClient.CubeMaps.Remove cubeMapKey |> ignore<bool>
                | StaticModelAsset _ | AnimatedModelAsset _ -> ()
                VulkanRenderer2d.freeRenderAsset renderAsset renderer
                renderPackage.Assets.Remove assetName |> ignore<bool>

            // categorize assets to load
            let assetsToLoad = HashSet ()
            for asset in assetsCollected do
                if not (assetsToKeep.ContainsKey asset.AssetTag.AssetName) then
                    assetsToLoad.Add asset |> ignore<bool>

            // preload assets in parallel
            renderPackage.PackageState.PreloadAssets (true, assetsToLoad, renderer.VulkanContext)

            // load assets
            let assetsLoaded = Dictionary ()
            for asset in assetsToLoad do
                match VulkanRenderer2d.tryLoadRenderAsset renderPackage.PackageState asset renderer with
                | Some renderAsset ->
                    let lastWriteTime =
                        try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                        with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                    assetsLoaded[asset.AssetTag.AssetName] <- (lastWriteTime, asset, renderAsset)
                | None -> ()

            // insert assets into package
            for assetEntry in assetsLoaded do
                let assetName = assetEntry.Key
                let (lastWriteTime, asset, renderAsset) = assetEntry.Value
                renderPackage.Assets[assetName] <- (lastWriteTime, asset, renderAsset)

        // handle error cases
        | Left failedAssetNames ->
            Log.infoOnce ("Render package load failed due to unloadable assets '" + failedAssetNames + "' for package '" + packageName + "'.")

    static member private tryGetRenderAsset (assetTag : AssetTag) renderer =
        let mutable assetInfo = Unchecked.defaultof<DateTimeOffset * Asset * RenderAsset> // OPTIMIZATION: seems like TryGetValue allocates here if we use the tupling idiom (this may only be the case in Debug builds tho).
        if  renderer.RenderAssetCached.CachedAssetTagOpt :> obj |> notNull &&
            assetTag = renderer.RenderAssetCached.CachedAssetTagOpt then
            renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag // NOTE: this isn't redundant because we want to trigger refEq early-out.
            ValueSome renderer.RenderAssetCached.CachedRenderAsset
        elif
            renderer.RenderPackageCachedOpt :> obj |> notNull &&
            renderer.RenderPackageCachedOpt.CachedPackageName = assetTag.PackageName then
            let assets = renderer.RenderPackageCachedOpt.CachedPackageAssets
            if assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                let asset = Triple.thd assetInfo
                renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                renderer.RenderAssetCached.CachedRenderAsset <- asset
                ValueSome asset
            else VulkanRenderer2d.handleRenderAssetUnavailable assetTag renderer
        else
            match Dictionary.tryFind assetTag.PackageName renderer.RenderPackages with
            | Some package ->
                renderer.RenderPackageCachedOpt <- { CachedPackageName = assetTag.PackageName; CachedPackageAssets = package.Assets }
                if package.Assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                    let asset = Triple.thd assetInfo
                    renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                    renderer.RenderAssetCached.CachedRenderAsset <- asset
                    ValueSome asset
                else VulkanRenderer2d.handleRenderAssetUnavailable assetTag renderer
            | None ->
                Log.infoOnce ("Loading Render2d package '" + assetTag.PackageName + "' for asset '" + assetTag.AssetName + "' on the fly.")
                VulkanRenderer2d.tryLoadRenderPackage assetTag.PackageName renderer
                match renderer.RenderPackages.TryGetValue assetTag.PackageName with
                | (true, package) ->
                    renderer.RenderPackageCachedOpt <- { CachedPackageName = assetTag.PackageName; CachedPackageAssets = package.Assets }
                    if package.Assets.TryGetValue (assetTag.AssetName, &assetInfo) then
                        let asset = Triple.thd assetInfo
                        renderer.RenderAssetCached.CachedAssetTagOpt <- assetTag
                        renderer.RenderAssetCached.CachedRenderAsset <- asset
                        ValueSome asset
                    else VulkanRenderer2d.handleRenderAssetUnavailable assetTag renderer
                | (false, _) -> ValueNone

    static member private tryGetTexture image renderer =
        match VulkanRenderer2d.tryGetRenderAsset image renderer with
        | ValueSome asset ->
            match asset with
            | TextureAsset texture -> ValueSome texture
            | _ -> ValueNone
        | ValueNone -> ValueNone

    static member private tryCreateUserDefinedPipeline (descriptor : UserDefinedPipeline2dDescriptor) resolveTextureFormat renderer =

        // create appropriate type of pipeline
        match descriptor.Pipeline2dType with
        | SpriteSingletonPipeline ->

            // create singleton sprite pipeline
            let pipelines = renderer.SpriteSingletonPipelines
            let pipeline = SpriteSingleton.createSpriteSingletonPipeline descriptor.ShaderPath resolveTextureFormat renderer.VulkanContext
            match pipelines.TryGetValue descriptor.PipelineName with
            | (true, (_, _, pipeline)) ->
                ConcurrentCommandQueue.waitIdle renderer.VulkanContext.RenderQueue // pipeline may still be in use by frames in flight
                Pipeline.destroy pipeline renderer.VulkanContext
            | (false, _) -> ()
            pipelines[descriptor.PipelineName] <- pipeline

        | SpriteBatchPipeline ->

            // create batch sprite pipeline
            SpriteBatch.tryCreateUserDefinedPipeline descriptor.PipelineName descriptor.ShaderPath resolveTextureFormat renderer.SpriteBatchEnv renderer.VulkanContext

    static member private handleLoadRenderPackage hintPackageName renderer =
        VulkanRenderer2d.tryLoadRenderPackage hintPackageName renderer

    static member private handleUnloadRenderPackage hintPackageName renderer =
        VulkanRenderer2d.invalidateCaches renderer
        match Dictionary.tryFind hintPackageName renderer.RenderPackages with
        | Some package ->
            for asset in package.Assets do VulkanRenderer2d.freeRenderAsset (__c asset.Value) renderer
            renderer.RenderPackages.Remove hintPackageName |> ignore
        | None -> ()

    static member private handleReloadShaders renderer =
        SpriteBatch.reloadShaders renderer.SpriteBatchEnv renderer.VulkanContext
        for (_, _, spriteSingletonPipeline) in renderer.SpriteSingletonPipelines.Values do
            Pipeline.reloadShaders spriteSingletonPipeline renderer.VulkanContext
        let (_, _, _, _, _, contourPipeline) = renderer.ContourPipeline
        Pipeline.reloadShaders contourPipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.Segment2dPipeline.Pipeline renderer.VulkanContext
        Pipeline.reloadShaders renderer.Triangle2dPipeline.Pipeline renderer.VulkanContext

    static member private handleReloadRenderAssets renderer =
        VulkanRenderer2d.invalidateCaches renderer
        for packageName in renderer.RenderPackages |> Seq.map (fun entry -> entry.Key) |> Array.ofSeq do
            VulkanRenderer2d.tryLoadRenderPackage packageName renderer
    
    static member private categorizeRenderMessage message resolveTextureFormat renderer =
        match message with
        | CreateUserDefinedPipeline2d cudp -> VulkanRenderer2d.tryCreateUserDefinedPipeline cudp.Pipeline2dDescriptor resolveTextureFormat renderer
        | LayeredOperation2d operation -> renderer.LayeredOperations.Add operation
        | LoadRenderPackage2d hintPackageUse -> VulkanRenderer2d.handleLoadRenderPackage hintPackageUse renderer
        | UnloadRenderPackage2d hintPackageDisuse -> VulkanRenderer2d.handleUnloadRenderPackage hintPackageDisuse renderer
        | ReloadRenderAssets2d -> renderer.ReloadAssetsRequested <- true

    static member private categorizeRenderMessages renderMessages resolveTextureFormat renderer =
        for renderMessage in renderMessages do
            VulkanRenderer2d.categorizeRenderMessage renderMessage resolveTextureFormat renderer
    
    static member private sortLayeredOperations renderer =
        renderer.LayeredOperations.Sort (LayeredOperation2dComparer ())

    static member
#if !DEBUG
        inline
#endif
        private batchSprite
        (absolute : bool)
        (min : Vector2)
        (size : Vector2)
        (pivot : Vector2)
        (rotation : single)
        (insetOpt : Box2 voption)
        (clipOpt : Box2 voption)
        (texture : Texture)
        (userDefinedImageTextures : UserDefinedImageTextures)
        (pipelineName : string)
        (color : Color)
        (blend : Blend)
        (emission : Color)
        (flip : Flip)
        userDefinedSettings
        resolveTexture
        renderer =

        // compute unflipped tex coords
        let texCoordsUnflipped =
            let textureMetadata = texture.TextureMetadata
            let texelWidth = textureMetadata.TextureTexelWidth
            let texelHeight = textureMetadata.TextureTexelHeight
            let borderWidth = texelWidth * Constants.Render.SpriteBorderTexelScalar
            let borderHeight = texelHeight * Constants.Render.SpriteBorderTexelScalar
            match insetOpt with
            | ValueSome inset ->
                let mx = inset.Min.X * texelWidth + borderWidth
                let my = inset.Min.Y * texelHeight + inset.Size.Y * texelHeight - borderHeight // distributes texelHeight multiplication to preserve precision
                let sx = inset.Size.X * texelWidth - borderWidth * 2.0f
                let sy = -inset.Size.Y * texelHeight + borderHeight * 2.0f
                Box2 (mx, my, sx, sy)
            | ValueNone ->
                let mx = borderWidth
                let my = 1.0f - borderHeight
                let sx = 1.0f - borderWidth * 2.0f
                let sy = -1.0f + borderHeight * 2.0f
                Box2 (mx, my, sx, sy)

        // compute a flipping flags
        let struct (flipH, flipV) =
            match flip with
            | Unflipped -> struct (false, false)
            | Horizontal -> struct (true, false)
            | Vertical -> struct (false, true)
            | Diagonal -> struct (true, true)

        // compute tex coords
        let texCoords =
            box2
                (v2
                    (if flipH then texCoordsUnflipped.Min.X + texCoordsUnflipped.Size.X else texCoordsUnflipped.Min.X)
                    (if flipV then texCoordsUnflipped.Min.Y + texCoordsUnflipped.Size.Y else texCoordsUnflipped.Min.Y))
                (v2
                    (if flipH then -texCoordsUnflipped.Size.X else texCoordsUnflipped.Size.X)
                    (if flipV then -texCoordsUnflipped.Size.Y else texCoordsUnflipped.Size.Y))

        // compute vulkan blend
        let vulkanBlend = Pipeline.blendToVkBlend blend

        // attempt to draw regular sprite
        if color.A <> 0.0f then
            SpriteBatch.submitSpriteBatchSprite
                (absolute, min, size, pivot, rotation, &texCoords, &clipOpt, texture, &userDefinedImageTextures, pipelineName,
                 &color, vulkanBlend, &userDefinedSettings, renderer.Viewport, resolveTexture, renderer.SpriteBatchEnv)

        // attempt to draw emission sprite
        if emission.A <> 0.0f then
            SpriteBatch.submitSpriteBatchSprite
                (absolute, min, size, pivot, rotation, &texCoords, &clipOpt, texture, &userDefinedImageTextures, pipelineName,
                 &emission, VulkanAdditive, &userDefinedSettings, renderer.Viewport, resolveTexture, renderer.SpriteBatchEnv)

    /// Render sprite.
    static member renderSprite
        (transform : Transform byref,
         insetOpt : Box2 voption inref,
         clipOpt : Box2 voption inref,
         image : Image AssetTag,
         userDefinedImages : UserDefinedImages inref,
         pipelineName : string,
         color : Color inref,
         blend : Blend,
         emission : Color inref,
         flip : Flip,
         userDefinedSettings : UserDefinedSettings inref,
         resolveTexture : Texture,
         renderer) =
        let absolute = transform.Absolute
        let perimeter = transform.Perimeter
        let virtualScalar = v2Dup (single renderer.Viewport.DisplayScalar)
        let min = perimeter.Min.V2 * virtualScalar
        let size = perimeter.Size.V2 * virtualScalar
        let pivot = transform.PerimeterPivot.V2 * virtualScalar
        let rotation = -transform.Angles.Z
        match VulkanRenderer2d.tryGetRenderAsset image renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | TextureAsset texture ->
                let userDefinedImageTextures =
                    { UserDefinedImage0Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage0 renderer |> ValueOption.defaultValue renderer.UserDefinedImage0Texture
                      UserDefinedImage1Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage1 renderer |> ValueOption.defaultValue renderer.UserDefinedImage1Texture
                      UserDefinedImage2Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage2 renderer |> ValueOption.defaultValue renderer.UserDefinedImage2Texture }
                VulkanRenderer2d.batchSprite
                    absolute min size pivot rotation insetOpt clipOpt texture userDefinedImageTextures pipelineName
                    color blend emission flip userDefinedSettings resolveTexture renderer
            | _ -> Log.infoOnce ("Cannot render sprite with a non-texture asset for '" + scstring image + "'.")
        | ValueNone -> Log.infoOnce ("Sprite failed to render due to unloadable asset for '" + scstring image + "'.")
    
    /// Render sprite particles.
    static member renderSpriteParticles
        (clipOpt : Box2 voption inref, blend : Blend, image : Image AssetTag, userDefinedImages : UserDefinedImages, pipelineName : string,
         particles : Particle SArray, resolveTexture : Texture, renderer) =
        match VulkanRenderer2d.tryGetRenderAsset image renderer with
        | ValueSome renderAsset ->
            match renderAsset with
            | TextureAsset texture ->
                let userDefinedImageTextures =
                    { UserDefinedImage0Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage0 renderer |> ValueOption.defaultValue renderer.UserDefinedImage0Texture
                      UserDefinedImage1Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage1 renderer |> ValueOption.defaultValue renderer.UserDefinedImage1Texture
                      UserDefinedImage2Texture = VulkanRenderer2d.tryGetTexture userDefinedImages.UserDefinedImage2 renderer |> ValueOption.defaultValue renderer.UserDefinedImage2Texture }
                let mutable index = 0
                while index < particles.Length do
                    let particle = &particles[index]
                    let transform = &particle.Transform
                    let absolute = transform.Absolute
                    let perimeter = transform.Perimeter
                    let virtualScalar = v2Dup (single renderer.Viewport.DisplayScalar)
                    let min = perimeter.Min.V2 * virtualScalar
                    let size = perimeter.Size.V2 * virtualScalar
                    let pivot = transform.PerimeterPivot.V2 * virtualScalar
                    let rotation = -transform.Angles.Z
                    let color = &particle.Color
                    let emission = &particle.Emission
                    let flip = particle.Flip
                    let insetOpt = &particle.InsetOpt
                    let userDefinedSettings = particle.UserDefinedSettings
                    VulkanRenderer2d.batchSprite
                        absolute min size pivot rotation insetOpt clipOpt texture userDefinedImageTextures pipelineName
                        color blend emission flip userDefinedSettings resolveTexture renderer
                    index <- inc index
            | _ -> Log.infoOnce ("Cannot render sprite particle with a non-texture asset for '" + scstring image + "'.")
        | ValueNone -> Log.infoOnce ("Sprite particles failed to render due to unloadable asset for '" + scstring image + "'.")

    /// Render tiles.
    static member renderTiles
        (transform : Transform byref,
         clipOpt : Box2 voption inref,
         color : Color inref,
         emission : Color inref,
         pipelineName : string,
         userDefinedSettings : UserDefinedSettings inref,
         mapSize : Vector2i,
         tiles : TmxLayerTile SList,
         tileSourceSize : Vector2i,
         tileSize : Vector2,
         tileAssets : struct (TmxTileset * Image AssetTag) array,
         eyeCenter : Vector2,
         eyeSize : Vector2,
         resolveTexture : Texture,
         renderer) =

        // gather context for rendering tiles
        let absolute = transform.Absolute
        let perimeter = transform.Perimeter
        let virtualScalar = v2Dup (single renderer.Viewport.DisplayScalar)
        let min = perimeter.Min.V2 * virtualScalar
        let size = perimeter.Size.V2 * virtualScalar
        let eyeCenter = eyeCenter * virtualScalar
        let eyeSize = eyeSize * virtualScalar
        let tileSize = tileSize * virtualScalar
        let tilePivot = tileSize * 0.5f // just rotate around center
        let mutable tileSetTexturesAllFound = true
        let tileSetTextures =
            tileAssets
            |> Array.map (fun struct (tileSet, tileSetImage) ->
                match VulkanRenderer2d.tryGetRenderAsset tileSetImage renderer with
                | ValueSome asset ->
                    match asset with
                    | TextureAsset tileSetTexture -> ValueSome struct (tileSet, tileSetImage, tileSetTexture)
                    | _ -> tileSetTexturesAllFound <- false; ValueNone
                | ValueNone -> tileSetTexturesAllFound <- false; ValueNone)
            |> Array.filter ValueOption.isSome
            |> Array.map ValueOption.get

        // render only when all needed textures are found
        if tileSetTexturesAllFound then

            // OPTIMIZATION: allocating refs in a tight-loop is problematic, so pulled out here.
            let tilesLength = tiles.Length
            let mapRun = mapSize.X
            let mutable tileIndex = 0
            let mutable tileMin = v2Zero // NOTE: we use mutation for increased precision here.
            tileMin.X <- min.X + single (tileIndex % mapRun)
            tileMin.Y <- min.Y - tileSize.Y - single (tileIndex / mapRun) + size.Y
            while tileIndex < tilesLength do

                // gather context for rendering tile
                let tile = tiles[tileIndex]
                if tile.Gid <> 0 then // not the empty tile
                    let tileBounds = box2 tileMin tileSize
                    let viewBounds = box2 (eyeCenter - eyeSize * 0.5f) eyeSize
                    if tileBounds.Intersects viewBounds then
        
                        // compute tile flip
                        let flip =
                            match struct (tile.HorizontalFlip, tile.VerticalFlip) with
                            | struct (false, false) -> Unflipped
                            | struct (true, false) -> Horizontal
                            | struct (false, true) -> Vertical
                            | struct (true, true) -> Diagonal
        
                        // attempt to compute tile set texture
                        let mutable tileOffset = 1 // gid 0 is the empty tile
                        let mutable tileSetIndex = 0
                        let mutable tileSetWidth = 0
                        let mutable tileSetTextureOpt = ValueNone
                        for struct (set, _, texture) in tileSetTextures do
                            let tileCountOpt = set.TileCount
                            let tileCount = if tileCountOpt.HasValue then tileCountOpt.Value else 0
                            if  tile.Gid >= set.FirstGid && tile.Gid < set.FirstGid + tileCount ||
                                not tileCountOpt.HasValue then // HACK: when tile count is missing, assume we've found the tile...?
                                tileSetWidth <- let width = set.Image.Width in width.Value
                                if tileSetWidth % tileSourceSize.X <> 0 then
                                    Log.warnOnce ("Tile set '" + set.Name + "' width is not evenly divided by tile width; this will cause rendering to be different than from within Tiled.")
                                tileSetTextureOpt <- ValueSome texture
                            if tileSetTextureOpt.IsNone then
                                tileSetIndex <- inc tileSetIndex
                                tileOffset <- tileOffset + tileCount

                        // attempt to render tile
                        match tileSetTextureOpt with
                        | ValueSome texture ->
                            let userDefinedImageTextures =
                                { UserDefinedImage0Texture = renderer.UserDefinedImage0Texture
                                  UserDefinedImage1Texture = renderer.UserDefinedImage1Texture
                                  UserDefinedImage2Texture = renderer.UserDefinedImage2Texture }
                            let tileId = tile.Gid - tileOffset
                            let tileIdPosition = tileId * tileSourceSize.X
                            let tileSourcePosition = v2 (single (tileIdPosition % tileSetWidth)) (single (tileIdPosition / tileSetWidth * tileSourceSize.Y))
                            let inset = box2 tileSourcePosition (v2 (single tileSourceSize.X) (single tileSourceSize.Y))
                            VulkanRenderer2d.batchSprite
                                absolute tileMin tileSize tilePivot 0.0f (ValueSome inset) clipOpt texture userDefinedImageTextures pipelineName
                                color Transparent emission flip userDefinedSettings resolveTexture renderer
                        | ValueNone -> ()

                // fin
                tileIndex <- inc tileIndex
                tileMin.X <- tileMin.X + tileSize.X

        else Log.infoOnce ("TileLayerDescriptor failed due to unloadable or non-texture assets for one or more of '" + scstring tileAssets + "'.")

    /// Render vector graphic contour via analytic coverage pipeline.
    static member renderContour
        (descriptor : ContourDescriptor)
        (eyeCenter : Vector2)
        (eyeSize : Vector2)
        (resolveTexture : Texture)
        (renderer : VulkanRenderer2d) =

        // render contour when it has fill or stroke geometry
        let prepared = descriptor.Contour
        if prepared.FillGeometryOpt.IsSome || prepared.StrokeGeometryOpt.IsSome then
            flip4 SpriteBatch.interruptSpriteBatchFrame renderer.Viewport resolveTexture renderer.SpriteBatchEnv $ fun () ->
            
                // gather context for rendering contour
                let viewProjection2d = Viewport.getViewProjection2d descriptor.Transform.Absolute eyeCenter eyeSize renderer.Viewport
                let viewProjectionClipAbsolute = Viewport.getViewProjectionClip true eyeCenter eyeSize renderer.Viewport
                let viewProjectionClipRelative = Viewport.getViewProjectionClip false eyeCenter eyeSize renderer.Viewport
                
                // compute mvp matrix for contour
                let mutable affineMatrix = descriptor.Transform.RotationMatrix
                affineMatrix.Translation <- descriptor.Transform.Position
                let modelViewProjection =
                    affineMatrix *
                    Matrix4x4.CreateScale (single renderer.Viewport.DisplayScalar) *
                    viewProjection2d

                // draw contour
                Contour.drawContour prepared
                    descriptor.Transform.Absolute
                    &viewProjectionClipAbsolute
                    &viewProjectionClipRelative
                    &modelViewProjection
                    &descriptor.ClipOpt
                    renderer.Viewport
                    resolveTexture
                    renderer.ContourPipeline
                    renderer.VulkanContext

    /// Get how many of the given number of primitives can be drawn with the given colors, warning when there are too
    /// few or too many colors.
    static member private getPrimitives2dCount primitiveCount (color : Either<Color, Color array>) =
        match color with
        | Left _ -> primitiveCount
        | Right colors ->
            if colors.Length <> primitiveCount then
                Log.warnOnce "Primitive color array differs in length from its primitives; drawing only as many as both have."
            min primitiveCount colors.Length

    /// Render the first given number of 2d points and segments gathered in the segment pipeline.
    static member private renderSegments2d count absolute (eyeCenter : Vector2) (eyeSize : Vector2) (resolveTexture : Texture) renderer =
        flip4 SpriteBatch.interruptSpriteBatchFrame renderer.Viewport resolveTexture renderer.SpriteBatchEnv $ fun () ->
            let viewProjection2d = Viewport.getViewProjection2d absolute eyeCenter eyeSize renderer.Viewport
            let viewProjection = Matrix4x4.CreateScale (single renderer.Viewport.DisplayScalar) * viewProjection2d
            Primitive2d.drawSegments2d count viewProjection renderer.Viewport resolveTexture renderer.Segment2dPipeline renderer.VulkanContext

    /// Render the first given number of 2d triangles gathered in the triangle pipeline.
    static member private renderTriangles2d count absolute (eyeCenter : Vector2) (eyeSize : Vector2) (resolveTexture : Texture) renderer =
        flip4 SpriteBatch.interruptSpriteBatchFrame renderer.Viewport resolveTexture renderer.SpriteBatchEnv $ fun () ->
            let viewProjection2d = Viewport.getViewProjection2d absolute eyeCenter eyeSize renderer.Viewport
            let viewProjection = Matrix4x4.CreateScale (single renderer.Viewport.DisplayScalar) * viewProjection2d
            Primitive2d.drawTriangles2d count viewProjection renderer.Viewport resolveTexture renderer.Triangle2dPipeline renderer.VulkanContext

    /// Render text.
    static member renderText
        (transform : Transform byref,
         clipOpt : Box2 voption inref,
         pipelineName : string,
         text : string,
         font : Font AssetTag,
         fontSizing : single option,
         fontStyling : FontStyle Set,
         color : Color inref,
         justification : Justification,
         lineSpacing : single,
         caretOpt : int option,
         userDefinedSettings : UserDefinedSettings inref,
         eyeCenter : Vector2,
         eyeSize : Vector2,
         resolveTexture : Texture,
         renderer : VulkanRenderer2d) =

        // modify text to utilize caret
        let text =
            match caretOpt with
            | Some caret when DateTimeOffset.UtcNow.Millisecond / 250 % 2 = 0 ->
                if caret < 0 || caret >= text.Length then text + "_"
                elif caret < text.Length then String.take caret text + "_" + String.skip (inc caret) text
                else text
            | Some _ | None -> text

        // attempt to render text
        let color = color // copy to local for property access
        if  not (String.IsNullOrWhiteSpace text) && // render only when non-whitespace
            color.A8 <> 0uy then // render only when color isn't fully transparent because SDL_TTF doesn't handle zero alpha text as expected.
            let transform = transform // copy to local to make visible from lambda
            let clipOpt = clipOpt // same
            let userDefinedSettings = userDefinedSettings // same
            flip4 SpriteBatch.interruptSpriteBatchFrame renderer.Viewport resolveTexture renderer.SpriteBatchEnv $ fun () ->

                // gather context for rendering text
                let mutable transform = transform
                let absolute = transform.Absolute
                let perimeter = transform.Perimeter
                let virtualScalar = v2Dup (single renderer.Viewport.DisplayScalar)
                let position = perimeter.Min.V2 * virtualScalar
                let size = perimeter.Size.V2 * virtualScalar
                let viewProjection2d = Viewport.getViewProjection2d absolute eyeCenter eyeSize renderer.Viewport
                let viewProjectionClipAbsolute = Viewport.getViewProjectionClip true eyeCenter eyeSize renderer.Viewport
                let viewProjectionClipRelative = Viewport.getViewProjectionClip false eyeCenter eyeSize renderer.Viewport
                match VulkanRenderer2d.tryGetRenderAsset font renderer with
                | ValueSome renderAsset ->
                    match renderAsset with
                    | FontAsset (fontSizeDefault, font) ->

                        // determine font size
                        let fontSize =
                            match fontSizing with
                            | Some fontSize -> fontSize * single renderer.Viewport.DisplayScalar
                            | None -> fontSizeDefault * single renderer.Viewport.DisplayScalar

                        // attempt to find or create text texture
                        // NOTE: because of the hacky way the caret is shown, texture is recreated every blink on / off.
                        let textTextureOpt =
                            let textTextureKey = (perimeter, text, font, fontSize, fontStyling, color, justification, lineSpacing)
                            match renderer.TextTextures.TryGetValue textTextureKey with
                            | (false, _) ->
                        
                                // gather rendering resources
                                let (offset, textSurfacePtr) =

                                    // create sdl color
                                    let mutable colorSdl = SDL_Color ()
                                    colorSdl.r <- color.R8
                                    colorSdl.g <- color.G8
                                    colorSdl.b <- color.B8
                                    colorSdl.a <- color.A8

                                    // attempt to configure sdl font size
                                    if not (SDL3_ttf.TTF_SetFontSize (font, fontSize)) then
                                        let error = SDL3.SDL_GetError ()
                                        Log.infoOnce ("Failed to set font size for font '" + scstring font + "' due to: " + error)
                                        SDL3_ttf.TTF_SetFontSize (font, fontSizeDefault * single renderer.Viewport.DisplayScalar) |> ignore<SDLBool>

                                    // configure sdl font style
                                    let styleSdl =
                                        if fontStyling.Count > 0 then // OPTIMIZATION: avoid set queries where possible.
                                            (if fontStyling.Contains Bold then TTF_FontStyleFlags.TTF_STYLE_BOLD else TTF_FontStyleFlags.TTF_STYLE_NORMAL) |||
                                            (if fontStyling.Contains Italic then TTF_FontStyleFlags.TTF_STYLE_ITALIC else TTF_FontStyleFlags.TTF_STYLE_NORMAL) |||
                                            (if fontStyling.Contains Underline then TTF_FontStyleFlags.TTF_STYLE_UNDERLINE else TTF_FontStyleFlags.TTF_STYLE_NORMAL) |||
                                            (if fontStyling.Contains Strikethrough then TTF_FontStyleFlags.TTF_STYLE_STRIKETHROUGH else TTF_FontStyleFlags.TTF_STYLE_NORMAL)
                                        else TTF_FontStyleFlags.TTF_STYLE_NORMAL
                                    SDL3_ttf.TTF_SetFontStyle (font, styleSdl)

                                    // configure sdl font line skip as a multiple of the font's own line skip, remembering
                                    // the font's own line skip to restore after rendering since the font is shared
                                    let fontLineSkipDefault = SDL3_ttf.TTF_GetFontLineSkip font
                                    if lineSpacing <> 1.0f then
                                        // NOTE: line spacing is clamped at zero since sdl fails to render a negative line skip.
                                        let fontLineSkip = single fontLineSkipDefault * max lineSpacing 0.0f
                                        SDL3_ttf.TTF_SetFontLineSkip (font, int (round fontLineSkip))

                                    // render text to surface
                                    let offsetAndTextSurfacePtr =
                                        match justification with
                                        | Unjustified wrapped ->
                                            let textSurfacePtr =
                                                if wrapped
                                                then SDL3_ttf.TTF_RenderText_Blended_Wrapped (font, text, 0un, colorSdl, int size.X)
                                                else SDL3_ttf.TTF_RenderText_Blended (font, text, 0un, colorSdl)
                                            if NativePtr.notNullPtr textSurfacePtr then
                                                let textSurface = NativePtr.toByRef textSurfacePtr
                                                let textSurfaceHeight = single textSurface.h
                                                let offsetY = size.Y - textSurfaceHeight
                                                (v2 0.0f offsetY, textSurfacePtr)
                                            else (v2Zero, textSurfacePtr)
                                        | Justified (h, v) ->
                                            let mutable width = 0
                                            let mutable height = 0
                                            SDL3_ttf.TTF_GetStringSize (font, text, 0un, &&width, &&height) |> ignore<SDLBool>
                                            let textSurfacePtr = SDL3_ttf.TTF_RenderText_Blended (font, text, 0un, colorSdl)
                                            let offsetX =
                                                match h with
                                                | JustifyLeft -> 0.0f
                                                | JustifyCenter -> floor ((size.X - single width) * 0.5f)
                                                | JustifyRight -> size.X - single width
                                            let offsetY =
                                                match v with
                                                | JustifyTop -> size.Y - single height
                                                | JustifyMiddle -> floor ((size.Y - single height) * 0.5f)
                                                | JustifyBottom -> 0.0f
                                            let offset = v2 offsetX offsetY
                                            (offset, textSurfacePtr)

                                    // restore the font's own line skip
                                    if lineSpacing <> 1.0f then SDL3_ttf.TTF_SetFontLineSkip (font, fontLineSkipDefault)
                                    offsetAndTextSurfacePtr

                                // render only when a valid surface was created
                                if NativePtr.notNullPtr textSurfacePtr then

                                    // construct mvp matrix
                                    let textSurface = NativePtr.toByRef textSurfacePtr
                                    let textSurfaceWidth = textSurface.pitch / 4 // NOTE: textSurface.w may be an innacurate representation of texture width in SDL2_ttf versions beyond v2.0.15 because... I don't know why.
                                    let textSurfaceHeight = textSurface.h

                                    // create and load texture
                                    let metadata = TextureMetadata.make textSurfaceWidth textSurfaceHeight
                                    let textTextureInternal =
                                        TextureInternal.create
                                            "Text Texture" MipmapNone AttachmentNone Texture2d VkImageUsageFlags.None
                                            Uncompressed.ImageFormat Uncompressed.PixelFormat metadata renderer.VulkanContext
                                    TextureInternal.uploadAsync renderer.VulkanContext.RenderCommandBuffer metadata 0 0 textSurface.pixels textTextureInternal renderer.VulkanContext
                                    let textTexture = EagerTexture textTextureInternal

                                    // destroy text surface
                                    SDL3.SDL_DestroySurface textSurfacePtr

                                    // register texture for reuse
                                    renderer.TextTextures.Add (textTextureKey, (ref true, (textSurfaceWidth, textSurfaceHeight, offset, textTexture)))
                                    Some (textSurfaceWidth, textSurfaceHeight, offset, textTexture)

                                // error
                                else Log.infoOnce ("Failed to render text '" + text + "' due to: " + SDL3.SDL_GetError ()); None

                            // already exists, so mark as used and reuse
                            | (true, (used, (textSurfaceWidth, textSurfaceHeight, offset, textTexture))) ->
                                used.Value <- true
                                Some (textSurfaceWidth, textSurfaceHeight, offset, textTexture)

                        // attempt to render text
                        match textTextureOpt with
                        | Some (textSurfaceWidth, textSurfaceHeight, offset, textTexture) ->
                         
                            // construct mvp matrix from current view projection (not cached, as it changes with window resize)
                            let translation = (position + offset).V3
                            let scale = v3 (single textSurfaceWidth) (single textSurfaceHeight) 1.0f
                            let modelTranslation = Matrix4x4.CreateTranslation translation
                            let modelScale = Matrix4x4.CreateScale scale
                            let modelMatrix = modelScale * modelTranslation
                            let modelViewProjection = modelMatrix * viewProjection2d

                            // draw text sprite
                            let (vertices, indices) = renderer.TextQuad
                            let (spriteVertUniform, spriteFragUniform, pipeline) =
                                match renderer.SpriteSingletonPipelines.TryGetValue pipelineName with
                                | (true, pipeline) -> pipeline
                                | (false, _) -> renderer.SpriteSingletonPipelines[Constants.Render.PipelineNameDefault]
                            let insetOpt : Box2 voption = ValueNone
                            let userDefinedImageTextures =
                                { UserDefinedImage0Texture = renderer.UserDefinedImage0Texture
                                  UserDefinedImage1Texture = renderer.UserDefinedImage1Texture
                                  UserDefinedImage2Texture = renderer.UserDefinedImage2Texture }
                            let color = Color.White
                            SpriteSingleton.drawSpriteSingleton
                                (vertices, indices, absolute, &viewProjectionClipAbsolute, &viewProjectionClipRelative, modelViewProjection,
                                 &insetOpt, &clipOpt, textSurfaceWidth, textSurfaceHeight, textTexture, &userDefinedImageTextures,
                                 &color, Unflipped, &userDefinedSettings, renderer.UnfilteredSampler, renderer.Viewport, resolveTexture, spriteVertUniform, spriteFragUniform, pipeline, renderer.VulkanContext)

                        | None -> ()

                    // fin
                    | _ -> Log.infoOnce ("Cannot render text with a non-font asset for '" + scstring font + "'.")
                | ValueNone -> Log.infoOnce ("TextDescriptor failed due to unloadable asset for '" + scstring font + "'.")
    
    static member private renderDescriptor descriptor eyeCenter eyeSize resolveTexture renderer =
        match descriptor with
        | RenderSprite descriptor ->
            VulkanRenderer2d.renderSprite
                (&descriptor.Transform, &descriptor.InsetOpt, &descriptor.ClipOpt, descriptor.Image, &descriptor.UserDefinedImages, descriptor.PipelineName,
                 &descriptor.Color, descriptor.Blend, &descriptor.Emission, descriptor.Flip, &descriptor.UserDefinedSettings, resolveTexture, renderer)
        | RenderSprites descriptor ->
            let sprites = descriptor.Sprites
            for index in 0 .. sprites.Length - 1 do
                let sprite = &sprites[index]
                VulkanRenderer2d.renderSprite
                    (&sprite.Transform, &sprite.InsetOpt, &sprite.ClipOpt, sprite.Image, &sprite.UserDefinedImages, sprite.PipelineName,
                     &sprite.Color, sprite.Blend, &sprite.Emission, sprite.Flip, &sprite.UserDefinedSettings, resolveTexture, renderer)
        | RenderSpriteDescriptors descriptor ->
            let sprites = descriptor.SpriteDescriptors
            for index in 0 .. sprites.Length - 1 do
                let sprite = sprites[index]
                VulkanRenderer2d.renderSprite
                    (&sprite.Transform, &sprite.InsetOpt, &sprite.ClipOpt, sprite.Image, &sprite.UserDefinedImages, sprite.PipelineName,
                     &sprite.Color, sprite.Blend, &sprite.Emission, sprite.Flip, &sprite.UserDefinedSettings, resolveTexture, renderer)
        | RenderSpriteParticles descriptor ->
            VulkanRenderer2d.renderSpriteParticles
                (&descriptor.ClipOpt, descriptor.Blend, descriptor.Image, descriptor.UserDefinedImages, descriptor.PipelineName,
                 descriptor.Particles, resolveTexture, renderer)
        | RenderCachedSprite descriptor ->
            let d = descriptor
            VulkanRenderer2d.renderSprite
                (&d.CachedSprite.Transform, &d.CachedSprite.InsetOpt, &d.CachedSprite.ClipOpt, d.CachedSprite.Image, &d.CachedSprite.UserDefinedImages, d.CachedSprite.PipelineName,
                 &d.CachedSprite.Color, d.CachedSprite.Blend, &d.CachedSprite.Emission, d.CachedSprite.Flip, &d.CachedSprite.UserDefinedSettings, resolveTexture, renderer)
        | RenderText descriptor ->
            VulkanRenderer2d.renderText
                (&descriptor.Transform, &descriptor.ClipOpt, descriptor.PipelineName, descriptor.Text, descriptor.Font, descriptor.FontSizing, descriptor.FontStyling,
                 &descriptor.Color, descriptor.Justification, descriptor.LineSpacing, descriptor.CaretOpt, &descriptor.UserDefinedSettings, eyeCenter, eyeSize, resolveTexture, renderer)
        | RenderTiles descriptor ->
            VulkanRenderer2d.renderTiles
                (&descriptor.Transform, &descriptor.ClipOpt, &descriptor.Color, &descriptor.Emission, descriptor.PipelineName,
                 &descriptor.UserDefinedSettings, descriptor.MapSize, descriptor.Tiles, descriptor.TileSourceSize, descriptor.TileSize, descriptor.TileAssets,
                 eyeCenter, eyeSize, resolveTexture, renderer)
        | RenderContour descriptor ->
            VulkanRenderer2d.renderContour descriptor eyeCenter eyeSize resolveTexture renderer
        | RenderPoint2d point ->
            let segments = Primitive2d.reserve 1 renderer.Segment2dPipeline
            segments[0] <- Segment2dStruct (start = point.Position, stop = point.Position, color = point.Color.V4, width = point.Size)
            VulkanRenderer2d.renderSegments2d 1 point.Absolute eyeCenter eyeSize resolveTexture renderer
        | RenderPoints2d points ->
            let count = VulkanRenderer2d.getPrimitives2dCount points.Position.Length points.Color
            let segments = Primitive2d.reserve count renderer.Segment2dPipeline
            for i in 0 .. dec count do
                let color = match points.Color with Left color -> color | Right colors -> colors[i]
                segments[i] <- Segment2dStruct (start = points.Position[i], stop = points.Position[i], color = color.V4, width = points.Size)
            VulkanRenderer2d.renderSegments2d count points.Absolute eyeCenter eyeSize resolveTexture renderer
        | RenderSegment2d segment ->
            let segments = Primitive2d.reserve 1 renderer.Segment2dPipeline
            segments[0] <- Segment2dStruct (start = segment.Segment.A, stop = segment.Segment.B, color = segment.Color.V4, width = segment.Width)
            VulkanRenderer2d.renderSegments2d 1 segment.Absolute eyeCenter eyeSize resolveTexture renderer
        | RenderSegments2d segments2d ->
            let count = VulkanRenderer2d.getPrimitives2dCount segments2d.Segment.Length segments2d.Color
            let segments = Primitive2d.reserve count renderer.Segment2dPipeline
            for i in 0 .. dec count do
                let color = match segments2d.Color with Left color -> color | Right colors -> colors[i]
                let segment = segments2d.Segment[i]
                segments[i] <- Segment2dStruct (start = segment.A, stop = segment.B, color = color.V4, width = segments2d.Width)
            VulkanRenderer2d.renderSegments2d count segments2d.Absolute eyeCenter eyeSize resolveTexture renderer
        | RenderTriangle2d triangle ->
            let triangles = Primitive2d.reserve 1 renderer.Triangle2dPipeline
            triangles[0] <- Triangle2dStruct (a = triangle.A, b = triangle.B, c = triangle.C, color = triangle.Color.V4)
            VulkanRenderer2d.renderTriangles2d 1 triangle.Absolute eyeCenter eyeSize resolveTexture renderer
        | RenderTriangles2d triangles2d ->
            if triangles2d.Vertices.Length % 3 <> 0 then
                Log.warnOnce "Triangle vertex count isn't a multiple of three; dropping the vertices left over."
            let count = VulkanRenderer2d.getPrimitives2dCount (triangles2d.Vertices.Length / 3) triangles2d.Color
            let triangles = Primitive2d.reserve count renderer.Triangle2dPipeline
            for i in 0 .. dec count do
                let color = match triangles2d.Color with Left color -> color | Right colors -> colors[i]
                let v = i * 3
                triangles[i] <- Triangle2dStruct (a = triangles2d.Vertices[v], b = triangles2d.Vertices[v + 1], c = triangles2d.Vertices[v + 2], color = color.V4)
            VulkanRenderer2d.renderTriangles2d count triangles2d.Absolute eyeCenter eyeSize resolveTexture renderer

    static member private renderLayeredOperations eyeCenter eyeSize resolveTexture renderer =
        for operation in renderer.LayeredOperations do
            VulkanRenderer2d.renderDescriptor operation.RenderOperation2d eyeCenter eyeSize resolveTexture renderer

    static member private preRender eyeCenter eyeSize viewport renderMessages resolveTextureFormat renderer =

        // destroy the tossed textures that no frame in flight may still be using
        ResourceDumpster<_>.dump renderer.TextureDumpster

        // begin sprite batch frame
        let viewProjectionAbsolute = Viewport.getViewProjection2d true eyeCenter eyeSize viewport
        let viewProjectionRelative = Viewport.getViewProjection2d false eyeCenter eyeSize viewport
        let viewProjectionClipAbsolute = Viewport.getViewProjectionClip true eyeCenter eyeSize viewport
        let viewProjectionClipRelative = Viewport.getViewProjectionClip false eyeCenter eyeSize viewport
        SpriteBatch.beginSpriteBatchFrame (&viewProjectionAbsolute, &viewProjectionRelative, &viewProjectionClipAbsolute, &viewProjectionClipRelative, renderer.SpriteBatchEnv)

        // begin single sprite frame
        for (_, _, pipeline) in renderer.SpriteSingletonPipelines.Values do
            Pipeline.beginFrame pipeline

        // being contour frame
        match renderer.ContourPipeline with (_, _, _, _, _, pipeline) -> Pipeline.beginFrame pipeline

        // begin point, segment, and triangle frame
        Pipeline.beginFrame renderer.Segment2dPipeline.Pipeline
        Pipeline.beginFrame renderer.Triangle2dPipeline.Pipeline

        // categorize render messages
        VulkanRenderer2d.categorizeRenderMessages renderMessages resolveTextureFormat renderer

        // sort layered operations
        VulkanRenderer2d.sortLayeredOperations renderer

    static member private render eyeCenter eyeSize viewport resolveTexture renderer =

        // invalidate caches and reload fonts when viewport changes
        if renderer.Viewport.DisplayScalar <> viewport.DisplayScalar then
            VulkanRenderer2d.invalidateCaches renderer
            for package in renderer.RenderPackages.Values do
                for (assetName, (lastWriteTime, asset, renderAsset)) in package.Assets.Pairs do
                    if renderAsset.IsFontAsset then
                        VulkanRenderer2d.freeRenderAsset renderAsset renderer
                        match VulkanRenderer2d.tryLoadRenderAsset package.PackageState asset renderer with
                        | Some renderAsset -> package.Assets[assetName] <- (lastWriteTime, asset, renderAsset)
                        | None -> Log.fail ("Failed to reload font '" + scstring asset.AssetTag + "' on DisplayScalar change.")

        // update viewport
        renderer.Viewport <- viewport

        // reload render assets when requested on previous frame
        if renderer.ReloadAssetsRequested then
            VulkanRenderer2d.handleReloadShaders renderer // waits for renders to complete, relevant to all asset reload
            VulkanRenderer2d.handleReloadRenderAssets renderer
            renderer.ReloadAssetsRequested <- false

        // render layered operations
        VulkanRenderer2d.renderLayeredOperations eyeCenter eyeSize resolveTexture renderer

        // clear layered operations
        renderer.LayeredOperations.Clear ()

        // end sprite batch frame
        SpriteBatch.endSpriteBatchFrame renderer.Viewport resolveTexture renderer.SpriteBatchEnv

        // sweep up any text textures that went unused this frame and mark remaining text textures as unused for next
        // frame
        let textTexturesUnused =
            renderer.TextTextures
            |> Seq.filter (fun entry -> not (fst entry.Value).Value)
            |> Seq.map (fun entry -> entry.Key)
            |> Seq.toArray
        for entry in textTexturesUnused do
            let (_, _, _, textTexture) = snd renderer.TextTextures[entry]
            ResourceDumpster<_>.toss textTexture renderer.TextureDumpster
            renderer.TextTextures.Remove entry |> ignore<bool>
        for entry in renderer.TextTextures.Values do
            let used = fst entry
            used.Value <- false

    /// Make a VulkanRenderer2d.
    static member make viewport resolveTexture (context : VulkanContext) =

        // create samplers
        let unfilteredSampler = Sampler.create "Unfiltered Sampler" VkSamplerAddressMode.Repeat VkFilter.Nearest VkFilter.Nearest false context
        let filteredSampler = Sampler.create "Filtered Sampler" VkSamplerAddressMode.Repeat VkFilter.Linear VkFilter.Linear true context

        // create text resources
        let spriteSingletonPipeline = SpriteSingleton.createSpriteSingletonPipeline Constants.Paths.SpriteSingletonShaderFilePath resolveTexture context
        let spriteSingletonPipelines = dictPlus StringComparer.Ordinal [(Constants.Render.PipelineNameDefault, spriteSingletonPipeline)]
        let textQuad = SpriteSingleton.createSpriteQuad true context
        let textureDumpster = ResourceDumpster<_>.make (fun texture -> Texture.destroy texture context)

        // create sprite batch env
        let spriteBatchEnv = SpriteBatch.createSpriteBatchEnv unfilteredSampler filteredSampler resolveTexture context

        // create contour pipeline (Slug analytic coverage)
        let contourPipeline = Contour.createPipeline resolveTexture context

        // create point, segment, and triangle pipelines
        let segment2dPipeline = Primitive2d.createSegment2dPipeline resolveTexture context
        let triangle2dPipeline = Primitive2d.createTriangle2dPipeline resolveTexture context

        // create user-defined textures
        let userDefinedImage0Texture =
            match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage0.png") RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load user-defined image 0 texture due to: " + error)
        let userDefinedImage1Texture =
            match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage1.png") RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load user-defined image 1 texture due to: " + error)
        let userDefinedImage2Texture =
            match TextureInternal.tryCreate false true Uncompressed ("Assets/Default/UserDefinedImage2.png") RenderThread context with
            | Right textureInternal -> EagerTexture textureInternal
            | Left error -> failwith ("Could not load user-defined image 2 texture due to: " + error)

        // make renderer
        let renderer =
            { Viewport = viewport
              TextQuad = textQuad
              UnfilteredSampler = unfilteredSampler
              FilteredSampler = filteredSampler
              SpriteSingletonPipelines = spriteSingletonPipelines
              SpriteBatchEnv = spriteBatchEnv
              ContourPipeline = contourPipeline
              Segment2dPipeline = segment2dPipeline
              Triangle2dPipeline = triangle2dPipeline
              TextTextures = dictPlus HashIdentity.Structural []
              UserDefinedImage0Texture = userDefinedImage0Texture
              UserDefinedImage1Texture = userDefinedImage1Texture
              UserDefinedImage2Texture = userDefinedImage2Texture
              RenderPackages = dictPlus StringComparer.Ordinal []
              RenderPackageCachedOpt = Unchecked.defaultof<_>
              RenderAssetCached = { CachedAssetTagOpt = Unchecked.defaultof<_>; CachedRenderAsset = Unchecked.defaultof<_> }
              ReloadAssetsRequested = false
              LayeredOperations = List ()
              TextureDumpster = textureDumpster
              VulkanContext = context }

        // fin
        renderer
    
    interface Renderer2d with

        member renderer.PreRender eyeCenter eyeSize viewport renderMessages resolveTextureFormat =
            VulkanRenderer2d.preRender eyeCenter eyeSize viewport renderMessages resolveTextureFormat renderer

        member renderer.Render eyeCenter eyeSize viewport resolveTexture =
            VulkanRenderer2d.render eyeCenter eyeSize viewport resolveTexture renderer

        member renderer.CleanUp () =

            // destroy vulkan resources
            for (_, _, spriteSingletonPipeline) in renderer.SpriteSingletonPipelines.Values do
                Pipeline.destroy spriteSingletonPipeline renderer.VulkanContext
            let (textVertexBuffer, textIndexBuffer) = renderer.TextQuad
            let (contourVertexBuffer, contourIndexBuffer, _, _, _, contourPipeline) = renderer.ContourPipeline
            Texture.destroy renderer.UserDefinedImage0Texture renderer.VulkanContext
            Texture.destroy renderer.UserDefinedImage1Texture renderer.VulkanContext
            Texture.destroy renderer.UserDefinedImage2Texture renderer.VulkanContext
            for (_, _, _, textTexture) in Seq.map snd renderer.TextTextures.Values do Texture.destroy textTexture renderer.VulkanContext
            renderer.TextTextures.Clear ()
            Sampler.destroy renderer.UnfilteredSampler
            Sampler.destroy renderer.FilteredSampler
            Pipeline.destroy contourPipeline renderer.VulkanContext
            Primitive2d.destroyPipeline renderer.Segment2dPipeline renderer.VulkanContext
            Primitive2d.destroyPipeline renderer.Triangle2dPipeline renderer.VulkanContext
            VulkanBuffer.destroy textVertexBuffer renderer.VulkanContext
            VulkanBuffer.destroy textIndexBuffer renderer.VulkanContext
            VulkanBuffer.destroy contourVertexBuffer renderer.VulkanContext
            VulkanBuffer.destroy contourIndexBuffer renderer.VulkanContext

            // destroy sprite batch environment
            SpriteBatch.destroySpriteBatchEnv renderer.SpriteBatchEnv

            // destroy loaded assets
            let renderPackages = renderer.RenderPackages |> Seq.map (fun entry -> entry.Value)
            let renderAssets = renderPackages |> Seq.map (fun package -> package.Assets.Values) |> Seq.concat
            for (_, _, renderAsset) in renderAssets do VulkanRenderer2d.freeRenderAsset renderAsset renderer
            renderer.RenderPackages.Clear ()

            // destroy texture dumpster
            ResourceDumpster<_>.dumpAll renderer.TextureDumpster
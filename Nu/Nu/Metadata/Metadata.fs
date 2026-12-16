// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Buffers.Binary
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Numerics
open System.Threading
open TiledSharp
open Prime
open Nu.Vulkan

/// A tile map's metadata.
type TileMapMetadata =
    { TileMapImageAssets : struct (TmxTileset * Image AssetTag) array
      TileMap : TmxMap }

/// Metadata for an asset. Useful to describe various attributes of an asset without having the full asset loaded into
/// memory.
type Metadata =
    | RawMetadata
    | TextureMetadata of TextureMetadata
    | TileMapMetadata of TileMapMetadata
    | StaticModelMetadata of PhysicallyBasedModel
    | AnimatedModelMetadata of PhysicallyBasedModel
    | SoundMetadata
    | SongMetadata

/// Metadata functions.
[<RequireQualifiedAccess>]
module Metadata =

    let mutable private Initialized = false
    let mutable private AssetGraphOpt : AssetGraph option = None
    let private MetadataPackagesLoaded = ConcurrentDictionary<string, ConcurrentDictionary<string, DateTimeOffset * string * Metadata>> ()

    /// Thread-safe.
    let private tryGenerateRawMetadata (asset : Asset) =
        if File.Exists asset.FilePath
        then Some RawMetadata
        else None

    /// Thread-safe.
    let private tryGenerateTextureMetadataFromFilePath (filePath : string) =
        if File.Exists filePath then
            let platform = Environment.OSVersion.Platform
            let fileExtension = PathF.GetExtensionLower filePath
            if fileExtension = ".dds" then
                let ddsHeader = Array.zeroCreate<byte> 28
                use fileStream = new FileStream (filePath, FileMode.Open, FileAccess.Read, FileShare.Read)
                fileStream.ReadExactly ddsHeader
                let height = BinaryPrimitives.ReadUInt32LittleEndian (ddsHeader.AsSpan (12, 4))
                let width = BinaryPrimitives.ReadUInt32LittleEndian (ddsHeader.AsSpan (16, 4))
                let depth = if Hl.inferTexture3d filePath then max 1 (int (BinaryPrimitives.ReadUInt32LittleEndian (ddsHeader.AsSpan (24, 4)))) else 1
                Some (TextureMetadata.make3d (int width) (int height) depth)
            elif fileExtension = ".ktx" then
                let ktxHeader = Array.zeroCreate<byte> 48
                use fileStream = new FileStream (filePath, FileMode.Open, FileAccess.Read, FileShare.Read)
                fileStream.ReadExactly ktxHeader
                let width = BinaryPrimitives.ReadUInt32LittleEndian (ktxHeader.AsSpan (36, 4))
                let height = BinaryPrimitives.ReadUInt32LittleEndian (ktxHeader.AsSpan (40, 4))
                let depth = if Hl.inferTexture3d filePath then max 1 (int (BinaryPrimitives.ReadUInt32LittleEndian (ktxHeader.AsSpan (44, 4)))) else 1
                Some (TextureMetadata.make3d (int width) (int height) depth)
            elif fileExtension = ".tga" then
                let ddsHeader = Array.zeroCreate<byte> 16
                use fileStream = new FileStream (filePath, FileMode.Open, FileAccess.Read, FileShare.Read)
                fileStream.ReadExactly ddsHeader
                let width = BinaryPrimitives.ReadUInt16LittleEndian (ddsHeader.AsSpan (12, 2))
                let height = BinaryPrimitives.ReadUInt16LittleEndian (ddsHeader.AsSpan (14, 2))
                Some (TextureMetadata.make (int width) (int height))
            elif platform = PlatformID.Win32NT || platform = PlatformID.Win32Windows then
                use fileStream = new FileStream (filePath, FileMode.Open, FileAccess.Read, FileShare.Read)
                use image = Drawing.Image.FromStream (fileStream, false, false)
                Some (TextureMetadata.make image.Width image.Height)
            else
                Log.infoOnce "Slow path used to load texture metadata."
                match TextureData.tryCreate true filePath with
                | Some textureData ->
                    let metadata = textureData.Metadata
                    TextureData.destroy textureData
                    Some metadata
                | None ->
                    let errorMessage = "Failed to load texture metadata for '" + filePath + "."
                    Log.error errorMessage
                    None
        else
            let errorMessage = "Failed to load texture due to missing file '" + filePath + "'."
            Log.error errorMessage
            None

    /// Thread-safe.
    let private tryGenerateTextureMetadata (asset : Asset) =
        match tryGenerateTextureMetadataFromFilePath asset.FilePath with
        | Some metadata -> Some (TextureMetadata metadata)
        | None -> None

    /// Thread-safe.
    let private tryGenerateTileMapMetadata (asset : Asset) =
        try let tmxMap = TmxMap (asset.FilePath, true)
            let imageAssets = tmxMap.GetImageAssets asset.AssetTag.PackageName
            Some (TileMapMetadata { TileMapImageAssets = imageAssets; TileMap = tmxMap })
        with exn ->
            let errorMessage = "Failed to load TmxMap '" + asset.FilePath + "' due to: " + scstring exn
            Log.error errorMessage
            None

    /// Thread-safe.
    let private tryGenerateModelMetadata (asset : Asset) =
        if File.Exists asset.FilePath then
            let textureClient = TextureClient None // unused. TODO: consider making this opt.
            let sceneClient = PhysicallyBasedSceneClient () // unused. TODO: consider making this opt.
            match sceneClient.TryCreatePhysicallyBasedModel asset.FilePath PhysicallyBasedMaterial.empty textureClient None with
            | Right model ->
                if model.Animated
                then Some (AnimatedModelMetadata model)
                else Some (StaticModelMetadata model)
            | Left error ->
                let errorMessage = "Failed to load model '" + asset.FilePath + "' due to: " + error
                Log.error errorMessage
                None
        else
            let errorMessage = "Failed to load model due to missing file '" + asset.FilePath + "'."
            Log.error errorMessage
            None

    /// Thread-safe.
    let private tryGenerateAssetMetadata (asset : Asset) =
        let extension = PathF.GetExtensionLower asset.FilePath
        match extension with
        | RawExtension _ -> tryGenerateRawMetadata asset
        | ImageExtension _ -> tryGenerateTextureMetadata asset
        | TileMapExtension _ -> tryGenerateTileMapMetadata asset
        | ModelExtension _ -> tryGenerateModelMetadata asset
        | SoundExtension _ -> Some SoundMetadata
        | SongExtension _ -> Some SongMetadata
        | _ -> None

    /// Thread-safe.
    let private tryGenerateMetadataPackage packageName assetGraph =

        // collect the available assets from the package
        match AssetGraph.tryCollectAssetsFromPackage None packageName assetGraph with
        | Right assetsCollected ->

            // compose and start the package loading task
            let task =
                assetsCollected
                |> List.map (fun asset ->
                    vsync {
                        match tryGenerateAssetMetadata asset with
                        | Some metadata ->
                            let lastWriteTime =
                                try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                                with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                            return Some (asset.AssetTag.AssetName, (lastWriteTime, asset.FilePath, metadata))
                        | None -> return None })
                |> Vsync.Parallel
                |> Vsync.StartAsTask

            // repeatedly poll and sleep the calling thread until the tasks are done to keep the OS from concluding the
            // application is hung
            while not task.IsCompleted do
                SdlEvents.poll ()
                Thread.Sleep 1

            // populate a dictionary with the loaded assets
            let package =
                task.Result
                |> Array.definitize
                |> Map.ofArray
                |> Array.ofSeq
                |> fun assets -> ConcurrentDictionary (-1, assets, HashIdentity.Structural)
            package

        // log error and return empty dictionary
        | Left error ->
            Log.info ("Could not load asset metadata for package '" + packageName + "' due to: " + error)
            ConcurrentDictionary (-1, Seq.empty, HashIdentity.Structural)

    /// Attempt to load the given metadata package.
    /// Thread-safe.
    let loadMetadataPackage packageName =
        match AssetGraphOpt with
        | Some assetGraph ->
            if  assetGraph.PackageDescriptors.ContainsKey packageName &&
                not (MetadataPackagesLoaded.ContainsKey packageName) then
                let package = tryGenerateMetadataPackage packageName assetGraph
                MetadataPackagesLoaded.TryAdd (packageName, package) |> ignore<bool>
        | None -> ()

    /// Attempt to unload the given metadata package.
    /// Thread-safe.
    let unloadMetadataPackage packageName =
        MetadataPackagesLoaded.Remove packageName

    /// Reload metadata.
    /// Thread-safe.
    let reloadMetadata () =

        // reload outdated metadata from collected package, keeping the reloaded asset graph for packages loaded later
        let assetGraph = AssetGraph.makeFromFileOpt Assets.Global.AssetGraphFilePath
        AssetGraphOpt <- Some assetGraph
        for packageEntry in assetGraph.PackageDescriptors do
            let metadataPackageName = packageEntry.Key
            match MetadataPackagesLoaded.TryGetValue metadataPackageName with
            | (true, metadataPackage) ->
                match AssetGraph.tryCollectAssetsFromPackage None metadataPackageName assetGraph with
                | Right assetsCollected ->

                    // categorize existing assets based on the required action
                    let assetsExisting = metadataPackage
                    let assetsToKeep = Dictionary ()
                    for assetEntry in assetsExisting do
                        let assetName = assetEntry.Key
                        let (lastWriteTime, filePath, audioAsset) = assetEntry.Value
                        let lastWriteTime' =
                            try DateTimeOffset (File.GetLastWriteTime filePath)
                            with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                        if lastWriteTime >= lastWriteTime' then
                            assetsToKeep.Add (assetName, (lastWriteTime, filePath, audioAsset))

                    // categorize assets to load
                    let assetsToLoad = HashSet ()
                    for asset in assetsCollected do
                        if not (assetsToKeep.ContainsKey asset.AssetTag.AssetName) then
                            assetsToLoad.Add asset |> ignore<bool>

                    // load assets
                    let assetsLoaded = Dictionary ()
                    for asset in assetsToLoad do
                        match tryGenerateAssetMetadata asset with
                        | Some assetMetadata ->
                            let lastWriteTime =
                                try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                                with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                            assetsLoaded[asset.AssetTag.AssetName] <- (lastWriteTime, asset.FilePath, assetMetadata)
                        | None -> ()

                    // insert assets into package
                    for assetEntry in assetsLoaded do
                        let assetName = assetEntry.Key
                        let (lastWriteTime, filePath, audioAsset) = assetEntry.Value
                        metadataPackage[assetName] <- (lastWriteTime, filePath, audioAsset)

                    // insert package
                    MetadataPackagesLoaded.TryAdd (metadataPackageName, metadataPackage) |> ignore<bool>

                // handle error case
                | Left error -> Log.info ("Metadata package regeneration failed due to: '" + error)
            | (false, _) -> ()

    /// Attempt to get the metadata package containing the given asset, attempt to load it if it isn't already.
    /// Thread-safe.
    let private tryGetMetadataPackage (assetTag : AssetTag) =
        let mutable package = Unchecked.defaultof<_>
        if MetadataPackagesLoaded.TryGetValue (assetTag.PackageName, &package)
        then ValueSome package // OPTIMIZATION: eliding allocation with voption.
        else
            match AssetGraphOpt with
            | Some assetGraph ->
                if assetGraph.PackageDescriptors.ContainsKey assetTag.PackageName then
                    Log.infoOnce ("Loading Metadata package '" + assetTag.PackageName + "' for asset '" + assetTag.AssetName + "' on the fly.")
                    let package = tryGenerateMetadataPackage assetTag.PackageName assetGraph
                    MetadataPackagesLoaded.TryAdd (assetTag.PackageName, package) |> ignore<bool>
                    ValueSome package
                else ValueNone
            | None -> ValueNone

    /// Get the metadate packages that have been loaded.
    /// NOTE: this is a potentially expensive call as the tree of ConcurrentDictionaries must be copied to avoid
    /// invalidating enumeration in a multi-threaded context.
    /// Thread-safe.
    let getMetadataPackagesLoaded () =
        MetadataPackagesLoaded.ToArray ()
        |> Array.map (fun packageEntry -> KeyValuePair (packageEntry.Key, packageEntry.Value.ToArray ()))

    /// Determine that a given asset's metadata exists.
    /// Thread-safe.
    let getMetadataExists (assetTag : AssetTag) =
        match tryGetMetadataPackage assetTag with
        | ValueSome package ->
            match package.TryGetValue assetTag.AssetName with
            | (true, (_, _, _)) -> true
            | (false, _) -> false
        | ValueNone -> false

    /// Attempt to get the file path of the given asset.
    /// Thread-safe.
    let tryGetFilePath (assetTag : AssetTag) =
        match tryGetMetadataPackage assetTag with
        | ValueSome package ->
            match package.TryGetValue assetTag.AssetName with
            | (true, (_, filePath, _)) -> Some filePath
            | (false, _) -> None
        | ValueNone -> None

    /// Attempt to get the metadata of the given asset.
    /// Thread-safe.
    let tryGetMetadata (assetTag : AssetTag) =
        match tryGetMetadataPackage assetTag with
        | ValueSome package ->
            let mutable asset = Unchecked.defaultof<_>
            if package.TryGetValue (assetTag.AssetName, &asset)
            then ValueSome (__c asset)
            else ValueNone
        | ValueNone -> ValueNone

    /// Attempt to get the texture metadata of the given image.
    /// Thread-safe.
    let tryGetTextureMetadata (image : Image AssetTag) =
        match tryGetMetadata image with
        | ValueSome (TextureMetadata metadata) -> ValueSome metadata
        | ValueNone -> ValueNone
        | _ -> ValueNone

    /// Forcibly get the texture metadata of the given image (throwing on failure).
    /// Thread-safe.
    let getTextureMetadata image =
        ValueOption.get (tryGetTextureMetadata image)

    /// Attempt to get the texture size of the given image, its depth being 1 for all but 3d textures.
    /// Thread-safe.
    let tryGetTextureSize (image : Image AssetTag) =
        match tryGetTextureMetadata image with
        | ValueSome metadata -> ValueSome (v3i metadata.TextureWidth metadata.TextureHeight metadata.TextureDepth)
        | ValueNone -> ValueNone

    /// Forcibly get the texture size of the given image (throwing on failure).
    /// Thread-safe.
    let getTextureSize image =
        ValueOption.get (tryGetTextureSize image)

    /// Attempt to get the texture size of the given image, its depth being 1 for all but 3d textures.
    /// Thread-safe.
    let tryGetTextureSizeF image =
        match tryGetTextureSize image with
        | ValueSome size -> ValueSome size.V3
        | ValueNone -> ValueNone

    /// Forcibly get the texture size of the given image (throwing on failure).
    /// Thread-safe.
    let getTextureSizeF image =
        ValueOption.get (tryGetTextureSizeF image)

    /// Attempt to get the metadata of the given tile map.
    /// Thread-safe.
    let tryGetTileMapMetadata (tileMap : TileMap AssetTag) =
        match tryGetMetadata tileMap with
        | ValueSome (TileMapMetadata tileMapMetadata) -> ValueSome tileMapMetadata
        | ValueSome _ | ValueNone -> ValueNone

    /// Forcibly get the metadata of the given tile map (throwing on failure).
    /// Thread-safe.
    let getTileMapMetadata tileMap =
        ValueOption.get (tryGetTileMapMetadata tileMap)

    /// Thread-safe.
    let private tryGetModelMetadata model =
        match tryGetMetadata model with
        | ValueSome (StaticModelMetadata model) -> ValueSome model
        | ValueSome (AnimatedModelMetadata model) -> ValueSome model
        | ValueSome _ | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelAlbedoImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, albedoTextureSlotA) = material.GetMaterialTexture (Assimp.TextureType.BaseColor, 0)
                let mutable (_, albedoTextureSlotB) = material.GetMaterialTexture (Assimp.TextureType.Diffuse, 0)
                let albedoTextureSlotFilePath =
                    if isNull albedoTextureSlotA.FilePath then
                        if isNull albedoTextureSlotB.FilePath then ""
                        else albedoTextureSlotB.FilePath
                    else albedoTextureSlotA.FilePath
                let assetName = PathF.GetFileNameWithoutExtension albedoTextureSlotFilePath
                let image = asset model.PackageName assetName
                if getMetadataExists image then ValueSome image else ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelRoughnessImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, roughnessTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Roughness, 0)
                if isNull roughnessTextureSlot.FilePath then roughnessTextureSlot.FilePath <- "" // ensure not null
                let assetName = PathF.GetFileNameWithoutExtension roughnessTextureSlot.FilePath
                let image = asset model.PackageName assetName
                if not (getMetadataExists image) then
                    match tryGetModelAlbedoImage materialIndex model with
                    | ValueSome albedoImage ->
                        let albedoAssetName =   albedoImage.AssetName
                        let has_bc =            albedoAssetName.Contains "_bc"
                        let has_d =             albedoAssetName.Contains "_d"
                        let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                        let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                        let hasAlbedo =         albedoAssetName.Contains "Albedo"
                        let g_mAsset =          asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g_m")                   elif has_d then albedoAssetName.Replace ("_d", "_g_m")                  else "")
                        let g_m_aoAsset =       asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g_m_ao")                elif has_d then albedoAssetName.Replace ("_d", "_g_m_ao")               else "")
                        let gAsset =            asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g")                     elif has_d then albedoAssetName.Replace ("_d", "_g")                    else "")
                        let sAsset =            asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_s")                     elif has_d then albedoAssetName.Replace ("_d", "_s")                    else "")
                        let rmAsset =           asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "RM")         elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "RM")          elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "RM")           else "")
                        let rmaAsset =          asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "RMA")        elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "RMA")         elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "RMA")          else "")
                        let roughnessAsset =    asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Roughness")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Roughness")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Roughness")    else "")
                        if getMetadataExists gAsset then ValueSome gAsset
                        elif getMetadataExists sAsset then ValueSome sAsset
                        elif getMetadataExists g_mAsset then ValueSome g_mAsset
                        elif getMetadataExists g_m_aoAsset then ValueSome g_m_aoAsset
                        elif getMetadataExists roughnessAsset then ValueSome roughnessAsset
                        elif getMetadataExists rmAsset then ValueSome rmAsset
                        elif getMetadataExists rmaAsset then ValueSome rmaAsset
                        else ValueNone
                    | ValueNone -> ValueNone
                else ValueSome image
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelMetallicImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, metallicTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Metalness, 0)
                if isNull metallicTextureSlot.FilePath then metallicTextureSlot.FilePath <- "" // ensure not null
                let assetName = PathF.GetFileNameWithoutExtension metallicTextureSlot.FilePath
                let image = asset model.PackageName assetName
                if not (getMetadataExists image) then
                    match tryGetModelAlbedoImage materialIndex model with
                    | ValueSome albedoImage ->
                        let albedoAssetName =   albedoImage.AssetName
                        let has_bc =            albedoAssetName.Contains "_bc"
                        let has_d =             albedoAssetName.Contains "_d"
                        let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                        let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                        let hasAlbedo =         albedoAssetName.Contains "Albedo"
                        let mAsset =            asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_m")                     elif has_d then albedoAssetName.Replace ("_d", "_m")                    else "")
                        let g_mAsset =          asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g_m")                   elif has_d then albedoAssetName.Replace ("_d", "_g_m")                  else "")
                        let g_m_aoAsset =       asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g_m_ao")                elif has_d then albedoAssetName.Replace ("_d", "_g_m_ao")               else "")
                        let rmAsset =           asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "RM")         elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "RM")          elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "RM")           else "")
                        let rmaAsset =          asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "RMA")        elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "RMA")         elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "RMA")          else "")
                        let metallicAsset =     asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Metallic")   elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Metallic")    elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Metallic")     else "")
                        let metalnessAsset =    asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Metalness")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Metalness")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Metalness")    else "")
                        if getMetadataExists mAsset then ValueSome mAsset
                        elif getMetadataExists g_mAsset then ValueSome g_mAsset
                        elif getMetadataExists g_m_aoAsset then ValueSome g_m_aoAsset
                        elif getMetadataExists metallicAsset then ValueSome metallicAsset
                        elif getMetadataExists metalnessAsset then ValueSome metalnessAsset
                        elif getMetadataExists rmAsset then ValueSome rmAsset
                        elif getMetadataExists rmaAsset then ValueSome rmaAsset
                        else ValueNone
                    | ValueNone -> ValueNone
                else ValueSome image
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelAmbientOcclusionImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, ambientOcclusionTextureSlotA) = material.GetMaterialTexture (Assimp.TextureType.Ambient, 0)
                let mutable (_, ambientOcclusionTextureSlotB) = material.GetMaterialTexture (Assimp.TextureType.AmbientOcclusion, 0)
                let ambientOcclusionTextureSlotFilePath =
                    if isNull ambientOcclusionTextureSlotA.FilePath then
                        if isNull ambientOcclusionTextureSlotB.FilePath then ""
                        else ambientOcclusionTextureSlotB.FilePath
                    else ambientOcclusionTextureSlotA.FilePath
                let assetName = PathF.GetFileNameWithoutExtension ambientOcclusionTextureSlotFilePath
                let image = asset model.PackageName assetName
                if not (getMetadataExists image) then
                    match tryGetModelAlbedoImage materialIndex model with
                    | ValueSome albedoImage ->
                        let albedoAssetName =       albedoImage.AssetName
                        let has_bc =                albedoAssetName.Contains "_bc"
                        let has_d =                 albedoAssetName.Contains "_d"
                        let hasBaseColor =          albedoAssetName.Contains "BaseColor"
                        let hasDiffuse =            albedoAssetName.Contains "Diffuse"
                        let hasAlbedo =             albedoAssetName.Contains "Albedo"
                        let g_m_aoAsset =           asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_g_m_ao")                        elif has_d then albedoAssetName.Replace ("_d", "_g_m_ao")                       else "")
                        let aoAsset =               asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_ao")                            elif has_d then albedoAssetName.Replace ("_d", "_ao")                           else "")
                        let rmaAsset =              asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "RMA")                elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "RMA")                 elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "RMA")              else "")
                        let ambientOcclusionAsset = asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "AmbientOcclusion")   elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "AmbientOcclusion")    elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "AmbientOcclusion") else "")
                        let occlusionAsset =        asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Occlusion")          elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Occlusion")           elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Occlusion")        else "")
                        let aoAsset' =              asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "AO")                 elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "AO")                  elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "AO")               else "")
                        if getMetadataExists aoAsset then ValueSome aoAsset
                        elif getMetadataExists g_m_aoAsset then ValueSome g_m_aoAsset
                        elif getMetadataExists ambientOcclusionAsset then ValueSome ambientOcclusionAsset
                        elif getMetadataExists occlusionAsset then ValueSome occlusionAsset
                        elif getMetadataExists aoAsset' then ValueSome aoAsset'
                        elif getMetadataExists rmaAsset then ValueSome rmaAsset
                        else ValueNone
                    | ValueNone -> ValueNone
                else ValueSome image
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelEmissionImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, emissionTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Emissive, 0)
                if isNull emissionTextureSlot.FilePath then emissionTextureSlot.FilePath <- "" // ensure not null
                let assetName = PathF.GetFileNameWithoutExtension emissionTextureSlot.FilePath
                let image = asset model.PackageName assetName
                if not (getMetadataExists image) then
                    match tryGetModelAlbedoImage materialIndex model with
                    | ValueSome albedoImage ->
                        let albedoAssetName =   albedoImage.AssetName
                        let has_bc =            albedoAssetName.Contains "_bc"
                        let has_d =             albedoAssetName.Contains "_d"
                        let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                        let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                        let hasAlbedo =         albedoAssetName.Contains "Albedo"
                        let eAsset =            asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_e")                     elif has_d then albedoAssetName.Replace ("_d", "_e")                    else "")
                        let emissiveAsset =     asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Emissive")   elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Emissive")    elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Emissive") else "")
                        let emissionAsset =     asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Emission")   elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Emission")    elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Emission") else "")
                        if getMetadataExists eAsset then ValueSome eAsset
                        elif getMetadataExists emissiveAsset then ValueSome emissiveAsset
                        elif getMetadataExists emissionAsset then ValueSome emissionAsset
                        else ValueNone
                    | ValueNone -> ValueNone
                else ValueSome image
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelNormalImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                let mutable (_, normalTextureSlot) = material.GetMaterialTexture (Assimp.TextureType.Normals, 0)
                if isNull normalTextureSlot.FilePath then normalTextureSlot.FilePath <- "" // ensure not null
                let assetName = PathF.GetFileNameWithoutExtension normalTextureSlot.FilePath
                let image = asset model.PackageName assetName
                if not (getMetadataExists image) then
                    match tryGetModelAlbedoImage materialIndex model with
                    | ValueSome albedoImage ->
                        let albedoAssetName =   albedoImage.AssetName
                        let has_bc =            albedoAssetName.Contains "_bc"
                        let has_d =             albedoAssetName.Contains "_d"
                        let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                        let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                        let hasAlbedo =         albedoAssetName.Contains "Albedo"
                        let nAsset =            asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_n")                 elif has_d then albedoAssetName.Replace ("_d", "_n")                else "")
                        let normalAsset =       asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Normal") elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Normal")  elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Normal") else "")
                        if getMetadataExists nAsset then ValueSome nAsset
                        elif getMetadataExists normalAsset then ValueSome normalAsset
                        else ValueNone
                    | ValueNone -> ValueNone
                else ValueSome image
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelSubdermalImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =   albedoImage.AssetName
                    let has_bc =            albedoAssetName.Contains "_bc"
                    let has_d =             albedoAssetName.Contains "_d"
                    let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =         albedoAssetName.Contains "Albedo"
                    let subdermalAsset =    asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_subdermal")             elif has_d then albedoAssetName.Replace ("_d", "_subdermal")            else "")
                    let subdermalAsset' =   asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Subdermal")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Subdermal")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Subdermal") else "")
                    if getMetadataExists subdermalAsset then ValueSome subdermalAsset
                    elif getMetadataExists subdermalAsset' then ValueSome subdermalAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelFinenessImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =   albedoImage.AssetName
                    let has_bc =            albedoAssetName.Contains "_bc"
                    let has_d =             albedoAssetName.Contains "_d"
                    let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =         albedoAssetName.Contains "Albedo"
                    let finenessAsset =     asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_fineness")              elif has_d then albedoAssetName.Replace ("_d", "_fineness")             else "")
                    let finenessAsset' =    asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Fineness")   elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Fineness")    elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Fineness") else "")
                    if getMetadataExists finenessAsset then ValueSome finenessAsset
                    elif getMetadataExists finenessAsset' then ValueSome finenessAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelScatterImage materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =   albedoImage.AssetName
                    let has_bc =            albedoAssetName.Contains "_bc"
                    let has_d =             albedoAssetName.Contains "_d"
                    let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =         albedoAssetName.Contains "Albedo"
                    let scatterAsset =      asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_scatter")               elif has_d then albedoAssetName.Replace ("_d", "_scatter")              else "")
                    let scatterAsset' =     asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "Scatter")    elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "Scatter")     elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "Scatter") else "")
                    if getMetadataExists scatterAsset then ValueSome scatterAsset
                    elif getMetadataExists scatterAsset' then ValueSome scatterAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelSharedImage0 materialIndex model =

        // NOTE: currently just looks for clear coat, but could be used for other shared images in the future.
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =   albedoImage.AssetName
                    let has_bc =            albedoAssetName.Contains "_bc"
                    let has_d =             albedoAssetName.Contains "_d"
                    let hasBaseColor =      albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =        albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =         albedoAssetName.Contains "Albedo"
                    let clearCoatAsset =    asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_clear_coat")            elif has_d then albedoAssetName.Replace ("_d", "_clear_coat")           else "")
                    let clearCoatAsset' =   asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "ClearCoat")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "ClearCoat")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "ClearCoat") else "")
                    if getMetadataExists clearCoatAsset then ValueSome clearCoatAsset
                    elif getMetadataExists clearCoatAsset' then ValueSome clearCoatAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelSharedImage1 materialIndex model =

        // NOTE: currently just looks for clear coat roughness, but could be used for other shared images in the future.
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =           albedoImage.AssetName
                    let has_bc =                    albedoAssetName.Contains "_bc"
                    let has_d =                     albedoAssetName.Contains "_d"
                    let hasBaseColor =              albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =                albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =                 albedoAssetName.Contains "Albedo"
                    let clearCoatRoughnessAsset =   asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_clear_coat_roughness")          elif has_d then albedoAssetName.Replace ("_d", "_clear_coat_roughness")         else "")
                    let clearCoatRoughnessAsset' =  asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "ClearCoatRoughness") elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "ClearCoatRoughness")  elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "ClearCoatRoughness") else "")
                    if getMetadataExists clearCoatRoughnessAsset then ValueSome clearCoatRoughnessAsset
                    elif getMetadataExists clearCoatRoughnessAsset' then ValueSome clearCoatRoughnessAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelSharedImage2 materialIndex model =

        // NOTE: currently just looks for clear coat normal, but could be used for other shared images in the future.
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =           albedoImage.AssetName
                    let has_bc =                    albedoAssetName.Contains "_bc"
                    let has_d =                     albedoAssetName.Contains "_d"
                    let hasBaseColor =              albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =                albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =                 albedoAssetName.Contains "Albedo"
                    let clearCoatNormalAsset =      asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_clear_coat_normal")             elif has_d then albedoAssetName.Replace ("_d", "_clear_coat_normal")        else "")
                    let clearCoatNormalAsset' =     asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "ClearCoatNormal")    elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "ClearCoatNormal") elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "ClearCoatNormal") else "")
                    if getMetadataExists clearCoatNormalAsset then ValueSome clearCoatNormalAsset
                    elif getMetadataExists clearCoatNormalAsset' then ValueSome clearCoatNormalAsset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelUserDefinedImage0 materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =           albedoImage.AssetName
                    let has_bc =                    albedoAssetName.Contains "_bc"
                    let has_d =                     albedoAssetName.Contains "_d"
                    let hasBaseColor =              albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =                albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =                 albedoAssetName.Contains "Albedo"
                    let userDefinedImage0Asset =    asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_user_defined_image_0")          elif has_d then albedoAssetName.Replace ("_d", "_user_defined_image_0")         else "")
                    let userDefinedImage0Asset' =   asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "UserDefinedImage0")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "UserDefinedImage0")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "UserDefinedImage0") else "")
                    if getMetadataExists userDefinedImage0Asset then ValueSome userDefinedImage0Asset
                    elif getMetadataExists userDefinedImage0Asset' then ValueSome userDefinedImage0Asset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelUserDefinedImage1 materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =           albedoImage.AssetName
                    let has_bc =                    albedoAssetName.Contains "_bc"
                    let has_d =                     albedoAssetName.Contains "_d"
                    let hasBaseColor =              albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =                albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =                 albedoAssetName.Contains "Albedo"
                    let userDefinedImage1Asset =    asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_user_defined_image_1")          elif has_d then albedoAssetName.Replace ("_d", "_user_defined_image_1")         else "")
                    let userDefinedImage1Asset' =   asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "UserDefinedImage1")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "UserDefinedImage1")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "UserDefinedImage1") else "")
                    if getMetadataExists userDefinedImage1Asset then ValueSome userDefinedImage1Asset
                    elif getMetadataExists userDefinedImage1Asset' then ValueSome userDefinedImage1Asset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelUserDefinedImage2 materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                match tryGetModelAlbedoImage materialIndex model with
                | ValueSome albedoImage ->
                    let albedoAssetName =           albedoImage.AssetName
                    let has_bc =                    albedoAssetName.Contains "_bc"
                    let has_d =                     albedoAssetName.Contains "_d"
                    let hasBaseColor =              albedoAssetName.Contains "BaseColor"
                    let hasDiffuse =                albedoAssetName.Contains "Diffuse"
                    let hasAlbedo =                 albedoAssetName.Contains "Albedo"
                    let userDefinedImage2Asset =    asset albedoImage.PackageName (if has_bc then albedoAssetName.Replace ("_bc", "_user_defined_image_2")          elif has_d then albedoAssetName.Replace ("_d", "_user_defined_image_2")         else "")
                    let userDefinedImage2Asset' =   asset albedoImage.PackageName (if hasBaseColor then albedoAssetName.Replace ("BaseColor", "UserDefinedImage2")  elif hasDiffuse then albedoAssetName.Replace ("Diffuse", "UserDefinedImage2")   elif hasAlbedo  then albedoAssetName.Replace ("Albedo", "UserDefinedImage2") else "")
                    if getMetadataExists userDefinedImage2Asset then ValueSome userDefinedImage2Asset
                    elif getMetadataExists userDefinedImage2Asset' then ValueSome userDefinedImage2Asset'
                    else ValueNone
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelCullMode materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.CullModeOpt with
                | ValueSome cullMode -> ValueSome cullMode
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelClipped materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.ClippedOpt with
                | ValueSome clipped -> ValueSome clipped
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    let private tryGetModelDepthTest materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.DepthTestOpt with
                | ValueSome depthTest -> ValueSome depthTest
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    let private tryGetModelDepthWrite materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.DepthWriteOpt with
                | ValueSome depthWrite -> ValueSome depthWrite
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    let private tryGetModelBlend materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.BlendOpt with
                | ValueSome blendMode -> ValueSome blendMode
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelPipelineName materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.PipelineNameOpt with
                | ValueSome clipped -> ValueSome clipped
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Thread-safe.
    let private tryGetModelNavShape materialIndex model =
        match tryGetModelMetadata model with
        | ValueSome modelMetadata ->
            match modelMetadata.SceneOpt with
            | Some scene when materialIndex >= 0 && materialIndex < scene.Materials.Count ->
                let material = scene.Materials[materialIndex]
                match material.NavShapeOpt with
                | ValueSome shape -> ValueSome shape
                | ValueNone -> ValueNone
            | Some _ | None -> ValueNone
        | ValueNone -> ValueNone

    /// Attempt to get the metadata of the given static model.
    /// Thread-safe.
    let tryGetStaticModelMetadata (staticModel : StaticModel AssetTag) =
        match tryGetMetadata staticModel with
        | ValueSome (StaticModelMetadata model) -> ValueSome model
        | ValueNone -> ValueNone
        | _ -> ValueNone

    /// Forcibly get the metadata of the given static model (throwing on failure).
    /// Thread-safe.
    let getStaticModelMetadata staticModel =
        ValueOption.get (tryGetStaticModelMetadata staticModel)

    /// Attempt to get the albedo image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelAlbedoImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelAlbedoImage materialIndex staticModel

    /// Attempt to get the roughness image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelRoughnessImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelRoughnessImage materialIndex staticModel

    /// Attempt to get the metallic image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelMetallicImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelMetallicImage materialIndex staticModel

    /// Attempt to get the ambient occlusion image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelAmbientOcclusionImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelAmbientOcclusionImage materialIndex staticModel

    /// Attempt to get the emission image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelEmissionImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelEmissionImage materialIndex staticModel

    /// Attempt to get the normal image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelNormalImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelNormalImage materialIndex staticModel

    /// Attempt to get the subsurface image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelSubdermalImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelSubdermalImage materialIndex staticModel

    /// Attempt to get the fineness image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelFinenessImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelFinenessImage materialIndex staticModel

    /// Attempt to get the shared image 0 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelSharedImage0 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelSharedImage0 materialIndex staticModel

    /// Attempt to get the shared image 1 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelSharedImage1 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelSharedImage1 materialIndex staticModel

    /// Attempt to get the shared image 2 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelSharedImage2 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelSharedImage2 materialIndex staticModel

    /// Attempt to get the user-defined image 0 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelUserDefinedImage0 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelUserDefinedImage0 materialIndex staticModel

    /// Attempt to get the user-defined image 1 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelUserDefinedImage1 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelUserDefinedImage1 materialIndex staticModel

    /// Attempt to get the user-defined image 2 asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelUserDefinedImage2 materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelUserDefinedImage2 materialIndex staticModel

    /// Attempt to get the scatter image asset for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelScatterImage materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelScatterImage materialIndex staticModel

    /// Attempt to get the cull mode for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelCullMode materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelCullMode materialIndex staticModel

    /// Attempt to get the clipped property for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelClipped materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelClipped materialIndex staticModel

    /// Attempt to get the depth test for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelDepthTest materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelDepthTest materialIndex staticModel

    /// Attempt to get the depth write for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelDepthWrite materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelDepthWrite materialIndex staticModel

    /// Attempt to get the blend property for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelBlend materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelBlend materialIndex staticModel

    /// Attempt to get the pipeline name for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelPipelineName materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelPipelineName materialIndex staticModel

    /// Attempt to get the 3d navigation shape for the given material index and static model.
    /// Thread-safe.
    let tryGetStaticModelNavShape materialIndex (staticModel : StaticModel AssetTag) =
        tryGetModelNavShape materialIndex staticModel

    /// Attempt to get the metadata of the given animated model.
    /// Thread-safe.
    let tryGetAnimatedModelMetadata (animatedModel : AnimatedModel AssetTag) =
        match tryGetMetadata animatedModel with
        | ValueSome (AnimatedModelMetadata model) -> ValueSome model
        | ValueSome _ | ValueNone -> ValueNone

    /// Forcibly get the metadata of the given animated model (throwing on failure).
    /// Thread-safe.
    let getAnimatedModelMetadata animatedModel =
        ValueOption.get (tryGetAnimatedModelMetadata animatedModel)

    /// Attempt to get the albedo image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelAlbedoImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelAlbedoImage materialIndex animatedModel

    /// Attempt to get the roughness image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelRoughnessImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelRoughnessImage materialIndex animatedModel

    /// Attempt to get the metallic image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelMetallicImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelMetallicImage materialIndex animatedModel

    /// Attempt to get the ambient occlusion image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelAmbientOcclusionImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelAmbientOcclusionImage materialIndex animatedModel

    /// Attempt to get the emission image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelEmissionImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelEmissionImage materialIndex animatedModel

    /// Attempt to get the normal image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelNormalImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelNormalImage materialIndex animatedModel

    /// Attempt to get the subdermal image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelSubdermalImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelSubdermalImage materialIndex animatedModel

    /// Attempt to get the fineness image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelFinenessImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelFinenessImage materialIndex animatedModel

    /// Attempt to get the scatter image asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelScatterImage materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelScatterImage materialIndex animatedModel

    /// Attempt to get the shared image 0 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelSharedImage0 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelSharedImage0 materialIndex animatedModel

    /// Attempt to get the shared image 1 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelSharedImage1 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelSharedImage1 materialIndex animatedModel

    /// Attempt to get the shared image 2 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelSharedImage2 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelSharedImage2 materialIndex animatedModel

    /// Attempt to get the user-defined image 0 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelUserDefinedImage0 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelUserDefinedImage0 materialIndex animatedModel

    /// Attempt to get the user-defined image 1 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelUserDefinedImage1 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelUserDefinedImage1 materialIndex animatedModel

    /// Attempt to get the user-defined image 2 asset for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelUserDefinedImage2 materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelUserDefinedImage2 materialIndex animatedModel

    /// Attempt to get the cull mode for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelCullMode materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelCullMode materialIndex animatedModel

    /// Attempt to get the depth test for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelDepthTest materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelDepthTest materialIndex animatedModel

    /// Attempt to get the depth write for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelDepthWrite materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelDepthWrite materialIndex animatedModel

    /// Attempt to get the blend property for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelBlend materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelBlend materialIndex animatedModel

    /// Attempt to get the pipeline name for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelPipelineName materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelPipelineName materialIndex animatedModel

    /// Attempt to get the 3d navigation shape property for the given material index and animated model.
    /// Thread-safe.
    let tryGetAnimatedModelNavShape materialIndex (animatedModel : AnimatedModel AssetTag) =
        tryGetModelNavShape materialIndex animatedModel

    /// Initialize metadata to use given asset graph.
    let init assetGraph =
        if not Initialized then
            AssetGraphOpt <- Some assetGraph
            Initialized <- true
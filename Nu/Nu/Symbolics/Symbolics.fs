// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.IO
open Prime

/// Symbol loading metadata.
/// OPTIMIZATION: made this a struct because, well, it's two booleans. If we add non-trivial fields to this, it will be
/// okay to make it a reference type.
type [<Struct>] SymbolLoadMetadata =
    { ImplicitDelimiters : bool
      StripCsvHeader : bool }

/// Symbolics abstract data type module.
[<RequireQualifiedAccess>]
module Symbolics =

    /// Provides references to symbols that are loaded from files.
    type [<ReferenceEquality>] Symbolics =
        private
            { SymbolPackages : Packages<SymbolLoadMetadata * Symbol, unit> }

    let private tryLoadSymbol3 metadata packageName (asset : Asset) =
        try let text = File.ReadAllText asset.FilePath
            match PathF.GetExtensionLower asset.FilePath with
            | CsvExtension _ ->
                try let symbol = Symbol.ofStringCsv metadata.StripCsvHeader text (Some asset.FilePath)
                    Some (metadata, symbol)
                with exn ->
                    Log.info ("Failed to convert text in file '" + asset.FilePath + "' for package '" + packageName + "' to symbol due to: " + scstring exn)
                    None
            | _ ->
                let text =
                    if metadata.ImplicitDelimiters
                    then Symbol.OpenSymbolsStr + text + Symbol.CloseSymbolsStr
                    else text
                try let symbol = Symbol.ofString text (Some asset.FilePath)
                    Some (metadata, symbol)
                with exn ->
                    Log.info ("Failed to convert text in file '" + asset.FilePath + "' for package '" + packageName + "' to symbol due to: " + scstring exn)
                    None
        with exn ->
            Log.info ("Failed to load symbol file '" + asset.FilePath + "' for package '" + packageName + "' due to: " + scstring exn)
            None

    /// Attempt to load a symbol package with the given name.
    let tryLoadSymbolPackage packageName metadata symbolics =
        let assetGraph = AssetGraph.makeFromFileOpt Assets.Global.AssetGraphFilePath
        match AssetGraph.tryCollectAssetsFromPackage (Some Constants.Associations.Symbol) packageName assetGraph with
        | Right assets ->
            let symbolPackage =
                match Dictionary.tryFind packageName symbolics.SymbolPackages with
                | Some symbolPackage -> symbolPackage
                | None ->
                    let symbolPackage = { Assets = dictPlus StringComparer.Ordinal []; PackageState = () }
                    symbolics.SymbolPackages[packageName] <- symbolPackage
                    symbolPackage
            for asset in assets do
                match tryLoadSymbol3 metadata packageName asset with
                | Some symbol ->
                    let lastWriteTime =
                        try DateTimeOffset (File.GetLastWriteTime asset.FilePath)
                        with exn -> Log.info ("Asset file write time read error due to: " + scstring exn); DateTimeOffset.MinValue.DateTime
                    symbolPackage.Assets[asset.AssetTag.AssetName] <- (lastWriteTime, asset, symbol)
                | None -> ()
        | Left error ->
            Log.infoOnce ("Symbol package load failed due to unloadable assets '" + error + "' for package '" + packageName + "'.")

    /// Attempt to load a symbol with the given asset tag.
    let tryLoadSymbol (assetTag : Symbol AssetTag) metadata symbolics =
        match Dictionary.tryFind assetTag.PackageName symbolics.SymbolPackages with
        | Some package -> package.Assets |> Dictionary.tryFind assetTag.AssetName |> Option.map __c
        | None ->
            Log.infoOnce ("Loading Symbol package '" + assetTag.PackageName + "' for asset '" + assetTag.AssetName + "' on the fly.")
            tryLoadSymbolPackage assetTag.PackageName metadata symbolics
            match Dictionary.tryFind assetTag.PackageName symbolics.SymbolPackages with
            | Some package -> package.Assets |> Dictionary.tryFind assetTag.AssetName |> Option.map __c
            | None -> None

    /// Unload a symbol package with the given name.
    let unloadSymbolPackage packageName symbolics =
        symbolics.SymbolPackages.Remove packageName |> ignore<bool>

    /// Try to find a symbol with the given asset tag.
    let tryGetSymbol assetTag metadata symbolics =
        tryLoadSymbol assetTag metadata symbolics |> Option.map snd

    /// Try to find the symbols with the given asset tags.
    let tryGetSymbols assetTags metadata symbolics =
        List.foldBack (fun assetTag symbols ->
            match tryGetSymbol assetTag metadata symbolics with
            | Some symbol -> symbol :: symbols
            | None -> symbols)
            assetTags []

    /// Reload all the symbols in symbolics.
    /// NOTE: the symbols of a package are all loaded with the same metadata, so any one of them provides it.
    let reloadSymbols symbolics =
        let packageNames = Array.ofSeq symbolics.SymbolPackages.Keys // eager copy to allow modification during enumeration
        for packageName in packageNames do
            match Seq.tryHead symbolics.SymbolPackages[packageName].Assets.Values with
            | Some (_, _, (metadata, _)) -> tryLoadSymbolPackage packageName metadata symbolics
            | None -> ()

    /// Empty symbolics.
    let makeEmpty () =
        { SymbolPackages = dictPlus StringComparer.Ordinal [] }

/// Provides references to symbols that are loaded from files.
type Symbolics = Symbolics.Symbolics
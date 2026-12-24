// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Effects
open System
open System.Numerics
open Prime
open Nu
open Nu.Effects

/// Effect system abstract data type module.
[<RequireQualifiedAccess>]
module EffectSystem =

    /// Evaluates effect descriptors.
    type [<ReferenceEquality>] EffectSystem =
        private
            { EffectTime : GameTime
              EffectTimeOriginal : GameTime
              EffectProgressOffset : double
              EffectAbsolute : bool
              EffectCastShadow : bool
              EffectPresence : Presence
              EffectClipOpt : Box2 option
              EffectShadowOffset : single
              EffectRenderType : RenderType
              EffectDataTokens : DataToken SList
              EffectEnv : Definitions }

    let private UserDefinedResource0 = Resource (Assets.Default.PackageName, Assets.Default.UserDefinedImage0Name)
    let private UserDefinedResource1 = Resource (Assets.Default.PackageName, Assets.Default.UserDefinedImage1Name)
    let private UserDefinedResource2 = Resource (Assets.Default.PackageName, Assets.Default.UserDefinedImage2Name)

    let rec private addDataToken dataToken effectSystem =
        effectSystem.EffectDataTokens.Add dataToken
        effectSystem

    let rec private selectKeyFramesOnce<'kf when 'kf :> KeyFrame> localTime index (keyFrames : 'kf array) =

        // OPTIMIZATION: walk the key frames by index rather than by slicing so that selection doesn't allocate
        let head = keyFrames[index]
        if index + 1 >= keyFrames.Length then struct (localTime, head, head)
        else
            let next = keyFrames[index + 1]
            if localTime > head.KeyFrameLength then
                if index + 2 >= keyFrames.Length
                then struct (head.KeyFrameLength, next, next)
                else selectKeyFramesOnce (localTime - head.KeyFrameLength) (inc index) keyFrames
            else struct (localTime, head, next)

    let private selectKeyFrames2<'kf when 'kf :> KeyFrame> localTime playback (keyFrames : 'kf array) =
        if Array.isEmpty keyFrames then failwithumf ()
        match playback with
        | Once -> selectKeyFramesOnce localTime 0 keyFrames
        | Loop ->
            let mutable totalTime = GameTime.zero
            for keyFrame in keyFrames do totalTime <- totalTime + keyFrame.KeyFrameLength
            if totalTime <> GameTime.zero
            then selectKeyFramesOnce (localTime % totalTime) 0 keyFrames
            else struct (GameTime.zero, keyFrames[0], keyFrames[0])
        | Bounce ->
            let mutable totalTime = GameTime.zero
            for keyFrame in keyFrames do totalTime <- totalTime + keyFrame.KeyFrameLength
            if totalTime <> GameTime.zero then
                let moduloTime = localTime % totalTime
                let bouncing = int64 (localTime / totalTime) % 2L = 1L
                let bounceTime = if bouncing then totalTime - moduloTime else moduloTime
                selectKeyFramesOnce bounceTime 0 keyFrames
            else struct (GameTime.zero, keyFrames[0], keyFrames[0])

    let inline private selectKeyFrames<'kf when 'kf :> KeyFrame> localTime playback (keyFrames : 'kf array) =
        let struct (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames2 localTime playback keyFrames
        (keyFrameTime, keyFrame, keyFrame2)

    let inline private tween (scale : (^a * double) -> ^a) (value : ^a) (value2 : ^a) progress algorithm =
        match algorithm with
        | Constant ->
            value
        | Linear ->
            value + scale (value2 - value, progress)
        | Random ->
            let randomValue = Gen.randomkd progress 0UL
            value + scale (value2 - value, randomValue)
        | Chaos ->
            let chaosValue = Gen.random
            value + scale (value2 - value, chaosValue)
        | Ease ->
            let progressEase = Math.Pow (Math.Sin (Math.PI * double progress * 0.5), 2.0)
            value + scale (value2 - value, progressEase)
        | EaseIn ->
            let progressScaled = progress * Math.PI * 0.5
            let progressEaseIn = 1.0 + Math.Sin (progressScaled + Math.PI * 1.5)
            value + scale (value2 - value, progressEaseIn)
        | EaseOut ->
            let progressScaled = progress * Math.PI * 0.5
            let progressEaseOut = Math.Sin progressScaled
            value + scale (value2 - value, progressEaseOut)
        | Sin ->
            let progressScaled = progress * Math.PI * 2.0
            let progressSin = Math.Sin progressScaled
            value + scale (value2 - value, progressSin)
        | SinScaled scalar ->
            let progressScaled = progress * Math.PI * 2.0 * scalar
            let progressSin = Math.Sin progressScaled
            value + scale (value2 - value, progressSin)
        | Cos ->
            let progressScaled = progress * Math.PI * 2.0
            let progressCos = Math.Cos progressScaled
            value + scale (value2 - value, progressCos)
        | CosScaled scalar ->
            let progressScaled = progress * Math.PI * 2.0 * scalar
            let progressCos = Math.Cos progressScaled
            value + scale (value2 - value, progressCos)

    let private applyLogic value value2 applicator =
        match applicator with
        | Or -> value || value2
        | Nor -> not value && not value2
        | Xor -> value <> value2
        | And -> value && value2
        | Nand -> not (value && value2)
        | Equal -> value2

    let inline private applyTween mul div pow mod_ (value : ^a) (value2 : ^a) applicator =
        match applicator with
        | Sum -> value + value2
        | Delta -> value - value2
        | Scalar -> mul (value, value2)
        | Ratio -> div (value, value2)
        | Modulo -> mod_ (value, value2)
        | Pow -> pow (value, value2)
        | Set -> value2

    let private evalInset (celSize : Vector2i) celCount celRun delay playback effectSystem =
        // TODO: stop assuming that animation sheets are fully and evenly populated when flipping!
        let celUnmodulated = int64 (effectSystem.EffectTime / delay)
        let cel = celUnmodulated % celCount
        let celI = cel % celRun
        let celJ = cel / celRun
        let bouncing =
            match playback with
            | Bounce -> celUnmodulated % (celCount * 2L) >= celCount
            | Once | Loop -> false
        let (celI, celJ) =
            if bouncing
            then (celRun - celI, (celRun % celCount) - celJ)
            else (celI, celJ)
        let celX = celI * int64 celSize.X
        let celY = celJ * int64 celSize.Y
        let celPosition = Vector2 (single celX, single celY)
        let celSize = Vector2 (single celSize.X, single celSize.Y)
        Box2 (celPosition, celSize)

    let private evalArgument (argument : Argument) : Definition =
        match argument with
        | SymbolicCompressionA resource ->
            { DefinitionParams = [||]; DefinitionBody = SymbolicCompressionA resource }
        | SymbolicCompressionB (SymbolicCompressionA aspect) ->
            { DefinitionParams = [||]; DefinitionBody = SymbolicCompressionB (SymbolicCompressionA aspect) }
        | SymbolicCompressionB (SymbolicCompressionB content) ->
            { DefinitionParams = [||]; DefinitionBody = SymbolicCompressionB (SymbolicCompressionB content) }

    let rec private evalResource resource effectSystem : AssetTag =
        match resource with
        | Resource (packageName, assetName) -> AssetTag.make<obj> packageName assetName
        | Resource.Expand (definitionName, _) ->
            match Map.tryFind definitionName effectSystem.EffectEnv with
            | Some definition ->
                match definition.DefinitionBody with
                | SymbolicCompressionA resource -> evalResource resource effectSystem
                | _ ->
                    Log.info ("Expected Resource for definition '" + definitionName + ".")
                    asset Assets.Default.PackageName Assets.Default.ImageName
            | None ->
                Log.info ("Could not find definition with name '" + definitionName + "'.")
                asset Assets.Default.PackageName Assets.Default.ImageName

    let rec private iterateDataTokens incrementAspects content slice history effectSystem =
        let effectSystem = { effectSystem with EffectProgressOffset = 0.0 }
        let slice = evalAspects incrementAspects slice effectSystem
        (slice, evalContent content slice history effectSystem)

    and private cycleDataTokens incrementAspects content slice history effectSystem =
        let slice = evalAspects incrementAspects slice effectSystem
        evalContent content slice history effectSystem

    and private evalProgress keyFrameTime keyFrameLength effectSystem =
        let progress = if GameTime.isZero keyFrameLength then 1.0 else double keyFrameTime / double keyFrameLength
        let progress = progress + effectSystem.EffectProgressOffset
        if progress > 1.0 then progress - 1.0 else progress

    and private evalAspect aspect slice effectSystem =
        match aspect with
        | Position position -> slice.Position <- slice.Position + position; slice
        | PositionLocal positionLocal ->
            let oriented = positionLocal.Transform slice.Angles.YawPitchRoll
            let translated = slice.Position + oriented
            slice.Position <- translated
            slice
        | PositionAbsolute position -> slice.Position <- position; slice
        | Scale scale -> slice.Scale <- scale; slice
        | Offset offset -> slice.Offset <- offset; slice
        | Angles angles -> slice.Angles <- angles; slice
        | Degrees degrees -> slice.Angles <- Math.DegreesToRadians3d degrees; slice
        | Size size -> slice.Size <- size; slice
        | Elevation elevation -> slice.Elevation <- elevation; slice
        | Inset inset -> slice.Inset <- inset; slice
        | Color color -> slice.Color <- color; slice
        | Blend blend -> slice.Blend <- blend; slice
        | Emission emission -> slice.Emission <- emission; slice
        | IgnoreLightMaps ignoreLightMaps -> slice.IgnoreLightMaps <- ignoreLightMaps; slice
        | Anisotropy anisotropy -> slice.Anisotropy <- anisotropy; slice
        | Flip flip -> slice.Flip <- flip; slice
        | Brightness brightness -> slice.Brightness <- brightness; slice
        | Specularity specularity -> slice.Specularity <- specularity; slice
        | LightCutoff lightCutoff -> slice.LightCutoff <- lightCutoff; slice
        | Volume volume -> slice.Volume <- volume; slice
        | Enabled enabled -> slice.Enabled <- enabled; slice
        | UserDefinedSetting (index, setting) ->
            match index with
            | 0 -> slice.UserDefinedSettings.UserDefinedSetting0 <- setting; slice
            | 1 -> slice.UserDefinedSettings.UserDefinedSetting1 <- setting; slice
            | 2 -> slice.UserDefinedSettings.UserDefinedSetting2 <- setting; slice
            | 3 -> slice.UserDefinedSettings.UserDefinedSetting3 <- setting; slice
            | 4 -> slice.UserDefinedSettings.UserDefinedSetting4 <- setting; slice
            | 5 -> slice.UserDefinedSettings.UserDefinedSetting5 <- setting; slice
            | 6 -> slice.UserDefinedSettings.UserDefinedSetting6 <- setting; slice
            | 7 -> slice.UserDefinedSettings.UserDefinedSetting7 <- setting; slice
            | _ -> slice
        | Positions (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Position tweened applicator
                slice.Position <- applied
            slice
        | PositionLocals (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let oriented = tweened.Transform slice.Angles.YawPitchRoll
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Position oriented applicator
                slice.Position <- applied
            slice
        | Scales (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Scale tweened applicator
                slice.Scale <- applied
            slice
        | Offsets (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Offset tweened applicator
                slice.Offset <- applied
            slice
        | Sizes (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Size tweened applicator
                slice.Size <- applied
            slice
        | Angleses (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo slice.Angles tweened applicator
                slice.Angles <- applied
            slice
        | Degreeses (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Vector3.Multiply Vector3.Divide Vector3.Pow Vector3.Modulo (Math.RadiansToDegrees3d slice.Angles) tweened applicator
                slice.Angles <- Math.DegreesToRadians3d applied
            slice
        | Elevations (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.Elevation tweened applicator
                slice.Elevation <- applied
            slice
        | Insets (_, _, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let applied = if progress < 0.5 then keyFrame.TweenValue else keyFrame2.TweenValue
                slice.Inset <- applied
            slice
        | Colors (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) (keyFrame.TweenValue.V4) (keyFrame2.TweenValue.V4) progress algorithm
                let applied = applyTween Color.Multiply Color.Divide Color.Pow Color.Modulo slice.Color (System.Numerics.Color tweened) applicator
                slice.Color <- applied
            slice
        | Emissions (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween Color.Multiply Color.Divide Color.Pow Color.Modulo slice.Emission tweened applicator
                slice.Emission <- applied
            slice
        | IgnoreLightMapses (applicator, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (_, keyFrame, _) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let applied = applyLogic slice.IgnoreLightMaps keyFrame.LogicValue applicator
                slice.IgnoreLightMaps <- applied
            slice
        | Anisotropies (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.Anisotropy tweened applicator
                slice.Anisotropy <- applied
            slice
        | Brightnesses (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.Brightness tweened applicator
                slice.Brightness <- applied
            slice
        | Specularities (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.Specularity tweened applicator
                slice.Specularity <- applied
            slice
        | LightCutoffs (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.LightCutoff tweened applicator
                slice.LightCutoff <- applied
            slice
        | Volumes (applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.Volume tweened applicator
                slice.Volume <- applied
            slice
        | Enableds (applicator, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (_, keyFrame, _) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let applied = applyLogic slice.Enabled keyFrame.LogicValue applicator
                slice.Enabled <- applied
            slice
        | UserDefinedSettings (index, applicator, algorithm, playback, keyFrames) ->
            if Array.notEmpty keyFrames then
                let (keyFrameTime, keyFrame, keyFrame2) = selectKeyFrames effectSystem.EffectTime playback keyFrames
                let progress = evalProgress keyFrameTime keyFrame.TweenLength effectSystem
                let tweened = tween (fun (x, y) -> x * single y) keyFrame.TweenValue keyFrame2.TweenValue progress algorithm
                let applied = applyTween (fun (x, y) -> x * y) (fun (x, y) -> x / y) (fun (x, y) -> single (Math.Pow (double x, double y))) (fun (x, y) -> x % y) slice.UserDefinedSettings.UserDefinedSetting0 tweened applicator
                match index with
                | 0 -> slice.UserDefinedSettings.UserDefinedSetting0 <- applied
                | 1 -> slice.UserDefinedSettings.UserDefinedSetting1 <- applied
                | 2 -> slice.UserDefinedSettings.UserDefinedSetting2 <- applied
                | 3 -> slice.UserDefinedSettings.UserDefinedSetting3 <- applied
                | 4 -> slice.UserDefinedSettings.UserDefinedSetting4 <- applied
                | 5 -> slice.UserDefinedSettings.UserDefinedSetting5 <- applied
                | 6 -> slice.UserDefinedSettings.UserDefinedSetting6 <- applied
                | 7 -> slice.UserDefinedSettings.UserDefinedSetting7 <- applied
                | _ -> ()
            slice
        | Aspect.Expand (definitionName, _) ->
            match Map.tryFind definitionName effectSystem.EffectEnv with
            | Some definition ->
                match definition.DefinitionBody with
                | SymbolicCompressionB (SymbolicCompressionA aspect) -> evalAspect aspect slice effectSystem
                | _ -> Log.info ("Expected Aspect for definition '" + definitionName + "'."); slice
            | None -> Log.info ("Could not find definition with name '" + definitionName + "'."); slice
        | Aspects aspects ->
            evalAspects aspects slice effectSystem

    and private evalAspects aspects (slice : Slice) effectSystem =
        Array.fold (fun slice aspect -> evalAspect aspect slice effectSystem) slice aspects

    and private evalExpand definitionName arguments slice history effectSystem =
        match Map.tryFind definitionName effectSystem.EffectEnv with
        | Some definition ->
            match definition.DefinitionBody with
            |  SymbolicCompressionB (SymbolicCompressionB content) ->
                let localDefinitions = Array.map evalArgument arguments
                match (try Array.zip definition.DefinitionParams localDefinitions |> Some with _ -> None) with
                | Some localDefinitionEntries ->
                    let effectSystem = { effectSystem with EffectEnv = Map.addMany localDefinitionEntries effectSystem.EffectEnv }
                    evalContent content slice history effectSystem
                | None -> Log.info "Wrong number of arguments provided to ExpandContent."; effectSystem
            | _ -> Log.info ("Expected Content for definition '" + definitionName + "'."); effectSystem
        | None -> Log.info ("Could not find definition with name '" + definitionName + "'."); effectSystem

    and private evalUserDefinedStaticSprite resource userDefinedResource0 userDefinedResource1 userDefinedResource2 pipelineName aspects content (slice : Slice) history effectSystem =

        // pull images from resources
        let image = evalResource resource effectSystem
        let userDefinedImage0 = evalResource userDefinedResource0 effectSystem
        let userDefinedImage1 = evalResource userDefinedResource1 effectSystem
        let userDefinedImage2 = evalResource userDefinedResource2 effectSystem

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build sprite tokens
        let effectSystem =
            if slice.Enabled then
                let mutable transform = Transform.makeIntuitive effectSystem.EffectAbsolute slice.Position slice.Scale slice.Offset slice.Size slice.Angles slice.Elevation slice.PerimeterCentered
                let userDefinedImages =
                    { UserDefinedImage0 = AssetTag.specialize<Image> userDefinedImage0
                      UserDefinedImage1 = AssetTag.specialize<Image> userDefinedImage1
                      UserDefinedImage2 = AssetTag.specialize<Image> userDefinedImage2 }
                let sprite =
                    { SpriteValue.Transform = transform
                      InsetOpt = if slice.Inset.Equals box2Zero then ValueNone else ValueSome slice.Inset
                      ClipOpt = Option.toValueOption effectSystem.EffectClipOpt
                      Image = AssetTag.specialize<Image> image
                      UserDefinedImages = userDefinedImages
                      PipelineName = if String.isEmpty pipelineName then Constants.Render.PipelineNameDefault else pipelineName
                      Color = slice.Color
                      Blend = slice.Blend
                      Emission = slice.Emission
                      Flip = slice.Flip
                      UserDefinedSettings = slice.UserDefinedSettings }
                let spriteToken = SpriteToken (transform.Elevation, transform.Horizon, image, sprite)
                addDataToken spriteToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalStaticSprite resource pipelineName aspects content slice history effectSystem =
        evalUserDefinedStaticSprite resource UserDefinedResource0 UserDefinedResource1 UserDefinedResource2 pipelineName aspects content slice history effectSystem
         
    and private evalUserDefinedAnimatedSprite resource userDefinedResource0 userDefinedResource1 userDefinedResource2 pipelineName (celSize : Vector2i) celCount celRun delay playback aspects content slice history effectSystem =
    
        // pull images from resources
        let image = evalResource resource effectSystem
        let userDefinedImage0 = evalResource userDefinedResource0 effectSystem
        let userDefinedImage1 = evalResource userDefinedResource1 effectSystem
        let userDefinedImage2 = evalResource userDefinedResource2 effectSystem

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // ensure valid data
        if GameTime.notZero delay && celRun <> 0 then

            // compute cel
            let cel = int64 (effectSystem.EffectTime / delay)

            // eval inset
            let inset = evalInset celSize celCount celRun delay playback effectSystem

            // build animated sprite tokens
            let effectSystem =
                if  slice.Enabled &&
                    not (playback = Once && cel >= celCount) then
                    let mutable transform = Transform.makeIntuitive effectSystem.EffectAbsolute slice.Position slice.Scale slice.Offset slice.Size slice.Angles slice.Elevation slice.PerimeterCentered
                    let userDefinedImages =
                        { UserDefinedImage0 = AssetTag.specialize<Image> userDefinedImage0
                          UserDefinedImage1 = AssetTag.specialize<Image> userDefinedImage1
                          UserDefinedImage2 = AssetTag.specialize<Image> userDefinedImage2 }
                    let sprite =
                        { SpriteValue.Transform = transform
                          InsetOpt = ValueSome inset
                          ClipOpt = Option.toValueOption effectSystem.EffectClipOpt
                          Image = AssetTag.specialize<Image> image
                          UserDefinedImages = userDefinedImages
                          PipelineName = if String.isEmpty pipelineName then Constants.Render.PipelineNameDefault else pipelineName
                          Color = slice.Color
                          Blend = slice.Blend
                          Emission = slice.Emission
                          Flip = slice.Flip
                          UserDefinedSettings = slice.UserDefinedSettings }
                    let spriteToken = SpriteToken (transform.Elevation, transform.Horizon, image, sprite)
                    addDataToken spriteToken effectSystem
                else effectSystem

            // build implicitly mounted content
            evalContent content slice history effectSystem

        // abandon evaluation
        else effectSystem

    and private evalAnimatedSprite resource pipelineName (celSize : Vector2i) celCount celRun delay playback aspects content slice history effectSystem =
        evalUserDefinedAnimatedSprite resource UserDefinedResource0 UserDefinedResource1 UserDefinedResource2 pipelineName celSize celCount celRun delay playback aspects content slice history effectSystem

    and private evalTextSprite resource text pipelineName fontSizing fontStyling aspects content slice history effectSystem =

        // pull font from resource
        let font = evalResource resource effectSystem

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build text tokens
        let effectSystem =
            if slice.Enabled then
                let mutable transform = Transform.makeIntuitive effectSystem.EffectAbsolute slice.Position slice.Scale slice.Offset slice.Size slice.Angles slice.Elevation slice.PerimeterCentered
                let text =
                    { TextValue.Transform = transform
                      ClipOpt = Option.toValueOption effectSystem.EffectClipOpt
                      PipelineName = pipelineName
                      Text = text
                      Font = AssetTag.specialize<Font> font
                      FontSizing = fontSizing
                      FontStyling = fontStyling
                      Color = slice.Color
                      Justification = Justified (JustifyCenter, JustifyMiddle)
                      LineSpacing = 1.0f
                      CaretOpt = None
                      UserDefinedSettings = slice.UserDefinedSettings }
                let textToken = TextToken (transform.Elevation, transform.Horizon, font, text)
                addDataToken textToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalLight3d lightType aspects content (slice : Slice) history effectSystem =

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build light tokens
        let effectSystem =
            if slice.Enabled then
                let rotation = slice.Angles.YawPitchRoll
                let direction = rotation.Down
                let lightToken =
                    Light3dToken
                        { LightId = 0UL
                          Origin = slice.Position
                          Rotation = rotation
                          Direction = direction
                          Presence = effectSystem.EffectPresence
                          Color = slice.Color
                          Brightness = slice.Brightness
                          AttenuationLinear = 1.0f / (slice.Brightness * slice.LightCutoff)
                          AttenuationQuadratic = 1.0f / (slice.Brightness * slice.LightCutoff * slice.LightCutoff)
                          Specularity = slice.Specularity
                          LightCutoff = slice.LightCutoff
                          LightType = lightType
                          DesireShadows = false }
                addDataToken lightToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalBillboard material properties aspects content (slice : Slice) history effectSystem =

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build billboard tokens
        let effectSystem =
            if slice.Enabled then
                let affineMatrix = Matrix4x4.CreateAffine (slice.Position, slice.Angles.YawPitchRoll, slice.Scale)
                let insetOpt = if slice.Inset.Equals box2Zero then None else Some slice.Inset
                let properties =
                    { properties with
                        AlbedoOpt = ValueSome (match properties.AlbedoOpt with ValueSome albedo -> albedo * slice.Color | ValueNone -> slice.Color)
                        EmissionOpt = ValueSome (match properties.EmissionOpt with ValueSome emission -> emission * slice.Emission.R | ValueNone -> slice.Emission.R)
                        IgnoreLightMapsOpt = ValueSome (match properties.IgnoreLightMapsOpt with ValueSome ignoreLightMaps -> ignoreLightMaps && slice.IgnoreLightMaps | ValueNone -> slice.IgnoreLightMaps)
                        AnisotropyOpt = ValueSome (match properties.AnisotropyOpt with ValueSome anisotropy -> anisotropy * slice.Anisotropy | ValueNone -> slice.Anisotropy)
                        SpecularScalarOpt = ValueSome (match properties.SpecularScalarOpt with ValueSome specularScalar -> specularScalar * slice.Specularity | ValueNone -> slice.Anisotropy)
                        UserDefinedSetting0Opt = ValueSome (match properties.UserDefinedSetting0Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting0 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting0)
                        UserDefinedSetting1Opt = ValueSome (match properties.UserDefinedSetting1Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting1 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting1)
                        UserDefinedSetting2Opt = ValueSome (match properties.UserDefinedSetting2Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting2 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting2)
                        UserDefinedSetting3Opt = ValueSome (match properties.UserDefinedSetting3Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting3 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting3)
                        UserDefinedSetting4Opt = ValueSome (match properties.UserDefinedSetting4Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting4 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting4)
                        UserDefinedSetting5Opt = ValueSome (match properties.UserDefinedSetting5Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting5 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting5)
                        UserDefinedSetting6Opt = ValueSome (match properties.UserDefinedSetting6Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting6 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting6)
                        UserDefinedSetting7Opt = ValueSome (match properties.UserDefinedSetting7Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting7 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting7) }
                let billboardToken =
                    BillboardToken
                        { ModelMatrix = affineMatrix
                          CastShadow = effectSystem.EffectCastShadow
                          Presence = effectSystem.EffectPresence
                          InsetOpt = insetOpt
                          Material = material
                          MaterialProperties = properties
                          ShadowOffset = effectSystem.EffectShadowOffset
                          RenderType = effectSystem.EffectRenderType }
                addDataToken billboardToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalStaticModel resource material properties aspects content (slice : Slice) history effectSystem =

        // pull image from resource
        let staticModel = evalResource resource effectSystem

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build static model tokens
        let effectSystem =
            if slice.Enabled then
                let staticModel = AssetTag.specialize<StaticModel> staticModel
                let affineMatrix = Matrix4x4.CreateAffine (slice.Position, slice.Angles.YawPitchRoll, slice.Scale)
                let insetOpt = if slice.Inset.Equals box2Zero then None else Some slice.Inset
                let properties =
                    { properties with
                        AlbedoOpt = ValueSome (match properties.AlbedoOpt with ValueSome albedo -> albedo * slice.Color | ValueNone -> slice.Color)
                        EmissionOpt = ValueSome (match properties.EmissionOpt with ValueSome emission -> emission * slice.Emission.R | ValueNone -> slice.Emission.R)
                        IgnoreLightMapsOpt = ValueSome (match properties.IgnoreLightMapsOpt with ValueSome ignoreLightMaps -> ignoreLightMaps && slice.IgnoreLightMaps | ValueNone -> slice.IgnoreLightMaps)
                        AnisotropyOpt = ValueSome (match properties.AnisotropyOpt with ValueSome anisotropy -> anisotropy * slice.Anisotropy | ValueNone -> slice.Anisotropy)
                        SpecularScalarOpt = ValueSome (match properties.SpecularScalarOpt with ValueSome specularScalarOpt -> specularScalarOpt * slice.Specularity | ValueNone -> slice.Anisotropy)
                        UserDefinedSetting0Opt = ValueSome (match properties.UserDefinedSetting0Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting0 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting0)
                        UserDefinedSetting1Opt = ValueSome (match properties.UserDefinedSetting1Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting1 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting1)
                        UserDefinedSetting2Opt = ValueSome (match properties.UserDefinedSetting2Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting2 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting2)
                        UserDefinedSetting3Opt = ValueSome (match properties.UserDefinedSetting3Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting3 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting3)
                        UserDefinedSetting4Opt = ValueSome (match properties.UserDefinedSetting4Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting4 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting4)
                        UserDefinedSetting5Opt = ValueSome (match properties.UserDefinedSetting5Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting5 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting5)
                        UserDefinedSetting6Opt = ValueSome (match properties.UserDefinedSetting6Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting6 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting6)
                        UserDefinedSetting7Opt = ValueSome (match properties.UserDefinedSetting7Opt with ValueSome setting -> setting * slice.UserDefinedSettings.UserDefinedSetting7 | ValueNone -> slice.UserDefinedSettings.UserDefinedSetting7) }
                let staticModelToken =
                    StaticModelToken
                        { ModelMatrix = affineMatrix
                          CastShadow = effectSystem.EffectCastShadow
                          Presence = effectSystem.EffectPresence
                          InsetOpt = insetOpt
                          Material = material
                          MaterialProperties = properties
                          StaticModel = staticModel
                          RenderType = effectSystem.EffectRenderType }
                addDataToken staticModelToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalMount shift aspects content (slice : Slice) history effectSystem =
        let slice = { slice with Elevation = slice.Elevation + shift }
        let slice = evalAspects aspects slice effectSystem
        evalContent content slice history effectSystem

    and private evalRepeat shift repetition incrementAspects content (slice : Slice) history effectSystem =

        // eval repeat either as iterative or cycling
        let slice = { slice with Elevation = slice.Elevation + shift }
        match repetition with

        // eval iterative repeat
        | Iterate count ->
            [|0 .. count - 1|]
            |> Array.fold
                (fun (slice, effectSystem) _ ->
                    let (slice, effectSystem) = iterateDataTokens incrementAspects content slice history effectSystem
                    (slice, effectSystem))
                (slice, effectSystem)
            |> snd

        // eval cycling repeat
        | Cycle count ->
            Array.fold
                (fun effectSystem i ->
                    let effectSystem = { effectSystem with EffectProgressOffset = 1.0 / double count * double i }
                    cycleDataTokens incrementAspects content slice history effectSystem)
                effectSystem
                [|0 .. count - 1|]

    and private evalTag name aspects content (slice : Slice) history effectSystem =

        // eval aspects
        let slice = evalAspects aspects slice effectSystem

        // build tag token
        let effectSystem =
            if slice.Enabled then
                let tagToken = Nu.TagToken (name, slice)
                addDataToken tagToken effectSystem
            else effectSystem

        // build implicitly mounted content
        evalContent content slice history effectSystem

    and private evalEmissionHistory (emitterSlice : Slice) aspects (history : Slice seq) effectSystem =

        // OPTIMIZATION: count the number of emissions first so we can avoid reallocating the emissions array.
        let mutable count = 0
        for slice in history do
            if slice.SliceTime >= emitterSlice.SliceTime then
                count <- inc count

        // the slices an emission born from emitterSlice has passed through, one per later slice of the emitter's
        // history, each timed by the emission's age so that an emitter in its content emits along its path
        let emissions = Array.zeroCreate count
        let mutable i = 0
        for slice in history do
            if slice.SliceTime >= emitterSlice.SliceTime then
                let age = slice.SliceTime - emitterSlice.SliceTime
                let emission = { emitterSlice with SliceTime = age; SliceDelta = slice.SliceDelta }
                emissions[i] <- evalAspects aspects emission { effectSystem with EffectTime = age }
                i <- inc i
        emissions

    and private evalEmit shift rate emitterAspects aspects content (history : Slice seq) effectSystem =
        Seq.fold (fun effectSystem (slice : Slice) ->

            // OPTIMIZATION: count the slice's emissions first so that a slice that emits nothing costs nothing.
            // NOTE: nothing is emitted for time from before the emitter's own began, such as before a delay elapsed.
            let effectTime = effectSystem.EffectTimeOriginal - slice.SliceTime
            let emitCountLastFrame = max 0.0 (double (effectSystem.EffectTime - effectTime - slice.SliceDelta)) * double rate
            let emitCountThisFrame = max 0.0 (double (effectSystem.EffectTime - effectTime)) * double rate
            let emitCount = int emitCountThisFrame - int emitCountLastFrame
            if emitCount > 0 then

                // eval the emitter as it was at the slice's time
                // OPTIMIZATION: an emitter with no shift or aspects is just the slice, so it's neither copied nor
                // evaluated.
                let slice =
                    if shift <> 0.0f || Array.notEmpty emitterAspects then
                        let slice = { slice with Elevation = slice.Elevation + shift }
                        evalAspects emitterAspects slice { effectSystem with EffectTime = effectSystem.EffectTime - effectTime }
                    else slice

                // the emissions' own history, timed from their birth, so that an emitter in their content emits
                // from them rather than from this emitter
                let emissionHistory = lazy (evalEmissionHistory slice aspects history effectSystem)
                Array.fold (fun emissionSystem _ ->
                    let emission = Slice.copy slice // protect original slice from mutation
                    let emission = evalAspects aspects emission emissionSystem
                    if emission.Enabled
                    then evalContent content emission (Seq.delay (fun () -> emissionHistory.Value)) emissionSystem
                    else emissionSystem)
                    { effectSystem with EffectTime = effectTime; EffectTimeOriginal = effectTime }
                    [|0 .. emitCount - 1|]
                |> ignore<EffectSystem>

                // data tokens accumulate in place, so the emitter carries on with its own times
                effectSystem

            else effectSystem)
            effectSystem
            history

    and private evalSegment start stop content slice history effectSystem =
        if  effectSystem.EffectTime >= start &&
            effectSystem.EffectTime < stop then
            let effectSystem = { effectSystem with EffectTime = effectSystem.EffectTime - start }
            let effectSystem = evalContent content slice history effectSystem
            let effectSystem = { effectSystem with EffectTime = effectSystem.EffectTime + start }
            effectSystem
        else effectSystem

    and private evalContents shift contents slice history effectSystem =
        let slice = { slice with Slice.Elevation = slice.Elevation + shift }
        evalContents3 contents slice history effectSystem

    and private evalContent content slice history effectSystem =
        let slice = if content.NeedsDefensiveCopy then Slice.copy slice else slice
        match content with
        | Nil ->
            effectSystem
        | UserDefinedStaticSprite (resource, userDefinedResource0, userDefinedResource1, userDefinedResource2, pipelineName, aspects, content) ->
            evalUserDefinedStaticSprite resource userDefinedResource0 userDefinedResource1 userDefinedResource2 pipelineName aspects content slice history effectSystem
        | StaticSprite (resource, pipelineName, aspects, content) ->
            evalStaticSprite resource pipelineName aspects content slice history effectSystem
        | UserDefinedAnimatedSprite (resource, userDefinedResource0, userDefinedResource1, userDefinedResource2, pipelineName, celSize, celCount, celRun, delay, playback, aspects, content) ->
            evalUserDefinedAnimatedSprite resource userDefinedResource0 userDefinedResource1 userDefinedResource2 pipelineName celSize celCount celRun delay playback aspects content slice history effectSystem
        | AnimatedSprite (resource, pipelineName, celSize, celCount, celRun, delay, playback, aspects, content) ->
            evalAnimatedSprite resource pipelineName celSize celCount celRun delay playback aspects content slice history effectSystem
        | TextSprite (resource, text, pipelineName, fontSizing, fontStyling, aspects, content) ->
            evalTextSprite resource text pipelineName fontSizing fontStyling aspects content slice history effectSystem
        | Light3d (lightType, aspects, content) ->
            evalLight3d lightType aspects content slice history effectSystem
        | Billboard (materialOpt, propertiesOpt, aspects, content) ->
            evalBillboard materialOpt propertiesOpt aspects content slice history effectSystem
        | StaticModel (resource, material, properties, aspects, content) ->
            evalStaticModel resource material properties aspects content slice history effectSystem
        | Mount (Shift shift, aspects, content) ->
            evalMount shift aspects content slice history effectSystem
        | Repeat (Shift shift, repetition, incrementAspects, content) ->
            evalRepeat shift repetition incrementAspects content slice history effectSystem
        | Emit (Shift shift, Rate rate, emitterAspects, aspects, content) ->
            evalEmit shift rate emitterAspects aspects content history effectSystem
        | Tag (name, aspects, content) ->
            evalTag name aspects content slice history effectSystem
        | Delay (delay, content) ->
            evalSegment delay GameTime.MaxValue content slice history effectSystem
        | Segment (start, stop, content) ->
            evalSegment start stop content slice history effectSystem
        | Contents (Shift shift, contents) ->
            evalContents shift contents slice history effectSystem
        | Expand (definitionName, arguments) ->
            evalExpand definitionName arguments slice history effectSystem

    and private evalContents3 contents slice history effectSystem =
        Array.fold
            (fun effectSystem content -> evalContent content slice history effectSystem)
            effectSystem
            contents

    let private release effectSystem =
        let dataTokens = DataTokens (SArray.ofSeq effectSystem.EffectDataTokens)
        let effectSystem = { effectSystem with EffectDataTokens = SList.make () }
        (dataTokens, effectSystem)

    /// Evaluates an EffectDescriptor, applying the effect if it is still alive, with the following parameters:
    ///   - descriptor: The EffectDescriptor to be evaluated.
    ///   - slice: The Slice to apply the effect on.
    ///   - history: A history of the effect's previous states.
    ///   - effectSystem: The current state of the effect system.
    /// The function evaluates the EffectDescriptor to determine if the effect is still alive.
    /// If the effect is alive, it modifies the effectSystem to apply the effect to the given slice.
    /// If the effect is not alive, it simply releases the effectSystem without applying the effect.
    let eval descriptor slice history effectSystem =
        let alive =
            match descriptor.LifeTimeOpt with
            | Some lifetime -> effectSystem.EffectTime <= lifetime
            | None -> true
        if alive then
            let effectSystem = { effectSystem with EffectEnv = Map.concat effectSystem.EffectEnv descriptor.Definitions }
            try let effectSystem = evalContent descriptor.Content slice history effectSystem
                release effectSystem
            with exn ->
                let prettyPrinter = (SyntaxAttribute.defaultValue typeof<EffectDescriptor>).PrettyPrinter
                let effectStr = PrettyPrinter.prettyPrint (scstring descriptor) prettyPrinter
                Log.error ("Error in effect descriptor:\n" + effectStr + "\n due to: " + scstring exn)
                release effectSystem
        else release effectSystem
    
    /// Creates a new EffectSystem with the following parameters -
    ///   - localTime: The time basis of the effect.
    ///   - absolute: A flag indicating if the effect is absolute.
    ///   - presence: The presence of the effect.
    ///   - shadowOffset: How far to offset shadows of any billboards.
    ///   - clipOpt: Optional view scissor clipping.
    ///   - renderType: The render type of the effect.
    ///   - globalEnv: The global environment for the effect.
    let make localTime absolute castShadow presence clipOpt shadowOffset renderType globalEnv =
        { EffectTime = localTime
          EffectTimeOriginal = localTime
          EffectProgressOffset = 0.0
          EffectAbsolute = absolute
          EffectCastShadow = castShadow
          EffectPresence = presence
          EffectClipOpt = clipOpt
          EffectShadowOffset = shadowOffset
          EffectRenderType = renderType
          EffectDataTokens = SList.make ()
          EffectEnv = globalEnv }

/// Evaluates effect descriptors.
type EffectSystem = EffectSystem.EffectSystem
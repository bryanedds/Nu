// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu
open System
open System.Collections.Generic
open System.Numerics
open JoltPhysicsSharp
open Prime

/// Override of Jolt DebugRenderer to render via the 3d renderer.
type JoltDebugRenderer3d () =
    inherit DebugRenderer ()

    let segments = List<Segment3> ()
    let segmentColors = List<Color> ()
    let triangleVertices = List<Vector3> ()
    let triangleColors = List<Color> ()
    let mutable eyeCenter = v3Zero
    let mutable distanceMaxSquared = 0.0f

    /// Prepare to keep only the drawing within the given distance of the eye, dropping the rest as it's drawn.
    member this.Prepare (eyeCenter_ : Vector3, distanceMax : single) =
        eyeCenter <- eyeCenter_
        distanceMaxSquared <- distanceMax * distanceMax

    override this.DrawLine (start, stop, color) =
        let magMaxSquared =
            Constants.Render.Body3dSegmentRenderMagnitudeMax *
            Constants.Render.Body3dSegmentRenderMagnitudeMax
        if  (stop - start).MagnitudeSquared < magMaxSquared &&
            ((start + stop) * 0.5f - eyeCenter).MagnitudeSquared < distanceMaxSquared then
            segments.Add (Segment3 (start, stop))
            segmentColors.Add (Color (color.ToVector4 ()))

    override this.DrawTriangle (a, b, c, color, _) =
        if ((a + b + c) / 3.0f - eyeCenter).MagnitudeSquared < distanceMaxSquared then
            triangleVertices.Add a
            triangleVertices.Add b
            triangleVertices.Add c
            triangleColors.Add (Color (color.ToVector4 ()))

    override this.DrawText3D (_, _, _, _) =
        () // TODO: implement.

    /// Actually render all the stored drawing commands over the scene.
    member this.Flush (world : World) =
        let rendererProcess = world.Subsystems.RendererProcess
        if segments.Count > 0 then
            let segments =
                { Segment = segments.ToArray ()
                  Color = Right (segmentColors.ToArray ())
                  Width = 1.0f
                  DepthTest = LessThanOrEqualTest }
            rendererProcess.EnqueueMessage3d (RenderSegments3d segments)
        if triangleVertices.Count > 0 then
            let triangles =
                { Vertices = triangleVertices.ToArray ()
                  Color = Right (triangleColors.ToArray ())
                  DepthTest = LessThanOrEqualTest }
            rendererProcess.EnqueueMessage3d (RenderTriangles3d triangles)
        segments.Clear ()
        segmentColors.Clear ()
        triangleVertices.Clear ()
        triangleColors.Clear ()
        this.NextFrame ()

/// Rendering functions for the world.
[<AutoOpen>]
module WorldRender =

    type World with

        static member internal getRendererProcess (world : World) =
            world.Subsystems.RendererProcess

        /// Get the current configuration of the 3d renderer.
        static member getRenderer3dConfig (world : World) =
            world.Subsystems.RendererProcess.Renderer3dConfig

        /// Get the 3d rendered adapted luminance that auto-exposure last metered, before exposure, when it's adapting.
        static member getLuminance3dAdaptedOpt (world : World) =
            world.Subsystems.RendererProcess.Luminance3dAdaptedOpt

        /// Get the 3d rendered luminance that auto-exposure last metered, before adapting to it and before exposure,
        /// when it's adapting.
        static member getLuminance3dOpt (world : World) =
            world.Subsystems.RendererProcess.Luminance3dOpt

        /// Enqueue a rendering message to the world.
        static member enqueueRenderMessage3d (message : RenderMessage3d) world =
            (World.getRendererProcess world).EnqueueMessage3d message

        /// Enqueue multiple 3d rendering messages to the world.
        static member enqueueRenderMessages3d (messages : RenderMessage3d seq) world =
            let rendererProcess = World.getRendererProcess world
            for message in messages do rendererProcess.EnqueueMessage3d message

        /// Configure the 3d renderer.
        static member configureRenderer3d config world =
            World.enqueueRenderMessage3d (ConfigureRenderer3d config) world

        /// Send a message to the render system to render a billboard using a fast path.
        static member renderBillboardFast (modelMatrix : Matrix4x4 inref, castShadow, static_, presence, insetOpt, orientUp, planar, material : Material, materialProperties : MaterialProperties, shadowOffset, renderType, renderPass, world) =
            (World.getRendererProcess world).RenderBillboardFast (&modelMatrix, castShadow, static_, presence, insetOpt, orientUp, planar, material, materialProperties, shadowOffset, renderType, renderPass)

        /// Send a message to the render system to render a static model using a fast path.
        static member renderStaticModelFast (modelMatrix : Matrix4x4 inref, castShadow, static_, presence, bounds, insetOpt, material : Material, materialProperties : MaterialProperties, staticModel, renderType, renderPass, world) =
            (World.getRendererProcess world).RenderStaticModelFast (&modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, staticModel, renderType, renderPass)

        /// Send a message to the render system to render a static model surface using a fast path.
        static member renderStaticModelSurfaceFast (modelMatrix : Matrix4x4 inref, castShadow, static_, presence, bounds, insetOpt, material : Material, materialProperties : MaterialProperties, staticModel, surfaceIndex, renderType, renderPass, world) =
            (World.getRendererProcess world).RenderStaticModelSurfaceFast (&modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, staticModel, surfaceIndex, renderType, renderPass)

        /// Send a message to the render system to render an animated model using a fast path.
        static member renderAnimatedModelFast (modelMatrix : Matrix4x4 inref, castShadow, static_, presence, bounds, insetOpt, material : Material, materialProperties : MaterialProperties, morphTargetWeights, boneTransforms, animatedModel, subsortOffsets, dualRenderedSurfaces, renderType, renderPass, world) =
            (World.getRendererProcess world).RenderAnimatedModelFast (&modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, morphTargetWeights, boneTransforms, animatedModel, subsortOffsets, dualRenderedSurfaces, renderType, renderPass)

        /// Send a message to the render system to render an animated model surface using a fast path.
        static member renderAnimatedModelSurfaceFast (modelMatrix : Matrix4x4 inref, castShadow, static_, presence, bounds, insetOpt, material : Material, materialProperties : MaterialProperties, morphTargetWeights, boneTransforms, animatedModel, surfaceIndex, dualRendering, renderType, renderPass, world) =
            (World.getRendererProcess world).RenderAnimatedModelSurfaceFast (&modelMatrix, castShadow, static_, presence, bounds, insetOpt, material, materialProperties, morphTargetWeights, boneTransforms, animatedModel, surfaceIndex, dualRendering, renderType, renderPass)

        /// Send a message to the render system to render a point over the scene from the eye, as a dot. Only lasts the
        /// frame that it's sent in.
        static member renderPoint3d (point : Point3d) world =
            World.enqueueRenderMessage3d (RenderPoint3d point) world

        /// Send a message to the render system to render points over the scene from the eye, each as a dot. Only lasts
        /// the frame that it's sent in.
        static member renderPoints3d (points : Points3d) world =
            World.enqueueRenderMessage3d (RenderPoints3d points) world

        /// Send a message to the render system to render a segment over the scene from the eye, as a line. Only lasts
        /// the frame that it's sent in.
        static member renderSegment3d (segment : Segment3d) world =
            World.enqueueRenderMessage3d (RenderSegment3d segment) world

        /// Send a message to the render system to render segments over the scene from the eye, each as a line. Only
        /// lasts the frame that it's sent in.
        static member renderSegments3d (segments : Segments3d) world =
            World.enqueueRenderMessage3d (RenderSegments3d segments) world

        /// Send a message to the render system to render a triangle over the scene from the eye, in its color. Only
        /// lasts the frame that it's sent in.
        static member renderTriangle3d (triangle : Triangle3d) world =
            World.enqueueRenderMessage3d (RenderTriangle3d triangle) world

        /// Send a message to the render system to render triangles over the scene from the eye, each in its color.
        /// Only lasts the frame that it's sent in.
        static member renderTriangles3d (triangles : Triangles3d) world =
            World.enqueueRenderMessage3d (RenderTriangles3d triangles) world

        /// Load a 3d render asset package. Should be used to avoid loading assets at inconvenient times (such as in the
        /// middle of game play!)
        static member loadRenderPackage3d packageName world =
            let loadRenderPackageUseMessage = LoadRenderPackage3d packageName
            World.enqueueRenderMessage3d loadRenderPackageUseMessage world

        /// Unload a 3d render package should be unloaded since its assets will not be used again soon.
        static member unloadRenderPackage3d packageName world =
            let unloadRenderPackageMessage = UnloadRenderPackage3d packageName
            World.enqueueRenderMessage3d unloadRenderPackageMessage world
            world.WorldExtension.StaticShadowPasses.Resend 1 // the renderer forgets kept casters

        /// Send a message to the 3d renderer to reload its rendering assets.
        static member reloadRenderAssets3d world =
            let reloadRenderAssetsMessage = ReloadRenderAssets3d
            World.enqueueRenderMessage3d reloadRenderAssetsMessage world
            world.WorldExtension.StaticShadowPasses.Resend 2 // the renderer forgets kept casters in its next frame

        /// Request that the static shadows of point and spot lights render anew, such as after editing what they
        /// shadow.
        static member requestStaticShadowRender (world : World) =
            world.WorldExtension.StaticShadowPasses.Resend 1

        /// Send a message to the render to create the given user-defined 3d image from bgra pixels, rows from the top.
        static member createUserDefinedImage3d resolution pixels image world =
            let message = CreateUserDefinedImage3d { Resolution = resolution; Pixels = pixels; Image = image }
            World.enqueueRenderMessage3d message world

        /// Send a message to the render to destroy the given user-defined 3d image.
        static member destroyUserDefinedImage3d image world =
            let message = DestroyUserDefinedImage3d { Image = image }
            World.enqueueRenderMessage3d message world

        /// Send a message to the render to create the given user-defined static model.
        static member createUserDefinedStaticModel surfaceDescriptors bounds staticModel world =
            let message = CreateUserDefinedStaticModel { StaticModelSurfaceDescriptors = surfaceDescriptors; Bounds = bounds; StaticModel = staticModel }
            World.enqueueRenderMessage3d message world

        /// Send a message to the render to destroy the given user-defined static model.
        static member destroyUserDefinedStaticModel staticModel world =
            let message = DestroyUserDefinedStaticModel { StaticModel = staticModel }
            World.enqueueRenderMessage3d message world

        /// Enqueue a 2d rendering message.
        static member enqueueRenderMessage2d (message : RenderMessage2d) world =
            (World.getRendererProcess world).EnqueueMessage2d message

        /// Enqueue multiple 2d rendering messages.
        static member enqueueRenderMessages2d (messages : RenderMessage2d seq) world =
            let rendererProcess = World.getRendererProcess world
            for message in messages do rendererProcess.EnqueueMessage2d message
            
        /// Enqueue a layered operation for 2d rendering.
        static member enqueueLayeredOperation2d operation world =
            (World.getRendererProcess world).EnqueueMessage2d (LayeredOperation2d operation)

        /// Enqueue multiple layered operation for 2d rendering, bypassing enqueueRenderMessage for speed.
        static member enqueueLayeredOperations2d (operations : LayeredOperation2d seq) world =
            let rendererProcess = World.getRendererProcess world
            for operation in operations do rendererProcess.EnqueueMessage2d (LayeredOperation2d operation)

        /// Send a message to the render system to render a layered sprite using a fast path.
        static member renderLayeredSpriteFast
            (elevation, horizon, assetTag, transform : Transform inref, insetOpt : Box2 ValueOption inref, clipOpt : Box2 ValueOption inref,
            image, userDefinedImages : UserDefinedImages inref, pipelineName, color : Color inref, blend, emission : Color inref, flip, userDefinedSettings : UserDefinedSettings inref, world) =
            (World.getRendererProcess world).RenderLayeredSpriteFast
                (elevation, horizon, assetTag, &transform, &insetOpt, &clipOpt,
                 image, &userDefinedImages, pipelineName, &color, blend, &emission, flip, &userDefinedSettings)

        /// Load a 2d render asset package. Should be used to avoid loading assets at inconvenient times (such as in the
        /// middle of game play!)
        static member loadRenderPackage2d packageName world =
            let loadRenderPackageUseMessage = LoadRenderPackage2d packageName
            World.enqueueRenderMessage2d loadRenderPackageUseMessage world

        /// Unload a 2d render package should be unloaded since its assets will not be used again soon.
        static member unloadRenderPackage2d packageName world =
            let unloadRenderPackageMessage = UnloadRenderPackage2d packageName
            World.enqueueRenderMessage2d unloadRenderPackageMessage world

        /// Send a message to the 2d renderer to reload its rendering assets.
        static member reloadRenderAssets2d world =
            let reloadRenderAssetsMessage = ReloadRenderAssets2d
            World.enqueueRenderMessage2d reloadRenderAssetsMessage world

        /// Enqueue a rendering message to the world.
        static member enqueueRenderMessageImGui (message : RenderMessageImGui) world =
            (World.getRendererProcess world).EnqueueMessageImGui message

        /// Send a message to the ImGui renderer to reload its rendering assets.
        static member reloadRenderAssetsImGui world =
            let reloadRenderAssetsMessage = ReloadRenderAssets
            World.enqueueRenderMessageImGui reloadRenderAssetsMessage world

        /// Render a gui sprite.
        static member renderGuiSprite absolute (perimeter : Box3) spriteImage pipelineName offset elevation color userDefinedSettings world =
            let perimeter = perimeter.Absolute // absolute to support mirroring
            let mutable spriteTransform = Transform.makePerimeter absolute perimeter offset elevation // out-of-box gui ignores rotation
            let insetOpt = ValueOption<Box2>.None
            let perimeter = ValueSome perimeter.Box2
            let userDefinedImages = UserDefinedImages.defaultImages
            let blend = Color.Zero
            World.renderLayeredSpriteFast
                (spriteTransform.Elevation, spriteTransform.Horizon, spriteImage, &spriteTransform, &insetOpt, &perimeter,
                 spriteImage, &userDefinedImages, pipelineName, &color, Transparent, &blend, Unflipped, &userDefinedSettings, world)

        /// Render a gui sprite with 9-way slicing.
        static member renderGuiSpriteSliced absolute (perimeter : Box3) margin spriteImage pipelineName offset elevation color userDefinedSettings world =
            let perimeter = perimeter.Absolute // absolute to support mirroring
            if margin <> v2Zero then
                for i in 0 .. dec 9 do
                    let slice = box3Slice i margin perimeter
                    let insetOpt =
                        match Metadata.tryGetTextureSizeF spriteImage with
                        | ValueSome imageSize -> ValueSome (box2SliceInverted i margin (box2 v2Zero imageSize.V2))
                        | ValueNone -> ValueNone
                    let mutable spriteTransform = Transform.makePerimeter absolute slice offset elevation // out-of-box gui ignores rotation
                    let perimeter = ValueSome perimeter.Box2
                    let userDefinedImages = UserDefinedImages.defaultImages
                    let blend = Color.Zero
                    World.renderLayeredSpriteFast
                        (spriteTransform.Elevation, spriteTransform.Horizon, spriteImage, &spriteTransform, &insetOpt, &perimeter,
                         spriteImage, &userDefinedImages, pipelineName, &color, Transparent, &blend, Unflipped, &userDefinedSettings, world)
            else World.renderGuiSprite absolute perimeter spriteImage pipelineName offset elevation color userDefinedSettings world

        static member renderGuiText absolute (perimeter : Box3) offset elevation shift clipOpt pipelineName text textMargin font fontSizing fontStyling color justification lineSpacing caretOpt userDefinedSettings world =
            if not (String.IsNullOrWhiteSpace text) || Option.isSome caretOpt then
                let perimeter = perimeter.Absolute // absolute to support mirroring
                let mutable textTransform = Transform.makeDefault ()
                textTransform.Position <- perimeter.Center + textMargin + offset // out-of-box gui ignores rotation and scale
                textTransform.Size <- perimeter.Size - textMargin * 2.0f
                textTransform.Elevation <- elevation + shift
                textTransform.Absolute <- absolute
                let descriptor = { Transform = textTransform; ClipOpt = clipOpt; PipelineName = pipelineName; Text = text; Font = font; FontSizing = fontSizing; FontStyling = fontStyling; Color = color; Justification = justification; LineSpacing = lineSpacing; CaretOpt = caretOpt; UserDefinedSettings = userDefinedSettings }
                let operation = { Elevation = textTransform.Elevation; Horizon = perimeter.Center.Y; AssetTag = font; RenderOperation2d = RenderText descriptor }
                World.enqueueLayeredOperation2d operation world

        /// Render a vector graphics contour.
        static member renderContour (descriptor : ContourDescriptor) world =
            World.enqueueLayeredOperation2d
                { Elevation = descriptor.Transform.Elevation
                  Horizon = descriptor.Transform.Horizon
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderContour descriptor } world

        /// Send a message to the render system to render a 2d point as a dot. Only lasts the frame that it's sent in.
        static member renderPoint2d (point : Point2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = point.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderPoint2d point } world

        /// Send a message to the render system to render 2d points, each as a dot. Only lasts the frame that it's sent
        /// in.
        static member renderPoints2d (points : Points2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = points.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderPoints2d points } world

        /// Send a message to the render system to render a 2d segment as a line. Only lasts the frame that it's sent
        /// in.
        static member renderSegment2d (segment : Segment2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = segment.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderSegment2d segment } world

        /// Send a message to the render system to render 2d segments, each as a line. Only lasts the frame that it's
        /// sent in.
        static member renderSegments2d (segments : Segments2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = segments.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderSegments2d segments } world

        /// Send a message to the render system to render a 2d triangle in its color. Only lasts the frame that it's sent
        /// in.
        static member renderTriangle2d (triangle : Triangle2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = triangle.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderTriangle2d triangle } world

        /// Send a message to the render system to render 2d triangles, each in its color. Only lasts the frame that it's
        /// sent in.
        static member renderTriangles2d (triangles : Triangles2d) world =
            World.enqueueLayeredOperation2d
                { Elevation = triangles.Elevation
                  Horizon = 0.0f
                  AssetTag = AssetTag.makeEmpty ()
                  RenderOperation2d = RenderTriangles2d triangles } world

        /// Request that the next submitted frame be captured, with imgui's rendering when imGui is true. A capture
        /// stalls its frame, so it's for occasional captures, not every frame.
        static member requestFrameCapture imGui world =
            (World.getRendererProcess world).RequestFrameCapture imGui

        /// Attempt to receive the last frame captured as requested, if it hasn't been received already.
        static member tryReceiveFrameCapture world =
            (World.getRendererProcess world).TryReceiveFrameCapture ()

        /// Render the 3D physics over the scene using the given settings, rendering bodies within the given distance of
        /// the eye, and optionally rendering height fields.
        static member renderPhysics3d (settings : DrawSettings) (distanceMax : single) heightFieldsRendered world =
            match World.getRendererPhysics3dOpt world with
            | Some debugRenderer ->
                let physicsEngine3d = World.getPhysicsEngine3d world
                let joltRenderer = debugRenderer :?> JoltDebugRenderer3d

                // segments of bodies are allowed past the body distance in proportion to the default distances so
                // that bodies near the edge of the distance aren't cut off
                let segmentDistanceMax =
                    distanceMax *
                    Constants.Render.Body3dSegmentRenderDistanceMax /
                    Constants.Render.Body3dRenderDistanceMax
                joltRenderer.Prepare (world.Eye3dCenter, segmentDistanceMax)

                // render the physics, dropping what's beyond the segment distance as it's drawn
                let renderContext =
                    { DebugRenderer = joltRenderer
                      DrawSettings = settings
                      EyeCenter = world.Eye3dCenter
                      EyeFrustum = world.Eye3dFrustumView
                      RenderDistanceMax = distanceMax
                      HeightFieldsRendered = heightFieldsRendered }
                physicsEngine3d.TryRender renderContext
                joltRenderer.Flush world

            | None -> ()

        /// Render the 2D physics over everything else, drawing circles as dots.
        static member renderPhysics2d world =
            let segments = Dictionary<Color, struct (Vector2 * Vector2) List> ()
            let circles = Dictionary<struct (Color * single), Vector2 List> ()
            let physicsEngine2d = World.getPhysicsEngine2d world
            let renderContext = World.makePhysicsEngine2dRenderContext segments circles world
            physicsEngine2d.TryRender renderContext

            // find how many pixels a world unit spans, as the renderer projects it, for sizing circles as dots
            let viewport = world.WindowViewport
            let viewProjection2d = Viewport.getViewProjection2d false world.Eye2dCenter world.Eye2dSize viewport
            let viewProjection = Matrix4x4.CreateScale (single viewport.DisplayScalar) * viewProjection2d
            let pixelsPerUnit = abs viewProjection.M11 * single viewport.Inner.Size.X * 0.5f

            // render segments and circles
            for struct (color, segmentList) in segments.Pairs' do
                World.renderSegments2d
                    { Segment = [|for struct (start, stop) in segmentList do Segment2 (start, stop)|]
                      Color = Left color
                      Width = 1.0f
                      Elevation = Constants.Render.Body2dRenderElevation
                      Absolute = false } world
            for struct (struct (color, radius), circleList) in circles.Pairs' do
                World.renderPoints2d
                    { Position = circleList.ToArray ()
                      Color = Left color
                      Size = radius * 2.0f * pixelsPerUnit
                      Elevation = Constants.Render.Body2dRenderElevation
                      Absolute = false } world
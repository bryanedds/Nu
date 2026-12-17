// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Numerics
open System.Runtime.InteropServices
open Vortice.Vulkan
open Prime
open Nu

/// The uniform values shared by the 2d point, segment, and triangle shaders, laid out as their Primitive2dStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type Primitive2dStruct =
    [<FieldOffset(0)>] val mutable viewProjection : Matrix4x4
    [<FieldOffset(64)>] val mutable resolution : Vector2

/// A 2d segment as the segment shaders read it, a point being a segment whose ends meet.
[<Struct; StructLayout (LayoutKind.Explicit, Size = 48)>]
type Segment2dStruct =
    [<FieldOffset(0)>] val mutable start : Vector2
    [<FieldOffset(8)>] val mutable stop : Vector2
    [<FieldOffset(16)>] val mutable color : Vector4
    [<FieldOffset(32)>] val mutable width : single // in pixels

/// A 2d triangle as the triangle shaders read it.
[<Struct; StructLayout (LayoutKind.Explicit, Size = 48)>]
type Triangle2dStruct =
    [<FieldOffset(0)>] val mutable a : Vector2
    [<FieldOffset(8)>] val mutable b : Vector2
    [<FieldOffset(16)>] val mutable c : Vector2
    [<FieldOffset(32)>] val mutable color : Vector4

/// Describes a pipeline that renders 2d primitives of the given type.
type Primitive2dPipeline<'p when 'p : unmanaged> =
    { Primitive2dUniform : VulkanBuffer
      Primitive2dStorage : VulkanBuffer
      mutable Primitives : 'p array // gathers the primitives of a draw for a single upload
      Pipeline : Pipeline }

[<RequireQualifiedAccess>]
module Primitive2d =

    let private createPipeline<'p when 'p : unmanaged> shaderFilePath resolveTextureFormat context : 'p Primitive2dPipeline =
        let primitive2dUniform = VulkanBuffer.create "Primitive2d Uniform" Uniform sizeof<Primitive2dStruct> context
        let primitive2dStorage = VulkanBuffer.create "Primitive2d Storage" Storage sizeof<'p> context
        let pipeline =
            Pipeline.create
                shaderFilePath
                [|VulkanTransparent|] [|CullNone|] [||]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexStage 1 // primitive2d
                      Pipeline.descriptor 1 StorageBuffer VertexStage 1|]|] // primitives
                [||] [|resolveTextureFormat|] None
                [|primitive2dUniform; primitive2dStorage|]
        { Primitive2dUniform = primitive2dUniform
          Primitive2dStorage = primitive2dStorage
          Primitives = [||]
          Pipeline = pipeline }

    /// Create the pipeline that renders 2d points and segments.
    let createSegment2dPipeline resolveTextureFormat context : Segment2dStruct Primitive2dPipeline =
        createPipeline Constants.Paths.Segment2dShaderFilePath resolveTextureFormat context

    /// Create the pipeline that renders 2d triangles.
    let createTriangle2dPipeline resolveTextureFormat context : Triangle2dStruct Primitive2dPipeline =
        createPipeline Constants.Paths.Triangle2dShaderFilePath resolveTextureFormat context

    /// Destroy a pipeline that renders 2d primitives.
    let destroyPipeline (pipeline : 'p Primitive2dPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Ensure the pipeline can gather the given number of primitives, giving back the array to gather them in.
    let reserve count (pipeline : 'p Primitive2dPipeline) =
        if pipeline.Primitives.Length < count then
            pipeline.Primitives <- Array.zeroCreate (max count (pipeline.Primitives.Length * 2))
        pipeline.Primitives

    /// Draw the first given number of gathered primitives, expanding each primitive into the given number of vertices.
    let private drawPrimitives
        (verticesPerPrimitive : int)
        (count : int)
        (viewProjection : Matrix4x4)
        (viewport : Viewport)
        (resolveTexture : Texture)
        (pipeline : 'p Primitive2dPipeline)
        (context : VulkanContext) =

        // only draw when there's something to draw and the required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanTransparent CullNone pipeline.Pipeline with
        | Some vkPipeline when count > 0 ->

            // specify uniforms and primitives
            let resolution = v2 (single viewport.Inner.Size.X) (single viewport.Inner.Size.Y)
            let mutable descriptorSet = Pipeline.specifyDescriptorSet 0 pipeline.Pipeline.DrawIndex pipeline.Pipeline $ fun vkSet ->
                let primitive2d = Primitive2dStruct (viewProjection = viewProjection, resolution = resolution)
                VulkanBuffer.uploadValue primitive2d pipeline.Primitive2dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Primitive2dUniform vkSet
                use primitivesPin = new ArrayPin<_> (pipeline.Primitives)
                VulkanBuffer.uploadData sizeof<'p> count primitivesPin.NativeInt pipeline.Primitive2dStorage context
                Pipeline.writeDescriptorStorageBuffer 1 0 pipeline.Primitive2dStorage vkSet

            // set up render
            let mutable renderArea = VkRect2D (viewport.Inner.Min.X, viewport.Outer.Max.Y - viewport.Inner.Max.Y, uint viewport.Inner.Size.X, uint viewport.Inner.Size.Y)
            let mutable vkViewport = Hl.makeViewport true renderArea
            Hl.withRenderingInfo [|resolveTexture.ImageView|] None renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&descriptorSet, 0u, nullPtr)

            // draw the primitives, each primitive's vertices derived from the vertex index alone
            DeviceApi.vkCmdDraw (context.RenderCommandBuffer, uint (count * verticesPerPrimitive), 1u, 0u, 0u)
            Hl.reportDrawCall count true

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline

        // nothing to draw
        | Some _ -> ()

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Draw the first given number of gathered 2d points and segments, each as a quad around it with its width in
    /// pixels.
    let drawSegments2d count viewProjection viewport resolveTexture (pipeline : Segment2dStruct Primitive2dPipeline) context =
        drawPrimitives 6 count viewProjection viewport resolveTexture pipeline context

    /// Draw the first given number of gathered 2d triangles in their colors.
    let drawTriangles2d count viewProjection viewport resolveTexture (pipeline : Triangle2dStruct Primitive2dPipeline) context =
        drawPrimitives 3 count viewProjection viewport resolveTexture pipeline context
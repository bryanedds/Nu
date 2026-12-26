// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Vulkan
open System
open System.Collections.Generic
open System.Numerics
open System.Runtime.InteropServices
open Vortice.Vulkan
open Prime
open Nu

/// The uniform values shared by the point, segment, and triangle shaders, laid out as their Primitive3dStruct.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type Primitive3dStruct =
    [<FieldOffset(0)>] val mutable viewProjection : Matrix4x4
    [<FieldOffset(64)>] val mutable resolution : Vector2

/// A segment as the segment shaders read it, a point being a segment whose ends meet.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type Segment3dStruct =
    [<FieldOffset(0)>] val mutable start : Vector3
    [<FieldOffset(12)>] val mutable width : single // in pixels
    [<FieldOffset(16)>] val mutable stop : Vector3
    [<FieldOffset(28)>] val mutable padding : single
    [<FieldOffset(32)>] val mutable color : Vector4

/// A triangle as the triangle shaders read it.
[<Struct; StructLayout (LayoutKind.Explicit)>]
type Triangle3dStruct =
    [<FieldOffset(0)>] val mutable a : Vector3
    [<FieldOffset(16)>] val mutable b : Vector3
    [<FieldOffset(32)>] val mutable c : Vector3
    [<FieldOffset(48)>] val mutable color : Vector4

/// Describes a pipeline that renders primitives of the given type over the scene.
type Primitive3dPipeline<'p when 'p : unmanaged> =
    { Primitive3dUniform : VulkanBuffer
      Primitive3dStorage : VulkanBuffer
      mutable Primitives : 'p array // gathers each depth test's primitives for a single upload
      Ranges : struct (DepthTest * int * int) List // each depth test's first primitive and primitive count
      Pipeline : Pipeline }

[<RequireQualifiedAccess>]
module Primitive3d =

    let private createPipeline<'p when 'p : unmanaged> shaderFilePath colorAttachmentFormat depthAttachmentFormat context : 'p Primitive3dPipeline =
        let primitive3dUniform = VulkanBuffer.create "Primitive3d Uniform" Uniform sizeof<Primitive3dStruct> context
        let primitive3dStorage = VulkanBuffer.create "Primitive3d Storage" Storage sizeof<'p> context
        let pipeline =
            Pipeline.create
                shaderFilePath
                [|VulkanOverlay|] [|CullNone|] [||]
                [|Pipeline.descriptorSet<int>
                    [|Pipeline.descriptor 0 UniformBuffer VertexAndFragmentStage 1 // primitive3d
                      Pipeline.descriptor 1 StorageBuffer VertexStage 1|]|] // primitives
                [||] [|colorAttachmentFormat|] (Some depthAttachmentFormat)
                [|primitive3dUniform; primitive3dStorage|]
        { Primitive3dUniform = primitive3dUniform
          Primitive3dStorage = primitive3dStorage
          Primitives = [||]
          Ranges = List ()
          Pipeline = pipeline }

    /// Create the pipeline that renders points and segments.
    let createSegment3dPipeline colorAttachmentFormat depthAttachmentFormat context : Segment3dStruct Primitive3dPipeline =
        createPipeline Constants.Paths.Segment3dShaderFilePath colorAttachmentFormat depthAttachmentFormat context

    /// Create the pipeline that renders triangles.
    let createTriangle3dPipeline colorAttachmentFormat depthAttachmentFormat context : Triangle3dStruct Primitive3dPipeline =
        createPipeline Constants.Paths.Triangle3dShaderFilePath colorAttachmentFormat depthAttachmentFormat context

    /// Destroy a pipeline that renders primitives.
    let destroyPipeline (pipeline : 'p Primitive3dPipeline) context =
        Pipeline.destroy pipeline.Pipeline context

    /// Draw primitives over the scene, each depth tested against it as it specifies, expanding each primitive into
    /// the given number of vertices.
    let private drawPrimitives
        (verticesPerPrimitive : int)
        (view : Matrix4x4)
        (projectionUnflipped : Matrix4x4)
        (primitives : Dictionary<DepthTest, 'p List>)
        (colorAttachment : Texture)
        (depthAttachment : Texture)
        (resolution : Vector2i)
        (renderPassIndex : int)
        (pipeline : 'p Primitive3dPipeline)
        (context : VulkanContext) =

        // gather each depth test's primitives into one array
        pipeline.Ranges.Clear ()
        let mutable count = 0
        for entry in primitives do
            let list = entry.Value
            if list.Count > 0 then
                if pipeline.Primitives.Length < count + list.Count then
                    let primitivesNew = Array.zeroCreate (max (count + list.Count) (pipeline.Primitives.Length * 2))
                    Array.blit pipeline.Primitives 0 primitivesNew 0 count
                    pipeline.Primitives <- primitivesNew
                list.CopyTo (pipeline.Primitives, count)
                pipeline.Ranges.Add struct (entry.Key, count, list.Count)
                count <- count + list.Count

        // only draw when there's something to draw and the required vkPipeline exists
        match Pipeline.tryGetVkPipeline VulkanOverlay CullNone pipeline.Pipeline with
        | Some vkPipeline when count > 0 ->

            // specify uniforms and primitives, reversing depth as the geometry passes do
            let mutable descriptorSet = Pipeline.specifyDescriptorSet 0 renderPassIndex pipeline.Pipeline $ fun vkSet ->
                let primitive3d = Primitive3dStruct (viewProjection = view * projectionUnflipped.FlippedReversed, resolution = resolution.V2)
                VulkanBuffer.uploadValue primitive3d pipeline.Primitive3dUniform context
                Pipeline.writeDescriptorUniformBuffer 0 0 pipeline.Primitive3dUniform vkSet
                use primitivesPin = new ArrayPin<_> (pipeline.Primitives)
                VulkanBuffer.uploadData sizeof<'p> count primitivesPin.NativeInt pipeline.Primitive3dStorage context
                Pipeline.writeDescriptorStorageBuffer 1 0 pipeline.Primitive3dStorage vkSet

            // set up render, testing against the scene's depth without writing it
            let mutable renderArea = VkRect2D (0, 0, uint resolution.X, uint resolution.Y)
            let mutable vkViewport = Hl.makeViewport false renderArea
            Hl.withRenderingInfo [|colorAttachment.ImageView|] (Some depthAttachment.ImageView) renderArea LoadAttachments true $ fun renderingInfo ->
                let mutable renderingInfo = renderingInfo
                DeviceApi.vkCmdBeginRendering (context.RenderCommandBuffer, &&renderingInfo)
            DeviceApi.vkCmdSetViewport (context.RenderCommandBuffer, 0u, 1u, &&vkViewport)
            DeviceApi.vkCmdSetScissor (context.RenderCommandBuffer, 0u, 1u, &&renderArea)
            DeviceApi.vkCmdBindPipeline (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, vkPipeline)
            DeviceApi.vkCmdSetFrontFace (context.RenderCommandBuffer, VkFrontFace.CounterClockwise)
            DeviceApi.vkCmdSetDepthTestEnable (context.RenderCommandBuffer, true)
            DeviceApi.vkCmdSetDepthWriteEnable (context.RenderCommandBuffer, false)
            DeviceApi.vkCmdBindDescriptorSets (context.RenderCommandBuffer, VkPipelineBindPoint.Graphics, pipeline.Pipeline.PipelineLayout, 0u, 1u, &&descriptorSet, 0u, nullPtr)

            // draw each depth test's primitives, each primitive's vertices derived from the vertex index alone
            for struct (depthTest, first, rangeCount) in pipeline.Ranges do
                DeviceApi.vkCmdSetDepthCompareOp (context.RenderCommandBuffer, Pipeline.depthTestToVkCompareOpReversed depthTest)
                DeviceApi.vkCmdDraw (context.RenderCommandBuffer, uint (rangeCount * verticesPerPrimitive), 1u, uint (first * verticesPerPrimitive), 0u)
                Hl.reportDrawCall rangeCount true

            // tear down render
            DeviceApi.vkCmdEndRendering context.RenderCommandBuffer
            Pipeline.advance pipeline.Pipeline

        // nothing to draw
        | Some _ -> ()

        // abort
        | None -> Log.warnOnce ("Cannot draw " + getTypeName pipeline + " because VkPipeline does not exist.")

    /// Draw points and segments over the scene, each as a quad around it facing the eye with its width in pixels.
    let drawSegments3d view projectionUnflipped segments colorAttachment depthAttachment resolution renderPassIndex (pipeline : Segment3dStruct Primitive3dPipeline) context =
        drawPrimitives 6 view projectionUnflipped segments colorAttachment depthAttachment resolution renderPassIndex pipeline context

    /// Draw triangles over the scene in their colors.
    let drawTriangles3d view projectionUnflipped triangles colorAttachment depthAttachment resolution renderPassIndex (pipeline : Triangle3dStruct Primitive3dPipeline) context =
        drawPrimitives 3 view projectionUnflipped triangles colorAttachment depthAttachment resolution renderPassIndex pipeline context
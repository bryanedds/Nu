// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace ImGuiNET
open System
open System.Numerics
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop

/// ImGui Rect structure.
[<Struct; StructLayout (LayoutKind.Sequential)>]
type Rect =

    /// Minimum point of the rectangle.
    val mutable Min : Vector2

    /// Maximum point of the rectangle.
    val mutable Max : Vector2

/// ImGui internal operations.
[<RequireQualifiedAccess>]
module ImGuiInternal =

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igClearDragDrop")>]
    extern void ImGui_ClearDragDrop ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igClearActiveID")>]
    extern void ImGui_ClearActiveID ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igGetDragDropPayload")>]
    extern nativeint ImGui_GetDragDropPayload ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igSetKeyOwner")>]
    extern void ImGui_SetKeyOwner (ImGuiKey key, uint32 ownerId, ImGuiInputFlags flags)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igGetHoveredID")>]
    extern uint32 ImGui_GetHoveredID ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igGetFocusID")>]
    extern uint32 ImGui_GetFocusID ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igGetActiveID")>]
    extern uint32 ImGui_GetActiveID ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igGetCurrentTabBar")>]
    extern nativeint ImGui_GetCurrentTabBar ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igTabBarFindTabByID")>]
    extern nativeint TabBar_FindTabByID (nativeint tabBar, uint32 tabId)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igTabBarQueueFocus_TabItemPtr")>]
    extern void TabBar_QueueFocus (nativeint tabBar, nativeint tabItem)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igDockBuilderGetNode")>]
    extern nativeint DockBuilder_GetNode (uint32 nodeId)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igDockBuilderGetCentralNode")>]
    extern nativeint DockBuilder_GetCentralNode (uint32 dockSpaceId)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igDockNodeBeginAmendTabBar")>]
    extern byte DockNode_BeginAmendTabBar (nativeint node)

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "igDockNodeEndAmendTabBar")>]
    extern void DockNode_EndAmendTabBar ()

    [<DllImport("cimgui", CallingConvention = CallingConvention.Cdecl, EntryPoint = "ImGuiDockNode_Rect")>]
    extern void DockNode_GetRect (nativeint rect, nativeint node)

    /// Claim a key for the given owner, keeping it from imgui's own uses of unowned keys - such as alt toggling the menu
    /// layer and arrows moving the nav cursor. A claim lasts while the key's held, so make it every frame.
    let setKeyOwner key ownerId =
        ImGui_SetKeyOwner (key, ownerId, ImGuiInputFlags.None)

    /// Get the id of the item under the mouse (as of this or the previous frame), or 0 when there's none.
    let getHoveredId () =
        ImGui_GetHoveredID ()

    /// Get the id of the item that has nav focus, or 0 when there's none.
    let getFocusId () =
        ImGui_GetFocusID ()

    /// Get the id of the item being interacted with, such as a text field being edited, or 0 when there's none.
    let getActiveId () =
        ImGui_GetActiveID ()

    /// Clear the drag drop action.
    let tryCancelDragDrop () =
        if ImGui_GetDragDropPayload () <> 0n then
            ImGui_ClearActiveID ()
            ImGui_ClearDragDrop ()

    /// Show the tab of the current window when it's docked, without giving the window focus. That way what's being done
    /// elsewhere, such as dragging or typing, isn't interrupted.
    /// NOTE: this doesn't last while another window in the same dock has focus, since imgui keeps that one shown.
    let showWindowTab () =
        let node = DockBuilder_GetNode (ImGui.GetWindowDockID ())
        if node <> 0n then
            let tabId = ImGui.GetID "#TAB" // the id imgui gives the current window's tab
            if DockNode_BeginAmendTabBar node <> 0uy then
                let tabBar = ImGui_GetCurrentTabBar ()
                let tabItem = TabBar_FindTabByID (tabBar, tabId)
                if tabItem <> 0n then TabBar_QueueFocus (tabBar, tabItem)
                DockNode_EndAmendTabBar ()

    /// Try to get the bounds of the central dock node in the given dock space.
    let tryGetCentralDockNodeBounds dockSpaceId =
        let centralNode = DockBuilder_GetCentralNode dockSpaceId
        if centralNode <> nativeint 0 then
            let io = ImGui.GetIO ()
            let displaySize = io.DisplaySize
            let mutable rect = Unchecked.defaultof<Rect>
            DockNode_GetRect (NativePtr.toNativeInt &&rect, centralNode)
            let min = v2i (int rect.Min.X) (int rect.Min.Y)
            let max = v2i (int rect.Max.X) (int rect.Max.Y)
            let size = max - min
            let min' = v2i min.X (int displaySize.Y - max.Y)
            let bounds = box2i min' size
            Some bounds
        else None
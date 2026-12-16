// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open Prime
open Nu

/// Some clients speak ACP directly. Others need an adapter that runs the selected CLI.
type AgentTransport =
    | Native of arguments : string list
    | Adapter of executable : string * cliVariable : string

type ChatProvider =
    { ProviderName : string
      ProviderCli : string
      ProviderTransport : AgentTransport
      ProviderGuide : string
      ProviderLogin : string list
      ProviderStatus : string list
      DefaultModel : string }

[<RequireQualifiedAccess>]
module Constants =

    [<RequireQualifiedAccess>]
    module Gaia =

        let [<Uniform>] LogCharactersMax = Constants.Runtime.LohSize / sizeof<char> - 5000 // NOTE: small enough to not allocate on the LOH.
        let [<Literal>] PositionSnap2dDefault = 8.0f
        let [<Literal>] DegreesSnap2dDefault = 5.0f
        let [<Literal>] ScaleSnap2dDefault = 0.1f
        let [<Uniform>] Snaps2dDefault = (PositionSnap2dDefault, DegreesSnap2dDefault, ScaleSnap2dDefault)
        let [<Literal>] PositionSnap3dDefault = 0.1f
        let [<Literal>] DegreesSnap3dDefault = 5.0f
        let [<Literal>] ScaleSnap3dDefault = 0.1f
        let [<Uniform>] Snaps3dDefault = (PositionSnap3dDefault, DegreesSnap3dDefault, ScaleSnap3dDefault)
        let [<Literal>] CreationElevationDefault = 0.0f
        let [<Literal>] DragMinimumSeconds = 0.25
        let [<Literal>] PropertyValueStrMemoEvictionAge = 5.0 // NOTE: this is a somewhat arbitrary number that works well for Omni Blade, but it's unknown how well it will hold up for more complex games.
        let [<Literal>] NamePickTimeoutSeconds = 1.0 // how long after the last character typed a quick-pick starts over.
        let [<Literal>] HeightRegularPickOffset = 0.0f // NOTE: this used to be a value of -0.05f in order to make quick-picked names align with the top of drop downs better, but it had to be zero'd out to satisfy an assertion that it be in range from 0.0f - 1.0f.
        let [<Literal>] Eye2dPanSpeed = 2.0f // NOTE: might be nice to be able to configure this just like entity creation elevation in the editor.
        let [<Literal>] Eye2dPanSpeedFast = 6.0f // how many times faster than the mouse the 2d eye pans with enter or ctrl held.
        let [<Literal>] Eye2dPanSpeedSlow = 0.5f // how many times faster than the mouse the 2d eye pans with shift held.
        let [<Literal>] Eye3dPanSpeed = 4.0f // how many times faster than the world under the mouse the 3d eye pans.
        let [<Literal>] Eye3dPanSpeedFast = 12.0f // how many times faster it pans with enter or ctrl held.
        let [<Literal>] Eye3dPanSpeedSlow = 1.0f // how many times faster it pans with shift held.
        let [<Literal>] Eye3dOrbitSpeed = 0.005f // radians the 3d eye orbits per pixel dragged.
        let [<Literal>] Eye3dScrollTravel = 1.0f // how far the 3d eye travels forward or back per notch scrolled.
        let [<Literal>] Eye3dScrollTravelFast = 8.0f // how far it travels per notch with enter or ctrl held.
        let [<Literal>] Eye3dScrollTravelSlow = 0.125f // how far it travels per notch with shift held.
        let [<Literal>] Eye3dPitchMaximum = 1.55f // the most the 3d eye pitches up or down as it orbits, in radians, short of upside-down.
        let [<Literal>] Eye3dDragDistanceMinimum = 0.1f // the least distance from the 3d eye to its pivot that 3d panning goes by.
        let [<Literal>] ImGuiIniFilePath = "imgui.ini"
        let [<Literal>] StateFilePath = "Nu.Gaia.State.txt"
        let [<Literal>] InteractiveInputFilePath = "input.fsx"
        let [<Literal>] McpSettingsFilePath = "Nu.Gaia.Mcp.txt"
        let [<Literal>] McpPortDefault = 8800
        let [<Literal>] McpPath = "/mcp"
        let [<Literal>] McpSessionIdHeader = "Mcp-Session-Id"
        let [<Literal>] McpProtocolVersionHeader = "MCP-Protocol-Version"
        let [<Literal>] McpSessionlessProtocolVersion = "2026-07-28" // the first mcp revision without sessions or handshake.
        let [<Literal>] McpFrameBudget = 0.004 // how many seconds of a frame mcp tool calls may take.
        let [<Literal>] McpCallTimeout = 120.0 // the seconds an mcp tool call may take over frames before failing.
        let [<Literal>] McpResultCharactersMax = 20000 // small enough to fit an agent's context comfortably.
        let [<Literal>] McpActivityCapacity = 200
        let [<Literal>] McpPageLines = 200 // how many lines a listing mcp tool gives before paging.
        let [<Literal>] McpValueCharactersMax = 300 // how much of a property value get_simulant gives before cutting.
        let [<Literal>] McpFpsFrames = 60 // how many frames get_metrics measures the frame rate over.
        let [<Literal>] McpImportBytesMax = 268435456L // how much import_asset takes, side files included, at 256 MiB.
        let [<Literal>] McpImportSideFilesMax = 256 // how many side files, such as textures, import_asset takes with a model.
        let [<Uniform>] McpImportSideExtensionsExcluded = [".nuag"] // asset graphs, which say how assets are built and loaded.
        let [<Literal>] McpTerrainMapValuesMax = 4096 // how many values get_terrain_map gives of a region or grid.
        let [<Literal>] McpTerrainMapViewSizeDefault = 512 // the most pixels across view_terrain_map's image is by default.
        let [<Literal>] TerrainMapFalloffDefault = 0.5f // the fraction of a terrain map edit's mask over which it fades in.
        let [<Literal>] TerrainMapNoiseOctavesDefault = 4 // how many octaves a terrain map's noise edit has by default.
        let [<Literal>] TerrainMapReliefAmbient = 0.35f // the least brightness of a terrain map view's relief shading.
        let [<Literal>] TerrainMapReliefShadeMax = 1.3f // the most brightness of a terrain map view's relief shading.
        let [<Literal>] ChatAgentCommandDefault = "npx -y @agentclientprotocol/claude-agent-acp" // as Unreal uses.
        let [<Literal>] ChatAgentSignInArguments = " --cli auth login --claudeai" // a Claude subscription sign-in.
        let [<Literal>] ChatAgentErrorLinesMax = 20 // how many of the agent's last error lines a failure shows.
        let [<Literal>] ChatMcpServerName = "gaia" // the name the agent knows Gaia's mcp server by.
        let [<Uniform>] ChatServerPresets = [("Meshy", "https://mcp.meshy.ai/mcp")] // servers chat offers to add by name.
        let [<Literal>] SecretProtectedPrefix = "protected:" // marks a secret protected for the user where the os allows.
        let [<Literal>] ChatOpusModel = "claude-opus-5-5"
        let [<Literal>] ChatEffortDefault = "high"
        let [<Uniform>] ChatProvidersDefault =
            [{ ProviderName = "Claude Code"
               ProviderCli = "claude"
               ProviderTransport = Adapter ("claude-agent-acp", "CLAUDE_CODE_EXECUTABLE")
               ProviderGuide = "https://code.claude.com/docs/en/setup"
               ProviderLogin = ["auth"; "login"]
               ProviderStatus = ["auth"; "status"]
               DefaultModel = ChatOpusModel }
             { ProviderName = "Codex"
               ProviderCli = "codex"
               ProviderTransport = Adapter ("codex-acp", "CODEX_PATH")
               ProviderGuide = "https://developers.openai.com/codex/cli/"
               ProviderLogin = ["login"]
               ProviderStatus = ["login"; "status"]
               DefaultModel = "gpt-6.3-astra" }
             { ProviderName = "Antigravity"
               ProviderCli = "agy"
               ProviderTransport = Native ["acp"]
               ProviderGuide = "https://antigravity.google/docs/getting-started/?tab=cli"
               ProviderLogin = ["login"]
               ProviderStatus = ["login"; "--status"]
               DefaultModel = "gemini-4-neon" }]
        let [<Literal>] ChatApiModelDefault = ChatOpusModel
        let [<Uniform>] ChatApiModels = [|ChatOpusModel; "claude-sonnet-5-5"; "claude-haiku-5-5"|]
        let [<Literal>] ChatApiUrlDefault = "https://api.anthropic.com" // ANTHROPIC_BASE_URL overrides it, as in the SDKs.
        let [<Literal>] ChatApiVersion = "2023-06-01"
        let [<Literal>] ChatTokensMax = 16000 // the most tokens a reply in the chat may take.
        let [<Literal>] ChatRoundsMax = 50 // the most rounds of tool calls one message in the chat may lead to.
        let [<Literal>] ChatClientName = "Gaia Chat" // the name the chat's tool calls show under in the Mcp window.
        let [<Literal>] ChatToolResultCharactersMax = 400 // how much of a tool result the chat's transcript shows.
        let [<Literal>] McpInstructions =
            "Nu Gaia is the editor of the Nu Game Engine, running a game project's world. Simulants are addressed " +
            "by slash-separated names, as Screen/Group/Entity/Child, the form Gaia's Copy Address gives. Property " +
            "values are Nu symbolic text, the format of .nugroup files and Gaia's property editor, such as [1 2 3] " +
            "for a Vector3 or \"Text\" for a string; get_property shows any value's format. Units are meters and " +
            "radians. Each tool call that changes the world is one undo step in Gaia. When a change turns out " +
            "wrong, undo it and try again rather than stacking corrective changes on top, so the user's undo " +
            "history stays clean. Entities that an ImSim or MMCC game declares in code are rewritten from that code " +
            "each advancing frame, so editing them lasts only while time is halted. Respect a scene's use of entity " +
            "propagation: when entities propagate from a source, as list_propagation_sources shows, change the " +
            "source and propagate it rather than editing each target, create further instances with " +
            "create_propagated_entity rather than plain copies, and keep changes made to one target only to what " +
            "makes it differ. Viewport positions are in the window's pixels from its top left, as the mouse " +
            "position is. To shape terrain, open its maps with open_terrain_map, edit them in memory with " +
            "edit_terrain_map, check them with view_terrain_map, then write them with apply_terrain_maps."
        let [<Literal>] ChatInstructions =
            "You are Claude, in the Chat window of Gaia, beside the user at the editor. Use Gaia's tools to inspect and " +
            "change the project as the user asks, and capture the viewport to check visual work. Keep replies short. " +
            McpInstructions
        let [<Uniform>] EventFilter =
            NotAny
                [Pattern (Rexpr "PreUpdate", [])
                 Pattern (Rexpr "Update", [])
                 Pattern (Rexpr "PostUpdate", [])
                 Pattern (Rexpr "Render", [])
                 Pattern (Rexpr "Change", [])
                 Pattern (Rexpr "Integration", [])
                 Pattern (Rexpr "BodyTransform", [])
                 Pattern (Rexpr "Mouse/Move", [])]
        let [<Literal>] NonePick =
            "\"None\""
        let [<Literal>] BuildName =
#if DEBUG
            "Debug"
#else
            "Release"
#endif
// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.IO
open System.Threading
open NUnit.Framework
open Nu.Gaia

/// Chat and the child process environment are shared within the test host.
[<NonParallelizable>]
module GaiaChatTests =

    let private extension = if OperatingSystem.IsWindows () then ".exe" else ""
    let private fixture = Path.Combine (AppContext.BaseDirectory, "Nu.Tests" + extension)
    let mutable private SettingsPath = ""

    let private setPath key value =
        GaiaMcp.getSettings () |> GaiaChatProvider.withExecutableOverride key value |> GaiaMcp.setSettings

    let private waitUntil predicate =
        let deadline = DateTime.UtcNow.AddSeconds 20.
        while not (predicate ()) && DateTime.UtcNow < deadline do Thread.Sleep 20
        Assert.IsTrue (predicate (), "Timed out")

    let private sendVia text provider launch =
        let endpoint = "http://127.0.0.1:1/mcp"
        if not (GaiaChat.trySendViaAgent text provider launch Environment.CurrentDirectory endpoint "test" []) then
            Assert.Fail "Turn was not accepted"

    let private sendCommand text provider mode =
        sendVia text provider (DirectCommand (fixture, ["--agent"; mode], []))

    let private send text provider =
        sendCommand text provider "normal"

    let private entries () = GaiaChat.getEntries () |> Array.map (fun e -> e.ChatEntryText)

    [<SetUp>]
    let setUp () =
        SettingsPath <- Path.Combine (Path.GetTempPath (), "gaia-" + Guid.NewGuid().ToString "N" + ".txt")
        GaiaMcp.loadSettings SettingsPath

    [<TearDown>]
    let tearDown () =
        GaiaChat.stop ()
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        GaiaChat.clear ()
        GaiaChat.setAgentReadTools []
        for provider in Constants.Gaia.ChatProvidersDefault do
            GaiaChat.setAgentChoice provider.ProviderName ChatSetting.Model provider.DefaultModel
            GaiaChat.setAgentChoice provider.ProviderName ChatSetting.Effort Constants.Gaia.ChatEffortDefault
        File.Delete SettingsPath

    [<Test>]
    let ``Chat settings save and clear executable overrides without changing other preferences.`` () =
        let original = { McpSettings.defaultSettings with ChatViaApi = true; ChatModel = "claude-sonnet-5-5" }
        GaiaMcp.setSettings original
        let path = Path.Combine (Path.GetTempPath (), "custom cli")
        setPath "codex" path
        setPath "codex-acp" (path + "-acp")
        GaiaMcp.loadSettings SettingsPath
        Assert.Equal (path, GaiaChatProvider.getExecutableOverride "codex")
        Assert.Equal (path + "-acp", GaiaChatProvider.getExecutableOverride "codex-acp")
        setPath "codex" " "
        setPath "codex-acp" ""
        GaiaMcp.loadSettings SettingsPath
        Assert.Equal (original, GaiaMcp.getSettings ())

    [<Test>]
    let ``External client setup commands use the configured MCP port.`` () =
        GaiaMcp.setSettings { McpSettings.defaultSettings with Port = 9876 }
        let url = GaiaMcp.getUrl ()
        Assert.Equal ("http://localhost:9876/mcp", url)
        let expected =
            [("Claude Code", "claude mcp add --transport http nu-gaia " + url)
             ("Codex", "codex mcp add nu-gaia --url " + url)
             ("Antigravity", "agy mcp add --type http nu-gaia " + url)]
        Assert.Equal (expected, GaiaMcp.getClientCommands url)

    [<Test>]
    let ``The provider suffix shows only the spaced name of a setup case.`` () =
        let cases =
            [(Conversation, "")
             (MissingApiKey, " (Missing Api Key)")
             (MissingExecutable ("instructions", "link"), " (Missing Executable)")
             (MissingAdapter ("adapter", "script", None), " (Missing Adapter)")
             (CheckingLogin, " (Checking Login)")
             (SignInRequired, " (Sign In Required)")
             (LoginUnknown, " (Login Unknown)")]
        for (page, suffix) in cases do
            Assert.Equal (suffix, page.ProviderSuffix)

    [<Test>]
    let ``Only the selected provider can change the setup page.`` () =
        // Only the active selection can act on a completed check.
        let missing = ChatSetup.selectApi false ChatSetup.empty
        Assert.AreEqual (MissingApiKey, ChatSetup.getPage missing, "Missing API key not shown")
        let ready = ChatSetup.selectApi true missing
        Assert.AreEqual (Conversation, ChatSetup.getPage ready, "API key did not recover")
        let late = System.Threading.Tasks.TaskCompletionSource<AgentLoginStatus> ()
        let checking = ChatSetup.checkFailure late.Task ready
        let switched = ChatSetup.selectApi true checking
        late.SetResult LoginSignedOut
        if ChatSetup.getPage (ChatSetup.poll switched) <> Conversation then
            Assert.Fail "A stale probe changed the new provider"
        let check result =
            let probe = System.Threading.Tasks.Task.FromResult result
            ChatSetup.poll (ChatSetup.checkFailure probe ready)
        for result in [LoginUnavailable; LoginReady] do
            Assert.AreEqual (Conversation, ChatSetup.getPage (check result), "Incorrect failure recovery page")
        let signedOut = check LoginSignedOut
        Assert.AreEqual (SignInRequired, ChatSetup.getPage signedOut, "Missed sign-out")
        if ChatSetup.getPage (ChatSetup.recheck signedOut) <> CheckingLogin then
            Assert.Fail "Recheck exposed chat before readiness"
        let retry = ChatSetup.applyPaths [] signedOut
        Assert.AreEqual (CheckingLogin, ChatSetup.getPage retry, "Applying unchanged paths should retry sign-in during setup")

    [<Test>]
    let ``Each agent starts with Gaia's default model and effort.`` () =
        let preferences =
            [("Claude Code", "claude-opus-5-5")
             ("Codex", "gpt-6.3-astra")
             ("Antigravity", "gemini-4-neon")]
        for (provider, model) in preferences do
            if GaiaChat.getAgentChoices provider <> (model, "high") then
                Assert.Fail ("Incorrect initial preferences for " + provider)

    [<Test>]
    let ``Sign-in uses the selected executable even when its path contains spaces.`` () =
        let clients = [("Codex", "codex", " login"); ("Claude Code", "claude", " auth login")
                       ("Antigravity", "agy", " login")]
        for (provider, cli, arguments) in clients do
            Assert.Equal (cli + arguments, GaiaChatProvider.signInCommand provider "")
            let path = Path.Combine (Path.GetTempPath (), "custom path", cli + extension)
            setPath cli path
            let quoted =
                if OperatingSystem.IsWindows () then "& '" + path.Replace ("'", "''") + "'"
                else "'" + path.Replace ("'", "'\"'\"'") + "'"
            Assert.Equal (quoted + arguments, GaiaChatProvider.signInCommand provider "")

    [<Test>]
    let ``Terminal discovery prefers a monitored installer where available.`` () =
        if OperatingSystem.IsLinux () then
            let dir = Directory.CreateTempSubdirectory "gaia-terminals-"
            let oldPath = Environment.GetEnvironmentVariable "PATH"
            try
                Environment.SetEnvironmentVariable ("PATH", dir.FullName)
                let install name =
                    let path = Path.Combine (dir.FullName, name)
                    File.Copy (fixture, path)
                    path
                let fallback = install "x-terminal-emulator"
                let monitored = install "gnome-terminal"
                let selected = Option.get (GaiaChatProvider.tryFindTerminal ())
                Assert.Equal (monitored, selected.TerminalPath)
                Assert.Equal (["--wait"; "--"], selected.TerminalArguments)
                Assert.IsTrue selected.WaitForExit
                File.Delete monitored
                let selected = Option.get (GaiaChatProvider.tryFindTerminal ())
                Assert.Equal (fallback, selected.TerminalPath)
                Assert.Equal (["-e"], selected.TerminalArguments)
                Assert.IsFalse selected.WaitForExit
            finally
                Environment.SetEnvironmentVariable ("PATH", oldPath)
                dir.Delete true
        else Assert.Equal (None, GaiaChatProvider.tryFindTerminal ())

    [<Test>]
    let ``Adapter installation offers only the adapter package or manual setup.`` () =
        let dir = Directory.CreateTempSubdirectory "gaia adapter "
        let oldData = Environment.GetEnvironmentVariable "XDG_DATA_HOME"
        try
            Environment.SetEnvironmentVariable ("XDG_DATA_HOME", dir.FullName)
            for (adapter, monitored) in [("codex-acp", true); ("claude-agent-acp", false)] do
                let output = Path.Combine (dir.FullName, adapter)
                let terminal : GaiaChatProvider.Terminal =
                    { TerminalPath = fixture
                      TerminalArguments = ["--terminal"; output]
                      WaitForExit = monitored }
                let result = GaiaChatProvider.installAdapter terminal adapter
                if OperatingSystem.IsWindows () then
                    Assert.IsTrue (Result.isError result)
                    Assert.IsFalse (File.Exists output)
                else
                    let completionOpt = Result.defaultWith failwith result
                    Assert.Equal (monitored, Option.isSome completionOpt)
                    for completion in Option.toList completionOpt do
                        Assert.IsTrue (completion.GetAwaiter().GetResult ())
                    waitUntil (fun () -> File.Exists output)
                    let args = File.ReadAllLines output
                    Assert.Equal (3, args.Length)
                    Assert.Equal ([|"/bin/sh"; "-c"|], args[0..1])
                    let prefix = Path.Combine (dir.Name, "Nu", "Gaia", "agent-tools")
                    Assert.That (args[2], Does.StartWith "npm install -g --prefix '")
                    Assert.That (args[2], Does.EndWith (prefix + "' @agentclientprotocol/" + adapter))
                    Assert.That (args[2], Does.Not.Contain " login")
        finally
            Environment.SetEnvironmentVariable ("XDG_DATA_HOME", oldData)
            dir.Delete true

    [<Test>]
    let ``Sign-in checks distinguish unsupported clients and timeouts from sign-out.`` () =
        let marker = SettingsPath + ".marker"
        let oldMarker = Environment.GetEnvironmentVariable "GAIA_LOGIN_FIXTURE_MARKER"
        let oldMode = Environment.GetEnvironmentVariable "GAIA_LOGIN_FIXTURE_MODE"
        let check provider mode =
            Environment.SetEnvironmentVariable ("GAIA_LOGIN_FIXTURE_MODE", mode)
            let status = GaiaChatProvider.checkLoginStatusWithExecutable provider fixture
            status.GetAwaiter().GetResult ()
        try
            Environment.SetEnvironmentVariable ("GAIA_LOGIN_FIXTURE_MARKER", marker)
            for provider in ["Codex"; "Antigravity"; "Claude Code"] do
                Assert.Equal (LoginReady, check provider "ready")
                Assert.Equal (LoginSignedOut, check provider "signedout")
                Assert.Equal (LoginReady, check provider "ready")
                Assert.Equal (LoginUnavailable, check provider "failure")
                Assert.Equal (LoginUnavailable, check provider "old")
            Assert.IsFalse (File.Exists marker, "Unsupported status command was invoked")
            Assert.Equal (LoginUnavailable, check "Codex" "timeout")
        finally
            Environment.SetEnvironmentVariable ("GAIA_LOGIN_FIXTURE_MODE", oldMode)
            Environment.SetEnvironmentVariable ("GAIA_LOGIN_FIXTURE_MARKER", oldMarker)
            File.Delete marker

    [<Test>]
    let ``A failed turn checks sign-in once and cancellation does not trigger a check.`` () =
        for provider in ["Codex"; "Antigravity"; "Claude Code"] do
            GaiaChat.clear ()
            send " success " provider
            waitUntil (fun () -> not (GaiaChat.getBusy ()))
            Assert.Equal (Some (AgentReplied " success "), GaiaChat.tryTakeAgentResult ())
            Assert.That (entries (), Does.Contain "reply: success")
            Assert.Equal (None, GaiaChat.tryTakeAgentResult ())
            send "fail" provider
            waitUntil (fun () -> not (GaiaChat.getBusy ()))
            if GaiaChat.tryTakeAgentResult () <> Some (AgentFailed provider) ||
               GaiaChat.tryTakeAgentResult () <> None then
                Assert.Fail "Failure did not request exactly one login check"
            if not (entries () |> Array.exists (fun entry -> entry.Contains "network unavailable")) then
                Assert.Fail "Non-auth error was lost"
            Assert.Equal (1, entries () |> Array.filter ((=) "fail") |> Array.length)
            send "wait" provider
            waitUntil (fun () -> entries () |> Array.contains "waiting")
            GaiaChat.stop ()
            waitUntil (fun () -> not (GaiaChat.getBusy ()))
            if GaiaChat.tryTakeAgentResult () <> None then
                Assert.Fail "Cancellation requested a login check"
            GaiaChat.clear ()
            Assert.Equal (None, GaiaChat.tryTakeAgentResult ())

    [<Test>]
    let ``Executable lookup respects explicit paths and excludes the project from PATH.`` () =
        let root = Path.GetTempPath ()
        let name = "codex" + extension
        let custom = Path.Combine (root, "path with spaces", name)
        let bin = Path.Combine (root, "bin")
        let standard = Path.Combine (bin, name)
        let exists path = path = custom || path = standard
        let resolve path = GaiaChatProvider.resolveExecutableWith exists ["."; bin] [extension] "codex" path
        Assert.Equal (Ok custom, resolve custom)
        Assert.IsTrue (Result.isError (resolve (Path.Combine ("relative", name))))
        Assert.IsTrue (Result.isError (resolve (Path.Combine (root, "bad", name))))
        Assert.Equal (Ok standard, resolve "")
        let relative = GaiaChatProvider.resolveExecutableWith (fun _ -> true) ["."] [extension] "codex" ""
        Assert.Equal (Error GaiaChatProvider.Missing, relative)
        let project = Path.Combine (root, "project")
        Assert.IsFalse (GaiaChatProvider.executablePathOutsideProject project (Path.Combine (project, "bin")))
        Assert.IsTrue (GaiaChatProvider.executablePathOutsideProject project (Path.Combine (root, "project-other")))
        if OperatingSystem.IsWindows () then
            for suffix in [".cmd"; ".bat"] do
                let script = Path.Combine (bin, "codex" + suffix)
                let result = GaiaChatProvider.resolveExecutableWith (fun _ -> true) [] [] "codex" script
                Assert.IsTrue (Result.isError result, "Windows command script accepted")
        else
            let scratch = Path.Combine (Path.GetTempPath (), "gaia-path-regression-" + Guid.NewGuid().ToString "N")
            let project = Path.Combine (scratch, "project")
            let binaryDir = Path.Combine (project, "bin")
            let alias = Path.Combine (scratch, "alias")
            Directory.CreateDirectory binaryDir |> ignore
            let binary = Path.Combine (binaryDir, "gaia-test-executable")
            File.WriteAllText (binary, "test")
            File.SetUnixFileMode (binary, UnixFileMode.UserRead ||| UnixFileMode.UserExecute)
            Directory.CreateSymbolicLink (alias, project) |> ignore
            let originalPath = Environment.GetEnvironmentVariable "PATH"
            try
                GaiaChatProvider.setExecutableProjectRoot project
                Environment.SetEnvironmentVariable ("PATH", Path.Combine (alias, "bin"))
                if Result.isOk (GaiaChatProvider.resolveExecutable "gaia-test-executable") then
                    Assert.Fail "Project executable trusted through a parent symlink"
            finally
                Environment.SetEnvironmentVariable ("PATH", originalPath)
                GaiaChatProvider.setExecutableProjectRoot ""
                Directory.Delete (scratch, true)

    [<Test>]
    let ``Only providers with a missing adapter offer installation.`` () =
        let prepare provider command names =
            let exists name = List.contains name names
            let resolve name = if exists name then Ok name else Error GaiaChatProvider.Missing
            GaiaChatProvider.prepareWith resolve exists provider command
        let expectManual (fragment : string) result =
            match result with
            | Error (ManualSetup (text, _)) when text.Contains fragment -> ()
            | _ -> failwith ("Missing manual setup for " + fragment)
        let custom = "custom-agent --flag"
        if prepare "Claude Code" custom ["custom-agent"] <> Ok (CustomCommand custom) then
            Assert.Fail "Custom command required Node"
        prepare "Claude Code" custom [] |> expectManual "custom-agent"
        let adapters =
            [("Codex", "codex", "codex-acp")
             ("Claude Code", "claude", "claude-agent-acp")]
        for (provider, cli, adapter) in adapters do
            prepare provider "" [] |> expectManual cli
            if OperatingSystem.IsWindows () then
                prepare provider "" [cli; "node"; "npm"] |> expectManual "official instructions"
            else
                prepare provider "" [cli] |> expectManual "Node.js"
                if prepare provider "" [cli; "node"; "npm"] <> Error (InstallAdapter adapter) then
                    Assert.Fail "Adapter install missing"
            Assert.IsFalse (Result.isError (prepare provider "" [cli; adapter]), "Ready adapter required Node or npm")
            let invalid _ = Error (GaiaChatProvider.Invalid "Fix path")
            GaiaChatProvider.prepareWith invalid (fun _ -> true) provider ""
            |> expectManual "Fix path"
        prepare "Antigravity" "" [] |> expectManual "agy"
        if prepare "Antigravity" "" ["agy"] <> Ok (DirectCommand ("agy", ["acp"], [])) then
            Assert.Fail "Native ACP launch failed"
        Assert.IsFalse (Result.isOk (GaiaChatProvider.adapterScript "unknown"), "Unknown install target accepted")
        Assert.Equal (None, GaiaChat.tryTakeAgentResult ())

    [<Test>]
    let ``The composer uses the same next-turn choices before and after discovery.`` () =
        let settings = { McpSettings.defaultSettings with ChatViaApi = false }
        let choices () = GaiaChat.getChatChoices "Codex" settings
        let initial = choices ()
        Assert.AreEqual ([|ChatSetting.Model; ChatSetting.Effort|], initial |> Array.map (fun choice -> choice.Setting))
        for choice in initial do
            Assert.Equal (choice.DefaultValue, choice.Requested)
            Assert.Equal (choice.Requested, Array.exactlyOne choice.Options)
        GaiaChat.setAgentChoice "Codex" ChatSetting.Effort "low"
        Assert.AreEqual ([|"high"; "low"|], (choices ()).[1].Options)
        send "first" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let effort = (choices ()).[1]
        Assert.AreEqual ([|"low"; "medium"; "high"|], effort.Options)
        Assert.Equal ("low", effort.Requested)
        let api = { settings with ChatViaApi = true; ChatModel = "claude-sonnet-5-5" }
        let model = GaiaChat.getChatChoices "Codex" api |> Array.exactlyOne
        Assert.Equal (ChatSetting.Model, model.Setting)
        Assert.Equal (api.ChatModel, model.Requested)

    [<Test>]
    let ``A provider substitution labels the reply without replacing the next request.`` () =
        sendCommand "substitution" "Codex" "substitute"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let reply = GaiaChat.getEntries () |> Array.last
        Assert.Equal (ChatAssistant ("other", "medium"), reply.ChatEntryKind)
        Assert.Equal (("gpt-6.3-astra", "high"), GaiaChat.getAgentChoices "Codex")

    [<Test>]
    let ``Replies keep confirmed settings when the next turn changes or falls back.`` () =
        let replies () =
            GaiaChat.getEntries ()
            |> Array.choose (fun entry ->
                match entry.ChatEntryKind with
                | ChatAssistant (model, effort) -> Some (model, effort, entry.ChatEntryText)
                | _ -> None)
        send "first" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        Assert.IsTrue ((entries () |> Array.exists ((=) "reply: first")), "First reply missing")
        let (models, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (efforts, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        Assert.Equal ("gpt-6.3-astra", model)
        Assert.Equal ("high", effort)
        Assert.That (models, Does.Contain model)
        Assert.That (efforts, Does.Contain effort)
        GaiaChat.setAgentChoice "Codex" ChatSetting.Model "other"
        GaiaChat.setAgentChoice "Codex" ChatSetting.Effort "low"
        Assert.Equal (("other", "low"), GaiaChat.getAgentChoices "Codex")
        let first = ("gpt-6.3-astra", "high", "reply: first")
        Assert.Equal (first, Array.exactlyOne (replies ()))
        send "manual" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (_, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        Assert.Equal (("other", "low"), (model, effort))
        Assert.AreEqual ([|first; ("other", "low", "reply: manual")|], replies ())
        GaiaChat.setAgentChoice "Codex" ChatSetting.Model "missing-model"
        GaiaChat.setAgentChoice "Codex" ChatSetting.Effort "missing-effort"
        send "fallback" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (_, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        if model <> "other" || effort <> "medium" ||
           not (entries () |> Array.exists (fun text -> text.Contains "unavailable")) then
            Assert.Fail "Unavailable choice or provider default did not fall back"
        Assert.Equal (("other", "medium", "reply: fallback"), Array.last (replies ()))
        GaiaChat.setAgentChoice "Codex" ChatSetting.Model "bad-confirm"
        GaiaChat.setAgentChoice "Codex" ChatSetting.Effort "high"
        send "unconfirmed" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        Assert.AreEqual ("", model, "Unconfirmed model was displayed as active")
        Assert.Equal (("", "", "reply: unconfirmed"), Array.last (replies ()))
        GaiaChat.setAgentChoice "Codex" ChatSetting.Model "other"
        send "confirmed again" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        Assert.AreEqual ("other", model, "Confirmed model did not recover")
        Assert.Equal (("other", "high", "reply: confirmed again"), Array.last (replies ()))
        Assert.Equal (first, Array.head (replies ()))

    [<Test>]
    let ``Automatic permission applies only to enabled read-only Gaia tools for one call.`` () =
        GaiaChat.setAgentReadTools ["get_editor_state"]
        if not (GaiaChat.canAutoAllowAgentTool "mcp__gaia__get_editor_state") then
            Assert.Fail "Known read tool was not recognised"
        let disallowed =
            ["mcp__gaia__set_property"; "mcp__gaia__get_editor_state_extra"
             "mcp__other__get_editor_state"; "call_mcp_tool"; "shell"]
        for name in disallowed do
            if GaiaChat.canAutoAllowAgentTool name then Assert.Fail ("Unexpected permission: " + name)
        let identity (raw : string) = GaiaChat.getAgentPermissionToolName (System.Text.Json.Nodes.JsonNode.Parse raw) ""
        let good = """{"name":"call_mcp_tool","kind":"execute","rawInput":{"ServerName":"gaia","ToolName":"get_editor_state","Arguments":{}}}"""
        let lookalike = """{"name":"call_mcp_tool","kind":"execute","rawInput":{"ServerName":"gaia-other","ToolName":"get_editor_state","Arguments":{}}}"""
        let shell = """{"name":"shell","kind":"execute","title":"MCP Tool get_editor_state","rawInput":{"ServerName":"gaia","ToolName":"get_editor_state","Arguments":{}}}"""
        Assert.IsTrue (GaiaChat.canAutoAllowAgentTool (identity good), "Structured Gaia read was not recognised")
        let malformed = """{"name":"call_mcp_tool","kind":"execute","rawInput":"bad"}"""
        let misleading = """{"name":"call_mcp_tool","kind":"execute","title":"MCP Tool get_editor_state"}"""
        for raw in [lookalike; shell; malformed; misleading] do
            Assert.IsFalse (GaiaChat.canAutoAllowAgentTool (identity raw), "Ambiguous request was allowed")
        let once = [|("yes", "Allow once", "allow_once")|]
        let always = [|("yes", "Allow always", "allow_always")|]
        if Option.isNone (GaiaChat.tryAutoAllowAgentTool "mcp__gaia__get_editor_state" once) then
            Assert.Fail "Allow once missing"
        if Option.isSome (GaiaChat.tryAutoAllowAgentTool "mcp__gaia__get_editor_state" always) then
            Assert.Fail "Allowed without allow once"
        let settings = GaiaMcp.getSettings ()
        GaiaMcp.setSettings { settings with ToolsDisabled = Set.singleton "get_editor_state" }
        Assert.IsFalse (GaiaChat.canAutoAllowAgentTool "mcp__gaia__get_editor_state", "Allowed disabled tool")
        GaiaMcp.setSettings { settings with ReadEnabled = false }
        Assert.IsFalse (GaiaChat.canAutoAllowAgentTool "mcp__gaia__get_editor_state", "Allowed while reads disabled")
        GaiaMcp.setSettings settings

    [<Test>]
    let ``A provider change discards the previous conversation and selects the new model.`` () =
        GaiaChat.clear ()
        Assert.AreEqual (0, (entries ()).Length, "Transcript survived provider switch")
        send "second" "Antigravity"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        Assert.IsTrue ((entries () |> Array.exists ((=) "reply: second")), "Second reply missing")
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (_, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        Assert.Equal (("gemini-4-neon", "high"), (model, effort))
        Assert.IsFalse ((entries () |> Array.exists (fun t -> t.Contains "first")), "Old conversation leaked")
        send "wait" "Antigravity"
        waitUntil (fun () -> entries () |> Array.contains "waiting")
        GaiaChat.stop ()
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        GaiaChat.clear ()
        Assert.AreEqual (0, (entries ()).Length, "Transcript survived cancellation and switch")
        send "third" "Codex"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        Assert.IsTrue ((entries () |> Array.exists ((=) "reply: third")), "Reply after cancellation missing")
        GaiaChat.clear ()
        send "mock Claude" "Claude Code"
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (_, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        if model <> "claude-opus-5-5" || effort <> "high" then
            Assert.Fail "Claude did not switch to Opus 5.5 at High"
        GaiaChat.clear ()
        let noOpus = "no-opus"
        sendCommand "without Opus" "Claude Code" noOpus
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        let (_, model) = GaiaChat.getAgentConfig ChatSetting.Model
        let (_, effort) = GaiaChat.getAgentConfig ChatSetting.Effort
        Assert.Equal (("other", "medium"), (model, effort))

    [<Test>]
    let ``An authentication error can be retried without losing the existing conversation.`` () =
        GaiaChat.clear ()
        let authCommand = "auth-once"
        sendCommand "signed out" "Codex" authCommand
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        Assert.IsTrue (entries () |> Array.exists (fun message -> message.Contains "authentication error"))
        if GaiaChat.tryTakeAgentResult () <> Some (AgentFailed "Codex") then
            Assert.Fail "Authentication failure did not request a status check"
        sendCommand "retry" "Codex" authCommand
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        if GaiaChat.tryTakeAgentResult () <> Some (AgentReplied "retry") || not (entries () |> Array.contains "reply: retry") then
            Assert.Fail "Sign-in recovery failed"
        GaiaChat.clear ()
        let promptAuthCommand = "prompt-auth-once"
        sendCommand "existing session" "Codex" promptAuthCommand
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        if GaiaChat.tryTakeAgentResult () <> Some (AgentFailed "Codex") || not (GaiaChat.getAgentSessionReady ()) then
            Assert.Fail "Session sign-in failure not surfaced"
        GaiaChatProvider.signInCommand "Codex" "" |> ignore
        Assert.IsTrue (GaiaChat.getAgentSessionReady (), "Sign-in guidance destroyed the session")
        sendCommand "session retry" "Codex" promptAuthCommand
        waitUntil (fun () -> not (GaiaChat.getBusy ()))
        if GaiaChat.tryTakeAgentResult () <> Some (AgentReplied "session retry") then
            Assert.Fail "Existing session did not recover"
        Assert.IsTrue ((entries () |> Array.exists ((=) "existing session")), "Recovery lost the transcript")

    [<Test>]
    let ``New conversations use the selected CLI and adapter paths.`` () =
        // Use two distinct paths to the same host so no copy of a running program needs to be removed.
        let alternate = Path.Combine (AppContext.BaseDirectory, ".", Path.GetFileName fixture)
        let originalPath = Environment.GetEnvironmentVariable "PATH"
        let clients =
            [("Codex", "codex", "codex-acp", "CODEX_PATH")
             ("Claude Code", "claude", "claude-agent-acp", "CLAUDE_CODE_EXECUTABLE")]
        try
            for (provider, cli, adapter, variable) in clients do
                setPath cli alternate
                setPath adapter fixture
                let update setup = ChatSetup.update (GaiaMcp.getSettings ()) provider Environment.CurrentDirectory None setup
                let mutable setup = update ChatSetup.empty
                waitUntil (fun () ->
                    setup <- update setup
                    ChatSetup.getPage setup <> CheckingLogin)
                Assert.Equal (Conversation, ChatSetup.getPage setup)
                let checkTurn expected =
                    let (launchOpt, _) = ChatSetup.prepareTurn provider "" setup
                    match launchOpt with
                    | Some (DirectCommand (path, [], environment)) when path = fixture ->
                        Assert.Equal ([(variable, expected)], environment)
                        sendVia "path" provider (DirectCommand (path, ["--agent"; variable], environment))
                        waitUntil (fun () -> not (GaiaChat.getBusy ()))
                        Assert.That (entries (), Does.Contain ("reply: " + expected))
                    | _ -> Assert.Fail "Expected the selected adapter"
                checkTurn alternate
                let previous = entries ()
                setup <- ChatSetup.applyPaths [(cli, " " + alternate + " ")] setup
                Assert.Equal (Conversation, ChatSetup.getPage setup)
                Assert.IsTrue (GaiaChat.getAgentSessionReady ())
                Assert.Equal (previous, entries ())
                setup <- ChatSetup.applyPaths [(cli, fixture)] setup
                Assert.Equal (CheckingLogin, ChatSetup.getPage setup)
                Assert.IsFalse (GaiaChat.getAgentSessionReady ())
                Assert.IsEmpty (entries ())
                setup <- update setup
                waitUntil (fun () ->
                    setup <- update setup
                    ChatSetup.getPage setup <> CheckingLogin)
                Assert.Equal (Conversation, ChatSetup.getPage setup)
                checkTurn fixture
                setup <- ChatSetup.applyPaths [(adapter, alternate)] setup
                Assert.Equal (CheckingLogin, ChatSetup.getPage setup)
                Assert.IsFalse (GaiaChat.getAgentSessionReady ())
                Assert.IsEmpty (entries ())
                Assert.Equal (alternate, GaiaChatProvider.getExecutableOverride adapter)
        finally
            Environment.SetEnvironmentVariable ("PATH", originalPath)
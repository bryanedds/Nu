// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks
open ModelContextProtocol.Protocol
open Prime
open Nu

/// The kind of an entry in the Gaia editor's chat transcript.
type ChatEntryKind =
    | ChatUser
    | ChatAssistant
    | ChatToolCall
    | ChatToolResult
    | ChatNote of ClientName : string // posted by an MCP client
    | ChatLimit // a reply cut short by a limit, which another message continues past
    | ChatError

/// An entry in the Gaia editor's chat transcript.
type ChatEntry =
    { ChatEntryIndex : int
      ChatEntryKind : ChatEntryKind
      ChatEntryTime : DateTimeOffset
      ChatEntryText : string }

/// A request from the Gaia editor's chat agent for the user's permission to use a tool.
type [<ReferenceEquality>] ChatPermission =
    { PermissionRequestId : JsonNode
      PermissionTitle : string
      PermissionOptions : (string * string * string) array } // the id, name and kind of each option

/// The Gaia editor's chat with Claude through the Anthropic API, whose tool calls run through the same queue and
/// rules as those of MCP clients. Its requests run on worker threads, sharing its state under a lock.
[<RequireQualifiedAccess>]
module GaiaChat =

    let private Lock = obj ()
    let private Entries = List<ChatEntry> ()
    let private Messages = List<JsonObject> () // the conversation as the API takes it
    let private NotesPending = List<string> () // notes posted by MCP clients, given with the user's next message
    let mutable private CancellationOpt = Option<CancellationTokenSource>.None
    let private Http = new HttpClient (Timeout = TimeSpan.FromMinutes 10.0)

    let private addEntry kind text =
        lock Lock (fun () ->
            Entries.Add
                { ChatEntryIndex = Entries.Count
                  ChatEntryKind = kind
                  ChatEntryTime = DateTimeOffset.Now
                  ChatEntryText = text })

    let private cut (text : string) =
        if text.Length > Constants.Gaia.ChatToolResultCharactersMax
        then text.Substring (0, Constants.Gaia.ChatToolResultCharactersMax) + " [...]"
        else text

    let private getString (node : JsonNode) (key : string) =
        match (if isNull node then null else node[key]) with
        | null -> ""
        | value -> if value.GetValueKind () = JsonValueKind.String then value.GetValue<string> () else value.ToJsonString ()

    let private tryGetMessageLast () =
        if Messages.Count > 0 then Some Messages[dec Messages.Count] else None

    let private getApiUrl () =
        let baseUrl =
            match Environment.GetEnvironmentVariable "ANTHROPIC_BASE_URL" with
            | null | "" -> Constants.Gaia.ChatApiUrlDefault
            | baseUrl -> baseUrl
        baseUrl.TrimEnd '/' + "/v1/messages"

    /// Answer any tool use left without results, as by a stopped or failed request, so the conversation stays valid.
    let private answerToolUsesUnanswered () =
        match tryGetMessageLast () with
        | Some message when getString message "role" = "assistant" ->
            let toolResults = JsonArray ()
            for block in message["content"].AsArray () do
                if getString block "type" = "tool_use" then
                    let toolResult = JsonObject ()
                    toolResult["type"] <- "tool_result"
                    toolResult["tool_use_id"] <- getString block "id"
                    toolResult["content"] <- "The call was stopped."
                    toolResult["is_error"] <- true
                    toolResults.Add toolResult
            if toolResults.Count > 0 then
                let message = JsonObject ()
                message["role"] <- "user"
                message["content"] <- toolResults
                Messages.Add message
        | Some _ | None -> ()

    /// Add content to the conversation as the user's, joining the user's last message when it's the last.
    let private addUserContent (blocks : JsonNode seq) =
        match tryGetMessageLast () with
        | Some message when getString message "role" = "user" ->
            let content = message["content"].AsArray ()
            for block in blocks do content.Add block
        | Some _ | None ->
            let message = JsonObject ()
            message["role"] <- "user"
            message["content"] <- JsonArray (Array.ofSeq blocks)
            Messages.Add message

    let private makeTextBlock (text : string) =
        let block = JsonObject ()
        block["type"] <- "text"
        block["text"] <- text
        block :> JsonNode

    let private makeToolResult (toolUseId : string) (result : CallToolResult) =
        let content = JsonArray ()
        for contentBlock in result.Content do
            match contentBlock with
            | :? TextContentBlock as text -> content.Add (makeTextBlock text.Text)
            | :? ImageContentBlock as image ->
                let source = JsonObject ()
                source["type"] <- "base64"
                source["media_type"] <- image.MimeType
                source["data"] <- Convert.ToBase64String (image.DecodedData.ToArray ())
                let block = JsonObject ()
                block["type"] <- "image"
                block["source"] <- source
                content.Add block
            | _ -> ()
        let toolResult = JsonObject ()
        toolResult["type"] <- "tool_result"
        toolResult["tool_use_id"] <- toolUseId
        toolResult["content"] <- content
        toolResult["is_error"] <- result.IsError.GetValueOrDefault false
        toolResult :> JsonNode

    let private runAsync (model : string) (apiKey : string) (tools : JsonArray) (cancellationToken : CancellationToken) =
        task {
            let mutable rounds = 0
            let mutable running = true
            while running do

                // request the next reply
                rounds <- inc rounds
                let body = JsonObject ()
                body["model"] <- model
                body["max_tokens"] <- Constants.Gaia.ChatTokensMax
                body["system"] <- Constants.Gaia.ChatInstructions
                body["tools"] <- tools.DeepClone ()
                body["messages"] <- lock Lock (fun () -> JsonArray [|for message in Messages do message.DeepClone ()|])
                use request = new HttpRequestMessage (HttpMethod.Post, getApiUrl ())
                request.Headers.Add ("x-api-key", apiKey)
                request.Headers.Add ("anthropic-version", Constants.Gaia.ChatApiVersion)
                request.Content <- new StringContent (body.ToJsonString (), Encoding.UTF8, "application/json")
                let! response = Http.SendAsync (request, cancellationToken)
                let! responseStr = response.Content.ReadAsStringAsync cancellationToken
                if response.IsSuccessStatusCode then

                    // note the reply, running its tool calls on the main thread in order
                    let reply = JsonNode.Parse responseStr
                    let content = reply["content"].AsArray ()
                    let message = JsonObject ()
                    message["role"] <- "assistant"
                    message["content"] <- content.DeepClone ()
                    lock Lock (fun () -> Messages.Add message)
                    let toolResults = List<JsonNode> ()
                    for block in content do
                        match getString block "type" with
                        | "text" -> addEntry ChatAssistant (getString block "text")
                        | "tool_use" ->
                            let toolName = getString block "name"
                            let inputStr = block["input"].ToJsonString ()
                            addEntry ChatToolCall (toolName + " " + inputStr)
                            let arguments = JsonSerializer.Deserialize<Dictionary<string, JsonElement>> inputStr
                            let! result = GaiaMcp.enqueueCall Constants.Gaia.ChatClientName toolName arguments cancellationToken
                            addEntry ChatToolResult ((if result.IsError.GetValueOrDefault false then "Failed: " else "") + cut (GaiaMcp.summarizeCallToolResult result))
                            toolResults.Add (makeToolResult (getString block "id") result)
                        | _ -> ()

                    // continue while tools were called or the reply was paused
                    let stopReason = getString reply "stop_reason"
                    if toolResults.Count > 0 then lock Lock (fun () -> addUserContent toolResults)
                    if stopReason = "max_tokens" then addEntry ChatLimit "The reply was cut at its token limit."
                    running <- (toolResults.Count > 0 || stopReason = "pause_turn")
                    if running && rounds >= Constants.Gaia.ChatRoundsMax then
                        addEntry ChatLimit ("Stopped after " + string rounds + " rounds of tool calls.")
                        running <- false

                // failure
                else
                    let errorStr =
                        try getString (JsonNode.Parse responseStr).["error"] "message"
                        with _ -> responseStr
                    addEntry ChatError ("The API refused the request (" + string (int response.StatusCode) + "): " + errorStr)
                    running <- false
        }

    (* Agent *)

    /// Note an error from a JSON-RPC response of the agent.
    exception private AgentError of Code : int * Text : string

    let private AgentAuthRequiredCode = -32000 // the code ACP gives to an auth_required error.
    let private AgentWriteLock = obj ()
    let private AgentResponses = Dictionary<int, TaskCompletionSource<JsonNode>> ()
    let private AgentToolNames = Dictionary<string, string> () // the tool names of the agent's tool calls, by id
    let private AgentPermissions = List<ChatPermission> ()
    let private AgentErrorLines = Queue<string> ()
    let mutable private AgentProcessOpt = Option<Diagnostics.Process>.None
    let mutable private AgentSessionIdOpt = Option<string>.None
    let mutable private AgentSessionServers : ChatServer list = [] // the services attached to the agent's session
    let mutable private AgentSessionEffortOpt = Option<string>.None // the effort level last set on the agent's session
    let mutable private AgentSessionLoadable = false // whether the agent can load a session from an earlier run
    let mutable private AgentReplaySuppressed = false // whether a loading session's replay is left out of the transcript
    let mutable private AgentRequestId = 0
    let mutable private AgentAuthRequired = false
    let mutable private AgentStarting = false // whether the agent's starting, which may first install it
    let mutable private AssistantAppending = false // whether agent text continues the last entry
    let mutable private UserAppending = false // whether replayed user text continues the last entry

    let private appendAssistantText (text : string) =
        lock Lock (fun () ->
            if AssistantAppending && Entries.Count > 0 && Entries[dec Entries.Count].ChatEntryKind = ChatAssistant then
                let entry = Entries[dec Entries.Count]
                Entries[dec Entries.Count] <- { entry with ChatEntryText = entry.ChatEntryText + text }
            else
                addEntry ChatAssistant text
                AssistantAppending <- true
            UserAppending <- false)

    let private appendUserText (text : string) =
        lock Lock (fun () ->
            if UserAppending && Entries.Count > 0 && Entries[dec Entries.Count].ChatEntryKind = ChatUser then
                let entry = Entries[dec Entries.Count]
                Entries[dec Entries.Count] <- { entry with ChatEntryText = entry.ChatEntryText + text }
            else
                addEntry ChatUser text
                UserAppending <- true
            AssistantAppending <- false)

    let private writeAgent (message : JsonObject) =
        match AgentProcessOpt with
        | Some agentProcess ->
            message["jsonrpc"] <- "2.0"
            lock AgentWriteLock (fun () ->
                agentProcess.StandardInput.WriteLine (message.ToJsonString ())
                agentProcess.StandardInput.Flush ())
        | None -> ()

    let private respondAgent (id : JsonNode) (result : JsonNode) =
        let message = JsonObject ()
        message["id"] <- id.DeepClone ()
        message["result"] <- result
        writeAgent message

    let private requestAgentAsync (methodName : string) (parameters : JsonObject) (cancellationToken : CancellationToken) =
        let completion = TaskCompletionSource<JsonNode> TaskCreationOptions.RunContinuationsAsynchronously
        let id = Interlocked.Increment &AgentRequestId
        lock AgentResponses (fun () -> AgentResponses[id] <- completion)
        cancellationToken.Register (fun () -> completion.TrySetCanceled () |> ignore<bool>) |> ignore<CancellationTokenRegistration>
        let message = JsonObject ()
        message["id"] <- id
        message["method"] <- methodName
        message["params"] <- parameters
        writeAgent message
        completion.Task

    let private notifyAgent (methodName : string) (parameters : JsonObject) =
        let message = JsonObject ()
        message["method"] <- methodName
        message["params"] <- parameters
        writeAgent message

    let private makeSelectedOutcome (optionId : string) =
        let outcome = JsonObject ()
        outcome["outcome"] <- "selected"
        outcome["optionId"] <- optionId
        let result = JsonObject ()
        result["outcome"] <- outcome
        result

    let private makeCancelledOutcome () =
        let outcome = JsonObject ()
        outcome["outcome"] <- "cancelled"
        let result = JsonObject ()
        result["outcome"] <- outcome
        result

    let private handleAgentUpdate (update : JsonNode) =
        if not AgentReplaySuppressed then
            match getString update "sessionUpdate" with
            | "user_message_chunk" -> // NOTE: only sent as a loading session replays its conversation.
                if getString update["content"] "type" = "text" then appendUserText (getString update["content"] "text")
            | "agent_message_chunk" ->
                if getString update["content"] "type" = "text" then appendAssistantText (getString update["content"] "text")
            | "tool_call" ->
                let toolCallId = getString update "toolCallId"
                let toolName = getString update "name"
                lock Lock (fun () -> AgentToolNames[toolCallId] <- toolName; AssistantAppending <- false)
                let title = getString update "title"
                addEntry ChatToolCall (if toolName.Length > 0 && toolName <> title then title + " (" + toolName + ")" else title)
            | "tool_call_update" ->
                match getString update "status" with
                | "completed" | "failed" as status ->
                    let texts =
                        match update["content"] with
                        | :? JsonArray as content ->
                            [for item in content do
                                if getString item "type" = "content" && getString item["content"] "type" = "text" then getString item["content"] "text"
                                elif getString item "type" = "diff" then "Edited " + getString item "path"]
                        | _ -> []
                    let summary = if texts.IsEmpty then "Done." else cut (String.join "\n" texts)
                    addEntry ChatToolResult ((if status = "failed" then "Failed: " else "") + summary)
                | _ -> ()
            | _ -> ()

    let private handleAgentPermission (id : JsonNode) (parameters : JsonNode) =
        let toolCall = parameters["toolCall"]
        let toolCallId = getString toolCall "toolCallId"
        let toolName =
            match getString toolCall "name" with
            | "" -> lock Lock (fun () -> match AgentToolNames.TryGetValue toolCallId with (true, name) -> name | (false, _) -> "")
            | name -> name
        let options =
            match parameters["options"] with
            | :? JsonArray as options -> [|for option in options do (getString option "optionId", getString option "name", getString option "kind")|]
            | _ -> [||]
        let allowOnceOpt = options |> Array.tryFind (fun (_, _, kind) -> kind = "allow_once")
        match allowOnceOpt with
        | Some (optionId, _, _) when toolName.StartsWith ("mcp__" + Constants.Gaia.ChatMcpServerName + "__") ->
            respondAgent id (makeSelectedOutcome optionId) // NOTE: Gaia's own tools need no asking.
        | Some _ | None ->
            let title = match getString toolCall "title" with "" -> toolName | title -> title
            lock Lock (fun () ->
                AgentPermissions.Add { PermissionRequestId = id.DeepClone (); PermissionTitle = title; PermissionOptions = options }
                AssistantAppending <- false)
            addEntry ChatToolCall ("Asks permission: " + title)

    let private handleAgentLine (line : string) =
        let message = try JsonNode.Parse line with _ -> null
        if notNull message then
            let id = message["id"]
            let methodName = getString message "method"
            if methodName.Length = 0 && notNull id then
                let completionOpt =
                    lock AgentResponses (fun () ->
                        let id = id.GetValue<int> ()
                        match AgentResponses.TryGetValue id with
                        | (true, completion) -> AgentResponses.Remove id |> ignore<bool>; Some completion
                        | (false, _) -> None)
                match completionOpt with
                | Some completion ->
                    match message["error"] with
                    | null -> completion.TrySetResult message["result"] |> ignore<bool>
                    | error -> completion.TrySetException (AgentError ((try error["code"].GetValue<int> () with _ -> 0), getString error "message")) |> ignore<bool>
                | None -> ()
            elif methodName = "session/update" then handleAgentUpdate (message["params"].["update"])
            elif methodName = "session/request_permission" && notNull id then handleAgentPermission id (message["params"])
            elif notNull id then
                let error = JsonObject ()
                error["code"] <- -32601
                error["message"] <- "Gaia doesn't serve " + methodName + "."
                let response = JsonObject ()
                response["id"] <- id.DeepClone ()
                response["error"] <- error
                writeAgent response

    let private closeAgent () =
        AgentStarting <- false
        match AgentProcessOpt with
        | Some agentProcess ->
            AgentProcessOpt <- None
            AgentSessionIdOpt <- None
            try if not agentProcess.HasExited then agentProcess.Kill true with _ -> ()
            agentProcess.Dispose ()
        | None -> ()
        let completions = lock AgentResponses (fun () -> let completions = Array.ofSeq AgentResponses.Values in AgentResponses.Clear (); completions)
        for completion in completions do completion.TrySetException (AgentError (0, "The agent exited.")) |> ignore<bool>
        lock Lock (fun () -> AgentPermissions.Clear ())

    let private startAgent (command : string) =
        let startInfo =
            if OperatingSystem.IsWindows ()
            then Diagnostics.ProcessStartInfo ("cmd.exe", "/c " + command)
            else Diagnostics.ProcessStartInfo ("/bin/sh", [|"-c"; command|])
        startInfo.UseShellExecute <- false
        startInfo.CreateNoWindow <- true
        startInfo.RedirectStandardInput <- true
        startInfo.RedirectStandardOutput <- true
        startInfo.RedirectStandardError <- true
        startInfo.StandardInputEncoding <- UTF8Encoding false
        startInfo.StandardOutputEncoding <- UTF8Encoding false
        startInfo.Environment.Remove "ANTHROPIC_API_KEY" |> ignore<bool> // NOTE: so it uses its sign-in.
        startInfo.Environment.Remove "ANTHROPIC_BASE_URL" |> ignore<bool>
        let agentProcess = Diagnostics.Process.Start startInfo
        AgentProcessOpt <- Some agentProcess
        let outputThread =
            Thread (ThreadStart (fun () ->
                let mutable reading = true
                while reading do
                    match (try agentProcess.StandardOutput.ReadLine () with _ -> null) with
                    | null -> reading <- false
                    | line -> handleAgentLine line
                if AgentProcessOpt = Some agentProcess then closeAgent ()))
        outputThread.Name <- "ChatAgentOutput"
        outputThread.IsBackground <- true
        outputThread.Start ()
        let errorThread =
            Thread (ThreadStart (fun () ->
                let mutable reading = true
                while reading do
                    match (try agentProcess.StandardError.ReadLine () with _ -> null) with
                    | null -> reading <- false
                    | line ->
                        lock AgentErrorLines (fun () ->
                            AgentErrorLines.Enqueue line
                            if AgentErrorLines.Count > Constants.Gaia.ChatAgentErrorLinesMax then AgentErrorLines.Dequeue () |> ignore<string>)))
        errorThread.Name <- "ChatAgentError"
        errorThread.IsBackground <- true
        errorThread.Start ()

    let private getAgentErrorStr () =
        lock AgentErrorLines (fun () -> String.join "\n" AgentErrorLines)

    /// Check that a chat server's name is one the agent can know it by, apart from Gaia's own server.
    let private getChatServerNameValid (name : string) =
        String.notEmpty name &&
        name <> Constants.Gaia.ChatMcpServerName &&
        Seq.forall (fun chr -> Char.IsLetterOrDigit chr || chr = '_' || chr = '-') name

    let private makeChatServerJson (server : ChatServer) : JsonNode =
        let key = GaiaMcp.unprotectSecret server.ServerKeyProtected
        let makeNameValue (name : string) (value : string) =
            let nameValue = JsonObject ()
            nameValue["name"] <- name
            nameValue["value"] <- value
            nameValue :> JsonNode
        let serverJson = JsonObject ()
        serverJson["name"] <- server.ChatServerName
        if server.Remote then
            serverJson["type"] <- "http"
            serverJson["url"] <- server.ServerTarget
            serverJson["headers"] <- JsonArray [|if String.notEmpty key then makeNameValue "Authorization" ("Bearer " + key)|]
        else // NOTE: run through the shell, as the agent is, so that commands such as npx resolve.
            serverJson["command"] <- if OperatingSystem.IsWindows () then "cmd.exe" else "/bin/sh"
            serverJson["args"] <- JsonArray [|for arg in (if OperatingSystem.IsWindows () then ["/c"; server.ServerTarget] else ["-c"; server.ServerTarget]) do JsonValue.Create arg :> JsonNode|]
            serverJson["env"] <- JsonArray [|if String.notEmpty key && String.notEmpty server.ServerKeyVariable then makeNameValue server.ServerKeyVariable key|]
        serverJson

    let private setSessionIdSaved (cwd : string) (sessionIdOpt : string option) =
        let settings = GaiaMcp.getSettings ()
        let sessions =
            match sessionIdOpt with
            | Some sessionId -> Map.add cwd sessionId settings.ChatAgentSessions
            | None -> Map.remove cwd settings.ChatAgentSessions
        if sessions <> settings.ChatAgentSessions then GaiaMcp.setSettings { settings with ChatAgentSessions = sessions }

    let private runAgentAsync command (cwd : string) (mcpUrl : string) (mcpToken : string) (servers : ChatServer list) (promptOpt : JsonArray option) (cancellationToken : CancellationToken) =
        task {

            // start the agent as needed
            if AgentProcessOpt.IsNone then
                lock AgentErrorLines (fun () -> AgentErrorLines.Clear ())
                AgentStarting <- true
                startAgent command
                let parameters = JsonObject ()
                parameters["protocolVersion"] <- 1
                parameters["clientCapabilities"] <- JsonNode.Parse """{"fs":{"readTextFile":false,"writeTextFile":false},"terminal":false}"""
                parameters["clientInfo"] <- JsonNode.Parse """{"name":"Nu Gaia","version":"1.0"}"""
                let! result = requestAgentAsync "initialize" parameters cancellationToken
                AgentSessionLoadable <- (try result["agentCapabilities"].["loadSession"].GetValue<bool> () with _ -> false)
                AgentStarting <- false

            // start a session with gaia's mcp server as needed, resuming the project's conversation from an earlier run
            // when the agent can, and otherwise starting a new one
            if AgentSessionIdOpt.IsNone then
                let header = JsonObject ()
                header["name"] <- "Authorization"
                header["value"] <- "Bearer " + mcpToken
                let server = JsonObject ()
                server["type"] <- "http"
                server["name"] <- Constants.Gaia.ChatMcpServerName
                server["url"] <- mcpUrl
                server["headers"] <- JsonArray [|header :> JsonNode|]
                let serversJson = JsonArray [|server :> JsonNode|]
                let sessionServers = List ()
                for chatServer in servers do
                    if String.IsNullOrWhiteSpace chatServer.ServerTarget then ()
                    elif not (getChatServerNameValid chatServer.ChatServerName) then
                        addEntry ChatError ("Left out the service '" + chatServer.ChatServerName + "', as its name must be letters, digits, _ or - and not '" + Constants.Gaia.ChatMcpServerName + "'.")
                    else
                        serversJson.Add (makeChatServerJson chatServer)
                        sessionServers.Add chatServer
                let! sessionIdLoadedOpt =
                    task {
                        match Map.tryFind cwd (GaiaMcp.getSettings ()).ChatAgentSessions with
                        | Some sessionId when AgentSessionLoadable ->

                            // load the session, its conversation replayed into the transcript unless the transcript
                            // already holds it, as when the agent restarts while Gaia runs
                            let parameters = JsonObject ()
                            parameters["sessionId"] <- sessionId
                            parameters["cwd"] <- cwd
                            parameters["mcpServers"] <- serversJson.DeepClone ()
                            lock Lock (fun () -> AgentReplaySuppressed <- Entries.Count > 0; AssistantAppending <- false; UserAppending <- false)
                            try try let! _ = requestAgentAsync "session/load" parameters cancellationToken
                                    return Some sessionId
                                with
                                | AgentError (code, message) when code <> AgentAuthRequiredCode ->
                                    addEntry ChatError ("Couldn't resume the previous conversation, so starting a new one: " + message)
                                    setSessionIdSaved cwd None
                                    return None
                            finally lock Lock (fun () -> AgentReplaySuppressed <- false; AssistantAppending <- false; UserAppending <- false)
                        | Some _ | None -> return None }
                match sessionIdLoadedOpt with
                | Some sessionId -> AgentSessionIdOpt <- Some sessionId
                | None ->
                    let parameters = JsonObject ()
                    parameters["cwd"] <- cwd
                    parameters["mcpServers"] <- serversJson
                    let! result = requestAgentAsync "session/new" parameters cancellationToken
                    let sessionId = getString result "sessionId"
                    AgentSessionIdOpt <- Some sessionId
                    setSessionIdSaved cwd (Some sessionId)
                AgentSessionServers <- List.ofSeq sessionServers
                AgentSessionEffortOpt <- None
                AgentAuthRequired <- false

            // prompt, the agent's updates arriving meanwhile, first setting the session's effort level when it's changed
            match promptOpt with
            | Some prompt ->
                let effortOpt = (GaiaMcp.getSettings ()).ChatAgentEffortOpt
                if effortOpt <> AgentSessionEffortOpt then
                    AgentSessionEffortOpt <- effortOpt // NOTE: set even if refused so that it isn't tried again each message.
                    let parameters = JsonObject ()
                    parameters["sessionId"] <- AgentSessionIdOpt.Value
                    parameters["configId"] <- "effort"
                    parameters["value"] <- Option.defaultValue "default" effortOpt
                    try let! _ = requestAgentAsync "session/set_config_option" parameters cancellationToken in ()
                    with AgentError (_, message) -> addEntry ChatError ("Couldn't set the effort level, so continuing without: " + message)
                let parameters = JsonObject ()
                parameters["sessionId"] <- AgentSessionIdOpt.Value
                parameters["prompt"] <- prompt
                let! result = requestAgentAsync "session/prompt" parameters cancellationToken
                match getString result "stopReason" with
                | "max_tokens" -> addEntry ChatLimit "The reply was cut at its token limit."
                | "max_turn_requests" -> addEntry ChatLimit "The agent stopped at its limit of turns."
                | "refusal" -> addEntry ChatError "The agent declined to continue."
                | "cancelled" -> addEntry ChatError "Stopped."
                | _ -> ()
            | None -> () }

    (* Public Functions *)

    /// Get the entries of the transcript.
    let getEntries () =
        lock Lock (fun () -> Entries.ToArray ())

    /// Get the entries of the transcript from the given index on.
    let getEntriesFrom index =
        lock Lock (fun () -> Entries |> Seq.skip (min (max 0 index) Entries.Count) |> Array.ofSeq)

    /// Get the agent's requests for permission that await the user.
    let getPermissions () =
        lock Lock (fun () -> AgentPermissions.ToArray ())

    /// Answer the agent's request for permission with the given option.
    let answerPermission (permission : ChatPermission) (optionId : string) =
        lock Lock (fun () -> AgentPermissions.Remove permission |> ignore<bool>)
        respondAgent permission.PermissionRequestId (makeSelectedOutcome optionId)

    /// Check that a message is being answered.
    let getBusy () =
        lock Lock (fun () -> CancellationOpt.IsSome)

    /// Check that the agent is starting, which may first install it.
    let getAgentStarting () =
        AgentStarting

    /// Check that the agent needs the user to sign in.
    let getAgentAuthRequired () =
        AgentAuthRequired

    let private getAgentCommand (command : string) =
        if String.IsNullOrWhiteSpace command then Constants.Gaia.ChatAgentCommandDefault else command.Trim ()

    /// Refresh the process's PATH from the system's on Windows, so a program installed since Gaia started, as Node.js,
    /// is found without restarting Gaia or what started it. The process's entries keep their order, ahead of new ones.
    let private refreshPath () =
        if OperatingSystem.IsWindows () then
            let split (path : string) =
                match path with
                | null -> [||]
                | path -> path.Split (Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries)
            let systemEntries =
                Array.append
                    (split (Environment.GetEnvironmentVariable ("PATH", EnvironmentVariableTarget.Machine)))
                    (split (Environment.GetEnvironmentVariable ("PATH", EnvironmentVariableTarget.User)))
                |> Array.map Environment.ExpandEnvironmentVariables
            let processEntries = split (Environment.GetEnvironmentVariable "PATH")
            let entries =
                Array.append processEntries systemEntries
                |> Array.distinctBy (fun entry -> entry.Trim('"').TrimEnd('\\').ToUpperInvariant ())
            Environment.SetEnvironmentVariable ("PATH", String.Join (Path.PathSeparator, entries))

    /// Find the problem, if any, that keeps the given agent command's program from running, as a missing Node.js.
    let private tryGetAgentCommandProblem (command : string) =
        let program = command.Split (' ', StringSplitOptions.RemoveEmptyEntries) |> Array.head
        let extensions =
            if OperatingSystem.IsWindows ()
            then "" :: List.ofArray ((match Environment.GetEnvironmentVariable "PATHEXT" with null -> ".COM;.EXE;.BAT;.CMD" | exts -> exts).Split ';')
            else [""]
        let directories =
            match Environment.GetEnvironmentVariable "PATH" with
            | null -> []
            | path -> List.ofArray (path.Split (Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries))
        let found =
            if Path.IsPathRooted program
            then List.exists (fun extension -> File.Exists (program + extension)) extensions
            else
                directories |> List.exists (fun directory ->
                    extensions |> List.exists (fun extension ->
                        try File.Exists (Path.Combine (directory.Trim '"', program + extension)) with _ -> false))
        if found then None
        elif (let name = Path.GetFileNameWithoutExtension program in name = "npx" || name = "node") then
            Some
                ("Claude Code's agent needs Node.js, and Gaia couldn't find '" + program + "' on PATH. Install Node.js from " +
                 "https://nodejs.org (on Windows, 'winget install OpenJS.NodeJS.LTS'), then try again." +
                 (if OperatingSystem.IsWindows () then "" else " Restart Gaia from a new terminal if it still isn't found."))
        else Some ("Gaia couldn't find '" + program + "' on PATH to run the agent command '" + command + "'.")

    /// Open a terminal for the user to sign in to the agent of the given command.
    let signInAgent (command : string) =
        let command = getAgentCommand command
        refreshPath ()
        match tryGetAgentCommandProblem command with
        | Some problem -> addEntry ChatError problem
        | None ->
            let command = command + Constants.Gaia.ChatAgentSignInArguments
            try if OperatingSystem.IsWindows () then
                    // NOTE: escaping & with ^ so that the new terminal rather than this one runs the command after the note.
                    let startInfo = Diagnostics.ProcessStartInfo ("cmd.exe", "/c start \"Claude sign-in\" cmd /k echo " + Constants.Gaia.ChatAgentInstallNote + " ^& " + command)
                    startInfo.UseShellExecute <- false
                    startInfo.CreateNoWindow <- true
                    Diagnostics.Process.Start startInfo |> ignore<Diagnostics.Process>
                else addEntry ChatError ("Sign in by running this in a terminal: " + command)
                closeAgent () // NOTE: a new agent picks up the sign-in.
            with exn -> addEntry ChatError ("Could not open a terminal to sign in due to: " + exn.Message)

    /// Attempt to get the API key from the environment.
    let tryGetApiKeyFromEnvironment () =
        match Environment.GetEnvironmentVariable "ANTHROPIC_API_KEY" with
        | null | "" -> None
        | apiKey -> Some apiKey

    /// Attempt to get the agent's effort level from the environment, which overrides any other.
    let tryGetAgentEffortFromEnvironment () =
        match Environment.GetEnvironmentVariable "CLAUDE_CODE_EFFORT_LEVEL" with
        | null | "" -> None
        | effort -> Some effort

    /// Attempt to get the API key, from the environment or else as entered in Gaia.
    let tryGetApiKey (settings : McpSettings) =
        match tryGetApiKeyFromEnvironment () with
        | Some apiKey -> Some apiKey
        | None ->
            match GaiaMcp.unprotectSecret settings.ChatApiKey with
            | "" -> None
            | apiKey -> Some apiKey

    /// Post a note to the transcript from an MCP client, to be given to the chat with the user's next message.
    let postNote clientName (text : string) =
        lock Lock (fun () ->
            addEntry (ChatNote clientName) text
            NotesPending.Add ("[Note from " + clientName + "] " + text))

    /// Note an error in the transcript.
    let noteError text =
        addEntry ChatError text

    /// Stop answering the current message.
    let stop () =
        let permissions =
            lock Lock (fun () ->
                match CancellationOpt with Some cancellation -> cancellation.Cancel () | None -> ()
                let permissions = AgentPermissions.ToArray ()
                AgentPermissions.Clear ()
                permissions)
        for permission in permissions do respondAgent permission.PermissionRequestId (makeCancelledOutcome ())
        match AgentSessionIdOpt with
        | Some sessionId ->
            let parameters = JsonObject ()
            parameters["sessionId"] <- sessionId
            notifyAgent "session/cancel" parameters
        | None -> ()

    /// Attempt to get the services attached to the agent's current session, if it has one.
    let tryGetSessionServers () =
        match AgentSessionIdOpt with
        | Some _ -> Some AgentSessionServers
        | None -> None

    /// Check that the project in the given folder has a conversation from an earlier run that the agent may resume.
    let getResumable (cwd : string) =
        (GaiaMcp.getSettings ()).ChatAgentSessions.ContainsKey cwd

    /// Start a new conversation for the project in the given folder, forgetting the one the agent would otherwise
    /// resume, unless a message is being answered.
    let clear (cwd : string) =
        let cleared =
            lock Lock (fun () ->
                if CancellationOpt.IsNone then
                    Entries.Clear ()
                    Messages.Clear ()
                    NotesPending.Clear ()
                    AgentSessionIdOpt <- None
                    true
                else false)
        if cleared then setSessionIdSaved cwd None

    /// Close the agent, as when Gaia exits.
    let shutDown () =
        closeAgent ()

    let private startTurn (run : CancellationToken -> Task) =
        let cancellationOpt =
            lock Lock (fun () ->
                match CancellationOpt with
                | None ->
                    let cancellation = new CancellationTokenSource ()
                    CancellationOpt <- Some cancellation
                    AssistantAppending <- false
                    Some cancellation
                | Some _ -> None)
        match cancellationOpt with
        | Some cancellation ->
            Task.Run (fun () ->
                task {
                    try try do! run cancellation.Token
                        with
                        | :? OperationCanceledException -> addEntry ChatError "Stopped."
                        | AgentError (code, _) when code = AgentAuthRequiredCode ->
                            AgentAuthRequired <- true
                            addEntry ChatError "Claude Code needs you to sign in; click Sign In above, then send again."
                        | AgentError (_, message) ->
                            let errorStr = getAgentErrorStr ()
                            addEntry ChatError ("The agent failed: " + message + (if errorStr.Length > 0 then "\n" + errorStr else ""))
                        | exn -> addEntry ChatError ("The request failed due to: " + exn.Message)
                    finally
                        lock Lock (fun () -> CancellationOpt <- None; AssistantAppending <- false)
                        cancellation.Dispose ()
                } :> Task)
            |> ignore<Task>
            true
        | None -> false

    /// Send the user's message to Claude Code through the agent of the given command, which works in the given
    /// directory with Gaia's MCP server at the given url and the given servers, unless a message is already being
    /// answered. The servers take effect from a new conversation.
    let sendViaAgent (text : string) command cwd mcpUrl mcpToken servers =
        let command = getAgentCommand command
        refreshPath ()
        match tryGetAgentCommandProblem command with
        | Some problem -> addEntry ChatError problem
        | None ->
            if not (getBusy ()) then
                let prompt =
                    lock Lock (fun () ->
                        let blocks = JsonArray ()
                        for note in NotesPending do blocks.Add (makeTextBlock note)
                        blocks.Add (makeTextBlock text)
                        NotesPending.Clear ()
                        addEntry ChatUser text
                        blocks)
                startTurn (fun cancellationToken -> runAgentAsync command cwd mcpUrl mcpToken servers (Some prompt) cancellationToken :> Task) |> ignore<bool>

    /// Resume the conversation of the project in the given folder from an earlier run through the agent of the given
    /// command, replaying it into the transcript, unless a message is being answered or a session is already open.
    let resumeViaAgent command cwd mcpUrl mcpToken servers =
        let command = getAgentCommand command
        refreshPath ()
        match tryGetAgentCommandProblem command with
        | Some problem -> addEntry ChatError problem
        | None ->
            if not (getBusy ()) && AgentSessionIdOpt.IsNone then
                startTurn (fun cancellationToken -> runAgentAsync command cwd mcpUrl mcpToken servers None cancellationToken :> Task) |> ignore<bool>

    /// Send the user's message through the Anthropic API with the given model and API key, offering the given tools,
    /// unless a message is already being answered.
    let sendViaApi (text : string) model apiKey (tools : McpTool seq) =
        if not (getBusy ()) then
            let toolsJson = JsonArray ()
            for tool in tools do
                let toolJson = JsonObject ()
                toolJson["name"] <- tool.McpToolName
                toolJson["description"] <- tool.McpToolDescription
                toolJson["input_schema"] <- JsonNode.Parse ((GaiaMcp.makeInputSchema tool).GetRawText ())
                toolsJson.Add toolJson
            lock Lock (fun () ->
                answerToolUsesUnanswered ()
                let blocks = [for note in NotesPending do makeTextBlock note
                              makeTextBlock text]
                NotesPending.Clear ()
                addUserContent blocks
                addEntry ChatUser text)
            startTurn (fun cancellationToken -> runAsync model apiKey toolsJson cancellationToken :> Task) |> ignore<bool>
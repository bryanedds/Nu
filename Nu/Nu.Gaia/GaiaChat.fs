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

/// Only the ACP decoder needs to know the protocol's names for these settings.
[<RequireQualifiedAccess>]
type ChatSetting =
    | Model
    | Effort

/// A selection for the next turn. Past replies carry their own confirmed values.
type ChatChoice =
    { Setting : ChatSetting
      Requested : string
      DefaultValue : string
      Options : string array }

/// A successful turn can clear its own draft. Only a failed turn warrants a login check.
/// Stopping a turn leaves the draft alone and publishes neither result.
type AgentTurnResult =
    | AgentReplied of Draft : string
    | AgentFailed of Provider : string

/// The kind of an entry in the Gaia editor's chat transcript.
type ChatEntryKind =
    | ChatUser
    | ChatAssistant of Model : string * Effort : string
    | ChatToolCall
    | ChatToolResult
    | ChatNote of ClientName : string // posted by an MCP client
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

/// Gaia's conversation, including API messages and the active Agent Client Protocol (ACP) session.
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
                        | "text" -> addEntry (ChatAssistant (getString reply "model", "")) (getString block "text")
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
                    if stopReason = "max_tokens" then addEntry ChatError "The reply was cut at its token limit."
                    running <- (toolResults.Count > 0 || stopReason = "pause_turn")
                    if running && rounds >= Constants.Gaia.ChatRoundsMax then
                        addEntry ChatError ("Stopped after " + string rounds + " rounds of tool calls.")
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
    let private AgentChoices = Dictionary<string, string * string> () // model and effort, per provider
    let mutable private AgentSessionIdOpt = Option<string>.None
    // Decode ACP options on receipt. Rendering never needs to clone or inspect protocol JSON.
    type private AgentOption =
        { Id : string
          Current : string
          Values : string array }

    let mutable private AgentConfigOptions : Map<ChatSetting, AgentOption> = Map.empty
    let mutable private AgentFallbacks : Map<ChatSetting, string> = Map.empty
    let mutable private AgentReadTools = Set.empty<string>

    let private getConfigValues (option : JsonNode) =
        match option["options"] with
        | :? JsonArray as options ->
            [|for item in options do
                let value = getString item "value"
                if value <> "" then yield value
                match item["options"] with
                | :? JsonArray as nested ->
                    for child in nested do
                        let value = getString child "value"
                        if value <> "" then yield value
                | _ -> ()|]
        | _ -> [||]

    let private tryParseAgentOption option =
        let parse setting =
            let config =
                { Id = getString option "id"
                  Current = getString option "currentValue"
                  Values = getConfigValues option }
            Some (setting, config)
        match getString option "category" with
        | "model" -> parse ChatSetting.Model
        | "thought_level" -> parse ChatSetting.Effort
        | _ -> None

    let private setAgentConfigOptions (node : JsonNode) =
        match node with
        | :? JsonArray as options ->
            let parsed = options |> Seq.choose tryParseAgentOption |> Map.ofSeq
            lock Lock (fun () -> AgentConfigOptions <- parsed)
        | _ -> ()

    let private tryGetConfigOption category =
        lock Lock (fun () -> Map.tryFind category AgentConfigOptions)

    let getAgentChoices provider =
        lock Lock (fun () ->
            match AgentChoices.TryGetValue provider with
            | (true, choices) -> choices
            | (false, _) ->
                ((GaiaChatProvider.find provider).DefaultModel, Constants.Gaia.ChatEffortDefault))

    /// Advertised options and the last confirmed active value, if a session exists.
    let getAgentConfig category =
        match tryGetConfigOption category with
        | Some option -> (option.Values, option.Current)
        | None -> ([||], "")

    let getAgentSessionReady () = AgentSessionIdOpt.IsSome

    /// Set a choice for the next turn without changing the transcript.
    let setAgentChoice provider setting value =
        lock Lock (fun () ->
            let (model, effort) = getAgentChoices provider
            AgentChoices[provider] <-
                match setting with
                | ChatSetting.Model -> (value, effort)
                | ChatSetting.Effort -> (model, value))

    /// Read both controls together. Before discovery, keep a previous selection and Gaia's default available.
    let getChatChoices provider (settings : McpSettings) =
        if settings.ChatViaApi then
            [|{ Setting = ChatSetting.Model
                Requested = settings.ChatModel
                DefaultValue = Constants.Gaia.ChatApiModelDefault
                Options = Constants.Gaia.ChatApiModels }|]
        else
            lock Lock (fun () ->
                let (model, effort) = getAgentChoices provider
                let awaitingOptions = AgentSessionIdOpt.IsNone && Map.isEmpty AgentConfigOptions
                let choice setting requested defaultValue =
                    let (options, _) = getAgentConfig setting
                    let options = if awaitingOptions then Array.distinct [|defaultValue; requested|] else options
                    { Setting = setting; Requested = requested; DefaultValue = defaultValue; Options = options }
                [|choice ChatSetting.Model model (GaiaChatProvider.find provider).DefaultModel
                  choice ChatSetting.Effort effort Constants.Gaia.ChatEffortDefault|]
                |> Array.filter (fun choice -> awaitingOptions || choice.Options.Length > 1))

    /// Remember only currently enabled read-only Gaia tools for permission checks.
    let setAgentReadTools (names : string seq) =
        lock Lock (fun () -> AgentReadTools <- Set.ofSeq names)

    /// Only exact Gaia tool names are eligible; unknown, disabled and write tools remain gated.
    let canAutoAllowAgentTool (name : string) =
        let prefix = "mcp__" + Constants.Gaia.ChatMcpServerName + "__"
        let settings = GaiaMcp.getSettings ()
        name.StartsWith (prefix, StringComparison.Ordinal) &&
        let tool = name.Substring prefix.Length
        settings.ReadEnabled && not (settings.ToolsDisabled.Contains tool) &&
        lock Lock (fun () -> AgentReadTools.Contains tool)

    let tryAutoAllowAgentTool name (options : (string * string * string) array) =
        if canAutoAllowAgentTool name then options |> Array.tryFind (fun (_, _, kind) -> kind = "allow_once")
        else None

    /// Antigravity identifies MCP calls through structured fields, never through their display title.
    let getAgentPermissionToolName (toolCall : JsonNode) fallback =
        let name = match getString toolCall "name" with "" -> fallback | name -> name
        let raw = if isNull toolCall then null else toolCall["rawInput"]
        match raw with
        | :? JsonObject as raw when name = "call_mcp_tool" && getString toolCall "kind" = "execute" &&
                                    getString raw "ServerName" = Constants.Gaia.ChatMcpServerName &&
                                    (raw["Arguments"] :? JsonObject) ->
            let toolName = getString raw "ToolName"
            if toolName <> "" then "mcp__" + Constants.Gaia.ChatMcpServerName + "__" + toolName else name
        | _ -> name

    let private AgentErrorLines = Queue<string> ()
    let mutable private AgentProcessOpt = Option<Diagnostics.Process>.None
    let mutable private AgentRequestId = 0
    let mutable private AgentResultOpt : AgentTurnResult option = None
    let mutable private AgentStarting = false
    let mutable private AssistantAppending = false // whether agent text continues the last entry

    let private appendAssistantText (text : string) =
        lock Lock (fun () ->
            let lastOpt = if Entries.Count > 0 then Some Entries[dec Entries.Count] else None
            match lastOpt with
            | Some ({ ChatEntryKind = ChatAssistant _ } as entry) when AssistantAppending ->
                Entries[dec Entries.Count] <- { entry with ChatEntryText = entry.ChatEntryText + text }
            | _ ->
                let (_, model) = getAgentConfig ChatSetting.Model
                let (_, effort) = getAgentConfig ChatSetting.Effort
                addEntry (ChatAssistant (model, effort)) text
                AssistantAppending <- true)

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
        match getString update "sessionUpdate" with
        | "config_option_update" -> setAgentConfigOptions update["configOptions"]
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
        let permissionToolName = getAgentPermissionToolName toolCall toolName
        match tryAutoAllowAgentTool permissionToolName options with
        | Some (optionId, _, _) ->
            respondAgent id (makeSelectedOutcome optionId) // NOTE: Gaia's own tools need no asking.
        | None ->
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
        match AgentProcessOpt with
        | Some agentProcess ->
            AgentProcessOpt <- None
            try if not agentProcess.HasExited then agentProcess.Kill true with _ -> ()
            agentProcess.Dispose ()
        | None -> ()
        let completions = lock AgentResponses (fun () -> let completions = Array.ofSeq AgentResponses.Values in AgentResponses.Clear (); completions)
        for completion in completions do completion.TrySetException (AgentError (0, "The agent exited.")) |> ignore<bool>
        lock Lock (fun () ->
            AgentStarting <- false
            AgentPermissions.Clear ()
            AgentToolNames.Clear ()
            AgentSessionIdOpt <- None
            AgentConfigOptions <- Map.empty
            AgentFallbacks <- Map.empty)

    let private startAgent launch =
        let startInfo = GaiaChatProvider.startInfo launch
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

    let private setAgentOptionAsync category id value cancellationToken =
        task {
            // Only a fresh configuration can identify the settings used after this request.
            lock Lock (fun () ->
                AgentConfigOptions <- AgentConfigOptions |> Map.map (fun _ option -> { option with Current = "" }))
            try
                let parameters = JsonObject ()
                parameters["sessionId"] <- AgentSessionIdOpt.Value
                parameters["configId"] <- JsonValue.Create (id : string)
                parameters["value"] <- JsonValue.Create (value : string)
                let! result = requestAgentAsync "session/set_config_option" parameters cancellationToken
                setAgentConfigOptions (if isNull result then null else result["configOptions"])
                match snd (getAgentConfig category) with
                | "" -> addEntry ChatError ("The agent did not confirm the requested " + string category + ".")
                | actual when actual <> value -> addEntry ChatError ("The agent selected " + string category + " " + actual + ".")
                | _ -> ()
            with AgentError (_, message) ->
                addEntry ChatError ("Could not set " + string category + ": " + message) }

    /// Only fall back to the session's initial value when the requested choice is unavailable.
    let private applyAgentChoiceAsync category requested cancellationToken =
        task {
            match tryGetConfigOption category with
            | None -> addEntry ChatError ("The agent did not advertise " + string category + " selection. Using its default.")
            | Some option ->
                let supports value = Array.contains value option.Values
                let selectedOpt =
                    if supports requested then Some requested
                    else
                        addEntry ChatError ("The requested " + string category + " is unavailable. Trying the provider default.")
                        lock Lock (fun () -> Map.tryFind category AgentFallbacks |> Option.filter supports)
                match selectedOpt with
                | Some value when value <> option.Current ->
                    do! setAgentOptionAsync category option.Id value cancellationToken
                | _ -> () }

    /// A model change can replace the available effort levels, so read the confirmed model first.
    let private applyAgentChoicesAsync provider cancellationToken =
        task {
            let (model, effort) = getAgentChoices provider
            do! applyAgentChoiceAsync ChatSetting.Model model cancellationToken
            let (_, active) = getAgentConfig ChatSetting.Model
            // Don't impose Gaia's default effort on an unexpected fallback model.
            if model = active || effort <> Constants.Gaia.ChatEffortDefault then
                do! applyAgentChoiceAsync ChatSetting.Effort effort cancellationToken }

    let private runAgentAsync
        provider launch (cwd : string) (mcpUrl : string) (mcpToken : string)
        (servers : ChatServer list) (prompt : JsonArray) (cancellationToken : CancellationToken) =
        task {

            // start the agent as needed
            if AgentProcessOpt.IsNone then
                lock AgentErrorLines (fun () -> AgentErrorLines.Clear ())
                lock Lock (fun () -> AgentStarting <- true)
                startAgent launch
                let parameters = JsonObject ()
                parameters["protocolVersion"] <- 1
                parameters["clientCapabilities"] <- JsonNode.Parse """{"fs":{"readTextFile":false,"writeTextFile":false},"terminal":false}"""
                parameters["clientInfo"] <- JsonNode.Parse """{"name":"Nu Gaia","version":"1.0"}"""
                let! _ = requestAgentAsync "initialize" parameters cancellationToken
                lock Lock (fun () -> AgentStarting <- false)

            // start a session with gaia's mcp server as needed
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
                for chatServer in servers do
                    if String.IsNullOrWhiteSpace chatServer.ServerTarget then ()
                    elif not (getChatServerNameValid chatServer.ChatServerName) then
                        addEntry ChatError ("Left out the service '" + chatServer.ChatServerName + "', as its name must be letters, digits, _ or - and not '" + Constants.Gaia.ChatMcpServerName + "'.")
                    else serversJson.Add (makeChatServerJson chatServer)
                let parameters = JsonObject ()
                parameters["cwd"] <- cwd
                parameters["mcpServers"] <- serversJson
                let! result = requestAgentAsync "session/new" parameters cancellationToken
                lock Lock (fun () ->
                    AgentSessionIdOpt <- Some (getString result "sessionId")
                    setAgentConfigOptions result["configOptions"]
                    AgentFallbacks <- AgentConfigOptions |> Map.map (fun _ option -> option.Current))
                prompt.Insert (0, makeTextBlock "Inspect the relevant context first, make small focused edits, and visually verify changes when appropriate.")

            do! applyAgentChoicesAsync provider cancellationToken

            // prompt, the agent's updates arriving meanwhile
            let parameters = JsonObject ()
            parameters["sessionId"] <- AgentSessionIdOpt.Value
            parameters["prompt"] <- prompt
            let! result = requestAgentAsync "session/prompt" parameters cancellationToken
            match getString result "stopReason" with
            | "max_tokens" -> addEntry ChatError "The reply was cut at its token limit."
            | "max_turn_requests" -> addEntry ChatError "The agent stopped at its limit of turns."
            | "refusal" -> addEntry ChatError "The agent declined to continue."
            | "cancelled" -> raise (OperationCanceledException ())
            | _ -> () }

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

    /// Check whether the agent is still initializing.
    let getAgentStarting () =
        lock Lock (fun () -> AgentStarting)

    /// Take the completed turn once, after the agent has released the input.
    let tryTakeAgentResult () =
        lock Lock (fun () ->
            let resultOpt = AgentResultOpt
            AgentResultOpt <- None
            resultOpt)

    /// Attempt to get the API key from the environment.
    let tryGetApiKeyFromEnvironment () =
        match Environment.GetEnvironmentVariable "ANTHROPIC_API_KEY" with
        | null | "" -> None
        | apiKey -> Some apiKey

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

    /// New and provider changes both discard the old process so new paths take effect.
    /// Model and effort preferences belong to the provider and survive this reset.
    let clear () =
        if not (getBusy ()) then
            closeAgent ()
            lock Lock (fun () ->
                Entries.Clear ()
                Messages.Clear ()
                NotesPending.Clear ()
                AgentResultOpt <- None)

    /// Close the agent, as when Gaia exits.
    let shutDown () =
        closeAgent ()

    let private startTurn agentOpt (run : CancellationToken -> Task) =
        let cancellationOpt =
            lock Lock (fun () ->
                match CancellationOpt with
                | None ->
                    let cancellation = new CancellationTokenSource ()
                    CancellationOpt <- Some cancellation
                    AgentResultOpt <- None
                    AssistantAppending <- false
                    Some cancellation
                | Some _ -> None)
        match cancellationOpt with
        | Some cancellation ->
            Task.Run (fun () ->
                task {
                    let mutable resultOpt = None
                    try try
                            do! run cancellation.Token
                            cancellation.Token.ThrowIfCancellationRequested ()
                            resultOpt <- agentOpt |> Option.map (fun (_, draft) -> AgentReplied draft)
                        with
                        | :? OperationCanceledException -> addEntry ChatError "Stopped."
                        | _ when cancellation.IsCancellationRequested -> addEntry ChatError "Stopped."
                        | exn ->
                            resultOpt <- agentOpt |> Option.map (fun (provider, _) -> AgentFailed provider)
                            match exn with
                            | AgentError (code, message) when code = AgentAuthRequiredCode ->
                                addEntry ChatError ("The agent reported an authentication error: " + message)
                            | AgentError (_, message) ->
                                let errorStr = getAgentErrorStr ()
                                addEntry ChatError ("The agent failed: " + message + (if errorStr.Length > 0 then "\n" + errorStr else ""))
                            | _ -> addEntry ChatError ("The request failed due to: " + exn.Message)
                    finally
                        lock Lock (fun () ->
                            AgentResultOpt <- resultOpt
                            AgentStarting <- false
                            CancellationOpt <- None
                            AssistantAppending <- false)
                        cancellation.Dispose ()
                } :> Task)
            |> ignore<Task>
            true
        | None -> false

    /// Claim the turn before consuming the draft or any queued notes.
    let trySendViaAgent (draft : string) provider launch cwd mcpUrl mcpToken servers =
        startTurn (Some (provider, draft)) (fun cancellationToken ->
            let text = draft.Trim ()
            let prompt =
                lock Lock (fun () ->
                    let blocks = JsonArray ()
                    for note in NotesPending do blocks.Add (makeTextBlock note)
                    blocks.Add (makeTextBlock text)
                    NotesPending.Clear ()
                    addEntry ChatUser text
                    blocks)
            runAgentAsync provider launch cwd mcpUrl mcpToken servers prompt cancellationToken :> Task)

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
            let run cancellationToken = runAsync model apiKey toolsJson cancellationToken :> Task
            startTurn None run |> ignore<bool>
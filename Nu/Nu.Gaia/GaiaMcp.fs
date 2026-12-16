// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.ComponentModel
open System.IO
open System.Net
open System.Reflection
open System.Security.Claims
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Logging.Abstractions
open Microsoft.FSharp.Reflection
open ModelContextProtocol
open ModelContextProtocol.Protocol
open ModelContextProtocol.Server
open Prime
open Nu

/// An MCP server that Gaia's Chat gives its agent beside Gaia's own.
type [<SymbolicExpansion>] ChatServer =
    { ChatServerName : string
      ServerTarget : string // NOTE: a URL for a remote server, otherwise a command that runs a local one.
      ServerKeyVariable : string // NOTE: the environment variable a local server takes its key in; unused by a remote one.
      ServerKeyProtected : string } // NOTE: the server's API key as protectSecret gives it; empty when none.

    /// Check that the server is remote rather than local.
    member this.Remote =
        this.ServerTarget.StartsWith ("https://", StringComparison.OrdinalIgnoreCase) ||
        this.ServerTarget.StartsWith ("http://", StringComparison.OrdinalIgnoreCase)

    /// The empty chat server.
    static member empty =
        { ChatServerName = ""
          ServerTarget = ""
          ServerKeyVariable = ""
          ServerKeyProtected = "" }

/// The persistent settings of the Gaia editor's MCP server.
type [<SymbolicExpansion>] McpSettings =
    { AutoStart : bool
      Port : int
      AllowedOrigins : string list
      ReadEnabled : bool
      WriteEnabled : bool
      ExecuteEnabled : bool
      ToolsDisabled : string Set
      ClientsApproved : string Set
      ChatViaApi : bool // NOTE: false for a local agent, true for the Anthropic API.
      ChatAgentCommand : string
      ChatExecutablePaths : Map<string, string>
      ChatModel : string
      ChatApiKey : string // NOTE: as protectSecret gives it; empty when none was entered; ANTHROPIC_API_KEY takes precedence.
      ChatServers : ChatServer list }

    /// Check that tools of the given access are enabled.
    member this.AccessEnabled access =
        match access with
        | McpRead -> this.ReadEnabled
        | McpWrite -> this.WriteEnabled
        | McpExecute -> this.ExecuteEnabled

    /// The default MCP settings.
    static member defaultSettings =
        { AutoStart = false
          Port = Constants.Gaia.McpPortDefault
          AllowedOrigins = []
          ReadEnabled = true
          WriteEnabled = true
          ExecuteEnabled = true
          ToolsDisabled = Set.empty
          ClientsApproved = Set.empty
          ChatViaApi = false
          ChatAgentCommand = Constants.Gaia.ChatAgentCommandDefault
          ChatExecutablePaths = Map.empty
          ChatModel = Constants.Gaia.ChatApiModelDefault
          ChatApiKey = ""
          ChatServers = [] }

/// The standing of an MCP client with the Gaia editor.
type McpClientStanding =
    | McpClientPending
    | McpClientApproved
    | McpClientDenied

/// An MCP client known to the Gaia editor since its server last started.
type McpClient =
    { McpClientName : string
      ClientVersion : string
      ConnectedTime : DateTimeOffset
      Standing : McpClientStanding
      CallCount : int }

/// An MCP tool call awaiting its result from the Gaia editor's main thread.
type McpToolCall =
    { CallClientName : string
      CallToolName : string
      Arguments : IDictionary<string, JsonElement>
      StartTime : DateTimeOffset
      Completion : TaskCompletionSource<CallToolResult> }

/// An MCP tool call as the Gaia editor's Mcp window shows it.
type McpActivity =
    { ActivityTime : DateTimeOffset
      ActivityClientName : string
      ActivityToolName : string
      ArgumentsStr : string
      ResultStr : string
      Succeeded : bool
      Duration : TimeSpan
      SnapshotLabelOpt : string option }

/// A session of the Gaia editor's MCP server with a client of the initialize handshake, held until it's deleted or the
/// server stops.
type McpSession =
    { SessionTransport : StreamableHttpServerTransport
      SessionServer : McpServer
      SessionRun : Task }

/// The Gaia editor's MCP server, which serves its tools to agents over Streamable HTTP on loopback. Calls arrive on
/// worker threads and wait in a queue for the main thread, which alone touches the world.
[<RequireQualifiedAccess>]
module GaiaMcp =

    let mutable private ListenerOpt = Option<HttpListener>.None
    let mutable private StatusStr = "Stopped"
    let mutable private SettingsFilePath = Constants.Gaia.McpSettingsFilePath
    let mutable private Settings = McpSettings.defaultSettings // NOTE: replaced whole, so read safely off thread.
    let mutable private Tools = Array.empty<Tool> // NOTE: replaced whole, so read safely off thread.
    let private Calls = ConcurrentQueue<McpToolCall> ()
    let private Clients = ConcurrentDictionary<string, McpClient> ()
    let private Servers = ConcurrentDictionary<McpServer, unit> HashIdentity.Reference
    let private Sessions = ConcurrentDictionary<string, McpSession> ()
    let private SessionsStreaming = ConcurrentDictionary<string, unit> () // NOTE: a session streams to one GET at most.
    let mutable private SimulatedInputReleaseRequested = false // NOTE: set once a client can no longer release its holds.
    let private Activities = Queue<McpActivity> ()
    let private ChatToken = string (Guid.NewGuid ()) // lets the chat's agent in without approval, as Gaia launched it

    (* Arguments *)        

    let private toSnakeCase (name : string) =
        let builder = StringBuilder ()
        for i in 0 .. dec name.Length do
            let chr = name[i]
            if Char.IsUpper chr && i > 0 then builder.Append '_' |> ignore<StringBuilder>
            builder.Append (Char.ToLowerInvariant chr) |> ignore<StringBuilder>
        string builder

    let private isOption (ty : Type) =
        ty.IsGenericType && ty.GetGenericTypeDefinition () = typedefof<_ option>

    let private isList (ty : Type) =
        ty.IsGenericType && ty.GetGenericTypeDefinition () = typedefof<_ list>

    let private isInteger (ty : Type) =
        ty = typeof<int> || ty = typeof<int64> || ty = typeof<uint> || ty = typeof<uint64>

    let private isNumber (ty : Type) =
        ty = typeof<single> || ty = typeof<double>

    let private isRecord (ty : Type) =
        FSharpType.IsRecord (ty, BindingFlags.Public ||| BindingFlags.NonPublic)

    let rec private makeSchemaNode (ty : Type) : JsonNode =
        if isRecord ty then makeObjectSchema ty
        else
            let node = JsonObject ()
            if ty = typeof<string> then node["type"] <- "string"
            elif ty = typeof<bool> then node["type"] <- "boolean"
            elif isInteger ty then node["type"] <- "integer"
            elif isNumber ty then node["type"] <- "number"
            elif isList ty || ty.IsArray then
                let elementType = if ty.IsArray then ty.GetElementType () else (ty.GetGenericArguments ()).[0]
                node["type"] <- "array"
                node["items"] <- makeSchemaNode elementType
            else
                node["type"] <- "string"
                node["description"] <- "Nu symbolic text of a " + Reflection.getSimplifiedTypeNameHack ty + "."
            node

    and private makeObjectSchema (ty : Type) : JsonObject =
        let schema = JsonObject ()
        schema["type"] <- "object"
        let properties = JsonObject ()
        let required = JsonArray ()
        if ty <> typeof<unit> then
            for field in FSharpType.GetRecordFields (ty, BindingFlags.Public ||| BindingFlags.NonPublic) do
                let optional = isOption field.PropertyType
                let fieldType = if optional then (field.PropertyType.GetGenericArguments ()).[0] else field.PropertyType
                let fieldNode = makeSchemaNode fieldType
                match Attribute.GetCustomAttribute (field, typeof<DescriptionAttribute>) with
                | :? DescriptionAttribute as description ->
                    match fieldNode["description"] with
                    | null -> fieldNode["description"] <- description.Description
                    | typeDescription -> fieldNode["description"] <- description.Description + " " + typeDescription.GetValue<string> ()
                | _ -> ()
                let fieldName = toSnakeCase field.Name
                properties[fieldName] <- fieldNode
                if not optional then required.Add fieldName
        schema["properties"] <- properties
        schema["required"] <- required
        schema

    /// Make the JSON schema of the arguments of the given MCP tool.
    let makeInputSchema (tool : McpTool) =
        JsonSerializer.SerializeToElement (makeObjectSchema tool.McpToolArgumentsType)

    let rec private makeArgument (ty : Type) (json : JsonElement) : obj =
        if isRecord ty then
            let arguments = Dictionary<string, JsonElement> ()
            for property in json.EnumerateObject () do arguments[property.Name] <- property.Value
            match tryMakeRecord ty arguments with
            | Right record -> record
            | Left error -> raise (ArgumentException error)
        elif ty = typeof<string> then
            if json.ValueKind = JsonValueKind.String then json.GetString () else json.GetRawText ()
        elif ty = typeof<bool> then json.GetBoolean ()
        elif ty = typeof<int> then json.GetInt32 ()
        elif ty = typeof<int64> then json.GetInt64 ()
        elif ty = typeof<uint> then json.GetUInt32 ()
        elif ty = typeof<uint64> then json.GetUInt64 ()
        elif ty = typeof<single> then json.GetSingle ()
        elif ty = typeof<double> then json.GetDouble ()
        elif isList ty || ty.IsArray then
            let elementType = if ty.IsArray then ty.GetElementType () else (ty.GetGenericArguments ()).[0]
            let elements = [|for element in json.EnumerateArray () do makeArgument elementType element|]
            let array = Array.CreateInstance (elementType, elements.Length)
            for i in 0 .. dec elements.Length do array.SetValue (elements[i], i)
            if ty.IsArray then array
            else
                let listModule = typeof<int list>.Assembly.GetType "Microsoft.FSharp.Collections.ListModule"
                (listModule.GetMethod "OfArray").MakeGenericMethod([|elementType|]).Invoke (null, [|array|])
        else
            let symbolStr = if json.ValueKind = JsonValueKind.String then json.GetString () else json.GetRawText ()
            let converter = SymbolicConverter (false, None, ty)
            converter.ConvertFromString symbolStr

    and private tryMakeRecord (ty : Type) (arguments : IDictionary<string, JsonElement>) =
        let fields = FSharpType.GetRecordFields (ty, BindingFlags.Public ||| BindingFlags.NonPublic)
        let values = Array.zeroCreate<obj> fields.Length
        let mutable errorOpt = None
        for i in 0 .. dec fields.Length do
            if Option.isNone errorOpt then
                let field = fields[i]
                let fieldName = toSnakeCase field.Name
                let optional = isOption field.PropertyType
                match (if isNull arguments then (false, Unchecked.defaultof<_>) else arguments.TryGetValue fieldName) with
                | (true, json) when json.ValueKind <> JsonValueKind.Null ->
                    try let valueType = if optional then (field.PropertyType.GetGenericArguments ()).[0] else field.PropertyType
                        let value = makeArgument valueType json
                        values[i] <- if optional then field.PropertyType.GetMethod("Some").Invoke (null, [|value|]) else value
                    with exn -> errorOpt <- Some ("Argument '" + fieldName + "' is invalid due to: " + exn.Message)
                | (_, _) ->
                    if optional then values[i] <- null // NOTE: None is represented as null.
                    else errorOpt <- Some ("Argument '" + fieldName + "' is required.")
        match errorOpt with
        | Some error -> Left error
        | None -> Right (FSharpValue.MakeRecord (ty, values, BindingFlags.Public ||| BindingFlags.NonPublic))

    /// Attempt to make the arguments of the given MCP tool from the arguments of a call to it.
    let tryMakeArguments (tool : McpTool) (arguments : IDictionary<string, JsonElement>) =
        if tool.McpToolArgumentsType = typeof<unit>
        then Right (box ())
        else tryMakeRecord tool.McpToolArgumentsType arguments

    (* Results *)

    let private capText (text : string) =
        if text.Length > Constants.Gaia.McpResultCharactersMax then
            text.Substring (0, Constants.Gaia.McpResultCharactersMax) +
            "\n[Cut at " + string Constants.Gaia.McpResultCharactersMax + " of " + string text.Length + " characters.]"
        else text

    /// Make the protocol's result of an MCP tool call from its result, which must not be a continuation.
    let makeCallToolResult result =
        let content = List<ContentBlock> ()
        let callToolResult = CallToolResult (Content = content)
        match result with
        | McpText text ->
            content.Add (TextContentBlock (Text = capText text))
        | McpImage (png, text) ->
            content.Add (ImageContentBlock.FromBytes (ReadOnlyMemory png, "image/png"))
            if String.notEmpty text then content.Add (TextContentBlock (Text = capText text))
        | McpError error ->
            content.Add (TextContentBlock (Text = capText error))
            callToolResult.IsError <- Nullable true
        | McpContinuation _ -> raise (ArgumentException "An MCP continuation is not a final result.")
        callToolResult

    /// Make the protocol's result of a failed MCP tool call.
    let makeCallToolError error =
        makeCallToolResult (McpError error)

    /// Summarize the text of the protocol's result of an MCP tool call.
    let summarizeCallToolResult (result : CallToolResult) =
        result.Content
        |> Seq.map (fun content ->
            match content with
            | :? TextContentBlock as text -> text.Text
            | :? ImageContentBlock as image -> "[" + image.MimeType + " image]"
            | _ -> "[" + content.Type + "]")
        |> String.join "\n"

    (* Secrets *)

    let private SecretsUnprotected = ConcurrentDictionary<string, string> () // NOTE: spares unprotecting each frame.

    /// Protect a secret for storing in the settings file, encrypting it for the user on Windows. Other OSes offer .NET
    /// no such store, so the secret stays readable there.
    let protectSecret (secret : string) =
        if String.IsNullOrEmpty secret then ""
        elif OperatingSystem.IsWindows () then
            let bytes = Security.Cryptography.ProtectedData.Protect (Encoding.UTF8.GetBytes secret, null, Security.Cryptography.DataProtectionScope.CurrentUser)
            Constants.Gaia.SecretProtectedPrefix + Convert.ToBase64String bytes
        else secret

    /// Unprotect a secret as protectSecret gave it, or as stored before secrets were protected.
    let unprotectSecret (secretProtected : string) =
        if secretProtected.StartsWith Constants.Gaia.SecretProtectedPrefix && OperatingSystem.IsWindows () then
            SecretsUnprotected.GetOrAdd (secretProtected, fun secretProtected ->
                try let bytes = Convert.FromBase64String (secretProtected.Substring Constants.Gaia.SecretProtectedPrefix.Length)
                    Encoding.UTF8.GetString (Security.Cryptography.ProtectedData.Unprotect (bytes, null, Security.Cryptography.DataProtectionScope.CurrentUser))
                with _ -> "") // NOTE: protected for another user or machine, so lost.
        else secretProtected

    (* Settings *)

    /// Get the MCP settings.
    let getSettings () =
        Settings

    /// Set the MCP settings, saving them to their file.
    let setSettings settings =
        Settings <- settings
        try File.WriteAllText (SettingsFilePath, PrettyPrinter.prettyPrintSymbol (valueToSymbol settings) PrettyPrinter.defaultPrinter)
        with exn -> Log.warn ("Could not save MCP settings due to: " + scstring exn)

    /// Load the MCP settings from the given file, using the defaults when it's absent or invalid.
    let loadSettings filePath =
        SettingsFilePath <- filePath
        Settings <-
            try if File.Exists filePath
                then scvalue<McpSettings> (File.ReadAllText filePath)
                else McpSettings.defaultSettings
            with exn ->
                Log.warn ("Could not load MCP settings due to: " + scstring exn)
                McpSettings.defaultSettings

        // protect an API key saved before keys were protected
        let chatApiKeyProtected = protectSecret (unprotectSecret Settings.ChatApiKey)
        if not (Settings.ChatApiKey.StartsWith Constants.Gaia.SecretProtectedPrefix) && chatApiKeyProtected <> Settings.ChatApiKey then
            setSettings { Settings with ChatApiKey = chatApiKeyProtected }

    (* Clients *)

    let private getClientNameAndVersion (server : McpServer) (request : JsonRpcRequest) =
        let clientInfo =
            match (if isNull request || isNull request.Context then null else request.Context.ClientInfo) with
            | null -> server.ClientInfo
            | clientInfo -> clientInfo // NOTE: since protocol revision 2026-07-28, each request names its client.
        match clientInfo with
        | null -> ("(Unnamed Client)", "")
        | clientInfo when String.IsNullOrWhiteSpace clientInfo.Name -> ("(Unnamed Client)", Option.defaultValue "" (Option.ofObj clientInfo.Version))
        | clientInfo -> (clientInfo.Name, Option.defaultValue "" (Option.ofObj clientInfo.Version))

    let private noteClient (server : McpServer) (request : JsonRpcRequest) =
        Servers.TryAdd (server, ()) |> ignore<bool>
        let (clientName, clientVersion) = getClientNameAndVersion server request
        Clients.AddOrUpdate
            (clientName,
             (fun _ ->
                { McpClientName = clientName
                  ClientVersion = clientVersion
                  ConnectedTime = DateTimeOffset.Now
                  Standing = if Settings.ClientsApproved.Contains clientName then McpClientApproved else McpClientPending
                  CallCount = 0 }),
             (fun _ client -> { client with ClientVersion = clientVersion }))
        |> ignore<McpClient>

    /// Get the MCP clients known since the server last started, in the order they connected.
    let getClients () =
        Clients.Values |> Seq.sortBy _.ConnectedTime |> Array.ofSeq

    /// Approve the given MCP client, remembering the approval.
    let approveClient clientName =
        Clients.AddOrUpdate
            (clientName,
             (fun _ -> { McpClientName = clientName; ClientVersion = ""; ConnectedTime = DateTimeOffset.Now; Standing = McpClientApproved; CallCount = 0 }),
             (fun _ client -> { client with Standing = McpClientApproved }))
        |> ignore<McpClient>
        setSettings { Settings with ClientsApproved = Set.add clientName Settings.ClientsApproved }

    /// Deny the given MCP client until it's approved or forgotten.
    let denyClient clientName =
        match Clients.TryGetValue clientName with
        | (true, client) -> Clients[clientName] <- { client with Standing = McpClientDenied }
        | (false, _) -> ()
        setSettings { Settings with ClientsApproved = Set.remove clientName Settings.ClientsApproved }

    /// Forget the given MCP client and any approval of it, so that it's pending when it next makes a request.
    let forgetClient clientName =
        let mutable client = Unchecked.defaultof<McpClient>
        Clients.TryRemove (clientName, &client) |> ignore<bool>
        setSettings { Settings with ClientsApproved = Set.remove clientName Settings.ClientsApproved }

    /// Check that an MCP client is awaiting approval.
    let getClientPending () =
        Clients.Values |> Seq.exists (fun client -> client.Standing = McpClientPending)

    (* Tools *)

    /// Publish the given MCP tools as those that clients may list and call, notifying clients when they changed.
    let publishTools (tools : McpTool seq) =
        let tools' =
            [|for tool in tools do
                Tool
                    (Name = tool.McpToolName,
                     Description = tool.McpToolDescription,
                     InputSchema = makeInputSchema tool,
                     Annotations =
                        ToolAnnotations
                            (ReadOnlyHint = Nullable (tool.McpToolAccess = McpRead),
                             DestructiveHint = Nullable (tool.McpToolAccess = McpExecute)))|]
        let names = Array.map (fun (tool : Tool) -> tool.Name + "|" + tool.Description) tools'
        let namesOld = Array.map (fun (tool : Tool) -> tool.Name + "|" + tool.Description) Tools
        Tools <- tools'
        if names <> namesOld then
            for server in List.ofSeq Servers.Keys do
                Task.Run (fun () ->
                    try server.SendNotificationAsync(NotificationMethods.ToolListChangedNotification, CancellationToken.None).Wait ()
                    with _ -> Servers.TryRemove (KeyValuePair (server, ())) |> ignore<bool>) // NOTE: presumes it ended.
                |> ignore<Task>

    (* Calls *)

    /// Enqueue a call of an MCP tool for the main thread, giving its result once run, whether or not the server runs.
    let enqueueCall clientName toolName (arguments : IDictionary<string, JsonElement>) (cancellationToken : CancellationToken) =
        let completion = TaskCompletionSource<CallToolResult> TaskCreationOptions.RunContinuationsAsynchronously
        cancellationToken.Register (fun () -> completion.TrySetCanceled () |> ignore<bool>) |> ignore<CancellationTokenRegistration>
        Calls.Enqueue
            { CallClientName = clientName
              CallToolName = toolName
              Arguments = arguments
              StartTime = DateTimeOffset.Now
              Completion = completion }
        completion.Task

    /// Attempt to take the next MCP tool call that awaits the main thread, skipping any that were cancelled.
    let rec tryDequeueCall () =
        match Calls.TryDequeue () with
        | (true, call) when call.Completion.Task.IsCompleted -> tryDequeueCall ()
        | (true, call) -> Some call
        | (false, _) -> None

    /// Note the given MCP activity, keeping only the most recent.
    let noteActivity activity =
        Activities.Enqueue activity
        while Activities.Count > Constants.Gaia.McpActivityCapacity do Activities.Dequeue () |> ignore<McpActivity>

    /// Get the MCP activities in the order they happened.
    let getActivities () =
        Activities :> McpActivity seq

    /// Clear the MCP activities.
    let clearActivities () =
        Activities.Clear ()

    (* Server *)

    let private isChatRequest (request : JsonRpcRequest) =
        notNull request &&
        notNull request.Context &&
        notNull request.Context.User &&
        request.Context.User.HasClaim (Constants.Gaia.ChatMcpServerName, Constants.Gaia.ChatClientName)

    let private handleListTools =
        McpRequestHandler<ListToolsRequestParams, ListToolsResult> (fun context _ ->
            if isChatRequest context.JsonRpcRequest then
                let tools = Tools |> Array.filter (fun tool -> tool.Name <> "read_chat" && tool.Name <> "post_message")
                ValueTask<ListToolsResult> (ListToolsResult (Tools = List<Tool> tools))
            else
                noteClient context.Server context.JsonRpcRequest
                ValueTask<ListToolsResult> (ListToolsResult (Tools = List<Tool> Tools)))

    let private handleCallTool =
        McpRequestHandler<CallToolRequestParams, CallToolResult> (fun context cancellationToken ->
            if isChatRequest context.JsonRpcRequest then
                ValueTask<CallToolResult> (enqueueCall Constants.Gaia.ChatClientName context.Params.Name context.Params.Arguments cancellationToken)
            else
                noteClient context.Server context.JsonRpcRequest
                let (clientName, _) = getClientNameAndVersion context.Server context.JsonRpcRequest
                match Clients.TryGetValue clientName with
                | (true, client) when client.Standing = McpClientApproved ->
                    Clients[clientName] <- { client with CallCount = inc client.CallCount }
                    ValueTask<CallToolResult> (enqueueCall clientName context.Params.Name context.Params.Arguments cancellationToken)
                | (true, client) when client.Standing = McpClientDenied ->
                    ValueTask<CallToolResult> (makeCallToolError ("Client '" + clientName + "' was denied in Gaia's Mcp window."))
                | (_, _) ->
                    let error = "Client '" + clientName + "' awaits approval in Gaia's Mcp window. Ask the user to approve it, then call again."
                    ValueTask<CallToolResult> (makeCallToolError error))

    let private isOriginAllowed (origin : string) =
        match Uri.TryCreate (origin, UriKind.Absolute) with
        | (true, uri) -> uri.IsLoopback || List.contains origin Settings.AllowedOrigins
        | (false, _) -> List.contains origin Settings.AllowedOrigins

    /// Get the token that lets the chat's agent use the MCP server without approval.
    let getChatToken () =
        ChatToken

    /// Get the status of the MCP server.
    let getStatus () =
        StatusStr

    /// Check that the MCP server is running.
    let getRunning () =
        ListenerOpt.IsSome

    /// Take whether the input held in simulation should be released since a client ended or the server stopped.
    let takeSimulatedInputReleaseRequested () =
        let requested = SimulatedInputReleaseRequested
        SimulatedInputReleaseRequested <- false
        requested

    /// Get the URL the MCP server listens on.
    let getUrl () =
        "http://localhost:" + string Settings.Port + Constants.Gaia.McpPath // NOTE: localhost needs no admin on windows.

    /// Commands that connect external clients to the editor.
    let getClientCommands url =
        [("Claude Code", "claude mcp add --transport http nu-gaia " + url)
         ("Codex", "codex mcp add nu-gaia --url " + url)
         ("Antigravity", "agy mcp add --type http nu-gaia " + url)]

    let private makeServer transport =
        let options = McpServerOptions ()
        options.ServerInfo <- Implementation (Name = "Nu Gaia", Version = string (typeof<McpTool>.Assembly.GetName ()).Version)
        options.ServerInstructions <- Constants.Gaia.McpInstructions
        options.Capabilities <- ServerCapabilities (Tools = ToolsCapability (ListChanged = Nullable true))
        options.ScopeRequests <- false
        options.Handlers <- McpServerHandlers (ListToolsHandler = handleListTools, CallToolHandler = handleCallTool)
        McpServer.Create (transport, options, NullLoggerFactory.Instance, null)

    let private disposeSession session =
        task {
            try do! session.SessionTransport.DisposeAsync ()
                do! session.SessionRun
            with _ -> ()
            try do! session.SessionServer.DisposeAsync () with _ -> () }

    let private writeError (response : HttpListenerResponse) statusCode errorCode (message : string) requestId =
        let error = JsonRpcError (Id = requestId, Error = JsonRpcErrorDetail (Code = errorCode, Message = message))
        let bytes = JsonSerializer.SerializeToUtf8Bytes (error, McpJsonUtilities.DefaultOptions)
        response.StatusCode <- statusCode
        response.ContentType <- "application/json"
        response.OutputStream.Write (bytes, 0, bytes.Length)

    let private startEventStream (response : HttpListenerResponse) =
        response.ContentType <- "text/event-stream"
        response.Headers["Cache-Control"] <- "no-cache,no-store"
        response.SendChunked <- true // NOTE: so each message goes out as it's written.

    let private tryGetSession (context : HttpListenerContext) requestId =
        let sessionId = context.Request.Headers[Constants.Gaia.McpSessionIdHeader]
        if String.IsNullOrEmpty sessionId then
            writeError context.Response 400 -32000 "Bad Request: Mcp-Session-Id header is required." requestId
            None
        else
            match Sessions.TryGetValue sessionId with
            | (true, session) ->
                context.Response.Headers[Constants.Gaia.McpSessionIdHeader] <- sessionId
                Some (sessionId, session)
            | (false, _) ->
                writeError context.Response 404 -32001 "Session not found" requestId
                None

    let private handlePost (context : HttpListenerContext) cancellationToken =
        task {
            let request = context.Request
            let response = context.Response
            let! messageOpt =
                task {
                    try return! JsonSerializer.DeserializeAsync<JsonRpcMessage> (request.InputStream, McpJsonUtilities.DefaultOptions, cancellationToken)
                    with :? JsonException -> return null }
            match messageOpt with
            | null -> writeError response 400 (int McpErrorCode.InvalidRequest) "Bad Request: The POST body was not a valid JSON-RPC message." (RequestId ())
            | message ->

                // note the request's context, as the chat's request when it brings the chat's token
                let requestId = match message with :? JsonRpcRequest as request -> request.Id | _ -> RequestId ()
                let protocolVersion = request.Headers[Constants.Gaia.McpProtocolVersionHeader]
                let chat = request.Headers["Authorization"] = "Bearer " + ChatToken
                if not (String.IsNullOrEmpty protocolVersion) || chat then
                    if isNull message.Context then message.Context <- JsonRpcMessageContext ()
                    if not (String.IsNullOrEmpty protocolVersion) then message.Context.ProtocolVersion <- protocolVersion
                    if chat then
                        let claim = Claim (Constants.Gaia.ChatMcpServerName, Constants.Gaia.ChatClientName)
                        message.Context.User <- ClaimsPrincipal (ClaimsIdentity ([|claim|], "Gaia"))

                // serve the message with a session of the initialize handshake, or alone for later revisions
                let initialize = match message with :? JsonRpcRequest as request -> request.Method = RequestMethods.Initialize | _ -> false
                let sessionless = String.CompareOrdinal (protocolVersion, Constants.Gaia.McpSessionlessProtocolVersion) >= 0
                let sessionOpt =
                    if sessionless then
                        let transport = new StreamableHttpServerTransport (NullLoggerFactory.Instance, Stateless = true)
                        let server = makeServer transport
                        Some ({ SessionTransport = transport; SessionServer = server; SessionRun = server.RunAsync cancellationToken }, true)
                    elif String.IsNullOrEmpty request.Headers[Constants.Gaia.McpSessionIdHeader] then
                        if initialize then
                            let sessionId = string (Guid.NewGuid ())
                            let transport = new StreamableHttpServerTransport (NullLoggerFactory.Instance, SessionId = sessionId)
                            let server = makeServer transport
                            let session = { SessionTransport = transport; SessionServer = server; SessionRun = server.RunAsync CancellationToken.None }
                            Sessions[sessionId] <- session
                            response.Headers[Constants.Gaia.McpSessionIdHeader] <- sessionId
                            Some (session, false)
                        else
                            writeError response 400 -32000 "Bad Request: A new session can only be created by an initialize request." requestId
                            None
                    else Option.map (fun (_, session) -> (session, false)) (tryGetSession context requestId)
                match sessionOpt with
                | Some (session, alone) ->
                    try startEventStream response
                        let onResponseStarting (first : JsonRpcMessage) =
                            match first with
                            | :? JsonRpcError as error when sessionless ->
                                match enum<McpErrorCode> error.Error.Code with
                                | McpErrorCode.MethodNotFound -> response.StatusCode <- 404
                                | McpErrorCode.MissingRequiredClientCapability
                                | McpErrorCode.UnsupportedProtocolVersion
                                | McpErrorCode.HeaderMismatch -> response.StatusCode <- 400
                                | _ -> ()
                            | _ -> ()
                            ValueTask.CompletedTask
                        let! wrote = session.SessionTransport.HandlePostRequestAsync (message, response.OutputStream, Func<_, _> onResponseStarting, cancellationToken)
                        if not wrote then
                            response.ContentType <- null
                            response.SendChunked <- false
                            response.ContentLength64 <- 0L
                            response.StatusCode <- 202
                    finally if alone then (disposeSession session).Wait ()
                | None -> () }

    let private handleGet (context : HttpListenerContext) cancellationToken =
        task {
            match tryGetSession context (RequestId ()) with
            | Some (sessionId, session) ->
                if SessionsStreaming.TryAdd (sessionId, ()) then
                    startEventStream context.Response
                    try do! session.SessionTransport.HandleGetRequestAsync (context.Response.OutputStream, cancellationToken)
                    with _ -> ()
                else writeError context.Response 400 -32000 "Bad Request: The session already streams to a GET request." (RequestId ())
            | None -> () }

    let private handleDelete (context : HttpListenerContext) =
        task {
            let sessionId = context.Request.Headers[Constants.Gaia.McpSessionIdHeader]
            match (if String.IsNullOrEmpty sessionId then (false, Unchecked.defaultof<_>) else Sessions.TryRemove sessionId) with
            | (true, session) ->
                SessionsStreaming.TryRemove sessionId |> ignore<bool * unit>
                SimulatedInputReleaseRequested <- true
                do! disposeSession session
            | (false, _) -> () }

    let private handleContext (context : HttpListenerContext) cancellationToken =
        task {
            try try let origin = context.Request.Headers["Origin"]
                    if context.Request.Url.AbsolutePath.TrimEnd '/' <> Constants.Gaia.McpPath then
                        context.Response.StatusCode <- 404
                    elif not (IPAddress.IsLoopback context.Request.RemoteEndPoint.Address) then
                        context.Response.StatusCode <- 403 // guards against other machines, as a localhost prefix only checks the host header
                    elif not (String.IsNullOrEmpty origin || isOriginAllowed origin) then
                        context.Response.StatusCode <- 403 // guards against dns rebinding
                    else
                        match context.Request.HttpMethod with
                        | "POST" -> do! handlePost context cancellationToken
                        | "GET" -> do! handleGet context cancellationToken
                        | "DELETE" -> do! handleDelete context
                        | _ -> context.Response.StatusCode <- 405
                with exn -> Log.warn ("MCP server request failed due to: " + exn.Message)
            finally try context.Response.Close () with _ -> () }

    /// Attempt to start the MCP server on the port of its settings.
    let tryStart () =
        if ListenerOpt.IsNone then
            try let listener = new HttpListener ()
                listener.Prefixes.Add ("http://localhost:" + string Settings.Port + "/")
                listener.Start ()
                ListenerOpt <- Some listener
                let cancellationToken = CancellationToken.None // NOTE: stopping the listener ends what it serves.
                Task.Run<unit> (fun () ->
                    task {
                        while listener.IsListening do
                            try let! context = listener.GetContextAsync ()
                                handleContext context cancellationToken |> ignore<Task>
                            with _ -> () })
                |> ignore<Task>
                StatusStr <- "Listening on " + getUrl ()
                Log.info ("MCP server " + StatusStr + ".")
            with exn ->
                let exn = match exn with :? AggregateException as exn -> exn.InnerException | _ -> exn
                StatusStr <- "Failed to start due to: " + exn.Message
                Log.warn ("MCP server " + StatusStr)

    /// Stop the MCP server, failing the calls that await the main thread.
    let stop () =
        match ListenerOpt with
        | Some listener ->
            ListenerOpt <- None
            try listener.Close () with _ -> ()
            for sessionId in List.ofSeq Sessions.Keys do
                match Sessions.TryRemove sessionId with
                | (true, session) -> (disposeSession session).Wait (TimeSpan.FromSeconds 1.0) |> ignore<bool>
                | (false, _) -> ()
            SessionsStreaming.Clear ()
            SimulatedInputReleaseRequested <- true
            let mutable call = Unchecked.defaultof<_>
            while Calls.TryDequeue &call do
                call.Completion.TrySetResult (makeCallToolError "Gaia's MCP server stopped.") |> ignore<bool>
            Clients.Clear ()
            Servers.Clear ()
            StatusStr <- "Stopped"
            Log.info "MCP server stopped."
        | None -> ()
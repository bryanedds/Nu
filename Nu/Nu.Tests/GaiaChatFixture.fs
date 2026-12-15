// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading

/// NUnit runs in the test host. Launching Nu.Tests directly gives Gaia a local command-line client.
module internal GaiaChatFixture =

    let private login command argument =
        let mode = Environment.GetEnvironmentVariable "GAIA_LOGIN_FIXTURE_MODE"
        match argument with
        | "--help" ->
            printfn "%s" (if mode = "old" then "Options: --help" else "status --status")
            0
        | "status" | "--status" ->
            match mode with
            | "old" ->
                File.WriteAllText (Environment.GetEnvironmentVariable "GAIA_LOGIN_FIXTURE_MARKER", argument)
                77
            | "timeout" -> Thread.Sleep 10000; 0
            | "failure" -> eprintfn "provider failed"; 1
            | _ ->
                let signedIn = mode <> "signedout"
                if command = "auth" then printfn "%s" (JsonSerializer.Serialize {| loggedIn = signedIn |})
                elif not signedIn then eprintfn "Not logged in"
                if signedIn then 0 else 1
        | _ -> 2

    let private select key category current (values : string list) =
        let options = values |> List.map (fun value -> {| value = value; name = value.ToUpperInvariant () |})
        {| id = key; category = category; ``type`` = "select"; currentValue = current; options = options |}

    // Serve the subset of the Agent Client Protocol used by Gaia, one JSON message per line.
    let private agent mode =
        Console.InputEncoding <- Text.UTF8Encoding false
        Console.OutputEncoding <- Text.UTF8Encoding false
        let models =
            ["other"; "bad-confirm"; "gpt-6.3-astra"; "gemini-4-neon"
             if mode <> "no-opus" then "claude-opus-5-5"]
        let mutable model = "other"
        let mutable effort = "medium"
        let mutable requireLogin = mode = "auth-once"
        let mutable promptLogin = mode = "prompt-auth-once"
        let config () =
            [select "model" "model" model models
             select "effort" "thought_level" effort ["low"; "medium"; "high"]]
        let send message = Console.WriteLine (JsonSerializer.Serialize message)
        let update text =
            let content = {| ``type`` = "text"; text = text |}
            let change = {| sessionUpdate = "agent_message_chunk"; content = content |}
            let parameters = {| sessionId = "test"; update = change |}
            send {| jsonrpc = "2.0"; method = "session/update"; ``params`` = parameters |}
        let handle (request : JsonNode) =
            let id = request["id"].GetValue<int> ()
            let parameters = request["params"]
            let reply result = send {| jsonrpc = "2.0"; id = id; result = result |}
            let fail code message = send {| jsonrpc = "2.0"; id = id; error = {| code = code; message = message |} |}
            match request["method"].ToString () with
            | "initialize" -> reply {| protocolVersion = 1; agentCapabilities = JsonObject () |}
            | "session/new" when requireLogin ->
                requireLogin <- false
                fail -32000 "Authentication required"
            | "session/new" ->
                model <- "other"
                effort <- "medium"
                reply {| sessionId = "test"; configOptions = config () |}
            | "session/set_config_option" ->
                let value = parameters["value"].ToString ()
                if mode = "substitute" then
                    model <- "other"
                    effort <- "medium"
                elif parameters["configId"].ToString () = "model" then model <- value
                else effort <- value
                if model = "bad-confirm" then reply (JsonObject ())
                else reply {| configOptions = config () |}
            | "session/prompt" when promptLogin ->
                promptLogin <- false
                fail -32000 "Authentication required"
            | "session/prompt" ->
                let content = parameters["prompt"].AsArray () |> Seq.last
                match content["text"].ToString () with
                | "fail" -> fail -32001 "network unavailable"
                | "wait" -> update "waiting" // Leave the request pending until Gaia cancels it.
                | text ->
                    let response =
                        match mode with
                        | "CODEX_PATH" | "CLAUDE_CODE_EXECUTABLE" -> Environment.GetEnvironmentVariable mode
                        | _ -> text
                    update "reply: "
                    update response
                    reply {| stopReason = "end_turn" |}
            | _ -> fail -32601 "Unexpected method"
        let mutable line = Console.ReadLine ()
        while not (isNull line) do
            let request = JsonNode.Parse line
            if not (isNull request["id"]) then handle request
            line <- Console.ReadLine ()
        0

    [<EntryPoint>]
    let main arguments =
        match arguments with
        | [|"--agent"; mode|] -> agent mode
        | [|("login" | "auth") as command; argument|] -> login command argument
        | args when args.Length >= 2 && args[0] = "--terminal" ->
            let output = args[1]
            File.WriteAllLines (output + ".tmp", arguments[2..])
            File.Move (output + ".tmp", output)
            0
        | [||] -> 0
        | _ -> 2
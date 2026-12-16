// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System.Threading.Tasks
open Prime
open Nu

/// The setup page replaces the transcript only while the provider needs attention.
type ChatPage =
    | Conversation
    | MissingApiKey
    | MissingExecutable of instructions : string * link : string
    | MissingAdapter of name : string * script : string * terminalOpt : GaiaChatProvider.Terminal option
    | CheckingLogin
    | SignInRequired
    | LoginUnknown

    /// Only the case name belongs in the picker. Setup pages can also carry commands and links.
    member this.ProviderSuffix =
        match this with
        | Conversation -> ""
        | _ -> " (" + (getCaseName this).Spaced + ")"

/// Only the operation belonging to the current selection can change the page.
/// Replacing the selection or starting a new turn discards the old operation.
type private SetupOperation =
    | Checking of Task<AgentLoginStatus>
    | CheckingFailure of Task<AgentLoginStatus>
    | Installing of Task<bool>

/// The UI holds the current snapshot. Discarding its pending operation makes late completions harmless.
type ChatSetup =
    private
        { ready : Set<string * string * string>
          selectionOpt : (string * string * string) option
          pendingOpt : SetupOperation option
          page : ChatPage
          unverified : bool
          notice : string }

    static member empty =
        { ready = Set.empty
          selectionOpt = None
          pendingOpt = None
          page = Conversation
          unverified = false
          notice = "" }

    static member getPage setup = setup.page
    static member getUnverified setup = setup.unverified
    static member getNotice setup = setup.notice

    static member getInstalling setup =
        match setup.pendingOpt with
        | Some (Installing _) -> true
        | _ -> false

    // Resolve the install action once, outside the immediate-mode render loop.
    static member private issuePage issue =
        match issue with
        | InstallAdapter name ->
            match GaiaChatProvider.adapterScript name with
            | Ok script -> MissingAdapter (name, script, GaiaChatProvider.tryFindTerminal ())
            | Error reason -> MissingExecutable (reason, "")
        | ManualSetup (instructions, link) -> MissingExecutable (instructions, link)

    /// Check local prerequisites without starting a sign-in probe for an unselected provider.
    static member getProviderPage (settings : McpSettings) provider =
        if provider = "Anthropic API" then
            if Option.isSome (GaiaChat.tryGetApiKey settings) then Conversation else MissingApiKey
        else
            match GaiaChatProvider.prepare provider settings.ChatAgentCommand with
            | Ok _ -> Conversation
            | Error issue -> ChatSetup.issuePage issue

    static member private forgetSelection setup =
        match setup.selectionOpt with
        | Some key -> Set.remove key setup.ready
        | None -> setup.ready

    static member recheck setup =
        { ChatSetup.empty with ready = ChatSetup.forgetSelection setup; page = CheckingLogin }

    /// A running agent keeps its original executable and environment until the conversation ends.
    static member applyPaths changes setup =
        let apply settings (name, path) = GaiaChatProvider.withExecutableOverride name path settings
        let settings = GaiaMcp.getSettings ()
        let updated = List.fold apply settings changes
        if GaiaChat.getBusy () || ChatSetup.getInstalling setup then setup
        elif updated.ChatExecutablePaths = settings.ChatExecutablePaths then
            if setup.page = Conversation then setup else ChatSetup.recheck setup
        else
            GaiaMcp.setSettings updated
            GaiaChat.clear ()
            ChatSetup.recheck setup

    static member continueUnverified setup =
        { setup with unverified = true; page = Conversation }

    static member install terminal adapter setup =
        match GaiaChatProvider.installAdapter terminal adapter with
        | Ok (Some completion) ->
            { setup with
                pendingOpt = Some (Installing completion)
                notice = "Re-checking when the terminal command finishes." }
        | Ok None -> { setup with notice = "Complete the script in the terminal, then re-check." }
        | Error reason -> { setup with notice = reason }

    static member prepareTurn provider command setup =
        match GaiaChatProvider.prepare provider command with
        | Ok launch -> (Some launch, { setup with pendingOpt = None })
        | Error issue -> (None, { setup with pendingOpt = None; page = ChatSetup.issuePage issue })

    static member selectApi hasKey setup =
        let page = if hasKey then Conversation else MissingApiKey
        { ChatSetup.empty with ready = setup.ready; page = page }

    static member selectAgent provider command project setup =
        let key = (provider, command, project)
        if setup.selectionOpt = Some key then setup
        else
            let setup = { ChatSetup.empty with ready = setup.ready; selectionOpt = Some key }
            match GaiaChatProvider.prepare provider command with
            | Ok _ when Set.contains key setup.ready -> setup
            | Ok _ ->
                let probe = GaiaChatProvider.beginLoginStatus provider command
                { setup with page = CheckingLogin; pendingOpt = Some (Checking probe) }
            | Error issue -> { setup with page = ChatSetup.issuePage issue }

    /// A failed turn keeps its draft and original error unless the CLI confirms sign-out.
    static member checkFailure probe setup =
        { setup with pendingOpt = Some (CheckingFailure probe) }

    static member poll setup =
        let signedOut () =
            { setup with
                ready = ChatSetup.forgetSelection setup
                pendingOpt = None
                page = SignInRequired
                unverified = false }
        match setup.pendingOpt with
        | Some (Checking task) when task.IsCompleted ->
            let status = if task.IsCompletedSuccessfully then task.Result else LoginUnavailable
            match status with
            | LoginReady ->
                let ready =
                    match setup.selectionOpt with
                    | Some key -> Set.add key setup.ready
                    | None -> setup.ready
                { setup with ready = ready; pendingOpt = None; page = Conversation }
            | LoginSignedOut -> signedOut ()
            | LoginUnavailable -> { setup with pendingOpt = None; page = LoginUnknown }
        | Some (CheckingFailure task) when task.IsCompleted ->
            if task.IsCompletedSuccessfully && task.Result = LoginSignedOut then signedOut ()
            else { setup with pendingOpt = None }
        | Some (Installing task) when task.IsCompleted ->
            if task.IsCompletedSuccessfully && task.Result then ChatSetup.recheck setup
            else
                { setup with
                    pendingOpt = None
                    notice = "The command did not finish successfully. Check the terminal, then re-check." }
        | _ -> setup

    /// Reuse the selected client's setup until a failed turn calls for a fresh sign-in check.
    static member update (settings : McpSettings) provider project resultOpt setup =
        if settings.ChatViaApi then ChatSetup.selectApi (Option.isSome (GaiaChat.tryGetApiKey settings)) setup
        else
            let command = settings.ChatAgentCommand
            let setup = ChatSetup.selectAgent provider command project setup
            match resultOpt with
            | Some (AgentFailed failed) when failed = provider ->
                ChatSetup.checkFailure (GaiaChatProvider.beginLoginStatus provider command) setup
            | _ -> ChatSetup.poll setup
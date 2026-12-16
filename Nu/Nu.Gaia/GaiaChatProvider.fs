// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.IO
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks
open Nu

type AgentLoginStatus =
    | LoginReady
    | LoginSignedOut
    | LoginUnavailable

type AgentLaunch =
    | CustomCommand of string
    | DirectCommand of executable : string * arguments : string list * environment : (string * string) list

type ChatSetupIssue =
    | ManualSetup of instructions : string * link : string
    | InstallAdapter of executable : string

/// Everything needed to locate and start a local provider. No conversation state lives here.
[<RequireQualifiedAccess>]
module GaiaChatProvider =

    let find name = List.find (fun provider -> provider.ProviderName = name) Constants.Gaia.ChatProvidersDefault

    /// The upstream command setting only overrides Claude Code.
    let customCommand provider (command : string) =
        provider = "Claude Code" && not (String.IsNullOrWhiteSpace command) &&
        command.Trim () <> Constants.Gaia.ChatAgentCommandDefault

    let paths provider =
        let spec = find provider
        [match spec.ProviderTransport with
         | Native _ -> ()
         | Adapter (name, _) -> yield (name, provider + " ACP adapter")
         yield (spec.ProviderCli, provider + " CLI")]

    let getExecutableOverride key =
        Map.tryFind key (GaiaMcp.getSettings ()).ChatExecutablePaths |> Option.defaultValue ""

    let withExecutableOverride key (value : string) settings =
        let value = value.Trim ()
        let paths =
            if value = "" then Map.remove key settings.ChatExecutablePaths
            else Map.add key value settings.ChatExecutablePaths
        { settings with ChatExecutablePaths = paths }

    let private executableFile (path : string) =
        try
            let execute = UnixFileMode.UserExecute ||| UnixFileMode.GroupExecute ||| UnixFileMode.OtherExecute
            File.Exists path &&
            (OperatingSystem.IsWindows () || (File.GetUnixFileMode path &&& execute) <> enum<UnixFileMode> 0)
        with _ -> false

    type LookupError =
        | Missing
        | Invalid of string

    /// Resolve only absolute PATH directories. Never load an executable from the project's working directory.
    let resolveExecutableWith
        (exists : string -> bool)
        (directories : string list)
        (extensions : string list)
        name
        (overridePath : string) =
        let validate (path : string) =
            let isScript =
                path.EndsWith (".cmd", StringComparison.OrdinalIgnoreCase) ||
                path.EndsWith (".bat", StringComparison.OrdinalIgnoreCase)
            if OperatingSystem.IsWindows () && isScript then
                Error (Invalid ("Choose an executable file for " + name + ". Windows command scripts cannot run directly."))
            else Ok path
        if String.IsNullOrWhiteSpace overridePath then
            let candidates =
                [for rawDirectory in directories do
                    let directory = rawDirectory.Trim '"'
                    if Path.IsPathFullyQualified directory then
                        for extension in extensions do
                            yield Path.Combine (directory, name + extension)]
            match List.tryFind exists candidates with
            | Some path -> validate path
            | None -> Error Missing
        elif not (Path.IsPathFullyQualified overridePath) then
            Error (Invalid ("Enter an absolute path for " + name + "."))
        elif not (exists overridePath) then
            let message = "The configured " + name + " is unavailable. Correct the path or clear it to use PATH."
            Error (Invalid message)
        else validate overridePath

    let mutable private ExecutableProjectRoot = ""

    let setExecutableProjectRoot root = ExecutableProjectRoot <- root

    let executablePathOutsideProject (root : string) (directory : string) =
        try
            let directory = directory.Trim '"'
            if String.IsNullOrWhiteSpace root || not (Path.IsPathFullyQualified directory) then true
            else
                let relative = Path.GetRelativePath (root, directory)
                relative = ".." ||
                relative.StartsWith (".." + string Path.DirectorySeparatorChar) ||
                Path.IsPathFullyQualified relative
        with _ -> false

    // Resolve directory aliases before checking PATH, including links in parent directories.
    let rec private canonicalDirectory depth (directory : DirectoryInfo) =
        if depth > 40 then failwith "Too many directory links."
        elif isNull directory.Parent then directory.FullName
        else
            let parent = canonicalDirectory (depth + 1) directory.Parent
            let candidate = DirectoryInfo (Path.Combine (parent, directory.Name))
            let targetOpt = candidate.ResolveLinkTarget true
            if isNull targetOpt then candidate.FullName
            else canonicalDirectory (depth + 1) (DirectoryInfo targetOpt.FullName)

    let private safeExecutableDirectory (directory : string) =
        try
            let directory = directory.Trim '"'
            if not (Path.IsPathFullyQualified directory) then false
            elif String.IsNullOrWhiteSpace ExecutableProjectRoot then true
            else
                let project = canonicalDirectory 0 (DirectoryInfo ExecutableProjectRoot)
                let actual = canonicalDirectory 0 (DirectoryInfo directory)
                executablePathOutsideProject project actual
        with _ -> false

    let rec private canonicalPotentialDirectory depth (directory : DirectoryInfo) =
        if depth > 100 then failwith "Too many parent directories."
        elif Directory.Exists directory.FullName then canonicalDirectory 0 directory
        elif isNull directory.Parent then directory.FullName
        else Path.Combine (canonicalPotentialDirectory (depth + 1) directory.Parent, directory.Name)

    let private gaiaDataDirectory () =
        let configuredOpt = Environment.GetEnvironmentVariable "XDG_DATA_HOME"
        let local =
            if not (String.IsNullOrWhiteSpace configuredOpt) && Path.IsPathFullyQualified configuredOpt then configuredOpt
            else Path.Combine (Environment.GetFolderPath Environment.SpecialFolder.UserProfile, ".local", "share")
        Path.Combine (local, "Nu", "Gaia")

    let private trustedPathDirectories () =
        let paths =
            match Environment.GetEnvironmentVariable "PATH" with
            | null -> []
            | path -> List.ofArray (path.Split (Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries))
        let managed =
            if OperatingSystem.IsLinux () || OperatingSystem.IsMacOS () then
                [Path.Combine (gaiaDataDirectory (), "agent-tools", "bin")]
            else []
        paths @ managed
        |> List.filter safeExecutableDirectory
        |> List.map (fun path -> path.Trim '"')
        |> List.distinct

    let private resolveFrom paths name =
        let extensions = if OperatingSystem.IsWindows () then [""; ".exe"; ".com"; ".cmd"; ".bat"] else [""]
        let overridePath = getExecutableOverride name
        let trustedFile path =
            if not (executableFile path) then false
            elif overridePath <> "" then true // An explicit local user choice is trusted.
            else
                try
                    let fileTargetOpt = (FileInfo path).ResolveLinkTarget true
                    if isNull fileTargetOpt then safeExecutableDirectory (Path.GetDirectoryName path)
                    else safeExecutableDirectory (Path.GetDirectoryName fileTargetOpt.FullName)
                with _ -> false
        resolveExecutableWith trustedFile paths extensions name overridePath

    let resolveExecutable name = resolveFrom (trustedPathDirectories ()) name

    /// Extract a simple executable, including a quoted path; complex shell commands are left to the shell.
    let private tryGetAgentProgram (command : string) =
        let command = command.Trim ()
        if command.Length = 0 then None
        elif command[0] = '"' || command[0] = '\'' then
            let endQuote = command.IndexOf (command[0], 1)
            if endQuote > 1 then Some (command.Substring (1, endQuote - 1)) else None
        else
            let first = (command.Split (' ', StringSplitOptions.RemoveEmptyEntries)).[0]
            if first.IndexOfAny [|'='; '|'; ';'; '&'; '$'|] >= 0 then None
            else Some first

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

    let private programExists directories (program : string) =
        let extensions =
            if OperatingSystem.IsWindows () then
                let extensions =
                    match Environment.GetEnvironmentVariable "PATHEXT" with
                    | null -> ".COM;.EXE;.BAT;.CMD"
                    | extensions -> extensions
                "" :: List.ofArray (extensions.Split ';')
            else [""]
        if Path.IsPathRooted program ||
           program.Contains Path.DirectorySeparatorChar ||
           program.Contains Path.AltDirectorySeparatorChar then
            List.exists (fun extension -> executableFile (program + extension)) extensions
        else
            let inDirectory directory =
                List.exists (fun extension -> executableFile (Path.Combine (directory, program + extension))) extensions
            List.exists inDirectory directories

    let adapterGuide name = "https://github.com/agentclientprotocol/" + name

    let private prepareAdapter resolve exists cli adapter variable =
        match resolve adapter with
        | Ok path -> Ok (DirectCommand (path, [], [(variable, cli)]))
        | Error (Invalid message) -> Error (ManualSetup (message, ""))
        | Error Missing when OperatingSystem.IsWindows () ->
            let message = "Install the ACP adapter using its official instructions, then re-check."
            Error (ManualSetup (message, adapterGuide adapter))
        | Error Missing when not (exists "node" && exists "npm") ->
            let message = "Install Node.js and npm to install the ACP adapter, then re-check."
            Error (ManualSetup (message, "https://nodejs.org/en/download"))
        | Error Missing -> Error (InstallAdapter adapter)

    /// Resolve once for both the setup view and launch. Invalid overrides never fall back to PATH.
    let prepareWith resolve exists provider (command : string) =
        if customCommand provider command then
            match tryGetAgentProgram command with
            | Some program when not (exists program) ->
                Error (ManualSetup ("Gaia cannot find the custom agent executable '" + program + "'.", ""))
            | _ -> Ok (CustomCommand (command.Trim ()))
        else
            let spec = find provider
            match resolve spec.ProviderCli with
            | Error (Invalid message) -> Error (ManualSetup (message, ""))
            | Error Missing ->
                let message = "Install " + spec.ProviderCli + " and put it on PATH, or choose its executable path."
                Error (ManualSetup (message, spec.ProviderGuide))
            | Ok cli ->
                match spec.ProviderTransport with
                | Native args -> Ok (DirectCommand (cli, args, []))
                | Adapter (adapter, variable) -> prepareAdapter resolve exists cli adapter variable

    let prepare provider command =
        refreshPath ()
        let paths = trustedPathDirectories ()
        prepareWith (resolveFrom paths) (programExists paths) provider command

    let startInfo launch =
        match launch with
        | DirectCommand (executable, arguments, environment) ->
            let info = Diagnostics.ProcessStartInfo executable
            info.Environment["PATH"] <- String.Join (Path.PathSeparator, trustedPathDirectories ())
            for argument in arguments do info.ArgumentList.Add argument
            for (key, value) in environment do info.Environment[key] <- value
            info
        | CustomCommand command when OperatingSystem.IsWindows () ->
            Diagnostics.ProcessStartInfo ("cmd.exe", "/c " + command)
        | CustomCommand command -> Diagnostics.ProcessStartInfo ("/bin/sh", [|"-c"; command|])

    /// Interpret only documented status results; never retain or log identity output.
    let private classifyLoginStatus provider exitCode (stdout : string) (stderr : string) =
        let contains (text : string) (pattern : string) =
            text.IndexOf (pattern, StringComparison.OrdinalIgnoreCase) >= 0
        let signedOut text = contains text "not signed in" || contains text "not logged in"
        if provider = "Claude Code" then
            try
                let json = JsonNode.Parse stdout
                match json["loggedIn"] with
                | null -> LoginUnavailable
                | value when value.GetValue<bool> () && exitCode = 0 -> LoginReady
                | value when not (value.GetValue<bool> ()) && exitCode = 1 -> LoginSignedOut
                | _ -> LoginUnavailable
            with _ -> LoginUnavailable
        elif exitCode = 0 then LoginReady
        elif exitCode = 1 && (signedOut stdout || signedOut stderr) then LoginSignedOut
        else LoginUnavailable

    /// A bounded, read-only executable call. Both streams are drained and discarded after classification.
    let private tryRunLoginCommand (executable : string) (arguments : string list) =
        task {
            try
                let info = startInfo (DirectCommand (executable, arguments, []))
                info.UseShellExecute <- false
                info.CreateNoWindow <- true
                info.RedirectStandardOutput <- true
                info.RedirectStandardError <- true
                info.RedirectStandardInput <- true
                info.Environment.Remove "ANTHROPIC_API_KEY" |> ignore<bool>
                info.Environment.Remove "ANTHROPIC_BASE_URL" |> ignore<bool>
                use statusProcess = Diagnostics.Process.Start info
                statusProcess.StandardInput.Close ()
                let stdout = statusProcess.StandardOutput.ReadToEndAsync ()
                let stderr = statusProcess.StandardError.ReadToEndAsync ()
                use timeout = new CancellationTokenSource (TimeSpan.FromSeconds 8.)
                try
                    do! statusProcess.WaitForExitAsync timeout.Token
                    let! outText = stdout.WaitAsync timeout.Token
                    let! errText = stderr.WaitAsync timeout.Token
                    return Some (statusProcess.ExitCode, outText, errText)
                with :? OperationCanceledException ->
                    try statusProcess.Kill true with _ -> ()
                    return None
            with _ -> return None }

    /// Only recognized official clients are queried. Custom shell commands are never executed as a probe.
    let checkLoginStatusWithExecutable provider executable =
        task {
            let args = (find provider).ProviderStatus
            let (helpArgs, flag) = ([args.Head; "--help"], List.last args)
            let! helpOpt = tryRunLoginCommand executable helpArgs
            match helpOpt with
            | Some (0, output, errors) when (output + errors).IndexOf (flag, StringComparison.OrdinalIgnoreCase) >= 0 ->
                let! resultOpt = tryRunLoginCommand executable args
                match resultOpt with
                | Some (code, output, errors) -> return classifyLoginStatus provider code output errors
                | None -> return LoginUnavailable
            | _ -> return LoginUnavailable }

    let beginLoginStatus provider command =
        let executableOpt =
            if not (customCommand provider command) then
                Result.toOption (resolveExecutable (find provider).ProviderCli)
            else
                // A custom command is probed only when it is the official Claude executable itself.
                match tryGetAgentProgram command with
                | Some program when Path.GetFileNameWithoutExtension program = "claude" ->
                    if Path.IsPathFullyQualified program && executableFile program then Some program
                    elif program = "claude" then Result.toOption (resolveExecutable "claude")
                    else None
                | _ -> None
        match executableOpt with
        | Some path -> Task.Run<AgentLoginStatus> (fun () -> checkLoginStatusWithExecutable provider path)
        | None -> Task.FromResult LoginUnavailable

    let private quotePath (path : string) =
        if OperatingSystem.IsWindows () then "& '" + path.Replace ("'", "''") + "'"
        else "'" + path.Replace ("'", "'\"'\"'") + "'"

    let signInCommand provider (command : string) =
        if customCommand provider command then command.Trim () + Constants.Gaia.ChatAgentSignInArguments
        else
            let spec = find provider
            let cli =
                match getExecutableOverride spec.ProviderCli with
                | "" -> spec.ProviderCli
                | path -> quotePath path
            String.concat " " (cli :: spec.ProviderLogin)

    /// Only the two published adapters have an installation action. Sign-in is always manual.
    let adapterScript adapter =
        let known =
            Constants.Gaia.ChatProvidersDefault |> List.exists (fun spec ->
                match spec.ProviderTransport with
                | Adapter (name, _) -> name = adapter
                | Native _ -> false)
        if not known then Error "Unknown ACP adapter."
        elif not (OperatingSystem.IsLinux () || OperatingSystem.IsMacOS ()) then Error "Follow the adapter installation instructions."
        else
            try
                let root = canonicalPotentialDirectory 0 (DirectoryInfo (gaiaDataDirectory ()))
                let project =
                    if String.IsNullOrWhiteSpace ExecutableProjectRoot then ""
                    else canonicalDirectory 0 (DirectoryInfo ExecutableProjectRoot)
                if not (executablePathOutsideProject project root) then Error "Set XDG_DATA_HOME outside the open project, then re-check."
                else
                    let prefix = quotePath (Path.Combine (root, "agent-tools"))
                    Ok ("npm install -g --prefix " + prefix + " @agentclientprotocol/" + adapter)
            with _ -> Error "Choose a valid user data directory outside the open project."

    /// Linux terminals with a wait mode let Gaia re-check after npm exits.
    type Terminal =
        { TerminalPath : string
          TerminalArguments : string list
          WaitForExit : bool }

    let tryFindTerminal () =
        if not (OperatingSystem.IsLinux ()) then None
        else
            let paths = trustedPathDirectories ()
            [("gnome-terminal", ["--wait"; "--"], true)
             ("xterm", ["-e"], true)
             ("x-terminal-emulator", ["-e"], false)]
            |> List.tryPick (fun (name, args, wait) ->
                match resolveFrom paths name with
                | Ok path -> Some { TerminalPath = path; TerminalArguments = args; WaitForExit = wait }
                | Error _ -> None)

    let private waitForInstall (child : Diagnostics.Process) =
        task {
            use child = child
            use timeout = new CancellationTokenSource (TimeSpan.FromMinutes 30.)
            try
                do! child.WaitForExitAsync timeout.Token
                return child.ExitCode = 0
            with :? OperationCanceledException -> return false }

    let installAdapter terminal adapter =
        adapterScript adapter |> Result.bind (fun script ->
            try
                let args = terminal.TerminalArguments @ ["/bin/sh"; "-c"; script]
                let info = startInfo (DirectCommand (terminal.TerminalPath, args, []))
                info.UseShellExecute <- false
                info.WorkingDirectory <- Environment.GetFolderPath Environment.SpecialFolder.UserProfile
                let child = Diagnostics.Process.Start info
                if terminal.WaitForExit then Ok (Some (waitForInstall child))
                else
                    child.Dispose ()
                    Ok None
            with exn -> Error ("Could not open a terminal. " + exn.Message))
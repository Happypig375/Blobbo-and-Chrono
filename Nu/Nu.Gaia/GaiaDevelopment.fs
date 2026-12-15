// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Net
open System.Net.Sockets
open System.Security.Cryptography
open System.Threading
open System.Threading.Tasks

/// Each build owns a fresh checkout. Only a running, probed replacement can request retirement of its predecessor.
[<RequireQualifiedAccess>]
module GaiaDevelopment =

    let private project = Path.Combine ("Projects", "Breakout ImSim")
    let private output = Path.Combine ("bin", "Debug", "net11.0")

    let private hash path =
        use stream = File.OpenRead path
        Convert.ToHexString (SHA256.HashData stream)

    let identity editor engine plugin =
        String.concat " " [hash editor; hash engine; hash plugin]

    let tryReadContext expected lines =
        match lines with
        | [|actual; context|] when actual = expected && not (String.IsNullOrEmpty context) -> Some context
        | _ -> None

    // The editor receives one lifetime command over its private standard input. Closing the launcher
    // releases a pending preview, but never closes an editor that could have accepted work.
    type Phase =
        | Preview
        | Probed
        | Opening
        | Editing of initialContext : string
        | Retained

    type Session =
        { ProjectPath : string
          Port : int
          Command : Task<string>
          mutable Phase : Phase }

    let mutable private SessionOpt : Session option = None

    let configure projectPath port =
        let command = Task.Run<string> (fun () -> Console.ReadLine ())
        SessionOpt <- Some { ProjectPath = projectPath; Port = port; Command = command; Phase = Preview }

    let tryGetSession () = SessionOpt
    let isPreview () =
        match SessionOpt with
        | Some { Phase = Preview | Probed } -> true
        | _ -> false

    let noteProbe () =
        match SessionOpt with
        | Some session when session.Phase = Preview -> session.Phase <- Probed
        | _ -> ()

    let retain () =
        match SessionOpt with
        | Some session -> session.Phase <- Retained
        | None -> ()

    /// Run on the main thread after the editor has processed input and pending tools.
    let update session getContext markReady closeAdmission =
        match session.Phase with
        | Preview -> session.Command.IsCompleted
        | Probed ->
            session.Phase <- Opening
            session.Command.IsCompleted
        | Opening ->
            let context = getContext ()
            markReady context
            session.Phase <- Editing context
            false
        | Editing initialContext when session.Command.IsCompleted ->
            session.Phase <- Retained
            session.Command.IsCompletedSuccessfully && not (String.IsNullOrEmpty session.Command.Result) &&
            initialContext = session.Command.Result && initialContext = getContext () && closeAdmission ()
        | Editing _ | Retained -> false

    let markReady directory editor engine projectPath context =
        let path = Path.Combine (directory, "development.ready")
        File.WriteAllLines (path + ".tmp", [|identity editor engine projectPath; context|])
        File.Move (path + ".tmp", path)

    (* Launcher *)

    let private start directory executable arguments redirectInput =
        let info = ProcessStartInfo (executable, WorkingDirectory = directory, UseShellExecute = false,
                                    RedirectStandardInput = redirectInput)
        for argument in arguments do info.ArgumentList.Add argument
        Process.Start info

    let private runCommand directory executable arguments =
        use child = start directory executable arguments false
        if not (child.WaitForExit 900000) then
            child.Kill true
            failwith (executable + " timed out.")
        if child.ExitCode <> 0 then failwith (executable + " failed.")

    let private build source =
        let directory = Directory.CreateTempSubdirectory "Nu.Gaia-"
        let root = directory.FullName
        printfn "Building in %s" root
        let archive = Path.Combine (root, "source.zip")
        runCommand source "git" ["archive"; "-0"; "--format=zip"; "--output"; archive; "HEAD"]
        ZipFile.ExtractToDirectory (archive, root)
        File.Delete archive
        runCommand root "dotnet" ["build"; "Nu/Nu.Gaia/Nu.Gaia.fsproj"; "-m:4"; "-p:GaiaDevelopment=true"]
        root

    let private launch root =
        let directory = Path.Combine (root, "Nu", "Nu.Gaia", output)
        let editor = Path.Combine (directory, "Nu.Gaia.dll")
        let engine = Path.Combine (directory, "Nu.dll")
        let plugin = Path.Combine (root, project, output, "Breakout ImSim.dll")
        let expected = identity editor engine plugin
        let path = Path.Combine (directory, "development.ready")
        if File.Exists path then failwith "Expected a fresh build directory."
        use listener = new TcpListener (IPAddress.Loopback, 0)
        listener.Start ()
        let port = (listener.LocalEndpoint :?> IPEndPoint).Port
        listener.Stop ()
        let child = start directory "dotnet" [editor; "--development-preview"; plugin; string port] true
        try
            printfn "Preview %d at http://localhost:%d/mcp. Approve your client and call get_editor_state." child.Id port
            let timer = Stopwatch.StartNew ()
            while not (File.Exists path) && not child.HasExited && timer.Elapsed < TimeSpan.FromMinutes 3.0 do
                Thread.Sleep 100
            if child.HasExited || not (File.Exists path) then failwith "Preview exited or timed out."
            match tryReadContext expected (File.ReadAllLines path) with
            | Some context ->
                printfn "Ready %d on port %d. Gaia, Nu and project SHA-256 hashes %s" child.Id port expected
                (child, context)
            | None -> failwith "Unexpected build or incomplete readiness response."
        with _ ->
            child.StandardInput.Close ()
            child.Dispose ()
            reraise ()

    let private retire (context : string) (editor : Process) =
        try
            if not editor.HasExited then
                editor.StandardInput.WriteLine context
                if not (editor.WaitForExit 5000) then
                    printfn "Kept editor %d open. Check it for work and close it manually." editor.Id
        finally editor.Dispose ()

    /// Build committed source only. Keep the previous editor usable throughout compilation and preview.
    let run source =
        let rec loop (currentOpt : Process option) =
            printfn "Enter build to launch HEAD, or quit to leave any active editor open."
            match Console.ReadLine () with
            | "build" ->
                let nextOpt =
                    try Some (launch (build source))
                    with exn ->
                        eprintfn "No switch. %s" exn.Message
                        None
                match nextOpt with
                | Some (editor, context) ->
                    try if not editor.HasExited then Option.iter (retire context) currentOpt
                    with exn -> eprintfn "Check the previous editor. %s" exn.Message
                    loop (Some editor)
                | None -> loop currentOpt
            | "quit" | null ->
                currentOpt |> Option.iter (fun editor ->
                    editor.StandardInput.Close ()
                    editor.Dispose ())
            | _ -> loop currentOpt
        loop None
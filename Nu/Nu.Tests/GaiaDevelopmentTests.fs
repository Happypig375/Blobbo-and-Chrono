// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.IO
open System.Threading.Tasks
open NUnit.Framework
open Nu.Gaia
module GaiaDevelopmentTests =

    let private makeSession phase command : GaiaDevelopment.Session =
        { ProjectPath = "Sample.dll"; Port = 0; Command = command; Phase = phase }

    let private unexpected _ = failwith "Unexpected editor action."

    let [<Test>] ``A probe must be followed by an editor frame before publishing readiness.`` () =
        let command = TaskCompletionSource<string> ()
        let session = makeSession GaiaDevelopment.Preview command.Task
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)
        session.Phase <- GaiaDevelopment.Probed
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)
        let mutable published = ""
        let markReady context = published <- context
        Assert.IsFalse (GaiaDevelopment.update session (fun () -> "initial") markReady unexpected)
        Assert.Equal ("initial", published)
        Assert.Equal (GaiaDevelopment.Editing "initial", session.Phase)
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)

    let [<Test>] ``Only a matching replacement retires a pristine editor and only once.`` () =
        let session = makeSession (GaiaDevelopment.Editing "same") (Task.FromResult "same")
        Assert.IsTrue (GaiaDevelopment.update session (fun () -> "same") unexpected (fun () -> true))
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)

    let [<Test>] ``Never close admission when state changed on either side.`` () =
        for (current, replacement) in [("changed", "same"); ("same", "changed"); ("changed", "changed")] do
            let session = makeSession (GaiaDevelopment.Editing "same") (Task.FromResult replacement)
            Assert.IsFalse (GaiaDevelopment.update session (fun () -> current) unexpected unexpected)

    let [<Test>] ``Busy editors keep running even after becoming idle.`` () =
        let session = makeSession (GaiaDevelopment.Editing "same") (Task.FromResult "same")
        Assert.IsFalse (GaiaDevelopment.update session (fun () -> "same") unexpected (fun () -> false))
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)

    let [<Test>] ``Losing the launcher closes only a pending preview.`` () =
        for phase in [GaiaDevelopment.Preview; GaiaDevelopment.Probed; GaiaDevelopment.Editing "same"; GaiaDevelopment.Retained] do
            let session = makeSession phase (Task.FromResult null)
            Assert.Equal ((phase = GaiaDevelopment.Preview || phase = GaiaDevelopment.Probed), GaiaDevelopment.update session unexpected unexpected unexpected)

    let [<Test>] ``A failed command cannot retire the active editor.`` () =
        let session = makeSession (GaiaDevelopment.Editing "same") (Task.FromException<string> (IOException ()))
        Assert.IsFalse (GaiaDevelopment.update session unexpected unexpected unexpected)

    let [<Test>] ``Readiness covers all three assemblies and the context in paths containing spaces.`` () =
        let directory = Directory.CreateTempSubdirectory "Gaia development "
        try
            let write name =
                let path = Path.Combine (directory.FullName, name)
                File.WriteAllText (path, name)
                path
            let editor = write "Gaia.dll"
            let engine = write "Nu.dll"
            let plugin = write "Sample Game.dll"
            GaiaDevelopment.markReady directory.FullName editor engine plugin "context"
            let lines = File.ReadAllLines (Path.Combine (directory.FullName, "development.ready"))
            let read () = GaiaDevelopment.tryReadContext (GaiaDevelopment.identity editor engine plugin) lines
            Assert.Equal (Some "context", read ())
            for path in [editor; engine; plugin] do
                File.AppendAllText (path, "changed")
                Assert.Equal (None, read ())
                File.WriteAllText (path, Path.GetFileName path)
        finally directory.Delete true

    let [<Test>] ``Reject a partial or malformed readiness response.`` () =
        for lines in [ [||]; [|"hash"|]; [|"hash"; ""|]; [|"hash"; "context"; "extra"|] ] do
            Assert.Equal (None, GaiaDevelopment.tryReadContext "hash" lines)
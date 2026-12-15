// Gaia - The Nu Game Engine editor.
// Required Notice:
// Copyright (C) Bryan Edds.
// Gaia - The Nu Game Engine editor is licensed under the Nu Game Engine Noncommercial License.
// See: https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Gaia
open System
open System.IO
open Prime
open Nu
open Nu.Gaia
module Program =

    let private run () =
        Directory.SetCurrentDirectory AppContext.BaseDirectory
        let (gaiaState, targetDir, plugin) = Nu.initPlus (fun () -> Gaia.selectNuPlugin (GaiaPlugin ()))
        Gaia.run gaiaState targetDir plugin

    let [<EntryPoint; STAThread>] main args =
        match args with
        | [|"--develop"; source|] ->
            GaiaDevelopment.run (Path.GetFullPath source)
            Constants.Engine.ExitCodeSuccess
        | [|"--development-preview"; projectPath; port|] when Console.IsInputRedirected ->
            GaiaDevelopment.configure projectPath (int port)
            run ()
        | _ -> run ()
# Rebuild Gaia from an external agent

Use this experimental launcher to try committed changes to Nu or Gaia in a disposable Breakout ImSim project. Keep the agent outside the editor so its conversation survives the switch. Use a trusted local checkout. Each build executes the code at its Git HEAD.

## Start a session

From the repository root with Git and the .NET 11 SDK on PATH, run

```sh
dotnet build Nu/Nu.Gaia/Nu.Gaia.fsproj -p:GaiaDevelopment=true
dotnet Nu/Nu.Gaia/bin/Debug/net11.0/Nu.Gaia.dll --develop .
```

1. Enter `build` on the launcher's standard input. It exports HEAD into a fresh temporary directory and builds Gaia and Breakout there. Uncommitted edits stay in your checkout.
2. Connect an external Model Context Protocol (MCP) client to the printed localhost URL once the server is listening. Request the tool list, approve that client in the preview, then call `get_editor_state`. During preview this is the only available call. The preview waits up to three minutes.
3. Wait for `Ready`. Check the project path in the response and the process ID, port and SHA-256 hashes of Gaia, Nu and the project in the terminal.
4. Commit a source change locally. Send `build` again on the same input. Keep the old connection until the new client session is approved and the replacement reports ready. Continue on the new URL. Each build has its own client approvals and settings.
5. Enter `quit` to stop the launcher. Close any remaining editor windows normally. After saving anything you need, remove the temporary build directories printed by the launcher. They can take several gigabytes each.

## Check recovery

While the first editor is running, try a local commit with a compiler error in Gaia. After the build fails, call `get_editor_state` on the original URL. The original process should still answer. Fix the error in another commit, rebuild and probe the replacement. A preview that exits, times out or reports unexpected hashes also leaves the old editor alone.

Only an untouched, idle editor with matching project context can close automatically. Try editing a property or typing a chat draft before the next rebuild. The old window should stay open for you to review. Save changes outside the temporary directory before removing it.

The launcher never replays tools or moves unsaved edits, undo history, in-editor conversations or provider credentials. It does not recover an editor after a crash following a successful switch. The normal Gaia launch does not start this workflow.

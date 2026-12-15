# Breakout ImSim MCP check

This Python 3 check uses Gaia's built-in MCP tools and the Breakout ImSim sample. It needs no Python packages, model, or API key.

1. Build Gaia and Breakout ImSim and open Breakout ImSim in Gaia. Use a disposable editor session because the check selects Gameplay and advances the live world. Pause Gaia and dismiss any dialogs.
2. Open Gaia's **Mcp** panel. Enable Read and Write, keep Execute disabled, and start the local server. The script connects to loopback only. Use `--port` if the panel shows a port other than 8800.
3. From this directory run the command below. On first use, Gaia may report that **Gaia Breakout Check** awaits approval. The script exits 1 before changing the world. If you trust the client, choose **Approve** for it in the **Mcp** panel and run again.

```sh
python3 check_breakout_mcp.py --output ./breakout-mcp-results
```

The run selects Gameplay, advances 60 updates to reach the scene, then verifies that the Ball moves during 30 more updates and Gaia stays paused after each batch. It validates both renderer PNGs and writes `editor.png` and `viewport.png` into the output directory. A successful check exits 0. Use a fresh output directory to keep results from separate runs.

With the checked scene still paused, run the deliberate failure case.

```sh
python3 check_breakout_mcp.py --negative
```

The expected result is exit 1 with a `get_property` error naming `GaiaBreakoutCheckMissingProperty`. The check first confirms it can read the Ball's Position, so an approval, connection, or missing entity error is a different failure. Stop the MCP server or forget the test client in the panel when you finish.

Run the offline regression suite with Python 3.

```sh
python3 -m unittest -v test_check_breakout_mcp
```

The offline suite uses a loopback fixture. It checks the MCP handshake and approval error, CLI exits, the fixed-frame and pause checks, and PNG validation.

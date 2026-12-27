# Box2D desktop probe

From this directory with .NET 11, run `bash compare.sh`. For a single backend, run
`dotnet run -c Release --project Managed`, substituting `Bindings` or `Hugh` as needed.
Each program runs in a separate process. The comparison script disables tiering and
ReadyToRun for all three, reports native loading failures and makes three timed runs.

| Project | Package | Scope |
| --- | --- | --- |
| Managed | [Box2D.NET 3.1.654](https://www.nuget.org/packages/Box2D.NET/3.1.654) | Current C# port |
| Bindings | [Box2D.NET.Bindings.Release 3.1.0](https://www.nuget.org/packages/Box2D.NET.Bindings.Release/3.1.0) | Native 3.1 C API |
| Hugh | [HughPH.Box2D 2026.11.27.1920](https://www.nuget.org/packages/HughPH.Box2D/2026.11.27.1920) | Native 3.2, one worker explicitly selected |

First check 32 separate worlds for disposal, floor contacts and spring lengths. Then throw
one ring and 32 rings. Each ring has 13 dynamic circles and 24 distance springs.
Run at 60 Hz, four substeps, no sleeping. The rings hit a floor. Circles ignore each other.
After 600 warmup frames, sample 1,800 frames with fresh throws every 120 frames. Check
finite positions, containment, takeoff and landing. Exit codes include world disposal.

Report step latency and all-position readback separately in microseconds. The step timer
excludes velocity writes, rendering, validation and construction. Allocation counts cover
the current managed thread over the whole measured loop. They exclude native allocations.
The height sum includes warmup and helps spot changed trajectories. Versions can differ
numerically. Repetitions on shared hosts are useful for regressions, not hardware rankings.

The workflow reports a known Linux packaging failure separately. HughPH's bundled Linux
binaries import GLIBC_2.43. On Ubuntu 24.04 it also runs with the same upstream
[3.2.0 source](https://github.com/erincatto/box2d/tree/178495ba35695aefe9c321e569d2277f06db3b90)
built locally. A green job can include a documented unsupported package. Inspect each summary.

These probes leave the engine untouched. A switch still needs complete API coverage, callbacks,
contacts, units, application startup, asset loading, editor reload, mobile builds, device runs
and application-level profiles.
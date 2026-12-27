using System;
using System.Diagnostics;
using System.Globalization;
using System.Numerics;
using System.Runtime.InteropServices;

namespace Box2DProbe;

internal static class Program
{
    private const int Rim = 12;
    private const int Bodies = Rim + 1;
    private const int Steps = 1800;
    private const float Radius = 1.125f;
    private const float Node = 0.28125f;

    private static void Check (bool condition, string message)
    {
        if (!condition) throw new InvalidOperationException (message);
    }

    private static void Smoke ()
    {
        for (int cycle = 0; cycle < 32; ++cycle)
        {
            using ISimulation world = new Simulation ();
            var left = world.AddBall (new Vector2 (0, 3), 0.25f);
            var right = world.AddBall (new Vector2 (1, 3), 0.25f);
            world.Spring (left, right, 1);
            for (int i = 0; i < 240; ++i) world.Step ();
            Vector2 a = world.Position (left), b = world.Position (right);
            Check (MathF.Abs (a.Y - 0.25f) < 0.025f && MathF.Abs (b.Y - 0.25f) < 0.025f,
                $"Unexpected floor contact in world {cycle} at {a}, {b}.");
            Check (MathF.Abs (Vector2.Distance (a, b) - 1) < 0.02f, "Unexpected spring length.");
        }
    }

    private static void AddRing (ISimulation world, int index)
    {
        Vector2 center = new (index * 5, 3);
        int hub = world.AddBall (center, 13.0f / 32);
        Check (hub == index * Bodies, "Unexpected body index.");
        float chord = 2 * Radius * MathF.Sin (MathF.PI / Rim);
        for (int i = 0; i < Rim; ++i)
        {
            float angle = MathF.Tau * i / Rim;
            int point = world.AddBall (center + Radius * new Vector2 (MathF.Cos (angle), MathF.Sin (angle)), Node);
            world.Spring (hub, point, Radius);
        }
        for (int i = 0; i < Rim; ++i)
            world.Spring (hub + 1 + i, hub + 1 + (i + 1) % Rim, chord);
    }

    private static void Measure (int rings)
    {
        using ISimulation world = new Simulation ();
        for (int i = 0; i < rings; ++i) AddRing (world, i);
        int count = rings * Bodies;
        var elapsed = new long[Steps];
        var readback = new long[Steps];
        var pose = new Vector2[count];
        double checksum = 0;
        long allocated = 0;
        // Keep contact and release work in the sample. Exclude validation and scene construction.
        for (int frame = -600; frame < Steps; ++frame)
        {
            if (frame == 0) allocated = GC.GetAllocatedBytesForCurrentThread ();
            if (frame % 120 == 0)
            {
                var throwVelocity = new Vector2 (frame % 240 == 0 ? 2 : -2, 6);
                for (int i = 0; i < count; ++i) world.SetVelocity (i, throwVelocity);
            }
            long start = Stopwatch.GetTimestamp ();
            world.Step ();
            long stepped = Stopwatch.GetTimestamp ();
            for (int i = 0; i < count; ++i) pose[i] = world.Position (i);
            long end = Stopwatch.GetTimestamp ();
            if (frame >= 0)
            {
                elapsed[frame] = stepped - start;
                readback[frame] = end - stepped;
            }
            for (int i = 0; i < count; ++i)
            {
                Vector2 p = pose[i];
                if (!(MathF.Abs (p.X) < 999 && p.Y > 0 && p.Y < 10))
                    throw new InvalidOperationException ($"Escaped or non-finite body {i} on frame {frame} at {p}.");
                checksum += p.Y;
            }
            if (frame % 120 == 60) Check (pose[0].Y > 1.65f, "Throw failed to leave floor.");
            if (frame % 120 == 119) Check (pose[0].Y < 1.6f, "Ring failed to settle.");
        }
        allocated = GC.GetAllocatedBytesForCurrentThread () - allocated;
        Array.Sort (elapsed);
        Array.Sort (readback);
        double Us (long ticks) => ticks * 1e6 / Stopwatch.Frequency;
        Console.WriteLine ($"{rings},{Steps},{Us (elapsed[Steps / 2]):F3},{Us (elapsed[Steps * 95 / 100]):F3}," +
            $"{Us (elapsed[Steps * 99 / 100]):F3},{Us (readback[Steps / 2]):F3}," +
            $"{allocated / (double) Steps:F1},{checksum:F2}");
    }

    private static void Main ()
    {
        CultureInfo.CurrentCulture = CultureInfo.InvariantCulture;
        Console.WriteLine ($"{typeof (Program).Assembly.GetName ().Name} {RuntimeInformation.RuntimeIdentifier} " +
            $"{RuntimeInformation.FrameworkDescription}, {RuntimeInformation.OSDescription}");
        Smoke ();
        Console.WriteLine ("rings,frames,step_p50_us,step_p95_us,step_p99_us,positions_p50_us,thread_alloc_bytes_per_frame,sum_y");
        Measure (1);
        Measure (32);
    }
}

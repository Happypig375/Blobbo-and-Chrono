// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
#nowarn "51"
open System
open System.Diagnostics
open System.Numerics
open NUnit.Framework
open SDL
open Prime
open Nu
open Nu.Tests
module WorldTests =

    let [<Test>] ``Run empty frame then clean up.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true } (TestPlugin ())
        let result = World.runWithCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world
        Assert.Equal (Constants.Engine.ExitCodeSuccess, result)

    let [<Test>] ``Scaled game time advances by the time scalar, and unscaled game time regardless.`` () =
        Nu.init ()
        let tickDeltaOverride = Stopwatch.Frequency / 10L // a tenth of a second per frame
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        World.setTimeScalar 0.5f world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 10L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (GameTime.ofSeconds 1.0, world.UnscaledTime)
        Assert.Equal (GameTime.ofSeconds 0.5, world.ScaledTime)
        World.setTimeScalar 0.0f world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 15L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (GameTime.ofSeconds 1.5, world.UnscaledTime)
        Assert.Equal (GameTime.ofSeconds 0.5, world.ScaledTime)
        Assert.Equal (GameTime.zero, world.ScaledDelta)
        World.cleanUp world

    let [<Test>] ``With a tick delta override, each frame advances time by exactly it, faster than real time.`` () =
        Nu.init ()
        let tickDeltaOverride = Stopwatch.Frequency // a whole second per frame
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true; TickDeltaOverride = Some tickDeltaOverride } (TestPlugin ())
        let stopwatch = Stopwatch.StartNew ()
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 10L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.Equal (tickDeltaOverride, world.TickDelta)
        Assert.Equal (tickDeltaOverride * 10L, world.TickTime)
        Assert.Equal (10.0f, world.ClockTime)
        Assert.IsTrue (stopwatch.Elapsed.TotalSeconds < 10.0)
        World.cleanUp world

    let [<Test>] ``Simulated keyboard keys are pressed, held and released without a window.`` () =
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true } (TestPlugin ())
        let changes = Collections.Generic.List ()
        World.monitorLambda (fun event _ -> changes.Add (event.Data.KeyboardKey, event.Data.Down); Cascade) Game.KeyboardKeyChangeEvent Game world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        World.simulateKeyboardKeyChange KeyboardKey.W true world
        World.simulateKeyboardKeyChange KeyboardKey.LShift true world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 2L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyPressed KeyboardKey.W world)
        Assert.IsTrue (World.isKeyboardShiftDown world)
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 3L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyDown KeyboardKey.W world)
        Assert.IsFalse (World.isKeyboardKeyPressed KeyboardKey.W world)
        World.releaseSimulatedInput world
        World.runWithoutCleanUp (fun world -> world.UpdateTime < 4L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
        Assert.IsTrue (World.isKeyboardKeyReleased KeyboardKey.W world)
        Assert.IsFalse (World.isKeyboardShiftDown world)
        Assert.AreEqual (4, changes.Count)
        Assert.AreEqual ([(KeyboardKey.W, true); (KeyboardKey.LShift, true)], changes |> Seq.take 2 |> List.ofSeq)
        Assert.AreEqual (set [(KeyboardKey.W, false); (KeyboardKey.LShift, false)], changes |> Seq.skip 2 |> Set.ofSeq)
        World.cleanUp world

    let [<Test>] ``Touch changes retain contact identity and queue order within a frame.`` () =

        // listen for native touch changes in a headless game
        Nu.init ()
        let world = World.makeStub (constant None) { WorldConfig.defaultConfig with Accompanied = true } (TestPlugin ())
        let changes = Collections.Generic.List ()
        World.monitorLambda (fun event _ -> changes.Add event.Data; Cascade) Game.TouchChangeEvent Game world
        Assert.IsTrue (SDL3.SDL_InitSubSystem SDL_InitFlags.SDL_INIT_EVENTS)
        try

            // feed the SDL queue with contacts sharing a finger id on different devices
            let push (evt : SDL_Event) =
                let mutable evt = evt
                Assert.IsTrue (SDL3.SDL_PushEvent &&evt)
            let finger phase contact =
                let mutable evt = SDL_Event ()
                evt.tfinger.``type`` <- phase
                evt.tfinger.touchID <- LanguagePrimitives.EnumOfValue contact.TouchId
                evt.tfinger.fingerID <- LanguagePrimitives.EnumOfValue contact.FingerId
                evt.tfinger.windowID <- LanguagePrimitives.EnumOfValue contact.WindowId
                evt.tfinger.timestamp <- contact.Timestamp
                evt.tfinger.x <- contact.Position.X
                evt.tfinger.y <- contact.Position.Y
                push evt
            let window phase =
                let mutable evt = SDL_Event ()
                evt.window.``type`` <- phase
                push evt

            // cross the drags, cancel one without a window and release the other
            let a = { TouchId = 0x100000001UL; FingerId = 0x200000001UL; WindowId = 3u; Timestamp = 1UL; Position = v2 0.1f 0.2f }
            let b = { a with TouchId = 1UL; Timestamp = 2UL; Position = v2 0.8f 0.7f }
            let a' = { a with Timestamp = 3UL; Position = b.Position }
            let b' = { b with Timestamp = 4UL; Position = a.Position }
            let canceled = { a' with WindowId = 0u; Timestamp = 5UL }
            finger SDL_EventType.SDL_EVENT_FINGER_DOWN a
            finger SDL_EventType.SDL_EVENT_FINGER_DOWN b
            finger SDL_EventType.SDL_EVENT_FINGER_MOTION a'
            finger SDL_EventType.SDL_EVENT_FINGER_MOTION b'
            finger SDL_EventType.SDL_EVENT_FINGER_CANCELED canceled
            finger SDL_EventType.SDL_EVENT_FINGER_UP b'

            // interrupt two drags and reuse the contact for a tap
            finger SDL_EventType.SDL_EVENT_FINGER_DOWN a
            window SDL_EventType.SDL_EVENT_WINDOW_FOCUS_LOST
            finger SDL_EventType.SDL_EVENT_FINGER_DOWN b
            window SDL_EventType.SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED
            finger SDL_EventType.SDL_EVENT_FINGER_DOWN a
            finger SDL_EventType.SDL_EVENT_FINGER_UP a

            // verify every transition reaches one subscription before the next frame
            World.runWithoutCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world |> ignore
            let expected =
                [TouchDown a; TouchDown b; TouchMotion a'; TouchMotion b'; TouchCancel canceled; TouchUp b'
                 TouchDown a; TouchReset; TouchDown b; TouchReset; TouchDown a; TouchUp a]
            Assert.AreEqual (expected, List.ofSeq changes)
        finally
            SDL3.SDL_QuitSubSystem SDL_InitFlags.SDL_INIT_EVENTS
            World.cleanUp world

    let [<Test; Category "Integration">] ``Run integration frame then clean up.`` () =
        Nu.init ()
        let worldConfig = { WorldConfig.defaultConfig with Accompanied = true }
        let windowSize = Constants.Render.DisplayVirtualResolution * Globals.Render.DisplayScalar
        match SdlDeps.tryMake worldConfig.SdlConfig false windowSize with
        | Right sdlDeps ->
            use _ = sdlDeps // bind explicitly to dispose automatically
            let windowViewport = Viewport.makeWindow1 windowSize
            let geometryViewport = Viewport.makeGeometry windowViewport.Bounds.Size
            let world = World.make (constant None) sdlDeps worldConfig windowSize geometryViewport windowViewport (TestPlugin ())
            let result = World.runWithCleanUp (fun world -> world.UpdateTime < 1L) ignore ignore ignore ignore ignore (Some ignore) world
            Assert.Equal (Constants.Engine.ExitCodeSuccess, result)
        | Left _ -> Assert.Fail ()

    let [<Test; Category "Integration">] ``Run integration frame then clean up - three times.`` () =
        for _ in 0 .. dec 3 do
            ``Run integration frame then clean up.`` ()
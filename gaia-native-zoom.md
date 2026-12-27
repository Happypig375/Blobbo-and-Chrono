# Keep a maximized Gaia window on the desktop

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-native-zoom) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-native-zoom?quick_pull=1&title=Keep+a+maximized+Gaia+window+on+the+desktop&body=When+macOS+maximizes+Gaia%2C+Nu+can+request+a+larger+window+than+the+desktop+allows+and+fall+back+to+fullscreen.%0A%0AKeep+the+desktop%E2%80%99s+chosen+size+for+a+maximized+editor+window+that+fits+at+least+one+virtual+frame.+Standalone+game+sizing+stays+unchanged.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0A1.+On+macOS%2C+start+windowed+and+choose+%2A%2AWindow+%E2%86%92+Zoom%2A%2A+or+Option-click+the+green+button.%0A2.+Repeat+%2A%2AZoom%2A%2A+to+restore+the+window.%0A%0ABefore+the+fix%2C+Zoom+switches+Gaia+to+fullscreen.+With+the+fix%2C+Gaia+stays+on+the+desktop+and+the+second+Zoom+restores+the+original+window.+A+plain+click+on+the+green+button+still+requests+fullscreen.%0A%0AThe+captures+show+Gaia%E2%80%99s+client+area+only.+Compare+the+borders+around+the+editor.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BZoom+before+%C2%B7+fullscreen%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fzoom.png%29+%7C+%21%5BZoom+after+%C2%B7+maximized+on+the+desktop%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fzoom-after.png%29+%7C) · [All changes](README.md)

When macOS maximizes Gaia, Nu can request a larger window than the desktop allows and fall back to fullscreen.

Keep the desktop’s chosen size for a maximized editor window that fits at least one virtual frame. Standalone game sizing stays unchanged.

### Reproduce in Gaia

1. On macOS, start windowed and choose **Window → Zoom** or Option-click the green button.
2. Repeat **Zoom** to restore the window.

Before the fix, Zoom switches Gaia to fullscreen. With the fix, Gaia stays on the desktop and the second Zoom restores the original window. A plain click on the green button still requests fullscreen.

The captures show Gaia’s client area only. Compare the borders around the editor.

| Before | After |
|---|---|
| ![Zoom before · fullscreen](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/zoom.png) | ![Zoom after · maximized on the desktop](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/zoom-after.png) |

### Review notes

The check invoked the native Zoom action and verified the SDL window state. The first capture also has a billboard selected. See the [mouse](gaia-mouse-offset.md) and [restore](gaia-restore-viewport.md) changes for separate fullscreen problems.

### Additional captures

**Second Zoom · windowed**

![Second Zoom · windowed](Mac/zoom-restored.png)
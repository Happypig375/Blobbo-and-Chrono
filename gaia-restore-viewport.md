# Refresh the outer viewport when restoring a smaller window

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-restore-viewport) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-restore-viewport?quick_pull=1&title=Refresh+the+outer+viewport+when+restoring+a+smaller+window&body=Gaia+can+keep+the+fullscreen+viewport+after+the+window+shrinks.+The+resize+check+uses+the+inner+scene+bounds%2C+but+Vulkan+copies+the+full+outer+viewport.%0A%0ACompare+the+window%E2%80%99s+pixel+dimensions+with+%60WindowViewport.Outer%60+before+rendering.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0AOn+Linux+with+Xvfb+and+JWM%2C+start+windowed.+Press+%2A%2AAlt%2BEnter%2A%2A%2C+wait+for+the+scene+to+appear+with+borders%2C+then+press+%2A%2AAlt%2BEnter%2A%2A+again.+Repeat+the+cycle+once+if+Gaia+remains+responsive.%0A%0ABefore+the+fix%2C+the+top+and+left+borders+remain%2C+the+right+and+bottom+panels+are+clipped%2C+and+Vulkan+reports+%60ErrorDeviceLost%60.+With+the+fix%2C+the+panels+fit+after+both+fullscreen+cycles.+%2A%2ACreate%2A%2A+works+and+Gaia+exits+normally.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BLinux+%C2%B7+clipped+after+restore%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Frestore-stock.png%29+%7C+%21%5BLinux+%C2%B7+editor+fits+after+restore%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Frestore-after.png%29+%7C) · [All changes](README.md)

Gaia can keep the fullscreen viewport after the window shrinks. The resize check uses the inner scene bounds, but Vulkan copies the full outer viewport.

Compare the window’s pixel dimensions with `WindowViewport.Outer` before rendering.

### Reproduce in Gaia

On Linux with Xvfb and JWM, start windowed. Press **Alt+Enter**, wait for the scene to appear with borders, then press **Alt+Enter** again. Repeat the cycle once if Gaia remains responsive.

Before the fix, the top and left borders remain, the right and bottom panels are clipped, and Vulkan reports `ErrorDeviceLost`. With the fix, the panels fit after both fullscreen cycles. **Create** works and Gaia exits normally.

| Before | After |
|---|---|
| ![Linux · clipped after restore](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/restore-stock.png) | ![Linux · editor fits after restore](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/restore-after.png) |

### Review notes

The failure was reproduced on Linux. The mouse change alone still left Gaia unresponsive on restore.
# Forward Command keys to ImGui on macOS

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-command-keys) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-command-keys?quick_pull=1&title=Forward+Command+keys+to+ImGui+on+macOS&body=Gaia+drops+both+Command+keys+before+ImGui+can+apply+its+macOS+shortcut+mapping.%0A%0AForward+the+left+and+right+GUI+keys+to+ImGui+as+the+corresponding+Super+keys+and+set+%60ModSuper%60.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0AClick+the+empty+viewport+on+macOS+and+press+%2A%2A%E2%8C%98N%2A%2A.+Before+the+fix%2C+the+editor+stays+on+the+scene.+With+the+fix%2C+%2A%2ACreate+a+group%2A%2A+opens%2C+just+as+it+does+with+%2A%2ACtrl%2BN%2A%2A+on+Linux+and+Windows.%0A%0ADismiss+the+dialog%2C+create+a+billboard+and+press+%2A%2A%E2%8C%98Z%2A%2A.+The+billboard+disappears.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BMac+%C2%B7+Command%2BN+before%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fcmd-before.png%29+%7C+%21%5BMac+%C2%B7+Command%2BN+after%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fcmd-after.png%29+%7C) · [All changes](README.md)

Gaia drops both Command keys before ImGui can apply its macOS shortcut mapping.

Forward the left and right GUI keys to ImGui as the corresponding Super keys and set `ModSuper`.

### Reproduce in Gaia

Click the empty viewport on macOS and press **⌘N**. Before the fix, the editor stays on the scene. With the fix, **Create a group** opens, just as it does with **Ctrl+N** on Linux and Windows.

Dismiss the dialog, create a billboard and press **⌘Z**. The billboard disappears.

| Before | After |
|---|---|
| ![Mac · Command+N before](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/cmd-before.png) | ![Mac · Command+N after](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/cmd-after.png) |

### Review notes

Some menu labels still display Ctrl. The keyboard change leaves those labels alone.

### Additional captures

**Linux · Ctrl+N**

![Linux · Ctrl+N](Linux/ctrl-n.png)

**Windows · Ctrl+N**

![Windows · Ctrl+N](Windows/ctrl-n.png)
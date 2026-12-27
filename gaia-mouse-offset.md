# Align ImGui clicks with the viewport’s left edge

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-mouse-offset) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-mouse-offset?quick_pull=1&title=Align+ImGui+clicks+with+the+viewport%E2%80%99s+left+edge&body=When+Gaia+has+side+borders%2C+Nu+adds+the+left+margin+to+the+mouse+position+it+sends+to+ImGui.+Clicks+land+to+the+right+of+the+pointer.%0A%0ASubtract+the+left+margin+after+scaling+to+pixels%2C+as+Nu+already+does+for+the+top+margin.+Public+mouse+motion+events+stay+unchanged.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0A1.+Start+with+a+paused%2C+empty+scene+and+keep+%60AnimatedBillboardDispatcher%60+selected.%0A2.+Enter+fullscreen+with+the+green+window+button+on+macOS+or+%2A%2AAlt%2BEnter%2A%2A+on+Linux.+Use+a+display+where+Gaia+shows+side+borders.%0A3.+Click+%2A%2ACreate%2A%2A.%0A%0ABefore+the+fix%2C+the+overlay+picker+opens.+With+the+fix%2C+a+billboard+appears+and+Gaia+shows+its+properties.+Clear+%2A%2AVisible%2A%2A+and+undo+the+edit+to+see+the+billboard+disappear+and+return.%0A%0AThe+captures+below+show+the+click+on+Linux.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BLinux+%C2%B7+clicking+Create+opens+the+overlay+picker%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fmouse-create-before.png%29+%7C+%21%5BLinux+%C2%B7+the+same+click+creates+the+billboard%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fmouse-create-after.png%29+%7C) · [All changes](README.md)

When Gaia has side borders, Nu adds the left margin to the mouse position it sends to ImGui. Clicks land to the right of the pointer.

Subtract the left margin after scaling to pixels, as Nu already does for the top margin. Public mouse motion events stay unchanged.

### Reproduce in Gaia

1. Start with a paused, empty scene and keep `AnimatedBillboardDispatcher` selected.
2. Enter fullscreen with the green window button on macOS or **Alt+Enter** on Linux. Use a display where Gaia shows side borders.
3. Click **Create**.

Before the fix, the overlay picker opens. With the fix, a billboard appears and Gaia shows its properties. Clear **Visible** and undo the edit to see the billboard disappear and return.

The captures below show the click on Linux.

| Before | After |
|---|---|
| ![Linux · clicking Create opens the overlay picker](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/mouse-create-before.png) | ![Linux · the same click creates the billboard](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/mouse-create-after.png) |

### Review notes

The same behavior was observed on macOS. The side borders remain in both builds.

### Additional captures

**Mac · overlay picker opens**

![Mac · overlay picker opens](Mac/create-before.png)

**Mac · billboard created**

![Mac · billboard created](Mac/create-after.png)
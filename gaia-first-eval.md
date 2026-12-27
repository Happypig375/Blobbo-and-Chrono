# Keep the first Gaia Interactive result on macOS and Linux

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-first-eval) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-first-eval?quick_pull=1&title=Keep+the+first+Gaia+Interactive+result+on+macOS+and+Linux&body=Gaia+removes+F%23+Interactive+startup+messages+by+splitting+the+output+on+Windows+line+endings.+On+macOS+and+Linux%2C+the+filter+can+discard+the+first+result+along+with+those+messages.%0A%0AUse+%60Environment.NewLine%60+when+removing+the+prompt%2C+splitting+the+startup+output+and+joining+the+remaining+lines.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0AIn+a+fresh+session%2C+open+%2A%2AInteractive%2A%2A%2C+enter+%601%2B1%60+and+click+%2A%2AEval%2A%2A+once.%0A%0ABefore+the+fix%2C+%2A%2ATimeline%2A%2A+records+the+evaluation+but+the+output+pane+stays+blank+until+the+second+click.+With+the+fix%2C+the+first+click+shows+%60val+it%3A+int+%3D+2%60%2C+as+it+already+does+on+Windows.+The+captures+below+show+macOS.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BMac+%C2%B7+first+evaluation+before%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Ffirst-before.png%29+%7C+%21%5BMac+%C2%B7+first+evaluation+after%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Ffirst-after.png%29+%7C) · [All changes](README.md)

Gaia removes F# Interactive startup messages by splitting the output on Windows line endings. On macOS and Linux, the filter can discard the first result along with those messages.

Use `Environment.NewLine` when removing the prompt, splitting the startup output and joining the remaining lines.

### Reproduce in Gaia

In a fresh session, open **Interactive**, enter `1+1` and click **Eval** once.

Before the fix, **Timeline** records the evaluation but the output pane stays blank until the second click. With the fix, the first click shows `val it: int = 2`, as it already does on Windows. The captures below show macOS.

| Before | After |
|---|---|
| ![Mac · first evaluation before](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/first-before.png) | ![Mac · first evaluation after](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/first-after.png) |

### Additional captures

**Windows · first evaluation**

![Windows · first evaluation](Windows/first.png)
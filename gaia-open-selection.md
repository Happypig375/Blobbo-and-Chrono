# Require a project selection before opening it in Gaia

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-open-selection) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-open-selection?quick_pull=1&title=Require+a+project+selection+before+opening+it+in+Gaia&body=Gaia+can+try+to+open+a+project+while+the+selection+index+is+still+%60-1%60.+This+raises+an+%60IndexOutOfRangeException%60.%0A%0ADisable+%2A%2AOpen%2A%2A+until+a+project+is+selected+and+check+the+selection+on+the+Enter+path+too.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0A1.+Start+without+a+project.+Choose+%2A%2AGame+%E2%86%92+Open+Project%2A%2A+and+leave+%2A%2AGame+Project%2A%2A+blank.%0A2.+Try+%2A%2AOpen%2A%2A+and+%2A%2AEnter%2A%2A.%0A3.+Select+%2A%2AJump+Box%2A%2A+and+open+it.%0A%0ABefore+the+fix%2C+clicking+%2A%2AOpen%2A%2A+on+Linux+shows+the+exception.+With+the+fix%2C+%2A%2AOpen%2A%2A+stays+disabled+until+a+selection+is+made.+Selecting+%2A%2AJump+Box%2A%2A+enables+it+and+the+project+loads+after+restart.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BOpen+without+a+selection%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fopen-click-before.png%29+%7C+%21%5BOpen+disabled%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fopen-after.png%29+%7C) · [All changes](README.md)

Gaia can try to open a project while the selection index is still `-1`. This raises an `IndexOutOfRangeException`.

Disable **Open** until a project is selected and check the selection on the Enter path too.

### Reproduce in Gaia

1. Start without a project. Choose **Game → Open Project** and leave **Game Project** blank.
2. Try **Open** and **Enter**.
3. Select **Jump Box** and open it.

Before the fix, clicking **Open** on Linux shows the exception. With the fix, **Open** stays disabled until a selection is made. Selecting **Jump Box** enables it and the project loads after restart.

| Before | After |
|---|---|
| ![Open without a selection](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/open-click-before.png) | ![Open disabled](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/open-after.png) |

### Review notes

On Linux, F9 reload and Interactive were also exercised. The macOS check covered only the disabled button.

### Additional captures

**Valid choice enables Open**

![Valid choice enables Open](Linux/open-selected.png)
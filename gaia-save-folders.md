# Show empty destination folders in Gaia’s Save dialog

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-save-folders) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-save-folders?quick_pull=1&title=Show+empty+destination+folders+in+Gaia%E2%80%99s+Save+dialog&body=%2A%2ASave+Group%2A%2A+hides+folders+that+contain+no+matching+files%2C+so+there+is+no+way+to+save+the+first+group+there.%0A%0AList+all+folders+when+saving.+Keep+the+existing+filter+when+opening+and+refresh+the+listing+whenever+the+dialog+appears.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0A1.+On+Linux%2C+create+an+empty+folder+under+the+group+directory.%0A2.+Choose+%2A%2AOpen+Group%2A%2A%2C+close+it+with+the+title+bar%E2%80%99s+%2A%2A%C3%97%2A%2A%2C+then+press+%2A%2ACtrl%2BS%2A%2A.%0A3.+Look+for+the+empty+folder+in+%2A%2ASave+Group%2A%2A.%0A%0ABefore+the+fix%2C+the+folder+is+missing.+With+the+fix%2C+enter+it+and+save+a+group+named+%2A%2AFirst%2A%2A.+%2A%2AOpen+Group%2A%2A+now+lists+%60First.nugroup%60+inside+it.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BEmpty+folder+missing%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fdialog.png%29+%7C+%21%5BEmpty+folder+appears%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fsave-after.png%29+%7C) · [All changes](README.md)

**Save Group** hides folders that contain no matching files, so there is no way to save the first group there.

List all folders when saving. Keep the existing filter when opening and refresh the listing whenever the dialog appears.

### Reproduce in Gaia

1. On Linux, create an empty folder under the group directory.
2. Choose **Open Group**, close it with the title bar’s **×**, then press **Ctrl+S**.
3. Look for the empty folder in **Save Group**.

Before the fix, the folder is missing. With the fix, enter it and save a group named **First**. **Open Group** now lists `First.nugroup` inside it.

| Before | After |
|---|---|
| ![Empty folder missing](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/dialog.png) | ![Empty folder appears](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/save-after.png) |

### Additional captures

**Save after closing Open with the title bar**

![Save after closing Open with the title bar](Linux/save-v2.png)

**Open shows the first file saved there**

![Open shows the first file saved there](Linux/open-spring.png)
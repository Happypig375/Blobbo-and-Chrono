# Preserve the selected group when reopening another group

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-reopen-group) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-reopen-group?quick_pull=1&title=Preserve+the+selected+group+when+reopening+another+group&body=When+a+loaded+group+already+exists%2C+Gaia+destroys+the+selected+group+even+if+it+has+a+different+name.+This+can+silently+remove+work+from+another+group.%0A%0AReplace+the+group+named+by+the+file+being+loaded.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0AUse+a+disposable+scene+on+Linux.%0A%0A1.+Save+the+empty+%2A%2AScene%2A%2A+group+as+%60Empty+Scene.nugroup%60+with+%2A%2ACtrl%2BS%2A%2A.%0A2.+Press+%2A%2ACtrl%2BN%2A%2A%2C+create+a+group+named+%2A%2ABackup%2A%2A+and+add+a+billboard+to+it.%0A3.+Keep+%2A%2ABackup%2A%2A+selected.+Press+%2A%2ACtrl%2BO%2A%2A%2C+reopen+%60Empty+Scene.nugroup%60+and+expand+the+group+list.%0A%0ABefore+the+fix%2C+%2A%2ABackup%2A%2A+disappears.+Undo+restores+it+and+redo+removes+it+again.+With+the+fix%2C+both+groups+remain+and+%2A%2ABackup%2A%2A+still+contains+its+billboard.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BBackup+disappears%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fstock-reloaded.png%29+%7C+%21%5BBackup+remains%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FLinux%2Fpatched-reloaded.png%29+%7C) · [All changes](README.md)

When a loaded group already exists, Gaia destroys the selected group even if it has a different name. This can silently remove work from another group.

Replace the group named by the file being loaded.

### Reproduce in Gaia

Use a disposable scene on Linux.

1. Save the empty **Scene** group as `Empty Scene.nugroup` with **Ctrl+S**.
2. Press **Ctrl+N**, create a group named **Backup** and add a billboard to it.
3. Keep **Backup** selected. Press **Ctrl+O**, reopen `Empty Scene.nugroup` and expand the group list.

Before the fix, **Backup** disappears. Undo restores it and redo removes it again. With the fix, both groups remain and **Backup** still contains its billboard.

| Before | After |
|---|---|
| ![Backup disappears](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/stock-reloaded.png) | ![Backup remains](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Linux/patched-reloaded.png) |

### Review notes

Also checked with entities in both groups. On an unpatched build, save all groups and select the intended group before reopening its file.

### Additional captures

**Backup still has its own entity**

![Backup still has its own entity](Linux/populated-backup.png)
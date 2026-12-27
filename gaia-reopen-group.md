# Preserve the selected group when reopening another group

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-reopen-group)

## Reproduce in Gaia

Use a disposable project. Save the empty Scene as Case Folder/Empty Scene. Create a group named Backup, then create a billboard in Backup. While Backup is selected, reopen Empty Scene and expand the group list. Backup disappears. Undo restores it and redo removes it again. When the loaded group already exists, replace the group named by the file. The one-line fix keeps Backup, including when both groups contain entities. Verified on Linux. Until fixed, save all groups and select the intended group before reopening its file.

**Backup disappears**

![Backup disappears](Linux/stock-reloaded.png)

**Backup remains**

![Backup remains](Linux/patched-reloaded.png)

**Backup still has its own entity**

![Backup still has its own entity](Linux/populated-backup.png)
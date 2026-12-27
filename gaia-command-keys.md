# Forward Command keys to ImGui on macOS

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-command-keys)

## Reproduce in Gaia

Click the empty viewport. Press ⌘N on Mac or Ctrl+N on Windows and Linux. On Mac the new group dialog never appears, even with Control. Forward both GUI scan codes as the corresponding Super keys and modifier, leaving ImGui to handle the Mac mapping. After the fix ⌘N opens the dialog and ⌘Z undoes an edit. Some menu labels still say Ctrl.

**Mac · Command+N before**

![Mac · Command+N before](Mac/cmd-before.png)

**Mac · Command+N after**

![Mac · Command+N after](Mac/cmd-after.png)

**Linux · Ctrl+N**

![Linux · Ctrl+N](Linux/ctrl-n.png)

**Windows · Ctrl+N**

![Windows · Ctrl+N](Windows/ctrl-n.png)
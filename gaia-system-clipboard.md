# Use SDL for ImGui clipboard text on macOS and Linux

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-system-clipboard)

## Reproduce in Gaia

Copy a short string from another application. Paste it into Entity Hierarchy search. Select all, type Gaia-Text, copy, and paste into the other application. Also paste into Asset Viewer search. Previously only the internal paste worked. The Mac baseline includes the Command mapping to isolate the clipboard failure. The fix uses SDL text callbacks for non-stub Mac and Linux contexts. It leaves Windows and the separate entity clipboard alone. See [Nu issue 1251](https://github.com/bryanedds/Nu/issues/1251). On Mac, the Command key change is needed to reproduce the keyboard steps.

**Linux · copied address stays inside Gaia**

![Linux · copied address stays inside Gaia](Linux/address-interactive-before.png)

**Linux · both applications receive the address**

![Linux · both applications receive the address](Linux/address-interactive-after.png)

**Mac · paste leaves the search empty**

![Mac · paste leaves the search empty](Mac/paste-baseline.png)

**Mac · pasted text appears**

![Mac · pasted text appears](Mac/paste-system.png)
# Use SDL for ImGui clipboard text on macOS and Linux

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-system-clipboard) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-system-clipboard?quick_pull=1&title=Use+SDL+for+ImGui+clipboard+text+on+macOS+and+Linux&body=On+macOS+and+Linux%2C+ImGui+keeps+copied+text+inside+Gaia.+This+prevents+exchanging+text+with+another+application.+See+%5B%231251%5D%28https%3A%2F%2Fgithub.com%2Fbryanedds%2FNu%2Fissues%2F1251%29.%0A%0AUse+SDL%E2%80%99s+clipboard+callbacks+for+text+in+non-stub+ImGui+contexts+on+these+platforms.+Windows+and+Gaia%E2%80%99s+entity+clipboard+keep+their+existing+behavior.%0A%0A%23%23%23+Reproduce+in+Gaia%0A%0A1.+Copy+text+in+another+application+and+paste+it+into+%2A%2AEntity+Hierarchy%2A%2A+search.%0A2.+Replace+it+with+%60Gaia-Text%60%2C+select+all+and+copy.+Paste+into+%2A%2AAsset+Viewer%2A%2A+search+and+the+other+application.%0A%0ABefore+the+fix%2C+only+the+paste+inside+Gaia+works.+With+the+fix%2C+text+travels+both+ways.+Both+Mac+captures+use+the+Command+key+mapping+so+the+shortcut+works+in+each+build.%0A%0A%7C+Before+%7C+After+%7C%0A%7C---%7C---%7C%0A%7C+%21%5BMac+%C2%B7+paste+leaves+the+search+empty%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fpaste-baseline.png%29+%7C+%21%5BMac+%C2%B7+pasted+text+appears%5D%28https%3A%2F%2Fraw.githubusercontent.com%2FHappypig375%2FBlobbo-and-Chrono%2Ffef035d8683618096cd68235b4b95d22ad2fa9b1%2FMac%2Fpaste-system.png%29+%7C) · [All changes](README.md)

On macOS and Linux, ImGui keeps copied text inside Gaia. This prevents exchanging text with another application. See [#1251](https://github.com/bryanedds/Nu/issues/1251).

Use SDL’s clipboard callbacks for text in non-stub ImGui contexts on these platforms. Windows and Gaia’s entity clipboard keep their existing behavior.

### Reproduce in Gaia

1. Copy text in another application and paste it into **Entity Hierarchy** search.
2. Replace it with `Gaia-Text`, select all and copy. Paste into **Asset Viewer** search and the other application.

Before the fix, only the paste inside Gaia works. With the fix, text travels both ways. Both Mac captures use the Command key mapping so the shortcut works in each build.

| Before | After |
|---|---|
| ![Mac · paste leaves the search empty](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/paste-baseline.png) | ![Mac · pasted text appears](https://raw.githubusercontent.com/Happypig375/Blobbo-and-Chrono/fef035d8683618096cd68235b4b95d22ad2fa9b1/Mac/paste-system.png) |

### Review notes

On Linux, create an entity, choose **Entity → Copy Entity Address** and paste into **Interactive** and a text editor. The address reaches both after the fix. The Mac keyboard steps depend on the [Command key change](gaia-command-keys.md).

### Additional captures

**Linux · copied address stays inside Gaia**

![Linux · copied address stays inside Gaia](Linux/address-interactive-before.png)

**Linux · both applications receive the address**

![Linux · both applications receive the address](Linux/address-interactive-after.png)
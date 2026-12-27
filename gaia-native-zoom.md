# Keep a maximized Gaia window on the desktop

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-native-zoom)

## Reproduce in Gaia

Use Window → Zoom or Option-click the green button in a windowed editor. The original resize handler can ask for a larger integer-sized window and then turn on fullscreen when the desktop cannot honor it. Let the desktop keep a maximized editor window that fits at least one virtual frame. Repeat Zoom to restore. Normal green-button fullscreen still works with the existing borders. Review after the mouse and restore fixes. The native action and SDL window state were checked on Mac. These captures contain only Gaia’s client area, so OS chrome is outside the frame. The first capture has a selected billboard. Use the outer borders to compare the window states.

**Zoom before · fullscreen**

![Zoom before · fullscreen](Mac/zoom.png)

**Zoom after · maximized on the desktop**

![Zoom after · maximized on the desktop](Mac/zoom-after.png)

**Second Zoom · windowed**

![Second Zoom · windowed](Mac/zoom-restored.png)
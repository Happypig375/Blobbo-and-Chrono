# Gaia desktop review

These are independent comparisons against [Nu master at 9bbd7d6ad](https://github.com/bryanedds/Nu/commit/9bbd7d6add02375827c3dc0a2bdd90a81c3cc47b). Each branch changes one behavior. The UI checks used the editor at 43a5f622f. The two subsequent upstream commits only changed AssetGraph. The combined build passed all 284 Linux tests. Some Mac captures show several fixes in the same build. Windows comparisons used the original code with a software renderer.

| Change | Upstream comparison |
|---|---|
| [Align ImGui clicks with the viewport’s left edge](gaia-mouse-offset.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-mouse-offset) |
| [Refresh the outer viewport when restoring a smaller window](gaia-restore-viewport.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-restore-viewport) |
| [Keep a maximized Gaia window on the desktop](gaia-native-zoom.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-native-zoom) |
| [Forward Command keys to ImGui on macOS](gaia-command-keys.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-command-keys) |
| [Use SDL for ImGui clipboard text on macOS and Linux](gaia-system-clipboard.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-system-clipboard) |
| [Keep the first Gaia Interactive result on macOS and Linux](gaia-first-eval.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-first-eval) |
| [Require a project selection before opening it in Gaia](gaia-open-selection.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-open-selection) |
| [Preserve the selected group when reopening another group](gaia-reopen-group.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-reopen-group) |
| [Show empty destination folders in Gaia’s Save dialog](gaia-save-folders.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-save-folders) |
| [Reject double quotes in Gaia project names](gaia-project-quotes.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-project-quotes) |
| [Capture SDL resource errors before cleanup](gaia-sdl-error.md) | [View diff](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-sdl-error) |
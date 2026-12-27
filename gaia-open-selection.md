# Require a project selection before opening it in Gaia

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-open-selection)

## Reproduce in Gaia

Start without a project. Choose Game → Open Project and leave Game Project blank. Click Open. Linux shows an IndexOutOfRangeException because the selection is −1. Disable Open and guard the Enter path until a project is selected. Select Jump Box, open it and restart. F9 reload and Interactive were exercised on Linux. The Mac comparison shows the disabled button only.

**Open without a selection**

![Open without a selection](Linux/open-click-before.png)

**Open disabled**

![Open disabled](Linux/open-after.png)

**Valid choice enables Open**

![Valid choice enables Open](Linux/open-selected.png)
# Show empty destination folders in Gaia’s Save dialog

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-save-folders)

## Reproduce in Gaia

Create an empty folder under the group directory. Open Save Group. Before the fix it is hidden until it contains a matching file. Show all folders for Save, retain the existing filter for Open, and refresh when the dialog reappears. Enter the folder and save First. Open Group now lists First.nugroup. Verified on Linux. Closing Open via the title bar and switching to Save now refreshes the folder list.

**Empty folder missing**

![Empty folder missing](Linux/dialog.png)

**Empty folder appears**

![Empty folder appears](Linux/save-after.png)

**Save after closing Open with the title bar**

![Save after closing Open with the title bar](Linux/save-v2.png)

**Open shows the first file saved there**

![Open shows the first file saved there](Linux/open-spring.png)
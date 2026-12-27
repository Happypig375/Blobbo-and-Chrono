# Align ImGui clicks with the viewport’s left edge

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-mouse-offset)

## Reproduce in Gaia

Start with a paused, empty scene and the default AnimatedBillboardDispatcher. Enter fullscreen with the Mac green button or Alt+Enter on a display with side borders. Click Create. The overlay picker opens to the right. With the fix, the billboard appears and its properties open. Clear Visible and undo. The white face should disappear and return. World.processInput2 now subtracts the left margin just as it already subtracts the top margin. This leaves the public motion events unchanged.

**Linux · clicking Create opens the overlay picker**

![Linux · clicking Create opens the overlay picker](Linux/mouse-create-before.png)

**Linux · the same click creates the billboard**

![Linux · the same click creates the billboard](Linux/mouse-create-after.png)

**Mac · overlay picker opens**

![Mac · overlay picker opens](Mac/create-before.png)

**Mac · billboard created**

![Mac · billboard created](Mac/create-after.png)
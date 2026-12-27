# Refresh the outer viewport when restoring a smaller window

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-restore-viewport)

## Reproduce in Gaia

On Linux Xvfb with JWM, start windowed, press Alt+Enter, wait for the scene, and press it again. Stock Gaia kept the top and left borders and clipped the right and bottom panels. Vulkan reported ErrorDeviceLost. The pre-render size check compared the client area with the smaller scene bounds even though Vulkan uses the entire outer viewport. Compare against Outer. After two cycles the panels fit, Create works and Gaia exits normally. The failure was reproduced on Linux only. The mouse-only build also reproduced device loss on restore and had to be terminated. The restore fix passed two cycles.

**Linux · clipped after restore**

![Linux · clipped after restore](Linux/restore-stock.png)

**Linux · editor fits after restore**

![Linux · editor fits after restore](Linux/restore-after.png)
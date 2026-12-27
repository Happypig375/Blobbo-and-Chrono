# Capture SDL resource errors before cleanup

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-sdl-error) · [Prepare PR](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-sdl-error?quick_pull=1&title=Capture+SDL+resource+errors+before+cleanup&body=SDL+cleanup+can+clear+the+error+explaining+why+Gaia+failed+to+start.+Capture+%60SDL_GetError%60+before+destroying+resources+in+the+resource+and+global+resource+failure+paths.%0A%0A%23%23%23+Reproduce+on+macOS%0A%0AFrom+Gaia%E2%80%99s+output+directory%2C+run+%60dotnet+Nu.Gaia.dll%60+without+a+Vulkan+manifest+override.+On+the+affected+Mac%2C+window+creation+failed+before+the+editor+appeared.%0A%0ABefore+the+fix%2C+the+log+read+%60SDL3%23+resource+creation+failed+due+to+%27%27.%60+With+the+fix%2C+the+message+includes+%60Installed+Vulkan+Portability+library+doesn%27t+implement+the+VK_KHR_surface+extension%60.%0A%0AThis+change+only+preserves+the+diagnostic.+The+window+failure+was+reproduced.+The+global+resource+failure+path+was+compiled+and+reviewed+but+was+never+triggered.) · [All changes](README.md)

SDL cleanup can clear the error explaining why Gaia failed to start. Capture `SDL_GetError` before destroying resources in the resource and global resource failure paths.

### Reproduce on macOS

From Gaia’s output directory, run `dotnet Nu.Gaia.dll` without a Vulkan manifest override. On the affected Mac, window creation failed before the editor appeared.

Before the fix, the log read `SDL3# resource creation failed due to ''.` With the fix, the message includes `Installed Vulkan Portability library doesn't implement the VK_KHR_surface extension`.

This change only preserves the diagnostic. The window failure was reproduced. The global resource failure path was compiled and reviewed but was never triggered.

### Review notes

On the same Mac, `DOTNET_ROOT="$HOME/.dotnet" ./Nu.Gaia` launched successfully without Vulkan overrides.
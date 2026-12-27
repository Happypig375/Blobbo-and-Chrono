# Capture SDL resource errors before cleanup

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-sdl-error)

## Reproduce in Gaia

From the Mac output directory, dotnet Nu.Gaia.dll failed before the window appeared. Before cleanup the error was “Installed Vulkan Portability library doesn’t implement the VK_KHR_surface extension”. After SDL_Quit it was empty. Capture SDL_GetError before destruction in the resource failure branches. The window failure was reproduced. The global failure branch was reviewed and compiled. This diagnostic patch does not change driver discovery. DOTNET_ROOT="$HOME/.dotnet" ./Nu.Gaia worked without Vulkan overrides on this Mac.
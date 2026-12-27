# Keep the first Gaia Interactive result on macOS and Linux

[Compare with upstream](https://github.com/bryanedds/Nu/compare/master...Happypig375:gaia-first-eval)

## Reproduce in Gaia

In a fresh Gaia session, open Interactive, enter 1+1 and click Eval once. Timeline records an evaluation but the Mac and Linux output pane stays blank. Clicking again prints 2. Split and rejoin initialization output with the system newline so filtering out reference messages keeps the first result. Windows already displays it on the first click.

**Mac · first evaluation before**

![Mac · first evaluation before](Mac/first-before.png)

**Mac · first evaluation after**

![Mac · first evaluation after](Mac/first-after.png)

**Windows · first evaluation**

![Windows · first evaluation](Windows/first.png)
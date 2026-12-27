# Sampling behind forward glass

A pane can bend the image of a wall and still erase rain between the wall and the glass.
`VulkanRenderer3d.renderGeometry` passes the **deferred coloring** outputs to forward surfaces.
They stay fixed while Nu draws into separate depth and composition attachments.

| Set 0 | Input | Contents |
| --- | --- | --- |
| Binding 2 | `depthTexture` | Positive linear eye depth for stock geometry, zero where clear. Compare with `-(eye.view * position).z`. |
| Binding 3 | `colorTexture` | Lit deferred color before composition. Sky, water, precipitation and sorted forward surfaces are absent. |

Neither draw order nor a depth check can recover those missing layers. Keep the ordinary transparent blend
where they must remain visible. Even a valid sample can replace fog applied during composition.

## Try one displaced sample

Copy `Assets/Default/PhysicallyBasedForwardStatic.vert` and its `.frag` partner to `Glass.vert` and
`Glass.frag` in the same folder. Register a `ForwardStaticPipeline` named `Glass` in the game's
`UserDefinedPipeline3dDescriptors` with shader path `Assets/Default/Glass`, no user images and
one setting named `Wetness`. Use the `Transparent` blend and an albedo alpha between zero and one.

Insert this at the end of `main` in `Glass.frag`, **after** both stock outputs are assigned.
The fixed rightward offset makes the effect easy to check. The 2% depth tolerance is an example
for a flat wall. Adjust it for the slope and scale of the background.

```glsl
    // keep the ordinary blend on dry glass and over clear or foreground pixels
    float wetness = clamp(userDefinedSettings[0].x, 0.0, 1.0);
    if (wetness == 0.0) return;
    ivec2 pixel = ivec2(gl_FragCoord.xy);
    float center = texelFetch(sampler2D(depthTexture, unfilteredSampler), pixel, 0).r;
    if (center <= depthOut) return;

    // reject off-screen taps and depth jumps
    ivec2 size = textureSize(sampler2D(depthTexture, unfilteredSampler), 0);
    ivec2 tap = pixel + ivec2(round(0.03 * size.x), 0);
    if (any(lessThan(tap, ivec2(0))) || any(greaterThanEqual(tap, size))) return;
    float displaced = texelFetch(sampler2D(depthTexture, unfilteredSampler), tap, 0).r;
    if (displaced <= depthOut || abs(displaced - center) > 0.02 * center) return;

    // replace only the wet fraction of the transmitted light
    vec3 background = texelFetch(sampler2D(colorTexture, unfilteredSampler), tap, 0).rgb;
    float weight = wetness * (1.0 - alpha);
    float opacity = alpha + weight;
    compositionOut = vec4((color * alpha + background * weight) / opacity, opacity);
```

Each early return leaves both stock outputs intact. For a valid tap the transparent blend gives the
pane its original weight, the displaced color `weight` and the current scene the rest.
Use the same texel for both reads. A filtered color read could still pick up a neighboring foreground
object. For several taps, accumulate only accepted colors and weights before computing opacity.

## Check in Gaia

Start with a paused empty scene and the default camera. Use static billboards with **OrientUp** off.

1. Place white and green deferred panels side by side at Z = −0.5. Put a translucent blue pane at
   Z = 0 with **RenderStyle** set to `[Forward 0 0]` and **PipelineNameOpt** to `[Some Glass]`.
   Place a thin magenta forward strip at Z = −0.2 and a narrow red deferred bar at Z = 0.3.
2. At **Wetness** 0 compare with the default forward pipeline. The images should match.
   At 1 the white/green boundary should shift left. Move the bar across the pane.
   It should stay single. The strip should disappear where the tap succeeds and remain visible
   immediately left of the bar where the tap hits foreground.
3. Move the green panel to Z = −0.3. Its leading edge should stop shifting.
   Extend the pane over empty space and the right screen edge. Clear and out-of-range taps should
   preserve the ordinary blend. Repeat at another display scale.

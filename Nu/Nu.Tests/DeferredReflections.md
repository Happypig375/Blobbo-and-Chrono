# Check deferred reflections in Gaia

A custom deferred coloring shader can reuse the ray traced for the geometry buffer normal. Set 0, binding 15
supplies the current reflection or its temporal resolve. Sample it with `unfilteredSampler` at `texCoords`.
RGB already includes the reflection weight in alpha. Add RGB to the fraction of the specular environment left
over after reflection. When `lighting.ssrlEnabled` is zero, ignore the placeholder texture and use the full
environment.

## Exercise the stock shader

Use a disposable copy of Gaia's build output. Edit the following files in `Assets/Default` before launching Gaia.

1. At the start of `main` in `PhysicallyBasedDeferredSsrlTemporal.frag`, supply three known reflection weights.

    ```glsl
    // write zero, partial and full reflections from left to right
    float weight = texCoords.x < 0.45 ? 0.0 : texCoords.x < 0.55 ? 0.25 : 1.0;
    historyOut = vec4(vec3(0.4 * weight), weight);
    historyDistanceOut = 0.0;
    return;
    ```

2. In `PhysicallyBasedDeferredColoring.frag`, replace the initializer of `specularEnvironment` with `vec3(0.8)`.
   Leave the reflection sample and blend intact. Replace the assignment to `colorOut` with this check.

    ```glsl
    // check linear values before tone mapping
    float expected = lighting.ssrlEnabled == 0 || texCoords.x < 0.45 ? 0.8 : texCoords.x < 0.55 ? 0.7 : 0.4;
    bool passed = all(lessThan(abs(specular - vec3(expected)), vec3(0.001)));
    colorOut = passed ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
    ```

3. In an empty scene, create a `StaticModelDispatcher` at the origin and a `Lighting3dConfigDispatcher`.
   Leave **Ssrl Temporal** on. Toggle **Ssrl Enabled** off and on under **Lighting3dConfig**.
   The model should stay green in both cases.
4. As a negative control, change `+ ssrl.rgb` to `+ ssrl.rgb * ssrl.a` in the blend and restart Gaia.
   With reflections enabled, the middle stripe should turn red. Its value is now 0.625 instead of
   `0.1 + (1 - 0.25) * 0.8 = 0.7`. The outer regions should stay green.

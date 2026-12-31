// blend only samples that stay on the background behind the pane
vec3 forwardGlass(vec3 dry, float pane, vec2 offsetPixels, float wet, float tolerance)
{
    // keep the original color unless the center sees geometry behind the pane
    if (!(wet > 0.0) || !(pane > 0.0)) return dry;
    ivec2 size = textureSize(sampler2D(depthTexture, unfilteredSampler), 0);
    ivec2 center = ivec2(gl_FragCoord.xy);
    if (center.x < 0 || center.y < 0 || center.x >= size.x || center.y >= size.y) return dry;
    float behind = texelFetch(sampler2D(depthTexture, unfilteredSampler), center, 0).r;
    if (!(behind > pane)) return dry;

    // locate the four texels around the displaced pixel center
    vec2 displaced = vec2(center) + offsetPixels;
    ivec2 origin = ivec2(floor(displaced));
    vec2 fraction = fract(displaced);

    // blend the four contributions
    vec3 color = dry;
    for (int y = 0; y < 2; ++y)
    for (int x = 0; x < 2; ++x)
    {
        // reject off-screen, occluded and discontinuous samples before reading color
        ivec2 tap = origin + ivec2(x, y);
        if (tap.x < 0 || tap.y < 0 || tap.x >= size.x || tap.y >= size.y) continue;
        float depth = texelFetch(sampler2D(depthTexture, unfilteredSampler), tap, 0).r;
        if (!(depth > pane && abs(depth - behind) <= tolerance)) continue;

        // leave each rejected weight on the original color
        float weight = (x == 0 ? 1.0 - fraction.x : fraction.x) *
                       (y == 0 ? 1.0 - fraction.y : fraction.y);
        vec3 scene = texelFetch(sampler2D(colorTexture, unfilteredSampler), tap, 0).rgb;
        color += min(wet, 1.0) * weight * (scene - dry);
    }
    return color;
}

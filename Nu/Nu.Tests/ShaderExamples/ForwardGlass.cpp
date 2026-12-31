// exercise the shader's control flow and one color channel without a graphics device
#include <cassert>
#include <cmath>
#include <initializer_list>

// provide the vector operations used by the example
using std::abs;
using vec3 = float;
struct vec2;
struct ivec2
{
    int x, y;
    ivec2(int x, int y) : x(x), y(y) {}
    explicit ivec2(vec2 v);
};
struct vec2
{
    float x, y;
    vec2(float x, float y) : x(x), y(y) {}
    explicit vec2(ivec2 v) : x(v.x), y(v.y) {}
};
ivec2::ivec2(vec2 v) : x(int(v.x)), y(int(v.y)) {}

// reproduce pixel offsets and fractional weights
ivec2 operator+(ivec2 a, ivec2 b) { return {a.x + b.x, a.y + b.y}; }
vec2 operator+(vec2 a, vec2 b) { return {a.x + b.x, a.y + b.y}; }
vec2 floor(vec2 v) { return {std::floor(v.x), std::floor(v.y)}; }
vec2 fract(vec2 v) { return {v.x - std::floor(v.x), v.y - std::floor(v.y)}; }
float min(float a, float b) { return a < b ? a : b; }

// record reads of a two-by-two image with distinct colors
struct { vec2 xy; } gl_FragCoord = {{0.5f, 0.5f}};
struct Sample { float r, rgb; };
enum Image { depthTexture, colorTexture };
const int unfilteredSampler = 0;
float depths[] = {5, 5, 5, 5};
const float colors[] = {1, 0.5f, 0.75f, 0};
int colorReads = 0;

// check every texture access
Image sampler2D(Image image, int) { return image; }
ivec2 textureSize(Image, int) { return {2, 2}; }
Sample texelFetch(Image image, ivec2 p, int)
{
    // fail even if a forbidden read contributes zero weight
    assert(p.x >= 0 && p.x < 2 && p.y >= 0 && p.y < 2);
    int i = p.y * 2 + p.x;
    if (image == depthTexture) return {depths[i], 0};
    colorReads |= 1 << i;
    return {0, colors[i]};
}

#include "ForwardGlass.glsl"

int main()
{
    // check dry glass, invalid panes and occluded centers
    assert(forwardGlass(0.25, 2, {0.5, 0.5}, 0, 0.5) == 0.25);
    assert(forwardGlass(0.25, 0, {0.5, 0.5}, 1, 0.5) == 0.25);
    for (float depth : {0.0f, 1.0f, 2.0f})
    {
        depths[0] = depth;
        assert(forwardGlass(0.25, 2, {0.5, 0.5}, 1, 0.5) == 0.25);
    }
    assert(colorReads == 0);

    // reject a center outside the image before reading depth
    gl_FragCoord.xy = {2.5, 0.5};
    assert(forwardGlass(0.25, 2, {0.5, 0.5}, 1, 0.5) == 0.25);
    gl_FragCoord.xy = {0.5, 0.5};

    // check unequal weights, partial wetness and saturation
    depths[0] = 5;
    assert(forwardGlass(0.25, 2, {0.25, 0.5}, 1, 0.5) == 0.71875);
    assert(forwardGlass(0.25, 2, {0.25, 0.5}, 0.5, 0.5) == 0.484375);
    assert(forwardGlass(0.25, 2, {0.25, 0.5}, 2, 0.5) == 0.71875);
    assert(colorReads == 15);

    // reject foreground even within tolerance and keep the dry share
    colorReads = 0;
    depths[1] = 1;
    depths[2] = 2;
    depths[3] = 0;
    assert(forwardGlass(0.25, 2, {0.5, 0.5}, 1, 5) == 0.4375);
    assert(colorReads == 1);

    // accept the tolerance boundary and reject a further surface
    colorReads = 0;
    depths[1] = 5.5;
    depths[2] = 5.75;
    assert(forwardGlass(0.25, 2, {0.5, 0.5}, 1, 0.5) == 0.5);
    assert(colorReads == 3);

    // retain the missing half at either image edge
    assert(forwardGlass(0.25, 2, {-0.5, 0}, 1, 0.5) == 0.625);
    assert(forwardGlass(0.25, 2, {1.5, 0}, 1, 0.5) == 0.375);
    assert(forwardGlass(0.25, 2, {0, 2}, 1, 0.5) == 0.25);
}

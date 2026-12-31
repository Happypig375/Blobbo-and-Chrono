#version 450 core

const float ALBEDO_ALPHA_MIN = 0.3; // match PhysicallyBasedDeferredStaticClipped.frag

layout(set = 2, binding = 0) uniform texture2D albedoTexture;
layout(set = 3, binding = 0) uniform sampler materialRepeatSampler;
layout(location = 1) in vec2 texCoords;

struct ShadowFragStruct
{
    vec3 eyeCenter;
    float lightShadowExponent;
};

layout(set = 0, binding = 1) uniform ShadowFragUniform { ShadowFragStruct shadowFrag; };

layout(location = 0) out vec2 depths;

void main()
{
    // discard transparent texels before writing depth
    if (texture(sampler2D(albedoTexture, materialRepeatSampler), texCoords).a < ALBEDO_ALPHA_MIN) discard;

    // write shadow depth
    depths.x = gl_FragCoord.z; // non-linear, screen space depth
    depths.y = exp(shadowFrag.lightShadowExponent * depths.x);
}

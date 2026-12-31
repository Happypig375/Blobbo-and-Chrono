#version 450 core

precision mediump int;
precision highp float;

layout(set = 1, binding = 0) uniform texture2D inputTexture;
layout(set = 1, binding = 1) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 2) uniform texture2D userDefinedImage1Texture;
layout(set = 1, binding = 3) uniform texture2D userDefinedImage2Texture;

layout(set = 2, binding = 0) uniform sampler inputSampler;

layout(location = 0) in vec2 texCoords;
layout(location = 1) in vec4 color;
layout(location = 2) in vec4 userDefinedSettings[2];

layout(location = 0) out vec4 frag;

void main()
{
    // keep the coordinates precise and relax only the sampled color and tint
    mediump vec4 sampleColor = texture(sampler2D(inputTexture, inputSampler), texCoords);
    mediump vec4 tint = color;
    frag = tint * sampleColor;
}

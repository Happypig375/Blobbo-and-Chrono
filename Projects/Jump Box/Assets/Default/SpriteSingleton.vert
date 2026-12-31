#version 450 core

const int VERTS = 4;

const vec4 FILTERS[VERTS] =
    vec4[VERTS](
        vec4(1.0, 1.0, 0.0, 0.0),
        vec4(1.0, 1.0, 1.0, 0.0),
        vec4(1.0, 1.0, 1.0, 1.0),
        vec4(1.0, 1.0, 0.0, 1.0));

struct SpriteVertStruct
{
    mat4 modelViewProjection;
    vec4 texCoords4;
};

layout(set = 0, binding = 0) uniform SpriteVertUniform { SpriteVertStruct vertexSprite; };

layout(location = 0) in vec2 position;

layout(location = 0) out vec2 texCoordsOut;

void main()
{
    // select the texture coordinate filter for this corner
    int vertexId = gl_VertexIndex % VERTS;
    vec4 filt = FILTERS[vertexId];

    // transform the vertex to clip space
    gl_Position = vertexSprite.modelViewProjection * vec4(position.x, position.y, 0, 1);

    // compute texture coordinates
    texCoordsOut = vec2(vertexSprite.texCoords4.x * filt.x + vertexSprite.texCoords4.z * filt.z, vertexSprite.texCoords4.y * filt.y + vertexSprite.texCoords4.w * filt.w);
}

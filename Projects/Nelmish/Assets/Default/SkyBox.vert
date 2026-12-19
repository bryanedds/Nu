#version 450 core

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };

layout(location = 0) in vec3 position;

layout(location = 0) out vec3 texCoordsOut;

void main()
{
    texCoordsOut = position;
    vec4 positionClip = eye.viewProjection * vec4(position, 1.0);
    gl_Position = vec4(positionClip.xy, 0.0, positionClip.w); // on the far plane, which reversed depth puts at 0
}

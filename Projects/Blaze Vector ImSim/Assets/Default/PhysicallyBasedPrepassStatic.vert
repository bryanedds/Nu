#version 450 core

// Places static surfaces for the depth prepass as PhysicallyBasedDeferredStatic.vert does. Its position computation
// must be kept in sync with that shader's so that both passes compute identical depth.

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
layout(location = 7) in mat4 model;

invariant gl_Position;

void main()
{
    vec4 positionOut = model * vec4(position, 1.0);
    gl_Position = eye.viewProjection * positionOut;
}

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

struct SurfaceDecalStruct
{
    mat4 model;
    mat4 modelInverse;
    vec4 texCoordsOffset;
    vec4 albedo;
    float roughness;
    float metallic;
    float ambientOcclusion;
    int albedoEnabled;
    int materialEnabled;
    int normalEnabled;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 2, binding = 0) uniform SurfaceDecalUniform { SurfaceDecalStruct decal; };

layout(location = 0) in vec3 position;

layout(location = 0) out vec3 positionLocalOut;
layout(location = 1) out vec3 positionOut;

void main()
{
    // place the unit box centered on the origin, keeping it unclipped by the near and far planes so that the eye may be
    // inside it (see the sky box shader)
    positionLocalOut = position * 0.5;
    vec4 positionWorld = decal.model * vec4(positionLocalOut, 1.0);
    positionOut = positionWorld.xyz;
    vec4 positionClip = eye.viewProjection * positionWorld;
    gl_Position = vec4(positionClip.xy, 0.0, positionClip.w);
}

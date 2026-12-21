#version 450 core

// Displaces the water grid, patches of cells at water level fixed in the world that coarsen by levels away from the
// eye, to the water's surface as Water.glsl defines it, morphing each level's odd vertices onto the next coarser
// level's toward the end of its range so that levels meet without seams.

#include "Water.glsl"

const float GRID_LEVEL_RANGE = 96.0; // distance each grid level reaches in its cells (Constants.Water.GridLevelRange)
const float GRID_MORPH_BEGIN = 0.85; // portion of a level's range where its vertices begin morphing onto the next's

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

layout(set = 1, binding = 9) uniform texture2D sharedImage0Texture; // shore map (see sampleShore)
layout(set = 1, binding = 12) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 13) uniform texture2D userDefinedImage1Texture;
layout(set = 1, binding = 14) uniform texture2D userDefinedImage2Texture;

layout(set = 3, binding = 0) uniform sampler unfilteredSampler;
layout(set = 3, binding = 1) uniform sampler filteredSampler;
layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;
layout(set = 3, binding = 3) uniform sampler materialRepeatMirrorSampler;
layout(set = 3, binding = 4) uniform sampler materialClampToEdge;
layout(set = 3, binding = 5) uniform sampler materialClampToBorder;

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec2 texCoords2;
layout(location = 3) in vec2 texCoords3;
layout(location = 4) in vec3 normal;
layout(location = 5) in vec3 tangent;
layout(location = 6) in vec4 color;
layout(location = 7) in mat4 model;
layout(location = 11) in vec4 shoreWave; // the shore wave's change of period, its periods, and its phase
layout(location = 12) in vec4 albedo;
layout(location = 13) in vec4 material;
layout(location = 14) in vec4 material2;
layout(location = 15) in vec4 subsurfacePlus;
layout(location = 16) in vec4 waterSettings[2]; // wave angle, height, choppiness, and phase, then shore map bounds
layout(location = 18) in vec4 userDefinedSettings[2];

layout(location = 0) out vec4 positionOut;
layout(location = 1) out vec2 texCoordsOut;
layout(location = 2) out vec3 normalOut;
layout(location = 3) out vec3 tangentOut;
layout(location = 4) flat out vec4 albedoOut;
layout(location = 5) flat out vec4 materialOut;
layout(location = 6) flat out vec4 material2Out;
layout(location = 7) flat out vec4 subsurfacePlusOut;
layout(location = 8) flat out vec4 userDefinedSettingsOut[2];
layout(location = 10) flat out vec4 waterSettingsOut[2];
layout(location = 12) out float crestOut;
layout(location = 13) out float breakingOut;
layout(location = 14) flat out vec4 shoreWaveOut;

void main()
{
    // place the grid vertex at water level, morphing its odd vertices onto the next coarser level's by the end of its
    // level's range so that levels meet without seams, then find how coarse the grid is there
    float levelCellSize = length(model[0].xyz);
    float levelRange = GRID_LEVEL_RANGE * levelCellSize;
    float levelDistance = distance((model * vec4(position, 1.0)).xyz, eye.center);
    float morphBegin = levelRange * GRID_MORPH_BEGIN;
    float morph = clamp((levelDistance - morphBegin) / (levelRange - morphBegin), 0.0, 1.0);
    vec2 cellCoords = position.xz - fract(position.xz * 0.5) * 2.0 * morph;
    vec4 positionWorld = model * vec4(cellCoords.x, 0.0, cellCoords.y, 1.0);
    float cellSize = levelCellSize * (1.0 + morph);

    // find the water's surface there (must match PhysicallyBasedDeferredUnderwater.vert's computeDisplacement)
    WaterPoint water =
        computeWater(
            sharedImage0Texture, materialClampToEdge, waterSettings[1],
            positionWorld.xz, cellSize, waterSettings[0], shoreWave);

    // write out displaced position and outputs, the tangent running along the wave direction to match the ripples
    float waveAngle = waterSettings[0].x;
    vec3 waveTangent = vec3(cos(waveAngle), 0.0, sin(waveAngle));
    positionOut = vec4(positionWorld.xyz + water.displacement, 1.0);
    texCoordsOut = positionOut.xz;
    normalOut = normalize(water.normal);
    tangentOut = normalize(waveTangent - normalOut * dot(waveTangent, normalOut));
    albedoOut = albedo;
    materialOut = material;
    material2Out = material2;
    subsurfacePlusOut = subsurfacePlus;
    userDefinedSettingsOut = userDefinedSettings;
    waterSettingsOut = waterSettings;
    crestOut = water.fold;
    breakingOut = water.breaking;
    shoreWaveOut = shoreWave;
    gl_Position = eye.viewProjection * positionOut;
}

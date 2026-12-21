#version 450 core

#include "Water.glsl"

const float GRID_CELL_SIZE = 0.5; // edge length of the water grid's finest cells (Constants.Water.GridCellSize)
const int SURFACE_CELLS = 3; // cells across the patch of the water's finest grid that's found about the eye
const int SURFACE_POINTS = (SURFACE_CELLS + 1) * (SURFACE_CELLS + 1);

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct UnderwaterStruct
{
    vec3 scattering; // the color that light scattered within the water takes on
    float waterLevel;
    vec3 ambientColor;
    float ambientBrightness;
    vec3 lightDownward; // light from global lights, weighted by how directly it heads down
    vec4 waveSettings; // wave angle, height, choppiness, and phase
    vec4 shoreWave; // the shore wave's change of period, its periods, and its phase (see computeShoreWaveProgress)
    vec4 shoreBounds;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform UnderwaterUniform { UnderwaterStruct underwater; };
layout(set = 0, binding = 5) uniform texture2D shoreTexture; // shore map (see sampleShore)

layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;

layout(location = 0) out vec2 texCoordsOut;
layout(location = 1) flat out vec3 surfaceOut[SURFACE_POINTS]; // points of the water's surface, relative to the eye

// compute how the water's vertex shader displaces the point of its finest grid at a horizontal position (must match
// PhysicallyBasedForwardWater.vert)
vec3 computeDisplacement(vec2 positionHorizontal)
{
    WaterPoint water =
        computeWater(
            shoreTexture, filteredSampler, underwater.shoreBounds,
            positionHorizontal, GRID_CELL_SIZE, underwater.waveSettings, underwater.shoreWave);
    return water.displacement;
}

void main()
{
    // find the grid point displaced to the eye, stepping back along the waves' horizontal displacement
    vec2 grid = eye.center.xz;
    for (int i = 0; i < 3; ++i) grid = eye.center.xz - computeDisplacement(grid).xz;

    // displace the points of the grid about it, which are all that the near plane reaches, so that the waves needn't
    // be found for each pixel
    vec2 cellMin = floor(grid / GRID_CELL_SIZE) - float(SURFACE_CELLS / 2);
    for (int j = 0; j <= SURFACE_CELLS; ++j)
    {
        for (int i = 0; i <= SURFACE_CELLS; ++i)
        {
            vec2 point = (cellMin + vec2(i, j)) * GRID_CELL_SIZE;
            vec3 displaced = vec3(point.x, underwater.waterLevel, point.y) + computeDisplacement(point);
            surfaceOut[j * (SURFACE_CELLS + 1) + i] = displaced - eye.center;
        }
    }

    // write out the remaining outputs
    texCoordsOut = texCoords;
    gl_Position = vec4(position, 1.0);
}

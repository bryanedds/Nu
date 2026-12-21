#version 450 core

// Shades the scene as seen from beneath water, fading each surface by absorption over the distance its light travels
// through the water to the eye into the light that scatters within the water, which dims with the eye's depth as the
// light from above is absorbed on its way down. Only pixels whose view begins beneath the water's surface, where the
// near plane lies below the waves, are shaded so, letting the eye be partly submerged.

#include "Water.glsl"

const float SCENE_DISTANCE_MAX = 10000.0; // distance through water to the scene assumed where there's nothing behind it
// absorption, which PhysicallyBasedForwardWater.frag shares, so it must match it
const vec3 ABSORPTION = vec3(0.45, 0.06, 0.03); // fraction of red, green, and blue light absorbed per meter of water
const float GRID_CELL_SIZE = 0.5; // edge length of the water grid's finest cells (Constants.Water.GridCellSize)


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
    float reach; // how far above water level waves may displace the water
    vec4 waveSettings; // wave angle, height, choppiness, and phase
    vec4 shoreBounds;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform UnderwaterUniform { UnderwaterStruct underwater; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D compositionTexture;
layout(set = 0, binding = 4) uniform texture2D irradianceMap;
layout(set = 0, binding = 5) uniform texture2D shoreTexture; // shore map (see sampleShore)

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

vec3 nearToPosition(vec2 texCoords)
{
    vec4 positionView = eye.projectionInverse * vec4(texCoords * 2.0 - 1.0, 0.0, 1.0);
    positionView /= positionView.w;
    return (eye.viewInverse * positionView).xyz;
}

vec3 computeIrradiance(texture2D irradianceMap, vec3 direction)
{
    vec3 d = normalize(direction);
    vec3 irradiance =
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(0, 0), 0).rgb * 0.282095 +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(1, 0), 0).rgb * 0.488603 * d.y +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(2, 0), 0).rgb * 0.488603 * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(3, 0), 0).rgb * 0.488603 * d.x +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(4, 0), 0).rgb * 1.092548 * d.x * d.y +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(5, 0), 0).rgb * 1.092548 * d.y * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(6, 0), 0).rgb * 0.315392 * (3.0 * d.z * d.z - 1.0) +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(7, 0), 0).rgb * 1.092548 * d.x * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(8, 0), 0).rgb * 0.546274 * (d.x * d.x - d.y * d.y);
    return max(irradiance, vec3(0.0));
}

// compute how the water's vertex shader displaces the point of its finest grid at a horizontal position (must match
// PhysicallyBasedForwardWater.vert)
vec3 computeDisplacement(vec2 positionHorizontal)
{
    WaterPoint water =
        computeWater(
            shoreTexture, filteredSampler, underwater.shoreBounds,
            positionHorizontal, GRID_CELL_SIZE, underwater.waveSettings);
    return water.displacement;
}

// compute the height of the water's surface at a horizontal position as its finest grid draws it, interpolating
// across the grid's triangle displaced over the position as the rasterizer does, since the waves between its vertices
// differ from the drawn surface by enough to show along the near plane
float computeSurfaceHeight(vec2 positionHorizontal)
{
    // find the grid point displaced to the position, stepping back along the waves' horizontal displacement
    vec2 grid = positionHorizontal;
    for (int i = 0; i < 2; ++i) grid = positionHorizontal - computeDisplacement(grid).xz;

    // find the corners of the grid's triangle about it, each cell being split from its (1, 0) corner to its (0, 1)
    // corner as the water mesh winds it
    vec2 cell = floor(grid / GRID_CELL_SIZE);
    vec2 local = grid / GRID_CELL_SIZE - cell;
    vec2 cornerA = (cell + vec2(1.0, 0.0)) * GRID_CELL_SIZE;
    vec2 cornerB = (cell + vec2(0.0, 1.0)) * GRID_CELL_SIZE;
    vec2 cornerC = (cell + (local.x + local.y <= 1.0 ? vec2(0.0) : vec2(1.0))) * GRID_CELL_SIZE;

    // displace the corners as the water's vertex shader does
    vec3 a = vec3(cornerA.x, 0.0, cornerA.y) + computeDisplacement(cornerA);
    vec3 b = vec3(cornerB.x, 0.0, cornerB.y) + computeDisplacement(cornerB);
    vec3 c = vec3(cornerC.x, 0.0, cornerC.y) + computeDisplacement(cornerC);

    // interpolate the corners' heights by the position's barycentric coordinates within the displaced triangle
    vec2 ab = b.xz - a.xz;
    vec2 ac = c.xz - a.xz;
    vec2 ap = positionHorizontal - a.xz;
    float determinant = ab.x * ac.y - ac.x * ab.y;
    if (abs(determinant) < 1e-8) return underwater.waterLevel + a.y;
    float weightB = (ap.x * ac.y - ac.x * ap.y) / determinant;
    float weightC = (ab.x * ap.y - ap.x * ab.y) / determinant;
    return underwater.waterLevel + a.y + (b.y - a.y) * weightB + (c.y - a.y) * weightC;
}

void main()
{
    // find whether the view of this pixel begins beneath the water, where the near plane lies below the surface as
    // its grid draws it, and otherwise leave the scene as it is
    vec4 composition = texture(sampler2D(compositionTexture, unfilteredSampler), texCoords);
    vec3 positionNear = nearToPosition(texCoords);
    bool beneath = positionNear.y < underwater.waterLevel - underwater.reach;
    if (!beneath && positionNear.y < underwater.waterLevel + underwater.reach)
        beneath = positionNear.y < computeSurfaceHeight(positionNear.xz);
    if (!beneath)
    {
        frag = composition;
        return;
    }

    // find the distance through the water from the eye to the scene, which the water's surface caps where it's seen
    // from beneath
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    float distance = depth == 0.0 ? SCENE_DISTANCE_MAX : length(depthToPosition(depth, texCoords).xyz - eye.center);

    // compute the light scattered within the water as the water shades it from above, dimmed by absorption on its way
    // down to the eye's depth
    vec3 irradiance = computeIrradiance(irradianceMap, vec3(0.0, 1.0, 0.0));
    vec3 ambient = underwater.ambientColor * underwater.ambientBrightness;
    vec3 light = irradiance * ambient + underwater.lightDownward / PI;
    float eyeDepth = max(underwater.waterLevel - eye.center.y, 0.0);
    vec3 scattered = underwater.scattering * light * exp(-ABSORPTION * eyeDepth);

    // fade the scene by absorption over its distance into what scatters within the water
    vec3 transmittance = exp(-ABSORPTION * distance);
    frag = vec4(composition.rgb * transmittance + scattered * (1.0 - transmittance), composition.a);
}

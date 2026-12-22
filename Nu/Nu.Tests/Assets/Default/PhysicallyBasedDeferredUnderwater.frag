#version 450 core

// Shades the scene as seen from beneath water, fading each surface by absorption over the distance its light travels
// through the water to the eye into the light that scatters within the water, which dims with the eye's depth as the
// light from above is absorbed on its way down. Only pixels whose view begins beneath the water's surface, where the
// near plane lies below the waves, are shaded so, letting the eye be partly submerged.

const float PI = 3.141592654;
const float SCENE_DISTANCE_MAX = 10000.0; // distance through water to the scene assumed where there's nothing behind it
// absorption, which PhysicallyBasedForwardWater.frag shares, so it must match it
const vec3 ABSORPTION = vec3(0.45, 0.06, 0.03); // fraction of red, green, and blue light absorbed per meter of water
const int SURFACE_CELLS = 3; // cells across the patch of the water's finest grid that's found about the eye
const int SURFACE_POINTS = (SURFACE_CELLS + 1) * (SURFACE_CELLS + 1);
const int SURFACE_STEPS = 4; // steps taken across the patch to find the triangle over a position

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
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D compositionTexture;
layout(set = 0, binding = 4) uniform texture2D irradianceMap;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;
layout(location = 1) flat in vec3 surface[SURFACE_POINTS]; // points of the water's surface, relative to the eye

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

// compute the height of the water's surface relative to the eye at a horizontal offset from it as its finest grid
// draws it, interpolating across the grid's triangle displaced over the offset as the rasterizer does, since the waves
// between its vertices differ from the drawn surface by enough to show along the near plane
float computeSurfaceHeight(vec2 offset)
{
    // step to the triangle over the offset from the middle of the patch, each step finding where the offset falls in
    // the plane of the triangle at hand. Each cell is split from its (1, 0) corner to its (0, 1) corner as the water
    // mesh winds it.
    float height = 0.0;
    vec2 coords = vec2(SURFACE_CELLS) * 0.5;
    for (int i = 0; i < SURFACE_STEPS; ++i)
    {
        // find the triangle's corners
        ivec2 cell = clamp(ivec2(floor(coords)), ivec2(0), ivec2(SURFACE_CELLS - 1));
        vec2 local = coords - vec2(cell);
        bool lower = local.x + local.y <= 1.0;
        int index = cell.y * (SURFACE_CELLS + 1) + cell.x;
        vec3 a = surface[index + 1];
        vec3 b = surface[index + SURFACE_CELLS + 1];
        vec3 c = surface[lower ? index : index + SURFACE_CELLS + 2];

        // find the offset's barycentric coordinates in the triangle, and by them its height and place in the patch
        vec2 ab = b.xz - a.xz;
        vec2 ac = c.xz - a.xz;
        vec2 ap = offset - a.xz;
        float determinant = ab.x * ac.y - ac.x * ab.y;
        if (abs(determinant) < 1e-8) return a.y;
        float weightB = (ap.x * ac.y - ac.x * ap.y) / determinant;
        float weightC = (ab.x * ap.y - ap.x * ab.y) / determinant;
        height = a.y + (b.y - a.y) * weightB + (c.y - a.y) * weightC;
        vec2 toC = lower ? vec2(-1.0, 0.0) : vec2(0.0, 1.0);
        coords = vec2(cell) + vec2(1.0, 0.0) + vec2(-1.0, 1.0) * weightB + toC * weightC;
    }
    return height;
}

void main()
{
    // find whether the view of this pixel begins beneath the water, where the near plane lies below the surface as
    // its grid draws it, and otherwise leave the scene as it is
    vec4 composition = texture(sampler2D(compositionTexture, unfilteredSampler), texCoords);
    vec3 positionNear = nearToPosition(texCoords);
    vec3 offsetNear = positionNear - eye.center;
    if (offsetNear.y >= computeSurfaceHeight(offsetNear.xz))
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

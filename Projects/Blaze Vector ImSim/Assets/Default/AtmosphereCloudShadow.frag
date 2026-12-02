#version 450 core

// Renders the clouds' shadow map, a top-down view of how much of the primary light (the sun, or the moon once the sun
// is well below the horizon) the clouds let through to the ground around the eye. Each texel marches from its point on
// the ground toward the light through the cloud layer, treating the ground as flat over the map's small span. The
// cloud density functions are copies of those in AtmosphereClouds.frag and must match them.

const float CLOUD_DETAIL_FREQUENCY = 6.0; // relative to the shape noise's frequency
const float CLOUD_DETAIL_EROSION = 0.45;
const int CLOUD_SHADOW_STEPS = 24;
const float CLOUD_SHADOW_LIGHT_HEIGHT_MIN = 0.05; // the least sine of the light's elevation, limiting path lengths

struct AtmosphereStruct
{
    vec3 sunDirection;
    vec3 sunColor;
    float sunBrightness;
    float sunAngularRadius;
    vec3 moonDirection;
    float moonBrightness;
    float moonAngularRadius;
    float skyBrightness;
    float starBrightness;
    float starDensity;
    mat4 starRotation;
    float planetRadius;
    float atmosphereRadius;
    float groundAltitude;
    vec3 groundAlbedo;
    float groundHeight; // in meters, the scene height at which the ground lies
    vec3 rayleighScattering;
    float rayleighScaleHeight;
    float mieScattering;
    float mieAbsorption;
    float mieScaleHeight;
    float mieAsymmetry;
    vec3 ozoneAbsorption;
    float ozoneCenterAltitude;
    float ozoneWidth;
    float aerialPerspectiveScalar;
    int cloudsEnabled;
    float cloudCoverage;
    float cloudBottom;
    float cloudTop;
    float cloudDensity;
    float cloudScale;
    vec3 cloudOffset;
    float cloudAmbientScalar;
    float cloudDiffusionScalar;
    float cloudGroundBounceScalar;
    vec3 lightningPosition;
    vec3 lightningColor;
    float lightningBrightness;
    vec4 fogColor;
    vec4 fogParams; // distance fog's start and finish in meters, density, and type
    vec4 fogHeight; // distance fog's base height in meters, falloff, and eye height in meters
};

layout(set = 0, binding = 0) uniform AtmosphereUniform { AtmosphereStruct atmosphere; };
layout(set = 0, binding = 1) uniform texture3D cloudNoiseTexture;

layout(set = 1, binding = 0) uniform sampler cloudSampler;

// cloudShadow's x and y are the map's center and z its span, all in meters of scene, and w how dark its shadows may
// be from 0 to 1, while cloudShadowLight's xyz is the direction toward the light that casts it
layout(push_constant) uniform CloudShadowConstants { vec4 cloudShadow; vec4 cloudShadowLight; };

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

float hashCloud(uvec3 v)
{
    v = v * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return float(v.x) * (1.0 / 4294967295.0);
}

float valueNoise(vec3 p)
{
    vec3 cell = floor(p);
    vec3 f = p - cell;
    vec3 u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);
    uvec3 i = uvec3(ivec3(cell));
    float x00 = mix(hashCloud(i), hashCloud(i + uvec3(1, 0, 0)), u.x);
    float x10 = mix(hashCloud(i + uvec3(0, 1, 0)), hashCloud(i + uvec3(1, 1, 0)), u.x);
    float x01 = mix(hashCloud(i + uvec3(0, 0, 1)), hashCloud(i + uvec3(1, 0, 1)), u.x);
    float x11 = mix(hashCloud(i + uvec3(0, 1, 1)), hashCloud(i + uvec3(1, 1, 1)), u.x);
    return mix(mix(x00, x10, u.y), mix(x01, x11, u.y), u.z);
}

float remap(float value, float low, float high, float lowNew, float highNew)
{
    return lowNew + (value - low) / (high - low) * (highNew - lowNew);
}

vec4 sampleCloudNoise(vec3 position, float lod)
{
    // sample the 3d noise texture, tiling every unit
    return textureLod(sampler3D(cloudNoiseTexture, cloudSampler), position, lod);
}

float sampleCloudDensity(vec2 horizontal, float altitude, float lod, bool detailed)
{
    // the cloud layer's density as a fraction of cloudDensity at a horizontal position and altitude in kilometers,
    // with Perlin-Worley noise for shapes, a large-scale noise varying coverage across the sky, a height profile giving
    // flat bases and rounded tops, and Worley noise eroding the edges, wispy at the bases and billowing above
    float layer = (altitude - atmosphere.cloudBottom) / (atmosphere.cloudTop - atmosphere.cloudBottom);
    if (layer <= 0.0 || layer >= 1.0) return 0.0;
    float profile = smoothstep(0.0, 0.07, layer) * smoothstep(1.0, 0.35, layer);
    vec2 drifted = horizontal + atmosphere.cloudOffset.xz;
    float weather = valueNoise(vec3(drifted / (atmosphere.cloudScale * 2.0), 0.5));
    float coverage = clamp(atmosphere.cloudCoverage + (weather - 0.5) * 0.4, 0.0, 1.0);
    vec3 position = vec3(drifted.x, altitude + atmosphere.cloudOffset.y, drifted.y) / atmosphere.cloudScale;
    vec4 noise = sampleCloudNoise(position, lod);
    float lowFrequencyFbm = noise.g * 0.625 + noise.b * 0.25 + noise.a * 0.125;
    float base = clamp(remap(noise.r, lowFrequencyFbm - 1.0, 1.0, 0.0, 1.0), 0.0, 1.0);
    float shape = clamp(remap(base * profile, 1.0 - coverage, 1.0, 0.0, 1.0), 0.0, 1.0);
    float interior = 0.4 + 0.6 * base; // keeps structure within clouds, even where coverage fills the sky
    if (!detailed || shape <= 0.0) return shape * interior;
    vec4 detailNoise = sampleCloudNoise(position * CLOUD_DETAIL_FREQUENCY, lod + log2(CLOUD_DETAIL_FREQUENCY));
    float detail = detailNoise.g * 0.625 + detailNoise.b * 0.25 + detailNoise.a * 0.125;
    float erosion = mix(1.0 - detail, detail, clamp(layer * 4.0, 0.0, 1.0)) * CLOUD_DETAIL_EROSION;
    return clamp(remap(shape, erosion, 1.0, 0.0, 1.0), 0.0, 1.0) * interior;
}

void main()
{
    // nothing to shadow
    frag = vec4(1.0);
    if (atmosphere.cloudsEnabled == 0 || atmosphere.cloudCoverage <= 0.0) return;

    // cast along the primary light as chosen and lifted by the renderer to match the light that shines from it
    vec3 lightDirection = cloudShadowLight.xyz;
    if (lightDirection.y <= 0.0) return;
    float lightHeight = max(lightDirection.y, CLOUD_SHADOW_LIGHT_HEIGHT_MIN);

    // find this texel's point on the ground and the heights above it between which its path crosses the cloud layer
    vec2 ground = (cloudShadow.xy + (texCoords - 0.5) * cloudShadow.z) * 0.001; // from meters to kilometers
    float groundAltitude = atmosphere.groundAltitude;
    float heightBegin = max(atmosphere.cloudBottom - groundAltitude, 0.0);
    float heightEnd = max(atmosphere.cloudTop - groundAltitude, 0.0);
    float heightStep = (heightEnd - heightBegin) / float(CLOUD_SHADOW_STEPS);
    if (heightStep <= 0.0) return;

    // march the path in steps of height, accumulating optical depth over each step's length along the path
    vec2 drift = lightDirection.xz / lightHeight; // horizontal travel per unit of height
    float stepLength = heightStep / lightHeight;
    float opticalDepth = 0.0;
    for (int i = 0; i < CLOUD_SHADOW_STEPS; ++i)
    {
        float height = heightBegin + (float(i) + 0.5) * heightStep;
        float density = sampleCloudDensity(ground + drift * height, groundAltitude + height, 0.0, true);
        opticalDepth += density * atmosphere.cloudDensity * stepLength;
    }

    // write the fraction of light let through, limited by how dark shadows may be
    frag = vec4(vec3(mix(1.0, exp(-opticalDepth), cloudShadow.w)), 1.0);
}

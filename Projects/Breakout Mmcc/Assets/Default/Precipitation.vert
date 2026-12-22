#version 450 core

// Places rain streaks and snowflakes in a volume just ahead of the eye that wraps as the eye moves and turns, each
// particle derived from its instance index alone so that no particle state persists between frames. Particles move
// by how far the wind has carried them and how far they've fallen, each tracked rather than computed from time so that
// they move smoothly while the wind changes, and each wrapped over a whole number of volumes. Rain streaks
// stretch along their velocity as a camera's exposure would blur them while snowflakes face the eye and sway. Particles
// that the obstruction map shows to be sheltered from the sky are collapsed so that nothing falls beneath a roof, and
// particles fade out as they rise through the clouds they fall from so that nothing falls above them. Each particle
// is lit once at its center, by the sun, moon, and lightning evenly and by the point and spot lights around it
// through a Henyey-Greenstein phase so that rain glints as it passes before a light, but not where a shadowing light's
// shadow shows something to stand between them.

const float RAIN_VOLUME = 20.0; // the size of the volume of rain around the eye
const float SNOW_VOLUME = 16.0; // the size of the volume of snow around the eye
const float VOLUME_LEAD = 0.35; // portion of a volume's size its center leads the eye by, wasting less behind it
// Constants.Environment.PrecipitationRainFallWrap and PrecipitationSnowFallWrap must be this many volumes.
const float FALL_SPEED_STEPS = 20.0; // fall speeds vary in steps of 1 / FALL_SPEED_STEPS so that their falls wrap
const float RAIN_STREAK_TIME = 0.05; // the time of fall that each rain streak spans
const float RAIN_STREAK_LENGTH_MAX = 0.25; // keeps streaks short in strong wind so they don't reach through walls
const float SNOW_SWAY = 0.3;
const float NEAR_FADE = 0.5; // the distance from the eye within which particles fade out
const float OBSTRUCTION_BIAS = 0.1; // the depth below an obstructor before a particle counts as sheltered
const float TWO_PI = 6.28318530718;
const float ATTENUATION_CONSTANT = 1.0; // must match the deferred lighting shaders
const int LIGHTS_MAX = 96; // must match Constants.Render.LightsMaxDeferred
const int SHADOW_TEXTURES_MAX = 24;
const int SHADOW_CASCADES_MAX = 1;
const int SHADOW_CASCADE_LEVELS = 3;
const int SHADOW_MATRICES_MAX = SHADOW_TEXTURES_MAX + SHADOW_CASCADES_MAX * SHADOW_CASCADE_LEVELS + SHADOW_CASCADES_MAX; // the vista matrix of each cascaded shadow follows the cascade matrices
const float RAIN_ASYMMETRY = 0.8; // how far rain scatters point and spot light forward, from -1 to 1
const float SNOW_ASYMMETRY = 0.5; // how far snow scatters point and spot light forward, from -1 to 1

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct PrecipitationStruct
{
    vec3 wind;
    float padding0;
    vec2 windOffset;
    float padding1;
    float padding2;
    vec4 rainColor; // albedo with alpha as opacity
    float rainWidth;
    float rainFallSpeed;
    float rainFallOffset;
    float padding3;
    vec4 snowColor; // albedo with alpha as opacity
    float snowSize;
    float snowFallSpeed;
    float snowFallOffset;
    float swayOffset;
    vec3 skyLight; // light from the sun, moon, and lightning, scattered evenly
    int lightsCount;
    float lightCutoffMargin;
    float lightScalar; // the portion of a light that precipitation scatters
    float ceilingBegin;
    float ceilingEnd;
    float waterLevel; // beneath which the water the eye is near hides precipitation
    float padding4;
    float padding5;
    float padding6;
    mat4 obstructionMatrix;
    float obstructionDepth;
    int obstructionEnabled;
    int precipitationType; // 0 for rain, 1 for snow
};

struct Light3dStruct
{
    vec3 origin;
    vec3 direction;
    vec3 color;
    float brightness;
    float attenuationLinear;
    float attenuationQuadratic;
    float specularity;
    float cutoff;
    int lightType;
    float radius;
    float coneInner;
    float coneOuter;
    int desireFog;
    int shadowIndex;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform PrecipitationUniform { PrecipitationStruct precipitation; };
layout(set = 0, binding = 2) uniform texture2D obstructionTexture;
layout(set = 0, binding = 3) uniform Light3dsUniform { Light3dStruct lights[LIGHTS_MAX]; };
layout(set = 0, binding = 4) uniform ShadowMatricesUniform { mat4 shadowMatrices[SHADOW_MATRICES_MAX]; };
layout(set = 0, binding = 5) uniform texture2DArray shadowTextures;
layout(set = 0, binding = 6) uniform textureCubeArray shadowMaps;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;

layout(location = 0) out vec2 corner;
layout(location = 1) flat out float fade;
layout(location = 2) flat out vec3 light;

vec3 hash3(uint seed)
{
    uvec3 v = uvec3(seed, seed * 1664525u + 1013904223u, seed ^ 0x9E3779B9u) * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return vec3(v) * (1.0 / 4294967295.0);
}

bool computeLightShadowed(vec3 center, Light3dStruct light)
{
    // a light without a shadow shadows nothing
    int shadowIndex = light.shadowIndex;
    if (shadowIndex < 0) return false;

    // a point light's shadow map holds the distance from the light to what's nearest it along each direction
    if (light.lightType == 0)
    {
        vec3 positionShadow = center - light.origin;
        float shadowZ = length(positionShadow);
        float shadowDepth = textureLod(samplerCubeArray(shadowMaps, unfilteredSampler), vec4(positionShadow, float(shadowIndex - SHADOW_TEXTURES_MAX)), 0.0).x;
        return shadowZ > shadowDepth && shadowDepth != 0.0;
    }

    // a spot light's shadow texture holds the depth of what's nearest it, shadowing nothing outside of it
    vec4 positionShadowClip = shadowMatrices[shadowIndex] * vec4(center, 1.0);
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    if (shadowTexCoords.x < 0.0 || shadowTexCoords.x >= 1.0 || shadowTexCoords.y < 0.0 || shadowTexCoords.y >= 1.0) return false;
    float shadowDepth = textureLod(sampler2DArray(shadowTextures, unfilteredSampler), vec3(shadowTexCoords, float(shadowIndex)), 0.0).x;
    return shadowTexCoordsProj.z > shadowDepth && shadowDepth != 0.0;
}

vec3 computeLightScatter(vec3 center, vec3 toEye, float asymmetry)
{
    // scatter each point and spot light toward the eye, leaving directional lights to the evenly scattered light
    float g = asymmetry;
    vec3 scatter = vec3(0.0);
    for (int i = 0; i < precipitation.lightsCount; ++i)
    {
        // skip lights that aren't point or spot lights or that don't reach the particle
        Light3dStruct lightCurrent = lights[i];
        if (lightCurrent.lightType > 1) continue;
        vec3 d = lightCurrent.origin - center;
        float distanceSquared = dot(d, d);
        if (distanceSquared >= lightCurrent.cutoff * lightCurrent.cutoff) continue;
        float distance = sqrt(distanceSquared);
        vec3 l = d / max(distance, 1e-4);

        // compute the half-cone scalar for lights with cones
        float halfConeScalar = 1.0;
        if (lightCurrent.lightType == 1 || lightCurrent.coneOuter < TWO_PI)
        {
            float halfConeOuter = lightCurrent.coneOuter * 0.5;
            float cosAngle = dot(l, -lightCurrent.direction);
            if (cosAngle <= cos(halfConeOuter)) continue;
            float halfConeInner = lightCurrent.coneInner * 0.5;
            halfConeScalar = clamp(1.0 - (acos(cosAngle) - halfConeInner) / (halfConeOuter - halfConeInner), 0.0, 1.0);
        }

        // skip lights whose shadow shows something between them and the particle
        if (computeLightShadowed(center, lightCurrent)) continue;

        // scatter by the phase between the light's travel and the way to the eye, scaled to be one when even
        float cutoffScalar = 1.0 - smoothstep(lightCurrent.cutoff * (1.0 - precipitation.lightCutoffMargin), lightCurrent.cutoff, distance);
        float attenuation = 1.0 / (ATTENUATION_CONSTANT + lightCurrent.attenuationLinear * distance + lightCurrent.attenuationQuadratic * distanceSquared);
        float cosTheta = dot(-l, toEye);
        float phase = (1.0 - g * g) / pow(1.0 + g * g - 2.0 * g * cosTheta, 1.5);
        scatter += lightCurrent.color * lightCurrent.brightness * attenuation * halfConeScalar * cutoffScalar * phase;
    }
    return scatter * precipitation.lightScalar;
}

void main()
{
    // derive the particle from its instance
    bool rain = precipitation.precipitationType == 0;
    float volume = rain ? RAIN_VOLUME : SNOW_VOLUME;
    uint id = uint(gl_InstanceIndex);
    vec3 seed = hash3(id);
    vec3 seed2 = hash3(id + 0x51ED27u);
    float fallScalar = 1.0 + (min(floor(seed2.x * 9.0), 8.0) - 4.0) / FALL_SPEED_STEPS; // from 0.8 to 1.2
    float fallSpeed = (rain ? precipitation.rainFallSpeed : precipitation.snowFallSpeed) * fallScalar;
    vec3 velocity = vec3(precipitation.wind.x, -fallSpeed, precipitation.wind.z);

    // place the particle along its path, wrapping it into the volume ahead of the eye, which since the wrapping repeats
    // in the world leaves every particle where it is as the volume moves, swapping copies only where they've faded out
    float fallOffset = rain ? precipitation.rainFallOffset : precipitation.snowFallOffset;
    vec3 travel = vec3(precipitation.windOffset.x, -fallOffset * fallScalar, precipitation.windOffset.y);
    float sway = precipitation.swayOffset; // the sway's frequencies repeat together over its wrap
    if (!rain) travel.xz += vec2(sin(sway * 1.3 + seed2.y * 6.2832), cos(sway * 1.1 + seed2.z * 6.2832)) * SNOW_SWAY;
    vec3 forward = -(eye.viewInverse * vec4(0.0, 0.0, 1.0, 0.0)).xyz;
    vec3 focus = eye.center + forward * (volume * VOLUME_LEAD);
    vec3 offset = mod(seed * volume + travel - focus, volume) - volume * 0.5;
    vec3 center = focus + offset;
    vec3 fromEye = center - eye.center;

    // fade particles at the volume's edges, too near the eye, and where sheltered from the sky
    float distance = length(fromEye);
    fade = smoothstep(volume * 0.5, volume * 0.35, length(offset)) * smoothstep(0.0, NEAR_FADE, distance);
    fade *= 1.0 - smoothstep(precipitation.ceilingBegin, precipitation.ceilingEnd, center.y); // forms within the clouds
    if (center.y < precipitation.waterLevel) fade = 0.0; // hidden beneath the water
    if (precipitation.obstructionEnabled != 0)
    {
        vec4 obstructionClip = precipitation.obstructionMatrix * vec4(center, 1.0);
        vec3 obstructionNdc = obstructionClip.xyz / obstructionClip.w;
        vec2 obstructionTexCoords = obstructionNdc.xy * 0.5 + 0.5;
        if (all(greaterThanEqual(obstructionTexCoords, vec2(0.0))) && all(lessThanEqual(obstructionTexCoords, vec2(1.0))))
        {
            // NOTE: a texel left at the far plane's depth of 1 has nothing above it, sheltering nothing.
            float obstructorDepth = textureLod(sampler2D(obstructionTexture, unfilteredSampler), obstructionTexCoords, 0.0).x;
            bool sheltered = obstructorDepth < 1.0 && obstructionNdc.z > obstructorDepth + OBSTRUCTION_BIAS / precipitation.obstructionDepth;
            if (sheltered) fade = 0.0;
        }
    }

    // collapse faded particles outside the clip volume
    corner = texCoords * 2.0 - 1.0;
    light = vec3(0.0);
    if (fade <= 0.0)
    {
        gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
        return;
    }

    // light the particle
    vec3 toEye = -fromEye / max(distance, 1e-4);
    float asymmetry = rain ? RAIN_ASYMMETRY : SNOW_ASYMMETRY;
    light = precipitation.skyLight + computeLightScatter(center, toEye, asymmetry);

    // expand the particle into a quad, rain along its velocity and snow facing the eye, widening distant rain a little
    // so that it doesn't alias away while dimming it to keep its brightness
    vec3 vertex;
    if (rain)
    {
        vec3 axis = normalize(velocity);
        vec3 across = cross(axis, toEye); // falls back to any perpendicular when the streak points at the eye
        vec3 side = dot(across, across) > 1e-10 ? normalize(across) : normalize(cross(axis, abs(axis.y) < 0.99 ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0)));
        float width = precipitation.rainWidth * (1.0 + distance * 0.1);
        fade *= precipitation.rainWidth / width;
        float streakLength = min(length(velocity) * RAIN_STREAK_TIME, RAIN_STREAK_LENGTH_MAX);
        vertex = center + axis * (corner.y * streakLength * 0.5) + side * (corner.x * width * 0.5);
    }
    else
    {
        vec3 right = (eye.viewInverse * vec4(1.0, 0.0, 0.0, 0.0)).xyz;
        vec3 up = (eye.viewInverse * vec4(0.0, 1.0, 0.0, 0.0)).xyz;
        vertex = center + (right * corner.x + up * corner.y) * (precipitation.snowSize * mix(0.6, 1.4, seed2.y) * 0.5);
    }
    gl_Position = eye.viewProjection * vec4(vertex, 1.0);
}

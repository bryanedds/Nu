#version 450 core

const float SSRL_CLIP_GAMMA = 1.5;

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct SsrlTemporalStruct
{
    mat4 viewProjectionPrevious;
    vec3 eyeCenterPrevious;
    float blend;
    int historyValid;
    float depthTolerance;
    float roughnessCutoff;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform SsrlTemporalUniform { SsrlTemporalStruct ssrlTemporal; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D materialTexture;
layout(set = 0, binding = 4) uniform texture2D clearCoatPlusTexture;
layout(set = 0, binding = 5) uniform texture2D ssrlTexture;
layout(set = 0, binding = 6) uniform texture2D ssrlDistanceTexture;
layout(set = 0, binding = 7) uniform texture2D historyTexture;
layout(set = 0, binding = 8) uniform texture2D historyDistanceTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 historyOut;
layout(location = 1) out float historyDistanceOut;

float saturate(float v)
{
    return clamp(v, 0.0, 1.0);
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

// project a world position into the previous frame's tex coords
vec2 positionToTexCoordsPrevious(vec3 position)
{
    vec4 clip = ssrlTemporal.viewProjectionPrevious * vec4(position, 1.0);
    return clip.xy / clip.w * 0.5 + 0.5;
}

bool isInBounds(vec2 texCoords)
{
    return texCoords.x >= 0.0 && texCoords.x <= 1.0 && texCoords.y >= 0.0 && texCoords.y <= 1.0;
}

void main()
{
    // sample current reflection
    vec4 current = texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords);

    // ensure fragment was written, recording no eye distance where none was so that history there is rejected later
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    if (depth == 0.0)
    {
        historyOut = current;
        historyDistanceOut = 0.0;
        return;
    }

    // recover position from depth and record its distance from the eye for the next frame's disocclusion test
    vec4 position = depthToPosition(depth, texCoords);
    historyDistanceOut = length(position.xyz - eye.center);

    // compute the tent-filtered average of the current reflection's 3x3 neighborhood. Since each jittered pixel either
    // hits or misses, the raw reflection is too noisy for accumulation alone to smooth out, so the filtered average is
    // what's accumulated
    vec2 texelSize = 1.0 / vec2(textureSize(sampler2D(ssrlTexture, unfilteredSampler), 0).xy);
    vec4 neighborhoodFiltered = vec4(0.0);
    for (int i = -1; i <= 1; ++i)
    {
        for (int j = -1; j <= 1; ++j)
        {
            vec4 neighbor = texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords + vec2(i, j) * texelSize);
            neighborhoodFiltered += neighbor * (2.0 - abs(float(i))) * (2.0 - abs(float(j)));
        }
    }
    neighborhoodFiltered /= 16.0;

    // compute the bounds that history is clipped to from the mean and deviation of a wider neighborhood. A min-max box
    // of nearby pixels is often empty where hits are sparse, which would keep resetting history there
    vec4 moment1 = vec4(0.0);
    vec4 moment2 = vec4(0.0);
    for (int i = -2; i <= 2; i += 2)
    {
        for (int j = -2; j <= 2; j += 2)
        {
            vec4 neighbor = texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords + vec2(i, j) * texelSize);
            moment1 += neighbor;
            moment2 += neighbor * neighbor;
        }
    }
    moment1 /= 9.0;
    moment2 /= 9.0;
    vec4 deviation = sqrt(max(moment2 - moment1 * moment1, 0.0));
    vec4 neighborhoodMin = min(moment1 - SSRL_CLIP_GAMMA * deviation, neighborhoodFiltered);
    vec4 neighborhoodMax = max(moment1 + SSRL_CLIP_GAMMA * deviation, neighborhoodFiltered);

    // use filtered current reflection alone when there's no valid history
    if (ssrlTemporal.historyValid == 0)
    {
        historyOut = neighborhoodFiltered;
        return;
    }

    // compute roughness, mixing clear coat roughness with roughness value
    float roughness = texture(sampler2D(materialTexture, unfilteredSampler), texCoords).r;
    vec2 clearCoatPlus = texture(sampler2D(clearCoatPlusTexture, unfilteredSampler), texCoords).rg;
    roughness = mix(roughness, clearCoatPlus.g, clearCoatPlus.r);

    // reproject the surface itself, which suits rough reflections whose detail sticks to the surface
    vec2 texCoordsSurface = positionToTexCoordsPrevious(position.xyz);

    // reproject the reflected point seen behind the surface, which suits mirror-like reflections whose detail moves
    // with parallax as the eye moves
    vec2 texCoordsReflection = texCoordsSurface;
    float hitDistance = texture(sampler2D(ssrlDistanceTexture, unfilteredSampler), texCoords).r;
    if (hitDistance > 0.0)
    {
        vec3 incident = normalize(position.xyz - eye.center);
        vec3 positionVirtual = position.xyz + incident * hitDistance;
        texCoordsReflection = positionToTexCoordsPrevious(positionVirtual);
    }

    // blend between the two reprojections by roughness
    float roughnessLerp = ssrlTemporal.roughnessCutoff > 0.0 ? saturate(roughness / ssrlTemporal.roughnessCutoff) : 1.0;
    vec2 texCoordsPrevious = mix(texCoordsReflection, texCoordsSurface, roughnessLerp);

    // reject history that's off screen or whose surface was a different one last frame
    bool historyAccepted = isInBounds(texCoordsSurface) && isInBounds(texCoordsPrevious);
    if (historyAccepted)
    {
        float distancePrevious = texture(sampler2D(historyDistanceTexture, unfilteredSampler), texCoordsSurface).r;
        float distanceExpected = length(position.xyz - ssrlTemporal.eyeCenterPrevious);
        historyAccepted = abs(distancePrevious - distanceExpected) <= ssrlTemporal.depthTolerance * distanceExpected;
    }

    // accumulate clamped history with current reflection
    if (historyAccepted)
    {
        vec4 history = texture(sampler2D(historyTexture, filteredSampler), texCoordsPrevious);
        history = clamp(history, neighborhoodMin, neighborhoodMax);
        historyOut = mix(history, neighborhoodFiltered, ssrlTemporal.blend);
    }
    else historyOut = neighborhoodFiltered;
}

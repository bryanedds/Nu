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

struct SsgiTemporalStruct
{
    mat4 viewProjectionPrevious;
    vec3 eyeCenterPrevious;
    float blend;
    float clipGamma;
    int historyValid;
    float depthTolerance;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform SsgiTemporalUniform { SsgiTemporalStruct ssgiTemporal; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D ssgiTexture;
layout(set = 0, binding = 4) uniform texture2D historyTexture;
layout(set = 0, binding = 5) uniform texture2D historyDistanceTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 historyOut;
layout(location = 1) out float historyDistanceOut;

vec2 snapToTexel(vec2 texCoords, vec2 textureSize)
{
    // snap to the center of the geometry buffer texel a nearest sample at these coordinates reads, breaking ties at
    // reduced resolution consistently (see the ssao shader)
    return (floor(texCoords * textureSize + 0.25) + 0.5) / textureSize;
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
    vec4 clip = ssgiTemporal.viewProjectionPrevious * vec4(position, 1.0);
    return clip.xy / clip.w * 0.5 + 0.5;
}

bool isInBounds(vec2 texCoords)
{
    return texCoords.x >= 0.0 && texCoords.x <= 1.0 && texCoords.y >= 0.0 && texCoords.y <= 1.0;
}

void main()
{
    // sample current ssgi
    vec4 current = texture(sampler2D(ssgiTexture, unfilteredSampler), texCoords);

    // ensure fragment was written, recording no eye distance where none was so that history there is rejected later
    vec2 geometrySize = vec2(textureSize(sampler2D(depthTexture, unfilteredSampler), 0));
    vec2 texCoordsSnapped = snapToTexel(texCoords, geometrySize);
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoordsSnapped).r;
    if (depth == 0.0)
    {
        historyOut = current;
        historyDistanceOut = 0.0;
        return;
    }

    // recover position from depth and record its distance from the eye for the next frame's disocclusion test
    vec4 position = depthToPosition(depth, texCoordsSnapped);
    historyDistanceOut = length(position.xyz - eye.center);

    // compute the bounds that history is clipped to from the mean and deviation of the current neighborhood
    vec2 texelSize = 1.0 / vec2(textureSize(sampler2D(ssgiTexture, unfilteredSampler), 0).xy);
    vec4 moment1 = vec4(0.0);
    vec4 moment2 = vec4(0.0);
    for (int i = -1; i <= 1; ++i)
    {
        for (int j = -1; j <= 1; ++j)
        {
            vec4 neighbor = texture(sampler2D(ssgiTexture, unfilteredSampler), texCoords + vec2(i, j) * texelSize);
            moment1 += neighbor;
            moment2 += neighbor * neighbor;
        }
    }
    moment1 /= 9.0;
    moment2 /= 9.0;
    vec4 deviation = sqrt(max(moment2 - moment1 * moment1, 0.0));
    vec4 neighborhoodMin = min(moment1 - ssgiTemporal.clipGamma * deviation, current);
    vec4 neighborhoodMax = max(moment1 + ssgiTemporal.clipGamma * deviation, current);

    // use current ssgi alone when there's no valid history
    if (ssgiTemporal.historyValid == 0)
    {
        historyOut = current;
        return;
    }

    // reproject the surface, which diffuse light sticks to, rejecting history that's off screen or whose surface was a
    // different one last frame
    vec2 texCoordsPrevious = positionToTexCoordsPrevious(position.xyz);
    bool historyAccepted = isInBounds(texCoordsPrevious);
    if (historyAccepted)
    {
        float distancePrevious = texture(sampler2D(historyDistanceTexture, unfilteredSampler), texCoordsPrevious).r;
        float distanceExpected = length(position.xyz - ssgiTemporal.eyeCenterPrevious);
        historyAccepted = abs(distancePrevious - distanceExpected) <= ssgiTemporal.depthTolerance * distanceExpected;
    }

    // accumulate clamped history with current ssgi
    if (historyAccepted)
    {
        vec4 history = texture(sampler2D(historyTexture, filteredSampler), texCoordsPrevious);
        history = clamp(history, neighborhoodMin, neighborhoodMax);
        historyOut = mix(history, current, ssgiTemporal.blend);
    }
    else historyOut = current;
}

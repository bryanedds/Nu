#version 450 core

const int SAMPLES = 9;
const float WEIGHT_SPREAD = 0.5;

struct DepthOfFieldAdaptationStruct
{
    vec2 focalPoint;
    float focalRadius;
    float aspectRatio;
    int adaptedPreviously;
    float focalAdaptation;
};

layout(set = 0, binding = 0) uniform DepthOfFieldAdaptationUniform { DepthOfFieldAdaptationStruct depthOfFieldAdaptation; };
layout(set = 0, binding = 1) uniform texture2D depthTexture;
layout(set = 0, binding = 2) uniform texture2D focalDepthTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out float frag;

void main()
{
    // sample depths over a circle around the focal point, weighted toward it, leaving out what's off the screen and the
    // sky, which has no depth
    ivec2 depthResolution = textureSize(sampler2D(depthTexture, unfilteredSampler), 0);
    vec2 focalTexCoords = depthOfFieldAdaptation.focalPoint + vec2(0.5);
    vec2 focalRadii = depthOfFieldAdaptation.focalRadius * vec2(1.0 / depthOfFieldAdaptation.aspectRatio, 1.0);
    float depths[SAMPLES * SAMPLES];
    float weights[SAMPLES * SAMPLES];
    int depthCount = 0;
    float weightTotal = 0.0;
    for (int i = 0; i < SAMPLES; ++i)
    {
        for (int j = 0; j < SAMPLES; ++j)
        {
            vec2 offset = vec2(i, j) / float(SAMPLES - 1) * 2.0 - 1.0;
            float offsetSquared = dot(offset, offset);
            vec2 sampleTexCoords = focalTexCoords + offset * focalRadii;
            bool onScreen = all(greaterThanEqual(sampleTexCoords, vec2(0.0))) && all(lessThanEqual(sampleTexCoords, vec2(1.0)));
            if (offsetSquared <= 1.0 && onScreen)
            {
                ivec2 texel = min(ivec2(sampleTexCoords * vec2(depthResolution)), depthResolution - 1);
                float depth = texelFetch(sampler2D(depthTexture, unfilteredSampler), texel, 0).r;
                if (depth != 0.0)
                {
                    float weight = exp(-offsetSquared / (2.0 * WEIGHT_SPREAD * WEIGHT_SPREAD));
                    depths[depthCount] = depth;
                    weights[depthCount] = weight;
                    weightTotal += weight;
                    ++depthCount;
                }
            }
        }
    }

    // find the weighted median of the depths, which, unlike their average, is always a depth that something is at
    float focalDepth = 0.0;
    for (int i = 0; i < depthCount; ++i)
    {
        float weightCumulative = 0.0;
        for (int j = 0; j < depthCount; ++j)
            if (depths[j] <= depths[i])
                weightCumulative += weights[j];
        if (weightCumulative >= weightTotal * 0.5 && (focalDepth == 0.0 || depths[i] < focalDepth))
            focalDepth = depths[i];
    }

    // move the adapted focal depth toward the sampled one by the adaptation, in log space so that focus shifts alike near
    // and far, holding it when there's only sky to sample, or take the sampled one outright when there's no previous one
    float focalDepthAdapted = focalDepth;
    if (depthOfFieldAdaptation.adaptedPreviously != 0)
    {
        float focalDepthPrevious = texelFetch(sampler2D(focalDepthTexture, unfilteredSampler), ivec2(0), 0).r;
        if (focalDepth == 0.0) focalDepthAdapted = focalDepthPrevious;
        else if (focalDepthPrevious != 0.0) focalDepthAdapted = exp2(mix(log2(focalDepthPrevious), log2(focalDepth), depthOfFieldAdaptation.focalAdaptation));
    }

    // write fragment
    frag = focalDepthAdapted;
}

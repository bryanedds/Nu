#version 450 core

struct DepthOfFieldStruct
{
    int focalType;
    float nearStrength;
    float farStrength;
    float nearDistance;
    float farDistance;
    float focalDistance;
    float aperture;
};

layout(set = 0, binding = 0) uniform DepthOfFieldUniform { DepthOfFieldStruct depthOfField; };
layout(set = 0, binding = 1) uniform texture2D depthTexture;
layout(set = 0, binding = 2) uniform texture2D focalDepthTexture;
layout(set = 0, binding = 3) uniform texture2D blurredTexture;
layout(set = 0, binding = 4) uniform texture2D unblurredTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

void main()
{
    // retrieve unblurred color
    vec4 unblurredColor = texture(sampler2D(unblurredTexture, unfilteredSampler), texCoords);

    // sample depth values that may be invalid when 0.0
    vec2 texelSize = vec2(1.0) / textureSize(sampler2D(depthTexture, unfilteredSampler), 0);
    float depths[] =
        float[](
            texture(sampler2D(depthTexture, unfilteredSampler), texCoords + texelSize * vec2(-1.0, -1.0)).r,
            texture(sampler2D(depthTexture, unfilteredSampler), texCoords + texelSize * vec2(1.0, -1.0)).r,
            texture(sampler2D(depthTexture, unfilteredSampler), texCoords + texelSize * vec2(-1.0, 1.0)).r,
            texture(sampler2D(depthTexture, unfilteredSampler), texCoords + texelSize * vec2(1.0, 1.0)).r);

    // compute average of valid depth values
    int depthCount = 0;
    float depth = 0.0;
    for (int i = 0; i < 4; ++i)
    {
        float depthCurrent = depths[i];
        if (depthCurrent != 0.0)
        {
            depth += depthCurrent;
            ++depthCount;
        }
    }
    depth /= float(depthCount);

    // compute frag
    if (depthCount > 0)
    {
        vec4 blurredColor = texture(sampler2D(blurredTexture, filteredSampler), texCoords); // filtered since half-res
        if (depthOfField.focalType == 0)
        {
            float blur =
                depth <= depthOfField.focalDistance ?
                (1.0 - smoothstep(depthOfField.nearDistance, depthOfField.focalDistance, depth)) * depthOfField.nearStrength :
                smoothstep(depthOfField.focalDistance, depthOfField.farDistance, depth) * depthOfField.farStrength;
            frag = mix(unblurredColor, blurredColor, blur);
        }
        else
        {
            // blur by difference of inverse depths as a lens does, or not at all when only sky has been in focus so far
            float focalDepth = texelFetch(sampler2D(focalDepthTexture, unfilteredSampler), ivec2(0), 0).r;
            float blur = focalDepth != 0.0 ? clamp(depthOfField.aperture * abs(1.0 / focalDepth - 1.0 / depth), 0.0, 1.0) : 0.0;
            frag = mix(unblurredColor, blurredColor, blur);
        }
    }
    else frag = unblurredColor;
}

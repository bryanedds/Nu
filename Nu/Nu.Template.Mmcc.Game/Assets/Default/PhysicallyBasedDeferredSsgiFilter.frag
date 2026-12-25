#version 450 core

const float SSGI_FILTER_DEPTH_SHARPNESS = 32.0; // how quickly a tap's weight falls off with its relative depth difference
const float SSGI_FILTER_NORMAL_POWER = 1.0; // how quickly a tap's weight falls off as its normal turns away

struct SsgiFilterStruct
{
    vec2 scale;
};

layout(set = 0, binding = 0) uniform SsgiFilterUniform { SsgiFilterStruct ssgiFilter; };
layout(set = 0, binding = 1) uniform texture2D depthTexture;
layout(set = 0, binding = 2) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 3) uniform texture2D ssgiTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

vec2 snapToTexel(vec2 texCoords, vec2 textureSize)
{
    // snap to the center of the geometry buffer texel a nearest sample at these coordinates reads, breaking ties at
    // reduced resolution consistently (see the ssao shader)
    return (floor(texCoords * textureSize + 0.25) + 0.5) / textureSize;
}

// compute the change of inverse depth, which is linear across a flat surface on screen, per tex coord unit
vec2 computeDepthInverseSlope(float depth, vec2 texCoords, vec2 geometrySize)
{
    // use the lesser change to either side so that the slope doesn't reach across an edge
    vec2 texelSize = 1.0 / geometrySize;
    float left = texture(sampler2D(depthTexture, unfilteredSampler), texCoords - vec2(texelSize.x, 0.0)).r;
    float right = texture(sampler2D(depthTexture, unfilteredSampler), texCoords + vec2(texelSize.x, 0.0)).r;
    float below = texture(sampler2D(depthTexture, unfilteredSampler), texCoords - vec2(0.0, texelSize.y)).r;
    float above = texture(sampler2D(depthTexture, unfilteredSampler), texCoords + vec2(0.0, texelSize.y)).r;
    float leftChange = left != 0.0 ? 1.0 / depth - 1.0 / left : 1.0;
    float rightChange = right != 0.0 ? 1.0 / right - 1.0 / depth : 1.0;
    float belowChange = below != 0.0 ? 1.0 / depth - 1.0 / below : 1.0;
    float aboveChange = above != 0.0 ? 1.0 / above - 1.0 / depth : 1.0;
    return
        vec2(
            abs(leftChange) < abs(rightChange) ? leftChange : rightChange,
            abs(belowChange) < abs(aboveChange) ? belowChange : aboveChange) * geometrySize;
}

// compute how far a tap's depth is from this surface, whether taken as flat along its slope or as facing the eye
float computeDepthDifference(float tapDepth, vec2 tapOffset, float depth, vec2 depthInverseSlope)
{
    float depthInverse = 1.0 / depth + dot(depthInverseSlope, tapOffset);
    float depthSloped = depthInverse > 0.0 ? 1.0 / depthInverse : depth;
    return min(abs(tapDepth - depthSloped), abs(tapDepth - depth));
}

void main()
{
    // ensure fragment was written
    vec2 geometrySize = vec2(textureSize(sampler2D(depthTexture, unfilteredSampler), 0));
    vec2 texCoordsSnapped = snapToTexel(texCoords, geometrySize);
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoordsSnapped).r;
    if (depth == 0.0) discard;
    vec3 normal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoordsSnapped).xyz);
    vec2 depthInverseSlope = computeDepthInverseSlope(depth, texCoordsSnapped, geometrySize);

    // average nearby ssgi over the a-trous kernel at this pass's tap spacing, weighted by the b3-spline, by how alike
    // each tap's surface is to this one so that light doesn't bleed across edges, and by how many frames each tap has
    // accumulated so that newly seen surfaces take after settled ones, leaving out taps that are off screen
    const float kernel[3] = float[3](3.0 / 8.0, 1.0 / 4.0, 1.0 / 16.0);
    vec3 sum = vec3(0.0);
    float weightSum = 0.0;
    float frameCountSum = 0.0;
    for (int i = -2; i <= 2; ++i)
    {
        for (int j = -2; j <= 2; ++j)
        {
            vec2 tapTexCoords = texCoords + vec2(i, j) * ssgiFilter.scale;
            if (tapTexCoords.x < 0.0 || tapTexCoords.x > 1.0 || tapTexCoords.y < 0.0 || tapTexCoords.y > 1.0) continue;
            vec2 tapTexCoordsSnapped = snapToTexel(tapTexCoords, geometrySize);
            float tapDepth = texture(sampler2D(depthTexture, unfilteredSampler), tapTexCoordsSnapped).r;
            if (tapDepth == 0.0) continue;
            vec3 tapNormal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), tapTexCoordsSnapped).xyz);
            float weightKernel = kernel[abs(i)] * kernel[abs(j)];
            float depthDifference = computeDepthDifference(tapDepth, tapTexCoordsSnapped - texCoordsSnapped, depth, depthInverseSlope);
            float weightDepth = exp(-depthDifference / depth * SSGI_FILTER_DEPTH_SHARPNESS);
            float weightNormal = pow(max(dot(tapNormal, normal), 0.0), SSGI_FILTER_NORMAL_POWER);
            float weight = weightKernel * weightDepth * weightNormal;
            vec4 tapSsgi = texture(sampler2D(ssgiTexture, unfilteredSampler), tapTexCoords);
            float tapFrameCount = max(tapSsgi.a, 1.0);
            sum += tapSsgi.rgb * weight * tapFrameCount;
            weightSum += weight;
            frameCountSum += weight * tapFrameCount;
        }
    }

    // write
    frag = weightSum > 0.0 ? vec4(sum / frameCountSum, frameCountSum / weightSum) : vec4(0.0);
}

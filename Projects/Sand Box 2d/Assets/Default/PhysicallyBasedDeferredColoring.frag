#version 450 core

const float PI = 3.141592654;
const float PI_OVER_2 = PI / 2.0;
const float SSGI_UPSAMPLE_DEPTH_SHARPNESS = 32.0; // how quickly an ssgi texel's weight falls off with relative depth
const float SSGI_UPSAMPLE_NORMAL_POWER = 8.0; // how quickly an ssgi texel's weight falls off as its normal turns

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct Lighting3dStruct
{
    float lightCutoffMargin;
    vec3 lightAmbientColor;
    float lightAmbientBrightness;
    float lightAmbientBoostCutoff;
    float lightAmbientBoostIntensity;
    int lightShadowSamples;
    float lightShadowBias;
    float lightShadowSampleScalar;
    float lightShadowExponent;
    float lightShadowDensity;
    vec3 foggingVarianceOffset;
    float foggingVariance;
    float foggingVarianceScale;
    float foggingBaseHeight;
    float foggingHeightFalloff;
    int distanceFogEnabled;
    int distanceFogType;
    float distanceFogStart;
    float distanceFogFinish;
    float distanceFogDensity;
    vec4 distanceFogColor;
    int ssvfEnabled;
    float ssvfIntensity;
    int ssvfSteps;
    float ssvfAsymmetry;
    int ssrrEnabled;
    float ssrrIntensity;
    float ssrrDetail;
    int ssrrRefinementsMax;
    float ssrrRayThickness;
    float ssrrDistanceCutoff;
    float ssrrDistanceCutoffMargin;
    float ssrrEdgeHorizontalMargin;
    float ssrrEdgeVerticalMargin;
    int ssrlEnabled;
    float ssrlIntensity;
    float ssrlBoost;
    float ssrlDetail;
    int ssrlRefinementsMax;
    float ssrlRayThickness;
    float ssrlTowardEyeCutoff;
    float ssrlDistanceCutoff;
    float ssrlDistanceCutoffMargin;
    float ssrlRoughnessCutoff;
    float ssrlRoughnessCutoffMargin;
    float ssrlSlopeCutoff;
    float ssrlSlopeCutoffMargin;
    float ssrlEdgeHorizontalMargin;
    float ssrlEdgeVerticalMargin;
    float shadowNear;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform Lighting3dUniform { Lighting3dStruct lighting; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 4) uniform texture2D materialTexture;
layout(set = 0, binding = 5) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 6) uniform texture2D clearCoatPlusTexture;
layout(set = 0, binding = 7) uniform texture2D userDefinedBufferTexture;
layout(set = 0, binding = 8) uniform texture2D lightAccumTexture;
layout(set = 0, binding = 9) uniform texture2D brdfTexture;
layout(set = 0, binding = 10) uniform texture2D ambientTexture;
layout(set = 0, binding = 11) uniform texture2D irradianceTexture;
layout(set = 0, binding = 12) uniform texture2D environmentFilterTexture;
layout(set = 0, binding = 13) uniform texture2D ssaoTexture;
layout(set = 0, binding = 14) uniform texture2D ssgiTexture;
layout(set = 0, binding = 15) uniform texture2D ssrlTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec3 colorOut;
layout(location = 1) out float depthOut;

float saturate(float v)
{
    return clamp(v, 0.0f, 1.0);
}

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

vec3 upsampleSsgi(float depth, vec3 normal, vec2 texCoords)
{
    // weight the four ssgi texels nearest this fragment bilinearly and by how alike their surfaces are to this one so
    // that ssgi's edges follow the geometry buffers rather than ssgi's reduced resolution
    vec2 geometrySize = vec2(textureSize(sampler2D(depthTexture, unfilteredSampler), 0));
    vec2 ssgiSize = vec2(textureSize(sampler2D(ssgiTexture, unfilteredSampler), 0));
    vec2 ssgiTexel = texCoords * ssgiSize - 0.5;
    vec2 ssgiTexelBase = floor(ssgiTexel);
    vec2 ssgiTexelFraction = ssgiTexel - ssgiTexelBase;
    vec2 depthInverseSlope = computeDepthInverseSlope(depth, texCoords, geometrySize);
    vec3 sum = vec3(0.0);
    float weightSum = 0.0;
    vec3 ssgiAlikest = vec3(0.0);
    float weightAlikest = -1.0;
    for (int i = 0; i < 2; ++i)
    {
        for (int j = 0; j < 2; ++j)
        {
            vec2 tapTexCoords = (ssgiTexelBase + vec2(i, j) + 0.5) / ssgiSize;
            vec2 tapTexCoordsSnapped = snapToTexel(tapTexCoords, geometrySize);
            float tapDepth = texture(sampler2D(depthTexture, unfilteredSampler), tapTexCoordsSnapped).r;
            if (tapDepth == 0.0) continue;
            vec3 tapNormal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), tapTexCoordsSnapped).xyz);
            vec3 tapSsgi = texture(sampler2D(ssgiTexture, unfilteredSampler), tapTexCoords).rgb;
            float weightBilinear =
                (i == 0 ? 1.0 - ssgiTexelFraction.x : ssgiTexelFraction.x) *
                (j == 0 ? 1.0 - ssgiTexelFraction.y : ssgiTexelFraction.y);
            float depthDifference = computeDepthDifference(tapDepth, tapTexCoordsSnapped - texCoords, depth, depthInverseSlope);
            float weightDepth = exp(-depthDifference / depth * SSGI_UPSAMPLE_DEPTH_SHARPNESS);
            float weightNormal = pow(max(dot(tapNormal, normal), 0.0), SSGI_UPSAMPLE_NORMAL_POWER);
            float weightAlike = weightDepth * weightNormal;
            sum += tapSsgi * weightBilinear * weightAlike;
            weightSum += weightBilinear * weightAlike;
            if (weightAlike > weightAlikest)
            {
                ssgiAlikest = tapSsgi;
                weightAlikest = weightAlike;
            }
        }
    }

    // fall back on the alikest texel when no texel is alike enough to weigh, such as on features thinner than a texel
    return weightSum > 0.0001 ? sum / weightSum : ssgiAlikest;
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

vec3 fresnelSchlick(float cosTheta, vec3 f0)
{
    return f0 + (1.0 - f0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

vec3 fresnelSchlickRoughness(float cosTheta, vec3 f0, float roughness)
{
    return f0 + (max(vec3(1.0 - roughness), f0) - f0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

void main()
{
    // ensure fragment was written
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    if (depth == 0.0) discard;

    // recover position from depth
    vec4 position = depthToPosition(depth, texCoords);

    // retrieve remaining data from geometry buffers
    vec3 albedo = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords).rgb;
    vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), texCoords);
    vec3 normal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoords).xyz);
    vec2 clearCoatPlus = texture(sampler2D(clearCoatPlusTexture, unfilteredSampler), texCoords).rg;
    float clearCoat = clearCoatPlus.r;
    float clearCoatRoughness = clearCoatPlus.g;
    vec3 lightAccum = texture(sampler2D(lightAccumTexture, unfilteredSampler), texCoords).rgb;

    // retrieve data from intermediate buffers
    vec4 ambientColorAndBrightness = texture(sampler2D(ambientTexture, unfilteredSampler), texCoords);
    vec3 irradiance = texture(sampler2D(irradianceTexture, unfilteredSampler), texCoords).rgb;
    vec3 environmentFilter = texture(sampler2D(environmentFilterTexture, unfilteredSampler), texCoords).rgb;
    float ssao = texture(sampler2D(ssaoTexture, filteredSampler), texCoords).r;
    vec3 ssgi = upsampleSsgi(depth, normal, texCoords);

    // compute materials
    float roughness = material.r;
    float metallic = material.g;
    float ambientOcclusion = material.b * ssao;
    float emissionEncoded = min(material.a, 254.0 / 255.0); // NOTE: decodes what geometry passes encode as e / (1 + e).
    vec3 emission = vec3(emissionEncoded / (1.0 - emissionEncoded));

    // mix clear coat roughness with roughness value
    roughness = mix(roughness, clearCoatRoughness, clearCoat);

    // compute lighting terms
    vec3 v = normalize(eye.center - position.xyz);
    float nDotV = saturate(dot(normal, v));
    vec3 f0 = mix(vec3(0.04), albedo, metallic); // if dia-electric (plastic) use f0 of 0.04f and if metal, use the albedo color as f0.

    // compute ambient light
    vec3 ambientColor = ambientColorAndBrightness.rgb;
    float ambientBrightness = ambientColorAndBrightness.a;
    float ambientBoostFactor = smoothstep(1.0 - lighting.lightAmbientBoostCutoff, 1.0, 1.0 - roughness);
    float ambientBoost = 1.0 + ambientBoostFactor * lighting.lightAmbientBoostIntensity;
    vec3 ambientLight = ambientColor * ambientBrightness * ambientBoost * ambientOcclusion;

    // compute how much light the surface reflects specularly, with that which bounces between microfacets more than once
    // added back (Fdez-Aguera 2019)
    vec3 f = fresnelSchlickRoughness(nDotV, f0, roughness);
    vec2 environmentBrdf = texture(sampler2D(brdfTexture, filteredSampler), vec2(nDotV, roughness)).rg;
    vec3 scatterSingle = f * environmentBrdf.x + environmentBrdf.y;
    float scatterRemaining = 1.0 - (environmentBrdf.x + environmentBrdf.y);
    vec3 fAverage = f0 + (1.0 - f0) / 21.0;
    vec3 scatterMultiple = scatterRemaining * scatterSingle * fAverage / (1.0 - scatterRemaining * fAverage);

    // compute diffuse term
    vec3 kS = scatterSingle + scatterMultiple;
    vec3 kD = 1.0 - kS;
    kD *= 1.0 - metallic;
    vec3 diffuse = kD * irradiance * albedo * ambientLight;

    // add screen-space global illumination to the diffuse term, darkened only by the material's own occlusion since ssgi
    // already finds what's occluded on screen
    diffuse += kD * albedo * ssgi * material.b;

    // compute specular term, mixing in screen-space reflection, its color already premultiplied by its weight
    vec3 specularEnvironment = environmentFilter * ambientLight;
    vec4 ssrl = lighting.ssrlEnabled == 1 ? texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords) : vec4(0.0);
    vec3 specular = ((1.0 - ssrl.a) * specularEnvironment + ssrl.rgb) * scatterSingle;

    // add light that bounced more than once, which is spread out enough to come from irradiance rather than reflection
    specular += scatterMultiple * (irradiance * ambientLight + ssgi * material.b);

    // write color
    colorOut = lightAccum + diffuse + emission * albedo + specular;

    // write depth
    depthOut = depth;
}

#version 450 core

const float PI = 3.141592654;
const float PI_OVER_2 = PI / 2.0;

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
    float lightAmbientBoostScalar;
    int lightShadowSamples;
    float lightShadowBias;
    float lightShadowSampleScalar;
    float lightShadowExponent;
    float lightShadowDensity;
    int fogEnabled;
    int fogType;
    float fogStart;
    float fogFinish;
    float fogDensity;
    vec4 fogColor;
    vec3 fogVarianceOffset;
    float fogVariance;
    float fogVarianceScale;
    float fogBaseHeight;
    float fogHeightFalloff;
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
    float ssrlDetail;
    int ssrlRefinementsMax;
    float ssrlRayThickness;
    float ssrlTowardEyeCutoff;
    float ssrlDepthCutoff;
    float ssrlDepthCutoffMargin;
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
layout(set = 0, binding = 14) uniform texture2D ssrlTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec3 colorOut;
layout(location = 1) out float depthOut;

float saturate(float v)
{
    return clamp(v, 0.0f, 1.0);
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
    float ambientBoost = 1.0 + ambientBoostFactor * lighting.lightAmbientBoostScalar;
    vec3 ambientLight = ambientColor * ambientBrightness * ambientBoost * ambientOcclusion;

    // compute diffuse term
    vec3 f = fresnelSchlickRoughness(nDotV, f0, roughness);
    vec3 kS = f;
    vec3 kD = 1.0 - kS;
    kD *= 1.0 - metallic;
    vec3 diffuse = kD * irradiance * albedo * ambientLight;

    // compute specular term
    vec2 environmentBrdf = texture(sampler2D(brdfTexture, filteredSampler), vec2(nDotV, roughness)).rg;
    vec3 specularEnvironmentSubterm = f * environmentBrdf.x + environmentBrdf.y;
    vec3 specularEnvironment = environmentFilter * specularEnvironmentSubterm * ambientLight;

    // mix in screen-space reflection, its color already premultiplied by its weight
    vec4 ssrl = lighting.ssrlEnabled == 1 ? texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords) : vec4(0.0);
    vec3 specular = (1.0 - ssrl.a) * specularEnvironment + ssrl.rgb;

    // write color
    colorOut = lightAccum + diffuse + emission * albedo + specular;

    // write depth
    depthOut = depth;
}

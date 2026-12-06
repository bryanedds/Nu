#version 450 core

const float PI = 3.141592654;
const float TWO_PI = PI * 2.0;
const float PI_OVER_2 = PI / 2.0;
const float ATTENUATION_CONSTANT = 1.0;
const int LIGHTS_MAX = 64;
const int SHADOW_TEXTURES_MAX = 12;
const int SHADOW_MAPS_MAX = 11;
const float SHADOW_DIRECTIONAL_SEAM_INSET = 0.05; // TODO: see if this should be proportionate to shadow texel size.
const float SHADOW_DIRECTIONAL_CUTOFF = 0.75;
const int SHADOW_CASCADES_MAX = 1;
const int SHADOW_CASCADE_LEVELS = 3;
const int SHADOW_MATRICES_MAX = SHADOW_TEXTURES_MAX + SHADOW_CASCADES_MAX * SHADOW_CASCADE_LEVELS + SHADOW_CASCADES_MAX; // the vista matrix of each cascaded shadow follows the cascade matrices
const float SHADOW_CASCADE_SEAM_TEXELS = 6.0; // cascade edge inset in shadow texels, covering the shadow blur's reach
const float SHADOW_CASCADE_BLEND = 0.15; // fraction of a cascade's depth range over which it cross-fades into the next
const float SHADOW_FOV_MAX = 2.1;
const float CLEAR_COAT_REFRACTIVE_INDEX = 1.5; // typical for automotive clear coat
const float SSS_TRAVEL_MAX = 2.0; // the most travel any one shadow sample contributes; past this no scatter type passes light, and capping keeps a far occluder from swamping the average
const float SSS_TRAVEL_RADIUS = 0.3; // world radius over which travel is averaged so scattering fades in and out across an occluder's silhouette like a soft shadow
const float CLOUD_SHADOW_LIGHT_HEIGHT_MIN = 0.05; // must match AtmosphereCloudShadow.frag
const float CLOUD_SHADOW_FADE_BEGIN = 0.8; // portion of the cloud shadow map's half span where it begins fading out
const float SSS_SHADOW_FADE = 0.25; // portion of the shadow distance, at its far end, foliage scattering fades over
const int SSS_TRAVEL_TAPS = 2; // taps to each side of center, so (2 * SSS_TRAVEL_TAPS + 1)^2 samples
const float SSS_TRAVEL_SPOT_SPREAD = 4.0; // texels between spot light samples, which lack an orthographic world scale

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct Lighting3d2Struct
{
    float lightCutoffMargin;
    int lightShadowSamples;
    float lightShadowBias;
    float lightShadowSampleScalar;
    float lightShadowExponent;
    float lightShadowDensity;
    int sssEnabled;
    int lightsCount;
    float shadowNear;
    float shadowCascadeSplitLambda;
    float cloudShadowCenterX;
    float cloudShadowCenterZ;
    float cloudShadowSpan;
    int cloudShadowEnabled;
    float cloudShadowGroundHeight;
    vec4 lightShadowExponents; // the exponents of each shadow cascade and then the vista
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
layout(set = 0, binding = 1) uniform Lighting2Uniform { Lighting3d2Struct lighting2; };
layout(set = 0, binding = 2) uniform Light3dsUniform { Light3dStruct lights[LIGHTS_MAX]; };
layout(set = 0, binding = 3) uniform ShadowMatricesUniform { mat4 shadowMatrices[SHADOW_MATRICES_MAX]; };
layout(set = 0, binding = 4) uniform texture2D depthTexture;
layout(set = 0, binding = 5) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 6) uniform texture2D materialTexture;
layout(set = 0, binding = 7) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 8) uniform texture2D subdermalPlusTexture;
layout(set = 0, binding = 9) uniform texture2D scatterPlusTexture;
layout(set = 0, binding = 10) uniform texture2D clearCoatPlusTexture;
layout(set = 0, binding = 11) uniform texture2D userDefinedBufferTexture;
layout(set = 0, binding = 12) uniform texture2DArray shadowTextures;
layout(set = 0, binding = 13) uniform textureCube shadowMaps[SHADOW_MAPS_MAX];
layout(set = 0, binding = 14) uniform texture2DArray shadowCascades[SHADOW_CASCADES_MAX];
layout(set = 0, binding = 15) uniform texture2D cloudShadowTexture;
layout(set = 0, binding = 16) uniform texture2D shadowVistas[SHADOW_CASCADES_MAX];

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec3 frag;

float saturate(float v)
{
    return clamp(v, 0.0, 1.0);
}

float linstep(float low, float high, float v)
{
    return clamp((v - low) / (high - low), 0.0, 1.0);
}

vec3 rotate(vec3 axis, float angle, vec3 v)
{
    return mix(dot(axis, v) * axis, v, cos(angle)) + cross(axis, v) * sin(angle);
}

float signNotZero(float f)
{
    return f >= 0.0 ? 1.0 : -1.0;
}

vec2 signNotZero(vec2 v)
{
    return vec2(signNotZero(v.x), signNotZero(v.y));
}

vec3 decodeOctahedral(vec2 o)
{
    vec3 v = vec3(o.x, o.y, 1.0 - abs(o.x) - abs(o.y));
    if (v.z < 0.0) v.xy = (1.0 - abs(v.yx)) * signNotZero(v.xy);
    return normalize(v);
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

float depthViewToDepthBuffer(float near, float far, float depthView)
{
    float z = -depthView;
    return far * (z - near) / (z * (far - near));
}

float depthScreenToDepthView(float near, float far, float depthScreen)
{
    float a = -far / (far - near);
    float b = -(far * near) / (far - near);
    return b / (depthScreen + a);
}

float worldToDepthView(float near, float far, mat4 viewProjection, vec4 position)
{
    float a = -far / (far - near);
    float b = -(far * near) / (far - near);
    vec4 positionClip = viewProjection * position;
    float ndcZ = positionClip.z / positionClip.w;
    return b / (ndcZ + a);
}

float distributionGGX(vec3 normal, vec3 h, float roughness)
{
    float a = roughness * roughness;
    float aPow2 = a * a;
    float nDotH = saturate(dot(normal, h));
    float nDotHPow2 = nDotH * nDotH;
    float nom = aPow2;
    float denom = nDotHPow2 * (aPow2 - 1.0) + 1.0;
    denom = PI * denom * denom;
    return nom / denom;
}

float geometrySchlickGGX(float nDotV, float roughness)
{
    float r = roughness + 1.0;
    float k = r * r / 8.0;
    float nom = nDotV;
    float denom = nDotV * (1.0 - k) + k;
    return nom / denom;
}

float geometrySchlick(vec3 n, vec3 v, vec3 l, float roughness)
{
    float nDotV = saturate(dot(n, v));
    float nDotL = saturate(dot(n, l));
    float ggx2 = geometrySchlickGGX(nDotV, roughness);
    float ggx1 = geometrySchlickGGX(nDotL, roughness);
    return ggx1 * ggx2;
}

vec3 fresnelSchlick(float cosTheta, vec3 f0)
{
    return f0 + (1.0 - f0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

vec3 fresnelSchlickRoughness(float cosTheta, vec3 f0, float roughness)
{
    return f0 + (max(vec3(1.0 - roughness), f0) - f0) * pow(clamp(1.0 - cosTheta, 0.0, 1.0), 5.0);
}

float fadeShadowScalar(vec2 shadowTexCoords, float shadowScalar)
{
    vec2 normalized = abs(shadowTexCoords * 2.0 - 1.0);
    float fadeScalar =
        max(smoothstep(0.85, 1.0, normalized.x),
            smoothstep(0.85, 1.0, normalized.y));
    return 1.0 - (1.0 - shadowScalar) * (1.0 - fadeScalar);
}

float interleavedGradientNoise(vec2 position)
{
    return fract(52.9829189 * fract(dot(position, vec2(0.06711056, 0.00583715))));
}

vec3 interleavedGradientNoise3(vec2 position)
{
    return vec3(
        interleavedGradientNoise(position),
        interleavedGradientNoise(position + vec2(47.0, 17.0)),
        interleavedGradientNoise(position + vec2(13.0, 71.0)));
}

float computeCloudShadowScalar(vec3 position, vec3 l)
{
    // the fraction of a directional light the clouds let through to a position, projecting the position along the
    // light onto the cloud shadow map's ground plane at the ground's height, fading out toward the map's edges
    if (lighting2.cloudShadowEnabled == 0 || l.y <= 0.0) return 1.0;
    vec2 drift = l.xz / max(l.y, CLOUD_SHADOW_LIGHT_HEIGHT_MIN);
    vec2 ground = position.xz - drift * (position.y - lighting2.cloudShadowGroundHeight);
    vec2 center = vec2(lighting2.cloudShadowCenterX, lighting2.cloudShadowCenterZ);
    vec2 shadowTexCoords = (ground - center) / lighting2.cloudShadowSpan + 0.5;
    float edge = max(abs(shadowTexCoords.x * 2.0 - 1.0), abs(shadowTexCoords.y * 2.0 - 1.0));
    if (edge >= 1.0) return 1.0;
    float shadowScalar = texture(sampler2D(cloudShadowTexture, filteredSampler), shadowTexCoords).r;
    return mix(shadowScalar, 1.0, smoothstep(CLOUD_SHADOW_FADE_BEGIN, 1.0, edge));
}

float computeShadowScalarPoint(vec4 position, vec3 lightOrigin, int shadowIndex)
{
    vec3 dither = interleavedGradientNoise3(gl_FragCoord.xy);
    vec3 positionShadow = position.xyz - lightOrigin;
    float shadowZ = length(positionShadow);
    float shadowHits = 0.0;
    for (int i = 0; i < lighting2.lightShadowSamples; ++i)
    {
        for (int j = 0; j < lighting2.lightShadowSamples; ++j)
        {
            for (int k = 0; k < lighting2.lightShadowSamples; ++k)
            {
                vec3 offset = (vec3(i, j, k) + dither - vec3(lighting2.lightShadowSamples * 0.5)) * (lighting2.lightShadowSampleScalar / lighting2.lightShadowSamples);
                shadowHits += shadowZ - lighting2.lightShadowBias > texture(samplerCube(shadowMaps[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), positionShadow + offset).x ? 1.0 : 0.0;
            }
        }
    }
    return 1.0 - shadowHits / (lighting2.lightShadowSamples * lighting2.lightShadowSamples * lighting2.lightShadowSamples);
}

float computeShadowScalarSpot(vec4 position, float lightConeOuter, int shadowIndex)
{
    mat4 shadowMatrix = shadowMatrices[shadowIndex];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (shadowTexCoordsProj.x >= -1.0 && shadowTexCoordsProj.x < 1.0 &&
        shadowTexCoordsProj.y >= -1.0 && shadowTexCoordsProj.y < 1.0 &&
        shadowTexCoordsProj.z >= 0.0 && shadowTexCoordsProj.z < 1.0)
    {
        vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
        float shadowZ = shadowTexCoordsProj.z;
        float shadowZExp = exp(-lighting2.lightShadowExponent * shadowZ);
        float shadowDepthExp = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).y;
        float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
        shadowScalar = pow(shadowScalar, lighting2.lightShadowDensity);
        shadowScalar = lightConeOuter > SHADOW_FOV_MAX ? fadeShadowScalar(shadowTexCoords, shadowScalar) : shadowScalar;
        return shadowScalar;
    }
    return 1.0;
}

float computeShadowScalarDirectional(vec4 position, int shadowIndex)
{
    mat4 shadowMatrix = shadowMatrices[shadowIndex];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (shadowTexCoordsProj.x >= -1.0 + SHADOW_DIRECTIONAL_SEAM_INSET && shadowTexCoordsProj.x < 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET &&
        shadowTexCoordsProj.y >= -1.0 + SHADOW_DIRECTIONAL_SEAM_INSET && shadowTexCoordsProj.y < 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET &&
        shadowTexCoordsProj.z >= SHADOW_DIRECTIONAL_SEAM_INSET * 0.5f && shadowTexCoordsProj.z < 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET * 0.5f)
    {
        vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
        float shadowZ = shadowTexCoordsProj.z;
        float shadowZExp = exp(-lighting2.lightShadowExponent * shadowZ);
        float shadowDepthExp = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).y;
        float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
        shadowScalar = pow(shadowScalar, lighting2.lightShadowDensity);
        float shadowFadeX = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.x));
        float shadowFadeY = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.y));
        float shadowFadeZ = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.z * 2.0 - 1.0));
        float shadowFadeScalar = min(shadowFadeX, min(shadowFadeY, shadowFadeZ));
        return mix(1.0, shadowScalar, shadowFadeScalar);
    }
    return 1.0;
}

float sampleShadowCascade(vec4 position, int shadowIndex, int cascade, float inset)
{
    // returns -1.0 when the position falls outside the cascade's usable area (inset by the shadow blur's reach)
    mat4 shadowMatrix = shadowMatrices[SHADOW_TEXTURES_MAX + (shadowIndex - SHADOW_TEXTURES_MAX) * SHADOW_CASCADE_LEVELS + cascade];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (max(abs(shadowTexCoordsProj.x), abs(shadowTexCoordsProj.y)) >= 1.0 - inset || shadowTexCoordsProj.z < 0.0 || shadowTexCoordsProj.z >= 1.0) return -1.0;
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    float shadowZExp = exp(-lighting2.lightShadowExponents[cascade] * shadowTexCoordsProj.z);
    float shadowDepthExp = texture(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), vec3(shadowTexCoords, float(cascade))).y;
    float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
    return pow(shadowScalar, lighting2.lightShadowDensity);
}

float sampleShadowVista(vec4 position, int shadowIndex)
{
    // returns -1.0 when the light has no vista shadow, as a zero matrix tells, or when the position falls outside its
    // usable area (inset by the shadow blur's reach)
    mat4 shadowMatrix = shadowMatrices[SHADOW_MATRICES_MAX - SHADOW_CASCADES_MAX + shadowIndex - SHADOW_TEXTURES_MAX];
    if (shadowMatrix[3][3] == 0.0) return -1.0;
    vec2 shadowTextureSize = textureSize(sampler2D(shadowVistas[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), 0);
    float inset = 2.0 * SHADOW_CASCADE_SEAM_TEXELS / shadowTextureSize.x;
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (max(abs(shadowTexCoordsProj.x), abs(shadowTexCoordsProj.y)) >= 1.0 - inset || shadowTexCoordsProj.z < 0.0 || shadowTexCoordsProj.z >= 1.0) return -1.0;
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    float shadowZExp = exp(-lighting2.lightShadowExponents.w * shadowTexCoordsProj.z);
    float shadowDepthExp = texture(sampler2D(shadowVistas[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), shadowTexCoords).y;
    float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
    return pow(shadowScalar, lighting2.lightShadowDensity);
}

float computeShadowCascadeSplit(float shadowCutoff, int cascade)
{
    // practical split scheme - a blend of logarithmic and uniform splits
    // NOTE: must match Math.ShadowCascadeSplit.
    float t = float(cascade + 1) / float(SHADOW_CASCADE_LEVELS);
    float splitLog = lighting2.shadowNear * pow(shadowCutoff / lighting2.shadowNear, t);
    float splitUniform = lighting2.shadowNear + (shadowCutoff - lighting2.shadowNear) * t;
    return mix(splitUniform, splitLog, lighting2.shadowCascadeSplitLambda);
}

float computeShadowScalarCascaded(vec4 position, float shadowCutoff, int shadowIndex)
{
    // cascades are selected by view depth against the same splits the cascades are built from, so transitions sit at
    // constant screen depth regardless of how the eye moves
    vec2 shadowTextureSize = textureSize(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), 0).xy;
    float inset = 2.0 * SHADOW_CASCADE_SEAM_TEXELS / shadowTextureSize.x;
    float depthView = -(eye.view * position).z;
    for (int i = 0; i < SHADOW_CASCADE_LEVELS; ++i)
    {
        float splitFar = computeShadowCascadeSplit(shadowCutoff, i);
        if (depthView < splitFar)
        {
            float shadowScalar = sampleShadowCascade(position, shadowIndex, i, inset);
            if (shadowScalar >= 0.0) // otherwise outside this cascade's map (shouldn't happen as cascades bound their splits), so try the next
            {
                float splitNear = i == 0 ? 0.0 : computeShadowCascadeSplit(shadowCutoff, i - 1);
                float blend = (splitFar - depthView) / ((splitFar - splitNear) * SHADOW_CASCADE_BLEND); // 0 at the split, 1 at the band's start
                if (blend < 1.0)
                {
                    // cross-fade into the next cascade over the end of this one's depth range, or into the vista shadow past
                    // the last, fading out where there's none
                    bool last = i == SHADOW_CASCADE_LEVELS - 1;
                    float shadowScalarNext = last ? sampleShadowVista(position, shadowIndex) : sampleShadowCascade(position, shadowIndex, i + 1, inset);
                    if (shadowScalarNext < 0.0) shadowScalarNext = last ? 1.0 : shadowScalar;
                    shadowScalar = mix(shadowScalarNext, shadowScalar, smoothstep(0.0, 1.0, blend));
                }
                return shadowScalar;
            }
        }
    }

    // beyond the cascades, the vista shadow where there is one
    float shadowScalarVista = sampleShadowVista(position, shadowIndex);
    return shadowScalarVista >= 0.0 ? shadowScalarVista : 1.0;
}

float geometryTravelPoint(vec4 position, Light3dStruct light, int shadowIndex)
{
    // compute travel average in world space
    vec3 positionShadow = position.xyz - light.origin;
    float shadowZ = length(positionShadow);
    float travel = 0.0;
    for (int i = -1; i <= 1; i += 2)
    {
        for (int j = -1; j <= 1; j += 2)
        {
            for (int k = -1; k <= 1; k += 2)
            {
                vec3 offset = vec3(i, j, k) * lighting2.lightShadowSampleScalar;
                float shadowDepth = texture(samplerCube(shadowMaps[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), positionShadow + offset).x;
                float delta = shadowZ - shadowDepth;
                travel += clamp(delta, 0.0, SSS_TRAVEL_MAX);
            }
        }
    }
    return travel / 8.0;
}

float geometryTravelSpot(vec4 position, Light3dStruct light, int shadowIndex)
{
    // attempt to compute travel average in view space
    mat4 shadowMatrix = shadowMatrices[shadowIndex];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (shadowTexCoordsProj.x >= -1.0 && shadowTexCoordsProj.x < 1.0 &&
        shadowTexCoordsProj.y >= -1.0 && shadowTexCoordsProj.y < 1.0 &&
        shadowTexCoordsProj.z >= 0.0 && shadowTexCoordsProj.z < 1.0)
    {
        // compute z position in view space
        float shadowFar = light.cutoff;
        float shadowZ = worldToDepthView(lighting2.shadowNear, shadowFar, shadowMatrix, position);

        // compute light distance travel through surface (not accounting for incidental surface concavity)
        float travel = 0.0;
        vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5; // adj-ndc space
        vec2 shadowTextureSize = textureSize(sampler2DArray(shadowTextures, filteredSampler), 0).xy;
        vec2 shadowTexelSize = 1.0 / shadowTextureSize;
        for (int i = -SSS_TRAVEL_TAPS; i <= SSS_TRAVEL_TAPS; ++i)
        {
            for (int j = -SSS_TRAVEL_TAPS; j <= SSS_TRAVEL_TAPS; ++j)
            {
                float shadowDepthScreen = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords + vec2(i, j) * shadowTexelSize * SSS_TRAVEL_SPOT_SPREAD, float(shadowIndex))).x;
                float shadowDepth = depthScreenToDepthView(lighting2.shadowNear, shadowFar, shadowDepthScreen);
                float delta = shadowZ - shadowDepth;
                travel += clamp(delta, 0.0, SSS_TRAVEL_MAX);
            }
        }
        return travel / float((2 * SSS_TRAVEL_TAPS + 1) * (2 * SSS_TRAVEL_TAPS + 1));
    }

    // tracing out of range, return default
    return 1.0;
}

float geometryTravelDirectional(vec4 position, Light3dStruct light, int shadowIndex)
{
    // attempt to compute travel average in view space
    mat4 shadowMatrix = shadowMatrices[shadowIndex];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (shadowTexCoordsProj.x >= -1.0 && shadowTexCoordsProj.x < 1.0 &&
        shadowTexCoordsProj.y >= -1.0 && shadowTexCoordsProj.y < 1.0 &&
        shadowTexCoordsProj.z >= 0.0 && shadowTexCoordsProj.z < 1.0)
    {
        // compute light distance travel through surface (not accounting for incidental surface concavity), averaged
        // over a world radius so that it fades across an occluder's silhouette instead of stepping at a single texel
        vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
        float shadowZScreen = shadowTexCoordsProj.z; // linear, screen space
        float shadowFar = light.cutoff;
        vec2 worldToTexCoords = 0.5 * vec2(length(vec3(shadowMatrix[0][0], shadowMatrix[1][0], shadowMatrix[2][0])), length(vec3(shadowMatrix[0][1], shadowMatrix[1][1], shadowMatrix[2][1]))); // orthographic scale
        vec2 tapSpacing = worldToTexCoords * (SSS_TRAVEL_RADIUS / float(SSS_TRAVEL_TAPS));
        float travel = 0.0;
        for (int i = -SSS_TRAVEL_TAPS; i <= SSS_TRAVEL_TAPS; ++i)
        {
            for (int j = -SSS_TRAVEL_TAPS; j <= SSS_TRAVEL_TAPS; ++j)
            {
                float shadowDepthScreen = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords + vec2(i, j) * tapSpacing, float(shadowIndex))).x; // linear, screen space
                float delta = (shadowZScreen - shadowDepthScreen) * shadowFar;
                travel += clamp(delta, 0.0, SSS_TRAVEL_MAX);
            }
        }
        travel /= float((2 * SSS_TRAVEL_TAPS + 1) * (2 * SSS_TRAVEL_TAPS + 1));

        // fade toward the unoccluded travel of zero near the shadow's edges just as the shadow itself fades to fully lit,
        // so scattering doesn't step at the shadow region's boundary either
        float fadeX = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.x));
        float fadeY = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.y));
        float fadeZ = 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, abs(shadowTexCoordsProj.z * 2.0 - 1.0));
        return travel * min(fadeX, min(fadeY, fadeZ));
    }

    // tracing out of range where nothing is shadowed, so nothing occludes
    return 0.0;
}

float sampleTravelCascade(vec4 position, int shadowIndex, int cascade, float inset)
{
    // returns -1.0 when the position falls outside the cascade's usable area (inset by the shadow blur's reach)
    mat4 shadowMatrix = shadowMatrices[SHADOW_TEXTURES_MAX + (shadowIndex - SHADOW_TEXTURES_MAX) * SHADOW_CASCADE_LEVELS + cascade];
    vec4 positionShadowClip = shadowMatrix * position;
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (max(abs(shadowTexCoordsProj.x), abs(shadowTexCoordsProj.y)) >= 1.0 - inset || shadowTexCoordsProj.z < 0.0 || shadowTexCoordsProj.z >= 1.0) return -1.0;

    // compute light distance travel through surface (not accounting for incidental surface concavity), averaged over a
    // world radius so that it fades across an occluder's silhouette instead of stepping at a single texel
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    float shadowZScreen = shadowTexCoordsProj.z; // linear, screen space
    float shadowDepthSpan = 1.0 / length(vec3(shadowMatrix[0][2], shadowMatrix[1][2], shadowMatrix[2][2])); // orthographic depth span
    vec2 worldToTexCoords = 0.5 * vec2(length(vec3(shadowMatrix[0][0], shadowMatrix[1][0], shadowMatrix[2][0])), length(vec3(shadowMatrix[0][1], shadowMatrix[1][1], shadowMatrix[2][1]))); // orthographic scale
    vec2 tapSpacing = worldToTexCoords * (SSS_TRAVEL_RADIUS / float(SSS_TRAVEL_TAPS));
    float travel = 0.0;
    for (int j = -SSS_TRAVEL_TAPS; j <= SSS_TRAVEL_TAPS; ++j)
    {
        for (int k = -SSS_TRAVEL_TAPS; k <= SSS_TRAVEL_TAPS; ++k)
        {
            float shadowDepthScreen = texture(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), vec3(shadowTexCoords + vec2(j, k) * tapSpacing, float(cascade))).x; // linear, screen space
            float delta = (shadowZScreen - shadowDepthScreen) * shadowDepthSpan;
            travel += clamp(delta, 0.0, SSS_TRAVEL_MAX);
        }
    }
    return travel / float((2 * SSS_TRAVEL_TAPS + 1) * (2 * SSS_TRAVEL_TAPS + 1));
}

float geometryTravelCascaded(vec4 position, Light3dStruct light, int shadowIndex)
{
    // cascades are selected by view depth against the same splits the shadows use, and cross-faded over the same bands,
    // so travel doesn't step where one cascade's map hands off to the next
    vec2 shadowTextureSize = textureSize(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), 0).xy;
    float inset = 2.0 * SHADOW_CASCADE_SEAM_TEXELS / shadowTextureSize.x;
    float depthView = -(eye.view * position).z;
    for (int i = 0; i < SHADOW_CASCADE_LEVELS; ++i)
    {
        float splitFar = computeShadowCascadeSplit(light.cutoff, i);
        if (depthView < splitFar)
        {
            float travel = sampleTravelCascade(position, shadowIndex, i, inset);
            if (travel >= 0.0) // otherwise outside this cascade's map, so try the next
            {
                float splitNear = i == 0 ? 0.0 : computeShadowCascadeSplit(light.cutoff, i - 1);
                float blend = (splitFar - depthView) / ((splitFar - splitNear) * SHADOW_CASCADE_BLEND); // 0 at the split, 1 at the band's start
                if (blend < 1.0)
                {
                    // cross-fade into the next cascade over the end of this one's depth range, or toward unoccluded past the last
                    float travelNext = i < SHADOW_CASCADE_LEVELS - 1 ? sampleTravelCascade(position, shadowIndex, i + 1, inset) : 0.0;
                    if (travelNext < 0.0) travelNext = travel;
                    travel = mix(travelNext, travel, smoothstep(0.0, 1.0, blend));
                }
                return travel;
            }
        }
    }

    // tracing out of range where nothing is shadowed, so nothing occludes
    return 0.0;
}

float computeShadowCoverage(vec4 position, Light3dStruct light)
{
    // find how fully a light's shadow covers a position, fading out toward where the shadow ends, so that what relies
    // on the shadow to know what's occluded can fade out with it rather than treating everything beyond as unoccluded
    switch (light.lightType)
    {
    case 2: // directional light, fading out toward its shadow map's edges as its shadow does
    {
        vec4 positionShadowClip = shadowMatrices[light.shadowIndex] * position;
        vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
        float edgeX = abs(shadowTexCoordsProj.x);
        float edgeY = abs(shadowTexCoordsProj.y);
        float edgeZ = abs(shadowTexCoordsProj.z * 2.0 - 1.0);
        float edge = max(edgeX, max(edgeY, edgeZ));
        return 1.0 - smoothstep(SHADOW_DIRECTIONAL_CUTOFF, 1.0 - SHADOW_DIRECTIONAL_SEAM_INSET, edge);
    }
    case 3: // cascaded light, fading out over the far end of its shadow distance
    {
        float depthView = -(eye.view * position).z;
        return 1.0 - smoothstep(light.cutoff * (1.0 - SSS_SHADOW_FADE), light.cutoff, depthView);
    }
    default: return 1.0; // point and spot lights, whose shadows reach as far as they light
    }
}

vec3 computeSubsurfaceScatter(vec4 position, vec3 albedo, vec4 subdermalPlus, vec4 scatterPlus, float nDotL, vec2 texCoords, Light3dStruct light)
{
    // compute geometry travel distance through material, defaulting to 1.0 when no shadow present for this light index
    int shadowIndex = light.shadowIndex;
    float travel = 1.0;
    if (shadowIndex >= 0)
    {
        switch (light.lightType)
        {
        case 0: // point light
            travel = geometryTravelPoint(position, light, shadowIndex);
            break;
        case 1: // spot light
            travel = geometryTravelSpot(position, light, shadowIndex);
            break;
        case 2: // directional light
            travel = geometryTravelDirectional(position, light, shadowIndex);
            break;
        default: // cascaded light
            travel = geometryTravelCascaded(position, light, shadowIndex);
            break;
        }
    }

    // compute scattered color
    vec3 subdermal = subdermalPlus.rgb;
    float fineness = subdermalPlus.a;
    float finenessSquared = fineness * fineness;
    vec3 scatter = scatterPlus.rgb;
    float scatterType = scatterPlus.a;
    if (scatterType > 0.09 && scatterType < 0.11) // skin formula
    {
        const float density = 15.0;
        vec3 radii = finenessSquared * scatter.rgb * clamp(exp(-travel * density), 0.0, 1.0);
        float nDotLPos = clamp(nDotL, 0.0, 1.0);
        float nDotLNeg = clamp(-nDotL, 0.0, 1.0);
        vec3 scalar =
            0.2 *
            pow(vec3(1.0 - nDotLPos), 0.1 / (radii + 0.001)) *
            pow(vec3(1.0 - nDotLNeg), 0.1 / (radii + 0.001));
        return subdermal * radii * scalar;
    }
    if (scatterType > 0.19 && scatterType < 0.21) // foliage formula
    {
        // fading out where the shadow does, past which foliage can't be known to be lit through rather than occluded
        const float density = 5.0;
        vec3 radii = finenessSquared * scatter.rgb * clamp(exp(-travel * density), 0.0, 1.0);
        vec3 scalar =
            0.2 *
            exp(-3.0 * abs(nDotL) / (radii + 0.001));
        float coverage = shadowIndex >= 0 ? computeShadowCoverage(position, light) : 1.0;
        return subdermal * radii * scalar * coverage;
    }
    if (scatterType > 0.29 && scatterType < 0.31) // wax formula
    {
        // tunable parameters
        const float density = 8.0; // absorption coefficient
        const vec3 waxTint = vec3(1.0, 0.94, 0.85); // warm tint
        const float g = 0.2; // Henyey-Greenstein anisotropy (0 = isotropic, >0 = forward bias)

        // attenuation by travel distance (Beer-Lambert law)
        vec3 attenuation = exp(-travel * density * finenessSquared * scatter.rgb);

        // Henyey-Greenstein phase function for angular dependence
        float cosTheta = clamp(nDotL, -1.0, 1.0);
        float denom = 1.0 + g * g - 2.0 * g * cosTheta;
        float phase = (1.0 - g * g) / (4.0 * PI * pow(denom, 1.5));

        // fin
        return subdermal * attenuation * phase * waxTint;
    }
    return vec3(0.0); // nop formula
}

void main()
{
    // initialize light accumulation
    vec3 lightAccum = vec3(0.0);

    // ensure fragment was written
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    if (depth != 0.0)
    {
        // recover position from depth
        vec4 position = depthToPosition(depth, texCoords);

        // retrieve remaining data from geometry buffers
        vec3 albedo = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords).rgb;
        vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), texCoords);
        vec3 normal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoords).xyz);
        vec4 subdermalPlus = vec4(0.0);
        vec4 scatterPlus = vec4(0.0);
        if (lighting2.sssEnabled == 1)
        {
            subdermalPlus = texture(sampler2D(subdermalPlusTexture, unfilteredSampler), texCoords);
            scatterPlus = texture(sampler2D(scatterPlusTexture, unfilteredSampler), texCoords);
        }

        // compute materials
        float roughness = material.r;
        float metallic = material.g;

        // compute clear coat values
        vec4 clearCoatPlus = texture(sampler2D(clearCoatPlusTexture, unfilteredSampler), texCoords);
        float clearCoat = clearCoatPlus.r;
        float clearCoatRoughness = clearCoatPlus.g;
        vec3 clearCoatNormal = decodeOctahedral(clearCoatPlus.ba);

        // accumulate light
        vec3 v = normalize(eye.center - position.xyz);
        float nDotV = saturate(dot(normal, v));
        vec3 f0 = mix(vec3(0.04), albedo, metallic); // if dia-electric (plastic) use f0 of 0.04f and if metal, use the albedo color as f0.
        for (int i = 0; i < lighting2.lightsCount; ++i)
        {
            // attempt to compute per-light attributes and compensate roughness where applicable
            Light3dStruct light = lights[i];
            bool lightPoint = light.lightType == 0;
            bool lightSpot = light.lightType == 1;
            float hDotV, intensity, roughnessCompensation;
            vec3 l, h, radiance;
            if (lightPoint || lightSpot)
            {
                // skip light when beyond its cutoff (where cutoff scalar would be zero) before doing any expensive math
                vec3 d = light.origin - position.xyz;
                float distanceSquared = dot(d, d);
                if (distanceSquared >= light.cutoff * light.cutoff) continue;

                // compute light direction
                float distance = sqrt(distanceSquared);
                l = d / distance;

                // attempt to compute half-cone scalar
                float halfConeScalar = 1.0;
                if (lightSpot || light.coneOuter < TWO_PI)
                {
                    // skip light when outside its outer cone (where cone scalar would be zero), comparing cosines to
                    // avoid acos, then compute cone scalar only for lights with cones since it's otherwise always one
                    float halfConeOuter = light.coneOuter * 0.5;
                    float cosAngle = dot(l, -light.direction);
                    if (cosAngle <= cos(halfConeOuter)) continue;

                    // populate half-cone scalar
                    float angle = acos(cosAngle);
                    float halfConeInner = light.coneInner * 0.5;
                    float halfConeDelta = halfConeOuter - halfConeInner;
                    float halfConeBetween = angle - halfConeInner;
                    halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
                }

                // compute remaining attributes
                h = normalize(v + l);
                hDotV = saturate(dot(h,  v));
                float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting2.lightCutoffMargin), light.cutoff, distance);
                float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
                intensity = attenuation * halfConeScalar * cutoffScalar;
                roughnessCompensation = exp(light.radius / 8.0) - 1.0;
                radiance = light.color * light.brightness * intensity;
            }
            else
            {
                // compute attributes
                l = -light.direction;
                h = normalize(v + l);
                hDotV = saturate(dot(h, v));
                intensity = 1.0;
                roughnessCompensation = 0.0;
                radiance = light.color * light.brightness * computeCloudShadowScalar(position.xyz, l);
            }

            // accumulate light
            if (intensity > 0.0)
            {
                // shadow scalar
                int shadowIndex = light.shadowIndex;
                float shadowScalar = 1.0;
                if (shadowIndex >= 0)
                {
                    switch (light.lightType)
                    {
                        case 0: { shadowScalar = computeShadowScalarPoint(position, light.origin, shadowIndex); break; } // point
                        case 1: { shadowScalar = computeShadowScalarSpot(position, light.coneOuter, shadowIndex); break; } // spot
                        case 2: { shadowScalar = computeShadowScalarDirectional(position, shadowIndex); break; } // directional
                        default: { shadowScalar = computeShadowScalarCascaded(position, light.cutoff, shadowIndex); break; } // cascaded
                    }
                }

                // cook-torrance brdf
                float ndf = distributionGGX(normal, h, saturate(roughness + roughnessCompensation));
                float g = geometrySchlick(normal, v, l, roughness);
                vec3 f = fresnelSchlick(hDotV, f0);

                // compute specularity
                vec3 numerator = ndf * g * f;
                float nDotL = saturate(dot(normal, l));
                float denominator = 4.0 * nDotV * nDotL + 0.0001; // add epsilon to prevent division by zero
                vec3 specular = clamp(numerator / denominator, 0.0, 10000.0) * light.specularity;

                // mix in specularity of clear coat when desired
                if (clearCoat > 0.0)
                {
                    // nDotV and f0 derived from clear coat specific values
                    float nDotV = saturate(dot(clearCoatNormal, v));
                    vec3 f0 = vec3(pow((CLEAR_COAT_REFRACTIVE_INDEX - 1.0) / (CLEAR_COAT_REFRACTIVE_INDEX + 1.0), 2.0));

                    // cook-torrance brdf
                    float ndf = distributionGGX(clearCoatNormal, h, saturate(clearCoatRoughness + roughnessCompensation));
                    float g = geometrySchlick(clearCoatNormal, v, l, clearCoatRoughness);
                    vec3 f = fresnelSchlick(hDotV, f0);

                    // compute specularity
                    vec3 numerator = ndf * g * f;
                    float nDotL = saturate(dot(clearCoatNormal, l));
                    float denominator = 4.0 * nDotV * nDotL + 0.0001; // add epsilon to prevent division by zero
                    vec3 clearCoatSpecular = clamp(numerator / denominator, 0.0, 10000.0) * light.specularity;

                    // mix specular
                    specular = mix(specular, clearCoatSpecular, clearCoat);
                }

                // compute diffusion
                vec3 kS = f;
                vec3 kD = vec3(1.0) - kS;
                kD *= 1.0 - metallic;

                // compute burley diffusion approximation (unlike lambert, this is NOT energy-preserving!)
                float lDotH = saturate(dot(l, h));
                float f90 = 0.5 + 2.0 * roughness * lDotH * lDotH; // retroreflection term
                float lightScatter = pow(1.0 - nDotL, 5.0) * (f90 - 1.0) + 1.0;
                float viewScatter = pow(1.0 - nDotV, 5.0) * (f90 - 1.0) + 1.0;
                float burley = lightScatter * viewScatter;

                // accumulate light
                lightAccum += (kD * albedo / PI * burley + specular) * radiance * nDotL * shadowScalar;

                // accumulate light from subsurface scattering
                float scatterType = scatterPlus.a;
                if (lighting2.sssEnabled == 1 && scatterType != 0.0)
                {
                    vec3 scatter = computeSubsurfaceScatter(position, albedo, subdermalPlus, scatterPlus, nDotL, texCoords, light);
                    lightAccum += kD * scatter * radiance;
                }
            }
        }
    }

    // write light accumulation
    frag = lightAccum;
}

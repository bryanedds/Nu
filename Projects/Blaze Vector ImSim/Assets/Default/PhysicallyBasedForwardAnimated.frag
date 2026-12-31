#version 450 core

const float PI = 3.141592654;
const float TWO_PI = PI * 2.0;
const float REFLECTION_LOD_MAX = 6.0;
const float GAMMA = 2.2;
const float ATTENUATION_CONSTANT = 1.0f;
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const float ENVIRONMENT_FILTER_REFRACTED_SATURATION = 2.0;
const float SSRR_STEP_COUNT_MAX = 256;
const bool SSRR_HIDDEN_FALLBACK = false; // whether refraction shows geometry that hides what a ray reaches
const int LIGHT_MAPS_MAX = 2;
const int LIGHTS_MAX = 9;
const int SHADOW_TEXTURES_MAX = 24;
const float SHADOW_DIRECTIONAL_SEAM_INSET = 0.05; // TODO: see if this should be proportionate to shadow texel size.
const float SHADOW_DIRECTIONAL_CUTOFF = 0.75;
const int SHADOW_CASCADES_MAX = 1;
const int SHADOW_CASCADE_LEVELS = 3;
const int SHADOW_MATRICES_MAX = SHADOW_TEXTURES_MAX + SHADOW_CASCADES_MAX * SHADOW_CASCADE_LEVELS + SHADOW_CASCADES_MAX; // the vista matrix of each cascaded shadow follows the cascade matrices
const float SHADOW_CASCADE_SEAM_TEXELS = 6.0; // cascade edge inset in shadow texels, covering the shadow blur's reach
const float SHADOW_CASCADE_BLEND = 0.15; // fraction of a cascade's depth range over which it cross-fades into the next
const float SHADOW_FOV_MAX = 2.1;
const float SAA_VARIANCE = 0.1; // TODO: consider exposing as lighting config property.
const float SAA_THRESHOLD = 0.1; // TODO: consider exposing as lighting config property.
const float SSVF_DIRECTIONAL_SCALAR = 0.01;

const vec4 SSVF_DITHERING[4] =
    vec4[4](
        vec4(0.0, 0.5, 0.125, 0.625),
        vec4(0.75, 0.22, 0.875, 0.375),
        vec4(0.1875, 0.6875, 0.0625, 0.5625),
        vec4(0.9375, 0.4375, 0.8125, 0.3125));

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
    float shadowCascadeSplitLambda;
    vec4 lightShadowExponents; // the exponents of each shadow cascade and then the vista
};

struct LightMapStruct
{
    vec3 origin;
    vec3 min;
    vec3 size;
    vec3 ambientColor;
    float ambientBrightness;
};

struct Lighting3d3Struct
{
    int lightMapsCount;
    float lightMapSingletonBlendMargin;
    int lightsCount;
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
layout(set = 0, binding = 1) uniform Lighting3dUniform { Lighting3dStruct lighting; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D colorTexture;
layout(set = 0, binding = 4) uniform texture2D brdfTexture;
layout(set = 0, binding = 5) uniform texture2D irradianceMap;
layout(set = 0, binding = 6) uniform textureCube environmentFilterMap;

layout(set = 1, binding = 0) uniform texture2D albedoTexture;
layout(set = 1, binding = 1) uniform texture2D roughnessTexture;
layout(set = 1, binding = 2) uniform texture2D metallicTexture;
layout(set = 1, binding = 3) uniform texture2D ambientOcclusionTexture;
layout(set = 1, binding = 4) uniform texture2D emissionTexture;
layout(set = 1, binding = 5) uniform texture2D normalTexture;
layout(set = 1, binding = 12) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 13) uniform texture2D userDefinedImage1Texture;
layout(set = 1, binding = 14) uniform texture2D userDefinedImage2Texture;

layout(set = 2, binding = 3) uniform LightMapsUniform { LightMapStruct lightMaps[LIGHT_MAPS_MAX]; };
layout(set = 2, binding = 4) uniform Lighting3d3Uniform { Lighting3d3Struct lighting3; };
layout(set = 2, binding = 5) uniform Light3dsUniform { Light3dStruct lights[LIGHTS_MAX]; };
layout(set = 2, binding = 6) uniform ShadowMatricesUniform { mat4 shadowMatrices[SHADOW_MATRICES_MAX]; };
layout(set = 2, binding = 7) uniform texture2D irradianceMaps[LIGHT_MAPS_MAX];
layout(set = 2, binding = 8) uniform textureCube environmentFilterMaps[LIGHT_MAPS_MAX];
layout(set = 2, binding = 9) uniform texture2DArray shadowTextures;
layout(set = 2, binding = 10) uniform textureCubeArray shadowMaps;
layout(set = 2, binding = 11) uniform texture2DArray shadowCascades[SHADOW_CASCADES_MAX];
layout(set = 2, binding = 12) uniform texture2D shadowVistas[SHADOW_CASCADES_MAX];

layout(set = 3, binding = 0) uniform sampler unfilteredSampler;
layout(set = 3, binding = 1) uniform sampler filteredSampler;
layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;
layout(set = 3, binding = 3) uniform sampler materialRepeatMirrorSampler;
layout(set = 3, binding = 4) uniform sampler materialClampToEdge;
layout(set = 3, binding = 5) uniform sampler materialClampToBorder;

layout(location = 0) in vec4 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec3 normal;
layout(location = 3) in vec4 tangentPlus;
layout(location = 4) flat in vec4 albedo;
layout(location = 5) flat in vec4 material;
layout(location = 6) flat in vec4 material2;
layout(location = 7) flat in vec4 subsurfacePlus;
layout(location = 8) flat in vec4 userDefinedSettings[2];

layout(location = 0) out float depthOut;
layout(location = 1) out vec4 compositionOut;

float saturate(float v)
{
    return clamp(v, 0.0f, 1.0);
}

float linstep(float low, float high, float v)
{
    return clamp((v - low) / (high - low), 0.0, 1.0);
}

vec3 saturate(vec3 color, float boost)
{
    float luminance = dot(color, vec3(0.2126, 0.7152, 0.0722)); // compute relative luminance (Rec. 709)
    return mix(vec3(luminance), color, boost); // interpolate between grayscale and original color
}

vec3 decodeNormal(vec2 normalEncoded)
{
    vec2 xy = normalEncoded * 2.0 - 1.0;
    float z = sqrt(max(0.0, 1.0 - dot(xy, xy)));
    return normalize(vec3(xy, z));
}

bool inBounds(vec3 point, vec3 min, vec3 size)
{
    return
        all(greaterThanEqual(point, min)) &&
        all(lessThanEqual(point, min + size));
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

float distanceToOutside(vec3 point, vec3 boxMin, vec3 boxSize)
{
    vec3 boxMax = boxMin + boxSize;
    float dx = min(point.x - boxMin.x, boxMax.x - point.x);
    float dy = min(point.y - boxMin.y, boxMax.y - point.y);
    float dz = min(point.z - boxMin.z, boxMax.z - point.z);
    return min(dx, min(dy, dz));
}

float distributionGGXAnisotropic(vec3 normal, vec3 tangent, vec3 binormal, vec3 h, float roughness, float anisotropy)
{
    float a = roughness * roughness;
    float at = max(0.001, a * (1.0 + anisotropy));
    float ab = max(0.001, a * (1.0 - anisotropy));
    float tDotH = dot(tangent, h);
    float bDotH = dot(binormal, h);
    float nDotH = saturate(dot(normal, h));
    float denom = (tDotH * tDotH) / (at * at) + (bDotH * bDotH) / (ab * ab) + nDotH * nDotH;
    return 1.0 / (PI * at * ab * denom * denom);
}

float geometrySchlickGGX(float nDotV, float roughness)
{
    float r = roughness + 1.0;
    float k = r * r / 8.0;
    float nom = nDotV;
    float denom = nDotV * (1.0 - k) + k;
    return nom / denom;
}

float geometrySchlick(vec3 normal, vec3 v, vec3 l, float roughness)
{
    float nDotV = saturate(dot(normal, v));
    float nDotL = saturate(dot(normal, l));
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

// The ratio at which light map A blends to light map B at a position within both, reaching either at the sides of the other.
float computeDepthRatio(vec3 minA, vec3 sizeA, vec3 minB, vec3 sizeB, vec3 position)
{
    vec3 depthsA = clamp(min(position - minA, minA + sizeA - position), 0.0, 1.0);
    vec3 depthsB = clamp(min(position - minB, minB + sizeB - position), 0.0, 1.0);
    float depthA = depthsA.x * depthsA.y * depthsA.z;
    float depthB = depthsB.x * depthsB.y * depthsB.z;
    return depthA + depthB > 0.0 ? smoothstep(0.0, 1.0, depthB / (depthA + depthB)) : 0.5;
}

// The irradiance (divided by pi) in a direction from an irradiance map, the spherical harmonic coefficients (bands 0
// through 2) of a light map's irradiance, one per texel.
vec3 computeIrradiance(texture2D irradianceMap, vec3 direction)
{
    vec3 d = normalize(direction);
    vec3 irradiance =
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(0, 0), 0).rgb * 0.282095 +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(1, 0), 0).rgb * 0.488603 * d.y +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(2, 0), 0).rgb * 0.488603 * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(3, 0), 0).rgb * 0.488603 * d.x +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(4, 0), 0).rgb * 1.092548 * d.x * d.y +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(5, 0), 0).rgb * 1.092548 * d.y * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(6, 0), 0).rgb * 0.315392 * (3.0 * d.z * d.z - 1.0) +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(7, 0), 0).rgb * 1.092548 * d.x * d.z +
        texelFetch(sampler2D(irradianceMap, unfilteredSampler), ivec2(8, 0), 0).rgb * 0.546274 * (d.x * d.x - d.y * d.y);
    return max(irradiance, vec3(0.0));
}

vec3 parallaxCorrection(LightMapStruct lightMap, vec3 positionWorld, vec3 normalWorld)
{
    vec3 directionWorld = positionWorld - eye.center;
    vec3 reflectionWorld = reflect(directionWorld, normalWorld);
    vec3 firstPlaneIntersect = (lightMap.min + lightMap.size - positionWorld) / reflectionWorld;
    vec3 secondPlaneIntersect = (lightMap.min - positionWorld) / reflectionWorld;
    vec3 furthestPlane = max(firstPlaneIntersect, secondPlaneIntersect);
    float distance = min(min(furthestPlane.x, furthestPlane.y), furthestPlane.z);
    vec3 intersectPositionWorld = positionWorld + reflectionWorld * distance;
    return intersectPositionWorld - lightMap.origin;
}

// compute the roughness at which to sample a light map toward a parallax-corrected reflection, sharpening it as the
// surface nears what it reflects since the light map is filtered as though seen from its origin
float roughnessCorrection(LightMapStruct lightMap, vec3 positionWorld, vec3 reflectionCorrected, float roughness)
{
    float distanceFromPosition = length(reflectionCorrected + lightMap.origin - positionWorld);
    float distanceFromOrigin = length(reflectionCorrected);
    float roughnessCorrected = min(roughness * distanceFromPosition / max(distanceFromOrigin, 0.001), roughness);
    return mix(roughnessCorrected, roughness, roughness); // NOTE: fades out as roughness rises, as in Frostbite's.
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

float computeShadowScalarPoint(vec4 position, vec3 lightOrigin, int shadowIndex)
{
    vec3 dither = interleavedGradientNoise3(gl_FragCoord.xy);
    vec3 positionShadow = position.xyz - lightOrigin;
    float shadowZ = length(positionShadow);
    float shadowHits = 0.0;
    for (int i = 0; i < lighting.lightShadowSamples; ++i)
    {
        for (int j = 0; j < lighting.lightShadowSamples; ++j)
        {
            for (int k = 0; k < lighting.lightShadowSamples; ++k)
            {
                vec3 offset = (vec3(i, j, k) + dither - vec3(lighting.lightShadowSamples * 0.5)) * (lighting.lightShadowSampleScalar / lighting.lightShadowSamples);
                shadowHits += shadowZ - lighting.lightShadowBias > texture(samplerCubeArray(shadowMaps, filteredSampler), vec4(positionShadow + offset, float(shadowIndex - SHADOW_TEXTURES_MAX))).x ? 1.0 : 0.0;
            }
        }
    }
    return 1.0 - shadowHits / (lighting.lightShadowSamples * lighting.lightShadowSamples * lighting.lightShadowSamples);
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
        float shadowZExp = exp(-lighting.lightShadowExponent * shadowZ);
        float shadowDepthExp = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).y;
        float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
        shadowScalar = pow(shadowScalar, lighting.lightShadowDensity);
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
        float shadowZExp = exp(-lighting.lightShadowExponent * shadowZ);
        float shadowDepthExp = texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).y;
        float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
        shadowScalar = pow(shadowScalar, lighting.lightShadowDensity);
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
    float shadowZExp = exp(-lighting.lightShadowExponents[cascade] * shadowTexCoordsProj.z);
    float shadowDepthExp = texture(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), vec3(shadowTexCoords, float(cascade))).y;
    float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
    return pow(shadowScalar, lighting.lightShadowDensity);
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
    float shadowZExp = exp(-lighting.lightShadowExponents.w * shadowTexCoordsProj.z);
    float shadowDepthExp = texture(sampler2D(shadowVistas[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), shadowTexCoords).y;
    float shadowScalar = clamp(shadowZExp * shadowDepthExp, 0.0, 1.0);
    return pow(shadowScalar, lighting.lightShadowDensity);
}

float computeShadowCascadeSplit(float shadowCutoff, int cascade)
{
    // practical split scheme - a blend of logarithmic and uniform splits
    // NOTE: must match Math.ShadowCascadeSplit.
    float t = float(cascade + 1) / float(SHADOW_CASCADE_LEVELS);
    float splitLog = lighting.shadowNear * pow(shadowCutoff / lighting.shadowNear, t);
    float splitUniform = lighting.shadowNear + (shadowCutoff - lighting.shadowNear) * t;
    return mix(splitUniform, splitLog, lighting.shadowCascadeSplitLambda);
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

float computeFogHeightDensityAt(float height)
{
    // compute the density of fog that thins exponentially above its base height, relative to its density at its base
    if (lighting.foggingHeightFalloff <= 0.0) return 1.0;
    return exp(-clamp((height - lighting.foggingBaseHeight) * lighting.foggingHeightFalloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX));
}

float computeFogHeightDensity(float heightBegin, float heightEnd)
{
    // average the density of fog that thins exponentially above its base height between two heights along a ray
    if (lighting.foggingHeightFalloff <= 0.0) return 1.0;
    float exponentBegin = clamp((heightBegin - lighting.foggingBaseHeight) * lighting.foggingHeightFalloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX);
    float exponentEnd = clamp((heightEnd - lighting.foggingBaseHeight) * lighting.foggingHeightFalloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX);
    float delta = exponentEnd - exponentBegin;
    return abs(delta) < 0.0001 ? exp(-exponentBegin) : (exp(-exponentBegin) - exp(-exponentEnd)) / delta;
}

vec3 computeFogAccumPoint(vec4 position, Light3dStruct light)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 stopPosition = position.xyz;
    vec3 rayVector = stopPosition - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // compute step info
    float stepLength = rayLength / lighting.ssvfSteps;
    vec3 step = rayDirection * stepLength;

    // compute light view term
    float theta = dot(-rayDirection, light.direction);

    // compute dithering
    float dithering = SSVF_DITHERING[int(gl_FragCoord.x) % 4][int(gl_FragCoord.y) % 4];

    // accumulate fog light
    vec3 result = vec3(0.0);
    vec3 currentPosition = startPosition + step * dithering;
    float validSteps = 0.0001; // epsilon to avoid dbz
    int shadowIndex = light.shadowIndex;
    if (shadowIndex < 0)
    {
        // march over ray, accumulating fog light value without shadows
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // compute falloff inside light volume
            vec3 v = normalize(eye.center - currentPosition);
            vec3 d = light.origin - currentPosition;
            vec3 l = normalize(d);
            vec3 h = normalize(v + l);
            float distanceSquared = dot(d, d);
            float distance = sqrt(distanceSquared);
            float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting.lightCutoffMargin), light.cutoff, distance);
            float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
            float angle = acos(dot(l, -light.direction));
            float halfConeInner = light.coneInner * 0.5;
            float halfConeOuter = light.coneOuter * 0.5;
            float halfConeDelta = halfConeOuter - halfConeInner;
            float halfConeBetween = angle - halfConeInner;
            float halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
            float falloff = attenuation * halfConeScalar * cutoffScalar;

            // mie scattering approximated with Henyey-Greenstein phase function
            float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
            float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
            result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * falloff;
            
            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }
    else
    {
        // march over ray, accumulating fog light value with shadows
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // compute depths
            vec3 positionShadow = currentPosition - light.origin;
            float shadowZ = length(positionShadow);
            float shadowDepth = texture(samplerCubeArray(shadowMaps, filteredSampler), vec4(positionShadow, float(shadowIndex - SHADOW_TEXTURES_MAX))).x;

            // compute falloff inside light volume
            vec3 v = normalize(eye.center - currentPosition);
            vec3 d = light.origin - currentPosition;
            vec3 l = normalize(d);
            vec3 h = normalize(v + l);
            float distanceSquared = dot(d, d);
            float distance = sqrt(distanceSquared);
            float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting.lightCutoffMargin), light.cutoff, distance);
            float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
            float angle = acos(dot(l, -light.direction));
            float halfConeInner = light.coneInner * 0.5;
            float halfConeOuter = light.coneOuter * 0.5;
            float halfConeDelta = halfConeOuter - halfConeInner;
            float halfConeBetween = angle - halfConeInner;
            float halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
            float falloff = attenuation * halfConeScalar * cutoffScalar;

            // step through ray, accumulating fog light moment
            if (shadowZ <= shadowDepth || shadowDepth == 0.0f)
            {
                // mie scattering approximated with Henyey-Greenstein phase function
                float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
                float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
                result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * falloff;
            }
            
            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }

    // fin
    return smoothstep(0.0, 1.0, result / validSteps) * light.color * light.brightness * lighting.ssvfIntensity;
}

vec3 computeFogAccumSpot(vec4 position, Light3dStruct light)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 rayVector = position.xyz - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // compute step info
    float stepLength = rayLength / lighting.ssvfSteps;
    vec3 step = rayDirection * stepLength;

    // compute light view term
    float theta = dot(-rayDirection, light.direction);

    // compute dithering
    float dithering = SSVF_DITHERING[int(gl_FragCoord.x) % 4][int(gl_FragCoord.y) % 4];

    // accumulate fog light
    vec3 result = vec3(0.0);
    vec3 currentPosition = startPosition + step * dithering;
    float validSteps = 0.0001; // epsilon to avoid dbz
    int shadowIndex = light.shadowIndex;
    if (shadowIndex < 0)
    {
        // march over ray, accumulating fog light value without shadows
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // compute falloff inside light volume
            vec3 v = normalize(eye.center - currentPosition);
            vec3 d = light.origin - currentPosition;
            vec3 l = normalize(d);
            vec3 h = normalize(v + l);
            float distanceSquared = dot(d, d);
            float distance = sqrt(distanceSquared);
            float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting.lightCutoffMargin), light.cutoff, distance);
            float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
            float angle = acos(dot(l, -light.direction));
            float halfConeInner = light.coneInner * 0.5;
            float halfConeOuter = light.coneOuter * 0.5;
            float halfConeDelta = halfConeOuter - halfConeInner;
            float halfConeBetween = angle - halfConeInner;
            float halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
            float falloff = attenuation * halfConeScalar * cutoffScalar;

            // mie scaterring approximated with Henyey-Greenstein phase function
            float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
            float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
            result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * falloff;

            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }
    else
    {
        // march over ray, accumulating fog light value with shadows
        mat4 shadowMatrix = shadowMatrices[shadowIndex];
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // compute depths
            vec4 positionShadowClip = shadowMatrix * vec4(currentPosition, 1.0);
            vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
            vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
            bool shadowTexCoordsInRange = shadowTexCoords.x >= 0.0 && shadowTexCoords.x < 1.0 && shadowTexCoords.y >= 0.0 && shadowTexCoords.y < 1.0;
            float shadowZ = shadowTexCoordsProj.z;
            float shadowDepth = shadowTexCoordsInRange ? texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).x : 1.0;

            // compute falloff inside light volume
            vec3 v = normalize(eye.center - currentPosition);
            vec3 d = light.origin - currentPosition;
            vec3 l = normalize(d);
            vec3 h = normalize(v + l);
            float distanceSquared = dot(d, d);
            float distance = sqrt(distanceSquared);
            float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting.lightCutoffMargin), light.cutoff, distance);
            float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
            float angle = acos(dot(l, -light.direction));
            float halfConeInner = light.coneInner * 0.5;
            float halfConeOuter = light.coneOuter * 0.5;
            float halfConeDelta = halfConeOuter - halfConeInner;
            float halfConeBetween = angle - halfConeInner;
            float halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
            float falloff = attenuation * halfConeScalar * cutoffScalar;

            // step through ray, accumulating fog light moment
            if (shadowZ <= shadowDepth || shadowDepth == 0.0f)
            {
                // mie scaterring approximated with Henyey-Greenstein phase function
                float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
                float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
                result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * falloff;
            }

            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }
    
    // fin
    return smoothstep(0.0, 1.0, result / validSteps) * light.color * light.brightness * lighting.ssvfIntensity;
}

vec3 computeFogAccumDirectional(vec4 position, Light3dStruct light)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 rayVector = position.xyz - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // compute step info
    float stepLength = rayLength / lighting.ssvfSteps;
    vec3 step = rayDirection * stepLength;

    // compute light view term
    float theta = dot(-rayDirection, light.direction);

    // compute dithering
    float dithering = SSVF_DITHERING[int(gl_FragCoord.x) % 4][int(gl_FragCoord.y) % 4];

    // accumulate fog light
    float result = 0.0;
    vec3 currentPosition = startPosition + step * dithering;
    int shadowIndex = light.shadowIndex;
    if (shadowIndex < 0)
    {
        // march over ray, accumulating fog light value without shadows
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // mie scaterring approximated with Henyey-Greenstein phase function
            float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
            float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
            result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * stepLength;

            // step
            currentPosition += step;
        }
    }
    else
    {
        // march over ray, accumulating fog light value with shadows
        mat4 shadowMatrix = shadowMatrices[shadowIndex];
        for (int i = 0; i < lighting.ssvfSteps; ++i)
        {
            // compute depths
            vec4 positionShadowClip = shadowMatrix * vec4(currentPosition, 1.0);
            vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
            vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
            bool shadowTexCoordsInRange = shadowTexCoords.x >= 0.0 && shadowTexCoords.x < 1.0 && shadowTexCoords.y >= 0.0 && shadowTexCoords.y < 1.0;
            float shadowZ = shadowTexCoordsProj.z;
            float shadowDepth = shadowTexCoordsInRange ? texture(sampler2DArray(shadowTextures, filteredSampler), vec3(shadowTexCoords, float(shadowIndex))).x : 1.0;

            // step through ray, accumulating fog light moment
            if (shadowZ <= shadowDepth || shadowZ >= 1.0f)
            {
                // mie scaterring approximated with Henyey-Greenstein phase function
                float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
                float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));
                result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * stepLength;
            }

            // step
            currentPosition += step;
        }
    }

    // scale intensity specially for directional lighting
    float intensity = lighting.ssvfIntensity * SSVF_DIRECTIONAL_SCALAR;

    // apply intensity
    result = result * intensity;

    // cap fog so it doesn't blow out everything
    result = min(intensity, result);

    // fin
    return result * light.color * light.brightness;
}

float sampleFogVisibilityCascade(vec3 position, int shadowIndex, int cascade)
{
    // returns -1.0 when the position falls outside the cascade's map, otherwise whether light reaches it
    mat4 shadowMatrix = shadowMatrices[SHADOW_TEXTURES_MAX + (shadowIndex - SHADOW_TEXTURES_MAX) * SHADOW_CASCADE_LEVELS + cascade];
    vec4 positionShadowClip = shadowMatrix * vec4(position, 1.0);
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (max(abs(shadowTexCoordsProj.x), abs(shadowTexCoordsProj.y)) >= 1.0 || shadowTexCoordsProj.z < 0.0) return -1.0;
    if (shadowTexCoordsProj.z >= 1.0) return 1.0;
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    float shadowDepth = texture(sampler2DArray(shadowCascades[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), vec3(shadowTexCoords, float(cascade))).x;
    return shadowTexCoordsProj.z <= shadowDepth ? 1.0 : 0.0;
}

float computeFogVisibilityCascaded(vec3 position, float shadowCutoff, int shadowIndex)
{
    // cascades are selected by view depth against the same splits the shadows use, and cross-faded over the same bands,
    // so the fog's light shafts don't step or double up where one cascade hands off to the next
    float depthView = -(eye.view * vec4(position, 1.0)).z;
    for (int i = 0; i < SHADOW_CASCADE_LEVELS; ++i)
    {
        float splitFar = computeShadowCascadeSplit(shadowCutoff, i);
        if (depthView < splitFar)
        {
            float visibility = sampleFogVisibilityCascade(position, shadowIndex, i);
            if (visibility >= 0.0) // otherwise outside this cascade's map, so try the next
            {
                float splitNear = i == 0 ? 0.0 : computeShadowCascadeSplit(shadowCutoff, i - 1);
                float blend = (splitFar - depthView) / ((splitFar - splitNear) * SHADOW_CASCADE_BLEND); // 0 at the split, 1 at the band's start
                if (blend < 1.0)
                {
                    // cross-fade into the next cascade over the end of this one's depth range, or toward unshadowed past the last
                    float visibilityNext = i < SHADOW_CASCADE_LEVELS - 1 ? sampleFogVisibilityCascade(position, shadowIndex, i + 1) : 1.0;
                    if (visibilityNext < 0.0) visibilityNext = visibility;
                    visibility = mix(visibilityNext, visibility, smoothstep(0.0, 1.0, blend));
                }
                return visibility;
            }
        }
    }
    return 1.0; // beyond the cascades, nothing is shadowed
}

vec3 computeFogAccumCascaded(vec4 position, Light3dStruct light)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 rayVector = position.xyz - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // compute step info
    float stepLength = rayLength / lighting.ssvfSteps;
    vec3 step = rayDirection * stepLength;

    // compute light view term
    float theta = dot(-rayDirection, light.direction);

    // compute dithering
    float dithering = SSVF_DITHERING[int(gl_FragCoord.x) % 4][int(gl_FragCoord.y) % 4];

    // mie scaterring approximated with Henyey-Greenstein phase function, constant along the ray
    float asymmetrySquared = lighting.ssvfAsymmetry * lighting.ssvfAsymmetry;
    float fogMoment = (1.0 - asymmetrySquared) / (4.0 * PI * pow(1.0 + asymmetrySquared - 2.0 * lighting.ssvfAsymmetry * theta, 1.5));

    // accumulate fog light once per step, as the directional variant does
    float result = 0.0;
    int shadowIndex = light.shadowIndex;
    vec3 currentPosition = startPosition + step * dithering;
    for (int i = 0; i < lighting.ssvfSteps; ++i)
    {
        float visibility = shadowIndex < 0 ? 1.0 : computeFogVisibilityCascaded(currentPosition, light.cutoff, shadowIndex);
        result += computeFogHeightDensityAt(currentPosition.y) * fogMoment * stepLength * visibility;
        currentPosition += step;
    }

    // scale intensity specially for directional lighting
    float intensity = lighting.ssvfIntensity * SSVF_DIRECTIONAL_SCALAR;

    // apply intensity
    result = result * intensity;

    // cap fog so it doesn't blow out everything
    result = min(intensity, result);

    // fin
    return result * light.color * light.brightness;
}

void computeSsrr(float depth, vec4 position, vec3 normal, float refractiveIndex, float subsurfaceCutoff, float subsurfaceCutoffMargin, inout vec3 diffuseScreen, inout float diffuseSurfaceWeight, inout float diffuseScreenWeight)
{
    // compute view values
    vec4 positionView = eye.view * position;
    vec3 positionViewNormal = normalize(positionView.xyz);
    vec3 normalView = mat3(eye.view) * normal;
    vec3 refractionView = refract(positionViewNormal, normalView, refractiveIndex);
    vec4 startView = vec4(positionView.xyz, 1.0);
    vec4 stopView = vec4(positionView.xyz + refractionView * lighting.ssrrDistanceCutoff, 1.0);

    // compute the fragment at which to start marching
    vec2 texSize = textureSize(sampler2D(depthTexture, unfilteredSampler), 0).xy;
    vec4 startFrag4 = eye.projection * startView;
    vec2 startFrag = startFrag4.xy / startFrag4.w;
    startFrag = startFrag * 0.5 + 0.5;
    startFrag *= texSize;

    // compute the fragment at which to end marching as well as total length
    vec4 stopFrag4 = eye.projection * stopView;
    vec2 stopFrag = stopFrag4.xy / stopFrag4.w;
    stopFrag = stopFrag * 0.5 + 0.5;
    stopFrag *= texSize;
    float lengthFrag = length(stopFrag - startFrag);

    // initialize current fragment
    vec2 currentFrag = startFrag;
    vec2 currentTexCoords = currentFrag / texSize;
    float currentDepth = depth;
    vec4 currentPosition = position;
    vec4 currentPositionView = positionView;

    // compute fragment step amount
    float marchHorizontal = stopFrag.x - startFrag.x;
    float marchVertical = stopFrag.y - startFrag.y;
    bool shouldMarchHorizontal = abs(marchHorizontal) >= abs(marchVertical);
    float stepCount = clamp(abs(shouldMarchHorizontal ? marchHorizontal : marchVertical) * lighting.ssrrDetail, 1.0, SSRR_STEP_COUNT_MAX); // NOTE: at least one step so rays heading nearly straight away from the eye don't overshoot.
    vec2 stepAmount = vec2(marchHorizontal, marchVertical) / stepCount;

    // march fragment until the ray passes behind geometry
    float currentProgressA = 0.0;
    float currentProgressB = 0.0;
    float currentDepthView = -startView.z;
    bool inFrontPrevious = true;
    bool hit = false;
    float hitFade = 0.0;
    for (int i = 0; i < stepCount && currentTexCoords.x >= 0.0 && currentTexCoords.x < 1.0 && currentTexCoords.y >= 0.0 && currentTexCoords.y < 1.0; ++i)
    {
        // advance frag values, remembering the progress of the previous step
        currentProgressA = currentProgressB;
        currentFrag += stepAmount;
        currentTexCoords = currentFrag / texSize;
        currentDepth = texture(sampler2D(depthTexture, unfilteredSampler), currentTexCoords).r;
        currentPosition = depthToPosition(currentDepth, currentTexCoords);
        currentPositionView = eye.view * currentPosition;
        currentProgressB = length(currentFrag - startFrag) / lengthFrag;
        currentDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressB)); // NOTE: uses perspective correct interpolation for depth.

        // compute depth delta based on view state
        float depthDelta = currentDepthView - -currentPositionView.z;

        // determine whether the ray crossed behind geometry since the last step. Thickness isn't tested here since a
        // coarse step can land far behind the surface it crossed, such as near an edge or when the ray heads away
        // from the eye, so it's tested once refinement has narrowed down where the ray actually crossed
        bool inFront = currentDepth == 0.0 || depthDelta < 0.0;
        if (!inFront && inFrontPrevious)
        {
            // refine by binary searching between the last step in front of geometry and the first step behind it
            for (int j = 0; j < lighting.ssrrRefinementsMax; ++j)
            {
                // sample midway
                float currentProgressMid = (currentProgressA + currentProgressB) * 0.5;
                vec2 midFrag = mix(startFrag, stopFrag, currentProgressMid);
                vec2 midTexCoords = midFrag / texSize;
                float midDepth = texture(sampler2D(depthTexture, unfilteredSampler), midTexCoords).r;
                vec4 midPositionView = eye.view * depthToPosition(midDepth, midTexCoords);
                float midDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressMid));

                // narrow to whichever half contains the crossing
                if (midDepth != 0.0 && midDepthView - -midPositionView.z >= 0.0) currentProgressB = currentProgressMid;
                else currentProgressA = currentProgressMid;
            }

            // take refined values
            currentFrag = mix(startFrag, stopFrag, currentProgressB);
            currentTexCoords = currentFrag / texSize;
            currentDepth = texture(sampler2D(depthTexture, unfilteredSampler), currentTexCoords).r;
            currentPosition = depthToPosition(currentDepth, currentTexCoords);
            currentPositionView = eye.view * currentPosition;
            currentDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressB));

            // accept refined hit when within acceptable thickness, fading it as the ray lands further behind geometry
            // so that hits near the edge of acceptable thickness don't switch sharply between neighboring texels
            float refinedDepthDelta = currentDepthView - -currentPositionView.z;
            float refinedThickness = max(-currentPositionView.z * lighting.ssrrRayThickness, lighting.ssrrRayThickness);
            hit = currentDepth != 0.0 && refinedDepthDelta >= 0.0 && refinedDepthDelta <= refinedThickness;
            hitFade = 1.0 - smoothstep(0.0, refinedThickness, refinedDepthDelta);

            // when falling back to hidden geometry, accept any refined hit instead, showing the geometry the ray passed
            // behind since what it actually reaches there is hidden from the screen. This removes light outlines around
            // edges, but shows that geometry in place of the environment wherever a ray passes behind it
            if (SSRR_HIDDEN_FALLBACK)
            {
                hit = currentDepth != 0.0;
                hitFade = 1.0;
            }
            break;
        }
        inFrontPrevious = inFront;
    }

    // shade hit
    if (hit)
    {
        // compute screen-space diffuse color
        diffuseScreen = texture(sampler2D(colorTexture, filteredSampler), currentTexCoords).rgb * lighting.ssrrIntensity;

        // compute diffuse surface weight
        diffuseSurfaceWeight =
            smoothstep(1.0 - subsurfaceCutoffMargin, 1.0, abs(currentPositionView.z - positionView.z) / subsurfaceCutoff) * // weight toward surface as penetration nears max depth
            (subsurfaceCutoff == 0.0 ? 0.0 : 1.0); // disable when cutoff is zero
        diffuseSurfaceWeight = clamp(diffuseSurfaceWeight, 0.0, 1.0);

        // compute diffuse screen-space weight
        diffuseScreenWeight =
            (1.0 - smoothstep(1.0 - lighting.ssrrDistanceCutoffMargin, 1.0, length(currentPositionView - positionView) / lighting.ssrrDistanceCutoff)) * // filter out as reflection point reaches max distance from fragment
            smoothstep(0.0, lighting.ssrrEdgeHorizontalMargin, min(currentTexCoords.x, 1.0 - currentTexCoords.x)) *
            smoothstep(0.0, lighting.ssrrEdgeVerticalMargin, min(currentTexCoords.y, 1.0 - currentTexCoords.y)) *
            hitFade; // filter out as ray lands further behind geometry
        diffuseScreenWeight = clamp(diffuseScreenWeight, 0.0, 1.0);
    }
}

void main()
{
    // compute basic fragment data
    vec3 normal = normalize(normal);
    vec3 tangent = normalize(tangentPlus.xyz);
    vec3 binormal = normalize(cross(normal, tangent)) * tangentPlus.w;
    if (!gl_FrontFacing)
    {
        // a back face is the other side of the same surface, so it faces the opposite way
        normal = -normal;
        tangent = -tangent;
        binormal = -binormal;
    }
    mat3 toWorld = mat3(tangent, binormal, normal);
    float depth = gl_FragCoord.z;
    float distance = length(position.xyz - eye.center);

    // compute albedo with alpha sample
    float opaqueDistance = material2.w;
    vec4 albedoSample = texture(sampler2D(albedoTexture, materialRepeatSampler), texCoords);
    vec4 albedoPlus =
        vec4(
            pow(albedoSample.rgb, vec3(GAMMA)) * albedo.rgb,
            mix(albedoSample.a * albedo.a, 1.0, smoothstep(opaqueDistance * 0.667, opaqueDistance, distance)));

    // compute n, t, b in world space
    vec3 n = normalize(toWorld * decodeNormal(texture(sampler2D(normalTexture, materialRepeatSampler), texCoords).xy));
    vec3 t = normalize(tangent - n * dot(tangent, n));
    vec3 b = normalize(cross(n, t));

    // compute roughness with specular anti-aliasing (Tokuyoshi & Kaplanyan 2019)
    // NOTE: the SAA algo also includes derivative scalars that are currently not utilized here due to lack of need -
    // https://github.com/google/filament/blob/d7b44a2585a7ce19615dbe226501acc3fe3f0c16/shaders/src/surface_shading_lit.fs#L41-L42
    float roughness = texture(sampler2D(roughnessTexture, materialRepeatSampler), texCoords).r * material.r;
    vec3 du = dFdx(n);
    vec3 dv = dFdy(n);
    float variance = SAA_VARIANCE * (dot(du, du) + dot(dv, dv));
    float roughnessKernal = min(2.0 * variance, SAA_THRESHOLD);
    float roughnessPerceptual = roughness * roughness;
    float roughnessPerceptualSquared = clamp(roughnessPerceptual * roughnessPerceptual + roughnessKernal, 0.0, 1.0);
    roughness = sqrt(sqrt(roughnessPerceptualSquared));

    // compute remaining material properties
    float metallic = texture(sampler2D(metallicTexture, materialRepeatSampler), texCoords).g * material.g;
    float ambientOcclusion = texture(sampler2D(ambientOcclusionTexture, materialRepeatSampler), texCoords).b * material.b;
    vec3 emission = vec3(texture(sampler2D(emissionTexture, materialRepeatSampler), texCoords).r * material.a);

    // compute ignore light maps
    bool ignoreLightMaps = material2.x != 0.0;

    // compute anisotropy
    float anisotropy = clamp(material2.z, -0.99, 0.99);

    // compute subsurface properties
    float subsurfaceCutoff = subsurfacePlus.x;
    float subsurfaceCutoffMargin = subsurfacePlus.y;
    float specularScalar = subsurfacePlus.z;
    float refractiveIndex = subsurfacePlus.w;

    // accumulate light and fog
    vec3 v = normalize(eye.center - position.xyz);
    float nDotV = saturate(dot(n, v));
    vec3 f0 = mix(vec3(0.04), albedoPlus.rgb, metallic); // if dia-electric (plastic) use f0 of 0.04f and if metal, use the albedoPlus color as f0.
    vec3 lightAccumDiffuse = vec3(0.0);
    vec3 lightAccumSpecular = vec3(0.0);
    vec3 fogAccum = vec3(0.0);
    for (int i = 0; i < lighting3.lightsCount; ++i)
    {
        // attempt to compute per-light attributes and compensate roughness where applicable
        // NOTE: unlike the deferred lighting shader, we can't skip a light via continue here because its fog must still
        // be accumulated below, so instead we leave falloff at zero when the light can't reach this fragment.
        Light3dStruct light = lights[i];
        bool lightPoint = light.lightType == 0;
        bool lightSpot = light.lightType == 1;
        float hDotV, falloff, roughnessCompensation;
        vec3 l, h, radiance;
        if (lightPoint || lightSpot)
        {
            // skip light when beyond its cutoff (where cutoff scalar would be zero) before doing any expensive math
            falloff = 0.0;
            vec3 d = light.origin - position.xyz;
            float distanceSquared = dot(d, d);
            if (distanceSquared < light.cutoff * light.cutoff)
            {
                // compute light direction
                float distance = sqrt(distanceSquared);
                l = d / distance;

                // attempt to compute half-cone scalar
                float halfConeScalar = 1.0;
                bool inCone = true;
                if (lightSpot || light.coneOuter < TWO_PI)
                {
                    // skip light when outside its outer cone (where cone scalar would be zero), comparing cosines to
                    // avoid acos, then compute cone scalar only for lights with cones since it's otherwise always one
                    float halfConeOuter = light.coneOuter * 0.5;
                    float cosAngle = dot(l, -light.direction);
                    inCone = cosAngle > cos(halfConeOuter);
                    if (inCone)
                    {
                        // populate half-cone scalar
                        float angle = acos(cosAngle);
                        float halfConeInner = light.coneInner * 0.5;
                        float halfConeDelta = halfConeOuter - halfConeInner;
                        float halfConeBetween = angle - halfConeInner;
                        halfConeScalar = clamp(1.0 - halfConeBetween / halfConeDelta, 0.0, 1.0);
                    }
                }

                // compute remaining attributes
                if (inCone)
                {
                    h = normalize(v + l);
                    hDotV = saturate(dot(h, v));
                    float cutoffScalar = 1.0 - smoothstep(light.cutoff * (1.0 - lighting.lightCutoffMargin), light.cutoff, distance);
                    float attenuation = 1.0 / (ATTENUATION_CONSTANT + light.attenuationLinear * distance + light.attenuationQuadratic * distanceSquared);
                    falloff = attenuation * halfConeScalar * cutoffScalar;
                    roughnessCompensation = exp(light.radius / 8.0) - 1.0;
                    radiance = light.color * light.brightness * falloff;
                }
            }
        }
        else
        {
            // compute attributes
            l = -light.direction;
            h = normalize(v + l);
            hDotV = saturate(dot(h, v));
            falloff = 1.0;
            roughnessCompensation = 0.0;
            radiance = light.color * light.brightness;
        }

        // accumulate light
        if (falloff > 0.0)
        {
            // shadow scalar
            int shadowIndex = light.shadowIndex;
            float shadowScalar = 1.0f;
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
            float ndf = distributionGGXAnisotropic(n, t, b, h, saturate(roughness + roughnessCompensation), anisotropy);
            float g = geometrySchlick(n, v, l, roughness);
            vec3 f = fresnelSchlick(hDotV, f0);

            // compute specularity
            vec3 numerator = ndf * g * f;
            float nDotL = saturate(dot(n, l));
            float denominator = 4.0 * nDotV * nDotL + 0.0001; // add epsilon to prevent division by zero
            vec3 specular = clamp(numerator / denominator, 0.0, 10000.0) * light.specularity;

            // compute diffusion
            vec3 kS = f;
            vec3 kD = vec3(1.0) - kS;
            kD *= 1.0 - metallic;

            // compute burley diffusion approximation (unlike lambert, this is NOT energy-preserving!)
            float lDotH = saturate(dot(l, h));
            float f90 = 0.5 + 2.0 * roughness * lDotH * lDotH; // retroreflection term
            float lightScatter = pow(1.0 - nDotL, 5.0) * (f90 - 1.0) + 1.0;
            float viewScatter  = pow(1.0 - nDotV, 5.0) * (f90 - 1.0) + 1.0;
            float burley = lightScatter * viewScatter;

            // add to outgoing lightAccums
            vec3 lightScalar = radiance * nDotL * shadowScalar;
            lightAccumDiffuse += (kD * albedoPlus.rgb / PI * burley) * lightScalar;
            lightAccumSpecular += specular * lightScalar;
        }

        // accumulate fog
        if (lighting.ssvfEnabled == 1 && light.desireFog == 1)
        {
            switch (light.lightType)
            {
                case 0: { fogAccum += computeFogAccumPoint(position, light); break; } // point
                case 1: { fogAccum += computeFogAccumSpot(position, light); break; } // spot
                case 2: { fogAccum += computeFogAccumDirectional(position, light); break; } // directional
                default: { fogAccum += computeFogAccumCascaded(position, light); break; } // cascaded
            }
        }
    }

    // determine light map indices, including their validity
    int lm1 = lighting3.lightMapsCount > 0 && !ignoreLightMaps ? 0 : -1;
    int lm2 = lighting3.lightMapsCount > 1 && !ignoreLightMaps ? 1 : -1;
    if (lm2 != -1 && !inBounds(position.xyz, lightMaps[lm2].min, lightMaps[lm2].size)) lm2 = -1;
    if (lm1 != -1 && !inBounds(position.xyz, lightMaps[lm1].min, lightMaps[lm1].size)) lm1 = lm2;

    // compute light mapping terms
    vec3 ambientColor = vec3(0.0);
    float ambientBrightness = 0.0;
    vec3 irradiance = vec3(0.0);
    vec3 environmentFilter = vec3(0.0);
    bool ssrrDesired = lighting.ssrrEnabled == 1 && refractiveIndex != 1.0;
    vec3 irradianceRefracted = vec3(0.0);
    if (lm1 == -1 && lm2 == -1)
    {
        ambientColor = lighting.lightAmbientColor;
        ambientBrightness = lighting.lightAmbientBrightness;
        irradiance = computeIrradiance(irradianceMap, n);
        vec3 r = reflect(-v, n);
        environmentFilter = textureLod(samplerCube(environmentFilterMap, filteredSampler), r, roughness * REFLECTION_LOD_MAX).rgb;
        float cosNvn = dot(-v, n);
        float k = 1.0 - refractiveIndex * refractiveIndex * (1.0 - cosNvn * cosNvn);
        vec3 rfr = k >= 0.0 ? refract(-v, n, refractiveIndex) : r;
        irradianceRefracted = ssrrDesired ? computeIrradiance(irradianceMap, rfr) : vec3(1.0);
    }
    else if (lm2 == -1)
    {
        // compute blending
        LightMapStruct lightMap1 = lightMaps[lm1];
        vec3 min1 = lightMap1.min;
        vec3 size1 = lightMap1.size;
        float distance = distanceToOutside(position.xyz, min1, size1);
        float ratio = 1.0 - smoothstep(0.0, lighting3.lightMapSingletonBlendMargin, distance);

        // compute blended ambient values
        vec3 ambientColor1 = lightMap1.ambientColor;
        vec3 ambientColor2 = lighting.lightAmbientColor;
        float ambientBrightness1 = lightMap1.ambientBrightness;
        float ambientBrightness2 = lighting.lightAmbientBrightness;
        ambientColor = mix(ambientColor1, ambientColor2, ratio);
        ambientBrightness = 1.0 / mix(1.0 / max(ambientBrightness1, 0.0001), 1.0 / max(ambientBrightness2, 0.0001), ratio); // NOTE: harmonic so that its product with linearly-blended irradiance can't overshoot.

        // compute blended irradiance
        vec3 irradiance1 = computeIrradiance(irradianceMaps[lm1], n);
        vec3 irradiance2 = computeIrradiance(irradianceMap, n);
        irradiance = mix(irradiance1, irradiance2, ratio);

        // compute blended environment filter
        vec3 r1 = parallaxCorrection(lightMap1, position.xyz, n);
        vec3 r2 = reflect(-v, n);
        float roughness1 = roughnessCorrection(lightMap1, position.xyz, r1, roughness);
        vec3 environmentFilter1 = textureLod(samplerCube(environmentFilterMaps[lm1], filteredSampler), r1, roughness1 * REFLECTION_LOD_MAX).rgb;
        vec3 environmentFilter2 = textureLod(samplerCube(environmentFilterMap, filteredSampler), r2, roughness * REFLECTION_LOD_MAX).rgb;
        environmentFilter = mix(environmentFilter1, environmentFilter2, ratio);

        // compute blended environment filter refracted
        float cosNvn = dot(-v, n);
        float k = 1.0 - refractiveIndex * refractiveIndex * (1.0 - cosNvn * cosNvn);
        vec3 rfr1 = k >= 0.0 ? refract(-v, n, refractiveIndex) : r1;
        vec3 rfr2 = k >= 0.0 ? refract(-v, n, refractiveIndex) : r2;
        vec3 irradianceRefracted1 = ssrrDesired ? computeIrradiance(irradianceMaps[lm1], rfr1) : vec3(1.0);
        vec3 irradianceRefracted2 = ssrrDesired ? computeIrradiance(irradianceMap, rfr2) : vec3(1.0);
        irradianceRefracted = mix(irradianceRefracted1, irradianceRefracted2, ratio);
    }
    else
    {
        // compute blending
        LightMapStruct lightMap1 = lightMaps[lm1];
        LightMapStruct lightMap2 = lightMaps[lm2];
        float ratio = computeDepthRatio(lightMap1.min, lightMap1.size, lightMap2.min, lightMap2.size, position.xyz);

        // compute blended ambient values
        vec3 ambientColor1 = lightMap1.ambientColor;
        vec3 ambientColor2 = lightMap2.ambientColor;
        float ambientBrightness1 = lightMap1.ambientBrightness;
        float ambientBrightness2 = lightMap2.ambientBrightness;
        ambientColor = mix(ambientColor1, ambientColor2, ratio);
        ambientBrightness = 1.0 / mix(1.0 / max(ambientBrightness1, 0.0001), 1.0 / max(ambientBrightness2, 0.0001), ratio); // NOTE: harmonic so that its product with linearly-blended irradiance can't overshoot.

        // compute blended irradiance
        vec3 irradiance1 = computeIrradiance(irradianceMaps[lm1], n);
        vec3 irradiance2 = computeIrradiance(irradianceMaps[lm2], n);
        irradiance = mix(irradiance1, irradiance2, ratio);

        // compute blended environment filter
        vec3 r1 = parallaxCorrection(lightMap1, position.xyz, n);
        vec3 r2 = parallaxCorrection(lightMap2, position.xyz, n);
        float roughness1 = roughnessCorrection(lightMap1, position.xyz, r1, roughness);
        float roughness2 = roughnessCorrection(lightMap2, position.xyz, r2, roughness);
        vec3 environmentFilter1 = textureLod(samplerCube(environmentFilterMaps[lm1], filteredSampler), r1, roughness1 * REFLECTION_LOD_MAX).rgb;
        vec3 environmentFilter2 = textureLod(samplerCube(environmentFilterMaps[lm2], filteredSampler), r2, roughness2 * REFLECTION_LOD_MAX).rgb;
        environmentFilter = mix(environmentFilter1, environmentFilter2, ratio);

        // compute blended environment filter refracted
        float cosNvn = dot(-v, n);
        float k = 1.0 - refractiveIndex * refractiveIndex * (1.0 - cosNvn * cosNvn);
        vec3 rfr1 = k >= 0.0 ? refract(-v, n, refractiveIndex) : r1;
        vec3 rfr2 = k >= 0.0 ? refract(-v, n, refractiveIndex) : r2;
        vec3 irradianceRefracted1 = ssrrDesired ? computeIrradiance(irradianceMaps[lm1], rfr1) : vec3(1.0);
        vec3 irradianceRefracted2 = ssrrDesired ? computeIrradiance(irradianceMaps[lm2], rfr2) : vec3(1.0);
        irradianceRefracted = mix(irradianceRefracted1, irradianceRefracted2, ratio);
    }

    // compute ambient terms
    float ambientBoostFactor = smoothstep(1.0 - lighting.lightAmbientBoostCutoff, 1.0, 1.0 - roughness);
    float ambientBoost = 1.0 + ambientBoostFactor * lighting.lightAmbientBoostIntensity;
    vec3 ambientDiffuse = ambientColor * ambientBrightness * ambientBoost * ambientOcclusion;
    vec3 ambientSpecular = ambientDiffuse * ambientOcclusion;
    vec3 irradianceRefractedSaturated = saturate(irradianceRefracted, ENVIRONMENT_FILTER_REFRACTED_SATURATION);
    vec3 ambientColorRefracted = irradianceRefractedSaturated * ambientBrightness * lighting.ssrrIntensity;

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
    vec3 diffuse = kD * irradiance * albedoPlus.rgb * ambientDiffuse;
    if (ssrrDesired)
    {
        vec3 diffuseScreen = vec3(0.0);
        float diffuseSurfaceWeight = 0.0;
        float diffuseScreenWeight = 0.0;
        computeSsrr(depth, position, normal, refractiveIndex, subsurfaceCutoff, subsurfaceCutoffMargin, diffuseScreen, diffuseSurfaceWeight, diffuseScreenWeight);
        diffuse = mix(diffuseScreen, diffuse, diffuseSurfaceWeight);
        diffuse = mix(ambientColorRefracted, diffuse, diffuseScreenWeight);
    }

    // compute specular term, light that bounced more than once being spread out enough to come from irradiance
    vec3 specular = (environmentFilter * scatterSingle + irradiance * scatterMultiple) * ambientSpecular;

    // compute alpha term
    float alpha = albedoPlus.a;

    // since alpha only affects diffuse, increase accumulated specular light in proportion to alpha's color reduction.
    // after, apply specular scalar.
    lightAccumSpecular *= 1.0 / max(alpha, 0.0001) * specularScalar;

    // compute color composition
    vec3 color = lightAccumDiffuse + diffuse + emission * albedoPlus.rgb + lightAccumSpecular + specular + fogAccum;

    // compute and apply distance fog when enabled
    if (lighting.distanceFogEnabled == 1)
    {
        // stretch the distance through fog by how dense it is along the way as it thins with height, from where linear
        // fog begins since there's none before it
        float fogBegin = lighting.distanceFogType == 0 ? min(lighting.distanceFogStart, distance) : 0.0;
        float fogHeightBegin = eye.center.y + (position.y - eye.center.y) * (fogBegin / max(distance, 0.0001));
        float fogDistance = fogBegin + (distance - fogBegin) * computeFogHeightDensity(fogHeightBegin, position.y);

        switch (lighting.distanceFogType)
        {
            case 0: // linear
            {
                float fogFactor = smoothstep(lighting.distanceFogStart / lighting.distanceFogFinish, 1.0, min(1.0, fogDistance / lighting.distanceFogFinish)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
            case 1: // exponential
            {
                float fogFactor = (1.0 - exp(-lighting.distanceFogDensity * fogDistance)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
            default: // exponential squared
            {
                float fogFactor = (1.0 - exp(-lighting.distanceFogDensity * lighting.distanceFogDensity * fogDistance * fogDistance)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
        }
    }

    // write depth and composition
    depthOut = -(eye.view * position).z;
    compositionOut = vec4(color, alpha);
}

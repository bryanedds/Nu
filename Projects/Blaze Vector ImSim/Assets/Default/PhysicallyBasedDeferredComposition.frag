#version 450 core

const float FOG_VARIANCE_CONTRAST = 4.0; // how far fog's density strays from its mean per unit of noise
const int FOG_VARIANCE_SAMPLES = 8; // most samples of fog's density along each view ray
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const float FOG_VARIANCE_SPACING = 0.33; // in noise scales, the distance between samples along a view ray
const int FOG_OBSTRUCTION_SAMPLES = 16; // samples along each view ray of whether the air is open to the sky
const float FOG_OBSTRUCTION_BIAS = 0.1; // the depth below an obstructor before air counts as sheltered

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
};

struct FogObstructionStruct
{
    mat4 obstructionMatrix;
    float obstructionDepth;
    int obstructionEnabled;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform Lighting3dUniform { Lighting3dStruct lighting; };
layout(set = 0, binding = 2) uniform FogObstructionUniform { FogObstructionStruct fogObstruction; };
layout(set = 0, binding = 3) uniform texture2D depthTexture;
layout(set = 0, binding = 4) uniform texture2D userDefinedBufferTexture;
layout(set = 0, binding = 5) uniform texture2D colorTexture;
layout(set = 0, binding = 6) uniform texture2D fogAccumTexture;
layout(set = 0, binding = 7) uniform texture3D fogNoiseTexture;
layout(set = 0, binding = 8) uniform texture2D obstructionTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler fogNoiseSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

float computeFogLodBias()
{
    // compute log2 of how many of the noise's texels a pixel covers per meter of distance from the eye
    float resolution = float(textureSize(sampler3D(fogNoiseTexture, fogNoiseSampler), 0).x);
    float pixelHeight = float(textureSize(sampler2D(depthTexture, unfilteredSampler), 0).y);
    float pixelAngle = 2.0 / (abs(eye.projection[1][1]) * pixelHeight);
    return log2(pixelAngle * resolution / max(lighting.foggingVarianceScale, 0.0001));
}

float computeFogVarianceDensity(vec3 position, float fogLodBias, float lodMin)
{
    // vary fog's density around its mean by tiled noise that drifts with the wind, keeping it uniform without variance
    if (lighting.foggingVariance <= 0.0 || lighting.foggingVarianceScale <= 0.0) return 1.0;

    // choose the noise's mip level from how much of it a pixel covers at the position's distance, keeping it sharp up
    // close and averaging it out only where it's finer than a pixel, but no sharper than the given level
    float lod = max(max(log2(length(position - eye.center)) + fogLodBias, lodMin), 0.0);

    // sample the noise
    vec3 coords = (position + lighting.foggingVarianceOffset) / lighting.foggingVarianceScale;
    float noise = textureLod(sampler3D(fogNoiseTexture, fogNoiseSampler), coords, lod).r;
    return max(1.0 + (noise - 0.5) * FOG_VARIANCE_CONTRAST * lighting.foggingVariance, 0.0);
}

float computeFogVarianceDensityAlongRay(vec3 position, float begin, float fogLodBias)
{
    // average fog's density along the ray from where fog begins to the position, sampling segments a fixed distance
    // long that are finer than the noise so that the average converges rather than sliding through the noise as the
    // eye moves, each sampled at its middle from the noise's mip whose texels are about as long as the segment so
    // that one sample stands for the segment's average (neighboring pixels thus agreeing rather than each landing on
    // a different point of the noise), and treating fog beyond the last segment as of average density
    if (lighting.foggingVariance <= 0.0 || lighting.foggingVarianceScale <= 0.0) return 1.0;
    vec3 direction = normalize(position - eye.center);
    float end = length(position - eye.center);
    float rayLength = end - begin;
    if (rayLength <= 0.0) return 1.0;
    float spacing = lighting.foggingVarianceScale * FOG_VARIANCE_SPACING;
    float resolution = float(textureSize(sampler3D(fogNoiseTexture, fogNoiseSampler), 0).x);
    float density = 0.0;
    float covered = 0.0;
    for (int i = 0; i < FOG_VARIANCE_SAMPLES; ++i)
    {
        float segmentBegin = begin + spacing * float(i);
        if (segmentBegin >= end) break;
        float segmentLength = min(spacing, end - segmentBegin);
        float segmentLod = log2(max(segmentLength * resolution / lighting.foggingVarianceScale, 1.0));
        vec3 segmentMiddle = eye.center + direction * (segmentBegin + segmentLength * 0.5);
        density += computeFogVarianceDensity(segmentMiddle, fogLodBias, segmentLod) * segmentLength;
        covered += segmentLength;
    }
    return (density + rayLength - covered) / rayLength;
}

bool isOpenToSky(vec3 position)
{
    // everything outside of the obstruction map is open
    vec4 obstructionClip = fogObstruction.obstructionMatrix * vec4(position, 1.0);
    vec3 obstructionNdc = obstructionClip.xyz / obstructionClip.w;
    vec2 obstructionTexCoords = obstructionNdc.xy * 0.5 + 0.5;
    if (any(lessThan(obstructionTexCoords, vec2(0.0))) || any(greaterThan(obstructionTexCoords, vec2(1.0)))) return true;

    // open unless an obstructor lies above, the far plane holding nothing
    float obstructorDepth = textureLod(sampler2D(obstructionTexture, unfilteredSampler), obstructionTexCoords, 0.0).x;
    return obstructorDepth >= 1.0 || obstructionNdc.z <= obstructorDepth + FOG_OBSTRUCTION_BIAS / fogObstruction.obstructionDepth;
}

float computeFogOpennessAlongRay(vec3 position, float begin)
{
    // compute the portion of a view ray from where fog begins to the position that's open to the sky, sampled evenly,
    // so that fog gathers only where precipitation would also reach, keeping it out from under roofs
    if (fogObstruction.obstructionEnabled == 0) return 1.0;
    vec3 direction = normalize(position - eye.center);
    float end = length(position - eye.center);
    float rayLength = end - begin;
    if (rayLength <= 0.0) return 1.0;
    float open = 0.0;
    for (int i = 0; i < FOG_OBSTRUCTION_SAMPLES; ++i)
    {
        float sampleDistance = begin + rayLength * (float(i) + 0.5) / float(FOG_OBSTRUCTION_SAMPLES);
        if (isOpenToSky(eye.center + direction * sampleDistance)) open += 1.0;
    }
    return open / float(FOG_OBSTRUCTION_SAMPLES);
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

void main()
{
    // ensure fragment written
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords, 0).r;
    if (depth == 0.0) discard;

    // apply volumetric fog
    vec3 fogAccum = texture(sampler2D(fogAccumTexture, unfilteredSampler), texCoords, 0).xyz;
    vec3 color = texture(sampler2D(colorTexture, unfilteredSampler), texCoords, 0).xyz + fogAccum;

    // compute and apply distance fog when enabled
    vec4 position = depthToPosition(depth, texCoords);
    float distance = length(position.xyz - eye.center);
    if (lighting.distanceFogEnabled == 1)
    {
        // stretch the distance through fog by how dense it is along the way, varying and thinning with height and,
        // when obstructed, gathering only where the air is open to the sky, from where linear fog begins since there's
        // none before it
        float fogLodBias = computeFogLodBias();
        float begin = lighting.distanceFogType == 0 ? min(lighting.distanceFogStart, distance) : 0.0;
        float heightBegin = eye.center.y + (position.y - eye.center.y) * (begin / max(distance, 0.0001));
        float density =
            computeFogVarianceDensityAlongRay(position.xyz, begin, fogLodBias) *
            computeFogHeightDensity(heightBegin, position.y) *
            computeFogOpennessAlongRay(position.xyz, begin);
        distance = begin + (distance - begin) * density;

        switch (lighting.distanceFogType)
        {
            case 0: // linear
            {
                float fogFactor = smoothstep(lighting.distanceFogStart / lighting.distanceFogFinish, 1.0, min(1.0, distance / lighting.distanceFogFinish)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
            case 1: // exponential
            {
                float fogFactor = (1.0 - exp(-lighting.distanceFogDensity * distance)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
            default: // exponential squared
            {
                float fogFactor = (1.0 - exp(-lighting.distanceFogDensity * lighting.distanceFogDensity * distance * distance)) * lighting.distanceFogColor.a;
                color = color * (1.0 - fogFactor) + lighting.distanceFogColor.rgb * fogFactor;
                break;
            }
        }
    }

    // write fragment
    frag = vec4(color, 1.0);
}

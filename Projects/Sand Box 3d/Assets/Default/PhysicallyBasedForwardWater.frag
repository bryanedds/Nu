#version 450 core

// Shades water as a surface that reflects its surroundings and lets through the scene behind it, which fades by
// absorption with the distance light travels through the water into the light that scatters within it. Ripples from
// the normal texture roughen the waves, and foam forms where waves lose their energy - where the depth cuts them down
// as they break, trailing behind their crests, along the water's edge, and on crests about to fold over (see
// the water's surface below).

// The water's surface, copied into PhysicallyBasedForwardWater.vert, PhysicallyBasedForwardWater.frag, and
// PhysicallyBasedDeferredUnderwater.vert so that they agree on it (must match in each).
//
// The surface is one fixed set of Gerstner waves whose heights follow an ocean spectrum whose significant height is
// the wave height and whose peak frequency follows from it as a fully developed sea's does, rising with choppiness.
// Since only the waves' heights change with the wave height and choppiness, the water changes smoothly as they do,
// waves rising and settling in place rather than changing their lengths. Each wave answers
// to the depth beneath it. Out at sea it travels toward the wave direction as deep water's waves do. Toward shore it
// takes its phase from when waves arrive from deep water, so that its crests bend to face the shore and bunch up as
// the water shallows, it grows by Green's law, and it is cut down to what the depth can hold, breaking into foam
// where it is, so that none are left at the waterline. What the depth cuts from them instead raises the water behind
// each breaking crest, running its edge up the shore as the crest's foam gets there and then back down before the next.
// The waves' frequencies are whole multiples of the wave cycle so that their motion repeats seamlessly, but for the
// wave that comes ashore, which has a period and phase of its own. Waves fade where the grid is too coarse for them.

const float PI = 3.141592654;
const float TAU = 6.28318530718;
const float GRAVITY_ACCELERATION = 9.80665; // acceleration that waves travel by (Constants.Physics.GravityDefault)
const float WAVE_CYCLE = 256.0; // seconds over which waves repeat (Constants.Water.WaveCycle)
const int WAVES_COUNT = 16;
const float WAVE_FREQUENCY_PER_ROOT_HEIGHT = 1.26; // peak frequency in radians per second of a sea a meter high
const float WAVE_FREQUENCY_CHOPPY = 1.8; // how much choppiness raises the peak frequency, steepening the waves
const float WAVE_LENGTH_MIN = 1.0; // shortest peak wavelength, keeping calm water from rippling too finely
const float WAVE_FREQUENCY_MAX = sqrt(GRAVITY_ACCELERATION * TAU / WAVE_LENGTH_MIN); // shortest waves' peak frequency
const float WAVE_SPREAD = 0.7; // how far in radians waves may turn from the wave direction
const float WAVE_SHORE_WEIGHT = 0.35355339; // share of the wave height ashore, its square an eighth as at sea
const float WAVE_SHARPNESS_MAX = 1.0; // most that a wave's crest sharpens, keeping its sway within its height
const float WAVE_GREEN_MAX = 1.6; // most that a wave grows as it shoals
const float WAVE_BREAKING = 0.78; // ratio of height to depth at which waves break
const float WAVE_RUN_UP = 0.32; // how high waves a meter high raise the water's edge, by the root of their height
const float WAVE_RUN_UP_SKEW = 0.576; // power of a wave's phase that peaks its run-up 0.3 of the way through it
const float GRID_WAVE_CELLS_MIN = 4.0; // cells across a wavelength beneath which the grid can't carry a wave
const float SHORE_DEPTH_DEEP = 1000.0; // depth assumed where there's no shore map
const float SHORE_DEEP_DEPTH = 20.0; // depth beyond which the shore doesn't slow waves (Constants.Water.ShoreDeepDepth)
const float SHORE_GRADIENT_SPAN = 2.0; // distance either side of a point over which the shore map's slopes are found

// the waves' frequencies in radians per second, each a whole multiple of the wave cycle, spaced evenly in ratio from
// wavelengths of about 710 meters to 2, along with how far each turns from the wave direction and its phase
const float WAVE_FREQUENCIES[WAVES_COUNT] =
    float[WAVES_COUNT](
        0.294524, 0.343612, 0.441786, 0.515418, 0.638136, 0.785398, 0.957204, 1.153554,
        1.398990, 1.718058, 2.086214, 2.528000, 3.067962, 3.755185, 4.565127, 5.546875);
const float WAVE_TURNS[WAVES_COUNT] =
    float[WAVES_COUNT](0.0, 0.55, -0.45, 0.8, -0.7, 0.3, -0.9, 0.6, -0.25, 0.95, -0.6, 0.15, -0.8, 0.4, -0.35, 0.7);
const float WAVE_PHASES[WAVES_COUNT] =
    float[WAVES_COUNT](2.84, 3.52, 5.81, 2.93, 3.19, 3.69, 1.16, 3.22, 3.96, 4.98, 0.59, 1.91, 0.57, 5.09, 4.36, 0.26);

// the water's surface at a point - how the grid's point there is displaced, its normal, how near its crests come to
// folding over, and how much the depth is cutting its waves down
struct WaterPoint
{
    vec3 displacement;
    vec3 normal;
    float fold;
    float breaking;
};

// sample the shore map at a horizontal position - its depth and when waves arrive, which is negative where they never
// do - finding deep water far from shore where there's none
vec2 sampleShore(texture2D shoreTexture, sampler shoreSampler, vec2 positionHorizontal, vec4 shoreBounds)
{
    vec2 shoreDeep = vec2(SHORE_DEPTH_DEEP, 0.0);
    if (shoreBounds.z <= 0.0 || shoreBounds.w <= 0.0) return shoreDeep;
    vec2 shoreTexCoords = (positionHorizontal - shoreBounds.xy) / shoreBounds.zw;
    if (any(lessThan(shoreTexCoords, vec2(0.0)))) return shoreDeep;
    if (any(greaterThan(shoreTexCoords, vec2(1.0)))) return shoreDeep;
    return textureLod(sampler2D(shoreTexture, shoreSampler), shoreTexCoords, 0.0).rg;
}

// compute the peak frequency of the waves, a fully developed sea's for their height, raised by choppiness
float computeWaveFrequencyPeak(float waveHeight, float waveChoppiness)
{
    float frequency = WAVE_FREQUENCY_PER_ROOT_HEIGHT / sqrt(max(waveHeight, 1.0e-4));
    return min(frequency * mix(1.0, WAVE_FREQUENCY_CHOPPY, waveChoppiness), WAVE_FREQUENCY_MAX);
}

// compute each wave's share of the wave height from a Pierson-Moskowitz spectrum about the peak frequency, the
// shares' squares summing to an eighth so that the waves' significant height is the wave height
void computeWaveWeights(float frequencyPeak, out float weights[WAVES_COUNT])
{
    float weightsSquared = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        float ratio = WAVE_FREQUENCIES[i] / frequencyPeak;
        float density = pow(ratio, -5.0) * exp(-1.25 * pow(ratio, -4.0));
        weights[i] = sqrt(density * ratio);
        weightsSquared += weights[i] * weights[i];
    }
    float normalizing = weightsSquared > 0.0 ? sqrt(0.125 / weightsSquared) : 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i) weights[i] *= normalizing;
}

// compute how much a wave grows as it shoals over a depth by Green's law
float computeGreen(float wavelength, float depth)
{
    return clamp(pow(wavelength * 0.5 / max(depth, 1.0e-3), 0.25), 1.0, WAVE_GREEN_MAX);
}

// compute how much of a wave a grid can carry with cells of a given size
float computeCarrying(float wavelength, float cellSize)
{
    return smoothstep(GRID_WAVE_CELLS_MIN, GRID_WAVE_CELLS_MIN * 2.0, wavelength / cellSize);
}

// compute the period of the wave that comes ashore where waves arrive at a time, as it was when that wave left deep
// water, since a change of period begins there and comes ashore with the waves, where the wave's period changes at its
// first in seconds from now from its second to its third
float computeShorePeriod(float arrivalTime, vec4 shoreWave)
{
    return -arrivalTime < shoreWave.x ? shoreWave.y : shoreWave.z;
}

// compute how far through its period the wave that comes ashore is since its crest passed, from 0 to 1, where waves
// arrive at a time, from how far through its period the wave leaving deep water now is, its fourth, and how many
// periods have passed since the wave arriving there left, before its period's change and after it. As the shorter
// waves have broken further out, it comes ashore alone, one crest at a time at a regular interval, since the foam and
// run-up of others would arrive over its own.
float computeShoreWavePhase(float arrivalTime, vec4 shoreWave)
{
    float leaving = -arrivalTime;
    float before = max(min(0.0, shoreWave.x) - leaving, 0.0) / shoreWave.y;
    float after = max(-max(leaving, shoreWave.x), 0.0) / shoreWave.z;
    return fract(shoreWave.w - before - after);
}

// compute how much foam trails behind the crests of breaking waves where they arrive at a time, fading over a fraction
// of the wave's period after its crest passes
float computeBoreFoam(float arrivalTime, vec4 shoreWave, float trail)
{
    return exp(-computeShoreWavePhase(arrivalTime, shoreWave) / trail);
}

// compute the water's surface at a horizontal position of the grid, whose cells there are of the given size, where the
// wave that comes ashore is given by its change of period, its periods, and its phase (see computeShoreWavePhase)
WaterPoint computeWater(
    texture2D shoreTexture, sampler shoreSampler, vec4 shoreBounds,
    vec2 positionHorizontal, float cellSize, vec4 waveSettings, vec4 shoreWave)
{
    // extract wave settings
    float waveAngle = waveSettings.x;
    float waveHeight = waveSettings.y;
    float waveChoppiness = waveSettings.z;
    float waveTime = waveSettings.w * WAVE_CYCLE;

    // sample the shore map at the point and about it, finding the slope of when waves arrive, the shoreward direction
    // being the way that waves arrive later
    vec2 shore = sampleShore(shoreTexture, shoreSampler, positionHorizontal, shoreBounds);
    vec2 spanX = vec2(SHORE_GRADIENT_SPAN, 0.0);
    vec2 spanZ = vec2(0.0, SHORE_GRADIENT_SPAN);
    float arrivalSlopeX =
        (sampleShore(shoreTexture, shoreSampler, positionHorizontal + spanX, shoreBounds).y -
         sampleShore(shoreTexture, shoreSampler, positionHorizontal - spanX, shoreBounds).y) /
        (2.0 * SHORE_GRADIENT_SPAN);
    float arrivalSlopeZ =
        (sampleShore(shoreTexture, shoreSampler, positionHorizontal + spanZ, shoreBounds).y -
         sampleShore(shoreTexture, shoreSampler, positionHorizontal - spanZ, shoreBounds).y) /
        (2.0 * SHORE_GRADIENT_SPAN);
    float depth = shore.x;
    float arrivalTime = shore.y;
    vec2 arrivalSlope = vec2(arrivalSlopeX, arrivalSlopeZ);
    float arrivalSlopeLength = length(arrivalSlope);
    vec2 waveDirection = vec2(cos(waveAngle), sin(waveAngle));
    vec2 shoreward = arrivalSlopeLength > 1.0e-6 ? arrivalSlope / arrivalSlopeLength : waveDirection;

    // find how much each wave takes its phase from when waves arrive rather than from the wave direction, which grows
    // from where the shore begins to slow waves to a quarter of that depth, and whether waves reach here at all, the
    // shore map marking where they never arrive by a negative time
    float shoring = 1.0 - smoothstep(SHORE_DEEP_DEPTH * 0.25, SHORE_DEEP_DEPTH, depth);
    float reaching = smoothstep(-1.0, 0.0, arrivalTime);

    // find each wave's amplitude as the water carries it at sea, growing as it shoals, and the waves' significant
    // height there, which doesn't depend on how much of them the grid carries
    float weights[WAVES_COUNT];
    computeWaveWeights(computeWaveFrequencyPeak(waveHeight, waveChoppiness), weights);
    float amplitudes[WAVES_COUNT];
    float amplitudesSquared = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        float frequency = WAVE_FREQUENCIES[i];
        float wavelength = TAU * GRAVITY_ACCELERATION / (frequency * frequency);
        float green = computeGreen(wavelength, depth);
        float wavelengthArriving = TAU / max(frequency * arrivalSlopeLength, frequency * frequency / GRAVITY_ACCELERATION);
        float amplitude = waveHeight * weights[i] * green;
        amplitudes[i] = amplitude * computeCarrying(mix(wavelength, wavelengthArriving, shoring), cellSize);
        amplitudesSquared += amplitude * amplitude * (1.0 - shoring);
    }

    // find the same of the wave that comes ashore, along with how high it raises the water's edge
    float periodShore = computeShorePeriod(arrivalTime, shoreWave);
    float frequencyShore = TAU / periodShore;
    float wavenumberSea = frequencyShore * frequencyShore / GRAVITY_ACCELERATION;
    float wavenumberShore = max(frequencyShore * arrivalSlopeLength, wavenumberSea);
    float carryingShore = computeCarrying(mix(TAU / wavenumberSea, TAU / wavenumberShore, shoring), cellSize);
    float amplitudeShore = waveHeight * WAVE_SHORE_WEIGHT * computeGreen(TAU / wavenumberSea, depth);
    float runUpHeight = WAVE_RUN_UP * sqrt(waveHeight) * carryingShore;
    amplitudesSquared += amplitudeShore * amplitudeShore * shoring;

    // cut the waves down to what the depth can hold, which leaves none past the waterline, sharpening them as they
    // break, and remove them where they never arrive. They're wholly broken on land, where only their run-up gets.
    float heightSignificant = 4.0 * sqrt(amplitudesSquared * 0.5);
    float holding = depth > 0.0 ? min(WAVE_BREAKING * depth / max(heightSignificant, 1.0e-4), 1.0) : 0.0;
    float breaking = (1.0 - holding) * reaching;
    float choppiness = mix(waveChoppiness, 1.0, breaking);
    holding *= reaching;

    // sum the waves' displacements and normals, along with how near their crests come to folding over, sharing
    // choppiness across waves so that their crests never fold over, nor sway further than they rise
    WaterPoint point;
    point.displacement = vec3(0.0);
    point.normal = vec3(0.0, 1.0, 0.0);
    point.fold = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        // compute the wave's amplitude and sharpness, the latter from its amplitude at sea
        float frequency = WAVE_FREQUENCIES[i];
        float wavenumber = frequency * frequency / GRAVITY_ACCELERATION;
        float waFull = wavenumber * waveHeight * weights[i];
        float sharpness = waFull > 0.0 ? min(choppiness / (waFull * float(WAVES_COUNT)), WAVE_SHARPNESS_MAX) : 0.0;

        // add the wave, traveling toward the wave direction turned by the wave's spread
        float spread = WAVE_SPREAD * mix(0.6, 1.4, float(i) / float(WAVES_COUNT - 1));
        float angle = waveAngle + WAVE_TURNS[i] * spread;
        vec2 direction = vec2(cos(angle), sin(angle));
        float theta = wavenumber * dot(direction, positionHorizontal) - frequency * waveTime + WAVE_PHASES[i];
        float weightSea = amplitudes[i] * holding * (1.0 - shoring);
        float sinTheta = sin(theta);
        float cosTheta = cos(theta);
        point.displacement.xz += direction * sharpness * weightSea * cosTheta;
        point.displacement.y += weightSea * sinTheta;
        point.normal.xz -= direction * wavenumber * weightSea * cosTheta;
        point.normal.y -= sharpness * wavenumber * weightSea * sinTheta;
        point.fold += sharpness * wavenumber * weightSea * sinTheta;
    }

    // add the wave that comes ashore, its phase from when it arrives there, traveling shoreward
    float phase = max(computeShoreWavePhase(arrivalTime, shoreWave), 1.0e-4);
    float thetaShore = PI * 0.5 - TAU * phase;
    float weightShore = amplitudeShore * carryingShore * holding * shoring;
    float sinThetaShore = sin(thetaShore);
    float cosThetaShore = cos(thetaShore);
    float waShore = wavenumberSea * waveHeight * WAVE_SHORE_WEIGHT;
    float sharpnessSea = waShore > 0.0 ? min(choppiness / waShore, WAVE_SHARPNESS_MAX) : 0.0;
    float sharpnessShore = sharpnessSea * wavenumberSea / wavenumberShore;
    point.displacement.xz += shoreward * sharpnessShore * weightShore * cosThetaShore;
    point.displacement.y += weightShore * sinThetaShore;
    point.normal.xz -= shoreward * wavenumberShore * weightShore * cosThetaShore;
    point.normal.y -= sharpnessShore * wavenumberShore * weightShore * sinThetaShore;
    point.fold += sharpnessShore * wavenumberShore * weightShore * sinThetaShore;

    // raise the water behind the crest of the wave that comes ashore where it's broken, quickly as its foam arrives and
    // then slowly falling back to rest as the next crest nears
    float runUpAngle = TAU * pow(phase, WAVE_RUN_UP_SKEW);
    float runUp = runUpHeight * breaking;
    float runUpRate = runUp * 0.5 * sin(runUpAngle) * runUpAngle * WAVE_RUN_UP_SKEW / phase;
    point.displacement.y += runUp * (0.5 - 0.5 * cos(runUpAngle));
    point.normal.xz += arrivalSlope * runUpRate / periodShore;
    point.breaking = breaking;
    return point;
}

const float TWO_PI = PI * 2.0;
const float FLOAT_MAX = 3.402823466e+38;
const float REFLECTION_LOD_MAX = 6.0;
const float GAMMA = 2.2;
const float ATTENUATION_CONSTANT = 1.0f;
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const int LIGHT_MAPS_MAX = 26;
const int LIGHTS_MAX = 96;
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

// absorption, which PhysicallyBasedDeferredUnderwater.frag shares, so it must match it
const vec3 ABSORPTION = vec3(0.45, 0.06, 0.03); // fraction of red, green, and blue light absorbed per meter of water
const float SCENE_DISTANCE_MAX = 10000.0; // distance through water to the scene assumed where there's nothing behind it
const float REFRACTION_DISTANCE_MAX = 2.0; // distance through water beyond which ripples shift the scene no further
const float RIPPLE_SIZE_0 = 7.0; // edge length in meters of the larger ripples' tile
const float RIPPLE_SIZE_1 = 2.9; // edge length in meters of the smaller ripples' tile
const float RIPPLE_SCROLLS_0 = 24.0; // times the larger ripples scroll over their tile per wave cycle
const float RIPPLE_SCROLLS_1 = 40.0; // times the smaller ripples scroll over their tile per wave cycle
const float RIPPLE_TURN_COS = 0.825336; // cosine of the angle the smaller ripples turn from the wave direction
const float RIPPLE_TURN_SIN = 0.564642; // sine of the angle the smaller ripples turn from the wave direction
const float RIPPLE_STRENGTH_CALM = 0.35; // slope of ripples on unchoppy water
const float RIPPLE_STRENGTH_CHOPPY = 1.0; // slope of ripples on the choppiest water
const float RIPPLE_SLOPE_VARIANCE = 0.056; // variance of the slopes in the ripples' normal map (as WaterNormal's)
const float RIPPLE_FADE_LOD_START = 4.0; // mip level of the ripples' normal map at which they begin fading flat
const float RIPPLE_FADE_LOD_END = 6.0; // mip level of the ripples' normal map at which they are faded flat
const float RIPPLE_ANISOTROPY_MAX = 16.0; // anisotropy the ripples' fade assumes the sampler resolves
const float FOAM_ALBEDO = 0.85;
const float FOAM_ROUGHNESS = 0.7;
const float FOAM_OPACITY = 0.9; // how much the thickest foam covers the water beneath it
const float FOAM_SHARPNESS = 3.0; // how sharply foam's noise divides foam from water
const float FOAM_DEPTH = 0.05; // depth of water beneath which foam gathers along the water's edge
const float FOAM_EDGE_DISTANCE = 4.0; // distance through the water beyond which no foam gathers along its edge
const float FOAM_BORE_TRAIL = 0.3; // fraction of a wave's period behind a breaking crest over which its foam thins
const float FOAM_CREST_START = 0.5; // how near crests come to folding over before foam gathers on them
const float FOAM_NOISE_SIZE = 0.8; // size in meters of the cells of foam's noise
const float FOAM_NOISE_PERIOD = 128.0; // cells foam's noise drifts across per wave cycle, after which it repeats
const float FOAM_DISTANCE = 600.0; // distance from the eye beyond which foam fades out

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
layout(set = 1, binding = 9) uniform texture2D sharedImage0Texture; // shore map (see sampleShore)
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
layout(location = 3) in vec3 tangent;
layout(location = 4) flat in vec4 albedo;
layout(location = 5) flat in vec4 material;
layout(location = 6) flat in vec4 material2;
layout(location = 7) flat in vec4 subsurfacePlus;
layout(location = 8) flat in vec4 userDefinedSettings[2];
layout(location = 10) flat in vec4 waterSettings[2]; // wave angle, height, choppiness, and phase, then shore map bounds
layout(location = 12) in float crest;
layout(location = 13) in float breaking;
layout(location = 14) flat in vec4 shoreWave; // the shore wave's change of period, its periods, and its phase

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

bool contains(vec3 min1, vec3 size1, vec3 min2, vec3 size2)
{
    vec3 max1 = min1 + size1;
    vec3 max2 = min2 + size2;
    return
        all(greaterThanEqual(min1, min2)) &&
        all(lessThanEqual(max1, max2));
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

// hash a point to a pseudo-random value in [0, 1)
float hash(vec2 p)
{
    vec3 p3 = fract(vec3(p.xyx) * 0.1031);
    p3 += dot(p3, p3.yzx + 33.33);
    return fract((p3.x + p3.y) * p3.z);
}

// smooth value noise in [0, 1) that repeats along x after a period of whole cells
float noise(vec2 p, float period)
{
    vec2 i = floor(p);
    vec2 f = fract(p);
    vec2 u = f * f * (3.0 - 2.0 * f);
    vec2 j = vec2(mod(i.x + 1.0, period), i.y);
    i.x = mod(i.x, period);
    float a = hash(i);
    float b = hash(vec2(j.x, i.y));
    float c = hash(vec2(i.x, i.y + 1.0));
    float d = hash(vec2(j.x, i.y + 1.0));
    return mix(mix(a, b, u.x), mix(c, d, u.x), u.y);
}

float computeRippleVisibility(vec2 rippleTexCoords, vec2 rippleTexSize)
{
    // find the mip level that the sampler resolves the ripples at, up to its anisotropy, then fade by it
    float footprintX = length(dFdx(rippleTexCoords) * rippleTexSize);
    float footprintY = length(dFdy(rippleTexCoords) * rippleTexSize);
    float footprintMin = min(footprintX, footprintY);
    float footprintMax = max(footprintX, footprintY);
    float lod = log2(max(max(footprintMin, footprintMax / RIPPLE_ANISOTROPY_MAX), 1.0e-6));
    return 1.0 - smoothstep(RIPPLE_FADE_LOD_START, RIPPLE_FADE_LOD_END, lod);
}

void main()
{
    // extract wave settings
    float waveAngle = waterSettings[0].x;
    float waveHeight = waterSettings[0].y;
    float waveChoppiness = waterSettings[0].z;
    float wavePhase = waterSettings[0].w;
    vec4 shoreBounds = waterSettings[1];

    // compute basic fragment data, flipping the surface when seen from beneath
    vec3 normal = normalize(normal);
    vec3 tangent = normalize(tangent);
    vec3 binormal = normalize(cross(normal, tangent));
    if (!gl_FrontFacing)
    {
        normal = -normal;
        tangent = -tangent;
        binormal = -binormal;
    }
    mat3 toWorld = mat3(tangent, binormal, normal);
    float distance = length(position.xyz - eye.center);

    // compute ripple coordinates along and across the wave direction, scrolling them a whole number of times per wave
    // cycle so that they repeat seamlessly along with the waves
    vec2 waveDirection = vec2(cos(waveAngle), sin(waveAngle));
    vec2 waveCoords = vec2(dot(texCoords, waveDirection), dot(texCoords, vec2(-waveDirection.y, waveDirection.x)));
    vec2 rippleTexCoords0 = waveCoords / RIPPLE_SIZE_0 + vec2(RIPPLE_SCROLLS_0 * wavePhase, 0.0);
    vec2 rippleTexCoords1 = mat2(RIPPLE_TURN_COS, RIPPLE_TURN_SIN, -RIPPLE_TURN_SIN, RIPPLE_TURN_COS) * waveCoords;
    rippleTexCoords1 = rippleTexCoords1 / RIPPLE_SIZE_1 + vec2(RIPPLE_SCROLLS_1 * wavePhase, 0.0);

    // compute how visible each layer of ripples is, fading it flat as its tile shrinks to a few pixels on screen so
    // that it neither shows its tiling nor shimmers in moire, its lost slopes instead becoming roughness
    vec2 rippleTexSize = vec2(textureSize(sampler2D(normalTexture, materialRepeatSampler), 0));
    float rippleVisibility0 = computeRippleVisibility(rippleTexCoords0, rippleTexSize);
    float rippleVisibility1 = computeRippleVisibility(rippleTexCoords1, rippleTexSize);

    // compute n, t, b in world space, blending the ripples, which grow stronger with choppiness
    vec3 ripple0 = decodeNormal(texture(sampler2D(normalTexture, materialRepeatSampler), rippleTexCoords0).xy);
    vec3 ripple1 = decodeNormal(texture(sampler2D(normalTexture, materialRepeatSampler), rippleTexCoords1).xy);
    float rippleStrength = mix(RIPPLE_STRENGTH_CALM, RIPPLE_STRENGTH_CHOPPY, waveChoppiness);
    vec3 ripple =
        normalize(vec3(
            (ripple0.xy * rippleVisibility0 + ripple1.xy * rippleVisibility1) * rippleStrength,
            mix(1.0, ripple0.z, rippleVisibility0) * mix(1.0, ripple1.z, rippleVisibility1)));
    float rippleVariance =
        RIPPLE_SLOPE_VARIANCE * rippleStrength * rippleStrength * (2.0 - rippleVisibility0 - rippleVisibility1);
    vec3 n = normalize(toWorld * ripple);
    vec3 t = normalize(tangent - n * dot(tangent, n));
    vec3 b = normalize(cross(n, t));

    // find the scene behind the water, and how deep the water is above it as rendered
    vec2 texSize = textureSize(sampler2D(depthTexture, unfilteredSampler), 0).xy;
    vec2 sceneTexCoords = gl_FragCoord.xy / texSize;
    float depthView = -(eye.view * position).z;
    float sceneDepth = texture(sampler2D(depthTexture, unfilteredSampler), sceneTexCoords).r;
    vec3 scenePosition = depthToPosition(sceneDepth, sceneTexCoords).xyz;
    float sceneDistance = sceneDepth == 0.0 ? SCENE_DISTANCE_MAX : length(scenePosition - position.xyz);
    float sceneBeneath = sceneDepth == 0.0 ? SCENE_DISTANCE_MAX : position.y - scenePosition.y;

    // compute how much foam covers the water - a thin edge wherever the water is shallowest as rendered, which follows
    // the water's edge exactly, foam on waves breaking as the depth cuts them down that trails behind their crests, and
    // crests that come near to folding over. What's behind the water must be close for it to be the edge since what's
    // seen up through a crest is above the water however deep it is.
    vec2 shore = sampleShore(sharedImage0Texture, materialClampToEdge, position.xz, waterSettings[1]);
    float foamEdge = 1.0 - smoothstep(0.0, FOAM_DEPTH, sceneBeneath);
    foamEdge *= 1.0 - smoothstep(FOAM_EDGE_DISTANCE * 0.5, FOAM_EDGE_DISTANCE, sceneDistance);
    float foamBore = smoothstep(0.0, 0.5, breaking) * computeBoreFoam(shore.y, shoreWave, FOAM_BORE_TRAIL);
    float foamCrest = smoothstep(FOAM_CREST_START, 1.0, crest);
    float foamCoverage = max(max(foamEdge, foamBore), foamCrest);

    // break foam up into lace with noise that drifts with the waves, thinning it out with distance
    vec2 foamCoords = waveCoords / FOAM_NOISE_SIZE + vec2(FOAM_NOISE_PERIOD * wavePhase, 0.0);
    float foamNoise =
        noise(foamCoords, FOAM_NOISE_PERIOD) * 0.6 +
        noise(foamCoords * 4.0, FOAM_NOISE_PERIOD * 4.0) * 0.4;
    float foam = saturate((foamNoise - 1.0 + foamCoverage) * FOAM_SHARPNESS) * foamCoverage * FOAM_OPACITY;
    foam *= 1.0 - smoothstep(FOAM_DISTANCE * 0.5, FOAM_DISTANCE, distance);

    // compute roughness with specular anti-aliasing (Tokuyoshi & Kaplanyan 2019), foam being rougher than water
    float roughness = mix(material.r, FOAM_ROUGHNESS, foam);
    vec3 du = dFdx(n);
    vec3 dv = dFdy(n);
    float variance = SAA_VARIANCE * (dot(du, du) + dot(dv, dv));
    float roughnessKernal = min(2.0 * variance, SAA_THRESHOLD);
    float roughnessPerceptual = roughness * roughness;
    float roughnessRipples = 2.0 * rippleVariance;
    float roughnessPerceptualSquared =
        clamp(roughnessPerceptual * roughnessPerceptual + roughnessKernal + roughnessRipples, 0.0, 1.0);
    roughness = sqrt(sqrt(roughnessPerceptualSquared));

    // compute remaining material properties
    vec3 scattering = albedo.rgb; // the color that light scattered within the water takes on
    vec3 foamAlbedo = vec3(FOAM_ALBEDO);
    float ambientOcclusion = material.b;
    bool ignoreLightMaps = material2.x != 0.0;
    float anisotropy = clamp(material2.z, -0.99, 0.99);
    float specularScalar = subsurfacePlus.z;
    float refractiveIndex = subsurfacePlus.w;

    // accumulate light and fog
    vec3 v = normalize(eye.center - position.xyz);
    vec3 nUp = gl_FrontFacing ? n : -n; // the surface's normal facing the sky, by which it gathers light from above
    float nDotV = saturate(dot(n, v));
    float f0Root = (1.0 - refractiveIndex) / (1.0 + refractiveIndex);
    vec3 f0 = vec3(f0Root * f0Root); // reflectance when facing the surface, following from its refractive index
    vec3 lightAccumDiffuse = vec3(0.0);
    vec3 lightAccumScattered = vec3(0.0);
    vec3 lightAccumSpecular = vec3(0.0);
    vec3 fogAccum = vec3(0.0);
    for (int i = 0; i < lighting3.lightsCount; ++i)
    {
        // attempt to compute per-light attributes and compensate roughness where applicable
        // NOTE: we can't skip a light via continue here because its fog must still be accumulated below, so instead
        // we leave falloff at zero when the light can't reach this fragment.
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

            // compute diffusion of foam and of light that enters the water to scatter within it, which arrives from
            // above whatever way the surface faces
            vec3 kD = vec3(1.0) - f;
            float lightDownward = saturate(l.y);

            // add to outgoing lightAccums
            vec3 lightScalar = radiance * shadowScalar;
            lightAccumDiffuse += kD * foamAlbedo / PI * lightScalar * nDotL;
            lightAccumScattered += kD * scattering / PI * lightScalar * lightDownward;
            lightAccumSpecular += specular * lightScalar * nDotL;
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

    // compute nearest light map indices among those containing the fragment, as deferred light mapping does
    int lm1 = -1;
    int lm2 = -1;
    float lm1DistanceSquared = FLOAT_MAX;
    float lm2DistanceSquared = FLOAT_MAX;
    if (!ignoreLightMaps)
    {
        for (int i = 0; i < lighting3.lightMapsCount; ++i)
        {
            LightMapStruct lightMap = lightMaps[i];
            if (inBounds(position.xyz, lightMap.min, lightMap.size))
            {
                vec3 delta = lightMap.origin - position.xyz;
                float distanceSquared = dot(delta, delta);
                if (distanceSquared < lm1DistanceSquared)
                {
                    lm2 = lm1;
                    lm1 = i;
                    lm2DistanceSquared = lm1DistanceSquared;
                    lm1DistanceSquared = distanceSquared;
                }
                else if (distanceSquared < lm2DistanceSquared)
                {
                    lm2 = i;
                    lm2DistanceSquared = distanceSquared;
                }
            }
        }
    }

    // use only the inner light map when one contains the other
    if (lm1 != -1 && lm2 != -1)
    {
        vec3 min1 = lightMaps[lm1].min;
        vec3 size1 = lightMaps[lm1].size;
        vec3 min2 = lightMaps[lm2].min;
        vec3 size2 = lightMaps[lm2].size;
        if (contains(min1, size1, min2, size2))
        {
            lm2 = -1;
        }
        else if (contains(min2, size2, min1, size1))
        {
            lm1 = lm2;
            lm2 = -1;
        }
    }

    // compute light mapping terms
    vec3 ambientColor = vec3(0.0);
    float ambientBrightness = 0.0;
    vec3 irradiance = vec3(0.0);
    vec3 environmentFilter = vec3(0.0);
    if (lm1 == -1 && lm2 == -1)
    {
        ambientColor = lighting.lightAmbientColor;
        ambientBrightness = lighting.lightAmbientBrightness;
        irradiance = computeIrradiance(irradianceMap, nUp);
        vec3 r = reflect(-v, n);
        environmentFilter = textureLod(samplerCube(environmentFilterMap, filteredSampler), r, roughness * REFLECTION_LOD_MAX).rgb;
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
        vec3 irradiance1 = computeIrradiance(irradianceMaps[lm1], nUp);
        vec3 irradiance2 = computeIrradiance(irradianceMap, nUp);
        irradiance = mix(irradiance1, irradiance2, ratio);

        // compute blended environment filter
        vec3 r1 = parallaxCorrection(lightMap1, position.xyz, n);
        vec3 r2 = reflect(-v, n);
        float roughness1 = roughnessCorrection(lightMap1, position.xyz, r1, roughness);
        vec3 environmentFilter1 = textureLod(samplerCube(environmentFilterMaps[lm1], filteredSampler), r1, roughness1 * REFLECTION_LOD_MAX).rgb;
        vec3 environmentFilter2 = textureLod(samplerCube(environmentFilterMap, filteredSampler), r2, roughness * REFLECTION_LOD_MAX).rgb;
        environmentFilter = mix(environmentFilter1, environmentFilter2, ratio);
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
        vec3 irradiance1 = computeIrradiance(irradianceMaps[lm1], nUp);
        vec3 irradiance2 = computeIrradiance(irradianceMaps[lm2], nUp);
        irradiance = mix(irradiance1, irradiance2, ratio);

        // compute blended environment filter
        vec3 r1 = parallaxCorrection(lightMap1, position.xyz, n);
        vec3 r2 = parallaxCorrection(lightMap2, position.xyz, n);
        float roughness1 = roughnessCorrection(lightMap1, position.xyz, r1, roughness);
        float roughness2 = roughnessCorrection(lightMap2, position.xyz, r2, roughness);
        vec3 environmentFilter1 = textureLod(samplerCube(environmentFilterMaps[lm1], filteredSampler), r1, roughness1 * REFLECTION_LOD_MAX).rgb;
        vec3 environmentFilter2 = textureLod(samplerCube(environmentFilterMaps[lm2], filteredSampler), r2, roughness2 * REFLECTION_LOD_MAX).rgb;
        environmentFilter = mix(environmentFilter1, environmentFilter2, ratio);
    }

    // compute ambient terms
    float ambientBoostFactor = smoothstep(1.0 - lighting.lightAmbientBoostCutoff, 1.0, 1.0 - roughness);
    float ambientBoost = 1.0 + ambientBoostFactor * lighting.lightAmbientBoostIntensity;
    vec3 ambientDiffuse = ambientColor * ambientBrightness * ambientBoost * ambientOcclusion;
    vec3 ambientSpecular = ambientDiffuse * ambientOcclusion;

    // offset where the scene behind the water is sampled by how far the ripples' slope shifts it by refraction, which
    // grows with the distance through the water, as the eye projects it, except where that would show something in front
    // of the water
    float refractionDistance = min(sceneDistance, REFRACTION_DISTANCE_MAX);
    vec2 refractionShift = (mat3(eye.view) * (normal - n)).xy * (1.0 - refractiveIndex) * refractionDistance;
    vec2 refractionScale = vec2(eye.projection[0][0], eye.projection[1][1]) * 0.5; // from clip space to texture's
    vec2 distortion = refractionShift * refractionScale / (depthView + refractionDistance);
    vec2 sceneTexCoordsDistorted = clamp(sceneTexCoords + distortion, vec2(0.0), vec2(1.0));
    float sceneDepthDistorted = texture(sampler2D(depthTexture, unfilteredSampler), sceneTexCoordsDistorted).r;
    if (sceneDepthDistorted == 0.0 || sceneDepthDistorted > depthView)
    {
        sceneTexCoords = sceneTexCoordsDistorted;
        sceneDepth = sceneDepthDistorted;
        scenePosition = depthToPosition(sceneDepth, sceneTexCoords).xyz;
        sceneDistance = sceneDepth == 0.0 ? SCENE_DISTANCE_MAX : length(scenePosition - position.xyz);
    }
    vec3 scene = texture(sampler2D(colorTexture, filteredSampler), sceneTexCoords).rgb;

    // compute the light scattered within the water
    vec3 scattered = lightAccumScattered + scattering * irradiance * ambientDiffuse;

    // compute color composition
    vec3 color;
    if (gl_FrontFacing)
    {
        // compute light that passes through the water, the scene behind it fading by absorption along the way into
        // what scatters within it
        vec3 transmittance = exp(-ABSORPTION * sceneDistance);
        vec3 transmitted = scene * transmittance + scattered * (1.0 - transmittance);

        // compute how much light the surface reflects specularly, with that which bounces between microfacets more than
        // once added back (Fdez-Aguera 2019)
        vec3 f = fresnelSchlickRoughness(nDotV, f0, roughness);
        vec2 environmentBrdf = texture(sampler2D(brdfTexture, filteredSampler), vec2(nDotV, roughness)).rg;
        vec3 scatterSingle = f * environmentBrdf.x + environmentBrdf.y;
        float scatterRemaining = 1.0 - (environmentBrdf.x + environmentBrdf.y);
        vec3 fAverage = f0 + (1.0 - f0) / 21.0;
        vec3 scatterMultiple = scatterRemaining * scatterSingle * fAverage / (1.0 - scatterRemaining * fAverage);

        // compute diffuse term, foam covering the light that passes through the water
        vec3 kS = scatterSingle + scatterMultiple;
        vec3 kD = 1.0 - kS;
        vec3 diffuseFoam = lightAccumDiffuse + kD * irradiance * foamAlbedo * ambientDiffuse;
        vec3 diffuse = mix(kD * transmitted, diffuseFoam, foam);

        // compute specular term, light that bounced more than once being spread out enough to come from irradiance
        vec3 specular = (environmentFilter * scatterSingle + irradiance * scatterMultiple) * ambientSpecular;

        // compose
        color = diffuse + lightAccumSpecular * specularScalar + specular + fogAccum;
    }
    else
    {
        // seen from beneath, light from above passes through the surface within snell's window, beyond which the
        // surface reflects all of the water back, the light scattered within the water standing in for that reflection
        // since what lies beneath isn't known here
        vec3 f = vec3(1.0);
        vec3 above = vec3(0.0);
        float sinTransmittedSquared = (1.0 - nDotV * nDotV) / (refractiveIndex * refractiveIndex);
        if (sinTransmittedSquared < 1.0)
        {
            // compute reflectance from the angle at which light passes out of the water, and what lies above along
            // it, the sky where nothing was rendered, as the environment map holds it rather than scaled by ambient
            // light as reflections of it are
            float cosTransmitted = sqrt(1.0 - sinTransmittedSquared);
            f = fresnelSchlickRoughness(cosTransmitted, f0, roughness);
            if (sceneDepth == 0.0)
            {
                vec3 refracted = refract(-v, n, 1.0 / refractiveIndex);
                above = textureLod(samplerCube(environmentFilterMap, filteredSampler), refracted, roughness * REFLECTION_LOD_MAX).rgb;
            }
            else above = scene;
        }

        // compose, foam covering the surface
        vec3 diffuseFoam = lightAccumDiffuse + irradiance * foamAlbedo * ambientDiffuse;
        color = mix(above * (1.0 - f) + scattered * f, diffuseFoam, foam) + fogAccum;
    }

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
    depthOut = depthView;
    compositionOut = vec4(color, 1.0);
}

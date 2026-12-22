#version 450 core

// Displaces the water grid, patches of cells at water level fixed in the world that coarsen by levels away from the
// eye, to the water's surface as defined below, morphing each level's odd vertices onto the next coarser
// level's toward the end of its range so that levels meet without seams.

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
const float WAVE_RUN_UP_SKEW = 0.576; // power of a wave's progress that peaks its run-up 0.3 of the way through it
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
float computeShoreWaveProgress(float arrivalTime, vec4 shoreWave)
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
    return exp(-computeShoreWaveProgress(arrivalTime, shoreWave) / trail);
}

// compute the water's surface at a horizontal position of the grid, whose cells there are of the given size, where the
// wave that comes ashore is given by its change of period, its periods, and its phase (see computeShoreWaveProgress)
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
    float progress = max(computeShoreWaveProgress(arrivalTime, shoreWave), 1.0e-4);
    float thetaShore = PI * 0.5 - TAU * progress;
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
    float runUpAngle = TAU * pow(progress, WAVE_RUN_UP_SKEW);
    float runUp = runUpHeight * breaking;
    float runUpRate = runUp * 0.5 * sin(runUpAngle) * runUpAngle * WAVE_RUN_UP_SKEW / progress;
    point.displacement.y += runUp * (0.5 - 0.5 * cos(runUpAngle));
    point.normal.xz += arrivalSlope * runUpRate / periodShore;
    point.breaking = breaking;
    return point;
}

const float GRID_LEVEL_RANGE = 96.0; // distance each grid level reaches in its cells (Constants.Water.GridLevelRange)
const float GRID_MORPH_BEGIN = 0.85; // portion of a level's range where its vertices begin morphing onto the next's

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };

layout(set = 1, binding = 9) uniform texture2D sharedImage0Texture; // shore map (see sampleShore)
layout(set = 1, binding = 12) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 13) uniform texture2D userDefinedImage1Texture;
layout(set = 1, binding = 14) uniform texture2D userDefinedImage2Texture;

layout(set = 3, binding = 0) uniform sampler unfilteredSampler;
layout(set = 3, binding = 1) uniform sampler filteredSampler;
layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;
layout(set = 3, binding = 3) uniform sampler materialRepeatMirrorSampler;
layout(set = 3, binding = 4) uniform sampler materialClampToEdge;
layout(set = 3, binding = 5) uniform sampler materialClampToBorder;

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec2 texCoords2;
layout(location = 3) in vec2 texCoords3;
layout(location = 4) in vec3 normal;
layout(location = 5) in vec3 tangent;
layout(location = 6) in vec4 color;
layout(location = 7) in mat4 model;
layout(location = 11) in vec4 shoreWave; // the shore wave's change of period, its periods, and its phase
layout(location = 12) in vec4 albedo;
layout(location = 13) in vec4 material;
layout(location = 14) in vec4 material2;
layout(location = 15) in vec4 subsurfacePlus;
layout(location = 16) in vec4 waterSettings[2]; // wave angle, height, choppiness, and phase, then shore map bounds
layout(location = 18) in vec4 userDefinedSettings[2];

layout(location = 0) out vec4 positionOut;
layout(location = 1) out vec2 texCoordsOut;
layout(location = 2) out vec3 normalOut;
layout(location = 3) out vec3 tangentOut;
layout(location = 4) flat out vec4 albedoOut;
layout(location = 5) flat out vec4 materialOut;
layout(location = 6) flat out vec4 material2Out;
layout(location = 7) flat out vec4 subsurfacePlusOut;
layout(location = 8) flat out vec4 userDefinedSettingsOut[2];
layout(location = 10) flat out vec4 waterSettingsOut[2];
layout(location = 12) out float crestOut;
layout(location = 13) out float breakingOut;
layout(location = 14) flat out vec4 shoreWaveOut;

void main()
{
    // place the grid vertex at water level, morphing its odd vertices onto the next coarser level's by the end of its
    // level's range so that levels meet without seams, then find how coarse the grid is there
    float levelCellSize = length(model[0].xyz);
    float levelRange = GRID_LEVEL_RANGE * levelCellSize;
    float levelDistance = distance((model * vec4(position, 1.0)).xyz, eye.center);
    float morphBegin = levelRange * GRID_MORPH_BEGIN;
    float morph = clamp((levelDistance - morphBegin) / (levelRange - morphBegin), 0.0, 1.0);
    vec2 cellCoords = position.xz - fract(position.xz * 0.5) * 2.0 * morph;
    vec4 positionWorld = model * vec4(cellCoords.x, 0.0, cellCoords.y, 1.0);
    float cellSize = levelCellSize * (1.0 + morph);

    // find the water's surface there (must match PhysicallyBasedDeferredUnderwater.vert's computeDisplacement)
    WaterPoint water =
        computeWater(
            sharedImage0Texture, materialClampToEdge, waterSettings[1],
            positionWorld.xz, cellSize, waterSettings[0], shoreWave);

    // write out displaced position and outputs, the tangent running along the wave direction to match the ripples
    float waveAngle = waterSettings[0].x;
    vec3 waveTangent = vec3(cos(waveAngle), 0.0, sin(waveAngle));
    positionOut = vec4(positionWorld.xyz + water.displacement, 1.0);
    texCoordsOut = positionOut.xz;
    normalOut = normalize(water.normal);
    tangentOut = normalize(waveTangent - normalOut * dot(waveTangent, normalOut));
    albedoOut = albedo;
    materialOut = material;
    material2Out = material2;
    subsurfacePlusOut = subsurfacePlus;
    userDefinedSettingsOut = userDefinedSettings;
    waterSettingsOut = waterSettings;
    crestOut = water.fold;
    breakingOut = water.breaking;
    shoreWaveOut = shoreWave;
    gl_Position = eye.viewProjection * positionOut;
}

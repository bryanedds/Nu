// The water's surface, shared by PhysicallyBasedForwardWater.vert, PhysicallyBasedForwardWater.frag, and
// PhysicallyBasedDeferredUnderwater.frag so that they agree on it.
//
// The surface is one fixed set of Gerstner waves whose heights follow an ocean spectrum whose significant height is
// the wave height and whose peak frequency follows from it as a fully developed sea's does, rising with choppiness.
// Since only the waves' heights change with the wave height and choppiness, the water changes smoothly as they do,
// waves rising and settling in place rather than changing their lengths. Each wave answers
// to the depth beneath it. Out at sea it travels toward the wave direction as deep water's waves do. Toward shore it
// takes its phase from when waves arrive from deep water, so that its crests bend to face the shore and bunch up as
// the water shallows, it grows by Green's law, and it is cut down to what the depth can hold, breaking into foam
// where it is, so that none are left at the waterline. The waves' frequencies are whole multiples of the wave cycle so
// that their motion repeats seamlessly, and waves fade where the grid is too coarse to carry them.

const float PI = 3.141592654;
const float TAU = 6.28318530718;
const float GRAVITY = 9.81; // acceleration of gravity that waves travel by (Constants.Water.Gravity)
const float WAVE_CYCLE = 256.0; // seconds over which waves repeat (Constants.Water.WaveCycle)
const int WAVES_COUNT = 16;
const float WAVE_FREQUENCY_PER_ROOT_HEIGHT = 1.26; // peak frequency in radians per second of a sea a meter high
const float WAVE_FREQUENCY_CHOPPY = 1.8; // how much choppiness raises the peak frequency, steepening the waves
const float WAVE_LENGTH_MIN = 1.0; // shortest peak wavelength, keeping calm water from rippling too finely
const float WAVE_FREQUENCY_MAX = sqrt(GRAVITY * TAU / WAVE_LENGTH_MIN); // the peak frequency of the shortest waves
const float WAVE_SPREAD = 0.7; // how far in radians waves may turn from the wave direction
const float WAVE_SHORE_SPREAD = 0.1; // spread in log frequency about the peak of the waves that come ashore
const float WAVE_SHORE_PERIOD_MIN = 8.0; // shortest period in seconds of the swell that comes ashore
const float WAVE_SHARPNESS_MAX = 1.0; // most that a wave's crest sharpens, keeping its sway within its height
const float WAVE_GREEN_MAX = 1.6; // most that a wave grows as it shoals
const float WAVE_BREAKING = 0.78; // ratio of height to depth at which waves break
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

// compute each wave's share of the wave height where waves come ashore, gathered about the peak frequency so that,
// as the shorter waves have broken further out, the swell comes ashore one wave at a time at a regular interval, no
// more often than swell from afar does however low the waves, the shares' squares summing to an eighth as at sea
void computeShoreWaveWeights(float frequencyPeak, out float weights[WAVES_COUNT])
{
    float frequencyShore = min(frequencyPeak, TAU / WAVE_SHORE_PERIOD_MIN);
    float weightsSquared = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        float spread = log(WAVE_FREQUENCIES[i] / frequencyShore) / WAVE_SHORE_SPREAD;
        weights[i] = exp(-spread * spread);
        weightsSquared += weights[i] * weights[i];
    }
    float normalizing = weightsSquared > 0.0 ? sqrt(0.125 / weightsSquared) : 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i) weights[i] *= normalizing;
}

// compute how much foam trails behind the crests of breaking waves where they arrive at a time, fading over a fraction
// of each wave's period after its crest passes, each wave adding to it by its share of the energy of the waves that
// come ashore
float computeBoreFoam(float arrivalTime, vec4 waveSettings, float trail)
{
    float waveTime = waveSettings.w * WAVE_CYCLE;
    float weights[WAVES_COUNT];
    computeShoreWaveWeights(computeWaveFrequencyPeak(waveSettings.y, waveSettings.z), weights);
    float foam = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        float theta = WAVE_FREQUENCIES[i] * (arrivalTime - waveTime) + WAVE_PHASES[i];
        float progress = fract((PI * 0.5 - theta) / TAU);
        foam += weights[i] * weights[i] * 8.0 * exp(-progress / trail);
    }
    return foam;
}

// compute the water's surface at a horizontal position of the grid, whose cells there are of the given size
WaterPoint computeWater(
    texture2D shoreTexture, sampler shoreSampler, vec4 shoreBounds,
    vec2 positionHorizontal, float cellSize, vec4 waveSettings)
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

    // find each wave's frequency and amplitude as the water carries it at sea and as it comes ashore, growing as it
    // shoals, and the waves' significant height there, which doesn't depend on how much of them the grid carries
    float frequencyPeak = computeWaveFrequencyPeak(waveHeight, waveChoppiness);
    float weights[WAVES_COUNT];
    computeWaveWeights(frequencyPeak, weights);
    float weightsShore[WAVES_COUNT];
    computeShoreWaveWeights(frequencyPeak, weightsShore);
    float amplitudes[WAVES_COUNT];
    float amplitudesShore[WAVES_COUNT];
    float amplitudesSquared = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        float frequency = WAVE_FREQUENCIES[i];
        float wavelength = TAU * GRAVITY / (frequency * frequency);
        float shoaling = wavelength * 0.5 / max(depth, 1.0e-3);
        float green = clamp(pow(shoaling, 0.25), 1.0, WAVE_GREEN_MAX);
        float wavelengthShore = TAU / max(frequency * arrivalSlopeLength, frequency * frequency / GRAVITY);
        float wavelengthCarried = mix(wavelength, wavelengthShore, shoring);
        float carrying = smoothstep(GRID_WAVE_CELLS_MIN, GRID_WAVE_CELLS_MIN * 2.0, wavelengthCarried / cellSize);
        float amplitude = waveHeight * weights[i] * green;
        float amplitudeShore = waveHeight * weightsShore[i] * green;
        amplitudes[i] = amplitude * carrying;
        amplitudesShore[i] = amplitudeShore * carrying;
        amplitudesSquared += mix(amplitude * amplitude, amplitudeShore * amplitudeShore, shoring);
    }

    // cut the waves down to what the depth can hold, which leaves none past the waterline, sharpening them as they
    // break, and remove them where they never arrive
    float heightSignificant = 4.0 * sqrt(amplitudesSquared * 0.5);
    float holding = depth > 0.0 ? min(WAVE_BREAKING * depth / max(heightSignificant, 1.0e-4), 1.0) : 0.0;
    float breaking = depth > 0.0 ? (1.0 - holding) * reaching : 0.0;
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
        // compute the wave's amplitude at sea and ashore and its sharpness, the latter from its amplitude at sea
        float frequency = WAVE_FREQUENCIES[i];
        float wavenumber = frequency * frequency / GRAVITY;
        float amplitude = amplitudes[i] * holding;
        float amplitudeShore = amplitudesShore[i] * holding;
        float waFull = wavenumber * waveHeight * weights[i];
        float sharpness = waFull > 0.0 ? min(choppiness / (waFull * float(WAVES_COUNT)), WAVE_SHARPNESS_MAX) : 0.0;

        // compute the wave's phase at sea, traveling toward the wave direction turned by the wave's spread
        float spread = WAVE_SPREAD * mix(0.6, 1.4, float(i) / float(WAVES_COUNT - 1));
        float angle = waveAngle + WAVE_TURNS[i] * spread;
        vec2 direction = vec2(cos(angle), sin(angle));
        float theta = wavenumber * dot(direction, positionHorizontal) - frequency * waveTime + WAVE_PHASES[i];

        // compute the wave's phase toward shore, from when it arrives there, traveling shoreward
        float thetaShore = frequency * (arrivalTime - waveTime) + WAVE_PHASES[i];
        float wavenumberShore = max(frequency * arrivalSlopeLength, wavenumber);

        // add the wave at sea and toward shore, blended by how much it takes its phase from the shore
        float weightSea = amplitude * (1.0 - shoring);
        float weightShore = amplitudeShore * shoring;
        float sinTheta = sin(theta);
        float cosTheta = cos(theta);
        float sinThetaShore = sin(thetaShore);
        float cosThetaShore = cos(thetaShore);
        float sharpnessShore = sharpness * wavenumber / wavenumberShore;
        point.displacement.xz += direction * sharpness * weightSea * cosTheta;
        point.displacement.xz += shoreward * sharpnessShore * weightShore * cosThetaShore;
        point.displacement.y += weightSea * sinTheta + weightShore * sinThetaShore;
        point.normal.xz -= direction * wavenumber * weightSea * cosTheta;
        point.normal.xz -= shoreward * wavenumberShore * weightShore * cosThetaShore;
        point.normal.y -= sharpness * wavenumber * weightSea * sinTheta;
        point.normal.y -= sharpnessShore * wavenumberShore * weightShore * sinThetaShore;
        point.fold += sharpness * wavenumber * weightSea * sinTheta;
        point.fold += sharpnessShore * wavenumberShore * weightShore * sinThetaShore;
    }
    point.breaking = breaking;
    return point;
}

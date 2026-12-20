#version 450 core

// Shades the scene as seen from beneath water, fading each surface by absorption over the distance its light travels
// through the water to the eye into the light that scatters within the water, which dims with the eye's depth as the
// light from above is absorbed on its way down. Only pixels whose view begins beneath the water's surface, where the
// near plane lies below the waves, are shaded so, letting the eye be partly submerged.

const float SCENE_DISTANCE_MAX = 10000.0; // distance through water to the scene assumed where there's nothing behind it
// absorption, which PhysicallyBasedForwardWater.frag shares, so it must match it
const vec3 ABSORPTION = vec3(0.45, 0.06, 0.03); // fraction of red, green, and blue light absorbed per meter of water
const float GRID_CELL_SIZE = 0.5; // edge length of the water grid's finest cells (Constants.Water.GridCellSize)

// waves, which PhysicallyBasedForwardWater.vert displaces the water by, so these must match it
const float PI = 3.141592654;
const float TAU = 6.28318530718;
const float GRAVITY = 9.81;
const float WAVE_CYCLE = 256.0; // seconds over which waves repeat (must match Constants.Water.WaveCycle)
const int WAVES_COUNT = 8;
const float WAVE_LENGTH_MIN = 1.0; // shortest dominant wavelength, keeping calm water from rippling too finely
const float WAVE_STEEPNESS_CALM = 1.0 / 40.0; // ratio of height to wavelength of rolling, unchoppy waves
const float WAVE_STEEPNESS_CHOPPY = 1.0 / 12.0; // ratio of height to wavelength of the choppiest waves
const float WAVE_SPREAD = 0.7; // how far in radians waves may turn from the wave direction
const float WAVE_SHOALING = 0.5; // fraction of a wavelength of depth beneath which waves shrink toward shore
const float GRID_LEVEL_RANGE = 96.0; // distance each grid level reaches in its cells (Constants.Water.GridLevelRange)
const float GRID_MORPH_BEGIN = 0.85; // portion of a level's range where its vertices begin morphing onto the next's
const float GRID_WAVE_CELLS_MIN = 4.0; // cells across a wavelength beneath which the grid can't carry a wave
const float GRID_SWASH_STEP_CELLS_MIN = 2.0; // cells across a bore's step's front beneath which the grid can't carry it
const float SHORE_DEPTH_DEEP = 1000.0; // depth assumed where there's no shore map
const float SHORE_SLOPE_SPAN = 2.0; // distance either side of a point over which the bed's slope is found
const float SHORE_DISTANCE_MAX = 256.0; // distance from shore assumed far out (Constants.Water.ShoreDistanceMax)

// washes, which PhysicallyBasedForwardWater.vert and .frag share, so these must match them
const float SWASH_COUNT = 32.0; // times the water washes up the beach per wave cycle
const float SWASH_RISE = 0.55; // fraction of each wash over which its bore rises from offshore to its peak up the beach
const float SWASH_LEAD = 0.125; // fraction of a wash before each bore rises over which its foam forms offshore
const float SWASH_FORMING = 0.3; // fraction of a wash over which each bore's foam widens to its full trail
const float SWASH_BRAKING = 0.31; // fraction of its rise over which each bore brakes evenly to a stop at its peak
const float SWASH_DEPTH = 2.08; // depth where each bore begins, as a fraction of the height it washes up to
const float SWASH_DRAWDOWN = 0.6; // depth the water slides back down to, as a fraction of the height it washes up to
const float SWASH_HEIGHT = 0.1; // how high the water washes up the beach, growing with wave height
const float SWASH_HEIGHT_PER_HEIGHT = 1.25; // how much the height of the water's washing grows per meter of wave height
const float SWASH_TRAIL = 2.0; // distance out from shore over which washes fade, growing with wave height
const float SWASH_TRAIL_PER_HEIGHT = 3.0; // growth of the distance over which washes fade per meter of wave height
const float SWASH_SHELF_SLOPE = 0.05; // slope added to the bed when placing bores, steadying them over shelves
const float SWASH_STEP = 0.4; // height of the water raised behind each bore's front, as a fraction of its height
const float SWASH_STEP_FRONT = 1.0; // distance over which each bore's step rises, growing with wave height
const float SWASH_STEP_FRONT_PER_HEIGHT = 3.0; // growth of the step's front per meter of wave height
const float SWASH_FOAM_FRONT = 1.5; // distance over which each bore's foam rises at its front
const float SWASH_FOAM_SPREAD = 2.0; // distance each bore's foam trails behind it, growing with wave height
const float SWASH_FOAM_SPREAD_PER_HEIGHT = 3.0; // growth of how far each bore's foam trails per meter of wave height
const float SWASH_FOAM_THIN = 0.15; // fraction of its full distance that each bore's foam trails as it first forms
const float SWASH_STAGGER_LENGTH = 23.0; // how quickly washes fall out of step
const float SWASH_TONGUE_STAGGER = 0.08; // fraction of a wash by which its tongues lead or lag one another
const float SWASH_TONGUE_SIZE = 6.0; // size in meters of the tongues that washes arrive in
const float SWASH_TONGUE_PERIOD = 4096.0; // tongues after which the pattern of tongues repeats

const float WAVE_LENGTH_RATIOS[WAVES_COUNT] = float[WAVES_COUNT](1.0, 0.71, 0.53, 0.37, 0.27, 0.19, 0.14, 0.1);
const float WAVE_TURNS[WAVES_COUNT] = float[WAVES_COUNT](0.0, 0.62, -0.48, 0.91, -0.83, 0.27, -0.66, 0.44);
const float WAVE_PHASES[WAVES_COUNT] = float[WAVES_COUNT](0.0, 2.3, 4.1, 1.2, 5.6, 3.3, 0.7, 4.9);

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct UnderwaterStruct
{
    vec3 scattering; // the color that light scattered within the water takes on
    float waterLevel;
    vec3 ambientColor;
    float ambientBrightness;
    vec3 lightDownward; // light from global lights, weighted by how directly it heads down
    float reach; // how far above water level waves and washes may displace the water
    vec4 waveSettings; // wave angle, height, choppiness, and phase
    vec4 shoreBounds;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform UnderwaterUniform { UnderwaterStruct underwater; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D compositionTexture;
layout(set = 0, binding = 4) uniform texture2D irradianceMap;
layout(set = 0, binding = 5) uniform texture2D shoreTexture; // R = depth, G = distance from shore

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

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

vec3 nearToPosition(vec2 texCoords)
{
    vec4 positionView = eye.projectionInverse * vec4(texCoords * 2.0 - 1.0, 0.0, 1.0);
    positionView /= positionView.w;
    return (eye.viewInverse * positionView).xyz;
}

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

// hash a point to a pseudo-random value in [0, 1) (must match PhysicallyBasedForwardWater.vert and .frag, whose
// washes share it)
float hash(vec2 p)
{
    vec3 p3 = fract(vec3(p.xyx) * 0.1031);
    p3 += dot(p3, p3.yzx + 33.33);
    return fract((p3.x + p3.y) * p3.z);
}

// smooth value noise in [0, 1) that repeats along x after a period of whole cells (must match
// PhysicallyBasedForwardWater.vert and .frag, whose washes share it)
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

// sample the shore map at a horizontal position, finding deep water far from shore where there's none
vec2 sampleShore(vec2 positionHorizontal, vec4 shoreBounds)
{
    vec2 shoreDeep = vec2(SHORE_DEPTH_DEEP, SHORE_DISTANCE_MAX);
    if (shoreBounds.z <= 0.0 || shoreBounds.w <= 0.0) return shoreDeep;
    vec2 shoreTexCoords = (positionHorizontal - shoreBounds.xy) / shoreBounds.zw;
    if (any(lessThan(shoreTexCoords, vec2(0.0)))) return shoreDeep;
    if (any(greaterThan(shoreTexCoords, vec2(1.0)))) return shoreDeep;
    return textureLod(sampler2D(shoreTexture, filteredSampler), shoreTexCoords, 0.0).rg;
}

// sample the shore map's depth at a horizontal position clamped into the map, so that the bed's slope found
// near the map's edge doesn't take the deep water assumed beyond it for a drop in the bed
// (must match PhysicallyBasedForwardWater.vert and .frag)
float sampleShoreDepthClamped(vec2 positionHorizontal, vec4 shoreBounds)
{
    if (shoreBounds.z <= 0.0 || shoreBounds.w <= 0.0) return SHORE_DEPTH_DEEP;
    vec2 shoreTexCoords = (positionHorizontal - shoreBounds.xy) / shoreBounds.zw;
    return textureLod(sampler2D(shoreTexture, filteredSampler), clamp(shoreTexCoords, vec2(0.0), vec2(1.0)), 0.0).r;
}

// find how far through its wash the water is at a horizontal position, washes arriving out of step along shore and
// their fronts arriving in tongues that run furthest up the beach where they arrive first
// (must match PhysicallyBasedForwardWater.vert and .frag)
float computeSwashProgress(vec2 positionHorizontal, float wavePhase)
{
    vec2 tongueCoords = positionHorizontal / SWASH_TONGUE_SIZE;
    float tongue =
        noise(tongueCoords, SWASH_TONGUE_PERIOD) * 0.65 +
        noise(tongueCoords * 2.7, SWASH_TONGUE_PERIOD) * 0.35;
    float swashStagger =
        sin(positionHorizontal.x / SWASH_STAGGER_LENGTH) * 0.5 +
        sin(positionHorizontal.y / (SWASH_STAGGER_LENGTH * 1.37)) * 0.5 +
        (tongue - 0.5) * 2.0 * SWASH_TONGUE_STAGGER;
    return fract(SWASH_COUNT * wavePhase + swashStagger);
}

// find the level of the water near shore as a fraction of the height it washes up to, and how much foam a wash
// brings there. Each wash's bore is a level that rises steadily from offshore, past where the water rests and on up
// the beach, braking evenly to its peak, while the water from the last wash slides back down, until the bore
// overtakes it and carries the water's edge up the beach. As levels rather than distances from shore, they move
// through the water and up the beach alike. Each bore raises a step of water behind its front as it rolls in from
// offshore, fading as it nears its peak. Its foam rides its front, trailing behind it, then rides the water's edge
// as it slides back, thinning as it goes, the two foams sharing one shape so that one hands over to the other
// unseen. Returns the level, the foam left by the water sliding back, the bore's foam, and the height of the
// bore's step (must match PhysicallyBasedForwardWater.vert and .frag)
vec4 computeSwash(float shoreDistance, float shoreDepth, float shoreSlope, float swashProgress, float waveHeight)
{
    // find the depth that fronts are placed by - the bed's depth plus a slight slope out from shore so that fronts
    // cross flat shelves steadily rather than sweeping across them at once while lining up with the water's edge on
    // shore - and how steeply it falls away, so that distances behind fronts can be measured from depths beneath them,
    // making the water and foam behind them as wide over steep beds as over flat ones
    float height = SWASH_HEIGHT + waveHeight * SWASH_HEIGHT_PER_HEIGHT;
    float trail = SWASH_TRAIL + waveHeight * SWASH_TRAIL_PER_HEIGHT;
    float spread = SWASH_FOAM_SPREAD + waveHeight * SWASH_FOAM_SPREAD_PER_HEIGHT;
    float stepFront = SWASH_STEP_FRONT + waveHeight * SWASH_STEP_FRONT_PER_HEIGHT;
    float shallows = exp(-shoreDistance / trail);
    float placingDepth = shoreDepth + shoreDistance * SWASH_SHELF_SLOPE;
    float placingSlope = max(shoreSlope + SWASH_SHELF_SLOPE, 0.01);

    // compute the level of the water sliding back down from the last wash's peak, and the foam riding its edge
    float slide = fract(swashProgress - SWASH_RISE);
    float level = mix(-SWASH_DRAWDOWN, 1.0, 0.5 + 0.5 * cos(slide * PI));
    float slideBehind = (placingDepth + level * height) / placingSlope; // distance behind the water's edge
    float slideFoam =
        (1.0 - slide) *
        smoothstep(-SWASH_FOAM_FRONT, 0.0, slideBehind) *
        exp(-max(slideBehind, 0.0) / spread);

    // compute the level of this wash's bore as it rises, overtaking the water sliding back, the step of water it raises
    // behind its front, and its foam, the bore rolling in from a little before it rises so that its foam forms
    // offshore as a thin line at full strength, then widens as it rolls in
    float step = 0.0;
    float boreFoam = 0.0;
    float behindDistance = SHORE_DISTANCE_MAX;
    float rise = (swashProgress < 1.0 - SWASH_LEAD ? swashProgress : swashProgress - 1.0) / SWASH_RISE;
    if (rise < 1.0)
    {
        // rise steadily, then brake evenly to a stop at the peak like water running out of momentum up a slope
        float braking = max(rise - 1.0 + SWASH_BRAKING, 0.0);
        float rising = (rise - 0.5 * braking * braking / SWASH_BRAKING) / (1.0 - 0.5 * SWASH_BRAKING);
        float bore = mix(-SWASH_DEPTH, 1.0, rising);
        float leadStart = -SWASH_LEAD / SWASH_RISE;
        float appearing = smoothstep(leadStart, leadStart + 0.03 / SWASH_RISE, rise);
        float forming = smoothstep(leadStart, leadStart + SWASH_FORMING / SWASH_RISE, rise);
        behindDistance = (placingDepth + bore * height) / placingSlope;
        step =
            SWASH_STEP * forming * (1.0 - smoothstep(0.7, 1.0, rise)) *
            smoothstep(0.0, stepFront, behindDistance) *
            exp(-max(behindDistance, 0.0) / spread);
        boreFoam =
            appearing *
            smoothstep(-SWASH_FOAM_FRONT, 0.0, behindDistance) *
            exp(-max(behindDistance, 0.0) / (spread * mix(SWASH_FOAM_THIN, 1.0, forming)));
        level = max(level, bore);
    }
    return vec4(level * shallows, slideFoam, boreFoam, step);
}

// compute how the water's vertex shader displaces the point of its finest grid at a horizontal position (must match
// PhysicallyBasedForwardWater.vert)
vec3 computeDisplacement(vec2 positionHorizontal)
{
    // extract wave settings
    float waveAngle = underwater.waveSettings.x;
    float waveHeight = underwater.waveSettings.y;
    float waveChoppiness = underwater.waveSettings.z;
    float waveTime = underwater.waveSettings.w * WAVE_CYCLE;

    // compute the dominant wavelength, waves being steeper the choppier they are
    float steepness = mix(WAVE_STEEPNESS_CALM, WAVE_STEEPNESS_CHOPPY, waveChoppiness);
    float waveLength = max(waveHeight / steepness, WAVE_LENGTH_MIN);

    // find how deep the water is beneath the point
    vec2 shore = sampleShore(positionHorizontal, underwater.shoreBounds);
    float depth = shore.r;
    float shoreDistance = shore.g;

    // weigh each wave by its length so that waves share one steepness, normalizing so that the largest waves reach
    // the wave height from trough to crest
    float weightsTotal = 0.0;
    for (int i = 0; i < WAVES_COUNT; ++i) weightsTotal += WAVE_LENGTH_RATIOS[i];

    // sum the waves' displacements
    vec3 displacement = vec3(0.0);
    for (int i = 0; i < WAVES_COUNT; ++i)
    {
        // quantize the wave's frequency to a whole multiple of the wave cycle, deriving its wavenumber from it
        float lengthNominal = waveLength * WAVE_LENGTH_RATIOS[i];
        float frequencyNominal = sqrt(GRAVITY * TAU / lengthNominal);
        float frequency = max(round(frequencyNominal * WAVE_CYCLE / TAU), 1.0) * TAU / WAVE_CYCLE;
        float wavenumber = frequency * frequency / GRAVITY;
        float lengthQuantized = TAU / wavenumber;

        // compute the wave's sharpness and amplitude as the finest grid carries it
        float amplitudeFull = waveHeight * 0.5 * WAVE_LENGTH_RATIOS[i] / weightsTotal;
        float waFull = wavenumber * amplitudeFull;
        float q = waFull > 0.0 ? waveChoppiness / (waFull * float(WAVES_COUNT)) : 0.0;
        float shoaling = clamp(depth / (lengthQuantized * WAVE_SHOALING), 0.0, 1.0);
        float carrying = smoothstep(GRID_WAVE_CELLS_MIN, GRID_WAVE_CELLS_MIN * 2.0, lengthQuantized / GRID_CELL_SIZE);
        float amplitude = amplitudeFull * shoaling * carrying;

        // compute the gerstner displacement
        float angle = waveAngle + WAVE_TURNS[i] * WAVE_SPREAD;
        vec2 direction = vec2(cos(angle), sin(angle));
        float theta = wavenumber * dot(direction, positionHorizontal) - frequency * waveTime + WAVE_PHASES[i];
        displacement.xz += q * amplitude * direction * cos(theta);
        displacement.y += amplitude * sin(theta);
    }

    // wash the water up the beach and back near shore, flattening each bore's step where the grid is too coarse to
    // carry its front
    float swashHeight = SWASH_HEIGHT + waveHeight * SWASH_HEIGHT_PER_HEIGHT;
    float swashProgress = computeSwashProgress(positionHorizontal, underwater.waveSettings.w);
    float shoreSlope =
        length(vec2(
            sampleShoreDepthClamped(positionHorizontal + vec2(SHORE_SLOPE_SPAN, 0.0), underwater.shoreBounds) -
            sampleShoreDepthClamped(positionHorizontal - vec2(SHORE_SLOPE_SPAN, 0.0), underwater.shoreBounds),
            sampleShoreDepthClamped(positionHorizontal + vec2(0.0, SHORE_SLOPE_SPAN), underwater.shoreBounds) -
            sampleShoreDepthClamped(positionHorizontal - vec2(0.0, SHORE_SLOPE_SPAN), underwater.shoreBounds))) /
        (2.0 * SHORE_SLOPE_SPAN);
    vec4 swash = computeSwash(shoreDistance, depth, shoreSlope, swashProgress, waveHeight);
    float stepFront = SWASH_STEP_FRONT + waveHeight * SWASH_STEP_FRONT_PER_HEIGHT;
    float stepCarrying =
        smoothstep(GRID_SWASH_STEP_CELLS_MIN, GRID_SWASH_STEP_CELLS_MIN * 2.0, stepFront / GRID_CELL_SIZE);
    displacement.y +=
        (swash.x + swash.w * stepCarrying) * swashHeight *
        (1.0 - smoothstep(swashHeight * 2.0, swashHeight * 3.0, -depth));
    return displacement;
}

// compute the height of the water's surface at a horizontal position as its finest grid draws it, interpolating
// across the grid's triangle displaced over the position as the rasterizer does, since the waves between its vertices
// differ from the drawn surface by enough to show along the near plane
float computeSurfaceHeight(vec2 positionHorizontal)
{
    // find the grid point displaced to the position, stepping back along the waves' horizontal displacement
    vec2 grid = positionHorizontal;
    for (int i = 0; i < 2; ++i) grid = positionHorizontal - computeDisplacement(grid).xz;

    // find the corners of the grid's triangle about it, each cell being split from its (1, 0) corner to its (0, 1)
    // corner as the water mesh winds it
    vec2 cell = floor(grid / GRID_CELL_SIZE);
    vec2 local = grid / GRID_CELL_SIZE - cell;
    vec2 cornerA = (cell + vec2(1.0, 0.0)) * GRID_CELL_SIZE;
    vec2 cornerB = (cell + vec2(0.0, 1.0)) * GRID_CELL_SIZE;
    vec2 cornerC = (cell + (local.x + local.y <= 1.0 ? vec2(0.0) : vec2(1.0))) * GRID_CELL_SIZE;

    // displace the corners as the water's vertex shader does
    vec3 a = vec3(cornerA.x, 0.0, cornerA.y) + computeDisplacement(cornerA);
    vec3 b = vec3(cornerB.x, 0.0, cornerB.y) + computeDisplacement(cornerB);
    vec3 c = vec3(cornerC.x, 0.0, cornerC.y) + computeDisplacement(cornerC);

    // interpolate the corners' heights by the position's barycentric coordinates within the displaced triangle
    vec2 ab = b.xz - a.xz;
    vec2 ac = c.xz - a.xz;
    vec2 ap = positionHorizontal - a.xz;
    float determinant = ab.x * ac.y - ac.x * ab.y;
    if (abs(determinant) < 1e-8) return underwater.waterLevel + a.y;
    float weightB = (ap.x * ac.y - ac.x * ap.y) / determinant;
    float weightC = (ab.x * ap.y - ap.x * ab.y) / determinant;
    return underwater.waterLevel + a.y + (b.y - a.y) * weightB + (c.y - a.y) * weightC;
}

void main()
{
    // find whether the view of this pixel begins beneath the water, where the near plane lies below the surface as
    // its grid draws it, and otherwise leave the scene as it is
    vec4 composition = texture(sampler2D(compositionTexture, unfilteredSampler), texCoords);
    vec3 positionNear = nearToPosition(texCoords);
    bool beneath = positionNear.y < underwater.waterLevel - underwater.reach;
    if (!beneath && positionNear.y < underwater.waterLevel + underwater.reach)
        beneath = positionNear.y < computeSurfaceHeight(positionNear.xz);
    if (!beneath)
    {
        frag = composition;
        return;
    }

    // find the distance through the water from the eye to the scene, which the water's surface caps where it's seen
    // from beneath
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    float distance = depth == 0.0 ? SCENE_DISTANCE_MAX : length(depthToPosition(depth, texCoords).xyz - eye.center);

    // compute the light scattered within the water as the water shades it from above, dimmed by absorption on its way
    // down to the eye's depth
    vec3 irradiance = computeIrradiance(irradianceMap, vec3(0.0, 1.0, 0.0));
    vec3 ambient = underwater.ambientColor * underwater.ambientBrightness;
    vec3 light = irradiance * ambient + underwater.lightDownward / PI;
    float eyeDepth = max(underwater.waterLevel - eye.center.y, 0.0);
    vec3 scattered = underwater.scattering * light * exp(-ABSORPTION * eyeDepth);

    // fade the scene by absorption over its distance into what scatters within the water
    vec3 transmittance = exp(-ABSORPTION * distance);
    frag = vec4(composition.rgb * transmittance + scattered * (1.0 - transmittance), composition.a);
}

#version 450 core

// Renders the clouds at a fraction of the screen's resolution for PhysicallyBasedDeferredAtmosphere.frag to upsample
// and composite where they lie along each view ray. Writes the light the clouds scatter toward the eye and their
// transmittance to the first target and their transmittance-weighted distance in kilometers to the second. The clouds
// are marched to the ground or the top of the atmosphere without regard to the scene since they're far beyond nearly
// all of it, leaving the composite to discard clouds that lie beyond the scene.

const float PI = 3.14159265359;
// Must match Constants.Render.AtmosphereTransmittanceResolution.
const vec2 TRANSMITTANCE_RESOLUTION = vec2(256.0, 64.0);
// Must match Constants.Render.AtmosphereMultiScatteringResolution.
const vec2 MULTI_SCATTERING_RESOLUTION = vec2(32.0, 32.0);
const float EYE_ALTITUDE_MIN = 0.0001; // keeps the eye above the ground, in kilometers
const int CLOUD_STEPS_MIN = 64;
const int CLOUD_STEPS_MAX = 128;
const float CLOUD_STEP_LENGTH = 0.25; // in kilometers, preferred where steps are between their min and max
const int CLOUD_LIGHT_STEPS = 6;
const float CLOUD_LIGHT_STEP_FIRST = 0.06; // in kilometers, each following step being longer by CLOUD_LIGHT_STEP_GROWTH
const float CLOUD_LIGHT_STEP_GROWTH = 1.9;
const float CLOUD_DETAIL_FREQUENCY = 6.0; // relative to the shape noise's frequency
const float CLOUD_DETAIL_EROSION = 0.45;
const float CLOUD_DISTANCE_MAX = 80.0; // in kilometers, beyond which clouds fade out
const float LIGHTNING_GLOW = 0.3; // portion of a lightning strike's brightness that lights the clouds around it
const float LIGHTNING_GLOW_RADIUS = 1.0; // in kilometers within which the glow falls off slower than inverse-square
const float LIGHTNING_REACH = 6.0; // in kilometers from a strike beyond which its glow isn't computed
const float LIGHTNING_REACH_FADE = 0.6; // portion of the reach beyond which the glow fades out
const float LIGHTNING_SOURCE_LAYER = 0.25; // portion up the cloud layer where a strike's flash lights it from within
const int LIGHTNING_LIGHT_STEPS = 7;
const int LIGHTNING_LIGHT_STEPS_DETAILED = 3; // nearest steps toward the flash that sample the clouds' detail
const float LIGHTNING_LIGHT_STEP_FIRST = 0.04; // in kilometers, each following step longer by the growth
const float LIGHTNING_LIGHT_STEP_GROWTH = 1.8;
const float LIGHTNING_OCTAVE_ATTENUATION = 0.25; // how much less each scattering octave is shadowed, lower is starker
// An artistic rather than physical term that brightens a cloud's surfaces where the eye sees them edge-on, after the
// glow at the edges of clouds that lightning lights from within or behind.
const float LIGHTNING_RIM = 35.0; // brightness of the rim relative to the flash's light scattered by the cloud
const float LIGHTNING_RIM_POWER = 1.5; // how tightly the rim hugs the edges that the eye sees edge-on
const float LIGHTNING_RIM_ATTENUATION = 0.05; // how much the cloud toward the flash dims the rim, lower glowing deeper
const float LIGHTNING_RIM_RADIUS = 1.0; // in kilometers from the flash over which the rim falls by about two thirds
const float LIGHTNING_RIM_GRADIENT_STEP = 0.05; // in kilometers between samples finding a cloud's surface
const float LIGHTNING_RIM_GRADIENT_MIN = 0.5; // density change per kilometer below which there's no surface to rim
const float LIGHTNING_RIM_GRADIENT_FULL = 4.0; // density change per kilometer above which a surface is fully rimmed

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct AtmosphereStruct
{
    vec3 sunDirection;
    vec3 sunColor;
    float sunBrightness;
    float sunAngularRadius;
    vec3 moonDirection;
    float moonBrightness;
    float moonAngularRadius;
    float skyBrightness;
    float starBrightness;
    float starDensity;
    mat4 starRotation;
    float planetRadius;
    float atmosphereRadius;
    int groundVisible;
    float groundAltitude;
    vec3 groundAlbedo;
    float groundHeight; // in meters, the scene height at which the ground lies
    vec3 rayleighScattering;
    float rayleighScaleHeight;
    float mieScattering;
    float mieAbsorption;
    float mieScaleHeight;
    float mieAsymmetry;
    vec3 ozoneAbsorption;
    float ozoneCenterAltitude;
    float ozoneWidth;
    float aerialPerspectiveDistanceScalar;
    int cloudsEnabled;
    float cloudAmbientBrightness;
    float cloudGroundBounceBrightness;
    float cloudCoverage;
    float cloudDiffusion;
    float cloudDensity;
    float cloudScale;
    float cloudBottom;
    float cloudTop;
    vec3 cloudOffset;
    vec3 lightningPosition;
    vec3 lightningColor;
    float lightningBrightness;
    vec4 distanceFogColor;
    vec4 distanceFogParams; // distance fog's start and finish in meters, density, and type
    vec4 foggingHeight; // fog's base height in meters, falloff, and eye height in meters
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform AtmosphereUniform { AtmosphereStruct atmosphere; };
layout(set = 0, binding = 2) uniform texture2D transmittanceTexture;
layout(set = 0, binding = 3) uniform texture2D multiScatteringTexture;
layout(set = 0, binding = 4) uniform texture3D cloudNoiseTexture;

layout(set = 1, binding = 0) uniform sampler filteredSampler;
layout(set = 1, binding = 1) uniform sampler cloudSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 cloud;
layout(location = 1) out vec4 cloudDistanceOut;

float raySphereFar(vec3 origin, vec3 direction, float radius)
{
    float b = dot(origin, direction);
    float c = dot(origin, origin) - radius * radius;
    float discriminant = b * b - c;
    if (discriminant < 0.0) return -1.0;
    return -b + sqrt(discriminant);
}

float raySphereNear(vec3 origin, vec3 direction, float radius)
{
    float b = dot(origin, direction);
    float c = dot(origin, origin) - radius * radius;
    float discriminant = b * b - c;
    if (discriminant < 0.0) return -1.0;
    return -b - sqrt(discriminant);
}

// NOTE: planet-relative quantities are carried as a ground offset of r^2 - R^2 rather than derived from positions since
// a single-precision position at the planet's radius loses nearly all its precision near the ground.
float rayGroundNear(float b, float groundOffset)
{
    // nearest hit of the ground from above it given dot(origin, direction), in a form free of cancellation
    float discriminant = b * b - groundOffset;
    if (b >= 0.0 || discriminant < 0.0) return -1.0;
    return groundOffset / (-b + sqrt(discriminant));
}

vec3 sampleTransmittance(float radius, float groundOffset, float zenithCos)
{
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    float horizon = sqrt(max(0.0, topRadius * topRadius - groundRadius * groundRadius));
    float rho = sqrt(max(0.0, groundOffset));
    float discriminant = radius * radius * (zenithCos * zenithCos - 1.0) + topRadius * topRadius;
    float distanceToTop = max(0.0, -radius * zenithCos + sqrt(max(discriminant, 0.0)));
    float distanceMin = topRadius - radius;
    float distanceMax = rho + horizon;
    vec2 unit = vec2((distanceToTop - distanceMin) / max(distanceMax - distanceMin, 1e-6), rho / max(horizon, 1e-6));
    vec2 uv = (clamp(unit, 0.0, 1.0) * (TRANSMITTANCE_RESOLUTION - 1.0) + 0.5) / TRANSMITTANCE_RESOLUTION;
    return texture(sampler2D(transmittanceTexture, filteredSampler), uv).rgb;
}

vec3 sampleMultiScattering(float radius, float sunZenithCos)
{
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    vec2 unit = vec2(sunZenithCos * 0.5 + 0.5, (radius - groundRadius) / (topRadius - groundRadius));
    vec2 uv = (clamp(unit, 0.0, 1.0) * (MULTI_SCATTERING_RESOLUTION - 1.0) + 0.5) / MULTI_SCATTERING_RESOLUTION;
    return texture(sampler2D(multiScatteringTexture, filteredSampler), uv).rgb;
}

vec2 raySphere(float b, float offset)
{
    // near and far distances along a ray to a sphere given dot(origin, direction) and |origin|^2 - radius^2, computed
    // without cancellation, with both being negative when the ray misses
    float discriminant = b * b - offset;
    if (discriminant < 0.0) return vec2(-1.0);
    float root = sqrt(discriminant);
    if (b > 0.0)
    {
        float near = -b - root;
        return vec2(near, offset / near);
    }
    float far = max(-b + root, 1e-9);
    return vec2(offset / far, far);
}

float hashCloud(uvec3 v)
{
    v = v * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return float(v.x) * (1.0 / 4294967295.0);
}

float valueNoise(vec3 p)
{
    vec3 cell = floor(p);
    vec3 f = p - cell;
    vec3 u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);
    uvec3 i = uvec3(ivec3(cell));
    float x00 = mix(hashCloud(i), hashCloud(i + uvec3(1, 0, 0)), u.x);
    float x10 = mix(hashCloud(i + uvec3(0, 1, 0)), hashCloud(i + uvec3(1, 1, 0)), u.x);
    float x01 = mix(hashCloud(i + uvec3(0, 0, 1)), hashCloud(i + uvec3(1, 0, 1)), u.x);
    float x11 = mix(hashCloud(i + uvec3(0, 1, 1)), hashCloud(i + uvec3(1, 1, 1)), u.x);
    return mix(mix(x00, x10, u.y), mix(x01, x11, u.y), u.z);
}

float henyeyGreenstein(float cosTheta, float g)
{
    float g2 = g * g;
    return (1.0 - g2) / (4.0 * PI * pow(max(1.0 + g2 - 2.0 * g * cosTheta, 1e-4), 1.5));
}

float remap(float value, float low, float high, float lowNew, float highNew)
{
    return lowNew + (value - low) / (high - low) * (highNew - lowNew);
}

vec4 sampleCloudNoise(vec3 position, float lod)
{
    // sample the 3d noise texture, tiling every unit
    return textureLod(sampler3D(cloudNoiseTexture, cloudSampler), position, lod);
}

float sampleCloudCoverage(vec2 horizontal)
{
    // the coverage varying across the sky with a large-scale noise, slowly enough to be shared by nearby samples
    vec2 drifted = horizontal + atmosphere.cloudOffset.xz;
    float weather = valueNoise(vec3(drifted / (atmosphere.cloudScale * 2.0), 0.5));
    return clamp(atmosphere.cloudCoverage + (weather - 0.5) * 0.4, 0.0, 1.0);
}

float sampleCloudDensity(vec2 horizontal, float altitude, float coverage, float lod, bool detailed)
{
    // the cloud layer's density as a fraction of cloudDensity at a horizontal position and altitude in kilometers,
    // with Perlin-Worley noise for shapes, a large-scale noise varying coverage across the sky, a height profile giving
    // flat bases and rounded tops, and Worley noise eroding the edges, wispy at the bases and billowing above
    float layer = (altitude - atmosphere.cloudBottom) / (atmosphere.cloudTop - atmosphere.cloudBottom);
    if (layer <= 0.0 || layer >= 1.0) return 0.0;
    float profile = smoothstep(0.0, 0.07, layer) * smoothstep(1.0, 0.35, layer);
    vec2 drifted = horizontal + atmosphere.cloudOffset.xz;
    vec3 position = vec3(drifted.x, altitude + atmosphere.cloudOffset.y, drifted.y) / atmosphere.cloudScale;
    vec4 noise = sampleCloudNoise(position, lod);
    float lowFrequencyFbm = noise.g * 0.625 + noise.b * 0.25 + noise.a * 0.125;
    float base = clamp(remap(noise.r, lowFrequencyFbm - 1.0, 1.0, 0.0, 1.0), 0.0, 1.0);
    float shape = clamp(remap(base * profile, 1.0 - coverage, 1.0, 0.0, 1.0), 0.0, 1.0);
    float interior = 0.4 + 0.6 * base; // keeps structure within clouds, even where coverage fills the sky
    if (!detailed || shape <= 0.0) return shape * interior;
    vec4 detailNoise = sampleCloudNoise(position * CLOUD_DETAIL_FREQUENCY, lod + log2(CLOUD_DETAIL_FREQUENCY));
    float detail = detailNoise.g * 0.625 + detailNoise.b * 0.25 + detailNoise.a * 0.125;
    float erosion = mix(1.0 - detail, detail, clamp(layer * 4.0, 0.0, 1.0)) * CLOUD_DETAIL_EROSION;
    return clamp(remap(shape, erosion, 1.0, 0.0, 1.0), 0.0, 1.0) * interior;
}

void computeClouds(
    vec3 origin, vec3 direction, float originB, float originGroundOffset, float distanceLimit, float jitter,
    float pixelHeight, out vec3 cloudRadiance, out float cloudTransmittance, out float cloudDistance)
{
    // start clear
    cloudRadiance = vec3(0.0);
    cloudTransmittance = 1.0;
    cloudDistance = 0.0;
    if (atmosphere.cloudsEnabled == 0 || atmosphere.cloudCoverage <= 0.0) return;

    // find the segment of the ray within the cloud layer's shell
    float groundRadius = atmosphere.planetRadius;
    float bottomOffset = originGroundOffset - atmosphere.cloudBottom * (2.0 * groundRadius + atmosphere.cloudBottom);
    float topOffset = originGroundOffset - atmosphere.cloudTop * (2.0 * groundRadius + atmosphere.cloudTop);
    vec2 bottomHits = raySphere(originB, bottomOffset);
    vec2 topHits = raySphere(originB, topOffset);
    float distanceBegin;
    float distanceEnd;
    if (bottomOffset < 0.0) // below the layer
    {
        distanceBegin = bottomHits.y;
        distanceEnd = topHits.y;
    }
    else if (topOffset < 0.0) // within the layer
    {
        distanceBegin = 0.0;
        distanceEnd = bottomHits.x > 0.0 ? bottomHits.x : topHits.y;
    }
    else // above the layer
    {
        if (topHits.x < 0.0) return;
        distanceBegin = topHits.x;
        distanceEnd = bottomHits.x > 0.0 ? bottomHits.x : topHits.y;
    }
    distanceEnd = min(min(distanceEnd, distanceLimit), CLOUD_DISTANCE_MAX);
    if (distanceEnd <= distanceBegin) return;

    // light the clouds with the sun, or with the moon once the sun is well below the horizon
    vec3 sunIrradiance = atmosphere.sunColor * atmosphere.sunBrightness;
    float moonLit = 0.5 * (1.0 - dot(atmosphere.sunDirection, atmosphere.moonDirection));
    vec3 moonIrradiance = vec3(atmosphere.moonBrightness * moonLit);
    bool sunPrimary = atmosphere.sunDirection.y > -0.1;
    vec3 lightDirection = sunPrimary ? atmosphere.sunDirection : atmosphere.moonDirection;
    vec3 lightIrradiance = sunPrimary ? sunIrradiance : moonIrradiance;
    float lightCos = dot(direction, lightDirection);
    float originLightB = dot(origin, lightDirection);
    vec3 groundBounce =
        atmosphere.groundAlbedo / PI * sunIrradiance * max(atmosphere.sunDirection.y, 0.0) *
        sampleTransmittance(groundRadius, 0.0, atmosphere.sunDirection.y) * 0.5 * atmosphere.cloudGroundBounceBrightness;
    float phases[3];
    for (int k = 0; k < 3; ++k)
    {
        float c = pow(0.5, float(k));
        phases[k] = mix(henyeyGreenstein(lightCos, 0.8 * c), henyeyGreenstein(lightCos, -0.3 * c), 0.3);
    }

    // anchor the clouds in the world rather than to the eye, whose horizontal position the march's origin omits
    vec2 eyeHorizontal = eye.center.xz * 0.001;

    // choose the noise's mip by how much of it a pixel covers at a distance
    float pixelAngle = 2.0 * pixelHeight / abs(eye.projection[1][1]);
    float texelLength = atmosphere.cloudScale / float(textureSize(sampler3D(cloudNoiseTexture, cloudSampler), 0).x);

    // march the segment with steps of a preferred length within limits
    float segmentLength = distanceEnd - distanceBegin;
    int steps = clamp(int(segmentLength / CLOUD_STEP_LENGTH), CLOUD_STEPS_MIN, CLOUD_STEPS_MAX);
    float stepLength = segmentLength / float(steps);
    float distanceSum = 0.0;
    float weightSum = 0.0;
    for (int i = 0; i < steps; ++i)
    {
        // sample density
        float distance = distanceBegin + (float(i) + jitter) * stepLength;
        vec3 position = origin + direction * distance;
        float groundOffset = originGroundOffset + distance * (2.0 * originB + distance);
        float positionRadius = sqrt(groundRadius * groundRadius + groundOffset);
        float altitude = groundOffset / (positionRadius + groundRadius);
        float lod = log2(max(distance * pixelAngle / texelLength, 1.0));
        float fade = 1.0 - smoothstep(CLOUD_DISTANCE_MAX * 0.6, CLOUD_DISTANCE_MAX, distance);
        float coverage = sampleCloudCoverage(position.xz + eyeHorizontal);
        float density = sampleCloudDensity(position.xz + eyeHorizontal, altitude, coverage, lod, true) * fade;
        if (density <= 0.0) continue;
        float extinction = density * atmosphere.cloudDensity;

        // march toward the light for the clouds' shadowing of themselves, with steps growing longer
        float positionLightB = originLightB + distance * lightCos;
        float opticalDepth = 0.0;
        float lightDistance = 0.0;
        float lightStepLength = CLOUD_LIGHT_STEP_FIRST;
        for (int j = 0; j < CLOUD_LIGHT_STEPS; ++j)
        {
            float sampleDistance = lightDistance + lightStepLength * 0.5;
            vec3 lightPosition = position + lightDirection * sampleDistance;
            float lightGroundOffset = groundOffset + sampleDistance * (2.0 * positionLightB + sampleDistance);
            float lightAltitude = lightGroundOffset / (sqrt(groundRadius * groundRadius + lightGroundOffset) + groundRadius);
            float lightDensity = sampleCloudDensity(lightPosition.xz + eyeHorizontal, lightAltitude, coverage, lod + float(j), false);
            opticalDepth += lightDensity * atmosphere.cloudDensity * lightStepLength;
            lightDistance += lightStepLength;
            lightStepLength *= CLOUD_LIGHT_STEP_GROWTH;
        }

        // approximate multiple scattering within the cloud as octaves of attenuated, less directional single
        // scattering, after Wrenninge's 'Oz: The Great and Volumetric' (2013), darkening edges facing away from the
        // light where little light has yet scattered toward the eye, after Schneider's powder effect
        float scattered = 0.0;
        for (int k = 0; k < 3; ++k) scattered += pow(0.5, float(k)) * exp(-opticalDepth * pow(0.4, float(k))) * phases[k];

        // add the light diffusing through thick cloud by many scatterings, which Beer's law alone would extinguish,
        // after the diffusion approximation's transmission through a slab of forward scattering particles
        float diffused = (1.0 - exp(-0.5 * opticalDepth)) / (4.0 * PI * (1.0 + 0.1125 * opticalDepth));
        scattered += diffused * atmosphere.cloudDiffusion;
        float powder = 1.0 - exp(-extinction * 0.1);
        scattered *= mix(1.0, powder, 0.5 * (1.0 - max(lightCos, 0.0)));

        // light arriving at the sample through the atmosphere, plus the sky's ambient light, brighter toward the tops
        vec3 up = position / positionRadius;
        float lightShadow = rayGroundNear(positionLightB, groundOffset) >= 0.0 ? 0.0 : 1.0;
        vec3 lightTransmittance = sampleTransmittance(positionRadius, groundOffset, dot(up, lightDirection)) * lightShadow;
        float layer = (altitude - atmosphere.cloudBottom) / (atmosphere.cloudTop - atmosphere.cloudBottom);
        vec3 ambient =
            (sampleMultiScattering(positionRadius, dot(up, atmosphere.sunDirection)) * sunIrradiance +
             sampleMultiScattering(positionRadius, dot(up, atmosphere.moonDirection)) * moonIrradiance) *
            atmosphere.cloudAmbientBrightness * mix(0.3, 1.0, layer) +
            groundBounce * (1.0 - layer);
        vec3 inScattering = extinction * (lightIrradiance * lightTransmittance * scattered + ambient);

        // add the light of a lightning strike's flash within the clouds above it as a point light, shadowed by the
        // cloud between it and each sample so that it lights the cloud's thin edges and pockets near it and defines
        // the cloud's shape rather than filling it evenly
        if (atmosphere.lightningBrightness > 0.0)
        {
            // find the flash relative to the sample, treating the planet as flat over the short distances involved
            float sourceAltitude = mix(atmosphere.cloudBottom, atmosphere.cloudTop, LIGHTNING_SOURCE_LAYER);
            vec2 sourceHorizontal = atmosphere.lightningPosition.xz - eyeHorizontal;
            vec3 source = vec3(sourceHorizontal.x, groundRadius + sourceAltitude, sourceHorizontal.y);
            vec3 toSource = source - position;
            float sourceDistance = length(toSource);
            if (sourceDistance < LIGHTNING_REACH)
            {
                // march toward the flash for the cloud's shadowing of it, with short steps near the sample that grow
                // longer so that neighboring billows shadow it in detail, stopping at the flash
                vec3 sourceDirection = toSource / max(sourceDistance, 1e-4);
                float sourceOpticalDepth = 0.0;
                float sourceMarched = 0.0;
                float sourceStepLength = LIGHTNING_LIGHT_STEP_FIRST;
                for (int j = 0; j < LIGHTNING_LIGHT_STEPS && sourceMarched < sourceDistance; ++j)
                {
                    float stepLengthClamped = min(sourceStepLength, sourceDistance - sourceMarched);
                    vec3 sourcePosition = position + sourceDirection * (sourceMarched + stepLengthClamped * 0.5);
                    float sourceAltitudeSample = length(sourcePosition) - groundRadius;
                    bool detailed = j < LIGHTNING_LIGHT_STEPS_DETAILED;
                    vec2 sourceHorizontalSample = sourcePosition.xz + eyeHorizontal;
                    float sourceDensity = sampleCloudDensity(sourceHorizontalSample, sourceAltitudeSample, coverage, lod + float(j), detailed);
                    sourceOpticalDepth += sourceDensity * atmosphere.cloudDensity * stepLengthClamped;
                    sourceMarched += stepLengthClamped;
                    sourceStepLength *= LIGHTNING_LIGHT_STEP_GROWTH;
                }

                // scatter the flash much as the clouds scatter the sun and moon's light, but without the diffusion
                // and with octaves that leak less light through thick cloud so that it lights the cloud starkly,
                // falling off as a point light's
                float sourceCos = dot(direction, sourceDirection);
                float sourceScattered = 0.0;
                for (int k = 0; k < 3; ++k)
                {
                    float c = pow(0.5, float(k));
                    float phase = mix(henyeyGreenstein(sourceCos, 0.8 * c), henyeyGreenstein(sourceCos, -0.3 * c), 0.3);
                    sourceScattered += c * exp(-sourceOpticalDepth * pow(LIGHTNING_OCTAVE_ATTENUATION, float(k))) * phase;
                }

                // add the rim, finding the cloud's surface from how its density changes around the sample
                vec2 rimHorizontal = position.xz + eyeHorizontal;
                float rimDensity = sampleCloudDensity(rimHorizontal, altitude, coverage, lod + 1.0, false);
                float rimStep = LIGHTNING_RIM_GRADIENT_STEP;
                vec3 rimGradient =
                    vec3(sampleCloudDensity(rimHorizontal + vec2(rimStep, 0.0), altitude, coverage, lod + 1.0, false) - rimDensity,
                         sampleCloudDensity(rimHorizontal, altitude + rimStep, coverage, lod + 1.0, false) - rimDensity,
                         sampleCloudDensity(rimHorizontal + vec2(0.0, rimStep), altitude, coverage, lod + 1.0, false) - rimDensity) /
                    rimStep;
                float rimGradientLength = length(rimGradient);
                if (rimGradientLength > LIGHTNING_RIM_GRADIENT_MIN)
                {
                    // NOTE: the gradient points into the cloud, so the surface faces against it.
                    vec3 rimNormal = -rimGradient / rimGradientLength;
                    float rimEdgeOn = 1.0 - abs(dot(rimNormal, direction));
                    float rimSurface = smoothstep(LIGHTNING_RIM_GRADIENT_MIN, LIGHTNING_RIM_GRADIENT_FULL, rimGradientLength);
                    float rim = pow(rimEdgeOn, LIGHTNING_RIM_POWER) * rimSurface;
                    float rimFalloff = exp(-sourceDistance / LIGHTNING_RIM_RADIUS);
                    float rimShadow = exp(-sourceOpticalDepth * LIGHTNING_RIM_ATTENUATION);
                    sourceScattered += LIGHTNING_RIM * rim * rimShadow * rimFalloff / (4.0 * PI);
                }
                float sourceRatio = sourceDistance / LIGHTNING_GLOW_RADIUS;
                float sourceFade = 1.0 - smoothstep(LIGHTNING_REACH * LIGHTNING_REACH_FADE, LIGHTNING_REACH, sourceDistance);
                float sourceFalloff = LIGHTNING_GLOW / (1.0 + sourceRatio * sourceRatio) * sourceFade;
                vec3 sourceIrradiance = atmosphere.lightningColor * atmosphere.lightningBrightness * sourceFalloff;
                inScattering += extinction * sourceIrradiance * sourceScattered;
            }
        }

        // integrate analytically over the step, tracking the clouds' transmittance-weighted distance
        float stepTransmittance = exp(-extinction * stepLength);
        float absorbed = cloudTransmittance * (1.0 - stepTransmittance);
        cloudRadiance += inScattering * absorbed / max(extinction, 1e-6);
        distanceSum += distance * absorbed;
        weightSum += absorbed;
        cloudTransmittance *= stepTransmittance;
        if (cloudTransmittance < 0.01) break;
    }
    cloudDistance = weightSum > 0.0 ? distanceSum / weightSum : distanceEnd;
}

void main()
{
    // compute the view direction and the height of a pixel in screen space
    float pixelHeight = abs(dFdy(texCoords.y));
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 direction = normalize((eye.viewInverse * vec4(rayView.xyz, 0.0)).xyz);

    // place the eye relative to the planet's center
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    float eyeAltitude = max(atmosphere.groundAltitude + (eye.center.y - atmosphere.groundHeight) * 0.001, EYE_ALTITUDE_MIN);
    float eyeRadius = groundRadius + eyeAltitude;
    vec3 origin = vec3(0.0, eyeRadius, 0.0);
    float originB = eyeRadius * direction.y;
    float originGroundOffset = eyeAltitude * (2.0 * groundRadius + eyeAltitude);

    // move an eye outside the atmosphere to where its ray enters it, as the composite does
    cloud = vec4(0.0, 0.0, 0.0, 1.0);
    cloudDistanceOut = vec4(0.0);
    if (eyeRadius > topRadius)
    {
        float distanceEnter = raySphereNear(origin, direction, topRadius);
        if (distanceEnter < 0.0) return;
        origin += direction * distanceEnter;
        originGroundOffset += distanceEnter * (2.0 * originB + distanceEnter);
        originB += distanceEnter;
    }

    // march the clouds to the ground or the top of the atmosphere
    float distanceGround = rayGroundNear(originB, originGroundOffset);
    float distanceMax = max(distanceGround > 0.0 ? distanceGround : raySphereFar(origin, direction, topRadius), 0.0);
    float jitter = fract(52.9829189 * fract(dot(gl_FragCoord.xy, vec2(0.06711056, 0.00583715))));
    vec3 cloudRadiance;
    float cloudTransmittance;
    float cloudDistance;
    computeClouds(
        origin, direction, originB, originGroundOffset, distanceMax, jitter, pixelHeight,
        cloudRadiance, cloudTransmittance, cloudDistance);
    cloud = vec4(cloudRadiance, cloudTransmittance);
    cloudDistanceOut = vec4(cloudDistance, 0.0, 0.0, 0.0);
}

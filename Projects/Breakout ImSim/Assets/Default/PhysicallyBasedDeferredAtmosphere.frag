#version 450 core

// Renders the physically-based sky behind the scene and the atmosphere's aerial perspective over it, following
// Hillaire's 'A Scalable and Production Ready Sky and Atmosphere Rendering Technique' (2020). Each pixel marches its
// view ray through the atmosphere to the scene's depth (or out of the atmosphere where nothing was drawn), lit by the
// sun and the moon through the transmittance and multiple scattering lookup tables. The output is blended as source
// plus destination times source alpha, so the color is the light scattered toward the eye and the alpha is the fraction
// of the scene's light that survives the path. Atmosphere distances are in kilometers and scene distances in meters.

const float PI = 3.14159265359;
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const float FOG_REACH_EXPONENTIAL = 4.0; // in reciprocal densities, where exponential fog is all but opaque
const float FOG_REACH_EXPONENTIAL_SQUARED = 2.0; // in reciprocal densities, where squared fog is all but opaque
// Must match Constants.Render.AtmosphereTransmittanceResolution.
const vec2 TRANSMITTANCE_RESOLUTION = vec2(256.0, 64.0);
// Must match Constants.Render.AtmosphereMultiScatteringResolution.
const vec2 MULTI_SCATTERING_RESOLUTION = vec2(32.0, 32.0);
const int SKY_STEPS = 32;
const int AERIAL_STEPS = 16;
const float AERIAL_STEP_LENGTH = 0.25; // in kilometers, preferred where steps are below their max
const float SUN_RADIANCE_MAX = 32000.0; // keeps the sun's disc within half-float range
const float STAR_CELLS = 220.0; // cells across the star field, each holding at most one star
const float EYE_ALTITUDE_MIN = 0.0001; // keeps the eye above the ground, in kilometers
const float HORIZON_MARGIN = 0.9999; // keeps a ray that looks to the horizon from grazing the ground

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
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D fogAccumTexture;
layout(set = 0, binding = 4) uniform texture2D transmittanceTexture;
layout(set = 0, binding = 5) uniform texture2D multiScatteringTexture;
layout(set = 0, binding = 6) uniform texture2D cloudTexture;
layout(set = 0, binding = 7) uniform texture2D cloudDistanceTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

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

void computeScattering(float altitude, out vec3 rayleighScattering, out float mieScattering, out vec3 extinction)
{
    float rayleighDensity = exp(-altitude / atmosphere.rayleighScaleHeight);
    float mieDensity = exp(-altitude / atmosphere.mieScaleHeight);
    float ozoneDensity = max(0.0, 1.0 - abs(altitude - atmosphere.ozoneCenterAltitude) / (atmosphere.ozoneWidth * 0.5));
    rayleighScattering = atmosphere.rayleighScattering * rayleighDensity;
    mieScattering = atmosphere.mieScattering * mieDensity;
    extinction =
        rayleighScattering +
        vec3((atmosphere.mieScattering + atmosphere.mieAbsorption) * mieDensity) +
        atmosphere.ozoneAbsorption * ozoneDensity;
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

float rayleighPhase(float cosTheta)
{
    return 3.0 / (16.0 * PI) * (1.0 + cosTheta * cosTheta);
}

float miePhase(float cosTheta, float g)
{
    // Cornette-Shanks
    float g2 = g * g;
    float denominator = 1.0 + g2 - 2.0 * g * cosTheta;
    return 3.0 / (8.0 * PI) * ((1.0 - g2) * (1.0 + cosTheta * cosTheta)) / ((2.0 + g2) * pow(max(denominator, 1e-4), 1.5));
}

float hash(vec3 p)
{
    p = fract(p * 0.3183099 + 0.1);
    p *= 17.0;
    return fract(p.x * p.y * p.z * (p.x + p.y + p.z));
}

vec3 computeStars(vec3 direction)
{
    // look the direction up in a fixed star field turned by the planet's rotation, each cell of a grid holding at most
    // one star at a random spot within it
    vec3 directionStars = normalize((atmosphere.starRotation * vec4(direction, 0.0)).xyz);
    vec3 position = directionStars * STAR_CELLS;
    vec3 cell = floor(position);
    vec3 stars = vec3(0.0);
    for (int x = -1; x <= 1; ++x)
    {
        for (int y = -1; y <= 1; ++y)
        {
            for (int z = -1; z <= 1; ++z)
            {
                vec3 neighbor = cell + vec3(x, y, z);
                if (hash(neighbor) < atmosphere.starDensity)
                {
                    vec3 starPosition = neighbor + vec3(hash(neighbor + 11.0), hash(neighbor + 23.0), hash(neighbor + 37.0));
                    vec3 starDirection = normalize(starPosition);
                    float distance = length(directionStars - starDirection) * STAR_CELLS;
                    float magnitude = pow(hash(neighbor + 53.0), 6.0);
                    float temperature = hash(neighbor + 71.0);
                    vec3 color = mix(vec3(1.0, 0.8, 0.65), vec3(0.75, 0.85, 1.0), temperature);
                    stars += color * magnitude * exp(-distance * distance * 6.0);
                }
            }
        }
    }
    // fade the stars out as the sun nears the horizon, as a viewer's eyes would adapt to the brighter sky
    float night = 1.0 - smoothstep(-0.25, 0.0, atmosphere.sunDirection.y);
    return stars * atmosphere.starBrightness * night;
}

vec3 computeSunDisc(vec3 direction, vec3 sunIrradiance)
{
    float cosAngle = dot(direction, atmosphere.sunDirection);
    float cosRadius = cos(atmosphere.sunAngularRadius);
    if (cosAngle < cosRadius) return vec3(0.0);
    float angle = acos(clamp(cosAngle, -1.0, 1.0));
    float radial = clamp(angle / atmosphere.sunAngularRadius, 0.0, 1.0);
    float limbDarkening = 1.0 - 0.6 * (1.0 - sqrt(1.0 - radial * radial));
    float solidAngle = PI * atmosphere.sunAngularRadius * atmosphere.sunAngularRadius;
    return min(sunIrradiance / solidAngle * limbDarkening, vec3(SUN_RADIANCE_MAX));
}

vec3 computeMoonDisc(vec3 direction)
{
    // find where the direction meets the moon's disc, then shade the moon as a sphere lit by the sun, which gives its
    // phases on its own
    vec3 moonDirection = atmosphere.moonDirection;
    vec3 reference = abs(moonDirection.y) < 0.99 ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0);
    vec3 right = normalize(cross(moonDirection, reference));
    vec3 up = cross(right, moonDirection);
    float tanRadius = tan(atmosphere.moonAngularRadius);
    vec3 projected = direction / max(dot(direction, moonDirection), 1e-4);
    vec2 offset = vec2(dot(projected, right), dot(projected, up)) / tanRadius;
    float offsetLengthSquared = dot(offset, offset);
    if (dot(direction, moonDirection) <= 0.0 || offsetLengthSquared >= 1.0) return vec3(0.0);
    float facing = sqrt(1.0 - offsetLengthSquared);
    vec3 normal = normalize(offset.x * right + offset.y * up - facing * moonDirection);
    float lit = max(dot(normal, atmosphere.sunDirection), 0.0);
    float maria = 0.75 + 0.25 * hash(floor(vec3(offset * 6.0, 1.0)));
    float edge = smoothstep(1.0, 0.96, sqrt(offsetLengthSquared));
    float solidAngle = PI * atmosphere.moonAngularRadius * atmosphere.moonAngularRadius;
    return vec3(atmosphere.moonBrightness / solidAngle * 1.5 * lit * maria * edge);
}


float computeSkyFogFactor(vec3 direction, vec4 distanceFogColor, vec4 distanceFogParams, vec4 foggingHeight)
{
    // fog the sky as distance fog fogs something far away, which uniform fog does by its full opacity, but which fog
    // that thins with height does by as much as lies along a ray out to where the fog reaches its full opacity,
    // measured as the distance through fog of its base density that holds as much
    float falloff = foggingHeight.y;
    if (falloff <= 0.0) return distanceFogColor.a;
    int distanceFogType = int(distanceFogParams.w + 0.5);
    float reach =
        distanceFogType == 0 || distanceFogParams.z <= 0.0 ? distanceFogParams.y :
        distanceFogType == 1 ? FOG_REACH_EXPONENTIAL / distanceFogParams.z :
        FOG_REACH_EXPONENTIAL_SQUARED / distanceFogParams.z;
    float exponentBegin = clamp((foggingHeight.z - foggingHeight.x) * falloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX);
    float exponentEnd = clamp((foggingHeight.z + direction.y * reach - foggingHeight.x) * falloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX);
    float delta = exponentEnd - exponentBegin;
    float density = abs(delta) < 0.0001 ? exp(-exponentBegin) : (exp(-exponentBegin) - exp(-exponentEnd)) / delta;
    float distance = reach * density;
    float factor;
    switch (distanceFogType)
    {
        case 0: // linear
        {
            factor = distanceFogParams.y > 0.0 ? smoothstep(distanceFogParams.x / distanceFogParams.y, 1.0, min(1.0, distance / distanceFogParams.y)) : 1.0;
            break;
        }
        case 1: // exponential
        {
            factor = 1.0 - exp(-distanceFogParams.z * distance);
            break;
        }
        default: // exponential squared
        {
            factor = 1.0 - exp(-distanceFogParams.z * distanceFogParams.z * distance * distance);
            break;
        }
    }
    return factor * distanceFogColor.a;
}

vec3 fogSky(vec3 color, vec3 direction)
{
    // add the volumetric fog marched for the sky, then fog it as distance fog fogs something infinitely far away, which
    // every distance fog type does by its full opacity, in the order that the composition fogs the scene
    color += texture(sampler2D(fogAccumTexture, unfilteredSampler), texCoords, 0).rgb;
    return mix(color, atmosphere.distanceFogColor.rgb, computeSkyFogFactor(direction, atmosphere.distanceFogColor, atmosphere.distanceFogParams, atmosphere.foggingHeight));
}

void main()
{
    // compute the view direction and the distance to the scene, where something was drawn
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords, 0).r;
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 direction = normalize((eye.viewInverse * vec4(rayView.xyz, 0.0)).xyz);
    bool scene = depth > 0.0;
    float sceneDistance = scene ? length(rayView.xyz * (depth / -rayView.z)) * 0.001 * atmosphere.aerialPerspectiveDistanceScalar : 0.0;

    // place the eye relative to the planet's center
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    float eyeAltitude = max(atmosphere.groundAltitude + (eye.center.y - atmosphere.groundHeight) * 0.001, EYE_ALTITUDE_MIN);
    float eyeRadius = groundRadius + eyeAltitude;
    vec3 origin = vec3(0.0, eyeRadius, 0.0);
    float originB = eyeRadius * direction.y;
    float originGroundOffset = eyeAltitude * (2.0 * groundRadius + eyeAltitude);

    // look to just above the horizon where nothing was drawn but ground that isn't visible, so that the sky comes down
    // to meet the scene
    bool groundHidden = !scene && atmosphere.groundVisible == 0 && rayGroundNear(originB, originGroundOffset) >= 0.0;
    if (groundHidden)
    {
        originB = -sqrt(originGroundOffset) * HORIZON_MARGIN;
        float horizonSin = originB / eyeRadius;
        vec2 horizontal = direction.xz / max(length(direction.xz), 1e-6);
        direction = vec3(horizontal * sqrt(1.0 - horizonSin * horizonSin), horizonSin).xzy;
    }

    // move an eye outside the atmosphere to where its ray enters it
    if (eyeRadius > topRadius)
    {
        float distanceEnter = raySphereNear(origin, direction, topRadius);
        if (distanceEnter < 0.0)
        {
            vec3 space = computeStars(direction) + computeSunDisc(direction, atmosphere.sunColor * atmosphere.sunBrightness) + computeMoonDisc(direction);
            frag = scene ? vec4(0.0, 0.0, 0.0, 1.0) : vec4(fogSky(space, direction), 0.0);
            return;
        }
        origin += direction * distanceEnter;
        originGroundOffset += distanceEnter * (2.0 * originB + distanceEnter);
        originB += distanceEnter;
        sceneDistance = max(0.0, sceneDistance - distanceEnter);
    }

    // find the length of the path through the atmosphere
    float distanceGround = rayGroundNear(originB, originGroundOffset);
    float distanceTop = raySphereFar(origin, direction, topRadius);
    float distanceMax = distanceGround > 0.0 ? distanceGround : distanceTop;
    if (scene) distanceMax = min(distanceMax, sceneDistance);
    distanceMax = max(distanceMax, 0.0);

    // upsample the clouds, rendered at a fraction of the screen's resolution, to be composited where they lie along
    // the path, discarding those beyond it
    vec4 cloud = texture(sampler2D(cloudTexture, filteredSampler), texCoords);
    vec3 cloudRadiance = cloud.rgb;
    float cloudTransmittance = cloud.a;
    float cloudDistance = texture(sampler2D(cloudDistanceTexture, filteredSampler), texCoords).r;
    bool cloudComposited = cloudTransmittance >= 1.0 || cloudDistance >= distanceMax;

    // march the path, accumulating light scattered toward the eye from the sun and the moon
    vec3 sunIrradiance = atmosphere.sunColor * atmosphere.sunBrightness;
    float moonLit = 0.5 * (1.0 - dot(atmosphere.sunDirection, atmosphere.moonDirection));
    vec3 moonIrradiance = vec3(atmosphere.moonBrightness * moonLit);
    float sunCos = dot(direction, atmosphere.sunDirection);
    float moonCos = dot(direction, atmosphere.moonDirection);
    float originSunB = dot(origin, atmosphere.sunDirection);
    float originMoonB = dot(origin, atmosphere.moonDirection);
    float sunRayleighPhase = rayleighPhase(sunCos);
    float sunMiePhase = miePhase(sunCos, atmosphere.mieAsymmetry);
    float moonRayleighPhase = rayleighPhase(moonCos);
    float moonMiePhase = miePhase(moonCos, atmosphere.mieAsymmetry);
    int steps = scene ? clamp(int(ceil(distanceMax / AERIAL_STEP_LENGTH)), 1, AERIAL_STEPS) : SKY_STEPS;
    float stepLength = distanceMax / float(steps);
    vec3 radiance = vec3(0.0);
    vec3 throughput = vec3(1.0);
    for (int i = 0; i < steps; ++i)
    {
        float distance = (float(i) + 0.5) * stepLength;
        vec3 position = origin + direction * distance;
        float groundOffset = originGroundOffset + distance * (2.0 * originB + distance);
        float positionRadius = sqrt(groundRadius * groundRadius + groundOffset);
        vec3 up = position / positionRadius;
        vec3 rayleighScattering, extinction;
        float mieScattering;
        computeScattering(groundOffset / (positionRadius + groundRadius), rayleighScattering, mieScattering, extinction);
        vec3 scattering = rayleighScattering + vec3(mieScattering);

        // sun
        float sunZenithCos = dot(up, atmosphere.sunDirection);
        float sunShadow = rayGroundNear(originSunB + distance * sunCos, groundOffset) >= 0.0 ? 0.0 : 1.0;
        vec3 sunTransmittance = sampleTransmittance(positionRadius, groundOffset, sunZenithCos) * sunShadow;
        vec3 sunMultiScattering = sampleMultiScattering(positionRadius, sunZenithCos);
        vec3 sunInScattering =
            sunIrradiance *
            (sunTransmittance * (rayleighScattering * sunRayleighPhase + vec3(mieScattering * sunMiePhase)) +
             sunMultiScattering * scattering);

        // moon
        float moonZenithCos = dot(up, atmosphere.moonDirection);
        float moonShadow = rayGroundNear(originMoonB + distance * moonCos, groundOffset) >= 0.0 ? 0.0 : 1.0;
        vec3 moonTransmittance = sampleTransmittance(positionRadius, groundOffset, moonZenithCos) * moonShadow;
        vec3 moonMultiScattering = sampleMultiScattering(positionRadius, moonZenithCos);
        vec3 moonInScattering =
            moonIrradiance *
            (moonTransmittance * (rayleighScattering * moonRayleighPhase + vec3(mieScattering * moonMiePhase)) +
             moonMultiScattering * scattering);

        // integrate analytically over the step, splitting it exactly where the clouds lie so the atmosphere before
        // them shows in front and the atmosphere after them shows behind, without stepping between neighboring pixels
        vec3 inScattering = sunInScattering + moonInScattering;
        vec3 extinctionSafe = max(extinction, vec3(1e-7));
        float lengthBefore = stepLength;
        if (!cloudComposited && cloudDistance < float(i + 1) * stepLength)
            lengthBefore = clamp(cloudDistance - float(i) * stepLength, 0.0, stepLength);
        vec3 transmittanceBefore = exp(-extinction * lengthBefore);
        radiance += throughput * (inScattering - inScattering * transmittanceBefore) / extinctionSafe;
        throughput *= transmittanceBefore;
        if (lengthBefore < stepLength)
        {
            radiance += throughput * cloudRadiance;
            throughput *= cloudTransmittance;
            cloudComposited = true;
            vec3 transmittanceAfter = exp(-extinction * (stepLength - lengthBefore));
            radiance += throughput * (inScattering - inScattering * transmittanceAfter) / extinctionSafe;
            throughput *= transmittanceAfter;
        }
    }
    if (!cloudComposited)
    {
        radiance += throughput * cloudRadiance;
        throughput *= cloudTransmittance;
    }
    radiance *= atmosphere.skyBrightness;

    // where something was drawn, attenuate it by the path and add the scattered light
    if (scene)
    {
        float transmittance = dot(throughput, vec3(1.0 / 3.0));
        frag = vec4(radiance, transmittance);
        return;
    }

    // otherwise, add what lies behind the path, either the lit ground or the sun, moon, and stars
    vec3 background = vec3(0.0);
    if (distanceGround > 0.0)
    {
        vec3 groundPosition = origin + direction * distanceGround;
        vec3 groundUp = normalize(groundPosition);
        float groundSunCos = dot(groundUp, atmosphere.sunDirection);
        vec3 groundSunTransmittance = sampleTransmittance(groundRadius, 0.0, groundSunCos);
        vec3 groundAmbient = sampleMultiScattering(groundRadius, groundSunCos) * sunIrradiance * PI;
        background = atmosphere.groundAlbedo / PI * (groundSunTransmittance * sunIrradiance * max(groundSunCos, 0.0) + groundAmbient) * atmosphere.skyBrightness;
    }
    else if (!groundHidden) background = computeSunDisc(direction, sunIrradiance) + computeMoonDisc(direction) + computeStars(direction);
    frag = vec4(fogSky(radiance + background * throughput, direction), 0.0);
}

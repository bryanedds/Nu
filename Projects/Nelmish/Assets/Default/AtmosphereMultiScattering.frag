#version 450 core

// Renders the atmosphere's multiple scattering lookup table, approximating the light that reaches any altitude after
// scattering any number of times, for any sun zenith angle, following Hillaire's 'A Scalable and Production Ready Sky
// and Atmosphere Rendering Technique' (2020). Each texel integrates second-order scattering over a sphere of directions
// and extends it to infinite orders with a geometric series. Distances are in kilometers.

const float PI = 3.14159265359;
// Must match Constants.Render.AtmosphereTransmittanceResolution.
const vec2 TRANSMITTANCE_RESOLUTION = vec2(256.0, 64.0);
// Must match Constants.Render.AtmosphereMultiScatteringResolution.
const vec2 MULTI_SCATTERING_RESOLUTION = vec2(32.0, 32.0);
const int DIRECTION_SAMPLES_SQRT = 8;
const int STEPS = 20;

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

layout(set = 0, binding = 0) uniform AtmosphereUniform { AtmosphereStruct atmosphere; };
layout(set = 0, binding = 1) uniform texture2D transmittanceTexture;

layout(set = 1, binding = 0) uniform sampler filteredSampler;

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

// NOTE: planet-relative quantities are carried as a ground offset of r^2 - R^2 rather than derived from positions since
// a single-precision position at the planet's radius loses nearly all its precision near the ground.
float rayGroundNear(float b, float groundOffset)
{
    // nearest hit of the ground from above it given dot(origin, direction), in a form free of cancellation
    float discriminant = b * b - groundOffset;
    if (b >= 0.0 || discriminant < 0.0) return -1.0;
    return groundOffset / (-b + sqrt(discriminant));
}

void computeScattering(float altitude, out vec3 scattering, out vec3 extinction)
{
    float rayleighDensity = exp(-altitude / atmosphere.rayleighScaleHeight);
    float mieDensity = exp(-altitude / atmosphere.mieScaleHeight);
    float ozoneDensity = max(0.0, 1.0 - abs(altitude - atmosphere.ozoneCenterAltitude) / (atmosphere.ozoneWidth * 0.5));
    scattering = atmosphere.rayleighScattering * rayleighDensity + vec3(atmosphere.mieScattering) * mieDensity;
    extinction = scattering + vec3(atmosphere.mieAbsorption) * mieDensity + atmosphere.ozoneAbsorption * ozoneDensity;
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

void main()
{
    // compute the sun zenith cosine and altitude this texel represents
    vec2 unit = (gl_FragCoord.xy - 0.5) / (MULTI_SCATTERING_RESOLUTION - 1.0);
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    float sunZenithCos = unit.x * 2.0 - 1.0;
    float altitude = clamp(unit.y * (topRadius - groundRadius), 0.01, topRadius - groundRadius - 0.01);
    float radius = groundRadius + altitude;
    float originGroundOffset = altitude * (2.0 * groundRadius + altitude);
    vec3 origin = vec3(0.0, radius, 0.0);
    vec3 sunDirection = vec3(sqrt(max(0.0, 1.0 - sunZenithCos * sunZenithCos)), sunZenithCos, 0.0);
    float isotropicPhase = 1.0 / (4.0 * PI);

    // integrate second-order scattering and the fraction of light scattered back toward the texel over a sphere of
    // directions
    vec3 radianceTotal = vec3(0.0);
    vec3 transferTotal = vec3(0.0);
    for (int i = 0; i < DIRECTION_SAMPLES_SQRT; ++i)
    {
        for (int j = 0; j < DIRECTION_SAMPLES_SQRT; ++j)
        {
            // compute direction, distributed uniformly over the sphere
            float theta = 2.0 * PI * (float(i) + 0.5) / float(DIRECTION_SAMPLES_SQRT);
            float phiCos = 1.0 - 2.0 * (float(j) + 0.5) / float(DIRECTION_SAMPLES_SQRT);
            float phiSin = sqrt(max(0.0, 1.0 - phiCos * phiCos));
            vec3 direction = vec3(cos(theta) * phiSin, phiCos, sin(theta) * phiSin);

            // find where the direction leaves the atmosphere or meets the ground
            float originB = radius * direction.y;
            float originSunB = radius * sunZenithCos;
            float sunCos = dot(direction, sunDirection);
            float distanceGround = rayGroundNear(originB, originGroundOffset);
            float distanceTop = raySphereFar(origin, direction, topRadius);
            float distanceMax = distanceGround > 0.0 ? distanceGround : distanceTop;
            float stepLength = max(distanceMax, 0.0) / float(STEPS);

            // march, accumulating single-scattered sun light and the light transfer back toward the texel
            vec3 radiance = vec3(0.0);
            vec3 transfer = vec3(0.0);
            vec3 throughput = vec3(1.0);
            for (int k = 0; k < STEPS; ++k)
            {
                float distance = (float(k) + 0.5) * stepLength;
                vec3 position = origin + direction * distance;
                float groundOffset = originGroundOffset + distance * (2.0 * originB + distance);
                float positionRadius = sqrt(groundRadius * groundRadius + groundOffset);
                vec3 up = position / positionRadius;
                vec3 scattering, extinction;
                computeScattering(groundOffset / (positionRadius + groundRadius), scattering, extinction);
                vec3 stepTransmittance = exp(-extinction * stepLength);
                vec3 extinctionSafe = max(extinction, vec3(1e-7));
                float planetShadow = rayGroundNear(originSunB + distance * sunCos, groundOffset) >= 0.0 ? 0.0 : 1.0;
                vec3 sunTransmittance = sampleTransmittance(positionRadius, groundOffset, dot(up, sunDirection)) * planetShadow;
                vec3 inScattering = sunTransmittance * scattering * isotropicPhase;
                radiance += throughput * (inScattering - inScattering * stepTransmittance) / extinctionSafe;
                transfer += throughput * (scattering - scattering * stepTransmittance) / extinctionSafe;
                throughput *= stepTransmittance;
            }

            // add light reflected by the ground when the direction meets it
            if (distanceGround > 0.0)
            {
                vec3 groundPosition = origin + direction * distanceGround;
                vec3 groundUp = normalize(groundPosition);
                vec3 groundSunTransmittance = sampleTransmittance(groundRadius, 0.0, dot(groundUp, sunDirection));
                radiance += throughput * groundSunTransmittance * max(dot(groundUp, sunDirection), 0.0) * atmosphere.groundAlbedo / PI;
            }

            // accumulate, each direction representing an equal share of the sphere
            float weight = 1.0 / float(DIRECTION_SAMPLES_SQRT * DIRECTION_SAMPLES_SQRT);
            radianceTotal += radiance * weight;
            transferTotal += transfer * weight;
        }
    }

    // extend to infinite scattering orders as a geometric series
    vec3 multiScattering = radianceTotal / max(vec3(1.0) - transferTotal, vec3(1e-4));
    frag = vec4(multiScattering, 1.0);
}

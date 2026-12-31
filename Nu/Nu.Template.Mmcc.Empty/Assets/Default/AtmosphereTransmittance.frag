#version 450 core

// Renders the atmosphere's transmittance lookup table, the fraction of light that survives a straight path from any
// altitude to the top of the atmosphere at any zenith angle, following Hillaire's 'A Scalable and Production Ready Sky
// and Atmosphere Rendering Technique' (2020) with Bruneton's parameterization. Distances are in kilometers.

// Must match Constants.Render.AtmosphereTransmittanceResolution.
const vec2 TRANSMITTANCE_RESOLUTION = vec2(256.0, 64.0);
const int TRANSMITTANCE_STEPS = 40;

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

vec3 computeExtinction(float altitude)
{
    float rayleighDensity = exp(-altitude / atmosphere.rayleighScaleHeight);
    float mieDensity = exp(-altitude / atmosphere.mieScaleHeight);
    float ozoneDensity = max(0.0, 1.0 - abs(altitude - atmosphere.ozoneCenterAltitude) / (atmosphere.ozoneWidth * 0.5));
    return
        atmosphere.rayleighScattering * rayleighDensity +
        vec3(atmosphere.mieScattering + atmosphere.mieAbsorption) * mieDensity +
        atmosphere.ozoneAbsorption * ozoneDensity;
}

void main()
{
    // compute the altitude (as a distance from the planet's center) and zenith cosine this texel represents, using
    // fragment coordinates so the table's rows match how it's sampled
    vec2 unit = (gl_FragCoord.xy - 0.5) / (TRANSMITTANCE_RESOLUTION - 1.0);
    float groundRadius = atmosphere.planetRadius;
    float topRadius = atmosphere.atmosphereRadius;
    float horizon = sqrt(topRadius * topRadius - groundRadius * groundRadius);
    float rho = horizon * unit.y;
    float radius = sqrt(rho * rho + groundRadius * groundRadius);
    float distanceMin = topRadius - radius;
    float distanceMax = rho + horizon;
    float distanceToTop = distanceMin + unit.x * (distanceMax - distanceMin);
    float zenithCos = distanceToTop == 0.0 ? 1.0 : (horizon * horizon - rho * rho - distanceToTop * distanceToTop) / (2.0 * radius * distanceToTop);
    zenithCos = clamp(zenithCos, -1.0, 1.0);

    // integrate extinction along the path to the top of the atmosphere
    vec3 origin = vec3(0.0, radius, 0.0);
    vec3 direction = vec3(sqrt(max(0.0, 1.0 - zenithCos * zenithCos)), zenithCos, 0.0);
    float pathLength = max(0.0, raySphereFar(origin, direction, topRadius));
    float stepLength = pathLength / float(TRANSMITTANCE_STEPS);
    vec3 opticalDepth = vec3(0.0);
    for (int i = 0; i < TRANSMITTANCE_STEPS; ++i)
    {
        vec3 position = origin + direction * ((float(i) + 0.5) * stepLength);
        float altitude = length(position) - groundRadius;
        opticalDepth += computeExtinction(altitude) * stepLength;
    }

    // write transmittance
    frag = vec4(exp(-opticalDepth), 1.0);
}

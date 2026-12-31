#version 450 core

const float GAMMA = 2.2;
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const float FOG_REACH_EXPONENTIAL = 4.0; // in reciprocal densities, where exponential fog is all but opaque
const float FOG_REACH_EXPONENTIAL_SQUARED = 2.0; // in reciprocal densities, where squared fog is all but opaque

struct SkyBoxStruct
{
    vec3 color;
    float brightness;
    vec4 distanceFogColor; // with alpha as distance fog's full opacity
    vec4 distanceFogParams; // distance fog's start and finish, density, and type
    vec4 foggingHeight; // fog's base height, falloff, and eye height
};

layout(set = 0, binding = 1) uniform SkyBoxUniform { SkyBoxStruct skyBox; };
layout(set = 0, binding = 2) uniform texture2D fogAccumTexture;

layout(set = 1, binding = 0) uniform textureCube inputCubeMap;

layout(set = 2, binding = 0) uniform sampler inputSampler;

layout(location = 0) in vec3 texCoords;

layout(location = 0) out vec4 frag;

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

void main()
{
    // compute sky color
    // NOTE: we approximately linearize the sampled color since we're not yet loading sky boxes from HDR.
    vec3 color = pow(texture(samplerCube(inputCubeMap, inputSampler), texCoords).rgb, vec3(GAMMA)) * skyBox.color * skyBox.brightness;

    // add the volumetric fog marched for the sky, a single black texel when there's none, then fog it as distance fog
    // fogs something infinitely far away, in the order that the composition fogs the scene
    ivec2 fogAccumSize = textureSize(sampler2D(fogAccumTexture, inputSampler), 0);
    if (fogAccumSize.x > 1) color += texelFetch(sampler2D(fogAccumTexture, inputSampler), min(ivec2(gl_FragCoord.xy), fogAccumSize - 1), 0).rgb;
    float fogFactor = computeSkyFogFactor(normalize(texCoords), skyBox.distanceFogColor, skyBox.distanceFogParams, skyBox.foggingHeight);
    frag = vec4(mix(color, skyBox.distanceFogColor.rgb, fogFactor), 1.0);
}

#version 450 core

// Weathers the surfaces in the geometry buffers where they're open to the sky, writing them to a second set of geometry
// buffers that the passes after it read in place of the first. Wetness darkens porous surfaces, smooths them, and lays
// a film of water over them as a clear coat, after Lagarde's 'Water drop' series (2013). Snow settles on surfaces that
// face up, spreading to steeper ones as it deepens, in patches that vary with position, but only on those that accept
// it as marked in albedo plus's alpha, which animated surfaces don't since snow can't follow them. Shelter comes from
// the obstruction map rendered looking straight down, checked a little off each surface along its normal so that a wall
// isn't sheltered by its own top.

const float OBSTRUCTION_BIAS = 0.1; // the depth below an obstructor before a surface counts as sheltered
const float OBSTRUCTION_NORMAL_OFFSET = 0.35; // the distance off a surface along its normal at which shelter is checked
const float POROSITY_ROUGHNESS_BEGIN = 0.1; // roughness at which a surface begins to soak up water
const float POROSITY_ROUGHNESS_END = 0.7; // roughness at which a surface soaks up water fully
const float WET_DARKENING = 0.5; // portion of its albedo that a fully porous surface loses when soaked
const float WET_ROUGHNESS_SCALAR = 0.5; // how much a soaked surface and its film of water scale its roughness by
const float WET_COAT = 1.0; // clear coat of a film of water
const float WET_FLAT_BEGIN = 0.7; // normal height at which water begins to pool over a surface's bumps
const float WET_FLATTENING = 0.6; // how far pooled water flattens the bumps of a surface that faces straight up
const float SNOW_ROUGHNESS = 0.8;
const float SNOW_SLOPE_MIN = 0.35; // normal height down to which the deepest snow settles
const float SNOW_SOFTNESS = 0.15; // normal height over which snow fades in at its edge
const float SNOW_PATCHINESS = 0.15; // normal height that patches shift snow's edge by
const float SNOW_PATCH_SCALE = 0.5; // patches per meter
const float SNOW_FLATTENING = 0.6; // how far snow flattens the bumps of the surface it covers

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct SurfaceWeatherStruct
{
    mat4 obstructionMatrix;
    float obstructionDepth;
    int obstructionEnabled;
    float wetness;
    float snowCover;
    vec3 snowAlbedo;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform SurfaceWeatherUniform { SurfaceWeatherStruct surfaceWeather; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 4) uniform texture2D materialTexture;
layout(set = 0, binding = 5) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 6) uniform texture2D clearCoatPlusTexture;
layout(set = 0, binding = 7) uniform texture2D obstructionTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 albedoPlusOut;
layout(location = 1) out vec4 materialOut;
layout(location = 2) out vec4 normalPlusOut;
layout(location = 3) out vec4 clearCoatPlusOut;

float signNotZero(float f)
{
    return f >= 0.0 ? 1.0 : -1.0;
}

vec2 signNotZero(vec2 v)
{
    return vec2(signNotZero(v.x), signNotZero(v.y));
}

vec2 encodeOctahedral(vec3 v)
{
    float l1norm = abs(v.x) + abs(v.y) + abs(v.z);
    vec2 result = v.xy * (1.0 / l1norm);
    if (v.z < 0.0) result = (1.0 - abs(result.yx)) * signNotZero(result.xy);
    return result;
}

vec3 decodeOctahedral(vec2 o)
{
    vec3 v = vec3(o.x, o.y, 1.0 - abs(o.x) - abs(o.y));
    if (v.z < 0.0) v.xy = (1.0 - abs(v.yx)) * signNotZero(v.xy);
    return normalize(v);
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

float hash(vec3 p)
{
    p = fract(p * 0.3183099 + 0.1);
    p *= 17.0;
    return fract(p.x * p.y * p.z * (p.x + p.y + p.z));
}

float valueNoise(vec3 p)
{
    vec3 cell = floor(p);
    vec3 local = p - cell;
    vec3 u = local * local * (3.0 - 2.0 * local);
    return
        mix(mix(mix(hash(cell), hash(cell + vec3(1, 0, 0)), u.x),
                mix(hash(cell + vec3(0, 1, 0)), hash(cell + vec3(1, 1, 0)), u.x), u.y),
            mix(mix(hash(cell + vec3(0, 0, 1)), hash(cell + vec3(1, 0, 1)), u.x),
                mix(hash(cell + vec3(0, 1, 1)), hash(cell + vec3(1, 1, 1)), u.x), u.y),
            u.z);
}

float computeExposure(vec3 position, vec3 normal)
{
    // everything's exposed when shelter isn't checked
    if (surfaceWeather.obstructionEnabled == 0) return 1.0;

    // everything outside of the obstruction map is exposed
    vec4 obstructionClip = surfaceWeather.obstructionMatrix * vec4(position + normal * OBSTRUCTION_NORMAL_OFFSET, 1.0);
    vec3 obstructionNdc = obstructionClip.xyz / obstructionClip.w;
    vec2 obstructionTexCoords = obstructionNdc.xy * 0.5 + 0.5;
    if (any(lessThan(obstructionTexCoords, vec2(0.0))) || any(greaterThan(obstructionTexCoords, vec2(1.0)))) return 1.0;

    // compare against the four nearest obstructors, blending the results to soften the edges of shelter
    ivec2 size = textureSize(sampler2D(obstructionTexture, unfilteredSampler), 0);
    vec2 texel = obstructionTexCoords * vec2(size) - 0.5;
    vec2 texelBase = floor(texel);
    vec2 texelLocal = texel - texelBase;
    float bias = OBSTRUCTION_BIAS / surfaceWeather.obstructionDepth;
    float exposures[4];
    for (int i = 0; i < 4; ++i)
    {
        ivec2 coords = clamp(ivec2(texelBase) + ivec2(i & 1, i >> 1), ivec2(0), size - 1);
        float obstructorDepth = texelFetch(sampler2D(obstructionTexture, unfilteredSampler), coords, 0).x;
        bool sheltered = obstructorDepth < 1.0 && obstructionNdc.z > obstructorDepth + bias; // far plane holds nothing
        exposures[i] = sheltered ? 0.0 : 1.0;
    }
    return
        mix(mix(exposures[0], exposures[1], texelLocal.x),
            mix(exposures[2], exposures[3], texelLocal.x),
            texelLocal.y);
}

void main()
{
    // retrieve geometry buffers, passing them through where nothing was written
    vec4 albedoPlus = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords);
    vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), texCoords);
    vec4 normalPlus = texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoords);
    vec4 clearCoatPlus = texture(sampler2D(clearCoatPlusTexture, unfilteredSampler), texCoords);
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    if (depth != 0.0)
    {
        // compute how open the surface is to the sky
        vec4 position = depthToPosition(depth, texCoords);
        vec3 normal = normalize(normalPlus.xyz);
        vec3 up = vec3(0.0, 1.0, 0.0);
        float exposure = computeExposure(position.xyz, normal);

        // compute snow, its edge descending from facing straight up toward its steepest slope as it deepens, on
        // surfaces that accept it
        vec3 patchPosition = position.xyz * SNOW_PATCH_SCALE;
        float patches = (valueNoise(patchPosition) * 0.65 + valueNoise(patchPosition * 4.0) * 0.35) * 2.0 - 1.0;
        float snowEdge = mix(1.0 + SNOW_PATCHINESS, SNOW_SLOPE_MIN, surfaceWeather.snowCover);
        float snowSlope = smoothstep(snowEdge, snowEdge + SNOW_SOFTNESS, normal.y + patches * SNOW_PATCHINESS);
        float snow = snowSlope * exposure * albedoPlus.a;

        // wet the surface where it's not under snow, darkening it in proportion to how porous it is
        float wet = surfaceWeather.wetness * exposure * (1.0 - snow);
        if (wet > 0.0)
        {
            float porosityRange = POROSITY_ROUGHNESS_END - POROSITY_ROUGHNESS_BEGIN;
            float porosity = clamp((material.r - POROSITY_ROUGHNESS_BEGIN) / porosityRange, 0.0, 1.0);
            porosity *= 1.0 - material.g; // metal doesn't soak
            albedoPlus.rgb *= 1.0 - WET_DARKENING * wet * porosity;
            float roughness = material.r;
            float wetRoughness = roughness * WET_ROUGHNESS_SCALAR;
            material.r = mix(roughness, wetRoughness, wet);
            float pooling = clamp((normal.y - WET_FLAT_BEGIN) / (1.0 - WET_FLAT_BEGIN), 0.0, 1.0);
            vec3 waterNormal = normalize(mix(normal, up, pooling * WET_FLATTENING));
            float clearCoat = clearCoatPlus.r;
            vec3 clearCoatNormal =
                clearCoat > 0.0 ?
                normalize(mix(decodeOctahedral(clearCoatPlus.ba), waterNormal, wet)) :
                waterNormal;
            clearCoatPlus.g = clearCoat > 0.0 ? mix(clearCoatPlus.g, wetRoughness, wet) : wetRoughness;
            clearCoatPlus.r = max(clearCoat, wet * WET_COAT);
            clearCoatPlus.ba = encodeOctahedral(clearCoatNormal);
        }

        // cover the surface in snow, burying its metal, crevices, emission, and clear coat
        if (snow > 0.0)
        {
            albedoPlus.rgb = mix(albedoPlus.rgb, surfaceWeather.snowAlbedo, snow);
            material.r = mix(material.r, SNOW_ROUGHNESS, snow);
            material.g *= 1.0 - snow;
            material.b = mix(material.b, 1.0, snow);
            material.a *= 1.0 - snow;
            normalPlus.xyz = normalize(mix(normal, up, snow * SNOW_FLATTENING));
            clearCoatPlus.r *= 1.0 - snow;
        }
    }

    // write weathered geometry buffers
    albedoPlusOut = albedoPlus;
    materialOut = material;
    normalPlusOut = normalPlus;
    clearCoatPlusOut = clearCoatPlus;
}

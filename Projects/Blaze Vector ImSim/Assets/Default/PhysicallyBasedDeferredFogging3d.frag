#version 450 core

const float PI = 3.141592654;
const float ATTENUATION_CONSTANT = 1.0;
const int LIGHTS_MAX = 96;
const int SHADOW_TEXTURES_MAX = 24;
const int SHADOW_CASCADES_MAX = 1;
const int SHADOW_CASCADE_LEVELS = 3;
const int SHADOW_MATRICES_MAX = SHADOW_TEXTURES_MAX + SHADOW_CASCADES_MAX * SHADOW_CASCADE_LEVELS + SHADOW_CASCADES_MAX; // the vista matrix of each cascaded shadow follows the cascade matrices
const float SHADOW_CASCADE_BLEND = 0.15; // fraction of a cascade's depth range over which it cross-fades into the next (must match the lighting shaders)
const float SSVF_DIRECTIONAL_SCALAR = 0.01;
const float FOG_HEIGHT_EXPONENT_MAX = 40.0; // keeps the exponentials of fog's height falloff finite
const float FOG_VARIANCE_CONTRAST = 4.0; // how far fog's density strays from its mean per unit of noise

const vec4 SSVF_DITHERING[4] =
    vec4[](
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
layout(set = 0, binding = 2) uniform Lighting3d3Uniform { Lighting3d3Struct lighting3; };
layout(set = 0, binding = 3) uniform Light3dsUniform { Light3dStruct lights[LIGHTS_MAX]; };
layout(set = 0, binding = 4) uniform ShadowMatricesUniform { mat4 shadowMatrices[SHADOW_MATRICES_MAX]; };
layout(set = 0, binding = 5) uniform texture2D depthTexture;
layout(set = 0, binding = 6) uniform texture2DArray shadowTextures;
layout(set = 0, binding = 7) uniform textureCubeArray shadowMaps;
layout(set = 0, binding = 8) uniform texture2DArray shadowCascades[SHADOW_CASCADES_MAX];
layout(set = 0, binding = 9) uniform texture3D fogNoiseTexture;
layout(set = 0, binding = 10) uniform texture2D shadowVistas[SHADOW_CASCADES_MAX];

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;
layout(set = 1, binding = 2) uniform sampler fogNoiseSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec3 frag;

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

bool clipRayToReach(vec3 origin, vec3 direction, float rayLength, vec3 center, float radius, out float enter, out float exit)
{
    // find where a ray enters and leaves a light's reach, clipped to the ray, failing where it misses it
    vec3 toOrigin = origin - center;
    float b = dot(toOrigin, direction);
    float c = dot(toOrigin, toOrigin) - radius * radius;
    float discriminant = b * b - c;
    enter = 0.0;
    exit = 0.0;
    if (discriminant <= 0.0) return false;
    float root = sqrt(discriminant);
    enter = max(-b - root, 0.0);
    exit = min(-b + root, rayLength);
    return exit > enter;
}

bool clipRayToCone(vec3 origin, vec3 direction, vec3 apex, vec3 axis, float halfAngle, inout float enter, inout float exit)
{
    // narrow where a ray enters and leaves a light's reach to the part inside its cone, failing where it misses it,
    // leaving cones that open to a half-space or more as they are since what's inside those may not be a single span
    if (halfAngle >= PI * 0.5) return true;
    vec3 toOrigin = origin - apex;
    float cosine = cos(halfAngle);
    float cosineSquared = cosine * cosine;
    float directionAxial = dot(direction, axis);
    float originAxial = dot(toOrigin, axis);

    // solve for where the ray crosses the cone and its mirror image behind the apex, in a form that stays precise when
    // the ray runs nearly along the cone's side
    float a = directionAxial * directionAxial - cosineSquared;
    if (abs(a) < 0.00001) a = a < 0.0 ? -0.00001 : 0.00001;
    float b = originAxial * directionAxial - cosineSquared * dot(toOrigin, direction);
    float c = originAxial * originAxial - cosineSquared * dot(toOrigin, toOrigin);
    float discriminant = b * b - a * c;
    if (a < 0.0 && discriminant <= 0.0) return false;
    float q = -(b + (b < 0.0 ? -1.0 : 1.0) * sqrt(max(discriminant, 0.0)));
    if (q == 0.0) return true; // the ray runs through the apex
    float crossingA = q / a;
    float crossingB = c / q;
    float crossingMin = min(crossingA, crossingB);
    float crossingMax = max(crossingA, crossingB);

    // a ray steeper than the cone's side is inside between its crossings, when that's not in the mirror image, while a
    // shallower one stays inside past its last crossing or until its first, going by which way it runs
    if (a < 0.0)
    {
        if (originAxial + directionAxial * (crossingMin + crossingMax) * 0.5 <= 0.0) return false;
        enter = max(enter, crossingMin);
        exit = min(exit, crossingMax);
    }
    else if (directionAxial > 0.0) enter = max(enter, crossingMax);
    else exit = min(exit, crossingMin);
    return exit > enter;
}

float computeFogLodBias()
{
    // compute log2 of how many of the noise's texels a pixel covers per meter of distance from the eye
    float resolution = float(textureSize(sampler3D(fogNoiseTexture, fogNoiseSampler), 0).x);
    float pixelHeight = float(textureSize(sampler2D(depthTexture, unfilteredSampler), 0).y);
    float pixelAngle = 2.0 / (abs(eye.projection[1][1]) * pixelHeight);
    return log2(pixelAngle * resolution / max(lighting.foggingVarianceScale, 0.0001));
}

float computeFogHeightDensityAt(float height)
{
    // compute the density of fog that thins exponentially above its base height, relative to its density at its base
    if (lighting.foggingHeightFalloff <= 0.0) return 1.0;
    return exp(-clamp((height - lighting.foggingBaseHeight) * lighting.foggingHeightFalloff, -FOG_HEIGHT_EXPONENT_MAX, FOG_HEIGHT_EXPONENT_MAX));
}

float computeFogDensity(vec3 position, float fogLodBias)
{
    // thin fog with height, then vary its density around that by tiled noise that drifts with the wind
    float density = computeFogHeightDensityAt(position.y);
    if (lighting.foggingVariance <= 0.0 || lighting.foggingVarianceScale <= 0.0) return density;

    // choose the noise's mip level from how much of it a pixel covers at the position's distance, keeping it sharp up
    // close and averaging it out only where it's finer than a pixel
    float lod = max(log2(length(position - eye.center)) + fogLodBias, 0.0);

    // sample the noise
    vec3 coords = (position + lighting.foggingVarianceOffset) / lighting.foggingVarianceScale;
    float noise = textureLod(sampler3D(fogNoiseTexture, fogNoiseSampler), coords, lod).r;
    return density * max(1.0 + (noise - 0.5) * FOG_VARIANCE_CONTRAST * lighting.foggingVariance, 0.0);
}

vec3 computeFogAccumPoint(vec4 position, Light3dStruct light, float fogLodBias)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 stopPosition = position.xyz;
    vec3 rayVector = stopPosition - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // march only where the ray passes within the light's reach so that a small light isn't missed between steps or
    // diluted by the rest of the ray
    float reachEnter, reachExit;
    if (!clipRayToReach(startPosition, rayDirection, rayLength, light.origin, light.cutoff, reachEnter, reachExit)) return vec3(0.0);
    startPosition += rayDirection * reachEnter;
    rayLength = reachExit - reachEnter;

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
            result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * falloff;
            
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
                result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * falloff;
            }
            
            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }

    // fin
    return smoothstep(0.0, 1.0, result / validSteps) * light.color * light.brightness * lighting.ssvfIntensity;
}

vec3 computeFogAccumSpot(vec4 position, Light3dStruct light, float fogLodBias)
{
    // compute ray info
    vec3 startPosition = eye.center;
    vec3 rayVector = position.xyz - startPosition;
    float rayLength = length(rayVector);
    vec3 rayDirection = rayVector / rayLength;

    // march only where the ray passes within the light's reach and cone so that a small or narrow light isn't missed
    // between steps or diluted by the rest of the ray
    float reachEnter, reachExit;
    if (!clipRayToReach(startPosition, rayDirection, rayLength, light.origin, light.cutoff, reachEnter, reachExit)) return vec3(0.0);
    if (!clipRayToCone(startPosition, rayDirection, light.origin, light.direction, light.coneOuter * 0.5, reachEnter, reachExit)) return vec3(0.0);
    startPosition += rayDirection * reachEnter;
    rayLength = reachExit - reachEnter;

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
            result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * falloff;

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
                result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * falloff;
            }

            // step
            validSteps += falloff > 0.0 ? 1.0 : 0.0;
            currentPosition += step;
        }
    }
    
    // fin
    return smoothstep(0.0, 1.0, result / validSteps) * light.color * light.brightness * lighting.ssvfIntensity;
}

vec3 computeFogAccumDirectional(vec4 position, Light3dStruct light, float fogLodBias)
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
            result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * stepLength;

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
                result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * stepLength;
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

float computeShadowCascadeSplit(float shadowCutoff, int cascade)
{
    // practical split scheme - a blend of logarithmic and uniform splits
    // NOTE: must match Math.ShadowCascadeSplit.
    float t = float(cascade + 1) / float(SHADOW_CASCADE_LEVELS);
    float splitLog = lighting.shadowNear * pow(shadowCutoff / lighting.shadowNear, t);
    float splitUniform = lighting.shadowNear + (shadowCutoff - lighting.shadowNear) * t;
    return mix(splitUniform, splitLog, lighting.shadowCascadeSplitLambda);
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

float sampleFogVisibilityVista(vec3 position, int shadowIndex)
{
    // returns -1.0 when the light has no vista shadow, as a zero matrix tells, or when the position falls outside its
    // map, otherwise whether light reaches it
    mat4 shadowMatrix = shadowMatrices[SHADOW_MATRICES_MAX - SHADOW_CASCADES_MAX + shadowIndex - SHADOW_TEXTURES_MAX];
    if (shadowMatrix[3][3] == 0.0) return -1.0;
    vec4 positionShadowClip = shadowMatrix * vec4(position, 1.0);
    vec3 shadowTexCoordsProj = positionShadowClip.xyz / positionShadowClip.w; // ndc space
    if (max(abs(shadowTexCoordsProj.x), abs(shadowTexCoordsProj.y)) >= 1.0 || shadowTexCoordsProj.z < 0.0) return -1.0;
    if (shadowTexCoordsProj.z >= 1.0) return 1.0;
    vec2 shadowTexCoords = shadowTexCoordsProj.xy * 0.5 + 0.5;
    float shadowDepth = texture(sampler2D(shadowVistas[shadowIndex - SHADOW_TEXTURES_MAX], filteredSampler), shadowTexCoords).x;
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
                    // cross-fade into the next cascade over the end of this one's depth range, or into the vista shadow past
                    // the last, toward unshadowed where there's none
                    bool last = i == SHADOW_CASCADE_LEVELS - 1;
                    float visibilityNext = last ? sampleFogVisibilityVista(position, shadowIndex) : sampleFogVisibilityCascade(position, shadowIndex, i + 1);
                    if (visibilityNext < 0.0) visibilityNext = last ? 1.0 : visibility;
                    visibility = mix(visibilityNext, visibility, smoothstep(0.0, 1.0, blend));
                }
                return visibility;
            }
        }
    }

    // beyond the cascades, the vista shadow where there is one
    float visibilityVista = sampleFogVisibilityVista(position, shadowIndex);
    return visibilityVista >= 0.0 ? visibilityVista : 1.0;
}

vec3 computeFogAccumCascaded(vec4 position, Light3dStruct light, float fogLodBias)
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
        result += computeFogDensity(currentPosition, fogLodBias) * fogMoment * stepLength * visibility;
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

void main()
{
    // initialize fog accumulation
    vec3 fogAccum = vec3(0.0);

    // retrieve depth
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;

    // prepare to vary fog's density
    float fogLodBias = computeFogLodBias();

    // recover position from depth, or where nothing was written so that the sky shows, the view direction along
    // which each light's fog is marched past the light's reach, which matches the fog of the scene beside it since
    // fog light is averaged along a ray rather than summed
    bool sky = depth == 0.0;
    vec4 position = sky ? vec4(0.0) : depthToPosition(depth, texCoords);
    vec3 skyDirection = vec3(0.0);
    if (sky)
    {
        vec4 rayView = eye.projectionInverse * vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
        skyDirection = normalize((eye.viewInverse * vec4(rayView.xyz / rayView.w, 0.0)).xyz);
    }

    // accumulate fog
    for (int i = 0; i < lighting3.lightsCount; ++i)
    {
        Light3dStruct light = lights[i];
        if (light.desireFog == 1)
        {
            // NOTE: a point or spot light reaches its cutoff from its origin, while a directional light's cutoff
            // bounds its shadows from the eye.
            float skyDistance = light.lightType < 2 ? length(light.origin - eye.center) + light.cutoff : light.cutoff;
            vec4 lightPosition = sky ? vec4(eye.center + skyDirection * skyDistance, 1.0) : position;
            switch (light.lightType)
            {
                case 0: { fogAccum += computeFogAccumPoint(lightPosition, light, fogLodBias); break; } // point
                case 1: { fogAccum += computeFogAccumSpot(lightPosition, light, fogLodBias); break; } // spot
                case 2: { fogAccum += computeFogAccumDirectional(lightPosition, light, fogLodBias); break; } // directional
                default: { fogAccum += computeFogAccumCascaded(lightPosition, light, fogLodBias); break; } // cascaded
            }
        }
    }

    // write fog accumulation
    frag = fogAccum;
}

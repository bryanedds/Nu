#version 450 core

const float SSRL_STEP_COUNT_MAX = 256;
const float SSRL_JITTER_RADIUS = 1.5;
const float SSRL_DEPTH_CUTOFF = 256.0;
const float SSRL_DEPTH_CUTOFF_MARGIN = 0.2;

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
};

struct SsrlStruct
{
    int frameIndex;
    int jitterEnabled;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform Lighting3dUniform { Lighting3dStruct lighting; };
layout(set = 0, binding = 2) uniform SsrlUniform { SsrlStruct ssrl; };
layout(set = 0, binding = 3) uniform texture2D depthTexture;
layout(set = 0, binding = 4) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 5) uniform texture2D materialTexture;
layout(set = 0, binding = 6) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 7) uniform texture2D clearCoatPlusTexture;
layout(set = 0, binding = 8) uniform texture2D lightAccumTexture;
layout(set = 0, binding = 9) uniform texture2D ambientTexture;
layout(set = 0, binding = 10) uniform texture2D irradianceTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 ssrlOut;
layout(location = 1) out float ssrlDistanceOut;

float saturate(float v)
{
    return clamp(v, 0.0f, 1.0);
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

// compute interleaved gradient noise in [0, 1) at the given fragment, varying it over frames
float interleavedGradientNoise(vec2 fragCoord)
{
    vec2 position = fragCoord + 5.588238 * float(ssrl.frameIndex);
    return fract(52.9829189 * fract(dot(position, vec2(0.06711056, 0.00583715))));
}

void computeSsrl(float depth, vec4 position, vec3 albedo, float roughness, float metallic, vec3 normal, float slope, inout vec3 specularScreen, inout float specularScreenWeight, inout float hitDistance)
{
    // compute view values
    vec4 positionView = eye.view * position;
    vec3 positionViewNormal = normalize(positionView.xyz);
    vec3 normalView = mat3(eye.view) * normal;
    vec3 reflectionView = reflect(positionViewNormal, normalView);
    vec4 startView = vec4(positionView.xyz, 1.0);
    vec4 stopView = vec4(positionView.xyz + reflectionView * lighting.ssrlDistanceCutoff, 1.0);
    float eyeDistanceFromPlane = abs(dot(normalView, positionView.xyz));

    // end the ray where it leaves the view since it may go on to pass behind the eye, where its projection flips
    vec4 startClip = eye.projection * startView;
    vec4 stopClip = eye.projection * stopView;
    vec4 startSides = vec4(startClip.w + startClip.xy, startClip.w - startClip.xy);
    vec4 stopSides = vec4(stopClip.w + stopClip.xy, stopClip.w - stopClip.xy);
    vec4 exits = startSides / max(startSides - stopSides, 0.0001);
    stopView = mix(startView, stopView, min(1.0, min(min(exits.x, exits.y), min(exits.z, exits.w))));

    // compute the fragment at which to start marching
    vec2 texSize = textureSize(sampler2D(depthTexture, unfilteredSampler), 0).xy;
    vec4 startFrag4 = eye.projection * startView;
    vec2 startFrag = startFrag4.xy / startFrag4.w;
    startFrag = startFrag * 0.5 + 0.5;
    startFrag *= texSize;

    // compute the fragment at which to end marching as well as total length
    vec4 stopFrag4 = eye.projection * stopView;
    vec2 stopFrag = stopFrag4.xy / stopFrag4.w;
    stopFrag = stopFrag * 0.5 + 0.5;
    stopFrag *= texSize;
    float lengthFrag = length(stopFrag - startFrag);

    // when jittering, offset the ray by up to the jitter radius in a direction that varies per pixel and per frame.
    // Since refinement finds the same crossing wherever the march starts, this is what varies which depth texels the
    // crossing lands in so that accumulating over time averages out the pattern they'd otherwise make
    if (ssrl.jitterEnabled == 1)
    {
        vec2 noise = vec2(interleavedGradientNoise(gl_FragCoord.xy), interleavedGradientNoise(gl_FragCoord.yx + 17.0));
        vec2 jitter = (noise * 2.0 - 1.0) * SSRL_JITTER_RADIUS;
        startFrag += jitter;
        stopFrag += jitter;
    }

    // initialize current fragment
    vec2 currentFrag = startFrag;
    vec2 currentTexCoords = currentFrag / texSize;
    float currentDepth = depth;
    vec4 currentPosition = position;
    vec4 currentPositionView = positionView;

    // compute fragment step amount
    float marchHorizontal = stopFrag.x - startFrag.x;
    float marchVertical = stopFrag.y - startFrag.y;
    bool shouldMarchHorizontal = abs(marchHorizontal) >= abs(marchVertical);
    float stepCount = min(abs(shouldMarchHorizontal ? marchHorizontal : marchVertical) * lighting.ssrlDetail, float(SSRL_STEP_COUNT_MAX));
    vec2 stepAmount = vec2(marchHorizontal, marchVertical) / max(stepCount, 0.001);

    // when jittering, offset the march's start by a fraction of a step that varies per pixel and per frame so that
    // accumulating over time averages out the banding of the march's steps
    if (ssrl.jitterEnabled == 1) currentFrag += stepAmount * interleavedGradientNoise(gl_FragCoord.xy);

    // march fragment until the ray passes behind geometry
    float currentProgressA = 0.0;
    float currentProgressB = 0.0;
    float currentDepthView = 0.0;
    bool inFrontPrevious = true;
    bool hit = false;
    float hitFade = 0.0;
    for(int i = 0;
        i < stepCount &&
        currentTexCoords.x >= 0.0 && currentTexCoords.x < 1.0 &&
        currentTexCoords.y >= 0.0 && currentTexCoords.y < 1.0;
        ++i)
    {
        // advance frag values, remembering the progress of the previous step
        currentProgressA = currentProgressB;
        currentFrag += stepAmount;
        currentTexCoords = currentFrag / texSize;
        currentDepth = texture(sampler2D(depthTexture, unfilteredSampler), currentTexCoords).r;
        currentPosition = depthToPosition(currentDepth, currentTexCoords);
        currentPositionView = eye.view * currentPosition;
        currentProgressB = length(currentFrag - startFrag) / lengthFrag;
        currentDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressB)); // NOTE: uses perspective correct interpolation for depth, but causes precision issues as ssrlDistanceCutoff increases.

        // compute depth delta based on view state
        float depthDelta = currentDepthView - -currentPositionView.z;

        // determine whether the ray crossed behind geometry since the last step. Thickness isn't tested here since a
        // coarse step can overshoot a thin band of acceptable thickness, leaving holes, so it's tested once refined
        bool inFront = currentDepth == 0.0 || depthDelta < 0.0;
        if (!inFront && inFrontPrevious)
        {
            // remember coarse values in case the refined hit is rejected
            vec2 coarseFrag = currentFrag;
            float coarseProgress = currentProgressB;

            // refine by binary searching between the last step in front of geometry and the first step behind it
            for (int j = 0; j < lighting.ssrlRefinementsMax; ++j)
            {
                // sample midway
                float currentProgressMid = (currentProgressA + currentProgressB) * 0.5;
                vec2 midFrag = mix(startFrag, stopFrag, currentProgressMid);
                vec2 midTexCoords = midFrag / texSize;
                float midDepth = texture(sampler2D(depthTexture, unfilteredSampler), midTexCoords).r;
                vec4 midPositionView = eye.view * depthToPosition(midDepth, midTexCoords);
                float midDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressMid));

                // narrow to whichever half contains the crossing
                if (midDepth != 0.0 && midDepthView - -midPositionView.z >= 0.0) currentProgressB = currentProgressMid;
                else currentProgressA = currentProgressMid;
            }

            // take refined values
            currentFrag = mix(startFrag, stopFrag, currentProgressB);
            currentTexCoords = currentFrag / texSize;
            currentDepth = texture(sampler2D(depthTexture, unfilteredSampler), currentTexCoords).r;
            currentPosition = depthToPosition(currentDepth, currentTexCoords);
            currentPositionView = eye.view * currentPosition;
            currentDepthView = -startView.z * -stopView.z / max(0.00001, mix(-stopView.z, -startView.z, currentProgressB));

            // accept refined hit when within acceptable thickness
            float refinedDepthDelta = currentDepthView - -currentPositionView.z;
            float refinedThickness = max(-currentPositionView.z * lighting.ssrlRayThickness, lighting.ssrlRayThickness);
            if (currentDepth != 0.0 && refinedDepthDelta >= 0.0 && refinedDepthDelta <= refinedThickness)
            {
                // fade hit as the ray lands further behind geometry so that hits near the edge of acceptable thickness
                // don't switch sharply between neighboring texels
                hit = true;
                hitFade = 1.0 - smoothstep(0.0, refinedThickness, refinedDepthDelta);
                break;
            }

            // otherwise the ray passed behind geometry rather than into it, so continue marching from the coarse step
            currentFrag = coarseFrag;
            currentProgressB = coarseProgress;
            currentTexCoords = currentFrag / texSize;
        }
        inFrontPrevious = inFront;
    }

    // shade hit
    if (hit)
    {
        // sample inputs
        vec3 albedo = texture(sampler2D(albedoPlusTexture, unfilteredSampler), currentTexCoords).rgb;
        vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), currentTexCoords);
        vec3 lightAccum = texture(sampler2D(lightAccumTexture, unfilteredSampler), currentTexCoords).rgb;
        vec3 irradiance = texture(sampler2D(irradianceTexture, unfilteredSampler), currentTexCoords).rgb;
        vec4 ambientColorAndBrightness = texture(sampler2D(ambientTexture, unfilteredSampler), currentTexCoords);

        // compute diffuse
        vec3 ambientColor = ambientColorAndBrightness.rgb;
        float ambientBrightness = ambientColorAndBrightness.a;
        vec3 ambientLight = ambientColor * ambientBrightness;
        vec3 diffuse = irradiance * albedo * ambientLight;

        // compute emission
        float emissionEncoded = min(material.a, 254.0 / 255.0); // NOTE: decodes what geometry passes encode as e / (1 + e).
        vec3 emission = vec3(emissionEncoded / (1.0 - emissionEncoded)) * albedo;

        // compute color
        specularScreen = (lightAccum + diffuse + emission) * lighting.ssrlIntensity + lighting.ssrlBoost;

        // compute weight
        specularScreenWeight =
            (1.0 - smoothstep(1.0 - lighting.ssrlRoughnessCutoffMargin, 1.0, roughness / lighting.ssrlRoughnessCutoff)) * // filter out as fragment reaches max roughness
            (1.0 - smoothstep(1.0 - SSRL_DEPTH_CUTOFF_MARGIN, 1.0, positionView.z / -SSRL_DEPTH_CUTOFF)) * // filter out as fragment reaches max depth
            (1.0 - smoothstep(1.0 - lighting.ssrlDistanceCutoffMargin, 1.0, length(currentPositionView - positionView) / lighting.ssrlDistanceCutoff)) * // filter out as reflection point reaches max distance from fragment
            (1.0 - smoothstep(1.0 - lighting.ssrlSlopeCutoffMargin, 1.0, slope / lighting.ssrlSlopeCutoff)) * // filter out as slope nears cutoff
            smoothstep(0.0, 0.01, eyeDistanceFromPlane) * // filter out as eye nears plane. TODO: expose edge B as uniform?
            smoothstep(0.0, lighting.ssrlEdgeHorizontalMargin, min(currentTexCoords.x, 1.0 - currentTexCoords.x)) *
            smoothstep(0.0, lighting.ssrlEdgeVerticalMargin, min(currentTexCoords.y, 1.0 - currentTexCoords.y)) *
            hitFade; // filter out as ray lands further behind geometry
        specularScreenWeight = clamp(specularScreenWeight, 0.0, 1.0);
        hitDistance = length(currentPosition.xyz - position.xyz);
    }
}

void main()
{
    // output no reflection by default, such as where no fragment was written
    ssrlOut = vec4(0.0);
    ssrlDistanceOut = 0.0;

    // ensure fragment was written
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    if (depth == 0.0) return;

    // recover position from depth
    vec4 position = depthToPosition(depth, texCoords);

    // retrieve remaining data from geometry buffers
    vec4 albedoPlus = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords);
    vec3 albedo = albedoPlus.rgb;
    bool static_ = albedoPlus.a > 0.5; // only reflect from static surfaces since history assumes they don't move
    vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), texCoords);
    vec3 normal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoords).xyz);
    vec2 clearCoatPlus = texture(sampler2D(clearCoatPlusTexture, unfilteredSampler), texCoords).rg;
    float clearCoat = clearCoatPlus.r;
    float clearCoatRoughness = clearCoatPlus.g;

    // compute materials, mixing clear coat roughness with roughness value
    float roughness = mix(material.r, clearCoatRoughness, clearCoat);
    float metallic = material.g;

    // compute specular term and weight from screen-space
    vec3 forward = vec3(eye.view[0][2], eye.view[1][2], eye.view[2][2]);
    float towardEye = dot(forward, normal);
    float slope = (1.0 - dot(normal, vec3(0.0, 1.0, 0.0))) * 0.5; // 0 facing up, 0.5 sideways, 1 down
    vec4 positionView = eye.view * position;
    vec3 specularScreen = vec3(0.0);
    float specularScreenWeight = 0.0;
    float hitDistance = 0.0;
    if (static_ && towardEye <= lighting.ssrlTowardEyeCutoff && -positionView.z <= SSRL_DEPTH_CUTOFF && roughness <= lighting.ssrlRoughnessCutoff && slope <= lighting.ssrlSlopeCutoff)
    {
        // compute ssrl for the fragment
        computeSsrl(depth, position, albedo, roughness, metallic, normal, slope, specularScreen, specularScreenWeight, hitDistance);
    }

    // write reflection, its color premultiplied by its weight so that it blends and filters linearly, and its distance
    ssrlOut = vec4(specularScreen * specularScreenWeight, specularScreenWeight);
    ssrlDistanceOut = hitDistance;
}

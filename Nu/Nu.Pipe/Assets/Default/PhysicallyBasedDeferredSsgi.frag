#version 450 core

const float PI = 3.141592654;
const int SSGI_SAMPLES_MAX = 32;
const int SSGI_STEPS_MAX = 64;
const int SSGI_REFINEMENTS = 4;
const float SSGI_NORMAL_OFFSET = 0.05; // how far rays start off their surface along its normal, keeping them from hitting it

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct SsgiStruct
{
    float intensity;
    float distanceMax;
    float rayThickness;
    float luminanceMax;
    int sampleCount;
    int stepCount;
    int frameIndex;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform SsgiUniform { SsgiStruct ssgi; };
layout(set = 0, binding = 2) uniform texture2D depthTexture;
layout(set = 0, binding = 3) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 4) uniform texture2D materialTexture;
layout(set = 0, binding = 5) uniform texture2D normalPlusTexture;
layout(set = 0, binding = 6) uniform texture2D lightAccumTexture;
layout(set = 0, binding = 7) uniform texture2D ambientTexture;
layout(set = 0, binding = 8) uniform texture2D irradianceTexture;
layout(set = 0, binding = 9) uniform texture2D ssaoTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

vec3 hash(uvec3 v)
{
    // pcg3d - three well-mixed random values in [0, 1) from three integers
    v = v * 1664525u + 1013904223u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    v ^= v >> 16u;
    v.x += v.y * v.z; v.y += v.z * v.x; v.z += v.x * v.y;
    return vec3(v) * (1.0 / 4294967296.0);
}

vec2 snapToTexel(vec2 texCoords, vec2 textureSize)
{
    // snap to the center of the geometry buffer texel a nearest sample at these coordinates reads, breaking ties at
    // reduced resolution consistently (see the ssao shader)
    return (floor(texCoords * textureSize + 0.25) + 0.5) / textureSize;
}

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

// project a march's world position into tex coords and depth
vec3 projectMarch(vec3 position)
{
    vec4 positionView = eye.view * vec4(position, 1.0);
    vec4 clip = eye.projection * positionView;
    return vec3(clip.xy / clip.w * 0.5 + 0.5, -positionView.z);
}

vec3 computeRadiance(vec2 texCoords)
{
    // retrieve the surface's lighting and material
    vec3 lightAccum = texture(sampler2D(lightAccumTexture, unfilteredSampler), texCoords).rgb;
    vec3 albedo = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords).rgb;
    vec4 material = texture(sampler2D(materialTexture, unfilteredSampler), texCoords);
    vec4 ambientColorAndBrightness = texture(sampler2D(ambientTexture, unfilteredSampler), texCoords);
    vec3 irradiance = texture(sampler2D(irradianceTexture, unfilteredSampler), texCoords).rgb;
    float ssao = texture(sampler2D(ssaoTexture, unfilteredSampler), texCoords).r;

    // compute the surface's diffuse ambient light as the coloring pass does, less its fresnel and ambient boost
    float metallic = material.g;
    float ambientOcclusion = material.b * ssao;
    vec3 ambientLight = ambientColorAndBrightness.rgb * ambientColorAndBrightness.a * ambientOcclusion;
    vec3 diffuse = (1.0 - metallic) * irradiance * albedo * ambientLight;

    // compute the surface's emission
    float emissionEncoded = min(material.a, 254.0 / 255.0); // NOTE: decodes what geometry passes encode as e / (1 + e).
    vec3 emission = vec3(emissionEncoded / (1.0 - emissionEncoded)) * albedo;

    // the light leaving the surface this frame - its direct light, diffuse ambient light and emission
    return lightAccum + diffuse + emission;
}

void main()
{
    // ensure fragment was written
    vec2 geometrySize = vec2(textureSize(sampler2D(depthTexture, unfilteredSampler), 0));
    vec2 texCoordsSnapped = snapToTexel(texCoords, geometrySize);
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoordsSnapped).r;
    if (depth == 0.0) discard;

    // only illuminate static surfaces since history assumes they don't move (see the ssrl shader)
    bool static_ = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoordsSnapped).a > 0.5;
    if (!static_) discard;

    // recover position and normal, and build a basis around the normal to orient ray directions by
    vec4 position = depthToPosition(depth, texCoordsSnapped);
    vec3 normal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoordsSnapped).xyz);
    vec3 tangent = normalize(cross(normal, abs(normal.y) < 0.999 ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0)));
    vec3 bitangent = cross(normal, tangent);

    // gather the light reaching the surface from what its rays hit on screen
    int sampleCount = clamp(ssgi.sampleCount, 0, SSGI_SAMPLES_MAX);
    int stepCount = clamp(ssgi.stepCount, 1, SSGI_STEPS_MAX);
    vec3 origin = position.xyz + normal * SSGI_NORMAL_OFFSET;
    vec3 radianceSum = vec3(0.0);

    // spread the rays of each 4x4 tile of pixels evenly over the hemisphere so that averaging nearby pixels averages
    // evenly spread rays, giving each pixel its own share of the tile's rays and the tile a random rotation of them,
    // continuing the tile's sequence from frame to frame so that accumulating over time averages evenly spread rays too
    uvec2 pixel = uvec2(gl_FragCoord.xy);
    uint tileIndex = (pixel.x % 4u) + 4u * (pixel.y % 4u);
    vec3 tileRotation = hash(uvec3(pixel / 4u, 0u));
    uint frameRayOffset = uint(sampleCount) * uint(ssgi.frameIndex);
    for (int i = 0; i < sampleCount; ++i)
    {
        // draw this ray's values from the tile's low-discrepancy sequence (the r3 sequence)
        float rayIndex = float(tileIndex + 16u * (frameRayOffset + uint(i)));
        vec3 u = fract(tileRotation + rayIndex * vec3(0.8191725134, 0.6710436067, 0.5497004779));

        // pick a cosine-weighted direction over the hemisphere around the normal so that the average of what rays see
        // is the diffuse light arriving
        float radius = sqrt(u.x);
        float angle = 2.0 * PI * u.y;
        vec3 direction = tangent * (radius * cos(angle)) + bitangent * (radius * sin(angle)) + normal * sqrt(max(1.0 - u.x, 0.0));

        // march the ray across the depth buffer, jittering where along its first step it starts
        float marchDistancePrevious = 0.0;
        bool marchBehindPrevious = false;
        for (int j = 0; j < stepCount; ++j)
        {
            // project the march's position to the screen, stopping where it leaves the screen, its steps lengthening
            // quadratically so that they're fine near the surface where contact matters most
            float progress = (float(j) + u.z) / float(stepCount);
            float marchDistance = ssgi.distanceMax * progress * progress;
            float marchDistanceNear = marchDistancePrevious;
            marchDistancePrevious = marchDistance;
            vec3 march = projectMarch(origin + direction * marchDistance);
            if (march.z <= 0.0) break;
            if (march.x < 0.0 || march.x > 1.0 || march.y < 0.0 || march.y > 1.0) break;

            // pass on until the march is behind a surface
            float sceneDepth = texture(sampler2D(depthTexture, unfilteredSampler), march.xy).r;
            bool marchBehind = sceneDepth != 0.0 && march.z > sceneDepth;
            bool marchCrossed = marchBehind && !marchBehindPrevious;
            marchBehindPrevious = marchBehind;
            if (!marchBehind) continue;

            // refine where the march went behind the surface by halving the step that took it there
            float marchDistanceFar = marchDistance;
            for (int k = 0; k < SSGI_REFINEMENTS && marchCrossed; ++k)
            {
                float marchDistanceMiddle = (marchDistanceNear + marchDistanceFar) * 0.5;
                vec3 marchMiddle = projectMarch(origin + direction * marchDistanceMiddle);
                float sceneDepthMiddle = texture(sampler2D(depthTexture, unfilteredSampler), marchMiddle.xy).r;
                if (sceneDepthMiddle != 0.0 && marchMiddle.z > sceneDepthMiddle)
                {
                    marchDistanceFar = marchDistanceMiddle;
                    march = marchMiddle;
                    sceneDepth = sceneDepthMiddle;
                }
                else marchDistanceNear = marchDistanceMiddle;
            }

            // hit the surface when the march is just behind it, measuring how far behind along the surface's normal so
            // that surfaces seen edge-on aren't missed, and taking surfaces to be at least as thick as the step that
            // remains, otherwise passing on behind what's thicker, as the march may come back out
            vec2 hitTexCoords = snapToTexel(march.xy, geometrySize);
            vec3 hitPosition = depthToPosition(sceneDepth, hitTexCoords).xyz;
            vec3 hitNormal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), hitTexCoords).xyz);
            float behind = dot(hitPosition - (origin + direction * marchDistanceFar), hitNormal);
            float stepLength = marchDistanceFar - marchDistanceNear;
            if (behind >= 0.0 && behind < max(ssgi.rayThickness, stepLength))
            {
                // take light only from surfaces that face the ray, the unseen backs of others just blocking it
                if (dot(direction, hitNormal) < 0.0)
                {
                    // cap the light the ray found by its luminance, keeping its hue, so that the rare rays that hit
                    // something very bright don't swing the average from frame to frame
                    vec3 radiance = computeRadiance(hitTexCoords);
                    float luminance = dot(radiance, vec3(0.2126, 0.7152, 0.0722));
                    if (luminance > ssgi.luminanceMax) radiance *= ssgi.luminanceMax / luminance;
                    radianceSum += radiance;
                }
                break;
            }
        }
    }

    // write the average light arriving, which the albedo then scales as diffuse light leaving
    frag = vec4(sampleCount > 0 ? radianceSum / float(sampleCount) * ssgi.intensity : vec3(0.0), 1.0);
}

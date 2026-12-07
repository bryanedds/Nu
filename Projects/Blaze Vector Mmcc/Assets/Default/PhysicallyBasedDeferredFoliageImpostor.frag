#version 450 core

// Writes foliage impostors to the geometry buffers as PhysicallyBasedDeferredFoliage.frag writes foliage, blending the
// four atlas frames chosen by PhysicallyBasedDeferredFoliageImpostor.vert by their shares, each weighted by its albedo
// alpha so that frames showing nothing don't dim the others. The normal atlas holds object space normals, which turn
// by the instance's rotation, along with depths in its alpha, by which each pixel moves toward or away from the eye to
// where its leaf was so that it's lit and shadowed there. The albedo atlas already holds the model's vertex colors.
// Since the card rasterizes at the near side of the bounding sphere, a leaf's depth only ever lies at or beyond the
// card's, which this promises with depth_less (depth being reversed) so that hidden pixels are rejected unshaded.

const float GAMMA = 2.2;
const float ALBEDO_ALPHA_MIN = 0.3; // must match Constants.Foliage.AlbedoAlphaMin
const float DITHER[16] = float[16]( // 4x4 ordered dither thresholds, centered in their intervals
    0.5 / 16.0, 8.5 / 16.0, 2.5 / 16.0, 10.5 / 16.0,
    12.5 / 16.0, 4.5 / 16.0, 14.5 / 16.0, 6.5 / 16.0,
    3.5 / 16.0, 11.5 / 16.0, 1.5 / 16.0, 9.5 / 16.0,
    15.5 / 16.0, 7.5 / 16.0, 13.5 / 16.0, 5.5 / 16.0);

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };

layout(set = 1, binding = 0) uniform texture2D albedoTexture;
layout(set = 1, binding = 1) uniform texture2D roughnessTexture;
layout(set = 1, binding = 2) uniform texture2D metallicTexture;
layout(set = 1, binding = 3) uniform texture2D ambientOcclusionTexture;
layout(set = 1, binding = 4) uniform texture2D emissionTexture;
layout(set = 1, binding = 5) uniform texture2D normalTexture;
layout(set = 1, binding = 6) uniform texture2D subdermalTexture;
layout(set = 1, binding = 7) uniform texture2D finenessTexture;
layout(set = 1, binding = 8) uniform texture2D scatterTexture;

layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;

layout(location = 0) in vec4 position;
layout(location = 1) in vec4 frameCoords01;
layout(location = 2) in vec4 frameCoords23;
layout(location = 3) flat in vec4 frameIndices01;
layout(location = 4) flat in vec4 frameIndices23;
layout(location = 5) flat in vec4 frameWeights;
layout(location = 6) flat in vec4 albedo;
layout(location = 7) flat in vec4 material;
layout(location = 8) flat in vec4 material2;
layout(location = 9) flat in vec4 subsurfacePlus;
layout(location = 10) flat in mat3 rotation;
layout(location = 13) flat in vec2 fades;
layout(location = 14) flat in float frames;
layout(location = 15) flat in vec3 depthOffset;

layout(depth_less) out float gl_FragDepth;

layout(location = 0) out float depthOut;
layout(location = 1) out vec4 albedoPlusOut;
layout(location = 2) out vec4 materialOut;
layout(location = 3) out vec4 normalPlusOut;
layout(location = 4) out vec4 subdermalPlusOut;
layout(location = 5) out vec4 scatterPlusOut;
layout(location = 6) out vec4 clearCoatPlusOut;
layout(location = 7) out vec4 userDefinedBufferOut;

// NOTE: algorithm from Chapter 16 of OpenGL Shading Language.
vec3 saturate(vec3 rgb, float adjustment)
{
    const vec3 w = vec3(0.2125, 0.7154, 0.0721);
    vec3 intensity = vec3(dot(rgb, w));
    return mix(intensity, rgb, adjustment);
}

// whether frame coordinates fall within their frame, outside of which a frame shows nothing
bool frameCovers(vec2 coords)
{
    return all(greaterThanEqual(coords, vec2(0.0))) && all(lessThanEqual(coords, vec2(1.0)));
}

void main()
{
    // discard by the level of detail fades, keeping the dither thresholds the instance has faded in past and not yet
    // faded out past, which the levels on either side of a band split between them
    ivec2 ditherCoords = ivec2(gl_FragCoord.xy) & 3;
    float dither = DITHER[ditherCoords.y * 4 + ditherCoords.x];
    if (dither >= fades.x || dither < 1.0 - fades.y) discard;

    // blend the frames, each by its share weighted by its albedo alpha
    vec2 coords[4] = vec2[4](frameCoords01.xy, frameCoords01.zw, frameCoords23.xy, frameCoords23.zw);
    vec2 indices[4] = vec2[4](frameIndices01.xy, frameIndices01.zw, frameIndices23.xy, frameIndices23.zw);
    float weights[4] = float[4](frameWeights.x, frameWeights.y, frameWeights.z, frameWeights.w);
    float alpha = 0.0;
    vec3 albedoSum = vec3(0.0);
    vec3 normalSum = vec3(0.0);
    float roughnessSum = 0.0;
    vec4 scatterSum = vec4(0.0);
    float depthSum = 0.0;
    for (int i = 0; i < 4; ++i)
    {
        if (weights[i] > 0.0 && frameCovers(coords[i]))
        {
            vec2 atlasCoords = (indices[i] + coords[i]) / frames;
            vec4 albedoSample = texture(sampler2D(albedoTexture, materialRepeatSampler), atlasCoords);
            float weight = weights[i] * albedoSample.a;
            alpha += weight;
            albedoSum += albedoSample.rgb * weight;
            vec4 normalSample = texture(sampler2D(normalTexture, materialRepeatSampler), atlasCoords) * 2.0 - 1.0;
            normalSum += normalSample.xyz * weight;
            depthSum += normalSample.w * weight;
            roughnessSum += texture(sampler2D(roughnessTexture, materialRepeatSampler), atlasCoords).r * weight;
            scatterSum += texture(sampler2D(scatterTexture, materialRepeatSampler), atlasCoords) * weight;
        }
    }
    if (alpha < ALBEDO_ALPHA_MIN) discard;
    float coverage = 1.0 / alpha;

    // move to the depth of the leaf, writing it no nearer than the card to keep the promise of depth_less
    vec4 positionLeaf = vec4(position.xyz + depthOffset * min(depthSum * coverage, 1.0), 1.0);
    vec4 positionLeafClip = eye.viewProjection * positionLeaf;
    gl_FragDepth = min(positionLeafClip.z / positionLeafClip.w, gl_FragCoord.z);
    depthOut = -(eye.view * positionLeaf).z;

    // compute albedo, marking whether the surface accepts snow cover (only static surfaces do)
    albedoPlusOut = vec4(pow(albedoSum * coverage, vec3(GAMMA)) * albedo.rgb, material2.z);

    // compute normal and ignore local light maps
    normalPlusOut.xyz = normalize(rotation * normalSum);
    normalPlusOut.w = material2.x;

    // compute remaining material properties
    materialOut = vec4(roughnessSum * coverage * material.r, 0.0, material.b, 0.0);

    // compute subsurface scattering properties as PhysicallyBasedDeferredFoliage.frag does, without the subdermal and
    // fineness textures that impostors don't bake
    float scatterType = subsurfacePlus.g;
    if (scatterType != 0.0) // not no scatter
    {
        float finenessOffset = subsurfacePlus.r;
        subdermalPlusOut.rgb = saturate(albedoPlusOut.rgb, 1.5);
        subdermalPlusOut.a = clamp(finenessOffset, 0.0, 1.5);
        vec4 scatter = scatterSum * coverage;
        if (scatter.a < 0.5)
            scatterPlusOut.rgb =
                scatterType > 0.09 && scatterType < 0.11 ?
                vec3(1, 0.25, 0.04) : // skin scatter
                vec3(0.6, 1, 0.06); // foliage scatter
        else scatterPlusOut.rgb = scatter.rgb;
        scatterPlusOut.a = scatterType;
    }
    else
    {
        subdermalPlusOut = vec4(0.0);
        scatterPlusOut = vec4(0.0);
    }

    // write zero to clear coat buffer
    clearCoatPlusOut = vec4(0.0);

    // write zero to user-defined buffer
    userDefinedBufferOut = vec4(0.0);
}

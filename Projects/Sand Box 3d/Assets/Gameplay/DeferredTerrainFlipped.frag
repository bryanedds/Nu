#version 450 core

const float GAMMA = 2.2;
const int TERRAIN_LAYERS_MAX = 6;
const int TERRAIN_VERTEX_FIELDS = 19; // must match PhysicallyBased.TerrainVertexFieldCount
const float TERRAIN_LAYER_BLEND_MIN = 0.001; // least blend at which a layer is sampled
const float SAA_VARIANCE = 0.1; // TODO: consider exposing as terrainFrag config property.
const float SAA_THRESHOLD = 0.1; // TODO: consider exposing as terrainFrag config property.

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct TerrainFragStruct
{
    int layersCount;
    int lightShadowSamples;
    float lightShadowBias;
    float lightShadowSampleScalar;
    float lightShadowExponent;
    float lightShadowDensity;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform TerrainFragUniform { TerrainFragStruct terrainFrag; };

layout(set = 1, binding = 0) uniform texture2D albedoTextures[TERRAIN_LAYERS_MAX];
layout(set = 1, binding = 1) uniform texture2D roughnessTextures[TERRAIN_LAYERS_MAX];
layout(set = 1, binding = 2) uniform texture2D ambientOcclusionTextures[TERRAIN_LAYERS_MAX];
layout(set = 1, binding = 3) uniform texture2D normalTextures[TERRAIN_LAYERS_MAX];
layout(set = 1, binding = 4) uniform texture2D userDefinedImageTextures[TERRAIN_LAYERS_MAX];
layout(set = 1, binding = 5) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 6) uniform texture2D userDefinedImage1Texture;

layout(set = 2, binding = 0) uniform sampler unfilteredSampler;
layout(set = 2, binding = 1) uniform sampler filteredSampler;
layout(set = 2, binding = 2) uniform sampler materialRepeatSampler;
layout(set = 2, binding = 3) uniform sampler materialRepeatMirrorSampler;
layout(set = 2, binding = 4) uniform sampler materialClampToEdge;
layout(set = 2, binding = 5) uniform sampler materialClampToBorder;

layout(set = 3, binding = 0) readonly buffer TerrainVerticesBuffer { float terrainVertices[]; };

layout(location = 0) in vec4 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec2 coords;
layout(location = 3) flat in mat3 normalMatrix;
layout(location = 6) flat in vec4 albedo;
layout(location = 7) flat in vec4 material;
layout(location = 8) flat in vec4 material2;
layout(location = 9) flat in vec4 userDefinedSettings[2];
layout(location = 11) flat in int resolutionX;

layout(location = 0) out float depthOut;
layout(location = 1) out vec4 albedoPlusOut;
layout(location = 2) out vec4 materialOut;
layout(location = 3) out vec4 normalPlusOut;
layout(location = 4) out vec4 subdermalPlusOut;
layout(location = 5) out vec4 scatterPlusOut;
layout(location = 6) out vec4 clearCoatPlusOut;
layout(location = 7) out vec4 userDefinedBufferOut;

vec3 decodeNormal(vec2 normalEncoded)
{
    vec2 xy = normalEncoded * 2.0 - 1.0;
    float z = sqrt(max(0.0, 1.0 - dot(xy, xy)));
    return normalize(vec3(xy, z));
}

void sampleTerrainVertices(out vec3 normal, out vec3 tint, out vec4 blends[2])
{
    // find the terrain's grid cell containing the fragment
    int resolutionY = terrainVertices.length() / (TERRAIN_VERTEX_FIELDS * resolutionX);
    vec2 cell = clamp(floor(coords), vec2(0.0), vec2(resolutionX - 2, resolutionY - 2));
    vec2 offset = clamp(coords - cell, 0.0, 1.0);
    int index = int(cell.y) * resolutionX + int(cell.x);

    // weigh the vertices of the cell's triangle containing the fragment, the cell splitting along its (x + 1, y) to
    // (x, y + 1) diagonal, so that the result matches drawing the terrain at full resolution
    ivec3 indices;
    vec3 weights;
    if (offset.x + offset.y <= 1.0)
    {
        indices = ivec3(index, index + 1, index + resolutionX);
        weights = vec3(1.0 - offset.x - offset.y, offset.x, offset.y);
    }
    else
    {
        indices = ivec3(index + resolutionX + 1, index + resolutionX, index + 1);
        weights = vec3(offset.x + offset.y - 1.0, 1.0 - offset.x, 1.0 - offset.y);
    }

    // blend the weighed vertices' normals, tints, and blends
    normal = vec3(0.0);
    tint = vec3(0.0);
    blends[0] = vec4(0.0);
    blends[1] = vec4(0.0);
    for (int i = 0; i < 3; ++i)
    {
        int fields = indices[i] * TERRAIN_VERTEX_FIELDS;
        float weight = weights[i];
        normal += vec3(terrainVertices[fields + 5], terrainVertices[fields + 6], terrainVertices[fields + 7]) * weight;
        tint += vec3(terrainVertices[fields + 8], terrainVertices[fields + 9], terrainVertices[fields + 10]) * weight;
        blends[0] += vec4(terrainVertices[fields + 11], terrainVertices[fields + 12], terrainVertices[fields + 13], terrainVertices[fields + 14]) * weight;
        blends[1] += vec4(terrainVertices[fields + 15], terrainVertices[fields + 16], terrainVertices[fields + 17], terrainVertices[fields + 18]) * weight;
    }
}

void main()
{
    // look up the attributes on the terrain's full-resolution grid, keeping their detail however coarsely it's drawn
    vec3 normalLocal;
    vec3 tint;
    vec4 blends[2];
    sampleTerrainVertices(normalLocal, tint, blends);

    // compute spatial converters
    vec3 q1 = dFdx(position.xyz);
    vec3 q2 = dFdy(position.xyz);
    vec2 st1 = dFdx(texCoords);
    vec2 st2 = dFdy(texCoords);
    vec3 normal = normalize(normalMatrix * normalLocal);
    float winding = st1.s * st2.t - st2.s * st1.t < 0.0 ? -1.0 : 1.0; // negative where the texture appears mirrored
    vec3 tangent = normalize(q1 * st2.t - q2 * st1.t) * winding;
    vec3 imageUp = (q1 * st2.s - q2 * st1.s) * winding;
    tangent = normalize(tangent - normal * dot(normal, tangent));
    vec3 binormal = cross(normal, tangent);
    binormal = dot(binormal, imageUp) < 0.0 ? -binormal : binormal; // up the image however the terrain lays it out
    mat3 toWorld = mat3(tangent, binormal, normal);

    // compute albedo and material blends, skipping the layers that barely blend in and sampling with explicit
    // gradients since implicit ones are undefined in the non-uniform control flow this creates
    vec4 albedoBlend = vec4(0.0);
    float roughnessBlend = 0.0;
    float ambientOcclusionBlend = 0.0;
    vec3 normalBlend = vec3(0.0);
    for (int i = 0; i < min(terrainFrag.layersCount, TERRAIN_LAYERS_MAX); ++i)
    {
        float blend = blends[i/4][i%4];
        if (blend >= TERRAIN_LAYER_BLEND_MIN)
        {
            albedoBlend += textureGrad(sampler2D(userDefinedImage0Texture, materialRepeatSampler), texCoords, st1, st2) * blend;
            vec4 roughness = textureGrad(sampler2D(roughnessTextures[i], materialRepeatSampler), texCoords, st1, st2);
            roughnessBlend += (roughness.a == 1.0f ? roughness.r : roughness.a) * blend;
            ambientOcclusionBlend += textureGrad(sampler2D(ambientOcclusionTextures[i], materialRepeatSampler), texCoords, st1, st2).b * blend;
            normalBlend += decodeNormal(textureGrad(sampler2D(normalTextures[i], materialRepeatSampler), texCoords, st1, st2).xy) * blend;
        }
    }

    // compute normal and ignore local light maps
    normalPlusOut.xyz = normalize(toWorld * normalize(normalBlend));
    normalPlusOut.w = material2.x;

    // compute roughness with specular anti-aliasing (Tokuyoshi & Kaplanyan 2019)
    // NOTE: the SAA algo also includes derivative scalars that are currently not utilized here due to lack of need -
    // https://github.com/google/filament/blob/d7b44a2585a7ce19615dbe226501acc3fe3f0c16/shaders/src/surface_shading_lit.fs#L41-L42
    float roughness = roughnessBlend;
    vec3 du = dFdx(normalPlusOut.xyz);
    vec3 dv = dFdy(normalPlusOut.xyz);
    float variance = SAA_VARIANCE * (dot(du, du) + dot(dv, dv));
    float roughnessKernal = min(2.0 * variance, SAA_THRESHOLD);
    float roughnessPerceptual = roughness * roughness;
    float roughnessPerceptualSquared = clamp(roughnessPerceptual * roughnessPerceptual + roughnessKernal, 0.0, 1.0);
    roughness = sqrt(sqrt(roughnessPerceptualSquared));

    // populate remaining outputs, marking whether the surface accepts snow cover (only static surfaces do)
    depthOut = -(eye.view * position).z;
    albedoPlusOut = vec4(vec3(userDefinedSettings[0][0]) - pow(albedoBlend.rgb, vec3(GAMMA)) * tint * albedo.rgb, material2.z);
    materialOut = vec4(roughness * material.g, 0.0, ambientOcclusionBlend * material.b, 0.0);
    subdermalPlusOut = vec4(0.0);
    scatterPlusOut = vec4(0.0);
    clearCoatPlusOut = vec4(0.0);
    userDefinedBufferOut = vec4(0.0);
}

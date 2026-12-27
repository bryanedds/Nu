#version 450 core

const int TEX_COORDS_OFFSET_VERTS = 6;
const int TERRAIN_LAYERS_MAX = 6;
const int TERRAIN_VERTEX_FIELDS = 19; // must match PhysicallyBased.TerrainVertexFieldCount
const int TERRAIN_PATCH_CELLS = 32; // cells across each side of a quadtree patch (Constants.Render.TerrainPatchCells)
const float TERRAIN_LEVEL_RANGE = 128.0; // distance each level reaches in cells (Constants.Render.TerrainLevelRange)
const float TERRAIN_MORPH_BEGIN = 0.85; // portion of a level's range where its vertices begin morphing onto the next's

const vec2 TEX_COORDS_OFFSET_FILTERS[TEX_COORDS_OFFSET_VERTS] =
    vec2[TEX_COORDS_OFFSET_VERTS](
        vec2(1,1),
        vec2(0,1),
        vec2(0,0),
        vec2(1,1),
        vec2(0,0),
        vec2(1,0));

const vec2 TEX_COORDS_OFFSET_FILTERS_2[TEX_COORDS_OFFSET_VERTS] =
    vec2[TEX_COORDS_OFFSET_VERTS](
        vec2(0,0),
        vec2(1,0),
        vec2(1,1),
        vec2(0,0),
        vec2(1,1),
        vec2(0,1));

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct TerrainStruct
{
    int layersCount;
    int lightShadowSamples;
    float lightShadowBias;
    float lightShadowSampleScalar;
    float lightShadowExponent;
    float lightShadowDensity;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform TerrainUniform { TerrainStruct terrain; };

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

layout(push_constant) uniform TerrainMorphConstants
{
    vec3 origin;
    float cellSize;
    ivec2 resolution;
    int levelMax;
} terrainMorph;

layout(location = 6) in mat4 model;
layout(location = 10) in vec4 texCoordsOffset;
layout(location = 11) in vec4 albedo;
layout(location = 12) in vec4 material;
layout(location = 13) in vec4 material2;
layout(location = 14) in vec4 terrainPatch; // the patch's least texel (x, y) and level
layout(location = 16) in vec4 reservedSettings;
layout(location = 17) in vec4 userDefinedSettings[2];

layout(location = 0) out vec4 positionOut;
layout(location = 1) out vec2 texCoordsOut;
layout(location = 2) out vec2 coordsOut;
layout(location = 3) flat out mat3 normalMatrixOut;
layout(location = 6) flat out vec4 albedoOut;
layout(location = 7) flat out vec4 materialOut;
layout(location = 8) flat out vec4 material2Out;
layout(location = 9) flat out vec4 userDefinedSettingsOut[2];
layout(location = 11) flat out int resolutionXOut;

vec3 terrainVertexVec3(int index, int field)
{
    int i = index * TERRAIN_VERTEX_FIELDS + field;
    return vec3(terrainVertices[i], terrainVertices[i + 1], terrainVertices[i + 2]);
}

vec2 terrainVertexVec2(int index, int field)
{
    int i = index * TERRAIN_VERTEX_FIELDS + field;
    return vec2(terrainVertices[i], terrainVertices[i + 1]);
}

// find the indices and weights of the vertices interpolated bilinearly at a point of the terrain's grid
void weighTerrainVertices(vec2 texel, out ivec4 indices, out vec4 weights)
{
    ivec2 resolution = terrainMorph.resolution;
    ivec2 texel0 = min(ivec2(texel), resolution - 1);
    ivec2 texel1 = min(texel0 + 1, resolution - 1);
    vec2 offset = clamp(texel - vec2(texel0), 0.0, 1.0);
    indices = ivec4(texel0.y * resolution.x + texel0.x, texel0.y * resolution.x + texel1.x, texel1.y * resolution.x + texel0.x, texel1.y * resolution.x + texel1.x);
    weights = vec4((1.0 - offset.x) * (1.0 - offset.y), offset.x * (1.0 - offset.y), (1.0 - offset.x) * offset.y, offset.x * offset.y);
}

vec3 sampleTerrainVertexVec3(vec2 texel, int field)
{
    ivec4 indices;
    vec4 weights;
    weighTerrainVertices(texel, indices, weights);
    vec3 result = vec3(0.0);
    for (int i = 0; i < 4; ++i) result += terrainVertexVec3(indices[i], field) * weights[i];
    return result;
}

vec2 sampleTerrainVertexVec2(vec2 texel, int field)
{
    ivec4 indices;
    vec4 weights;
    weighTerrainVertices(texel, indices, weights);
    vec2 result = vec2(0.0);
    for (int i = 0; i < 4; ++i) result += terrainVertexVec2(indices[i], field) * weights[i];
    return result;
}

// find where on the terrain's grid a vertex of a patch of its quadtree lies, morphing the patch's odd vertices onto the
// next coarser level's by the end of its level's range from the origin, as in CDLOD (Strugar, 2009), so that levels
// meet without seams
vec2 computeTerrainMorph(mat4 model)
{
    // locate the vertex on its patch's grid from its index, and on the terrain's grid at its level's spacing
    int stride = TERRAIN_PATCH_CELLS + 1;
    vec2 gridCoords = vec2(gl_VertexIndex % stride, gl_VertexIndex / stride);
    int level = int(terrainPatch.z);
    float spacing = float(1 << level);
    vec2 texelMax = vec2(terrainMorph.resolution - 1);
    vec2 texel = min(terrainPatch.xy + gridCoords * spacing, texelMax);

    // morph by the vertex's distance from the origin across the end of its level's range
    vec3 positionWorld = (model * vec4(sampleTerrainVertexVec3(texel, 0), 1.0)).xyz;
    float levelRange = TERRAIN_LEVEL_RANGE * terrainMorph.cellSize * spacing;
    float morphBegin = levelRange * TERRAIN_MORPH_BEGIN;
    float morph =
        level < terrainMorph.levelMax ?
        clamp((distance(positionWorld, terrainMorph.origin) - morphBegin) / (levelRange - morphBegin), 0.0, 1.0) :
        0.0;
    vec2 gridCoordsMorphed = gridCoords - fract(gridCoords * 0.5) * 2.0 * morph;
    return min(terrainPatch.xy + gridCoordsMorphed * spacing, texelMax);
}

void main()
{
    // place the vertex at its morphed point of the terrain's grid, leaving the fragment shader to look up the rest of
    // its attributes on the full-resolution grid so they keep their detail
    vec2 texel = computeTerrainMorph(model);
    vec3 position = sampleTerrainVertexVec3(texel, 0);
    vec2 texCoords = sampleTerrainVertexVec2(texel, 3);

    // compute outputs
    positionOut = model * vec4(position, 1.0);
    int texCoordsOffsetIndex = gl_VertexIndex % TEX_COORDS_OFFSET_VERTS;
    vec2 texCoordsOffsetFilter = TEX_COORDS_OFFSET_FILTERS[texCoordsOffsetIndex];
    vec2 texCoordsOffsetFilter2 = TEX_COORDS_OFFSET_FILTERS_2[texCoordsOffsetIndex];
    texCoordsOut = texCoords + texCoordsOffset.xy * texCoordsOffsetFilter + texCoordsOffset.zw * texCoordsOffsetFilter2;
    coordsOut = texel;
    mat3 model3 = mat3(model);
    mat3 cofactor = mat3(cross(model3[1], model3[2]), cross(model3[2], model3[0]), cross(model3[0], model3[1]));
    float handedness = dot(model3[0], cofactor[0]) < 0.0 ? -1.0 : 1.0; // negative when the model is mirrored
    normalMatrixOut = cofactor * handedness; // same direction as with the inverse transpose, but without the inverse
    albedoOut = albedo;
    materialOut = material;
    material2Out = material2;
    userDefinedSettingsOut = userDefinedSettings;
    resolutionXOut = terrainMorph.resolution.x;
    gl_Position = eye.viewProjection * positionOut;
}

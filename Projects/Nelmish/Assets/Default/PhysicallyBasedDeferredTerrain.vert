#version 450 core

const int TEX_COORDS_OFFSET_VERTS = 6;
const int TERRAIN_LAYERS_MAX = 6;
const int TERRAIN_VERTEX_FIELDS = 19; // must match PhysicallyBased.TerrainVertexFieldCount
const float TERRAIN_MORPH_BAND = 0.15; // fraction of each level's distance band over which vertices morph onto the next
const float TERRAIN_MORPH_FACING_MIN = 0.25; // least factor by which a grazing angle shrinks a cell's pixels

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

layout(set = 3, binding = 0, std430) readonly buffer TerrainVerticesBuffer { float terrainVertices[]; };

layout(push_constant) uniform TerrainMorphConstants
{
    vec3 origin;
    float pixelsPerMeter;
    ivec2 patchOffset;
    int patchResolutionX;
    int levelsMax;
    float cellPixels;
} terrainMorph;

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec3 normal;
layout(location = 3) in vec3 tint;
layout(location = 4) in vec4 blends[2];
layout(location = 6) in mat4 model;
layout(location = 10) in vec4 texCoordsOffset;
layout(location = 11) in vec4 albedo;
layout(location = 12) in vec4 material;
layout(location = 13) in vec4 material2;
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
layout(location = 11) flat out int patchResolutionXOut;

vec3 terrainVertexVec3(int index, int field)
{
    int i = index * TERRAIN_VERTEX_FIELDS + field;
    return vec3(terrainVertices[i], terrainVertices[i + 1], terrainVertices[i + 2]);
}

int terrainVertexIndex(ivec2 coords)
{
    return coords.y * terrainMorph.patchResolutionX + coords.x;
}

void computeTerrainMorph(vec3 position, vec3 normal, mat4 model, out ivec2 coordsFine, out ivec2 coordsCoarse, out float morph)
{
    // locate the vertex on the terrain's grid, shared by all patches so that neighboring patches snap alike
    int resolutionX = terrainMorph.patchResolutionX;
    ivec2 local = ivec2(gl_VertexIndex % resolutionX, gl_VertexIndex / resolutionX);
    ivec2 coords = terrainMorph.patchOffset + local;

    // compute the world span of a grid cell from the horizontal offset to a neighbor in the same row
    int neighbor = local.x < resolutionX - 1 ? gl_VertexIndex + 1 : gl_VertexIndex - 1;
    vec3 cellOffset = terrainVertexVec3(neighbor, 0) - position;
    cellOffset.y = 0.0;
    float cellSize = max(length(mat3(model) * cellOffset), 0.0001);

    // choose the coarsest grid on which a cell still spans at least the target pixels at the vertex's distance and
    // facing, a cell seen at a grazing angle spanning fewer pixels
    vec3 positionWorld = (model * vec4(position, 1.0)).xyz;
    vec3 toOrigin = terrainMorph.origin - positionWorld;
    float distanceToOrigin = max(length(toOrigin), 0.0001);
    vec3 normalWorld = normalize(mat3(model) * normal);
    float facing = max(abs(dot(normalWorld, toOrigin / distanceToOrigin)), TERRAIN_MORPH_FACING_MIN);
    float cellPixelsSeen = terrainMorph.pixelsPerMeter * cellSize * facing / distanceToOrigin;
    float levelFloat = log2(max(terrainMorph.cellPixels / max(cellPixelsSeen, 0.0001), 1.0));
    int level = min(int(levelFloat), terrainMorph.levelsMax);
    int levelCoarse = min(level + 1, terrainMorph.levelsMax);

    // morph across the far end of the level's band so that the vertex arrives on the coarser grid as the level changes
    morph =
        level < terrainMorph.levelsMax ?
        clamp((fract(levelFloat) - (1.0 - TERRAIN_MORPH_BAND)) / TERRAIN_MORPH_BAND, 0.0, 1.0) :
        0.0;

    // snap down onto each grid, collapsing the triangles between its points, back in the patch's grid coordinates
    coordsFine = ((coords >> level) << level) - terrainMorph.patchOffset;
    coordsCoarse = ((coords >> levelCoarse) << levelCoarse) - terrainMorph.patchOffset;
}

void main()
{
    // morph the vertex's position and texture coordinates between its snaps onto the finer and coarser grids, leaving
    // the fragment shader to look up the rest of its attributes on the full-resolution grid so they keep their detail
    ivec2 coordsFine, coordsCoarse;
    float morph;
    computeTerrainMorph(position, normal, model, coordsFine, coordsCoarse, morph);
    int indexFine = terrainVertexIndex(coordsFine);
    int indexCoarse = terrainVertexIndex(coordsCoarse);
    int fieldsFine = indexFine * TERRAIN_VERTEX_FIELDS;
    int fieldsCoarse = indexCoarse * TERRAIN_VERTEX_FIELDS;
    vec3 positionFine = terrainVertexVec3(indexFine, 0);
    vec3 positionCoarse = terrainVertexVec3(indexCoarse, 0);
    vec2 texCoordsFine = vec2(terrainVertices[fieldsFine + 3], terrainVertices[fieldsFine + 4]);
    vec2 texCoordsCoarse = vec2(terrainVertices[fieldsCoarse + 3], terrainVertices[fieldsCoarse + 4]);
    vec3 positionMorphed = mix(positionFine, positionCoarse, morph);
    vec2 texCoordsMorphed = mix(texCoordsFine, texCoordsCoarse, morph);

    // compute outputs
    positionOut = model * vec4(positionMorphed, 1.0);
    int texCoordsOffsetIndex = gl_VertexIndex % TEX_COORDS_OFFSET_VERTS;
    vec2 texCoordsOffsetFilter = TEX_COORDS_OFFSET_FILTERS[texCoordsOffsetIndex];
    vec2 texCoordsOffsetFilter2 = TEX_COORDS_OFFSET_FILTERS_2[texCoordsOffsetIndex];
    texCoordsOut = texCoordsMorphed + texCoordsOffset.xy * texCoordsOffsetFilter + texCoordsOffset.zw * texCoordsOffsetFilter2;
    coordsOut = mix(vec2(coordsFine), vec2(coordsCoarse), morph);
    normalMatrixOut = transpose(inverse(mat3(model)));
    albedoOut = albedo;
    materialOut = material;
    material2Out = material2;
    userDefinedSettingsOut = userDefinedSettings;
    patchResolutionXOut = terrainMorph.patchResolutionX;
    gl_Position = eye.viewProjection * positionOut;
}

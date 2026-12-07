#version 450 core

const int TERRAIN_VERTEX_FIELDS = 19; // must match PhysicallyBased.TerrainVertexFieldCount
const float TERRAIN_MORPH_BAND = 0.15; // fraction of each level's distance band over which vertices morph onto the next
const float TERRAIN_MORPH_FACING_MIN = 0.25; // least factor by which a grazing angle shrinks a cell's pixels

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
layout(location = 2) in vec3 normal;
layout(location = 6) in mat4 model;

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
	ivec2 coordsFine, coordsCoarse;
	float morph;
	computeTerrainMorph(position, normal, model, coordsFine, coordsCoarse, morph);
	vec3 positionFine = terrainVertexVec3(terrainVertexIndex(coordsFine), 0);
	vec3 positionCoarse = terrainVertexVec3(terrainVertexIndex(coordsCoarse), 0);
	vec3 positionMorphed = mix(positionFine, positionCoarse, morph);
	vec4 positionOut = model * vec4(positionMorphed, 1.0);
	gl_Position = eye.viewProjection * positionOut;
	gl_Position.z = max(gl_Position.z, 0.0); // pancake casters nearer the light than the near plane so they still cast (orthographic, so w = 1)
}

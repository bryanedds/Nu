#version 450 core

const int MORPH_TARGETS_ACTIVE_MAX = 8;
const int BONES_MAX = 128;
const int BONES_INFLUENCE_MAX = 4;

struct ShadowVertStruct
{
    mat4 viewProjection;
};

struct MorphTargetStruct
{
    int target;
    float weight;
};

layout(set = 0, binding = 0) uniform ShadowVertUniform { ShadowVertStruct shadowVert; };

layout(set = 1, binding = 0) readonly buffer MorphTargetOffsetsBuffer { vec4 morphTargetOffsets[]; };
layout(set = 1, binding = 1) uniform MorphTargetsUniform
{
    int morphTargetCount;
    int morphTargetActiveCount;
    MorphTargetStruct morphTargetsActive[MORPH_TARGETS_ACTIVE_MAX];
};
layout(set = 1, binding = 2) uniform BonesUniform { mat4 bones[BONES_MAX]; };

layout(location = 0) in vec3 position;
layout(location = 7) in vec4 boneIds;
layout(location = 8) in vec4 weights;
layout(location = 9) in mat4 model;

void main()
{
    // offset the vertex toward its active morph targets, before skinning since morph targets are authored in the bind
    // pose
    vec3 positionMorphed = position;
    for (int i = 0; i < morphTargetActiveCount; ++i)
    {
        int offsetIndex = (gl_VertexIndex * morphTargetCount + morphTargetsActive[i].target) * 3;
        positionMorphed += morphTargetOffsets[offsetIndex].xyz * morphTargetsActive[i].weight;
    }

    // compute blended bone influences
    mat4 boneBlended = mat4(0.0);
    for (int i = 0; i < BONES_INFLUENCE_MAX; ++i)
    {
        int boneId = int(boneIds[i]);
        if (boneId >= 0) boneBlended += bones[boneId] * weights[i];
    }

    // compute output values
    vec4 positionBlended = boneBlended * vec4(positionMorphed, 1.0);
    vec4 positionOut = model * positionBlended;
    positionOut /= positionOut.w; // NOTE: normalizing by w seems to fix a bug caused by weights not summing to 1.0.
    gl_Position = shadowVert.viewProjection * positionOut;
    gl_Position.z = max(gl_Position.z, 0.0); // pancake casters nearer the light than the near plane so they still cast (orthographic, so w = 1)
}

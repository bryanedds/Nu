#version 450 core

// Writes the depth of clipped foliage ahead of the deferred geometry pass, which then fills the geometry buffers only
// where its depth equals this. Fragments whose albedo alpha falls below ALBEDO_ALPHA_MIN are discarded so that foliage
// can be cut out of cards.

const float ALBEDO_ALPHA_MIN = 0.3;

layout(set = 1, binding = 0) uniform texture2D albedoTexture;

layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;

layout(location = 1) in vec2 texCoords;

void main()
{
    vec4 albedoSample = texture(sampler2D(albedoTexture, materialRepeatSampler), texCoords);
    if (albedoSample.a < ALBEDO_ALPHA_MIN) discard;
}

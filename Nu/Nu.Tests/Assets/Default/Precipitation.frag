#version 450 core

// Shades rain streaks and snowflakes as light-scattering coverage over the scene. The output is blended as source plus
// destination times source alpha, so the color is the light the particle scatters toward the eye and the alpha is the
// fraction of the scene's light that passes it. Each particle's light is computed once at its center when it's placed.

const float RAIN_OPACITY = 0.25;
const float SNOW_OPACITY = 0.9;
const float RAIN_ALBEDO = 0.6;
const float SNOW_ALBEDO = 0.9;

struct PrecipitationStruct
{
    vec3 wind;
    float swayTime;
    vec3 illuminance;
    float obstructionDepth;
    mat4 obstructionMatrix;
    int obstructionEnabled;
    float ceilingBegin;
    float ceilingEnd;
    float padding4;
    vec2 windOffset;
    float rainFallOffset;
    float snowFallOffset;
    int lightsCount;
    float lightCutoffMargin;
    float rainAsymmetry;
    float snowAsymmetry;
};

layout(set = 0, binding = 1) uniform PrecipitationUniform { PrecipitationStruct precipitation; };

layout(push_constant) uniform PrecipitationConstants { int kind; }; // 0 for rain, 1 for snow

layout(location = 0) in vec2 corner;
layout(location = 1) flat in float fade;
layout(location = 2) flat in vec3 light;

layout(location = 0) out vec4 frag;

void main()
{
    bool rain = kind == 0;
    float coverage;
    if (rain)
    {
        float across = 1.0 - abs(corner.x);
        float along = smoothstep(0.0, 0.5, 1.0 - abs(corner.y));
        coverage = across * along * RAIN_OPACITY;
    }
    else coverage = (1.0 - smoothstep(0.4, 1.0, length(corner))) * SNOW_OPACITY;
    coverage *= fade;
    vec3 color = light * (rain ? RAIN_ALBEDO : SNOW_ALBEDO);
    frag = vec4(color * coverage, 1.0 - coverage);
}

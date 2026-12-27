#version 450 core

// Shades rain streaks and snowflakes as light-scattering coverage over the scene. The output is blended as source plus
// destination times source alpha, so the color is the light the particle scatters toward the eye and the alpha is the
// fraction of the scene's light that passes it. Each particle's light is computed once at its center when it's placed.

struct PrecipitationStruct
{
    vec3 wind;
    float padding0;
    vec2 windOffset;
    float padding1;
    float padding2;
    vec4 rainColor; // albedo with alpha as opacity
    float rainWidth;
    float rainFallSpeed;
    float rainFallOffset;
    float padding3;
    vec4 snowColor; // albedo with alpha as opacity
    float snowSize;
    float snowFallSpeed;
    float snowFallOffset;
    float swayOffset;
    vec3 skyLight; // light from the sun, moon, and lightning, scattered evenly
    int lightsCount;
    float lightCutoffMargin;
    float lightScalar; // the portion of a light that precipitation scatters
    float ceilingBegin;
    float ceilingEnd;
    float waterLevel; // beneath which the water the eye is near hides precipitation
    float padding4;
    float padding5;
    float padding6;
    mat4 obstructionMatrix;
    float obstructionDepth;
    int obstructionEnabled;
    int precipitationType; // 0 for rain, 1 for snow
};

layout(set = 0, binding = 1) uniform PrecipitationUniform { PrecipitationStruct precipitation; };

layout(location = 0) in vec2 corner;
layout(location = 1) flat in float fade;
layout(location = 2) flat in vec3 light;

layout(location = 0) out vec4 frag;

void main()
{
    bool rain = precipitation.precipitationType == 0;
    float coverage;
    if (rain)
    {
        float across = 1.0 - abs(corner.x);
        float along = smoothstep(0.0, 0.5, 1.0 - abs(corner.y));
        coverage = across * along * precipitation.rainColor.a;
    }
    else coverage = (1.0 - smoothstep(0.4, 1.0, length(corner))) * precipitation.snowColor.a;
    coverage *= fade;
    vec3 color = light * (rain ? precipitation.rainColor.rgb : precipitation.snowColor.rgb);
    frag = vec4(color * coverage, 1.0 - coverage);
}

#version 450 core

// Shades a lightning bolt's ribbons as a white-hot core inside a softer glow, added to the scene.

const float CORE = 4.0; // brightness of the core relative to the glow
const float CORE_SHARPNESS = 6.0; // how tightly the core hugs the ribbon's center

struct LightningStruct
{
    vec3 top;
    float brightness;
    vec3 bottom;
    int seed;
    vec3 color;
    float padding;
};

layout(set = 0, binding = 1) uniform LightningUniform { LightningStruct lightning; };

layout(location = 0) in vec2 corner;
layout(location = 1) flat in float intensity;

layout(location = 0) out vec4 frag;

void main()
{
    float profile = 1.0 - abs(corner.x);
    float glow = profile * profile;
    float core = pow(profile, CORE_SHARPNESS) * CORE;
    frag = vec4(mix(lightning.color, vec3(1.0), 0.5 * core / (core + 1.0)) * (glow + core) * intensity, 1.0);
}

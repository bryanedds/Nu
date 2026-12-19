#version 450 core

// Writes foliage depths to a directional or cascaded light's shadow map as PhysicallyBasedShadowStaticDirectional.frag
// writes static surface depths, except that fragments outside the instance's level of detail fades are discarded by an
// ordered dither so that the levels on either side of a band cast complementary texels as they cross-fade, its pattern
// anchored to the world so that it stays put on the foliage as cascades follow the eye, and fragments whose albedo
// alpha falls below ALBEDO_ALPHA_MIN are discarded so that foliage casts the shadows of its leaves rather than of its
// cards.

const float ALBEDO_ALPHA_MIN = 0.3; // must match PhysicallyBasedDeferredFoliage.frag
const float DITHER[16] = float[16]( // 4x4 ordered dither thresholds, centered in their intervals
    0.5 / 16.0, 8.5 / 16.0, 2.5 / 16.0, 10.5 / 16.0,
    12.5 / 16.0, 4.5 / 16.0, 14.5 / 16.0, 6.5 / 16.0,
    3.5 / 16.0, 11.5 / 16.0, 1.5 / 16.0, 9.5 / 16.0,
    15.5 / 16.0, 7.5 / 16.0, 13.5 / 16.0, 5.5 / 16.0);

layout(set = 2, binding = 0) uniform texture2D albedoTexture;
layout(set = 3, binding = 0) uniform sampler materialRepeatSampler;

struct ShadowFragStruct
{
    vec3 eyeCenter;
    float lightShadowExponent;
    vec2 ditherOrigin; // shadow map pixel of the world origin, by which the dither stays put in the world
};

layout(set = 0, binding = 1) uniform ShadowFragUniform { ShadowFragStruct shadowFrag; };

layout(location = 0) flat in vec2 fades;
layout(location = 1) in vec2 texCoords;

layout(location = 0) out vec2 depths;

void main()
{
	// discard by the level of detail fades, keeping the dither thresholds the instance has faded in past and not yet
	// faded out past, which the levels on either side of a band split between them
	ivec2 ditherCoords = ivec2(floor(gl_FragCoord.xy - shadowFrag.ditherOrigin)) & 3;
	float dither = DITHER[ditherCoords.y * 4 + ditherCoords.x];
	if (dither >= fades.x || dither < 1.0 - fades.y) discard;

	// discard by albedo alpha so that foliage casts the shadows of its leaves rather than of its cards
	if (texture(sampler2D(albedoTexture, materialRepeatSampler), texCoords).a < ALBEDO_ALPHA_MIN) discard;

	// write depths
	depths.x = gl_FragCoord.z; // linear, screen space depth
	depths.y = exp(shadowFrag.lightShadowExponent * depths.x);
}

#version 450 core

// Writes foliage impostor depths to a point light's shadow map as PhysicallyBasedShadowFoliagePoint.frag writes
// foliage depths, except that the albedo alpha clipped by is blended from the four atlas frames chosen by
// PhysicallyBasedShadowFoliageImpostorPoint.vert by their shares, and each depth is moved to where its leaf was by
// the depths blended from the normal atlas's alpha.

const float ALBEDO_ALPHA_MIN = 0.3; // must match Constants.Foliage.AlbedoAlphaMin
const float DITHER[16] = float[16]( // 4x4 ordered dither thresholds, centered in their intervals
    0.5 / 16.0, 8.5 / 16.0, 2.5 / 16.0, 10.5 / 16.0,
    12.5 / 16.0, 4.5 / 16.0, 14.5 / 16.0, 6.5 / 16.0,
    3.5 / 16.0, 11.5 / 16.0, 1.5 / 16.0, 9.5 / 16.0,
    15.5 / 16.0, 7.5 / 16.0, 13.5 / 16.0, 5.5 / 16.0);

layout(set = 2, binding = 0) uniform texture2D albedoTexture;
layout(set = 2, binding = 1) uniform texture2D normalTexture;
layout(set = 3, binding = 0) uniform sampler materialRepeatSampler;

struct ShadowFragStruct
{
    vec3 eyeCenter;
    float lightShadowExponent;
    vec2 ditherOrigin; // shadow map pixel of the world origin, by which the dither stays put in the world
};

layout(set = 0, binding = 1) uniform ShadowFragUniform { ShadowFragStruct shadowFrag; };

layout(location = 0) in vec4 position;
layout(location = 1) flat in vec2 fades;
layout(location = 2) in vec4 frameCoords01;
layout(location = 3) in vec4 frameCoords23;
layout(location = 4) flat in vec4 frameIndices01;
layout(location = 5) flat in vec4 frameIndices23;
layout(location = 6) flat in vec4 frameWeights;
layout(location = 7) flat in float frames;
layout(location = 8) in vec4 positionClip;
layout(location = 9) flat in vec4 depthOffsetClip;
layout(location = 10) flat in vec3 depthOffset;

layout(location = 0) out float depth;

// written depths only ever move away from the light from the card the vertex shader pushes to the near side of the
// bounding sphere, so the depth test can still reject hidden pixels early
layout(depth_greater) out float gl_FragDepth;

// whether frame coordinates fall within their frame, outside of which a frame shows nothing
bool frameCovers(vec2 coords)
{
	return all(greaterThanEqual(coords, vec2(0.0))) && all(lessThanEqual(coords, vec2(1.0)));
}

void main()
{
	// discard by the level of detail fades, keeping the dither thresholds the instance has faded in past and not yet
	// faded out past, which the levels on either side of a band split between them
	ivec2 ditherCoords = ivec2(floor(gl_FragCoord.xy - shadowFrag.ditherOrigin)) & 3;
	float dither = DITHER[ditherCoords.y * 4 + ditherCoords.x];
	if (dither >= fades.x || dither < 1.0 - fades.y) discard;

	// discard by the albedo alpha blended from the frames so that impostors cast the shadows of their leaves
	vec2 coords[4] = vec2[4](frameCoords01.xy, frameCoords01.zw, frameCoords23.xy, frameCoords23.zw);
	vec2 indices[4] = vec2[4](frameIndices01.xy, frameIndices01.zw, frameIndices23.xy, frameIndices23.zw);
	float weights[4] = float[4](frameWeights.x, frameWeights.y, frameWeights.z, frameWeights.w);
	float alpha = 0.0;
	float depthSum = 0.0;
	for (int i = 0; i < 4; ++i)
	{
		if (weights[i] > 0.0 && frameCovers(coords[i]))
		{
			vec2 atlasCoords = (indices[i] + coords[i]) / frames;
			float weight = weights[i] * texture(sampler2D(albedoTexture, materialRepeatSampler), atlasCoords).a;
			alpha += weight;
			depthSum += (texture(sampler2D(normalTexture, materialRepeatSampler), atlasCoords).a * 2.0 - 1.0) * weight;
		}
	}
	if (alpha < ALBEDO_ALPHA_MIN) discard;

	// move to the depth of the leaf
	float depthLeaf = depthSum / alpha;
	vec4 positionLeafClip = positionClip + depthOffsetClip * depthLeaf;
	gl_FragDepth = max(positionLeafClip.z / positionLeafClip.w, gl_FragCoord.z); // never nearer than the card

	// write depth
	depth = length(position.xyz + depthOffset * depthLeaf - shadowFrag.eyeCenter); // linear, world space depth
}

#version 450 core

// Places foliage instances in a directional or cascaded light's shadow map as
// PhysicallyBasedShadowStaticDirectional.vert places static surfaces, except that each instance cross-fades its level
// of detail by its distance from the eye as PhysicallyBasedDeferredFoliage.vert does, collapsing into its root when not
// shown at all and passing its fades and texture coordinates to the fragment shader to dither and alpha clip by. The
// fade settings arrive in the shared settings that FoliageFacet overrides per pre-batch.

const float LOD_BAND = 0.2; // fraction of a level over which it cross-fades (must match Constants.Foliage.LodBand)

struct ShadowVertStruct
{
    mat4 viewProjection;
    vec3 eye3dCenter;
};

layout(set = 0, binding = 0) uniform ShadowVertUniform { ShadowVertStruct shadowVert; };

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;
layout(location = 7) in mat4 model;
layout(location = 16) in vec4 sharedSettings[2];

layout(location = 0) flat out vec2 fadesOut;
layout(location = 1) out vec2 texCoordsOut;

// compute how far an instance has faded into its level of detail and how far it has yet to fade out of it by its root's
// distance from the eye. A level ends at a distance per vertical scale so that instances change level where they look
// equally tall. It's negated for the last level, which only ends at the draw distance, and the draw distance is negated
// for the first level, which never fades in.
vec2 computeFades(float rootDistance, float verticalScale, float lodEnd, float drawDistance)
{
	float rootDistanceLog = log2(max(rootDistance, 0.0001));
	float lodEndLog = log2(max(abs(lodEnd) * verticalScale, 0.0001));
	float drawDistanceLog = log2(abs(drawDistance));
	float fadeInStart = lodEndLog - 1.0 - LOD_BAND; // since a level spans a doubling of distance
	float fadeOutEnd = lodEnd < 0.0 ? drawDistanceLog : min(lodEndLog, drawDistanceLog);
	float fadeIn = drawDistance < 0.0 ? 1.0 : clamp((rootDistanceLog - fadeInStart) / LOD_BAND, 0.0, 1.0);
	float fadeOut = clamp((fadeOutEnd - rootDistanceLog) / LOD_BAND, 0.0, 1.0);
	return vec2(fadeIn, fadeOut);
}

void main()
{
	// compute how far the instance has faded in and how far it has yet to fade out by its distance from the eye
	vec4 root = model * vec4(0.0, 0.0, 0.0, 1.0);
	float rootDistance = distance(root.xyz, shadowVert.eye3dCenter);
	fadesOut = computeFades(rootDistance, length(model[1].xyz), sharedSettings[1].y, sharedSettings[1].z);

	// place the instance, collapsing it into its root when it isn't shown at all
	vec4 positionOut = fadesOut.x > 0.0 && fadesOut.y > 0.0 ? model * vec4(position, 1.0) : root;
	gl_Position = shadowVert.viewProjection * positionOut;
	texCoordsOut = texCoords;

	// pancake casters nearer the light than the near plane so they still cast (orthographic, so w = 1)
	gl_Position.z = max(gl_Position.z, 0.0);
}

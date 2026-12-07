#version 450 core

// Places foliage instances in a directional or cascaded light's shadow map as
// PhysicallyBasedShadowStaticDirectional.vert places static surfaces, except that each instance cross-fades its level
// of detail by its distance from the eye as PhysicallyBasedDeferredFoliage.vert does, collapsing into its root when not
// shown at all and passing its fades and texture coordinates to the fragment shader to dither and alpha clip by. The
// fade settings arrive in the shared settings that FoliageFacet overrides per pre-batch.

const float LOD_BAND = 0.25; // fraction of a level over which it cross-fades (must match Constants.Foliage.LodBand)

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

void main()
{
	// compute how far the instance has faded in and how far it has yet to fade out by its distance from the eye
	vec4 root = model * vec4(0.0, 0.0, 0.0, 1.0);
	float rootDistanceLog = log2(max(distance(root.xyz, shadowVert.eye3dCenter), 0.0001));
	float fadeIn = clamp((rootDistanceLog - sharedSettings[1].y) / LOD_BAND, 0.0, 1.0);
	float fadeOut = clamp((sharedSettings[1].z - rootDistanceLog) / LOD_BAND, 0.0, 1.0);

	// place the instance, collapsing it into its root when it isn't shown at all
	vec4 positionOut = fadeIn > 0.0 && fadeOut > 0.0 ? model * vec4(position, 1.0) : root;
	gl_Position = shadowVert.viewProjection * positionOut;
	fadesOut = vec2(fadeIn, fadeOut);
	texCoordsOut = texCoords;

	// pancake casters nearer the light than the near plane so they still cast (orthographic, so w = 1)
	gl_Position.z = max(gl_Position.z, 0.0);
}

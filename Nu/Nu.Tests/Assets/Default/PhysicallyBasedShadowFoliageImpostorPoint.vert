#version 450 core

// Places foliage impostors in a point light's shadow map as PhysicallyBasedShadowFoliagePoint.vert places foliage,
// except that each instance's card faces the light in the instance's object space and blends the frames nearest to the
// direction the light sees it from, as PhysicallyBasedDeferredFoliageImpostor.vert does for the eye. The light's
// direction at the instance is found by unprojecting the instance's center to the near and far planes, which works for
// orthographic and perspective shadows alike. The direction toward the light scaled by the radius passes to the
// fragment shader in clip space to move each pixel to its baked depth.
// The card is rasterized pulled toward the light along the rays through it to the near side of the bounding
// sphere so that the fragment shader only ever pushes depths away from the light, letting the depth test reject
// hidden pixels early.

const float LOD_BAND = 0.2; // fraction of a level over which it cross-fades (must match Constants.Foliage.LodBand)

struct ShadowVertStruct
{
    mat4 viewProjection;
    vec3 eye3dCenter;
};

layout(set = 0, binding = 0) uniform ShadowVertUniform { ShadowVertStruct shadowVert; };

layout(location = 0) in vec3 position;
layout(location = 7) in mat4 model;
layout(location = 16) in vec4 sharedSettings[2];

layout(location = 0) out vec4 positionOut;
layout(location = 1) flat out vec2 fadesOut;
layout(location = 2) out vec4 frameCoords01Out;
layout(location = 3) out vec4 frameCoords23Out;
layout(location = 4) flat out vec4 frameIndices01Out;
layout(location = 5) flat out vec4 frameIndices23Out;
layout(location = 6) flat out vec4 frameWeightsOut;
layout(location = 7) flat out float framesOut;
layout(location = 8) out vec4 positionClipOut;
layout(location = 9) flat out vec4 depthOffsetClipOut;
layout(location = 10) flat out vec3 depthOffsetOut;

vec2 signNotZero(vec2 v)
{
	return vec2(v.x >= 0.0 ? 1.0 : -1.0, v.y >= 0.0 ? 1.0 : -1.0);
}

// encode a direction on the full sphere as octahedral coordinates in [0, 1], up being +y (must match FoliageFacet)
vec2 encodeOctahedron(vec3 direction)
{
	vec3 d = direction / (abs(direction.x) + abs(direction.y) + abs(direction.z));
	vec2 p = d.y >= 0.0 ? d.xz : (1.0 - abs(d.zx)) * signNotZero(d.xz);
	return p * 0.5 + 0.5;
}

// decode octahedral coordinates in [0, 1] as a direction on the full sphere (must match FoliageFacet)
vec3 decodeOctahedron(vec2 coords)
{
	vec2 p = coords * 2.0 - 1.0;
	vec3 d = vec3(p.x, 1.0 - abs(p.x) - abs(p.y), p.y);
	if (d.y < 0.0) d.xz = (1.0 - abs(d.zx)) * signNotZero(d.xz);
	return normalize(d);
}

// compute the right and up axes of a frame looking back along the given direction (must match FoliageFacet)
void computeFrameAxes(vec3 direction, out vec3 right, out vec3 up)
{
	vec3 reference = abs(direction.y) < 0.999 ? vec3(0.0, 1.0, 0.0) : vec3(0.0, 0.0, 1.0);
	right = normalize(cross(reference, direction));
	up = cross(direction, right);
}

// place the impostor's card facing the given object space direction, then find for each of the four frames nearest
// to that direction where the card's vertex lands in the frame, following the direction to the frame's plane, along
// with the frame's index and its share of the blend
vec3 placeImpostor(
	vec2 corner, vec3 direction, float frames, float radius, vec3 center,
	out vec4 frameCoords01, out vec4 frameCoords23,
	out vec4 frameIndices01, out vec4 frameIndices23, out vec4 frameWeights)
{
	// place the card's vertex
	vec3 cardRight;
	vec3 cardUp;
	computeFrameAxes(direction, cardRight, cardUp);
	vec3 offset = (cardRight * corner.x + cardUp * corner.y) * radius;

	// find the four nearest frames and their bilinear shares of the blend
	vec2 grid = encodeOctahedron(direction) * frames - 0.5;
	vec2 gridBase = floor(grid);
	vec2 gridFraction = grid - gridBase;
	vec2 indices[4];
	vec2 coords[4];
	for (int i = 0; i < 4; ++i)
	{
		vec2 index = clamp(gridBase + vec2(i & 1, i >> 1), vec2(0.0), vec2(frames - 1.0));
		vec3 frameDirection = decodeOctahedron((index + 0.5) / frames);
		vec3 frameRight;
		vec3 frameUp;
		computeFrameAxes(frameDirection, frameRight, frameUp);
		float facing = dot(direction, frameDirection);
		vec3 offsetFrame = offset - direction * (dot(offset, frameDirection) / max(facing, 0.001));
		vec2 local = vec2(dot(offsetFrame, frameRight), dot(offsetFrame, frameUp)) / radius;
		indices[i] = index;
		coords[i] = vec2(local.x * 0.5 + 0.5, 0.5 - local.y * 0.5);
	}
	frameCoords01 = vec4(coords[0], coords[1]);
	frameCoords23 = vec4(coords[2], coords[3]);
	frameIndices01 = vec4(indices[0], indices[1]);
	frameIndices23 = vec4(indices[2], indices[3]);
	frameWeights = vec4(
		(1.0 - gridFraction.x) * (1.0 - gridFraction.y),
		gridFraction.x * (1.0 - gridFraction.y),
		(1.0 - gridFraction.x) * gridFraction.y,
		gridFraction.x * gridFraction.y);
	return center + offset;
}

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
	// extract impostor settings
	float frames = sharedSettings[0].x;
	float radius = sharedSettings[0].y;
	vec3 center = vec3(sharedSettings[0].zw, sharedSettings[1].x);

	// compute how far the instance has faded in and how far it has yet to fade out by its root's distance from the eye
	vec4 root = model * vec4(0.0, 0.0, 0.0, 1.0);
	float rootDistance = distance(root.xyz, shadowVert.eye3dCenter);
	fadesOut = computeFades(rootDistance, length(model[1].xyz), sharedSettings[1].y, sharedSettings[1].z);

	// find the direction toward the light at the instance's center
	vec3 centerWorld = (model * vec4(center, 1.0)).xyz;
	vec4 centerClip = shadowVert.viewProjection * vec4(centerWorld, 1.0);
	vec2 centerNdc = centerClip.xy / centerClip.w;
	mat4 viewProjectionInverse = inverse(shadowVert.viewProjection);
	vec4 near = viewProjectionInverse * vec4(centerNdc, 0.0, 1.0);
	vec4 far = viewProjectionInverse * vec4(centerNdc, 1.0, 1.0);
	vec3 towardLight = near.xyz / near.w - far.xyz / far.w;

	// place the card facing the light in object space, collapsing it into its root when it isn't shown at all
	vec3 direction = normalize(inverse(mat3(model)) * towardLight);
	vec3 positionLocal =
		placeImpostor(
			position.xy, direction, frames, radius, center,
			frameCoords01Out, frameCoords23Out, frameIndices01Out, frameIndices23Out, frameWeightsOut);
	positionOut = fadesOut.x > 0.0 && fadesOut.y > 0.0 ? model * vec4(positionLocal, 1.0) : root;
	framesOut = frames;
	positionClipOut = shadowVert.viewProjection * positionOut;
	vec3 depthOffset = mat3(model) * direction * radius;
	depthOffsetClipOut = shadowVert.viewProjection * vec4(depthOffset, 0.0);
	depthOffsetOut = depthOffset;

	// rasterize the card pulled toward the light along the rays through its vertices to the near side of the bounding
	// sphere, keeping its footprint, the light being the point its projection sends to infinity
	vec4 lightOriginHomogeneous = viewProjectionInverse * vec4(0.0, 0.0, 1.0, 0.0);
	vec3 lightOrigin = lightOriginHomogeneous.xyz / lightOriginHomogeneous.w;
	float centerDistance = distance(lightOrigin, centerWorld);
	float nearScale = max((centerDistance - length(depthOffset)) / max(centerDistance, 0.0001), 0.01);
	vec3 positionNear = lightOrigin + (positionOut.xyz - lightOrigin) * nearScale;
	gl_Position = shadowVert.viewProjection * vec4(positionNear, 1.0);
}

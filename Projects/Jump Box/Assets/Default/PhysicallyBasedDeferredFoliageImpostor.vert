#version 450 core

// Places the impostors that FoliageFacet bakes for foliage beyond its coarsest level of detail. Each instance's card
// faces the eye in the instance's object space, centered on its baked bounding sphere, and blends the four atlas frames
// nearest to the direction it's seen from, as in octahedral impostors. Levels of detail cross-fade as in
// PhysicallyBasedDeferredFoliage.vert, an instance not shown at all collapsing into its root. The impostor settings
// arrive in the shared settings that FoliageFacet overrides per pre-batch - 0 is the frames along each side of the
// atlas, 1 is the radius of the bounding sphere, 2 to 4 are its object space center, and 5 and 6 are the fades. The
// direction toward the eye scaled by the radius passes to the fragment shader to move each pixel to its baked depth.
// The card rasterizes pulled toward the eye along the rays through its vertices to the near side of the bounding
// sphere, covering the same pixels with the same interpolants while lying in front of every leaf it shows, so that
// the fragment shader can promise to only ever push depth away and keep hidden pixels from being shaded.

const float LOD_BAND = 0.2; // fraction of a level over which it cross-fades (must match Constants.Foliage.LodBand)

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };

layout(location = 0) in vec3 position;
layout(location = 7) in mat4 model;
layout(location = 12) in vec4 albedo;
layout(location = 13) in vec4 material;
layout(location = 14) in vec4 material2;
layout(location = 15) in vec4 subsurfacePlus;
layout(location = 16) in vec4 sharedSettings[2];

layout(location = 0) out vec4 positionOut;
layout(location = 1) out vec4 frameCoords01Out;
layout(location = 2) out vec4 frameCoords23Out;
layout(location = 3) flat out vec4 frameIndices01Out;
layout(location = 4) flat out vec4 frameIndices23Out;
layout(location = 5) flat out vec4 frameWeightsOut;
layout(location = 6) flat out vec4 albedoOut;
layout(location = 7) flat out vec4 materialOut;
layout(location = 8) flat out vec4 material2Out;
layout(location = 9) flat out vec4 subsurfacePlusOut;
layout(location = 10) flat out mat3 rotationOut;
layout(location = 13) flat out vec2 fadesOut;
layout(location = 14) flat out float framesOut;
layout(location = 15) flat out vec3 depthOffsetOut;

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
    float lodEnd = sharedSettings[1].y;
    float drawDistance = sharedSettings[1].z;

    // compute how far the instance has faded in and how far it has yet to fade out by its root's distance from the eye
    vec4 root = model * vec4(0.0, 0.0, 0.0, 1.0);
    fadesOut = computeFades(distance(root.xyz, eye.center), length(model[1].xyz), lodEnd, drawDistance);

    // place the card facing the eye in object space, collapsing it into its root when it isn't shown at all
    mat3 basis = mat3(model);
    vec3 centerWorld = (model * vec4(center, 1.0)).xyz;
    vec3 direction = normalize(inverse(basis) * (eye.center - centerWorld));
    vec3 positionLocal =
        placeImpostor(
            position.xy, direction, frames, radius, center,
            frameCoords01Out, frameCoords23Out, frameIndices01Out, frameIndices23Out, frameWeightsOut);
    positionOut = fadesOut.x > 0.0 && fadesOut.y > 0.0 ? model * vec4(positionLocal, 1.0) : root;

    // turn normals by the model's rotation alone as PhysicallyBasedDeferredFoliage.vert does
    rotationOut = mat3(normalize(model[0].xyz), normalize(model[1].xyz), normalize(model[2].xyz));

    // write out remaining outputs
    albedoOut = albedo;
    materialOut = material;
    material2Out = material2;
    subsurfacePlusOut = subsurfacePlus;
    framesOut = frames;
    depthOffsetOut = basis * direction * radius;

    // rasterize the card pulled toward the eye along the ray through its vertex to the near side of the bounding
    // sphere, never past the eye
    float centerDistance = distance(eye.center, centerWorld);
    float nearScale = max((centerDistance - length(depthOffsetOut)) / max(centerDistance, 0.0001), 0.01);
    vec3 positionNear = eye.center + (positionOut.xyz - eye.center) * nearScale;
    gl_Position = eye.viewProjection * vec4(positionNear, 1.0);
}

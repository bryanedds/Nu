#version 450 core

// Draws points and segments over the scene, each as a quad around it facing the eye, its width in pixels whatever its
// distance. A point is a segment whose ends meet, drawn as a dot. A segment that passes behind the eye is cut at the
// near plane so that it doesn't wrap around the screen.

const float DEPTH_BIAS = 0.001; // portion of its distance that a primitive draws nearer by

struct Primitive3dStruct
{
    mat4 viewProjection;
    vec2 resolution;
};

struct Segment3dStruct
{
    vec3 start;
    float width;
    vec3 stop;
    float padding;
    vec4 color;
};

layout(set = 0, binding = 0) uniform Primitive3dUniform { Primitive3dStruct primitive3d; };
layout(set = 0, binding = 1) readonly buffer Segments3d { Segment3dStruct segments[]; };

layout(location = 0) noperspective out vec2 local; // the fragment's pixels along and across the segment from its start
layout(location = 1) flat out float lengthPixels; // the segment's length in pixels
layout(location = 2) flat out float radius; // half the segment's width in pixels
layout(location = 3) flat out vec4 color;

// the end and the side of each of the quad's corners, wound as two triangles
const vec2 CORNERS[6] = vec2[6](vec2(0.0, -1.0), vec2(1.0, -1.0), vec2(0.0, 1.0), vec2(0.0, 1.0), vec2(1.0, -1.0), vec2(1.0, 1.0));

void main()
{
    // find the segment and corner
    Segment3dStruct segment = segments[gl_VertexIndex / 6];
    vec2 corner = CORNERS[gl_VertexIndex % 6];

    // project the ends, cutting the segment at the near plane where it crosses it, where depth is reversed
    vec4 start = primitive3d.viewProjection * vec4(segment.start, 1.0);
    vec4 stop = primitive3d.viewProjection * vec4(segment.stop, 1.0);
    float startNear = start.w - start.z;
    float stopNear = stop.w - stop.z;
    if (startNear < 0.0 && stopNear < 0.0)
    {
        gl_Position = vec4(0.0); // wholly behind the eye
        return;
    }
    if (startNear < 0.0) start = mix(start, stop, startNear / (startNear - stopNear));
    if (stopNear < 0.0) stop = mix(stop, start, stopNear / (stopNear - startNear));

    // find the segment's extent on screen in pixels
    vec2 startPixels = start.xy / start.w * 0.5 * primitive3d.resolution;
    vec2 stopPixels = stop.xy / stop.w * 0.5 * primitive3d.resolution;
    vec2 along = stopPixels - startPixels;
    lengthPixels = sqrt(dot(along, along));
    vec2 direction = lengthPixels > 1e-4 ? along / lengthPixels : vec2(1.0, 0.0);
    vec2 side = vec2(-direction.y, direction.x);

    // expand the corner past the segment's ends and sides by its radius plus a pixel for its edge to fade over
    radius = max(segment.width * 0.5, 0.5);
    float extent = radius + 1.0;
    vec4 end = corner.x < 0.5 ? start : stop;
    vec2 offset = side * corner.y * extent + direction * (corner.x < 0.5 ? -extent : extent);
    local = vec2(corner.x < 0.5 ? -extent : lengthPixels + extent, corner.y * extent);
    color = segment.color;

    // place the corner, drawing it nearer by a portion of its distance so that what lies on a surface isn't hidden by it
    gl_Position = vec4(end.xy + offset * 2.0 / primitive3d.resolution * end.w, min(end.z * (1.0 + DEPTH_BIAS), end.w), end.w);
}

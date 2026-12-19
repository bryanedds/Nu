#version 450 core

// Draws 2d points and segments, each as a quad around it, its width in pixels whatever the eye's zoom. A point is a
// segment whose ends meet, drawn as a dot.

struct Primitive2dStruct
{
    mat4 viewProjection;
    vec2 resolution;
};

struct Segment2dStruct
{
    vec2 start;
    vec2 stop;
    vec4 color;
    float width;
};

layout(set = 0, binding = 0) uniform Primitive2dUniform { Primitive2dStruct primitive2d; };
layout(set = 0, binding = 1) readonly buffer Segments2d { Segment2dStruct segments[]; };

layout(location = 0) noperspective out vec2 local; // the fragment's pixels along and across the segment from its start
layout(location = 1) flat out float lengthPixels; // the segment's length in pixels
layout(location = 2) flat out float radius; // half the segment's width in pixels
layout(location = 3) flat out vec4 color;

// the end and the side of each of the quad's corners, wound as two triangles
const vec2 CORNERS[6] = vec2[6](vec2(0.0, -1.0), vec2(1.0, -1.0), vec2(0.0, 1.0), vec2(0.0, 1.0), vec2(1.0, -1.0), vec2(1.0, 1.0));

void main()
{
    // find the segment and corner
    Segment2dStruct segment = segments[gl_VertexIndex / 6];
    vec2 corner = CORNERS[gl_VertexIndex % 6];

    // find the segment's extent on screen in pixels
    vec4 start = primitive2d.viewProjection * vec4(segment.start, 0.0, 1.0);
    vec4 stop = primitive2d.viewProjection * vec4(segment.stop, 0.0, 1.0);
    vec2 startPixels = start.xy / start.w * 0.5 * primitive2d.resolution;
    vec2 stopPixels = stop.xy / stop.w * 0.5 * primitive2d.resolution;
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
    gl_Position = vec4(end.xy + offset * 2.0 / primitive2d.resolution * end.w, 0.0, end.w);
}

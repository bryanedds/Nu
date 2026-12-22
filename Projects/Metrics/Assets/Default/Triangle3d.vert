#version 450 core

// Draws triangles over the scene in their colors.

const float DEPTH_BIAS = 0.001; // portion of its distance that a primitive draws nearer by

struct Primitive3dStruct
{
    mat4 viewProjection;
    vec2 resolution;
};

struct Triangle3dStruct
{
    vec3 a;
    vec3 b;
    vec3 c;
    vec4 color;
};

layout(set = 0, binding = 0) uniform Primitive3dUniform { Primitive3dStruct primitive3d; };
layout(set = 0, binding = 1) readonly buffer Triangles3d { Triangle3dStruct triangles[]; };

layout(location = 0) flat out vec4 color;

void main()
{
    // find the triangle and vertex
    Triangle3dStruct triangle = triangles[gl_VertexIndex / 3];
    int vertex = gl_VertexIndex % 3;
    vec3 position = vertex == 0 ? triangle.a : vertex == 1 ? triangle.b : triangle.c;
    color = triangle.color;

    // place the vertex, drawing it nearer by a portion of its distance so that what lies on a surface isn't hidden by
    // it, scaling depth rather than clamping it so a triangle reaching behind the eye still clips at the near plane
    vec4 clip = primitive3d.viewProjection * vec4(position, 1.0);
    gl_Position = vec4(clip.xy, clip.z * (1.0 + DEPTH_BIAS), clip.w);
}

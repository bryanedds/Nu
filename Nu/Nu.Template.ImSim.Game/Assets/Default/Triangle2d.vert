#version 450 core

// Draws 2d triangles in their colors.

struct Primitive2dStruct
{
    mat4 viewProjection;
    vec2 resolution;
};

struct Triangle2dStruct
{
    vec2 a;
    vec2 b;
    vec2 c;
    vec4 color;
};

layout(set = 0, binding = 0) uniform Primitive2dUniform { Primitive2dStruct primitive2d; };
layout(set = 0, binding = 1) readonly buffer Triangles2d { Triangle2dStruct triangles[]; };

layout(location = 0) flat out vec4 color;

void main()
{
    Triangle2dStruct triangle = triangles[gl_VertexIndex / 3];
    int vertex = gl_VertexIndex % 3;
    vec2 position = vertex == 0 ? triangle.a : vertex == 1 ? triangle.b : triangle.c;
    color = triangle.color;
    gl_Position = primitive2d.viewProjection * vec4(position, 0.0, 1.0);
}

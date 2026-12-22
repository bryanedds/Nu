#version 450 core

// Shades a 2d point or segment's quad as the dot or round-ended line inside it, fading over its outermost pixel.

layout(location = 0) noperspective in vec2 local;
layout(location = 1) flat in float lengthPixels;
layout(location = 2) flat in float radius;
layout(location = 3) flat in vec4 color;

layout(location = 0) out vec4 frag;

void main()
{
    float distancePixels = distance(local, vec2(clamp(local.x, 0.0, lengthPixels), 0.0));
    float coverage = clamp(radius + 0.5 - distancePixels, 0.0, 1.0);
    if (coverage <= 0.0) discard;
    frag = vec4(color.rgb, color.a * coverage);
}

#version 450 core

// Shades a 2d triangle in its color.

layout(location = 0) flat in vec4 color;

layout(location = 0) out vec4 frag;

void main()
{
    frag = color;
}

#version 450 core

// Draws a lightning bolt from where it leaves the sky to where it meets the ground as ribbons facing the eye, one
// instance per segment of its main channel and of the branches that fork from it. Each channel wanders by fractal
// noise seeded by its strike so that the bolt holds its shape while it flickers, and widens with distance so that a
// distant bolt doesn't alias away.

const float PI = 3.14159265359;
// LIGHTNING_SEGMENTS * (1 + LIGHTNING_BRANCHES) must match Constants.Environment.LightningInstanceCount.
const int LIGHTNING_SEGMENTS = 48; // segments per channel
const int LIGHTNING_BRANCHES = 4; // branches forking from the main channel
const int WANDER_OCTAVES = 5;
const float WANDER_FREQUENCY = 6.0; // wander noise cells along a channel's length
const float WANDER = 0.06; // lateral wander relative to a channel's length
const float WIDTH = 1.5;
const float WIDTH_ANGLE = 0.0015; // the narrowest that a channel appears at a distance
const float BRANCH_FORK_BEGIN = 0.1; // portion along the main channel where branches begin to fork
const float BRANCH_FORK_END = 0.6; // portion along the main channel where branches stop forking
const float BRANCH_LENGTH_MIN = 0.12; // relative to the main channel's length
const float BRANCH_LENGTH_MAX = 0.3; // relative to the main channel's length
const float BRANCH_SPREAD = 0.9; // how far branches veer from the main channel's direction
const float BRANCH_WIDTH = 0.5; // relative to the main channel's width
const float BRANCH_BRIGHTNESS = 0.35; // relative to the main channel's brightness

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct LightningStruct
{
    vec3 top;
    float brightness;
    vec3 bottom;
    int seed;
    vec3 color;
    float padding;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform LightningUniform { LightningStruct lightning; };

layout(location = 0) in vec3 position;
layout(location = 1) in vec2 texCoords;

layout(location = 0) out vec2 corner;
layout(location = 1) flat out float intensity;

float hash(uint n)
{
    n = (n << 13u) ^ n;
    n = n * (n * n * 15731u + 789221u) + 1376312589u;
    return float(n & 0x7fffffffu) / float(0x7fffffff);
}

float noise(float x, uint seed)
{
    float cell = floor(x);
    float local = x - cell;
    float u = local * local * (3.0 - 2.0 * local);
    uint index = uint(int(cell) + 65536);
    return mix(hash(index * 1597334677u ^ seed), hash((index + 1u) * 1597334677u ^ seed), u) * 2.0 - 1.0;
}

float fbm(float x, uint seed)
{
    float sum = 0.0;
    float amplitude = 0.5;
    for (int i = 0; i < WANDER_OCTAVES; ++i)
    {
        sum += noise(x, seed + uint(i) * 7919u) * amplitude;
        x *= 2.0;
        amplitude *= 0.5;
    }
    return sum;
}

vec3 computeChannelPoint(vec3 start, vec3 end, float t, uint seed)
{
    // wander from the straight line between the channel's ends, pinned to them at both ends
    vec3 axis = end - start;
    float axisLength = length(axis);
    vec3 direction = axis / max(axisLength, 1e-4);
    vec3 side = normalize(cross(direction, abs(direction.y) < 0.99 ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0)));
    vec3 side2 = cross(direction, side);
    float x = t * WANDER_FREQUENCY;
    vec2 wander = vec2(fbm(x, seed), fbm(x, seed ^ 0x9E3779B9u)) * WANDER * axisLength * sin(PI * t);
    return start + axis * t + side * wander.x + side2 * wander.y;
}

void main()
{
    // find the instance's channel and segment
    int channel = gl_InstanceIndex / LIGHTNING_SEGMENTS;
    int segment = gl_InstanceIndex % LIGHTNING_SEGMENTS;
    uint seed = uint(lightning.seed);

    // compute the channel's ends, a branch forking from the main channel and veering from it as it fades
    vec3 start = lightning.top;
    vec3 end = lightning.bottom;
    float width = WIDTH;
    float brightness = 1.0;
    uint channelSeed = seed;
    float t0 = float(segment) / float(LIGHTNING_SEGMENTS);
    float t1 = float(segment + 1) / float(LIGHTNING_SEGMENTS);
    if (channel > 0)
    {
        uint branchSeed = seed * 31u + uint(channel) * 2654435761u;
        float fork = mix(BRANCH_FORK_BEGIN, BRANCH_FORK_END, hash(branchSeed));
        vec3 mainAxis = lightning.bottom - lightning.top;
        float mainLength = length(mainAxis);
        start = computeChannelPoint(lightning.top, lightning.bottom, fork, seed);
        float angle = hash(branchSeed + 1u) * 2.0 * PI;
        vec3 veer = vec3(cos(angle), 0.0, sin(angle)) * BRANCH_SPREAD;
        float branchLength = mix(BRANCH_LENGTH_MIN, BRANCH_LENGTH_MAX, hash(branchSeed + 2u)) * mainLength;
        end = start + normalize(mainAxis / max(mainLength, 1e-4) + veer) * branchLength;
        width *= BRANCH_WIDTH;
        brightness = BRANCH_BRIGHTNESS * (1.0 - t0);
        channelSeed = branchSeed;
    }

    // expand the segment into a quad facing the eye
    corner = texCoords * 2.0 - 1.0;
    vec3 point0 = computeChannelPoint(start, end, t0, channelSeed);
    vec3 point1 = computeChannelPoint(start, end, t1, channelSeed);
    vec3 point = corner.y < 0.0 ? point0 : point1;
    vec3 toEye = eye.center - point;
    float distance = length(toEye);
    vec3 along = point1 - point0;
    vec3 across = cross(along, toEye); // falls back to any perpendicular when the segment points at the eye
    vec3 side = dot(across, across) > 1e-10 ? normalize(across) : normalize(cross(along, abs(along.y) < 0.99 * length(along) ? vec3(0.0, 1.0, 0.0) : vec3(1.0, 0.0, 0.0)));
    float widthApparent = max(width, distance * WIDTH_ANGLE);
    vec3 vertex = point + side * (corner.x * widthApparent * 0.5);
    intensity = lightning.brightness * brightness;
    gl_Position = eye.viewProjection * vec4(vertex, 1.0);
}

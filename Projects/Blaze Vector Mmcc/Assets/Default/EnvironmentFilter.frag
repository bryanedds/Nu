#version 450 core

const float PI = 3.141592654;
const uint SAMPLE_COUNT = 256u; // NOTE: this was decreased from 1024u to prevent GPU timeouts on modern iOS devices.

struct EnvironmentFilterStruct
{
    float roughness;
    float resolution; // resolution of cube map face
    float sampleLod; // input mip that's reflected when not rough
    float alpha; // how much to blend toward this filter from the previous one
};

layout(set = 0, binding = 1) uniform EnvironmentFilterUniform { EnvironmentFilterStruct environmentFilter; };

layout(set = 1, binding = 0) uniform textureCube inputCubeMap;

layout(set = 2, binding = 0) uniform sampler inputSampler;

layout(location = 0) in vec3 position;

layout(location = 0) out vec4 frag;

float saturate(float v)
{
    return clamp(v, 0.0f, 1.0);
}

float distributionGGX(vec3 normal, vec3 h, float roughness)
{
    float rPow2 = roughness * roughness;
    float rPow4 = rPow2 * rPow2;
    float nDotH = saturate(dot(normal, h));
    float nDotHPow2 = nDotH * nDotH;
    float nom = rPow4;
    float denom = nDotHPow2 * (rPow4 - 1.0) + 1.0;
    return nom / (PI * denom * denom);
}

float radicalInverse(uint bits)
{
    bits = (bits << 16u) | (bits >> 16u);
    bits = ((bits & 0x55555555u) << 1u) | ((bits & 0xAAAAAAAAu) >> 1u);
    bits = ((bits & 0x33333333u) << 2u) | ((bits & 0xCCCCCCCCu) >> 2u);
    bits = ((bits & 0x0F0F0F0Fu) << 4u) | ((bits & 0xF0F0F0F0u) >> 4u);
    bits = ((bits & 0x00FF00FFu) << 8u) | ((bits & 0xFF00FF00u) >> 8u);
    return float(bits) * 2.3283064365386963e-10;
}

vec2 hammersley(uint i, uint normal)
{
    return vec2(float(i) / float(normal), radicalInverse(i));
}

vec3 importanceSampleGGX(vec2 xi, vec3 normal, float roughness)
{
    // compute 
    float rPow2 = roughness * roughness;
    float phi = 2.0 * PI * xi.x;
    float cosTheta = sqrt((1.0 - xi.y) / (1.0 + (rPow2 * rPow2 - 1.0) * xi.y));
    float sinTheta = sqrt(1.0 - cosTheta * cosTheta);

    // convert from spherical coordinates to cartesian coordinates - halfway vector
    vec3 h;
    h.x = cos(phi) * sinTheta;
    h.y = sin(phi) * sinTheta;
    h.z = cosTheta;

    // convert from tangent-space h vector to world-space sample vector
    vec3 up = abs(normal.z) < 0.999 ? vec3(0.0, 0.0, 1.0) : vec3(1.0, 0.0, 0.0);
    vec3 tangent = normalize(cross(up, normal));
    vec3 bitangent = cross(normal, tangent);

    // compute sample
    vec3 sample_ = tangent * h.x + bitangent * h.y + normal * h.z;
    return normalize(sample_);
}

void main()
{
    // compute normal
    float roughness = environmentFilter.roughness;
    float resolution = environmentFilter.resolution;
    vec3 normal = normalize(position);

    // when not rough, take the one sample that every sample below would be
    if (roughness == 0.0)
    {
        vec3 sampleColor = textureLod(samplerCube(inputCubeMap, inputSampler), normal, environmentFilter.sampleLod).rgb;
        frag = vec4(any(isnan(sampleColor)) ? vec3(0.0) : sampleColor, environmentFilter.alpha);
        return;
    }

    // make the simplifying assumption that v equals r equals the normal
    vec3 r = normal;
    vec3 v = r;

    // compute filter color and total weight
    vec3 filterColor = vec3(0.0);
    float totalWeight = 0.0;
    for (uint i = 0u; i < SAMPLE_COUNT; ++i)
    {
        // generate a sample vector that's biased towards the preferred alignment direction (importance sampling)
        vec2 xi = hammersley(i, SAMPLE_COUNT);
        vec3 h = importanceSampleGGX(xi, normal, roughness);
        vec3 l = normalize(2.0 * dot(v, h) * h - v);

        // accumulate filter color and total weight
        float nDotL = saturate(dot(normal, l));
        if (nDotL > 0.0)
        {
            // sample from the environment filter's mip level based on roughness / pdf
            float d = distributionGGX(normal, h, roughness);
            float nDotH = saturate(dot(normal, h));
            float hDotV = saturate(dot(h, v));
            float pdf = d * nDotH / (4.0 * hDotV + 0.0001);
            float saTexel = 4.0 * PI / (6.0 * resolution * resolution);
            float saSample = 1.0 / (float(SAMPLE_COUNT) * pdf + 0.0001);
            float mipLevel = roughness == 0.0 ? 0.0 : 0.5 * log2(saSample / saTexel);
            vec3 sampleColor = textureLod(samplerCube(inputCubeMap, inputSampler), l, mipLevel).rgb;
            if (!any(isnan(sampleColor))) // TODO: understand why NaN can come from this sample and try to apply a more appropriate fix.
            {
                filterColor += sampleColor * nDotL;
                totalWeight += nDotL;
            }
        }
    }

    // normalize filtered color
    filterColor = filterColor / totalWeight;

    // write fragment
    frag = vec4(filterColor, environmentFilter.alpha);
}

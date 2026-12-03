#version 450 core

const int SAMPLES = 4; // per axis, over the span of input texels that each metering texel covers
const float LUMINANCE_MIN = 0.0001; // keeps black texels from pulling the average luminance down without bound
const float LUMINANCE_MAX = 65504.0; // keeps infinite texels from pushing the average luminance up without bound
const vec3 LUMINANCE_WEIGHTS = vec3(0.2126, 0.7152, 0.0722);

layout(set = 0, binding = 0) uniform texture2D inputTexture;

layout(set = 1, binding = 0) uniform sampler inputSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out float frag;

void main()
{
    // compute the span of input tex coords that this metering texel covers
    vec2 span = vec2(dFdx(texCoords).x, dFdy(texCoords).y);

    // average the log luminance of a grid of samples over the span
    float logLuminance = 0.0;
    for (int i = 0; i < SAMPLES; ++i)
    {
        for (int j = 0; j < SAMPLES; ++j)
        {
            vec2 offset = (vec2(i, j) + 0.5) / float(SAMPLES) - 0.5;
            vec3 color = texture(sampler2D(inputTexture, inputSampler), texCoords + offset * span, 0).rgb;
            float luminance = dot(color, LUMINANCE_WEIGHTS);
            logLuminance += log2(clamp(luminance, LUMINANCE_MIN, LUMINANCE_MAX));
        }
    }

    // write fragment
    frag = logLuminance / float(SAMPLES * SAMPLES);
}

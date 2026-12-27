#version 450 core

const float GAMMA = 2.2;
const vec3 LUMA_WEIGHTS = vec3(0.299, 0.587, 0.114);

struct FxaaStruct
{
    float spanMax;
    float reduceMinDivisor;
    float reduceMulDivisor;
};

layout(set = 0, binding = 0) uniform FxaaUniform { FxaaStruct fxaa; };
layout(set = 0, binding = 1) uniform texture2D inputTexture;

layout(set = 1, binding = 0) uniform sampler inputSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

float computeLuma(vec3 color)
{
    // edges are detected on gamma-encoded color since that's closer to how contrast is perceived
    return dot(pow(clamp(color, 0.0, 1.0), vec3(1.0 / GAMMA)), LUMA_WEIGHTS);
}

void main()
{
    // compute required reciprocals
    const float reduceMin = 1.0 / fxaa.reduceMinDivisor;
    const float reduceMul = 1.0 / fxaa.reduceMulDivisor;

    // compute texel size
    vec2 texelSize = 1.0 / textureSize(sampler2D(inputTexture, inputSampler), 0).xy;

    // compute luma values
    float lumaTL = computeLuma(texture(sampler2D(inputTexture, inputSampler), vec2(-1.0, -1.0) * texelSize + texCoords.xy).xyz);
    float lumaTR = computeLuma(texture(sampler2D(inputTexture, inputSampler), vec2(+1.0, -1.0) * texelSize + texCoords.xy).xyz);
    float lumaBL = computeLuma(texture(sampler2D(inputTexture, inputSampler), vec2(-1.0, +1.0) * texelSize + texCoords.xy).xyz);
    float lumaBR = computeLuma(texture(sampler2D(inputTexture, inputSampler), vec2(+1.0, +1.0) * texelSize + texCoords.xy).xyz);
    float lumaCC = computeLuma(texture(sampler2D(inputTexture, inputSampler), texCoords.xy).xyz);

    // compute blur direction
    vec2 dir;
    dir.x = -((lumaTL + lumaTR) - (lumaBL + lumaBR));
    dir.y = +((lumaTL + lumaBL) - (lumaTR + lumaBR));
    float dirReduce = max((lumaTL + lumaTR + lumaBL + lumaBR) * reduceMul * 0.25, reduceMin);
    float inverseDirAdjustment = 1.0/(min(abs(dir.x), abs(dir.y)) + dirReduce);
    dir = min(vec2(fxaa.spanMax), max(vec2(-fxaa.spanMax), dir * inverseDirAdjustment)) * texelSize;

    // sample the texture in two locations along the computed direction to create an initial blurred color
    vec3 result1 = 0.5 * (
        texture(sampler2D(inputTexture, inputSampler), dir * vec2(1.0 / 3.0 - 0.5) + texCoords.xy).xyz +
        texture(sampler2D(inputTexture, inputSampler), dir * vec2(2.0 / 3.0 - 0.5) + texCoords.xy).xyz);

    // sample the texture at additional points and blend them with the initial blur to refine the result
    vec3 result2 = result1 * 0.5 + 0.25 * (
        texture(sampler2D(inputTexture, inputSampler), dir * vec2(0.0 / 3.0 - 0.5) + texCoords.xy).xyz +
        texture(sampler2D(inputTexture, inputSampler), dir * vec2(3.0 / 3.0 - 0.5) + texCoords.xy).xyz);

    // compute the minimum and maximum luma of the surrounding texels to use for edge detection
    float lumaMin = min(lumaCC, min(min(lumaTL, lumaTR), min(lumaBL, lumaBR)));
    float lumaMax = max(lumaCC, max(max(lumaTL, lumaTR), max(lumaBL, lumaBR)));
    float lumaResult2 = computeLuma(result2);

    // write fragment
    frag =
        lumaResult2 < lumaMin || lumaResult2 > lumaMax ?
        vec4(result1, 1.0) :
        vec4(result2, 1.0);
}

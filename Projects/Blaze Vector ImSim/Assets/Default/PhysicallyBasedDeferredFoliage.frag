#version 450 core

// Writes foliage to the geometry buffers as PhysicallyBasedDeferredStatic.frag writes static models, except that albedo
// is tinted by the instance's vertex colors and no clear coat is written since the shared images and settings carry the
// wind instead.
// Fragments whose albedo alpha falls below ALBEDO_ALPHA_MIN are discarded so that foliage can be cut out of cards, and
// fragments outside the instance's level of detail fades are discarded by an ordered dither so that the levels on
// either side of a band cover complementary pixels as they cross-fade.

const float GAMMA = 2.2;
const float ALBEDO_ALPHA_MIN = 0.3; // must match the foliage shadow shaders
const float DITHER[16] = float[16]( // 4x4 ordered dither thresholds, centered in their intervals
    0.5 / 16.0, 8.5 / 16.0, 2.5 / 16.0, 10.5 / 16.0,
    12.5 / 16.0, 4.5 / 16.0, 14.5 / 16.0, 6.5 / 16.0,
    3.5 / 16.0, 11.5 / 16.0, 1.5 / 16.0, 9.5 / 16.0,
    15.5 / 16.0, 7.5 / 16.0, 13.5 / 16.0, 5.5 / 16.0);
const float SAA_VARIANCE = 0.1; // TODO: consider exposing as lighting config property.
const float SAA_THRESHOLD = 0.1; // TODO: consider exposing as lighting config property.

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };

layout(set = 1, binding = 0) uniform texture2D albedoTexture;
layout(set = 1, binding = 1) uniform texture2D roughnessTexture;
layout(set = 1, binding = 2) uniform texture2D metallicTexture;
layout(set = 1, binding = 3) uniform texture2D ambientOcclusionTexture;
layout(set = 1, binding = 4) uniform texture2D emissionTexture;
layout(set = 1, binding = 5) uniform texture2D normalTexture;
layout(set = 1, binding = 6) uniform texture2D subdermalTexture;
layout(set = 1, binding = 7) uniform texture2D finenessTexture;
layout(set = 1, binding = 8) uniform texture2D scatterTexture;
layout(set = 1, binding = 9) uniform texture2D sharedImage0Texture;
layout(set = 1, binding = 10) uniform texture2D sharedImage1Texture;
layout(set = 1, binding = 11) uniform texture2D sharedImage2Texture;
layout(set = 1, binding = 12) uniform texture2D userDefinedImage0Texture;
layout(set = 1, binding = 13) uniform texture2D userDefinedImage1Texture;
layout(set = 1, binding = 14) uniform texture2D userDefinedImage2Texture;

layout(set = 3, binding = 0) uniform sampler unfilteredSampler;
layout(set = 3, binding = 1) uniform sampler filteredSampler;
layout(set = 3, binding = 2) uniform sampler materialRepeatSampler;
layout(set = 3, binding = 3) uniform sampler materialRepeatMirrorSampler;
layout(set = 3, binding = 4) uniform sampler materialClampToEdge;
layout(set = 3, binding = 5) uniform sampler materialClampToBorder;

layout(location = 0) in vec4 position;
layout(location = 1) in vec2 texCoords;
layout(location = 2) in vec3 normal;
layout(location = 3) in vec4 tangentPlus;
layout(location = 4) flat in vec4 albedo;
layout(location = 5) flat in vec4 material;
layout(location = 6) flat in vec4 material2;
layout(location = 7) flat in vec4 subsurfacePlus;
layout(location = 8) flat in vec4 sharedSettings[2];
layout(location = 10) flat in vec4 userDefinedSettings[2];
layout(location = 12) in vec3 tint;
layout(location = 13) flat in vec2 fades;

layout(location = 0) out float depthOut;
layout(location = 1) out vec4 albedoPlusOut;
layout(location = 2) out vec4 materialOut;
layout(location = 3) out vec4 normalPlusOut;
layout(location = 4) out vec4 subdermalPlusOut;
layout(location = 5) out vec4 scatterPlusOut;
layout(location = 6) out vec4 clearCoatPlusOut;
layout(location = 7) out vec4 userDefinedBufferOut;

// NOTE: algorithm from Chapter 16 of OpenGL Shading Language.
vec3 saturate(vec3 rgb, float adjustment)
{
    const vec3 w = vec3(0.2126, 0.7152, 0.0722);
    vec3 luminance = vec3(dot(rgb, w));
    return mix(luminance, rgb, adjustment);
}

vec3 decodeNormal(vec2 normalEncoded)
{
    vec2 xy = normalEncoded * 2.0 - 1.0;
    float z = sqrt(max(0.0, 1.0 - dot(xy, xy)));
    return normalize(vec3(xy, z));
}

float signNotZero(float f)
{
    return f >= 0.0 ? 1.0 : -1.0;
}

vec2 signNotZero(vec2 v)
{
    return vec2(signNotZero(v.x), signNotZero(v.y));
}

vec2 encodeOctahedral(vec3 v)
{
    float l1norm = abs(v.x) + abs(v.y) + abs(v.z);
    vec2 result = v.xy * (1.0 / l1norm);
    if (v.z < 0.0)
    {
        result = (1.0 - abs(result.yx)) * signNotZero(result.xy);
    }
    return result;
}

void main()
{
    // discard by the level of detail fades, keeping the dither thresholds the instance has faded in past and not yet
    // faded out past, which the levels on either side of a band split between them
    ivec2 ditherCoords = ivec2(gl_FragCoord.xy) & 3;
    float dither = DITHER[ditherCoords.y * 4 + ditherCoords.x];
    if (dither >= fades.x || dither < 1.0 - fades.y) discard;

    // write depth
    depthOut = -(eye.view * position).z;

    // compute spatial converters
    vec3 normal = normalize(normal);
    vec3 tangent = normalize(tangentPlus.xyz);
    vec3 binormal = normalize(cross(normal, tangent)) * tangentPlus.w;
    if (!gl_FrontFacing)
    {
        // a back face is the other side of the same surface, so it faces the opposite way
        normal = -normal;
        tangent = -tangent;
        binormal = -binormal;
    }
    mat3 toWorld = mat3(tangent, binormal, normal);

    // compute albedo, marking whether the surface accepts snow cover (only static surfaces do)
    vec4 albedoSample = texture(sampler2D(albedoTexture, materialRepeatSampler), texCoords);
    if (albedoSample.a < ALBEDO_ALPHA_MIN) discard;
    albedoPlusOut = vec4(pow(albedoSample.rgb, vec3(GAMMA)) * albedo.rgb * tint, material2.z);

    // compute normal and ignore local light maps
    normalPlusOut.xyz = normalize(toWorld * decodeNormal(texture(sampler2D(normalTexture, materialRepeatSampler), texCoords).xy));
    normalPlusOut.w = material2.x;

    // compute roughness with specular anti-aliasing (Tokuyoshi & Kaplanyan 2019)
    // NOTE: the SAA algo also includes derivative scalars that are currently not utilized here due to lack of need -
    // https://github.com/google/filament/blob/d7b44a2585a7ce19615dbe226501acc3fe3f0c16/shaders/src/surface_shading_lit.fs#L41-L42
    float roughness = texture(sampler2D(roughnessTexture, materialRepeatSampler), texCoords).r * material.r;
    vec3 du = dFdx(normalPlusOut.xyz);
    vec3 dv = dFdy(normalPlusOut.xyz);
    float variance = SAA_VARIANCE * (dot(du, du) + dot(dv, dv));
    float roughnessKernal = min(2.0 * variance, SAA_THRESHOLD);
    float roughnessPerceptual = roughness * roughness;
    float roughnessPerceptualSquared = clamp(roughnessPerceptual * roughnessPerceptual + roughnessKernal, 0.0, 1.0);
    roughness = sqrt(sqrt(roughnessPerceptualSquared));

    // compute remaining material properties
    float ambientOcclusion = texture(sampler2D(ambientOcclusionTexture, materialRepeatSampler), texCoords).b * material.b;
    materialOut = vec4(roughness, 0.0, ambientOcclusion, 0.0);

    // compute subsurface scattering properties
    float scatterType = subsurfacePlus.g;
    if (scatterType != 0.0) // not no scatter
    {
        vec4 subdermal = texture(sampler2D(subdermalTexture, materialRepeatSampler), texCoords);
        float finenessOffset = subsurfacePlus.r;
        float fineness = texture(sampler2D(finenessTexture, materialRepeatSampler), texCoords).r;
        subdermalPlusOut.rgb = subdermal.a == 0.0 ? saturate(albedoPlusOut.rgb, 1.5) : subdermal.rgb;
        subdermalPlusOut.a = clamp(fineness + finenessOffset, 0.0, 1.5);
        vec4 scatter = texture(sampler2D(scatterTexture, materialRepeatSampler), texCoords);
        if (scatter.a == 0.0)
            scatterPlusOut.rgb =
                scatterType > 0.09 && scatterType < 0.11 ?
                vec3(1, 0.25, 0.04) : // skin scatter
                vec3(0.6, 1, 0.06); // foliage scatter
        else scatterPlusOut.rgb = scatter.rgb;
        scatterPlusOut.a = scatterType;
    }
    else
    {
        subdermalPlusOut = vec4(0.0);
        scatterPlusOut = vec4(0.0);
    }

    // write zero to clear coat buffer
    clearCoatPlusOut = vec4(0.0);

    // write zero to user-defined buffer
    userDefinedBufferOut = vec4(0.0);
}

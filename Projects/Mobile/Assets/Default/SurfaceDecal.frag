#version 450 core

// Projects a decal along its box's local -z onto the static surfaces within the box, as marked in albedo plus's alpha,
// blending its albedo, roughness, metallic and ambient occlusion, and normal over theirs by its opacity. Only the box's
// far faces draw, so each pixel draws once whether the eye is outside the box or inside it. The decal fades out over
// surfaces that turn away from it so that it doesn't smear down their sides.

const float GAMMA = 2.2;
const float DECAL_FACING_MIN = 0.1; // how much a surface must face the decal before the decal begins to show on it
const float DECAL_FACING_FULL = 0.4; // how much a surface must face the decal before the decal shows fully on it

struct Eye3dStruct
{
    vec3 center;
    mat4 view;
    mat4 viewInverse;
    mat4 projection;
    mat4 projectionInverse;
    mat4 viewProjection;
};

struct SurfaceDecalStruct
{
    mat4 model;
    mat4 modelInverse;
    vec4 texCoordsOffset;
    vec4 albedo;
    float roughness;
    float metallic;
    float ambientOcclusion;
    int albedoEnabled;
    int materialEnabled;
    int normalEnabled;
};

layout(set = 0, binding = 0) uniform Eye3dUniform { Eye3dStruct eye; };
layout(set = 0, binding = 1) uniform texture2D depthTexture;
layout(set = 0, binding = 2) uniform texture2D albedoPlusTexture;
layout(set = 0, binding = 3) uniform texture2D normalPlusTexture;

layout(set = 1, binding = 0) uniform texture2D albedoTexture;
layout(set = 1, binding = 1) uniform texture2D roughnessTexture;
layout(set = 1, binding = 2) uniform texture2D metallicTexture;
layout(set = 1, binding = 3) uniform texture2D ambientOcclusionTexture;
layout(set = 1, binding = 4) uniform texture2D normalTexture;

layout(set = 2, binding = 0) uniform SurfaceDecalUniform { SurfaceDecalStruct decal; };

layout(set = 3, binding = 0) uniform sampler unfilteredSampler;
layout(set = 3, binding = 1) uniform sampler materialSampler;

layout(location = 0) in vec3 positionLocal;
layout(location = 1) in vec3 position;

layout(location = 0) out vec4 albedoPlusOut;
layout(location = 1) out vec4 materialOut;
layout(location = 2) out vec4 normalPlusOut;

vec4 depthToPosition(float depth, vec2 texCoords)
{
    vec4 clip = vec4(texCoords * 2.0 - 1.0, 1.0, 1.0);
    vec4 rayView = eye.projectionInverse * clip;
    rayView /= rayView.w;
    vec3 positionView = rayView.xyz * (depth / -rayView.z);
    return eye.viewInverse * vec4(positionView, 1.0);
}

vec3 decodeNormal(vec2 normalEncoded)
{
    vec2 xy = normalEncoded * 2.0 - 1.0;
    float z = sqrt(max(0.0, 1.0 - dot(xy, xy)));
    return normalize(vec3(xy, z));
}

void main()
{
    // find which face of the box this fragment is on, keeping only the far faces so that each pixel draws once
    vec3 positionLocalAbs = abs(positionLocal);
    vec3 faceLocal =
        positionLocalAbs.x >= positionLocalAbs.y && positionLocalAbs.x >= positionLocalAbs.z ? vec3(sign(positionLocal.x), 0.0, 0.0) :
        positionLocalAbs.y >= positionLocalAbs.z ? vec3(0.0, sign(positionLocal.y), 0.0) :
        vec3(0.0, 0.0, sign(positionLocal.z));
    vec3 face = transpose(mat3(decal.modelInverse)) * faceLocal;
    bool far = dot(face, position - eye.center) > 0.0;

    // recover the surface behind this fragment and where it lies in the box
    vec2 resolution = vec2(textureSize(sampler2D(depthTexture, unfilteredSampler), 0));
    vec2 texCoords = gl_FragCoord.xy / resolution;
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoords).r;
    bool static_ = texture(sampler2D(albedoPlusTexture, unfilteredSampler), texCoords).a > 0.5;
    vec3 surface = depthToPosition(depth, texCoords).xyz;
    vec3 surfaceLocal = (decal.modelInverse * vec4(surface, 1.0)).xyz;
    bool inside = all(lessThanEqual(abs(surfaceLocal), vec3(0.5)));

    // fade the decal out over surfaces that turn away from it, using the surface's shading normal rather than one found
    // from its depth since the latter would reveal the facets of curved surfaces
    vec3 axisX = normalize(decal.model[0].xyz);
    vec3 axisZ = normalize(decal.model[2].xyz);
    vec3 surfaceNormal = normalize(texture(sampler2D(normalPlusTexture, unfilteredSampler), texCoords).xyz);
    float facing = smoothstep(DECAL_FACING_MIN, DECAL_FACING_FULL, dot(surfaceNormal, axisZ));

    // sample the decal at where the surface lies across the box's face
    vec2 decalTexCoords = decal.texCoordsOffset.xy + vec2(surfaceLocal.x + 0.5, 0.5 - surfaceLocal.y) * decal.texCoordsOffset.zw;
    vec4 albedoSample = texture(sampler2D(albedoTexture, materialSampler), decalTexCoords);
    float opacity = albedoSample.a * decal.albedo.a * facing;
    vec3 albedo = pow(albedoSample.rgb, vec3(GAMMA)) * decal.albedo.rgb;
    float roughness = texture(sampler2D(roughnessTexture, materialSampler), decalTexCoords).r * decal.roughness;
    float metallic = texture(sampler2D(metallicTexture, materialSampler), decalTexCoords).g * decal.metallic;
    float ambientOcclusion = texture(sampler2D(ambientOcclusionTexture, materialSampler), decalTexCoords).b * decal.ambientOcclusion;

    // orient the decal's normal about the surface's normal rather than the box's axis, its tangent being the box's x
    // axis laid onto the surface, so that a flat decal keeps the surface's normal however the box is tilted
    vec3 tangent = axisX - surfaceNormal * dot(axisX, surfaceNormal);
    float tangentLength = length(tangent);
    vec3 tangentFallback = normalize(cross(surfaceNormal, abs(surfaceNormal.x) < 0.9 ? vec3(1.0, 0.0, 0.0) : vec3(0.0, 1.0, 0.0)));
    tangent = tangentLength > 0.0001 ? tangent / tangentLength : tangentFallback;
    vec3 binormal = cross(tangent, surfaceNormal);
    mat3 toWorld = mat3(tangent, binormal, surfaceNormal);
    vec3 normal = normalize(toWorld * decodeNormal(texture(sampler2D(normalTexture, materialSampler), decalTexCoords).xy));

    // only draw over static surfaces inside the box, once per pixel
    if (!far || depth == 0.0 || !static_ || !inside) discard;

    // blend over the surface by opacity in the enabled channels, the blend keeping the surface's alphas
    albedoPlusOut = vec4(albedo, decal.albedoEnabled != 0 ? opacity : 0.0);
    materialOut = vec4(roughness, metallic, ambientOcclusion, decal.materialEnabled != 0 ? opacity : 0.0);
    normalPlusOut = vec4(normal, decal.normalEnabled != 0 ? opacity : 0.0);
}

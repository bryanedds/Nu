#version 450 core

// Ported from the SMAA reference implementation (https://github.com/iryoku/smaa) under the following license -
//
// Copyright (C) 2013 Jorge Jimenez (jorge@iryoku.com)
// Copyright (C) 2013 Jose I. Echevarria (joseignacioechevarria@gmail.com)
// Copyright (C) 2013 Belen Masia (bmasia@unizar.es)
// Copyright (C) 2013 Fernando Navarro (fernandn@microsoft.com)
// Copyright (C) 2013 Diego Gutierrez (diegog@unizar.es)
//
// Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
// documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
// rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
// permit persons to whom the Software is furnished to do so, subject to the following conditions: The above copyright
// notice and this permission notice shall be included in all copies or substantial portions of the Software. As
// clarification, there is no requirement that the copyright notice and permission be included in binary distributions
// of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE
// WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
// COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR
// OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

const float AREA_TEXTURE_DISTANCE_MAX = 16.0;
const float AREA_TEXTURE_DISTANCE_MAX_DIAGONAL = 20.0;
const vec2 AREA_TEXTURE_TEXEL_SIZE = 1.0 / vec2(160.0, 560.0);
const vec2 SEARCH_TEXTURE_SIZE = vec2(66.0, 33.0);
const vec2 SEARCH_TEXTURE_SIZE_PACKED = vec2(64.0, 16.0);

struct SmaaBlendingWeightStruct
{
    int searchSteps;
    int searchStepsDiagonal;
    float cornerRounding;
};

layout(set = 0, binding = 0) uniform SmaaBlendingWeightUniform { SmaaBlendingWeightStruct smaaBlendingWeight; };
layout(set = 0, binding = 1) uniform texture2D edgeTexture;
layout(set = 0, binding = 2) uniform texture2D areaTexture;
layout(set = 0, binding = 3) uniform texture2D searchTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;
layout(set = 1, binding = 1) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

vec4 rtMetrics; // texel size in xy, resolution in zw

vec4 sampleEdges(vec2 texCoordsSample)
{
    return textureLod(sampler2D(edgeTexture, filteredSampler), texCoordsSample, 0.0);
}

// decode two binary edges from a bilinear access offset by 0.25 between them.
vec2 decodeDiagonalBilinearAccess(vec2 e)
{
    e.r = e.r * abs(5.0 * e.r - 5.0 * 0.75);
    return round(e);
}

// decode two pairs of binary edges from bilinear accesses offset by 0.25 between them.
vec4 decodeDiagonalBilinearAccess(vec4 e)
{
    e.rb = e.rb * abs(5.0 * e.rb - 5.0 * 0.75);
    return round(e);
}

// search along a diagonal for its end.
vec2 searchDiagonal1(vec2 texCoordsStart, vec2 direction, out vec2 e)
{
    vec4 coord = vec4(texCoordsStart, -1.0, 1.0);
    vec3 t = vec3(rtMetrics.xy, 1.0);
    while (coord.z < float(smaaBlendingWeight.searchStepsDiagonal - 1) && coord.w > 0.9)
    {
        coord.xyz = t * vec3(direction, 1.0) + coord.xyz;
        e = sampleEdges(coord.xy).rg;
        coord.w = dot(e, vec2(0.5));
    }
    return coord.zw;
}

// search along the other diagonal for its end, fetching both of its edges at once with bilinear filtering.
vec2 searchDiagonal2(vec2 texCoordsStart, vec2 direction, out vec2 e)
{
    vec4 coord = vec4(texCoordsStart, -1.0, 1.0);
    coord.x += 0.25 * rtMetrics.x;
    vec3 t = vec3(rtMetrics.xy, 1.0);
    while (coord.z < float(smaaBlendingWeight.searchStepsDiagonal - 1) && coord.w > 0.9)
    {
        coord.xyz = t * vec3(direction, 1.0) + coord.xyz;
        e = sampleEdges(coord.xy).rg;
        e = decodeDiagonalBilinearAccess(e);
        coord.w = dot(e, vec2(0.5));
    }
    return coord.zw;
}

// look up the areas for a diagonal distance and crossing edges.
vec2 areaDiagonal(vec2 distance, vec2 e)
{
    vec2 texCoordsArea = vec2(AREA_TEXTURE_DISTANCE_MAX_DIAGONAL) * e + distance;
    texCoordsArea = AREA_TEXTURE_TEXEL_SIZE * texCoordsArea + 0.5 * AREA_TEXTURE_TEXEL_SIZE;
    texCoordsArea.x += 0.5; // diagonal areas are in the texture's right half
    return textureLod(sampler2D(areaTexture, filteredSampler), texCoordsArea, 0.0).rg;
}

// search for diagonal patterns and compute their weights.
vec2 computeDiagonalWeights(vec2 e)
{
    // search for the ends of the first diagonal
    vec2 weights = vec2(0.0);
    vec4 d;
    vec2 end;
    if (e.r > 0.0)
    {
        d.xz = searchDiagonal1(texCoords, vec2(-1.0, 1.0), end);
        d.x += float(end.y > 0.9);
    }
    else d.xz = vec2(0.0);
    d.yw = searchDiagonal1(texCoords, vec2(1.0, -1.0), end);

    // accumulate its areas when it's long enough
    if (d.x + d.y > 2.0)
    {
        // fetch the crossing edges
        vec4 coords = vec4(-d.x + 0.25, d.x, d.y, -d.y - 0.25) * rtMetrics.xyxy + texCoords.xyxy;
        vec4 c;
        c.xy = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(-1, 0)).rg;
        c.zw = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(1, 0)).rg;
        c.yxwz = decodeDiagonalBilinearAccess(c.xyzw);

        // merge the crossing edges at each side into a single value, removing them where no end was found
        vec2 cc = vec2(2.0) * c.xz + c.yw;
        if (d.z >= 0.9) cc.x = 0.0;
        if (d.w >= 0.9) cc.y = 0.0;

        // fetch the areas
        weights += areaDiagonal(d.xy, cc);
    }

    // search for the ends of the second diagonal
    d.xz = searchDiagonal2(texCoords, vec2(-1.0, -1.0), end);
    if (textureLodOffset(sampler2D(edgeTexture, filteredSampler), texCoords, 0.0, ivec2(1, 0)).r > 0.0)
    {
        d.yw = searchDiagonal2(texCoords, vec2(1.0, 1.0), end);
        d.y += float(end.y > 0.9);
    }
    else d.yw = vec2(0.0);

    // accumulate its areas when it's long enough
    if (d.x + d.y > 2.0)
    {
        // fetch the crossing edges
        vec4 coords = vec4(-d.x, -d.x, d.y, d.y) * rtMetrics.xyxy + texCoords.xyxy;
        vec4 c;
        c.x = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(-1, 0)).g;
        c.y = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(0, -1)).r;
        c.zw = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(1, 0)).gr;

        // merge the crossing edges at each side into a single value, removing them where no end was found
        vec2 cc = vec2(2.0) * c.xz + c.yw;
        if (d.z >= 0.9) cc.x = 0.0;
        if (d.w >= 0.9) cc.y = 0.0;

        // fetch the areas
        weights += areaDiagonal(d.xy, cc).gr;
    }

    // fin
    return weights;
}

// determine how many pixels to add in the last step of a search from the bilinearly-interpolated edges it fetched.
float searchLength(vec2 e, float offset)
{
    // the texture is flipped vertically, with left and right cases taking half of the space horizontally
    vec2 scale = SEARCH_TEXTURE_SIZE * vec2(0.5, -1.0);
    vec2 bias = SEARCH_TEXTURE_SIZE * vec2(offset, 1.0);

    // scale and bias to access texel centers
    scale += vec2(-1.0, 1.0);
    bias += vec2(0.5, -0.5);

    // convert from pixel coordinates to texture coordinates of the cropped texture
    scale *= 1.0 / SEARCH_TEXTURE_SIZE_PACKED;
    bias *= 1.0 / SEARCH_TEXTURE_SIZE_PACKED;

    // look up the search texture
    return textureLod(sampler2D(searchTexture, unfilteredSampler), scale * e + bias, 0.0).r;
}

// search left for the end of a horizontal edge, fetching four edges at a time with bilinear filtering.
float searchXLeft(vec2 texCoordsStart, float end)
{
    vec2 texCoordsSearch = texCoordsStart;
    vec2 e = vec2(0.0, 1.0);
    while (texCoordsSearch.x > end && e.g > 0.8281 && e.r == 0.0)
    {
        e = sampleEdges(texCoordsSearch).rg;
        texCoordsSearch = -vec2(2.0, 0.0) * rtMetrics.xy + texCoordsSearch;
    }
    float offset = -(255.0 / 127.0) * searchLength(e, 0.0) + 3.25;
    return rtMetrics.x * offset + texCoordsSearch.x;
}

// search right for the end of a horizontal edge, fetching four edges at a time with bilinear filtering.
float searchXRight(vec2 texCoordsStart, float end)
{
    vec2 texCoordsSearch = texCoordsStart;
    vec2 e = vec2(0.0, 1.0);
    while (texCoordsSearch.x < end && e.g > 0.8281 && e.r == 0.0)
    {
        e = sampleEdges(texCoordsSearch).rg;
        texCoordsSearch = vec2(2.0, 0.0) * rtMetrics.xy + texCoordsSearch;
    }
    float offset = -(255.0 / 127.0) * searchLength(e, 0.5) + 3.25;
    return -rtMetrics.x * offset + texCoordsSearch.x;
}

// search up for the end of a vertical edge, fetching four edges at a time with bilinear filtering.
float searchYUp(vec2 texCoordsStart, float end)
{
    vec2 texCoordsSearch = texCoordsStart;
    vec2 e = vec2(1.0, 0.0);
    while (texCoordsSearch.y > end && e.r > 0.8281 && e.g == 0.0)
    {
        e = sampleEdges(texCoordsSearch).rg;
        texCoordsSearch = -vec2(0.0, 2.0) * rtMetrics.xy + texCoordsSearch;
    }
    float offset = -(255.0 / 127.0) * searchLength(e.gr, 0.0) + 3.25;
    return rtMetrics.y * offset + texCoordsSearch.y;
}

// search down for the end of a vertical edge, fetching four edges at a time with bilinear filtering.
float searchYDown(vec2 texCoordsStart, float end)
{
    vec2 texCoordsSearch = texCoordsStart;
    vec2 e = vec2(1.0, 0.0);
    while (texCoordsSearch.y < end && e.r > 0.8281 && e.g == 0.0)
    {
        e = sampleEdges(texCoordsSearch).rg;
        texCoordsSearch = vec2(0.0, 2.0) * rtMetrics.xy + texCoordsSearch;
    }
    float offset = -(255.0 / 127.0) * searchLength(e.gr, 0.5) + 3.25;
    return -rtMetrics.y * offset + texCoordsSearch.y;
}

// look up the areas for an orthogonal distance and crossing edges.
vec2 area(vec2 distanceSqrt, float e1, float e2)
{
    // rounding prevents precision errors of bilinear filtering
    vec2 texCoordsArea = vec2(AREA_TEXTURE_DISTANCE_MAX) * round(4.0 * vec2(e1, e2)) + distanceSqrt;
    texCoordsArea = AREA_TEXTURE_TEXEL_SIZE * texCoordsArea + 0.5 * AREA_TEXTURE_TEXEL_SIZE;
    return textureLod(sampler2D(areaTexture, filteredSampler), texCoordsArea, 0.0).rg;
}

// reduce the weights of a horizontal edge near corners so that they stay sharp per the corner rounding.
void detectHorizontalCornerPattern(inout vec2 weights, vec4 coords, vec2 d)
{
    vec2 leftRight = step(d.xy, d.yx);
    vec2 rounding = (1.0 - smaaBlendingWeight.cornerRounding) * leftRight;
    rounding /= leftRight.x + leftRight.y; // reduce blending for pixels in the center of a line
    vec2 factor = vec2(1.0);
    factor.x -= rounding.x * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(0, 1)).r;
    factor.x -= rounding.y * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(1, 1)).r;
    factor.y -= rounding.x * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(0, -2)).r;
    factor.y -= rounding.y * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(1, -2)).r;
    weights *= clamp(factor, 0.0, 1.0);
}

// reduce the weights of a vertical edge near corners so that they stay sharp per the corner rounding.
void detectVerticalCornerPattern(inout vec2 weights, vec4 coords, vec2 d)
{
    vec2 leftRight = step(d.xy, d.yx);
    vec2 rounding = (1.0 - smaaBlendingWeight.cornerRounding) * leftRight;
    rounding /= leftRight.x + leftRight.y; // reduce blending for pixels in the center of a line
    vec2 factor = vec2(1.0);
    factor.x -= rounding.x * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(1, 0)).g;
    factor.x -= rounding.y * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(1, 1)).g;
    factor.y -= rounding.x * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xy, 0.0, ivec2(-2, 0)).g;
    factor.y -= rounding.y * textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zw, 0.0, ivec2(-2, 1)).g;
    weights *= clamp(factor, 0.0, 1.0);
}

void main()
{
    // compute render target metrics and pixel coordinates
    vec2 resolution = vec2(textureSize(sampler2D(edgeTexture, filteredSampler), 0));
    rtMetrics = vec4(1.0 / resolution, resolution);
    vec2 pixCoords = texCoords * rtMetrics.zw;

    // compute search offsets, sampling between edges so that four of them are fetched at once, with search ends
    vec4 offsets[3];
    offsets[0] = rtMetrics.xyxy * vec4(-0.25, -0.125, 1.25, -0.125) + texCoords.xyxy;
    offsets[1] = rtMetrics.xyxy * vec4(-0.125, -0.25, -0.125, 1.25) + texCoords.xyxy;
    float searchSpan = 2.0 * float(smaaBlendingWeight.searchSteps);
    offsets[2] = rtMetrics.xxyy * vec4(-1.0, 1.0, -1.0, 1.0) * searchSpan + vec4(offsets[0].xz, offsets[1].yw);

    // compute weights of an edge at north
    vec4 weights = vec4(0.0);
    vec2 e = texture(sampler2D(edgeTexture, filteredSampler), texCoords).rg;
    if (e.g > 0.0)
    {
        // search for diagonals first since they have both north and west edges
        weights.rg = computeDiagonalWeights(e);

        // skip horizontal and vertical processing when a diagonal is found since diagonals take priority
        if (weights.r == -weights.g)
        {
            // find the distance to the left, then fetch the left crossing edges two at a time with bilinear filtering
            vec2 d;
            vec3 coords;
            coords.x = searchXLeft(offsets[0].xy, offsets[2].x);
            coords.y = offsets[1].y;
            d.x = coords.x;
            float e1 = sampleEdges(coords.xy).r;

            // find the distance to the right
            coords.z = searchXRight(offsets[0].zw, offsets[2].y);
            d.y = coords.z;

            // convert distances to pixels, taking their square roots since the area texture is quadratically compressed
            d = abs(round(rtMetrics.zz * d - pixCoords.xx));
            vec2 distanceSqrt = sqrt(d);

            // fetch the right crossing edges
            float e2 = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.zy, 0.0, ivec2(1, 0)).r;

            // fetch the areas
            weights.rg = area(distanceSqrt, e1, e2);

            // fix corners
            coords.y = texCoords.y;
            detectHorizontalCornerPattern(weights.rg, coords.xyzy, d);
        }
        else e.r = 0.0; // skip vertical processing
    }

    // compute weights of an edge at west
    if (e.r > 0.0)
    {
        // find the distance to the top, then fetch the top crossing edges
        vec2 d;
        vec3 coords;
        coords.y = searchYUp(offsets[1].xy, offsets[2].z);
        coords.x = offsets[0].x;
        d.x = coords.y;
        float e1 = sampleEdges(coords.xy).g;

        // find the distance to the bottom
        coords.z = searchYDown(offsets[1].zw, offsets[2].w);
        d.y = coords.z;

        // convert distances to pixels, taking their square roots since the area texture is quadratically compressed
        d = abs(round(rtMetrics.ww * d - pixCoords.yy));
        vec2 distanceSqrt = sqrt(d);

        // fetch the bottom crossing edges
        float e2 = textureLodOffset(sampler2D(edgeTexture, filteredSampler), coords.xz, 0.0, ivec2(0, 1)).g;

        // fetch the areas
        weights.ba = area(distanceSqrt, e1, e2);

        // fix corners
        coords.x = texCoords.x;
        detectVerticalCornerPattern(weights.ba, coords.xyxz, d);
    }

    // fin
    frag = weights;
}

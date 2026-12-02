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

const float GAMMA = 2.2;
const float LOCAL_CONTRAST_ADAPTATION_FACTOR = 2.0;
const float DEPTH_THRESHOLD = 0.0025; // relative departure of inverse depth from flat at which a depth edge is detected
const float PREDICATION_SCALE = 2.0; // how much the luma threshold is raised away from depth edges
const float PREDICATION_STRENGTH = 0.4; // how much the raised luma threshold is lowered at depth edges
const vec3 LUMA_WEIGHTS = vec3(0.2126, 0.7152, 0.0722);
const int LUMA_EDGE_DETECTION = 0;
const int DEPTH_EDGE_DETECTION = 1;
const int PREDICATED_EDGE_DETECTION = 2;

struct SmaaEdgeDetectionStruct
{
    int edgeDetection;
    float threshold;
};

layout(set = 0, binding = 0) uniform SmaaEdgeDetectionUniform { SmaaEdgeDetectionStruct smaaEdgeDetection; };
layout(set = 0, binding = 1) uniform texture2D colorTexture;
layout(set = 0, binding = 2) uniform texture2D depthTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec2 frag;

float sampleLuma(vec2 texCoordsSample)
{
    // edges are detected on gamma-encoded color since that's closer to how contrast is perceived
    vec3 color = texture(sampler2D(colorTexture, unfilteredSampler), texCoordsSample).rgb;
    return dot(pow(clamp(color, 0.0, 1.0), vec3(1.0 / GAMMA)), LUMA_WEIGHTS);
}

float sampleDepthInverse(vec2 texCoordsSample)
{
    // inverse depth puts the sky, which has no depth, at zero as if infinitely far
    float depth = texture(sampler2D(depthTexture, unfilteredSampler), texCoordsSample).r;
    return depth > 0.0 ? 1.0 / depth : 0.0;
}

vec2 detectDepthEdges(vec2 texelSize)
{
    // sample inverse depths along the row and column through the pixel
    float depthInverse = sampleDepthInverse(texCoords);
    vec2 depthInverseNear = // left and top
        vec2(
            sampleDepthInverse(texCoords + texelSize * vec2(-1.0, 0.0)),
            sampleDepthInverse(texCoords + texelSize * vec2(0.0, -1.0)));
    vec2 depthInverseFar = // left-left and top-top
        vec2(
            sampleDepthInverse(texCoords + texelSize * vec2(-2.0, 0.0)),
            sampleDepthInverse(texCoords + texelSize * vec2(0.0, -2.0)));
    vec2 depthInverseOpposite = // right and bottom
        vec2(
            sampleDepthInverse(texCoords + texelSize * vec2(1.0, 0.0)),
            sampleDepthInverse(texCoords + texelSize * vec2(0.0, 1.0)));

    // detect left and top edges where the change in inverse depth departs from the changes on either side, since
    // inverse depth changes linearly across a flat surface so that surfaces seen at grazing angles aren't mistaken for
    // edges, relative to the inverse depth so that the threshold holds near and far
    vec2 change = depthInverse - depthInverseNear;
    vec2 changeBefore = depthInverseNear - depthInverseFar;
    vec2 changeAfter = depthInverseOpposite - depthInverse;
    vec2 departure = min(abs(change - changeBefore), abs(change - changeAfter));
    vec2 depthInverseMax = max(vec2(depthInverse), depthInverseNear);
    return step(vec2(DEPTH_THRESHOLD), departure / max(depthInverseMax, 1e-9));
}

void main()
{
    // compute texel size
    vec2 texelSize = 1.0 / textureSize(sampler2D(colorTexture, unfilteredSampler), 0);

    // detect edges from depth alone when desired, discarding when there are none
    if (smaaEdgeDetection.edgeDetection == DEPTH_EDGE_DETECTION)
    {
        vec2 edges = detectDepthEdges(texelSize);
        if (dot(edges, vec2(1.0)) == 0.0) discard;
        frag = edges;
        return;
    }

    // compute the luma threshold, raising it away from depth edges and lowering it at them when predicated so that
    // geometric edges are favored over texture and shading contrast
    vec2 threshold = vec2(smaaEdgeDetection.threshold);
    if (smaaEdgeDetection.edgeDetection == PREDICATED_EDGE_DETECTION)
        threshold *= PREDICATION_SCALE * (1.0 - PREDICATION_STRENGTH * detectDepthEdges(texelSize));

    // compute lumas of the pixel and its left and top neighbors
    float luma = sampleLuma(texCoords);
    float lumaLeft = sampleLuma(texCoords + texelSize * vec2(-1.0, 0.0));
    float lumaTop = sampleLuma(texCoords + texelSize * vec2(0.0, -1.0));

    // detect left and top edges by thresholding their deltas, discarding when there are none
    vec4 delta;
    delta.xy = abs(luma - vec2(lumaLeft, lumaTop));
    vec2 edges = step(threshold, delta.xy);
    if (dot(edges, vec2(1.0)) == 0.0) discard;

    // compute right and bottom deltas
    float lumaRight = sampleLuma(texCoords + texelSize * vec2(1.0, 0.0));
    float lumaBottom = sampleLuma(texCoords + texelSize * vec2(0.0, 1.0));
    delta.zw = abs(luma - vec2(lumaRight, lumaBottom));

    // compute the maximum delta in the direct neighborhood
    vec2 deltaMax = max(delta.xy, delta.zw);

    // compute left-left and top-top deltas
    float lumaLeftLeft = sampleLuma(texCoords + texelSize * vec2(-2.0, 0.0));
    float lumaTopTop = sampleLuma(texCoords + texelSize * vec2(0.0, -2.0));
    delta.zw = abs(vec2(lumaLeft, lumaTop) - vec2(lumaLeftLeft, lumaTopTop));

    // compute the final maximum delta
    deltaMax = max(deltaMax.xy, delta.zw);
    float deltaFinal = max(deltaMax.x, deltaMax.y);

    // adapt to local contrast so that weaker edges beside much stronger ones don't produce artifacts
    edges *= step(deltaFinal, LOCAL_CONTRAST_ADAPTATION_FACTOR * delta.xy);

    // fin
    frag = edges;
}

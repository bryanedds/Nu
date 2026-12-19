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

layout(set = 0, binding = 0) uniform texture2D colorTexture;
layout(set = 0, binding = 1) uniform texture2D blendingWeightTexture;

layout(set = 1, binding = 0) uniform sampler filteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec4 frag;

void main()
{
    // compute texel size
    vec2 texelSize = 1.0 / textureSize(sampler2D(colorTexture, filteredSampler), 0);

    // fetch the blending weights of the pixel's right, bottom, left and top edges
    vec4 a;
    a.x = texture(sampler2D(blendingWeightTexture, filteredSampler), texCoords + texelSize * vec2(1.0, 0.0)).a;
    a.y = texture(sampler2D(blendingWeightTexture, filteredSampler), texCoords + texelSize * vec2(0.0, 1.0)).g;
    a.wz = texture(sampler2D(blendingWeightTexture, filteredSampler), texCoords).xz;

    // pass through color when there's no blending
    if (dot(a, vec4(1.0)) < 1e-5)
    {
        frag = textureLod(sampler2D(colorTexture, filteredSampler), texCoords, 0.0);
    }
    else
    {
        // compute blending offsets and weights along whichever of the horizontal or vertical has the most blending
        bool horizontal = max(a.x, a.z) > max(a.y, a.w);
        vec4 blendingOffset = horizontal ? vec4(a.x, 0.0, a.z, 0.0) : vec4(0.0, a.y, 0.0, a.w);
        vec2 blendingWeight = horizontal ? a.xz : a.yw;
        blendingWeight /= dot(blendingWeight, vec2(1.0));

        // mix the pixel with its chosen neighbors by exploiting bilinear filtering
        vec4 blendingCoords = blendingOffset * vec4(texelSize, -texelSize) + texCoords.xyxy;
        vec4 color = blendingWeight.x * textureLod(sampler2D(colorTexture, filteredSampler), blendingCoords.xy, 0.0);
        color += blendingWeight.y * textureLod(sampler2D(colorTexture, filteredSampler), blendingCoords.zw, 0.0);
        frag = color;
    }
}

#version 450 core

const float CENTER_WEIGHT_SPREAD = 0.3; // how far from the screen center metering weight falls off, in screen heights
const float CENTER_WEIGHT_FLOOR = 0.25; // the least metering weight anywhere on the screen, relative to its center's
const int HISTOGRAM_BINS = 64;
const float HISTOGRAM_LOG_LUMINANCE_MIN = -14.0; // just below the log2 of the metering pass's least luminance
const float HISTOGRAM_LOG_LUMINANCE_MAX = 16.0; // just above the log2 of the metering pass's greatest luminance

struct AutoExposureAdaptationStruct
{
    int centerWeighted;
    float aspectRatio;
    float percentileMin;
    float percentileMax;
    int adaptedPreviously;
    float lightAdaptation;
    float darkAdaptation;
};

layout(set = 0, binding = 0) uniform AutoExposureAdaptationUniform { AutoExposureAdaptationStruct autoExposureAdaptation; };
layout(set = 0, binding = 1) uniform texture2D meteringTexture;
layout(set = 0, binding = 2) uniform texture2D luminanceTexture;

layout(set = 1, binding = 0) uniform sampler unfilteredSampler;

layout(location = 0) in vec2 texCoords;

layout(location = 0) out vec2 frag;

float computeWeight(ivec2 texel, ivec2 resolution)
{
    if (autoExposureAdaptation.centerWeighted == 0) return 1.0;
    vec2 offset = (vec2(texel) + 0.5) / vec2(resolution) - 0.5;
    offset.x *= autoExposureAdaptation.aspectRatio; // makes the falloff circular on screen
    float falloff = exp(-dot(offset, offset) / (2.0 * CENTER_WEIGHT_SPREAD * CENTER_WEIGHT_SPREAD));
    return mix(CENTER_WEIGHT_FLOOR, 1.0, falloff);
}

int computeHistogramBin(float logLuminance)
{
    float progress = (logLuminance - HISTOGRAM_LOG_LUMINANCE_MIN) / (HISTOGRAM_LOG_LUMINANCE_MAX - HISTOGRAM_LOG_LUMINANCE_MIN);
    return clamp(int(progress * float(HISTOGRAM_BINS)), 0, HISTOGRAM_BINS - 1);
}

void main()
{
    // build a histogram of weighted log luminance over all metering texels
    ivec2 meteringResolution = textureSize(sampler2D(meteringTexture, unfilteredSampler), 0);
    float histogram[HISTOGRAM_BINS];
    for (int i = 0; i < HISTOGRAM_BINS; ++i) histogram[i] = 0.0;
    float weightTotal = 0.0;
    for (int i = 0; i < meteringResolution.x; ++i)
    {
        for (int j = 0; j < meteringResolution.y; ++j)
        {
            ivec2 texel = ivec2(i, j);
            float logLuminance = texelFetch(sampler2D(meteringTexture, unfilteredSampler), texel, 0).r;
            float weight = computeWeight(texel, meteringResolution);
            histogram[computeHistogramBin(logLuminance)] += weight;
            weightTotal += weight;
        }
    }

    // compute the share of each histogram bin that falls between the percentiles, so that a bin holding a percentile
    // is metered only in the part that lies inside, keeping a sliver of window when the percentiles meet
    float percentileMin = clamp(autoExposureAdaptation.percentileMin, 0.0, 1.0);
    float percentileMax = clamp(autoExposureAdaptation.percentileMax, percentileMin, 1.0);
    float weightMin = weightTotal * percentileMin;
    float weightMax = max(weightTotal * percentileMax, weightMin + weightTotal * 0.0001);
    float histogramShares[HISTOGRAM_BINS];
    float weightCumulative = 0.0;
    for (int i = 0; i < HISTOGRAM_BINS; ++i)
    {
        float weightBin = histogram[i];
        float weightInside = min(weightCumulative + weightBin, weightMax) - max(weightCumulative, weightMin);
        histogramShares[i] = weightBin > 0.0 ? clamp(weightInside / weightBin, 0.0, 1.0) : 0.0;
        weightCumulative += weightBin;
    }

    // average the weighted log luminance of the texels between the percentiles
    float logLuminanceWeighted = 0.0;
    float weightAveraged = 0.0;
    for (int i = 0; i < meteringResolution.x; ++i)
    {
        for (int j = 0; j < meteringResolution.y; ++j)
        {
            ivec2 texel = ivec2(i, j);
            float logLuminance = texelFetch(sampler2D(meteringTexture, unfilteredSampler), texel, 0).r;
            float share = histogramShares[computeHistogramBin(logLuminance)];
            if (share > 0.0)
            {
                float weight = computeWeight(texel, meteringResolution) * share;
                logLuminanceWeighted += logLuminance * weight;
                weightAveraged += weight;
            }
        }
    }
    float logLuminance = logLuminanceWeighted / max(weightAveraged, 0.000001);

    // move the adapted log luminance toward the average, at the light adaptation rate when the scene is brighter and
    // the dark adaptation rate when darker, or take the average outright when there's no previous adaptation
    float logLuminanceAdapted = logLuminance;
    if (autoExposureAdaptation.adaptedPreviously != 0)
    {
        float logLuminancePrevious = texelFetch(sampler2D(luminanceTexture, unfilteredSampler), ivec2(0), 0).r;
        float adaptation =
            logLuminance > logLuminancePrevious ?
            autoExposureAdaptation.lightAdaptation :
            autoExposureAdaptation.darkAdaptation;
        logLuminanceAdapted = mix(logLuminancePrevious, logLuminance, adaptation);
    }

    // write fragment, the adapted log luminance along with the metered one that it adapts toward
    frag = vec2(logLuminanceAdapted, logLuminance);
}

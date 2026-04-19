#include <metal_stdlib>
using namespace metal;

// Snap continuous Oklab 64x64 to palette indices in [0, 256). Mirrors
// `nearestPalette` but outputs r8Uint (since the global palette fits
// in a byte) AND additionally writes a sRGB preview texture so the
// MTKView can display the palette-quantized frame directly.

struct SnapHeader {
    uint count;
};

inline float3 oklabToSrgb(float3 c) {
    float l_ = c.x + 0.3963377774 * c.y + 0.2158037573 * c.z;
    float m_ = c.x - 0.1055613458 * c.y - 0.0638541728 * c.z;
    float s_ = c.x - 0.0894841775 * c.y - 1.2914855480 * c.z;
    float l = l_ * l_ * l_;
    float m = m_ * m_ * m_;
    float s = s_ * s_ * s_;
    float r =  4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s;
    float g = -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s;
    float b = -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s;
    float3 rgb = clamp(float3(r, g, b), 0.0, 1.0);
    float3 lo = 12.92 * rgb;
    float3 hi = 1.055 * pow(rgb, 1.0 / 2.4) - 0.055;
    return select(lo, hi, rgb > 0.0031308);
}

kernel void snapToPalette(
    texture2d<float, access::read>   src        [[texture(0)]],
    texture2d<uint,  access::write>  outIdx     [[texture(1)]],
    texture2d<float, access::write>  outPreview [[texture(2)]],
    constant SnapHeader&             header     [[buffer(0)]],
    constant float4*                 palette    [[buffer(1)]],
    uint2                            gid        [[thread_position_in_grid]]
) {
    const uint w = src.get_width();
    const uint h = src.get_height();
    if (gid.x >= w || gid.y >= h) return;

    float3 p = src.read(gid).xyz;
    float best = FLT_MAX;
    uint bestIdx = 0;
    for (uint k = 0; k < header.count; ++k) {
        float3 c = palette[k].xyz;
        float3 d = p - c;
        float sq = dot(d, d);
        if (sq < best) {
            best = sq;
            bestIdx = k;
        }
    }
    outIdx.write(uint4(bestIdx, 0, 0, 0), gid);
    float3 snappedRGB = oklabToSrgb(palette[bestIdx].xyz);
    outPreview.write(float4(snappedRGB, 1.0), gid);
}

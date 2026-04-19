#include <metal_stdlib>
using namespace metal;

// NV12 camera frame -> 1024x1024 Oklab (rgba16Float: L, a, b, 1).
// Center-crops to square on input, scales to 1024^2 on output.

inline float3 linearSrgb(float3 c) {
    float3 lo = c / 12.92;
    float3 hi = pow((c + 0.055) / 1.055, 2.4);
    return select(lo, hi, c > 0.04045);
}

inline float3 ycbcrToLinear(float y, float2 cbcr) {
    float cb = cbcr.x - 0.5;
    float cr = cbcr.y - 0.5;
    float r = y + 1.5748 * cr;
    float g = y - 0.1873 * cb - 0.4681 * cr;
    float b = y + 1.8556 * cb;
    float3 srgb = clamp(float3(r, g, b), 0.0, 1.0);
    return linearSrgb(srgb);
}

inline float3 linearToOklab(float3 rgb) {
    float l = 0.4122214708 * rgb.r + 0.5363325363 * rgb.g + 0.0514459929 * rgb.b;
    float m = 0.2119034982 * rgb.r + 0.6806995451 * rgb.g + 0.1073969566 * rgb.b;
    float s = 0.0883024619 * rgb.r + 0.2817188376 * rgb.g + 0.6299787005 * rgb.b;
    float l_ = sign(l) * pow(abs(l), 1.0 / 3.0);
    float m_ = sign(m) * pow(abs(m), 1.0 / 3.0);
    float s_ = sign(s) * pow(abs(s), 1.0 / 3.0);
    float L = 0.2104542553 * l_ + 0.7936177850 * m_ - 0.0040720468 * s_;
    float a = 1.9779984951 * l_ - 2.4285922050 * m_ + 0.4505937099 * s_;
    float b = 0.0259040371 * l_ + 0.7827717662 * m_ - 0.8086757660 * s_;
    return float3(L, a, b);
}

kernel void nv12ToOklab(
    texture2d<float, access::sample> yTex        [[texture(0)]],
    texture2d<float, access::sample> cbcrTex     [[texture(1)]],
    texture2d<float, access::write>  outOklab    [[texture(2)]],
    uint2                            gid         [[thread_position_in_grid]]
) {
    const uint outW = outOklab.get_width();
    const uint outH = outOklab.get_height();
    if (gid.x >= outW || gid.y >= outH) return;

    const float srcW = float(yTex.get_width());
    const float srcH = float(yTex.get_height());
    const float side = min(srcW, srcH);
    const float ox = (srcW - side) * 0.5;
    const float oy = (srcH - side) * 0.5;

    constexpr sampler s(filter::linear, address::clamp_to_edge);
    float u = (float(gid.x) + 0.5) / float(outW);
    float v = (float(gid.y) + 0.5) / float(outH);
    float2 srcUV = float2((u * side + ox) / srcW,
                          (v * side + oy) / srcH);

    float y = yTex.sample(s, srcUV).r;
    float2 cbcr = cbcrTex.sample(s, srcUV).rg;
    float3 rgb = ycbcrToLinear(y, cbcr);
    float3 oklab = linearToOklab(rgb);
    outOklab.write(float4(oklab, 1.0), gid);
}

// Inverse: Oklab -> linear sRGB -> gamma sRGB, for preview.
inline float3 oklabToLinear(float3 c) {
    float l_ = c.x + 0.3963377774 * c.y + 0.2158037573 * c.z;
    float m_ = c.x - 0.1055613458 * c.y - 0.0638541728 * c.z;
    float s_ = c.x - 0.0894841775 * c.y - 1.2914855480 * c.z;
    float l = l_ * l_ * l_;
    float m = m_ * m_ * m_;
    float s = s_ * s_ * s_;
    float r =  4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s;
    float g = -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s;
    float b = -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s;
    return clamp(float3(r, g, b), 0.0, 1.0);
}

inline float3 gammaSrgb(float3 c) {
    float3 lo = 12.92 * c;
    float3 hi = 1.055 * pow(c, 1.0 / 2.4) - 0.055;
    return select(lo, hi, c > 0.0031308);
}

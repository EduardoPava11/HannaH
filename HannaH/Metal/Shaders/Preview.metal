#include <metal_stdlib>
using namespace metal;

// Phase-2 preview: NV12 (Y + CbCr) -> sRGB, with center square crop.
// Phase-3 will replace this pass with the full pyramid-double pipeline
// that renders Oklab L4 64x64 snapped to the effective 256-color palette.

struct VertexOut {
    float4 position [[position]];
    float2 uv;
};

// Full-screen quad emitted from vertex ID.
vertex VertexOut previewVS(uint vid [[vertex_id]]) {
    float2 pos[4] = {
        float2(-1.0, -1.0),
        float2( 1.0, -1.0),
        float2(-1.0,  1.0),
        float2( 1.0,  1.0),
    };
    float2 uv[4] = {
        float2(0.0, 1.0),
        float2(1.0, 1.0),
        float2(0.0, 0.0),
        float2(1.0, 0.0),
    };
    VertexOut out;
    out.position = float4(pos[vid], 0.0, 1.0);
    out.uv = uv[vid];
    return out;
}

// BT.709 Y'CbCr (full range) -> linear-ish sRGB. The source camera is
// full-range (kCVPixelFormatType_420YpCbCr8BiPlanarFullRange).
float3 ycbcrToRGB(float y, float2 cbcr) {
    float cb = cbcr.x - 0.5;
    float cr = cbcr.y - 0.5;
    float r = y + 1.5748 * cr;
    float g = y - 0.1873 * cb - 0.4681 * cr;
    float b = y + 1.8556 * cb;
    return clamp(float3(r, g, b), 0.0, 1.0);
}

fragment float4 previewFS(
    VertexOut in [[stage_in]],
    texture2d<float, access::sample> yTex [[texture(0)]],
    texture2d<float, access::sample> cbcrTex [[texture(1)]]
) {
    constexpr sampler s(filter::linear, address::clamp_to_edge);

    // Square-crop the source: letterbox by remapping uv around center.
    float srcW = float(yTex.get_width());
    float srcH = float(yTex.get_height());
    float side = min(srcW, srcH);
    float2 offset = float2((srcW - side) * 0.5, (srcH - side) * 0.5);
    float2 pix = float2(in.uv.x, in.uv.y) * float2(side, side) + offset;
    float2 uvSq = pix / float2(srcW, srcH);

    float y = yTex.sample(s, uvSq).r;
    float2 cbcr = cbcrTex.sample(s, uvSq).rg;
    float3 rgb = ycbcrToRGB(y, cbcr);
    return float4(rgb, 1.0);
}

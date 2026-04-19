#include <metal_stdlib>
using namespace metal;

// Nearest-neighbor palette assignment in Oklab. Used after each
// color-doubling step to produce the index plane for that level.
//
// The palette is supplied as an MTLBuffer of packed (L, a, b) triples
// (SIMD3<Float> padded to 4 floats for alignment).

struct PaletteHeader {
    uint count;  // number of palette entries, <= 256
};

kernel void nearestPalette(
    texture2d<float, access::read>     src        [[texture(0)]],
    texture2d<uint,  access::write>    outIdx     [[texture(1)]],
    constant PaletteHeader&            header     [[buffer(0)]],
    constant float4*                   palette    [[buffer(1)]],
    uint2                              gid        [[thread_position_in_grid]]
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
}

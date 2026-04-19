#include <metal_stdlib>
using namespace metal;

// Bayer 2x2 ordered dither on the L channel of an Oklab plane.
// Output is an r8Uint index texture with values {0,1} (Phase 3 style —
// matches the Hannah.Bayer.Dither interface where the L1 palette is
// {black, white}).

constant float bayer2[4] = {
    (0.5 / 4.0), (2.5 / 4.0),
    (3.5 / 4.0), (1.5 / 4.0)
};

kernel void bayerDither2(
    texture2d<float, access::read>  src         [[texture(0)]],
    texture2d<uint, access::write>  outIdx      [[texture(1)]],
    uint2                           gid         [[thread_position_in_grid]]
) {
    const uint dstW = outIdx.get_width();
    const uint dstH = outIdx.get_height();
    if (gid.x >= dstW || gid.y >= dstH) return;

    float4 src0 = src.read(gid);
    float L = src0.x;
    uint bx = gid.x & 1u;
    uint by = gid.y & 1u;
    float thr = bayer2[(by * 2u) + bx];
    uint bit = (L > thr) ? 1u : 0u;
    outIdx.write(uint4(bit, 0, 0, 0), gid);
}

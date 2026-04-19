#include <metal_stdlib>
using namespace metal;

// 2x2 -> 1 mean downsample for Oklab (rgba16Float).
kernel void meanDownsampleOklab(
    texture2d<float, access::read>  src [[texture(0)]],
    texture2d<float, access::write> dst [[texture(1)]],
    uint2 gid [[thread_position_in_grid]]
) {
    const uint dstW = dst.get_width();
    const uint dstH = dst.get_height();
    if (gid.x >= dstW || gid.y >= dstH) return;

    uint2 p0 = uint2(gid.x * 2,     gid.y * 2);
    uint2 p1 = uint2(gid.x * 2 + 1, gid.y * 2);
    uint2 p2 = uint2(gid.x * 2,     gid.y * 2 + 1);
    uint2 p3 = uint2(gid.x * 2 + 1, gid.y * 2 + 1);

    float4 a = src.read(p0);
    float4 b = src.read(p1);
    float4 c = src.read(p2);
    float4 d = src.read(p3);
    float4 mean = (a + b + c + d) * 0.25;
    dst.write(mean, gid);
}

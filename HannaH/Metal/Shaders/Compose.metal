#include <metal_stdlib>
using namespace metal;

// Laplacian-style weighted composition of the 7 pyramid levels into a
// single 64x64 Oklab texture. Each level is resampled to 64x64 by
// linear sampling; we then sum-weighted over them.
//
// weights[0..6] correspond to L0..L6 and should sum to 1.

struct ComposeParams {
    float weights[8];  // 7 used, pad to 8 for alignment
    uint  outSide;     // 64
};

kernel void composeLevels(
    texture2d<float, access::sample>  L0   [[texture(0)]],
    texture2d<float, access::sample>  L1   [[texture(1)]],
    texture2d<float, access::sample>  L2   [[texture(2)]],
    texture2d<float, access::sample>  L3   [[texture(3)]],
    texture2d<float, access::sample>  L4   [[texture(4)]],
    texture2d<float, access::sample>  L5   [[texture(5)]],
    texture2d<float, access::sample>  L6   [[texture(6)]],
    texture2d<float, access::write>   dst  [[texture(7)]],
    constant ComposeParams&           P    [[buffer(0)]],
    uint2                             gid  [[thread_position_in_grid]]
) {
    if (gid.x >= P.outSide || gid.y >= P.outSide) return;
    constexpr sampler s(filter::linear, address::clamp_to_edge);
    float2 uv = (float2(gid) + 0.5) / float(P.outSide);

    float3 acc = float3(0);
    acc += P.weights[0] * L0.sample(s, uv).xyz;
    acc += P.weights[1] * L1.sample(s, uv).xyz;
    acc += P.weights[2] * L2.sample(s, uv).xyz;
    acc += P.weights[3] * L3.sample(s, uv).xyz;
    acc += P.weights[4] * L4.sample(s, uv).xyz;
    acc += P.weights[5] * L5.sample(s, uv).xyz;
    acc += P.weights[6] * L6.sample(s, uv).xyz;

    dst.write(float4(acc, 1.0), gid);
}

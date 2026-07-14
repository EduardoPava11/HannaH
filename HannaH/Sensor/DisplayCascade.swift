import Foundation

/// Produces display-only RGB thumbnails of a DNG at a target grid
/// size. Used by `PipelineCoordinator.emitCascade` for the 7-level
/// progressive preview during processing.
///
/// This path is /display/, not ISP. It samples Color4 values at the
/// requested side length using the same `SampleColor4.sample` as the
/// real pipeline (so what the user sees is the actual calibrated-ish
/// data), then collapses to RGB at the thumbnail emission site.
///
/// Replaces the legacy `BayerDebayer` helper, which did a bilinear
/// reconstruction that broke the "no debayer in the ISP path" rule.
/// Here there is no Bayer-to-RGB interpolation: each thumb pixel is a
/// box-average of quads in its tile with `(Gr + Gb) / 2 → G` applied
/// only at the final byte-write.
enum DisplayCascade {

    /// RGB byte triples for a `side × side` thumbnail of the given DNG.
    /// Order is row-major: `[R0, G0, B0, R1, G1, B1, ...]`.
    static func rgbThumbnail(dng: DNGFrame, side: Int) -> [UInt8] {
        // Build a minimal HannahConfig whose pyramid level yields `side`.
        let level = bestLevel(for: side)
        var cfg = HannahConfig.default
        cfg.level = level
        // Sample to Color4 at native per-channel Bayer sites.
        let samples = SampleColor4.sample(config: cfg, dng: dng)
        let s = level.s
        precondition(s == samples.count.squareIntRoot(),
                     "sample grid must be s*s")
        var out = [UInt8](repeating: 0, count: s * s * 3)
        for i in 0..<(s * s) {
            let c = samples[i]
            let (r, g, b) = Color4<Double>(
                r: c.r.value, gr: c.gr.value, gb: c.gb.value, b: c.b.value
            ).collapseToRGB()
            out[3 * i    ] = to8(r)
            out[3 * i + 1] = to8(g)
            out[3 * i + 2] = to8(b)
        }
        return out
    }

    /// Best PyramidLevel whose `s` equals the target side. If no
    /// exact match, picks the smallest level whose `s` is `>= side`.
    static func bestLevel(for side: Int) -> PyramidLevel {
        let candidates: [PyramidLevel] = [.l2, .l3, .l4, .l5, .l6, .l7, .l8]
        for lvl in candidates where lvl.s == side {
            return lvl
        }
        // Fallback: smallest-at-or-above.
        for lvl in candidates where lvl.s >= side {
            return lvl
        }
        return .l2
    }

    private static func to8(_ x: Double) -> UInt8 {
        UInt8(Int((max(0, min(1, x)) * 255).rounded()))
    }
}

private extension Int {
    /// Integer square root via float round-trip. OK for small values.
    func squareIntRoot() -> Int {
        Int(Double(self).squareRoot().rounded())
    }
}

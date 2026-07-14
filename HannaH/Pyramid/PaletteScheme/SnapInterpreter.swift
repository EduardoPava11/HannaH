import Foundation

/// Layer 7 interpreter: assign pixels in a frame to indices into that
/// frame's effective palette. Mirror of `Hannah.PaletteScheme.Snap`.
enum SnapInterpreter {
    /// The ordered list of cells that make up frame `frameIdx`'s
    /// effective palette: spine ++ group-delta[frameIdx / 4] ++ deviation.
    /// Mirror of `effectivePaletteCells`.
    static func effectivePaletteCells(_ sp: SchemePalette, frameIdx: Int) -> [Int] {
        let spine = sp.globalCells
        let g = frameIdx / 4
        let delta: [Int] = g < sp.groupCells.count ? sp.groupCells[g] : []
        let dev: [Int] = frameIdx < sp.frameDeviation.count ? sp.frameDeviation[frameIdx] : []
        return spine + delta + dev
    }

    /// Assign each pixel of a frame to an index into that frame's
    /// effective palette. Mirror of `runSnap`.
    static func run(sp: SchemePalette, frameIdx: Int, samples: [T4D]) -> [Int] {
        let effCells = effectivePaletteCells(sp, frameIdx: frameIdx)
        switch sp.scheme.snap {
        case .oklabNearest:
            return snapOklab(effCells: effCells, okMap: sp.cellOklab, samples: samples)
        case .t4dEuclidean:
            return snapT4D(effCells: effCells, quantizer: sp.quantizer, samples: samples)
        case .tesseractExact:
            return snapExact(effCells: effCells, quantizer: sp.quantizer, samples: samples)
        }
    }

    /// Snap by 4D Euclidean distance across (R, G, B, T). Mirror of
    /// `snapT4D`. Uses all four axes in the metric; couples them, so
    /// not 4D-clean — reference only.
    private static func snapT4D(
        effCells: [Int], quantizer: QuantizerState, samples: [T4D]
    ) -> [Int] {
        guard !effCells.isEmpty else { return [Int](repeating: 0, count: samples.count) }
        let centroids: [T4D] = effCells.map { quantizer.reconstruct($0) }
        return samples.map { p in
            var bestIdx = 0
            var bestD = d4(p, centroids[0])
            for i in 1..<centroids.count {
                let d = d4(p, centroids[i])
                if d < bestD { bestD = d; bestIdx = i }
            }
            return bestIdx
        }
    }

    /// Strict 4D-pure snap: classify the pixel's cell and look up that
    /// cell in the palette. Pixels whose quantized cell is not in the
    /// palette fall back to index 0. Mirror of `snapExact`.
    private static func snapExact(
        effCells: [Int], quantizer: QuantizerState, samples: [T4D]
    ) -> [Int] {
        guard !effCells.isEmpty else { return [Int](repeating: 0, count: samples.count) }
        // Reverse lookup: cellIdx → effective-palette index.
        var cellToEff = [Int](repeating: -1, count: quantizer.cardinality)
        for (i, c) in effCells.enumerated() where c >= 0 && c < cellToEff.count {
            cellToEff[c] = i
        }
        return samples.map { p in
            let cell = quantizer.classify(p)
            let e = (cell >= 0 && cell < cellToEff.count) ? cellToEff[cell] : -1
            return max(0, e)
        }
    }

    private static func d4(_ a: T4D, _ b: T4D) -> Double {
        let dr = a.r - b.r
        let dg = a.g - b.g
        let db = a.b - b.b
        let dt = a.t - b.t
        return (dr * dr + dg * dg + db * db + dt * dt).squareRoot()
    }

    /// Snap by Oklab distance: the pixel's Oklab (from its T4D via
    /// linear sRGB) picks the closest cell in the effective palette.
    private static func snapOklab(
        effCells: [Int], okMap: [OklabColor], samples: [T4D]
    ) -> [Int] {
        guard !effCells.isEmpty else { return [Int](repeating: 0, count: samples.count) }
        // Precompute effective-palette Oklab row.
        let effOklab = effCells.map { okMap[$0] }
        return samples.map { p in
            let o = toOklab(p)
            var bestIdx = 0
            var bestD = effOklab[0].deltaE(o)
            for i in 1..<effOklab.count {
                let d = effOklab[i].deltaE(o)
                if d < bestD {
                    bestD = d
                    bestIdx = i
                }
            }
            return bestIdx
        }
    }

    private static func toOklab(_ p: T4D) -> OklabColor {
        let rl = srgbDecode(clamp01(p.r))
        let gl = srgbDecode(clamp01(p.g))
        let bl = srgbDecode(clamp01(p.b))
        return Palette.linearToOklab(r: rl, g: gl, b: bl)
    }

    private static func clamp01(_ x: Double) -> Double { max(0, min(1, x)) }

    private static func srgbDecode(_ x: Double) -> Double {
        x <= 0.04045 ? x / 12.92 : pow((x + 0.055) / 1.055, 2.4)
    }
}

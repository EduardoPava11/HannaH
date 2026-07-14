import Foundation

/// 1D histogram over the unit domain `[0, 1]`. Swift mirror of
/// `Hannah.Histogram.Histogram`.
///
/// `bins` has length `numBins`; `bins[i]` is the count of samples in
/// `[i / numBins, (i+1) / numBins)`. Out-of-range samples go into
/// `outLow` / `outHigh` instead of silently clamping.
struct Histogram: Sendable, Equatable {
    let numBins: Int
    let bins: [Int]
    let outLow: Int
    let outHigh: Int

    static func empty(numBins n: Int) -> Histogram {
        Histogram(numBins: n, bins: [Int](repeating: 0, count: n),
                  outLow: 0, outHigh: 0)
    }

    /// Sum of in-range bins plus out-of-range accumulators.
    var totalCount: Int { bins.reduce(0, +) + outLow + outHigh }

    /// The tallest bin's count. Useful for display normalization.
    var peak: Int { bins.max() ?? 0 }

    /// Build a histogram from a sequence of unit-domain doubles.
    static func build(numBins n: Int, samples: some Sequence<Double>) -> Histogram {
        var bins = [Int](repeating: 0, count: n)
        var lo = 0
        var hi = 0
        for x in samples {
            let i = binIndex(numBins: n, x: x)
            if i < 0 { lo &+= 1 }
            else if i >= n { hi &+= 1 }
            else { bins[i] &+= 1 }
        }
        return Histogram(numBins: n, bins: bins, outLow: lo, outHigh: hi)
    }

    /// Bin index for a unit-domain value. `< 0` → below range; `>= n` → above.
    static func binIndex(numBins n: Int, x: Double) -> Int {
        if x < 0 { return -1 }
        if x >= 1 { return n }
        return Int((x * Double(n)).rounded(.down))
    }
}

/// Five independent 1D marginals over `T5D`-shaped samples (R, Gr, Gb,
/// B, T). Swift mirror of `Hannah.Histogram.Histogram5`.
///
/// T is the normalized frame index in `[0, 1]`, NOT a color channel.
/// Palette selection lives in 4D color space; the T marginal is a
/// diagnostic for how evenly samples distribute across frames.
struct Histogram5: Sendable, Equatable {
    let numBins: Int
    let r: Histogram
    let gr: Histogram
    let gb: Histogram
    let b: Histogram
    let t: Histogram

    /// Build from a Stage-5 output: per-frame Color4 samples.
    static func build(
        numBins n: Int,
        frames: [[Color4<Uncertain>]]
    ) -> Histogram5 {
        let nFrames = frames.count
        var rs = [Double]()
        var grs = [Double]()
        var gbs = [Double]()
        var bs = [Double]()
        var ts = [Double]()
        let estimate = nFrames * (frames.first?.count ?? 0)
        rs.reserveCapacity(estimate)
        grs.reserveCapacity(estimate)
        gbs.reserveCapacity(estimate)
        bs.reserveCapacity(estimate)
        ts.reserveCapacity(estimate)

        for (f, frame) in frames.enumerated() {
            let tNorm: Double
            if nFrames <= 1 {
                tNorm = 0
            } else {
                tNorm = Double(f) / Double(nFrames - 1)
            }
            for sample in frame {
                rs.append(sample.r.value)
                grs.append(sample.gr.value)
                gbs.append(sample.gb.value)
                bs.append(sample.b.value)
                ts.append(tNorm)
            }
        }

        return Histogram5(
            numBins: n,
            r:  Histogram.build(numBins: n, samples: rs),
            gr: Histogram.build(numBins: n, samples: grs),
            gb: Histogram.build(numBins: n, samples: gbs),
            b:  Histogram.build(numBins: n, samples: bs),
            t:  Histogram.build(numBins: n, samples: ts)
        )
    }
}

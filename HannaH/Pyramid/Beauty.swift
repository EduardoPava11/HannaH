import Foundation

/// Birkhoff `M = O / C` beauty score for a rendered GIF's palette
/// usage. Mirror of `Hannah.BirkhoffBinomial.birkhoffBFromCounts`.
///
/// The score treats the observed per-cell count distribution as a
/// shape and compares it to a target PMF (a dyadic palindromic bell).
/// Order = 1 - normalized EMD to target; Complexity = normalized
/// Shannon entropy; M = O / C.
enum Beauty {
    struct Scores: Sendable, Equatable {
        var order: Double       // O — closeness to target PMF, in [0, 1]
        var complexity: Double  // C — normalized Shannon entropy, in [0, 1]
        var birkhoffM: Double   // M = O / max(C, ε)
    }

    /// Score a pipeline result.
    ///
    /// `indices`: all per-frame palette indices concatenated (64 × 4096
    /// for L6 default). `paletteSize`: number of cells in the global
    /// palette (<= 256). `target`: beauty target PMF.
    static func scores(
        indices: [UInt8],
        paletteSize: Int,
        target: DyadicBell
    ) -> Scores {
        let counts = colorCountHistogram(indices: indices, paletteSize: paletteSize)
        let o = order(counts: counts, target: target)
        let c = complexity(counts: counts)
        return Scores(
            order: o,
            complexity: c,
            birkhoffM: o / max(c, 1e-6)
        )
    }

    /// Bin k = "# palette cells used exactly k times" over the input
    /// indices. Mirror of `colorCountHistogram`.
    static func colorCountHistogram(indices: [UInt8], paletteSize: Int) -> [Int] {
        guard paletteSize > 0 else { return [] }
        var perCell = [Int](repeating: 0, count: paletteSize)
        for idx in indices {
            let i = Int(idx)
            if i < paletteSize { perCell[i] += 1 }
        }
        let mx = perCell.max() ?? 0
        guard mx > 0 else { return [] }
        var hist = [Int](repeating: 0, count: mx + 1)
        for c in perCell { hist[c] += 1 }
        return hist
    }

    /// Normalized EMD closeness to the dyadic-bell target PMF.
    static func order(counts: [Int], target: DyadicBell) -> Double {
        let n = target.shape.count
        guard n > 0 else { return 0 }
        let rebinned = rebinToLength(n, counts)
        let obsPMF = normalize(rebinned)
        let maxEmd = Double(max(0, n - 1))
        guard maxEmd > 0 else { return 0 }
        let emd = emd1D(obsPMF, target.pmf)
        return max(0, 1 - emd / maxEmd)
    }

    /// Normalized Shannon entropy of the color-usage count vector.
    static func complexity(counts: [Int]) -> Double {
        let total = Double(counts.reduce(0, +))
        guard total > 0 else { return 0 }
        let logN = log(Double(counts.count))
        guard logN > 0 else { return 0 }
        var h = 0.0
        for c in counts where c > 0 {
            let p = Double(c) / total
            h -= p * log(p)
        }
        return h / logN
    }

    // MARK: - Helpers

    private static func normalize(_ v: [Double]) -> [Double] {
        let s = v.reduce(0, +)
        guard s > 0 else { return [Double](repeating: 0, count: v.count) }
        return v.map { $0 / s }
    }

    private static func rebinToLength(_ n: Int, _ src: [Int]) -> [Double] {
        guard n > 0 else { return [] }
        if src.isEmpty { return [Double](repeating: 0, count: n) }
        if src.count == n { return src.map(Double.init) }
        let m = src.count
        let s = src.map(Double.init)
        return (0..<n).map { i in
            let lo = Double(i * m) / Double(n)
            let hi = Double((i + 1) * m) / Double(n)
            let jl = Int(lo.rounded(.down))
            let jh = min(m - 1, Int(hi.rounded(.down)))
            if jl == jh { return (hi - lo) * s[jl] }
            var acc = (Double(jl + 1) - lo) * s[jl]
            if jh > jl + 1 {
                for k in (jl + 1)..<jh { acc += s[k] }
            }
            acc += (hi - Double(jh)) * s[jh]
            return acc
        }
    }

    private static func emd1D(_ xs: [Double], _ ys: [Double]) -> Double {
        precondition(xs.count == ys.count)
        var acc = 0.0
        var carry = 0.0
        for i in 0..<xs.count {
            carry += xs[i] - ys[i]
            acc += abs(carry)
        }
        return acc
    }
}

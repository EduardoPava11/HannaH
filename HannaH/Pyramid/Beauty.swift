import Foundation

/// Swift mirror of `Hannah.BinomialEMD.orderScoreBinomial` and
/// `Hannah.BirkhoffBinomial.birkhoffB`. Same math, same semantics;
/// parity with the Haskell reference is covered by golden fixtures
/// (Phase 6).
enum Beauty {
    /// bin k = "# colors used exactly k times" over the 16×16 cells.
    static func colorCountHistogram(_ fingerprint: Fingerprint) -> [Int] {
        var counts = [Int](repeating: 0, count: fingerprint.palette.count)
        for index in fingerprint.indices {
            counts[Int(index)] += 1
        }
        guard let mx = counts.max() else { return [] }
        var hist = [Int](repeating: 0, count: mx + 1)
        for c in counts {
            hist[c] += 1
        }
        return hist
    }

    /// Resample a non-normalized integer histogram to a target length,
    /// preserving total mass.
    static func rebinToLength(_ n: Int, _ src: [Int]) -> [Double] {
        guard n > 0 else { return [] }
        if src.isEmpty { return Array(repeating: 0, count: n) }
        if src.count == n { return src.map(Double.init) }
        let m = src.count
        let s = src.map(Double.init)
        var out = [Double](repeating: 0, count: n)
        for i in 0..<n {
            let lo = Double(i * m) / Double(n)
            let hi = Double((i + 1) * m) / Double(n)
            let jl = Int(lo.rounded(.down))
            let jh = min(m - 1, Int(hi.rounded(.down)))
            if jl == jh {
                out[i] = (hi - lo) * s[jl]
            } else {
                var acc = (Double(jl + 1) - lo) * s[jl]
                if jh > jl + 1 {
                    for k in (jl + 1)..<jh {
                        acc += s[k]
                    }
                }
                acc += (hi - Double(jh)) * s[jh]
                out[i] = acc
            }
        }
        return out
    }

    static func normalize(_ v: [Double]) -> [Double] {
        let s = v.reduce(0, +)
        guard s > 0 else { return Array(repeating: 0, count: v.count) }
        return v.map { $0 / s }
    }

    /// Order score: 1 - EMD / maxEMD, in [0,1]. 1 = observed histogram
    /// exactly matches the target PMF.
    static func orderScore(
        target: DyadicBell,
        fingerprint: Fingerprint
    ) -> Double {
        let observed = colorCountHistogram(fingerprint)
        let shape = target.shape
        let n = shape.count
        let obsPMF = normalize(rebinToLength(n, observed))
        let tgtPMF = target.pmf
        let maxEmd = Double(max(0, n - 1))
        guard maxEmd > 0 else { return 0 }
        let emd = emd1D(obsPMF, tgtPMF)
        return max(0, 1 - emd / maxEmd)
    }

    /// Normalized Shannon entropy of the color-usage histogram in [0,1].
    /// Mirrors `Hannah.BirkhoffBinomial.complexityB`.
    static func complexity(_ fingerprint: Fingerprint) -> Double {
        var counts = [Int](repeating: 0, count: fingerprint.palette.count)
        for i in fingerprint.indices { counts[Int(i)] += 1 }
        let total = Double(counts.reduce(0, +))
        let logN = log(Double(fingerprint.palette.count))
        guard total > 0, logN > 0 else { return 0 }
        var h: Double = 0
        for c in counts {
            guard c > 0 else { continue }
            let p = Double(c) / total
            h -= p * log(p)
        }
        return h / logN
    }

    struct Scores: Sendable, Equatable {
        var order: Double      // M_numerator
        var complexity: Double // M_denominator
        var birkhoffM: Double  // order / max(complexity, 1e-6)
    }

    static func scores(
        target: DyadicBell,
        fingerprint: Fingerprint
    ) -> Scores {
        let o = orderScore(target: target, fingerprint: fingerprint)
        let c = complexity(fingerprint)
        return Scores(order: o, complexity: c, birkhoffM: o / max(c, 1e-6))
    }
}

import Foundation

/// Swift mirror of `Hannah.BinomialBeauty.DyadicBell`. Same integer shape,
/// same normalization. Parity-tested against Haskell golden fixtures.
struct DyadicBell: Sendable, Hashable {
    var peakExp: Int

    /// The integer palindromic ramp [1,1,2,4,...,2^n, 2^n,...,4,2,1,1].
    var shape: [Int] {
        guard peakExp >= 0 else { return [] }
        let ramp: [Int] = [1, 1] + (1...peakExp).map { 1 << $0 }
        return ramp + ramp.reversed()
    }

    /// Normalized PMF.
    var pmf: [Double] {
        let s = shape
        let total = Double(s.reduce(0, +))
        guard total > 0 else {
            return Array(repeating: 0, count: s.count)
        }
        return s.map { Double($0) / total }
    }

    /// Expected bin index E[k].
    var expected: Double {
        let p = pmf
        return p.enumerated().reduce(0.0) { acc, pair in
            acc + Double(pair.offset) * pair.element
        }
    }
}

/// 1-D Wasserstein / Earth-Mover distance between two PMFs of equal length.
/// Matches `Hannah.BinomialEMD.emd1D` in the Haskell spec.
func emd1D(_ p: [Double], _ q: [Double]) -> Double {
    precondition(p.count == q.count, "emd1D: length mismatch")
    var cumulative: Double = 0
    var total: Double = 0
    for i in 0..<p.count {
        cumulative += p[i] - q[i]
        total += abs(cumulative)
    }
    return total
}

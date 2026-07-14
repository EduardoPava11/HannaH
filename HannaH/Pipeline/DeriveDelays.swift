import Foundation

/// Split a total duration across K frames as integer centiseconds
/// (GIF tick). Guarantees each delay ≥ 1 cs and
/// `sum == round(totalSec * 100)` when feasible.
/// Mirror of `Hannah.GIF.deriveDelaysCs`.
enum DeriveDelays {
    static func centiseconds(totalSec: Double, k: Int) -> [Int] {
        guard k > 0 else { return [] }
        let totalCs = max(k, Int(round(totalSec * 100)))
        let base = totalCs / k
        let extra = totalCs - base * k
        return Array(repeating: base + 1, count: extra)
            + Array(repeating: base, count: k - extra)
    }
}

import Foundation

/// Layer 5 interpreter: extend an underflowing cell list to the
/// requested size using the scheme's `Padding` rule. Mirror of
/// `Hannah.PaletteScheme.Pad.padTo`.
enum PadInterpreter {
    /// Extend `picked` to at most `k` cells using `rule`. Never adds
    /// cells in `reserved` or already in `picked`.
    static func padTo(
        rule: Padding,
        k: Int,
        ctx: SelectorContext,
        okMap: [OklabColor],
        reserved: [Int],
        picked: [Int]
    ) -> [Int] {
        if picked.count >= k {
            return Array(picked.prefix(k))
        }
        switch rule {
        case .none:
            return picked
        case .fromOtherFrames:
            return padFromOtherFrames(k: k, ctx: ctx, reserved: reserved, picked: picked)
        case .latticeBFS:
            return padLatticeBFS(k: k, ctx: ctx, reserved: reserved, picked: picked)
        case .oklabNeighbors:
            return padOklabNeighbors(k: k, ctx: ctx, okMap: okMap, reserved: reserved, picked: picked)
        }
    }

    /// Simple lattice sweep (matches Haskell v0 `padLatticeBFS`, which
    /// does sequential `cellIndex` padding rather than true BFS).
    private static func padLatticeBFS(
        k: Int, ctx: SelectorContext, reserved: [Int], picked: [Int]
    ) -> [Int] {
        let taken = Set(reserved + picked)
        let need = k - picked.count
        var extras: [Int] = []
        for c in 0..<ctx.cardinality where !taken.contains(c) {
            extras.append(c)
            if extras.count >= need { break }
        }
        return picked + extras
    }

    /// Add cells closest in Oklab to the centroid of the picked set.
    /// Mirror of `padOklabNeighbors`.
    private static func padOklabNeighbors(
        k: Int, ctx: SelectorContext, okMap: [OklabColor],
        reserved: [Int], picked: [Int]
    ) -> [Int] {
        let taken = Set(reserved + picked)
        let need = k - picked.count
        let (cL, cA, cB): (Double, Double, Double) = {
            guard !picked.isEmpty else { return (0.5, 0, 0) }
            let n = Double(picked.count)
            var sL = 0.0, sA = 0.0, sB = 0.0
            for c in picked {
                let o = okMap[c]
                sL += o.L; sA += o.a; sB += o.b
            }
            return (sL / n, sA / n, sB / n)
        }()
        var scored: [(d: Double, c: Int)] = []
        scored.reserveCapacity(ctx.cardinality)
        for c in 0..<ctx.cardinality where !taken.contains(c) {
            let o = okMap[c]
            let dL = o.L - cL
            let dA = o.a - cA
            let dB = o.b - cB
            scored.append(((dL * dL + dA * dA + dB * dB).squareRoot(), c))
        }
        scored.sort {
            $0.d != $1.d ? $0.d < $1.d : $0.c < $1.c
        }
        let extras = scored.prefix(need).map(\.c)
        return picked + extras
    }

    private static func padFromOtherFrames(
        k: Int, ctx: SelectorContext, reserved: [Int], picked: [Int]
    ) -> [Int] {
        let takenSet = Set(reserved + picked)
        var extras: [Int] = []
        let need = k - picked.count
        for c in 0..<ctx.cardinality where !takenSet.contains(c) {
            // Occupied = appears in at least one frame.
            var occupied = false
            for row in ctx.frameHistogram where row[c] > 0 {
                occupied = true
                break
            }
            if occupied {
                extras.append(c)
                if extras.count >= need { break }
            }
        }
        return picked + extras
    }
}

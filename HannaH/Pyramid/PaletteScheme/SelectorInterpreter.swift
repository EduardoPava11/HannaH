import Foundation

/// Auxiliary data required by selectors. Mirror of
/// `Hannah.PaletteScheme.Select.SelectorContext`.
struct SelectorContext: @unchecked Sendable {
    /// Outer = frame, inner = cell, value = count.
    let frameHistogram: [[Int]]
    let cardinality: Int
    /// Per-cell Oklab — length == cardinality. Required by `deltaESpread`.
    let cellToOklab: [OklabColor]
    /// Target PMF for `birkhoffContribution`. `nil` when unavailable.
    let targetPMF: [Double]?

    static func make(
        histogram: [[Int]],
        okMap: [OklabColor],
        targetPMF: [Double]?
    ) -> SelectorContext {
        let card = okMap.count
        precondition(histogram.allSatisfy { $0.count == card },
                     "SelectorContext: histogram/oklab cardinality mismatch")
        return SelectorContext(
            frameHistogram: histogram,
            cardinality: card,
            cellToOklab: okMap,
            targetPMF: targetPMF
        )
    }

    /// Total count of a cell across all frames.
    func cellPopulation(_ c: Int) -> Int {
        var total = 0
        for row in frameHistogram { total += row[c] }
        return total
    }

    /// Number of frames in which this cell appears (count > 0).
    func cellPresence(_ c: Int) -> Int {
        var present = 0
        for row in frameHistogram where row[c] > 0 { present += 1 }
        return present
    }

    /// Temporal coverage: `max(frameIdx) - min(frameIdx) + 1` over
    /// frames containing this cell. Zero if never appears.
    func cellTemporalCoverage(_ c: Int) -> Int {
        var lo: Int?
        var hi: Int?
        for (i, row) in frameHistogram.enumerated() where row[c] > 0 {
            if lo == nil { lo = i }
            hi = i
        }
        guard let l = lo, let h = hi else { return 0 }
        return h - l + 1
    }
}

enum SelectorInterpreter {
    /// Run a `Selector`. Returns up to `k` unique cell indices.
    static func run(_ sel: Selector, k: Int, ctx: SelectorContext) -> [Int] {
        guard k > 0, ctx.cardinality > 0 else { return [] }
        switch sel {
        case .population:
            return byScore(k: k, ctx: ctx, score: ctx.cellPopulation)
        case .presence:
            return byScore(k: k, ctx: ctx, score: ctx.cellPresence)
        case .temporalCoverage:
            return byScore(k: k, ctx: ctx, score: ctx.cellTemporalCoverage)
        case .birkhoffContribution:
            return birkhoffGreedy(k: k, ctx: ctx)
        case .deltaESpread:
            return deltaEGreedy(k: k, ctx: ctx)
        }
    }

    /// Greedy Birkhoff-beauty-maximizing selection. Mirror of
    /// `selectBirkhoffContribution`. When target PMF is absent, falls
    /// back to `byScore(population)`.
    private static func birkhoffGreedy(k: Int, ctx: SelectorContext) -> [Int] {
        guard let target = ctx.targetPMF else {
            return byScore(k: k, ctx: ctx, score: ctx.cellPopulation)
        }
        var candidates: [Int] = (0..<ctx.cardinality).filter { ctx.cellPopulation($0) > 0 }
        var chosen: [Int] = []
        while chosen.count < k && !candidates.isEmpty {
            var bestIdx = -1
            var bestEmd = Double.infinity
            for (i, c) in candidates.enumerated() {
                let e = emdAfter(target: target,
                                 cells: chosen + [c],
                                 pop: ctx.cellPopulation)
                if e < bestEmd { bestEmd = e; bestIdx = i }
            }
            guard bestIdx >= 0 else { break }
            chosen.append(candidates.remove(at: bestIdx))
        }
        return chosen
    }

    /// EMD between the PMF induced by the chosen cells' populations
    /// (bucketed mod `|tgt|`) and the target PMF. Mirror of `emdAfter`.
    private static func emdAfter(target: [Double], cells: [Int], pop: (Int) -> Int) -> Double {
        let counts = cells.map(pop)
        let total = Double(counts.reduce(0, +))
        guard total > 0 else { return .infinity }
        let m = target.count
        var hist = [Int](repeating: 0, count: m)
        for c in counts { hist[c % m] += c }
        let pmf = hist.map { Double($0) / total }
        return emd1D(pmf, target)
    }

    private static func emd1D(_ xs: [Double], _ ys: [Double]) -> Double {
        precondition(xs.count == ys.count, "emd1D: length mismatch")
        var acc = 0.0
        var carry = 0.0
        for i in 0..<xs.count {
            carry += xs[i] - ys[i]
            acc += abs(carry)
        }
        return acc
    }

    /// Greedy max-min Oklab ΔE. Seed = most populous cell. Mirror of
    /// `selectDeltaESpread`.
    private static func deltaEGreedy(k: Int, ctx: SelectorContext) -> [Int] {
        let occupied = (0..<ctx.cardinality)
            .compactMap { c -> (pop: Int, cell: Int)? in
                let p = ctx.cellPopulation(c)
                return p > 0 ? (p, c) : nil
            }
        guard !occupied.isEmpty else { return [] }
        // Seed: highest population, ties broken by lowest cellIndex.
        let seed = occupied.reduce(occupied[0]) { best, cur in
            if cur.pop > best.pop { return cur }
            if cur.pop < best.pop { return best }
            return cur.cell < best.cell ? cur : best
        }.cell
        var chosen: [Int] = [seed]
        var pool: [Int] = occupied.map(\.cell).filter { $0 != seed }
        while chosen.count < k && !pool.isEmpty {
            var bestIdx = 0
            var bestScore = minDeltaE(pool[0], chosen, ctx.cellToOklab)
            var bestCell = pool[0]
            for i in 1..<pool.count {
                let s = minDeltaE(pool[i], chosen, ctx.cellToOklab)
                if s > bestScore || (s == bestScore && pool[i] < bestCell) {
                    bestScore = s
                    bestIdx = i
                    bestCell = pool[i]
                }
            }
            chosen.append(pool.remove(at: bestIdx))
        }
        return chosen
    }

    private static func minDeltaE(_ c: Int, _ chosen: [Int], _ okMap: [OklabColor]) -> Double {
        let p = okMap[c]
        var best = Double.infinity
        for q in chosen {
            let d = okMap[q].deltaE(p)
            if d < best { best = d }
        }
        return best
    }

    /// Generic top-k by a scalar score. Occupied-only (score ≤ 0 is
    /// excluded). Ties broken by ascending cell index.
    private static func byScore(
        k: Int, ctx: SelectorContext, score: (Int) -> Int
    ) -> [Int] {
        var scored: [(score: Int, cell: Int)] = []
        scored.reserveCapacity(ctx.cardinality)
        for c in 0..<ctx.cardinality {
            let s = score(c)
            if s > 0 { scored.append((s, c)) }
        }
        scored.sort {
            $0.score != $1.score ? $0.score > $1.score : $0.cell < $1.cell
        }
        return scored.prefix(k).map(\.cell)
    }
}

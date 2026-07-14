import Foundation

/// Layer 4 interpreter: decide, per frame, whether to pull extra
/// cells into the palette and pick them if so. Only meaningful under
/// `.spineDeltaDeviation`. Mirror of `Hannah.PaletteScheme.Deviate`.
enum DeviationInterpreter {
    /// Compute deviation cells for one frame, never overlapping spine
    /// or groupDelta, bounded by `devBudget`.
    static func run(
        scheme: PaletteScheme,
        devBudget: Int,
        frameIdx: Int,
        targetPMF: [Double]?,
        spine: [Int],
        groupDelta: [Int],
        frameHisto: [Int],
        okMap: [OklabColor]
    ) -> [Int] {
        guard devBudget > 0 else { return [] }
        let fire = shouldDeviate(
            rule: scheme.deviation, targetPMF: targetPMF,
            spine: spine, groupDelta: groupDelta,
            frameHisto: frameHisto, okMap: okMap
        )
        guard fire else { return [] }
        return pickCells(
            scheme: scheme, budget: devBudget, spine: spine, groupDelta: groupDelta,
            frameHisto: frameHisto, okMap: okMap, targetPMF: targetPMF
        )
    }

    // MARK: - Trigger

    private static func shouldDeviate(
        rule: DeviationRule,
        targetPMF: [Double]?,
        spine: [Int], groupDelta: [Int],
        frameHisto: [Int],
        okMap: [OklabColor]
    ) -> Bool {
        switch rule {
        case .never: return false
        case .always: return true
        case .birkhoffBelow(let theta):
            guard let tgt = targetPMF else { return false }
            return frameBirkhoffM(
                target: tgt, spine: spine, groupDelta: groupDelta, frameHisto: frameHisto
            ) < theta
        case .coverageBelow(let theta):
            return frameCoverageRatio(
                theta: theta, spine: spine, groupDelta: groupDelta, frameHisto: frameHisto
            ) < 0.5
        }
    }

    /// Birkhoff M = O / C, computed over the frame's effective-palette
    /// count vector (spine ++ delta). Mirror of `frameBirkhoffM`.
    static func frameBirkhoffM(
        target: [Double],
        spine: [Int], groupDelta: [Int], frameHisto: [Int]
    ) -> Double {
        let effCells = spine + groupDelta
        let counts = effCells.map { frameHisto[$0] }
        let c = complexityFromCounts(counts)
        let total = Double(counts.reduce(0, +))
        let m = target.count
        let obsPMF: [Double]
        if total <= 0 {
            obsPMF = [Double](repeating: 0, count: m)
        } else {
            let rebinned = rebin(n: m, src: counts)
            let s = rebinned.reduce(0, +)
            obsPMF = s <= 0 ? [Double](repeating: 0, count: m) : rebinned.map { $0 / s }
        }
        let maxEmd = Double(max(0, m - 1))
        let emd = emd1D(obsPMF, target)
        let o = maxEmd <= 0 ? 0 : max(0, 1 - emd / maxEmd)
        return o / max(c, 1e-6)
    }

    /// Fraction of the frame's pixels whose quantized cell is not in
    /// the effective palette. Higher = less coverage. Mirror of
    /// `frameCoverageRatio`.
    static func frameCoverageRatio(
        theta: Double,
        spine: [Int], groupDelta: [Int], frameHisto: [Int]
    ) -> Double {
        _ = theta
        let effSet = Set(spine + groupDelta)
        let total = Double(frameHisto.reduce(0, +))
        guard total > 0 else { return 1.0 }
        var inPal = 0.0
        for (i, n) in frameHisto.enumerated() where effSet.contains(i) {
            inPal += Double(n)
        }
        return 1.0 - inPal / total
    }

    // MARK: - Picking

    private static func pickCells(
        scheme: PaletteScheme,
        budget: Int,
        spine: [Int], groupDelta: [Int],
        frameHisto: [Int],
        okMap: [OklabColor],
        targetPMF: [Double]?
    ) -> [Int] {
        let taken = Set(spine + groupDelta)
        var masked = frameHisto
        for i in 0..<masked.count where taken.contains(i) { masked[i] = 0 }
        let ctx = SelectorContext.make(
            histogram: [masked], okMap: okMap, targetPMF: targetPMF
        )
        return SelectorInterpreter.run(scheme.deltaSelector, k: budget, ctx: ctx)
    }

    // MARK: - Helpers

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

    /// Normalized Shannon entropy of a count vector in [0, 1]. Mirror
    /// of `complexityBFromCounts`.
    private static func complexityFromCounts(_ counts: [Int]) -> Double {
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

    /// Rebin integer counts to a target length preserving mass.
    /// Mirror of `Hannah.PaletteScheme.Deviate.rebin`.
    private static func rebin(n: Int, src: [Int]) -> [Double] {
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
}

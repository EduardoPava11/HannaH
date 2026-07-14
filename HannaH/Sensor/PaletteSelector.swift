import Foundation

/// Research-grounded palette-selection strategies. Swift mirror of
/// `Hannah.PaletteSelector.PaletteSelector`.
///
/// Three families:
///   * Information-theoretic: `.population`, `.fisherInformation`,
///     `.mutualInformationTime`
///   * Perceptual: `.oklabDeltaE(deMin)`
///   * Aesthetic: `.birkhoffBeauty`, `.dyadicBellEMD(n)`
/// Plus `.hybrid([(weight, selector)])` for weighted linear combinations.
indirect enum PaletteSelector: Sendable, Equatable {
    // Information-theoretic
    case population
    case fisherInformation
    case mutualInformationTime
    // Perceptual
    case oklabDeltaE(deMin: Double)
    // Aesthetic
    case birkhoffBeauty
    case dyadicBellEMD(peakExp: Int)
    // Combinator
    case hybrid([HybridTerm])
}

/// A weighted term in a `.hybrid` selector. Wrapped in a struct so the
/// enum can stay `Equatable`.
struct HybridTerm: Sendable, Equatable {
    let weight: Double
    let selector: PaletteSelector
}

/// Everything a selector might need. Mirror of
/// `Hannah.PaletteSelector.ScoringContext`.
struct ScoringContext: Sendable {
    let samples: [Color4<Uncertain>]
    let frameIndex: [Int]
    let numFrames: Int
    let population: [Int]        // length 256
    let fisher: [Double]         // length 256

    static func build(
        samples: [Color4<Uncertain>],
        frameIndex: [Int],
        numFrames: Int
    ) -> ScoringContext {
        let valueSamples = samples.map { s in
            Color4<Double>(r: s.r.value, gr: s.gr.value, gb: s.gb.value, b: s.b.value)
        }
        return ScoringContext(
            samples: samples,
            frameIndex: frameIndex,
            numFrames: numFrames,
            population: Palette4ColorFit.populationHistogram(points: valueSamples),
            fisher: Palette4ColorFit.certaintyHistogram(points: samples)
        )
    }
}

enum PaletteSelectorScoring {

    /// Score the 256 cells under the given selector. Length-256
    /// `[Double]` mirrors the Haskell `VU.Vector Double`.
    static func scoreCells(
        selector: PaletteSelector,
        context: ScoringContext
    ) -> [Double] {
        switch selector {
        case .population:
            return context.population.map { Double($0) }
        case .fisherInformation:
            return context.fisher
        case .mutualInformationTime:
            return mutualInformationScore(context: context)
        case .oklabDeltaE(let deMin):
            return oklabDeltaEScore(context: context, deMin: deMin)
        case .birkhoffBeauty:
            return birkhoffScore(population: context.population)
        case .dyadicBellEMD(let peakExp):
            return dyadicBellEMDScore(population: context.population, peakExp: peakExp)
        case .hybrid(let terms):
            return combineWeighted(terms: terms, context: context)
        }
    }

    /// Top-k cells under the selector; ties broken by ascending index.
    static func fitWithSelector(
        selector: PaletteSelector,
        k: Int,
        context: ScoringContext
    ) -> Palette4Color {
        guard k > 0 else { return Palette4Color(cells: []) }
        let scores = scoreCells(selector: selector, context: context)
        var indexed: [(i: Int, s: Double)] = []
        indexed.reserveCapacity(Cell4Color.cardinality)
        for (i, s) in scores.enumerated() where s > 0 {
            indexed.append((i, s))
        }
        indexed.sort { lhs, rhs in
            if lhs.s != rhs.s { return lhs.s > rhs.s }
            return lhs.i < rhs.i
        }
        let chosen = indexed.prefix(k).map { Cell4Color(index: $0.i) }
        return Palette4Color(cells: Array(chosen))
    }

    // MARK: - Mutual-information estimator (Cover & Thomas 2006)

    private static func mutualInformationScore(context: ScoringContext) -> [Double] {
        let card = Cell4Color.cardinality
        let nF = context.numFrames
        let total = context.samples.count
        guard total > 0, nF > 0 else {
            return [Double](repeating: 0, count: card)
        }
        // joint[i * nF + f]
        var joint = [Int](repeating: 0, count: card * nF)
        for n in 0..<total {
            let s = context.samples[n]
            let v = Color4<Double>(r: s.r.value, gr: s.gr.value, gb: s.gb.value, b: s.b.value)
            let i = quantizeColor4(v).index
            let f = context.frameIndex[n]
            joint[i * nF + f] &+= 1
        }
        // Marginals
        var pCell = [Int](repeating: 0, count: card)
        for i in 0..<card {
            var sum = 0
            for f in 0..<nF { sum += joint[i * nF + f] }
            pCell[i] = sum
        }
        var pFrame = [Int](repeating: 0, count: nF)
        for f in 0..<nF {
            var sum = 0
            for i in 0..<card { sum += joint[i * nF + f] }
            pFrame[f] = sum
        }
        let tot = Double(total)
        func logSafe(_ x: Double) -> Double { x <= 0 ? 0 : Foundation.log(x) }

        var scores = [Double](repeating: 0, count: card)
        for i in 0..<card {
            let ci = Double(pCell[i])
            guard ci > 0 else { continue }
            var acc = 0.0
            for f in 0..<nF {
                let cij = Double(joint[i * nF + f])
                let cf = Double(pFrame[f])
                if cij > 0 && cf > 0 {
                    acc += (cij / tot) * (logSafe(cij * tot) - logSafe(ci * cf))
                }
            }
            scores[i] = acc
        }
        return scores
    }

    // MARK: - Oklab Delta-E spacing (Ottosson 2020)

    private static func oklabDeltaEScore(
        context: ScoringContext,
        deMin: Double
    ) -> [Double] {
        let card = Cell4Color.cardinality
        let pop = context.population
        var byPop: [(i: Int, pop: Int)] = []
        byPop.reserveCapacity(card)
        for i in 0..<card where pop[i] > 0 {
            byPop.append((i, pop[i]))
        }
        byPop.sort { $0.pop > $1.pop }
        var chosen = [Int]()
        var scores = [Double](repeating: 0, count: card)
        for (i, p) in byPop {
            let oklabI = cellOklab(index: i)
            var tooClose = false
            for j in chosen {
                if oklabI.deltaE(cellOklab(index: j)) < deMin {
                    tooClose = true
                    break
                }
            }
            if !tooClose {
                scores[i] = Double(p)
                chosen.append(i)
            }
        }
        return scores
    }

    private static func cellOklab(index: Int) -> OklabColor {
        let cell = Cell4Color(index: index)
        let c = cell.center  // Color4<Double>
        let g = (c.gr + c.gb) / 2
        return Palette.linearToOklab(r: c.r, g: g, b: c.b)
    }

    // MARK: - Birkhoff Beauty (Birkhoff 1933)

    private static func birkhoffScore(population: [Int]) -> [Double] {
        let target = DyadicBell(peakExp: 5)
        let order = Beauty.order(counts: population, target: target)
        let complex = Beauty.complexity(counts: population)
        let m = complex > 0 ? order / complex : 0
        let scale = max(0, m)
        return population.map { Double($0) * scale }
    }

    // MARK: - Dyadic-Bell EMD

    private static func dyadicBellEMDScore(population: [Int], peakExp: Int) -> [Double] {
        let target = DyadicBell(peakExp: peakExp)
        let targetPMF = target.pmf
        let total = max(1, population.reduce(0, +))
        let popPMF = population.map { Double($0) / Double(total) }
        let len = max(targetPMF.count, popPMF.count)
        func pad(_ v: [Double]) -> [Double] {
            v + [Double](repeating: 0, count: len - v.count)
        }
        let e = emd1D(pad(targetPMF), pad(popPMF))
        let globalScore = 1.0 / (1.0 + e)
        return population.map { Double($0) * globalScore }
    }

    // MARK: - Hybrid combinator

    private static func combineWeighted(
        terms: [HybridTerm],
        context: ScoringContext
    ) -> [Double] {
        guard !terms.isEmpty else {
            return [Double](repeating: 0, count: Cell4Color.cardinality)
        }
        let totalW = max(1e-12, terms.map { $0.weight }.reduce(0, +))
        let normalized = terms.map { ($0.weight / totalW, $0.selector) }
        var acc = [Double](repeating: 0, count: Cell4Color.cardinality)
        for (w, s) in normalized {
            let sub = scoreCells(selector: s, context: context)
            for i in 0..<acc.count {
                acc[i] += w * sub[i]
            }
        }
        return acc
    }
}

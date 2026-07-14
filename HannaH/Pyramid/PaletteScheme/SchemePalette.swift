import Foundation

/// The output of the scheme interpreter: quantizer state plus the
/// selected cells for spine + each group-delta + each per-frame
/// deviation. Mirror of `Hannah.PaletteScheme.Compose.SchemePalette`.
struct SchemePalette: @unchecked Sendable {
    let scheme: PaletteScheme
    let quantizer: QuantizerState
    let cellOklab: [OklabColor]       // length == quantizer.cardinality
    let globalCells: [Int]            // spine (CSpineDelta*) or flat palette (CFlatGlobal)
    let groupCells: [[Int]]           // one per 4-frame group; empty under CFlatGlobal
    let frameDeviation: [[Int]]       // per-frame extras; empty under DNever
    let totalFrames: Int
}

enum Compose {
    /// Map every cell to its Oklab representative (derived from the
    /// quantizer's reconstruct). Mirror of `cellOklabMap`.
    static func cellOklabMap(_ qs: QuantizerState) -> [OklabColor] {
        (0..<qs.cardinality).map { i in
            let p = qs.reconstruct(i)
            let rl = srgbDecode(clamp01(p.r))
            let gl = srgbDecode(clamp01(p.g))
            let bl = srgbDecode(clamp01(p.b))
            return Palette.linearToOklab(r: rl, g: gl, b: bl)
        }
    }

    /// Classify every sample of every frame against the quantizer and
    /// bucket into a per-frame per-cell count histogram. Mirror of
    /// `frameHistogram`.
    static func frameHistogram(
        qs: QuantizerState,
        perFrame: [[T4D]]
    ) -> [[Int]] {
        perFrame.map { frame in
            var row = [Int](repeating: 0, count: qs.cardinality)
            for p in frame { row[qs.classify(p)] += 1 }
            return row
        }
    }

    /// The main interpreter. Wires Layer 1 (quantize), Layer 2 (select
    /// spine + per-group deltas), Layer 3 (compose), Layer 5 (pad).
    /// Layer 4 (deviation) is stubbed to empty under `DNever`.
    /// Mirror of `Hannah.PaletteScheme.Compose.buildSchemePalette`.
    static func build(
        scheme: PaletteScheme,
        targetPMF: [Double]?,
        perFrame: [[T4D]]
    ) -> SchemePalette {
        let allSamples = perFrame.flatMap { $0 }
        let qs = QuantizerFitter.fit(scheme.quantizer, samples: allSamples)
        let okMap = cellOklabMap(qs)
        let histo = frameHistogram(qs: qs, perFrame: perFrame)
        let ctxGlobal = SelectorContext.make(
            histogram: histo, okMap: okMap, targetPMF: targetPMF
        )
        let totalFrames = perFrame.count

        switch scheme.composition {
        case .flatGlobal(let k):
            let cells = SelectorInterpreter.run(scheme.spineSelector, k: k, ctx: ctxGlobal)
            let padded = PadInterpreter.padTo(
                rule: scheme.padding, k: k,
                ctx: ctxGlobal, okMap: okMap,
                reserved: [], picked: cells
            )
            return SchemePalette(
                scheme: scheme, quantizer: qs, cellOklab: okMap,
                globalCells: padded, groupCells: [], frameDeviation: [],
                totalFrames: totalFrames
            )

        case .spineDelta(let sSize, let dSize):
            let spine = SelectorInterpreter.run(scheme.spineSelector, k: sSize, ctx: ctxGlobal)
            let spinePadded = PadInterpreter.padTo(
                rule: scheme.padding, k: sSize,
                ctx: ctxGlobal, okMap: okMap,
                reserved: [], picked: spine
            )
            let groups = buildGroups(
                scheme: scheme, ctxGlobal: ctxGlobal, okMap: okMap,
                spine: spinePadded, histo: histo,
                totalFrames: totalFrames, dSize: dSize
            )
            return SchemePalette(
                scheme: scheme, quantizer: qs, cellOklab: okMap,
                globalCells: spinePadded, groupCells: groups, frameDeviation: [],
                totalFrames: totalFrames
            )

        case .spineDeltaDeviation(let sSize, let dSize, let devBudget):
            let spine = SelectorInterpreter.run(scheme.spineSelector, k: sSize, ctx: ctxGlobal)
            let spinePadded = PadInterpreter.padTo(
                rule: scheme.padding, k: sSize,
                ctx: ctxGlobal, okMap: okMap,
                reserved: [], picked: spine
            )
            let groups = buildGroups(
                scheme: scheme, ctxGlobal: ctxGlobal, okMap: okMap,
                spine: spinePadded, histo: histo,
                totalFrames: totalFrames, dSize: dSize
            )
            // Per-frame deviation pass: each frame checks its
            // DeviationRule and may pull up to devBudget extra cells.
            var deviations: [[Int]] = []
            deviations.reserveCapacity(totalFrames)
            for i in 0..<totalFrames {
                let g = i / 4
                let groupDelta: [Int] = g < groups.count ? groups[g] : []
                let dev = DeviationInterpreter.run(
                    scheme: scheme,
                    devBudget: devBudget,
                    frameIdx: i,
                    targetPMF: targetPMF,
                    spine: spinePadded,
                    groupDelta: groupDelta,
                    frameHisto: histo[i],
                    okMap: okMap
                )
                deviations.append(dev)
            }
            return SchemePalette(
                scheme: scheme, quantizer: qs, cellOklab: okMap,
                globalCells: spinePadded, groupCells: groups, frameDeviation: deviations,
                totalFrames: totalFrames
            )
        }
    }

    /// Build per-group delta palettes. Spine is masked from each
    /// group's histogram before selecting.
    private static func buildGroups(
        scheme: PaletteScheme,
        ctxGlobal: SelectorContext,
        okMap: [OklabColor],
        spine: [Int],
        histo: [[Int]],
        totalFrames: Int,
        dSize: Int
    ) -> [[Int]] {
        let spineSet = Set(spine)
        let nGroups = totalFrames / 4
        var groups: [[Int]] = []
        groups.reserveCapacity(nGroups)
        for g in 0..<nGroups {
            let groupHisto = Array(histo[(4 * g)..<(4 * g + 4)])
            let masked: [[Int]] = groupHisto.map { row in
                var r = row
                for i in spineSet { r[i] = 0 }
                return r
            }
            let maskedCtx = SelectorContext.make(
                histogram: masked, okMap: okMap, targetPMF: ctxGlobal.targetPMF
            )
            let picked = SelectorInterpreter.run(
                scheme.deltaSelector, k: dSize, ctx: maskedCtx
            )
            let padded = PadInterpreter.padTo(
                rule: scheme.padding, k: dSize,
                ctx: maskedCtx, okMap: okMap,
                reserved: spine, picked: picked
            )
            groups.append(padded)
        }
        return groups
    }

    // MARK: helpers

    private static func clamp01(_ x: Double) -> Double { max(0, min(1, x)) }

    private static func srgbDecode(_ x: Double) -> Double {
        x <= 0.04045 ? x / 12.92 : pow((x + 0.055) / 1.055, 2.4)
    }
}

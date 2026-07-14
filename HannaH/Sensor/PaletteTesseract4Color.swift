import Foundation

/// A cell in the 4⁴ = 256 lattice over pure color (R, Gr, Gb, B).
/// Swift mirror of `Hannah.PaletteTesseract4Color.Cell4Color`.
///
/// Distinct from the existing `Tesseract4Cell` in `PaletteTesseract.swift`,
/// whose fourth axis is the frame index T. Here all four axes are
/// color channels; T is NOT a palette dimension.
///
/// Index encoding (mixed-radix base 4):
///
/// ```
/// cell4Index = cR + 4·cGr + 16·cGb + 64·cB
/// ```
///
/// R is the fastest axis, B the slowest — matches the Haskell
/// convention for byte-compatible GIF89a palette addressing.
struct Cell4Color: Sendable, Equatable, Hashable {
    let index: Int

    /// Total cells in the lattice.
    static let cardinality = 256

    /// Bins per axis.
    static let bins = 4

    /// Build from per-axis coordinates; inputs clamped to [0, bins).
    init(cR: Int, cGr: Int, cGb: Int, cB: Int) {
        let b = Cell4Color.bins
        let clamp = { (x: Int) in max(0, min(b - 1, x)) }
        let i = clamp(cR)
              + b * clamp(cGr)
              + b * b * clamp(cGb)
              + b * b * b * clamp(cB)
        self.index = i
    }

    /// Build from raw index in [0, 256). Out-of-range inputs clamp.
    init(index i: Int) {
        let (j) = max(0, min(Cell4Color.cardinality - 1, i))
        self.index = j
    }

    /// Recover (cR, cGr, cGb, cB).
    var coords: (r: Int, gr: Int, gb: Int, b: Int) {
        let b = Cell4Color.bins
        let cR = index % b
        let i1 = index / b
        let cGr = i1 % b
        let i2 = i1 / b
        let cGb = i2 % b
        let cB = i2 / b
        return (cR, cGr, cGb, cB)
    }

    /// Cell center in unit-domain `Color4<Double>`.
    var center: Color4<Double> {
        let (cR, cGr, cGb, cB) = coords
        let n = Double(Cell4Color.bins)
        return Color4(
            r:  (Double(cR)  + 0.5) / n,
            gr: (Double(cGr) + 0.5) / n,
            gb: (Double(cGb) + 0.5) / n,
            b:  (Double(cB)  + 0.5) / n
        )
    }
}

/// Floor a `Color4<Double>` point onto the lattice. Values outside
/// `[0, 1]` clamp to the outermost bin.
func quantizeColor4(_ c: Color4<Double>) -> Cell4Color {
    func bin(_ x: Double) -> Int {
        let clamped = max(0, min(1, x))
        let i = Int((clamped * Double(Cell4Color.bins)).rounded(.down))
        return min(Cell4Color.bins - 1, i)
    }
    return Cell4Color(
        cR:  bin(c.r),
        cGr: bin(c.gr),
        cGb: bin(c.gb),
        cB:  bin(c.b)
    )
}

/// Deterministic, ordered set of occupied cells. Swift mirror of
/// `Hannah.PaletteTesseract4Color.Palette4Color`.
struct Palette4Color: Sendable, Equatable {
    let cells: [Cell4Color]

    var size: Int { cells.count }
}

// MARK: - Fitters

enum Palette4ColorFit {

    /// Top-k cells ranked by sample count. Ties broken by ascending
    /// `Cell4Color.index`. Mirror of `fitPopulationCells`.
    static func fitPopulation(
        k: Int,
        points: [Color4<Double>]
    ) -> Palette4Color {
        guard k > 0 else { return Palette4Color(cells: []) }
        let hist = populationHistogram(points: points)
        return topK(k: k, scores: hist.map { Double($0) })
    }

    /// Top-k cells ranked by `Σ(1/σ²)` over each cell's samples. Mirror
    /// of `fitCertaintyWeightedCells`.
    ///
    /// Each sample's per-channel sigmas combine in quadrature:
    /// `σ_cell² = σ_R² + σ_Gr² + σ_Gb² + σ_B²`. Samples with sigma=0
    /// in every channel get a very large weight (1 / sigmaFloor)
    /// so they dominate finite-sigma competitors.
    static func fitCertaintyWeighted(
        k: Int,
        points: [Color4<Uncertain>]
    ) -> Palette4Color {
        guard k > 0 else { return Palette4Color(cells: []) }
        let hist = certaintyHistogram(points: points)
        return topK(k: k, scores: hist)
    }

    // MARK: - Histograms (exposed for diagnostics)

    static func populationHistogram(points: [Color4<Double>]) -> [Int] {
        var h = [Int](repeating: 0, count: Cell4Color.cardinality)
        for p in points {
            let i = quantizeColor4(p).index
            h[i] &+= 1
        }
        return h
    }

    static func certaintyHistogram(points: [Color4<Uncertain>]) -> [Double] {
        var h = [Double](repeating: 0, count: Cell4Color.cardinality)
        let sigmaFloor = 1e-12
        for s in points {
            let value = Color4<Double>(
                r:  s.r.value,
                gr: s.gr.value,
                gb: s.gb.value,
                b:  s.b.value
            )
            let sigma2 = s.r.sigma * s.r.sigma
                       + s.gr.sigma * s.gr.sigma
                       + s.gb.sigma * s.gb.sigma
                       + s.b.sigma * s.b.sigma
            let w = 1.0 / max(sigmaFloor, sigma2)
            let i = quantizeColor4(value).index
            h[i] += w
        }
        return h
    }

    // MARK: - Ranking helpers

    private static func topK(k: Int, scores: [Double]) -> Palette4Color {
        var indexed: [(i: Int, s: Double)] = []
        indexed.reserveCapacity(scores.count)
        for (i, s) in scores.enumerated() where s > 0 {
            indexed.append((i, s))
        }
        // Sort by descending score; ties broken by ascending index.
        indexed.sort { lhs, rhs in
            if lhs.s != rhs.s { return lhs.s > rhs.s }
            return lhs.i < rhs.i
        }
        let chosen = indexed.prefix(k).map { Cell4Color(index: $0.i) }
        return Palette4Color(cells: Array(chosen))
    }
}

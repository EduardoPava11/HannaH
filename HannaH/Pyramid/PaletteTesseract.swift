import Foundation

/// The 4⁴ = 256-cell tesseract palette. Mirror of
/// `Hannah.PaletteTesseract`.
///
/// Each color (R, G, B, T) quantizes to a single cell of a 4-per-axis
/// lattice over the unit tesseract. `cellIndex` is the canonical 8-bit
/// GIF89a palette address under the `R(2) | G(2) | B(2) | T(2)` bit
/// layout:
///
///     cellIndex = cR + 4·cG + 16·cB + 64·cT,   ∈ [0, 256)
///
/// R is the fastest axis, T the slowest — matching how a Metal kernel
/// would unpack a 1-byte GIF palette address.
struct Tesseract4Cell: Sendable, Hashable, Comparable {
    let cellIndex: Int

    static let bins = 4
    static let cardinality = bins * bins * bins * bins  // 256

    /// Build a cell from per-axis coordinates. Inputs are clamped to
    /// `[0, bins)` so the result always lies in range.
    static func make(_ cR: Int, _ cG: Int, _ cB: Int, _ cT: Int) -> Tesseract4Cell {
        let r = max(0, min(bins - 1, cR))
        let g = max(0, min(bins - 1, cG))
        let b = max(0, min(bins - 1, cB))
        let t = max(0, min(bins - 1, cT))
        let i = r + bins * g + (bins * bins) * b + (bins * bins * bins) * t
        return Tesseract4Cell(cellIndex: i)
    }

    /// Build a cell from a raw index. Clamps to `[0, 256)`.
    static func fromIndex(_ i: Int) -> Tesseract4Cell {
        let j = max(0, min(cardinality - 1, i))
        let cR = j % bins
        let i1 = j / bins
        let cG = i1 % bins
        let i2 = i1 / bins
        let cB = i2 % bins
        let cT = i2 / bins
        return make(cR, cG, cB, cT)
    }

    /// Recover per-axis coordinates.
    var coords: (cR: Int, cG: Int, cB: Int, cT: Int) {
        let cR = cellIndex % Self.bins
        let i1 = cellIndex / Self.bins
        let cG = i1 % Self.bins
        let i2 = i1 / Self.bins
        let cB = i2 % Self.bins
        let cT = i2 / Self.bins
        return (cR, cG, cB, cT)
    }

    static func < (a: Tesseract4Cell, b: Tesseract4Cell) -> Bool {
        a.cellIndex < b.cellIndex
    }
}

// MARK: - quantize / reconstruct

extension Tesseract4Cell {
    /// Floor a T4D point onto the lattice. Values outside `[0, 1]` are
    /// clamped to the outermost bin. Mirror of `Hannah.PaletteTesseract.quantize4`.
    static func quantize(_ p: T4D) -> Tesseract4Cell {
        func bin(_ x: Double) -> Int {
            let xc = max(0, min(1, x))
            let i = Int((xc * Double(bins)).rounded(.down))
            return min(bins - 1, i)
        }
        return make(bin(p.r), bin(p.g), bin(p.b), bin(p.t))
    }

    /// Center of this cell: `(cX + 0.5) / bins` per axis. Mirror of
    /// `Hannah.PaletteTesseract.reconstruct4`.
    ///
    /// Law T1: `quantize(reconstruct(c)) == c`.
    var reconstruct: T4D {
        let (cR, cG, cB, cT) = coords
        let n = Double(Self.bins)
        return T4D(
            r: (Double(cR) + 0.5) / n,
            g: (Double(cG) + 0.5) / n,
            b: (Double(cB) + 0.5) / n,
            t: (Double(cT) + 0.5) / n
        )
    }
}

// MARK: - TesseractPalette

/// An ordered set of occupied lattice cells. Ordering is deterministic
/// (`fit` sorts by descending population, ties broken by ascending
/// `cellIndex`); duplicates are never present.
/// Mirror of `Hannah.PaletteTesseract.TesseractPalette`.
struct TesseractPalette: Sendable, Equatable {
    let cells: [Tesseract4Cell]

    var size: Int { cells.count }

    /// Project each cell to its T4D center.
    var asT4D: [T4D] { cells.map(\.reconstruct) }

    /// Project each cell to Oklab via sRGB-decode. T is dropped (Oklab
    /// has no time).
    var asOklab: [OklabColor] {
        cells.map { c in
            let p = c.reconstruct
            let rl = srgbDecode(p.r)
            let gl = srgbDecode(p.g)
            let bl = srgbDecode(p.b)
            return Palette.linearToOklab(r: rl, g: gl, b: bl)
        }
    }

    private static func srgbDecode(_ c: Double) -> Double {
        c <= 0.04045 ? c / 12.92 : pow((c + 0.055) / 1.055, 2.4)
    }

    private func srgbDecode(_ c: Double) -> Double {
        Self.srgbDecode(c)
    }

    /// Escape hatch: build directly from a cell vector without sort or
    /// dedupe. Laws and fixtures use this; the fitter does the real work.
    static func from(cells: [Tesseract4Cell]) -> TesseractPalette {
        TesseractPalette(cells: cells)
    }

    /// Ordered union: cells from `a` followed by cells from `b` not
    /// already present. Preserves each input's ordering.
    static func union(_ a: TesseractPalette, _ b: TesseractPalette) -> TesseractPalette {
        var seen = CellSet()
        for c in a.cells { seen.insert(c) }
        let extra = b.cells.filter { !seen.contains($0) }
        return TesseractPalette(cells: a.cells + extra)
    }
}

// MARK: - Fitter

enum TesseractFitter {
    /// Top-k occupied cells, by descending population. Ties broken by
    /// ascending `cellIndex`. Mirror of `fitTesseractCells`.
    ///
    /// If fewer than k cells are occupied, the result is smaller than k;
    /// the fitter never pads. Use `dilate` for delta-palette padding.
    static func fit(k: Int, points: [T4D]) -> TesseractPalette {
        guard k > 0 else { return TesseractPalette(cells: []) }
        let histo = buildHistogram(points)
        var indexed: [(cellIndex: Int, count: Int)] = []
        indexed.reserveCapacity(Tesseract4Cell.cardinality)
        for i in 0..<Tesseract4Cell.cardinality where histo[i] > 0 {
            indexed.append((i, histo[i]))
        }
        indexed.sort {
            $0.count != $1.count ? $0.count > $1.count : $0.cellIndex < $1.cellIndex
        }
        let chosen = indexed.prefix(k).map { Tesseract4Cell(cellIndex: $0.cellIndex) }
        return TesseractPalette(cells: Array(chosen))
    }

    /// Bucket points into a 256-long count histogram.
    static func buildHistogram(_ points: [T4D]) -> [Int] {
        var histo = [Int](repeating: 0, count: Tesseract4Cell.cardinality)
        for p in points {
            histo[Tesseract4Cell.quantize(p).cellIndex] += 1
        }
        return histo
    }
}

// MARK: - CellSet (O(1) membership)

/// Dense bit-set over the 256-cell lattice. Mirror of `Hannah.PaletteTesseract.CellSet`.
struct CellSet: Sendable {
    private var bits: [Bool]

    init() {
        self.bits = [Bool](repeating: false, count: Tesseract4Cell.cardinality)
    }

    mutating func insert(_ c: Tesseract4Cell) {
        bits[c.cellIndex] = true
    }

    func contains(_ c: Tesseract4Cell) -> Bool {
        bits[c.cellIndex]
    }

    static func from(palette: TesseractPalette) -> CellSet {
        var s = CellSet()
        for c in palette.cells { s.insert(c) }
        return s
    }
}

// MARK: - Dilation (delta padding)

enum TesseractDilation {
    /// If a palette is under-full, extend it deterministically with
    /// lattice neighbours at ascending L1 hop distance (ascending
    /// `cellIndex` as tiebreak). Never picks cells already in
    /// `reserved` (typically: the spine's cells unioned with the
    /// palette's own cells).
    ///
    /// Returns ONLY the extra cells chosen (caller unions). Mirror of
    /// `Hannah.PaletteTesseract.dilatePalette`.
    static func dilate(
        reserved: CellSet,
        wanted: Int,
        palette: TesseractPalette
    ) -> TesseractPalette {
        guard wanted > 0 else { return TesseractPalette(cells: []) }
        var forbidden = reserved
        for c in palette.cells { forbidden.insert(c) }
        let bfs = bfsExtend(forbidden: forbidden, seeds: palette.cells, wanted: wanted)
        for c in bfs { forbidden.insert(c) }
        let sweep = sweepExtend(forbidden: forbidden, wanted: wanted - bfs.count)
        return TesseractPalette(cells: bfs + sweep)
    }

    /// Deterministic BFS across the 4D lattice, expanding from `seeds`
    /// along unit-hop neighbours. Skips any cell in `forbidden`. Stops
    /// after collecting `wanted` new cells or frontier exhaustion.
    private static func bfsExtend(
        forbidden: CellSet,
        seeds: [Tesseract4Cell],
        wanted: Int
    ) -> [Tesseract4Cell] {
        var forbidden = forbidden
        var frontier = seeds
        var acc: [Tesseract4Cell] = []
        while !frontier.isEmpty && acc.count < wanted {
            var ring: [Tesseract4Cell] = []
            for cell in frontier {
                for n in unitNeighbours(cell) where !forbidden.contains(n) {
                    if !ring.contains(n) { ring.append(n) }
                }
            }
            if ring.isEmpty { break }
            let need = wanted - acc.count
            let picked = Array(ring.prefix(need))
            for c in picked { forbidden.insert(c) }
            acc.append(contentsOf: picked)
            frontier = ring
        }
        return acc
    }

    /// Linear sweep: pick cells by ascending `cellIndex`, skipping
    /// `forbidden`. Used when BFS frontier exhausts (e.g. empty seeds).
    private static func sweepExtend(
        forbidden: CellSet,
        wanted: Int
    ) -> [Tesseract4Cell] {
        guard wanted > 0 else { return [] }
        var forbidden = forbidden
        var acc: [Tesseract4Cell] = []
        var i = 0
        while i < Tesseract4Cell.cardinality && acc.count < wanted {
            let c = Tesseract4Cell.fromIndex(i)
            if !forbidden.contains(c) {
                acc.append(c)
                forbidden.insert(c)
            }
            i += 1
        }
        return acc
    }

    /// Unit-hop neighbours in deterministic order: axes R, G, B, T;
    /// direction -1 before +1; out-of-lattice skipped.
    private static func unitNeighbours(_ c: Tesseract4Cell) -> [Tesseract4Cell] {
        let (cR, cG, cB, cT) = c.coords
        var result: [Tesseract4Cell] = []
        result.reserveCapacity(8)
        for axis in 0..<4 {
            for delta in [-1, 1] {
                let r = axis == 0 ? cR + delta : cR
                let g = axis == 1 ? cG + delta : cG
                let b = axis == 2 ? cB + delta : cB
                let t = axis == 3 ? cT + delta : cT
                let bins = Tesseract4Cell.bins
                if r >= 0 && r < bins && g >= 0 && g < bins
                    && b >= 0 && b < bins && t >= 0 && t < bins {
                    result.append(Tesseract4Cell.make(r, g, b, t))
                }
            }
        }
        return result
    }
}

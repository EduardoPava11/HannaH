import Foundation

/// Bridge from `SchemePalette` + per-frame T4D samples to the shape
/// `GIFEncoder` wants: one global palette (256 colors as `Palette`)
/// and per-frame `[UInt8]` index vectors. Mirror of
/// `Hannah.PaletteScheme.Bridge`.
enum SchemeBridge {
    /// Build the global `Palette` the GIF encoder consumes.
    /// Under `.globalOnly`: union of spine ++ group-deltas ++
    /// deviations, truncated to 256 cells in that order.
    /// Returns the palette plus the ordered vector of cell indices.
    /// Mirror of `schemeToPalette`.
    static func schemeToPalette(_ sp: SchemePalette) -> (Palette, [Int]) {
        let ordered: [Int]
        switch sp.scheme.emission {
        case .globalOnly:
            ordered = globalUnion(sp)
        case .spineGlobalDeltasLocal, .allLocal:
            ordered = sp.globalCells
        }
        let truncated = Array(ordered.prefix(256))
        let t4dPoints = truncated.map { sp.quantizer.reconstruct($0) }
        return (Palette.make(t4dPoints), truncated)
    }

    /// Union of spine ++ each group delta ++ each frame deviation, in
    /// insertion order, duplicates dropped. Length may exceed 256.
    private static func globalUnion(_ sp: SchemePalette) -> [Int] {
        var seen = Set<Int>()
        var result: [Int] = []
        func add(_ cells: [Int]) {
            for c in cells where !seen.contains(c) {
                seen.insert(c)
                result.append(c)
            }
        }
        add(sp.globalCells)
        for g in sp.groupCells { add(g) }
        for d in sp.frameDeviation { add(d) }
        return result
    }

    /// Snap every sample of every frame to the global palette and
    /// return one `[UInt8]` of palette indices per frame. Length per
    /// frame == samples per frame (S*S). Mirror of
    /// `schemeFramesToIndices`.
    static func schemeFramesToIndices(
        sp: SchemePalette, globalCells: [Int], perFrame: [[T4D]]
    ) -> [[UInt8]] {
        let cellToGlobal = buildCellToGlobal(globalCells, cardinality: sp.quantizer.cardinality)
        var result: [[UInt8]] = []
        result.reserveCapacity(perFrame.count)
        for (i, frame) in perFrame.enumerated() {
            let snapIdx = SnapInterpreter.run(sp: sp, frameIdx: i, samples: frame)
            let effCells = SnapInterpreter.effectivePaletteCells(sp, frameIdx: i)
            var indices = [UInt8](repeating: 0, count: snapIdx.count)
            for (k, effI) in snapIdx.enumerated() {
                let cell = (effI >= 0 && effI < effCells.count) ? effCells[effI] : 0
                let global = (cell >= 0 && cell < cellToGlobal.count) ? cellToGlobal[cell] : -1
                indices[k] = UInt8(max(0, global))
            }
            result.append(indices)
        }
        return result
    }

    /// Cell-index → global-palette-index table. `-1` for cells not in
    /// the global palette (shouldn't happen under `.globalOnly`).
    private static func buildCellToGlobal(_ globalCells: [Int], cardinality: Int) -> [Int] {
        var tbl = [Int](repeating: -1, count: cardinality)
        for (i, c) in globalCells.enumerated() where c >= 0 && c < cardinality {
            tbl[c] = i
        }
        return tbl
    }
}

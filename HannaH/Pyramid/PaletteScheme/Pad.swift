import Foundation

/// Layer 5: what to do when the selected cell set is smaller than the
/// slot's target. Mirror of `Hannah.PaletteScheme.Padding`.
///
/// * `.none`             — accept the short palette. Honest, preserves
///   4D-purity absolutely.
/// * `.fromOtherFrames`  — borrow cells that exist in other frames'
///   histograms but were not picked. Still real data; preserves 4D.
/// * `.latticeBFS`       — synthetic lattice neighbours (BFS by L1 hop,
///   linear sweep fallback). Fills the palette but introduces cells no
///   pixel quantizes to. Escape hatch, never default.
/// * `.oklabNeighbors`   — synthetic perceptually-close cells in Oklab.
///   Breaks axis-alignment; escape hatch.
enum Padding: Int, Sendable, CaseIterable, Equatable, Codable {
    case none
    case fromOtherFrames
    case latticeBFS
    case oklabNeighbors
}

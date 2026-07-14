import Foundation

/// The 7-layer PaletteScheme DSL. Mirror of `Hannah.PaletteScheme.PaletteScheme`.
///
/// A `PaletteScheme` is a declarative configuration describing HOW to
/// build a global palette from per-frame (R, G, B, T) samples. The
/// layers are independently swappable; each is law-checked on the
/// Haskell side.
///
/// Dataflow:
///   1. Quantizer   : (R, G, B, T)  → discrete cell address
///   2. Selector    : histogram     → bounded cell set   (spine + delta)
///   3. Composition : how spine / delta / deviation nest
///   4. Deviation   : when a single frame pulls extra cells
///   5. Padding     : how to fill a palette that came up short
///   6. Emission    : GIF89a global vs per-frame local color tables
///   7. SnapRule    : continuous pixel → palette-index assignment
struct PaletteScheme: Sendable, Equatable, Codable {
    var quantizer: Quantizer
    var spineSelector: Selector
    var deltaSelector: Selector
    var composition: Composition
    var deviation: DeviationRule
    var padding: Padding
    var emission: Emission
    var snap: SnapRule

    /// Spec's `defaultScheme` — the baseline every layer pinned 2026-04-21.
    static let `default` = PaletteScheme(
        quantizer:     .tesseract(n: 4),
        spineSelector: .presence,
        deltaSelector: .population,
        composition:   .spineDelta(spine: 192, delta: 64),
        deviation:     .never,
        padding:       .fromOtherFrames,
        emission:      .globalOnly,
        snap:          .oklabNearest
    )
}

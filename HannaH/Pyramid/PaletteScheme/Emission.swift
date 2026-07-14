import Foundation

/// Layer 6: GIF89a global vs local color-table emission.
/// Mirror of `Hannah.PaletteScheme.Emission`.
///
/// * `.globalOnly`             — single global color table. Fits
///   `.flatGlobal` exactly; under `.spineDelta` / `.spineDeltaDeviation`
///   the encoder flattens to one palette. This is what the current
///   `GIFEncoder` supports. **MVP-only emission.**
/// * `.spineGlobalDeltasLocal` — spine as global; each frame carries a
///   local color table for its delta/deviation cells. Requires encoder
///   extension.
/// * `.allLocal`               — no global table; every frame carries
///   its own. Maximum per-frame freedom, worst compression.
enum Emission: Int, Sendable, CaseIterable, Equatable, Codable {
    case globalOnly
    case spineGlobalDeltasLocal
    case allLocal
}

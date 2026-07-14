import Foundation

/// Layer 3: how spine / per-group-delta / per-frame deviation nest.
/// Mirror of `Hannah.PaletteScheme.Composition`.
///
/// * `.flatGlobal(k)`          — a single flat palette of size k.
/// * `.spineDelta(s, d)`       — global spine of size s + one per-group
///   delta of size d. Per-frame palette is s + d.
/// * `.spineDeltaDeviation(s, d, b)` — like `.spineDelta` plus a
///   per-frame deviation budget b; a frame that trips the
///   `DeviationRule` gets up to b additional cells on its own.
///   Constraint: s + d + b ≤ 256.
enum Composition: Sendable, Equatable {
    case flatGlobal(k: Int)
    case spineDelta(spine: Int, delta: Int)
    case spineDeltaDeviation(spine: Int, delta: Int, budget: Int)
}

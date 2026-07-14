import Foundation

/// Layer 4: when, if ever, a single frame pulls its own extra cells.
/// Only meaningful under `Composition.spineDeltaDeviation`.
/// Mirror of `Hannah.PaletteScheme.DeviationRule`.
///
/// * `.never`                — no frame deviates. Equivalent to
///   `.spineDelta` under composition.
/// * `.coverageBelow(θ)`     — deviate when the fraction of the frame's
///   pixels whose Oklab nearest-cell distance exceeds threshold θ is
///   large enough. *"Too many pixels can't be drawn faithfully."*
/// * `.birkhoffBelow(θ)`     — deviate when the frame's Birkhoff M
///   against the target PMF drops below θ. *"This frame breaks the
///   beauty curve."*
/// * `.always`               — every frame gets its deviation slot.
enum DeviationRule: Sendable, Equatable {
    case never
    case coverageBelow(threshold: Double)
    case birkhoffBelow(threshold: Double)
    case always
}

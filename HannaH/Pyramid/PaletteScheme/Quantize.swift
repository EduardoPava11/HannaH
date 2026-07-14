import Foundation

/// Layer 1: how R, G, B, T map to a discrete cell address.
/// Mirror of `Hannah.PaletteScheme.Quantizer`.
///
/// * `.tesseract(n)`    — uniform n⁴ lattice (n=4 → 256 cells). 4D-clean.
/// * `.axisSplit(rule:depth:)` — adaptive recursive median cuts on one
///   axis per split, driven by an `AxisRule`. 4D-clean, content-aware.
/// * `.walsh(layout)`   — bit-slice projection via a bit layout. 4D only
///   when the layout reserves frame bits.
/// * `.oklabCubic(n)`   — uniform n³ lattice in Oklab-3D. NOT 4D-clean
///   (drops T by design); escape hatch, never default.
enum Quantizer: Sendable, Equatable {
    case tesseract(n: Int)
    case axisSplit(rule: AxisRule, depth: Int)
    case walsh(layout: BitLayout)
    case oklabCubic(n: Int)
}

/// Walsh-Hadamard bit layout.
/// Mirror of the simple subset of `Hannah.Harmonic.BitLayout` we need.
/// `origin` bits + `split` bits + `frame` bits, totaling 8 for a GIF-legal
/// palette address.
struct BitLayout: Sendable, Equatable, Codable {
    var originBits: Int
    var splitBits: Int
    var frameBits: Int

    /// Spec's `defaultLayout`.
    static let `default` = BitLayout(originBits: 2, splitBits: 4, frameBits: 2)

    var totalBits: Int { originBits + splitBits + frameBits }
}

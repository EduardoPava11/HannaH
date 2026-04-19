import Foundation

/// Phase-2 stub mirroring the Haskell `Hannah.Fingerprint.Fingerprint`.
/// Phase-3 wires this up with the real pyramid output.
struct Fingerprint: Sendable, Hashable {
    var indices: [UInt8]  // 16 * 16 = 256 cells, values in 0..<64
    var palette: OklabPalette

    static let cellCount = 256
    static let side = 16
    static let paletteSize = 64

    static let empty = Fingerprint(
        indices: Array(repeating: 0, count: cellCount),
        palette: OklabPalette(colors: Array(repeating: .zero, count: paletteSize))
    )
}

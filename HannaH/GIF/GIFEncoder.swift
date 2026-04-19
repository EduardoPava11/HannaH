import Foundation

/// Phase-5 scaffold. Parity target: `Hannah.GIF.encodeAnimatedGif`.
/// For now this is a placeholder so other modules can reference it.
enum GIFEncoder {
    enum Error: Swift.Error {
        case notImplemented
    }

    /// Encode a 64×64×64 palette-indexed animation into a .gif data blob.
    /// Each frame: 64*64 palette indices. Global palette: 256 sRGB triples.
    /// Per-frame local palette overrides allowed (spine+delta[g]).
    static func encode(
        frames: [[UInt8]],
        globalPalette: [UInt8],   // 256 * 3 = 768 bytes
        localPalettes: [[UInt8]?],  // length 64, nil = use global
        frameDelay5CS: Int = 5    // 50 ms per frame -> 20 fps playback
    ) throws -> Data {
        throw Error.notImplemented
    }
}

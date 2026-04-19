import Foundation
import Testing
@testable import HannaH

@Suite("GIFEncoder")
struct GIFEncoderTests {
    /// Round-trip validation: encode a tiny 2-frame GIF with a known
    /// palette and check the magic bytes and global table size.
    @Test func emitsValidGIF89aHeader() throws {
        let side = 8
        let pixelCount = side * side
        let palette = [UInt8](repeating: 0, count: 256 * 3)
        let frameA = [UInt8](repeating: 0, count: pixelCount)
        let frameB = [UInt8](repeating: 255, count: pixelCount)
        let data = try GIFEncoder.encode(
            width: side, height: side,
            paletteRGB: palette,
            frames: [frameA, frameB]
        )
        // Magic
        let header = String(data: data.prefix(6), encoding: .ascii)
        #expect(header == "GIF89a")
        // Trailer
        #expect(data.last == 0x3B)
        // Global color table = 768 bytes after 13-byte lead-in
        #expect(data.count > 13 + 256 * 3)
    }

    @Test func oklabPaletteRoundTripsToRGB() {
        let pal = OklabPalette(colors: [
            OklabColor(L: 0,   a: 0, b: 0),
            OklabColor(L: 1.0, a: 0, b: 0),
            OklabColor(L: 0.5, a: 0, b: 0),
        ])
        let tbl = pal.gifGlobalColorTable()
        #expect(tbl.count == 256 * 3)
        // First entry: black
        #expect(tbl[0] == 0 && tbl[1] == 0 && tbl[2] == 0)
        // Second entry: near-white (sRGB 255)
        #expect(tbl[3] >= 250 && tbl[4] >= 250 && tbl[5] >= 250)
    }

    @Test func rejectsBadPaletteSize() {
        let side = 4
        let bad = [UInt8](repeating: 0, count: 100)
        let frame = [UInt8](repeating: 0, count: side * side)
        #expect(throws: GIFEncoder.Error.self) {
            try GIFEncoder.encode(
                width: side, height: side,
                paletteRGB: bad,
                frames: [frame]
            )
        }
    }
}

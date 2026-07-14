import Foundation
import Testing
@testable import HannaH

/// Parity tests for `SwiftDNG.parse` vs `Hannah.DNG.readDNG`.
/// Uses the fixture DNGs shipped in `hannah-spec/fixtures/dng/`.
@Suite("SwiftDNG parser parity")
struct DNGParserTests {

    /// Path to the Haskell-side fixture DNGs. We read them directly
    /// from disk — they're committed alongside the spec.
    static func fixtureURL(_ name: String) -> URL {
        URL(fileURLWithPath: "/Users/danielmosquera/HannaH/hannah-spec/fixtures/dng")
            .appendingPathComponent(name)
    }

    @Test("Parse fixture a.dng without error")
    func parseFixtureA() throws {
        let url = Self.fixtureURL("a.dng")
        let frame = try SwiftDNG.read(contentsOf: url)
        #expect(frame.width > 0)
        #expect(frame.height > 0)
        #expect(frame.cfaPattern == .rggb)
        #expect(frame.bitsPerSample == 16)
        #expect(frame.pixels.count == frame.width * frame.height)
    }

    @Test("Parse fixture b.dng without error")
    func parseFixtureB() throws {
        let url = Self.fixtureURL("b.dng")
        let frame = try SwiftDNG.read(contentsOf: url)
        #expect(frame.width > 0)
        #expect(frame.height > 0)
        #expect(frame.pixels.count == frame.width * frame.height)
    }

    @Test("a.dng and b.dng have matching dimensions")
    func fixturesSameShape() throws {
        let a = try SwiftDNG.read(contentsOf: Self.fixtureURL("a.dng"))
        let b = try SwiftDNG.read(contentsOf: Self.fixtureURL("b.dng"))
        #expect(a.width == b.width)
        #expect(a.height == b.height)
        #expect(a.cfaPattern == b.cfaPattern)
        #expect(a.bitsPerSample == b.bitsPerSample)
    }

    @Test("Reject non-little-endian TIFF")
    func rejectBigEndian() {
        var data = Data([0x4D, 0x4D, 0x00, 0x2A])  // "MM" + magic 42 big-endian
        data.append(contentsOf: [UInt8](repeating: 0, count: 4))
        #expect(throws: SwiftDNG.Error.notLittleEndian) {
            try SwiftDNG.parse(data)
        }
    }

    @Test("Reject truncated data")
    func rejectTruncated() {
        let data = Data([0x49, 0x49])  // "II" but no magic or offset
        #expect(throws: SwiftDNG.Error.truncated) {
            try SwiftDNG.parse(data)
        }
    }

    @Test("a.dng parses to exactly the Haskell ground-truth values")
    func fixtureAGroundTruthParity() throws {
        // Ground truth dumped from `readDNG` in hannah-spec (2026-04-21):
        //   width=256, height=256, black=0, white=65535, bits=16
        //   pixels[0..7] = [0, 77, 463, 231, 925, 386, 1388, 540]
        //   total pixels = 65536
        let frame = try SwiftDNG.read(contentsOf: Self.fixtureURL("a.dng"))
        #expect(frame.width == 256)
        #expect(frame.height == 256)
        #expect(frame.blackLevel == 0)
        #expect(frame.whiteLevel == 65535)
        #expect(frame.bitsPerSample == 16)
        #expect(frame.pixels.count == 65536)
        let expected: [UInt16] = [0, 77, 463, 231, 925, 386, 1388, 540]
        #expect(Array(frame.pixels.prefix(8)) == expected)
    }
}

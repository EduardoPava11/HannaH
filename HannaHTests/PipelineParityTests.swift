import Foundation
import Testing
@testable import HannaH

/// Phase 9 parity tests. Compare the Swift `Pipeline.run` output
/// against values dumped from the Haskell spec's `runPipeline`.
///
/// Ground truth extracted 2026-04-21 from `/tmp/parityDump.hs` on
/// `fixtures/dng/{a,b}.dng` at deltaT=0.10, L6, PoissonInterarrival,
/// defaultScheme.
///
/// Byte-identity of the final GIF is NOT expected (Swift LZW encoder
/// ≠ Haskell JuicyPixels). But the palette, global-cell indices, and
/// per-frame snapped indices must match bit-for-bit.
@Suite("Pipeline parity vs Haskell runPipeline")
struct PipelineParityTests {

    static func fixtureURL(_ name: String) -> URL {
        URL(fileURLWithPath: "/Users/danielmosquera/HannaH/hannah-spec/fixtures/dng")
            .appendingPathComponent(name)
    }

    /// Helper: load fixture DNGs + run default-scheme pipeline at L6.
    static func runDefault() throws -> Pipeline.Result {
        let a = try SwiftDNG.read(contentsOf: fixtureURL("a.dng"))
        let b = try SwiftDNG.read(contentsOf: fixtureURL("b.dng"))
        return try Pipeline.run(config: .default, dngA: a, dngB: b, deltaT: 0.10)
    }

    @Test("Palette size matches Haskell: 25 cells on fixture")
    func paletteSizeParity() throws {
        let result = try Self.runDefault()
        // Haskell: palSize=25 on this fixture. Only 25 cells of the
        // 256-cell tesseract are populated.
        #expect(result.palette.count == 25,
                "Got \(result.palette.count), expected 25 (Haskell ground truth)")
    }

    @Test("Palette[0] T4D center matches Haskell: (0.125, 0.125, 0.125, 0.125)")
    func paletteEntryZeroParity() throws {
        let result = try Self.runDefault()
        let p = result.palette.t4d[0]
        // Haskell: pal[0] = (0.125, 0.125, 0.125, 0.125). This is the
        // center of tesseract cell 0, i.e. (0.5/4) on every axis.
        #expect(p.r == 0.125)
        #expect(p.g == 0.125)
        #expect(p.b == 0.125)
        #expect(p.t == 0.125)
    }

    @Test("First 8 global-cell indices match Haskell")
    func globalCellsParity() throws {
        // Reach into the scheme to inspect global cells directly.
        let a = try SwiftDNG.read(contentsOf: Self.fixtureURL("a.dng"))
        let b = try SwiftDNG.read(contentsOf: Self.fixtureURL("b.dng"))
        let cfg = HannahConfig.default
        let ptsA = SampleDNG.sample(config: cfg, dng: a, tCapture: 0)
        let ptsB = SampleDNG.sample(config: cfg, dng: b, tCapture: 0.10)
        let perFrame = InterpolateFrames.interpolate(k: cfg.level.k, ptsA: ptsA, ptsB: ptsB)
        let sp = Compose.build(scheme: cfg.scheme, targetPMF: nil, perFrame: perFrame)
        let (_, cells) = SchemeBridge.schemeToPalette(sp)
        // Haskell: globalCells[0..7] = [0, 1, 2, 6, 7, 16, 17, 21]
        let expected = [0, 1, 2, 6, 7, 16, 17, 21]
        #expect(Array(cells.prefix(8)) == expected,
                "Got \(Array(cells.prefix(8))), expected \(expected)")
    }

    @Test("First frame's first 8 pixel indices all 0 (matches Haskell)")
    func frame0FirstPixelsParity() throws {
        let result = try Self.runDefault()
        // Haskell: frame0[0..7] = [0, 0, 0, 0, 0, 0, 0, 0]
        let frame0 = result.indices[0]
        let head = Array(frame0.prefix(8))
        #expect(head == [0, 0, 0, 0, 0, 0, 0, 0])
    }

    @Test("Last frame's first 8 pixel indices all 0 (matches Haskell)")
    func frame63FirstPixelsParity() throws {
        let result = try Self.runDefault()
        // Haskell: frame63[0..7] = [0, 0, 0, 0, 0, 0, 0, 0]
        let frame63 = result.indices[63]
        let head = Array(frame63.prefix(8))
        #expect(head == [0, 0, 0, 0, 0, 0, 0, 0])
    }

    @Test("sampleDNG first pixel T4D matches Haskell within floating tolerance")
    func sampleDNGFirstPixelParity() throws {
        let a = try SwiftDNG.read(contentsOf: Self.fixtureURL("a.dng"))
        let ptsA = SampleDNG.sample(
            config: .default, dng: a, tCapture: 0
        )
        let p = ptsA[0]
        // Haskell: ptsA[0] = (0.0, 1.17494e-3, 3.52483e-3, 4.105e-5)
        //
        // R from the first Bayer quad's R photosite (value 0 in fixture
        // a.dng → normalized to 0).
        // G is mean of Gr, Gb after normalization.
        // T is the weighted-mean Poisson-MLE time estimate.
        #expect(abs(p.r - 0.0) < 1e-10)
        #expect(abs(p.g - 0.00117494) < 1e-5)
        #expect(abs(p.b - 0.00352483) < 1e-5)
        #expect(abs(p.t - 4.105e-5) < 1e-7)
    }
}

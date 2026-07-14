import Testing
@testable import HannaH

/// Parity tests for `Hannah.PaletteTesseract` ports. Mirrors laws T1–T9
/// in `hannah-spec/src/Hannah/Laws/PaletteTesseract.hs`.
@Suite("Tesseract4Cell quantizer")
struct TesseractQuantizerTests {

    @Test("T1: quantize(reconstruct(c)) == c for all 256 cells")
    func quantizeReconstructIdentity() {
        for i in 0..<Tesseract4Cell.cardinality {
            let c = Tesseract4Cell.fromIndex(i)
            let p = c.reconstruct
            let c2 = Tesseract4Cell.quantize(p)
            #expect(c == c2, "cell \(i) round-trip produced \(c2.cellIndex)")
        }
    }

    @Test("T2: cellCoords . make round-trips on [0, 4)⁴")
    func coordsRoundTrip() {
        for cR in 0..<4 {
            for cG in 0..<4 {
                for cB in 0..<4 {
                    for cT in 0..<4 {
                        let coords = Tesseract4Cell.make(cR, cG, cB, cT).coords
                        #expect(coords.cR == cR)
                        #expect(coords.cG == cG)
                        #expect(coords.cB == cB)
                        #expect(coords.cT == cT)
                    }
                }
            }
        }
    }

    @Test("T3: cellIndex always in [0, 256)")
    func cellIndexInRange() {
        for _ in 0..<200 {
            let p = T4D(
                r: Double.random(in: -0.2...1.2),
                g: Double.random(in: -0.2...1.2),
                b: Double.random(in: -0.2...1.2),
                t: Double.random(in: -0.2...1.2)
            )
            let c = Tesseract4Cell.quantize(p)
            #expect(c.cellIndex >= 0)
            #expect(c.cellIndex < Tesseract4Cell.cardinality)
        }
    }

    @Test("T4: 4D-no-collapse — every axis participates in some cellIndex change")
    func everyAxisMovesTheCell() {
        // Moving along R must change cellIndex; same for G, B, T.
        let origin = Tesseract4Cell.make(0, 0, 0, 0)
        #expect(origin.cellIndex != Tesseract4Cell.make(1, 0, 0, 0).cellIndex)
        #expect(origin.cellIndex != Tesseract4Cell.make(0, 1, 0, 0).cellIndex)
        #expect(origin.cellIndex != Tesseract4Cell.make(0, 0, 1, 0).cellIndex)
        #expect(origin.cellIndex != Tesseract4Cell.make(0, 0, 0, 1).cellIndex)
    }

    @Test("T5: fitTesseractCells size <= k")
    func fitterBoundedByK() {
        let points = (0..<1000).map { _ in
            T4D(
                r: Double.random(in: 0...1),
                g: Double.random(in: 0...1),
                b: Double.random(in: 0...1),
                t: Double.random(in: 0...1)
            )
        }
        for k in [0, 1, 10, 100, 256, 1000] {
            let pal = TesseractFitter.fit(k: k, points: points)
            #expect(pal.size <= k || k <= 0)
            #expect(pal.size <= Tesseract4Cell.cardinality)
        }
    }

    @Test("T7: fitter result has unique cells")
    func fitterProducesUniqueCells() {
        let points = (0..<500).map { _ in
            T4D(
                r: Double.random(in: 0...1),
                g: Double.random(in: 0...1),
                b: Double.random(in: 0...1),
                t: Double.random(in: 0...1)
            )
        }
        let pal = TesseractFitter.fit(k: 256, points: points)
        let ids = pal.cells.map(\.cellIndex)
        #expect(Set(ids).count == ids.count)
    }

    @Test("Canonical cell-index layout: cR + 4·cG + 16·cB + 64·cT")
    func canonicalLayout() {
        #expect(Tesseract4Cell.make(0, 0, 0, 0).cellIndex == 0)
        #expect(Tesseract4Cell.make(1, 0, 0, 0).cellIndex == 1)
        #expect(Tesseract4Cell.make(0, 1, 0, 0).cellIndex == 4)
        #expect(Tesseract4Cell.make(0, 0, 1, 0).cellIndex == 16)
        #expect(Tesseract4Cell.make(0, 0, 0, 1).cellIndex == 64)
        #expect(Tesseract4Cell.make(3, 3, 3, 3).cellIndex == 255)
        #expect(Tesseract4Cell.make(2, 1, 3, 0).cellIndex == 2 + 4 + 48)
    }

    @Test("Default scheme matches spec")
    func defaultSchemeMatchesSpec() {
        let d = PaletteScheme.default
        if case .tesseract(let n) = d.quantizer { #expect(n == 4) } else { Issue.record("quantizer") }
        #expect(d.spineSelector == .presence)
        #expect(d.deltaSelector == .population)
        if case .spineDelta(let s, let delta) = d.composition {
            #expect(s == 192)
            #expect(delta == 64)
        } else { Issue.record("composition") }
        #expect(d.deviation == .never)
        #expect(d.padding == .fromOtherFrames)
        #expect(d.emission == .globalOnly)
        #expect(d.snap == .oklabNearest)
    }

    @Test("PyramidLevel S · K = 4096 at every level")
    func pyramidConservation() {
        for level in PyramidLevel.allCases {
            #expect(level.s * level.k == PyramidLevel.conservedProduct, "level \(level.label)")
        }
    }

    @Test("NoiseProfile variance formula matches spec")
    func noiseProfileVariance() {
        let np = NoiseProfile(alpha: 1.0, beta: 16.0)
        #expect(np.variance(at: 0) == 16.0)
        #expect(np.variance(at: 100) == 116.0)
        #expect(np.variance(at: -5) == 16.0)  // clamped
    }
}

import Testing
import Foundation
@testable import HannaH

/// Exercises `CalibrationEstimator.finalize()` against synthetic frames
/// with a known variance law. No device required — frames are built
/// in memory with Gaussian noise shaped to `Var = α·(μ - black) + β`,
/// and the fitted estimates are required to land within reasonable
/// tolerances (wide for β because a single-exposure stack gives poor
/// intercept leverage).
@Suite("CalibrationEstimator PTC regression")
struct CalibrationEstimatorTests {

    /// The regression must recover `α` (PTC slope) to within ~15%
    /// given a realistic 32-frame dark + 3-cell flat stack.
    @Test func recoversAlphaWithin15Percent() throws {
        let trueAlpha = 1.50
        let trueBeta  = 20.0
        let black     = 512.0

        let (darks, flats) = syntheticFrames(
            alpha: trueAlpha, beta: trueBeta, black: black,
            framesPerCell: 32, w: 32, h: 32
        )

        let estimator = CalibrationEstimator()
        estimator.ingestDark(frames: darks, iso: 100)
        for (exposure, cellFrames) in flats {
            estimator.ingestFlat(frames: cellFrames, iso: 100, exposureSec: exposure)
        }
        let bundle = try estimator.finalize()

        guard let iso100 = bundle.perIso[100], let rParams = iso100.noise[.r] else {
            Issue.record("expected iso100 + R channel entry")
            return
        }
        let fittedAlpha = (rParams.ci95Alpha.low + rParams.ci95Alpha.high) / 2
        let relErr = abs(fittedAlpha - trueAlpha) / trueAlpha
        #expect(relErr < 0.15,
                "fittedAlpha=\(fittedAlpha) trueAlpha=\(trueAlpha) relErr=\(relErr)")
    }

    /// β (read-noise intercept) is noisier because one dark + three
    /// flat anchors leave the intercept weakly constrained. 50% is
    /// fine as a sanity check; the Phase-8 wizard's longer ISO sweep
    /// will tighten it in practice.
    @Test func recoversBetaWithin50Percent() throws {
        let trueAlpha = 1.50
        let trueBeta  = 20.0
        let black     = 512.0

        let (darks, flats) = syntheticFrames(
            alpha: trueAlpha, beta: trueBeta, black: black,
            framesPerCell: 64, w: 32, h: 32
        )

        let estimator = CalibrationEstimator()
        estimator.ingestDark(frames: darks, iso: 100)
        for (exposure, cellFrames) in flats {
            estimator.ingestFlat(frames: cellFrames, iso: 100, exposureSec: exposure)
        }
        let bundle = try estimator.finalize()

        guard let iso100 = bundle.perIso[100], let rParams = iso100.noise[.r] else {
            Issue.record("expected iso100 + R channel entry")
            return
        }
        let fittedBeta = (rParams.ci95Beta.low + rParams.ci95Beta.high) / 2
        let relErr = abs(fittedBeta - trueBeta) / trueBeta
        #expect(relErr < 0.50,
                "fittedBeta=\(fittedBeta) trueBeta=\(trueBeta) relErr=\(relErr)")
    }

    /// Empty ingest must not crash and must produce a schema-v1
    /// bundle downstream consumers can detect.
    @Test func emptyInputYieldsEmptyBundle() throws {
        let bundle = try CalibrationEstimator().finalize()
        #expect(bundle.schemaVersion == CalibrationBundle.currentSchemaVersion)
        #expect(bundle.perIso.isEmpty)
    }

    /// The saved bundle roundtrips back to an equal bundle via the
    /// Codable path the wizard writes to `Documents/`.
    @Test func finalizedBundleRoundtripsThroughJSON() throws {
        let (darks, flats) = syntheticFrames(
            alpha: 1.2, beta: 18, black: 512,
            framesPerCell: 16, w: 8, h: 8
        )
        let estimator = CalibrationEstimator()
        estimator.ingestDark(frames: darks, iso: 100)
        for (exposure, cellFrames) in flats {
            estimator.ingestFlat(frames: cellFrames, iso: 100, exposureSec: exposure)
        }
        let bundle = try estimator.finalize()
        let data = try JSONEncoder().encode(bundle)
        let decoded = try JSONDecoder().decode(CalibrationBundle.self, from: data)
        #expect(decoded == bundle)
    }

    // MARK: - Synthetic frame builder

    /// Build a dark stack and three flat stacks at DN means
    /// `[1000, 3000, 8000]` above the black level. Per-pixel noise is
    /// Gaussian with σ² = α·μ + β, matching the PTC law.
    private func syntheticFrames(
        alpha: Double, beta: Double, black: Double,
        framesPerCell: Int, w: Int, h: Int
    ) -> ([DNGFrame], [Double: [DNGFrame]]) {
        var rng = SeededRNG(seed: 0xD007D007)
        func draw(mean: Double, variance: Double) -> Double {
            let stddev = max(0, variance).squareRoot()
            return mean + stddev * rng.gaussian()
        }

        func frame(targetSignal: Double) -> DNGFrame {
            var pixels = [UInt16](repeating: 0, count: w * h)
            let targetMean = black + targetSignal
            let variance = alpha * max(0, targetSignal) + beta
            for i in 0..<(w * h) {
                let v = draw(mean: targetMean, variance: variance)
                pixels[i] = UInt16(clamping: Int(v.rounded()))
            }
            return DNGFrame(
                width: w, height: h, cfaPattern: .rggb, bitsPerSample: 16,
                blackLevel: black, whiteLevel: 65535,
                exposureSec: 1.0 / 120.0, iso: 100,
                noiseR: NoiseProfile(alpha: 1, beta: 16),
                noiseGr: NoiseProfile(alpha: 1, beta: 16),
                noiseGb: NoiseProfile(alpha: 1, beta: 16),
                noiseB: NoiseProfile(alpha: 1, beta: 16),
                baselineExposureEv: 0,
                analogGain: 1.0,
                pixels: pixels
            )
        }

        let darks = (0..<framesPerCell).map { _ in frame(targetSignal: 0) }
        var flats: [Double: [DNGFrame]] = [:]
        for dn in [1000.0, 3000.0, 8000.0] {
            flats[dn / 1000.0] = (0..<framesPerCell).map { _ in frame(targetSignal: dn) }
        }
        return (darks, flats)
    }
}

/// Tiny deterministic PRNG for test reproducibility. xorshift64; good
/// enough for Box-Muller Gaussian draws in a unit test.
private struct SeededRNG {
    var state: UInt64

    init(seed: UInt64) { self.state = seed == 0 ? 0xD00DFEED : seed }

    mutating func next() -> UInt64 {
        state ^= state << 13
        state ^= state >> 7
        state ^= state << 17
        return state
    }

    mutating func uniform() -> Double {
        // Keep the result in (0, 1) so log() is finite.
        let x = next() >> 11  // 53-bit mantissa
        let u = Double(x) / Double(1 << 53)
        return max(1e-12, min(1 - 1e-12, u))
    }

    mutating func gaussian() -> Double {
        // Box-Muller.
        let u1 = uniform()
        let u2 = uniform()
        return (-2 * log(u1)).squareRoot() * cos(2 * .pi * u2)
    }
}

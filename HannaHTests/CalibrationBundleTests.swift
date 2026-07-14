import Testing
import Foundation
@testable import HannaH

/// Swift mirror of `Hannah.Laws.Calibration`. Covers:
/// - JSON round-trip for empty + populated bundles.
/// - Nearest-ISO lookup semantics.
/// - Default fallback when bundle is empty.
struct CalibrationBundleTests {

    // MARK: - Round-trip

    @Test func emptyBundleRoundTripsThroughCodable() throws {
        let empty = CalibrationBundle.empty
        let data = try JSONEncoder().encode(empty)
        let decoded = try JSONDecoder().decode(CalibrationBundle.self, from: data)
        #expect(decoded == empty)
    }

    @Test func populatedBundleRoundTripsThroughCodable() throws {
        let bundle = Self.exampleBundle
        let data = try JSONEncoder().encode(bundle)
        let decoded = try JSONDecoder().decode(CalibrationBundle.self, from: data)
        #expect(decoded == bundle)
    }

    // MARK: - Lookups

    @Test func nearestIsoPicksClosestKey() {
        let bundle = Self.exampleBundle
        // exampleBundle has 100 and 800. 400 is closer to 100.
        let pick = bundle.perIso(nearestTo: 400)
        #expect(pick?.flatFrames == 32)
    }

    @Test func defaultLookupsFallBackWhenBundleEmpty() {
        let empty = CalibrationBundle.empty
        #expect(empty.blackLevel(for: .r, fallback: 528) == 528)
        #expect(empty.whiteLevel(for: .r, fallback: 16383) == 16383)
        #expect(empty.qe(for: .r, iso: 100, fallback: Uncertain(value: 0.5, sigma: 0))
                == Uncertain(value: 0.5, sigma: 0))
    }

    // MARK: - Fixture

    /// Swift equivalent of `Hannah.Laws.Calibration.exampleBundle`.
    /// Field values match the Haskell fixture so a future Haskell-
    /// emitted JSON can be cross-decoded here.
    static let exampleBundle: CalibrationBundle = {
        let bnp = BetaNoiseParams(
            alphaPost: .init(1.02, 1.04),
            betaPost:  .init(15.0, 17.0),
            ci95Alpha: .init(0.98, 1.06),
            ci95Beta:  .init(14.0, 18.0)
        )
        let noise: [BayerChannel: BetaNoiseParams] = [
            .r: bnp, .gr: bnp, .gb: bnp, .b: bnp,
        ]
        let qe: [BayerChannel: Uncertain] = [
            .r:  Uncertain(value: 0.42, sigma: 0.02),
            .gr: Uncertain(value: 0.55, sigma: 0.02),
            .gb: Uncertain(value: 0.55, sigma: 0.02),
            .b:  Uncertain(value: 0.38, sigma: 0.02),
        ]
        let iso100 = IsoCalibration(
            analogGain: Uncertain(value: 1.02, sigma: 0.01),
            noise: noise, qe: qe, flatFrames: 32
        )
        let iso800 = IsoCalibration(
            analogGain: Uncertain(value: 7.40, sigma: 0.15),
            noise: noise, qe: qe, flatFrames: 24
        )
        return CalibrationBundle(
            schemaVersion: CalibrationBundle.currentSchemaVersion,
            sensorId: "iPhone17Pro:rear-48mp",
            bayerPattern: .rggb,
            blackLevel: [.r: 528, .gr: 528, .gb: 528, .b: 528],
            whiteLevel: [.r: 16383, .gr: 16383, .gb: 16383, .b: 16383],
            perIso: [100: iso100, 800: iso800],
            capturedAt: "2026-04-22T12:00:00Z"
        )
    }()
}

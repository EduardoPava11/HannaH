import Foundation
import Observation

/// Drives the per-device calibration flow. The UI reads `phase` +
/// `progress` and surfaces prompts to the user; the session
/// orchestrates `CaptureController` to collect the required frame
/// stacks and hands them to `CalibrationEstimator` at the end.
///
/// Flow:
///   idle
///     ↓  run()
///   waitingForDarkConfirm   ← UI: "cover the lens, tap Start"
///     ↓  confirmReady()
///   capturingDark(iso: …)   ← burst N frames per ISO
///     ↓
///   waitingForFlatConfirm   ← UI: "uncover, aim at a bright white surface, tap Start"
///     ↓  confirmReady()
///   capturingFlat(iso: …, exposure: …)   ← burst N frames per (ISO, exposure)
///     ↓
///   estimating              ← PTC regression + Beta posteriors
///     ↓
///   done(bundleURL:) | failed(message:)
///
/// Exposure + ISO are locked per cell via
/// `CaptureController.setExposure(iso:durationSec:)` so the PTC fit
/// sees a clean (μ, Var) pair per cell.
@Observable
@MainActor
final class CalibrationSession {
    enum Phase: Sendable, Equatable {
        case idle
        case waitingForDarkConfirm
        case capturingDark(iso: Int, captured: Int, total: Int)
        case waitingForFlatConfirm
        case capturingFlat(iso: Int, exposureIndex: Int, captured: Int, total: Int)
        case estimating
        case done(bundleURL: URL?)
        case failed(message: String)
    }

    /// ISOs sampled during calibration. Typical iPhone wide camera
    /// range; clamped by `CaptureController.setExposure` if the device
    /// reports tighter bounds.
    static let isoSweep: [Int] = [50, 100, 200, 400, 800, 1600, 3200]

    /// Frames per (ISO, exposure) cell.
    static let framesPerCell: Int = 32

    /// Exposures (in seconds) sampled during flat-field collection.
    /// Three anchors along the ISO-linear region is enough for the
    /// OLS slope fit; longer sweeps tighten the intercept (read noise).
    static let flatExposuresSec: [Double] = [1.0 / 500.0, 1.0 / 120.0, 1.0 / 30.0]

    /// Dark-frame exposure — short to minimise integrated dark current.
    static let darkExposureSec: Double = 1.0 / 500.0

    var phase: Phase = .idle
    /// 0…1 across all captures (dark + flat).
    var progress: Double = 0

    private let capture: CaptureController
    private let estimator: CalibrationEstimator
    private let allowBinnedCalibration: Bool
    private var proceedContinuation: CheckedContinuation<Void, Never>?

    /// Total captures across the whole run — used for progress accounting.
    private var totalCaptures: Int {
        Self.isoSweep.count * Self.framesPerCell  // dark
        + Self.isoSweep.count * Self.flatExposuresSec.count * Self.framesPerCell  // flat
    }

    private var completedCaptures: Int = 0

    init(capture: CaptureController,
         estimator: CalibrationEstimator = .init(),
         allowBinnedCalibration: Bool = true) {
        self.capture = capture
        self.estimator = estimator
        self.allowBinnedCalibration = allowBinnedCalibration
    }

    /// Signal from the UI that the user has completed the physical
    /// action requested by the current `.waitingFor…` phase (e.g.
    /// covered the lens). Resumes the capture loop.
    func confirmReady() {
        proceedContinuation?.resume()
        proceedContinuation = nil
    }

    /// Run the full calibration loop. Pauses twice for user action;
    /// the caller must observe `phase` and invoke `confirmReady()` to
    /// advance through the `.waitingFor…` states.
    func run() async {
        do {
            // Configure at the calibration-appropriate binning setting
            // up-front so all captures share the same format.
            try await capture.configure(allowBinned: allowBinnedCalibration)

            phase = .waitingForDarkConfirm
            await withCheckedContinuation { (c: CheckedContinuation<Void, Never>) in
                proceedContinuation = c
            }

            try await captureDarkStacks()

            phase = .waitingForFlatConfirm
            await withCheckedContinuation { (c: CheckedContinuation<Void, Never>) in
                proceedContinuation = c
            }

            try await captureFlatStacks()

            phase = .estimating
            let bundle = try estimator.finalize()
            let url = CalibrationBundle.defaultURL
            try bundle.save(to: url)
            phase = .done(bundleURL: url)
        } catch {
            phase = .failed(message: error.localizedDescription)
        }
    }

    // MARK: - Capture loops

    private func captureDarkStacks() async throws {
        for iso in Self.isoSweep {
            try await capture.setExposure(
                iso: Float(iso), durationSec: Self.darkExposureSec)
            var collected: [DNGFrame] = []
            collected.reserveCapacity(Self.framesPerCell)
            for i in 0..<Self.framesPerCell {
                phase = .capturingDark(iso: iso, captured: i, total: Self.framesPerCell)
                let frame = try await capture.captureOneForCalibration()
                collected.append(frame)
                completedCaptures += 1
                progress = Double(completedCaptures) / Double(totalCaptures)
            }
            estimator.ingestDark(frames: collected, iso: iso)
            phase = .capturingDark(iso: iso, captured: Self.framesPerCell,
                                   total: Self.framesPerCell)
        }
    }

    private func captureFlatStacks() async throws {
        for iso in Self.isoSweep {
            for (expIdx, exposureSec) in Self.flatExposuresSec.enumerated() {
                try await capture.setExposure(
                    iso: Float(iso), durationSec: exposureSec)
                var collected: [DNGFrame] = []
                collected.reserveCapacity(Self.framesPerCell)
                for i in 0..<Self.framesPerCell {
                    phase = .capturingFlat(iso: iso, exposureIndex: expIdx,
                                           captured: i, total: Self.framesPerCell)
                    let frame = try await capture.captureOneForCalibration()
                    collected.append(frame)
                    completedCaptures += 1
                    progress = Double(completedCaptures) / Double(totalCaptures)
                }
                estimator.ingestFlat(
                    frames: collected, iso: iso, exposureSec: exposureSec)
                phase = .capturingFlat(iso: iso, exposureIndex: expIdx,
                                       captured: Self.framesPerCell,
                                       total: Self.framesPerCell)
            }
        }
    }
}

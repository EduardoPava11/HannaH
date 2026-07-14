import Foundation
import Observation

/// Reactive state container for the 7-stage wizard.
///
/// Owns the full pipeline state: the cached output of every stage plus
/// the user decisions that feed into each. When a decision changes at
/// stage N, downstream stages N..7 are marked stale and recomputed on
/// demand.
///
/// This is the state model for the UI; the compute is delegated to the
/// pure `Stages.*` runners.
@Observable
@MainActor
final class WizardState {

    // MARK: Stage caches (nil = not computed yet)

    var stage1: Stages.Stage1Captured?
    var stage2: Stages.Stage2Calibrated?
    var stage3: Stages.Stage3Cropped?
    var stage4: Stages.Stage4Sampled?
    var stage5: Stages.Stage5Features?
    var stage6: Stages.Stage6Palette?
    var stage7: Stages.Stage7Emitted?

    // MARK: User decisions

    var config: HannahConfig
    var calibrationBundle: CalibrationBundle?
    /// Preview thumb side length used at Stage 1. 128 on device, 64 in tests.
    var previewSide: Int = 128
    var frameStrategy: FrameInference = .nearestLerp
    var selector: PaletteSelector = .population
    var budget: Int = 256

    /// Last error encountered by any stage runner. UI can surface it.
    var lastError: String?
    /// `true` while Stage 7 GIF encoding is running on a background
    /// task. UI can disable the Emit button and show a spinner.
    var isEmitting: Bool = false

    init(config: HannahConfig = .default,
         calibrationBundle: CalibrationBundle? = nil)
    {
        self.config = config
        self.calibrationBundle = calibrationBundle
    }

    // MARK: - Decision setters (trigger downstream recompute)

    /// Install the two captured DNGs and compute Stage 1. Invalidates
    /// all downstream cache entries.
    func setCaptures(dngA: DNGFrame, dngB: DNGFrame, deltaT: Double) {
        lastError = nil
        stage1 = Stages.runStage1(
            previewSide: previewSide,
            deltaT: deltaT,
            dngA: dngA,
            dngB: dngB
        )
        invalidate(from: .stage2)
    }

    /// Change the calibration mode (and optionally the bundle).
    /// Re-runs stage 2 if stage 1 is ready; else no-op.
    func setCalibration(mode: CalibrationMode, bundle: CalibrationBundle? = nil) {
        lastError = nil
        config.calibrate = mode
        if let b = bundle {
            calibrationBundle = b
        }
        invalidate(from: .stage2)
        recomputeIfReady()
    }

    /// Change the frame-inference strategy. Re-runs from stage 5.
    func setFrameStrategy(_ strategy: FrameInference) {
        lastError = nil
        frameStrategy = strategy
        invalidate(from: .stage5)
        recomputeIfReady()
    }

    /// Change the palette selector. Re-runs from stage 6.
    func setSelector(_ sel: PaletteSelector) {
        lastError = nil
        selector = sel
        invalidate(from: .stage6)
        recomputeIfReady()
    }

    /// Change the palette budget (max cell count). Re-runs from stage 6.
    func setBudget(_ k: Int) {
        lastError = nil
        budget = max(1, min(256, k))
        invalidate(from: .stage6)
        recomputeIfReady()
    }

    // MARK: - Recompute

    /// Which stage to start recomputing from.
    enum StartStage: Int {
        case stage1 = 1, stage2, stage3, stage4, stage5, stage6, stage7
    }

    /// Drive the pipeline forward as far as inputs allow. Stops at the
    /// first stage whose prerequisites aren't met (e.g. stage 2 needs
    /// an active-mode bundle).
    func recomputeIfReady() {
        do {
            if stage2 == nil, let s1 = stage1 {
                stage2 = try Stages.runStage2(
                    mode: config.calibrate,
                    bundle: calibrationBundle,
                    stage1: s1
                )
            }
            if stage3 == nil, let s2 = stage2 {
                stage3 = Stages.runStage3(stage2: s2)
            }
            if stage4 == nil, let s3 = stage3 {
                stage4 = Stages.runStage4(config: config, stage3: s3)
            }
            if stage5 == nil, let s4 = stage4 {
                stage5 = Stages.runStage5(strategy: frameStrategy, stage4: s4)
            }
            if stage6 == nil, let s5 = stage5 {
                stage6 = Stages.runStage6(
                    selector: selector, budget: budget, stage5: s5
                )
            }
            // Stage 7 is intentionally on-demand; encoding a GIF is
            // expensive and the user explicitly asks for it via the
            // "Emit" button. Callers invoke `emitGIF()` when ready.
        } catch {
            lastError = "\(error)"
        }
    }

    /// Trigger the final GIF emission on a background task so the
    /// UI stays responsive while the 64-frame GIF encodes. Requires
    /// all prior stages ready. Updates `stage7` / `lastError` /
    /// `isEmitting` on completion, back on the main actor.
    func emitGIF() {
        lastError = nil
        guard let s6 = stage6 else {
            lastError = "Cannot emit: stages 1..6 not ready"
            return
        }
        guard !isEmitting else { return }
        isEmitting = true
        stage7 = nil
        Task.detached(priority: .userInitiated) { [weak self] in
            let result: Result<Stages.Stage7Emitted, Error> = Swift.Result {
                try Stages.runStage7(stage6: s6)
            }
            await MainActor.run {
                guard let self else { return }
                self.isEmitting = false
                switch result {
                case .success(let emitted):
                    self.stage7 = emitted
                case .failure(let err):
                    self.lastError = "Emit failed: \(err)"
                    self.stage7 = nil
                }
            }
        }
    }

    // MARK: - Internal

    private func invalidate(from start: StartStage) {
        switch start {
        case .stage1:
            stage1 = nil; fallthrough
        case .stage2:
            stage2 = nil; fallthrough
        case .stage3:
            stage3 = nil; fallthrough
        case .stage4:
            stage4 = nil; fallthrough
        case .stage5:
            stage5 = nil; fallthrough
        case .stage6:
            stage6 = nil; fallthrough
        case .stage7:
            stage7 = nil
        }
    }

    // MARK: - Convenience queries for UI

    /// `true` when at least Stage 1 is ready (UI may show the preview).
    var hasCaptures: Bool { stage1 != nil }
    /// `true` when calibration has fired (UI may show the "calibrated" badge).
    var isCalibrated: Bool { stage2 != nil }
    /// `true` when samples have been drawn (UI may show the 64x64 grid).
    var hasSamples: Bool { stage4 != nil }
    /// `true` when the palette has been built (UI may show the selector panel).
    var hasPalette: Bool { stage6 != nil }
    /// `true` when emission has produced a GIF.
    var hasGIF: Bool { stage7 != nil }
}

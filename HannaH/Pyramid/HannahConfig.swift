import Foundation

/// Top-level pipeline configuration. Mirror of
/// `Hannah.Pipeline.HannahConfig`.
///
/// Phase-0 slots (`bayerSampler`, `qeModel`, `varianceModel`, `anscombe`,
/// `calibration`) are present so callers can compose full configs today;
/// their non-default constructors fall through to the current behaviour
/// until later phases wire real implementations. Defaults are
/// byte-identical to the pre-extension pipeline.
struct HannahConfig: Sendable, Equatable {
    var level: PyramidLevel
    var scheme: PaletteScheme
    var estimator: TimeEstimator
    /// Target PMF for beauty-driven layers (e.g. `SBirkhoffContribution`).
    /// `nil` → derive from `DyadicBell 5` at runtime.
    var targetPMF: [Double]?
    /// Phase 1 slot — how each output pixel samples Bayer quads.
    var bayerSampler: BayerSampler
    /// Phase 5 slot — quantum-efficiency model.
    var qeModel: QEModel
    /// Phase 5 slot — electron-variance model.
    var varianceModel: VarianceModel
    /// Phase 7 slot — whether `estimateT` runs in the generalized
    /// Anscombe stabilized domain.
    var anscombe: AnscombeMode
    /// Phase 3 slot — per-device calibration lookup. `nil` → fall back
    /// to hardcoded defaults (current behaviour).
    var calibration: CalibrationBundle?
    /// Phase 4 — opt in to accepting sensor-binned photo output (e.g.
    /// the iPhone 17 Pro serves 12MP binned when the 48MP native sensor
    /// could be queried). Binned photosites aggregate Poisson counts
    /// in a way that biases `estimateT`; refusing them is the default
    /// so training data comes from native photosites.
    var allowBinned: Bool
    /// Phase 11 — active calibration. When non-`.off`, `Pipeline.run`
    /// refuses to proceed without a `calibration` bundle. The
    /// `.off` default preserves pre-Phase-11 behavior.
    var calibrate: CalibrationMode

    static let `default` = HannahConfig(
        level: .l6,
        scheme: .default,
        estimator: .poissonInterarrival,
        targetPMF: nil,
        bayerSampler: .singleQuad,
        qeModel: .unity,
        varianceModel: .poissonGaussian,
        anscombe: .off,
        calibration: nil,
        allowBinned: false,
        calibrate: .off
    )
}

/// Per-pixel time estimator. Mirror of `Hannah.Time.TimeEstimator`.
///
/// * `.poissonInterarrival` — `T = tExp / nHat`, with
///   `σ_T = (tExp / N²) · σ_N` propagated via noise profile.
/// * `.effectiveIntegration(phiRef)` — `T = nHat / phiRef`.
/// * `.heisenbergPrecision` — Heisenberg lower bound only; returns
///   floor per channel.
/// * `.poissonInterarrivalCP(threshold:)` — Phase-7 slot: Clopper-Pearson
///   95% CI below `threshold` electrons, Gaussian above. Today falls
///   through to `.poissonInterarrival`.
/// * `.anscombePoissonMLE` — Phase-7 slot: MLE in the stabilized
///   domain, inverse-Anscombe to recover `T`. Today falls through
///   to `.poissonInterarrival`.
enum TimeEstimator: Sendable, Equatable {
    case poissonInterarrival
    case effectiveIntegration(phiRef: Double)
    case heisenbergPrecision
    case poissonInterarrivalCP(threshold: Int)
    case anscombePoissonMLE
}

/// How each output pixel reads Bayer quads from the sensor.
/// Mirror of `Hannah.Pipeline.BayerSampler`.
///
/// * `.singleQuad` — current behaviour. Read one 2×2 Bayer quad at the
///   top-left of each output tile; 32× subsample at 12MP→64².
/// * `.boxAverageTile` — Phase-1 slot. Average all quads covering an
///   output tile, combining variance. Preserves more signal.
enum BayerSampler: Sendable, Equatable {
    case singleQuad
    case boxAverageTile
}

/// Quantum-efficiency model. Mirror of `Hannah.Sensor.Noise.QEModel`.
///
/// * `.unity` — QE folded into analog gain; compound reduces to
///   `Var = α·μ + β`. Default.
/// * `.explicit(perChannel)` — keep QE as a per-channel learnable
///   parameter with uncertainty. Wired in Phase 5.
enum QEModel: Sendable, Equatable {
    case unity
    case explicit(perChannel: [BayerChannel: Uncertain])
}

/// Electron-variance model. Mirror of `Hannah.Sensor.Noise.VarianceModel`.
///
/// * `.poissonGaussian` — `Var = α·μ + β` (current).
/// * `.compoundBinomial` — compound Poisson-Binomial
///   `Var_e = μ_ph·qe·(1-qe) + μ_ph·qe`. Requires `.explicit(...)` QE.
///   Wired in Phase 5.
enum VarianceModel: Sendable, Equatable {
    case poissonGaussian
    case compoundBinomial
}

/// Whether the pipeline applies the generalized Anscombe variance-
/// stabilizing transform before the MLE. Mirror of
/// `Hannah.Sensor.Anscombe.AnscombeMode`.
enum AnscombeMode: Sendable, Equatable {
    case off
    case on
}

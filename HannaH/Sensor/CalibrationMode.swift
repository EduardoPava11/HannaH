import Foundation

/// How aggressively the first pipeline stage normalizes and conditions
/// its output. Swift mirror of `Hannah.Calibrate.CalibrationMode`.
///
/// * `.off` — identity. Raw DN values pass through with zero sigma.
///   Preserves current (pre-Phase-11) behavior; the Swift pipeline
///   byte-agrees with the Haskell `runPipeline` baseline.
///
/// * `.normalize` — subtract per-channel black level, apply analog
///   gain and QE from the `CalibrationBundle`, output in photons.
///   Sigma derived from the PTC model
///   `Var(DN) = α·DN_bs + β` propagated into photon space.
///
/// * `.normalizeAndCondition` — same values plus Anscombe-stabilized
///   sigma (`σ = √(photons + 3/8)`). Recommended when downstream
///   consumers (NN training, certainty-weighted palette selection)
///   need approximately homoscedastic noise.
enum CalibrationMode: Sendable, Equatable, Codable {
    case off
    case normalize
    case normalizeAndCondition
}

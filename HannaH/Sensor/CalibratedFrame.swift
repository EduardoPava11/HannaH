import Foundation

/// A single Bayer 2×2 supercell of `Uncertain` samples. Mirror of
/// the Haskell `Quad (Uncertain Double)` produced by the Calibrate
/// stage.
struct CalibratedQuad: Sendable, Equatable {
    /// Red site
    var r: Uncertain
    /// Green site in the R-row (canonical Gr)
    var gr: Uncertain
    /// Green site in the B-row (canonical Gb)
    var gb: Uncertain
    /// Blue site
    var b: Uncertain
}

/// Sensor-agnostic per-quad photon counts with propagated
/// uncertainty. Swift mirror of `Hannah.Calibrate.CalibratedFrame`.
///
/// The grid is laid out as `quadsWide * quadsHigh` 2×2 Bayer
/// supercells; the raw DNG's `width/height` halves map directly to
/// `quadsWide/quadsHigh`. Every sample is in photons (after
/// calibration's black-subtract / gain / QE chain) with a sigma from
/// the photon-transfer curve.
struct CalibratedFrame: Sendable, Equatable {
    let bayerPattern: CFAPattern
    let quadsWide: Int
    let quadsHigh: Int
    let quads: [CalibratedQuad]
    let iso: Int
    let exposureSec: Double
    let mode: CalibrationMode
    /// Schema version of the bundle that produced the calibration
    /// (future-proofing so a persisted pipeline can detect stale data).
    let calibSchemaVersion: Int

    /// Index into the quad grid by `(col, row)` in quad-space.
    /// Caller must guarantee bounds; no check for hot-loop speed.
    func quad(col: Int, row: Int) -> CalibratedQuad {
        quads[row * quadsWide + col]
    }
}

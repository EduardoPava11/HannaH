import Foundation

/// Active calibration stage. Swift mirror of `Hannah.Calibrate`.
///
/// This is the FIRST stage of the Color4 pipeline. It converts a
/// sensor-specific `DNGFrame` (raw digital numbers with sensor-dependent
/// black level, gain, and per-ISO noise parameters) into a sensor-agnostic
/// `CalibratedFrame` of photon counts with propagated `Uncertain` sigma.
///
/// Every downstream stage (sampler, frame inference, histogram, FFT,
/// palette selection) consumes `CalibratedFrame` and knows nothing about
/// the raw DN space. The pipeline therefore becomes sensor-independent:
/// this module is the only sensor-specific code.
enum Calibrate {

    enum Error: Swift.Error, CustomStringConvertible {
        /// Caller requested an active calibration mode but no bundle
        /// was supplied. The pipeline refuses to silently fall back
        /// to hardcoded defaults — the user must run the wizard first.
        case bundleMissing(expectedMode: CalibrationMode)

        var description: String {
            switch self {
            case .bundleMissing(let mode):
                return "Calibrate.bundleMissing: mode \(mode) requires a CalibrationBundle; none supplied."
            }
        }
    }

    // MARK: - Per-channel coefficients

    /// Calibration coefficients resolved once per channel per frame.
    /// Matches the layout of `Hannah.Calibrate.CalibCoefs`.
    struct Coefficients: Sendable {
        /// Black level in DN.
        let black: Double
        /// Electrons per DN.
        let gain: Double
        /// Electrons per photon (quantum efficiency), in (0, 1].
        let qe: Double
        /// PTC slope: `Var(DN) / DN` (DN² per DN).
        let noiseAlpha: Double
        /// PTC intercept (read-noise variance in DN²).
        let noiseBeta: Double
    }

    /// Resolve per-channel coefficients from bundle + DNG fallback.
    ///
    /// The lookup order mirrors `Hannah.Calibrate.coefsForChannel`:
    /// per-ISO entry in the bundle takes precedence, then bundle-level
    /// per-channel maps, then the DNG's own metadata as final fallback.
    static func coefficients(
        bundle: CalibrationBundle,
        dng: DNGFrame,
        channel: BayerChannel
    ) -> Coefficients {
        let iso = dng.iso
        let black = bundle.blackLevel(for: channel, fallback: dng.blackLevel)
        let gain: Double = {
            if let isoCal = bundle.perIso(nearestTo: iso) {
                return isoCal.analogGain.value
            }
            return dng.analogGain
        }()
        let qe: Double = {
            guard let isoCal = bundle.perIso(nearestTo: iso),
                  let q = isoCal.qe[channel] else { return 1.0 }
            return max(1.0e-6, q.value)
        }()
        let np = dng.noiseProfile(for: channel)
        return Coefficients(
            black: black,
            gain: gain,
            qe: max(1.0e-6, qe),
            noiseAlpha: np.alpha,
            noiseBeta: np.beta
        )
    }

    // MARK: - Sample-level apply

    /// Map a raw DN through the calibration model.
    ///
    /// * `.off` — DN passes through with sigma 0.
    /// * `.normalize` — photons with PTC sigma.
    /// * `.normalizeAndCondition` — photons with Anscombe-stabilized
    ///   sigma `sqrt(max(0, photons) + 3/8)`.
    static func apply(
        mode: CalibrationMode,
        coef: Coefficients,
        rawDN: Double
    ) -> Uncertain {
        switch mode {
        case .off:
            return Uncertain(value: rawDN, sigma: 0)
        case .normalize:
            return normalized(coef: coef, rawDN: rawDN)
        case .normalizeAndCondition:
            let u = normalized(coef: coef, rawDN: rawDN)
            let xs = max(0, u.value) + 3.0 / 8.0
            return Uncertain(value: u.value, sigma: xs.squareRoot())
        }
    }

    private static func normalized(coef: Coefficients, rawDN: Double) -> Uncertain {
        let bs = max(0, rawDN - coef.black)
        let electrons = bs * coef.gain
        let qe = coef.qe
        let photons = electrons / qe
        let varDN = coef.noiseAlpha * bs + coef.noiseBeta
        let varE = varDN * coef.gain * coef.gain
        let varPh = varE / (qe * qe)
        let sigma = max(0, varPh).squareRoot()
        return Uncertain(value: photons, sigma: sigma)
    }

    // MARK: - Frame-level apply

    /// Calibrate an entire `DNGFrame`.
    ///
    /// Fails with `.bundleMissing` if `mode != .off` and the caller
    /// passes `nil` bundle. This is the "fail loudly" policy: we never
    /// silently pretend the pipeline is calibrated when it isn't.
    ///
    /// For `.off` mode, the bundle is not consulted and may be nil.
    static func calibrate(
        mode: CalibrationMode,
        bundle: CalibrationBundle?,
        dng: DNGFrame
    ) throws -> CalibratedFrame {
        // Resolve bundle or refuse.
        let resolved: CalibrationBundle
        switch (mode, bundle) {
        case (.off, let b):
            resolved = b ?? .empty
        case (_, let b?):
            resolved = b
        case (_, nil):
            throw Error.bundleMissing(expectedMode: mode)
        }

        let qw = dng.width / 2
        let qh = dng.height / 2
        let coefR = coefficients(bundle: resolved, dng: dng, channel: .r)
        let coefGr = coefficients(bundle: resolved, dng: dng, channel: .gr)
        let coefGb = coefficients(bundle: resolved, dng: dng, channel: .gb)
        let coefB = coefficients(bundle: resolved, dng: dng, channel: .b)

        var result = [CalibratedQuad]()
        result.reserveCapacity(qw * qh)

        for qj in 0..<qh {
            for qi in 0..<qw {
                let ii = qj * 2
                let jj = qi * 2
                let a00 = Double(dng.pixels[ii * dng.width + jj])
                let a01 = Double(dng.pixels[ii * dng.width + jj + 1])
                let a10 = Double(dng.pixels[(ii + 1) * dng.width + jj])
                let a11 = Double(dng.pixels[(ii + 1) * dng.width + jj + 1])
                let (rDN, grDN, gbDN, bDN) = canonicalizeQuad(
                    pattern: dng.cfaPattern, a00: a00, a01: a01, a10: a10, a11: a11
                )
                result.append(
                    CalibratedQuad(
                        r:  apply(mode: mode, coef: coefR,  rawDN: rDN),
                        gr: apply(mode: mode, coef: coefGr, rawDN: grDN),
                        gb: apply(mode: mode, coef: coefGb, rawDN: gbDN),
                        b:  apply(mode: mode, coef: coefB,  rawDN: bDN)
                    )
                )
            }
        }

        return CalibratedFrame(
            bayerPattern: dng.cfaPattern,
            quadsWide: qw,
            quadsHigh: qh,
            quads: result,
            iso: dng.iso,
            exposureSec: dng.exposureSec,
            mode: mode,
            calibSchemaVersion: resolved.schemaVersion
        )
    }

    /// Given four values at 2×2-block reading order `(a00, a01, a10, a11)`,
    /// permute them into canonical `(R, Gr, Gb, B)` given the CFA pattern.
    /// Matches the Haskell `canonQuad` helper.
    private static func canonicalizeQuad(
        pattern: CFAPattern,
        a00: Double, a01: Double, a10: Double, a11: Double
    ) -> (r: Double, gr: Double, gb: Double, b: Double) {
        switch pattern {
        case .rggb: return (a00, a01, a10, a11)
        case .bggr: return (a11, a10, a01, a00)
        case .grbg: return (a01, a00, a11, a10)
        case .gbrg: return (a10, a11, a00, a01)
        }
    }
}

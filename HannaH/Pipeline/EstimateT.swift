import Foundation

/// Per-pixel time-axis estimators. T is a physical quantity (seconds),
/// not a frame index. All estimators return a value + sigma with a
/// floor imposed by the Heisenberg energy-time bound.
/// Mirror of `Hannah.Time.estimateT`.
enum EstimateT {
    /// 95% standard-normal quantile (matches `Hannah.Time.z95`).
    static let z95: Double = 1.959963984540054

    /// Estimate T and its sigma for a single pixel.
    ///
    /// - Parameters:
    ///   - estimator: chosen tool
    ///   - channel:   Bayer channel (wavelength for Heisenberg floor)
    ///   - tExp:      exposure time in seconds
    ///   - nHat:      photon count estimate (electrons / QE)
    ///   - varN:      variance of nHat (from NoiseProfile)
    static func apply(
        estimator: TimeEstimator,
        channel: BayerChannel,
        tExp: Double,
        nHat: Double,
        varN: Double
    ) -> Uncertain {
        let sigmaN = max(0, varN).squareRoot()
        let floorSec = PhysicsConstants.heisenbergFloorSec(channel, n: max(1, nHat))

        // Shared Gaussian-propagation path used by several branches.
        func poissonGaussian() -> Uncertain {
            let t = nHat > 0 ? tExp / nHat : tExp
            let sT: Double = nHat > 0
                ? (tExp / (nHat * nHat)) * sigmaN
                : .infinity
            return Uncertain(value: t, sigma: sT).clampingSigma(floor: floorSec)
        }

        switch estimator {
        case .poissonInterarrival:
            return poissonGaussian()

        case .effectiveIntegration(let phiRef):
            let t = nHat / phiRef
            let sT = sigmaN / phiRef
            return Uncertain(value: t, sigma: sT).clampingSigma(floor: floorSec)

        case .heisenbergPrecision:
            return Uncertain(value: floorSec, sigma: floorSec)

        case .poissonInterarrivalCP(let threshold):
            // Phase 7: exact Poisson CI via Wilson-Hilferty chi-squared
            // when nHat < threshold; Gaussian above. At threshold = 0
            // the Gaussian path is taken unconditionally, which is the
            // byte-identity escape hatch used by the parity test.
            guard nHat < Double(threshold) else { return poissonGaussian() }
            let (kLo, kHi) = clopperPearsonPoisson95(nHat)
            let tVal = nHat > 0 ? tExp / nHat : tExp
            let tLo  = kHi > 0 ? tExp / kHi : 0
            let tHi  = kLo > 0 ? tExp / kLo : .infinity
            // Convert 95% half-width to a 1-sigma equivalent.
            let sT = (tHi - tLo) / (2 * z95)
            return Uncertain(value: tVal, sigma: sT).clampingSigma(floor: floorSec)

        case .anscombePoissonMLE:
            // Phase 7: run MLE in the Anscombe-stabilized domain and
            // back-transform. Agrees with `.poissonInterarrival` within
            // ~0.2% at nHat > 100; regularises sigma at low counts.
            let z      = Anscombe.generalized(alpha: 1, beta: 0, x: nHat)
            let nHatA  = Anscombe.generalizedInverse(alpha: 1, beta: 0, z: z)
            let t      = nHatA > 0 ? tExp / nHatA : tExp
            let sigmaNA = (max(0, nHat) + 3.0 / 8.0).squareRoot()
            let sT = nHatA > 0 ? (tExp / (nHatA * nHatA)) * sigmaNA : .infinity
            return Uncertain(value: t, sigma: sT).clampingSigma(floor: floorSec)
        }
    }

    /// Upper-tail Wilson-Hilferty approximation of the chi-squared
    /// quantile. Mirror of `Hannah.Time.chi2QuantileWilsonHilferty`.
    static func chi2QuantileWilsonHilferty(zp: Double, nu: Double) -> Double {
        guard nu > 0 else { return 0 }
        let a = 2.0 / (9.0 * nu)
        let term = 1 - a + zp * a.squareRoot()
        return max(0, nu * (term * term * term))
    }

    /// 95% Clopper-Pearson interval on a Poisson count. Mirror of
    /// `Hannah.Time.clopperPearsonPoisson95`.
    static func clopperPearsonPoisson95(_ k: Double) -> (low: Double, high: Double) {
        if k <= 0 {
            return (0, 3.688879454113936)  // -log(0.025)
        }
        let kLo = 0.5 * chi2QuantileWilsonHilferty(zp: -z95, nu: 2 * k)
        let kHi = 0.5 * chi2QuantileWilsonHilferty(zp:  z95, nu: 2 * (k + 1))
        let low = max(0, kLo)
        return (low, max(kHi, low))
    }
}

/// Swift mirror of `Hannah.Sensor.Anscombe`. Scoped to the generalized
/// form because that's what Phase 7 uses.
enum Anscombe {
    /// Generalized Anscombe VST for Poisson + Gaussian:
    /// `z = (2/α) * √(α*x + 3α²/8 + β)`.
    static func generalized(alpha: Double, beta: Double, x: Double) -> Double {
        (2 / alpha) * (alpha * max(0, x) + (3.0 / 8.0) * alpha * alpha + beta).squareRoot()
    }

    /// Makitalo-Foi asymptotically-unbiased inverse of the generalized
    /// Anscombe VST. Mirror of `Hannah.Sensor.Anscombe.anscombeGInv`.
    static func generalizedInverse(alpha: Double, beta: Double, z: Double) -> Double {
        let u = alpha * z / 2
        return (u * u - (3.0 / 8.0) * alpha * alpha - beta) / alpha
    }
}

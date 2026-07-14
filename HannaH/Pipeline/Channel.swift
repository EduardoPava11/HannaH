import Foundation

/// R · G · B · T channel identifier. Mirror of `Hannah.Channel.Channel`.
///
/// Note: spec `Channel` is the R·G·B·T channel-algebra enum. For Bayer
/// sampling (`sampleDNG`) the per-Bayer-quad channels are R, Gr, Gb, B —
/// those live in `BayerChannel`.
enum Channel: Int, Sendable, CaseIterable, Hashable {
    case r = 0, g, b, t
}

/// The four Bayer-quad channels the DNG raw pipeline reads per 2×2 mosaic.
/// Gr and Gb are separately tracked so `estimateT` can weight them under
/// each channel's own `NoiseProfile`.
enum BayerChannel: Int, Sendable, CaseIterable, Hashable {
    case r = 0, gr, gb, b
}

/// Poisson + Gaussian sensor noise model, matching the DNG NoiseProfile
/// tag. Mirror of `Hannah.Sensor.Noise.NoiseProfile`.
///
/// `Var(DN | mean) = alpha * max(0, mean) + beta`
struct NoiseProfile: Sendable, Equatable {
    var alpha: Double
    var beta: Double

    /// Variance given an expected signal level (electrons or DN).
    func variance(at mean: Double) -> Double {
        alpha * max(0, mean) + beta
    }

    /// Standard deviation given an expected signal level.
    func sigma(at mean: Double) -> Double {
        variance(at: mean).squareRoot()
    }

    /// Pure shot-noise variance: Var(N) = N (Poisson identity).
    static func shotVariance(_ n: Double) -> Double {
        max(0, n)
    }

    /// Read-noise variance in electrons-squared.
    var readVariance: Double { beta }

    /// Convert a raw DN (digital number) to electrons given black level
    /// and gain. `signal_e = gain * (dn - black)`.
    static func signalFromDN(gain: Double, black: Double, dn: Int) -> Double {
        gain * (Double(dn) - black)
    }
}

/// Compute electron-count variance per the configured `QEModel`.
/// Mirror of `Hannah.Sensor.Noise.electronVariance`.
///
/// Under `.unity` this returns `max(1, mu)`, matching the current
/// `sampleDNG` formula byte-for-byte. Under `.explicit(perChannel:)`
/// it returns the compound Poisson-Binomial variance
/// `mu_ph * qe * (1 - qe) + mu_ph * qe` with `mu_ph = mu / qe`. With
/// `qe == 1` the binomial term vanishes; the identity law
/// `.explicit(qe = 1 everywhere) == .unity` holds up to the `max(1, …)`
/// floor.
///
/// The `NoiseProfile` argument is threaded through for Phase-5 /
/// Phase-6 variance models that will consume it. Today the profile
/// is unused under both constructors so the default path is
/// preserved.
func electronVariance(
    qeModel: QEModel,
    profile _: NoiseProfile,
    channel ch: BayerChannel,
    mu: Double
) -> Double {
    switch qeModel {
    case .unity:
        return max(1, mu)
    case .explicit(let perChannel):
        let qeU = perChannel[ch] ?? Uncertain(value: 1, sigma: 0)
        let qe = qeU.value
        let muPh = qe > 0 ? mu / qe : mu
        let varE = muPh * qe * (1 - qe) + muPh * qe
        return max(1, varE)
    }
}

/// CFA (Color Filter Array) mosaic pattern. Mirror of
/// `Hannah.Bayer.CFAPattern`. v0 only targets RGGB; other layouts are a
/// TODO in the Haskell spec too.
enum CFAPattern: Sendable, Equatable {
    case rggb
    case bggr
    case grbg
    case gbrg
}

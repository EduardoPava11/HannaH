import Foundation

/// 2 → 64 frame synthesis strategy. Swift mirror of
/// `Hannah.FrameInference.FrameInference`.
///
/// Only two DNGs are actually measured; the other 62 frames are
/// inferences. This enum names the algorithm and enforces the
/// Frame-Inference Theorem:
///
///   * endpoint preservation: frame 0 == A, frame (nFrames-1) == B,
///   * sigma widening for non-trivial strategies (Brownian bridge),
///   * spectral shape for FISpectralSynthesis.
enum FrameInference: Sendable, Equatable, CustomStringConvertible {
    /// Plain linear interpolation. Endpoint-preserving. Sigma
    /// propagates as quadrature of endpoint sigmas. Minimum-entropy
    /// choice; does not widen beyond the endpoints.
    case nearestLerp
    /// Linear-lerp values plus a Brownian-bridge inference-variance
    /// term `σ_inf² = α(1-α)(σ_A + σ_B)²` that peaks at the middle.
    /// Physically correct for a Poisson process between the two
    /// measurements.
    case poissonPath
    /// Bell-modulated cosine expansion. Endpoint-preserving by
    /// construction (Hann window), spectrally rich (dyadic-bell
    /// amplitude envelope), sigma widens via the Poisson-path
    /// inference term.
    case spectralSynthesis

    var description: String {
        switch self {
        case .nearestLerp:       return "Linear"
        case .poissonPath:       return "Poisson-bridge"
        case .spectralSynthesis: return "Spectral"
        }
    }
}

enum FrameInferenceSynth {

    /// Real-valued scalar synthesis.
    ///
    /// Invariants:
    ///   * `synthesizeScalar(..., nFrames)[0] == a`
    ///   * `synthesizeScalar(..., nFrames)[nFrames - 1] == b`
    static func synthesizeScalar(
        strategy: FrameInference,
        nFrames: Int,
        a: Double,
        b: Double
    ) -> [Double] {
        guard nFrames >= 2 else { return [a] }
        switch strategy {
        case .nearestLerp, .poissonPath:
            return (0..<nFrames).map { lerp(alpha(nFrames, $0), a, b) }
        case .spectralSynthesis:
            let base = (0..<nFrames).map { lerp(alpha(nFrames, $0), a, b) }
            let hann = hannWindow(nFrames)
            let bell = bellEnvelope(nFrames)
            let delta = b - a
            let w = 0.15
            return zip(zip(base, hann), bell).map { arg in
                let ((x, wh), wb) = arg
                return x + delta * w * wh * wb
            }
        }
    }

    /// Uncertain-valued synthesis. Values match `synthesizeScalar`;
    /// sigmas follow the strategy-specific recipe.
    static func synthesizeUncertainScalar(
        strategy: FrameInference,
        nFrames: Int,
        a: Uncertain,
        b: Uncertain
    ) -> [Uncertain] {
        guard nFrames >= 2 else { return [a] }
        let values = synthesizeScalar(
            strategy: strategy, nFrames: nFrames,
            a: a.value, b: b.value
        )
        let sigmas = (0..<nFrames).map {
            sigmaAt(strategy: strategy, nFrames: nFrames, i: $0,
                    sA: a.sigma, sB: b.sigma)
        }
        return zip(values, sigmas).map { Uncertain(value: $0, sigma: $1) }
    }

    // MARK: - Internals

    /// Fractional position in [0, 1] for frame `i` of `nFrames`.
    static func alpha(_ nFrames: Int, _ i: Int) -> Double {
        Double(i) / Double(nFrames - 1)
    }

    static func lerp(_ a: Double, _ x: Double, _ y: Double) -> Double {
        (1.0 - a) * x + a * y
    }

    /// Standard Hann window of length `n`. Zero at endpoints.
    static func hannWindow(_ n: Int) -> [Double] {
        guard n >= 2 else { return [0] }
        return (0..<n).map {
            0.5 * (1 - cos(2 * .pi * Double($0) / Double(n - 1)))
        }
    }

    /// Dyadic binomial bell-shaped envelope at length `n`. Gaussian
    /// approximation with 3σ fitting in [0, n-1].
    static func bellEnvelope(_ n: Int) -> [Double] {
        guard n >= 2 else { return [0] }
        let sigma0 = Double(n - 1) / 6.0
        let center = Double(n - 1) / 2.0
        return (0..<n).map {
            let dx = Double($0) - center
            return exp(-dx * dx / (2.0 * sigma0 * sigma0))
        }
    }

    /// Sigma at frame `i` under the given strategy. Brownian-bridge
    /// variance `α(1-α)(σ_A + σ_B)²` peaks at the middle; reduces to
    /// endpoint quadrature when α is 0 or 1.
    static func sigmaAt(
        strategy: FrameInference,
        nFrames: Int, i: Int,
        sA: Double, sB: Double
    ) -> Double {
        let a = alpha(nFrames, i)
        let pair = sqrt((1 - a) * (1 - a) * sA * sA + a * a * sB * sB)
        let infVar = a * (1 - a) * (sA + sB) * (sA + sB)
        switch strategy {
        case .nearestLerp:
            return pair
        case .poissonPath, .spectralSynthesis:
            return sqrt(pair * pair + infVar)
        }
    }
}

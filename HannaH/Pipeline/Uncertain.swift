import Foundation

/// A value with standard deviation. Mirror of
/// `Hannah.Sensor.Uncertainty.Uncertain`.
///
/// Operations assume independent inputs unless otherwise noted;
/// covariance is explicit.
struct Uncertain: Sendable, Equatable {
    var value: Double
    var sigma: Double

    /// Arithmetic mean: sigma shrinks as 1/sqrt(n). Mirror of `meanU`.
    static func mean(_ xs: [Uncertain]) -> Uncertain {
        guard !xs.isEmpty else { return Uncertain(value: 0, sigma: .infinity) }
        let n = Double(xs.count)
        let m = xs.map(\.value).reduce(0, +) / n
        let sSq = xs.map { $0.sigma * $0.sigma }.reduce(0, +) / (n * n)
        return Uncertain(value: m, sigma: sSq.squareRoot())
    }

    /// Inverse-variance-weighted mean (minimum-variance unbiased
    /// combiner). Mirror of `weightedMeanU`.
    static func weightedMean(_ xs: [Uncertain]) -> Uncertain {
        guard !xs.isEmpty else { return Uncertain(value: 0, sigma: .infinity) }
        let ws = xs.map { 1.0 / ($0.sigma * $0.sigma) }
        let wsum = ws.reduce(0, +)
        let num = zip(xs, ws).map { $0.value * $1 }.reduce(0, +)
        return Uncertain(value: num / wsum, sigma: (1.0 / wsum).squareRoot())
    }

    /// Enforce a lower bound on sigma (e.g. Heisenberg precision floor).
    /// Mirror of `clampSigma`.
    func clampingSigma(floor: Double) -> Uncertain {
        Uncertain(value: value, sigma: max(sigma, floor))
    }
}

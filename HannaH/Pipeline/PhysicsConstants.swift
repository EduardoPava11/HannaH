import Foundation

/// CODATA-2019 sensor physics constants + per-channel Bayer optics.
/// Mirror of `Hannah.Sensor.Physics`.
enum PhysicsConstants {
    // Universal constants.
    static let planckH: Double      = 6.62607015e-34
    static let lightC: Double       = 299_792_458
    static let planckHbar: Double   = planckH / (2 * .pi)
    static let hcJm: Double         = planckH * lightC

    // Per-Bayer-channel peak wavelengths (nm). Matches
    // `constants.json` golden fixture.
    static func wavelengthNm(_ ch: BayerChannel) -> Double {
        switch ch {
        case .r:  return 640
        case .gr: return 546
        case .gb: return 546
        case .b:  return 427
        }
    }

    static func wavelengthM(_ ch: BayerChannel) -> Double {
        wavelengthNm(ch) * 1e-9
    }

    /// Photon energy E = hc / λ.
    static func photonEnergyJ(_ ch: BayerChannel) -> Double {
        hcJm / wavelengthM(ch)
    }

    /// Heisenberg energy-time lower bound for the sigma on T.
    ///
    /// `Δt ≥ λ / (4π · c · √N)` — derived from `ΔE · Δt ≥ ℏ / 2` with
    /// `ΔE ~ √N · E_photon` for N photons at per-photon energy `E_c`.
    ///
    /// `n <= 0` returns +∞ (no signal → no bound).
    static func heisenbergFloorSec(_ ch: BayerChannel, n: Double) -> Double {
        guard n > 0 else { return .infinity }
        return wavelengthM(ch) / (4 * .pi * lightC * n.squareRoot())
    }
}

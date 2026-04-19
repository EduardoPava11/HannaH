import Foundation

/// Swift mirror of `Hannah.Oklab.Oklab`. All math done in Double; convert
/// to Float only when handing off to Metal.
struct OklabColor: Sendable, Hashable {
    var L: Double
    var a: Double
    var b: Double

    static let zero = OklabColor(L: 0, a: 0, b: 0)

    func deltaE(_ other: OklabColor) -> Double {
        let dL = L - other.L
        let da = a - other.a
        let db = b - other.b
        return (dL * dL + da * da + db * db).squareRoot()
    }
}

struct OklabPalette: Sendable, Hashable {
    var colors: [OklabColor]

    var count: Int { colors.count }

    subscript(i: Int) -> OklabColor { colors[i] }

    /// Split this palette's L-channel symmetrically (Coproduct splitter).
    /// Phase-3 will use this on the GPU; keeping a CPU reference here.
    func coproductDouble(epsilon: Double = 0.02) -> OklabPalette {
        var result: [OklabColor] = []
        result.reserveCapacity(colors.count * 2)
        for c in colors {
            result.append(OklabColor(L: c.L - epsilon, a: c.a, b: c.b))
            result.append(OklabColor(L: c.L + epsilon, a: c.a, b: c.b))
        }
        return OklabPalette(colors: result)
    }
}

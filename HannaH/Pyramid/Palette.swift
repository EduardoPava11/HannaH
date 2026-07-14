import Foundation

/// A point in 4D (R, G, B, T) palette space. R, G, B are sRGB
/// components in [0, 1]; T is a normalized time coordinate in [0, 1].
/// Mirror of `Hannah.Tesseract.T4D`.
struct T4D: Sendable, Hashable {
    var r: Double
    var g: Double
    var b: Double
    var t: Double

    static let zero = T4D(r: 0, g: 0, b: 0, t: 0)

    /// Extract one axis coordinate.
    func axis(_ a: Axis) -> Double {
        switch a {
        case .r: return r
        case .g: return g
        case .b: return b
        case .t: return t
        }
    }
}

/// The four independent dimensions.
/// Mirror of `Hannah.Palette.AxisSplit.Axis`.
enum Axis: Int, Sendable, CaseIterable, Hashable {
    case r = 0
    case g = 1
    case b = 2
    case t = 3
}

/// Dual-representation palette: authoritative T4D (R, G, B, T) plus a
/// derived Oklab cache for perceptual-distance consumers. Mirror of
/// `Hannah.Palette.Palette`.
///
/// Invariant (enforced at construction, verified by parity tests):
/// `oklab[i] == t4dToOklab(t4d[i])` for every i.
struct Palette: Sendable {
    let t4d: [T4D]
    let oklab: [OklabColor]

    var count: Int { t4d.count }

    /// Smart constructor: computes and caches Oklab from T4D inputs.
    /// R, G, B are clamped to [0, 1] before the sRGB→Oklab conversion,
    /// so out-of-gamut splits don't produce NaN in the cache.
    static func make(_ t4d: [T4D]) -> Palette {
        let oklab = t4d.map { Palette.t4dToOklab($0) }
        return Palette(t4d: t4d, oklab: oklab)
    }

    /// Project a T4D sRGB+T point onto Oklab (drops T; clamps RGB).
    static func t4dToOklab(_ p: T4D) -> OklabColor {
        let rl = srgbDecode(min(max(p.r, 0), 1))
        let gl = srgbDecode(min(max(p.g, 0), 1))
        let bl = srgbDecode(min(max(p.b, 0), 1))
        return linearToOklab(r: rl, g: gl, b: bl)
    }

    // MARK: - sRGB ↔ linear ↔ Oklab helpers (matching Hannah.Oklab exactly)

    static func srgbDecode(_ c: Double) -> Double {
        c <= 0.04045 ? c / 12.92 : pow((c + 0.055) / 1.055, 2.4)
    }

    static func srgbEncode(_ c: Double) -> Double {
        let cc = min(max(c, 0), 1)
        return cc <= 0.0031308 ? 12.92 * cc : 1.055 * pow(cc, 1.0 / 2.4) - 0.055
    }

    static func linearToOklab(r: Double, g: Double, b: Double) -> OklabColor {
        let lm = 0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b
        let mm = 0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b
        let sm = 0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b
        let lc = cbrtD(lm)
        let mc = cbrtD(mm)
        let sc = cbrtD(sm)
        return OklabColor(
            L: 0.2104542553 * lc + 0.7936177850 * mc - 0.0040720468 * sc,
            a: 1.9779984951 * lc - 2.4285922050 * mc + 0.4505937099 * sc,
            b: 0.0259040371 * lc + 0.7827717662 * mc - 0.8086757660 * sc
        )
    }

    static func oklabToLinRGB(_ c: OklabColor) -> (r: Double, g: Double, b: Double) {
        let lc = c.L + 0.3963377774 * c.a + 0.2158037573 * c.b
        let mc = c.L - 0.1055613458 * c.a - 0.0638541728 * c.b
        let sc = c.L - 0.0894841775 * c.a - 1.2914855480 * c.b
        let l = lc * lc * lc
        let m = mc * mc * mc
        let s = sc * sc * sc
        return (
            r:  4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s,
            g: -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s,
            b: -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s
        )
    }

    private static func cbrtD(_ x: Double) -> Double {
        x < 0 ? -pow(-x, 1.0 / 3.0) : pow(x, 1.0 / 3.0)
    }
}

/// Mirror of `Hannah.Oklab.Oklab`. All math done in Double; convert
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

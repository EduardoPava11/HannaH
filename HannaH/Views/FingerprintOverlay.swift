import SwiftUI

/// Phase-4 scaffold: renders the 16x16 fingerprint as a grid of colored
/// cells. For now, uses the stubbed `Fingerprint.empty` so layout is
/// exercisable without the pyramid.
struct FingerprintOverlay: View {
    let fingerprint: Fingerprint

    private let side = Fingerprint.side

    var body: some View {
        Canvas { ctx, size in
            let cellW = size.width / CGFloat(side)
            let cellH = size.height / CGFloat(side)
            for y in 0..<side {
                for x in 0..<side {
                    let idx = Int(fingerprint.indices[y * side + x])
                    let color = fingerprint.palette[idx]
                    ctx.fill(
                        Path(CGRect(
                            x: CGFloat(x) * cellW,
                            y: CGFloat(y) * cellH,
                            width: cellW, height: cellH
                        )),
                        with: .color(.init(oklab: color))
                    )
                }
            }
        }
        .aspectRatio(1, contentMode: .fit)
        .frame(width: 120, height: 120)
        .overlay(
            RoundedRectangle(cornerRadius: 6)
                .strokeBorder(.white.opacity(0.6), lineWidth: 1)
        )
        .clipShape(RoundedRectangle(cornerRadius: 6))
    }
}

extension Color {
    /// Rough Oklab-to-sRGB conversion for display purposes. Not the
    /// rigorous `Hannah.Oklab.oklabToLinear` path; Phase-4 will replace
    /// this with a parity-tested helper.
    init(oklab: OklabColor) {
        let l_ = oklab.L + 0.3963377774 * oklab.a + 0.2158037573 * oklab.b
        let m_ = oklab.L - 0.1055613458 * oklab.a - 0.0638541728 * oklab.b
        let s_ = oklab.L - 0.0894841775 * oklab.a - 1.2914855480 * oklab.b
        let l = l_ * l_ * l_
        let m = m_ * m_ * m_
        let s = s_ * s_ * s_
        let r =  4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s
        let g = -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s
        let b = -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s
        self.init(
            red: Double(max(0, min(1, r))),
            green: Double(max(0, min(1, g))),
            blue: Double(max(0, min(1, b)))
        )
    }
}

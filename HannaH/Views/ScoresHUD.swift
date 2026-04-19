import SwiftUI

/// Tiny HUD showing live Birkhoff M, Order, Complexity against the
/// dyadic-palindromic-bell target. Hidden when there's no live
/// fingerprint yet.
struct ScoresHUD: View {
    let scores: Beauty.Scores

    var body: some View {
        VStack(alignment: .leading, spacing: 2) {
            labeled("M", scores.birkhoffM, fmt: "%.2f")
            labeled("O", scores.order, fmt: "%.3f")
            labeled("C", scores.complexity, fmt: "%.3f")
        }
        .font(.system(.caption2, design: .monospaced))
        .foregroundStyle(.white)
        .padding(8)
        .background(.black.opacity(0.45), in: RoundedRectangle(cornerRadius: 6))
    }

    private func labeled(_ k: String, _ v: Double, fmt: String) -> some View {
        HStack(spacing: 6) {
            Text(k).foregroundStyle(.white.opacity(0.7))
            Text(String(format: fmt, v))
        }
    }
}

import SwiftUI

/// Horizontal scroll of up to 256 color chips. Feeds from a Swift mirror
/// of `Hannah.PaletteSpine.GlobalPalette.effectivePalette`. Phase-4 wires
/// this to the live-computed palette.
struct PaletteRibbon: View {
    let palette: OklabPalette

    var body: some View {
        ScrollView(.horizontal, showsIndicators: false) {
            HStack(spacing: 2) {
                ForEach(Array(palette.colors.enumerated()), id: \.offset) { _, c in
                    Rectangle()
                        .fill(Color(oklab: c))
                        .frame(width: 12, height: 24)
                }
            }
            .padding(.horizontal, 8)
        }
        .frame(height: 32)
        .background(.black.opacity(0.35))
        .clipShape(RoundedRectangle(cornerRadius: 6))
    }
}

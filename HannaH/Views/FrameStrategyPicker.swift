import SwiftUI

/// Stage-4→5 control: picks the `FrameInference` strategy used to
/// synthesize the 62 intermediate frames between the two captured
/// endpoints.
///
/// Each option carries a one-line explanation of its math. Selecting
/// triggers `WizardState.setFrameStrategy(...)` which invalidates
/// `stage5..7` and triggers a downstream recompute.
struct FrameStrategyPicker: View {
    @Bindable var state: WizardState

    var body: some View {
        VStack(alignment: .leading, spacing: 10) {
            Text("Frame inference")
                .font(.caption.bold())
                .foregroundStyle(.secondary)
            Text("With only 2 DNGs measured, the other 62 frames are inferred. Pick the algorithm:")
                .font(.caption2)
                .foregroundStyle(.secondary)

            strategyRow(
                .nearestLerp,
                title: "Linear lerp",
                caption: "Quadrature-combined sigma. Minimum entropy."
            )
            strategyRow(
                .poissonPath,
                title: "Poisson bridge",
                caption: "Linear values, Brownian-bridge variance peaks at middle."
            )
            strategyRow(
                .spectralSynthesis,
                title: "Spectral synthesis",
                caption: "Bell-modulated cosine expansion; endpoint-preserving by Hann window."
            )
        }
        .padding()
        .background(
            RoundedRectangle(cornerRadius: 10)
                .fill(Color.black.opacity(0.25))
        )
    }

    private func strategyRow(
        _ strategy: FrameInference,
        title: String,
        caption: String
    ) -> some View {
        let selected = state.frameStrategy == strategy
        return Button(action: { state.setFrameStrategy(strategy) }) {
            HStack(alignment: .firstTextBaseline, spacing: 8) {
                Image(systemName: selected ? "largecircle.fill.circle" : "circle")
                VStack(alignment: .leading, spacing: 1) {
                    Text(title).font(.caption).bold()
                    Text(caption)
                        .font(.caption2)
                        .foregroundStyle(.secondary)
                }
                Spacer()
            }
            .contentShape(Rectangle())
        }
        .buttonStyle(.plain)
        .foregroundStyle(selected ? Color.white : Color.white.opacity(0.75))
    }
}

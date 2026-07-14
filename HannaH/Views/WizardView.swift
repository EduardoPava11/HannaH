import SwiftUI

/// Stage-by-stage GIF builder. Presents the two captured DNGs as
/// per-channel grayscale thumbnails, lets the user pick a
/// research-grounded palette selector, and emits the final GIF when
/// ready.
///
/// This screen exposes the spec's 7-stage pipeline incrementally:
///   * Stage 1 captures are displayed immediately (TwoCapturePreviewView).
///   * Stages 2-6 run on-demand when the user changes decisions; state
///     is cached on `WizardState` for reactive downstream recompute.
///   * Stage 7 (GIF emission) runs only when the user taps Emit.
///
/// Minimum viable: shows preview + selector + emit. Later screens can
/// expose calibration mode, frame strategy, histograms + frequency
/// panels.
struct WizardView: View {
    let dngA: DNGFrame
    let dngB: DNGFrame
    let deltaT: Double
    let calibrationBundle: CalibrationBundle?

    @State private var state: WizardState
    @Environment(\.dismiss) private var dismiss

    init(
        dngA: DNGFrame,
        dngB: DNGFrame,
        deltaT: Double,
        calibrationBundle: CalibrationBundle?
    ) {
        self.dngA = dngA
        self.dngB = dngB
        self.deltaT = deltaT
        self.calibrationBundle = calibrationBundle
        _state = State(initialValue: WizardState(
            config: .default,
            calibrationBundle: calibrationBundle
        ))
    }

    var body: some View {
        NavigationStack {
            ScrollView {
                VStack(alignment: .leading, spacing: 20) {
                    stageBanner(
                        number: 1,
                        title: "Captured",
                        isReady: state.hasCaptures
                    )
                    if let s1 = state.stage1 {
                        TwoCapturePreviewView(preview: s1.preview)
                    }

                    stageBanner(
                        number: 2,
                        title: "Calibrated",
                        isReady: state.isCalibrated,
                        note: state.config.calibrate == .off
                            ? "Calibration inactive (raw DN mode)"
                            : "Mode: \(state.config.calibrate)"
                    )
                    CalibrationModePicker(state: state)

                    stageBanner(
                        number: 4,
                        title: "Sampled",
                        isReady: state.hasSamples,
                        note: state.hasSamples
                            ? "Grid: \(gridSide(state))\u{00D7}\(gridSide(state))"
                            : "Waiting"
                    )

                    stageBanner(
                        number: 5,
                        title: "Features",
                        isReady: state.stage5 != nil,
                        note: state.stage5 != nil
                            ? "\(state.stage5?.numFrames ?? 0) frames · \(state.stage5?.strategy.description ?? "")"
                            : "Waiting"
                    )
                    FrameStrategyPicker(state: state)
                    if let hist = state.stage5?.histogram {
                        HistogramPanel(histogram: hist)
                    }
                    if let bank = state.stage5?.frequency {
                        FrequencyPanel(bank: bank)
                    }

                    stageBanner(
                        number: 6,
                        title: "Palette",
                        isReady: state.hasPalette,
                        note: state.hasPalette
                            ? "\(state.stage6?.palette.size ?? 0) cells"
                            : "Waiting"
                    )
                    PaletteSelectorPickerView(state: state)

                    stageBanner(
                        number: 7,
                        title: "Emit",
                        isReady: state.hasGIF
                    )
                    emitSection

                    if let err = state.lastError {
                        Text(err)
                            .font(.caption)
                            .foregroundStyle(.red)
                    }
                }
                .padding()
            }
            .navigationTitle("Build GIF")
            .navigationBarTitleDisplayMode(.inline)
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Close") { dismiss() }
                }
            }
            .task {
                state.setCaptures(dngA: dngA, dngB: dngB, deltaT: deltaT)
                state.recomputeIfReady()
            }
        }
    }

    // MARK: - Sections

    private var emitSection: some View {
        VStack(alignment: .leading, spacing: 10) {
            HStack(spacing: 10) {
                Button(action: { state.emitGIF() }) {
                    Label(state.isEmitting ? "Emitting\u{2026}" : "Emit GIF",
                          systemImage: state.isEmitting ? "hourglass" : "play.square")
                        .padding(.horizontal, 12)
                        .padding(.vertical, 8)
                }
                .buttonStyle(.borderedProminent)
                .disabled(!state.hasPalette || state.isEmitting)
                if state.isEmitting {
                    ProgressView()
                        .controlSize(.small)
                }
            }

            if let gif = state.stage7?.gifData {
                Text("GIF ready (\(gif.count) bytes)")
                    .font(.caption.monospaced())
                    .foregroundStyle(.green)
                AnimatedGIFView(data: gif)
                    .frame(maxWidth: 320, maxHeight: 320)
                    .background(Color.black)
                    .clipShape(RoundedRectangle(cornerRadius: 8))
                SaveShareBar(gifData: gif) { }
            }
        }
    }

    // MARK: - Helpers

    private func stageBanner(
        number: Int,
        title: String,
        isReady: Bool,
        note: String? = nil
    ) -> some View {
        HStack(spacing: 8) {
            Text("\(number)")
                .font(.caption.monospaced())
                .frame(width: 22, height: 22)
                .background(
                    Circle().fill(isReady ? Color.green : Color.gray.opacity(0.3))
                )
                .foregroundStyle(.white)
            VStack(alignment: .leading, spacing: 1) {
                Text(title).font(.subheadline).bold()
                if let n = note {
                    Text(n).font(.caption2).foregroundStyle(.secondary)
                }
            }
            Spacer()
        }
    }

    private func gridSide(_ s: WizardState) -> Int {
        s.config.level.s
    }
}

/// Simple three-way picker for the calibration mode, committing via
/// `WizardState.setCalibration`.
private struct CalibrationModePicker: View {
    @Bindable var state: WizardState

    var body: some View {
        HStack(spacing: 6) {
            modeButton(.off, label: "Off")
            modeButton(.normalize, label: "Normalize")
            modeButton(.normalizeAndCondition, label: "Normalize + Anscombe")
        }
        if state.config.calibrate != .off && state.calibrationBundle == nil {
            Text("Run the calibration wizard first \u{2014} this mode needs a bundle.")
                .font(.caption)
                .foregroundStyle(.orange)
        }
    }

    private func modeButton(_ mode: CalibrationMode, label: String) -> some View {
        let selected = state.config.calibrate == mode
        return Button(label) {
            state.setCalibration(mode: mode)
        }
        .buttonStyle(.bordered)
        .tint(selected ? .blue : .gray)
        .font(.caption)
    }
}

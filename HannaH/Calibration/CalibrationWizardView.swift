import SwiftUI

/// Guides the user through the per-device calibration flow. Prompts
/// them to cover / uncover the lens between dark and flat captures,
/// then drives `CalibrationSession` through both bursts, the PTC
/// regression, and the JSON save. On success the caller receives the
/// saved bundle URL through `onFinish`.
struct CalibrationWizardView: View {
    let capture: CaptureController
    let onFinish: (URL?) -> Void

    @Environment(\.dismiss) private var dismiss
    @State private var session: CalibrationSession?

    var body: some View {
        NavigationStack {
            Group {
                if let session {
                    runningView(session)
                } else {
                    welcomeView
                }
            }
            .padding()
            .navigationTitle("Calibrate")
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Cancel") { dismiss() }
                }
            }
        }
    }

    @ViewBuilder private var welcomeView: some View {
        VStack(alignment: .leading, spacing: 16) {
            Text("Calibration measures your iPhone's sensor so HannaH can use real per-ISO gain and per-channel noise instead of hardcoded defaults. It takes about a minute.")
                .font(.body)
            Text("You'll be prompted twice:")
                .font(.headline)
            Text("• First, cover the lens fully (dark frames).")
            Text("• Then uncover and aim at a uniform bright surface (flat frames).")
            Text("The wizard bursts 32 frames per (ISO, exposure) cell. Keep the phone still.")
                .font(.footnote).foregroundStyle(.secondary)

            Spacer()

            Button {
                let s = CalibrationSession(capture: capture)
                session = s
                Task { await s.run() }
            } label: {
                Text("Start").frame(maxWidth: .infinity)
            }
            .buttonStyle(.borderedProminent)
        }
    }

    @ViewBuilder private func runningView(_ session: CalibrationSession) -> some View {
        VStack(spacing: 18) {
            switch session.phase {
            case .waitingForDarkConfirm:
                confirmCard(
                    icon: "square.fill",
                    tint: .black,
                    title: "Cover the lens",
                    body: "Put your finger or lens cap over the rear camera. We need complete darkness for baseline-noise measurements.",
                    action: { session.confirmReady() },
                    buttonLabel: "Start dark capture"
                )

            case .waitingForFlatConfirm:
                confirmCard(
                    icon: "sun.max.fill",
                    tint: .yellow,
                    title: "Aim at a uniform bright surface",
                    body: "Uncover the camera and point it at a plain white wall or diffused light. Fill the frame with a single tone.",
                    action: { session.confirmReady() },
                    buttonLabel: "Start flat capture"
                )

            case .capturingDark, .capturingFlat, .estimating, .idle:
                ProgressView(value: session.progress).progressViewStyle(.linear)
                phaseLabel(for: session.phase)
                    .font(.system(.body, design: .monospaced))
                    .multilineTextAlignment(.center)

            case .done(let url):
                VStack(spacing: 10) {
                    Image(systemName: "checkmark.seal.fill")
                        .font(.system(size: 60)).foregroundStyle(.green)
                    Text("Calibration saved.")
                    if let url {
                        Text(url.lastPathComponent)
                            .font(.caption).foregroundStyle(.secondary)
                    }
                }
                Button("Done") {
                    onFinish(url)
                    dismiss()
                }
                .buttonStyle(.borderedProminent)

            case .failed(let message):
                VStack(spacing: 10) {
                    Image(systemName: "xmark.seal.fill")
                        .font(.system(size: 60)).foregroundStyle(.red)
                    Text("Calibration failed")
                    Text(message).font(.caption).foregroundStyle(.secondary)
                        .multilineTextAlignment(.center)
                }
                Button("Close") {
                    onFinish(nil)
                    dismiss()
                }
            }
        }
    }

    @ViewBuilder private func confirmCard(
        icon: String, tint: Color, title: String, body: String,
        action: @escaping () -> Void, buttonLabel: String
    ) -> some View {
        VStack(spacing: 14) {
            Image(systemName: icon)
                .font(.system(size: 64)).foregroundStyle(tint)
            Text(title).font(.title2).bold()
            Text(body)
                .multilineTextAlignment(.center)
                .foregroundStyle(.secondary)
            Spacer().frame(height: 8)
            Button(buttonLabel, action: action)
                .buttonStyle(.borderedProminent)
        }
    }

    private func phaseLabel(for phase: CalibrationSession.Phase) -> Text {
        switch phase {
        case .idle:
            return Text("Preparing…")
        case .waitingForDarkConfirm, .waitingForFlatConfirm:
            return Text("")
        case .capturingDark(let iso, let c, let t):
            return Text("Dark · ISO \(iso) · \(c)/\(t)")
        case .capturingFlat(let iso, let e, let c, let t):
            let exposureMs = Int((CalibrationSession.flatExposuresSec[e] * 1000).rounded())
            return Text("Flat · ISO \(iso) · \(exposureMs)ms · \(c)/\(t)")
        case .estimating:
            return Text("Fitting PTC + Beta posteriors…")
        case .done:
            return Text("")
        case .failed:
            return Text("")
        }
    }
}

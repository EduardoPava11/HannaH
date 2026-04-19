import SwiftUI

struct ContentView: View {
    @Environment(AppEnvironment.self) private var env
    @State private var previewEngine: PreviewEngine?
    @State private var pyramidEngine: PyramidEngine?
    @State private var isCapturing = false

    var body: some View {
        ZStack {
            Color.black.ignoresSafeArea()

            if let previewEngine {
                CameraPreview(engine: previewEngine)
                    .aspectRatio(1, contentMode: .fit)
                    .padding(.horizontal, 12)
            }

            VStack {
                HStack(alignment: .top) {
                    if let scores = env.liveScores {
                        ScoresHUD(scores: scores)
                            .padding(.top, 40)
                            .padding(.leading, 16)
                    }
                    Spacer()
                    if env.showFingerprintOverlay {
                        FingerprintOverlay(fingerprint: env.liveFingerprint ?? .empty)
                            .padding(.top, 40)
                            .padding(.trailing, 16)
                    }
                }
                Spacer()
                if env.showPaletteRibbon {
                    PaletteRibbon(
                        palette: env.liveFingerprint?.palette
                            ?? OklabPalette(colors: Array(repeating: .zero, count: 64))
                    )
                    .padding(.horizontal, 12)
                }
                CaptureControls(onCapture: { capture() })
                    .padding(.bottom, 24)
            }
        }
        .task {
            await startSession()
        }
        .onChange(of: env.cameraConfig) { _, newValue in
            Task { await env.cameraManager.switchTo(newValue) }
        }
    }

    private func startSession() async {
        previewEngine = PreviewEngine(metal: env.metal)
        pyramidEngine = PyramidEngine(metal: env.metal)
        await env.cameraManager.start(with: env.cameraConfig)

        // Preview pump @30fps
        Task.detached { [env] in
            while !Task.isCancelled {
                if let frame = await env.cameraManager.ringActor.latestFrame() {
                    await MainActor.run {
                        previewEngine?.present(frame.buffer)
                    }
                }
                try? await Task.sleep(for: .milliseconds(33))
            }
        }

        // Pyramid pump @5fps (Phase 3: live fingerprint update)
        Task.detached { [env] in
            while !Task.isCancelled {
                if
                    let frame = await env.cameraManager.ringActor.latestFrame(),
                    await MainActor.run(body: { pyramidEngine }) != nil
                {
                    let result = await MainActor.run { () -> PyramidEngine.Result? in
                        pyramidEngine?.run(on: frame.buffer)
                    }
                    if let result {
                        await MainActor.run {
                            let fp = Fingerprint(
                                indices: result.indices,
                                palette: result.palette
                            )
                            env.liveFingerprint = fp
                            env.liveScores = Beauty.scores(
                                target: env.targetBell, fingerprint: fp
                            )
                        }
                    }
                }
                try? await Task.sleep(for: .milliseconds(200))
            }
        }
    }

    private func capture() {
        guard !isCapturing else { return }
        isCapturing = true
        Task {
            if let snap = await env.cameraManager.takeSnapshot() {
                env.capturedSnapshot = snap
            } else {
                env.lastError = "Ring buffer not yet full."
            }
            await env.cameraManager.resumeRing()
            isCapturing = false
        }
    }
}

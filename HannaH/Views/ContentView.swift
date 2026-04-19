import SwiftUI

struct ContentView: View {
    @Environment(AppEnvironment.self) private var env
    @State private var previewEngine: PreviewEngine?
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
                    Spacer()
                    if env.showFingerprintOverlay {
                        FingerprintOverlay(fingerprint: .empty)
                            .padding(.top, 40)
                            .padding(.trailing, 16)
                    }
                }
                Spacer()
                if env.showPaletteRibbon {
                    PaletteRibbon(palette: OklabPalette(
                        colors: Array(repeating: .zero, count: 256)))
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
        await env.cameraManager.start(with: env.cameraConfig)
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

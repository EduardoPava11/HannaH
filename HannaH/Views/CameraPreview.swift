import MetalKit
import SwiftUI

/// SwiftUI wrapper around an MTKView that renders the current camera frame
/// through `PreviewEngine`. The view is square (1:1) to match the 1024^2
/// crop target.
struct CameraPreview: UIViewRepresentable {
    let engine: PreviewEngine

    func makeCoordinator() -> Coordinator {
        Coordinator(engine: engine)
    }

    func makeUIView(context: Context) -> MTKView {
        let view = MTKView(frame: .zero, device: engine.metal.device)
        view.framebufferOnly = true
        view.colorPixelFormat = .bgra8Unorm
        view.isPaused = false
        view.enableSetNeedsDisplay = false
        view.preferredFramesPerSecond = 30
        view.contentMode = .scaleAspectFit
        view.delegate = context.coordinator
        return view
    }

    func updateUIView(_ uiView: MTKView, context: Context) {
        // Nothing reactive yet; engine.lastBuffer is pushed from the
        // camera manager each frame.
    }

    @MainActor
    final class Coordinator: NSObject, MTKViewDelegate {
        let engine: PreviewEngine

        init(engine: PreviewEngine) {
            self.engine = engine
        }

        func mtkView(_ view: MTKView, drawableSizeWillChange size: CGSize) {}

        func draw(in view: MTKView) {
            engine.draw(in: view)
        }
    }
}

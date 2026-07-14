@preconcurrency import AVFoundation
import SwiftUI
import UIKit

/// SwiftUI wrapper around `AVCaptureVideoPreviewLayer`. Binds directly
/// to a running `AVCaptureSession`, so frames render as soon as the
/// session starts — no Metal context, no frame copying.
///
/// The session is passed in by reference; this view doesn't own it.
struct CameraPreview: UIViewRepresentable {
    let session: AVCaptureSession

    func makeUIView(context: Context) -> PreviewContainer {
        let view = PreviewContainer()
        view.previewLayer.session = session
        view.previewLayer.videoGravity = .resizeAspectFill
        return view
    }

    func updateUIView(_ uiView: PreviewContainer, context: Context) {
        if uiView.previewLayer.session !== session {
            uiView.previewLayer.session = session
        }
    }

    /// Layer-backed UIView so the preview layer fills the bounds on
    /// layout. AVCaptureVideoPreviewLayer must be the view's backing
    /// layer for correct sizing with a single layer in the tree.
    final class PreviewContainer: UIView {
        override class var layerClass: AnyClass {
            AVCaptureVideoPreviewLayer.self
        }
        var previewLayer: AVCaptureVideoPreviewLayer {
            layer as! AVCaptureVideoPreviewLayer
        }
    }
}

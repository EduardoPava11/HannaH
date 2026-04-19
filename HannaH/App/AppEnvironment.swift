import Foundation
import Observation

@Observable
@MainActor
final class AppEnvironment {
    var cameraConfig: CameraConfig = .rearRGB
    var showFingerprintOverlay: Bool = false
    var showPaletteRibbon: Bool = false
    var capturedSnapshot: CaptureSnapshot?
    var liveFingerprint: Fingerprint?
    var lastError: String?

    let cameraManager: CameraManager
    let metal: MetalContext

    init() {
        let metal = MetalContext.make()
        self.metal = metal
        self.cameraManager = CameraManager(metal: metal)
    }
}

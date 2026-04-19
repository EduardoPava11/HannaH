import AVFoundation

enum CameraConfig: String, CaseIterable, Sendable, Codable {
    case rearRGB       // .builtInWideAngleCamera, 1024^2 square crop
    case frontRGBD     // .builtInTrueDepthCamera, 1024^2 + depth float16

    var label: String {
        switch self {
        case .rearRGB:   return "Rear"
        case .frontRGBD: return "Front + Depth"
        }
    }

    var position: AVCaptureDevice.Position {
        switch self {
        case .rearRGB:   return .back
        case .frontRGBD: return .front
        }
    }

    var deviceType: AVCaptureDevice.DeviceType {
        switch self {
        case .rearRGB:   return .builtInWideAngleCamera
        case .frontRGBD: return .builtInTrueDepthCamera
        }
    }

    var wantsDepth: Bool {
        self == .frontRGBD
    }
}

// Target capture dimensions — same for both configs.
enum CaptureTarget {
    static let side: Int = 1024
    static let fps: Int = 20
    static let ringSize: Int = 64
}

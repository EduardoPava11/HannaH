import CoreMedia
import CoreVideo
import Foundation

/// Immutable bundle of 64 frames captured from the live ring buffer.
/// Holds strong references so the underlying CVPixelBuffers survive after
/// the ring resumes writing. `CVPixelBuffer` is thread-safe for reads once
/// frozen here (no mutation after construction); we mark @unchecked so
/// Swift 6 strict concurrency permits sharing across isolation domains.
struct CaptureSnapshot: @unchecked Sendable, Identifiable {
    let id: UUID
    let frames: [CVPixelBuffer]
    let timestamps: [CMTime]
    let config: CameraConfig
    let capturedAt: Date

    var count: Int { frames.count }
}

extension CaptureSnapshot {
    init(
        frames: [CVPixelBuffer],
        timestamps: [CMTime],
        config: CameraConfig
    ) {
        self.id = UUID()
        self.frames = frames
        self.timestamps = timestamps
        self.config = config
        self.capturedAt = Date()
    }
}

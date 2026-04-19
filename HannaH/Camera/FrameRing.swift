import CoreMedia
import CoreVideo
import Foundation

/// Wrapper that crosses actor isolation safely. CVPixelBuffer is
/// thread-safe for reads; we mark this unchecked to silence Swift 6
/// strict-concurrency warnings about CVBuffer's missing Sendable.
struct SendableFrame: @unchecked Sendable {
    let buffer: CVPixelBuffer
    let timestamp: CMTime
}

/// Always-on ring buffer of 64 CVPixelBuffers. Writes from the camera
/// delegate queue; reads from the render queue by holding a snapshot.
actor FrameRing {
    private var frames: [CVPixelBuffer?] = Array(repeating: nil, count: CaptureTarget.ringSize)
    private var timestamps: [CMTime] = Array(repeating: .zero, count: CaptureTarget.ringSize)
    private var writeIndex: Int = 0
    private(set) var config: CameraConfig
    private(set) var paused: Bool = false

    init(config: CameraConfig) {
        self.config = config
    }

    func setConfig(_ c: CameraConfig) {
        config = c
        clear()
    }

    func clear() {
        frames = Array(repeating: nil, count: CaptureTarget.ringSize)
        timestamps = Array(repeating: .zero, count: CaptureTarget.ringSize)
        writeIndex = 0
    }

    func push(_ buffer: CVPixelBuffer, timestamp: CMTime) {
        guard !paused else { return }
        let i = writeIndex % CaptureTarget.ringSize
        frames[i] = buffer
        timestamps[i] = timestamp
        writeIndex = writeIndex &+ 1
    }

    /// Freeze the ring and return the most recent 64 frames in temporal
    /// order (oldest first). Returns nil if we don't yet have a full ring.
    func snapshot() -> CaptureSnapshot? {
        paused = true
        guard writeIndex >= CaptureTarget.ringSize else {
            paused = false
            return nil
        }
        let n = CaptureTarget.ringSize
        let start = writeIndex % n
        var ordered: [CVPixelBuffer] = []
        var ts: [CMTime] = []
        ordered.reserveCapacity(n)
        ts.reserveCapacity(n)
        for k in 0..<n {
            let idx = (start + k) % n
            guard let frame = frames[idx] else {
                paused = false
                return nil
            }
            ordered.append(frame)
            ts.append(timestamps[idx])
        }
        return CaptureSnapshot(frames: ordered, timestamps: ts, config: config)
    }

    func resume() {
        paused = false
    }

    var isFull: Bool {
        writeIndex >= CaptureTarget.ringSize
    }

    /// The most recently pushed frame (for live preview). Returns nil
    /// until the first write has landed.
    func latestFrame() -> SendableFrame? {
        guard writeIndex > 0 else { return nil }
        let last = (writeIndex - 1) % CaptureTarget.ringSize
        guard let buf = frames[last] else { return nil }
        return SendableFrame(buffer: buf, timestamp: timestamps[last])
    }
}

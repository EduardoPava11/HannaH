import AVFoundation
import CoreMedia
import CoreVideo
import Foundation

/// Owns the AVCaptureSession. Not a SwiftUI @Observable itself (it is an
/// actor); surface its state through AppEnvironment and AsyncStreams.
actor CameraManager: NSObject {
    private let session = AVCaptureSession()
    private var videoOutput: AVCaptureVideoDataOutput?
    private var depthOutput: AVCaptureDepthDataOutput?
    private let videoQueue = DispatchQueue(
        label: "com.hannah.camera.video",
        qos: .userInteractive
    )

    // `ring` is itself an actor (thread-safe). We mark the reference
    // nonisolated(unsafe) so the AVFoundation delegate callback (which is
    // nonisolated) can enqueue work without hopping through this actor.
    private nonisolated(unsafe) let ring: FrameRing
    private let metal: MetalContext
    private(set) var currentConfig: CameraConfig = .rearRGB
    private(set) var isRunning: Bool = false

    init(metal: MetalContext) {
        self.metal = metal
        self.ring = FrameRing(config: .rearRGB)
        super.init()
    }

    func start(with config: CameraConfig) async {
        await requestAuthorizationIfNeeded()
        await configureSession(for: config)
        guard !isRunning else { return }
        session.startRunning()
        isRunning = true
    }

    func stop() {
        guard isRunning else { return }
        session.stopRunning()
        isRunning = false
    }

    func switchTo(_ config: CameraConfig) async {
        guard config != currentConfig else { return }
        session.stopRunning()
        await ring.setConfig(config)
        await configureSession(for: config)
        session.startRunning()
    }

    /// Take the most recent 64 frames as an immutable snapshot.
    func takeSnapshot() async -> CaptureSnapshot? {
        await ring.snapshot()
    }

    func resumeRing() async {
        await ring.resume()
    }

    var ringActor: FrameRing { ring }

    // MARK: - Session configuration

    private func requestAuthorizationIfNeeded() async {
        let status = AVCaptureDevice.authorizationStatus(for: .video)
        if status == .notDetermined {
            _ = await AVCaptureDevice.requestAccess(for: .video)
        }
    }

    private func configureSession(for config: CameraConfig) async {
        session.beginConfiguration()
        defer { session.commitConfiguration() }

        session.inputs.forEach(session.removeInput)
        session.outputs.forEach(session.removeOutput)
        session.sessionPreset = .inputPriority

        guard let device = AVCaptureDevice.default(
            config.deviceType, for: .video, position: config.position
        ) else {
            print("HannaH: camera not available for \(config)")
            return
        }

        do {
            try device.lockForConfiguration()
            if let format = pickFormat(from: device, minSide: CaptureTarget.side,
                                       fps: CaptureTarget.fps) {
                device.activeFormat = format
            }
            let frameDuration = CMTime(value: 1, timescale: Int32(CaptureTarget.fps))
            device.activeVideoMinFrameDuration = frameDuration
            device.activeVideoMaxFrameDuration = frameDuration
            device.unlockForConfiguration()
        } catch {
            print("HannaH: lockForConfiguration failed: \(error)")
        }

        do {
            let input = try AVCaptureDeviceInput(device: device)
            if session.canAddInput(input) { session.addInput(input) }
        } catch {
            print("HannaH: addInput failed: \(error)")
            return
        }

        let output = AVCaptureVideoDataOutput()
        output.videoSettings = [
            kCVPixelBufferPixelFormatTypeKey as String:
                kCVPixelFormatType_420YpCbCr8BiPlanarFullRange,
        ]
        output.alwaysDiscardsLateVideoFrames = true
        output.setSampleBufferDelegate(self, queue: videoQueue)
        if session.canAddOutput(output) { session.addOutput(output) }
        self.videoOutput = output
        currentConfig = config

        if config.wantsDepth {
            let depth = AVCaptureDepthDataOutput()
            depth.isFilteringEnabled = true
            if session.canAddOutput(depth) { session.addOutput(depth) }
            self.depthOutput = depth
        } else {
            self.depthOutput = nil
        }
    }

    private nonisolated func pickFormat(
        from device: AVCaptureDevice, minSide: Int, fps: Int
    ) -> AVCaptureDevice.Format? {
        device.formats.first { format in
            let dims = CMVideoFormatDescriptionGetDimensions(format.formatDescription)
            let side = min(Int(dims.width), Int(dims.height))
            guard side >= minSide else { return false }
            return format.videoSupportedFrameRateRanges.contains {
                $0.minFrameRate <= Double(fps) && Double(fps) <= $0.maxFrameRate
            }
        }
    }
}

// MARK: - Sample-buffer delegate

extension CameraManager: AVCaptureVideoDataOutputSampleBufferDelegate {
    nonisolated func captureOutput(
        _ output: AVCaptureOutput,
        didOutput sampleBuffer: CMSampleBuffer,
        from connection: AVCaptureConnection
    ) {
        guard let pixelBuffer = CMSampleBufferGetImageBuffer(sampleBuffer) else { return }
        let ts = CMSampleBufferGetPresentationTimeStamp(sampleBuffer)
        let frame = SendableFrame(buffer: pixelBuffer, timestamp: ts)
        let target = self.ring
        Task {
            await target.push(frame.buffer, timestamp: frame.timestamp)
        }
    }
}

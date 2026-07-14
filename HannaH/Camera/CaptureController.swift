@preconcurrency import AVFoundation
import CoreVideo
import Foundation

/// Owns the `AVCaptureSession` + `AVCapturePhotoOutput` and captures
/// a pair of plain-Bayer RAW DNGs in quick succession for the pipeline.
///
/// Usage: `await CaptureController().capturePair()` returns
/// `(DNGFrame, DNGFrame, deltaT)` where deltaT is the measured
/// inter-shot duration in seconds.
///
/// **Plain Bayer only** (`kCVPixelFormatType_14Bayer_*`). No ProRAW,
/// no Apple ISP fallback — per `feedback_hannah_no_apple_isp`. If the
/// device doesn't expose plain Bayer with ProRAW disabled, `configure()`
/// throws `CaptureError.rawNotAvailable`.
///
/// Requires `NSCameraUsageDescription` in Info.plist.
actor CaptureController {

    enum CaptureError: Error, LocalizedError {
        case permissionDenied
        case noCaptureDevice
        case rawNotAvailable
        case sessionStartFailed
        case dngConversionFailed
        case delegateMissingData
        case nonMonotonicTimestamps(Double)
        case binnedOutputRefused(megapixels: Double)

        var errorDescription: String? {
            switch self {
            case .permissionDenied:
                return "Camera access is required."
            case .noCaptureDevice:
                return "No back-facing camera found on this device."
            case .rawNotAvailable:
                return "This device doesn't expose raw Bayer sensor data. HannaH cannot run here."
            case .sessionStartFailed:
                return "Couldn't start the camera session."
            case .dngConversionFailed:
                return "Couldn't read sensor data from the capture."
            case .delegateMissingData:
                return "Capture completed without producing data."
            case .nonMonotonicTimestamps(let dt):
                return "Capture timestamps are non-monotonic (ΔT = \(dt)s). Retake the shot."
            case .binnedOutputRefused(let mp):
                return String(format:
                    "This camera format delivers sensor-binned output (~%.1f MP). Binned photosites bias Poisson photon counts; set allowBinned = true to proceed anyway.",
                    mp)
            }
        }
    }

    /// Sensor format thresholds for binning detection. Anything below
    /// `binnedThresholdMP` at `configure()` time throws unless the
    /// caller opts in to `allowBinned`. Chosen conservatively to
    /// accept native 48MP (≈ 48) and reject typical binned 12MP
    /// (≈ 12). iPhone 16 Pro native photosites land at ~48MP; legacy
    /// 12MP cameras would need `allowBinned = true`.
    private static let binnedThresholdMP: Double = 20

    /// Walk the device's formats and pick a non-binned one that
    /// advertises a `supportedMaxPhotoDimensions` entry exceeding
    /// `targetMP` megapixels — that's what gives us 48 MP Bayer RAW
    /// on iPhone 17 Pro. Returns `nil` if nothing qualifies.
    ///
    /// Preference order:
    ///   1. Largest entry in `supportedMaxPhotoDimensions`.
    ///   2. Ties broken by highest `maxExposureDuration`.
    private static func nativeResolutionFormat(
        for device: AVCaptureDevice,
        targetMP: Double
    ) -> AVCaptureDevice.Format? {
        func bestDims(_ format: AVCaptureDevice.Format) -> CMVideoDimensions? {
            // `supportedMaxPhotoDimensions` was added in iOS 16 and
            // replaces `highResolutionStillImageDimensions` for
            // 48 MP-class sensors.
            format.supportedMaxPhotoDimensions.max { a, b in
                Double(a.width) * Double(a.height) <
                    Double(b.width) * Double(b.height)
            }
        }
        let candidates = device.formats.filter { format in
            guard let d = bestDims(format) else { return false }
            let mp = Double(d.width) * Double(d.height) / 1_000_000
            return mp >= targetMP
        }
        return candidates.max { a, b in
            let mpA = bestDims(a).map { Double($0.width) * Double($0.height) } ?? 0
            let mpB = bestDims(b).map { Double($0.width) * Double($0.height) } ?? 0
            if mpA != mpB { return mpA < mpB }
            return CMTimeGetSeconds(a.maxExposureDuration)
                 < CMTimeGetSeconds(b.maxExposureDuration)
        }
    }

    /// Largest entry across every format's `supportedMaxPhotoDimensions`.
    /// Used to pin `photoOutput.maxPhotoDimensions` before the session
    /// is committed. Returns `nil` if the device has no
    /// `supportedMaxPhotoDimensions` entries at all.
    private static func largestSupportedPhotoDimensions(
        for device: AVCaptureDevice
    ) -> CMVideoDimensions? {
        var best: CMVideoDimensions?
        for format in device.formats {
            for d in format.supportedMaxPhotoDimensions {
                let area = Double(d.width) * Double(d.height)
                let bestArea = best.map {
                    Double($0.width) * Double($0.height)
                } ?? 0
                if area > bestArea {
                    best = d
                }
            }
        }
        return best
    }

    /// Session is exposed to the SwiftUI preview layer. AVCaptureSession
    /// is thread-safe for reference sharing; mutation still happens on
    /// the actor under `configure()`.
    nonisolated let session = AVCaptureSession()

    private let photoOutput = AVCapturePhotoOutput()
    private var device: AVCaptureDevice?
    private var rawPixelFormat: OSType?
    private var didConfigure = false

    /// Request permission and configure the session. Idempotent.
    ///
    /// `allowBinned` opts in to accepting sensor-binned delivery
    /// (Phase 4 — concern #6). When `false` and the selected active
    /// format's still-image dimensions are below
    /// `binnedThresholdMP`, throws `CaptureError.binnedOutputRefused`.
    func configure(allowBinned: Bool = false) async throws {
        if didConfigure { return }

        // Permission.
        let status = AVCaptureDevice.authorizationStatus(for: .video)
        switch status {
        case .authorized:
            break
        case .notDetermined:
            let granted = await AVCaptureDevice.requestAccess(for: .video)
            guard granted else { throw CaptureError.permissionDenied }
        default:
            throw CaptureError.permissionDenied
        }

        // Device — back wide is the canonical target.
        guard let dev = AVCaptureDevice.default(
            .builtInWideAngleCamera, for: .video, position: .back
        ) else {
            throw CaptureError.noCaptureDevice
        }
        self.device = dev

        // Session + input.
        //
        // `.photo` is REQUIRED for RAW capture — under any other preset
        // (including `.inputPriority`) `availableRawPhotoPixelFormatTypes`
        // is empty. The preset gates RAW; the device's `activeFormat`
        // (set AFTER commit, below) gates the sensor mode.
        session.beginConfiguration()
        session.sessionPreset = .photo
        let input = try AVCaptureDeviceInput(device: dev)
        guard session.canAddInput(input) else {
            throw CaptureError.sessionStartFailed
        }
        session.addInput(input)

        // Photo output with RAW enabled, no ProRAW.
        guard session.canAddOutput(photoOutput) else {
            throw CaptureError.sessionStartFailed
        }
        session.addOutput(photoOutput)
        photoOutput.isAppleProRAWEnabled = false

        // `maxPhotoDimensions` replaces the iOS 16-deprecated
        // `isHighResolutionCaptureEnabled`. Pinning it to the device's
        // largest `supportedMaxPhotoDimensions` lets the output emit
        // native-resolution (48 MP on iPhone 17 Pro) Bayer RAW.
        if let maxDims = Self.largestSupportedPhotoDimensions(for: dev) {
            photoOutput.maxPhotoDimensions = maxDims
        }

        session.commitConfiguration()

        // AFTER commit, pin an activeFormat that offers the chosen
        // max photo dimensions. Must be done under lock, and only
        // after addInput (which can reset activeFormat).
        do {
            try dev.lockForConfiguration()
            if let native = Self.nativeResolutionFormat(for: dev,
                                                        targetMP: Self.binnedThresholdMP) {
                dev.activeFormat = native
            }
            dev.unlockForConfiguration()
        } catch {
            // Best-effort; leave activeFormat as-is if we can't lock.
        }

        session.startRunning()

        // Any throw from here on must fully tear the session down
        // before re-raising, or iOS 26 will emit Fig err=-17281 log
        // noise on the next configure attempt (per Apple Developer
        // Forums 810894 / 808479).
        do {
            // Plain Bayer RAW only — hard rule per
            // feedback_hannah_no_apple_isp. `availableRawPhotoPixelFormatTypes`
            // depends on both the `.photo` preset AND the active
            // format; re-query AFTER setting activeFormat. Filter via
            // the iOS 14+ class method so we pick up every current and
            // future Bayer OSType (the manual kCVPixelFormatType_14Bayer_*
            // list ages).
            let rawFormats = photoOutput.availableRawPhotoPixelFormatTypes
            guard let bayer = rawFormats.first(where: {
                AVCapturePhotoOutput.isBayerRAWPixelFormat($0)
            }) else {
                throw CaptureError.rawNotAvailable
            }
            self.rawPixelFormat = bayer

            // Phase-4 binning gate (concern #6). After our activeFormat
            // selection this should pass on iPhone 15/16/17 Pro; on
            // older 12 MP cameras the user must opt in via `allowBinned`.
            let activeDims = dev.activeFormat.highResolutionStillImageDimensions
            let megapixels = Double(activeDims.width) * Double(activeDims.height) / 1_000_000
            if !allowBinned && megapixels < Self.binnedThresholdMP {
                throw CaptureError.binnedOutputRefused(megapixels: megapixels)
            }
        } catch {
            rollbackSession()
            throw error
        }
        didConfigure = true
    }

    /// Fully tear down session state so a subsequent `configure(...)`
    /// call starts from a clean slate. Idempotent: safe to call when
    /// nothing is configured yet.
    ///
    /// iOS 26's `FigCaptureSourceRemote` emits err=-17281 console
    /// noise when a stale session lingers across configure cycles;
    /// this helper keeps that surface clean so any remaining Fig
    /// logs are pure framework chatter, not ours.
    private func rollbackSession() {
        if session.isRunning { session.stopRunning() }
        session.beginConfiguration()
        for input in session.inputs   { session.removeInput(input)  }
        for output in session.outputs { session.removeOutput(output) }
        session.commitConfiguration()
        self.device = nil
        self.rawPixelFormat = nil
    }

    /// Warnings accumulated during the last `capturePair` (which
    /// fields fell back to hardcoded defaults). Cleared at the start
    /// of each capture. UI reads this to show a "uncalibrated" banner.
    private(set) var warnings = DNGFrame.CaptureWarnings()

    /// Capture DNG A, then DNG B as quickly as iOS will let us. Returns
    /// `DNGFrame` for both plus the measured deltaT (seconds between
    /// presentation timestamps).
    ///
    /// Throws `CaptureError.nonMonotonicTimestamps` if the second
    /// timestamp is not strictly after the first (previously silently
    /// clamped to 0.01s). The true ΔT is physics input to the pipeline
    /// (per-pixel T estimation, frame interpolation step size); a
    /// fabricated floor would mislead any NN trained on the data.
    ///
    /// `calibration`, when supplied, drives the Phase-3 lookup chain
    /// in `DNGFrame.from(rawPhoto:)`: DNG metadata first, bundle
    /// second, hardcoded fallback last. Any still-defaulted field is
    /// reported via `self.warnings`.
    func capturePair(
        calibration: CalibrationBundle? = nil,
        allowBinned: Bool = false
    ) async throws -> (DNGFrame, DNGFrame, Double) {
        try await configure(allowBinned: allowBinned)

        warnings = DNGFrame.CaptureWarnings()
        let (frameA, tsA) = try await captureOne(calibration: calibration)
        let (frameB, tsB) = try await captureOne(calibration: calibration)
        let deltaT = tsB.seconds - tsA.seconds
        guard deltaT > 0 else {
            throw CaptureError.nonMonotonicTimestamps(deltaT)
        }
        return (frameA, frameB, deltaT)
    }

    /// Capture one RAW photo. Returns an in-memory `DNGFrame` built
    /// from the photo's `pixelBuffer` (raw Bayer samples) plus metadata,
    /// along with the capture's presentation timestamp.
    ///
    /// Does NOT serialize or parse DNG bytes — iPhone-written DNGs use
    /// lossless JPEG compression our parser can't read. See
    /// `DNGFrame+Capture.swift`. `calibration` is threaded through to
    /// `DNGFrame.from(rawPhoto:)` so calibrated values win over
    /// hardcoded defaults.
    private func captureOne(
        calibration: CalibrationBundle? = nil
    ) async throws -> (DNGFrame, CMTime) {
        guard let rawFormat = rawPixelFormat else {
            throw CaptureError.rawNotAvailable
        }
        return try await withCheckedThrowingContinuation { (cont: CheckedContinuation<(DNGFrame, CMTime), Error>) in
            let settings = AVCapturePhotoSettings(rawPixelFormatType: rawFormat)
            // iOS 16+: per-shot `maxPhotoDimensions` must match the
            // output's configured max (set in `configure()`) or the
            // delivered photo caps at the session's default (binned) size.
            settings.maxPhotoDimensions = photoOutput.maxPhotoDimensions
            // photoQualityPrioritization is unsupported for RAW captures.
            let delegate = SinglePhotoDelegate { [weak self] result in
                // Release the retained delegate once the capture ends
                // (success OR failure); drops the per-shot leak.
                if let d = result.delegate, let self = self {
                    Task {
                        // Merge per-shot warnings into the actor state
                        // so the UI can read them after capturePair.
                        await self.accumulateWarnings(d.capturedWarnings)
                        await self.releaseDelegate(d)
                    }
                }
                cont.resume(with: result.outcome)
            }
            delegate.calibration = calibration
            Task { await self.retainDelegate(delegate) }
            self.photoOutput.capturePhoto(with: settings, delegate: delegate)
        }
    }

    fileprivate func accumulateWarnings(_ new: DNGFrame.CaptureWarnings) {
        warnings = DNGFrame.CaptureWarnings(
            usedDefaultBlackLevel:   warnings.usedDefaultBlackLevel   || new.usedDefaultBlackLevel,
            usedDefaultWhiteLevel:   warnings.usedDefaultWhiteLevel   || new.usedDefaultWhiteLevel,
            usedDefaultAnalogGain:   warnings.usedDefaultAnalogGain   || new.usedDefaultAnalogGain,
            usedDefaultNoiseProfile: warnings.usedDefaultNoiseProfile || new.usedDefaultNoiseProfile
        )
    }

    // Delegates must outlive the capturePhoto call but not the actor.
    private var activeDelegates: [SinglePhotoDelegate] = []

    private func retainDelegate(_ d: SinglePhotoDelegate) {
        activeDelegates.append(d)
    }

    fileprivate func releaseDelegate(_ d: SinglePhotoDelegate) {
        activeDelegates.removeAll { $0 === d }
    }

    /// Current device ISO, or `nil` if the session isn't running.
    func currentISO() -> Float? {
        device?.iso
    }

    /// Current device exposure duration in seconds, or `nil`.
    func currentExposureSec() -> Double? {
        guard let device else { return nil }
        return CMTimeGetSeconds(device.exposureDuration)
    }

    // MARK: - Calibration support (Phase 8)

    /// Lock ISO and exposure to specific values for the next
    /// calibration capture. Used by `CalibrationSession` to walk the
    /// ISO × exposure grid that feeds the PTC regression. Clamps to
    /// the device's `activeFormat` range so out-of-spec requests don't
    /// throw.
    ///
    /// Waits on the completion handler so the caller can be sure the
    /// exposure has settled before bursting frames.
    func setExposure(iso: Float, durationSec: Double) async throws {
        guard let device else { throw CaptureError.noCaptureDevice }
        let minISO = device.activeFormat.minISO
        let maxISO = device.activeFormat.maxISO
        let clampedISO = max(minISO, min(maxISO, iso))
        let minDuration = CMTimeGetSeconds(device.activeFormat.minExposureDuration)
        let maxDuration = CMTimeGetSeconds(device.activeFormat.maxExposureDuration)
        let clampedDuration = max(minDuration, min(maxDuration, durationSec))
        let cmTime = CMTime(seconds: clampedDuration, preferredTimescale: 1_000_000_000)

        try device.lockForConfiguration()
        defer { device.unlockForConfiguration() }
        await withCheckedContinuation { (cont: CheckedContinuation<Void, Never>) in
            device.setExposureModeCustom(duration: cmTime, iso: clampedISO) { _ in
                cont.resume()
            }
        }
    }

    /// Capture one raw frame for calibration purposes. Bypasses the
    /// `CalibrationBundle` consumption path (we're *constructing* a
    /// bundle here) and returns the parsed DNGFrame only. Requires
    /// `configure()` to have already run.
    func captureOneForCalibration() async throws -> DNGFrame {
        guard didConfigure else { throw CaptureError.sessionStartFailed }
        let (frame, _) = try await captureOne(calibration: nil)
        return frame
    }
}

/// One-shot `AVCapturePhotoCaptureDelegate` that forwards its result
/// through a continuation. Not thread-safe — one instance per capture.
private final class SinglePhotoDelegate: NSObject,
    AVCapturePhotoCaptureDelegate, @unchecked Sendable {

    struct Callback {
        let outcome: Result<(DNGFrame, CMTime), Error>
        let delegate: SinglePhotoDelegate?
    }

    let onComplete: (Callback) -> Void

    init(onComplete: @escaping (Callback) -> Void) {
        self.onComplete = onComplete
    }

    /// Forwarded to `DNGFrame.from(rawPhoto:)` so Phase-3 calibration
    /// lookups can run per delegate instance.
    var calibration: CalibrationBundle?

    /// Warnings written by the latest `DNGFrame.from(rawPhoto:)` call.
    var capturedWarnings = DNGFrame.CaptureWarnings()

    func photoOutput(
        _ output: AVCapturePhotoOutput,
        didFinishProcessingPhoto photo: AVCapturePhoto,
        error: Error?
    ) {
        if let error {
            onComplete(Callback(outcome: .failure(error), delegate: self))
            return
        }
        do {
            var ws = DNGFrame.CaptureWarnings()
            let frame = try DNGFrame.from(
                rawPhoto: photo, calibration: calibration, warnings: &ws)
            capturedWarnings = ws
            onComplete(Callback(outcome: .success((frame, photo.timestamp)), delegate: self))
        } catch {
            onComplete(Callback(outcome: .failure(error), delegate: self))
        }
    }
}

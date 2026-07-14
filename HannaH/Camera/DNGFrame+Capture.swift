import AVFoundation
import CoreVideo
import Foundation
import ImageIO

/// Construct a `DNGFrame` in memory from a live `AVCapturePhoto`
/// without going through the DNG byte format.
///
/// Why not parse the DNG bytes iPhone produces? iPhone DNGs (plain
/// RAW or ProRAW) use lossless JPEG compression (TIFF compression
/// tag = 7), and our `SwiftDNG.parse` only supports uncompressed
/// fixtures. Rather than port a lossless-JPEG decoder, we read the
/// raw Bayer sensor samples directly from `AVCapturePhoto.pixelBuffer`
/// and pull ISO / exposure / black level from the photo's metadata.
///
/// **Memory policy (see `feedback_hannah_no_apple_isp`): No ProRAW,
/// no Apple ISP.** The caller must ensure `photo` came from a capture
/// configured with `isAppleProRAWEnabled = false` and a
/// `kCVPixelFormatType_14Bayer_*` raw format. This extension asserts
/// that invariant (crashes in debug, returns an error in release).
extension DNGFrame {
    enum CaptureParseError: Error {
        case noPixelBuffer
        case unexpectedPixelFormat(OSType)
        case lockFailed
    }

    /// Collected fallbacks used during capture parsing. Consumers
    /// (e.g. the `StatsPanel`) display these so the user knows when
    /// their DNGFrame is running on hardcoded defaults rather than
    /// calibrated values.
    struct CaptureWarnings: Sendable, Equatable {
        var usedDefaultBlackLevel = false
        var usedDefaultWhiteLevel = false
        var usedDefaultAnalogGain = false
        var usedDefaultNoiseProfile = false

        var isEmpty: Bool {
            !(usedDefaultBlackLevel
              || usedDefaultWhiteLevel
              || usedDefaultAnalogGain
              || usedDefaultNoiseProfile)
        }
    }

    /// Read the sensor samples + metadata out of a RAW AVCapturePhoto.
    /// `photo` must be the raw buffer (delivered via
    /// `didFinishProcessingRawPhoto...`, or via the unified v15+ API
    /// when `settings.isRawPhoto` is true).
    ///
    /// When a `calibration` bundle is supplied, its per-channel /
    /// per-ISO values override hardcoded defaults (phase 3 fix for
    /// concerns #1, #2, #3). Any field that still has to fall back
    /// to the hardcoded default is reported via `warnings`.
    static func from(
        rawPhoto photo: AVCapturePhoto,
        calibration: CalibrationBundle? = nil,
        warnings: inout CaptureWarnings
    ) throws -> DNGFrame {
        guard let buffer = photo.pixelBuffer else {
            throw CaptureParseError.noPixelBuffer
        }
        let format = CVPixelBufferGetPixelFormatType(buffer)
        let cfa: CFAPattern
        switch format {
        case kCVPixelFormatType_14Bayer_RGGB: cfa = .rggb
        case kCVPixelFormatType_14Bayer_GRBG: cfa = .grbg
        case kCVPixelFormatType_14Bayer_BGGR: cfa = .bggr
        case kCVPixelFormatType_14Bayer_GBRG: cfa = .gbrg
        default:
            // Any other format means we got Apple-processed pixels —
            // violates the no-ISP rule. Fail loudly.
            throw CaptureParseError.unexpectedPixelFormat(format)
        }

        let lockStatus = CVPixelBufferLockBaseAddress(buffer, .readOnly)
        guard lockStatus == kCVReturnSuccess else {
            throw CaptureParseError.lockFailed
        }
        defer { CVPixelBufferUnlockBaseAddress(buffer, .readOnly) }

        let width = CVPixelBufferGetWidth(buffer)
        let height = CVPixelBufferGetHeight(buffer)
        let bytesPerRow = CVPixelBufferGetBytesPerRow(buffer)
        guard let base = CVPixelBufferGetBaseAddress(buffer) else {
            throw CaptureParseError.lockFailed
        }

        // 14-bit samples are stored as 16-bit little-endian words with
        // the top 2 bits zero. Copy row by row because bytesPerRow may
        // differ from width * 2 (padding).
        var pixels = [UInt16](repeating: 0, count: width * height)
        pixels.withUnsafeMutableBufferPointer { dst in
            for y in 0..<height {
                let src = base.advanced(by: y * bytesPerRow)
                    .assumingMemoryBound(to: UInt16.self)
                let dstRow = dst.baseAddress!.advanced(by: y * width)
                dstRow.update(from: src, count: width)
            }
        }

        // Metadata. AVCapturePhoto exposes these via
        // `metadata[String]` with EXIF keys. Falls back to spec
        // defaults if the sensor didn't tag them.
        let meta = photo.metadata
        let exif = meta[kCGImagePropertyExifDictionary as String] as? [String: Any] ?? [:]

        let iso: Int = {
            if let arr = exif[kCGImagePropertyExifISOSpeedRatings as String] as? [NSNumber],
               let first = arr.first {
                return first.intValue
            }
            return 100
        }()
        let exposureSec: Double = {
            if let t = exif[kCGImagePropertyExifExposureTime as String] as? Double, t > 0 {
                return t
            }
            return 1.0 / 120.0
        }()

        // Black / white levels: DNG tags 50714 / 50717. Some iPhones
        // surface them in the metadata under the DNG dictionary. The
        // Phase-3 lookup chain is: DNG tag → calibration bundle →
        // hardcoded default + warning (concern #3).
        let dngDict = meta[kCGImagePropertyDNGDictionary as String] as? [String: Any] ?? [:]
        let blackLevel: Double
        if let n = dngDict[kCGImagePropertyDNGBlackLevel as String] as? NSNumber {
            blackLevel = n.doubleValue
        } else if let arr = dngDict[kCGImagePropertyDNGBlackLevel as String] as? [NSNumber],
                  let first = arr.first {
            blackLevel = first.doubleValue
        } else if let cal = calibration, let calBlack = cal.blackLevel[.r] {
            blackLevel = calBlack
        } else {
            blackLevel = 528  // typical iPhone sensor black level
            warnings.usedDefaultBlackLevel = true
        }

        let whiteLevel: Double
        if let n = dngDict[kCGImagePropertyDNGWhiteLevel as String] as? NSNumber {
            whiteLevel = n.doubleValue
        } else if let cal = calibration, let calWhite = cal.whiteLevel[.r] {
            whiteLevel = calWhite
        } else {
            whiteLevel = 16383  // 14-bit saturation
            warnings.usedDefaultWhiteLevel = true
        }

        // Analog gain: Phase-3 lookup chain is DNG AnalogBalance tag →
        // calibration bundle (`icAnalogGain.value`) → hardcoded `1.0`
        // + warning (concern #1). iPhone DNG metadata sometimes
        // surfaces AnalogBalance under the DNG dictionary as a scalar
        // or 3-array; we take the first entry and fall back gracefully.
        let analogGain: Double
        if let balance = dngDict["AnalogBalance"] as? [NSNumber], let first = balance.first {
            analogGain = first.doubleValue
        } else if let balance = dngDict["AnalogBalance"] as? NSNumber {
            analogGain = balance.doubleValue
        } else if let cal = calibration, let iso = cal.perIso(nearestTo: iso) {
            analogGain = iso.analogGain.value
        } else {
            analogGain = 1.0
            warnings.usedDefaultAnalogGain = true
        }

        // Per-channel NoiseProfile: calibration bundle posterior →
        // hardcoded `(1, 16)` + warning (concern #2). Each channel
        // looks up independently so a partial bundle only warns on
        // channels it doesn't cover.
        let fallbackProfile = NoiseProfile(alpha: 1.0, beta: 16.0)
        func noise(for ch: BayerChannel) -> NoiseProfile {
            if let cal = calibration {
                let p = cal.noise(for: ch, iso: iso, fallback: fallbackProfile)
                if p != fallbackProfile { return p }
            }
            warnings.usedDefaultNoiseProfile = true
            return fallbackProfile
        }

        return DNGFrame(
            width: width,
            height: height,
            cfaPattern: cfa,
            bitsPerSample: 14,
            blackLevel: blackLevel,
            whiteLevel: whiteLevel,
            exposureSec: exposureSec,
            iso: iso,
            noiseR:  noise(for: .r),
            noiseGr: noise(for: .gr),
            noiseGb: noise(for: .gb),
            noiseB:  noise(for: .b),
            baselineExposureEv: 0,
            analogGain: analogGain,
            pixels: pixels
        )
    }

    /// Back-compat shim for callers that don't care about warnings
    /// (tests, non-calibrated paths). Discards the warnings record.
    static func from(
        rawPhoto photo: AVCapturePhoto,
        calibration: CalibrationBundle? = nil
    ) throws -> DNGFrame {
        var warnings = CaptureWarnings()
        return try Self.from(rawPhoto: photo, calibration: calibration, warnings: &warnings)
    }
}

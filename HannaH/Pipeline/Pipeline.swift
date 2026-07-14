import Foundation

/// Top-level DNG → GIF pipeline.
/// Mirror of `Hannah.Pipeline.runPipeline`.
///
/// Flow:
///   sampleDNG(A, 0) + sampleDNG(B, deltaT) → interpolateFrames(K)
///   → buildSchemePalette → [EGlobalOnly] schemeToPalette
///   + schemeFramesToIndices → GIFEncoder.encode
enum Pipeline {
    enum Error: Swift.Error {
        case emissionNotImplemented(Emission)
        /// Active calibration requested but no bundle supplied.
        case calibrationRequired(mode: CalibrationMode)
    }

    struct Result {
        /// Final GIF89a bytes.
        let gifData: Data
        /// Palette the GIF uses (≤256 T4D cells + Oklab cache).
        let palette: Palette
        /// Per-frame palette indices (each length = S·S).
        let indices: [[UInt8]]
        /// Per-frame delays in centiseconds (sum ≈ deltaT * 100).
        let delays: [Int]
        /// Output dimensions (S×S per frame, K frames).
        let side: Int
        let frames: Int
        /// Phase 11: calibrated per-quad view of each capture when the
        /// caller selected an active `CalibrationMode`. `nil` when
        /// `config.calibrate == .off`. Downstream diagnostics (and
        /// eventually the Color4 pipeline) consume these.
        let calibratedA: CalibratedFrame?
        let calibratedB: CalibratedFrame?
    }

    static func run(
        config: HannahConfig,
        dngA: DNGFrame,
        dngB: DNGFrame,
        deltaT: Double
    ) throws -> Result {
        let level = config.level
        let s = level.s
        let k = level.k

        // Stage 0: active calibration. When `calibrate != .off` we REQUIRE a
        // bundle; the pipeline refuses to silently fall back to hardcoded
        // sensor defaults. For `.off` this is a no-op and `calibratedA/B`
        // stay `nil`.
        let calibratedA: CalibratedFrame?
        let calibratedB: CalibratedFrame?
        switch config.calibrate {
        case .off:
            calibratedA = nil
            calibratedB = nil
        case .normalize, .normalizeAndCondition:
            guard let bundle = config.calibration else {
                throw Error.calibrationRequired(mode: config.calibrate)
            }
            calibratedA = try Calibrate.calibrate(mode: config.calibrate, bundle: bundle, dng: dngA)
            calibratedB = try Calibrate.calibrate(mode: config.calibrate, bundle: bundle, dng: dngB)
        }

        // Stage 1: sample each DNG to a per-pixel T4D grid.
        let ptsA = SampleDNG.sample(config: config, dng: dngA, tCapture: 0)
        let ptsB = SampleDNG.sample(config: config, dng: dngB, tCapture: deltaT)

        // Stage 2: interpolate K frames between A and B.
        let perFrame = InterpolateFrames.interpolate(k: k, ptsA: ptsA, ptsB: ptsB)

        // Stage 3: build scheme palette (default scheme → QTesseract +
        // SPresence spine + SPopulation delta + CSpineDelta 192/64 +
        // DNever + PFromOtherFrames).
        let targetPMF: [Double]? = config.targetPMF  // may be nil; MVP fine.
        let sp = Compose.build(
            scheme: config.scheme, targetPMF: targetPMF, perFrame: perFrame
        )

        // Stage 4: derive per-frame delays in centiseconds.
        let delays = DeriveDelays.centiseconds(totalSec: deltaT, k: k)

        // Stage 5: dispatch on emission.
        switch config.scheme.emission {
        case .globalOnly:
            let (palette, globalCells) = SchemeBridge.schemeToPalette(sp)
            let indices = SchemeBridge.schemeFramesToIndices(
                sp: sp, globalCells: globalCells, perFrame: perFrame
            )
            let paletteRGB = paletteToRGB(palette)
            let frameDelay = delays.first ?? max(1, Int((deltaT * 100.0 / Double(k)).rounded()))
            let data = try GIFEncoder.encode(
                width: s, height: s,
                paletteRGB: paletteRGB, frames: indices,
                frameDelay5CS: frameDelay
            )
            return Result(
                gifData: data, palette: palette, indices: indices,
                delays: delays, side: s, frames: k,
                calibratedA: calibratedA, calibratedB: calibratedB
            )

        case .spineGlobalDeltasLocal, .allLocal:
            throw Error.emissionNotImplemented(config.scheme.emission)
        }
    }

    /// Convert a `Palette` (≤256 T4D cells) to the 768-byte RGB table
    /// `GIFEncoder` wants. Pads to 256 entries with black. Matches the
    /// conversion in `Hannah.GIF.paletteRGB` (T dropped, sRGB-space R/G/B
    /// already in [0, 1], clamped to [0, 255]).
    private static func paletteToRGB(_ pal: Palette) -> [UInt8] {
        var rgb = [UInt8](repeating: 0, count: 256 * 3)
        for (i, p) in pal.t4d.enumerated() where i < 256 {
            func to8(_ x: Double) -> UInt8 {
                let y = (max(0, min(1, x)) * 255).rounded()
                return UInt8(Int(y))
            }
            rgb[3 * i    ] = to8(p.r)
            rgb[3 * i + 1] = to8(p.g)
            rgb[3 * i + 2] = to8(p.b)
        }
        return rgb
    }
}

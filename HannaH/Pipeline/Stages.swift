import Foundation

/// Stage-separated Color4 pipeline. Swift mirror of
/// `Hannah.Pipeline.Stages`.
///
/// Each stage is a pure function of its upstream stage's output, so
/// the SwiftUI wizard can treat these as cacheable values in an
/// `@Observable` state model and implement reactive downstream
/// auto-recompute: when the user changes a decision at stage N,
/// recompute only N..7 and reuse cached 1..N-1.
///
/// Stages:
///   1. Captured   — two DNGs + four per-channel thumbnails per DNG
///   2. Calibrated — two `CalibratedFrame` in photons
///   3. Cropped    — center-square crop preview
///   4. Sampled    — Color4 samples per endpoint
///   5. Features   — 64 synthesized frames + (future) histogram + FFT
///   6. Palette    — Palette4Color + per-cell scores
///   7. Emitted    — GIF bytes
enum Stages {

    // MARK: Stage 1 — Capture

    struct Stage1Captured: Sendable {
        let dngA: DNGFrame
        let dngB: DNGFrame
        let deltaT: Double
        let preview: TwoCapturePreview
    }

    static func runStage1(
        previewSide: Int,
        deltaT: Double,
        dngA: DNGFrame,
        dngB: DNGFrame
    ) -> Stage1Captured {
        Stage1Captured(
            dngA: dngA,
            dngB: dngB,
            deltaT: deltaT,
            preview: Preview.twoCapturePreview(
                dngA: dngA, dngB: dngB, side: previewSide
            )
        )
    }

    // MARK: Stage 2 — Calibrate

    struct Stage2Calibrated: Sendable {
        let fromStage1: Stage1Captured
        let mode: CalibrationMode
        let bundle: CalibrationBundle?
        let calibratedA: CalibratedFrame
        let calibratedB: CalibratedFrame
    }

    static func runStage2(
        mode: CalibrationMode,
        bundle: CalibrationBundle?,
        stage1: Stage1Captured
    ) throws -> Stage2Calibrated {
        let cfA = try Calibrate.calibrate(mode: mode, bundle: bundle, dng: stage1.dngA)
        let cfB = try Calibrate.calibrate(mode: mode, bundle: bundle, dng: stage1.dngB)
        return Stage2Calibrated(
            fromStage1: stage1,
            mode: mode,
            bundle: bundle,
            calibratedA: cfA,
            calibratedB: cfB
        )
    }

    // MARK: Stage 3 — Crop

    struct Stage3Cropped: Sendable {
        let fromStage2: Stage2Calibrated
        let rectA: CropRect
        let rectB: CropRect
        let croppedDngA: DNGFrame
        let croppedDngB: DNGFrame
    }

    static func runStage3(stage2: Stage2Calibrated) -> Stage3Cropped {
        let s1 = stage2.fromStage1
        let rectA = Crop.centerSquareCrop(dng: s1.dngA)
        let rectB = Crop.centerSquareCrop(dng: s1.dngB)
        return Stage3Cropped(
            fromStage2: stage2,
            rectA: rectA,
            rectB: rectB,
            croppedDngA: Crop.apply(rect: rectA, dng: s1.dngA),
            croppedDngB: Crop.apply(rect: rectB, dng: s1.dngB)
        )
    }

    // MARK: Stage 4 — Sample

    struct Stage4Sampled: Sendable {
        let fromStage3: Stage3Cropped
        let config: HannahConfig
        let gridSide: Int
        let samplesA: [Color4<Uncertain>]
        let samplesB: [Color4<Uncertain>]
    }

    static func runStage4(
        config: HannahConfig,
        stage3: Stage3Cropped
    ) -> Stage4Sampled {
        let ptsA = SampleColor4.sample(config: config, dng: stage3.croppedDngA)
        let ptsB = SampleColor4.sample(config: config, dng: stage3.croppedDngB)
        return Stage4Sampled(
            fromStage3: stage3,
            config: config,
            gridSide: config.level.s,
            samplesA: ptsA,
            samplesB: ptsB
        )
    }

    // MARK: Stage 5 — Features

    struct Stage5Features: Sendable {
        let fromStage4: Stage4Sampled
        let strategy: FrameInference
        let numFrames: Int
        /// Each inner array is one frame's S² samples.
        let frames: [[Color4<Uncertain>]]
        /// Five independent 1D marginals (R, Gr, Gb, B, T) across all
        /// synthesized frames. Used by the Stage 5 histogram panel.
        let histogram: Histogram5
        /// Per-channel spatial + temporal FFT magnitudes. `nil` when
        /// grid or frame count is not large enough for a power-of-two
        /// trim (needs at least 2×2 spatial and 2 frames temporal).
        let frequency: FrequencyBank?
    }

    /// Default number of histogram bins. Matches the Haskell default
    /// (`cfgHistogramBins = 64`).
    static let defaultHistogramBins = 64

    static func runStage5(
        strategy: FrameInference,
        stage4: Stage4Sampled,
        histogramBins: Int = Stages.defaultHistogramBins
    ) -> Stage5Features {
        let cfg = stage4.config
        let nFrames = cfg.level.k
        let frames = SampleColor4.synthesizeFrames(
            strategy: strategy,
            nFrames: nFrames,
            ptsA: stage4.samplesA,
            ptsB: stage4.samplesB
        )
        let hist = Histogram5.build(numBins: histogramBins, frames: frames)
        let freq = Frequency.bank(frames: frames, gridSide: stage4.gridSide)
        return Stage5Features(
            fromStage4: stage4,
            strategy: strategy,
            numFrames: nFrames,
            frames: frames,
            histogram: hist,
            frequency: freq
        )
    }

    // MARK: Stage 6 — Palette

    struct Stage6Palette: Sendable {
        let fromStage5: Stage5Features
        let selector: PaletteSelector
        let budget: Int
        let palette: Palette4Color
        let scores: [Double]   // length 256
    }

    static func runStage6(
        selector: PaletteSelector,
        budget: Int,
        stage5: Stage5Features
    ) -> Stage6Palette {
        let ctx = buildScoringContext(stage5: stage5)
        let pal = PaletteSelectorScoring.fitWithSelector(
            selector: selector, k: budget, context: ctx
        )
        let scs = PaletteSelectorScoring.scoreCells(
            selector: selector, context: ctx
        )
        return Stage6Palette(
            fromStage5: stage5,
            selector: selector,
            budget: budget,
            palette: pal,
            scores: scs
        )
    }

    // MARK: Stage 7 — Emit

    struct Stage7Emitted: Sendable {
        let fromStage6: Stage6Palette
        let gifData: Data
    }

    static func runStage7(stage6: Stage6Palette) throws -> Stage7Emitted {
        let s5 = stage6.fromStage5
        let s4 = s5.fromStage4
        let s3 = s4.fromStage3
        let s2 = s3.fromStage2
        let s1 = s2.fromStage1
        let sSide = s4.gridSide
        let nFrames = s5.numFrames
        let deltaT = s1.deltaT
        let palette = stage6.palette

        // Palette4Color → 768-byte GIF RGB table via (Gr+Gb)/2 collapse.
        var paletteRGB = [UInt8](repeating: 0, count: 256 * 3)
        for (i, cell) in palette.cells.enumerated() where i < 256 {
            let c = cell.center
            let g = (c.gr + c.gb) / 2
            func to8(_ x: Double) -> UInt8 {
                UInt8(Int((max(0, min(1, x)) * 255).rounded()))
            }
            paletteRGB[3 * i    ] = to8(c.r)
            paletteRGB[3 * i + 1] = to8(g)
            paletteRGB[3 * i + 2] = to8(c.b)
        }

        // Per-frame index arrays.
        var indices = [[UInt8]]()
        indices.reserveCapacity(nFrames)
        for f in 0..<nFrames {
            let frameSamples = s5.frames[f]
            var row = [UInt8](repeating: 0, count: sSide * sSide)
            for (p, sample) in frameSamples.enumerated() {
                let valueSample = Color4<Double>(
                    r: sample.r.value,
                    gr: sample.gr.value,
                    gb: sample.gb.value,
                    b: sample.b.value
                )
                let target = quantizeColor4(valueSample).index
                var picked: Int = 0
                for (j, cell) in palette.cells.enumerated() {
                    if cell.index == target {
                        picked = j
                        break
                    }
                }
                row[p] = UInt8(picked & 0xFF)
            }
            indices.append(row)
        }

        let delays = DeriveDelays.centiseconds(totalSec: deltaT, k: nFrames)
        let frameDelay = delays.first
            ?? max(1, Int((deltaT * 100.0 / Double(nFrames)).rounded()))
        let data = try GIFEncoder.encode(
            width: sSide, height: sSide,
            paletteRGB: paletteRGB, frames: indices,
            frameDelay5CS: frameDelay
        )
        return Stage7Emitted(fromStage6: stage6, gifData: data)
    }

    // MARK: - Composite

    /// End-to-end sequence equivalent to `Pipeline.run` for the Color4
    /// path. The SwiftUI wizard uses the stage runners directly for
    /// reactive recompute; this convenience is for tests + headless
    /// execution.
    static func runAll(
        config: HannahConfig,
        bundle: CalibrationBundle?,
        selector: PaletteSelector,
        budget: Int,
        strategy: FrameInference,
        previewSide: Int,
        dngA: DNGFrame,
        dngB: DNGFrame,
        deltaT: Double
    ) throws -> Stage7Emitted {
        let s1 = runStage1(previewSide: previewSide, deltaT: deltaT, dngA: dngA, dngB: dngB)
        let s2 = try runStage2(mode: config.calibrate, bundle: bundle, stage1: s1)
        let s3 = runStage3(stage2: s2)
        let s4 = runStage4(config: config, stage3: s3)
        let s5 = runStage5(strategy: strategy, stage4: s4)
        let s6 = runStage6(selector: selector, budget: budget, stage5: s5)
        return try runStage7(stage6: s6)
    }

    // MARK: - Internal helpers

    private static func buildScoringContext(stage5: Stage5Features) -> ScoringContext {
        var samples = [Color4<Uncertain>]()
        var frameIndex = [Int]()
        samples.reserveCapacity(stage5.frames.reduce(0) { $0 + $1.count })
        frameIndex.reserveCapacity(samples.capacity)
        for (f, frame) in stage5.frames.enumerated() {
            for s in frame {
                samples.append(s)
                frameIndex.append(f)
            }
        }
        return ScoringContext.build(
            samples: samples,
            frameIndex: frameIndex,
            numFrames: stage5.numFrames
        )
    }
}

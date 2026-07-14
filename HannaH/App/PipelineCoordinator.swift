import Foundation
import Observation
import SwiftUI

/// Drives the DNG → GIF pipeline and emits progressive preview state
/// so the UI can show the 7-level pyramid cascade as it builds.
///
/// Flow on each `run`:
/// 1. Debayer DNG A on a background task
/// 2. Emit 7 thumbnails (1024² → 16²) one by one with yields between
/// 3. In parallel, run the full `Pipeline.run` end-to-end
/// 4. Settle to `.done` with the GIF + Birkhoff score + palette
@Observable
@MainActor
final class PipelineCoordinator {
    private(set) var phase: SessionPhase = .ready
    private(set) var levelThumbnails: [LevelThumbnail] = []
    private(set) var gifData: Data?
    private(set) var palette: Palette?
    private(set) var beauty: Beauty.Scores?
    private(set) var deltaTMeasured: Double?
    private(set) var error: String?

    /// User-editable config. Scheme is persisted to UserDefaults; rest
    /// of the config stays in memory for now.
    var config: HannahConfig {
        didSet {
            if config.scheme != oldValue.scheme {
                config.scheme.saveToDefaults()
            }
        }
    }

    init() {
        var cfg = HannahConfig.default
        cfg.scheme = PaletteScheme.loadFromDefaults()
        self.config = cfg
    }

    struct LevelThumbnail: Identifiable, Sendable {
        var id: Int { level.rawValue }
        let level: PyramidLevel
        /// sRGB-encoded RGB bytes, length = 3 * level.s * level.s.
        let rgbBytes: [UInt8]
    }

    // MARK: - Public API

    func reset() {
        phase = .ready
        levelThumbnails = []
        gifData = nil
        palette = nil
        beauty = nil
        deltaTMeasured = nil
        error = nil
    }

    /// Record an external error (e.g. camera permission denied).
    /// Passing an empty string clears the current error.
    func report(error: String) {
        if error.isEmpty {
            self.error = nil
            return
        }
        phase = .ready
        self.error = error
    }

    /// UI signals that capture has started. Transitions phase so the
    /// viewfinder disappears and a spinner shows.
    func beginCapturing(step: SessionPhase.CaptureStep) {
        phase = .capturing(step: step)
        error = nil
    }

    /// Run the pipeline end-to-end. Safe to call on `.ready`, `.done`,
    /// or post-error; will reset state first.
    func run(dngA: DNGFrame, dngB: DNGFrame, deltaT: Double = 0.10) async {
        reset()
        deltaTMeasured = deltaT
        phase = .processing(stage: .parsingDNG)

        // Kick off the real pipeline on a detached task so the cascade
        // animation can run concurrently on the main actor.
        let cfg = config
        let pipelineTask: Task<Pipeline.Result, Error> = Task.detached {
            try Pipeline.run(
                config: cfg, dngA: dngA, dngB: dngB, deltaT: deltaT
            )
        }

        // Progressive cascade: debayer DNG A at each pyramid level's
        // spatial size and emit thumbnails one at a time.
        await emitCascade(from: dngA)

        // Wait for the pipeline to finish.
        do {
            let result = try await pipelineTask.value
            phase = .processing(stage: .encodingGIF)

            palette = result.palette
            gifData = result.gifData
            let allIndices = result.indices.flatMap { $0 }
            beauty = Beauty.scores(
                indices: allIndices,
                paletteSize: result.palette.count,
                target: DyadicBell(peakExp: 5)
            )
            phase = .done
        } catch {
            self.error = "Pipeline failed: \(error.localizedDescription)"
            phase = .ready
        }
    }

    // MARK: - Cascade

    /// Emit one thumbnail per pyramid level (L2 → L8, spatial side
    /// 1024 → 16). Yields between levels so SwiftUI gets a chance to
    /// redraw — "slow is fine" per the UX brief.
    private func emitCascade(from dng: DNGFrame) async {
        // We display the visible 7-level cascade the user asked for:
        // 1024, 512, 256, 128, 64, 32, 16 — which is L2..L8 in spec.
        let visible: [PyramidLevel] = [.l2, .l3, .l4, .l5, .l6, .l7, .l8]

        for level in visible {
            phase = .processing(stage: .renderingLevel(level))
            // Debayer work hops off main actor; small allocations
            // on main actor for publishing.
            let thumb = await Task.detached(priority: .userInitiated) { () -> LevelThumbnail in
                // Color4-based thumbnail: no debayer. Samples at native
                // Bayer sites with center-square crop, collapses
                // (Gr + Gb) / 2 → G only at the final byte-write.
                let bytes = DisplayCascade.rgbThumbnail(dng: dng, side: level.s)
                return LevelThumbnail(level: level, rgbBytes: bytes)
            }.value
            levelThumbnails.append(thumb)
            // Let SwiftUI animate the tile in before the next one.
            try? await Task.sleep(nanoseconds: 40_000_000) // 40ms
        }
    }
}

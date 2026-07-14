import Foundation

/// User-facing phase of the DNG → GIF pipeline. Mirrors the states in
/// `docs/palette-scheme-dsl.md` section "Session flow".
enum SessionPhase: Sendable, Equatable {
    /// Camera session not yet authorized or format not yet negotiated.
    case configuring

    /// Session ready — shutter enabled. NO live viewfinder (spec:
    /// "preview only when ready to REC").
    case ready

    /// Currently capturing DNG A + B. `step` indicates which shot.
    case capturing(step: CaptureStep)

    /// Running the pipeline end-to-end. `stage` tracks which of the
    /// 8 stages is active; `levelThumbnails` is published as each
    /// pyramid level completes.
    case processing(stage: ProcessingStage)

    /// Pipeline complete — animated GIF ready to preview + share.
    case done

    /// Thermal pressure forced a pause. UI shows a "cooling" banner.
    case thermalPaused

    enum CaptureStep: Sendable, Equatable {
        case capturingA
        case capturingB
    }

    enum ProcessingStage: Sendable, Equatable, Hashable {
        case parsingDNG
        case samplingA
        case samplingB
        case interpolating
        case buildingPalette
        case renderingLevel(PyramidLevel)
        case snappingFrames
        case encodingGIF

        var label: String {
            switch self {
            case .parsingDNG:       return "Parsing DNGs"
            case .samplingA:        return "Sampling A"
            case .samplingB:        return "Sampling B"
            case .interpolating:    return "Interpolating frames"
            case .buildingPalette:  return "Building palette"
            case .renderingLevel(let l): return "Rendering \(l.label)"
            case .snappingFrames:   return "Snapping indices"
            case .encodingGIF:      return "Encoding GIF"
            }
        }

        var approximateProgress: Double {
            switch self {
            case .parsingDNG:                    return 0.05
            case .samplingA:                     return 0.15
            case .samplingB:                     return 0.25
            case .renderingLevel(.l2):           return 0.30
            case .renderingLevel(.l3):           return 0.35
            case .renderingLevel(.l4):           return 0.40
            case .renderingLevel(.l5):           return 0.45
            case .renderingLevel(.l6):           return 0.50
            case .renderingLevel(.l7):           return 0.55
            case .renderingLevel(.l8):           return 0.60
            case .renderingLevel:                return 0.60
            case .interpolating:                 return 0.65
            case .buildingPalette:               return 0.75
            case .snappingFrames:                return 0.90
            case .encodingGIF:                   return 0.97
            }
        }
    }
}

import SwiftUI

/// Compact strip showing capture + pipeline stats. Changes content
/// depending on phase so it always reflects the most useful info.
struct StatsPanel: View {
    let phase: SessionPhase
    let scheme: PaletteScheme
    let paletteSize: Int?
    let beauty: Beauty.Scores?
    let deltaTMeasured: Double?
    let liveISO: Float?
    let liveExposureSec: Double?
    /// Uncalibrated-default warnings from the most recent capture.
    /// `nil` when the state is fresh / pre-capture; non-empty means
    /// the capture fell back to hardcoded sensor values for at least
    /// one field. Surfaced as a small amber chip.
    var warnings: DNGFrame.CaptureWarnings? = nil
    /// Whether a calibration bundle is currently loaded into the
    /// pipeline config. Green chip when true; orange when absent.
    var hasCalibration: Bool = false

    var body: some View {
        VStack(spacing: 6) {
            HStack(alignment: .top, spacing: 12) {
                cameraStats
                Spacer()
                schemeStats
                Spacer()
                qualityStats
            }
            calibrationBar
        }
        .font(.system(.caption2, design: .monospaced))
        .foregroundStyle(.white)
        .padding(.horizontal, 12)
        .padding(.vertical, 8)
        .background(.black.opacity(0.55))
        .clipShape(RoundedRectangle(cornerRadius: 8))
    }

    @ViewBuilder private var calibrationBar: some View {
        HStack(spacing: 8) {
            chip(
                label: hasCalibration ? "CALIBRATED" : "UNCALIBRATED",
                tint: hasCalibration ? .green : .orange
            )
            if let w = warnings, !w.isEmpty {
                if w.usedDefaultAnalogGain   { chip(label: "gain?",  tint: .orange) }
                if w.usedDefaultNoiseProfile { chip(label: "noise?", tint: .orange) }
                if w.usedDefaultBlackLevel   { chip(label: "black?", tint: .orange) }
                if w.usedDefaultWhiteLevel   { chip(label: "white?", tint: .orange) }
            }
            Spacer()
        }
    }

    private func chip(label: String, tint: Color) -> some View {
        Text(label)
            .font(.system(size: 9, weight: .bold, design: .monospaced))
            .padding(.horizontal, 6).padding(.vertical, 2)
            .background(tint.opacity(0.25))
            .foregroundStyle(tint)
            .clipShape(Capsule())
    }

    @ViewBuilder private var cameraStats: some View {
        VStack(alignment: .leading, spacing: 2) {
            label("ISO", liveISO.map { String(format: "%.0f", $0) } ?? "—")
            label("EXP", exposureText)
        }
    }

    @ViewBuilder private var schemeStats: some View {
        VStack(alignment: .leading, spacing: 2) {
            label("QNT", quantizerText)
            label("CMP", compositionText)
        }
    }

    @ViewBuilder private var qualityStats: some View {
        VStack(alignment: .trailing, spacing: 2) {
            if let b = beauty {
                label("M", String(format: "%.2f", b.birkhoffM))
                label("O/C", String(format: "%.2f/%.2f", b.order, b.complexity))
            } else if let n = paletteSize {
                label("PAL", "\(n)/256")
            } else if case .processing(let stage) = phase {
                Text(stage.label)
                    .lineLimit(1)
                    .foregroundStyle(.white.opacity(0.8))
            } else {
                label("READY", "")
            }
        }
    }

    private func label(_ k: String, _ v: String) -> some View {
        HStack(spacing: 4) {
            Text(k).foregroundStyle(.white.opacity(0.55))
            Text(v)
        }
    }

    private var exposureText: String {
        guard let t = liveExposureSec, t > 0 else { return "—" }
        if t >= 1 { return String(format: "%.1fs", t) }
        let den = Int((1.0 / t).rounded())
        return "1/\(den)"
    }

    private var quantizerText: String {
        switch scheme.quantizer {
        case .tesseract(let n): return "Tess \(n)⁴"
        case .axisSplit(_, let d): return "Axis \(d)"
        case .walsh: return "Walsh"
        case .oklabCubic(let n): return "OkCub \(n)³"
        }
    }

    private var compositionText: String {
        switch scheme.composition {
        case .flatGlobal(let k): return "Flat \(k)"
        case .spineDelta(let s, let d): return "\(s)+\(d)"
        case .spineDeltaDeviation(let s, let d, let b): return "\(s)+\(d)+\(b)"
        }
    }
}

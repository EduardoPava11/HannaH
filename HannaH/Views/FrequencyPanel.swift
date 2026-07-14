import SwiftUI

/// Stage 5 spectrum display: per-channel spatial FFT heatmaps (R, Gr,
/// Gb, B) plus per-channel temporal FFT line plots.
///
/// Spatial heatmaps use log-scale magnitude mapped to channel tint;
/// temporal line plots share a common Y range for comparison.
struct FrequencyPanel: View {
    let bank: FrequencyBank

    var body: some View {
        VStack(alignment: .leading, spacing: 8) {
            Text("Frequency")
                .font(.caption.bold())
                .foregroundStyle(.secondary)

            Text("Spatial (log magnitude)")
                .font(.caption2)
                .foregroundStyle(.secondary)
            HStack(spacing: 8) {
                spatialTile("R",  spectrum: bank.spatialR,  tint: .red)
                spatialTile("Gr", spectrum: bank.spatialGr, tint: .green)
                spatialTile("Gb", spectrum: bank.spatialGb, tint: .mint)
                spatialTile("B",  spectrum: bank.spatialB,  tint: .blue)
            }

            Text("Temporal (at grid center)")
                .font(.caption2)
                .foregroundStyle(.secondary)
            VStack(alignment: .leading, spacing: 4) {
                temporalRow("R",  spectrum: bank.temporalR,  tint: .red)
                temporalRow("Gr", spectrum: bank.temporalGr, tint: .green)
                temporalRow("Gb", spectrum: bank.temporalGb, tint: .mint)
                temporalRow("B",  spectrum: bank.temporalB,  tint: .blue)
            }
        }
        .padding()
        .background(
            RoundedRectangle(cornerRadius: 10)
                .fill(Color.black.opacity(0.25))
        )
    }

    private func spatialTile(
        _ name: String,
        spectrum: Spectrum2D,
        tint: Color
    ) -> some View {
        VStack(spacing: 4) {
            SpectrumHeatmap(spectrum: spectrum, tint: tint)
                .aspectRatio(1, contentMode: .fit)
                .clipShape(RoundedRectangle(cornerRadius: 4))
            Text(name).font(.caption2).monospaced()
        }
    }

    private func temporalRow(
        _ name: String,
        spectrum: Spectrum1D,
        tint: Color
    ) -> some View {
        HStack(spacing: 6) {
            Text(name)
                .font(.caption2.monospaced())
                .frame(width: 22, alignment: .leading)
            SpectrumLine(spectrum: spectrum, tint: tint)
                .frame(height: 22)
        }
    }
}

private struct SpectrumHeatmap: View {
    let spectrum: Spectrum2D
    let tint: Color

    var body: some View {
        GeometryReader { geo in
            Canvas { ctx, size in
                let w = spectrum.width
                let h = spectrum.height
                guard w > 0, h > 0 else { return }
                let pw = size.width / CGFloat(w)
                let ph = size.height / CGFloat(h)
                // Log-compress magnitudes so the DC spike doesn't
                // saturate everything else.
                let logMags = spectrum.magnitudes.map { log1p($0) }
                let peak = max(1e-9, logMags.max() ?? 1)

                ctx.fill(
                    Path(CGRect(origin: .zero, size: size)),
                    with: .color(.black)
                )
                for y in 0..<h {
                    for x in 0..<w {
                        // fftshift: move DC to center for a more
                        // intuitive heatmap.
                        let shY = (y + h / 2) % h
                        let shX = (x + w / 2) % w
                        let v = logMags[y * w + x] / peak
                        let rect = CGRect(
                            x: CGFloat(shX) * pw,
                            y: CGFloat(shY) * ph,
                            width: pw + 0.5,
                            height: ph + 0.5
                        )
                        ctx.fill(Path(rect),
                                 with: .color(tint.opacity(max(0.05, min(1, v)))))
                    }
                }
            }
            .frame(width: geo.size.width, height: geo.size.height)
        }
    }
}

private struct SpectrumLine: View {
    let spectrum: Spectrum1D
    let tint: Color

    var body: some View {
        GeometryReader { geo in
            Canvas { ctx, size in
                let mags = spectrum.magnitudes
                guard mags.count > 1 else { return }
                // Drop DC; it dominates the scale.
                let body = Array(mags.dropFirst())
                let peak = max(1e-9, body.max() ?? 1)
                let n = body.count
                var path = Path()
                for i in 0..<n {
                    let x = CGFloat(i) / CGFloat(n - 1) * size.width
                    let y = size.height * (1 - CGFloat(body[i] / peak))
                    if i == 0 { path.move(to: CGPoint(x: x, y: y)) }
                    else      { path.addLine(to: CGPoint(x: x, y: y)) }
                }
                ctx.stroke(path, with: .color(tint), lineWidth: 1.3)
            }
            .frame(width: geo.size.width, height: geo.size.height)
        }
    }
}

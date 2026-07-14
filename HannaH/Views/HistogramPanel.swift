import SwiftUI

/// Stage 5 feature display: the five independent 1D marginals of a
/// `Histogram5` as stacked bar charts.
///
/// Each row is one marginal (R, Gr, Gb, B, T). R / Gr / Gb / B rows are
/// color-tinted; T is gray (it's a frame index, not a color). Bar
/// heights are normalized to the local peak of each marginal so the
/// shape is readable regardless of count magnitude.
struct HistogramPanel: View {
    let histogram: Histogram5

    var body: some View {
        VStack(alignment: .leading, spacing: 6) {
            Text("Histograms (\(histogram.numBins) bins)")
                .font(.caption.bold())
                .foregroundStyle(.secondary)
            HistogramRow(label: "R",  hist: histogram.r,  tint: .red)
            HistogramRow(label: "Gr", hist: histogram.gr, tint: .green)
            HistogramRow(label: "Gb", hist: histogram.gb, tint: .mint)
            HistogramRow(label: "B",  hist: histogram.b,  tint: .blue)
            HistogramRow(label: "T",  hist: histogram.t,  tint: .gray)
        }
        .padding()
        .background(
            RoundedRectangle(cornerRadius: 10)
                .fill(Color.black.opacity(0.25))
        )
    }
}

private struct HistogramRow: View {
    let label: String
    let hist: Histogram
    let tint: Color

    var body: some View {
        VStack(alignment: .leading, spacing: 2) {
            HStack(spacing: 6) {
                Text(label)
                    .font(.caption2.monospaced())
                    .frame(width: 22, alignment: .leading)
                HistogramBars(hist: hist, tint: tint)
                    .frame(height: 28)
            }
            HStack(spacing: 6) {
                Text(" ").frame(width: 22)
                Text("count \(hist.totalCount) · peak \(hist.peak)")
                    .font(.caption2.monospaced())
                    .foregroundStyle(.secondary)
            }
        }
    }
}

private struct HistogramBars: View {
    let hist: Histogram
    let tint: Color

    var body: some View {
        GeometryReader { geo in
            Canvas { ctx, size in
                let n = hist.numBins
                guard n > 0 else { return }
                let bw = size.width / CGFloat(n)
                let peak = max(1, hist.peak)
                // Background track
                ctx.fill(
                    Path(CGRect(origin: .zero, size: size)),
                    with: .color(.white.opacity(0.04))
                )
                for i in 0..<n {
                    let h = CGFloat(hist.bins[i]) / CGFloat(peak) * size.height
                    let rect = CGRect(
                        x: CGFloat(i) * bw,
                        y: size.height - h,
                        width: max(bw - 0.5, 1),
                        height: h
                    )
                    ctx.fill(Path(rect), with: .color(tint.opacity(0.9)))
                }
            }
            .frame(width: geo.size.width, height: geo.size.height)
        }
    }
}

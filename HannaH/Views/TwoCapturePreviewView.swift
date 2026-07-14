import SwiftUI

/// Stage 1 (Capture) screen element: shows the two captured DNGs as
/// four per-channel grayscale thumbnails each — R, Gr, Gb, B.
///
/// No debayer anywhere. The user sees the raw Bayer structure of
/// their two captures, which is the honest representation of the
/// sensor measurement before any ISP processing.
struct TwoCapturePreviewView: View {
    let preview: TwoCapturePreview

    var body: some View {
        VStack(alignment: .leading, spacing: 16) {
            capturePanel(label: "Capture A", capture: preview.captureA)
            capturePanel(label: "Capture B", capture: preview.captureB)
        }
    }

    private func capturePanel(label: String, capture: CapturePreview) -> some View {
        VStack(alignment: .leading, spacing: 6) {
            Text(label)
                .font(.caption)
                .foregroundStyle(.secondary)
            HStack(spacing: 8) {
                channelTile(name: "R",  thumb: capture.r)
                channelTile(name: "Gr", thumb: capture.gr)
                channelTile(name: "Gb", thumb: capture.gb)
                channelTile(name: "B",  thumb: capture.b)
            }
        }
    }

    private func channelTile(name: String, thumb: PerChannelThumb) -> some View {
        VStack(spacing: 4) {
            ThumbnailCanvas(thumb: thumb)
                .aspectRatio(1, contentMode: .fit)
                .background(Color.black.opacity(0.3))
                .clipShape(RoundedRectangle(cornerRadius: 6))
            Text(name)
                .font(.caption2)
                .monospaced()
        }
    }
}

/// Renders a single-channel grayscale thumbnail by drawing filled
/// rectangles per pixel. For small thumbnails (e.g. 64×64) this is
/// fine; swap to a CGImage-based renderer if the UI ever needs
/// larger sizes.
private struct ThumbnailCanvas: View {
    let thumb: PerChannelThumb

    var body: some View {
        GeometryReader { geo in
            Canvas { context, size in
                let side = thumb.side
                let pw = size.width / CGFloat(side)
                let ph = size.height / CGFloat(side)
                for j in 0..<side {
                    for i in 0..<side {
                        let v = thumb.pixels[j * side + i]
                        let shade = max(0, min(1, v))
                        let rect = CGRect(
                            x: CGFloat(i) * pw,
                            y: CGFloat(j) * ph,
                            width: pw + 0.5,   // +0.5 to dodge sub-pixel gaps
                            height: ph + 0.5
                        )
                        context.fill(
                            Path(rect),
                            with: .color(.init(white: shade))
                        )
                    }
                }
            }
            .frame(width: geo.size.width, height: geo.size.height)
        }
    }
}

import SwiftUI

/// Horizontal strip of pyramid-level thumbnails. Each entry is a
/// debayered sRGB plane at that level's S×S shape, nearest-neighbor
/// upscaled to a fixed on-screen size for visibility.
struct PyramidCascadeView: View {
    let thumbnails: [PipelineCoordinator.LevelThumbnail]
    var cellSize: CGFloat = 64

    var body: some View {
        ScrollView(.horizontal, showsIndicators: false) {
            HStack(alignment: .top, spacing: 4) {
                ForEach(thumbnails) { thumb in
                    VStack(spacing: 2) {
                        LevelTile(thumb: thumb)
                            .frame(width: cellSize, height: cellSize)
                        Text(thumb.level.label)
                            .font(.system(.caption2, design: .monospaced))
                            .foregroundStyle(.secondary)
                    }
                }
            }
            .padding(.horizontal, 4)
        }
    }
}

/// One thumbnail: renders `rgbBytes` (3-channel sRGB) into a CGImage
/// sized to the level's S×S and lets SwiftUI upscale with nearest
/// neighbor.
private struct LevelTile: View {
    let thumb: PipelineCoordinator.LevelThumbnail

    var body: some View {
        if let image = render() {
            Image(decorative: image, scale: 1.0, orientation: .up)
                .resizable()
                .interpolation(.none)
                .aspectRatio(1, contentMode: .fit)
        } else {
            Rectangle()
                .fill(Color.gray.opacity(0.3))
        }
    }

    private func render() -> CGImage? {
        let s = thumb.level.s
        let n = s * s
        let src = thumb.rgbBytes
        guard src.count == n * 3 else { return nil }
        // Expand 3-byte RGB into 4-byte RGBA for CGImage (easiest
        // bitmap-info path that works on all devices).
        var rgba = [UInt8](repeating: 0, count: n * 4)
        rgba.withUnsafeMutableBufferPointer { dst in
            src.withUnsafeBufferPointer { srcPtr in
                for i in 0..<n {
                    let si = 3 * i
                    let di = 4 * i
                    dst[di]     = srcPtr[si]
                    dst[di + 1] = srcPtr[si + 1]
                    dst[di + 2] = srcPtr[si + 2]
                    dst[di + 3] = 0xFF
                }
            }
        }
        let cs = CGColorSpaceCreateDeviceRGB()
        let info = CGBitmapInfo(rawValue: CGImageAlphaInfo.premultipliedLast.rawValue)
        guard let provider = CGDataProvider(data: Data(rgba) as CFData) else {
            return nil
        }
        return CGImage(
            width: s, height: s,
            bitsPerComponent: 8, bitsPerPixel: 32,
            bytesPerRow: s * 4,
            space: cs, bitmapInfo: info,
            provider: provider, decode: nil,
            shouldInterpolate: false, intent: .defaultIntent
        )
    }
}

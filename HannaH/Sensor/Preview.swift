import Foundation

/// A single-channel grayscale thumbnail sampled from a DNG's native
/// Bayer sites. Swift mirror of `Hannah.Preview.PerChannelThumb`.
///
/// `pixels` is row-major, length `side * side`, values in `[0, 1]`
/// (normalized by the DNG's `whiteLevel - blackLevel` span).
struct PerChannelThumb: Sendable, Equatable {
    let side: Int
    let pixels: [Double]
}

/// Four per-channel thumbnails for a single DNG capture.
struct CapturePreview: Sendable, Equatable {
    let r: PerChannelThumb
    let gr: PerChannelThumb
    let gb: PerChannelThumb
    let b: PerChannelThumb
}

/// Preview bundle for the two captures shown on the Stage 1 screen.
/// Swift mirror of `Hannah.Preview.TwoCapturePreview`.
struct TwoCapturePreview: Sendable, Equatable {
    let captureA: CapturePreview
    let captureB: CapturePreview
    let thumbSide: Int
}

/// Build display-only per-channel thumbnails. Strict no-debayer: each
/// thumbnail is sampled from its native Bayer sites only. Output is
/// NOT used downstream — it exists purely for the wizard's Stage 1
/// screen so the user can recognize what they captured.
enum Preview {

    /// Which Bayer site the thumbnail is drawn from.
    enum ChannelSite: CaseIterable {
        case r, gr, gb, b
    }

    /// Build one channel's thumbnail at `targetSide × targetSide`. The
    /// size is clamped to `min(width/2, height/2)`.
    static func thumbnail(
        dng: DNGFrame,
        site: ChannelSite,
        targetSide: Int
    ) -> PerChannelThumb {
        let w = dng.width
        let h = dng.height
        let black = dng.blackLevel
        let white = dng.whiteLevel
        let span = max(1.0, white - black)
        let sw = w / 2
        let sh = h / 2
        let side = max(1, min(targetSide, min(sw, sh)))
        let (ox, oy) = sitePos(pattern: dng.cfaPattern, site: site)

        func at(_ qi: Int, _ qj: Int) -> Double {
            let x = qi * 2 + ox
            let y = qj * 2 + oy
            return Double(dng.pixels[y * w + x])
        }

        func norm(_ v: Double) -> Double {
            max(0, min(1, (v - black) / span))
        }

        var pixels = [Double](repeating: 0, count: side * side)
        for tj in 0..<side {
            let qj0 = (tj * sh) / side
            let qj1 = max(qj0 + 1, ((tj + 1) * sh) / side)
            for ti in 0..<side {
                let qi0 = (ti * sw) / side
                let qi1 = max(qi0 + 1, ((ti + 1) * sw) / side)
                let n = (qi1 - qi0) * (qj1 - qj0)
                var acc = 0.0
                for qj in qj0..<qj1 {
                    for qi in qi0..<qi1 {
                        acc += at(qi, qj)
                    }
                }
                pixels[tj * side + ti] = norm(acc / Double(n))
            }
        }
        return PerChannelThumb(side: side, pixels: pixels)
    }

    /// Four thumbnails for one capture.
    static func capturePreview(dng: DNGFrame, side: Int) -> CapturePreview {
        CapturePreview(
            r:  thumbnail(dng: dng, site: .r,  targetSide: side),
            gr: thumbnail(dng: dng, site: .gr, targetSide: side),
            gb: thumbnail(dng: dng, site: .gb, targetSide: side),
            b:  thumbnail(dng: dng, site: .b,  targetSide: side)
        )
    }

    /// Both captures' previews. Stage-1 UI calls this once per capture pair.
    static func twoCapturePreview(
        dngA: DNGFrame,
        dngB: DNGFrame,
        side: Int
    ) -> TwoCapturePreview {
        TwoCapturePreview(
            captureA: capturePreview(dng: dngA, side: side),
            captureB: capturePreview(dng: dngB, side: side),
            thumbSide: side
        )
    }

    /// @(dx, dy)@ offset into a 2×2 quad for the given site under a
    /// CFA pattern. Returns values in {0, 1}.
    private static func sitePos(
        pattern: CFAPattern,
        site: ChannelSite
    ) -> (Int, Int) {
        switch (pattern, site) {
        case (.rggb, .r):  return (0, 0)
        case (.rggb, .gr): return (1, 0)
        case (.rggb, .gb): return (0, 1)
        case (.rggb, .b):  return (1, 1)
        case (.bggr, .b):  return (0, 0)
        case (.bggr, .gb): return (1, 0)
        case (.bggr, .gr): return (0, 1)
        case (.bggr, .r):  return (1, 1)
        case (.grbg, .gr): return (0, 0)
        case (.grbg, .r):  return (1, 0)
        case (.grbg, .b):  return (0, 1)
        case (.grbg, .gb): return (1, 1)
        case (.gbrg, .gb): return (0, 0)
        case (.gbrg, .b):  return (1, 0)
        case (.gbrg, .r):  return (0, 1)
        case (.gbrg, .gr): return (1, 1)
        }
    }
}

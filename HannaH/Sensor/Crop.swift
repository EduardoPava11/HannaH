import Foundation

/// Rectangular subregion of a sensor pixel buffer. Swift mirror of
/// `Hannah.Crop.CropRect`.
///
/// Invariant: `centerSquareCrop` guarantees even `x` and `y`, so
/// Bayer 2×2 supercell alignment is preserved.
struct CropRect: Sendable, Equatable {
    let x: Int
    let y: Int
    let w: Int
    let h: Int
}

enum Crop {

    /// Side length of the square crop for given sensor dimensions.
    /// Rounded DOWN to an even number so Bayer supercells stay aligned.
    static func squareSideFor(width: Int, height: Int) -> Int {
        let s = min(width, height)
        return s - (s % 2)
    }

    /// Center square crop rect. Offsets snapped to even so `qR` stays
    /// at `(even, even)` — CFA pattern identity preserved.
    static func centerSquareCrop(dng: DNGFrame) -> CropRect {
        let w = dng.width
        let h = dng.height
        let s = squareSideFor(width: w, height: h)
        let dx = (w - s) / 2
        let dy = (h - s) / 2
        let dxEven = dx - (dx % 2)
        let dyEven = dy - (dy % 2)
        return CropRect(x: dxEven, y: dyEven, w: s, h: s)
    }

    /// Apply a `CropRect` to a DNG. Returns a new DNG with adjusted
    /// dimensions and pixel buffer; all metadata preserved
    /// (CFA pattern, noise, calibration fields).
    ///
    /// Identity on a crop that equals the full frame (fast path).
    static func apply(rect: CropRect, dng: DNGFrame) -> DNGFrame {
        if rect.x == 0 && rect.y == 0
            && rect.w == dng.width && rect.h == dng.height {
            return dng
        }
        let w = dng.width
        let ww = rect.w
        let hh = rect.h
        var newPixels = [UInt16](repeating: 0, count: ww * hh)
        for j in 0..<hh {
            let srcRow = (rect.y + j) * w + rect.x
            let dstRow = j * ww
            for i in 0..<ww {
                newPixels[dstRow + i] = dng.pixels[srcRow + i]
            }
        }
        return DNGFrame(
            width: ww,
            height: hh,
            cfaPattern: dng.cfaPattern,
            bitsPerSample: dng.bitsPerSample,
            blackLevel: dng.blackLevel,
            whiteLevel: dng.whiteLevel,
            exposureSec: dng.exposureSec,
            iso: dng.iso,
            noiseR: dng.noiseR,
            noiseGr: dng.noiseGr,
            noiseGb: dng.noiseGb,
            noiseB: dng.noiseB,
            baselineExposureEv: dng.baselineExposureEv,
            analogGain: dng.analogGain,
            pixels: newPixels
        )
    }

    /// Convenience: center-square-crop a DNG in one call.
    static func centerSquare(_ dng: DNGFrame) -> DNGFrame {
        apply(rect: centerSquareCrop(dng: dng), dng: dng)
    }
}

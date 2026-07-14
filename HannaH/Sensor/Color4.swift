import Foundation

/// Four independent color samples at native Bayer sites. Swift mirror
/// of `Hannah.Color.Color4`.
///
/// T (frame index) is NOT a field here — it's carried alongside via
/// `FrameIndex`. Palette selection operates in pure 4D color space.
struct Color4<Value>: Sendable where Value: Sendable {
    var r: Value
    var gr: Value
    var gb: Value
    var b: Value

    func map<T>(_ f: (Value) -> T) -> Color4<T> where T: Sendable {
        Color4<T>(r: f(r), gr: f(gr), gb: f(gb), b: f(b))
    }
}

extension Color4: Equatable where Value: Equatable {}

/// A sample's frame label in the 64-frame output sequence. Swift
/// mirror of `Hannah.Color.FrameIndex`.
struct FrameIndex: Sendable, Equatable, Hashable {
    var value: Int

    /// Normalize to `[0, 1]`. Returns 0 when `totalFrames <= 1`.
    func normalized(totalFrames: Int) -> Double {
        guard totalFrames > 1 else { return 0 }
        return Double(value) / Double(totalFrames - 1)
    }

    /// Inverse of `normalized`. Rounds to the nearest integer.
    static func fromNormalized(_ u: Double, totalFrames: Int) -> FrameIndex {
        guard totalFrames > 1 else { return FrameIndex(value: 0) }
        let raw = (u * Double(totalFrames - 1)).rounded()
        return FrameIndex(value: Int(raw))
    }
}

// MARK: - Common operations on Uncertain-valued Color4

extension Color4 where Value == Uncertain {
    /// Inverse-variance weighted mean of `gr` and `gb`, producing the
    /// Gr+Gb → G reduction used at GIF-palette-write time. This is
    /// the ONLY place the two green sites merge.
    func collapseToRGB() -> (r: Uncertain, g: Uncertain, b: Uncertain) {
        let g = Uncertain.weightedMean([gr, gb])
        return (r, g, b)
    }
}

extension Color4 where Value == Double {
    /// Arithmetic (Gr + Gb) / 2 collapse for plain-Double samples.
    func collapseToRGB() -> (r: Double, g: Double, b: Double) {
        (r, (gr + gb) / 2, b)
    }
}

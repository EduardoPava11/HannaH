import Foundation

/// Linearly interpolate K frames between two S×S T4D point grids.
/// Mirror of `Hannah.Pipeline.interpolateFrames`.
enum InterpolateFrames {
    static func interpolate(k: Int, ptsA: [T4D], ptsB: [T4D]) -> [[T4D]] {
        precondition(ptsA.count == ptsB.count, "A and B must match in length")
        guard k > 1 else { return [ptsA] }
        var frames: [[T4D]] = []
        frames.reserveCapacity(k)
        for f in 0..<k {
            let alpha = Double(f) / Double(k - 1)
            var frame = [T4D](repeating: .zero, count: ptsA.count)
            frame.withUnsafeMutableBufferPointer { buf in
                for i in 0..<ptsA.count {
                    let a = ptsA[i]
                    let b = ptsB[i]
                    buf[i] = T4D(
                        r: (1 - alpha) * a.r + alpha * b.r,
                        g: (1 - alpha) * a.g + alpha * b.g,
                        b: (1 - alpha) * a.b + alpha * b.b,
                        t: (1 - alpha) * a.t + alpha * b.t
                    )
                }
            }
            frames.append(frame)
        }
        return frames
    }
}

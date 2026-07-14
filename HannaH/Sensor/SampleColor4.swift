import Foundation

/// 4-color sampler for the Color4 pipeline. Swift mirror of
/// `Hannah.Pipeline.sampleColor4FromDNG`.
///
/// Produces a `Color4<Uncertain>` grid of the configured pyramid size
/// (S × S). Each output "pixel" is the box-average of every Bayer
/// quad falling in its tile; sigma shrinks as `1 / sqrt(nQuads)`
/// under the independent-Poisson combiner.
///
/// Pipeline order at this stage:
///   1. center-square crop (so nQuads/pixel is symmetric per axis)
///   2. per-channel box-average over the quads in each tile
///   3. quadrature-combine variance, normalize value
///
/// The four Bayer channels (R, Gr, Gb, B) are kept strictly
/// independent; no debayer.
enum SampleColor4 {

    static func sample(
        config: HannahConfig,
        dng dngRaw: DNGFrame
    ) -> [Color4<Uncertain>] {
        // Center-square crop first. Identity on already-square input.
        let dng = Crop.centerSquare(dngRaw)

        let s = config.level.s
        let w = dng.width
        let h = dng.height
        let black = dng.blackLevel
        let white = dng.whiteLevel
        let gain = dng.analogGain
        let wq = w / 2
        let hq = h / 2

        func raw(_ i: Int, _ j: Int) -> Double {
            Double(dng.pixels[j * w + i])
        }
        func elecs(_ x: Double) -> Double { gain * max(0, x - black) }
        func varElec(_ ch: BayerChannel, _ x: Double) -> Double {
            electronVariance(
                qeModel: config.qeModel,
                profile: dng.noiseProfile(for: ch),
                channel: ch,
                mu: elecs(x)
            )
        }
        func normalize(_ x: Double) -> Double {
            let denom = max(1, white - black)
            return max(0, min(1, (x - black) / denom))
        }

        var result = [Color4<Uncertain>]()
        result.reserveCapacity(s * s)
        for si in 0..<s {
            for sj in 0..<s {
                let qi0 = (si * wq) / s
                let qi1 = max(qi0 + 1, ((si + 1) * wq) / s)
                let qj0 = (sj * hq) / s
                let qj1 = max(qj0 + 1, ((sj + 1) * hq) / s)

                var sumR: Double = 0
                var sumGr: Double = 0
                var sumGb: Double = 0
                var sumB: Double = 0
                for qi in qi0..<qi1 {
                    for qj in qj0..<qj1 {
                        let i0 = 2 * qi
                        let j0 = 2 * qj
                        sumR  += raw(i0,     j0)
                        sumGr += raw(i0 + 1, j0)
                        sumGb += raw(i0,     j0 + 1)
                        sumB  += raw(i0 + 1, j0 + 1)
                    }
                }
                let nQuads = (qi1 - qi0) * (qj1 - qj0)
                let nD = Double(nQuads)
                let avgR  = sumR  / nD
                let avgGr = sumGr / nD
                let avgGb = sumGb / nD
                let avgB  = sumB  / nD

                let vR   = nQuads <= 1 ? varElec(.r,  avgR)  : max(1, varElec(.r,  avgR)  / nD)
                let vGr  = nQuads <= 1 ? varElec(.gr, avgGr) : max(1, varElec(.gr, avgGr) / nD)
                let vGb  = nQuads <= 1 ? varElec(.gb, avgGb) : max(1, varElec(.gb, avgGb) / nD)
                let vB   = nQuads <= 1 ? varElec(.b,  avgB)  : max(1, varElec(.b,  avgB)  / nD)

                result.append(Color4(
                    r:  Uncertain(value: normalize(avgR),  sigma: vR.squareRoot()),
                    gr: Uncertain(value: normalize(avgGr), sigma: vGr.squareRoot()),
                    gb: Uncertain(value: normalize(avgGb), sigma: vGb.squareRoot()),
                    b:  Uncertain(value: normalize(avgB),  sigma: vB.squareRoot())
                ))
            }
        }
        return result
    }

    /// Run 2 → `nFrames` frame synthesis per-pixel. Each element of
    /// the returned array is one frame's full sample grid (length S²).
    /// Uses `FrameInferenceSynth` per channel.
    static func synthesizeFrames(
        strategy: FrameInference,
        nFrames: Int,
        ptsA: [Color4<Uncertain>],
        ptsB: [Color4<Uncertain>]
    ) -> [[Color4<Uncertain>]] {
        precondition(ptsA.count == ptsB.count, "endpoint grids must match in length")
        guard nFrames >= 2 else { return [ptsA] }
        let nPixels = ptsA.count

        // Per-pixel per-channel synthesis → 4 arrays of length nFrames each.
        var perPixelFrames = [[Color4<Uncertain>]](
            repeating: [Color4<Uncertain>](
                repeating: Color4<Uncertain>(
                    r: Uncertain(value: 0, sigma: 0),
                    gr: Uncertain(value: 0, sigma: 0),
                    gb: Uncertain(value: 0, sigma: 0),
                    b: Uncertain(value: 0, sigma: 0)
                ),
                count: nFrames
            ),
            count: nPixels
        )

        for p in 0..<nPixels {
            let a = ptsA[p]
            let b = ptsB[p]
            let rs  = FrameInferenceSynth.synthesizeUncertainScalar(strategy: strategy, nFrames: nFrames, a: a.r,  b: b.r)
            let grs = FrameInferenceSynth.synthesizeUncertainScalar(strategy: strategy, nFrames: nFrames, a: a.gr, b: b.gr)
            let gbs = FrameInferenceSynth.synthesizeUncertainScalar(strategy: strategy, nFrames: nFrames, a: a.gb, b: b.gb)
            let bs  = FrameInferenceSynth.synthesizeUncertainScalar(strategy: strategy, nFrames: nFrames, a: a.b,  b: b.b)
            for f in 0..<nFrames {
                perPixelFrames[p][f] = Color4(r: rs[f], gr: grs[f], gb: gbs[f], b: bs[f])
            }
        }

        // Pivot into per-frame grids.
        var perFrameGrids = [[Color4<Uncertain>]](
            repeating: [],
            count: nFrames
        )
        for f in 0..<nFrames {
            var grid = [Color4<Uncertain>]()
            grid.reserveCapacity(nPixels)
            for p in 0..<nPixels {
                grid.append(perPixelFrames[p][f])
            }
            perFrameGrids[f] = grid
        }
        return perFrameGrids
    }
}

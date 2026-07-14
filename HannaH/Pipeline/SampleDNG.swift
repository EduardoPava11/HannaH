import Foundation

/// Downsample a DNG to the target level's S×S grid of (R, G, B, T)
/// points. Mirror of `Hannah.Pipeline.sampleDNG`. Dispatches on
/// `config.bayerSampler`.
enum SampleDNG {
    static func sample(
        config: HannahConfig,
        dng: DNGFrame,
        tCapture: Double,
        whiteLevelNorm: Bool = true
    ) -> [T4D] {
        switch config.bayerSampler {
        case .singleQuad:
            return singleQuad(config: config, dng: dng, tCapture: tCapture, whiteLevelNorm: whiteLevelNorm)
        case .boxAverageTile:
            return boxAverageTile(config: config, dng: dng, tCapture: tCapture, whiteLevelNorm: whiteLevelNorm)
        }
    }

    /// Original sampler. One 2×2 Bayer quad at the top-left of each
    /// tile; byte-identical to the pre-Phase-1 `sample` function.
    static func singleQuad(
        config: HannahConfig,
        dng: DNGFrame,
        tCapture: Double,
        whiteLevelNorm: Bool = true
    ) -> [T4D] {
        let s = config.level.s
        let w = dng.width
        let h = dng.height
        let black = dng.blackLevel
        let white = dng.whiteLevel
        let gain = dng.analogGain
        let tExp = dng.exposureSec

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
            if whiteLevelNorm {
                let denom = max(1, white - black)
                return max(0, min(1, (x - black) / denom))
            }
            return x
        }

        var result = [T4D](repeating: .zero, count: s * s)
        result.withUnsafeMutableBufferPointer { buf in
            for k in 0..<(s * s) {
                let si = k / s
                let sj = k % s
                let qi = (si * (w / 2)) / s
                let qj = (sj * (h / 2)) / s
                let i0 = 2 * qi
                let j0 = 2 * qj
                let r  = raw(i0,     j0)
                let gr = raw(i0 + 1, j0)
                let gb = raw(i0,     j0 + 1)
                let b  = raw(i0 + 1, j0 + 1)

                let tR  = EstimateT.apply(estimator: config.estimator, channel: .r,  tExp: tExp, nHat: elecs(r),  varN: varElec(.r,  r))
                let tGr = EstimateT.apply(estimator: config.estimator, channel: .gr, tExp: tExp, nHat: elecs(gr), varN: varElec(.gr, gr))
                let tGb = EstimateT.apply(estimator: config.estimator, channel: .gb, tExp: tExp, nHat: elecs(gb), varN: varElec(.gb, gb))
                let tB  = EstimateT.apply(estimator: config.estimator, channel: .b,  tExp: tExp, nHat: elecs(b),  varN: varElec(.b,  b))
                let tPix = Uncertain.weightedMean([tR, tGr, tGb, tB])
                let tShiftedValue = tPix.value + tCapture

                let rN  = normalize(r)
                let grN = normalize(gr)
                let gbN = normalize(gb)
                let bN  = normalize(b)
                let gN  = (grN + gbN) / 2.0

                buf[k] = T4D(r: rN, g: gN, b: bN, t: tShiftedValue)
            }
        }
        return result
    }

    /// Box-average sampler. For each output pixel, average every Bayer
    /// quad in the tile `[qi0, qi1) × [qj0, qj1)`. Variance shrinks as
    /// `1 / nQuads`. Mirror of `Hannah.Pipeline.sampleBoxAverageTile`.
    ///
    /// When a tile contains exactly one quad (`w / 2 == s && h / 2 == s`)
    /// this is byte-identical to `singleQuad`.
    static func boxAverageTile(
        config: HannahConfig,
        dng: DNGFrame,
        tCapture: Double,
        whiteLevelNorm: Bool = true
    ) -> [T4D] {
        let s = config.level.s
        let w = dng.width
        let h = dng.height
        let black = dng.blackLevel
        let white = dng.whiteLevel
        let gain = dng.analogGain
        let tExp = dng.exposureSec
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
            if whiteLevelNorm {
                let denom = max(1, white - black)
                return max(0, min(1, (x - black) / denom))
            }
            return x
        }

        var result = [T4D](repeating: .zero, count: s * s)
        result.withUnsafeMutableBufferPointer { buf in
            for k in 0..<(s * s) {
                let si = k / s
                let sj = k % s
                let qi0 = (si * wq) / s
                let qi1 = max(qi0 + 1, ((si + 1) * wq) / s)
                let qj0 = (sj * hq) / s
                let qj1 = max(qj0 + 1, ((sj + 1) * hq) / s)

                var sumR: Double = 0, sumGr: Double = 0
                var sumGb: Double = 0, sumB: Double = 0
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

                // Mirror of Haskell: at 1×1 use varElec directly so the
                // collapse is byte-exact; above that, Var(mean) = Var/n.
                let vR   = nQuads <= 1 ? varElec(.r,  avgR)  : max(1, varElec(.r,  avgR)  / nD)
                let vGr  = nQuads <= 1 ? varElec(.gr, avgGr) : max(1, varElec(.gr, avgGr) / nD)
                let vGb  = nQuads <= 1 ? varElec(.gb, avgGb) : max(1, varElec(.gb, avgGb) / nD)
                let vB   = nQuads <= 1 ? varElec(.b,  avgB)  : max(1, varElec(.b,  avgB)  / nD)

                let tR  = EstimateT.apply(estimator: config.estimator, channel: .r,  tExp: tExp, nHat: elecs(avgR),  varN: vR)
                let tGr = EstimateT.apply(estimator: config.estimator, channel: .gr, tExp: tExp, nHat: elecs(avgGr), varN: vGr)
                let tGb = EstimateT.apply(estimator: config.estimator, channel: .gb, tExp: tExp, nHat: elecs(avgGb), varN: vGb)
                let tB  = EstimateT.apply(estimator: config.estimator, channel: .b,  tExp: tExp, nHat: elecs(avgB),  varN: vB)
                let tPix = Uncertain.weightedMean([tR, tGr, tGb, tB])
                let tShiftedValue = tPix.value + tCapture

                let rN  = normalize(avgR)
                let grN = normalize(avgGr)
                let gbN = normalize(avgGb)
                let bN  = normalize(avgB)
                let gN  = (grN + gbN) / 2.0

                buf[k] = T4D(r: rN, g: gN, b: bN, t: tShiftedValue)
            }
        }
        return result
    }
}

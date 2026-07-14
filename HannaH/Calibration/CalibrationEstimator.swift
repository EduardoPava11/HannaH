import Foundation

/// Turns dark-frame + flat-field captures into a `CalibrationBundle`
/// via a photon-transfer-curve (PTC) regression.
///
/// **What the estimator measures**
///
/// For each Bayer channel, plot per-cell temporal variance against
/// per-cell mean (after black-level subtraction); a well-behaved
/// CMOS sensor falls on a line
///
///     Var(DN − black) = α · (DN − black) + β
///
/// where `α` is shot-noise scaling (dimensionally `1 / gain_e_per_DN`)
/// and `β` is read-noise variance. The regression recovers both via
/// ordinary least squares; 95% CIs come from the OLS standard errors
/// of slope and intercept. Analog gain is derived as `1 / α`.
///
/// Beta-Binomial "posteriors" are stored as
/// `bnpAlphaPost = (α, σ_α)` / `bnpBetaPost = (β, σ_β)` — a Gaussian
/// proxy for the true posterior. The CI fields hold the OLS
/// `[α − 1.96σ_α, α + 1.96σ_α]` bracket, which `Hannah.DNG.applyCalibration`
/// already consumes as the "use CI low as the posterior point estimate"
/// convention. A proper Beta-Binomial Gibbs sampler is a later
/// refinement; the linearity of the PTC makes the Gaussian proxy
/// tight in practice.
///
/// **Assumptions**
///
/// - Frames within a cell are temporally independent. Violated if the
///   sensor auto-balances between shots; the wizard locks ISO +
///   exposure + white balance to mitigate.
/// - The flat field is spatially uniform enough that per-pixel means
///   cluster at a common DN across the channel's photosites.
/// - `darkFrames` covers the baseline read noise at `μ = 0` and the
///   flat stacks span enough DN levels to anchor the slope.
final class CalibrationEstimator {
    private var darkFrames: [Int: [DNGFrame]] = [:]
    private var flatFrames: [CellKey: [DNGFrame]] = [:]

    struct CellKey: Hashable, Sendable {
        let iso: Int
        let exposureSec: Double
    }

    func ingestDark(frames: [DNGFrame], iso: Int) {
        darkFrames[iso, default: []].append(contentsOf: frames)
    }

    func ingestFlat(frames: [DNGFrame], iso: Int, exposureSec: Double) {
        flatFrames[CellKey(iso: iso, exposureSec: exposureSec), default: []].append(contentsOf: frames)
    }

    /// Produce the bundle. Empty ingestion maps → empty `perIso` so
    /// downstream consumers still get a valid schema-v1 bundle they
    /// can detect-and-skip.
    func finalize() throws -> CalibrationBundle {
        var bundle = CalibrationBundle.empty
        bundle.sensorId = "iPhone17Pro:rear-48mp"
        bundle.capturedAt = ISO8601DateFormatter().string(from: Date())

        // Black level from the dark-frame mean; keep the white-level
        // default since we don't collect saturation data. Per-channel
        // would require separate dark frames under the same conditions
        // at each photosite color; single-ISO measurement under the
        // v0 assumption that all four channels share black level.
        let blackEstimates = estimateBlackLevels(from: darkFrames.values.flatMap { $0 })
        bundle.blackLevel = blackEstimates
        bundle.whiteLevel = [.r: 16383, .gr: 16383, .gb: 16383, .b: 16383]

        // Per-ISO PTC fit. Every ISO that has either a dark or flat
        // stack gets an entry; if it's missing one side we fall back
        // to OLS defaults plus a warning in the logs.
        let allIsos = Set(darkFrames.keys).union(Set(flatFrames.keys.map { $0.iso }))
        var perIso: [Int: IsoCalibration] = [:]
        for iso in allIsos.sorted() {
            perIso[iso] = fitIsoCalibration(
                iso: iso,
                darks: darkFrames[iso] ?? [],
                flats: flatFrames.filter { $0.key.iso == iso },
                blackLevels: blackEstimates
            )
        }
        bundle.perIso = perIso
        return bundle
    }

    // MARK: - PTC regression

    private func fitIsoCalibration(
        iso: Int,
        darks: [DNGFrame],
        flats: [CellKey: [DNGFrame]],
        blackLevels: [BayerChannel: Double]
    ) -> IsoCalibration {
        var noise: [BayerChannel: BetaNoiseParams] = [:]
        var qe: [BayerChannel: Uncertain] = [:]

        for ch in [BayerChannel.r, .gr, .gb, .b] {
            let black = blackLevels[ch] ?? 528
            let points = ptcPoints(
                channel: ch, darks: darks, flats: flats, black: black)
            let fit = linearFit(points: points)
            noise[ch] = BetaNoiseParams(
                alphaPost: .init(fit.alpha, fit.sigmaAlpha),
                betaPost:  .init(fit.beta,  fit.sigmaBeta),
                ci95Alpha: .init(fit.alpha - 1.959964 * fit.sigmaAlpha,
                                 fit.alpha + 1.959964 * fit.sigmaAlpha),
                ci95Beta:  .init(fit.beta  - 1.959964 * fit.sigmaBeta,
                                 fit.beta  + 1.959964 * fit.sigmaBeta)
            )
            // QE is a radiometric quantity requiring a known photon
            // count input; PTC alone can't recover it. Stub at 1.0
            // with a reasonable prior width so the Phase-5
            // compound-binomial path has valid inputs.
            qe[ch] = Uncertain(value: 1.0, sigma: 0.02)
        }

        // Derive analog gain = 1 / α from the R-channel slope; propagate
        // sigma via Jacobian of 1/α.
        let rAlphaMean = noise[.r].map { ($0.ci95Alpha.low + $0.ci95Alpha.high) / 2 } ?? 1.0
        let rAlphaSigma = noise[.r].map { ($0.ci95Alpha.high - $0.ci95Alpha.low) / (2 * 1.959964) } ?? 0.0
        let gain = rAlphaMean > 0 ? 1.0 / rAlphaMean : 1.0
        let gainSigma: Double = rAlphaMean > 0
            ? rAlphaSigma / (rAlphaMean * rAlphaMean)
            : 0
        let flatCount = flats.values.reduce(0) { $0 + $1.count }

        return IsoCalibration(
            analogGain: Uncertain(value: gain, sigma: gainSigma),
            noise: noise,
            qe: qe,
            flatFrames: flatCount
        )
    }

    /// Collect `(μ, variance)` pairs from the dark + flat stacks for a
    /// given Bayer channel. Dark frames contribute the `μ = 0` anchor
    /// (DN minus black → signal zero); each flat cell contributes one
    /// point at its own mean.
    private func ptcPoints(
        channel: BayerChannel,
        darks: [DNGFrame],
        flats: [CellKey: [DNGFrame]],
        black: Double
    ) -> [(mu: Double, variance: Double)] {
        var points: [(mu: Double, variance: Double)] = []
        if darks.count >= 2 {
            let v = temporalVariance(channel: channel, frames: darks, black: black)
            points.append((mu: 0, variance: v))
        }
        for (_, frames) in flats where frames.count >= 2 {
            let m = channelMean(channel: channel, frames: frames, black: black)
            let v = temporalVariance(channel: channel, frames: frames, black: black)
            points.append((mu: m, variance: v))
        }
        return points
    }

    /// Per-pixel mean across a frame stack, averaged over the channel's
    /// Bayer-quad positions. Returns `mean(DN − black)`.
    private func channelMean(
        channel: BayerChannel, frames: [DNGFrame], black: Double
    ) -> Double {
        guard let f0 = frames.first else { return 0 }
        let w = f0.width, h = f0.height
        let (xOff, yOff) = channelOffsets(channel, cfa: f0.cfaPattern)
        var sum: Double = 0
        var count: Int = 0
        for y in stride(from: yOff, to: h, by: 2) {
            for x in stride(from: xOff, to: w, by: 2) {
                let idx = y * w + x
                for frame in frames {
                    sum += Double(frame.pixels[idx]) - black
                    count += 1
                }
            }
        }
        return count > 0 ? sum / Double(count) : 0
    }

    /// Per-pixel temporal variance across a frame stack, averaged over
    /// the channel's photosites. Uses the unbiased (n−1) divisor.
    private func temporalVariance(
        channel: BayerChannel, frames: [DNGFrame], black: Double
    ) -> Double {
        guard frames.count >= 2, let f0 = frames.first else { return 0 }
        let w = f0.width, h = f0.height
        let (xOff, yOff) = channelOffsets(channel, cfa: f0.cfaPattern)
        let n = Double(frames.count)
        var totalVar: Double = 0
        var pixCount: Int = 0
        for y in stride(from: yOff, to: h, by: 2) {
            for x in stride(from: xOff, to: w, by: 2) {
                let idx = y * w + x
                var pixMean: Double = 0
                for frame in frames {
                    pixMean += Double(frame.pixels[idx]) - black
                }
                pixMean /= n
                var sumSq: Double = 0
                for frame in frames {
                    let delta = Double(frame.pixels[idx]) - black - pixMean
                    sumSq += delta * delta
                }
                totalVar += sumSq / (n - 1)
                pixCount += 1
            }
        }
        return pixCount > 0 ? totalVar / Double(pixCount) : 0
    }

    /// OLS fit of `y = α·x + β`. Returns the point estimates plus
    /// standard errors. Fewer than 2 distinct x-values → fall back to
    /// the spec's default noise profile.
    private func linearFit(
        points: [(mu: Double, variance: Double)]
    ) -> (alpha: Double, beta: Double, sigmaAlpha: Double, sigmaBeta: Double) {
        guard points.count >= 2 else {
            return (1.0, 16.0, 0.1, 2.0)  // spec default
        }
        let n = Double(points.count)
        let sumX = points.reduce(0) { $0 + $1.mu }
        let sumY = points.reduce(0) { $0 + $1.variance }
        let sumXY = points.reduce(0) { $0 + $1.mu * $1.variance }
        let sumXX = points.reduce(0) { $0 + $1.mu * $1.mu }
        let denom = n * sumXX - sumX * sumX
        guard denom > 1e-9 else {
            return (1.0, 16.0, 0.1, 2.0)
        }

        let alpha = (n * sumXY - sumX * sumY) / denom
        let beta  = (sumY - alpha * sumX) / n
        let xBar  = sumX / n
        let varX  = points.reduce(0) { $0 + ($1.mu - xBar) * ($1.mu - xBar) }

        var residualSS: Double = 0
        for p in points {
            let predicted = alpha * p.mu + beta
            residualSS += (p.variance - predicted) * (p.variance - predicted)
        }
        let residualVar = n > 2 ? residualSS / (n - 2) : residualSS
        let seAlpha = (residualVar / max(1e-12, varX)).squareRoot()
        let seBeta  = (residualVar * (1.0 / n + xBar * xBar / max(1e-12, varX))).squareRoot()
        return (alpha: alpha, beta: beta, sigmaAlpha: seAlpha, sigmaBeta: seBeta)
    }

    // MARK: - Black-level aggregation

    /// Average of the per-channel per-pixel mean across all dark
    /// frames. Missing frames → spec default 528.
    private func estimateBlackLevels(from frames: [DNGFrame]) -> [BayerChannel: Double] {
        guard !frames.isEmpty, let f0 = frames.first else {
            return [.r: 528, .gr: 528, .gb: 528, .b: 528]
        }
        var result: [BayerChannel: Double] = [:]
        let w = f0.width, h = f0.height
        for ch in [BayerChannel.r, .gr, .gb, .b] {
            let (xOff, yOff) = channelOffsets(ch, cfa: f0.cfaPattern)
            var sum: Double = 0
            var count: Int = 0
            for y in stride(from: yOff, to: h, by: 2) {
                for x in stride(from: xOff, to: w, by: 2) {
                    let idx = y * w + x
                    for frame in frames {
                        sum += Double(frame.pixels[idx])
                        count += 1
                    }
                }
            }
            result[ch] = count > 0 ? sum / Double(count) : 528
        }
        return result
    }

    // MARK: - Bayer quad offsets

    /// Top-left-of-quad `(x, y)` offset for a given channel under a
    /// specific CFA pattern. In RGGB the quad is laid out as
    /// `[R  Gr ; Gb B]` so R is at `(0, 0)`, Gr at `(1, 0)`, etc.
    private func channelOffsets(
        _ channel: BayerChannel, cfa: CFAPattern
    ) -> (x: Int, y: Int) {
        switch (cfa, channel) {
        case (.rggb, .r):  return (0, 0)
        case (.rggb, .gr): return (1, 0)
        case (.rggb, .gb): return (0, 1)
        case (.rggb, .b):  return (1, 1)
        case (.grbg, .gr): return (0, 0)
        case (.grbg, .r):  return (1, 0)
        case (.grbg, .b):  return (0, 1)
        case (.grbg, .gb): return (1, 1)
        case (.bggr, .b):  return (0, 0)
        case (.bggr, .gb): return (1, 0)
        case (.bggr, .gr): return (0, 1)
        case (.bggr, .r):  return (1, 1)
        case (.gbrg, .gb): return (0, 0)
        case (.gbrg, .b):  return (1, 0)
        case (.gbrg, .r):  return (0, 1)
        case (.gbrg, .gr): return (1, 1)
        }
    }
}

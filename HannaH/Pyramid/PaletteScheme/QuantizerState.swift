import Foundation

/// Concrete state produced by `fitQuantizer`. Mirror of
/// `Hannah.PaletteScheme.Quantize.QuantizerState`.
struct QuantizerState: @unchecked Sendable {
    let cardinality: Int
    let classify: (T4D) -> Int
    let reconstruct: (Int) -> T4D
}

enum QuantizerFitter {
    /// Build the state a `Quantizer` needs from a bag of per-frame
    /// T4D samples. Some backends are content-independent (e.g.
    /// `tesseract`) and ignore the sample bag; others (e.g.
    /// `axisSplit`) consume it to build adaptive thresholds.
    static func fit(_ q: Quantizer, samples: [T4D]) -> QuantizerState {
        switch q {
        case .tesseract(let n):
            return fitTesseract(n: n)
        case .axisSplit(let rule, let depth):
            return fitAxisSplit(rule: rule, depth: depth, samples: samples)
        case .walsh(let layout):
            return fitWalsh(layout: layout)
        case .oklabCubic(let n):
            return fitOklabCubic(n: n)
        }
    }

    private static func fitTesseract(n: Int) -> QuantizerState {
        precondition(n >= 2, "tesseract n must be >= 2")
        if n == Tesseract4Cell.bins {
            // Canonical tesseract: reuse PaletteTesseract primitives
            // for bit-for-bit agreement with the Haskell laws.
            return QuantizerState(
                cardinality: Tesseract4Cell.cardinality,
                classify: { Tesseract4Cell.quantize($0).cellIndex },
                reconstruct: { Tesseract4Cell.fromIndex($0).reconstruct }
            )
        }
        // Generic N⁴ lattice.
        let card = n * n * n * n
        let classify: (T4D) -> Int = { p in
            func bin(_ x: Double) -> Int {
                let xc = max(0, min(1, x))
                let i = Int((xc * Double(n)).rounded(.down))
                return min(n - 1, max(0, i))
            }
            return bin(p.r) + n * bin(p.g) + n * n * bin(p.b) + n * n * n * bin(p.t)
        }
        let reconstruct: (Int) -> T4D = { i in
            let ctr = { (k: Int) in (Double(k) + 0.5) / Double(n) }
            let cR = i % n
            let i1 = i / n
            let cG = i1 % n
            let i2 = i1 / n
            let cB = i2 % n
            let cT = i2 / n
            return T4D(r: ctr(cR), g: ctr(cG), b: ctr(cB), t: ctr(cT))
        }
        return QuantizerState(cardinality: card, classify: classify, reconstruct: reconstruct)
    }

    // MARK: - QAxisSplit — adaptive recursive median cuts

    private indirect enum ASTree {
        case leaf(Int)
        case node(axis: Axis, pivot: Double, left: ASTree, right: ASTree)
    }

    private static func fitAxisSplit(rule: AxisRule, depth: Int, samples: [T4D]) -> QuantizerState {
        precondition(depth >= 0, "axisSplit depth must be >= 0")
        let card = 1 << depth
        let tree = buildAST(rule: rule, remain: depth, step: 1, bucket: samples, lo: 0, hi: card - 1)
        let leafMap = buildLeafMap(card: card, classify: { classifyAST(tree, $0) }, samples: samples)
        return QuantizerState(
            cardinality: card,
            classify: { classifyAST(tree, $0) },
            reconstruct: { i in
                (i >= 0 && i < card) ? leafMap[i] : T4D(r: 0.5, g: 0.5, b: 0.5, t: 0.5)
            }
        )
    }

    private static func buildAST(
        rule: AxisRule, remain: Int, step: Int, bucket: [T4D], lo: Int, hi: Int
    ) -> ASTree {
        guard remain > 0 else { return .leaf(lo) }
        let axis = AxisSplit.chooseAxis(rule: rule, step: step, bucket: bucket)
        let pivot = bucket.isEmpty ? 0.5 : AxisSplit.axisMedian(axis: axis, bucket: bucket)
        var loB: [T4D] = []
        var hiB: [T4D] = []
        loB.reserveCapacity(bucket.count)
        hiB.reserveCapacity(bucket.count)
        for p in bucket {
            if p.axis(axis) <= pivot { loB.append(p) } else { hiB.append(p) }
        }
        let mid = (lo + hi) / 2
        return .node(
            axis: axis, pivot: pivot,
            left:  buildAST(rule: rule, remain: remain - 1, step: step + 1, bucket: loB, lo: lo, hi: mid),
            right: buildAST(rule: rule, remain: remain - 1, step: step + 1, bucket: hiB, lo: mid + 1, hi: hi)
        )
    }

    private static func classifyAST(_ tree: ASTree, _ p: T4D) -> Int {
        switch tree {
        case .leaf(let i): return i
        case .node(let axis, let pivot, let left, let right):
            return p.axis(axis) <= pivot ? classifyAST(left, p) : classifyAST(right, p)
        }
    }

    private static func buildLeafMap(card: Int, classify: (T4D) -> Int, samples: [T4D]) -> [T4D] {
        var m = [T4D?](repeating: nil, count: card)
        for p in samples {
            let i = classify(p)
            if i >= 0 && i < card && m[i] == nil { m[i] = p }
        }
        let fallback = T4D(r: 0.5, g: 0.5, b: 0.5, t: 0.5)
        return m.map { $0 ?? fallback }
    }

    // MARK: - QWalsh — BitLayout-driven bit-sliced addressing

    private static func fitWalsh(layout: BitLayout) -> QuantizerState {
        let oBits = max(0, layout.originBits)
        let sBits = max(0, layout.splitBits)
        let fBits = max(0, layout.frameBits)
        let card = 1 << (oBits + sBits + fBits)
        let (rBits, gBits, bBits) = distributeSplit(sBits)
        let nOrig = max(1, 1 << oBits)
        let nSplit = max(1, 1 << sBits)
        let nFrame = max(1, 1 << fBits)
        let rN = max(1, 1 << rBits)
        let gN = max(1, 1 << gBits)

        func binX(_ b: Int, _ x: Double) -> Int {
            let nP = max(1, 1 << b)
            let xc = max(0, min(1, x))
            let i = Int((xc * Double(nP)).rounded(.down))
            return max(0, min(nP - 1, i))
        }

        let classify: (T4D) -> Int = { p in
            let origin = oBits == 0 ? 0 : ((p.r + p.g + p.b) > 1.5 ? 1 : 0)
            let rBin = binX(rBits, p.r)
            let gBin = binX(gBits, p.g)
            let bBin = binX(bBits, p.b)
            let splitRaw = rBin + (1 << rBits) * gBin + (1 << rBits) * (1 << gBits) * bBin
            let splitC = max(0, min(nSplit - 1, splitRaw))
            let frameB = binX(fBits, p.t)
            return origin + splitC * nOrig + frameB * nOrig * nSplit
        }

        let reconstruct: (Int) -> T4D = { i in
            let origin = i % nOrig
            let i1 = i / nOrig
            let splitC = i1 % nSplit
            let i2 = i1 / nSplit
            let frameB = i2 % nFrame
            let rBin = splitC % rN
            let i3 = splitC / rN
            let gBin = i3 % gN
            let bBin = i3 / gN
            func ctr(_ k: Int, _ n: Int) -> Double {
                (Double(k) + 0.5) / Double(max(1, n))
            }
            let rV = ctr(rBin, 1 << rBits)
            let gV = ctr(gBin, 1 << gBits)
            let bV = ctr(bBin, 1 << bBits)
            let tV = ctr(frameB, 1 << fBits)
            let shift: Double = origin == 1 ? 0.02 : -0.02
            func clamp01s(_ x: Double) -> Double { max(0, min(1, x + shift)) }
            return T4D(r: clamp01s(rV), g: clamp01s(gV), b: clamp01s(bV), t: tV)
        }
        return QuantizerState(cardinality: card, classify: classify, reconstruct: reconstruct)
    }

    private static func distributeSplit(_ sBits: Int) -> (Int, Int, Int) {
        let q = sBits / 3
        let r = sBits % 3
        switch r {
        case 0: return (q, q, q)
        case 1: return (q + 1, q, q)
        default: return (q + 1, q + 1, q)
        }
    }

    // MARK: - QOklabCubic — N³ lattice in Oklab (drops T by design)

    private static func fitOklabCubic(n: Int) -> QuantizerState {
        precondition(n >= 2, "oklabCubic n must be >= 2")
        let card = n * n * n

        func bin(_ x: Double, _ lo: Double, _ hi: Double) -> Int {
            let xp = (max(lo, min(hi, x)) - lo) / (hi - lo)
            let i = Int((xp * Double(n)).rounded(.down))
            return max(0, min(n - 1, i))
        }

        let classify: (T4D) -> Int = { p in
            let rl = srgbDecode(max(0, min(1, p.r)))
            let gl = srgbDecode(max(0, min(1, p.g)))
            let bl = srgbDecode(max(0, min(1, p.b)))
            let ok = Palette.linearToOklab(r: rl, g: gl, b: bl)
            let lBin = bin(ok.L, 0, 1)
            let aBin = bin(ok.a, -0.5, 0.5)
            let bBin = bin(ok.b, -0.5, 0.5)
            return lBin + n * aBin + n * n * bBin
        }

        let reconstruct: (Int) -> T4D = { i in
            let lBin = i % n
            let i1 = i / n
            let aBin = i1 % n
            let bBin = i1 / n
            func ctr(_ k: Int) -> Double { (Double(k) + 0.5) / Double(n) }
            let l = ctr(lBin)
            let a = ctr(aBin) - 0.5
            let bb = ctr(bBin) - 0.5
            // Oklab → linear → sRGB; T dropped at quantize time, stamp 0.5.
            let (rl, gl, bl) = oklabToLinear(L: l, a: a, b: bb)
            func encode(_ x: Double) -> Double {
                let xc = max(0, min(1, x))
                return xc <= 0.0031308 ? 12.92 * xc : 1.055 * pow(xc, 1.0 / 2.4) - 0.055
            }
            return T4D(r: encode(rl), g: encode(gl), b: encode(bl), t: 0.5)
        }
        return QuantizerState(cardinality: card, classify: classify, reconstruct: reconstruct)
    }

    private static func srgbDecode(_ x: Double) -> Double {
        x <= 0.04045 ? x / 12.92 : pow((x + 0.055) / 1.055, 2.4)
    }

    private static func oklabToLinear(L: Double, a: Double, b: Double) -> (Double, Double, Double) {
        let l_ = L + 0.3963377774 * a + 0.2158037573 * b
        let m_ = L - 0.1055613458 * a - 0.0638541728 * b
        let s_ = L - 0.0894841775 * a - 1.2914855480 * b
        let l3 = l_ * l_ * l_
        let m3 = m_ * m_ * m_
        let s3 = s_ * s_ * s_
        let r =  4.0767416621 * l3 - 3.3077115913 * m3 + 0.2309699292 * s3
        let g = -1.2684380046 * l3 + 2.6097574011 * m3 - 0.3413193965 * s3
        let b = -0.0041960863 * l3 - 0.7034186147 * m3 + 1.7076147010 * s3
        return (r, g, b)
    }
}

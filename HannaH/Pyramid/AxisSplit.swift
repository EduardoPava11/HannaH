import Foundation

/// Axis-aligned 4D palette splitting.  Swift mirror of
/// `Hannah.Palette.AxisSplit` and `hannah-studio/src/axis_split.rs`.
///
/// Every split is taken along exactly one of {R, G, B, T}.  No rotation,
/// no coupled Euclidean distance, no PCA, no KMeans.  This preserves
/// the user-mandated invariant that R, G, B, T are four independent
/// dimensions at every stage of the pipeline.

enum AxisRule: Int, Sendable, CaseIterable, Hashable, Codable {
    /// Axis with the largest intra-bucket variance.
    case maxVariance = 0
    /// Deterministic schedule R→G→B→T→R…
    case roundRobin = 1
    /// Axis with the deepest valley on its 1D marginal histogram.
    case maxBimodality = 2
    /// Axis whose median split produces the largest Oklab L* separation.
    case maxOklabLSpread = 3

    var label: String {
        switch self {
        case .maxVariance:     return "MaxVariance"
        case .roundRobin:      return "RoundRobin"
        case .maxBimodality:   return "MaxBimodality"
        case .maxOklabLSpread: return "MaxOklabLSpread"
        }
    }
}

enum AxisSplit {

    /// Pick the split axis for a bucket under a given rule.
    /// `step` is 1-indexed: step=1 is the L0→L1 root (not used here —
    /// that's Oklab-L); step=2 is the first AxisSplit call, etc.
    static func chooseAxis(rule: AxisRule, step: Int, bucket: [T4D]) -> Axis {
        guard !bucket.isEmpty else { return .r }
        switch rule {
        case .roundRobin:
            let idx = ((step - 1) % 4 + 4) % 4
            return Axis(rawValue: idx) ?? .r
        case .maxVariance:
            return argmaxAxis { axisVariance(axis: $0, bucket: bucket) }
        case .maxBimodality:
            return argmaxAxis { axisBimodality(axis: $0, bucket: bucket) }
        case .maxOklabLSpread:
            return argmaxAxis { axisOklabLSpread(axis: $0, bucket: bucket) }
        }
    }

    /// Axis median.  For even sizes returns the lower middle so both
    /// halves can stay non-empty.
    static func axisMedian(axis: Axis, bucket: [T4D]) -> Double {
        let vs = bucket.map { $0.axis(axis) }.sorted()
        return vs[(vs.count - 1) / 2]
    }

    /// Split a bucket at the axis median: projection ≤ median goes
    /// left, strictly greater goes right.
    static func splitAtMedian(axis: Axis, bucket: [T4D]) -> (lo: [T4D], hi: [T4D]) {
        let med = axisMedian(axis: axis, bucket: bucket)
        var lo: [T4D] = []
        var hi: [T4D] = []
        lo.reserveCapacity(bucket.count)
        hi.reserveCapacity(bucket.count)
        for p in bucket {
            if p.axis(axis) <= med {
                lo.append(p)
            } else {
                hi.append(p)
            }
        }
        return (lo, hi)
    }

    // MARK: - Axis scoring

    static func axisVariance(axis: Axis, bucket: [T4D]) -> Double {
        guard !bucket.isEmpty else { return 0 }
        let n = Double(bucket.count)
        let mu = bucket.map { $0.axis(axis) }.reduce(0, +) / n
        return bucket.map {
            let d = $0.axis(axis) - mu
            return d * d
        }.reduce(0, +) / n
    }

    /// 16-bin valley-depth bimodality on [0, 1].  Returns 0 for
    /// unimodal or flat inputs.
    static func axisBimodality(axis: Axis, bucket: [T4D]) -> Double {
        guard bucket.count >= 2 else { return 0 }
        let nBins = 16
        let n = Double(bucket.count)
        var hist = [Double](repeating: 0, count: nBins)
        for p in bucket {
            let v = p.axis(axis)
            let bin = max(0, min(nBins - 1, Int(v * Double(nBins))))
            hist[bin] += 1.0 / n
        }
        var best = 0.0
        for i in 0..<nBins {
            for j in (i + 2)..<nBins {
                var valley = Double.infinity
                for k in (i + 1)..<j {
                    valley = min(valley, hist[k])
                }
                let score = min(hist[i], hist[j]) - valley
                if score > best { best = score }
            }
        }
        return max(best, 0)
    }

    /// Oklab L* separation between the two halves produced by a median
    /// split along this axis.
    static func axisOklabLSpread(axis: Axis, bucket: [T4D]) -> Double {
        guard bucket.count >= 2 else { return 0 }
        let (lo, hi) = splitAtMedian(axis: axis, bucket: bucket)
        guard !lo.isEmpty, !hi.isEmpty else { return 0 }
        let lLo = Palette.t4dToOklab(centroid(lo)).L
        let lHi = Palette.t4dToOklab(centroid(hi)).L
        return abs(lHi - lLo)
    }

    static func centroid(_ b: [T4D]) -> T4D {
        let n = Double(b.count)
        var s = T4D(r: 0, g: 0, b: 0, t: 0)
        for p in b { s = T4D(r: s.r + p.r, g: s.g + p.g, b: s.b + p.b, t: s.t + p.t) }
        return T4D(r: s.r / n, g: s.g / n, b: s.b / n, t: s.t / n)
    }

    static func argmaxAxis(_ score: (Axis) -> Double) -> Axis {
        var best = Axis.r
        var bestScore = score(.r)
        for a in [Axis.g, .b, .t] {
            let s = score(a)
            if s > bestScore {
                best = a
                bestScore = s
            }
        }
        return best
    }

    // MARK: - Full cascade

    /// One split recorded during the cascade: axis + pivot used to
    /// divide a parent bucket into its two children.  Children land at
    /// `(2*parent, 2*parent+1)` in the next level's palette.
    struct Split: Sendable {
        let axis: Axis
        let pivot: Double
    }

    /// Output of the full cascade: six palettes (L1..L6, sizes 2..64)
    /// plus the axis-split tree used to map any new point to a leaf.
    struct Cascade: Sendable {
        /// `palettes[n]` has `2^n` entries.  Index 0 is empty (L0).
        let palettes: [Palette]
        /// `splits[n]` holds `2^(n-1)` splits (one per parent at step n).
        /// `splits[0]` is empty.  `splits[1]` is the Oklab-L root split
        /// (axis field unused — walker treats step 1 specially).
        let splits: [[Split]]
    }

    /// Build the full 7-level cascade from a set of 4D points (R, G, B,
    /// T).  Each point should have its T coordinate set to its ring
    /// frame's position / 4 so the T-axis participates in splits.
    static func buildCascade(points: [T4D], rule: AxisRule) -> Cascade {
        // L1: Oklab-L* threshold at 0.5.
        var leaf = [UInt8](repeating: 0, count: points.count)
        for (i, p) in points.enumerated() {
            let l = Palette.t4dToOklab(p).L
            leaf[i] = l > 0.5 ? 1 : 0
        }
        var palettes: [Palette] = []
        palettes.append(Palette.make([]))  // L0 placeholder
        palettes.append(centroidsFor(points: points, leaf: leaf, k: 2))

        var splits: [[Split]] = []
        splits.append([])  // step 0
        splits.append([Split(axis: .r, pivot: 0.5)])  // step 1: Oklab-L pseudo

        // Steps 2..6.
        for step in 2...6 {
            let kPrev = 1 << (step - 1)
            var buckets = [[Int]](repeating: [], count: kPrev)
            for (i, ll) in leaf.enumerated() {
                buckets[Int(ll)].append(i)
            }
            var stepSplits: [Split] = []
            stepSplits.reserveCapacity(kPrev)
            var newLeaf = [UInt8](repeating: 0, count: points.count)
            for (parent, bucket) in buckets.enumerated() {
                if bucket.isEmpty {
                    stepSplits.append(Split(axis: .r, pivot: 0.5))
                    continue
                }
                let bucketPts = bucket.map { points[$0] }
                let axis = chooseAxis(rule: rule, step: step, bucket: bucketPts)
                let pivot = axisMedian(axis: axis, bucket: bucketPts)
                stepSplits.append(Split(axis: axis, pivot: pivot))
                for i in bucket {
                    let child: UInt8 = points[i].axis(axis) <= pivot ? 0 : 1
                    newLeaf[i] = UInt8(2 * parent) + child
                }
            }
            palettes.append(centroidsFor(points: points, leaf: newLeaf, k: 2 * kPrev))
            splits.append(stepSplits)
            leaf = newLeaf
        }
        return Cascade(palettes: palettes, splits: splits)
    }

    /// Walk the split tree down to a leaf at `level`.  Root (step 1)
    /// is Oklab-L* threshold at 0.5; subsequent steps use the stored
    /// axis-aligned pivots.
    static func assignLeaf(cascade: Cascade, level: Int, point: T4D) -> Int {
        let lStar = Palette.t4dToOklab(point).L
        var idx = lStar > 0.5 ? 1 : 0
        for step in 2...level {
            guard step < cascade.splits.count else { break }
            let s = cascade.splits[step][idx]
            let v = point.axis(s.axis)
            idx = 2 * idx + (v <= s.pivot ? 0 : 1)
        }
        return idx
    }

    /// Compute centroids of a bucketed point cloud (axis-wise means).
    /// `leaf[i]` identifies which bucket point `i` belongs to.
    /// Empty buckets return `T4D(0, 0, 0, 0.5)` as a neutral fallback.
    static func centroidsFor(points: [T4D], leaf: [UInt8], k: Int) -> Palette {
        var sums = [T4D](repeating: T4D(r: 0, g: 0, b: 0, t: 0), count: k)
        var counts = [Int](repeating: 0, count: k)
        for (i, p) in points.enumerated() {
            let idx = Int(leaf[i])
            sums[idx] = T4D(
                r: sums[idx].r + p.r,
                g: sums[idx].g + p.g,
                b: sums[idx].b + p.b,
                t: sums[idx].t + p.t
            )
            counts[idx] += 1
        }
        let centroids: [T4D] = (0..<k).map { i in
            let n = Double(counts[i])
            guard n > 0 else { return T4D(r: 0, g: 0, b: 0, t: 0.5) }
            return T4D(
                r: sums[i].r / n,
                g: sums[i].g / n,
                b: sums[i].b / n,
                t: sums[i].t / n
            )
        }
        return Palette.make(centroids)
    }
}

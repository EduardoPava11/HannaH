//! Axis-aligned 4D palette splitting — Rust mirror of
//! `Hannah.Palette.AxisSplit`.
//!
//! Every split is taken along exactly one of {R, G, B, T}.  No rotation,
//! no coupled Euclidean distance, no PCA.  Centroids are axis-wise means
//! to keep the four dimensions independent.

use serde::{Deserialize, Serialize};

/// A point in 4D (R, G, B, T) space.  R, G, B are sRGB-space in [0, 1];
/// T is a normalized time coordinate in [0, 1] indexing the 4-frame ring.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub struct T4D {
    pub r: f32,
    pub g: f32,
    pub b: f32,
    pub t: f32,
}

impl T4D {
    pub fn axis(self, a: Axis) -> f32 {
        match a {
            Axis::R => self.r,
            Axis::G => self.g,
            Axis::B => self.b,
            Axis::T => self.t,
        }
    }
}

/// The four independent dimensions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Axis {
    R,
    G,
    B,
    T,
}

impl Axis {
    pub const ALL: [Axis; 4] = [Axis::R, Axis::G, Axis::B, Axis::T];
}

/// User-selectable axis-selection rule.  Matches the Haskell ADT
/// constructor-for-constructor.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum AxisRule {
    /// Pick the axis with the largest intra-bucket variance.
    MaxVariance,
    /// Deterministic schedule R -> G -> B -> T -> R ...
    RoundRobin,
    /// Pick the axis with the deepest valley between the two dominant
    /// modes on its 1D marginal histogram.
    MaxBimodality,
    /// Pick the axis whose median split produces the largest Oklab L*
    /// separation between the two children.
    MaxOklabLSpread,
}

impl AxisRule {
    pub const ALL: [AxisRule; 4] = [
        AxisRule::MaxVariance,
        AxisRule::RoundRobin,
        AxisRule::MaxBimodality,
        AxisRule::MaxOklabLSpread,
    ];

    pub fn label(self) -> &'static str {
        match self {
            AxisRule::MaxVariance => "MaxVariance",
            AxisRule::RoundRobin => "RoundRobin",
            AxisRule::MaxBimodality => "MaxBimodality",
            AxisRule::MaxOklabLSpread => "MaxOklabLSpread",
        }
    }
}

pub type Bucket = Vec<T4D>;

/// Split every parent centroid into two children, doubling the palette.
/// The returned vector has length `2 * parents.len()`, with children of
/// parent `i` at positions `(2*i, 2*i+1)`.  Empty buckets degenerate to
/// two copies of the parent.
pub fn split_palette(
    rule: AxisRule,
    step: usize,
    buckets: &[Bucket],
    parents: &[T4D],
) -> Vec<T4D> {
    debug_assert_eq!(buckets.len(), parents.len());
    let mut out = Vec::with_capacity(2 * parents.len());
    for (parent, bucket) in parents.iter().zip(buckets.iter()) {
        if bucket.is_empty() {
            out.push(*parent);
            out.push(*parent);
            continue;
        }
        let axis = choose_axis(rule, step, bucket);
        let (lo, hi) = split_bucket_at_median(axis, bucket);
        let lo_c = if lo.is_empty() {
            *parent
        } else {
            centroid(&lo)
        };
        let hi_c = if hi.is_empty() {
            *parent
        } else {
            centroid(&hi)
        };
        out.push(lo_c);
        out.push(hi_c);
    }
    out
}

/// Axis-wise arithmetic mean.  Not Euclidean — that would couple axes.
pub fn centroid(b: &[T4D]) -> T4D {
    let n = b.len() as f32;
    let mut s = T4D { r: 0.0, g: 0.0, b: 0.0, t: 0.0 };
    for p in b {
        s.r += p.r;
        s.g += p.g;
        s.b += p.b;
        s.t += p.t;
    }
    T4D {
        r: s.r / n,
        g: s.g / n,
        b: s.b / n,
        t: s.t / n,
    }
}

/// Sample variance along one axis.
pub fn axis_variance(a: Axis, b: &[T4D]) -> f32 {
    if b.is_empty() {
        return 0.0;
    }
    let n = b.len() as f32;
    let mu = b.iter().map(|p| p.axis(a)).sum::<f32>() / n;
    let var = b
        .iter()
        .map(|p| {
            let d = p.axis(a) - mu;
            d * d
        })
        .sum::<f32>()
        / n;
    var
}

/// Valley-depth bimodality score on a 16-bin histogram over [0, 1].
/// Returns 0 for unimodal or flat inputs.
pub fn axis_bimodality(a: Axis, b: &[T4D]) -> f32 {
    if b.len() < 2 {
        return 0.0;
    }
    const N_BINS: usize = 16;
    let n = b.len() as f32;
    let mut hist = [0.0f32; N_BINS];
    for p in b {
        let v = p.axis(a);
        let bin = ((v * N_BINS as f32) as isize).clamp(0, N_BINS as isize - 1) as usize;
        hist[bin] += 1.0 / n;
    }
    let mut best = 0.0f32;
    for i in 0..N_BINS {
        for j in (i + 2)..N_BINS {
            let valley = ((i + 1)..j)
                .map(|k| hist[k])
                .fold(f32::INFINITY, f32::min);
            let score = hist[i].min(hist[j]) - valley;
            if score > best {
                best = score;
            }
        }
    }
    best.max(0.0)
}

/// Oklab L* separation between the two halves produced by a median
/// split along this axis.  Uses axis-wise centroids and then runs
/// sRGB -> linear -> Oklab on the RGB part of each centroid.
pub fn axis_oklab_l_spread(a: Axis, b: &[T4D]) -> f32 {
    if b.len() < 2 {
        return 0.0;
    }
    let (lo, hi) = split_bucket_at_median(a, b);
    if lo.is_empty() || hi.is_empty() {
        return 0.0;
    }
    let l_of = |c: T4D| -> f32 {
        let r = srgb_decode(c.r.clamp(0.0, 1.0));
        let g = srgb_decode(c.g.clamp(0.0, 1.0));
        let bb = srgb_decode(c.b.clamp(0.0, 1.0));
        let lm = 0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * bb;
        let mm = 0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * bb;
        let sm = 0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * bb;
        0.2104542553 * lm.cbrt() + 0.7936177850 * mm.cbrt() - 0.0040720468 * sm.cbrt()
    };
    (l_of(centroid(&hi)) - l_of(centroid(&lo))).abs()
}

fn srgb_decode(c: f32) -> f32 {
    if c <= 0.04045 {
        c / 12.92
    } else {
        ((c + 0.055) / 1.055).powf(2.4)
    }
}

/// Pick the split axis for this bucket under the given rule.
pub fn choose_axis(rule: AxisRule, step: usize, b: &[T4D]) -> Axis {
    match rule {
        AxisRule::RoundRobin => Axis::ALL[(step - 1) % 4],
        AxisRule::MaxVariance => argmax_axis(|a| axis_variance(a, b)),
        AxisRule::MaxBimodality => argmax_axis(|a| axis_bimodality(a, b)),
        AxisRule::MaxOklabLSpread => argmax_axis(|a| axis_oklab_l_spread(a, b)),
    }
}

fn argmax_axis<F: Fn(Axis) -> f32>(f: F) -> Axis {
    let mut best = Axis::R;
    let mut best_score = f(Axis::R);
    for &a in &Axis::ALL[1..] {
        let s = f(a);
        if s > best_score {
            best = a;
            best_score = s;
        }
    }
    best
}

/// Partition a bucket at the axis median: `proj <= median` goes left,
/// strictly greater goes right.  For even sizes the median is the lower
/// middle, keeping both halves non-empty.
pub fn split_bucket_at_median(a: Axis, b: &[T4D]) -> (Bucket, Bucket) {
    let mut projs: Vec<f32> = b.iter().map(|p| p.axis(a)).collect();
    projs.sort_by(|x, y| x.partial_cmp(y).unwrap_or(std::cmp::Ordering::Equal));
    let med = projs[(projs.len() - 1) / 2];
    let mut lo = Vec::new();
    let mut hi = Vec::new();
    for p in b {
        if p.axis(a) <= med {
            lo.push(*p);
        } else {
            hi.push(*p);
        }
    }
    (lo, hi)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pts() -> Vec<T4D> {
        vec![
            T4D { r: 0.1, g: 0.2, b: 0.3, t: 0.0 },
            T4D { r: 0.2, g: 0.1, b: 0.4, t: 0.25 },
            T4D { r: 0.8, g: 0.7, b: 0.5, t: 0.5 },
            T4D { r: 0.9, g: 0.8, b: 0.6, t: 0.75 },
            T4D { r: 0.3, g: 0.3, b: 0.3, t: 0.0 },
            T4D { r: 0.7, g: 0.6, b: 0.5, t: 0.75 },
        ]
    }

    #[test]
    fn split_palette_doubles_size() {
        for &rule in &AxisRule::ALL {
            let parents = vec![T4D { r: 0.5, g: 0.5, b: 0.5, t: 0.5 }];
            let buckets = vec![pts()];
            let out = split_palette(rule, 1, &buckets, &parents);
            assert_eq!(out.len(), 2);
        }
    }

    #[test]
    fn round_robin_cycles_axes() {
        let b = pts();
        assert_eq!(choose_axis(AxisRule::RoundRobin, 1, &b), Axis::R);
        assert_eq!(choose_axis(AxisRule::RoundRobin, 2, &b), Axis::G);
        assert_eq!(choose_axis(AxisRule::RoundRobin, 3, &b), Axis::B);
        assert_eq!(choose_axis(AxisRule::RoundRobin, 4, &b), Axis::T);
        assert_eq!(choose_axis(AxisRule::RoundRobin, 5, &b), Axis::R);
        assert_eq!(choose_axis(AxisRule::RoundRobin, 8, &b), Axis::T);
    }

    #[test]
    fn median_split_is_axis_aligned() {
        let b = pts();
        for &a in &Axis::ALL {
            let (lo, hi) = split_bucket_at_median(a, &b);
            let max_lo = lo.iter().map(|p| p.axis(a)).fold(f32::NEG_INFINITY, f32::max);
            let min_hi = hi.iter().map(|p| p.axis(a)).fold(f32::INFINITY, f32::min);
            if !lo.is_empty() && !hi.is_empty() {
                assert!(max_lo <= min_hi + 1e-6, "non-axis-aligned on {:?}", a);
            }
        }
    }

    #[test]
    fn empty_bucket_degenerates_to_parent_copies() {
        let parent = T4D { r: 0.25, g: 0.5, b: 0.75, t: 0.1 };
        let out = split_palette(AxisRule::MaxVariance, 1, &[vec![]], &[parent]);
        assert_eq!(out, vec![parent, parent]);
    }

    #[test]
    fn t_axis_participates_under_round_robin() {
        let b = pts();
        let (lo, hi) = split_bucket_at_median(Axis::T, &b);
        let t_mean = |v: &[T4D]| -> f32 {
            if v.is_empty() {
                0.0
            } else {
                v.iter().map(|p| p.t).sum::<f32>() / v.len() as f32
            }
        };
        assert!(
            (t_mean(&hi) - t_mean(&lo)).abs() > 0.0,
            "T axis must produce a measurable split"
        );
    }

    #[test]
    fn centroids_stay_in_unit_range() {
        let parents = vec![T4D { r: 0.5, g: 0.5, b: 0.5, t: 0.5 }];
        let buckets = vec![pts()];
        for &rule in &AxisRule::ALL {
            let out = split_palette(rule, 3, &buckets, &parents);
            for c in &out {
                assert!(c.r >= 0.0 && c.r <= 1.0);
                assert!(c.g >= 0.0 && c.g <= 1.0);
                assert!(c.b >= 0.0 && c.b <= 1.0);
                assert!(c.t >= 0.0 && c.t <= 1.0);
            }
        }
    }
}

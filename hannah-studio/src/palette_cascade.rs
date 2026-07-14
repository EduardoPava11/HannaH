//! Full-cascade orchestrator: takes the 4-frame ring of raw L0 frames,
//! runs Oklab-L* binarization, builds a joint 4D point cloud, and
//! progressively doubles the palette from 2 → 64 using axis-aligned
//! splits under the chosen `AxisRule`.
//!
//! The `Cascade` holds everything the UI needs: per-level palette,
//! per-level index plane, and a preview thumbnail per level rendered
//! in the palette colors.  Runs at Studio scale (256² base → 4² L6)
//! for interactive speed; the same logic maps 1:1 to the spec's
//! 1024² → 16² target used by Metal.
//!
//! Internally, each split records `(axis, pivot)` for its parent
//! bucket; per-pixel assignment at display time is then an O(depth)
//! tree walk instead of a re-scan of the point cloud.

use crate::axis_split::{choose_axis, Axis, AxisRule, T4D};
use crate::pyramid::{oklab_l, InvGroup, RawFrame, Srgb8};

/// Studio scale — fast enough to run inline every frame.
pub const STUDIO_BASE: usize = 256;

/// Spatial side at each Studio level.  L0 = 256, L1 = 128, …, L6 = 4.
pub const STUDIO_SIDES: [usize; 7] = [256, 128, 64, 32, 16, 8, 4];

/// Palette size at each level.  L0 has no palette (0); L1..L6 double.
pub const STUDIO_PALETTE: [usize; 7] = [0, 2, 4, 8, 16, 32, 64];

/// One split recorded during the cascade: the axis and pivot used to
/// divide a parent bucket into its two children.  The children land at
/// indices `(2 * parent_bucket, 2 * parent_bucket + 1)` in the next
/// level's palette.
#[derive(Debug, Clone, Copy)]
pub struct Split {
    pub axis: Axis,
    pub pivot: f32,
}

/// Every artifact the UI needs to render the cascade.
pub struct Cascade {
    /// Per-level palette.  `palettes[0]` is empty; `palettes[n]` has
    /// `2^n` entries for `n ∈ 1..=6`.
    pub palettes: Vec<Vec<T4D>>,
    /// Per-level index plane at the level's native resolution.
    pub index_planes: Vec<Vec<u8>>,
    /// Per-level preview thumbnail as sRGB8 pixels.  L0 is the raw
    /// ring[0] frame; L1..L6 are palette-colored index planes.
    pub previews: Vec<Vec<Srgb8>>,
    /// Raw L0 preview of ring[0] at full 256² resolution.
    pub l0_preview: Vec<Srgb8>,
    /// 4:1 inverse-group plane from ring[0]'s L0→L1 binarization.
    pub inv_group: Vec<InvGroup>,
    /// Recorded splits.  `splits[step]` holds `2^(step-1)` splits (one
    /// per parent at that step).  `splits[0]` is empty; `splits[1]` is
    /// the pseudo-split on Oklab L* at 0.5; `splits[2..=6]` are the
    /// axis-aligned splits.
    pub splits: Vec<Vec<Split>>,
}

impl Cascade {
    /// Build the cascade from a 4-frame ring at Studio scale.
    pub fn build(ring: &[RawFrame<{ STUDIO_BASE }>; 4], rule: AxisRule) -> Self {
        // 1) Joint 4D point cloud: one point per pixel per ring frame.
        let total = 4 * STUDIO_BASE * STUDIO_BASE;
        let mut points: Vec<T4D> = Vec::with_capacity(total);
        let mut oklab_ls: Vec<f32> = Vec::with_capacity(total);
        for (ring_i, frame) in ring.iter().enumerate() {
            let t = (ring_i as f32 + 0.5) / 4.0;
            for p in &frame.pixels {
                points.push(T4D {
                    r: p.r as f32 / 255.0,
                    g: p.g as f32 / 255.0,
                    b: p.b as f32 / 255.0,
                    t,
                });
                oklab_ls.push(oklab_l(*p));
            }
        }

        // 2) L1: Oklab L* split at 0.5.  splits[1] is a placeholder
        //    Oklab split (axis field unused; the root walk uses Oklab L*
        //    directly, not one of the four axes).
        let mut leaf: Vec<u8> = oklab_ls
            .iter()
            .map(|&l| if l > 0.5 { 1 } else { 0 })
            .collect();
        let mut palettes: Vec<Vec<T4D>> = Vec::with_capacity(7);
        palettes.push(Vec::new());
        palettes.push(centroids(&points, &leaf, 2));

        let mut splits: Vec<Vec<Split>> = Vec::with_capacity(7);
        splits.push(Vec::new()); // step 0: unused
        splits.push(vec![Split { axis: Axis::R, pivot: 0.5 }]); // step 1: pseudo (Oklab L*)

        // 3) Steps 2..=6: split each parent bucket at the chosen axis
        //    median.  Record each (axis, pivot).  Update leaf in place.
        for step in 2..=6 {
            let k_prev = 1usize << (step - 1);
            let mut buckets: Vec<Vec<usize>> = vec![Vec::new(); k_prev];
            for (i, &ll) in leaf.iter().enumerate() {
                buckets[ll as usize].push(i);
            }
            let mut step_splits: Vec<Split> = Vec::with_capacity(k_prev);
            let mut new_leaf = vec![0u8; points.len()];
            for (parent_i, bucket) in buckets.iter().enumerate() {
                if bucket.is_empty() {
                    step_splits.push(Split { axis: Axis::R, pivot: 0.5 });
                    continue;
                }
                let bucket_pts: Vec<T4D> = bucket.iter().map(|&i| points[i]).collect();
                let axis = choose_axis(rule, step, &bucket_pts);
                let pivot = axis_median(axis, &bucket_pts);
                step_splits.push(Split { axis, pivot });
                for &i in bucket {
                    let child = if points[i].axis(axis) <= pivot { 0 } else { 1 };
                    new_leaf[i] = (2 * parent_i + child) as u8;
                }
            }
            palettes.push(centroids(&points, &new_leaf, 2 * k_prev));
            splits.push(step_splits);
            leaf = new_leaf;
        }

        // 4) Per-level index planes from ring[0] at the level's native
        //    spatial resolution.  Each pixel is block-meaned from L0
        //    and then walked down the tree to a leaf at that level.
        let mut index_planes: Vec<Vec<u8>> = Vec::with_capacity(7);
        index_planes.push(Vec::new()); // L0

        for n in 1..=6 {
            let side = STUDIO_SIDES[n];
            let block = STUDIO_BASE / side;
            let mut plane = Vec::with_capacity(side * side);
            for y in 0..side {
                for x in 0..side {
                    let (mr, mg, mb) = block_mean_rgb(&ring[0], x * block, y * block, block);
                    let q = T4D {
                        r: mr,
                        g: mg,
                        b: mb,
                        t: 0.125, // ring[0]'s T coordinate (0.5 / 4)
                    };
                    plane.push(assign_leaf(n, q, oklab_l_of_float(mr, mg, mb), &splits));
                }
            }
            index_planes.push(plane);
        }

        // 5) Per-level previews (L0 = raw, L1..L6 = palette-colored).
        let mut previews: Vec<Vec<Srgb8>> = Vec::with_capacity(7);
        previews.push(ring[0].pixels.clone()); // L0
        for n in 1..=6 {
            let pal = &palettes[n];
            let plane = &index_planes[n];
            let thumb: Vec<Srgb8> = plane
                .iter()
                .map(|&i| t4d_to_srgb8(pal[i as usize]))
                .collect();
            previews.push(thumb);
        }

        // 6) Informational InvGroup from ring[0].
        let inv_group = binarize_inv(&ring[0]);
        let l0_preview = ring[0].pixels.clone();

        Cascade {
            palettes,
            index_planes,
            previews,
            l0_preview,
            inv_group,
            splits,
        }
    }
}

/// Walk the split tree down to a leaf at `level` for a single 4D query
/// point (plus its precomputed Oklab L*).  Root split is Oklab L* at
/// 0.5; subsequent splits are axis-aligned.
pub fn assign_leaf(level: usize, q: T4D, q_l_star: f32, splits: &[Vec<Split>]) -> u8 {
    let mut idx: usize = if q_l_star > 0.5 { 1 } else { 0 };
    for step in 2..=level {
        let s = splits[step][idx];
        let v = q.axis(s.axis);
        idx = 2 * idx + if v <= s.pivot { 0 } else { 1 };
    }
    idx as u8
}

fn axis_median(axis: Axis, b: &[T4D]) -> f32 {
    let mut vs: Vec<f32> = b.iter().map(|p| p.axis(axis)).collect();
    vs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    vs[(vs.len() - 1) / 2]
}

fn centroids(points: &[T4D], leaf: &[u8], k: usize) -> Vec<T4D> {
    let mut sums = vec![T4D { r: 0.0, g: 0.0, b: 0.0, t: 0.0 }; k];
    let mut counts = vec![0u32; k];
    for (i, p) in points.iter().enumerate() {
        let idx = leaf[i] as usize;
        sums[idx].r += p.r;
        sums[idx].g += p.g;
        sums[idx].b += p.b;
        sums[idx].t += p.t;
        counts[idx] += 1;
    }
    let mut out = Vec::with_capacity(k);
    for (sum, &n) in sums.iter().zip(counts.iter()) {
        if n == 0 {
            out.push(T4D { r: 0.0, g: 0.0, b: 0.0, t: 0.5 });
        } else {
            let nf = n as f32;
            out.push(T4D {
                r: sum.r / nf,
                g: sum.g / nf,
                b: sum.b / nf,
                t: sum.t / nf,
            });
        }
    }
    out
}

fn block_mean_rgb(frame: &RawFrame<{ STUDIO_BASE }>, x0: usize, y0: usize, block: usize) -> (f32, f32, f32) {
    let mut sr = 0u32;
    let mut sg = 0u32;
    let mut sb = 0u32;
    let n = (block * block) as u32;
    for dy in 0..block {
        for dx in 0..block {
            let p = frame.pixel(x0 + dx, y0 + dy);
            sr += p.r as u32;
            sg += p.g as u32;
            sb += p.b as u32;
        }
    }
    (
        sr as f32 / (n as f32 * 255.0),
        sg as f32 / (n as f32 * 255.0),
        sb as f32 / (n as f32 * 255.0),
    )
}

fn oklab_l_of_float(r: f32, g: f32, bb: f32) -> f32 {
    let dec = |c: f32| -> f32 {
        if c <= 0.04045 {
            c / 12.92
        } else {
            ((c + 0.055) / 1.055).powf(2.4)
        }
    };
    let rl = dec(r);
    let gl = dec(g);
    let bl = dec(bb);
    let lm = 0.4122214708 * rl + 0.5363325363 * gl + 0.0514459929 * bl;
    let mm = 0.2119034982 * rl + 0.6806995451 * gl + 0.1073969566 * bl;
    let sm = 0.0883024619 * rl + 0.2817188376 * gl + 0.6299787005 * bl;
    0.2104542553 * lm.cbrt() + 0.7936177850 * mm.cbrt() - 0.0040720468 * sm.cbrt()
}

fn t4d_to_srgb8(c: T4D) -> Srgb8 {
    let q = |v: f32| -> u8 { (v.clamp(0.0, 1.0) * 255.0 + 0.5) as u8 };
    Srgb8 { r: q(c.r), g: q(c.g), b: q(c.b) }
}

fn binarize_inv(frame: &RawFrame<{ STUDIO_BASE }>) -> Vec<InvGroup> {
    let dst = STUDIO_BASE / 2;
    let mut inv = Vec::with_capacity(dst * dst);
    for y in 0..dst {
        for x in 0..dst {
            inv.push(InvGroup {
                tl: frame.pixel(2 * x, 2 * y),
                tr: frame.pixel(2 * x + 1, 2 * y),
                bl: frame.pixel(2 * x, 2 * y + 1),
                br: frame.pixel(2 * x + 1, 2 * y + 1),
            });
        }
    }
    inv
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::synth_camera::synth_ring;

    #[test]
    fn cascade_shapes_match_spec() {
        let ring: [RawFrame<{ STUDIO_BASE }>; 4] = synth_ring::<{ STUDIO_BASE }>(0.0);
        let c = Cascade::build(&ring, AxisRule::MaxVariance);
        for n in 1..=6 {
            assert_eq!(c.palettes[n].len(), STUDIO_PALETTE[n], "palette[{}]", n);
            assert_eq!(
                c.index_planes[n].len(),
                STUDIO_SIDES[n] * STUDIO_SIDES[n],
                "index_planes[{}]",
                n
            );
            assert_eq!(
                c.previews[n].len(),
                STUDIO_SIDES[n] * STUDIO_SIDES[n],
                "previews[{}]",
                n
            );
        }
        assert_eq!(c.l0_preview.len(), STUDIO_BASE * STUDIO_BASE);
        assert_eq!(c.inv_group.len(), (STUDIO_BASE / 2) * (STUDIO_BASE / 2));
    }

    #[test]
    fn cascade_indices_are_valid_under_all_rules() {
        let ring: [RawFrame<{ STUDIO_BASE }>; 4] = synth_ring::<{ STUDIO_BASE }>(0.42);
        for &rule in &AxisRule::ALL {
            let c = Cascade::build(&ring, rule);
            for n in 1..=6 {
                let k = STUDIO_PALETTE[n];
                for &idx in &c.index_planes[n] {
                    assert!((idx as usize) < k, "OOB at level {} under {:?}", n, rule);
                }
            }
        }
    }

    #[test]
    fn cascade_palette_lengths_are_powers_of_two() {
        let ring: [RawFrame<{ STUDIO_BASE }>; 4] = synth_ring::<{ STUDIO_BASE }>(0.1);
        let c = Cascade::build(&ring, AxisRule::RoundRobin);
        for n in 1..=6 {
            assert_eq!(c.palettes[n].len(), 1 << n);
        }
    }
}

//! Antipodal child placement on the mid circle.
//!
//! Port of `Hannah.Geom.Antipode`.

use glam::Vec2;

use super::chrom_plane::PlaneCoord;
use super::circles::r_mid;
use super::gamut::gamut_at;

/// Two children 180° apart on the parent's mid circle.
pub fn antipode_pair(pc: PlaneCoord) -> (PlaneCoord, PlaneCoord) {
    let g = gamut_at(pc.t);
    let r = r_mid(&g);
    let th = parent_angle(pc);
    let a = PlaneCoord {
        t: pc.t,
        u: r * th.cos(),
        v: r * th.sin(),
    };
    let b = PlaneCoord {
        t: pc.t,
        u: r * (th + std::f64::consts::PI).cos(),
        v: r * (th + std::f64::consts::PI).sin(),
    };
    (a, b)
}

/// K children equally spaced on the parent's mid circle.
pub fn antipode_k(k: usize, pc: PlaneCoord) -> Vec<PlaneCoord> {
    if k == 0 { return Vec::new(); }
    let g = gamut_at(pc.t);
    let r = r_mid(&g);
    let th0 = parent_angle(pc);
    (0..k)
        .map(|j| {
            let th = th0 + 2.0 * std::f64::consts::PI * j as f64 / k as f64;
            PlaneCoord {
                t: pc.t,
                u: r * th.cos(),
                v: r * th.sin(),
            }
        })
        .collect()
}

/// Angle of the parent's chrominance offset in radians. Zero when the
/// parent is exactly on the BW axis (no well-defined chroma).
pub fn parent_angle(pc: PlaneCoord) -> f64 {
    if pc.u * pc.u + pc.v * pc.v < 1e-12 {
        0.0
    } else {
        pc.v.atan2(pc.u)
    }
}

pub fn child_offset(pc: PlaneCoord) -> Vec2 {
    Vec2::new(pc.u as f32, pc.v as f32)
}

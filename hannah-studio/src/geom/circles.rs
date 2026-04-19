//! r_min / r_max / r_mid for a gamut polygon.
//!
//! Port of `Hannah.Geom.Circles`.

use glam::Vec2;

use super::gamut::Gamut;

/// Inscribed radius: shortest perpendicular distance from the origin
/// to any edge. Zero for degenerate polygons or if the origin is not
/// inside.
pub fn r_min(g: &Gamut) -> f64 {
    let n = g.vertices.len();
    if n < 3 { return 0.0; }
    if !g.contains(Vec2::ZERO) { return 0.0; }
    let mut best = f64::INFINITY;
    for i in 0..n {
        let a = g.vertices[i];
        let b = g.vertices[(i + 1) % n];
        best = best.min(perp_distance(a, b));
    }
    best
}

/// Circumscribed radius: the farthest vertex from the origin.
pub fn r_max(g: &Gamut) -> f64 {
    g.vertices
        .iter()
        .map(|v| v.length() as f64)
        .fold(0.0, f64::max)
}

/// The Rust "Haskell Truth" mid-circle: (r_min + r_max) / 2.
pub fn r_mid(g: &Gamut) -> f64 {
    (r_min(g) + r_max(g)) * 0.5
}

fn perp_distance(a: Vec2, b: Vec2) -> f64 {
    let num = (a.x * b.y - b.x * a.y).abs() as f64;
    let d = (b - a).length() as f64;
    if d < 1e-12 { 0.0 } else { num / d }
}

/// N equally-spaced points on the mid circle.
pub fn mid_circle_samples(n: usize, g: &Gamut) -> Vec<Vec2> {
    let r = r_mid(g) as f32;
    (0..n)
        .map(|k| {
            let th = 2.0 * std::f32::consts::PI * k as f32 / n as f32;
            Vec2::new(r * th.cos(), r * th.sin())
        })
        .collect()
}

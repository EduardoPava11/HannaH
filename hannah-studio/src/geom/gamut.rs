//! Gamut polygon: the sRGB cube cross-section at a given lightness.
//!
//! Hexagon for `t ∈ (1/3, 2/3)`, triangle elsewhere in the interior,
//! single point at endpoints. Vertices are returned in CCW order
//! (sorted by polar angle).

use glam::{Vec2, Vec3};

use super::chrom_plane::{plane_to_uv, project_rgb, PlaneCoord};

#[derive(Clone, Debug, Default)]
pub struct Gamut {
    pub vertices: Vec<Vec2>,
}

impl Gamut {
    pub fn len(&self) -> usize { self.vertices.len() }
    pub fn is_empty(&self) -> bool { self.vertices.is_empty() }

    /// Convex polygon containment test (expects CCW vertices, origin inside
    /// for the typical gamut case).
    pub fn contains(&self, p: Vec2) -> bool {
        let n = self.vertices.len();
        if n < 3 { return false; }
        for i in 0..n {
            let a = self.vertices[i];
            let b = self.vertices[(i + 1) % n];
            let e = b - a;
            let q = p - a;
            if e.x * q.y - e.y * q.x < -1e-9 { return false; }
        }
        true
    }
}

/// Build the gamut polygon at lightness `t ∈ [0, 1]`.
pub fn gamut_at(t_raw: f64) -> Gamut {
    let t = t_raw.clamp(0.0, 1.0);
    let s = 3.0 * t;

    let candidates: Vec<Vec3> =
        if t <= 0.0 || t >= 1.0 {
            Vec::new()
        } else if s <= 1.0 {
            vec![
                Vec3::new(s as f32, 0.0, 0.0),
                Vec3::new(0.0, s as f32, 0.0),
                Vec3::new(0.0, 0.0, s as f32),
            ]
        } else if s >= 2.0 {
            let s2 = (s - 2.0) as f32;
            vec![
                Vec3::new(1.0, 1.0, s2),
                Vec3::new(1.0, s2, 1.0),
                Vec3::new(s2, 1.0, 1.0),
            ]
        } else {
            let s1 = (s - 1.0) as f32;
            vec![
                Vec3::new(s1, 1.0, 0.0),
                Vec3::new(0.0, 1.0, s1),
                Vec3::new(0.0, s1, 1.0),
                Vec3::new(s1, 0.0, 1.0),
                Vec3::new(1.0, 0.0, s1),
                Vec3::new(1.0, s1, 0.0),
            ]
        };

    // Project to UV and sort by polar angle.
    let mut uvs: Vec<Vec2> = candidates
        .into_iter()
        .map(|c| plane_to_uv(project_rgb(c)))
        .collect();

    uvs.sort_by(|a, b| {
        let ta = a.y.atan2(a.x);
        let tb = b.y.atan2(b.x);
        ta.partial_cmp(&tb).unwrap_or(std::cmp::Ordering::Equal)
    });

    // De-duplicate very close points (degeneracy at t near 1/3, 2/3).
    let mut dedup: Vec<Vec2> = Vec::with_capacity(uvs.len());
    for v in uvs {
        if let Some(&last) = dedup.last() {
            if (v - last).length_squared() < 1e-12 {
                continue;
            }
        }
        dedup.push(v);
    }
    Gamut { vertices: dedup }
}

/// Centroid (arithmetic mean of vertices).
pub fn gamut_centroid(g: &Gamut) -> Vec2 {
    if g.vertices.is_empty() {
        return Vec2::ZERO;
    }
    let sum: Vec2 = g.vertices.iter().copied().fold(Vec2::ZERO, |a, b| a + b);
    sum / g.vertices.len() as f32
}

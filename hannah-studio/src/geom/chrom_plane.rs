//! (U, V) chrominance projection. Mirrors `Hannah.Geom.ChromPlane`.

use glam::{Vec3, Vec2};

/// Unit BW-diagonal direction in linear RGB: (1,1,1)/√3.
pub const BW_AXIS: Vec3 = Vec3::new(
    0.577_350_26,
    0.577_350_26,
    0.577_350_26,
);

/// Red-cyan chrominance axis: (1,-1,0)/√2.
pub const U_AXIS: Vec3 = Vec3::new(
     0.707_106_77,
    -0.707_106_77,
     0.0,
);

/// Orthogonal chrominance axis: (1,1,-2)/√6 = bw × u.
pub const V_AXIS: Vec3 = Vec3::new(
     0.408_248_29,
     0.408_248_29,
    -0.816_496_58,
);

#[derive(Copy, Clone, Debug, PartialEq)]
pub struct PlaneCoord {
    pub t: f64,
    pub u: f64,
    pub v: f64,
}

/// Project linear RGB → (t, u, v). Matches the Haskell reference
/// (t = mean of r,g,b).
pub fn project_rgb(p: Vec3) -> PlaneCoord {
    PlaneCoord {
        t: ((p.x + p.y + p.z) / 3.0) as f64,
        u: p.dot(U_AXIS) as f64,
        v: p.dot(V_AXIS) as f64,
    }
}

/// Reconstruct linear RGB from plane coordinates. May produce
/// out-of-gamut values; caller clamps.
pub fn unproject_rgb(pc: PlaneCoord) -> Vec3 {
    Vec3::splat(pc.t as f32)
        + U_AXIS * (pc.u as f32)
        + V_AXIS * (pc.v as f32)
}

pub fn plane_to_uv(pc: PlaneCoord) -> Vec2 {
    Vec2::new(pc.u as f32, pc.v as f32)
}

pub fn plane_from_uv(t: f64, uv: Vec2) -> PlaneCoord {
    PlaneCoord { t, u: uv.x as f64, v: uv.y as f64 }
}

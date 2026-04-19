//! Shoelace area, perimeter, isoperimetric compactness, polar helpers,
//! Oklab matrices, sRGB gamma piecewise curves. Mirrors
//! `Hannah.Geom.Metrics`.

use glam::Vec2;

use super::gamut::Gamut;

pub fn gamut_area(g: &Gamut) -> f64 {
    let n = g.vertices.len();
    if n < 3 { return 0.0; }
    let mut sum = 0.0_f64;
    for i in 0..n {
        let a = g.vertices[i];
        let b = g.vertices[(i + 1) % n];
        sum += (a.x as f64) * (b.y as f64) - (b.x as f64) * (a.y as f64);
    }
    0.5 * sum.abs()
}

pub fn gamut_perimeter(g: &Gamut) -> f64 {
    let n = g.vertices.len();
    if n < 2 { return 0.0; }
    let mut s = 0.0_f64;
    for i in 0..n {
        let a = g.vertices[i];
        let b = g.vertices[(i + 1) % n];
        s += (b - a).length() as f64;
    }
    s
}

pub fn gamut_compactness(g: &Gamut) -> f64 {
    let p = gamut_perimeter(g);
    if p <= 0.0 { 0.0 } else { 4.0 * std::f64::consts::PI * gamut_area(g) / (p * p) }
}

pub fn gamut_vertex_count(g: &Gamut) -> usize {
    g.vertices.len()
}

/// (r, θ) with θ wrapped to (-π, π].
pub fn polar(v: Vec2) -> (f64, f64) {
    let r = (v.x * v.x + v.y * v.y).sqrt() as f64;
    let th = (v.y as f64).atan2(v.x as f64);
    (r, th)
}

pub fn from_polar(r: f64, th: f64) -> Vec2 {
    Vec2::new((r * th.cos()) as f32, (r * th.sin()) as f32)
}

pub fn to_degrees(rad: f64) -> f64 { rad * 180.0 / std::f64::consts::PI }
pub fn to_radians(deg: f64) -> f64 { deg * std::f64::consts::PI / 180.0 }

/// Björn Ottosson's linear-RGB → LMS matrix, row-major.
pub const OKLAB_LINEAR_TO_LMS: [[f64; 3]; 3] = [
    [0.412_221_470_8, 0.536_332_536_3, 0.051_445_992_9],
    [0.211_903_498_2, 0.680_699_545_1, 0.107_396_956_6],
    [0.088_302_461_9, 0.281_718_837_6, 0.629_978_700_5],
];

/// Cube-root LMS → Lab matrix.
pub const OKLAB_LMS_TO_LAB: [[f64; 3]; 3] = [
    [ 0.210_454_255_3,  0.793_617_785_0, -0.004_072_046_8],
    [ 1.977_998_495_1, -2.428_592_205_0,  0.450_593_709_9],
    [ 0.025_904_037_1,  0.782_771_766_2, -0.808_675_766_0],
];

pub fn srgb_gamma_decode(c: f64) -> f64 {
    if c <= 0.040_45 {
        c / 12.92
    } else {
        ((c + 0.055) / 1.055).powf(2.4)
    }
}

pub fn srgb_gamma_encode(c: f64) -> f64 {
    if c <= 0.003_130_8 {
        12.92 * c
    } else {
        1.055 * c.powf(1.0 / 2.4) - 0.055
    }
}

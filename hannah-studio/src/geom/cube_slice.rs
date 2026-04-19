//! sRGB-cube slicing. Port of `Hannah.Geom.CubeSlice`.

use glam::Vec3;

use super::chrom_plane::{unproject_rgb, PlaneCoord};
use super::gamut::gamut_at;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum CubeAxis { R, G, B, Diagonal }

impl CubeAxis {
    pub fn short_label(self) -> &'static str {
        match self { Self::R => "R", Self::G => "G", Self::B => "B", Self::Diagonal => "D" }
    }
    pub fn label(self) -> &'static str {
        match self { Self::R => "Red", Self::G => "Green", Self::B => "Blue", Self::Diagonal => "Diagonal" }
    }
    pub fn next(self) -> CubeAxis {
        match self {
            Self::R => Self::G, Self::G => Self::B, Self::B => Self::Diagonal, Self::Diagonal => Self::R,
        }
    }
    pub const ALL: [CubeAxis; 4] = [Self::R, Self::G, Self::B, Self::Diagonal];
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub struct FrameDesc {
    pub axis: CubeAxis,
    pub t: f64,
}

/// A single Oklab-like color stored as linear sRGB for ease of
/// rendering. The Rust MVP draws directly with sRGB values — the
/// perceptual Oklab intermediate is only used when we want to match
/// the Haskell splitter's arithmetic.
#[derive(Copy, Clone, Debug, Default)]
pub struct SliceCell {
    pub r: f32,
    pub g: f32,
    pub b: f32,
    pub in_gamut: bool,
}

impl SliceCell {
    pub fn rgba_bytes(self) -> [u8; 4] {
        let gamma = |x: f32| -> u8 {
            let c = x.clamp(0.0, 1.0) as f64;
            let enc = if c <= 0.003_130_8 {
                12.92 * c
            } else {
                1.055 * c.powf(1.0 / 2.4) - 0.055
            };
            (enc.clamp(0.0, 1.0) * 255.0).round() as u8
        };
        [gamma(self.r), gamma(self.g), gamma(self.b), 255]
    }
}

#[derive(Clone, Debug)]
pub struct Plane {
    pub width: usize,
    pub height: usize,
    pub cells: Vec<SliceCell>,
}

impl Plane {
    pub fn get(&self, x: usize, y: usize) -> SliceCell {
        self.cells[y * self.width + x]
    }
    pub fn size(&self) -> (usize, usize) { (self.width, self.height) }
}

/// Render a slice at @side × side@ resolution.
pub fn render_slice(side: usize, fd: FrameDesc) -> Plane {
    let mut cells = vec![SliceCell::default(); side * side];
    match fd.axis {
        CubeAxis::R => render_fixed(side, fd.t, &mut cells, |t, fg, fb| Vec3::new(t, fg, fb)),
        CubeAxis::G => render_fixed(side, fd.t, &mut cells, |t, fg, fb| Vec3::new(fb, t, fg)),
        CubeAxis::B => render_fixed(side, fd.t, &mut cells, |t, fg, fb| Vec3::new(fg, fb, t)),
        CubeAxis::Diagonal => render_diagonal(side, fd.t, &mut cells),
    }
    Plane { width: side, height: side, cells }
}

fn render_fixed(
    side: usize,
    t: f64,
    cells: &mut [SliceCell],
    build: impl Fn(f32, f32, f32) -> Vec3,
) {
    let tf = t as f32;
    for y in 0..side {
        for x in 0..side {
            let u = x as f32 / (side - 1).max(1) as f32;
            let v = y as f32 / (side - 1).max(1) as f32;
            let rgb = build(tf, u, v);
            cells[y * side + x] = SliceCell {
                r: rgb.x, g: rgb.y, b: rgb.z, in_gamut: true,
            };
        }
    }
}

fn render_diagonal(side: usize, t: f64, cells: &mut [SliceCell]) {
    let g = gamut_at(t);
    let extent = 0.9_f32;
    let half = side as f32 * 0.5;
    let scale = extent / half;
    for y in 0..side {
        for x in 0..side {
            let u = (x as f32 - half) * scale;
            let v = -(y as f32 - half) * scale;
            let uv = glam::Vec2::new(u, v);
            if g.contains(uv) {
                let rgb = unproject_rgb(PlaneCoord { t, u: u as f64, v: v as f64 });
                cells[y * side + x] = SliceCell {
                    r: rgb.x.clamp(0.0, 1.0),
                    g: rgb.y.clamp(0.0, 1.0),
                    b: rgb.z.clamp(0.0, 1.0),
                    in_gamut: true,
                };
            } else {
                // neutral dark grey "outside gamut" marker
                cells[y * side + x] = SliceCell {
                    r: 0.07, g: 0.07, b: 0.09, in_gamut: false,
                };
            }
        }
    }
}

/// 64 frame descriptors along one axis at t_i = (i + 0.5) / 64.
pub fn frames64(axis: CubeAxis) -> Vec<FrameDesc> {
    (0..64)
        .map(|i| FrameDesc { axis, t: (i as f64 + 0.5) / 64.0 })
        .collect()
}

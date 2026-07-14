//! 7-level camera-native pyramid — Rust mirror of `Hannah.Pyramid.Camera`.
//!
//! Matches the Haskell spec at `hannah-spec/src/Hannah/Pyramid/Camera.hs`.
//! Shape is carried by const generics (`Frame<const S: usize, const K: usize>`),
//! giving compile-time guarantees analogous to the phantom `Nat` parameters
//! on the Haskell side.

use crate::axis_split::T4D;

/// One of seven levels in the camera pyramid.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CamLevel {
    L0,
    L1,
    L2,
    L3,
    L4,
    L5,
    L6,
}

impl CamLevel {
    pub const ALL: [CamLevel; 7] = [
        CamLevel::L0,
        CamLevel::L1,
        CamLevel::L2,
        CamLevel::L3,
        CamLevel::L4,
        CamLevel::L5,
        CamLevel::L6,
    ];

    /// Spatial side length.
    pub const fn side(self) -> usize {
        match self {
            CamLevel::L0 => 1024,
            CamLevel::L1 => 512,
            CamLevel::L2 => 256,
            CamLevel::L3 => 128,
            CamLevel::L4 => 64,
            CamLevel::L5 => 32,
            CamLevel::L6 => 16,
        }
    }

    /// Palette size.  L0 has no palette (reported as 0).
    pub const fn palette(self) -> usize {
        match self {
            CamLevel::L0 => 0,
            CamLevel::L1 => 2,
            CamLevel::L2 => 4,
            CamLevel::L3 => 8,
            CamLevel::L4 => 16,
            CamLevel::L5 => 32,
            CamLevel::L6 => 64,
        }
    }

    /// Information bits = log2(side^2) + log2(palette).  L0 = 44 (24-bit
    /// sRGB over 1024^2 positions); L1..L6 decrease by 1 per level
    /// (L1 = 19, L6 = 14).
    pub const fn bits(self) -> u32 {
        match self {
            CamLevel::L0 => 44,
            _ => {
                let s = self.side();
                (s * s).trailing_zeros() + (self.palette() as u32).trailing_zeros()
            }
        }
    }
}

/// 8-bit sRGB triple (matches `Hannah.Oklab.SRGB8`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Srgb8 {
    pub r: u8,
    pub g: u8,
    pub b: u8,
}

/// A palette of `K` centroids in 4D (R, G, B, T).  sRGB-valued payload.
#[derive(Debug, Clone)]
pub struct Palette4D<const K: usize> {
    pub centroids: Vec<T4D>,
}

impl<const K: usize> Palette4D<K> {
    pub fn new(centroids: Vec<T4D>) -> Self {
        debug_assert_eq!(centroids.len(), K, "palette size mismatch");
        Self { centroids }
    }

    pub fn len(&self) -> usize {
        self.centroids.len()
    }

    pub fn is_empty(&self) -> bool {
        self.centroids.is_empty()
    }
}

/// Raw camera frame at L0.  Holds an S*S sRGB plane.
#[derive(Debug, Clone)]
pub struct RawFrame<const S: usize> {
    pub pixels: Vec<Srgb8>,
}

impl<const S: usize> RawFrame<S> {
    pub fn new(pixels: Vec<Srgb8>) -> Self {
        debug_assert_eq!(pixels.len(), S * S, "raw frame size mismatch");
        Self { pixels }
    }

    pub fn pixel(&self, x: usize, y: usize) -> Srgb8 {
        self.pixels[y * S + x]
    }
}

/// Palette-indexed frame at L_n (n >= 1).  `S` is spatial side, `K` is
/// palette size.  Stored indices must be in `[0, K)` — enforced by
/// `debug_assert!` in the producer, not at the type level.
#[derive(Debug, Clone)]
pub struct Frame<const S: usize, const K: usize> {
    pub indices: Vec<u8>,
    pub palette: Palette4D<K>,
}

impl<const S: usize, const K: usize> Frame<S, K> {
    pub fn new(indices: Vec<u8>, palette: Palette4D<K>) -> Self {
        debug_assert_eq!(indices.len(), S * S, "frame index count mismatch");
        debug_assert!(K <= 256, "K must fit in u8");
        debug_assert!(
            indices.iter().all(|&i| (i as usize) < K),
            "index out of palette bounds"
        );
        Self { indices, palette }
    }

    pub fn index(&self, x: usize, y: usize) -> u8 {
        self.indices[y * S + x]
    }
}

pub type L0Frame = RawFrame<1024>;
pub type L1Frame = Frame<512, 2>;
pub type L2Frame = Frame<256, 4>;
pub type L3Frame = Frame<128, 8>;
pub type L4Frame = Frame<64, 16>;
pub type L5Frame = Frame<32, 32>;
pub type L6Frame = Frame<16, 64>;

/// 4:1 inverse group recorded per L1 pixel — the four original sRGB
/// sub-pixels that collapsed into this binary pixel.  Payload stays
/// sRGB so the GIF89a export path never crosses color spaces.
#[derive(Debug, Clone, Copy)]
pub struct InvGroup {
    pub tl: Srgb8,
    pub tr: Srgb8,
    pub bl: Srgb8,
    pub br: Srgb8,
}

/// Oklab L* of an sRGB8 pixel (Björn Ottosson, 2020).  Matches
/// `Hannah.Oklab.linearToOklab . srgb8ToLinear`.  Only the L channel
/// is needed for the L0 -> L1 binarization decision.
pub fn oklab_l(p: Srgb8) -> f32 {
    let r = srgb_decode(p.r as f32 / 255.0);
    let g = srgb_decode(p.g as f32 / 255.0);
    let b = srgb_decode(p.b as f32 / 255.0);
    let lm = 0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b;
    let mm = 0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b;
    let sm = 0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b;
    let l_ = lm.cbrt();
    let m_ = mm.cbrt();
    let s_ = sm.cbrt();
    0.2104542553 * l_ + 0.7936177850 * m_ - 0.0040720468 * s_
}

fn srgb_decode(c: f32) -> f32 {
    if c <= 0.04045 {
        c / 12.92
    } else {
        ((c + 0.055) / 1.055).powf(2.4)
    }
}

/// Binarize an L0 raw camera frame to L1 using an Oklab L* threshold
/// at 0.5.  Mirror of `Hannah.Pyramid.Camera.binarizeOklabL`.
/// Returns the L1 frame and the 4:1 inverse grid (512^2 `InvGroup`s).
pub fn binarize_oklab_l(frame: &L0Frame) -> (L1Frame, Vec<InvGroup>) {
    const DST: usize = 512;
    let mut indices = vec![0u8; DST * DST];
    let mut inv = Vec::with_capacity(DST * DST);

    for y in 0..DST {
        for x in 0..DST {
            let p00 = frame.pixel(2 * x, 2 * y);
            let p10 = frame.pixel(2 * x + 1, 2 * y);
            let p01 = frame.pixel(2 * x, 2 * y + 1);
            let p11 = frame.pixel(2 * x + 1, 2 * y + 1);
            let bit = |p: Srgb8| -> u8 {
                if oklab_l(p) > 0.5 {
                    1
                } else {
                    0
                }
            };
            let sum = bit(p00) + bit(p10) + bit(p01) + bit(p11);
            indices[y * DST + x] = if sum >= 2 { 1 } else { 0 };
            inv.push(InvGroup {
                tl: p00,
                tr: p10,
                bl: p01,
                br: p11,
            });
        }
    }

    let pal = Palette4D::<2>::new(vec![
        T4D { r: 0.0, g: 0.0, b: 0.0, t: 0.0 },
        T4D { r: 1.0, g: 1.0, b: 1.0, t: 0.5 },
    ]);
    (L1Frame::new(indices, pal), inv)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn halving_side_by_level() {
        for pair in CamLevel::ALL.windows(2) {
            let (a, b) = (pair[0], pair[1]);
            assert_eq!(b.side() * 2, a.side(), "sides must halve: {:?} -> {:?}", a, b);
        }
    }

    #[test]
    fn palette_doubles_from_l1() {
        let from_l1 = &CamLevel::ALL[1..];
        for pair in from_l1.windows(2) {
            let (a, b) = (pair[0], pair[1]);
            assert_eq!(b.palette(), 2 * a.palette(), "palette must double: {:?} -> {:?}", a, b);
        }
    }

    #[test]
    fn bits_decrease_by_one_from_l1() {
        let from_l1 = &CamLevel::ALL[1..];
        for pair in from_l1.windows(2) {
            let (a, b) = (pair[0], pair[1]);
            assert_eq!(b.bits(), a.bits() - 1, "bits must drop by 1: {:?} -> {:?}", a, b);
        }
        assert_eq!(CamLevel::L1.bits(), 19);
        assert_eq!(CamLevel::L6.bits(), 14);
    }

    #[test]
    fn oklab_l_endpoints() {
        let black = Srgb8 { r: 0, g: 0, b: 0 };
        let white = Srgb8 { r: 255, g: 255, b: 255 };
        assert!(oklab_l(black).abs() < 1e-5);
        assert!((oklab_l(white) - 1.0).abs() < 1e-3);
    }

    #[test]
    fn raw_frame_pixel_addressing_round_trips() {
        let mut pixels = Vec::with_capacity(16);
        for i in 0..16u8 {
            pixels.push(Srgb8 {
                r: i * 16,
                g: 255 - i * 16,
                b: (i as u16 * 37 % 256) as u8,
            });
        }
        let frame: RawFrame<4> = RawFrame::new(pixels.clone());
        for y in 0..4 {
            for x in 0..4 {
                assert_eq!(frame.pixel(x, y), pixels[y * 4 + x]);
            }
        }
    }

    #[test]
    fn binarize_full_black_is_all_zero() {
        let pixels = vec![Srgb8 { r: 0, g: 0, b: 0 }; 1024 * 1024];
        let frame: L0Frame = RawFrame::new(pixels);
        let (l1, inv) = binarize_oklab_l(&frame);
        assert_eq!(inv.len(), 512 * 512);
        assert!(l1.indices.iter().all(|&i| i == 0));
    }

    #[test]
    fn binarize_full_white_is_all_one() {
        let pixels = vec![Srgb8 { r: 255, g: 255, b: 255 }; 1024 * 1024];
        let frame: L0Frame = RawFrame::new(pixels);
        let (l1, _) = binarize_oklab_l(&frame);
        assert!(l1.indices.iter().all(|&i| i == 1));
    }
}

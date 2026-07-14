//! Deterministic 20 Hz sRGB-cube sweep synthetic camera.
//!
//! Replaces the missing iPhone camera for the Studio Pyramid tab.  Given
//! a normalized time `t` in `[0, 1)`, produces an S×S sRGB frame whose
//! content rotates through the sRGB cube: a horizontal hue ramp whose
//! endpoints rotate with `t`, plus a vertical lightness pan that breathes
//! with `sin(2π t)`.  Stresses every axis (R, G, B, and T) over a
//! 4-frame ring window.
//!
//! Size-parametric: the same function produces valid L0 frames at the
//! spec's 1024² or any smaller power-of-two used by the Studio preview.

use crate::pyramid::{RawFrame, Srgb8};

/// Normalized time advances `1/100` per frame at 20 Hz — one full cycle
/// every 5 seconds.  Inputs outside `[0, 1)` wrap.
pub fn synth_frame<const S: usize>(t: f32) -> RawFrame<S> {
    let t = t.rem_euclid(1.0);
    let hue1 = t * 360.0;
    let hue2 = (hue1 + 120.0).rem_euclid(360.0);
    let l_pan = 0.5 * (2.0 * std::f32::consts::PI * t).sin();

    let mut pixels = Vec::with_capacity(S * S);
    for y in 0..S {
        for x in 0..S {
            let u = x as f32 / (S as f32 - 1.0).max(1.0);
            let v = y as f32 / (S as f32 - 1.0).max(1.0);
            let h = lerp_hue(hue1, hue2, u);
            let l = (v - 0.5 + l_pan).clamp(0.0, 1.0);
            pixels.push(hsl_to_srgb8(h, 1.0, l));
        }
    }
    RawFrame::new(pixels)
}

/// Four-frame ring sample: returns the synthetic frames for ring
/// positions 0..3 of the phase window starting at global time `t0`.
/// Each position advances by `1/4` of one full sweep cycle.
pub fn synth_ring<const S: usize>(t0: f32) -> [RawFrame<S>; 4] {
    [
        synth_frame::<S>(t0),
        synth_frame::<S>(t0 + 0.25 / 5.0),
        synth_frame::<S>(t0 + 0.50 / 5.0),
        synth_frame::<S>(t0 + 0.75 / 5.0),
    ]
}

fn lerp_hue(h1: f32, h2: f32, u: f32) -> f32 {
    // Shortest-path hue lerp (handle the 360° wrap).
    let mut d = h2 - h1;
    if d > 180.0 {
        d -= 360.0;
    } else if d < -180.0 {
        d += 360.0;
    }
    (h1 + u * d).rem_euclid(360.0)
}

fn hsl_to_srgb8(h_deg: f32, s: f32, l: f32) -> Srgb8 {
    let c = (1.0 - (2.0 * l - 1.0).abs()) * s;
    let h_prime = h_deg / 60.0;
    let x = c * (1.0 - (h_prime.rem_euclid(2.0) - 1.0).abs());
    let (r1, g1, b1) = match h_prime as i32 {
        0 => (c, x, 0.0),
        1 => (x, c, 0.0),
        2 => (0.0, c, x),
        3 => (0.0, x, c),
        4 => (x, 0.0, c),
        _ => (c, 0.0, x),
    };
    let m = l - c * 0.5;
    let q = |v: f32| -> u8 { ((v + m).clamp(0.0, 1.0) * 255.0 + 0.5) as u8 };
    Srgb8 { r: q(r1), g: q(g1), b: q(b1) }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deterministic_for_same_t() {
        let a = synth_frame::<32>(0.37);
        let b = synth_frame::<32>(0.37);
        assert_eq!(a.pixels, b.pixels);
    }

    #[test]
    fn different_t_yields_different_frames() {
        let a = synth_frame::<32>(0.1);
        let b = synth_frame::<32>(0.5);
        assert_ne!(a.pixels, b.pixels);
    }

    #[test]
    fn frame_size_matches_type_param() {
        let f = synth_frame::<64>(0.0);
        assert_eq!(f.pixels.len(), 64 * 64);
    }

    #[test]
    fn ring_has_four_distinct_frames() {
        let ring = synth_ring::<16>(0.0);
        for i in 0..4 {
            for j in (i + 1)..4 {
                assert_ne!(ring[i].pixels, ring[j].pixels, "ring frames {} and {} must differ", i, j);
            }
        }
    }
}

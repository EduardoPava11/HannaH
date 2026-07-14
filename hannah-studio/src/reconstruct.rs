//! Nearest-neighbor upsample of index planes — Rust mirror of
//! `Hannah.Reconstruct`.  Each destination pixel inherits its parent's
//! palette index; no blending, no new centroids introduced.  This
//! preserves the axis-aligned 4D guarantee: spatial upsampling never
//! couples the R, G, B, T axes.

/// Double both dimensions of an S×S index plane to 2S×2S by nearest
/// neighbor.  Each output pixel `(x, y)` takes the value of its parent
/// `(x/2, y/2)`.
pub fn upsample_2x(src: &[u8], src_side: usize) -> Vec<u8> {
    let dst_side = src_side * 2;
    let mut dst = vec![0u8; dst_side * dst_side];
    for y in 0..dst_side {
        for x in 0..dst_side {
            dst[y * dst_side + x] = src[(y / 2) * src_side + (x / 2)];
        }
    }
    dst
}

/// Reconstruct the L6 → L5 → L4 strip.  Returns three index planes,
/// all sharing the L6 palette (64 colors).  Sizes are the L6 native
/// side and its 2× and 4× upsamples.
pub fn reconstruct_strip(l6_indices: &[u8], l6_side: usize) -> (Vec<u8>, Vec<u8>, Vec<u8>) {
    let l6 = l6_indices.to_vec();
    let l5 = upsample_2x(&l6, l6_side);
    let l4 = upsample_2x(&l5, l6_side * 2);
    (l6, l5, l4)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn upsample_preserves_values_nearest_neighbor() {
        let src = vec![0u8, 1, 2, 3];
        let dst = upsample_2x(&src, 2);
        assert_eq!(dst.len(), 16);
        // Each input pixel maps to a 2x2 block.
        assert_eq!(dst, vec![0, 0, 1, 1, 0, 0, 1, 1, 2, 2, 3, 3, 2, 2, 3, 3]);
    }

    #[test]
    fn reconstruct_strip_preserves_palette_indices() {
        let l6: Vec<u8> = (0..16).collect();
        let (a, b, c) = reconstruct_strip(&l6, 4);
        assert_eq!(a.len(), 16);
        assert_eq!(b.len(), 64);
        assert_eq!(c.len(), 256);
        // Every value must appear from the original 0..16 set only.
        for v in a.iter().chain(b.iter()).chain(c.iter()) {
            assert!((*v as usize) < 16);
        }
    }

    #[test]
    fn reconstruct_double_doubles_side() {
        let l6 = vec![7u8; 16];
        let (_, b, c) = reconstruct_strip(&l6, 4);
        assert_eq!(b.len(), 8 * 8);
        assert_eq!(c.len(), 16 * 16);
        assert!(b.iter().all(|&v| v == 7));
        assert!(c.iter().all(|&v| v == 7));
    }
}

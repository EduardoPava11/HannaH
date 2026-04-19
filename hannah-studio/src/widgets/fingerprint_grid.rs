//! 16×16 fingerprint grid.
//!
//! For the MVP we compute a *synthetic* fingerprint from the current
//! slice — sampling the center region at 16×16 with the slice's colors.
//! The true MidCircleHistSplit pyramid will land in a follow-up phase.

use egui::{Color32, Rect, Rounding, Ui};

use crate::geom::Plane;
use crate::theme;

pub struct FingerprintGrid;

impl FingerprintGrid {
    pub fn show(ui: &mut Ui, rect: Rect, plane: &Plane) {
        let painter = ui.painter_at(rect);
        painter.rect_filled(
            rect,
            Rounding::same(theme::R_S as u8),
            theme::SURFACE_HI,
        );
        let (w, h) = plane.size();
        if w == 0 || h == 0 {
            return;
        }
        let side = 16;
        let cell_w = rect.width()  / side as f32;
        let cell_h = rect.height() / side as f32;
        for y in 0..side {
            for x in 0..side {
                // Sample at the block's center.
                let sx = ((x as f32 + 0.5) * w as f32 / side as f32) as usize;
                let sy = ((y as f32 + 0.5) * h as f32 / side as f32) as usize;
                let c = plane.get(sx.min(w - 1), sy.min(h - 1));
                let [r, g, b, a] = c.rgba_bytes();
                let color = Color32::from_rgba_unmultiplied(r, g, b, a);
                let pos = egui::pos2(
                    rect.min.x + x as f32 * cell_w,
                    rect.min.y + y as f32 * cell_h,
                );
                painter.rect_filled(
                    Rect::from_min_size(pos, egui::vec2(cell_w - 0.5, cell_h - 0.5)),
                    Rounding::ZERO,
                    color,
                );
            }
        }
    }
}

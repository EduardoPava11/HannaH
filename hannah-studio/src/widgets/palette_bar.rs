//! Vertical 64-color palette bar.
//!
//! Draws one tall column of N color chips. Used as the left/right
//! side strips on the Studio screen that refresh with every new frame.

use egui::{Color32, Rect, Rounding, Stroke, StrokeKind, Ui};

use crate::theme;

pub struct PaletteBar;

impl PaletteBar {
    /// Draw `colors` vertically inside `rect`. Colors in linear sRGB
    /// [0,1]; gamma-encoded to 8-bit here.
    pub fn show(ui: &mut Ui, rect: Rect, colors: &[(f32, f32, f32)]) {
        let painter = ui.painter_at(rect);
        painter.rect_filled(
            rect,
            Rounding::same(theme::R_S as u8),
            theme::SURFACE_HI,
        );
        if colors.is_empty() {
            return;
        }
        let n = colors.len() as f32;
        let cell_h = rect.height() / n;
        for (i, &(r, g, b)) in colors.iter().enumerate() {
            let y = rect.min.y + i as f32 * cell_h;
            let cell = Rect::from_min_max(
                egui::pos2(rect.min.x + 1.0, y + 0.5),
                egui::pos2(rect.max.x - 1.0, y + cell_h - 0.5),
            );
            painter.rect_filled(cell, Rounding::ZERO, to_srgb8(r, g, b));
        }
        painter.rect_stroke(
            rect,
            Rounding::same(theme::R_S as u8),
            Stroke::new(1.0, theme::DIM),
            StrokeKind::Inside,
        );
    }
}

fn to_srgb8(r: f32, g: f32, b: f32) -> Color32 {
    let encode = |c: f32| -> u8 {
        let x = c.clamp(0.0, 1.0) as f64;
        let e = if x <= 0.003_130_8 {
            12.92 * x
        } else {
            1.055 * x.powf(1.0 / 2.4) - 0.055
        };
        (e.clamp(0.0, 1.0) * 255.0).round() as u8
    };
    Color32::from_rgb(encode(r), encode(g), encode(b))
}

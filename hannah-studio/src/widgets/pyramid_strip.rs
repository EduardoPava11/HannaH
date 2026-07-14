//! Render a row of palette-indexed level previews as nearest-neighbor
//! upscaled images.  Used by the Pyramid tab to show all 7 levels in
//! one horizontal strip.

use egui::{Color32, ColorImage, Rect, Rounding, Stroke, StrokeKind, TextureHandle, TextureOptions, Ui};

use crate::pyramid::Srgb8;
use crate::theme;

/// Paint one level thumbnail: an `side*side` grid of sRGB pixels
/// stretched to fill `rect`, with nearest-neighbor sampling so the
/// palette structure stays crisp at large zoom factors.
pub fn paint_level(ui: &mut Ui, rect: Rect, pixels: &[Srgb8], side: usize, tex_id: &str) {
    let color_pixels: Vec<Color32> = pixels
        .iter()
        .map(|p| Color32::from_rgba_unmultiplied(p.r, p.g, p.b, 255))
        .collect();
    let image = ColorImage {
        size: [side, side],
        pixels: color_pixels,
    };
    let handle: TextureHandle =
        ui.ctx().load_texture(tex_id, image, TextureOptions::NEAREST);
    let painter = ui.painter_at(rect);
    painter.image(
        handle.id(),
        rect,
        Rect::from_min_max(egui::pos2(0.0, 0.0), egui::pos2(1.0, 1.0)),
        Color32::WHITE,
    );
    painter.rect_stroke(
        rect,
        Rounding::same(theme::R_S as u8),
        Stroke::new(1.0, theme::DIM),
        StrokeKind::Inside,
    );
}

/// Paint a horizontal strip of level thumbnails, all with the same
/// height.  Widths are uniform (each level fills an equal slot),
/// annotated with a small level label underneath.
pub fn paint_strip(
    ui: &mut Ui,
    rect: Rect,
    levels: &[(&str, &[Srgb8], usize)], // (label, pixels, side)
    id_prefix: &str,
) {
    let n = levels.len() as f32;
    if n == 0.0 {
        return;
    }
    let gap = 4.0;
    let slot_w = (rect.width() - (n - 1.0) * gap) / n;
    let label_h = 14.0;
    let tile_h = rect.height() - label_h;
    for (i, (label, pixels, side)) in levels.iter().enumerate() {
        let x = rect.min.x + (i as f32) * (slot_w + gap);
        let tile = Rect::from_min_size(
            egui::pos2(x, rect.min.y),
            egui::vec2(slot_w.min(tile_h), tile_h),
        );
        paint_level(ui, tile, pixels, *side, &format!("{}-{}", id_prefix, i));
        let label_rect = Rect::from_min_size(
            egui::pos2(x, tile.bottom() + 2.0),
            egui::vec2(slot_w, label_h),
        );
        ui.painter_at(label_rect).text(
            label_rect.center(),
            egui::Align2::CENTER_CENTER,
            *label,
            egui::FontId::monospace(10.0),
            theme::FG_SECONDARY,
        );
    }
}

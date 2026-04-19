//! Draw a `Plane` of cube-slice cells as a rectangular egui image.
//!
//! Uses egui's `ColorImage` + `TextureHandle` so the rendered pixel
//! grid is created once per redraw and streamed to the GPU.

use egui::{Color32, ColorImage, Rect, TextureHandle, TextureOptions, Ui};

use crate::geom::Plane;

pub struct CubeSliceView;

impl CubeSliceView {
    /// Paint the slice filling `rect`. A fresh texture is allocated
    /// every frame; egui caches by id, but the underlying bytes are
    /// recomputed from `plane`.
    pub fn show(ui: &mut Ui, plane: &Plane, rect: Rect, tex_id: &str) {
        let pixels: Vec<Color32> = plane
            .cells
            .iter()
            .map(|c| {
                let [r, g, b, a] = c.rgba_bytes();
                Color32::from_rgba_unmultiplied(r, g, b, a)
            })
            .collect();
        let image = ColorImage {
            size: [plane.width, plane.height],
            pixels,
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
    }
}

//! Explore screen — axis + 64-frame scrubber. MVP stub.

use egui::{Align, Layout, Ui};

use crate::theme;

pub fn show(ui: &mut Ui) {
    let rect = ui.available_rect_before_wrap();
    ui.painter_at(rect).rect_filled(rect, egui::Rounding::ZERO, theme::SURFACE);
    ui.with_layout(Layout::top_down(Align::Center), |ui| {
        ui.add_space(theme::S_XXL);
        ui.colored_label(theme::ACCENT, "Explore");
        ui.add_space(theme::S_S);
        ui.colored_label(theme::DIM, "64-frame axis scrubber — coming in R5");
    });
}

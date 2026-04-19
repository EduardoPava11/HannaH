//! MathLab screen — live readouts. MVP stub.

use egui::{Align, Layout, Ui};

use crate::theme;

pub fn show(ui: &mut Ui) {
    let rect = ui.available_rect_before_wrap();
    ui.painter_at(rect).rect_filled(rect, egui::Rounding::ZERO, theme::SURFACE);
    ui.with_layout(Layout::top_down(Align::Center), |ui| {
        ui.add_space(theme::S_XXL);
        ui.colored_label(theme::AXIS_B, "MathLab");
        ui.add_space(theme::S_S);
        ui.colored_label(theme::DIM, "live readouts + r_mid(t) + matrices — R6");
    });
}

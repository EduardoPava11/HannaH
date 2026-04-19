//! iOS-style bottom tab bar.

use egui::{Align, Layout, Response, Sense, Ui};

use crate::theme;
use crate::views::Screen;

pub fn tab_bar(ui: &mut Ui, active: &mut Screen) -> Response {
    let height = 64.0;
    let rect = egui::Rect::from_min_size(
        ui.available_rect_before_wrap().min,
        egui::vec2(ui.available_width(), height),
    );
    let response = ui.allocate_rect(rect, Sense::click());

    let painter = ui.painter_at(rect);
    painter.rect_filled(
        rect,
        egui::Rounding::ZERO,
        theme::SURFACE_HI,
    );
    painter.line_segment(
        [rect.left_top(), rect.right_top()],
        egui::Stroke::new(1.0, theme::DIM),
    );

    let mut tabs_ui = ui.new_child(
        egui::UiBuilder::new()
            .max_rect(rect.shrink(theme::S_S))
            .layout(Layout::left_to_right(Align::Center)),
    );
    tabs_ui.spacing_mut().item_spacing.x = theme::S_L;

    for screen in Screen::ALL {
        let selected = *active == screen;
        let color = if selected { theme::FG_PRIMARY } else { theme::DIM };
        let label = screen.label();
        let text = egui::RichText::new(label).color(color).size(14.0);
        if tabs_ui
            .add(egui::Button::new(text).frame(false))
            .clicked()
        {
            *active = screen;
        }
        tabs_ui.add_space(4.0);
    }

    response
}

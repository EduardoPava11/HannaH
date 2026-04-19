//! Phone-shaped viewport layout helpers.
//!
//! We want a free-resizable window that *looks like* the iPhone 17 Pro.
//! We enforce 19.5:9 portrait by letterboxing content inside whatever
//! size the OS gives us. The outer `ui.available_rect_before_wrap()` is
//! clamped to the largest phone-aspect rectangle it can contain.

use egui::{Rect, Ui, Vec2};

use crate::theme::PHONE_ASPECT;

/// Shrink `outer` to the largest rectangle that fits and has the phone
/// aspect ratio.
pub fn phone_rect_within(outer: Rect) -> Rect {
    let outer_size = outer.size();
    let fit_by_width = Vec2::new(outer_size.x, outer_size.x / PHONE_ASPECT);
    let content = if fit_by_width.y <= outer_size.y {
        fit_by_width
    } else {
        Vec2::new(outer_size.y * PHONE_ASPECT, outer_size.y)
    };
    let offset = (outer_size - content) * 0.5;
    Rect::from_min_size(outer.min + offset, content)
}

/// Convenience: run `body` inside a phone-shaped centered child UI.
pub fn phone_frame<R>(ui: &mut Ui, body: impl FnOnce(&mut Ui) -> R) -> R {
    let outer = ui.available_rect_before_wrap();
    let inner = phone_rect_within(outer);
    let mut child = ui.new_child(
        egui::UiBuilder::new()
            .max_rect(inner)
            .layout(egui::Layout::top_down(egui::Align::Center)),
    );
    body(&mut child)
}

//! eframe::App root with tab bar, phone-shaped layout, and a fixed
//! 60 Hz redraw loop.

use eframe::{egui, App, Frame};

use crate::phone;
use crate::theme;
use crate::views::{explore, math_lab, studio::Studio, Screen};
use crate::widgets::tab_bar;

pub struct HannahStudio {
    screen: Screen,
    studio: Studio,
}

impl Default for HannahStudio {
    fn default() -> Self {
        Self {
            screen: Screen::Studio,
            studio: Studio::new(),
        }
    }
}

impl App for HannahStudio {
    fn update(&mut self, ctx: &egui::Context, _frame: &mut Frame) {
        // Keep the app repainting so the simulated camera advances.
        ctx.request_repaint();

        let now = ctx.input(|i| i.time);
        if matches!(self.screen, Screen::Studio) {
            self.studio.update(now);
        }

        egui::CentralPanel::default()
            .frame(egui::Frame::NONE.fill(theme::SURFACE))
            .show(ctx, |ui| {
                phone::phone_frame(ui, |phone_ui| {
                    // Split phone area into content + tab bar.
                    let full_rect = phone_ui.available_rect_before_wrap();
                    let tab_h = 64.0;
                    let content_rect = egui::Rect::from_min_max(
                        full_rect.min,
                        egui::pos2(full_rect.max.x, full_rect.max.y - tab_h),
                    );
                    let tabs_rect = egui::Rect::from_min_max(
                        egui::pos2(full_rect.min.x, full_rect.max.y - tab_h),
                        full_rect.max,
                    );

                    let mut content_ui = phone_ui.new_child(
                        egui::UiBuilder::new()
                            .max_rect(content_rect)
                            .layout(egui::Layout::top_down(egui::Align::Min)),
                    );
                    match self.screen {
                        Screen::Studio  => self.studio.show(&mut content_ui),
                        Screen::Explore => explore::show(&mut content_ui),
                        Screen::MathLab => math_lab::show(&mut content_ui),
                    }

                    let mut tabs_ui = phone_ui.new_child(
                        egui::UiBuilder::new()
                            .max_rect(tabs_rect)
                            .layout(egui::Layout::left_to_right(egui::Align::Center)),
                    );
                    tab_bar(&mut tabs_ui, &mut self.screen);
                });
            });
    }
}

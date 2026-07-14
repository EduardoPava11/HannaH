//! HannaH Studio — Rust + egui MVP of the iPhone 17 Pro app.

mod animation;
mod app;
mod axis_split;
mod geom;
mod palette_cascade;
mod phone;
mod pyramid;
mod reconstruct;
mod ring_buffer;
mod synth_camera;
mod theme;
mod views;
mod widgets;

use eframe::egui;

fn main() -> eframe::Result<()> {
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default()
            .with_title("HannaH Studio")
            .with_inner_size([theme::PHONE_W, theme::PHONE_H])
            .with_min_inner_size([320.0, 568.0])
            .with_resizable(true),
        ..Default::default()
    };
    eframe::run_native(
        "hannah-studio",
        options,
        Box::new(|_cc| Ok(Box::<app::HannahStudio>::default())),
    )
}

//! Studio screen: the live 4-frame ring buffer + REC button.

use egui::{Align, Color32, Layout, Rect, Rounding, Sense, Stroke, StrokeKind, Ui};

use crate::geom::{render_slice, CubeAxis, Plane};
use crate::ring_buffer::{RecState, RingBuffer};
use crate::theme;
use crate::widgets::{CubeSliceView, FingerprintGrid, PaletteBar};

pub struct Studio {
    pub ring: RingBuffer,
    pub last_ui_time: f64,
    pub slice_cache: Option<Plane>,
    pub palette_a: Vec<(f32, f32, f32)>,
    pub palette_b: Vec<(f32, f32, f32)>,
}

impl Studio {
    pub fn new() -> Self {
        Self {
            ring: RingBuffer::new(CubeAxis::Diagonal),
            last_ui_time: 0.0,
            slice_cache: None,
            palette_a: vec![(0.1, 0.1, 0.1); 64],
            palette_b: vec![(0.1, 0.1, 0.1); 64],
        }
    }

    pub fn update(&mut self, now: f64) {
        let dt = (now - self.last_ui_time).max(0.0).min(0.1);
        self.last_ui_time = now;
        self.ring.advance(dt);

        // Always re-render the slice at a small resolution for fluid
        // preview. 128 is fast enough for 60 fps and detailed enough
        // visually.
        let plane = render_slice(128, self.ring.latest);
        self.refresh_palettes(&plane);
        self.slice_cache = Some(plane);
    }

    fn refresh_palettes(&mut self, plane: &Plane) {
        // Sample 64 points along the horizontal centerline for the
        // left bar and vertical centerline for the right bar. Real
        // implementation will swap in the MidCircleHistSplit output.
        let (w, h) = plane.size();
        if w == 0 || h == 0 {
            return;
        }
        self.palette_a = (0..64)
            .map(|i| {
                let x = (i as f32 + 0.5) * w as f32 / 64.0;
                let y = h as f32 * 0.5;
                let c = plane.get((x as usize).min(w - 1), (y as usize).min(h - 1));
                (c.r, c.g, c.b)
            })
            .collect();
        self.palette_b = (0..64)
            .map(|i| {
                let y = (i as f32 + 0.5) * h as f32 / 64.0;
                let x = w as f32 * 0.5;
                let c = plane.get((x as usize).min(w - 1), (y as usize).min(h - 1));
                (c.r, c.g, c.b)
            })
            .collect();
    }

    pub fn show(&mut self, ui: &mut Ui) {
        let rect = ui.available_rect_before_wrap();
        let painter = ui.painter_at(rect);
        painter.rect_filled(rect, Rounding::ZERO, theme::SURFACE);

        // Header
        let header = Rect::from_min_size(
            rect.min + egui::vec2(theme::S_L, theme::S_L),
            egui::vec2(rect.width() - 2.0 * theme::S_L, 32.0),
        );
        let mut header_ui = ui.new_child(
            egui::UiBuilder::new()
                .max_rect(header)
                .layout(Layout::left_to_right(Align::Center)),
        );
        header_ui.colored_label(theme::AXIS_D, "HannaH · Studio");
        header_ui.with_layout(Layout::right_to_left(Align::Center), |ui| {
            ui.colored_label(
                theme::DIM,
                format!("20 fps   tick {}", self.ring.ticks),
            );
        });

        // Viewfinder + palette bars
        let bar_w = 16.0;
        let viewfinder_side = (rect.width() - 2.0 * (bar_w + theme::S_M) - 2.0 * theme::S_L).min(rect.width() - 2.0 * theme::S_L);
        let viewfinder_top = header.bottom() + theme::S_L;
        let viewfinder_rect = Rect::from_center_size(
            egui::pos2(rect.center().x, viewfinder_top + viewfinder_side * 0.5),
            egui::vec2(viewfinder_side, viewfinder_side),
        );

        let left_bar = Rect::from_min_size(
            egui::pos2(viewfinder_rect.left() - bar_w - theme::S_M, viewfinder_rect.top()),
            egui::vec2(bar_w, viewfinder_rect.height()),
        );
        let right_bar = Rect::from_min_size(
            egui::pos2(viewfinder_rect.right() + theme::S_M, viewfinder_rect.top()),
            egui::vec2(bar_w, viewfinder_rect.height()),
        );

        if let Some(plane) = &self.slice_cache {
            CubeSliceView::show(ui, plane, viewfinder_rect, "studio-viewfinder");
            painter.rect_stroke(
                viewfinder_rect,
                Rounding::same(theme::R_M as u8),
                Stroke::new(1.0, theme::DIM),
                StrokeKind::Inside,
            );
        }
        PaletteBar::show(ui, left_bar, &self.palette_a);
        PaletteBar::show(ui, right_bar, &self.palette_b);

        // Fingerprint grid
        let fp_top = viewfinder_rect.bottom() + theme::S_L;
        let fp_side = (rect.width() - 2.0 * theme::S_L).min(200.0);
        let fp_rect = Rect::from_center_size(
            egui::pos2(rect.center().x, fp_top + fp_side * 0.5),
            egui::vec2(fp_side, fp_side * 0.5),
        );
        if let Some(plane) = &self.slice_cache {
            FingerprintGrid::show(ui, fp_rect, plane);
        }

        let fp_label = Rect::from_min_size(
            egui::pos2(rect.min.x + theme::S_L, fp_rect.top() - 20.0),
            egui::vec2(rect.width() - 2.0 * theme::S_L, 16.0),
        );
        ui.painter_at(fp_label).text(
            fp_label.min,
            egui::Align2::LEFT_TOP,
            "latest 16×16 fingerprint",
            egui::FontId::monospace(12.0),
            theme::FG_SECONDARY,
        );

        // Ring indicator + REC
        let controls_top = fp_rect.bottom() + theme::S_XL;
        self.draw_ring_indicator(ui, rect, controls_top);
        self.draw_rec_button(ui, rect, controls_top + 40.0);
    }

    fn draw_ring_indicator(&mut self, ui: &Ui, outer: Rect, y: f32) {
        let painter = ui.painter_at(outer);
        let chip_w = 20.0;
        let gap    = 6.0;
        let total  = 4.0 * chip_w + 3.0 * gap;
        let x0 = outer.center().x - total * 0.5;
        for i in 0..4 {
            let x = x0 + (i as f32) * (chip_w + gap);
            let active = i as u8 == self.ring.frame_in_cycle;
            let fill = if active { theme::ACCENT } else { theme::SURFACE_HI };
            painter.rect_filled(
                Rect::from_min_size(egui::pos2(x, y), egui::vec2(chip_w, 12.0)),
                Rounding::same(3),
                fill,
            );
        }
        painter.text(
            egui::pos2(outer.center().x, y + 20.0),
            egui::Align2::CENTER_TOP,
            self.ring.state.label(),
            egui::FontId::monospace(11.0),
            theme::FG_SECONDARY,
        );
    }

    fn draw_rec_button(&mut self, ui: &mut Ui, outer: Rect, y: f32) {
        let size = 72.0;
        let rect = Rect::from_center_size(
            egui::pos2(outer.center().x, y + size * 0.5),
            egui::vec2(size, size),
        );
        let resp = ui.allocate_rect(rect, Sense::click());
        let painter = ui.painter_at(rect);

        let ring_color = match self.ring.state {
            RecState::Recording { .. } => theme::REC_RED,
            RecState::ArmedWaiting       => theme::FOCUS,
            _                            => theme::FG_PRIMARY,
        };
        painter.circle_stroke(rect.center(), size * 0.5 - 2.0, Stroke::new(3.0, ring_color));
        painter.circle_filled(rect.center(), size * 0.5 - 8.0, theme::REC_RED);

        if resp.clicked() {
            match self.ring.state {
                RecState::Idle | RecState::Done => self.ring.arm(),
                _ => self.ring.reset(),
            }
        }
        painter.text(
            egui::pos2(rect.center().x, rect.bottom() + 14.0),
            egui::Align2::CENTER_TOP,
            match self.ring.state {
                RecState::Recording { group, frame } =>
                    format!("{:02}/64 ({},{})", self.ring.captured.len(), group, frame),
                RecState::Done                        => "tap to reset".into(),
                RecState::ArmedWaiting                => "waiting…".into(),
                _                                     => "REC".into(),
            },
            egui::FontId::monospace(12.0),
            Color32::WHITE,
        );
    }
}

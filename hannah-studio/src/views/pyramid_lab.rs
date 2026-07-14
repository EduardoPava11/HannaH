//! Pyramid tab: synthetic camera → 7-level cascade → reconstruction
//! strip + AxisRule selector + ring phase indicator + REC button.

use egui::{Align, Align2, FontId, Layout, Rect, Rounding, Sense, Ui};

use crate::axis_split::AxisRule;
use crate::palette_cascade::{Cascade, STUDIO_BASE, STUDIO_SIDES};
use crate::pyramid::RawFrame;
use crate::reconstruct::reconstruct_strip;
use crate::synth_camera::synth_frame;
use crate::theme;
use crate::widgets::pyramid_strip;

const CYCLE_SECONDS: f64 = 5.0;
const FRAMES_PER_SECOND: f64 = 20.0;

pub struct PyramidLab {
    rule: AxisRule,
    ring: [RawFrame<{ STUDIO_BASE }>; 4],
    cascade: Option<Cascade>,
    tick: u64,
    phase: u8,
    rec_armed: bool,
}

impl PyramidLab {
    pub fn new() -> Self {
        let ring: [RawFrame<{ STUDIO_BASE }>; 4] = [
            synth_frame::<{ STUDIO_BASE }>(0.0),
            synth_frame::<{ STUDIO_BASE }>(0.05),
            synth_frame::<{ STUDIO_BASE }>(0.10),
            synth_frame::<{ STUDIO_BASE }>(0.15),
        ];
        let cascade = Some(Cascade::build(&ring, AxisRule::MaxVariance));
        Self {
            rule: AxisRule::MaxVariance,
            ring,
            cascade,
            tick: 0,
            phase: 0,
            rec_armed: false,
        }
    }

    /// Advance the ring at 20 Hz.  Each `update` call at `now` advances
    /// as many ticks as have passed since the last call.  Cascade is
    /// rebuilt every 4 ticks (5 Hz) or when the `AxisRule` changes.
    pub fn update(&mut self, now: f64) {
        let target_tick = (now * FRAMES_PER_SECOND) as u64;
        while self.tick < target_tick {
            self.tick += 1;
            let t = (self.tick as f64 / FRAMES_PER_SECOND) / CYCLE_SECONDS;
            let slot = (self.tick as usize) & 3;
            self.ring[slot] = synth_frame::<{ STUDIO_BASE }>(t as f32);
            self.phase = slot as u8;
            if slot == 0 {
                self.cascade = Some(Cascade::build(&self.ring, self.rule));
            }
        }
    }

    pub fn show(&mut self, ui: &mut Ui) {
        let rect = ui.available_rect_before_wrap();
        let painter = ui.painter_at(rect);
        painter.rect_filled(rect, Rounding::ZERO, theme::SURFACE);

        let pad = theme::S_L;
        let mut y = rect.min.y + pad;

        // ---- Header ----
        let header_h = 28.0;
        let header = Rect::from_min_size(
            egui::pos2(rect.min.x + pad, y),
            egui::vec2(rect.width() - 2.0 * pad, header_h),
        );
        ui.painter_at(header).text(
            header.left_top(),
            Align2::LEFT_TOP,
            "HannaH · Pyramid",
            FontId::monospace(16.0),
            theme::AXIS_D,
        );
        ui.painter_at(header).text(
            header.right_top(),
            Align2::RIGHT_TOP,
            format!("tick {}  phase {}", self.tick, self.phase),
            FontId::monospace(12.0),
            theme::DIM,
        );
        y += header_h + theme::S_M;

        // ---- L0 preview (square, centered) ----
        let l0_side = (rect.width() - 2.0 * pad).min(220.0);
        let l0_rect = Rect::from_min_size(
            egui::pos2(rect.center().x - l0_side * 0.5, y),
            egui::vec2(l0_side, l0_side),
        );
        if let Some(c) = &self.cascade {
            pyramid_strip::paint_level(ui, l0_rect, &c.l0_preview, STUDIO_BASE, "pyr-l0");
        }
        y += l0_side + theme::S_M;

        // ---- 6-level strip L1..L6 ----
        let strip_h = 64.0;
        let strip_rect = Rect::from_min_size(
            egui::pos2(rect.min.x + pad, y),
            egui::vec2(rect.width() - 2.0 * pad, strip_h),
        );
        if let Some(c) = &self.cascade {
            let items: Vec<(&str, &[_], usize)> = (1..=6)
                .map(|n| {
                    let label: &str = match n {
                        1 => "L1 2",
                        2 => "L2 4",
                        3 => "L3 8",
                        4 => "L4 16",
                        5 => "L5 32",
                        _ => "L6 64",
                    };
                    (label, c.previews[n].as_slice(), STUDIO_SIDES[n])
                })
                .collect();
            pyramid_strip::paint_strip(ui, strip_rect, &items, "pyr-strip");
        }
        y += strip_h + theme::S_M;

        // ---- Reconstruction strip L6 → L5 → L4 ----
        let recon_h = 72.0;
        let recon_rect = Rect::from_min_size(
            egui::pos2(rect.min.x + pad, y),
            egui::vec2(rect.width() - 2.0 * pad, recon_h),
        );
        ui.painter_at(recon_rect).text(
            recon_rect.left_top() - egui::vec2(0.0, 14.0),
            Align2::LEFT_TOP,
            "Reconstruction (L6 → L5 → L4)",
            FontId::monospace(11.0),
            theme::FG_SECONDARY,
        );
        if let Some(c) = &self.cascade {
            let (l6, l5, l4) = reconstruct_strip(&c.index_planes[6], STUDIO_SIDES[6]);
            let pal = &c.palettes[6];
            let render = |plane: &[u8]| -> Vec<crate::pyramid::Srgb8> {
                plane
                    .iter()
                    .map(|&i| {
                        let c = pal[i as usize];
                        let q = |v: f32| -> u8 { (v.clamp(0.0, 1.0) * 255.0 + 0.5) as u8 };
                        crate::pyramid::Srgb8 { r: q(c.r), g: q(c.g), b: q(c.b) }
                    })
                    .collect()
            };
            let items: Vec<(&str, Vec<_>, usize)> = vec![
                ("L6 16²", render(&l6), STUDIO_SIDES[6]),
                ("L5 32²", render(&l5), STUDIO_SIDES[6] * 2),
                ("L4 64²", render(&l4), STUDIO_SIDES[6] * 4),
            ];
            // Adapt the items into the &[Srgb8] shape expected by paint_strip.
            let as_refs: Vec<(&str, &[crate::pyramid::Srgb8], usize)> = items
                .iter()
                .map(|(lbl, pix, side)| (*lbl, pix.as_slice(), *side))
                .collect();
            pyramid_strip::paint_strip(ui, recon_rect, &as_refs, "pyr-recon");
        }
        y += recon_h + theme::S_M;

        // ---- Controls: AxisRule + Ring phase + REC ----
        let controls_h = 64.0;
        let controls_rect = Rect::from_min_size(
            egui::pos2(rect.min.x + pad, y),
            egui::vec2(rect.width() - 2.0 * pad, controls_h),
        );
        self.draw_controls(ui, controls_rect);
    }

    fn draw_controls(&mut self, ui: &mut Ui, rect: Rect) {
        let mut controls_ui = ui.new_child(
            egui::UiBuilder::new()
                .max_rect(rect)
                .layout(Layout::left_to_right(Align::Center)),
        );
        controls_ui.label("AxisRule:");
        egui::ComboBox::from_id_salt("pyramid-axis-rule")
            .selected_text(self.rule.label())
            .show_ui(&mut controls_ui, |ui| {
                for &r in &AxisRule::ALL {
                    if ui.selectable_label(self.rule == r, r.label()).clicked() {
                        if self.rule != r {
                            self.rule = r;
                            self.cascade = Some(Cascade::build(&self.ring, self.rule));
                        }
                    }
                }
            });
        controls_ui.add_space(theme::S_L);

        // Ring phase indicator: 4 chips
        let chip_w = 16.0;
        let gap = 4.0;
        let total = 4.0 * chip_w + 3.0 * gap;
        let (phase_rect, _) = controls_ui.allocate_exact_size(
            egui::vec2(total, 14.0),
            Sense::hover(),
        );
        let painter = controls_ui.painter_at(phase_rect);
        for i in 0..4 {
            let x = phase_rect.min.x + (i as f32) * (chip_w + gap);
            let active = i as u8 == self.phase;
            let fill = if active { theme::ACCENT } else { theme::SURFACE_HI };
            painter.rect_filled(
                Rect::from_min_size(egui::pos2(x, phase_rect.min.y), egui::vec2(chip_w, 14.0)),
                Rounding::same(3),
                fill,
            );
        }
        controls_ui.add_space(theme::S_L);

        // REC button
        let rec_label = if self.rec_armed { "● REC" } else { "REC" };
        let rec_color = if self.rec_armed { theme::REC_RED } else { theme::FG_PRIMARY };
        let text = egui::RichText::new(rec_label).color(rec_color).monospace();
        if controls_ui.button(text).clicked() {
            self.rec_armed = !self.rec_armed;
        }
    }
}


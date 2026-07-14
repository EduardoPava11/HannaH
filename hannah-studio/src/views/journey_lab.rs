//! JourneyLab screen: the design surface for `Hannah.PaletteJourney`.
//!
//! Exposes the four strategy enums as combo selectors, the `BitLayout`
//! as three number fields, and renders the live Walsh spectrum of a
//! synthetic 256-length signal derived from the current config so the
//! developer can see the spine / delta split update as choices change.
//!
//! The synthetic input is deliberately schematic — the production
//! pipeline would feed in coefficients derived from the ring buffer's
//! 4-frame group palette. For MVP the live signal tracks the config so
//! the widget actually moves.

use egui::{Align, ComboBox, Layout, Rect, Ui};

use crate::geom::harmonic::{
    walsh_forward, Aggregation, BitLayout, ConeFit, JourneyConfig, Origin,
    PartitionRule, SplitStrategy,
};
use crate::theme;
use crate::widgets::{
    palette_cone_view::ConeInfo, JourneyTreeView, PaletteConeView, WalshSpectrum,
};

pub struct JourneyLab {
    pub cfg: JourneyConfig,
    /// Phase animator in [0, 1) so the widget refreshes visibly.
    pub phase: f32,
    pub spine_size: usize,
}

impl Default for JourneyLab {
    fn default() -> Self {
        Self {
            cfg: JourneyConfig::default(),
            phase: 0.0,
            spine_size: 192,
        }
    }
}

impl JourneyLab {
    pub fn update(&mut self, dt: f32) {
        self.phase = (self.phase + dt * 0.25).fract();
    }

    pub fn show(&mut self, ui: &mut Ui) {
        let rect = ui.available_rect_before_wrap();
        ui.painter_at(rect)
            .rect_filled(rect, egui::Rounding::ZERO, theme::SURFACE);

        ui.with_layout(Layout::top_down(Align::Min), |ui| {
            ui.add_space(theme::S_L);
            ui.horizontal(|ui| {
                ui.add_space(theme::S_L);
                ui.colored_label(theme::AXIS_D, "Journey Lab");
                ui.add_space(theme::S_L);
                ui.colored_label(
                    theme::DIM,
                    "PaletteJourney config · Walsh spectrum",
                );
            });
            ui.add_space(theme::S_M);

            // Config block
            ui.horizontal(|ui| {
                ui.add_space(theme::S_L);
                ui.vertical(|ui| self.config_panel(ui));
            });
            ui.add_space(theme::S_M);

            // Walsh spectrum
            let walsh_top = ui.cursor().top();
            let walsh_rect = Rect::from_min_size(
                egui::pos2(rect.min.x + theme::S_L, walsh_top),
                egui::vec2(rect.width() - 2.0 * theme::S_L, 160.0),
            );
            let signal = synthesize_signal(&self.cfg, self.phase);
            let coeffs = walsh_forward(&signal);
            WalshSpectrum::show(
                ui,
                walsh_rect,
                &coeffs,
                self.spine_size,
                self.cfg.layout,
            );

            // Cone view + tree side by side below the spectrum.
            let row_top = walsh_top + 170.0;
            let row_h = 180.0;
            let col_w = (rect.width() - 3.0 * theme::S_L) * 0.5;
            let cone_rect = Rect::from_min_size(
                egui::pos2(rect.min.x + theme::S_L, row_top),
                egui::vec2(col_w, row_h),
            );
            let tree_rect = Rect::from_min_size(
                egui::pos2(cone_rect.max.x + theme::S_L, row_top),
                egui::vec2(col_w, row_h),
            );
            let cones = synthesize_cones(&self.cfg, self.phase);
            PaletteConeView::show(ui, cone_rect, &cones);

            let depth = self.cfg.depth.min(5);
            let (white_tints, black_tints) = synthesize_tree_tints(depth, self.phase);
            JourneyTreeView::show(ui, tree_rect, depth, &white_tints, &black_tints);
        });
    }

    fn config_panel(&mut self, ui: &mut Ui) {
        let w = 200.0;

        ComboBox::from_label("Partition")
            .width(w)
            .selected_text(self.cfg.partition.label())
            .show_ui(ui, |ui| {
                for opt in PartitionRule::ALL.iter().copied() {
                    ui.selectable_value(&mut self.cfg.partition, opt, opt.label());
                }
            });

        ComboBox::from_label("Cone fit")
            .width(w)
            .selected_text(self.cfg.cone_fit.label())
            .show_ui(ui, |ui| {
                for opt in ConeFit::ALL.iter().copied() {
                    ui.selectable_value(&mut self.cfg.cone_fit, opt, opt.label());
                }
            });

        ComboBox::from_label("Split")
            .width(w)
            .selected_text(self.cfg.split.label())
            .show_ui(ui, |ui| {
                for opt in SplitStrategy::ALL.iter().copied() {
                    ui.selectable_value(&mut self.cfg.split, opt, opt.label());
                }
            });

        ComboBox::from_label("Aggregate")
            .width(w)
            .selected_text(self.cfg.aggregate.label())
            .show_ui(ui, |ui| {
                for opt in Aggregation::ALL.iter().copied() {
                    ui.selectable_value(&mut self.cfg.aggregate, opt, opt.label());
                }
            });

        ui.add_space(theme::S_S);
        ui.colored_label(theme::FG_SECONDARY, "BitLayout");
        ui.horizontal(|ui| {
            bit_field(ui, "origin", &mut self.cfg.layout.origin, 1..=2);
            bit_field(ui, "split",  &mut self.cfg.layout.split,  1..=7);
            bit_field(ui, "frame",  &mut self.cfg.layout.frame,  0..=4);
        });
        let total = self.cfg.layout.total_bits();
        ui.colored_label(
            if total == 8 { theme::ACCENT } else { theme::AXIS_R },
            format!(
                "2^{} = {}{}",
                total,
                self.cfg.layout.cardinality(),
                if total == 8 { "" } else { "  (target 256)" },
            ),
        );

        ui.add_space(theme::S_S);
        ui.horizontal(|ui| {
            ui.colored_label(theme::FG_SECONDARY, "Spine size");
            let mut s = self.spine_size as i32;
            if ui.add(egui::DragValue::new(&mut s)
                        .range(0..=self.cfg.layout.cardinality() as i32)
                        .speed(1))
                .changed()
            {
                self.spine_size = s.max(0) as usize;
            }
        });
    }
}

fn bit_field(ui: &mut Ui, label: &str, value: &mut u8, range: std::ops::RangeInclusive<u8>) {
    ui.vertical(|ui| {
        ui.colored_label(theme::DIM, label);
        let mut v = *value as i32;
        let (start, end) = (*range.start() as i32, *range.end() as i32);
        if ui.add(egui::DragValue::new(&mut v).range(start..=end).speed(0.1)).changed() {
            *value = v.max(start).min(end) as u8;
        }
    });
}

/// Placeholder level-order tint lists for the journey tree. Root is
/// the origin color; deeper nodes step toward the far corner with a
/// per-node hue swing driven by the current phase.
fn synthesize_tree_tints(depth: u8, phase: f32) -> (Vec<(f32, f32, f32)>, Vec<(f32, f32, f32)>) {
    let n_nodes = (1usize << (depth as usize + 1)) - 1;
    let two_pi = std::f32::consts::TAU;
    let mut white = Vec::with_capacity(n_nodes);
    let mut black = Vec::with_capacity(n_nodes);
    for idx in 0..n_nodes {
        let level = ((idx + 1) as f32).log2().floor();
        let t = level / (depth.max(1) as f32);
        let hue = ((idx as f32) * 0.13 + phase) * two_pi;
        let chroma = 0.2 + t * 0.2;
        let wl = 1.0 - t * 0.8;
        let bl = t * 0.8;
        white.push(((wl + hue.cos() * chroma).clamp(0.0, 1.0),
                    (wl + (hue + 2.094).cos() * chroma).clamp(0.0, 1.0),
                    (wl + (hue + 4.189).cos() * chroma).clamp(0.0, 1.0)));
        black.push(((bl + hue.sin() * chroma).clamp(0.0, 1.0),
                    (bl + (hue + 2.094).sin() * chroma).clamp(0.0, 1.0),
                    (bl + (hue + 4.189).sin() * chroma).clamp(0.0, 1.0)));
    }
    (white, black)
}

/// Build placeholder SH cones (one per origin) that react to the
/// config so the preview moves. Will be replaced with live data from
/// the Haskell builder once the Rust/Haskell bridge is in place.
fn synthesize_cones(cfg: &JourneyConfig, phase: f32) -> Vec<ConeInfo> {
    let half_angle = match cfg.cone_fit {
        ConeFit::MeanSpread           => 0.35,
        ConeFit::PCAAxis              => 0.20,
        ConeFit::SphericalHarmonic(_) => 0.50,
    };
    let swing = (phase * std::f32::consts::TAU).sin() * 0.2;
    let base_axis = match cfg.split {
        SplitStrategy::Antipode           => (1.0,  1.0, -1.0),
        SplitStrategy::HaarDetail         => (1.0,  0.0,  0.0),
        SplitStrategy::WalshProjection(_) => (0.5, -0.5,  0.5),
    };
    let white_axis = (
        base_axis.0 + swing,
        base_axis.1 - swing * 0.5,
        base_axis.2,
    );
    let black_axis = (
        -base_axis.0 + swing * 0.5,
        -base_axis.1,
        -base_axis.2 + swing,
    );
    vec![
        ConeInfo { apex: Origin::White, axis: white_axis, half_angle, weight: 0.9 },
        ConeInfo { apex: Origin::Black, axis: black_axis, half_angle, weight: 0.9 },
    ]
}

/// Build a schematic 256-length signal that reacts to the config. Low
/// frequencies come from the partition+split choice, high frequencies
/// come from frame-bit structure. Phase rotates in [0, 1) so the user
/// sees the spectrum breathe.
fn synthesize_signal(cfg: &JourneyConfig, phase: f32) -> Vec<f32> {
    let n = cfg.layout.cardinality();
    let origin_w = match cfg.partition {
        PartitionRule::ByBayer         => 1.0,
        PartitionRule::ByLuminance(t)  => 1.0 - (t - 0.5).abs(),
        PartitionRule::ByCornerDist    => 0.8,
    };
    let split_w = match cfg.split {
        SplitStrategy::Antipode           => 0.3,
        SplitStrategy::HaarDetail         => 1.0,
        SplitStrategy::WalshProjection(_) => 0.7,
    };
    let cone_w = match cfg.cone_fit {
        ConeFit::MeanSpread           => 0.5,
        ConeFit::PCAAxis              => 0.8,
        ConeFit::SphericalHarmonic(_) => 1.0,
    };
    let agg_w = match cfg.aggregate {
        Aggregation::WeightedMean     => 0.7,
        Aggregation::ConeIntersection => 0.4,
        Aggregation::SHMean           => 0.9,
    };
    let two_pi = std::f32::consts::TAU;
    (0..n)
        .map(|i| {
            let (o, s, f) = cfg.layout.slice(i);
            let of = o as f32;
            let sf = s as f32 / (1u32 << cfg.layout.split.max(1) as u32) as f32;
            let ff = f as f32 / (1u32 << cfg.layout.frame.max(1) as u32) as f32;
            origin_w * (of - 0.5)
                + split_w * (two_pi * sf + phase * two_pi).sin()
                + cone_w  * (two_pi * sf * 3.0).cos() * 0.4
                + agg_w   * (two_pi * ff + phase * two_pi * 0.5).sin() * 0.5
        })
        .collect()
}

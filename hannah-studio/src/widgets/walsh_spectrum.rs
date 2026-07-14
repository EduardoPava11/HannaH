//! Walsh-Hadamard coefficient spectrum — 256 bars, grouped by the
//! `BitLayout` bit slices, spine vs delta shaded.
//!
//! Input: a coefficient vector (already Walsh-transformed). Typical
//! use is to feed this the output of `geom::harmonic::walsh_forward`
//! applied to a 256-length luminance (or per-channel) signal derived
//! from the 4-frame group palette.

use egui::{Color32, Rect, Rounding, Stroke, StrokeKind, Ui};

use crate::geom::harmonic::BitLayout;
use crate::theme;

pub struct WalshSpectrum;

impl WalshSpectrum {
    /// Draw the coefficient vector as a 256-bar column chart inside
    /// `rect`. The first `spine_size` bars are painted in the spine
    /// colour; the rest are painted in the delta colour. Bar heights
    /// are normalized to the max |coefficient| in the input.
    pub fn show(
        ui: &mut Ui,
        rect: Rect,
        coeffs: &[f32],
        spine_size: usize,
        layout: BitLayout,
    ) {
        let painter = ui.painter_at(rect);
        painter.rect_filled(
            rect,
            Rounding::same(theme::R_S as u8),
            theme::SURFACE_HI,
        );

        if coeffs.is_empty() {
            return;
        }

        // Auto-scale so the largest |coeff| fills half the plot height.
        let max_abs = coeffs.iter().map(|c| c.abs()).fold(0.0_f32, f32::max);
        let scale = if max_abs > 1e-6 { 1.0 / max_abs } else { 1.0 };

        let plot = rect.shrink(6.0);
        let n = coeffs.len() as f32;
        let bar_w = plot.width() / n;
        let mid_y = plot.center().y;

        // Vertical zero line across the plot.
        painter.hline(plot.min.x..=plot.max.x, mid_y, Stroke::new(1.0, theme::DIM));

        for (i, &c) in coeffs.iter().enumerate() {
            let h = c * scale * (plot.height() * 0.5);
            let x = plot.min.x + i as f32 * bar_w;
            let (top, bot) = if h >= 0.0 {
                (mid_y - h, mid_y)
            } else {
                (mid_y, mid_y - h)
            };
            let bar = Rect::from_min_max(
                egui::pos2(x + 0.5, top),
                egui::pos2(x + bar_w - 0.5, bot),
            );
            let fill = if i < spine_size {
                theme::ACCENT
            } else {
                theme::AXIS_D
            };
            painter.rect_filled(bar, Rounding::ZERO, fill);
        }

        // Subtle dividers at the bit-group boundaries (origin bit, then
        // every split bit). Helps the eye see the {origin | split | frame}
        // layout structure.
        let origin_div = 1usize << layout.origin;
        let split_end  = 1usize << (layout.origin + layout.split);
        let divs = [origin_div, split_end];
        for &d in divs.iter() {
            if d < coeffs.len() {
                let x = plot.min.x + d as f32 * bar_w;
                painter.vline(x, plot.min.y..=plot.max.y,
                              Stroke::new(1.0, theme::FOCUS));
            }
        }

        // Border.
        painter.rect_stroke(
            rect,
            Rounding::same(theme::R_S as u8),
            Stroke::new(1.0, theme::DIM),
            StrokeKind::Inside,
        );

        // Legend dot: spine (ACCENT) + delta (AXIS_D).
        let legend_y = plot.min.y - 2.0;
        if legend_y > rect.min.y {
            painter.circle_filled(
                egui::pos2(plot.min.x + 6.0, legend_y + 6.0),
                4.0, theme::ACCENT,
            );
            painter.circle_filled(
                egui::pos2(plot.min.x + 60.0, legend_y + 6.0),
                4.0, theme::AXIS_D,
            );
            painter.text(
                egui::pos2(plot.min.x + 14.0, legend_y + 2.0),
                egui::Align2::LEFT_TOP,
                "spine",
                egui::FontId::proportional(10.0),
                theme::FG_SECONDARY,
            );
            painter.text(
                egui::pos2(plot.min.x + 68.0, legend_y + 2.0),
                egui::Align2::LEFT_TOP,
                "delta",
                egui::FontId::proportional(10.0),
                theme::FG_SECONDARY,
            );
        }

        // Label unused to appease the compiler if the field never used.
        let _ = Color32::TRANSPARENT;
    }
}

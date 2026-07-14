//! Dyadic journey tree — two depth-`d` binary trees laid out side by
//! side (White origin on the left, Black origin on the right). Each
//! node's color chip is filled with the node's current Oklab tint;
//! leaves are the final palette entries for that origin.
//!
//! Input is a flat, level-order list of RGB tints per tree (length
//! `2^(d+1) - 1`). Callers can produce this directly from a
//! `Hannah.PaletteJourney.JourneyTree` by level-order traversal.

use egui::{Color32, Pos2, Rect, Rounding, Stroke, StrokeKind, Ui};

use crate::geom::harmonic::Origin;
use crate::theme;

pub struct JourneyTreeView;

impl JourneyTreeView {
    /// Draw two trees in `rect`. `white_tints` and `black_tints` are
    /// length `2^(depth+1) - 1` each, in level order (root, then
    /// level 1 left/right, then level 2 LL/LR/RL/RR, …).
    pub fn show(
        ui: &mut Ui,
        rect: Rect,
        depth: u8,
        white_tints: &[(f32, f32, f32)],
        black_tints: &[(f32, f32, f32)],
    ) {
        let painter = ui.painter_at(rect);
        painter.rect_filled(
            rect,
            Rounding::same(theme::R_S as u8),
            theme::SURFACE_HI,
        );

        let gutter = 10.0;
        let half_w = (rect.width() - 3.0 * gutter) * 0.5;
        let left = Rect::from_min_size(
            rect.min + egui::vec2(gutter, gutter),
            egui::vec2(half_w, rect.height() - 2.0 * gutter),
        );
        let right = Rect::from_min_size(
            egui::pos2(left.max.x + gutter, rect.min.y + gutter),
            egui::vec2(half_w, rect.height() - 2.0 * gutter),
        );

        draw_tree(&painter, left, depth, white_tints, Origin::White);
        draw_tree(&painter, right, depth, black_tints, Origin::Black);

        painter.rect_stroke(
            rect,
            Rounding::same(theme::R_S as u8),
            Stroke::new(1.0, theme::DIM),
            StrokeKind::Inside,
        );
    }
}

fn draw_tree(
    painter: &egui::Painter,
    rect: Rect,
    depth: u8,
    tints: &[(f32, f32, f32)],
    origin: Origin,
) {
    let levels = depth as usize + 1; // 0..depth inclusive
    if levels == 0 {
        return;
    }
    let level_h = rect.height() / levels as f32;

    // Compute positions (level-order) by mapping each index to (level,
    // within-level-index) and spacing within-level uniformly.
    let mut positions: Vec<Pos2> = Vec::with_capacity(tints.len());
    for (idx, _) in tints.iter().enumerate() {
        let level = ((idx + 1) as f32).log2().floor() as usize;
        let level_start = (1usize << level) - 1;
        let within = idx - level_start;
        let count = 1usize << level;
        let cell_w = rect.width() / count as f32;
        let x = rect.min.x + (within as f32 + 0.5) * cell_w;
        let y = rect.min.y + (level as f32 + 0.5) * level_h;
        positions.push(Pos2::new(x, y));
    }

    // Edges (parent -> children).
    for (idx, _) in tints.iter().enumerate() {
        let parent = idx;
        let lc = 2 * parent + 1;
        let rc = 2 * parent + 2;
        if lc < tints.len() {
            painter.line_segment(
                [positions[parent], positions[lc]],
                Stroke::new(1.0, theme::DIM),
            );
        }
        if rc < tints.len() {
            painter.line_segment(
                [positions[parent], positions[rc]],
                Stroke::new(1.0, theme::DIM),
            );
        }
    }

    // Nodes.
    for (idx, &(r, g, b)) in tints.iter().enumerate() {
        let p = positions[idx];
        let level = ((idx + 1) as f32).log2().floor() as usize;
        let radius = (level_h * 0.35 / (1.0 + level as f32 * 0.15)).clamp(2.0, 10.0);
        painter.circle_filled(p, radius, to_srgb8(r, g, b));
        painter.circle_stroke(p, radius, Stroke::new(0.5, theme::DIM));
    }

    // Caption.
    painter.text(
        rect.min + egui::vec2(6.0, 2.0),
        egui::Align2::LEFT_TOP,
        origin.label(),
        egui::FontId::proportional(11.0),
        match origin {
            Origin::White => theme::FG_PRIMARY,
            Origin::Black => theme::FG_SECONDARY,
        },
    );
}

fn to_srgb8(r: f32, g: f32, b: f32) -> Color32 {
    let encode = |c: f32| -> u8 {
        let x = c.clamp(0.0, 1.0) as f64;
        let e = if x <= 0.003_130_8 {
            12.92 * x
        } else {
            1.055 * x.powf(1.0 / 2.4) - 0.055
        };
        (e.clamp(0.0, 1.0) * 255.0).round() as u8
    };
    Color32::from_rgb(encode(r), encode(g), encode(b))
}

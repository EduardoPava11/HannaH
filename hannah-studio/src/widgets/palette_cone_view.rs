//! 2D isometric projection of the sRGB cube with SH-cone shells
//! anchored at the White and Black corners.
//!
//! The full 3D rendering will move to a proper 3D scene later; for
//! the design surface a schematic 2D projection is enough to validate
//! that cones-from-opposite-corners feels right. Rendering is
//! parametrized by `ConeInfo` which mirrors the fields `shConeAxis` +
//! `shConeHalfAngle` expose on `Hannah.Harmonic.SHCone`.

use egui::{Color32, Pos2, Rect, Rounding, Stroke, StrokeKind, Ui};

use crate::geom::harmonic::Origin;
use crate::theme;

#[derive(Copy, Clone, Debug)]
pub struct ConeInfo {
    pub apex:       Origin,
    pub axis:       (f32, f32, f32),
    pub half_angle: f32,
    pub weight:     f32,
}

pub struct PaletteConeView;

impl PaletteConeView {
    /// Draw the sRGB cube + both cones inside `rect`.
    pub fn show(ui: &mut Ui, rect: Rect, cones: &[ConeInfo]) {
        let painter = ui.painter_at(rect);
        painter.rect_filled(
            rect,
            Rounding::same(theme::R_S as u8),
            theme::SURFACE_HI,
        );

        let plot = rect.shrink(10.0);
        let proj = IsoProj::fit(plot);

        draw_cube_wireframe(&painter, &proj);

        for &c in cones {
            draw_cone(&painter, &proj, c);
        }

        // Corner dots
        let white = proj.project((1.0, 1.0, 1.0));
        let black = proj.project((0.0, 0.0, 0.0));
        painter.circle_filled(white, 5.0, Color32::WHITE);
        painter.circle_stroke(white, 7.0, Stroke::new(1.0, theme::FG_SECONDARY));
        painter.circle_filled(black, 5.0, Color32::BLACK);
        painter.circle_stroke(black, 7.0, Stroke::new(1.0, theme::FG_SECONDARY));

        painter.text(
            white + egui::vec2(10.0, -4.0),
            egui::Align2::LEFT_BOTTOM,
            "White",
            egui::FontId::proportional(11.0),
            theme::FG_SECONDARY,
        );
        painter.text(
            black + egui::vec2(10.0, 10.0),
            egui::Align2::LEFT_TOP,
            "Black",
            egui::FontId::proportional(11.0),
            theme::FG_SECONDARY,
        );

        painter.rect_stroke(
            rect,
            Rounding::same(theme::R_S as u8),
            Stroke::new(1.0, theme::DIM),
            StrokeKind::Inside,
        );
    }
}

/// Isometric projection of the unit cube into a 2D rect. +R right-ish,
/// +G up, +B depth-ish. Simple parallel projection.
struct IsoProj {
    origin: Pos2,
    scale:  f32,
}

impl IsoProj {
    fn fit(rect: Rect) -> Self {
        // Cube ranges 0..1 in each axis. Project to 2D:
        //   x_screen = R*cos(30°) - B*cos(30°)
        //   y_screen = -(G + 0.5*R + 0.5*B)    (y grows down)
        // So extent x ∈ [-cos30, cos30], y ∈ [-1.5, 0].
        let w = rect.width();
        let h = rect.height();
        let scale = (w / (2.0 * 0.866_025)).min(h / 1.5) * 0.85;
        let origin = rect.center() + egui::vec2(0.0, h * 0.15);
        Self { origin, scale }
    }

    fn project(&self, (r, g, b): (f32, f32, f32)) -> Pos2 {
        let c30 = 0.866_025_4_f32;
        let x = (r - b) * c30;
        let y = -(g + 0.5 * r + 0.5 * b);
        self.origin + egui::vec2(x, y) * self.scale
    }
}

fn draw_cube_wireframe(painter: &egui::Painter, proj: &IsoProj) {
    let corners: [(f32, f32, f32); 8] = [
        (0.0, 0.0, 0.0), (1.0, 0.0, 0.0),
        (1.0, 1.0, 0.0), (0.0, 1.0, 0.0),
        (0.0, 0.0, 1.0), (1.0, 0.0, 1.0),
        (1.0, 1.0, 1.0), (0.0, 1.0, 1.0),
    ];
    let edges: [(usize, usize); 12] = [
        (0, 1), (1, 2), (2, 3), (3, 0),
        (4, 5), (5, 6), (6, 7), (7, 4),
        (0, 4), (1, 5), (2, 6), (3, 7),
    ];
    let stroke = Stroke::new(1.0, theme::DIM);
    for (a, b) in edges {
        let pa = proj.project(corners[a]);
        let pb = proj.project(corners[b]);
        painter.line_segment([pa, pb], stroke);
    }

    // Diagonal (B->W) guide line
    painter.line_segment(
        [proj.project((0.0, 0.0, 0.0)), proj.project((1.0, 1.0, 1.0))],
        Stroke::new(1.0, theme::AXIS_D.linear_multiply(0.6)),
    );
}

fn draw_cone(painter: &egui::Painter, proj: &IsoProj, c: ConeInfo) {
    let apex_rgb = c.apex.rgb();
    let apex = proj.project(apex_rgb);

    // Cone extent: 1.0 units along axis in RGB-space (clipped to the cube
    // at the diagonal anyway). Build two rim points at ±half_angle.
    let (ax, ay, az) = c.axis;
    let axis_len = (ax * ax + ay * ay + az * az).sqrt().max(1e-6);
    let (nx, ny, nz) = (ax / axis_len, ay / axis_len, az / axis_len);
    let reach = 0.9_f32.min(c.half_angle.max(0.05) * 2.0);
    let tip = (
        apex_rgb.0 + nx * reach * sign(c.apex),
        apex_rgb.1 + ny * reach * sign(c.apex),
        apex_rgb.2 + nz * reach * sign(c.apex),
    );
    let tip_pos = proj.project(tip);

    // Find a perpendicular for rim spread. Use cross with any axis.
    let up = if nz.abs() < 0.9 { (0.0, 0.0, 1.0) } else { (0.0, 1.0, 0.0) };
    let perp = cross((nx, ny, nz), up);
    let perp = normalize(perp);
    let r = c.half_angle.tan() * reach;
    let rim_a = (
        tip.0 + perp.0 * r,
        tip.1 + perp.1 * r,
        tip.2 + perp.2 * r,
    );
    let rim_b = (
        tip.0 - perp.0 * r,
        tip.1 - perp.1 * r,
        tip.2 - perp.2 * r,
    );
    let a_pos = proj.project(rim_a);
    let b_pos = proj.project(rim_b);

    let fill = match c.apex {
        Origin::White => theme::ACCENT.linear_multiply(0.4),
        Origin::Black => theme::AXIS_D.linear_multiply(0.4),
    };
    let stroke_color = match c.apex {
        Origin::White => theme::ACCENT,
        Origin::Black => theme::AXIS_D,
    };
    let alpha = (c.weight.clamp(0.0, 1.0) * 0.8 + 0.2).clamp(0.0, 1.0);
    painter.add(egui::Shape::convex_polygon(
        vec![apex, a_pos, tip_pos, b_pos],
        fill.linear_multiply(alpha),
        Stroke::new(1.5, stroke_color),
    ));
}

fn sign(o: Origin) -> f32 {
    match o {
        Origin::White => -1.0, // axis points from white into cube (toward darker)
        Origin::Black =>  1.0, // axis points from black into cube (toward brighter)
    }
}

fn cross(a: (f32, f32, f32), b: (f32, f32, f32)) -> (f32, f32, f32) {
    (
        a.1 * b.2 - a.2 * b.1,
        a.2 * b.0 - a.0 * b.2,
        a.0 * b.1 - a.1 * b.0,
    )
}

fn normalize(v: (f32, f32, f32)) -> (f32, f32, f32) {
    let n = (v.0 * v.0 + v.1 * v.1 + v.2 * v.2).sqrt().max(1e-6);
    (v.0 / n, v.1 / n, v.2 / n)
}

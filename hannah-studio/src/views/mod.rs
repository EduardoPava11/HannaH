pub mod studio;
pub mod explore;
pub mod math_lab;

use crate::theme;
use egui::Color32;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Screen {
    Studio,
    Explore,
    MathLab,
}

impl Screen {
    pub const ALL: [Screen; 3] = [Screen::Studio, Screen::Explore, Screen::MathLab];

    pub fn label(self) -> &'static str {
        match self {
            Screen::Studio  => "Studio",
            Screen::Explore => "Explore",
            Screen::MathLab => "MathLab",
        }
    }

    pub fn accent(self) -> Color32 {
        match self {
            Screen::Studio  => theme::AXIS_D,
            Screen::Explore => theme::ACCENT,
            Screen::MathLab => theme::AXIS_B,
        }
    }
}

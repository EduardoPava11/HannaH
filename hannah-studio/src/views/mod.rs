pub mod studio;
pub mod explore;
pub mod math_lab;
pub mod journey_lab;
pub mod pyramid_lab;

use crate::theme;
use egui::Color32;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Screen {
    Studio,
    Explore,
    MathLab,
    JourneyLab,
    Pyramid,
}

impl Screen {
    pub const ALL: [Screen; 5] = [
        Screen::Studio,
        Screen::Explore,
        Screen::MathLab,
        Screen::JourneyLab,
        Screen::Pyramid,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Screen::Studio     => "Studio",
            Screen::Explore    => "Explore",
            Screen::MathLab    => "MathLab",
            Screen::JourneyLab => "Journey",
            Screen::Pyramid    => "Pyramid",
        }
    }

    pub fn accent(self) -> Color32 {
        match self {
            Screen::Studio     => theme::AXIS_D,
            Screen::Explore    => theme::ACCENT,
            Screen::MathLab    => theme::AXIS_B,
            Screen::JourneyLab => theme::FOCUS,
            Screen::Pyramid    => theme::AXIS_R,
        }
    }
}

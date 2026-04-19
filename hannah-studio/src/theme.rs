//! HannaH design-language tokens.
//!
//! Byte-for-byte mirror of `HannaH/HannaH/Design/Tokens.swift` and the
//! Haskell `Hannah.TUI.Theme` module. Any change here must land in all
//! three at once.

use egui::Color32;

// Surfaces
pub const SURFACE:      Color32 = Color32::from_rgb( 17,  17,  21);
pub const SURFACE_HI:   Color32 = Color32::from_rgb( 29,  29,  34);

// Text
pub const FG_PRIMARY:   Color32 = Color32::from_rgb(242, 242, 245);
pub const FG_SECONDARY: Color32 = Color32::from_rgb(174, 174, 184);
pub const DIM:          Color32 = Color32::from_rgb(116, 116, 126);

// Axis identity — iOS system sRGB primaries
pub const AXIS_R:       Color32 = Color32::from_rgb(255,  69,  58);
pub const AXIS_G:       Color32 = Color32::from_rgb( 48, 209,  88);
pub const AXIS_B:       Color32 = Color32::from_rgb( 10, 132, 255);
pub const AXIS_D:       Color32 = Color32::from_rgb(191,  90, 242);

// Functional
pub const ACCENT:       Color32 = Color32::from_rgb( 94, 206, 185);
pub const FOCUS:        Color32 = Color32::from_rgb(255, 214,  10);
pub const REC_RED:      Color32 = Color32::from_rgb(255,  59,  48);

// Spacing tokens (same values as `Space` enum in Tokens.swift)
pub const S_XXS: f32 = 2.0;
pub const S_XS:  f32 = 4.0;
pub const S_S:   f32 = 8.0;
pub const S_M:   f32 = 12.0;
pub const S_L:   f32 = 16.0;
pub const S_XL:  f32 = 24.0;
pub const S_XXL: f32 = 32.0;

// Corner radii
pub const R_S:  f32 =  6.0;
pub const R_M:  f32 = 10.0;
pub const R_L:  f32 = 16.0;
pub const R_XL: f32 = 24.0;

// iPhone 17 Pro logical size (SwiftUI points).
pub const PHONE_W: f32 = 393.0;
pub const PHONE_H: f32 = 852.0;
pub const PHONE_ASPECT: f32 = PHONE_W / PHONE_H;   // ≈ 0.4613 (19.5:9 portrait)

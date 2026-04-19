//! Named durations + easing, byte-matched to `Hannah.Animation.Catalog`.

use super::ease::Ease;

pub const CASCADE_STEP:       f64 = 0.180;
pub const CASCADE_STEP_EASE:  Ease = Ease::EaseOutCubic;

pub const FRAME_TWEEN:        f64 = 0.260;
pub const FRAME_TWEEN_EASE:   Ease = Ease::EaseInOutCubic;

pub const ANTIPODE_PULSE:     f64 = 0.900;
pub const ANTIPODE_PULSE_EASE: Ease = Ease::Sine;

pub const CURSOR_SLIDE:       f64 = 0.200;
pub const CURSOR_SLIDE_EASE:  Ease = Ease::EaseOutCubic;

pub const CASCADE_LEVELS:     u8  = 6;

pub fn four_frame_cascade_total() -> f64 {
    (4.0 * CASCADE_LEVELS as f64) * CASCADE_STEP + 0.600
}

//! Easing curves, byte-for-byte match of `Hannah.Animation.Ease`.

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Ease {
    Linear,
    EaseOutCubic,
    EaseInOutCubic,
    Sine,
}

impl Ease {
    pub const ALL: [Ease; 4] = [
        Ease::Linear, Ease::EaseOutCubic, Ease::EaseInOutCubic, Ease::Sine,
    ];
}

pub fn apply_ease(e: Ease, t: f64) -> f64 {
    let tt = t.clamp(0.0, 1.0);
    match e {
        Ease::Linear => tt,
        Ease::EaseOutCubic => 1.0 - (1.0 - tt).powi(3),
        Ease::EaseInOutCubic => {
            if tt < 0.5 {
                4.0 * tt * tt * tt
            } else {
                1.0 - (-2.0 * tt + 2.0).powi(3) / 2.0
            }
        }
        Ease::Sine => 0.5 - 0.5 * (std::f64::consts::PI * tt).cos(),
    }
}

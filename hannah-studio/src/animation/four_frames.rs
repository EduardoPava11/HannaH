//! The 4-frame-group playback timeline.

use super::catalog::{four_frame_cascade_total, CASCADE_LEVELS, CASCADE_STEP};

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum PlaybackStage {
    Stage(u8),   // 0..=3
    Spine,
    Done,
}

#[derive(Copy, Clone, Debug, PartialEq)]
pub struct PlaybackFrame {
    pub stage: PlaybackStage,
    pub frame_idx: u8,
    pub cascade_depth: u8,
    pub cascade_t01: f64,
    pub spine_reveal: f64,
}

/// Sample the 4-frame timeline at absolute seconds. Pure; same math
/// as Haskell's `mkFourFrameTimeline`.
pub fn playback_at(sec: f64) -> PlaybackFrame {
    let stage_duration = CASCADE_LEVELS as f64 * CASCADE_STEP; // 1.08 s
    let spine_tail = 0.600_f64;
    let total = four_frame_cascade_total();
    let s = sec.clamp(0.0, total);

    if s <= 4.0 * stage_duration {
        let frame = ((s / stage_duration).floor() as i32).clamp(0, 3) as u8;
        let local = s - (frame as f64) * stage_duration;
        let depth_f = local / CASCADE_STEP;
        let depth = (depth_f.ceil() as u8).min(CASCADE_LEVELS).max(1);
        PlaybackFrame {
            stage: PlaybackStage::Stage(frame),
            frame_idx: frame,
            cascade_depth: depth,
            cascade_t01: depth_f / CASCADE_LEVELS as f64,
            spine_reveal: 0.0,
        }
    } else {
        let local_sec = s - 4.0 * stage_duration;
        let r = (local_sec / spine_tail).clamp(0.0, 1.0);
        PlaybackFrame {
            stage: if r >= 1.0 { PlaybackStage::Done } else { PlaybackStage::Spine },
            frame_idx: 3,
            cascade_depth: CASCADE_LEVELS,
            cascade_t01: 1.0,
            spine_reveal: r,
        }
    }
}

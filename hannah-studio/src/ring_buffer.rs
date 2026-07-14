//! Rolling 4-frame ring buffer + REC state machine.
//!
//! This is the central UX abstraction of the iPhone app: every tick a
//! new synthetic "camera frame" arrives and its 16×16 × 64-colour
//! fingerprint is emitted to the preview. Tapping REC arms capture;
//! capture actually begins on the *next* ring-cycle boundary.
//!
//! ### Clocking the three spec paths
//!
//! The ring is also the clock that drives the three named pipeline
//! paths in `docs/harmonic-journey-paths.md`:
//!
//! | Path | Entry (Haskell spec)                    | Widget                       | Cadence                |
//! |------|-----------------------------------------|------------------------------|------------------------|
//! | A    | `Hannah.PaletteJourney.buildJourney`    | `widgets/journey_tree.rs`    | once per frame (20 Hz) |
//! | B    | `Hannah.PaletteJourney.buildBoxVotes`   | `widgets/palette_cone_view.rs` | once per 4-frame cycle (5 Hz) |
//! | C    | `Hannah.PaletteSpine.buildGlobalPalette`| `widgets/walsh_spectrum.rs`  | once per 16-group capture |
//!
//! `frame_in_cycle == 0` is the synchronisation edge for Path B;
//! `RecState::Done` is the terminal edge for Path C.

use crate::geom::{CubeAxis, FrameDesc};

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum RecState {
    /// Live preview only, no capture.
    Idle,
    /// REC tapped; waiting for `frame_within_cycle == 0`.
    ArmedWaiting,
    /// Capturing group `group` (0..16), frame `frame` (0..4).
    Recording { group: u8, frame: u8 },
    /// 64 frames captured; summary visible.
    Done,
}

impl RecState {
    pub fn label(self) -> &'static str {
        match self {
            RecState::Idle         => "idle",
            RecState::ArmedWaiting => "armed • waiting for cycle",
            RecState::Recording {..} => "● recording",
            RecState::Done         => "captured",
        }
    }
}

/// Rolling 4-frame window. `frame_in_cycle` counts 0..4 and wraps; at 0
/// the window is a multiple-of-4 boundary ready for capture.
#[derive(Clone, Debug)]
pub struct RingBuffer {
    pub axis: CubeAxis,
    pub ticks: u64,                    // monotonically-increasing tick count
    pub frame_in_cycle: u8,            // 0..4
    pub window: [FrameDesc; 4],        // oldest .. newest (indexed by (ticks - 3 + i) % 4)
    pub latest: FrameDesc,             // most recent frame
    pub state: RecState,
    pub captured: Vec<FrameDesc>,      // filled during Recording
    pub phase: f64,                    // synthetic-camera phase in seconds
}

impl RingBuffer {
    pub fn new(axis: CubeAxis) -> Self {
        let seed = FrameDesc { axis, t: 0.5 };
        Self {
            axis,
            ticks: 0,
            frame_in_cycle: 0,
            window: [seed; 4],
            latest: seed,
            state: RecState::Idle,
            captured: Vec::with_capacity(64),
            phase: 0.0,
        }
    }

    pub fn set_axis(&mut self, axis: CubeAxis) {
        self.axis = axis;
        self.latest = FrameDesc { axis, t: self.latest.t };
        self.window = [self.latest; 4];
    }

    pub fn arm(&mut self) {
        if matches!(self.state, RecState::Idle) {
            self.state = RecState::ArmedWaiting;
        }
    }

    pub fn reset(&mut self) {
        self.state = RecState::Idle;
        self.captured.clear();
    }

    /// Advance the simulation by `dt` seconds. Pushes new frames into
    /// the ring at 20 Hz (matching the iPhone capture rate) and
    /// progresses the REC state machine.
    pub fn advance(&mut self, dt: f64) {
        self.phase += dt;
        // How many 20 Hz ticks fit in the new phase?
        let tick_period = 1.0 / 20.0;
        while self.phase >= tick_period {
            self.phase -= tick_period;
            self.tick();
        }
    }

    fn tick(&mut self) {
        // Synthetic camera motion — a closed path through the diagonal
        // axis that lingers in the interesting lightness middle:
        //   t(s) = 0.5 + 0.35 sin(s) + 0.08 sin(3 s)
        let s = (self.ticks as f64) * (1.0 / 20.0);
        let t = 0.5 + 0.35 * (s * 0.8).sin() + 0.08 * (s * 2.4).sin();
        self.latest = FrameDesc { axis: self.axis, t: t.clamp(0.05, 0.95) };

        // Roll window.
        for i in 0..3 {
            self.window[i] = self.window[i + 1];
        }
        self.window[3] = self.latest;

        self.ticks += 1;
        self.frame_in_cycle = ((self.ticks % 4) as u8 + 4 - 1) % 4; // 0..3

        // REC state transitions.
        self.state = match self.state {
            RecState::Idle         => RecState::Idle,
            RecState::ArmedWaiting =>
                if self.frame_in_cycle == 0 {
                    self.captured.clear();
                    self.captured.push(self.latest);
                    RecState::Recording { group: 0, frame: 0 }
                } else {
                    RecState::ArmedWaiting
                },
            RecState::Recording { group, frame } => {
                self.captured.push(self.latest);
                let mut g = group;
                let mut f = frame + 1;
                if f >= 4 {
                    f = 0;
                    g += 1;
                }
                if g >= 16 {
                    RecState::Done
                } else {
                    RecState::Recording { group: g, frame: f }
                }
            }
            RecState::Done         => RecState::Done,
        };
    }
}

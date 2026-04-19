//! Programmable `Timeline<T>` — mirrors `Hannah.Animation.Timeline`.
//!
//! A timeline is a duration plus a sample function `[0,1] -> T`. Rust
//! uses `Arc<dyn Fn>` so the sampler can be cloned and shared cheaply.

use std::sync::Arc;

#[derive(Clone)]
pub struct Timeline<T: Clone + 'static> {
    pub duration: f64,
    pub sample:   Arc<dyn Fn(f64) -> T + Send + Sync + 'static>,
}

impl<T: Clone + 'static> Timeline<T> {
    pub fn still(value: T) -> Self
    where T: Send + Sync
    {
        let v = value;
        Self {
            duration: 0.0,
            sample: Arc::new(move |_| v.clone()),
        }
    }

    pub fn tween<F, E>(duration: f64, ease: E, f: F) -> Self
    where
        F: Fn(f64) -> T + Send + Sync + 'static,
        E: Fn(f64) -> f64 + Send + Sync + 'static,
    {
        Self {
            duration: duration.max(0.0),
            sample: Arc::new(move |t| f(ease(t))),
        }
    }

    /// Sample at param in `[0,1]` (clamped).
    pub fn run_at(&self, t: f64) -> T {
        (self.sample)(t.clamp(0.0, 1.0))
    }

    /// Sample at absolute seconds since the timeline started.
    pub fn run_at_seconds(&self, s: f64) -> T {
        if self.duration <= 0.0 {
            (self.sample)(1.0)
        } else {
            self.run_at(s / self.duration)
        }
    }
}

/// Parallel composition — duration equals the longest child.
pub fn compose<T: Clone + Send + Sync + 'static>(
    tls: Vec<Timeline<T>>,
) -> Timeline<Vec<T>> {
    let duration = tls
        .iter()
        .map(|t| t.duration)
        .fold(0.0_f64, f64::max);
    let tls_for_sampler = tls;
    Timeline {
        duration,
        sample: Arc::new(move |t| {
            tls_for_sampler.iter().map(|tl| tl.run_at(t)).collect()
        }),
    }
}

/// Sequential composition — total duration = sum of child durations.
pub fn sequential<T: Clone + Send + Sync + 'static>(
    tls: Vec<Timeline<T>>,
) -> Timeline<T> {
    let total: f64 = tls.iter().map(|t| t.duration).sum();
    Timeline {
        duration: total,
        sample: Arc::new(move |t| {
            let mut remaining = t * total;
            for (idx, tl) in tls.iter().enumerate() {
                if remaining <= tl.duration || idx + 1 == tls.len() {
                    return tl.run_at_seconds(remaining);
                }
                remaining -= tl.duration;
            }
            (tls.last().unwrap().sample)(1.0)
        }),
    }
}

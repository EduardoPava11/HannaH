//! Animation framework mirroring `Hannah.Animation.*`.

pub mod ease;
pub mod timeline;
pub mod catalog;
pub mod four_frames;

pub use ease::*;
pub use timeline::*;
pub use catalog::*;
pub use four_frames::*;

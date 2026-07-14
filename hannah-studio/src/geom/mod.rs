//! Chrominance-plane geometry, ported line-by-line from the Haskell
//! `Hannah.Geom.*` modules. Parity enforced by `tests/parity_geom.rs`.

pub mod chrom_plane;
pub mod gamut;
pub mod circles;
pub mod antipode;
pub mod cube_slice;
pub mod harmonic;
pub mod metrics;

pub use chrom_plane::*;
pub use gamut::*;
pub use circles::*;
pub use antipode::*;
pub use cube_slice::*;
pub use harmonic::*;
pub use metrics::*;

//! Rust mirror of `Hannah.Harmonic` and `Hannah.PaletteJourney` option
//! ADTs. Enum variants match the Haskell data constructors one-to-one
//! so the Journey Lab config surface and the spec stay in lockstep.
//!
//! Only the parts needed to drive widgets live here — the full
//! `buildJourney` tree construction is not ported (yet); it runs in
//! Haskell first and the Rust side consumes its output.

/// The two sRGB cube corners anchoring the palette journey.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum Origin {
    White,
    Black,
}

impl Origin {
    pub const ALL: [Origin; 2] = [Origin::White, Origin::Black];

    pub fn label(self) -> &'static str {
        match self {
            Origin::White => "White",
            Origin::Black => "Black",
        }
    }

    pub fn rgb(self) -> (f32, f32, f32) {
        match self {
            Origin::White => (1.0, 1.0, 1.0),
            Origin::Black => (0.0, 0.0, 0.0),
        }
    }
}

/// Pixel -> origin assignment rule.
#[derive(Copy, Clone, Debug, PartialEq)]
pub enum PartitionRule {
    ByBayer,
    ByLuminance(f32),
    ByCornerDist,
}

impl PartitionRule {
    pub const ALL: [PartitionRule; 3] = [
        PartitionRule::ByBayer,
        PartitionRule::ByLuminance(0.5),
        PartitionRule::ByCornerDist,
    ];

    pub fn label(self) -> &'static str {
        match self {
            PartitionRule::ByBayer       => "Bayer",
            PartitionRule::ByLuminance(_) => "Luminance",
            PartitionRule::ByCornerDist  => "Corner distance",
        }
    }
}

/// How a node summarizes its bucket as an SH cone.
#[derive(Copy, Clone, Debug, PartialEq)]
pub enum ConeFit {
    MeanSpread,
    PCAAxis,
    SphericalHarmonic(u8),
}

impl ConeFit {
    pub const ALL: [ConeFit; 3] = [
        ConeFit::MeanSpread,
        ConeFit::PCAAxis,
        ConeFit::SphericalHarmonic(2),
    ];

    pub fn label(self) -> &'static str {
        match self {
            ConeFit::MeanSpread          => "Mean + spread",
            ConeFit::PCAAxis             => "PCA axis",
            ConeFit::SphericalHarmonic(_) => "SH (band 2)",
        }
    }
}

/// How a node picks its SymmetricSplit.
#[derive(Copy, Clone, Debug, PartialEq)]
pub enum SplitStrategy {
    Antipode,
    HaarDetail,
    WalshProjection(u8),
}

impl SplitStrategy {
    pub const ALL: [SplitStrategy; 3] = [
        SplitStrategy::Antipode,
        SplitStrategy::HaarDetail,
        SplitStrategy::WalshProjection(1),
    ];

    pub fn label(self) -> &'static str {
        match self {
            SplitStrategy::Antipode          => "Antipode",
            SplitStrategy::HaarDetail        => "Haar detail",
            SplitStrategy::WalshProjection(_) => "Walsh projection",
        }
    }
}

/// How per-box cones are aggregated.
#[derive(Copy, Clone, Debug, PartialEq)]
pub enum Aggregation {
    WeightedMean,
    ConeIntersection,
    SHMean,
}

impl Aggregation {
    pub const ALL: [Aggregation; 3] = [
        Aggregation::WeightedMean,
        Aggregation::ConeIntersection,
        Aggregation::SHMean,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Aggregation::WeightedMean     => "Weighted mean",
            Aggregation::ConeIntersection => "Cone intersection",
            Aggregation::SHMean           => "SH-coeff mean",
        }
    }
}

/// Bit-budget across {origin | split | frame}. Sum = log2 of palette size.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct BitLayout {
    pub origin: u8,
    pub split:  u8,
    pub frame:  u8,
}

impl BitLayout {
    pub const DEFAULT: BitLayout = BitLayout { origin: 1, split: 5, frame: 2 };

    pub fn total_bits(self) -> u8 {
        self.origin + self.split + self.frame
    }

    pub fn cardinality(self) -> usize {
        1usize << self.total_bits()
    }

    /// Decompose an index into (origin, split, frame) under this layout.
    pub fn slice(self, code: usize) -> (u8, u8, u8) {
        let o_mask = (1usize << self.origin) - 1;
        let s_mask = (1usize << self.split) - 1;
        let origin_bits = (code & o_mask) as u8;
        let split_bits  = ((code >> self.origin) & s_mask) as u8;
        let frame_bits  = (code >> (self.origin + self.split)) as u8;
        (origin_bits, split_bits, frame_bits)
    }
}

/// Full Journey-Lab config. Mirrors `Hannah.PaletteJourney.JourneyConfig`.
#[derive(Copy, Clone, Debug, PartialEq)]
pub struct JourneyConfig {
    pub partition: PartitionRule,
    pub cone_fit:  ConeFit,
    pub split:     SplitStrategy,
    pub aggregate: Aggregation,
    pub box_grid:  (u8, u8),
    pub depth:     u8,
    pub layout:    BitLayout,
}

impl Default for JourneyConfig {
    fn default() -> Self {
        Self {
            partition: PartitionRule::ByLuminance(0.5),
            cone_fit:  ConeFit::MeanSpread,
            split:     SplitStrategy::HaarDetail,
            aggregate: Aggregation::WeightedMean,
            box_grid:  (4, 4),
            depth:     5,
            layout:    BitLayout::DEFAULT,
        }
    }
}

/// Natural-order Fast-Walsh-Hadamard transform, unnormalized. Matches
/// `Hannah.Harmonic.walshForward` on scalar inputs. Panics if `len` is
/// not a power of two.
pub fn walsh_forward(input: &[f32]) -> Vec<f32> {
    let n = input.len();
    assert!(n.is_power_of_two(), "walsh_forward expects power-of-two length");
    fn fwht(v: Vec<f32>) -> Vec<f32> {
        if v.len() <= 1 {
            return v;
        }
        let half = v.len() / 2;
        let mut sums = Vec::with_capacity(half);
        let mut diffs = Vec::with_capacity(half);
        for i in 0..half {
            sums.push(v[i] + v[i + half]);
            diffs.push(v[i] - v[i + half]);
        }
        let mut out = fwht(sums);
        out.extend(fwht(diffs));
        out
    }
    fwht(input.to_vec())
}

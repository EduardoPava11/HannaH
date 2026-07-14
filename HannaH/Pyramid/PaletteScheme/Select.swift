import Foundation

/// Layer 2: how to pick a bounded set of cells from a histogram.
/// Mirror of `Hannah.PaletteScheme.Selector`.
///
/// * `.population`          — top-k by total point count across all
///   frames. Rewards dense colors regardless of temporal spread.
/// * `.presence`            — top-k by number of frames in which the
///   cell is occupied. Rewards *persistent* colors.
/// * `.temporalCoverage`    — top-k by frame-index span
///   `max(frameIdx) - min(frameIdx) + 1` across frames containing the
///   cell. Rewards colors that bridge the full capture.
/// * `.birkhoffContribution`— greedy selection maximizing Birkhoff M
///   against a target PMF; each pick is the cell whose addition most
///   improves the beauty score. Ties broken by population.
/// * `.deltaESpread`        — greedy selection maximizing minimum
///   pairwise Oklab distance. Rewards visual variety at the cost of
///   ignoring frequency.
enum Selector: Int, Sendable, CaseIterable, Equatable, Codable {
    case population
    case presence
    case temporalCoverage
    case birkhoffContribution
    case deltaESpread
}

import Foundation

/// Layer 7: how a rendered plane of continuous (R, G, B, T) values
/// assigns pixel indices into the effective palette.
/// Mirror of `Hannah.PaletteScheme.SnapRule`.
///
/// * `.oklabNearest`     — nearest palette cell by Oklab-3D Euclidean
///   distance (T ignored for the snap).
/// * `.t4dEuclidean`     — nearest cell by 4D Euclidean distance across
///   (R, G, B, T). Uses all four axes but couples them in the metric.
/// * `.tesseractExact`   — snap each pixel to the cell `quantize4`
///   would assign. Strict 4D-pure; requires the palette to contain the
///   image's quantized occupancy.
enum SnapRule: Int, Sendable, CaseIterable, Equatable, Codable {
    case oklabNearest
    case t4dEuclidean
    case tesseractExact
}

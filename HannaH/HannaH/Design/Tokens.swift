import SwiftUI

/// The HannaH design language. sRGB *is* the theme: axis identity uses
/// the actual sRGB primaries, backgrounds are warm deep black, text is
/// bright white.
///
/// Values are kept byte-for-byte in sync with the Haskell TUI at
/// `hannah-tui/src/Hannah/TUI/Theme.hs`. Any change to this file must
/// be reflected there (and vice versa).
enum Tokens {
    // MARK: - Surfaces
    static let surface   = Color(red:  17/255, green:  17/255, blue:  21/255)
    static let surfaceHi = Color(red:  29/255, green:  29/255, blue:  34/255)

    // MARK: - Text
    static let fgPrimary   = Color(red: 242/255, green: 242/255, blue: 245/255)
    static let fgSecondary = Color(red: 174/255, green: 174/255, blue: 184/255)
    static let dim         = Color(red: 116/255, green: 116/255, blue: 126/255)

    // MARK: - Axis identity (iOS-system sRGB primaries)
    static let axisR = Color(red: 255/255, green:  69/255, blue:  58/255) // iOS red
    static let axisG = Color(red:  48/255, green: 209/255, blue:  88/255) // iOS green
    static let axisB = Color(red:  10/255, green: 132/255, blue: 255/255) // iOS blue
    static let axisD = Color(red: 191/255, green:  90/255, blue: 242/255) // iOS purple

    // MARK: - Functional
    static let accent = Color(red:  94/255, green: 206/255, blue: 185/255) // HannaH teal
    static let focus  = Color(red: 255/255, green: 214/255, blue:  10/255) // iOS yellow

    // MARK: - Axis mapping

    /// Return the axis's own sRGB color.
    static func color(for axis: CameraConfig.Axis) -> Color {
        switch axis {
        case .r: return axisR
        case .g: return axisG
        case .b: return axisB
        case .d: return axisD
        }
    }
}

extension CameraConfig {
    /// Mirrors `Hannah.Geom.CubeSlice.CubeAxis` so UI can color-code
    /// chrome by the currently-active axis.
    enum Axis: String, CaseIterable, Sendable, Codable {
        case r, g, b, d

        var label: String {
            switch self {
            case .r: return "R"
            case .g: return "G"
            case .b: return "B"
            case .d: return "D"
            }
        }

        var longLabel: String {
            switch self {
            case .r: return "Red"
            case .g: return "Green"
            case .b: return "Blue"
            case .d: return "Diagonal"
            }
        }
    }
}

// MARK: - Spacing tokens

enum Space {
    static let xxs: CGFloat = 2
    static let xs:  CGFloat = 4
    static let s:   CGFloat = 8
    static let m:   CGFloat = 12
    static let l:   CGFloat = 16
    static let xl:  CGFloat = 24
    static let xxl: CGFloat = 32
}

// MARK: - Corner radii

enum Radius {
    static let s:  CGFloat = 6
    static let m:  CGFloat = 10
    static let l:  CGFloat = 16
    static let xl: CGFloat = 24
}

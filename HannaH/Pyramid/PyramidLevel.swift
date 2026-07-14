import Foundation

/// 8-level scale hierarchy with the S · K = 4096 conservation law.
/// Mirror of `Hannah.Pyramid.Level`.
enum PyramidLevel: Int, Sendable, CaseIterable, Hashable {
    case l1 = 1, l2, l3, l4, l5, l6, l7, l8

    /// Spatial side length of a GIF frame at this level.
    var s: Int {
        switch self {
        case .l1: return 2048
        case .l2: return 1024
        case .l3: return 512
        case .l4: return 256
        case .l5: return 128
        case .l6: return 64
        case .l7: return 32
        case .l8: return 16
        }
    }

    /// Number of frames (and palette-size cap) at this level.
    var k: Int {
        switch self {
        case .l1: return 2
        case .l2: return 4
        case .l3: return 8
        case .l4: return 16
        case .l5: return 32
        case .l6: return 64
        case .l7: return 128
        case .l8: return 256
        }
    }

    var label: String {
        "L\(rawValue)"
    }

    static let conservedProduct = 4096
}

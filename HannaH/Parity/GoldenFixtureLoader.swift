import Foundation

/// Phase-6 scaffold: loads golden fixture JSON produced by
/// `hannah-spec/app/GoldenGen.hs`. Used by `PyramidParityTests.swift`
/// to assert Swift/Metal output matches Haskell byte-for-byte.
enum GoldenFixture {
    struct Case: Decodable, Sendable {
        let name: String
        let inputImagePath: String   // relative to fixture root
        let oklabL0Path: String      // flat Float32 binary dump, 1024*1024*3
        let fingerprintIndices: [UInt8]
        let fingerprintPalette: [[Double]]  // 64 x 3 (L, a, b)
        let binomialScore: Double
    }

    static func loadCases(from url: URL) throws -> [Case] {
        let data = try Data(contentsOf: url)
        return try JSONDecoder().decode([Case].self, from: data)
    }
}

import Foundation

/// Codable conformance for `PaletteScheme` and its variant-bearing
/// layer enums. Kept in one file so the ADT definitions stay spec-pure.
///
/// Storage format: `Hashable`-keyed dicts with a string `tag`
/// discriminator. Not the prettiest JSON but straightforward and
/// stable across picker changes.

// MARK: - Quantizer

extension Quantizer: Codable {
    private enum CodingKeys: String, CodingKey { case tag, n, rule, depth, layout }
    private enum Tag: String, Codable { case tesseract, axisSplit, walsh, oklabCubic }

    func encode(to enc: Encoder) throws {
        var c = enc.container(keyedBy: CodingKeys.self)
        switch self {
        case .tesseract(let n):
            try c.encode(Tag.tesseract, forKey: .tag)
            try c.encode(n, forKey: .n)
        case .axisSplit(let rule, let depth):
            try c.encode(Tag.axisSplit, forKey: .tag)
            try c.encode(rule, forKey: .rule)
            try c.encode(depth, forKey: .depth)
        case .walsh(let layout):
            try c.encode(Tag.walsh, forKey: .tag)
            try c.encode(layout, forKey: .layout)
        case .oklabCubic(let n):
            try c.encode(Tag.oklabCubic, forKey: .tag)
            try c.encode(n, forKey: .n)
        }
    }

    init(from dec: Decoder) throws {
        let c = try dec.container(keyedBy: CodingKeys.self)
        let tag = try c.decode(Tag.self, forKey: .tag)
        switch tag {
        case .tesseract:
            self = .tesseract(n: try c.decode(Int.self, forKey: .n))
        case .axisSplit:
            self = .axisSplit(
                rule: try c.decode(AxisRule.self, forKey: .rule),
                depth: try c.decode(Int.self, forKey: .depth)
            )
        case .walsh:
            self = .walsh(layout: try c.decode(BitLayout.self, forKey: .layout))
        case .oklabCubic:
            self = .oklabCubic(n: try c.decode(Int.self, forKey: .n))
        }
    }
}

// MARK: - Composition

extension Composition: Codable {
    private enum CodingKeys: String, CodingKey { case tag, k, spine, delta, budget }
    private enum Tag: String, Codable { case flat, spineDelta, spineDeltaDev }

    func encode(to enc: Encoder) throws {
        var c = enc.container(keyedBy: CodingKeys.self)
        switch self {
        case .flatGlobal(let k):
            try c.encode(Tag.flat, forKey: .tag)
            try c.encode(k, forKey: .k)
        case .spineDelta(let s, let d):
            try c.encode(Tag.spineDelta, forKey: .tag)
            try c.encode(s, forKey: .spine)
            try c.encode(d, forKey: .delta)
        case .spineDeltaDeviation(let s, let d, let b):
            try c.encode(Tag.spineDeltaDev, forKey: .tag)
            try c.encode(s, forKey: .spine)
            try c.encode(d, forKey: .delta)
            try c.encode(b, forKey: .budget)
        }
    }

    init(from dec: Decoder) throws {
        let c = try dec.container(keyedBy: CodingKeys.self)
        switch try c.decode(Tag.self, forKey: .tag) {
        case .flat:
            self = .flatGlobal(k: try c.decode(Int.self, forKey: .k))
        case .spineDelta:
            self = .spineDelta(
                spine: try c.decode(Int.self, forKey: .spine),
                delta: try c.decode(Int.self, forKey: .delta)
            )
        case .spineDeltaDev:
            self = .spineDeltaDeviation(
                spine: try c.decode(Int.self, forKey: .spine),
                delta: try c.decode(Int.self, forKey: .delta),
                budget: try c.decode(Int.self, forKey: .budget)
            )
        }
    }
}

// MARK: - DeviationRule

extension DeviationRule: Codable {
    private enum CodingKeys: String, CodingKey { case tag, threshold }
    private enum Tag: String, Codable { case never, coverageBelow, birkhoffBelow, always }

    func encode(to enc: Encoder) throws {
        var c = enc.container(keyedBy: CodingKeys.self)
        switch self {
        case .never: try c.encode(Tag.never, forKey: .tag)
        case .coverageBelow(let t):
            try c.encode(Tag.coverageBelow, forKey: .tag)
            try c.encode(t, forKey: .threshold)
        case .birkhoffBelow(let t):
            try c.encode(Tag.birkhoffBelow, forKey: .tag)
            try c.encode(t, forKey: .threshold)
        case .always: try c.encode(Tag.always, forKey: .tag)
        }
    }

    init(from dec: Decoder) throws {
        let c = try dec.container(keyedBy: CodingKeys.self)
        switch try c.decode(Tag.self, forKey: .tag) {
        case .never: self = .never
        case .coverageBelow:
            self = .coverageBelow(threshold: try c.decode(Double.self, forKey: .threshold))
        case .birkhoffBelow:
            self = .birkhoffBelow(threshold: try c.decode(Double.self, forKey: .threshold))
        case .always: self = .always
        }
    }
}

// Note: plain enums and structs have Codable declared inline on their
// definitions (rawValue-Codable via Int). Only the variant-bearing
// enums above need custom Codable.

// MARK: - UserDefaults storage

extension PaletteScheme {
    static let userDefaultsKey = "com.hannah.paletteScheme.v1"

    /// Load a persisted scheme from UserDefaults, falling back to
    /// `defaultScheme` if decoding fails or nothing is stored.
    static func loadFromDefaults() -> PaletteScheme {
        guard let data = UserDefaults.standard.data(forKey: Self.userDefaultsKey) else {
            return .default
        }
        do {
            return try JSONDecoder().decode(PaletteScheme.self, from: data)
        } catch {
            return .default
        }
    }

    /// Persist this scheme to UserDefaults. Silent on error.
    func saveToDefaults() {
        if let data = try? JSONEncoder().encode(self) {
            UserDefaults.standard.set(data, forKey: Self.userDefaultsKey)
        }
    }
}

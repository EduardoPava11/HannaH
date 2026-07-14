import Foundation

/// Per-device sensor calibration bundle. Mirror of
/// `Hannah.Sensor.Calibration.CalibrationBundle`.
///
/// Schema v1: per-ISO Beta-Binomial posteriors on analog gain,
/// per-Bayer-channel `NoiseProfile` parameters, and per-channel
/// quantum efficiency. `Codable` layout is byte-compatible with the
/// Haskell Aeson codec (same field names, same key ordering conventions
/// unless the two encoders agree on order — which Codable doesn't
/// guarantee, so consumers must decode-and-compare, not byte-compare).
struct CalibrationBundle: Sendable, Equatable, Codable {
    var schemaVersion: Int
    var sensorId: String
    var bayerPattern: CFAPattern
    /// Per-channel black level (DN units). Missing channels fall back
    /// via `blackLevel(for:fallback:)` at consumption time.
    var blackLevel: [BayerChannel: Double]
    var whiteLevel: [BayerChannel: Double]
    var perIso: [Int: IsoCalibration]
    /// ISO-8601 string; stored as `String` to avoid bringing in a
    /// DateFormatter dep here (the calibration wizard sets it).
    var capturedAt: String

    static let currentSchemaVersion = 1

    static let empty = CalibrationBundle(
        schemaVersion: currentSchemaVersion,
        sensorId: "",
        bayerPattern: .rggb,
        blackLevel: [:],
        whiteLevel: [:],
        perIso: [:],
        capturedAt: ""
    )

    // MARK: - Lookups

    /// Look up the per-ISO entry whose ISO key is closest to `iso`.
    /// Matches `Hannah.Sensor.Calibration.lookupIso`.
    func perIso(nearestTo iso: Int) -> IsoCalibration? {
        guard !perIso.isEmpty else { return nil }
        var best: (Int, IsoCalibration)?
        for (k, v) in perIso {
            if let b = best {
                if abs(k - iso) < abs(b.0 - iso) { best = (k, v) }
            } else {
                best = (k, v)
            }
        }
        return best?.1
    }

    func blackLevel(for ch: BayerChannel, fallback: Double) -> Double {
        blackLevel[ch] ?? fallback
    }

    func whiteLevel(for ch: BayerChannel, fallback: Double) -> Double {
        whiteLevel[ch] ?? fallback
    }

    func noise(for ch: BayerChannel, iso: Int, fallback: NoiseProfile) -> NoiseProfile {
        guard let iso = perIso(nearestTo: iso),
              let bnp = iso.noise[ch] else { return fallback }
        // Posterior mean conveyed as CI lower; Phase-3 consumers may
        // want `(low + high) / 2` instead — left explicit for clarity.
        return NoiseProfile(alpha: bnp.ci95Alpha.low, beta: bnp.ci95Beta.low)
    }

    func qe(for ch: BayerChannel, iso: Int, fallback: Uncertain) -> Uncertain {
        perIso(nearestTo: iso)?.qe[ch] ?? fallback
    }

    // MARK: - Persistence

    /// Path inside the app container where a persisted bundle lives.
    /// Missing file → caller treats as "no calibration".
    static var defaultURL: URL {
        FileManager.default
            .urls(for: .documentDirectory, in: .userDomainMask)
            .first!
            .appendingPathComponent("hannah-calibration.json")
    }

    static func load(from url: URL = defaultURL) throws -> CalibrationBundle {
        let data = try Data(contentsOf: url)
        return try JSONDecoder().decode(CalibrationBundle.self, from: data)
    }

    func save(to url: URL = defaultURL) throws {
        let enc = JSONEncoder()
        enc.outputFormatting = [.sortedKeys]
        try enc.encode(self).write(to: url, options: [.atomic])
    }

    // MARK: - Codable key mapping

    enum CodingKeys: String, CodingKey {
        case schemaVersion, sensorId, bayerPattern
        case blackLevel, whiteLevel, perIso, capturedAt
    }

    init(
        schemaVersion: Int, sensorId: String, bayerPattern: CFAPattern,
        blackLevel: [BayerChannel: Double], whiteLevel: [BayerChannel: Double],
        perIso: [Int: IsoCalibration], capturedAt: String
    ) {
        self.schemaVersion = schemaVersion
        self.sensorId = sensorId
        self.bayerPattern = bayerPattern
        self.blackLevel = blackLevel
        self.whiteLevel = whiteLevel
        self.perIso = perIso
        self.capturedAt = capturedAt
    }

    init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        schemaVersion = try c.decode(Int.self, forKey: .schemaVersion)
        sensorId      = try c.decode(String.self, forKey: .sensorId)
        bayerPattern  = try c.decode(CFAPattern.self, forKey: .bayerPattern)
        blackLevel    = try decodeChannelMap(Double.self, from: c, key: .blackLevel)
        whiteLevel    = try decodeChannelMap(Double.self, from: c, key: .whiteLevel)
        capturedAt    = (try? c.decode(String.self, forKey: .capturedAt)) ?? ""
        let isoDict   = try c.decode([String: IsoCalibration].self, forKey: .perIso)
        perIso        = Dictionary(uniqueKeysWithValues:
            try isoDict.map { (k, v) -> (Int, IsoCalibration) in
                guard let i = Int(k) else {
                    throw DecodingError.dataCorruptedError(
                        forKey: .perIso, in: c,
                        debugDescription: "perIso key '\(k)' is not an integer")
                }
                return (i, v)
            })
    }

    func encode(to encoder: Encoder) throws {
        var c = encoder.container(keyedBy: CodingKeys.self)
        try c.encode(schemaVersion, forKey: .schemaVersion)
        try c.encode(sensorId,      forKey: .sensorId)
        try c.encode(bayerPattern,  forKey: .bayerPattern)
        try encodeChannelMap(blackLevel, to: &c, key: .blackLevel)
        try encodeChannelMap(whiteLevel, to: &c, key: .whiteLevel)
        let isoDict = Dictionary(
            uniqueKeysWithValues: perIso.map { (String($0.key), $0.value) })
        try c.encode(isoDict, forKey: .perIso)
        try c.encode(capturedAt, forKey: .capturedAt)
    }
}

// MARK: - Per-ISO calibration

/// Per-ISO calibration. Mirror of
/// `Hannah.Sensor.Calibration.IsoCalibration`.
struct IsoCalibration: Sendable, Equatable, Codable {
    var analogGain: Uncertain
    var noise: [BayerChannel: BetaNoiseParams]
    var qe: [BayerChannel: Uncertain]
    var flatFrames: Int

    enum CodingKeys: String, CodingKey {
        case analogGain, noise, qe, flatFrames
    }

    init(
        analogGain: Uncertain,
        noise: [BayerChannel: BetaNoiseParams],
        qe: [BayerChannel: Uncertain],
        flatFrames: Int
    ) {
        self.analogGain = analogGain
        self.noise = noise
        self.qe = qe
        self.flatFrames = flatFrames
    }

    init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        analogGain = try c.decode(Uncertain.self, forKey: .analogGain)
        flatFrames = try c.decode(Int.self, forKey: .flatFrames)
        noise      = try decodeChannelMap(BetaNoiseParams.self, from: c, key: .noise)
        qe         = try decodeChannelMap(Uncertain.self,        from: c, key: .qe)
    }

    func encode(to encoder: Encoder) throws {
        var c = encoder.container(keyedBy: CodingKeys.self)
        try c.encode(analogGain, forKey: .analogGain)
        try c.encode(flatFrames, forKey: .flatFrames)
        try encodeChannelMap(noise, to: &c, key: .noise)
        try encodeChannelMap(qe,    to: &c, key: .qe)
    }
}

/// Beta-Binomial posterior over a `NoiseProfile` parameter. Mirror of
/// `Hannah.Sensor.Calibration.BetaNoiseParams`.
struct BetaNoiseParams: Sendable, Equatable, Codable {
    struct Pair: Sendable, Equatable, Codable {
        var low: Double
        var high: Double

        init(_ low: Double, _ high: Double) {
            self.low = low
            self.high = high
        }

        init(from decoder: Decoder) throws {
            var c = try decoder.unkeyedContainer()
            let lo = try c.decode(Double.self)
            let hi = try c.decode(Double.self)
            self.low = lo
            self.high = hi
        }

        func encode(to encoder: Encoder) throws {
            var c = encoder.unkeyedContainer()
            try c.encode(low)
            try c.encode(high)
        }
    }

    var alphaPost: Pair
    var betaPost: Pair
    var ci95Alpha: Pair
    var ci95Beta: Pair
}

// MARK: - Codable helpers for Channel-keyed maps

private enum ChannelKeyToken: String {
    case r = "R", gr = "Gr", gb = "Gb", b = "B"

    var channel: BayerChannel {
        switch self {
        case .r:  return .r
        case .gr: return .gr
        case .gb: return .gb
        case .b:  return .b
        }
    }

    init?(_ ch: BayerChannel) {
        switch ch {
        case .r:  self = .r
        case .gr: self = .gr
        case .gb: self = .gb
        case .b:  self = .b
        }
    }
}

private func decodeChannelMap<T: Decodable, K: CodingKey>(
    _ type: T.Type,
    from container: KeyedDecodingContainer<K>,
    key: K
) throws -> [BayerChannel: T] {
    let raw = try container.decode([String: T].self, forKey: key)
    var out: [BayerChannel: T] = [:]
    for (k, v) in raw {
        guard let tok = ChannelKeyToken(rawValue: k) else {
            throw DecodingError.dataCorruptedError(
                forKey: key, in: container,
                debugDescription: "unknown channel key '\(k)'")
        }
        out[tok.channel] = v
    }
    return out
}

private func encodeChannelMap<T: Encodable, K: CodingKey>(
    _ map: [BayerChannel: T],
    to container: inout KeyedEncodingContainer<K>,
    key: K
) throws {
    let raw: [String: T] = Dictionary(
        uniqueKeysWithValues: map.compactMap { pair in
            ChannelKeyToken(pair.key).map { ($0.rawValue, pair.value) }
        })
    try container.encode(raw, forKey: key)
}

// MARK: - Uncertain Codable

extension Uncertain: Codable {
    enum CodingKeys: String, CodingKey {
        case mean, sigma
    }

    init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        let v = try c.decode(Double.self, forKey: .mean)
        let s = try c.decode(Double.self, forKey: .sigma)
        self.init(value: v, sigma: s)
    }

    func encode(to encoder: Encoder) throws {
        var c = encoder.container(keyedBy: CodingKeys.self)
        try c.encode(value, forKey: .mean)
        try c.encode(sigma, forKey: .sigma)
    }
}

// MARK: - CFAPattern Codable

extension CFAPattern: Codable {
    init(from decoder: Decoder) throws {
        let c = try decoder.singleValueContainer()
        let s = try c.decode(String.self).uppercased()
        switch s {
        case "RGGB": self = .rggb
        case "BGGR": self = .bggr
        case "GRBG": self = .grbg
        case "GBRG": self = .gbrg
        default:
            throw DecodingError.dataCorruptedError(
                in: c,
                debugDescription: "unknown CFA pattern '\(s)'")
        }
    }

    func encode(to encoder: Encoder) throws {
        var c = encoder.singleValueContainer()
        let s: String
        switch self {
        case .rggb: s = "RGGB"
        case .bggr: s = "BGGR"
        case .grbg: s = "GRBG"
        case .gbrg: s = "GBRG"
        }
        try c.encode(s)
    }
}

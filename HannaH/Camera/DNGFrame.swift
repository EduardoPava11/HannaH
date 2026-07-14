import Foundation

/// Per-capture metadata plus the raw photosite buffer.
/// Mirror of `Hannah.DNG.DNGFrame`.
///
/// `pixels` is the raw CFA (Bayer) data — NOT debayered. Layout is
/// row-major, `width * height` samples, each a `UInt16` (16-bit DNG).
struct DNGFrame: Sendable {
    let width: Int
    let height: Int
    let cfaPattern: CFAPattern
    let bitsPerSample: Int
    let blackLevel: Double
    let whiteLevel: Double
    let exposureSec: Double
    let iso: Int
    let noiseR: NoiseProfile
    let noiseGr: NoiseProfile
    let noiseGb: NoiseProfile
    let noiseB: NoiseProfile
    let baselineExposureEv: Double
    /// Electrons per DN (digital number).
    let analogGain: Double
    /// Raw Bayer photosites, length = width * height.
    let pixels: [UInt16]

    func noiseProfile(for ch: BayerChannel) -> NoiseProfile {
        switch ch {
        case .r:  return noiseR
        case .gr: return noiseGr
        case .gb: return noiseGb
        case .b:  return noiseB
        }
    }
}

/// Sensor metadata blueprint — used when writing test DNG fixtures.
/// Mirror of `Hannah.DNG.SensorMeta`.
struct SensorMeta: Sendable {
    var cfaPattern: CFAPattern
    var blackLevel: Double
    var whiteLevel: Double
    var exposureSec: Double
    var iso: Int
    var noiseR: NoiseProfile
    var noiseGr: NoiseProfile
    var noiseGb: NoiseProfile
    var noiseB: NoiseProfile
    var baselineExposureEv: Double
    var analogGain: Double

    static let `default` = SensorMeta(
        cfaPattern: .rggb,
        blackLevel: 512,
        whiteLevel: 65535,
        exposureSec: 1.0 / 120.0,
        iso: 100,
        noiseR:  NoiseProfile(alpha: 1.0, beta: 16.0),
        noiseGr: NoiseProfile(alpha: 1.0, beta: 16.0),
        noiseGb: NoiseProfile(alpha: 1.0, beta: 16.0),
        noiseB:  NoiseProfile(alpha: 1.0, beta: 16.0),
        baselineExposureEv: 0,
        analogGain: 1.0
    )
}

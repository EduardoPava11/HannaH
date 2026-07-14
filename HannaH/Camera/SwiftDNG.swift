import Foundation

/// Minimal DNG (TIFF-based) reader. v0 supports only the uncompressed
/// CFA raw path used for synthetic fixtures: little-endian, single
/// strip, 16-bit BitsPerSample, Compression=1.
///
/// Real iPhone ProRAW uses lossless JPEG (Compression=7 or 8); that
/// path is explicitly marked TODO so the spec stays honest. Mirror of
/// `Hannah.DNG.readDNG`.
enum SwiftDNG {
    enum Error: Swift.Error, Equatable {
        case notLittleEndian
        case badMagic
        case truncated
        case missingTag(UInt16)
        case unsupportedCompression(Int)
    }

    // TIFF tag numbers we care about (mirror Hannah.DNG).
    enum Tag {
        static let imageWidth:      UInt16 = 256
        static let imageLength:     UInt16 = 257
        static let bitsPerSample:   UInt16 = 258
        static let compression:     UInt16 = 259
        static let photometric:     UInt16 = 262
        static let stripOffsets:    UInt16 = 273
        static let rowsPerStrip:    UInt16 = 278
        static let stripByteCounts: UInt16 = 279
        static let blackLevel:      UInt16 = 50714
        static let whiteLevel:      UInt16 = 50717
    }

    /// Read a DNG from disk.
    static func read(contentsOf url: URL) throws -> DNGFrame {
        let data = try Data(contentsOf: url)
        return try parse(data)
    }

    /// Parse DNG bytes.
    static func parse(_ data: Data) throws -> DNGFrame {
        var cursor = 0
        let ifdOffset = try parseHeader(data, cursor: &cursor)
        return try parseIFD(data, ifdOffset: Int(ifdOffset))
    }

    // MARK: - Header

    private static func parseHeader(_ data: Data, cursor: inout Int) throws -> UInt32 {
        guard data.count >= 8 else { throw Error.truncated }
        // Bytes 0..1: "II" for little-endian TIFF.
        guard data[data.startIndex] == 0x49, data[data.startIndex + 1] == 0x49 else {
            throw Error.notLittleEndian
        }
        cursor = 2
        let magic = readUInt16LE(data, at: cursor)
        cursor += 2
        guard magic == 42 else { throw Error.badMagic }
        let ifdOff = readUInt32LE(data, at: cursor)
        cursor += 4
        return ifdOff
    }

    // MARK: - IFD

    private static func parseIFD(_ data: Data, ifdOffset: Int) throws -> DNGFrame {
        guard ifdOffset + 2 <= data.count else { throw Error.truncated }
        let nTags = Int(readUInt16LE(data, at: ifdOffset))
        var tags: [UInt16: UInt32] = [:]
        tags.reserveCapacity(nTags)

        let tagsStart = ifdOffset + 2
        let tagSize = 12
        guard tagsStart + nTags * tagSize <= data.count else { throw Error.truncated }

        for i in 0..<nTags {
            let base = tagsStart + i * tagSize
            let tag = readUInt16LE(data, at: base)
            let typ = readUInt16LE(data, at: base + 2)
            _ = readUInt32LE(data, at: base + 4)  // count (unused for scalar tags)
            // The value/offset field is 4 bytes starting at base+8.
            // For scalar SHORT/LONG/BYTE the value is inline.
            let b0 = UInt32(data[data.startIndex + base + 8])
            let b1 = UInt32(data[data.startIndex + base + 9])
            let b2 = UInt32(data[data.startIndex + base + 10])
            let b3 = UInt32(data[data.startIndex + base + 11])
            let value: UInt32
            switch typ {
            case 1:  // BYTE
                value = b0
            case 3:  // SHORT
                value = b0 + 256 * b1
            default: // LONG or other — treat as 4-byte LE
                value = b0 + 256 * (b1 + 256 * (b2 + 256 * b3))
            }
            tags[tag] = value
        }

        func requireTag(_ t: UInt16) throws -> Int {
            guard let v = tags[t] else { throw Error.missingTag(t) }
            return Int(v)
        }

        let width  = try requireTag(Tag.imageWidth)
        let height = try requireTag(Tag.imageLength)
        let strip  = try requireTag(Tag.stripOffsets)
        let sbc    = try requireTag(Tag.stripByteCounts)
        let bits   = Int(tags[Tag.bitsPerSample] ?? 16)

        // Enforce the uncompressed path (matches Haskell v0 expectations).
        if let comp = tags[Tag.compression], comp != 1 {
            throw Error.unsupportedCompression(Int(comp))
        }

        // Extract Bayer photosites (16-bit little-endian).
        guard strip + sbc <= data.count else { throw Error.truncated }
        let rawStart = data.startIndex + strip
        var pixels = [UInt16](repeating: 0, count: width * height)
        pixels.withUnsafeMutableBufferPointer { buf in
            for i in 0..<(width * height) {
                let lo = UInt16(data[rawStart + 2 * i])
                let hi = UInt16(data[rawStart + 2 * i + 1])
                buf[i] = hi * 256 + lo
            }
        }

        return DNGFrame(
            width: width,
            height: height,
            cfaPattern: .rggb,
            bitsPerSample: bits,
            blackLevel: Double(tags[Tag.blackLevel] ?? 0),
            whiteLevel: Double(tags[Tag.whiteLevel] ?? 65535),
            exposureSec: 1.0 / 120.0,
            iso: 100,
            noiseR:  NoiseProfile(alpha: 1.0, beta: 16.0),
            noiseGr: NoiseProfile(alpha: 1.0, beta: 16.0),
            noiseGb: NoiseProfile(alpha: 1.0, beta: 16.0),
            noiseB:  NoiseProfile(alpha: 1.0, beta: 16.0),
            baselineExposureEv: 0,
            analogGain: 1.0,
            pixels: pixels
        )
    }

    // MARK: - Little-endian primitive reads

    private static func readUInt16LE(_ data: Data, at offset: Int) -> UInt16 {
        let b0 = UInt16(data[data.startIndex + offset])
        let b1 = UInt16(data[data.startIndex + offset + 1])
        return (b1 << 8) | b0
    }

    private static func readUInt32LE(_ data: Data, at offset: Int) -> UInt32 {
        let b0 = UInt32(data[data.startIndex + offset])
        let b1 = UInt32(data[data.startIndex + offset + 1])
        let b2 = UInt32(data[data.startIndex + offset + 2])
        let b3 = UInt32(data[data.startIndex + offset + 3])
        return (b3 << 24) | (b2 << 16) | (b1 << 8) | b0
    }
}

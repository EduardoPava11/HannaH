import Foundation

/// Minimal GIF89a encoder with LZW compression (GIF variant). Accepts a
/// single global palette plus per-frame palette-indexed frames. Produces
/// spec-correct bytes so the output is a proper palette-indexed GIF
/// (no re-quantization by the system GIF writer).
///
/// This is deliberately small and readable — only the features HannaH
/// needs: 64x64 frames, one global 256-color palette, per-frame delay,
/// loop forever (NETSCAPE 2.0 extension).
enum GIFEncoder {
    enum Error: Swift.Error {
        case badPaletteSize
        case badFrame
    }

    /// Encode an animation to GIF89a bytes.
    ///
    /// - Parameters:
    ///   - width, height: frame dimensions (e.g. 64, 64).
    ///   - paletteRGB: 256*3 bytes (R,G,B,R,G,B,...). Must have count == 256*3.
    ///   - frames: each frame is `width*height` palette indices in [0, 256).
    ///   - frameDelay5CS: delay per frame in 1/100 s (5 = 50 ms = 20 fps).
    static func encode(
        width: Int,
        height: Int,
        paletteRGB: [UInt8],
        frames: [[UInt8]],
        frameDelay5CS: Int = 5
    ) throws -> Data {
        guard paletteRGB.count == 256 * 3 else { throw Error.badPaletteSize }
        guard !frames.isEmpty else { throw Error.badFrame }
        let pixelCount = width * height
        for f in frames {
            guard f.count == pixelCount else { throw Error.badFrame }
        }

        var out = Data()

        // Header
        out.append(contentsOf: Array("GIF89a".utf8))

        // Logical Screen Descriptor (7 bytes)
        out.append(UInt8(width & 0xFF)); out.append(UInt8((width >> 8) & 0xFF))
        out.append(UInt8(height & 0xFF)); out.append(UInt8((height >> 8) & 0xFF))
        // Packed: 1 (global CT) | 111 (color res) | 0 (sorted) | 111 (GCT size = 2^8 = 256)
        out.append(0xF7)
        out.append(0)  // background color index
        out.append(0)  // pixel aspect ratio

        // Global Color Table (768 bytes)
        out.append(contentsOf: paletteRGB)

        // NETSCAPE 2.0 loop-forever extension
        out.append(0x21); out.append(0xFF); out.append(0x0B)
        out.append(contentsOf: Array("NETSCAPE2.0".utf8))
        out.append(0x03); out.append(0x01)
        out.append(0x00); out.append(0x00) // loop count = 0 = forever
        out.append(0x00) // block terminator

        // Frames
        for indices in frames {
            // Graphic Control Extension (8 bytes)
            out.append(0x21); out.append(0xF9); out.append(0x04)
            out.append(0x00) // no transparency, no disposal
            out.append(UInt8(frameDelay5CS & 0xFF))
            out.append(UInt8((frameDelay5CS >> 8) & 0xFF))
            out.append(0x00) // transparent index (unused)
            out.append(0x00) // block terminator

            // Image Descriptor (10 bytes)
            out.append(0x2C)
            out.append(0x00); out.append(0x00) // x
            out.append(0x00); out.append(0x00) // y
            out.append(UInt8(width & 0xFF)); out.append(UInt8((width >> 8) & 0xFF))
            out.append(UInt8(height & 0xFF)); out.append(UInt8((height >> 8) & 0xFF))
            out.append(0x00) // packed: no local CT, not interlaced

            // LZW compressed image data
            out.append(0x08) // LZW minimum code size = 8 (for 256-color palette)
            let compressed = lzwCompressGIF(indices: indices, minCodeSize: 8)
            appendSubBlocks(compressed, to: &out)
        }

        out.append(0x3B) // trailer
        return out
    }

    // MARK: - LZW (GIF variant)

    /// Compress indices using the GIF LZW variant and return the raw
    /// bit-packed byte stream (NOT yet wrapped in sub-blocks).
    private static func lzwCompressGIF(
        indices: [UInt8],
        minCodeSize: Int
    ) -> [UInt8] {
        let clearCode = 1 << minCodeSize
        let endCode = clearCode + 1
        let maxCode = 4095

        var dict: [UInt64: Int] = [:]
        dict.reserveCapacity(maxCode)
        for k in 0..<clearCode {
            dict[UInt64(k) << 16 | 0xFFFF] = k
        }
        var nextCode = endCode + 1
        var codeWidth = minCodeSize + 1

        var bitBuf: UInt64 = 0
        var bitCount: Int = 0
        var out: [UInt8] = []
        out.reserveCapacity(indices.count)

        func emit(_ code: Int, width: Int) {
            bitBuf |= UInt64(code) << bitCount
            bitCount += width
            while bitCount >= 8 {
                out.append(UInt8(bitBuf & 0xFF))
                bitBuf >>= 8
                bitCount -= 8
            }
        }

        emit(clearCode, width: codeWidth)

        // Prefix is an integer code (-1 = none yet).
        var prefix: Int = -1
        for byte in indices {
            let ch = Int(byte)
            if prefix < 0 {
                prefix = ch
                continue
            }
            let key = (UInt64(prefix) << 16) | UInt64(ch)
            if let combined = dict[key] {
                prefix = combined
            } else {
                emit(prefix, width: codeWidth)
                if nextCode <= maxCode {
                    dict[key] = nextCode
                    nextCode += 1
                    if nextCode > (1 << codeWidth), codeWidth < 12 {
                        codeWidth += 1
                    }
                } else {
                    // dictionary full: reset
                    emit(clearCode, width: codeWidth)
                    dict.removeAll(keepingCapacity: true)
                    for k in 0..<clearCode {
                        dict[UInt64(k) << 16 | 0xFFFF] = k
                    }
                    nextCode = endCode + 1
                    codeWidth = minCodeSize + 1
                }
                prefix = ch
            }
        }
        if prefix >= 0 {
            emit(prefix, width: codeWidth)
        }
        emit(endCode, width: codeWidth)
        if bitCount > 0 {
            out.append(UInt8(bitBuf & 0xFF))
            bitCount = 0
            bitBuf = 0
        }
        return out
    }

    /// Wrap a raw LZW byte stream in GIF sub-blocks (max 255 bytes each)
    /// and append to the output, terminated by a zero-length sub-block.
    private static func appendSubBlocks(_ data: [UInt8], to out: inout Data) {
        var i = 0
        while i < data.count {
            let chunk = min(255, data.count - i)
            out.append(UInt8(chunk))
            out.append(contentsOf: data[i..<(i + chunk)])
            i += chunk
        }
        out.append(0x00)
    }
}


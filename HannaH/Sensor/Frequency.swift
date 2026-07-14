import Foundation

/// Complex number used by the in-house FFT. Kept local instead of
/// pulling in `Numerics` so the spec-level implementation is
/// self-contained.
struct ComplexD: Sendable {
    var re: Double
    var im: Double

    static func +(a: ComplexD, b: ComplexD) -> ComplexD {
        ComplexD(re: a.re + b.re, im: a.im + b.im)
    }
    static func -(a: ComplexD, b: ComplexD) -> ComplexD {
        ComplexD(re: a.re - b.re, im: a.im - b.im)
    }
    static func *(a: ComplexD, b: ComplexD) -> ComplexD {
        ComplexD(
            re: a.re * b.re - a.im * b.im,
            im: a.re * b.im + a.im * b.re
        )
    }
    var magnitude: Double {
        (re * re + im * im).squareRoot()
    }
}

/// 1D magnitude spectrum. Swift mirror of `Hannah.Frequency.Spectrum1D`.
struct Spectrum1D: Sendable, Equatable {
    let size: Int
    let magnitudes: [Double]
}

/// 2D magnitude spectrum. Swift mirror of `Hannah.Frequency.Spectrum2D`.
/// Row-major: `magnitudes[y * width + x]`.
struct Spectrum2D: Sendable, Equatable {
    let width: Int
    let height: Int
    let magnitudes: [Double]
}

/// Bundled frequency features for the UI's Stage 5 panel. Mirror of
/// `Hannah.Frequency.FrequencyBank`.
struct FrequencyBank: Sendable {
    let spatialR:  Spectrum2D
    let spatialGr: Spectrum2D
    let spatialGb: Spectrum2D
    let spatialB:  Spectrum2D
    let temporalR:  Spectrum1D
    let temporalGr: Spectrum1D
    let temporalGb: Spectrum1D
    let temporalB:  Spectrum1D
}

enum Frequency {

    // MARK: - Power-of-two helper

    /// True when `n` is a positive power of two.
    static func isPowerOfTwo(_ n: Int) -> Bool {
        n > 0 && (n & (n - 1)) == 0
    }

    /// Largest power of two that is `<= n`. Used to trim histograms /
    /// planes before FFT since our radix-2 Cooley-Tukey needs
    /// power-of-two lengths.
    static func largestPowerOfTwo(atMost n: Int) -> Int {
        guard n >= 1 else { return 0 }
        var p = 1
        while p * 2 <= n { p *= 2 }
        return p
    }

    // MARK: - Cooley-Tukey radix-2 FFT

    /// Forward DFT. `input.count` must be a power of two; caller enforces.
    static func fft(_ input: [ComplexD]) -> [ComplexD] {
        let n = input.count
        if n <= 1 { return input }
        let half = n / 2
        var evens = [ComplexD](); evens.reserveCapacity(half)
        var odds  = [ComplexD](); odds.reserveCapacity(half)
        for i in 0..<half {
            evens.append(input[2 * i])
            odds.append(input[2 * i + 1])
        }
        let fe = fft(evens)
        let fo = fft(odds)
        var out = [ComplexD](repeating: ComplexD(re: 0, im: 0), count: n)
        for k in 0..<half {
            let theta = -2.0 * .pi * Double(k) / Double(n)
            let tw = ComplexD(re: cos(theta), im: sin(theta))
            let t = tw * fo[k]
            out[k]        = fe[k] + t
            out[k + half] = fe[k] - t
        }
        return out
    }

    /// Inverse DFT (exposed for law-style tests).
    static func ifft(_ input: [ComplexD]) -> [ComplexD] {
        let n = input.count
        let conj = input.map { ComplexD(re: $0.re, im: -$0.im) }
        let forward = fft(conj)
        let d = Double(n)
        return forward.map { ComplexD(re: $0.re / d, im: -$0.im / d) }
    }

    // MARK: - Real-input spectra

    /// 1D magnitude spectrum of a real signal. Length must be a
    /// power of two.
    static func spectrum1D(_ xs: [Double]) -> Spectrum1D {
        let n = xs.count
        let cx = xs.map { ComplexD(re: $0, im: 0) }
        let spec = fft(cx)
        return Spectrum1D(size: n, magnitudes: spec.map { $0.magnitude })
    }

    /// 2D magnitude spectrum of a real row-major plane. Both `w` and
    /// `h` must be powers of two.
    static func spectrum2D(w: Int, h: Int, plane: [Double]) -> Spectrum2D {
        precondition(plane.count == w * h, "spectrum2D: plane size mismatch")
        // Row FFTs
        var rowsF = [[ComplexD]]()
        rowsF.reserveCapacity(h)
        for y in 0..<h {
            var row = [ComplexD](); row.reserveCapacity(w)
            for x in 0..<w {
                row.append(ComplexD(re: plane[y * w + x], im: 0))
            }
            rowsF.append(fft(row))
        }
        // Column FFTs over the row-FFT result.
        var colsF = [[ComplexD]]()
        colsF.reserveCapacity(w)
        for x in 0..<w {
            var col = [ComplexD](); col.reserveCapacity(h)
            for y in 0..<h {
                col.append(rowsF[y][x])
            }
            colsF.append(fft(col))
        }
        // Row-major magnitude grid.
        var mag = [Double](repeating: 0, count: w * h)
        for y in 0..<h {
            for x in 0..<w {
                mag[y * w + x] = colsF[x][y].magnitude
            }
        }
        return Spectrum2D(width: w, height: h, magnitudes: mag)
    }

    // MARK: - FrequencyBank from Stage 5

    /// Build a full frequency bank from the Stage-5 frames.
    ///
    /// Spatial: per-channel 2D FFT of a single (central) frame. Trims
    /// the frame grid to the largest power-of-two side.
    ///
    /// Temporal: per-channel 1D FFT of the time series at the grid
    /// center across all frames. Pads or trims to the nearest
    /// power-of-two length.
    static func bank(
        frames: [[Color4<Uncertain>]],
        gridSide: Int
    ) -> FrequencyBank? {
        guard !frames.isEmpty else { return nil }
        let nFrames = frames.count
        let sideP2 = largestPowerOfTwo(atMost: gridSide)
        let tLenP2 = largestPowerOfTwo(atMost: nFrames)
        guard sideP2 >= 2, tLenP2 >= 2 else { return nil }

        let midFrameIndex = nFrames / 2
        let centerFrame = frames[midFrameIndex]

        func spatial(_ pick: (Color4<Uncertain>) -> Double) -> Spectrum2D {
            // Trim the S×S grid to sideP2 × sideP2 from the top-left.
            var plane = [Double](); plane.reserveCapacity(sideP2 * sideP2)
            for y in 0..<sideP2 {
                for x in 0..<sideP2 {
                    let idx = y * gridSide + x
                    plane.append(pick(centerFrame[idx]))
                }
            }
            return spectrum2D(w: sideP2, h: sideP2, plane: plane)
        }

        // Temporal: sample at grid center (sideP2 / 2, sideP2 / 2)
        let cx = sideP2 / 2
        let cy = sideP2 / 2
        let centerIndex = cy * gridSide + cx
        func temporal(_ pick: (Color4<Uncertain>) -> Double) -> Spectrum1D {
            var xs = [Double]()
            xs.reserveCapacity(tLenP2)
            for f in 0..<tLenP2 {
                xs.append(pick(frames[f][centerIndex]))
            }
            return spectrum1D(xs)
        }

        return FrequencyBank(
            spatialR:  spatial { $0.r.value },
            spatialGr: spatial { $0.gr.value },
            spatialGb: spatial { $0.gb.value },
            spatialB:  spatial { $0.b.value },
            temporalR:  temporal { $0.r.value },
            temporalGr: temporal { $0.gr.value },
            temporalGb: temporal { $0.gb.value },
            temporalB:  temporal { $0.b.value }
        )
    }
}

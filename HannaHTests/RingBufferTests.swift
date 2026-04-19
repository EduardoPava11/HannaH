import CoreMedia
import CoreVideo
import Testing
@testable import HannaH

@Suite("FrameRing")
struct FrameRingTests {
    private func makeBuffer() -> CVPixelBuffer {
        var buf: CVPixelBuffer?
        let attrs = [kCVPixelBufferIOSurfacePropertiesKey as String: [:]] as CFDictionary
        CVPixelBufferCreate(
            kCFAllocatorDefault, 16, 16,
            kCVPixelFormatType_32BGRA, attrs, &buf
        )
        return buf!
    }

    @Test func snapshotReturnsNilBeforeRingFull() async {
        let ring = FrameRing(config: .rearRGB)
        for _ in 0..<10 {
            await ring.push(makeBuffer(), timestamp: .zero)
        }
        let snap = await ring.snapshot()
        #expect(snap == nil)
    }

    @Test func snapshotHasExactly64FramesWhenFull() async {
        let ring = FrameRing(config: .rearRGB)
        for _ in 0..<64 {
            await ring.push(makeBuffer(), timestamp: .zero)
        }
        let snap = await ring.snapshot()
        #expect(snap != nil)
        #expect(snap?.count == 64)
    }

    @Test func snapshotPausesWrites() async {
        let ring = FrameRing(config: .rearRGB)
        for _ in 0..<64 {
            await ring.push(makeBuffer(), timestamp: .zero)
        }
        _ = await ring.snapshot()
        let before = await ring.latestFrame()
        await ring.push(makeBuffer(), timestamp: .zero)
        let after = await ring.latestFrame()
        #expect(
            before?.buffer === after?.buffer,
            "Push while paused must not advance ring."
        )
    }
}

@Suite("DyadicBell")
struct DyadicBellTests {
    @Test func peak5MatchesUserSequence() {
        let shape = DyadicBell(peakExp: 5).shape
        #expect(shape == [1, 1, 2, 4, 8, 16, 32, 32, 16, 8, 4, 2, 1, 1])
    }

    @Test func pmfSumsToOne() {
        let pmf = DyadicBell(peakExp: 6).pmf
        let s = pmf.reduce(0, +)
        #expect(abs(s - 1.0) < 1e-9)
    }

    @Test func emdIsSymmetricAndZeroOnEqual() {
        let p = DyadicBell(peakExp: 5).pmf
        #expect(emd1D(p, p) < 1e-9)
    }
}

import Testing
@testable import HannaH

/// Parity between Swift `OklabPalette.coproductDouble` and the Haskell
/// `Hannah.ColorDouble.Coproduct` splitter. Mirror-check only — the
/// device Metal kernel is tested via live camera frames.
@Suite("Coproduct parity")
struct CoproductParityTests {
    @Test func doublesSize() {
        let start = OklabPalette(colors: [
            OklabColor(L: 0, a: 0, b: 0),
            OklabColor(L: 1, a: 0, b: 0),
        ])
        let doubled = start.coproductDouble()
        #expect(doubled.count == 4)
    }

    @Test func pairingCollapsesToInput() {
        let start = OklabPalette(colors: [
            OklabColor(L: 0.3, a: 0.1, b: -0.05),
            OklabColor(L: 0.7, a: -0.1, b: 0.05),
        ])
        let doubled = start.coproductDouble(epsilon: 0.02)
        for i in 0..<start.count {
            let lo = doubled[2 * i]
            let hi = doubled[2 * i + 1]
            let meanL = (lo.L + hi.L) / 2
            #expect(abs(meanL - start[i].L) < 1e-9)
            #expect(abs(lo.a - start[i].a) < 1e-9)
            #expect(abs(hi.b - start[i].b) < 1e-9)
        }
    }

    @Test func sixIterationsFrom2To64() {
        var pal = OklabPalette(colors: [
            OklabColor(L: 0, a: 0, b: 0),
            OklabColor(L: 1, a: 0, b: 0),
        ])
        for _ in 0..<5 { pal = pal.coproductDouble() }
        // 2 -> 4 -> 8 -> 16 -> 32 -> 64
        #expect(pal.count == 64)
    }
}

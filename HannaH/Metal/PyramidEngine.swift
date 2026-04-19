import CoreVideo
import Metal
import simd

/// Runs the 7-level pyramid-double path on a camera frame. Phase 3 MVP:
/// produces the L6 fingerprint (16x16 indices + 64 Oklab colors) per call.
/// Composition + global snap are Phase 4.
///
/// All intermediate textures are allocated once at init. The palette is
/// computed on the CPU via Coproduct doubling (inspectable, cheap at 64
/// entries) and uploaded to a private MTLBuffer each frame.
@MainActor
final class PyramidEngine {
    let metal: MetalContext

    // Pyramid Oklab planes (mean-downsampled, full-color).
    let oklabL0: MTLTexture   // 1024
    let oklabL1: MTLTexture   //  512
    let oklabL2: MTLTexture   //  256
    let oklabL3: MTLTexture   //  128
    let oklabL4: MTLTexture   //   64
    let oklabL5: MTLTexture   //   32
    let oklabL6: MTLTexture   //   16

    // Per-level palette-index textures (r8Uint).
    let idxL1: MTLTexture   // {0,1} bayer result
    let idxL2: MTLTexture   // [0,4)
    let idxL3: MTLTexture   // [0,8)
    let idxL4: MTLTexture   // [0,16)
    let idxL5: MTLTexture   // [0,32)
    let idxL6: MTLTexture   // [0,64)

    // Pipelines
    private let psNv12ToOklab: MTLComputePipelineState
    private let psDownsample:  MTLComputePipelineState
    private let psBayer:       MTLComputePipelineState
    private let psNearest:     MTLComputePipelineState

    // Palette buffer reused each frame (holds up to 64 colors as float4).
    private let paletteBuf: MTLBuffer

    // CPU-side palette state (one per pyramid level). Sizes: 2,4,8,16,32,64.
    private var paletteL1 = OklabPalette(colors: [
        OklabColor(L: 0, a: 0, b: 0),
        OklabColor(L: 1, a: 0, b: 0),
    ])
    private var paletteL2 = OklabPalette(colors: [])
    private var paletteL3 = OklabPalette(colors: [])
    private var paletteL4 = OklabPalette(colors: [])
    private var paletteL5 = OklabPalette(colors: [])
    private var paletteL6 = OklabPalette(colors: [])

    init(metal: MetalContext) {
        self.metal = metal
        guard let library = metal.library else {
            fatalError("PyramidEngine: default Metal library missing")
        }
        self.psNv12ToOklab = Self.make(library, metal.device, "nv12ToOklab")
        self.psDownsample  = Self.make(library, metal.device, "meanDownsampleOklab")
        self.psBayer       = Self.make(library, metal.device, "bayerDither2")
        self.psNearest     = Self.make(library, metal.device, "nearestPalette")

        func oklab(_ side: Int) -> MTLTexture {
            let d = MTLTextureDescriptor()
            d.pixelFormat = .rgba16Float
            d.width = side
            d.height = side
            d.usage = [.shaderRead, .shaderWrite]
            d.storageMode = .private
            return metal.device.makeTexture(descriptor: d)!
        }
        func idx(_ side: Int, shared: Bool = false) -> MTLTexture {
            let d = MTLTextureDescriptor()
            d.pixelFormat = .r8Uint
            d.width = side
            d.height = side
            d.usage = [.shaderRead, .shaderWrite]
            d.storageMode = shared ? .shared : .private
            return metal.device.makeTexture(descriptor: d)!
        }

        self.oklabL0 = oklab(1024)
        self.oklabL1 = oklab(512)
        self.oklabL2 = oklab(256)
        self.oklabL3 = oklab(128)
        self.oklabL4 = oklab(64)
        self.oklabL5 = oklab(32)
        self.oklabL6 = oklab(16)

        self.idxL1 = idx(512)
        self.idxL2 = idx(256)
        self.idxL3 = idx(128)
        self.idxL4 = idx(64)
        self.idxL5 = idx(32)
        self.idxL6 = idx(16, shared: true)   // CPU reads this for the overlay

        self.paletteBuf = metal.device.makeBuffer(
            length: MemoryLayout<SIMD4<Float>>.stride * 64 + 16,
            options: .storageModeShared
        )!

        rebuildCoproductPalettes()
    }

    private static func make(
        _ lib: MTLLibrary, _ device: MTLDevice, _ name: String
    ) -> MTLComputePipelineState {
        guard let fn = lib.makeFunction(name: name) else {
            fatalError("PyramidEngine: missing kernel \(name)")
        }
        return try! device.makeComputePipelineState(function: fn)
    }

    /// Cheap, deterministic: L(k+1) = Coproduct-double of L(k).
    private func rebuildCoproductPalettes() {
        paletteL2 = paletteL1.coproductDouble()
        paletteL3 = paletteL2.coproductDouble()
        paletteL4 = paletteL3.coproductDouble()
        paletteL5 = paletteL4.coproductDouble()
        paletteL6 = paletteL5.coproductDouble()
    }

    /// Result of one pyramid run: 16×16 fingerprint indices, 64-color palette.
    struct Result: Sendable {
        let indices: [UInt8]   // 256 entries
        let palette: OklabPalette
    }

    func run(on frame: CVPixelBuffer) -> Result? {
        guard
            let yTex = metal.luminanceTexture(from: frame),
            let cbTex = metal.chromaTexture(from: frame),
            let cb = metal.queue.makeCommandBuffer()
        else { return nil }

        encode(cb: cb, yTex: yTex, cbTex: cbTex)
        cb.commit()
        cb.waitUntilCompleted()
        return readFingerprint()
    }

    // MARK: - Encoding

    private func encode(
        cb: MTLCommandBuffer,
        yTex: MTLTexture,
        cbTex: MTLTexture
    ) {
        guard let enc = cb.makeComputeCommandEncoder() else { return }

        // Step 1: NV12 -> Oklab L0
        enc.setComputePipelineState(psNv12ToOklab)
        enc.setTexture(yTex, index: 0)
        enc.setTexture(cbTex, index: 1)
        enc.setTexture(oklabL0, index: 2)
        dispatch2D(enc, width: 1024, height: 1024)

        // Step 2: Chain of mean downsamples L0->L1->...->L6
        downsample(enc, src: oklabL0, dst: oklabL1)
        downsample(enc, src: oklabL1, dst: oklabL2)
        downsample(enc, src: oklabL2, dst: oklabL3)
        downsample(enc, src: oklabL3, dst: oklabL4)
        downsample(enc, src: oklabL4, dst: oklabL5)
        downsample(enc, src: oklabL5, dst: oklabL6)

        // Step 3: L1 via Bayer dither on L (two-color palette).
        enc.setComputePipelineState(psBayer)
        enc.setTexture(oklabL1, index: 0)
        enc.setTexture(idxL1, index: 1)
        dispatch2D(enc, width: 512, height: 512)

        // Step 4: For L2..L6, nearest-palette assign the already-downsampled
        // Oklab plane onto the Coproduct-expanded palette at that level.
        assign(enc, pal: paletteL2, src: oklabL2, dst: idxL2, side: 256)
        assign(enc, pal: paletteL3, src: oklabL3, dst: idxL3, side: 128)
        assign(enc, pal: paletteL4, src: oklabL4, dst: idxL4, side: 64)
        assign(enc, pal: paletteL5, src: oklabL5, dst: idxL5, side: 32)
        assign(enc, pal: paletteL6, src: oklabL6, dst: idxL6, side: 16)

        enc.endEncoding()
    }

    private func downsample(
        _ enc: MTLComputeCommandEncoder,
        src: MTLTexture, dst: MTLTexture
    ) {
        enc.setComputePipelineState(psDownsample)
        enc.setTexture(src, index: 0)
        enc.setTexture(dst, index: 1)
        dispatch2D(enc, width: dst.width, height: dst.height)
    }

    private func assign(
        _ enc: MTLComputeCommandEncoder,
        pal: OklabPalette,
        src: MTLTexture,
        dst: MTLTexture,
        side: Int
    ) {
        // Upload palette into the shared buffer.
        let ptr = paletteBuf.contents().bindMemory(
            to: SIMD4<Float>.self, capacity: 64)
        for (i, c) in pal.colors.enumerated() where i < 64 {
            ptr[i] = SIMD4<Float>(Float(c.L), Float(c.a), Float(c.b), 0)
        }
        var header: UInt32 = UInt32(pal.count)
        enc.setComputePipelineState(psNearest)
        enc.setTexture(src, index: 0)
        enc.setTexture(dst, index: 1)
        enc.setBytes(&header, length: 4, index: 0)
        enc.setBuffer(paletteBuf, offset: 0, index: 1)
        dispatch2D(enc, width: side, height: side)
    }

    private func dispatch2D(
        _ enc: MTLComputeCommandEncoder,
        width: Int, height: Int
    ) {
        let tg = MTLSize(width: 16, height: 16, depth: 1)
        let grid = MTLSize(
            width: (width + 15) / 16,
            height: (height + 15) / 16,
            depth: 1
        )
        enc.dispatchThreadgroups(grid, threadsPerThreadgroup: tg)
    }

    // MARK: - CPU readback of the fingerprint

    private func readFingerprint() -> Result {
        let n = 16 * 16
        var indices = [UInt8](repeating: 0, count: n)
        indices.withUnsafeMutableBufferPointer { buf in
            let region = MTLRegionMake2D(0, 0, 16, 16)
            idxL6.getBytes(
                buf.baseAddress!,
                bytesPerRow: 16,
                from: region,
                mipmapLevel: 0
            )
        }
        return Result(indices: indices, palette: paletteL6)
    }
}

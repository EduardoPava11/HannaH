import Metal
import CoreVideo

/// Owns the Metal device, command queue, default library, and a
/// CVMetalTextureCache for zero-copy NV12 → MTLTexture conversion.
final class MetalContext: @unchecked Sendable {
    let device: MTLDevice
    let queue: MTLCommandQueue
    let library: MTLLibrary?
    let textureCache: CVMetalTextureCache

    private init(
        device: MTLDevice,
        queue: MTLCommandQueue,
        library: MTLLibrary?,
        textureCache: CVMetalTextureCache
    ) {
        self.device = device
        self.queue = queue
        self.library = library
        self.textureCache = textureCache
    }

    static func make() -> MetalContext {
        guard let device = MTLCreateSystemDefaultDevice() else {
            fatalError("HannaH requires a Metal-capable device.")
        }
        guard let queue = device.makeCommandQueue() else {
            fatalError("HannaH could not create a Metal command queue.")
        }
        let library = device.makeDefaultLibrary()

        var cache: CVMetalTextureCache?
        let result = CVMetalTextureCacheCreate(
            kCFAllocatorDefault, nil, device, nil, &cache
        )
        guard result == kCVReturnSuccess, let cache else {
            fatalError("HannaH could not create a CVMetalTextureCache.")
        }
        return MetalContext(
            device: device, queue: queue, library: library, textureCache: cache
        )
    }

    /// Wrap the Y plane of an NV12 CVPixelBuffer as an r8Unorm MTLTexture.
    func luminanceTexture(from buffer: CVPixelBuffer) -> MTLTexture? {
        let w = CVPixelBufferGetWidthOfPlane(buffer, 0)
        let h = CVPixelBufferGetHeightOfPlane(buffer, 0)
        var out: CVMetalTexture?
        CVMetalTextureCacheCreateTextureFromImage(
            kCFAllocatorDefault, textureCache, buffer, nil,
            .r8Unorm, w, h, 0, &out
        )
        return out.flatMap { CVMetalTextureGetTexture($0) }
    }

    /// Wrap the CbCr plane of an NV12 CVPixelBuffer as an rg8Unorm MTLTexture.
    func chromaTexture(from buffer: CVPixelBuffer) -> MTLTexture? {
        let w = CVPixelBufferGetWidthOfPlane(buffer, 1)
        let h = CVPixelBufferGetHeightOfPlane(buffer, 1)
        var out: CVMetalTexture?
        CVMetalTextureCacheCreateTextureFromImage(
            kCFAllocatorDefault, textureCache, buffer, nil,
            .rg8Unorm, w, h, 1, &out
        )
        return out.flatMap { CVMetalTextureGetTexture($0) }
    }
}

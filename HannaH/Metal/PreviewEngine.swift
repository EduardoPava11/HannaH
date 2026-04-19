import CoreVideo
import Metal
import MetalKit

/// Owns the MTLRenderPipelineState for Phase-2's NV12 → sRGB preview.
/// Phase-3 will add pipeline states for the full pyramid pass; this class
/// will gain a method that draws the pyramid-composite texture instead.
final class PreviewEngine: NSObject, @unchecked Sendable {
    let metal: MetalContext
    private let pipelineState: MTLRenderPipelineState
    private(set) var lastBuffer: CVPixelBuffer?

    init(metal: MetalContext) {
        self.metal = metal
        guard let library = metal.library else {
            fatalError("HannaH: Metal default library missing.")
        }
        let desc = MTLRenderPipelineDescriptor()
        desc.vertexFunction = library.makeFunction(name: "previewVS")
        desc.fragmentFunction = library.makeFunction(name: "previewFS")
        desc.colorAttachments[0].pixelFormat = .bgra8Unorm
        self.pipelineState = (try? metal.device.makeRenderPipelineState(descriptor: desc))!
    }

    func present(_ buffer: CVPixelBuffer) {
        lastBuffer = buffer
    }

    @MainActor
    func draw(in view: MTKView) {
        guard
            let buffer = lastBuffer,
            let yTex = metal.luminanceTexture(from: buffer),
            let cbcrTex = metal.chromaTexture(from: buffer),
            let rpd = view.currentRenderPassDescriptor,
            let cb = metal.queue.makeCommandBuffer(),
            let enc = cb.makeRenderCommandEncoder(descriptor: rpd),
            let drawable = view.currentDrawable
        else { return }

        enc.setRenderPipelineState(pipelineState)
        enc.setFragmentTexture(yTex, index: 0)
        enc.setFragmentTexture(cbcrTex, index: 1)
        enc.drawPrimitives(type: .triangleStrip, vertexStart: 0, vertexCount: 4)
        enc.endEncoding()
        cb.present(drawable)
        cb.commit()
    }
}

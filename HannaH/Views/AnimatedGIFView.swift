import SwiftUI
import UIKit
import ImageIO

/// Looping GIF preview. Takes GIF89a bytes and renders them via
/// `UIImageView.animatedImage(with:duration:)`, which reads the
/// frame delays from the GIF itself.
struct AnimatedGIFView: UIViewRepresentable {
    let data: Data

    func makeUIView(context: Context) -> UIImageView {
        let view = UIImageView()
        view.contentMode = .scaleAspectFit
        view.layer.magnificationFilter = .nearest
        view.image = GIFImage.make(from: data)
        view.startAnimating()
        return view
    }

    func updateUIView(_ uiView: UIImageView, context: Context) {
        uiView.image = GIFImage.make(from: data)
        uiView.startAnimating()
    }
}

/// Helper: parse GIF bytes into a `UIImage.animatedImage`.
private enum GIFImage {
    static func make(from data: Data) -> UIImage? {
        guard let src = CGImageSourceCreateWithData(data as CFData, nil) else {
            return nil
        }
        let count = CGImageSourceGetCount(src)
        guard count > 0 else { return nil }
        var frames: [UIImage] = []
        frames.reserveCapacity(count)
        var total: TimeInterval = 0
        for i in 0..<count {
            if let cg = CGImageSourceCreateImageAtIndex(src, i, nil) {
                frames.append(UIImage(cgImage: cg))
            }
            total += frameDelay(src, index: i)
        }
        return UIImage.animatedImage(with: frames, duration: total)
    }

    private static func frameDelay(_ src: CGImageSource, index: Int) -> TimeInterval {
        guard let props = CGImageSourceCopyPropertiesAtIndex(src, index, nil) as? [CFString: Any],
              let gif = props[kCGImagePropertyGIFDictionary] as? [CFString: Any]
        else { return 0.05 }
        if let d = gif[kCGImagePropertyGIFUnclampedDelayTime] as? Double, d > 0 {
            return d
        }
        if let d = gif[kCGImagePropertyGIFDelayTime] as? Double, d > 0 {
            return d
        }
        return 0.05
    }
}

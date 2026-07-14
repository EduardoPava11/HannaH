import AVFoundation
import SwiftUI
import UIKit

/// Gate the main UI behind camera permission. On first launch shows a
/// priming card explaining what HannaH does before triggering the
/// system permission prompt. If permission is denied, points the user
/// at Settings.
struct PermissionGate<Content: View>: View {
    @ViewBuilder let content: () -> Content
    @State private var status: AVAuthorizationStatus =
        AVCaptureDevice.authorizationStatus(for: .video)

    var body: some View {
        switch status {
        case .authorized:
            content()

        case .notDetermined:
            primingCard

        case .denied, .restricted:
            deniedCard

        @unknown default:
            deniedCard
        }
    }

    @ViewBuilder private var primingCard: some View {
        VStack(spacing: 20) {
            Image(systemName: "camera.aperture")
                .font(.system(size: 72))
                .foregroundStyle(.white)
            Text("HannaH")
                .font(.largeTitle.bold())
                .foregroundStyle(.white)
            Text("Captures two DNG photos ~100 ms apart and builds an animated GIF from the raw sensor data — all on-device, no pixels leave your phone.")
                .multilineTextAlignment(.center)
                .foregroundStyle(.white.opacity(0.8))
                .padding(.horizontal)
            Button {
                Task {
                    let granted = await AVCaptureDevice.requestAccess(for: .video)
                    await MainActor.run {
                        status = granted
                            ? .authorized
                            : AVCaptureDevice.authorizationStatus(for: .video)
                    }
                }
            } label: {
                Text("Allow Camera Access")
                    .font(.headline)
                    .frame(maxWidth: .infinity)
                    .padding(.vertical, 12)
            }
            .buttonStyle(.borderedProminent)
            .tint(.white)
            .foregroundStyle(.black)
            .padding(.horizontal)
        }
        .padding()
        .frame(maxWidth: .infinity, maxHeight: .infinity)
        .background(Color.black.ignoresSafeArea())
    }

    @ViewBuilder private var deniedCard: some View {
        VStack(spacing: 20) {
            Image(systemName: "camera.fill.badge.ellipsis")
                .font(.system(size: 72))
                .foregroundStyle(.orange)
            Text("Camera Access Needed")
                .font(.title.bold())
                .foregroundStyle(.white)
            Text("HannaH needs the camera to capture raw sensor data. Enable camera access in Settings to continue.")
                .multilineTextAlignment(.center)
                .foregroundStyle(.white.opacity(0.8))
                .padding(.horizontal)
            Button("Open Settings") {
                if let url = URL(string: UIApplication.openSettingsURLString) {
                    UIApplication.shared.open(url)
                }
            }
            .buttonStyle(.borderedProminent)
            .tint(.white)
            .foregroundStyle(.black)
        }
        .padding()
        .frame(maxWidth: .infinity, maxHeight: .infinity)
        .background(Color.black.ignoresSafeArea())
        .onAppear {
            // Re-check when the view appears, in case user went to
            // Settings, granted access, and came back.
            status = AVCaptureDevice.authorizationStatus(for: .video)
        }
    }
}

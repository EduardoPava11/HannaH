import Photos
import SwiftUI
import UIKit

/// Save / Share / Retake buttons shown after a successful pipeline run.
struct SaveShareBar: View {
    let gifData: Data
    let onRetake: () -> Void
    @State private var showShare = false
    @State private var tempURL: URL?
    @State private var savedOK = false
    @State private var errorText: String?

    var body: some View {
        VStack(spacing: 8) {
            if let e = errorText {
                Text(e)
                    .font(.caption2)
                    .foregroundStyle(.red)
            }
            if savedOK {
                Text("Saved to Photos")
                    .font(.caption2)
                    .foregroundStyle(.green)
            }
            HStack(spacing: 16) {
                Button {
                    Task { await save() }
                } label: {
                    Label("Save", systemImage: "square.and.arrow.down")
                        .frame(maxWidth: .infinity)
                }
                .buttonStyle(.borderedProminent)

                Button {
                    prepareShare()
                } label: {
                    Label("Share", systemImage: "square.and.arrow.up")
                        .frame(maxWidth: .infinity)
                }
                .buttonStyle(.borderedProminent)

                Button {
                    onRetake()
                } label: {
                    Label("Retake", systemImage: "arrow.counterclockwise")
                        .frame(maxWidth: .infinity)
                }
                .buttonStyle(.bordered)
                .tint(.orange)
            }
        }
        .sheet(isPresented: $showShare) {
            if let url = tempURL {
                ActivityView(items: [url])
            }
        }
    }

    private func save() async {
        let status = PHPhotoLibrary.authorizationStatus(for: .addOnly)
        switch status {
        case .authorized, .limited:
            performSave()
        case .notDetermined:
            let granted = await PHPhotoLibrary.requestAuthorization(for: .addOnly)
            if granted == .authorized || granted == .limited {
                performSave()
            } else {
                errorText = "Photos access denied."
            }
        default:
            errorText = "Photos access denied. Enable in Settings."
        }
    }

    private func performSave() {
        PHPhotoLibrary.shared().performChanges({
            let req = PHAssetCreationRequest.forAsset()
            let options = PHAssetResourceCreationOptions()
            options.uniformTypeIdentifier = "com.compuserve.gif"
            req.addResource(with: .photo, data: gifData, options: options)
        }) { success, error in
            Task { @MainActor in
                if success {
                    savedOK = true
                    errorText = nil
                } else {
                    errorText = "Save failed: \(error?.localizedDescription ?? "unknown")"
                }
            }
        }
    }

    private func prepareShare() {
        let url = FileManager.default.temporaryDirectory
            .appendingPathComponent("HannaH-\(Int(Date().timeIntervalSince1970)).gif")
        do {
            try gifData.write(to: url, options: .atomic)
            tempURL = url
            showShare = true
        } catch {
            errorText = "Couldn't prepare share file: \(error.localizedDescription)"
        }
    }
}

/// UIKit bridge for the system share sheet.
private struct ActivityView: UIViewControllerRepresentable {
    let items: [Any]

    func makeUIViewController(context: Context) -> UIActivityViewController {
        UIActivityViewController(activityItems: items, applicationActivities: nil)
    }

    func updateUIViewController(_ uiViewController: UIActivityViewController, context: Context) {}
}

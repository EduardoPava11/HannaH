import SwiftUI

struct CaptureControls: View {
    @Environment(AppEnvironment.self) private var env
    let onCapture: () -> Void

    var body: some View {
        @Bindable var env = env

        VStack(spacing: 12) {
            HStack(spacing: 16) {
                Picker("Camera", selection: $env.cameraConfig) {
                    ForEach(CameraConfig.allCases, id: \.self) { c in
                        Text(c.label).tag(c)
                    }
                }
                .pickerStyle(.segmented)
                .frame(maxWidth: 260)
            }

            HStack(spacing: 24) {
                Toggle(isOn: $env.showFingerprintOverlay) {
                    Label("Fingerprint", systemImage: "square.grid.4x3.fill")
                }
                .toggleStyle(.button)

                Toggle(isOn: $env.showPaletteRibbon) {
                    Label("Palette", systemImage: "paintpalette")
                }
                .toggleStyle(.button)
            }

            Button(action: onCapture) {
                ZStack {
                    Circle()
                        .strokeBorder(.white, lineWidth: 4)
                        .frame(width: 72, height: 72)
                    Circle()
                        .fill(.white)
                        .frame(width: 60, height: 60)
                }
            }
            .accessibilityLabel("Capture 64 frames")
        }
        .padding()
        .background(.black.opacity(0.3), in: RoundedRectangle(cornerRadius: 24))
    }
}

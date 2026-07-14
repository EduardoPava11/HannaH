@preconcurrency import AVFoundation
import SwiftUI

/// Main DNG → GIF screen. Live viewfinder at rest; captures two raw
/// Bayer DNGs on shutter; runs the full pipeline with progressive
/// pyramid preview; shows final animated GIF with Save / Share / Retake.
struct DNGPipelineView: View {
    @State private var coordinator = PipelineCoordinator()
    @State private var capture = CaptureController()
    @State private var showSettings = false
    @State private var showCalibration = false
    @State private var liveISO: Float?
    @State private var liveExposureSec: Double?
    @State private var cameraReady = false
    @State private var captureWarnings: DNGFrame.CaptureWarnings?
    // Captured DNGs kept so the Build-GIF wizard can walk the user
    // through the 7-stage pipeline with full preview + controls.
    @State private var capturedA: DNGFrame?
    @State private var capturedB: DNGFrame?
    @State private var capturedDeltaT: Double = 0.10
    @State private var showWizard = false

    var body: some View {
        ZStack {
            // Viewfinder as full-screen background (visible in .ready).
            CameraPreview(session: capture.session)
                .ignoresSafeArea()
                .opacity(viewfinderVisible ? 1 : 0)

            // Black overlay during processing / done to make stats +
            // cascade legible.
            if !viewfinderVisible {
                Color.black.ignoresSafeArea()
            }

            VStack(spacing: 12) {
                topBar
                Spacer()
                centerContent
                Spacer()
                bottomBar
            }
            .padding()
        }
        .task { await boot() }
        .sheet(isPresented: $showSettings) {
            PaletteSchemePicker(
                scheme: $coordinator.config.scheme,
                allowBinned: $coordinator.config.allowBinned
            )
        }
        .sheet(isPresented: $showCalibration) {
            CalibrationWizardView(capture: capture) { savedURL in
                if savedURL != nil,
                   let bundle = try? CalibrationBundle.load() {
                    coordinator.config.calibration = bundle
                }
            }
        }
        .sheet(isPresented: $showWizard) {
            if let a = capturedA, let b = capturedB {
                WizardView(
                    dngA: a, dngB: b, deltaT: capturedDeltaT,
                    calibrationBundle: coordinator.config.calibration
                )
            }
        }
    }

    // MARK: - Sections

    @ViewBuilder private var topBar: some View {
        VStack(spacing: 6) {
            StatsPanel(
                phase: coordinator.phase,
                scheme: coordinator.config.scheme,
                paletteSize: coordinator.palette?.count,
                beauty: coordinator.beauty,
                deltaTMeasured: coordinator.deltaTMeasured,
                liveISO: liveISO,
                liveExposureSec: liveExposureSec,
                warnings: captureWarnings,
                hasCalibration: coordinator.config.calibration != nil
            )
            if let err = coordinator.error {
                VStack(alignment: .leading, spacing: 6) {
                    Text(err)
                        .font(.caption)
                        .foregroundStyle(.white)
                    if err.localizedCaseInsensitiveContains("binned") {
                        Button("Allow binned and retry") {
                            coordinator.config.allowBinned = true
                            Task { await boot() }
                        }
                        .buttonStyle(.bordered)
                        .tint(.white)
                        .font(.caption2)
                    }
                }
                .padding(8)
                .frame(maxWidth: .infinity, alignment: .leading)
                .background(.red.opacity(0.85))
                .clipShape(RoundedRectangle(cornerRadius: 6))
            }
        }
    }

    @ViewBuilder private var centerContent: some View {
        switch coordinator.phase {
        case .configuring:
            loadingView(label: "Setting up camera…")

        case .ready:
            EmptyView() // viewfinder is visible in background

        case .capturing(let step):
            loadingView(label: step == .capturingA
                ? "Capturing DNG A…" : "Capturing DNG B…")

        case .processing(let stage):
            VStack(spacing: 16) {
                ProgressView(value: stage.approximateProgress)
                    .progressViewStyle(.linear)
                    .tint(.white)
                    .frame(maxWidth: 280)
                Text(stage.label)
                    .font(.system(.body, design: .monospaced))
                    .foregroundStyle(.white)
                PyramidCascadeView(thumbnails: coordinator.levelThumbnails)
            }

        case .done:
            VStack(spacing: 12) {
                if let data = coordinator.gifData {
                    AnimatedGIFView(data: data)
                        .frame(maxWidth: 320, maxHeight: 320)
                        .background(Color.black)
                        .clipShape(RoundedRectangle(cornerRadius: 8))
                }
                PyramidCascadeView(thumbnails: coordinator.levelThumbnails)
            }

        case .thermalPaused:
            VStack(spacing: 8) {
                Image(systemName: "thermometer.sun")
                    .font(.system(size: 60))
                    .foregroundStyle(.orange)
                Text("Cooling down")
                    .foregroundStyle(.white)
            }
        }
    }

    @ViewBuilder private var bottomBar: some View {
        if case .done = coordinator.phase, let data = coordinator.gifData {
            VStack(spacing: 8) {
                SaveShareBar(gifData: data) {
                    coordinator.reset()
                }
                if capturedA != nil && capturedB != nil {
                    Button {
                        showWizard = true
                    } label: {
                        Label("Build GIF (step by step)", systemImage: "slider.vertical.3")
                            .font(.caption)
                    }
                    .buttonStyle(.bordered)
                    .tint(.white)
                }
            }
        } else {
            HStack(spacing: 20) {
                Button {
                    showSettings = true
                } label: {
                    VStack(spacing: 2) {
                        Image(systemName: "slider.horizontal.3")
                        Text("Scheme").font(.caption2)
                    }
                }
                .buttonStyle(.bordered)
                .tint(.white)
                .disabled(isBusy)

                Button {
                    showCalibration = true
                } label: {
                    VStack(spacing: 2) {
                        Image(systemName: "gauge.with.dots.needle.bottom.50percent")
                        Text("Calibrate").font(.caption2)
                    }
                }
                .buttonStyle(.bordered)
                .tint(coordinator.config.calibration == nil ? .orange : .green)
                .disabled(isBusy)

                ShutterButton(
                    enabled: cameraReady && !isBusy,
                    action: { Task { await captureAndRun() } }
                )

                #if DEBUG
                Button {
                    Task { await loadFixtureAndRun() }
                } label: {
                    VStack(spacing: 2) {
                        Image(systemName: "testtube.2")
                        Text("Fixture").font(.caption2)
                    }
                }
                .buttonStyle(.bordered)
                .tint(.yellow)
                .disabled(isBusy)
                #else
                // Balance the Scheme button on the opposite side.
                Color.clear.frame(width: 56, height: 56)
                #endif
            }
        }
    }

    // MARK: - Helpers

    private var viewfinderVisible: Bool {
        if case .ready = coordinator.phase { return true }
        if case .configuring = coordinator.phase { return true }
        return false
    }

    private var isBusy: Bool {
        switch coordinator.phase {
        case .capturing, .processing: return true
        default: return false
        }
    }

    private func loadingView(label: String) -> some View {
        VStack(spacing: 12) {
            ProgressView().controlSize(.large).tint(.white)
            Text(label).foregroundStyle(.white)
        }
    }

    // MARK: - Actions

    private func boot() async {
        do {
            try await capture.configure(allowBinned: coordinator.config.allowBinned)
            cameraReady = true
            // Pull one-shot exposure/ISO snapshot from the device for
            // the stats panel. Live updates are deferred.
            liveISO = await capture.currentISO()
            liveExposureSec = await capture.currentExposureSec()
        } catch {
            coordinator.report(error: "Camera setup failed: \(error.localizedDescription)")
        }
    }

    private func captureAndRun() async {
        coordinator.reset()
        captureWarnings = nil
        coordinator.beginCapturing(step: .capturingA)
        do {
            let (a, b, deltaT) = try await capture.capturePair(
                calibration: coordinator.config.calibration,
                allowBinned: coordinator.config.allowBinned
            )
            liveISO = Float(a.iso)
            liveExposureSec = a.exposureSec
            captureWarnings = await capture.warnings
            // Cache for the wizard's "Build GIF" flow.
            capturedA = a
            capturedB = b
            capturedDeltaT = deltaT
            await coordinator.run(dngA: a, dngB: b, deltaT: deltaT)
        } catch {
            coordinator.report(error: "Capture failed: \(error.localizedDescription)")
        }
    }

    #if DEBUG
    private func loadFixtureAndRun() async {
        // Fixtures `a.dng` and `b.dng` are copied into the app bundle
        // via `HannaH/Resources/Fixtures` (project.yml). Loading from
        // `Bundle.main` so the button works on the simulator AND on a
        // physical device, without shipping a dev-machine path.
        guard
            let aURL = Bundle.main.url(forResource: "a", withExtension: "dng"),
            let bURL = Bundle.main.url(forResource: "b", withExtension: "dng")
        else {
            coordinator.report(error:
                "Fixture load failed: a.dng / b.dng not in app bundle. "
                + "Check `HannaH/Resources/Fixtures` and re-run xcodegen.")
            return
        }
        do {
            let a = try SwiftDNG.read(contentsOf: aURL)
            let b = try SwiftDNG.read(contentsOf: bURL)
            await coordinator.run(dngA: a, dngB: b, deltaT: 0.10)
        } catch {
            coordinator.report(error: "Fixture load failed: \(error.localizedDescription)")
        }
    }
    #endif
}

/// Big round shutter button, state-tinted fill.
private struct ShutterButton: View {
    let enabled: Bool
    let action: () -> Void

    var body: some View {
        Button(action: action) {
            ZStack {
                Circle()
                    .stroke(.white, lineWidth: 4)
                    .frame(width: 72, height: 72)
                Circle()
                    .fill(enabled ? .white : .white.opacity(0.35))
                    .frame(width: 58, height: 58)
            }
        }
        .disabled(!enabled)
    }
}

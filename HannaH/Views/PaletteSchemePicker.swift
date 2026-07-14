import SwiftUI

/// Settings sheet exposing all 7 `PaletteScheme` layers as pickers.
/// Mirrors the composable DSL from `docs/palette-scheme-dsl.md`.
///
/// Default matches spec's `defaultScheme`. Non-default branches may
/// throw fatalError in Phase 5's v0 interpreters (only `.tesseract`,
/// `.presence`/`.population`, `.spineDelta`, `.fromOtherFrames`,
/// `.globalOnly`, `.oklabNearest` are wired). Phase 8 completes the
/// remaining backends.
struct PaletteSchemePicker: View {
    @Binding var scheme: PaletteScheme
    /// Optional capture-side toggles; when provided, the sheet
    /// surfaces a "Capture" section with the `allowBinned` override.
    var allowBinned: Binding<Bool>? = nil
    @Environment(\.dismiss) private var dismiss

    var body: some View {
        NavigationStack {
            Form {
                Section("Quantizer") {
                    Picker("Algorithm", selection: quantizerBinding) {
                        Text("Tesseract 4⁴").tag(QuantizerKind.tesseract4)
                        Text("Axis Split").tag(QuantizerKind.axisSplit)
                        Text("Walsh").tag(QuantizerKind.walsh)
                        Text("Oklab Cubic 4³").tag(QuantizerKind.oklabCubic4)
                    }
                }
                Section("Spine selector") {
                    Picker("Mode", selection: $scheme.spineSelector) {
                        ForEach(Selector.allCases, id: \.self) { s in
                            Text(String(describing: s)).tag(s)
                        }
                    }
                }
                Section("Delta selector") {
                    Picker("Mode", selection: $scheme.deltaSelector) {
                        ForEach(Selector.allCases, id: \.self) { s in
                            Text(String(describing: s)).tag(s)
                        }
                    }
                }
                Section("Composition") {
                    Picker("Shape", selection: compositionBinding) {
                        Text("Flat 256").tag(CompositionKind.flat256)
                        Text("Spine 192 + Delta 64").tag(CompositionKind.spine192Delta64)
                        Text("Spine 128 + Delta 96 + Dev 32").tag(CompositionKind.spineDev)
                    }
                }
                Section("Deviation rule") {
                    Picker("Trigger", selection: deviationBinding) {
                        Text("Never").tag(DeviationKind.never)
                        Text("Coverage below 0.1").tag(DeviationKind.coverage)
                        Text("Birkhoff below 0.5").tag(DeviationKind.birkhoff)
                        Text("Always").tag(DeviationKind.always)
                    }
                }
                Section("Padding") {
                    Picker("Fill", selection: $scheme.padding) {
                        ForEach(Padding.allCases, id: \.self) { p in
                            Text(String(describing: p)).tag(p)
                        }
                    }
                }
                Section("Emission") {
                    Picker("GIF tables", selection: $scheme.emission) {
                        ForEach(Emission.allCases, id: \.self) { e in
                            Text(String(describing: e)).tag(e)
                        }
                    }
                }
                Section("Snap") {
                    Picker("Rule", selection: $scheme.snap) {
                        ForEach(SnapRule.allCases, id: \.self) { s in
                            Text(String(describing: s)).tag(s)
                        }
                    }
                }
                if let allowBinned {
                    Section(
                        header: Text("Capture"),
                        footer: Text("Binned photosites aggregate Poisson counts, biasing the calibration and time-of-arrival math. Off by default. Turn on only for visual testing on devices that don't expose a native-resolution format.")
                    ) {
                        Toggle("Allow sensor-binned output",
                               isOn: allowBinned)
                    }
                }
            }
            .navigationTitle("Palette Scheme")
            .toolbar {
                ToolbarItem(placement: .cancellationAction) {
                    Button("Reset to default") {
                        scheme = .default
                    }
                }
                ToolbarItem(placement: .confirmationAction) {
                    Button("Done") { dismiss() }
                }
            }
        }
    }

    // MARK: - Kind tags (for enum-with-associated-value pickers)

    private enum QuantizerKind: Hashable { case tesseract4, axisSplit, walsh, oklabCubic4 }
    private enum CompositionKind: Hashable { case flat256, spine192Delta64, spineDev }
    private enum DeviationKind: Hashable { case never, coverage, birkhoff, always }

    private var quantizerBinding: Binding<QuantizerKind> {
        Binding<QuantizerKind>(
            get: {
                switch scheme.quantizer {
                case .tesseract: return .tesseract4
                case .axisSplit: return .axisSplit
                case .walsh: return .walsh
                case .oklabCubic: return .oklabCubic4
                }
            },
            set: { kind in
                switch kind {
                case .tesseract4: scheme.quantizer = .tesseract(n: 4)
                case .axisSplit: scheme.quantizer = .axisSplit(rule: .maxVariance, depth: 8)
                case .walsh: scheme.quantizer = .walsh(layout: .default)
                case .oklabCubic4: scheme.quantizer = .oklabCubic(n: 4)
                }
            }
        )
    }

    private var compositionBinding: Binding<CompositionKind> {
        Binding<CompositionKind>(
            get: {
                switch scheme.composition {
                case .flatGlobal: return .flat256
                case .spineDelta: return .spine192Delta64
                case .spineDeltaDeviation: return .spineDev
                }
            },
            set: { kind in
                switch kind {
                case .flat256: scheme.composition = .flatGlobal(k: 256)
                case .spine192Delta64: scheme.composition = .spineDelta(spine: 192, delta: 64)
                case .spineDev: scheme.composition = .spineDeltaDeviation(spine: 128, delta: 96, budget: 32)
                }
            }
        )
    }

    private var deviationBinding: Binding<DeviationKind> {
        Binding<DeviationKind>(
            get: {
                switch scheme.deviation {
                case .never: return .never
                case .coverageBelow: return .coverage
                case .birkhoffBelow: return .birkhoff
                case .always: return .always
                }
            },
            set: { kind in
                switch kind {
                case .never: scheme.deviation = .never
                case .coverage: scheme.deviation = .coverageBelow(threshold: 0.1)
                case .birkhoff: scheme.deviation = .birkhoffBelow(threshold: 0.5)
                case .always: scheme.deviation = .always
                }
            }
        )
    }
}

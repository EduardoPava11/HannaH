import SwiftUI

/// Stage 6 (Palette) UI: the user picks among six research-grounded
/// selectors plus a Hybrid combinator.
///
/// Each option is labelled with its family and the research citation
/// the spec is grounded in. Selection is reactive: committing a choice
/// to the `WizardState` triggers downstream recompute automatically.
struct PaletteSelectorPickerView: View {

    /// Simple family tag for grouping the options.
    enum SelectorChoice: String, CaseIterable, Identifiable {
        case population          = "Population (Heckbert 1982)"
        case fisher              = "Fisher information (Cramer-Rao)"
        case mutualInformation   = "Mutual information over time (Cover-Thomas)"
        case oklabDeltaE         = "Oklab delta-E spacing (Ottosson 2020)"
        case birkhoffBeauty      = "Birkhoff beauty M = O/C (Birkhoff 1933)"
        case dyadicBellEMD       = "Dyadic-bell EMD (our 2026-03-16 pin)"
        case hybrid              = "Hybrid (weighted linear combination)"

        var id: String { rawValue }

        var family: String {
            switch self {
            case .population, .fisher, .mutualInformation: return "Information-theoretic"
            case .oklabDeltaE:                             return "Perceptual"
            case .birkhoffBeauty, .dyadicBellEMD:          return "Aesthetic"
            case .hybrid:                                  return "Combinator"
            }
        }

        /// Default concrete selector for a choice.
        func selector(oklabDeltaEMin: Double, bellPeakExp: Int) -> PaletteSelector {
            switch self {
            case .population:        return .population
            case .fisher:            return .fisherInformation
            case .mutualInformation: return .mutualInformationTime
            case .oklabDeltaE:       return .oklabDeltaE(deMin: oklabDeltaEMin)
            case .birkhoffBeauty:    return .birkhoffBeauty
            case .dyadicBellEMD:     return .dyadicBellEMD(peakExp: bellPeakExp)
            case .hybrid:
                // Default hybrid: 50/50 Fisher + Birkhoff as a starting weight.
                return .hybrid([
                    HybridTerm(weight: 0.5, selector: .fisherInformation),
                    HybridTerm(weight: 0.5, selector: .birkhoffBeauty)
                ])
            }
        }
    }

    @Bindable var state: WizardState
    @State private var choice: SelectorChoice = .population
    @State private var oklabDeltaEMin: Double = 0.10
    @State private var bellPeakExp: Int = 5

    var body: some View {
        VStack(alignment: .leading, spacing: 16) {
            Text("Palette selector")
                .font(.headline)
            Text("Pick how the palette ranks candidate cells. Each option is grounded in a published method.")
                .font(.caption)
                .foregroundStyle(.secondary)

            ForEach(groupedByFamily, id: \.family) { group in
                VStack(alignment: .leading, spacing: 6) {
                    Text(group.family)
                        .font(.caption.bold())
                        .foregroundStyle(.secondary)
                    ForEach(group.options) { opt in
                        SelectorRow(
                            option: opt,
                            isSelected: choice == opt,
                            onTap: { commit(opt) }
                        )
                    }
                }
            }

            if choice == .oklabDeltaE {
                VStack(alignment: .leading, spacing: 4) {
                    Text("Minimum Oklab delta-E: \(String(format: "%.2f", oklabDeltaEMin))")
                        .font(.caption)
                    Slider(value: $oklabDeltaEMin, in: 0.02...0.40, step: 0.01)
                        .onChange(of: oklabDeltaEMin) { _, _ in commit(choice) }
                }
            }

            if choice == .dyadicBellEMD {
                VStack(alignment: .leading, spacing: 4) {
                    Text("Bell peakExp: \(bellPeakExp)")
                        .font(.caption)
                    Stepper("peakExp", value: $bellPeakExp, in: 2...8)
                        .labelsHidden()
                        .onChange(of: bellPeakExp) { _, _ in commit(choice) }
                }
            }

            Divider()
            VStack(alignment: .leading, spacing: 4) {
                Text("Budget (palette size): \(state.budget)")
                    .font(.caption)
                Slider(value: Binding(
                    get: { Double(state.budget) },
                    set: { state.setBudget(Int($0)) }
                ), in: 16...256, step: 1)
            }
        }
        .padding()
        .background(
            RoundedRectangle(cornerRadius: 12)
                .fill(Color.black.opacity(0.2))
        )
    }

    // MARK: - Helpers

    private struct Group: Identifiable {
        let family: String
        let options: [SelectorChoice]
        var id: String { family }
    }

    private var groupedByFamily: [Group] {
        let families = ["Information-theoretic", "Perceptual", "Aesthetic", "Combinator"]
        return families.map { f in
            Group(family: f,
                  options: SelectorChoice.allCases.filter { $0.family == f })
        }
    }

    private func commit(_ opt: SelectorChoice) {
        choice = opt
        state.setSelector(opt.selector(
            oklabDeltaEMin: oklabDeltaEMin,
            bellPeakExp: bellPeakExp
        ))
    }
}

private struct SelectorRow: View {
    let option: PaletteSelectorPickerView.SelectorChoice
    let isSelected: Bool
    let onTap: () -> Void

    var body: some View {
        Button(action: onTap) {
            HStack {
                Image(systemName: isSelected ? "largecircle.fill.circle" : "circle")
                Text(option.rawValue)
                    .font(.caption)
                    .multilineTextAlignment(.leading)
                Spacer()
            }
        }
        .buttonStyle(.plain)
        .foregroundStyle(isSelected ? Color.white : Color.white.opacity(0.75))
        .padding(.vertical, 2)
    }
}

# HannaH NN-ISP Rubric — Phase Plan

HannaH is the reference rubric for a NN-learnable, fully transparent DNG → 64³ GIF ISP. Two plain Bayer DNGs in, one animated GIF out, with calibration-normalized, 4-color-orthogonal data flowing through every stage.

## Guiding rules

- **No debayer in the ISP path.** Bayer channels stay at their native sites.
- **No Apple ISP.** Plain Bayer, no ProRAW.
- **No black-box NN.** Every stage is specified in Haskell and translated to Swift/Metal.
- **Only R, Gr, Gb, B are colors.** T is a frame index in [0, 63], not a palette axis.
- **Gr and Gb are independent** until the physically-required GIF palette-table write.
- **Calibration is active, not decorative.** Downstream stages see sensor-agnostic photon counts.
- **Palette selection is certainty-driven.** `1 / sigma^2` weights; well-measured cells outrank merely-populous ones.
- **2 → 64 frames is an inference, not a measurement.** The pipeline names its algorithm and widens sigma toward the middle.

## Phases 0–9

Unchanged from previous revisions; see git history. Phases 0–5, 7, 8 shipped; Phase 6 (Poisson MLE time estimator) deferred; Phase 9 (parity) in progress.

## Phase 10 — 4-color Bayer independence

**Done (spec). Pending (iOS).**

- `Hannah.Color` — `Color4 a = {R, Gr, Gb, B}` + `FrameIndex`. Color lives in 4D; frame index is orthogonal metadata.
- `Hannah.Tesseract5D.t5DToColor4` — lawful drop of the frame index.
- `Hannah.PaletteTesseract4Color` — 4^4 = 256-cell lattice over `Color4` with `Cell4Color` axis-encoded `(cR, cGr, cGb, cB)`.
- `Hannah.Pipeline.sampleColor4FromDNG` — Uncertain-tagged sampler; `BoxAverageTile`-equivalent spatial reduction (DNG → 64×64 grid).
- Theorem: **Bayer-Independence Theorem** (`Hannah.Laws.BayerIndependence`, 5 witnesses). R, Gr, Gb, B are orthogonal through every pipeline stage; the two green Bayer sites remain independent until GIF emission.

Legacy 4D path (`runPipeline` + `T4D`) still exists for iOS parity; will be retired when iOS migrates.

## Phase 11 — Calibration-active + certainty-weighted selection

**Done (spec). Pending (iOS).**

- `Hannah.Calibrate.calibrateFrame` — first-stage active calibration. Output in photons with propagated `Uncertain`.
- `CalibrationMode`: `CalibrateOff | CalibrateNormalize | CalibrateNormalizeCondition`.
- `cfgCalibrate` on `HannahConfig` (default `CalibrateOff` for byte compat; iOS flips to `CalibrateNormalize`).
- `cfgCertaintyWeighted` on `HannahConfig` — when `True`, palette uses `fitCertaintyWeightedCells` (inverse-variance weights) instead of `fitPopulationCells`.
- Theorem: **Calibration-Invariance Theorem** (`Hannah.Laws.CalibrationInvariance`, 6 witnesses). The pipeline is sensor-agnostic after Calibrate.
- Theorem: **Certainty-Monotone Theorem** (`Hannah.Laws.CertaintyMonotone`, 6 witnesses). Palette selection scales as `1 / sigma^2`; zero-sigma samples dominate; large-sigma samples vanish; equal-sigma case reduces to population count.

## Phase 12 — Frame inference (2 → 64) and feature bank

**Done (spec). Pending (iOS).**

- `Hannah.FrameInference` — `FrameInference = FINearestLerp | FIPoissonPath | FISpectralSynthesis`.
  - `FINearestLerp` — baseline linear interpolation.
  - `FIPoissonPath` — Brownian-bridge variance: `infVar = alpha*(1-alpha)*(sA+sB)^2`. Honest about middle-frame information deficit.
  - `FISpectralSynthesis` — bell-modulated cosine expansion (dyadic-bell amplitude envelope × Hann window) that preserves endpoints exactly and populates mid-frequencies of the temporal spectrum.
- `cfgFrameInference` on `HannahConfig`.
- `Hannah.Histogram` (`Histogram5` — five independent 1D marginals over R, Gr, Gb, B, T) and `Hannah.Frequency` (`Spectrum1D`, `Spectrum2D`, `FrequencyBank`) are first-class features, exposed via `PipelineColor4Features`.
- Theorem: **Frame-Inference Theorem** (`Hannah.Laws.FrameInference`, 12 witnesses). Endpoint preservation + sigma widening + nontrivial spectral shape + determinism; FFT supporting lemmas (DC = sum, Parseval, round-trip).

## Theorem modules — the new shape of the laws

Where earlier phases accumulated flat property files, Phase 10-12 laws are organized as **four named theorems** each with a module-level docstring that states the claim and lists the witnesses. The claim is load-bearing; the witnesses are how we test it.

| Theorem | Module | Witnesses |
|---------|--------|-----------|
| Bayer-Independence | `Hannah.Laws.BayerIndependence` | 8 |
| Calibration-Invariance | `Hannah.Laws.CalibrationInvariance` | 6 |
| Certainty-Monotone | `Hannah.Laws.CertaintyMonotone` | 6 |
| Frame-Inference | `Hannah.Laws.FrameInference` | 12 |
| Selector-Composability + Stage-Composition | `Hannah.Laws.PaletteSelector` | 8 |

Pre-existing law modules (Physics, Noise, Uncertainty, Bayer, Tesseract, Pyramid, Palette, Pipeline, Calibration, Oklab, PaletteTesseract, PaletteScheme, Channel, BinomialBeauty) are unchanged.

Total: **129 green laws**.

## Pipeline (DNG → GIF) — 7-stage reactive API

Exposed as `Hannah.Pipeline.Stages` with typed intermediate states per stage. `runAllStages` is byte-identical to `runPipelineColor4` (proven by `StageComposition` theorem).

```
Stage 1 CAPTURE   → Stage1Captured   (DngA, DngB, TwoCapturePreview — 4 per-channel grayscale thumbs per DNG)
Stage 2 CALIBRATE → Stage2Calibrated (CalibratedFrame x 2 in photons with Uncertain)
Stage 3 CROP      → Stage3Cropped    (center-square crop, even offsets; preserves CFA pattern)
Stage 4 SAMPLE    → Stage4Sampled    (Color4 (Uncertain) on 64x64 grid per endpoint)
Stage 5 FEATURES  → Stage5Features   (64 synthesized frames + Histogram5 + FrequencyBank)
Stage 6 PALETTE   → Stage6Palette    (PaletteSelector + top-k cells + per-cell scores)
Stage 7 EMIT      → Stage7Emitted    (GIF bytes)
```

iOS wizard implements **reactive downstream auto-recompute**: a user decision at stage N triggers recompute of N..7 and reuses cached 1..N-1. Each Stage* record carries enough state that the next stage runner is a pure function of it.

## Palette selection — research-grounded ADT

`Hannah.PaletteSelector` exposes six scorers + a weighted combinator. All score a length-256 `Double` vector over `Cell4Color`; `fitWithSelector` picks top-k.

| Family | Selector | Grounding |
|--------|----------|-----------|
| Information-theoretic | `PSPopulation` | Heckbert 1982 median-cut baseline |
| Information-theoretic | `PSFisherInformation` | Cramér-Rao, 1/σ² weighting |
| Information-theoretic | `PSMutualInformationTime` | Cover & Thomas 2006; discriminates cells that change across frames |
| Perceptual | `PSOklabDeltaE` | Ottosson 2020 Oklab; greedy minimum-distance spacing |
| Aesthetic | `PSBirkhoffBeauty` | Birkhoff 1933 M = O/C over cell-population histogram |
| Aesthetic | `PSDyadicBellEMD` | Quanta 2026-03-16; earth-mover's distance to dyadic bell target |
| Combinator | `PSHybrid [(weight, selector)]` | L1-normalized linear combination |

`PSHybrid` is proven to be a linear combiner: zero-weight entries have no effect, `PSHybrid [(1, X)]` equals `X`, and scores compose deterministically.

## Remaining work

- **iOS Layer 3** — `Sensor/Calibrate.swift`; wire Stage 2 into `Pipeline.swift`; fail loudly when bundle missing.
- **iOS Layer 4** — 7 wizard screens backed by `Hannah.Pipeline.Stages`; reactive auto-recompute on decision change; four-thumbnail preview view.
- **iOS Layer 5** — delete `BayerDebayer.swift`; `FrequencyPanel.swift` + `HistogramPanel.swift` for Stage 5; `PaletteSelectorPicker.swift` for Stage 6.
- **Spec follow-on** — `PSGamutHull` + `PSMacAdamJND` selectors (perceptual family completion); `PSHybrid` UI that lets users set weights via sliders; optional `SFrequencyBand` selector in `Hannah.PaletteScheme.Select` for the legacy 4D path.

## Plan document

Full design description: [plans/velvet-doodling-dusk.md](../../.claude/plans/velvet-doodling-dusk.md).

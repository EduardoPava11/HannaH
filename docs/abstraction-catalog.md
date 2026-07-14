# HannaH Abstraction Catalog — Librarian

Single-stop index of every abstraction in HannaH across the surviving layers. Entries are tight by design — one line per symbol with a pointer to the defining file. Deeper coverage lives in the thematic docs (`palette-scheme-dsl.md`, `ios-pipeline-tiers.md`).

Last updated: 2026-04-21 (post-DSL consolidation).

## Scope note

On 2026-04-21 the Haskell spec collapsed from five parallel palette tracks into a single consolidated path through `Hannah.PaletteScheme`. Seventeen orphan modules were deleted (see *Deleted during consolidation* below). The catalog below reflects the current state; don't assume older docs are accurate.

---

## Top-level index

| Layer | Module / File | Purpose |
|---|---|---|
| **Spec (Haskell)** | `Hannah.Pipeline` | DNG-to-GIF entry: `sampleDNG` + `runPipeline` |
| | `Hannah.PaletteScheme` | 7-layer palette-building DSL (ADT) |
| | `Hannah.PaletteScheme.*` | Interpreters: `Quantize`, `Select`, `Compose`, `Deviate`, `Pad`, `Snap`, `Bridge` |
| | `Hannah.PaletteTesseract` | 4⁴=256-cell lattice primitives (backend for `QTesseract`) |
| | `Hannah.Palette.AxisSplit` | Axis helpers (backend for `QAxisSplit`) |
| | `Hannah.Palette` | Dual-rep T4D+Oklab palette (GIF output type) |
| | `Hannah.Harmonic` | Walsh, Haar, `SHCone`, `BitLayout` (backend for `QWalsh`) |
| | `Hannah.Channel` | `SRGBRepresentable` / `RGBTRepresentable` typeclasses |
| | `Hannah.Oklab`, `Hannah.Tesseract` | Colour + 4D (R, G, B, T) carriers |
| | `Hannah.Pyramid` | 8-level S·K=4096 scale hierarchy |
| | `Hannah.Ring` | 4-frame live + 64-frame REC state machine |
| | `Hannah.GIF` | GIF89a encoder (global + per-frame local color tables) |
| | `Hannah.DNG` | DNG RAW file reader |
| | `Hannah.Bayer`, `Hannah.Time` | Sensor primitives |
| | `Hannah.Sensor.{Physics,Noise,Uncertainty,Anscombe}` | Physical sensor model |
| | `Hannah.BinomialBeauty`, `.BinomialEMD`, `.BirkhoffBinomial` | Beauty scorers (count-vector interface) |
| | `Hannah.Laws.*` | QuickCheck law suites (15 groups, ~75 properties) |
| **iOS Swift** | `HannaH/Camera/Ring.swift` | Unified 4-live + 64-capture ring; `RecState` |
| | `HannaH/Camera/CameraSessionState.swift` | Hardware session state enum |
| | `HannaH/Camera/CameraManager.swift` | AVCaptureSession owner |
| | `HannaH/App/{RingDriver,AppEnvironment,PipelinePump}.swift` | @Observable root + bridges |
| | `HannaH/Metal/{MetalContext,PyramidEngine,PreviewEngine,BoxVotesEngine,GroupFingerprintBuffer}.swift` | Metal pipeline scaffolding |
| | `HannaH/Views/*.swift` | SwiftUI UI (FrameStrip, RingIndicator, ShutterButton, etc.) |
| **iOS Metal** | `HannaH/Metal/Shaders/*.metal` | Oklab, Downsample, Dither, ColorDouble, Preview, Compose, Snap, BoxVotes |

---

## Layer 1 — Haskell spec (`hannah-spec`)

### `Hannah.PaletteScheme` (the DSL)

Canonical reference: `docs/palette-scheme-dsl.md`.

| Layer | ADT | Options |
|---|---|---|
| 1 | `Quantizer` | `QTesseract N` / `QAxisSplit AxisRule depth` / `QWalsh BitLayout` / `QOklabCubic N` |
| 2 | `Selector` | `SPopulation` / `SPresence` / `STemporalCoverage` / `SBirkhoffContribution` / `SDeltaESpread` |
| 3 | `Composition` | `CFlatGlobal k` / `CSpineDelta s d` / `CSpineDeltaDeviation s d b` |
| 4 | `DeviationRule` | `DNever` / `DCoverageBelow θ` / `DBirkhoffBelow θ` / `DAlways` |
| 5 | `Padding` | `PNone` / `PFromOtherFrames` / `PLatticeBFS` / `POklabNeighbors` |
| 6 | `Emission` | `EGlobalOnly` / `ESpineGlobalDeltasLocal` / `EAllLocal` |
| 7 | `SnapRule` | `GOklabNearest` / `GT4DEuclidean` / `GTesseractExact` |

Bundle type: `PaletteScheme { psQuantizer, psSpineSelector, psDeltaSelector, psComposition, psDeviation, psPadding, psEmission, psSnap }`. Baseline: `defaultScheme = QTesseract 4 / SPresence (spine) / SPopulation (delta) / CSpineDelta 192 64 / DNever / PFromOtherFrames / EGlobalOnly / GOklabNearest`.

Interpreter: `buildSchemePalette :: PaletteScheme -> Maybe (V.Vector Double) -> V.Vector (V.Vector (T4D Double)) -> SchemePalette`. The `Maybe (V.Vector Double)` is the target PMF (e.g. `modelPMF (DyadicBell 5)`) needed by beauty-driven layers.

### `Hannah.Pipeline`

| Symbol | Kind | Purpose |
|---|---|---|
| `HannahConfig` | data | `cfgEstimator`, `cfgLevel`, `cfgScheme`, `cfgWhiteLevelNorm` |
| `defaultConfig` | value | Ships `defaultScheme` + PoissonInterarrival + L6 |
| `runPipeline` | fn | DNG A + DNG B + Δt → GIF bytes. Dispatches on `psEmission`. |
| `sampleDNG` | fn | DNG → `V.Vector (T4D Double)` with per-pixel Poisson-MLE T |
| `interpolateFrames` | fn | Linear T4D interpolation between two S×S grids |

### `Hannah.Harmonic`

| Symbol | Kind | Purpose | Laws |
|---|---|---|---|
| `Origin` | data | `White | Black`, sRGB corner enum | H5, H8 |
| `SymmetricSplit v` | data | Haar pair `(center, detail)` | H4, H5 |
| `DyadicCode`, `BitLayout` | newtype/data | 8-bit index + `{origin, split, frame}` layout | H6, H7 |
| `walshForward` / `walshInverse` | fn | Natural-order Fast-WHT | H1, H2 |
| `haarForward` / `haarInverse` | fn | Multi-level discrete Haar | H3 |
| `SHCone`, `shProjectCone` | data / fn | Truncated SH cone (bands 0/1/2) | H8 |

### `Hannah.Channel`

| Symbol | Kind | Purpose | Laws |
|---|---|---|---|
| `Channel` | data | `R | G | B | T` | — |
| `SRGBRepresentable` | class | `toLinearRGB` / `fromLinearRGB` round-trip | Ch1–Ch3 |
| `RGBTRepresentable` | class | Adds `timeOf` / `setTime` | Ch4, Ch5 |
| `channelOf` | fn | Uniform channel accessor | Ch5 |

Instances: `LinRGB`, `SRGB8`, `Oklab`, `V3 Double`, `V4 Double`, `T4D Double` (last two also `RGBTRepresentable`).

### `Hannah.PaletteTesseract`

| Symbol | Kind | Purpose | Laws |
|---|---|---|---|
| `Tesseract4Cell` | newtype | 8-bit 4⁴=256 lattice index | T2, T3 |
| `quantize4` / `reconstruct4` | fn | T4D ↔ cell (idempotent) | T1 |
| `TesseractPalette` | newtype | Vector of occupied cells | T5, T7 |
| `fitTesseractCells` | fn | Top-k by population | T4, T6, T8 |
| `dilatePalette` | fn | Lattice-BFS pad w/ linear-sweep fallback | T9 |
| `CellSet` + ops | newtype | O(1) membership over 256 cells | — |

### `Hannah.Palette.AxisSplit`

| Symbol | Kind | Purpose |
|---|---|---|
| `Axis`, `AxisRule`, `allAxes` | data | 4-axis enum + rule dispatch |
| `projectAxis` | fn | Extract one axis coord from T4D |
| `axisVariance`, `axisBimodality`, `axisOklabLSpread` | fn | Per-axis scoring for `AxisRule` |

(The old `splitPalette` / `Palette4D` facade was removed during consolidation.)

### `Hannah.Palette` (GIF output type)

| Symbol | Kind | Purpose | Laws |
|---|---|---|---|
| `Palette` | data (hidden ctor) | Dual-rep: `paletteT4D` + `paletteOklab` | dual-rep |
| `mkPalette`, `mkPaletteList`, `singletonPalette` | fn | Smart constructors | sizes |
| `t4dToOklab` | fn | T4D → Oklab bridge | dual-rep |

### `Hannah.Ring`

| Symbol | Kind | Purpose |
|---|---|---|
| `RecState` | data | `Idle | Armed | Recording Int Int | Done` |
| `RingBuffer f` | data | 4-live + 64-capture, polymorphic payload |
| `emptyRing`, `armREC`, `stepLive` | fn | Build / transition |
| `atGroupBoundary`, `isRecording`, `isDone` | fn | Predicates |

### `Hannah.GIF`

| Symbol | Kind | Purpose |
|---|---|---|
| `encodeAnimatedGif` | fn | One global palette + Pixel8 frames (`EGlobalOnly`) |
| `encodeAnimatedGifPerFrame` | fn | Per-frame palettes via JuicyPixels local color tables (`ESpineGlobalDeltasLocal`, `EAllLocal`) |
| `paletteRGB` | fn | `Palette` → `Image PixelRGB8` (256-entry color table) |
| `framesAsPixel8` | fn | `[V.Vector Int]` → `[Image Word8]` |
| `deriveDelaysCs` | fn | Split total duration across K frames |

### Beauty scorers

| Module | Symbol | Kind | Purpose |
|---|---|---|---|
| `Hannah.BinomialBeauty` | `DyadicBell`, `FingerprintBinomial`, `modelPMF`, `dyadicShape`, `normalize` | — | Target PMFs |
| `Hannah.BinomialEMD` | `emd1D`, `maxEmd`, `beautyEMDFromCounts`, `orderScoreFromCounts` | fn | 1D EMD + Birkhoff Order |
| `Hannah.BirkhoffBinomial` | `orderBFromCounts`, `complexityBFromCounts`, `birkhoffBFromCounts`, `shannonEntropyNorm` | fn | Birkhoff M = O/C |

All three take `V.Vector Int` count vectors (one integer per palette index) — no dependency on the former `Fingerprint` type.

### Sensor + DNG

| Module | Purpose |
|---|---|
| `Hannah.DNG` | DNG RAW reader |
| `Hannah.Bayer` | Bayer `Quad` types |
| `Hannah.Sensor.Physics` | `Channel` (Bayer position), wavelength, photon energy, Heisenberg floor |
| `Hannah.Sensor.Uncertainty` | `Uncertain Double`, `weightedMeanU` |
| `Hannah.Sensor.Noise` | `NoiseProfile`, read/shot noise |
| `Hannah.Sensor.Anscombe` | Anscombe variance-stabilising transform |
| `Hannah.Time` | `TimeEstimator`, `estimateT` (Poisson-MLE, effective-integration, Heisenberg floor) |

### Law index (15 groups, ~75 properties)

| Group | Coverage |
|---|---|
| `Physics`, `Noise`, `Uncertainty` | Sensor-model invariants |
| `Bayer`, `Oklab`, `Tesseract` | Colour + 4D projection round-trips |
| `Pyramid` | S·K=4096 conservation |
| `Palette` | Dual-rep consistency |
| `Pipeline` | Delay derivation, sum invariants |
| `Channel` | Ch1–Ch5 round-trips + time independence |
| `BinomialBeauty` | Dyadic bell palindromes, EMD, score-in-range |
| `PaletteTesseract` | T1–T9 (quantizer, fitter, dilation) |
| `PaletteScheme` | Q1–Q3, S1–S3, C1–C4, D1–D3 (Cartesian over all layer combinations via `Gen PaletteScheme`) |

---

## Layer 2 — iOS Swift (`HannaH/`)

### `HannaH/Camera/`

| Symbol | Kind | Purpose |
|---|---|---|
| `CameraManager` | actor | Owns AVCaptureSession; publishes `CameraSessionState`; feeds `RingDriver` |
| `CameraSessionState` | enum | `.idle / .configuring / .running / .interrupted / .unauthorized / .failed` |
| `CameraConfig`, `CaptureTarget` | enum | `rearRGB | frontRGBD`; side=1024, fps=20, ringSize=64 |
| `Ring<F>` | actor | Unified 4-live + 64-capture; port of `Hannah.Ring` |
| `RecState`, `RingStepEvent` | enum / struct | Capture state machine + transition edges |
| `CaptureSnapshot`, `SendableFrame` | struct | Immutable 64-frame bundle + CVPixelBuffer wrapper |

### `HannaH/Metal/`

| Symbol | Purpose |
|---|---|
| `MetalContext` | Device, queue, library, `CVMetalTextureCache` |
| `PreviewEngine` | NV12 → sRGB render pipeline |
| `PyramidEngine` | 7-level pyramid + palette-assign chain (iOS live preview) |
| `GroupFingerprintBuffer` | 1 KB `MTLBuffer`, 4 × 16×16 fingerprints |
| `BoxVotesEngine` | SHCone per-origin compute dispatcher |

### `HannaH/App/`

| Symbol | Purpose |
|---|---|
| `HannaHApp` | SwiftUI `@main` entry |
| `AppEnvironment` | `@Observable @MainActor` root: metal, session, ring driver, pump |
| `RingDriver` | `@Observable @MainActor` bridge over `Ring<SendableFrame>` |
| `PipelinePump` | Per-frame pyramid + group-boundary BoxVotes (driven by `RingDriver.onStep`) |

### `HannaH/Views/`

| File | Purpose |
|---|---|
| `ContentView.swift` | Root view |
| `FrameStrip.swift` | 4 live thumbnails (from `RingDriver.liveWindow`) |
| `RingIndicator.swift` | 4-chip phase display + `RecState.label` |
| `ShutterButton.swift` | Tint/fill/label driven by `RecState` |
| `SessionStateBanner.swift` | Top banner when `CameraSessionState` is not `.running` |
| `CameraConfigPicker.swift`, `OverlayToggles.swift`, `CaptureControls.swift` | Configuration chrome |
| `PyramidCanvas.swift`, `ScoresHUD.swift`, `PaletteRibbon.swift`, `FingerprintOverlay.swift`, `CameraPreview.swift` | HUD + MTKView wrapper |

---

## Deleted during consolidation (2026-04-21)

Seventeen modules removed in the PaletteScheme DSL sweep. Listed here so old references in external docs / commit history are resolvable:

- `Hannah.Fingerprint`, `Hannah.FingerprintHistogram` — Oklab-3D fingerprint extraction (orphan)
- `Hannah.Compose` — Laplacian-style pyramid composition (orphan)
- `Hannah.ColorDouble`, `.ColorDouble.Coproduct/.KMeans/.PCA` — only used by Fingerprint
- `Hannah.Bayer.Dither` — only used by Fingerprint/Pyramid.Camera
- `Hannah.Pyramid.Camera`, `Hannah.Reconstruct` — unfinished sketches
- `Hannah.PaletteSpine` — replaced by `PaletteScheme`
- `Hannah.PaletteJourney`, `.Types/.Split/.Cone` — parallel architecture (revisit if needed)
- `Hannah.MapElitesBinomial` — unused search
- `Hannah.Laws.{Fingerprint, ColorDouble, BayerDither, PyramidCamera, PaletteSpine, PaletteJourney, AxisSplit}` — corresponding law files

Slimmed (not deleted):

- `Hannah.Palette` — k-means helpers removed; dual-rep kept
- `Hannah.Palette.AxisSplit` — `splitPalette` + `Palette4D` removed; axis helpers kept
- `Hannah.BinomialEMD`, `.BirkhoffBinomial` — take `V.Vector Int` directly (no more `Fingerprint` dep)
- `Hannah.Pipeline.HannahConfig` — dropped `cfgPalette`, `cfgDebayer`, `cfgKMeansIter`; added `cfgScheme`

## How to regenerate this catalog

1. `cabal build hannah-spec` — verify exposed-modules list matches this doc.
2. `ls hannah-spec/src/Hannah/` (recursive) — every file should appear in one of the Layer 1 tables.
3. `cabal test` — all 15 law groups green.
4. `cabal run hannah-spec-run -- fixtures/dng/a.dng fixtures/dng/b.dng --delta 0.20 -o /tmp/out.gif` — end-to-end smoke.

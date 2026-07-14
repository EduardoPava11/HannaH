# HannaH Palette Scheme — a DSL for RGBT-balanced palettes

## Thesis (what I heard)

1. R, G, B, T each get first-class treatment. We weave, we don't collapse.
2. Tesseract 4⁴ = 256 is a good *example* of a quantizer — but not the only one the spec should offer.
3. Hierarchy matters: **global palette ∪ per-group delta ∪ per-frame deviation-when-needed**.
4. The spec must be *general* (user picks HOW) but *rigorous* (laws prove quality).
5. Haskell is the right scheme because palette-building is a composable DSL, not a single algorithm.

The orphan audit found that Track 1 (`runPipeline` + 4D kmeans) is the only end-to-end path today, and it violates `feedback_hannah_4d_no_collapse`. Tracks 2–5 are unwired sketches. The goal: turn the DSL below into the **one canonical path**, with `PaletteScheme` configured by the user.

---

## The seven layers of palette-building

### Layer A — **Quantizer**: R, G, B, T ↦ discrete cell (or bag of cells)

| Tag | Algorithm | 4D-clean? | Adaptive? |
|---|---|---|---|
| `QTesseract N` | Nᴺ uniform lattice (e.g. `QTesseract 4 = 256`) | ✅ | ❌ |
| `QAxisSplit rule depth` | recursive median splits (from `Hannah.Palette.AxisSplit`; uses `AxisRule`) | ✅ | ✅ |
| `QWalsh layout` | bit-slice via `BitLayout` (already in `SpineStrategy`) | partial | ❌ |
| `QOklabCubic N` | Nᴺ lattice in Oklab-3D (deliberately drops T; escape hatch) | ❌ | ❌ |

### Layer B — **Selector**: which k cells make the palette?

Given a quantized histogram (cells + per-frame counts), pick k cells.

| Tag | Criterion | Rewards |
|---|---|---|
| `SPopulation` | total point-count across frames | dense, possibly-ephemeral colors |
| `SPresence` | number of frames cell is non-empty | *persistent* colors (what the user probably means by "spine") |
| `STemporalCoverage` | `max(frameIdx) − min(frameIdx) + 1` for each cell | colors that span time |
| `SBirkhoffContribution` | greedy: each pick maximizes Birkhoff M against target PMF | beauty-first |
| `SDeltaESpread` | greedy: each pick maximizes min-pairwise Oklab distance | visual variety |

Both spine and delta need their own selector (often different).

### Layer C — **Composition**: how spine/delta/deviation nest

| Tag | Structure | Storage |
|---|---|---|
| `CFlatGlobal k` | one global palette of k cells | `Palette` |
| `CSpineDelta sSize dSize` | spine(s) + 16 per-group deltas(d), s+d ≤ 256 | `GlobalPalette` |
| `CSpineDeltaDeviation sSize dSize devBudget` | `CSpineDelta` + per-frame deviation (up to `devBudget` extra cells on any frame that needs them) | new `GlobalPalette + PerFrameDeviation` |
| `CNestedDyadic` | recursive 4-frame sub-groups (future work) | — |

### Layer D — **Deviation trigger**: WHEN does a frame pull its own cells?

Only meaningful under `CSpineDeltaDeviation`.

| Tag | Rule | Intuition |
|---|---|---|
| `DNever` | never deviate; frame palette = spine ∪ delta[g] | same as `CSpineDelta` |
| `DCoverageBelow θ` | deviate if fraction of frame pixels with `nearestOklabDistance > θ` exceeds some quota | "some pixels can't be faithfully drawn" |
| `DBirkhoffBelow θ` | deviate if frame's Birkhoff M drops below θ | "this frame breaks the beauty curve" |
| `DAlways` | every frame gets its own deviation slot | max per-frame expression |

### Layer E — **Padding**: what if < k cells are occupied?

| Tag | Behavior | Trade-off |
|---|---|---|
| `PNone` | palette shrinks honestly; GIF89a gets a smaller local color table | correct but uneven |
| `PFromOtherFrames` | borrow cells from other groups' unfitted cells | still real data, preserves 4D purity |
| `PLatticeBFS` | synthetic lattice neighbors (my current default) | full palette but *dead slots* (image never had those colors) |
| `POklabNeighbors` | synthetic perceptually-close cells | full palette, perceptually plausible, still synthetic |

### Layer F — **Emission**: GIF89a global vs local color tables

| Tag | Encoder | Fits which Compositions? |
|---|---|---|
| `EGlobalOnly` | current `encodeAnimatedGif`; one palette for all frames | `CFlatGlobal` only |
| `ESpineGlobalDeltasLocal` | spine as GIF global table; deltas as per-frame local tables | `CSpineDelta`, `CSpineDeltaDeviation` |
| `EAllLocal` | no global; every frame has its own table | `CSpineDeltaDeviation` with `DAlways` |

### Layer G — **Snap rule**: pixel plane ↦ palette-index plane

| Tag | Distance metric | Axis-aligned? |
|---|---|---|
| `GOklabNearest` | Oklab-3D Euclidean (T ignored during snap) | ❌ in 4D sense |
| `GT4DEuclidean` | 4D Euclidean (`dist4`) | ❌ (axis-coupling) |
| `GTesseractExact` | snap each pixel to its own quantized cell (no distance at all) | ✅ |

---

## The `PaletteScheme` type (proposed)

```haskell
data PaletteScheme = PaletteScheme
  { psQuantizer      :: Quantizer
  , psSpineSelector  :: Selector
  , psDeltaSelector  :: Selector
  , psComposition    :: Composition
  , psDeviation      :: DeviationRule
  , psPadding        :: Padding
  , psEmission       :: Emission
  , psSnap           :: SnapRule
  }

defaultScheme :: PaletteScheme
-- To be decided in Step 0.
```

**Every layer is independently replaceable** (per `feedback_hannah_enumerate_options`). The interpreter is the only place the layers interact.

```haskell
buildSchemePalette
  :: PaletteScheme
  -> V.Vector (V.Vector (T4D Double))     -- per-frame T4D bags
  -> (GlobalPalette, V.Vector Deviation)  -- + per-frame deviations
```

---

## Execution order (9 steps, smallest to biggest)

| # | Step | Files | ~LOC |
|---|---|---|---|
| **0** | `PaletteScheme` ADT + smart constructor + `defaultScheme`. No algorithms yet. Typechecks only. | new `Hannah.PaletteScheme`, edit `PaletteSpine` | 100 |
| 1 | Quantizer layer: wire `QTesseract 4` (my `PaletteTesseract`) and `QAxisSplit RoundRobin 8` (existing `Palette.AxisSplit`) as the two initial options | `Hannah.PaletteScheme.Quantize` | 80 |
| 2 | Selector layer: `SPopulation` + `SPresence` + one more (user picks which) | `Hannah.PaletteScheme.Select` | 120 |
| 3 | Composition layer: `CFlatGlobal` + `CSpineDelta` (no deviation yet) | `Hannah.PaletteScheme.Compose` | 150 |
| 4 | Laws: one property per layer × option, verifying 4D preservation + size bounds + determinism | `Hannah.Laws.PaletteScheme` | 250 |
| 5 | Snap rules G1 (OklabNearest) + G3 (TesseractExact). Retire `assignNearest` from Compose in favor of pluggable snap | `Hannah.PaletteScheme.Snap`, edit `Compose` | 80 |
| 6 | Wire into `runPipeline`: replace `Hannah.Palette.kmeans` call with `buildSchemePalette defaultScheme`. Produces real GIFs on `fixtures/dng/a.dng + b.dng` | `Hannah.Pipeline` | 40 diff |
| 7 | Deviation layer: `DNever` + `DCoverageBelow` | `Hannah.PaletteScheme.Deviate` | 120 |
| 8 | Padding layer: `PNone` + `PFromOtherFrames`. Retire `PLatticeBFS` as default; keep as escape hatch | edit `PaletteTesseract` + new module | 80 |
| 9 | Emission layer: `ESpineGlobalDeltasLocal` — extends GIF encoder with per-frame local color tables. Unblocks real spine+delta rendering | `Hannah.GIF` | 200 |

After Step 6 we have a 4D-clean end-to-end GIF pipeline with real output. Steps 7–9 add the richer per-frame deviation the user asked for. iOS translation comes after Step 9 lands.

---

## Open questions (before Step 0)

1. **Defaults.** For the initial `defaultScheme`: which option per layer? My proposal: `QTesseract 4`, `SPresence` (spine), `SPopulation` (delta), `CSpineDelta 192 64`, `DNever`, `PFromOtherFrames`, `EGlobalOnly` (until Step 9), `GOklabNearest`. This gives a 4D-clean production path with known-behavior defaults.

2. **Deviation semantics.** "Some frame should deviate if needed" — trigger rule (D1–D4 above)?

3. **Retire `Hannah.Palette.kmeans`?** It's the 4D-Euclidean violator. Once Step 6 lands, does it stay as a legacy reference or get deleted?

4. **Step order commitment.** Do Steps 0–6 (working 4D-clean GIF) first, then 7–9 (deviation + local tables)? Or interleave?

5. **Interpretation of the laws.** Should every combination of layer choices be *law-checked* (Cartesian product = hundreds of tests), or only a chosen subset (the default path + a handful of alternatives)?

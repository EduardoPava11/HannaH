-- | Interpreter for Layer 3 of 'Hannah.PaletteScheme.PaletteScheme':
-- drive the Quantizer and Selector interpreters, apply the chosen
-- 'Composition', optionally 'Padding', and produce a 'SchemePalette'
-- (the tagged output the Emission layer consumes).
--
-- Deviation (Layer 4) is deferred to Step 7 (always 'DNever' here).
-- Emission (Layer 6) and Snap (Layer 7) are unaffected by this step.
module Hannah.PaletteScheme.Compose
  ( SchemePalette (..)
  , buildSchemePalette
  , frameHistogram
  , cellOklabMap
  ) where

import qualified Data.Vector as V

import Hannah.Oklab (LinRGB (..), Oklab, linearToOklab)
import Hannah.PaletteScheme
import Hannah.PaletteScheme.Deviate (runDeviation)
import Hannah.PaletteScheme.Pad (padTo)
import Hannah.PaletteScheme.Quantize
  ( QuantizerState (..), fitQuantizer )
import Hannah.PaletteScheme.Select
  ( SelectorContext (..), mkSelectorContext, runSelector )
import Hannah.Tesseract (T4D (..))

-- | Scheme-built palette. Carries the quantizer state (so downstream
-- layers can re-classify samples) plus the selected cells for spine
-- + each group-delta + each per-frame deviation (empty until Step 7).
data SchemePalette = SchemePalette
  { spScheme         :: !PaletteScheme
  , spQuantizer      :: !QuantizerState
  , spCellOklab      :: !(V.Vector Oklab)            -- length = qsCardinality
  , spGlobalCells    :: !(V.Vector Int)               -- spine (CSpineDelta*) or flat palette (CFlatGlobal)
  , spGroupCells     :: !(V.Vector (V.Vector Int))    -- one per 4-frame group; empty under CFlatGlobal
  , spFrameDeviation :: !(V.Vector (V.Vector Int))    -- per-frame extra cells (empty under DNever)
  , spTotalFrames    :: !Int
  }

-- | Map every cell to its Oklab representative (derived from the
-- quantizer's reconstruct).
cellOklabMap :: QuantizerState -> V.Vector Oklab
cellOklabMap qs =
  V.generate (qsCardinality qs) $ \i ->
    let T4D r g b _t = qsReconstruct qs i
        lin = LinRGB (srgbD (clamp01 r))
                     (srgbD (clamp01 g))
                     (srgbD (clamp01 b))
    in linearToOklab lin
  where
    clamp01 = max 0 . min 1
    srgbD x
      | x <= 0.04045 = x / 12.92
      | otherwise    = ((x + 0.055) / 1.055) ** 2.4

-- | Classify every sample of every frame against the quantizer and
-- bucket into a per-frame per-cell count histogram.
frameHistogram
  :: QuantizerState
  -> V.Vector (V.Vector (T4D Double))
  -> V.Vector (V.Vector Int)
frameHistogram qs perFrame =
  let card = qsCardinality qs
      classify = qsClassify qs
  in V.map
       (\frame ->
          V.accum (+) (V.replicate card 0)
            [ (classify p, 1) | p <- V.toList frame ])
       perFrame

-- | The main interpreter. Wires Layer 1 (quantize), Layer 2 (select
-- spine + per-group deltas), Layer 3 (compose), and Layer 5 (pad).
buildSchemePalette
  :: PaletteScheme
  -> Maybe (V.Vector Double)              -- ^ target PMF (required by SBirkhoffContribution)
  -> V.Vector (V.Vector (T4D Double))     -- ^ per-frame T4D samples
  -> SchemePalette
buildSchemePalette scheme tgt perFrame =
  let allSamples = V.concat (V.toList perFrame)
      qs         = fitQuantizer (psQuantizer scheme) allSamples
      okMap      = cellOklabMap qs
      histo      = frameHistogram qs perFrame
      ctxGlobal  = mkSelectorContext histo okMap tgt
      totalFrames = V.length perFrame
  in case psComposition scheme of
       CFlatGlobal k ->
         let cells = runSelector (psSpineSelector scheme) k ctxGlobal
             padded = padTo (psPadding scheme) k ctxGlobal okMap V.empty cells
         in SchemePalette scheme qs okMap padded V.empty V.empty totalFrames

       CSpineDelta sSize dSize ->
         let spine = runSelector (psSpineSelector scheme) sSize ctxGlobal
             spinePadded = padTo (psPadding scheme) sSize ctxGlobal okMap V.empty spine
             groups = buildGroups scheme ctxGlobal okMap spinePadded histo totalFrames dSize
         in SchemePalette scheme qs okMap spinePadded groups V.empty totalFrames

       CSpineDeltaDeviation sSize dSize devBudget ->
         let spine = runSelector (psSpineSelector scheme) sSize ctxGlobal
             spinePadded = padTo (psPadding scheme) sSize ctxGlobal okMap V.empty spine
             groups = buildGroups scheme ctxGlobal okMap spinePadded histo totalFrames dSize
             -- Per-frame deviation pass: each frame checks the
             -- 'DeviationRule' against its own count vector and
             -- pulls up to devBudget extra cells if triggered.
             deviations =
               V.generate totalFrames $ \i ->
                 let g = i `div` 4
                     groupDelta =
                       if g < V.length groups
                         then groups V.! g
                         else V.empty
                     frameHisto = histo V.! i
                 in runDeviation
                      scheme devBudget i tgt
                      spinePadded groupDelta frameHisto okMap
         in SchemePalette scheme qs okMap spinePadded groups deviations totalFrames

-- | Build the per-group delta palettes. The spine is masked out of
-- each group's histogram before selecting.
buildGroups
  :: PaletteScheme
  -> SelectorContext
  -> V.Vector Oklab
  -> V.Vector Int                 -- ^ spine cells
  -> V.Vector (V.Vector Int)      -- ^ per-frame histogram
  -> Int                          -- ^ total frames
  -> Int                          -- ^ deltaSize
  -> V.Vector (V.Vector Int)
buildGroups scheme ctxGlobal okMap spine histo totalFrames dSize =
  let spineSet = V.toList spine
      nGroups = totalFrames `div` 4
      mkGroup g =
        let groupHisto = V.slice (4 * g) 4 histo
            maskedHisto =
              V.map
                (\row ->
                   V.imap (\i n -> if i `elem` spineSet then 0 else n) row)
                groupHisto
            maskedCtx =
              mkSelectorContext maskedHisto okMap (scTargetPmf ctxGlobal)
            picked = runSelector (psDeltaSelector scheme) dSize maskedCtx
        in padTo (psPadding scheme) dSize maskedCtx okMap spine picked
  in V.generate nGroups mkGroup

-- Padding moved to 'Hannah.PaletteScheme.Pad' during Step 8 of
-- the DSL rollout; 'padTo' is imported above and used verbatim.

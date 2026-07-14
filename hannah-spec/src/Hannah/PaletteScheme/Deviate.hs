-- | Interpreter for Layer 4 of 'Hannah.PaletteScheme.PaletteScheme':
-- decide, per frame, whether to pull extra cells into the frame's
-- palette and pick them if so.
--
-- Deviation is only meaningful under @CSpineDeltaDeviation s d b@
-- (budget @b@ extra cells per frame). Other compositions ignore the
-- 'DeviationRule' and produce an empty deviation vector.
--
-- Rules:
--
-- * 'DNever'          - always empty.
-- * 'DCoverageBelow t'- trigger when more than half of the frame's
--   pixels have nearest-effective-palette Oklab distance > t.
-- * 'DBirkhoffBelow t'- trigger when the frame's Birkhoff @M@
--   against the target PMF drops below t. (Requires a target PMF;
--   rule is a no-op when the caller supplies 'Nothing'.)
-- * 'DAlways'         - every frame gets the full deviation slot.
module Hannah.PaletteScheme.Deviate
  ( runDeviation
  , frameBirkhoffM
  , frameCoverageRatio
  ) where

import qualified Data.Vector as V

import Hannah.BinomialBeauty    (DyadicBell (..), modelPMF)
import Hannah.BinomialEMD       (emd1D, maxEmd)
import Hannah.BirkhoffBinomial  (complexityBFromCounts)
import Hannah.Oklab             (Oklab)
import Hannah.PaletteScheme
import Hannah.PaletteScheme.Select
  ( mkSelectorContext, runSelector )

-- | Compute the deviation cells for one frame, respecting its
-- current spine and group-delta. Never returns cells already in
-- @spine@ or @groupDelta@, and never more than @devBudget@ cells.
runDeviation
  :: PaletteScheme
  -> Int                         -- ^ devBudget
  -> Int                         -- ^ frame index (for logging / rule use)
  -> Maybe (V.Vector Double)     -- ^ target PMF; required by DBirkhoffBelow
  -> V.Vector Int                -- ^ spine cells
  -> V.Vector Int                -- ^ group delta cells
  -> V.Vector Int                -- ^ full frame cell histogram (length = qs cardinality)
  -> V.Vector Oklab              -- ^ cell -> Oklab
  -> V.Vector Int                -- ^ deviation cells (length <= devBudget)
runDeviation scheme devBudget _frameIdx targetPmf spine groupDelta frameHisto okMap
  | devBudget <= 0 = V.empty
  | otherwise =
      let rule = psDeviation scheme
          fire = shouldDeviate rule scheme targetPmf spine groupDelta frameHisto okMap
      in if not fire
           then V.empty
           else pickDeviationCells scheme devBudget spine groupDelta frameHisto okMap targetPmf

-- ---------------------------------------------------------------------
-- Trigger
-- ---------------------------------------------------------------------

shouldDeviate
  :: DeviationRule
  -> PaletteScheme
  -> Maybe (V.Vector Double)
  -> V.Vector Int                -- ^ spine
  -> V.Vector Int                -- ^ delta
  -> V.Vector Int                -- ^ frame histogram
  -> V.Vector Oklab
  -> Bool
shouldDeviate rule _scheme tgt spine delta frameHisto okMap = case rule of
  DNever               -> False
  DAlways              -> True
  DBirkhoffBelow theta ->
    case tgt of
      Nothing       -> False   -- no target => can't compute M
      Just targetPmf ->
        frameBirkhoffM targetPmf spine delta frameHisto < theta
  DCoverageBelow theta ->
    frameCoverageRatio theta spine delta frameHisto okMap < 0.5

-- | Birkhoff @M = O / C@ of a frame against a target PMF, computed
-- over the frame's effective-palette count vector (spine ++ delta).
--
-- Cells whose count in this frame is zero still appear in the
-- vector (as zero) -- they are valid entries in the palette that
-- simply didn't get used this frame.
frameBirkhoffM
  :: V.Vector Double             -- ^ target PMF
  -> V.Vector Int                -- ^ spine cells
  -> V.Vector Int                -- ^ delta cells
  -> V.Vector Int                -- ^ frame histogram (length = qs cardinality)
  -> Double
frameBirkhoffM targetPmf spine delta frameHisto =
  let effCells = spine V.++ delta
      counts   = V.map (frameHisto V.!) effCells
      c        = complexityBFromCounts counts
      -- Observed PMF, rebinned to the target length.
      totalCt  = fromIntegral (V.sum counts) :: Double
      obsPMF   =
        if totalCt <= 0
          then V.replicate (V.length targetPmf) 0
          else let rebinned = rebin (V.length targetPmf) counts
                   s = V.sum rebinned
               in if s <= 0
                    then V.replicate (V.length targetPmf) 0
                    else V.map (/ s) rebinned
      mxEmd = maxEmd (V.length targetPmf)
      o     = if mxEmd <= 0 then 0 else max 0 (1 - emd1D obsPMF targetPmf / mxEmd)
  in o / max c 1e-6

-- | Rebin an integer vector to a target length while preserving mass
-- (as 'Double'). Same idea as 'rebinToLength' in 'Hannah.BinomialEMD'
-- but on plain counts (not count-of-count histograms).
rebin :: Int -> V.Vector Int -> V.Vector Double
rebin n src
  | n <= 0            = V.empty
  | V.null src        = V.replicate n 0
  | V.length src == n = V.map fromIntegral src
  | otherwise =
      let m = V.length src
          s = V.map fromIntegral src
          step i =
            let lo = fromIntegral (i * m)     / fromIntegral n
                hi = fromIntegral ((i + 1) * m) / fromIntegral n
                jl = floor lo :: Int
                jh = min (m - 1) (floor hi :: Int)
            in if jl == jh
                 then (hi - lo) * (s V.! jl)
                 else
                   let first = (fromIntegral (jl + 1) - lo) * (s V.! jl)
                       mid   = if jh > jl + 1
                                 then V.sum (V.slice (jl + 1) (jh - jl - 1) s)
                                 else 0
                       lastT = (hi - fromIntegral jh) * (s V.! jh)
                   in first + mid + lastT
      in V.generate n step

-- | Fraction of the frame's pixels whose quantized cell is not in
-- the effective palette. When this exceeds 0.5 the frame is a
-- candidate for deviation under 'DCoverageBelow'.
--
-- Uses cell-membership (not Oklab-nearest distance) because the
-- quantizer is the authoritative 4D classifier; a pixel whose cell
-- is in the palette is "covered" regardless of its Oklab position.
-- The @theta@ parameter is currently ignored -- reserved for a
-- future Oklab-distance variant.
frameCoverageRatio
  :: Double                      -- ^ theta (reserved)
  -> V.Vector Int                -- ^ spine
  -> V.Vector Int                -- ^ delta
  -> V.Vector Int                -- ^ frame histogram
  -> V.Vector Oklab              -- ^ cell -> Oklab (reserved)
  -> Double
frameCoverageRatio _theta spine delta frameHisto _okMap =
  let effSet = spine V.++ delta
      isIn c = V.elem c effSet
      total = fromIntegral (V.sum frameHisto) :: Double
      inPal = V.ifoldr
                (\i n acc -> if isIn i then acc + fromIntegral n else acc)
                (0 :: Double)
                frameHisto
  in if total <= 0
       then 1.0  -- zero-pixel frame: no coverage; treat as "not covered"
       else 1.0 - inPal / total

-- ---------------------------------------------------------------------
-- Cell picking
-- ---------------------------------------------------------------------

-- | Pick deviation cells using the frame's OWN histogram, masked
-- against spine + group-delta. Uses the scheme's delta selector so
-- the same ordering criterion applies.
pickDeviationCells
  :: PaletteScheme
  -> Int                         -- ^ budget
  -> V.Vector Int                -- ^ spine
  -> V.Vector Int                -- ^ delta
  -> V.Vector Int                -- ^ frame histogram
  -> V.Vector Oklab              -- ^ cell -> Oklab
  -> Maybe (V.Vector Double)     -- ^ target PMF (for SBirkhoffContribution)
  -> V.Vector Int
pickDeviationCells scheme budget spine delta frameHisto okMap tgt =
  let taken = V.toList (spine V.++ delta)
      maskedHisto =
        V.imap (\i n -> if i `elem` taken then 0 else n) frameHisto
      -- SelectorContext expects per-frame histograms; we wrap the
      -- single frame as a 1-row matrix.
      ctx = mkSelectorContext (V.singleton maskedHisto) okMap tgt
  in runSelector (psDeltaSelector scheme) budget ctx

-- | Default target PMF for deviation rules that need one (e.g.
-- 'DBirkhoffBelow'). Callers of 'buildSchemePalette' can override
-- by passing their own 'Maybe (V.Vector Double)'; this is just
-- a convenient top-level definition for tests.
--
-- Currently unused inside the deviation module itself -- callers
-- decide the target -- but exported for the Pipeline module to
-- use as a default.
_defaultDeviationTarget :: V.Vector Double
_defaultDeviationTarget = modelPMF (DyadicBell 5)

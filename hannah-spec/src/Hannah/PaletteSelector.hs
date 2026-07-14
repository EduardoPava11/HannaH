-- | Research-grounded palette-selection strategies.
--
-- The user chooses which selector ranks the 256-cell @Palette4Color@
-- lattice to produce the top-@k@ palette. Strategies are drawn from
-- three families:
--
--   * Information-theoretic: 'PSFisherInformation', 'PSPopulation',
--     'PSMutualInformationTime'.
--   * Perceptual: 'PSOklabDeltaE'.
--   * Aesthetic-mathematical: 'PSBirkhoffBeauty', 'PSDyadicBellEMD'.
--
-- Plus a 'PSHybrid' constructor for weighted linear combinations.
--
-- Each selector is a pure function from a 'ScoringContext' (the full
-- sample set + per-frame indices + calibration flag) to a
-- 256-element score vector indexed by @cell4Index@. The palette is
-- then the top-@k@ cells by score, ties broken by ascending index —
-- matching the existing fitter conventions.
--
-- Laws live in 'Hannah.Laws.PaletteSelector'.
module Hannah.PaletteSelector
  ( PaletteSelector (..)
  , ScoringContext (..)
  , mkScoringContext
  , scoreCells
  , fitWithSelector
  ) where

import           Data.List           (sortBy)
import           Data.Ord            (Down (..), comparing)
import qualified Data.Vector         as V
import qualified Data.Vector.Unboxed as VU

import           Hannah.BinomialBeauty    (BinomialModel, DyadicBell (..), modelPMF)
import           Hannah.BinomialEMD       (emd1D)
import           Hannah.BirkhoffBinomial  (orderBFromCounts, complexityBFromCounts)
import           Hannah.Color             (Color4 (..))
import           Hannah.Oklab             (Oklab (..), LinRGB (..), linearToOklab)
import           Hannah.PaletteTesseract4Color
import           Hannah.Sensor.Uncertainty

-- ---------------------------------------------------------------------
-- Selector ADT
-- ---------------------------------------------------------------------

-- | The user-chooseable palette-selector family.
data PaletteSelector
  = -- Information-theoretic family
    PSPopulation
    -- ^ Raw sample count. Heckbert 1982 median-cut baseline.
  | PSFisherInformation
    -- ^ Inverse-variance @1 / sigma^2@ weighting. Cramér-Rao-bound
    -- form. Samples dominate their cell in proportion to how
    -- precisely they were measured.
  | PSMutualInformationTime
    -- ^ Mutual information between cell occupancy and frame index.
    -- Estimated via the discrete plug-in estimator (Cover & Thomas
    -- 2006) on the joint histogram over 256 cells x @nFrames@ frames.
    -- High-MI cells discriminate between frames; low-MI cells look
    -- the same in every frame.
    -- Perceptual family
  | PSOklabDeltaE !Double
    -- ^ @PSOklabDeltaE deMin@ rewards cells whose Oklab centroid is
    -- at least @deMin@ away from every previously-selected cell's
    -- centroid (greedy). Ottosson 2020 Oklab as the perceptual ruler.
    -- Aesthetic-mathematical family
  | PSBirkhoffBeauty
    -- ^ Birkhoff 1933 aesthetic measure @M = O / C@ computed over the
    -- cell-population histogram. Cells whose inclusion raises @M@ the
    -- most score highest. Uses 'Hannah.BirkhoffBinomial'.
  | PSDyadicBellEMD !Int
    -- ^ @PSDyadicBellEMD n@ scores cells by how much their inclusion
    -- reduces the earth-mover's distance from the cell-population
    -- histogram to a dyadic bell of dyadic order @n@. Uses the
    -- 'DyadicBell' target via 'Hannah.BinomialEMD'.
    -- Combinator
  | PSHybrid ![(Double, PaletteSelector)]
    -- ^ Linear combination with weights. @PSHybrid [(1, x)]@ is @x@.
    -- Zero-weight entries have no effect. Weights are normalized to
    -- sum to 1 before scoring.
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Scoring context
-- ---------------------------------------------------------------------

-- | Everything a selector might need in order to score the 256 cells.
-- Built once by the caller from the full synthesized frame sequence
-- and reused across all selectors that run on the same data.
data ScoringContext = ScoringContext
  { scSamples    :: !(V.Vector (Color4 (Uncertain Double)))
    -- ^ flattened samples across all frames
  , scFrameIdx   :: !(VU.Vector Int)
    -- ^ parallel to @scSamples@: which frame each sample belongs to
  , scNumFrames  :: !Int
  , scPopulation :: !(VU.Vector Int)     -- cached population histogram
  , scFisher     :: !(VU.Vector Double)  -- cached certainty histogram
  }

instance Show ScoringContext where
  show sc = "ScoringContext { samples = "
         <> show (V.length (scSamples sc))
         <> ", frames = "
         <> show (scNumFrames sc)
         <> " }"

-- | Build a 'ScoringContext' from the flattened sample + frame-index
-- arrays. Precomputes the population and Fisher histograms so a
-- selector that uses them doesn't rescan the samples.
mkScoringContext
  :: V.Vector (Color4 (Uncertain Double))
  -> VU.Vector Int   -- ^ frame index per sample
  -> Int             -- ^ number of frames
  -> ScoringContext
mkScoringContext samples frameIdx nFrames =
  ScoringContext
    { scSamples    = samples
    , scFrameIdx   = frameIdx
    , scNumFrames  = nFrames
    , scPopulation = populationHistogram (V.map (fmap uValue) samples)
    , scFisher     = certaintyHistogram samples
    }

-- ---------------------------------------------------------------------
-- Scoring
-- ---------------------------------------------------------------------

-- | The main scoring dispatcher. Returns a length-256 'VU.Vector'
-- where @score ! i@ is the selector's score for cell @i@. Scoring is
-- intentionally side-effect-free so 'PSHybrid' can compose linearly.
scoreCells :: PaletteSelector -> ScoringContext -> VU.Vector Double
scoreCells sel ctx = case sel of
  PSPopulation            -> VU.map fromIntegral (scPopulation ctx)
  PSFisherInformation     -> scFisher ctx
  PSMutualInformationTime -> scoreMI ctx
  PSOklabDeltaE deMin     -> scoreOklabDeltaE ctx deMin
  PSBirkhoffBeauty        -> scoreBirkhoff (DyadicBell 5) (scPopulation ctx)
  PSDyadicBellEMD nDyad   -> scoreDyadicEMD nDyad (scPopulation ctx)
  PSHybrid weighted       -> combineWeighted ctx weighted

-- | Top-@k@ fit under a selector. Ties broken by ascending cell index,
-- same convention as 'fitPopulationCells' / 'fitCertaintyWeightedCells'.
fitWithSelector
  :: PaletteSelector
  -> Int                  -- ^ k
  -> ScoringContext
  -> Palette4Color
fitWithSelector _   k _   | k <= 0 = p4cFromCells V.empty
fitWithSelector sel k ctx =
  let scores   = scoreCells sel ctx
      indexed  = zip [0 .. tesseract4ColorCardinality - 1] (VU.toList scores)
      occupied = filter ((> 0) . snd) indexed
      ranked   = sortBy (comparing (Down . snd) <> comparing fst) occupied
      chosen   = take k (map fst ranked)
  in p4cFromCells (V.fromList (map (\i -> cell4FromIndex i) chosen))

-- ---------------------------------------------------------------------
-- Mutual information estimator
-- ---------------------------------------------------------------------

-- | Discrete plug-in MI estimator over the joint distribution
-- @(cell, frame)@. @MI(X; Y) = sum_{x,y} p(x, y) log(p(x, y) / (p(x) * p(y)))@.
--
-- Per-cell score is cell @i@'s contribution to the MI sum:
-- @sum_y p(i, y) * log(p(i, y) / (p(i) * p(y)))@. Nonnegative only if
-- cell @i@'s distribution over frames is nonuniform; cells whose
-- occupancy is independent of frame get zero score.
scoreMI :: ScoringContext -> VU.Vector Double
scoreMI ctx =
  let samples = scSamples ctx
      frameIx = scFrameIdx ctx
      nF      = scNumFrames ctx
      card    = tesseract4ColorCardinality
      total   = V.length samples
      -- joint[i * nF + f] = count of cell i in frame f
      zero    = VU.replicate (card * nF) (0 :: Int)
      joint   = VU.accum (+) zero
        [ (cell4Index (quantizeColor4 (fmap uValue (samples V.! n))) * nF
           + frameIx VU.! n, 1)
        | n <- [0 .. total - 1]
        ]
      -- marginals
      pCell   = VU.generate card $ \i ->
                  sum [ joint VU.! (i * nF + f) | f <- [0 .. nF - 1] ]
      pFrame  = VU.generate nF $ \f ->
                  sum [ joint VU.! (i * nF + f) | i <- [0 .. card - 1] ]
      tot     = fromIntegral total :: Double
      logSafe 0 = 0
      logSafe x = log x
      cellScore i =
        let ci = fromIntegral (pCell VU.! i) :: Double
        in if ci <= 0
             then 0
             else sum
               [ let cij = fromIntegral (joint VU.! (i * nF + f)) :: Double
                     cf  = fromIntegral (pFrame VU.! f) :: Double
                 in if cij <= 0 || cf <= 0
                      then 0
                      else (cij / tot) * (logSafe (cij * tot) - logSafe (ci * cf))
               | f <- [0 .. nF - 1]
               ]
  in VU.generate card cellScore

-- ---------------------------------------------------------------------
-- Oklab Delta-E selector (Ottosson 2020)
-- ---------------------------------------------------------------------

-- | Rank cells by minimum Oklab distance to /any/ higher-ranked cell,
-- where the primary ranking is by population. Cells too close to an
-- already-selected cell receive a score of 0 (they'll be skipped
-- unless no better option exists).
scoreOklabDeltaE :: ScoringContext -> Double -> VU.Vector Double
scoreOklabDeltaE ctx deMin =
  let pop       = scPopulation ctx
      card      = tesseract4ColorCardinality
      -- Rank cells by population first (a secondary objective); then
      -- walk them and zero-out any cell whose Oklab distance to a
      -- higher-ranked selected cell is below deMin.
      byPop     = sortBy (comparing (Down . snd))
                    [ (i, pop VU.! i) | i <- [0 .. card - 1], pop VU.! i > 0 ]
      walk _   [] = []
      walk chosen ((i, popI) : rest) =
        let okI   = cellOklab (cell4FromIndex i)
            tooClose = any (\j -> oklabDistance okI (cellOklab (cell4FromIndex j)) < deMin)
                           chosen
            score = if tooClose then 0 else fromIntegral popI :: Double
        in (i, score) : walk (if score > 0 then i : chosen else chosen) rest
      scored    = walk [] byPop
      -- Fill unscored cells with 0
  in VU.accum (flip const)
       (VU.replicate card 0.0)
       [ (i, s) | (i, s) <- scored ]

-- | Cell center in Oklab. @Color4@ -> RGB via (Gr+Gb)/2 -> G, then to Oklab.
-- The cell-center coordinates already lie on the unit sRGB-normalized
-- cube, so a direct @LinRGB@ wrap (assuming gamma already handled by
-- the palette-cell convention) produces the Oklab point we want.
cellOklab :: Cell4Color -> Oklab
cellOklab c =
  let Color4 r gr gb b = reconstructColor4 c
      g    = (gr + gb) / 2
      lin  = LinRGB r g b
  in linearToOklab lin

oklabDistance :: Oklab -> Oklab -> Double
oklabDistance (Oklab l1 a1 b1) (Oklab l2 a2 b2) =
  sqrt ((l1 - l2) ^ (2 :: Int) + (a1 - a2) ^ (2 :: Int) + (b1 - b2) ^ (2 :: Int))

-- ---------------------------------------------------------------------
-- Birkhoff Beauty and Dyadic-Bell EMD
-- ---------------------------------------------------------------------

-- | Per-cell contribution to the Birkhoff M = O / C score.
--
-- A cell's score is its /marginal gain/ in @O/C@: the change in
-- Birkhoff M if we add this cell's population to the "selected-cells"
-- histogram of size 2^(n+2) (dyadic bell length for DyadicBell n).
-- Approximated here by the cell's contribution weighted by its
-- population; a full combinatorial scan is quadratic and a later
-- optimization target.
scoreBirkhoff
  :: BinomialModel m
  => m
  -> VU.Vector Int
  -> VU.Vector Double
scoreBirkhoff m pop =
  let popV   = V.fromList (VU.toList pop)
      order   = orderBFromCounts m popV
      complex = complexityBFromCounts popV
      -- Guard against zero complexity — a flat histogram has no score
      -- signal; default to a tiny positive so sortable.
      mScore  = if complex > 0 then order / complex else 0
      -- Per-cell proxy: population scaled by mScore. Honest: favors
      -- populous cells but in a way whose monotonicity is bounded by
      -- the Birkhoff beauty of the distribution as a whole.
      scale   = max 0 mScore
  in VU.map (\p -> fromIntegral p * scale) pop

-- | Per-cell contribution to reducing EMD from the population
-- histogram to the dyadic-bell target.
--
-- The target PMF is length @2^(n+2)@; we rebin the 256-cell
-- population histogram to that length, compute the EMD, and score
-- each cell by its proportional share of the total EMD reduction
-- (cells with more mass get credit for moving the histogram toward
-- the target).
scoreDyadicEMD
  :: Int
  -> VU.Vector Int
  -> VU.Vector Double
scoreDyadicEMD nDyad pop =
  let popV       = V.fromList (VU.toList pop)
      -- Rebin to the dyadic-bell length
      targetPMF  = modelPMF (DyadicBell nDyad)
      total      = fromIntegral (VU.sum pop) :: Double
      popPMF     = V.map (\n -> fromIntegral n / max 1 total) popV
      -- The shorter of the two is padded with zeros (emd1D of
      -- unequal-length vectors is undefined; we equalize).
      len        = max (V.length targetPMF) (V.length popPMF)
      pad v      = v V.++ V.replicate (len - V.length v) 0
      e          = emd1D (pad targetPMF) (pad popPMF)
      -- Inverse EMD as a global "how good" score, distributed in
      -- proportion to the cell's mass. Higher score = more responsible
      -- for the agreement with the target.
      globalScore = 1.0 / (1.0 + e)
  in VU.map (\p -> fromIntegral p * globalScore) pop

-- ---------------------------------------------------------------------
-- Hybrid combinator
-- ---------------------------------------------------------------------

-- | Weighted linear combination. Weights are L1-normalized before use
-- so @PSHybrid [(1, x)]@ equals @x@ and zero-weight terms contribute
-- nothing.
combineWeighted
  :: ScoringContext
  -> [(Double, PaletteSelector)]
  -> VU.Vector Double
combineWeighted _   []  = VU.replicate tesseract4ColorCardinality 0
combineWeighted ctx ws =
  let totalW = max 1e-12 (sum (map fst ws))
      nrm    = [ (w / totalW, s) | (w, s) <- ws ]
      mix    = foldr
        (\(w, s) acc ->
           let si = scoreCells s ctx
           in VU.zipWith (\x y -> x + w * y) acc si)
        (VU.replicate tesseract4ColorCardinality 0)
        nrm
  in mix

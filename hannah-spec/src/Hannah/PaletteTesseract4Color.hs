-- | The 4^4 = 256-cell tesseract palette over pure color (R, Gr, Gb, B).
--
-- Distinct from "Hannah.PaletteTesseract", whose fourth axis is the
-- frame index @T@. /This/ module's palette is color-only: the four
-- axes are the four independent Bayer-site color channels. @T@ is not
-- a palette dimension; frame assignment is carried alongside samples
-- via "Hannah.Color.FrameIndex".
--
-- The fitter supports /certainty-weighted/ selection: each sample
-- contributes @1 / sigma^2@ to its cell's score instead of @1@. This
-- uses the propagated 'Uncertain' chain from the Calibrate stage to
-- pick cells we are *confident* about rather than cells that happen
-- to have many (possibly low-quality) samples.
--
-- Laws: Hannah.Laws.BayerIndependence (4-color orthogonality) and
-- Hannah.Laws.CertaintyMonotone (certainty-weighted selection).
module Hannah.PaletteTesseract4Color
  ( -- * Lattice coordinate
    Cell4Color
  , cell4Index
  , mkCell4
  , cell4FromIndex
  , cell4Coords
  , tesseract4ColorBins
  , tesseract4ColorCardinality
    -- * Quantize / reconstruct
  , quantizeColor4
  , reconstructColor4
    -- * Palette
  , Palette4Color
  , p4cCells
  , p4cSize
  , p4cFromCells
    -- * Fitters
  , fitPopulationCells
  , fitCertaintyWeightedCells
    -- * Histograms (exposed for laws / diagnostics)
  , populationHistogram
  , certaintyHistogram
  ) where

import           Data.List             (sortBy)
import           Data.Ord              (Down (..), comparing)
import qualified Data.Vector           as V
import qualified Data.Vector.Unboxed   as VU

import           Hannah.Color          (Color4 (..))
import           Hannah.Sensor.Uncertainty

-- ---------------------------------------------------------------------
-- Lattice coordinate
-- ---------------------------------------------------------------------

-- | A cell in the 4^4 = 256 lattice over (R, Gr, Gb, B). Axis order
-- matches base-4 mixed-radix:
--
-- >   cell4Index = cR + 4*cGr + 16*cGb + 64*cB
--
-- so @cell4Index ∈ [0, 256)@. @R@ is the fastest axis, @B@ the slowest.
newtype Cell4Color = Cell4Color { cell4Index :: Int }
  deriving (Eq, Ord, Show)

tesseract4ColorBins :: Int
tesseract4ColorBins = 4

tesseract4ColorCardinality :: Int
tesseract4ColorCardinality =
  tesseract4ColorBins * tesseract4ColorBins * tesseract4ColorBins * tesseract4ColorBins

mkCell4 :: Int -> Int -> Int -> Int -> Cell4Color
mkCell4 cR cGr cGb cB =
  let c = clampBin cR
        + tesseract4ColorBins * clampBin cGr
        + tesseract4ColorBins * tesseract4ColorBins * clampBin cGb
        + tesseract4ColorBins * tesseract4ColorBins * tesseract4ColorBins * clampBin cB
  in Cell4Color c
  where
    clampBin = max 0 . min (tesseract4ColorBins - 1)

cell4FromIndex :: Int -> Cell4Color
cell4FromIndex i =
  let j  = max 0 (min (tesseract4ColorCardinality - 1) i)
      cR = j `mod` tesseract4ColorBins
      i1 = j `div` tesseract4ColorBins
      cGr = i1 `mod` tesseract4ColorBins
      i2  = i1 `div` tesseract4ColorBins
      cGb = i2 `mod` tesseract4ColorBins
      cB  = i2 `div` tesseract4ColorBins
  in mkCell4 cR cGr cGb cB

cell4Coords :: Cell4Color -> (Int, Int, Int, Int)
cell4Coords (Cell4Color i) =
  let cR = i `mod` tesseract4ColorBins
      i1 = i `div` tesseract4ColorBins
      cGr = i1 `mod` tesseract4ColorBins
      i2  = i1 `div` tesseract4ColorBins
      cGb = i2 `mod` tesseract4ColorBins
      cB  = i2 `div` tesseract4ColorBins
  in (cR, cGr, cGb, cB)

-- | Floor a 'Color4' point onto the lattice. Values outside @[0, 1]@ are
-- clamped to the outermost bin.
quantizeColor4 :: Color4 Double -> Cell4Color
quantizeColor4 (Color4 r gr gb b) = mkCell4 (bin r) (bin gr) (bin gb) (bin b)
  where
    bin x =
      let x' = max 0 (min 1 x)
          i  = floor (x' * fromIntegral tesseract4ColorBins)
      in min (tesseract4ColorBins - 1) i

-- | Cell center: @(c + 0.5) / bins@ per axis.
reconstructColor4 :: Cell4Color -> Color4 Double
reconstructColor4 c =
  let (cR, cGr, cGb, cB) = cell4Coords c
      ctr i = (fromIntegral i + 0.5) / fromIntegral tesseract4ColorBins
  in Color4 (ctr cR) (ctr cGr) (ctr cGb) (ctr cB)

-- ---------------------------------------------------------------------
-- Palette
-- ---------------------------------------------------------------------

-- | A deterministic, ordered set of occupied cells, duplicates excluded.
-- Size is bounded above by the fitter's @k@ argument and by
-- 'tesseract4ColorCardinality'.
newtype Palette4Color = Palette4Color { p4cCells :: V.Vector Cell4Color }
  deriving (Eq, Show)

p4cSize :: Palette4Color -> Int
p4cSize = V.length . p4cCells

p4cFromCells :: V.Vector Cell4Color -> Palette4Color
p4cFromCells = Palette4Color

-- ---------------------------------------------------------------------
-- Fitters
-- ---------------------------------------------------------------------

-- | Top-k cells ranked by descending /population/ (sample count).
-- Identical semantics to the legacy 'Hannah.PaletteTesseract.fitTesseractCells'
-- but on the 4-color lattice. Ties broken by ascending @cell4Index@.
--
-- Use when you do NOT have calibration data attached; otherwise
-- prefer 'fitCertaintyWeightedCells'.
fitPopulationCells
  :: Int                       -- ^ k: cap on palette size
  -> V.Vector (Color4 Double)  -- ^ source points in unit domain
  -> Palette4Color
fitPopulationCells k pts
  | k <= 0    = Palette4Color V.empty
  | otherwise =
      let hist     = populationHistogram pts
          indexed  = zip [0 .. tesseract4ColorCardinality - 1] (VU.toList hist)
          occupied = filter ((> 0) . snd) indexed
          ranked   = sortBy (comparing (Down . snd) <> comparing fst) occupied
          chosen   = take k (map fst ranked)
      in Palette4Color (V.fromList (map Cell4Color chosen))

-- | Top-k cells ranked by descending /certainty weight/ — the sum of
-- inverse variances of samples that fell into the cell.
--
-- This is the load-bearing claim of the
-- /Certainty-Monotone Theorem/: a sample's influence on cell selection
-- scales inversely with its variance. A sample with @sigma == 0@ (raw
-- DN mode, or an oracle) dominates its cell. A sample with @sigma ->
-- infinity@ contributes negligibly and the cell score ignores it.
--
-- Ties broken by ascending @cell4Index@.
--
-- The per-channel sigmas are combined into a single scalar sigma via
-- quadrature: @sigma_cell = sqrt(sigma_R^2 + sigma_Gr^2 + sigma_Gb^2
-- + sigma_B^2)@. Rationale: a cell is selected iff /every/ channel is
-- well-measured; one high-sigma channel spoils the vote.
fitCertaintyWeightedCells
  :: Int                                         -- ^ k: cap on palette size
  -> V.Vector (Color4 (Uncertain Double))        -- ^ calibrated samples
  -> Palette4Color
fitCertaintyWeightedCells k pts
  | k <= 0    = Palette4Color V.empty
  | otherwise =
      let hist     = certaintyHistogram pts
          indexed  = zip [0 .. tesseract4ColorCardinality - 1] (VU.toList hist)
          occupied = filter ((> 0) . snd) indexed
          ranked   = sortBy (comparing (Down . snd) <> comparing fst) occupied
          chosen   = take k (map fst ranked)
      in Palette4Color (V.fromList (map Cell4Color chosen))

-- ---------------------------------------------------------------------
-- Histograms
-- ---------------------------------------------------------------------

-- | Plain sample-count histogram. @length == tesseract4ColorCardinality@.
populationHistogram :: V.Vector (Color4 Double) -> VU.Vector Int
populationHistogram pts =
  let upd acc p = VU.update acc (VU.singleton (cell4Index (quantizeColor4 p), acc VU.! cell4Index (quantizeColor4 p) + 1))
  in V.foldl' upd (VU.replicate tesseract4ColorCardinality 0) pts

-- | Certainty histogram: @h ! i@ = sum of @1 / sigma_cell^2@ over all
-- samples that quantized to cell @i@. Uses per-sample quadrature
-- summed sigma across the four color channels. Returns 'Double'
-- weights because the sum is not integer-valued.
--
-- Samples with zero sigma in every channel are counted as having a
-- large finite weight (the reciprocal of a tiny floor) so they do
-- not become degenerate infinities; the floor is intentionally small
-- enough that a genuine zero-sigma sample dominates every finite-sigma
-- contribution it competes with.
certaintyHistogram
  :: V.Vector (Color4 (Uncertain Double))
  -> VU.Vector Double
certaintyHistogram pts =
  V.foldl' step (VU.replicate tesseract4ColorCardinality 0) pts
  where
    step acc s =
      let value  = Color4
            (uValue (c4R  s)) (uValue (c4Gr s))
            (uValue (c4Gb s)) (uValue (c4B  s))
          sigma2 = sum
            [ (uSigma (c4R  s)) ^ (2 :: Int)
            , (uSigma (c4Gr s)) ^ (2 :: Int)
            , (uSigma (c4Gb s)) ^ (2 :: Int)
            , (uSigma (c4B  s)) ^ (2 :: Int)
            ]
          w     = 1.0 / max sigmaFloor sigma2
          i     = cell4Index (quantizeColor4 value)
          prev  = acc VU.! i
      in VU.update acc (VU.singleton (i, prev + w))
    sigmaFloor = 1.0e-12

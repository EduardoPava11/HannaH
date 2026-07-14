-- | Axis-aligned helpers used by "Hannah.PaletteScheme.Quantize" and
-- the PaletteScheme Cartesian law suite.
--
-- This module lost its @splitPalette@ / @Palette4D@ facade during
-- the 2026-04-21 "align the legacy" cleanup -- the doubling chain
-- it used to build has been replaced by the DSL-driven path
-- through "Hannah.PaletteScheme". What remains is the pure,
-- axis-aligned primitives: projection, variance, bimodality, and
-- Oklab-L* spread scores that the @QAxisSplit@ quantizer consults.
module Hannah.Palette.AxisSplit
  ( Axis (..)
  , allAxes
  , AxisRule (..)
  , projectAxis
  , axisVariance
  , axisBimodality
  , axisOklabLSpread
  ) where

import qualified Data.Vector as V

import Hannah.Oklab
import Hannah.Tesseract (T4D (..))

-- | The four independent dimensions.
data Axis = AR | AG | AB | AT
  deriving (Eq, Show, Ord, Enum, Bounded)

allAxes :: [Axis]
allAxes = [minBound .. maxBound]

-- | User-selectable axis-selection rule. All four are implemented
-- and exercised by "Hannah.PaletteScheme.Quantize"'s @QAxisSplit@
-- backend.
data AxisRule
  = MaxVariance
    -- ^ Pick the axis with the largest intra-bucket variance.
    -- Classic median-cut; adaptive to content.
  | RoundRobin
    -- ^ Deterministic schedule R -> G -> B -> T -> R ... At split
    -- step @n@ (1-indexed), use axis @(n - 1) `mod` 4@.
  | MaxBimodality
    -- ^ Pick the axis whose 1D marginal histogram has the deepest
    -- valley between the two dominant modes.
  | MaxOklabLSpread
    -- ^ Pick the axis whose median split produces the largest Oklab
    -- L* separation between the two children.
  deriving (Eq, Show)

-- | Project a T4D point onto one axis (extract that coordinate).
projectAxis :: Axis -> T4D Double -> Double
projectAxis AR (T4D r _ _ _) = r
projectAxis AG (T4D _ g _ _) = g
projectAxis AB (T4D _ _ b _) = b
projectAxis AT (T4D _ _ _ t) = t

-- | Sample variance along one axis.
axisVariance :: Axis -> V.Vector (T4D Double) -> Double
axisVariance ax b
  | V.null b  = 0
  | otherwise =
      let xs = V.toList (V.map (projectAxis ax) b)
          n  = fromIntegral (length xs) :: Double
          mu = sum xs / n
          sq x = (x - mu) * (x - mu)
      in sum (map sq xs) / n

-- | Valley-depth bimodality score on a 1D marginal histogram.
-- Builds a 16-bin histogram on the unit interval, finds the two
-- tallest bins, and reports @min(peak1, peak2) - min_between@ as the
-- score (higher = more bimodal). Returns 0 for a unimodal or flat
-- distribution.
axisBimodality :: Axis -> V.Vector (T4D Double) -> Double
axisBimodality ax b
  | V.length b < 2 = 0
  | otherwise =
      let nBins  = 16
          vals   = V.toList (V.map (projectAxis ax) b)
          n      = fromIntegral (length vals) :: Double
          bin x  = max 0 . min (nBins - 1) $ floor (x * fromIntegral nBins)
          hist   = V.accum (+) (V.replicate nBins (0 :: Double))
                     [ (bin x, 1 / n) | x <- vals ]
          idxs   = [0 .. nBins - 1]
          pairs  = [(i, j) | i <- idxs, j <- idxs, j > i + 1]
          valley i j = minimum [hist V.! k | k <- [i + 1 .. j - 1]]
          score i j =
            let p1 = hist V.! i
                p2 = hist V.! j
            in min p1 p2 - valley i j
          candidates = [score i j | (i, j) <- pairs]
      in if null candidates then 0 else max 0 (maximum candidates)

-- | Oklab L* separation between the two halves that would result from
-- a median split along this axis.
axisOklabLSpread :: Axis -> V.Vector (T4D Double) -> Double
axisOklabLSpread ax b
  | V.length b < 2 = 0
  | otherwise =
      let med = axisMedian ax b
          (lo, hi) = V.partition (\p -> projectAxis ax p <= med) b
          lOf (T4D r g bb _) =
            okL (linearToOklab (LinRGB (clamp r) (clamp g) (clamp bb)))
          clamp = max 0 . min 1
          centroid bs =
            let n = fromIntegral (V.length bs) :: Double
                add (T4D r1 g1 b1 t1) (T4D r2 g2 b2 t2) =
                  T4D (r1 + r2) (g1 + g2) (b1 + b2) (t1 + t2)
                s = V.foldl' add (T4D 0 0 0 0) bs
            in case s of T4D r g bb t -> T4D (r/n) (g/n) (bb/n) (t/n)
      in if V.null lo || V.null hi
           then 0
           else abs (lOf (centroid hi) - lOf (centroid lo))

-- | Median of projected axis values. 0.5 for an empty bucket.
axisMedian :: Axis -> V.Vector (T4D Double) -> Double
axisMedian ax b
  | V.null b  = 0.5
  | otherwise =
      let xs = V.toList (V.map (projectAxis ax) b)
          sorted = sortL xs
          n      = length sorted
      in sorted !! ((n - 1) `div` 2)

-- | Simple quick-ish sort (avoid importing @Data.List.sort@ to keep
-- the warning-clean rule about unused-imports).
sortL :: Ord a => [a] -> [a]
sortL [] = []
sortL (x:xs) =
  sortL [y | y <- xs, y < x] ++ [x] ++ sortL [y | y <- xs, y >= x]

-- | First-class per-channel histograms over 'T5D' samples.
--
-- The joint 5D histogram lives inside the tesseract palette fitter
-- (see "Hannah.PaletteTesseract"). This module provides the five
-- independent 1D /marginal/ histograms over @R, Gr, Gb, B, T@ which
-- are used:
--
-- * as a diagnostic view in the iOS StatsPanel,
-- * as a selector input (the 'SFrequencyBand' / amplitude-band
--   selectors can query the marginals without re-scanning the full
--   sample vector), and
-- * as a feature vector for a future NN conditioning head.
--
-- Marginals are independent by design: the two green Bayer sites
-- (@Gr@ and @Gb@) have distinct bins and are never collapsed here.
module Hannah.Histogram
  ( -- * Types
    Histogram (..)
  , Histogram5 (..)
    -- * Construction
  , emptyHistogram
  , histogramOf
  , histogram5
    -- * Queries
  , totalCount
  , binIndex
  , histogramSum
  ) where

import           Control.Monad.ST            (runST)
import           Data.STRef                  (modifySTRef', newSTRef, readSTRef)
import qualified Data.Vector                 as V
import qualified Data.Vector.Unboxed         as VU
import qualified Data.Vector.Unboxed.Mutable as MVU
import           Data.Word                   (Word32)

import           Hannah.Tesseract5D (T5D (..))

-- | A 1D histogram with fixed bin count and fixed unit edges over
-- @[0, 1]@. @hBins@ has length @hNumBins@; @hBins ! i@ is the count of
-- samples in @[i / hNumBins, (i+1) / hNumBins)@. @hOutLow@ and
-- @hOutHigh@ count samples below @0@ and at-or-above @1@
-- respectively; samples never silently clamp.
data Histogram = Histogram
  { hNumBins :: !Int
  , hBins    :: !(VU.Vector Word32)
  , hOutLow  :: !Word32
  , hOutHigh :: !Word32
  }
  deriving (Eq, Show)

-- | Five independent 1D marginals over @T5D@ axes. Always computed
-- together so they share the same bin resolution and so the laws can
-- compare them.
data Histogram5 = Histogram5
  { h5NumBins :: !Int
  , h5R       :: !Histogram
  , h5Gr      :: !Histogram
  , h5Gb      :: !Histogram
  , h5B       :: !Histogram
  , h5T       :: !Histogram
  }
  deriving (Eq, Show)

-- | An all-zero histogram with the given bin count.
emptyHistogram :: Int -> Histogram
emptyHistogram n = Histogram
  { hNumBins = n
  , hBins    = VU.replicate n 0
  , hOutLow  = 0
  , hOutHigh = 0
  }

-- | Which bin index a unit-domain value falls into. Values @< 0@
-- return @-1@, values @>= 1@ return @n@. Linear (no affine remap).
binIndex :: Int -> Double -> Int
binIndex n x
  | x <  0    = -1
  | x >= 1    = n
  | otherwise = floor (x * fromIntegral n)

-- | Total sample count across all bins plus out-of-range accumulators.
totalCount :: Histogram -> Word32
totalCount h = VU.sum (hBins h) + hOutLow h + hOutHigh h

-- | Sum of in-range bin counts only (omits out-of-range tallies).
-- Useful for marginal-conservation laws where out-of-range behaviour
-- is compared separately.
histogramSum :: Histogram -> Word32
histogramSum = VU.sum . hBins

-- | Fold a vector of @Double@ samples in @[0, 1]@ into a histogram.
--
-- O(m + n) in time via a single 'ST' pass over a mutable unboxed
-- counter vector. Values outside @[0, 1]@ are tallied in 'hOutLow' /
-- 'hOutHigh'.
histogramOf :: Int -> V.Vector Double -> Histogram
histogramOf n xs = runST $ do
  mv    <- MVU.replicate n (0 :: Word32)
  loRef <- newSTRef (0 :: Word32)
  hiRef <- newSTRef (0 :: Word32)
  V.forM_ xs $ \x -> do
    let i = binIndex n x
    if i < 0
      then modifySTRef' loRef (+ 1)
      else if i >= n
             then modifySTRef' hiRef (+ 1)
             else MVU.unsafeModify mv (+ 1) i
  lo     <- readSTRef loRef
  hi     <- readSTRef hiRef
  frozen <- VU.unsafeFreeze mv
  pure Histogram
    { hNumBins = n
    , hBins    = frozen
    , hOutLow  = lo
    , hOutHigh = hi
    }

-- | Build all five marginal histograms from a vector of 5D samples in
-- unit-domain coordinates.
histogram5 :: Int -> V.Vector (T5D Double) -> Histogram5
histogram5 n pts =
  let build pick = histogramOf n (V.map pick pts)
  in Histogram5
       { h5NumBins = n
       , h5R       = build t5R
       , h5Gr      = build t5Gr
       , h5Gb      = build t5Gb
       , h5B       = build t5B
       , h5T       = build t5T
       }

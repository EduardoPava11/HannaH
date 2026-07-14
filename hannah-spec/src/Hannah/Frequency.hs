-- | First-class spatial and temporal frequency analysis of the four
-- Bayer channels.
--
-- Spec-grade pure-Haskell radix-2 Cooley-Tukey FFT. Correctness and
-- law-testability matter here, not throughput; the iOS mirror will use
-- Accelerate's @vDSP_fft_zrop@ for real-time work. Sizes must be
-- powers of two; callers pad or crop upstream.
--
-- Two spectra are exposed:
--
-- * 'Spectrum2D' - per-channel spatial FFT over a single frame's
--   native Bayer grid. The @R@, @Gr@, @Gb@, @B@ planes each have
--   @cfQuadsWide x cfQuadsHigh@ samples and their spectra are
--   independent.
--
-- * 'Spectrum1D' - per-channel temporal FFT over a time series of
--   frames at a chosen @(col, row)@ quad coordinate.
--
-- The two together form a 'FrequencyBank' that the Selector layer
-- (see @SFrequencyBand@ in "Hannah.PaletteScheme") consumes.
module Hannah.Frequency
  ( -- * Spectra
    Spectrum1D (..)
  , Spectrum2D (..)
  , FrequencyBank (..)
    -- * Build
  , spatialFFT
  , temporalFFT
  , frequencyBank
    -- * Low-level (exported for tests)
  , fftC
  , ifftC
  , spectrum1DOf
  , spectrum2DOf
  , isPowerOfTwo
  ) where

import           Data.Bits             ((.&.))
import           Data.Complex          (Complex ((:+)))
import qualified Data.Map.Strict       as Map
import           Data.Map.Strict       (Map)
import qualified Data.Vector           as V
import qualified Data.Vector.Unboxed   as VU

import           Hannah.Bayer          (Quad (..))
import           Hannah.Calibrate      (CalibratedFrame (..), calibFrameGrid)
import           Hannah.Sensor.Physics (Channel (..))
import           Hannah.Sensor.Uncertainty (uValue)

-- ---------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------

-- | 1D magnitude spectrum over a power-of-two time-series length.
-- @s1Mag ! k@ is the magnitude at frequency bin @k@; @s1Mag ! 0@ is
-- the DC component (= @n * mean@ of the input series).
data Spectrum1D = Spectrum1D
  { s1Size :: !Int
  , s1Mag  :: !(VU.Vector Double)
  }
  deriving (Eq, Show)

-- | 2D magnitude spectrum over a power-of-two @W x H@ per-channel plane.
-- Row-major layout: @s2Mag ! (y * s2Width + x)@.
data Spectrum2D = Spectrum2D
  { s2Width  :: !Int
  , s2Height :: !Int
  , s2Mag    :: !(VU.Vector Double)
  }
  deriving (Eq, Show)

-- | The bundled view the Selector layer consumes: a per-channel
-- spatial spectrum (of a chosen reference frame, usually mid-time)
-- plus a per-channel temporal spectrum (at the grid center).
data FrequencyBank = FrequencyBank
  { fbSpatial  :: !(Map Channel Spectrum2D)
  , fbTemporal :: !(Map Channel Spectrum1D)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Power-of-two check
-- ---------------------------------------------------------------------

isPowerOfTwo :: Int -> Bool
isPowerOfTwo n = n > 0 && (n .&. (n - 1)) == 0

-- ---------------------------------------------------------------------
-- Cooley-Tukey radix-2 FFT on Complex Double
-- ---------------------------------------------------------------------

-- | Forward DFT. @V.length x@ must be a power of two.
fftC :: V.Vector (Complex Double) -> V.Vector (Complex Double)
fftC x
  | n <= 1    = x
  | otherwise =
      let half   = n `div` 2
          evens  = V.generate half (\i -> x V.! (2 * i))
          odds   = V.generate half (\i -> x V.! (2 * i + 1))
          fe     = fftC evens
          fo     = fftC odds
          twid k = let theta = -2 * pi * fromIntegral k / fromIntegral n
                   in cos theta :+ sin theta
          top    = V.generate half (\k -> (fe V.! k) + twid k * (fo V.! k))
          bot    = V.generate half (\k -> (fe V.! k) - twid k * (fo V.! k))
      in top V.++ bot
  where n = V.length x

-- | Inverse DFT. @V.length x@ must be a power of two. Useful for
-- Parseval-style round-trip laws.
ifftC :: V.Vector (Complex Double) -> V.Vector (Complex Double)
ifftC x =
  let n        = V.length x
      conj     = V.map (\(a :+ b) -> a :+ (-b)) x
      forward  = fftC conj
      nD       = fromIntegral n
  in V.map (\(a :+ b) -> (a / nD) :+ (-(b / nD))) forward

-- ---------------------------------------------------------------------
-- Real-input spectra
-- ---------------------------------------------------------------------

-- | Real-input 1D magnitude spectrum. Input length must be a power of
-- two.
spectrum1DOf :: VU.Vector Double -> Spectrum1D
spectrum1DOf xs =
  let n    = VU.length xs
      cx   = V.generate n (\i -> (xs VU.! i) :+ 0)
      spec = fftC cx
      mags = VU.generate n (\k ->
               let (a :+ b) = spec V.! k
               in sqrt (a * a + b * b))
  in Spectrum1D { s1Size = n, s1Mag = mags }

-- | Separable 2D magnitude spectrum of a real-valued @w x h@ plane in
-- row-major order. Both @w@ and @h@ must be powers of two.
spectrum2DOf :: Int -> Int -> VU.Vector Double -> Spectrum2D
spectrum2DOf w h xs =
  let -- row FFTs
      rowsF = V.generate h $ \y ->
                let row = V.generate w $ \x -> (xs VU.! (y * w + x)) :+ 0
                in fftC row
      -- column FFTs over the row-FFT result
      colsF = V.generate w $ \x ->
                let col = V.generate h $ \y -> (rowsF V.! y) V.! x
                in fftC col
      flat  = VU.generate (w * h) $ \idx ->
                let (y, x)   = idx `divMod` w
                    (a :+ b) = (colsF V.! x) V.! y
                in sqrt (a * a + b * b)
  in Spectrum2D { s2Width = w, s2Height = h, s2Mag = flat }

-- ---------------------------------------------------------------------
-- Per-channel plane extraction
-- ---------------------------------------------------------------------

channelPlane :: Channel -> CalibratedFrame -> VU.Vector Double
channelPlane ch cf =
  let w    = cfQuadsWide cf
      h    = cfQuadsHigh cf
      pick = case ch of
               R  -> qR
               Gr -> qGr
               Gb -> qGb
               B  -> qB
  in VU.generate (w * h) $ \idx ->
       let (y, x) = idx `divMod` w
       in uValue (pick (calibFrameGrid cf x y))

-- ---------------------------------------------------------------------
-- Public builders
-- ---------------------------------------------------------------------

-- | 2D magnitude spectrum of a single channel in a single frame.
-- Requires @cfQuadsWide@ and @cfQuadsHigh@ to be powers of two.
spatialFFT :: Channel -> CalibratedFrame -> Spectrum2D
spatialFFT ch cf =
  spectrum2DOf (cfQuadsWide cf) (cfQuadsHigh cf) (channelPlane ch cf)

-- | 1D magnitude spectrum of a channel's value at a fixed @(col, row)@
-- across a power-of-two-length time series of frames.
temporalFFT
  :: Channel
  -> (Int, Int)
  -> V.Vector CalibratedFrame
  -> Spectrum1D
temporalFFT ch (col, row) frames =
  let pick = case ch of
               R  -> qR
               Gr -> qGr
               Gb -> qGb
               B  -> qB
      n    = V.length frames
      xs   = VU.generate n $ \t ->
               uValue (pick (calibFrameGrid (frames V.! t) col row))
  in spectrum1DOf xs

-- | Build the per-channel spatial + temporal bank for the Selector.
--
-- Spatial spectrum is computed on the central frame (index @n `div`
-- 2@). Temporal spectrum is computed at the grid center @(W/2, H/2)@.
frequencyBank :: V.Vector CalibratedFrame -> FrequencyBank
frequencyBank frames =
  let n     = V.length frames
      cent  = frames V.! (n `div` 2)
      w     = cfQuadsWide cent
      h     = cfQuadsHigh cent
      cPt   = (w `div` 2, h `div` 2)
      spat  = Map.fromList
                [ (ch, spatialFFT ch cent)          | ch <- [R, Gr, Gb, B] ]
      temp  = Map.fromList
                [ (ch, temporalFFT ch cPt frames)   | ch <- [R, Gr, Gb, B] ]
  in FrequencyBank { fbSpatial = spat, fbTemporal = temp }

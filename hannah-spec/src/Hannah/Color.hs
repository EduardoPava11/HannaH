-- | The four independent /color/ axes of HannaH.
--
-- Time is deliberately NOT a color axis. A sample carries a 'Color4'
-- (four scalar photon counts at R, Gr, Gb, B Bayer sites) plus a
-- 'FrameIndex' that labels which of the 64 frames the sample belongs
-- to. The palette lives exclusively in 'Color4' space; frame
-- assignment is orthogonal data.
--
-- Previous revisions of this spec mixed T into a 5D palette lattice.
-- That was a modeling error: treating the frame number as a
-- colorimetric axis confuses beauty (a color-space property) with
-- temporal coverage (a scheduling property). This module makes the
-- distinction a type-level guarantee.
module Hannah.Color
  ( -- * Color-only sample
    Color4 (..)
  , mapColor4
  , zipColor4
  , addColor4
  , scaleColor4
  , collapseToRGB
    -- * Frame index
  , FrameIndex (..)
  , frameIndexToUnit
  , frameIndexFromUnit
    -- * Uncertain helpers
  , color4FromQuad
  , color4Mean
  ) where

import           Hannah.Bayer          (Quad (..))
import           Hannah.Sensor.Uncertainty
import           Hannah.Tesseract      (T4D (..))

-- | Four independent color samples at native Bayer sites. 'Gr' and
-- 'Gb' are NOT combined; the palette fitter and selectors see them
-- as independent axes.
data Color4 a = Color4
  { c4R  :: !a
  , c4Gr :: !a
  , c4Gb :: !a
  , c4B  :: !a
  }
  deriving (Eq, Show, Functor)

mapColor4 :: (a -> b) -> Color4 a -> Color4 b
mapColor4 = fmap

zipColor4 :: (a -> b -> c) -> Color4 a -> Color4 b -> Color4 c
zipColor4 f (Color4 r1 gr1 gb1 b1) (Color4 r2 gr2 gb2 b2) =
  Color4 (f r1 r2) (f gr1 gr2) (f gb1 gb2) (f b1 b2)

addColor4 :: Color4 (Uncertain Double) -> Color4 (Uncertain Double) -> Color4 (Uncertain Double)
addColor4 = zipColor4 addU

scaleColor4 :: Double -> Color4 (Uncertain Double) -> Color4 (Uncertain Double)
scaleColor4 k = mapColor4 (scaleU k)

-- | Lawful collapse from 'Color4' to the GIF-output RGB triple.
-- Green is the inverse-variance weighted mean of @Gr@ and @Gb@;
-- this is the /only/ place @Gr@ and @Gb@ merge. When @Uncertain@
-- sigmas are equal the collapse reduces to the arithmetic mean.
--
-- The 4D 'T4D' return is an emission-layer convenience; the @T@
-- field carries the frame index as a unit-domain Double supplied
-- by the caller, never a color component.
collapseToRGB
  :: Double                         -- ^ frame index normalized to [0,1]
  -> Color4 (Uncertain Double)
  -> T4D (Uncertain Double)
collapseToRGB tNorm (Color4 r gr gb b) =
  T4D r (weightedMeanU [gr, gb]) b (Uncertain tNorm 0)

-- | A 'Color4' with a scene-assigned label. Canonical range is
-- @[0, 63]@ for a 64-frame output. Kept as a newtype so callers
-- cannot confuse a frame count with any other integer.
newtype FrameIndex = FrameIndex { unFrameIndex :: Int }
  deriving (Eq, Ord, Show)

-- | Normalize a frame index to @[0, 1]@ given the total frame count.
-- Used at emission-time collapse when the RGB palette wants a unit
-- T axis for the existing 'T4D' downstream consumer.
frameIndexToUnit :: Int -> FrameIndex -> Double
frameIndexToUnit totalFrames (FrameIndex i)
  | totalFrames <= 1 = 0
  | otherwise        = fromIntegral i / fromIntegral (totalFrames - 1)

-- | Inverse of 'frameIndexToUnit'. Rounds to the nearest integer.
frameIndexFromUnit :: Int -> Double -> FrameIndex
frameIndexFromUnit totalFrames u
  | totalFrames <= 1 = FrameIndex 0
  | otherwise        = FrameIndex (round (u * fromIntegral (totalFrames - 1)))

-- | Build a 'Color4' from a Bayer 'Quad'. Identity reshuffle.
color4FromQuad :: Quad a -> Color4 a
color4FromQuad (Quad r gr gb b) = Color4 r gr gb b

-- | Simple per-channel mean of a nonempty list of samples. Uses
-- 'meanU' (Poisson-friendly sigma shrink as @1 / sqrt n@) on each
-- channel independently.
color4Mean :: [Color4 (Uncertain Double)] -> Color4 (Uncertain Double)
color4Mean cs = Color4
  { c4R  = meanU (map c4R  cs)
  , c4Gr = meanU (map c4Gr cs)
  , c4Gb = meanU (map c4Gb cs)
  , c4B  = meanU (map c4B  cs)
  }

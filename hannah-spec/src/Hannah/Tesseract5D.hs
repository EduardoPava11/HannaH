-- | Bayer-site 4-color sample plus a normalized frame index.
--
-- /Note on semantics:/ 'T5D' is NOT a 5-axis color space. The first
-- four fields (@R@, @Gr@, @Gb@, @B@) are the four independent color
-- channels at their native Bayer sites. The fifth field, @T@, is a
-- normalized /frame index/ in @[0, 1]@ that labels which of the 64
-- output frames this sample belongs to. Treating @T@ as a
-- colorimetric axis is an early-spec modeling error preserved in the
-- 'collapse5Dto4D' adapter for backward compatibility with the 4D
-- emission layer; the palette lives in pure 4-color space via
-- "Hannah.Color".
--
-- 'T4D' in "Hannah.Tesseract" remains the GIF-output domain adapter
-- (RGB + frame-index-in-unit-domain).
--
-- Laws live in "Hannah.Laws.BayerIndependence".
module Hannah.Tesseract5D
  ( T5D (..)
  , collapse5Dto4D
  , add5D
  , scale5D
  , t5DFromT4D
  , t5DToColor4
  ) where

import Hannah.Color            (Color4 (..))
import Hannah.Sensor.Uncertainty
import Hannah.Tesseract        (T4D (..))

-- | 5D point as seen by the pipeline's internal stages. @Gr@ and @Gb@
-- are independent samples at their native Bayer sites; no merging
-- happens before 'collapse5Dto4D'.
data T5D a = T5D
  { t5R  :: !a
  , t5Gr :: !a
  , t5Gb :: !a
  , t5B  :: !a
  , t5T  :: !a
  }
  deriving (Eq, Show, Functor)

-- | Collapse a 5D point into the GIF-output 4D domain.
--
-- Green is the inverse-variance weighted mean of @Gr@ and @Gb@. This
-- relies on the Calibrate stage having populated each 'Uncertain'
-- with its PTC-derived sigma; unitless or uncalibrated inputs will
-- still work because 'weightedMeanU' falls back to an arithmetic
-- mean when the sigmas are equal.
--
-- /By convention this is the only callable 5D->4D reducer in the
-- pipeline./ A law in "Hannah.Laws.Emission" enforces that no module
-- outside the emission layer imports this function.
collapse5Dto4D
  :: T5D (Uncertain Double)
  -> T4D (Uncertain Double)
collapse5Dto4D (T5D r gr gb b t) =
  T4D r (weightedMeanU [gr, gb]) b t

-- | Independent-summand addition on five uncertain axes.
add5D
  :: T5D (Uncertain Double)
  -> T5D (Uncertain Double)
  -> T5D (Uncertain Double)
add5D (T5D r1 gr1 gb1 b1 t1) (T5D r2 gr2 gb2 b2 t2) =
  T5D (addU r1 r2)
      (addU gr1 gr2)
      (addU gb1 gb2)
      (addU b1 b2)
      (addU t1 t2)

scale5D
  :: Double
  -> T5D (Uncertain Double)
  -> T5D (Uncertain Double)
scale5D k (T5D r gr gb b t) =
  T5D (scaleU k r) (scaleU k gr) (scaleU k gb) (scaleU k b) (scaleU k t)

-- | Upcast a 4D point to 5D by duplicating @G@ into both @Gr@ and @Gb@.
-- Provided for API boundaries where a 4D-only value must flow through
-- a 5D-typed stage. Loses information relative to a true 5D sample;
-- callers should prefer the calibrated 5D path.
t5DFromT4D
  :: T4D (Uncertain Double)
  -> T5D (Uncertain Double)
t5DFromT4D (T4D r g b t) = T5D r g g b t

-- | Drop the frame-index axis to recover a pure-color 'Color4'. This is
-- the /canonical/ reducer when you want a palette-domain value: it
-- keeps @Gr@ and @Gb@ as independent axes (contrast 'collapse5Dto4D'
-- which merges them for GIF emission).
t5DToColor4 :: T5D a -> Color4 a
t5DToColor4 (T5D r gr gb b _) = Color4 r gr gb b

-- | Center-square crop of a DNG.
--
-- A raw Bayer sensor is typically 4:3 (e.g. 4032x3024 on iPhone 17
-- Pro rear). When we downsample to a 64x64 output grid the per-pixel
-- aggregation window becomes 63x47 quads — /asymmetric/. That's a
-- real problem for downstream features:
--
--   * spatial FFT axes are unequal, so isotropic-frequency claims
--     become ambiguous,
--   * the box-average sampler weighs the short axis more densely,
--   * sigma shrinking by @1 / sqrt(nQuads)@ differs per axis,
--   * the Birkhoff beauty metric treats the two axes symmetrically
--     but the pipeline feeding it does not.
--
-- The fix is a /center square crop/ applied before sampling. On a
-- 4032x3024 sensor the crop keeps the central 3024x3024 region,
-- dropping 504 pixels from each side horizontally. Output square
-- dimension equals @min (dngWidth, dngHeight)@ rounded down to an
-- even number (so Bayer quads remain aligned). The CFA pattern is
-- preserved if and only if the crop offsets are both even — which
-- this module guarantees.
--
-- Laws: "Hannah.Laws.BayerIndependence" (crop square, even offsets,
-- Gr / Gb preserved).
module Hannah.Crop
  ( CropRect (..)
  , centerSquareCrop
  , applyCropToDNG
  , squareSideFor
  ) where

import           Data.Word            (Word16)
import qualified Data.Vector.Unboxed  as VU

import           Hannah.DNG           (DNGFrame (..))

-- | A rectangle in sensor-pixel space. Offsets are from the top-left
-- corner. Invariant: @crop_x + crop_w <= dngWidth@ and analogously
-- for the vertical axis. @crop_x@ and @crop_y@ are guaranteed to be
-- even when the rect comes from 'centerSquareCrop' so the Bayer
-- pattern alignment is preserved.
data CropRect = CropRect
  { cropX :: !Int
  , cropY :: !Int
  , cropW :: !Int
  , cropH :: !Int
  }
  deriving (Eq, Show)

-- | Side length of the square crop for a given sensor dimensions.
-- Rounded DOWN to an even number so Bayer 2x2 supercells remain
-- aligned after cropping.
squareSideFor :: Int -> Int -> Int
squareSideFor w h =
  let s = min w h
  in s - (s `mod` 2)

-- | Rectangle for the center square crop. Offsets are even.
centerSquareCrop :: DNGFrame -> CropRect
centerSquareCrop dng =
  let w  = dngWidth dng
      h  = dngHeight dng
      s  = squareSideFor w h
      dx = (w - s) `div` 2
      dy = (h - s) `div` 2
      -- Snap offsets to even so qR stays at (even, even), qGr at
      -- (odd, even), etc. — CFA pattern identity preserved.
      dxEven = dx - (dx `mod` 2)
      dyEven = dy - (dy `mod` 2)
  in CropRect
       { cropX = dxEven
       , cropY = dyEven
       , cropW = s
       , cropH = s
       }

-- | Apply a 'CropRect' to a DNG, returning a new DNG with adjusted
-- dimensions, pixel buffer, and unchanged metadata (CFA pattern,
-- noise, calibration fields).
--
-- /Preserved/: @dngCFAPattern@, @dngBlackLevel@, @dngWhiteLevel@,
-- per-channel 'NoiseProfile', analog gain, ISO, exposure.
--
-- /Changed/: @dngWidth@, @dngHeight@, @dngPixels@ (new row-major
-- buffer of size @cropW * cropH@).
applyCropToDNG :: CropRect -> DNGFrame -> DNGFrame
applyCropToDNG rect dng
  | cropX rect == 0 && cropY rect == 0
    && cropW rect == dngWidth dng && cropH rect == dngHeight dng
  = dng   -- no-op fast path
  | otherwise =
      let w       = dngWidth dng
          srcPix  = dngPixels dng
          ww      = cropW rect
          hh      = cropH rect
          sx      = cropX rect
          sy      = cropY rect
          pix'    = VU.generate (ww * hh) $ \idx ->
            let (j, i) = idx `divMod` ww
                srcIdx = (sy + j) * w + (sx + i)
            in srcPix VU.! srcIdx :: Word16
      in dng
           { dngWidth  = ww
           , dngHeight = hh
           , dngPixels = pix'
           }

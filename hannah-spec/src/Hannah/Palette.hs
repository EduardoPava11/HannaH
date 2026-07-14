-- | Dual-representation palette: authoritative T4D (R, G, B, T) plus a
-- derived Oklab cache.  Used by 'Hannah.GIF' for the final global
-- color table (T is dropped on encode) and by perceptual-distance
-- consumers (BoxVotes, BinomialBeauty).
--
-- K-means and Euclidean-4D helpers that used to live here were
-- deleted on 2026-04-21 as part of the "align the legacy" cleanup.
-- Palette-building now goes exclusively through
-- "Hannah.PaletteScheme" (DSL) + "Hannah.PaletteScheme.Bridge" (to
-- this @Palette@ type).
module Hannah.Palette
  ( Palette
  , paletteT4D
  , paletteOklab
  , paletteCentroids
  , paletteSize
  , mkPalette
  , mkPaletteList
  , singletonPalette
  , t4dToOklab
  ) where

import qualified Data.Vector as V

import Hannah.Oklab (LinRGB (..), Oklab, linearToOklab)
import Hannah.Tesseract

-- | A palette with synchronized T4D and Oklab representations.
-- Constructor hidden; use 'mkPalette' / 'mkPaletteList'.
data Palette = Palette
  { paletteT4D   :: !(V.Vector (T4D Double))
  , paletteOklab :: !(V.Vector Oklab)
  }
  deriving (Eq, Show)

-- | Legacy accessor name used by callers that were written against
-- the mono-T4D version of 'Palette'.
paletteCentroids :: Palette -> V.Vector (T4D Double)
paletteCentroids = paletteT4D

paletteSize :: Palette -> Int
paletteSize = V.length . paletteT4D

-- | Build a palette from a vector of T4D points.  Oklab cache is
-- computed once via 't4dToOklab'.  R, G, B are clamped to @[0, 1]@
-- before the sRGB->Oklab conversion.
mkPalette :: V.Vector (T4D Double) -> Palette
mkPalette t4d = Palette t4d (V.map t4dToOklab t4d)

mkPaletteList :: [T4D Double] -> Palette
mkPaletteList = mkPalette . V.fromList

singletonPalette :: T4D Double -> Palette
singletonPalette = mkPalette . V.singleton

-- | Project a T4D sRGB+T point onto Oklab.  Oklab is a purely
-- perceptual color space with no time axis, so the T coordinate is
-- dropped here.
t4dToOklab :: T4D Double -> Oklab
t4dToOklab (T4D r g b _t) =
  let clamp = max 0 . min 1
      lin = LinRGB (srgbDecode (clamp r))
                   (srgbDecode (clamp g))
                   (srgbDecode (clamp b))
  in linearToOklab lin

srgbDecode :: Double -> Double
srgbDecode c
  | c <= 0.04045 = c / 12.92
  | otherwise    = ((c + 0.055) / 1.055) ** 2.4

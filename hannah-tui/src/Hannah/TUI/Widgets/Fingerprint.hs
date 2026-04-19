-- | Render a 'Fingerprint' (16×16 palette-indexed grid + 64 Oklab colors)
-- as a Brick 'Widget'. Uses the half-block renderer; each fingerprint
-- cell becomes a 2-wide horizontal block.
module Hannah.TUI.Widgets.Fingerprint
  ( fingerprintWidget
  ) where

import qualified Data.Vector as V
import Brick (Widget, raw)

import Hannah.Fingerprint (Fingerprint (..))
import Hannah.Oklab
import Hannah.TUI.Render.Blocks (renderImage, cellsForPlane)

-- | A 16×16 fingerprint drawn with half-blocks. The visible size is
-- 32 columns × 8 rows (each row collapses 2 pixels vertically).
fingerprintWidget :: Fingerprint -> Widget n
fingerprintWidget fp =
  let w = planeW (fpIndices fp)
      h = planeH (fpIndices fp)
      pal = fpPalette fp
      sampler px py =
        let i = planeIndex (fpIndices fp) px py
            c = pal V.! i
        in oklabToSrgb8 c
      rows = cellsForPlane w h sampler
  in raw (renderImage rows)

oklabToSrgb8 :: Oklab -> SRGB8
oklabToSrgb8 c =
  let lrgb = oklabToLinear c
  in linearToSrgb8 (clampLin lrgb)

clampLin :: LinRGB -> LinRGB
clampLin (LinRGB r g b) = LinRGB (c r) (c g) (c b)
  where c x = max 0 (min 1 x)


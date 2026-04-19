-- | Horizontal ribbon of palette chips. Selected index gets an accent
-- underline.
module Hannah.TUI.Widgets.Palette
  ( paletteRibbon
  ) where

import qualified Data.Vector as V
import Brick (Widget, raw)
import Graphics.Vty (defAttr, horizCat, char,
                     withForeColor, withBackColor, rgbColor, Color)

import Hannah.ColorDouble (OklabPalette)
import Hannah.Oklab

paletteRibbon :: Int -> OklabPalette -> Widget n
paletteRibbon selected pal =
  let chips = V.toList (V.indexed (V.map chip pal))
      chip c =
        let rgb = let (LinRGB r g b) = oklabToLinear c
                  in linearToSrgb8 (LinRGB (cl r) (cl g) (cl b))
        in toVtyColor rgb
      cl x = max 0 (min 1 x)
      cellOne (i, color) =
        let c = if i == selected
                  then char (withBackColor (withForeColor defAttr (rgbColor (94::Int) 206 185)) color) '\x2589'
                  else char (withBackColor defAttr color) ' '
        in c
  in raw (horizCat (map cellOne chips))

toVtyColor :: SRGB8 -> Color
toVtyColor (SRGB8 r g b) =
  rgbColor (fromIntegral r :: Int) (fromIntegral g :: Int) (fromIntegral b :: Int)


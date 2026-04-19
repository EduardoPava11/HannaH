-- | Stacked R/G/B histogram widget. Each channel is a horizontal row of
-- half-blocks whose upper half is the channel's color and lower half is
-- the bg.
module Hannah.TUI.Widgets.Histogram
  ( histogramWidget
  ) where

import qualified Data.Vector as V
import Brick (Widget, vBox, str, padLeft, Padding (..))
import qualified Brick as B

-- | Render three bar charts stacked. The caller supplies normalized
-- intensity per bin in [0,1]; we draw using 8 vertical-fill levels.
histogramWidget
  :: V.Vector Double  -- ^ R bins
  -> V.Vector Double  -- ^ G bins
  -> V.Vector Double  -- ^ B bins
  -> Widget n
histogramWidget r g b =
  vBox
    [ row "R" r
    , row "G" g
    , row "B" b
    ]
  where
    row label bins =
      B.hBox [ padLeft (Pad 1) (str (label <> "  ")), bar bins ]
    bar bins = str (V.toList (V.map intensityGlyph bins))

-- | Map [0,1] intensity to a vertical 1/8-block Unicode glyph.
intensityGlyph :: Double -> Char
intensityGlyph x
  | x <= 0.0  = ' '
  | x <  0.13 = '\x2581'  -- ▁
  | x <  0.25 = '\x2582'  -- ▂
  | x <  0.38 = '\x2583'  -- ▃
  | x <  0.50 = '\x2584'  -- ▄
  | x <  0.63 = '\x2585'  -- ▅
  | x <  0.75 = '\x2586'  -- ▆
  | x <  0.88 = '\x2587'  -- ▇
  | otherwise = '\x2588'  -- █

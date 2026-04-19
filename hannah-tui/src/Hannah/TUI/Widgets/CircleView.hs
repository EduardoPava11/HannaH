-- | Standalone ASCII view of the three concentric circles (r_min,
-- r_max, r_mid) + antipode dots. Used as a dedicated panel when the
-- user wants to see the geometry without the underlying slice colors.
module Hannah.TUI.Widgets.CircleView
  ( circleView
  ) where

import qualified Data.Vector as V
import Brick (Widget, raw)
import Graphics.Vty (Image, Color, defAttr, horizCat, vertCat, char,
                     withForeColor, rgbColor)
import Linear

import Hannah.TUI.Widgets.CubeSliceView (CircleOverlay (..))

-- | Render the three circles at the given terminal cell dimensions.
-- @cols@ wide, @rows@ tall; internal pixel grid is @cols \\times rows * 2@.
circleView :: Int -> Int -> CircleOverlay -> Widget n
circleView cols rows CircleOverlay{..} =
  let pxW = cols
      pxH = rows * 2
      half = fromIntegral pxW * 0.5 :: Double
      scale = coExtent / half
      classify x y =
        let u = (fromIntegral x - half) * scale
            v = -(fromIntegral y - half) * scale
            r = sqrt (u * u + v * v)
            eps = coExtent * 0.025
            onCircle rc = abs (r - rc) < eps
            onDot (V2 du dv) =
              sqrt ((u - du) ** 2 + (v - dv) ** 2) < coExtent * 0.035
        in if any onDot coDots      then Just (dotGlyph, accent)
           else if onCircle coRMid  then Just (midGlyph, mid)
           else if onCircle coRMax  then Just (maxGlyph, outer)
           else if onCircle coRMin  then Just (minGlyph, inner)
           else Nothing
      rowsV = V.generate pxH $ \y ->
                V.generate pxW (\x -> classify x y)
      imgRows = toImage rowsV
  in raw imgRows
  where
    minGlyph = '\x00B7'   -- ·
    midGlyph = '\x2218'   -- ∘
    maxGlyph = '\x25CB'   -- ○
    dotGlyph = '\x25CF'   -- ●
    inner  = rgbColor (120 :: Int) 120 130
    mid    = rgbColor ( 94 :: Int) 206 185
    outer  = rgbColor (180 :: Int) 180 190
    accent = rgbColor (245 :: Int) 180 70

-- Flatten the per-pixel classification into a half-block Image where
-- only the marked cells get colored glyphs; unmarked cells are blanks.
toImage :: V.Vector (V.Vector (Maybe (Char, Color))) -> Image
toImage px =
  let padded = if odd (V.length px)
                 then px `V.snoc` V.replicate (V.length (V.head px)) Nothing
                 else px
      pairs = [ (padded V.! i, padded V.! (i + 1))
              | i <- [0, 2 .. V.length padded - 1] ]
  in vertCat (map lineFromPair pairs)

lineFromPair
  :: (V.Vector (Maybe (Char, Color)), V.Vector (Maybe (Char, Color)))
  -> Image
lineFromPair (topRow, _botRow) =
  horizCat
    [ renderCell t
    | t <- V.toList topRow
    ]

renderCell :: Maybe (Char, Color) -> Image
renderCell Nothing         = char defAttr ' '
renderCell (Just (c, col)) = char (withForeColor defAttr col) c

-- | Half-block renderer for a 'Plane Oklab', with optional concentric
-- circles and antipode dots for the diagonal-axis view.
module Hannah.TUI.Widgets.CubeSliceView
  ( CircleOverlay (..)
  , cubeSliceWidget
  , downsampleNearest
  ) where

import Control.Applicative ((<|>))
import qualified Data.Vector as V
import Brick (Widget, raw)
import Graphics.Vty (Image, Color, defAttr, horizCat, vertCat, char,
                     withForeColor, withBackColor, rgbColor)
import Linear

import Hannah.Oklab

-- | The three circles + a list of antipode-dot positions (in chrominance
-- coordinates, same basis as the source plane).
data CircleOverlay = CircleOverlay
  { coExtent :: !Double          -- ^ half-width of the plane in (u,v) units
  , coRMin   :: !Double
  , coRMax   :: !Double
  , coRMid   :: !Double
  , coDots   :: ![V2 Double]
  }
  deriving (Eq, Show)

-- | Build a Brick widget showing the slice as half-blocks at the given
-- cell dimensions (@cols@ wide, @rows@ tall). When an overlay is
-- provided, lines for r_min, r_max, r_mid are drawn and antipode dots
-- are marked.
cubeSliceWidget :: Int -> Int -> Plane Oklab -> Maybe CircleOverlay -> Widget n
cubeSliceWidget cols rows plane overlay =
  let pxW = cols
      pxH = rows * 2       -- half-blocks double vertical resolution
      small = downsampleNearest pxW pxH plane
      imgRows = toColorRows small overlay
  in raw (renderRows imgRows)

-- | Nearest-neighbour downsample a 'Plane' to a new (w, h). Uses 'fmap'
-- from the existing 'Functor' instance, not raw index math.
downsampleNearest :: Int -> Int -> Plane a -> Plane a
downsampleNearest w h src
  | planeW src == w && planeH src == h = src
  | otherwise = planeGenerate w h $ \x y ->
      let sx = (x * planeW src) `div` max 1 w
          sy = (y * planeH src) `div` max 1 h
      in planeIndex src sx sy

-- | Convert a Plane of Oklab to rows of (Color, overlay-marker) pairs.
-- When an overlay is supplied, mark cells whose underlying (u, v)
-- coordinate is near one of the three circles.
toColorRows
  :: Plane Oklab
  -> Maybe CircleOverlay
  -> V.Vector (V.Vector (Color, Maybe Char))
toColorRows p overlay =
  V.generate (planeH p) $ \y ->
  V.generate (planeW p) $ \x ->
    let color = oklabCellColor (planeIndex p x y)
        mark  = overlay >>= markerAt p x y
    in (color, mark)

markerAt :: Plane a -> Int -> Int -> CircleOverlay -> Maybe Char
markerAt p x y CircleOverlay{..} =
  let half = fromIntegral (planeW p) * 0.5 :: Double
      scale = coExtent / half
      u = (fromIntegral x - half) * scale
      v = -(fromIntegral y - half) * scale
      r = sqrt (u * u + v * v)
      eps = coExtent * 0.015
      onCircle rc = abs (r - rc) < eps
      onDot (V2 du dv) =
        let d = sqrt ((u - du) ** 2 + (v - dv) ** 2)
        in d < coExtent * 0.03
  in case () of
      _ | any onDot coDots           -> Just '\x25CF'   -- ● antipode
        | onCircle coRMid            -> Just '\x2218'   -- ∘ mid
        | onCircle coRMin            -> Just '\x00B7'   -- · inscribed
        | onCircle coRMax            -> Just '\x25CB'   -- ○ circumscribed
        | otherwise                  -> Nothing

-- Each pair of rows collapses into one terminal line via UPPER HALF BLOCK.
renderRows :: V.Vector (V.Vector (Color, Maybe Char)) -> Image
renderRows rows =
  let padded = if odd (V.length rows)
                 then rows `V.snoc` V.replicate (V.length (V.head rows))
                                     (rgbColor (0 :: Int) 0 0, Nothing)
                 else rows
      pairs = [ (padded V.! i, padded V.! (i + 1))
              | i <- [0, 2 .. V.length padded - 1] ]
  in vertCat (map lineFromPair pairs)

lineFromPair
  :: (V.Vector (Color, Maybe Char), V.Vector (Color, Maybe Char))
  -> Image
lineFromPair (topR, botR) =
  horizCat
    [ cell t b
    | (t, b) <- zip (V.toList topR) (V.toList botR)
    ]

cell :: (Color, Maybe Char) -> (Color, Maybe Char) -> Image
cell (fgCol, topMark) (bgCol, botMark) =
  let glyph = case topMark <|> botMark of
                Just c  -> c
                Nothing -> '\x2580'
  in char (withForeColor (withBackColor defAttr bgCol) fgCol) glyph

-- | Convert an 'Oklab' value to a vty truecolor, via Oklab → linear →
-- gamma sRGB → Word8 triple. Clamps to gamut.
oklabCellColor :: Oklab -> Color
oklabCellColor c =
  let lrgb = oklabToLinear c
      SRGB8 r g b = linearToSrgb8 (clamp lrgb)
  in rgbColor (fromIntegral r :: Int)
              (fromIntegral g :: Int)
              (fromIntegral b :: Int)
  where
    clamp (LinRGB x y z) = LinRGB (cl x) (cl y) (cl z)
    cl k = max 0 (min 1 k)

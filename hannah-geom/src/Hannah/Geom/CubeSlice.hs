-- | sRGB-cube slices: perpendicular sections along one of the three
-- axes (R / G / B) or perpendicular to the black–white diagonal.
--
-- Slices are generated lazily: a 'FrameDesc' records only the axis and
-- position. 'renderSlice' materializes the slice at a caller-chosen side
-- length, so the TUI can render small (e.g. 128) while parity fixtures
-- can render large (1024).
module Hannah.Geom.CubeSlice
  ( CubeAxis (..)
  , FrameDesc (..)
  , allAxes
  , axisLabel
  , axisShortLabel
  , nextAxis
  , renderSlice
  , outsideGamut
  ) where

import qualified Data.Vector as V
import Linear

import Hannah.Geom.ChromPlane (PlaneCoord (..), unprojectRGB)
import Hannah.Geom.GamutPolygon (gamutAt, gamutContains)
import Hannah.Oklab

data CubeAxis = AxisR | AxisG | AxisB | AxisDiagonal
  deriving (Eq, Ord, Show, Enum, Bounded)

data FrameDesc = FrameDesc
  { frameAxis :: !CubeAxis
  , frameT    :: !Double   -- ^ position along the axis in @[0, 1]@
  }
  deriving (Eq, Show)

allAxes :: [CubeAxis]
allAxes = [minBound .. maxBound]

axisLabel :: CubeAxis -> String
axisLabel AxisR        = "Red"
axisLabel AxisG        = "Green"
axisLabel AxisB        = "Blue"
axisLabel AxisDiagonal = "Diagonal"

axisShortLabel :: CubeAxis -> String
axisShortLabel AxisR        = "R"
axisShortLabel AxisG        = "G"
axisShortLabel AxisB        = "B"
axisShortLabel AxisDiagonal = "D"

nextAxis :: CubeAxis -> CubeAxis
nextAxis a = case a of
  AxisR        -> AxisG
  AxisG        -> AxisB
  AxisB        -> AxisDiagonal
  AxisDiagonal -> AxisR

-- | Placeholder Oklab value used for \"outside gamut\" cells when rendering
-- the diagonal-axis slice. Low lightness, zero chrominance — reads as a
-- neutral dark grey in the TUI.
outsideGamut :: Oklab
outsideGamut = Oklab 0.08 0 0

-- | Render a 'FrameDesc' into an @n \\times n@ 'Plane' of 'Oklab' values.
renderSlice :: Int -> FrameDesc -> Plane Oklab
renderSlice side (FrameDesc axis t) = case axis of
  AxisR        -> renderChannelFixed side t $ \fg fb -> V3 t fg fb
  AxisG        -> renderChannelFixed side t $ \fg fb -> V3 fb t fg
  AxisB        -> renderChannelFixed side t $ \fg fb -> V3 fg fb t
  AxisDiagonal -> renderDiagonal      side t

-- | For the R / G / B axes, each pixel is free to take any colour in the
-- cube with one coordinate fixed — the slice is a full unit square.
renderChannelFixed
  :: Int
  -> Double
  -> (Double -> Double -> V3 Double)
  -> Plane Oklab
renderChannelFixed side _ build =
  planeGenerate side side $ \x y ->
    let u = fromIntegral x / fromIntegral (side - 1)
        v = fromIntegral y / fromIntegral (side - 1)
        rgb = build u v
    in linearToOklab (linRGBFromV3 rgb)

-- | For the diagonal axis, each pixel is in chrominance @(u, v)@ space.
-- We map screen coordinates to a symmetric square around the origin, and
-- use the gamut polygon to mask cells outside the cube.
renderDiagonal :: Int -> Double -> Plane Oklab
renderDiagonal side t =
  let gamut = gamutAt t
      -- The symmetric extent of the chrominance plane is bounded by
      -- ±(sqrt 2/3) (the largest mid-to-vertex distance for t = 1/2).
      extent = 0.9 :: Double
      half = fromIntegral side * 0.5
      scale = extent / half
  in planeGenerate side side $ \x y ->
       let u = (fromIntegral x - half) * scale
           v = -(fromIntegral y - half) * scale  -- flip y for screen-up
           pc = PlaneCoord t u v
       in if gamutContains gamut (V2 u v)
            then let V3 r g b = unprojectRGB pc
                 in linearToOklab (LinRGB (clip r) (clip g) (clip b))
            else outsideGamut
  where clip x = max 0 (min 1 x)

linRGBFromV3 :: V3 Double -> LinRGB
linRGBFromV3 (V3 r g b) = LinRGB r g b

-- Tiny helper keeping the module self-contained; mirrors what we expect
-- the TUI to call through. Not exported — for bookkeeping only.
_v :: V.Vector Int
_v = V.empty

-- | Chrominance-plane projection for the sRGB cube.
--
-- We work in /linear/ sRGB on the unit cube @[0,1]^3@. The black–white
-- diagonal direction is @n = (1,1,1)/\\sqrt{3}@. We pick an orthonormal
-- chrominance basis
--
-- @
--   u = (1, -1, 0) / \\sqrt{2}              -- red/green axis
--   v = n \\times u = (1, 1, -2) / \\sqrt{6}  -- blue axis
-- @
--
-- The Rust viewer at @haar-drop\/playground\/src\/main.rs@ uses the same
-- basis (its \"Haskell Truth\"), so the (u, v) coordinates here match
-- the ones serialized in @planes.json@.
module Hannah.Geom.ChromPlane
  ( PlaneCoord (..)
  , bwAxis
  , uAxis
  , vAxis
  , projectRGB
  , unprojectRGB
  , planeToUV
  , planeFromUV
  ) where

import Linear

-- | (t, u, v) coordinates: @t@ is the normalized lightness along the
-- black–white diagonal in @[0,1]@, @(u, v)@ is the chrominance offset.
data PlaneCoord = PlaneCoord
  { pcT :: !Double
  , pcU :: !Double
  , pcV :: !Double
  }
  deriving (Eq, Show)

-- | Unit black–white diagonal in linear RGB: @(1,1,1) / sqrt 3@.
bwAxis :: V3 Double
bwAxis = V3 s s s where s = 1.0 / sqrt 3

-- | Red/green chrominance axis: @(1, -1, 0) / sqrt 2@.
uAxis :: V3 Double
uAxis = V3 s (negate s) 0 where s = 1.0 / sqrt 2

-- | Blue chrominance axis: @(1, 1, -2) / sqrt 6@.
-- Computed as @bwAxis `cross` uAxis@ (cross product, pre-normalized).
vAxis :: V3 Double
vAxis = V3 s s (-2 * s) where s = 1.0 / sqrt 6

-- | Project a linear-RGB color into @(t, u, v)@ space.
projectRGB :: V3 Double -> PlaneCoord
projectRGB p@(V3 r g b) =
  PlaneCoord
    { pcT = (r + g + b) / 3.0
    , pcU = dot p uAxis
    , pcV = dot p vAxis
    }

-- | Inverse of 'projectRGB'. Given @(t, u, v)@, reconstruct linear RGB.
-- Note that the result may lie outside @[0,1]^3@ — it is the caller's
-- responsibility to clamp into gamut.
unprojectRGB :: PlaneCoord -> V3 Double
unprojectRGB (PlaneCoord t u v) =
  V3 1 1 1 ^* t
    + uAxis ^* u
    + vAxis ^* v

-- | Drop the lightness coordinate, returning the chrominance vector.
planeToUV :: PlaneCoord -> V2 Double
planeToUV (PlaneCoord _ u v) = V2 u v

-- | Combine a lightness and a UV point.
planeFromUV :: Double -> V2 Double -> PlaneCoord
planeFromUV t (V2 u v) = PlaneCoord t u v

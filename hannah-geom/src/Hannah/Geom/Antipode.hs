-- | Antipodal placement of children on a parent's mid circle.
--
-- The Rust graphic's cascade rule: from each parent color at lightness
-- @t@ and angle @theta@ in chrominance space, two children are placed
-- 180\xB0 apart on the mid circle @r_mid(t)@ at angles @theta@ and
-- @theta + pi@. In general @K@ children can be placed at equal angular
-- spacing; this module returns both specializations.
--
-- This is the planar, lightness-fixed degenerate of the general
-- harmonic construction in "Hannah.Geom.Harmonic":
-- @antipodePair pc@ equals @splitChildren (antipodeAsSplit pc)@ in
-- linear RGB, and the corresponding 'SHCone' has band-2 spread zero.
module Hannah.Geom.Antipode
  ( antipodePair
  , antipodeK
  , parentAngle
  , childOffset
  ) where

import qualified Data.Vector as V
import Linear
import Hannah.Geom.ChromPlane
import Hannah.Geom.Circles
import Hannah.Geom.GamutPolygon

-- | Two children at @theta@ and @theta + pi@ on the mid circle of the
-- parent's lightness plane. The children share the parent's lightness.
antipodePair :: PlaneCoord -> (PlaneCoord, PlaneCoord)
antipodePair pc@(PlaneCoord t _ _) =
  let g = gamutAt t
      r = rMid g
      theta = parentAngle pc
      a = PlaneCoord t (r * cos  theta)      (r * sin  theta)
      b = PlaneCoord t (r * cos (theta + pi)) (r * sin (theta + pi))
  in (a, b)

-- | @K@ children equally spaced on the parent's mid circle (@K >= 1@).
antipodeK :: Int -> PlaneCoord -> V.Vector PlaneCoord
antipodeK k pc@(PlaneCoord t _ _)
  | k <= 0 = V.empty
  | otherwise =
      let g = gamutAt t
          r = rMid g
          theta0 = parentAngle pc
      in V.generate k $ \j ->
           let th = theta0 + 2 * pi * fromIntegral j / fromIntegral k
           in PlaneCoord t (r * cos th) (r * sin th)

-- | Angle of the parent's chrominance offset. Zero when the parent sits
-- exactly on the BW axis (no well-defined chrominance); we return zero so
-- the canonical first child sits on the @+u@ axis.
parentAngle :: PlaneCoord -> Double
parentAngle (PlaneCoord _ u v)
  | u * u + v * v < 1e-12 = 0
  | otherwise             = atan2 v u

-- | Chrominance offset vector (U, V) of a plane coord relative to the BW
-- axis. Useful when comparing parent and child positions.
childOffset :: PlaneCoord -> V2 Double
childOffset = planeToUV

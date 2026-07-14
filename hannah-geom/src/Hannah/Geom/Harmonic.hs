-- | Geometric bindings for "Hannah.Harmonic".
--
-- Re-exports the pure harmonic types and operators, and adds
-- 'antipodeAsSplit' — the adapter that expresses the planar,
-- lightness-fixed 'antipodePair' construction from
-- "Hannah.Geom.Antipode" as a 'SymmetricSplit' in linear RGB.
--
-- This is the bridge module: every harmonic symbol used inside
-- hannah-geom (laws, future widgets) can be imported from here so
-- that callers don't have to know whether a function is pure linear
-- algebra or a geometry binding.
module Hannah.Geom.Harmonic
  ( module Hannah.Harmonic
  , antipodeAsSplit
  ) where

import Linear

import Hannah.Harmonic
import Hannah.Geom.Antipode   (parentAngle)
import Hannah.Geom.ChromPlane (PlaneCoord (..), uAxis, vAxis)
import Hannah.Geom.Circles    (rMid)
import Hannah.Geom.GamutPolygon (gamutAt)

-- | 'antipodePair' from "Hannah.Geom.Antipode" expressed as a
-- 'SymmetricSplit' in linear RGB.
--
-- @ssCenter@ is the grey point on the black–white diagonal at the
-- parent's lightness; @ssDetail@ is the mid-circle chrominance offset
-- unprojected into RGB. @splitChildren (antipodeAsSplit pc)@ equals
-- @(unprojectRGB l, unprojectRGB r)@ where @(l, r) = antipodePair pc@;
-- see law H5 in "Hannah.Geom.Laws".
antipodeAsSplit :: PlaneCoord -> SymmetricSplit (V3 Double)
antipodeAsSplit pc@(PlaneCoord t _ _) =
  let r      = rMid (gamutAt t)
      theta  = parentAngle pc
      center = V3 t t t
      detail = (uAxis ^* (r * cos theta)) ^+^ (vAxis ^* (r * sin theta))
  in SymmetricSplit center detail

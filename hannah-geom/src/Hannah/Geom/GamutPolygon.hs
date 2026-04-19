-- | The sRGB cube cut by the plane of constant lightness.
--
-- The cube @[0,1]^3@ intersected with the plane @r + g + b = 3t@ yields:
--
-- * a point at @t = 0@ (black) and @t = 1@ (white),
-- * a triangle for @0 < t < 1\/3@ and @2\/3 < t < 1@,
-- * a hexagon for @1\/3 <= t <= 2\/3@.
--
-- This module returns the polygon's chrominance @(u, v)@ vertices sorted
-- counter-clockwise by angle from the origin, so callers can treat the
-- polygon as a closed loop and compute inscribed/circumscribed circles.
module Hannah.Geom.GamutPolygon
  ( Gamut (..)
  , gamutAt
  , gamutContains
  , gamutCenter
  ) where

import qualified Data.Vector as V
import qualified Data.List as L
import Linear
import Hannah.Geom.ChromPlane

-- | Convex polygon (hexagon / triangle / point) in chrominance space,
-- vertices in counter-clockwise order around the BW axis.
newtype Gamut = Gamut { gamutVertices :: V.Vector (V2 Double) }
  deriving (Eq, Show)

-- | The gamut polygon at lightness @t \\in [0, 1]@.
gamutAt :: Double -> Gamut
gamutAt tRaw =
  let t = max 0 (min 1 tRaw)
      s = 3 * t
      -- Candidate vertices of the intersection; we filter to those with
      -- every coordinate in [0,1] and drop numerical duplicates.
      candidates
        | t <= 0 || t >= 1 = []
        | s <= 1 =
            [ V3 s 0 0, V3 0 s 0, V3 0 0 s ]
        | s >= 2 =
            [ V3 1 1 (s - 2), V3 1 (s - 2) 1, V3 (s - 2) 1 1 ]
        | otherwise =  -- 1 < s < 2: hexagon
            [ V3 (s - 1) 1 0
            , V3 0       1 (s - 1)
            , V3 0       (s - 1) 1
            , V3 (s - 1) 0 1
            , V3 1       0 (s - 1)
            , V3 1       (s - 1) 0
            ]
      uvs = [ planeToUV (projectRGB c) | c <- candidates ]
      sorted = L.sortOn polarAngle (dedup uvs)
  in Gamut (V.fromList sorted)
  where
    polarAngle (V2 u v) = atan2 v u
    dedup = go . L.sortBy (\(V2 a b) (V2 c d) -> compare (a, b) (c, d))
      where
        go []       = []
        go [x]      = [x]
        go (x:y:zs)
          | V2 dx dy <- x ^-^ y
          , dx * dx + dy * dy < 1e-12 = go (y : zs)
          | otherwise = x : go (y : zs)

-- | Centroid of the polygon (arithmetic mean of vertices).
gamutCenter :: Gamut -> V2 Double
gamutCenter (Gamut vs)
  | V.null vs = V2 0 0
  | otherwise = V.foldl' (^+^) (V2 0 0) vs ^/ fromIntegral (V.length vs)

-- | Is a point inside (or on the boundary of) the gamut polygon?
-- Uses a simple CCW cross-product test; assumes the polygon is convex
-- and its vertices are in counter-clockwise order (as produced by
-- 'gamutAt').
gamutContains :: Gamut -> V2 Double -> Bool
gamutContains (Gamut vs) p
  | V.length vs < 3 = False
  | otherwise = V.and (V.imap side vs)
  where
    n = V.length vs
    side i a =
      let b = vs V.! ((i + 1) `mod` n)
          V2 ex ey = b ^-^ a
          V2 px py = p ^-^ a
      in ex * py - ey * px >= -1e-9

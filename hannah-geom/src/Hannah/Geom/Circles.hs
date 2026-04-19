-- | Inscribed / circumscribed / mid circles of a 'Gamut'.
--
-- The Rust graphic places children at antipodes on the /mid/ circle
-- @r_mid = (r_min + r_max) / 2@; this module computes those radii.
module Hannah.Geom.Circles
  ( rMin
  , rMax
  , rMid
  , midCircleSamples
  ) where

import qualified Data.Vector as V
import Linear
import Hannah.Geom.GamutPolygon

-- | Circumscribed radius: the maximum distance from the origin to any
-- vertex. For the degenerate endpoint gamuts (single point at @t = 0/1@)
-- this is zero.
rMax :: Gamut -> Double
rMax (Gamut vs)
  | V.null vs = 0
  | otherwise = V.maximum (V.map norm vs)

-- | Inscribed radius: the shortest perpendicular distance from the origin
-- to any edge, as long as the origin lies inside the polygon. Returns 0
-- when the polygon is degenerate.
rMin :: Gamut -> Double
rMin g@(Gamut vs)
  | V.length vs < 3 = 0
  | not (gamutContains g (V2 0 0)) = 0
  | otherwise = V.minimum (V.imap dist vs)
  where
    n = V.length vs
    dist i a =
      let b = vs V.! ((i + 1) `mod` n)
      in perpDistance a b

-- | Unsigned perpendicular distance from the origin to the line through
-- two points. (Since the gamut is convex and encloses the origin, the
-- segment that minimizes this distance is the nearest edge.)
perpDistance :: V2 Double -> V2 Double -> Double
perpDistance (V2 x1 y1) (V2 x2 y2) =
  let num = abs (x1 * y2 - x2 * y1)
      dx  = x2 - x1
      dy  = y2 - y1
      den = sqrt (dx * dx + dy * dy)
  in if den < 1e-12 then 0 else num / den

-- | Mid radius: the Rust graphic's @r_mid = (r_min + r_max) / 2@.
rMid :: Gamut -> Double
rMid g = (rMin g + rMax g) * 0.5

-- | @N@ equally-spaced points on the mid circle.
midCircleSamples :: Int -> Gamut -> V.Vector (V2 Double)
midCircleSamples n g =
  let r = rMid g
  in V.generate n $ \k ->
       let theta = 2 * pi * fromIntegral k / fromIntegral n
       in V2 (r * cos theta) (r * sin theta)

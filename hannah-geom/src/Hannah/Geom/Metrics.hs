-- | Geometric measurements for the chrominance-plane gamut polygon.
--
-- Every function here is pure Haskell. The TUI reads these values to
-- display live math; the laws suite pins them to closed-form identities
-- (area > 0, compactness ≤ 1, polar round-trip, etc).
module Hannah.Geom.Metrics
  ( -- * Polygon measurements
    gamutArea
  , gamutPerimeter
  , gamutCompactness
  , gamutVertexCount
    -- * Polar coordinates
  , polar
  , fromPolar
  , toDegrees
  , toRadians
    -- * Formulas (literals used in the math panel)
  , oklabLinearToLMS
  , oklabLMSToLab
  , srgbGammaDecode
  , srgbGammaEncode
  ) where

import qualified Data.Vector as V
import Linear (V2 (..))

import Hannah.Geom.GamutPolygon (Gamut (..))

-- ---------------------------------------------------------------------
-- Polygon measurements
-- ---------------------------------------------------------------------

-- | Shoelace area of the gamut polygon. Zero for degenerate gamuts.
gamutArea :: Gamut -> Double
gamutArea (Gamut vs)
  | V.length vs < 3 = 0
  | otherwise =
      let n = V.length vs
          pairs = [ (vs V.! i, vs V.! ((i + 1) `mod` n)) | i <- [0 .. n - 1] ]
          contrib (V2 x1 y1, V2 x2 y2) = x1 * y2 - x2 * y1
      in 0.5 * abs (sum (map contrib pairs))

-- | Euclidean perimeter of the polygon.
gamutPerimeter :: Gamut -> Double
gamutPerimeter (Gamut vs)
  | V.length vs < 2 = 0
  | otherwise =
      let n = V.length vs
          pairs = [ (vs V.! i, vs V.! ((i + 1) `mod` n)) | i <- [0 .. n - 1] ]
          edge (V2 x1 y1, V2 x2 y2) =
            sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)
      in sum (map edge pairs)

-- | Isoperimetric compactness @4·π·A / P²@ in @[0, 1]@; equals @1@ for
-- a perfect circle. Regular hexagon ≈ 0.9069; triangle ≈ 0.6046.
gamutCompactness :: Gamut -> Double
gamutCompactness g =
  let p = gamutPerimeter g
  in if p <= 0 then 0 else 4 * pi * gamutArea g / (p * p)

gamutVertexCount :: Gamut -> Int
gamutVertexCount (Gamut vs) = V.length vs

-- ---------------------------------------------------------------------
-- Polar coordinates
-- ---------------------------------------------------------------------

-- | Convert a chrominance @(u, v)@ into polar @(r, θ)@ with @θ@ in
-- radians, wrapped to @(−π, π]@.
polar :: V2 Double -> (Double, Double)
polar (V2 u v) = (sqrt (u * u + v * v), atan2 v u)

-- | Inverse of 'polar'.
fromPolar :: (Double, Double) -> V2 Double
fromPolar (r, th) = V2 (r * cos th) (r * sin th)

toDegrees :: Double -> Double
toDegrees rad = rad * 180 / pi

toRadians :: Double -> Double
toRadians deg = deg * pi / 180

-- ---------------------------------------------------------------------
-- Formulas (literal identities printed in the math panel)
-- ---------------------------------------------------------------------

-- | Björn Ottosson's 2020 linear-RGB→LMS matrix, row-major.
oklabLinearToLMS :: [[Double]]
oklabLinearToLMS =
  [ [0.4122214708, 0.5363325363, 0.0514459929]
  , [0.2119034982, 0.6806995451, 0.1073969566]
  , [0.0883024619, 0.2817188376, 0.6299787005]
  ]

-- | Cube-root LMS → Lab matrix.
oklabLMSToLab :: [[Double]]
oklabLMSToLab =
  [ [ 0.2104542553,  0.7936177850, -0.0040720468]
  , [ 1.9779984951, -2.4285922050,  0.4505937099]
  , [ 0.0259040371,  0.7827717662, -0.8086757660]
  ]

-- | sRGB gamma-decode on a single 0..1 channel.
srgbGammaDecode :: Double -> Double
srgbGammaDecode c
  | c <= 0.04045 = c / 12.92
  | otherwise    = ((c + 0.055) / 1.055) ** 2.4

srgbGammaEncode :: Double -> Double
srgbGammaEncode c
  | c <= 0.0031308 = 12.92 * c
  | otherwise      = 1.055 * (c ** (1 / 2.4)) - 0.055

-- | The canonical 64 frame descriptors along a chosen cube axis.
--
-- The user picks an axis; we produce 64 descriptors at evenly-spaced
-- positions, each of which renders into a 1024×1024 'Plane Oklab' on
-- demand via 'renderSlice'.
module Hannah.Geom.Frames64
  ( framePositions
  , frames64
  , frameCount
  ) where

import qualified Data.Vector as V
import Hannah.Geom.CubeSlice

-- | Number of frames per axis.
frameCount :: Int
frameCount = 64

-- | The 64 positions along the axis: @t_i = (i + 0.5) \/ 64@ for
-- @i \\in [0, 63]@. Strictly monotonic, inside @(0, 1)@.
framePositions :: V.Vector Double
framePositions =
  V.generate frameCount $ \i ->
    (fromIntegral i + 0.5) / fromIntegral frameCount

-- | The 64 frame descriptors for a given axis.
frames64 :: CubeAxis -> V.Vector FrameDesc
frames64 axis = V.map (FrameDesc axis) framePositions

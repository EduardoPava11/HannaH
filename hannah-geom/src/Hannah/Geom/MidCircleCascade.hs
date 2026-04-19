-- | The combined geometric + histogram-peak color-doubling splitter.
--
-- Algorithm, per bucket:
--
-- 1. Convert the bucket's parent Oklab centroid to linear RGB and then
--    to its @(t, u, v)@ 'PlaneCoord'.
-- 2. Compute the two geometric anchor positions on the mid circle
--    (180° apart) at the parent's lightness.
-- 3. For each anchor, collect the reference pixels in the bucket that
--    lie within @mchsSnapRadius@ (in linear RGB) of the anchor's
--    unprojected RGB. If any do, their mean in Oklab becomes the child
--    color. Otherwise the anchor itself (converted back to Oklab) is
--    emitted unchanged.
--
-- Setting @mchsSnapRadius = 0@ disables the histogram snap and recovers
-- pure antipodal placement (see law G5).
module Hannah.Geom.MidCircleCascade
  ( MidCircleHistSplit (..)
  , oklabToPlane
  , planeToOklab
  , snapChild
  ) where

import qualified Data.Vector as V
import Linear

import Hannah.ColorDouble
import Hannah.Geom.Antipode
import Hannah.Geom.ChromPlane
import Hannah.Oklab

-- | Configuration of the geometric + histogram blended splitter.
--
--   * @mchsSnapRadius = 0@ yields pure antipodal placement (law G5).
--   * Radii around 0.02–0.10 bias children toward real image modes.
data MidCircleHistSplit = MidCircleHistSplit
  { mchsSnapRadius :: !Double
  }
  deriving (Eq, Show)

instance ColorDouble MidCircleHistSplit where
  double (MidCircleHistSplit snap) pal ref =
    let -- Pre-bucketize reference pixels so each child-anchor can only
        -- pull from its parent bucket's pixel cloud.
        buckets = bucketIndices pal ref
        pairs   = V.imap (splitBucket snap pal) buckets
        newPal  = palettePair pairs
        newIdx  = assignNearest newPal ref
    in (newPal, newIdx)

-- | Split one bucket into 2 Oklab centroids via geometric antipode +
-- optional histogram-peak snap.
splitBucket
  :: Double           -- ^ snap radius (linear RGB units)
  -> OklabPalette     -- ^ parent palette (for this bucket's centroid)
  -> Int              -- ^ bucket index
  -> V.Vector Oklab   -- ^ reference pixels assigned to this bucket
  -> (Oklab, Oklab)
splitBucket snap pal k pts =
  let parent = pal V.! k
      (aPC, bPC) = antipodePair (oklabToPlane parent)
      aColor = snapChild snap pts (planeToOklab aPC)
      bColor = snapChild snap pts (planeToOklab bPC)
  in (aColor, bColor)

-- | Convert an 'Oklab' centroid to chrominance-plane coordinates via
-- linear sRGB.
oklabToPlane :: Oklab -> PlaneCoord
oklabToPlane c =
  let LinRGB r g b = oklabToLinear c
  in projectRGB (V3 r g b)

-- | Inverse: 'PlaneCoord' back to 'Oklab' through linear sRGB. The result
-- may lie outside the sRGB gamut; we do not clamp here so the caller can
-- decide.
planeToOklab :: PlaneCoord -> Oklab
planeToOklab pc =
  let V3 r g b = unprojectRGB pc
  in linearToOklab (LinRGB r g b)

-- | Snap a geometric anchor toward the mean of nearby bucket pixels
-- within @snap@ (linear RGB units). If no pixels are within range the
-- anchor is returned unchanged.
snapChild
  :: Double
  -> V.Vector Oklab   -- ^ bucket pixels
  -> Oklab            -- ^ geometric anchor color
  -> Oklab
snapChild snap pts anchor
  | snap <= 0 || V.null pts = anchor
  | otherwise =
      let anchorRGB = let LinRGB r g b = oklabToLinear anchor in V3 r g b
          nearby = V.filter (closeEnough anchorRGB) pts
      in if V.null nearby
           then anchor
           else meanOklab nearby
  where
    rSq = snap * snap
    closeEnough :: V3 Double -> Oklab -> Bool
    closeEnough aRGB c =
      let LinRGB r g b = oklabToLinear c
          d = V3 r g b ^-^ aRGB
      in quadrance d <= rSq

meanOklab :: V.Vector Oklab -> Oklab
meanOklab v =
  let n = fromIntegral (V.length v)
      (sL, sA, sB) = V.foldl'
        (\(l, a, b) (Oklab l' a' b') -> (l + l', a + a', b + b'))
        (0, 0, 0) v
  in Oklab (sL / n) (sA / n) (sB / n)

{-# LANGUAGE FlexibleContexts #-}
-- | Dimensional harmonics for the HannaH palette journey (pure part).
--
-- Three mathematical layers sit in this module:
--
-- 1. 'SymmetricSplit' — a Haar-style pair @ssCenter +/- ssDetail@ in
--    @f a@-space. A single split is the atom of every dyadic hierarchy
--    this spec builds. Geometric bindings (e.g. the antipode-on-mid-circle
--    adapter) live in "Hannah.Geom.Harmonic".
--
-- 2. 'WalshCoeffs' + 'haarForward' — orthogonal bases on dyadic groups
--    of size @2^n@. The HannaH 256-color palette is addressed by 8-bit
--    'DyadicCode' values with a 'BitLayout' splitting those bits across
--    {origin | split | frame}.
--
-- 3. 'SHCone' — truncated spherical-harmonic moments (bands 0\/1\/2) of
--    a direction distribution anchored at a cube corner.
--
-- Everything here is pure linear algebra; palette-pipeline use lives in
-- "Hannah.PaletteJourney" (Paths A and B) and "Hannah.PaletteSpine"
-- (Path C). See @docs\/harmonic-journey-paths.md@ for the full
-- pipeline map. The R·G·B·T algebra these paths travel through is
-- formalised by the classes in "Hannah.Channel".
--
-- === Research references
--
-- * Haar, A. (1909). /Zur Theorie der orthogonalen Funktionensysteme/.
--   Math. Ann. 69:331–371. The 1909 paper that introduced the Haar
--   basis; our 'haarForward' is the multi-level discrete form.
--
-- * Archibald, R. & Whitney, B. (2024). /Haar-Like Wavelets on
--   Hierarchical Trees/. J. Sci. Comput. 99:3.
--   <https:\/\/link.springer.com\/article\/10.1007\/s10915-024-02466-9>.
--   Generalises the Haar construction to arbitrary hierarchical trees
--   (not just power-of-two balanced dyadic); directly applicable to
--   the unbalanced 'Hannah.PaletteJourney.Types.JourneyTree' the
--   builder produces when buckets terminate early.
--
-- * Murtagh, F. (2007). /The Haar Wavelet Transform of a Dendrogram/.
--   J. Classif. 24:3–32.
--   <https:\/\/link.springer.com\/article\/10.1007\/s00357-007-0007-9>.
--   A dendrogram is a rooted binary tree with node heights —
--   structurally identical to 'Hannah.PaletteJourney.Types.JourneyTree'.
--
-- * Nadler, B., Srebro, N. & Zeevi, A. /Multiscale Wavelets on Trees,
--   Graphs and High-Dimensional Data/. Foundational for tree-native
--   wavelet constructions.
--
-- * Sloan, P.-P. (2008). /Stupid Spherical Harmonics (SH) Tricks/.
--   <https:\/\/www.ppsloan.org\/publications\/StupidSH36.pdf>. Source
--   for our truncated-band 'SHCone' layout.
module Hannah.Harmonic
  ( -- * sRGB cube origins
    Origin (..)
  , originRGB
    -- * Haar-style symmetric splits
  , SymmetricSplit (..)
  , splitChildren
  , collapseChildren
  , reflectViaDetail
    -- * Dyadic hypercube addressing
  , DyadicCode (..)
  , BitLayout (..)
  , defaultLayout
  , layoutTotalBits
  , layoutCardinality
  , sliceBits
  , assembleBits
    -- * Walsh–Hadamard transform (natural-order, unnormalized)
  , WalshCoeffs (..)
  , walshForward
  , walshInverse
    -- * Multi-level discrete Haar transform
  , haarForward
  , haarInverse
    -- * Spherical-harmonic cone
  , SHCone (..)
  , shConeEmpty
  , shProjectCone
  , shConeAxis
  , shConeHalfAngle
  ) where

import Data.Bits (shiftL, shiftR, (.&.))
import qualified Data.Vector as V
import Linear

------------------------------------------------------------------------
-- Origins
------------------------------------------------------------------------

-- | The two sRGB cube corners that anchor the palette journey.
data Origin = White | Black
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Linear-RGB coordinates of an origin corner.
originRGB :: Origin -> V3 Double
originRGB White = V3 1 1 1
originRGB Black = V3 0 0 0

------------------------------------------------------------------------
-- Symmetric splits
------------------------------------------------------------------------

-- | A Haar-style symmetric pair in @f a@-space. Children are
-- @ssCenter ^+^ ssDetail@ and @ssCenter ^-^ ssDetail@; iterating
-- splits builds a binary tree whose leaves are addressable by a
-- 'DyadicCode'. Instantiated at @V3 Double@ for pure-color splits
-- and @V4 Double@ for RGBT splits that move in Time too.
data SymmetricSplit v = SymmetricSplit
  { ssCenter :: !v
  , ssDetail :: !v
  }
  deriving (Eq, Show, Functor)

-- | Reconstruct the two children. Left child uses @+@, right uses @-@.
splitChildren
  :: (Additive f, Num a)
  => SymmetricSplit (f a) -> (f a, f a)
splitChildren (SymmetricSplit c d) = (c ^+^ d, c ^-^ d)

-- | Inverse of 'splitChildren': centre = (left + right)/2,
-- detail = (left - right)/2.
collapseChildren
  :: (Additive f, Fractional a)
  => (f a, f a) -> SymmetricSplit (f a)
collapseChildren (l, r) =
  SymmetricSplit
    { ssCenter = fmap (/ 2) (l ^+^ r)
    , ssDetail = fmap (/ 2) (l ^-^ r)
    }

-- | Householder-style reflection: mirror the input point across the
-- hyperplane through 'ssCenter' orthogonal to 'ssDetail'. When detail
-- is the zero vector the function is the identity.
reflectViaDetail :: V3 Double -> SymmetricSplit (V3 Double) -> V3 Double
reflectViaDetail x (SymmetricSplit c d)
  | dd < 1e-18 = x
  | otherwise  = x ^-^ ((2 * k) *^ d)
  where
    dd = dot d d
    k  = dot (x ^-^ c) d / dd

------------------------------------------------------------------------
-- Dyadic hypercube addressing
------------------------------------------------------------------------

-- | Index into a @2^n@-leaf dyadic palette. Always non-negative and
-- less than @2 ^ 'layoutTotalBits'@.
newtype DyadicCode = DyadicCode { unDyadicCode :: Int }
  deriving (Eq, Ord, Show)

-- | Bit-budget across the three palette axes: origin (White vs
-- Black), split (dyadic-tree leaf within an origin), and frame
-- (index inside a 4-frame group). The three widths sum to the total
-- bit-width of a 'DyadicCode'.
data BitLayout = BitLayout
  { blOrigin :: !Int
  , blSplit  :: !Int
  , blFrame  :: !Int
  }
  deriving (Eq, Show)

-- | Canonical layout: @origin(1) | split(5) | frame(2)@ = 8 bits,
-- addressing the 256 colors of a 4-frame group with 32 leaves per
-- origin subtree.
defaultLayout :: BitLayout
defaultLayout = BitLayout 1 5 2

-- | Total bit-width of a code under this layout.
layoutTotalBits :: BitLayout -> Int
layoutTotalBits (BitLayout o s f) = o + s + f

-- | Number of addressable leaves = @2 ^ layoutTotalBits@.
layoutCardinality :: BitLayout -> Int
layoutCardinality l = 1 `shiftL` layoutTotalBits l

-- | Split a code into @(origin, split, frame)@ integer fields. Bits
-- are packed LSB-first in the order origin, split, frame.
sliceBits :: BitLayout -> DyadicCode -> (Int, Int, Int)
sliceBits (BitLayout o s _) (DyadicCode code) =
  let oMask  = (1 `shiftL` o) - 1
      sMask  = (1 `shiftL` s) - 1
      origin = code .&. oMask
      splitB = (code `shiftR` o) .&. sMask
      frame  = code `shiftR` (o + s)
  in (origin, splitB, frame)

-- | Inverse of 'sliceBits': pack the three integer fields back into a
-- code under the given layout.
assembleBits :: BitLayout -> (Int, Int, Int) -> DyadicCode
assembleBits (BitLayout o s _) (origin, splitB, frame) =
  DyadicCode $
    origin
      + (splitB `shiftL` o)
      + (frame  `shiftL` (o + s))

------------------------------------------------------------------------
-- Walsh–Hadamard transform (natural-order, unnormalized)
------------------------------------------------------------------------

-- | Walsh–Hadamard coefficient vector.
newtype WalshCoeffs v = WalshCoeffs { unWalshCoeffs :: V.Vector v }
  deriving (Eq, Show, Functor)

-- | Natural-order Fast-Walsh–Hadamard transform, unnormalized.
-- Requires the input length to be a power of two.
--
-- Parseval (unnormalized): @sum ||c||^2 (walshForward v) =
-- N * sum ||x||^2 v@ where @N = length v@.
walshForward
  :: (Additive f, Num a)
  => V.Vector (f a) -> WalshCoeffs (f a)
walshForward v0 = WalshCoeffs (fwht v0)
  where
    fwht v
      | V.length v <= 1 = v
      | otherwise =
          let half  = V.length v `div` 2
              lo    = V.slice 0    half v
              hi    = V.slice half half v
              sums  = V.zipWith (^+^) lo hi
              diffs = V.zipWith (^-^) lo hi
          in fwht sums V.++ fwht diffs

-- | Inverse of 'walshForward' (unnormalized): a second forward pass
-- recovers @N * input@.
walshInverse
  :: (Additive f, Num a)
  => WalshCoeffs (f a) -> V.Vector (f a)
walshInverse (WalshCoeffs v) = unWalshCoeffs (walshForward v)

------------------------------------------------------------------------
-- Multi-level discrete Haar transform (unnormalized)
------------------------------------------------------------------------

-- | Pyramidal discrete Haar transform. Output length equals input
-- length (a power of two). Layout: the first element is the top-level
-- lowpass residual; the next @2^k@ elements are the level-@k@ detail
-- coefficients.
haarForward
  :: (Additive f, Num a)
  => V.Vector (f a) -> V.Vector (f a)
haarForward v
  | V.length v <= 1 = v
  | otherwise =
      let half = V.length v `div` 2
          avg  = V.generate half $ \i ->
                   (v V.! (2*i)) ^+^ (v V.! (2*i+1))
          diff = V.generate half $ \i ->
                   (v V.! (2*i)) ^-^ (v V.! (2*i+1))
      in haarForward avg V.++ diff

-- | Inverse of 'haarForward'.
haarInverse
  :: (Additive f, Fractional a)
  => V.Vector (f a) -> V.Vector (f a)
haarInverse v
  | V.length v <= 1 = v
  | otherwise =
      let n     = V.length v
          half  = n `div` 2
          lower = haarInverse (V.slice 0 half v)
          diff  = V.slice half half v
          halfU w = fmap (/ 2) w
      in V.generate n $ \i ->
           let (k, r) = i `divMod` 2
               avgK   = lower V.! k
               dK     = diff  V.! k
           in if r == 0 then halfU (avgK ^+^ dK) else halfU (avgK ^-^ dK)

------------------------------------------------------------------------
-- Spherical-harmonic cone
------------------------------------------------------------------------

-- | Truncated spherical-harmonic cone summarizing a directional
-- distribution anchored at a cube corner. Band 0 is probability mass,
-- band 1 is mean-direction coefficient, band 2 is the symmetric
-- second-moment matrix.
data SHCone = SHCone
  { shApex   :: !Origin
  , shBand0  :: !Double
  , shBand1  :: !(V3 Double)
  , shBand2  :: !(V3 (V3 Double))
  , shWeight :: !Double
  }
  deriving (Eq, Show)

-- | Empty cone at the given apex.
shConeEmpty :: Origin -> SHCone
shConeEmpty o = SHCone
  { shApex   = o
  , shBand0  = 0
  , shBand1  = V3 0 0 0
  , shBand2  = V3 (V3 0 0 0) (V3 0 0 0) (V3 0 0 0)
  , shWeight = 0
  }

-- | Project a bag of direction samples (relative to the cube corner)
-- onto the band-0/1/2 SH moments. An empty bag yields 'shConeEmpty'.
shProjectCone :: Origin -> V.Vector (V3 Double) -> SHCone
shProjectCone o pts
  | V.null valid = shConeEmpty o
  | otherwise    = SHCone
      { shApex   = o
      , shBand0  = n
      , shBand1  = totalV ^/ n
      , shBand2  = fmap (fmap (/ n)) sumM
      , shWeight = n
      }
  where
    valid  = V.filter (\p -> dot p p > 1e-18) pts
    n      = fromIntegral (V.length valid)
    totalV = V.foldl' (^+^) (V3 0 0 0) valid
    zero3  = V3 (V3 0 0 0) (V3 0 0 0) (V3 0 0 0)
    sumM   = V.foldl' (\m p -> addM m (outerV3 p p)) zero3 valid

-- | Mean-direction unit vector, or the zero vector for a null cone.
shConeAxis :: SHCone -> V3 Double
shConeAxis c =
  let b1 = shBand1 c
      m  = norm b1
  in if m < 1e-18 then V3 0 0 0 else b1 ^/ m

-- | Approximate half-angle: @atan2 (sqrt (tr(b2) - ||b1||^2)) ||b1||@.
-- Returns @pi/2@ for a degenerate cone.
shConeHalfAngle :: SHCone -> Double
shConeHalfAngle c
  | m < 1e-18 = pi / 2
  | otherwise = atan2 (sqrt perpVar) m
  where
    m       = norm (shBand1 c)
    V3 (V3 a _ _) (V3 _ b _) (V3 _ _ d) = shBand2 c
    tr      = a + b + d
    perpVar = max 0 (tr - m * m)

outerV3 :: V3 Double -> V3 Double -> V3 (V3 Double)
outerV3 (V3 a b c) (V3 x y z) =
  V3 (V3 (a*x) (a*y) (a*z))
     (V3 (b*x) (b*y) (b*z))
     (V3 (c*x) (c*y) (c*z))

addM :: V3 (V3 Double) -> V3 (V3 Double) -> V3 (V3 Double)
addM (V3 r0 r1 r2) (V3 s0 s1 s2) = V3 (r0 ^+^ s0) (r1 ^+^ s1) (r2 ^+^ s2)

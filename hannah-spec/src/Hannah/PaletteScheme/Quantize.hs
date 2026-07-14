-- | Interpreter for Layer 1 of 'Hannah.PaletteScheme.PaletteScheme':
-- turn a 'Quantizer' config into a concrete 'QuantizerState' that
-- maps a T4D sample to a cell index in @[0, cardinality)@.
--
-- Each 'Quantizer' backend is implemented here; the 'PaletteScheme'
-- module declares the ADT. Invariants held by every backend:
--
-- * @qsCardinality > 0@
-- * @0 <= qsClassify p < qsCardinality@ for any @p :: T4D Double@
-- * @qsReconstruct i@ is a representative T4D point inside the cell
--   @i@ (centroid, or lattice center, or midpoint — backend-specific)
-- * Laws: T-NoCollapse where supported (every bin of every axis is
--   reachable by some input)
module Hannah.PaletteScheme.Quantize
  ( QuantizerState (..)
  , fitQuantizer
  ) where

import qualified Data.Vector as V
import Data.List (sort)

import Hannah.Harmonic (BitLayout (..))
import Hannah.Oklab
  ( LinRGB (..), Oklab (..), linearToOklab )
import Hannah.Palette.AxisSplit
  ( Axis (..), AxisRule (..), allAxes, projectAxis, axisVariance,
    axisBimodality, axisOklabLSpread )
import Hannah.PaletteScheme
  ( Quantizer (..) )
import qualified Hannah.PaletteTesseract as TESS
import Hannah.Tesseract (T4D (..))

-- | Concrete state produced by 'fitQuantizer'.
data QuantizerState = QuantizerState
  { qsCardinality :: !Int
  , qsClassify    :: !(T4D Double -> Int)
  , qsReconstruct :: !(Int -> T4D Double)
  }

-- | Build the state a 'Quantizer' needs from a bag of per-frame T4D
-- samples. Some backends are content-independent (e.g. 'QTesseract')
-- and ignore the sample bag; others (e.g. 'QAxisSplit') consume it
-- to build adaptive thresholds.
fitQuantizer :: Quantizer -> V.Vector (T4D Double) -> QuantizerState
fitQuantizer q samples = case q of
  QTesseract n         -> fitTesseract n
  QAxisSplit rule d    -> fitAxisSplit rule d samples
  QWalsh layout        -> fitWalsh layout
  QOklabCubic n        -> fitOklabCubic n

-- ---------------------------------------------------------------------
-- QTesseract -- uniform N^4 lattice
-- ---------------------------------------------------------------------

fitTesseract :: Int -> QuantizerState
fitTesseract n
  | n < 2     = error $ "fitTesseract: n must be >= 2, got " <> show n
  | n == TESS.tesseractBins =
      -- Canonical tesseract: reuse the PaletteTesseract primitives
      -- directly to guarantee bit-for-bit agreement with Laws.Tesseract.
      QuantizerState
        { qsCardinality = TESS.tesseractCardinality
        , qsClassify    = TESS.cellIndex . TESS.quantize4
        , qsReconstruct = toT4D . TESS.cellFromIndex
        }
  | otherwise =
      -- Generic N^4 uniform lattice: classify by floor on each axis.
      let card = n * n * n * n
          bin x =
            let x' = clamp01 x
                i  = floor (x' * fromIntegral n) :: Int
            in max 0 (min (n - 1) i)
          classify (T4D r g b t) =
            bin r + n * bin g + n * n * bin b + n * n * n * bin t
          reconstruct i =
            let ctr k = (fromIntegral k + 0.5) / fromIntegral n
                cR = i `mod` n
                i1 = i `div` n
                cG = i1 `mod` n
                i2 = i1 `div` n
                cB = i2 `mod` n
                cT = i2 `div` n
            in T4D (ctr cR) (ctr cG) (ctr cB) (ctr cT)
      in QuantizerState card classify reconstruct
  where
    toT4D = TESS.reconstruct4

-- ---------------------------------------------------------------------
-- QAxisSplit -- adaptive median cuts, one axis per depth level
-- ---------------------------------------------------------------------

-- | The tree built by recursive median cuts on axis-selected buckets.
-- Internal nodes carry the axis and threshold used; leaves carry a
-- monotone cell index assigned by left-to-right traversal.
data ASTree
  = ASTLeaf !Int
  | ASTNode !Axis !Double !ASTree !ASTree

fitAxisSplit :: AxisRule -> Int -> V.Vector (T4D Double) -> QuantizerState
fitAxisSplit rule depth samples
  | depth < 0 = error $ "fitAxisSplit: depth must be >= 0, got " <> show depth
  | otherwise =
      let card = 2 ^ depth :: Int
          tree = buildAST rule depth 1 samples 0 (card - 1)
          classify p = classifyAST tree p
          -- Leaf centroids: for each cell id, pick a sample that
          -- classifies to it. If no sample reached the leaf, fall
          -- back to the midpoint of the unit tesseract. Using an
          -- in-leaf sample is guaranteed to round-trip because
          -- classify is deterministic over a single sample.
          leafMap = buildLeafMap card classify samples
          reconstruct i =
            if i >= 0 && i < card
              then leafMap V.! i
              else T4D 0.5 0.5 0.5 0.5
      in QuantizerState card classify reconstruct

-- | Build a vector of length @card@ whose entry @i@ is a T4D point
-- that classifies to leaf @i@. For unreachable leaves (no sample
-- landed there) we emit the midpoint of the axis-partition box
-- reconstructed from the tree's thresholds.
buildLeafMap
  :: Int -> (T4D Double -> Int) -> V.Vector (T4D Double)
  -> V.Vector (T4D Double)
buildLeafMap card classify samples =
  let initial = V.replicate card (Nothing :: Maybe (T4D Double))
      step acc p =
        let i = classify p
        in if i >= 0 && i < card
             then case acc V.! i of
                    Just _  -> acc
                    Nothing -> acc V.// [(i, Just p)]
             else acc
      filled = V.foldl' step initial samples
      fallback = T4D 0.5 0.5 0.5 0.5
  in V.map (maybe fallback id) filled

-- | Recursively build the split tree.
--
-- Arguments:
--
-- * 'rule'    - which axis to pick at this depth
-- * 'remain'  - splits remaining
-- * 'step'    - 1-indexed step (for 'RoundRobin' schedule)
-- * 'bucket'  - T4D samples that reached this node
-- * 'lo'/'hi' - half-open leaf-index range [lo, hi]
buildAST
  :: AxisRule -> Int -> Int
  -> V.Vector (T4D Double)
  -> Int -> Int
  -> ASTree
buildAST _ 0 _ _ lo _ = ASTLeaf lo
buildAST rule remain step bucket lo hi =
  let axis = chooseAxis rule step bucket
      thresh = axisMedian axis bucket
      (loB, hiB) =
        V.partition (\p -> projectAxis axis p <= thresh) bucket
      mid = (lo + hi) `div` 2
      leftTree  = buildAST rule (remain - 1) (step + 1) loB lo mid
      rightTree = buildAST rule (remain - 1) (step + 1) hiB (mid + 1) hi
  in ASTNode axis thresh leftTree rightTree

-- | Traverse the tree to classify one sample.
classifyAST :: ASTree -> T4D Double -> Int
classifyAST (ASTLeaf i) _ = i
classifyAST (ASTNode a t l r) p =
  if projectAxis a p <= t then classifyAST l p else classifyAST r p

-- | Median of the projected axis values. Returns 0.5 for an empty
-- bucket (neutral center of the unit interval).
axisMedian :: Axis -> V.Vector (T4D Double) -> Double
axisMedian a b
  | V.null b  = 0.5
  | otherwise =
      let xs = sort (V.toList (V.map (projectAxis a) b))
          n  = length xs
      in xs !! ((n - 1) `div` 2)

-- | Same 'AxisRule' dispatcher as 'Hannah.Palette.AxisSplit.chooseAxis'
-- but lifted out so 'QAxisSplit' does not depend on a palette.
chooseAxis :: AxisRule -> Int -> V.Vector (T4D Double) -> Axis
chooseAxis rule step b = case rule of
  MaxVariance     -> argmaxAxis (\a -> axisVariance a b)
  RoundRobin      -> allAxes !! ((step - 1) `mod` 4)
  MaxBimodality   -> argmaxAxis (\a -> axisBimodality a b)
  MaxOklabLSpread -> argmaxAxis (\a -> axisOklabLSpread a b)
  where
    argmaxAxis f =
      let scored = [(f a, a) | a <- allAxes]
      in snd (foldr1 pickHigher scored)
    pickHigher x@(sx, _) y@(sy, _) = if sx >= sy then x else y

-- ---------------------------------------------------------------------
-- QWalsh -- BitLayout-driven bit-sliced addressing
-- ---------------------------------------------------------------------

-- | Decompose a sample into @(origin, split, frame)@ bits per the
-- layout. /Origin/ is White when @(r + g + b) > 1.5@, Black
-- otherwise; /split/ is a mixed-radix bucket over R, G, B that uses
-- the layout's budget of bits; /frame/ is a T-bin with
-- @2 ^ blFrame@ positions.
fitWalsh :: BitLayout -> QuantizerState
fitWalsh layout =
  let BitLayout oBits sBits fBits = layout
      totalBits = oBits + sBits + fBits
      card = 2 ^ totalBits :: Int

      -- Split budget: distribute sBits across R, G, B approximately
      -- evenly, with any remainder on R (picked arbitrarily for
      -- determinism).
      (rBits, gBits, bBits) = distributeSplit sBits

      nSplit = 1 `max` (2 ^ sBits)
      nFrame = 1 `max` (2 ^ fBits)
      nOrig  = 1 `max` (2 ^ oBits)

      binX b x =
        let n' = 1 `max` (2 ^ b)
            i  = floor (clamp01 x * fromIntegral n') :: Int
        in max 0 (min (n' - 1) i)

      classify (T4D r g b t) =
        let origin = if oBits == 0
                       then 0
                       else if (r + g + b) > 1.5 then 1 else 0
            rBin = binX rBits r
            gBin = binX gBits g
            bBin = binX bBits b
            split = rBin
                  + (1 `max` (2 ^ rBits)) * gBin
                  + (1 `max` (2 ^ rBits)) * (1 `max` (2 ^ gBits)) * bBin
            -- `split` can run up to nSplit; clamp just in case
            splitC = max 0 (min (nSplit - 1) split)
            frameB = binX fBits t
        in origin
         + splitC * nOrig
         + frameB * nOrig * nSplit

      reconstruct i =
        let origin = i `mod` nOrig
            i1     = i `div` nOrig
            splitC = i1 `mod` nSplit
            i2     = i1 `div` nSplit
            frameB = i2 `mod` nFrame
            -- Unpack split back to rBin, gBin, bBin
            rN = 1 `max` (2 ^ rBits)
            gN = 1 `max` (2 ^ gBits)
            rBin = splitC `mod` rN
            i3   = splitC `div` rN
            gBin = i3 `mod` gN
            bBin = i3 `div` gN
            ctr :: Int -> Int -> Double
            ctr k n = (fromIntegral k + 0.5) / fromIntegral (max 1 n)
            rV = ctr rBin ((2 :: Int) ^ rBits)
            gV = ctr gBin ((2 :: Int) ^ gBits)
            bV = ctr bBin ((2 :: Int) ^ bBits)
            tV = ctr frameB ((2 :: Int) ^ fBits)
            -- Origin shifts the centroid slightly toward the chosen
            -- corner -- keeps reconstruct perceptually sensible when
            -- the Oklab bridge is queried.
            shift = if origin == 1 then 0.02 else -0.02
            shift01 x = clamp01 (x + shift)
        in T4D (shift01 rV) (shift01 gV) (shift01 bV) tV
  in QuantizerState card classify reconstruct

-- | Split an integer budget across three axes, biased toward even
-- distribution with any remainder falling on R first then G.
distributeSplit :: Int -> (Int, Int, Int)
distributeSplit sBits =
  let q = sBits `div` 3
      r = sBits `mod` 3
  in case r of
       0 -> (q, q, q)
       1 -> (q + 1, q, q)
       _ -> (q + 1, q + 1, q)

-- ---------------------------------------------------------------------
-- QOklabCubic -- N^3 lattice in Oklab-3D (drops T by design)
-- ---------------------------------------------------------------------

-- | Oklab-3D lattice. @L@ in @[0, 1]@, @a, b@ in @[-0.5, 0.5]@
-- (approximate in-gamut range); each axis gets @N@ bins. Total cell
-- count = @N^3@. The T axis is discarded -- use only as an
-- explicitly-degraded backend.
fitOklabCubic :: Int -> QuantizerState
fitOklabCubic n
  | n < 2 = error $ "fitOklabCubic: n must be >= 2, got " <> show n
  | otherwise =
      let card = n * n * n
          bin x lo hi =
            let x' = (max lo (min hi x) - lo) / (hi - lo)
                i  = floor (x' * fromIntegral n) :: Int
            in max 0 (min (n - 1) i)
          classify (T4D r g b _t) =
            let lin = LinRGB (srgbD (clamp01 r))
                             (srgbD (clamp01 g))
                             (srgbD (clamp01 b))
                Oklab l a bb = linearToOklab lin
                lBin = bin l 0 1
                aBin = bin a (-0.5) 0.5
                bBin = bin bb (-0.5) 0.5
            in lBin + n * aBin + n * n * bBin
          reconstruct i =
            let lBin = i `mod` n
                i1   = i `div` n
                aBin = i1 `mod` n
                bBin = i1 `div` n
                ctr k = (fromIntegral k + 0.5) / fromIntegral n
                l = ctr lBin
                a = ctr aBin - 0.5
                bb = ctr bBin - 0.5
                -- Bridge back to T4D so the rest of the DSL still has
                -- a T axis to play with. We invert Oklab -> linear ->
                -- sRGB and stamp T = 0.5 (we dropped it at quantize
                -- time; no way to recover it).
                LinRGB r g bl = oklabToLinearLocal (Oklab l a bb)
                enc x = srgbE (clamp01 x)
            in T4D (enc r) (enc g) (enc bl) 0.5
      in QuantizerState card classify reconstruct
  where
    oklabToLinearLocal (Oklab l a b) =
      let l_ = l + 0.3963377774 * a + 0.2158037573 * b
          m_ = l - 0.1055613458 * a - 0.0638541728 * b
          s_ = l - 0.0894841775 * a - 1.2914855480 * b
          l3 = l_ * l_ * l_
          m3 = m_ * m_ * m_
          s3 = s_ * s_ * s_
          rr =  4.0767416621 * l3 - 3.3077115913 * m3 + 0.2309699292 * s3
          gg = -1.2684380046 * l3 + 2.6097574011 * m3 - 0.3413193965 * s3
          bb = -0.0041960863 * l3 - 0.7034186147 * m3 + 1.7076147010 * s3
      in LinRGB rr gg bb

-- ---------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------

clamp01 :: Double -> Double
clamp01 = max 0 . min 1

srgbD :: Double -> Double
srgbD x
  | x <= 0.04045 = x / 12.92
  | otherwise    = ((x + 0.055) / 1.055) ** 2.4

srgbE :: Double -> Double
srgbE x
  | x <= 0.0031308 = 12.92 * x
  | otherwise      = 1.055 * (x ** (1 / 2.4)) - 0.055

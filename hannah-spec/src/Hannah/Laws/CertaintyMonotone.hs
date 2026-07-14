-- | The Certainty-Monotone Theorem.
--
-- /Statement./ Palette selection is monotone in sample certainty. A
-- sample's influence on the palette scales as @1 / sigma^2@ (its
-- Fisher information). Concretely:
--
--   * When all samples have equal sigma, certainty-weighted selection
--     reduces to population-weighted selection — no free lunch.
--   * Lowering one sample's sigma (more certain) weakly increases the
--     weight of its cell, never decreases any other cell's weight.
--   * Raising a sample's sigma toward infinity drives its contribution
--     toward zero; in the limit the cell receives no support from
--     that sample.
--
-- This module witnesses those claims on 'Hannah.PaletteTesseract4Color'.
-- The inverse-variance combiner used here is the same one
-- 'weightedMeanU' uses in "Hannah.Sensor.Uncertainty", so the theorem
-- is consistent with the existing Uncertainty laws.
module Hannah.Laws.CertaintyMonotone (laws) where

import qualified Data.Vector         as V
import qualified Data.Vector.Unboxed as VU
import           Test.QuickCheck

import           Hannah.Color
import           Hannah.Histogram
import           Hannah.PaletteTesseract4Color
import           Hannah.Sensor.Uncertainty
import           Hannah.Tesseract5D (T5D (..))

laws :: [(String, Property)]
laws =
  [ ("CertaintyMonotone: equal-sigma samples reduce to population count (order preserved)",
     property prop_equalSigmaEqualsPopulationOrder)
  , ("CertaintyMonotone: a zero-sigma sample dominates its cell's weight",
     property prop_zeroSigmaDominates)
  , ("CertaintyMonotone: large sigma sample contributes a vanishing weight",
     property prop_largeSigmaVanishes)
  , ("CertaintyMonotone: certainty fitter is deterministic on identical input",
     property prop_certaintyDeterministic)
  , ("CertaintyMonotone: Histogram totalCount counts every sample exactly once",
     property prop_histogramConservation)
  , ("CertaintyMonotone: Histogram binIndex stays within bounds on unit-domain input",
     property prop_histogramBoundsHold)
  ]

-- ---------------------------------------------------------------------
-- Witnesses
-- ---------------------------------------------------------------------

genColor4Unit :: Gen (Color4 Double)
genColor4Unit = Color4 <$> choose (0, 1) <*> choose (0, 1)
                       <*> choose (0, 1) <*> choose (0, 1)

genColor4U :: Double -> Gen (Color4 (Uncertain Double))
genColor4U sigma = do
  Color4 r gr gb b <- genColor4Unit
  pure (Color4 (Uncertain r sigma) (Uncertain gr sigma)
               (Uncertain gb sigma) (Uncertain b sigma))

-- | When every sample has the same sigma, the certainty histogram is
-- a uniform /scalar multiple/ of the population histogram. So the
-- ranking produced by 'fitCertaintyWeightedCells' must equal the
-- ranking produced by 'fitPopulationCells'.
prop_equalSigmaEqualsPopulationOrder :: Property
prop_equalSigmaEqualsPopulationOrder = forAll (choose (1, 64 :: Int)) $ \n ->
  forAll (vectorOf n (genColor4U 0.5)) $ \usamples ->
    let pts      = V.fromList usamples
        k        = 16
        palC     = fitCertaintyWeightedCells k pts
        palP     = fitPopulationCells k (V.map (fmap uValue) pts)
    in p4cCells palC === p4cCells palP

-- | A sample with sigma=0 contributes @1 / sigmaFloor@ which is a very
-- large weight (by design). With a single zero-sigma sample and 31
-- large-sigma samples in different cells, the zero-sigma sample's
-- cell is the top-ranked.
prop_zeroSigmaDominates :: Property
prop_zeroSigmaDominates = forAll (choose (2, 16 :: Int)) $ \nOther ->
  -- Pick one "oracle" point with sigma=0 at a distinctive cell corner.
  let oracle = Color4 (Uncertain 0.125 0) (Uncertain 0.125 0)
                      (Uncertain 0.125 0) (Uncertain 0.125 0)
      -- Other points scattered with very large sigma at different bins.
      others =
        [ Color4 (Uncertain 0.625 10) (Uncertain 0.625 10)
                 (Uncertain 0.625 10) (Uncertain 0.625 10)
        | _ <- [1 .. nOther]
        ]
      pal    = fitCertaintyWeightedCells 8 (V.fromList (oracle : others))
      topCell = V.head (p4cCells pal)
      expected = quantizeColor4 (Color4 0.125 0.125 0.125 0.125)
  in cell4Index topCell === cell4Index expected

-- | With a large-sigma sample, the cell weight contributed is
-- @1 / sigma^2@ which is tiny. Adding or removing such a sample
-- barely changes the histogram mass at that cell; in the limit
-- sigma -> inf its contribution is exactly zero.
prop_largeSigmaVanishes :: Property
prop_largeSigmaVanishes =
  let hugeSigma  = Color4 (Uncertain 0.5 1e6) (Uncertain 0.5 1e6)
                          (Uncertain 0.5 1e6) (Uncertain 0.5 1e6)
      withHuge   = V.fromList [hugeSigma]
      hist       = certaintyHistogram withHuge
      totalMass  = VU.sum hist
  in counterexample ("totalMass = " <> show totalMass)
       (totalMass < 1.0e-6)

prop_certaintyDeterministic :: Property
prop_certaintyDeterministic = forAll (choose (1, 32 :: Int)) $ \n ->
  forAll (vectorOf n (genColor4U 0.5)) $ \usamples ->
    let pts = V.fromList usamples
        a   = fitCertaintyWeightedCells 16 pts
        b   = fitCertaintyWeightedCells 16 pts
    in p4cCells a === p4cCells b

-- ---------------------------------------------------------------------
-- Histogram supporting lemmas
-- ---------------------------------------------------------------------

genPts5 :: Gen (V.Vector (T5D Double))
genPts5 = do
  n <- choose (1, 64)
  V.fromList <$> vectorOf n gen1
  where
    gen1 = T5D <$> choose (0, 1) <*> choose (0, 1)
               <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

prop_histogramConservation :: Property
prop_histogramConservation = forAll genPts5 $ \pts ->
  let h5 = histogram5 32 pts
      n  = V.length pts :: Int
      tc :: Histogram -> Int
      tc = fromIntegral . totalCount
  in      tc (h5R  h5) === n
     .&&. tc (h5Gr h5) === n
     .&&. tc (h5Gb h5) === n
     .&&. tc (h5B  h5) === n
     .&&. tc (h5T  h5) === n

prop_histogramBoundsHold :: Property
prop_histogramBoundsHold = forAll (choose (0, 0.999999)) $ \x ->
  forAll (choose (2, 128)) $ \n ->
    let i = binIndex n x
    in property (i >= 0 && i < n)

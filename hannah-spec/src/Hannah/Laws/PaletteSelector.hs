-- | The Selector-Composability Theorem.
--
-- /Statement./ 'Hannah.PaletteSelector' is a family of score functions
-- that compose /linearly and deterministically/ under 'PSHybrid'.
-- Specifically:
--
--   1. /Identity./ @PSPopulation@ agrees with 'fitPopulationCells' on
--      the same samples. @PSFisherInformation@ agrees with
--      'fitCertaintyWeightedCells'. So the new ADT subsumes the two
--      existing fitters without changing their behavior.
--   2. /Determinism./ @scoreCells sel ctx@ is a pure function of its
--      inputs; running it twice yields bit-identical scores.
--   3. /Hybrid unity./ @PSHybrid [(w, sel)]@ with a single term agrees
--      with @sel@ after normalization (up to floating-point roundoff).
--   4. /Hybrid linearity./ The score for
--      @PSHybrid [(a, x), (b, y)]@ is the normalized linear
--      combination of @x@'s and @y@'s scores.
--   5. /Hybrid zero-annihilation./ A zero-weight entry in a 'PSHybrid'
--      contributes nothing to the output scores.
--   6. /Budget respected./ @fitWithSelector sel k ctx@ returns at most
--      @k@ cells, ties broken by ascending cell index.
--
-- The 7-stage pipeline also gets a shape witness: running all 7 stages
-- in sequence produces the same GIF bytes as 'runPipelineColor4' on
-- the same inputs (Stage-Composition Theorem).
module Hannah.Laws.PaletteSelector (laws) where

import qualified Data.Vector         as V
import qualified Data.Vector.Unboxed as VU
import           Test.QuickCheck

import           Hannah.Color              (Color4 (..))
import           Hannah.DNG                (readDNG)
import           Hannah.PaletteSelector
import           Hannah.PaletteTesseract4Color
import           Hannah.Pipeline           (defaultConfig, runPipelineColor4)
import           Hannah.Pipeline.Stages
import           Hannah.Sensor.Calibration (emptyBundle)
import           Hannah.Sensor.Uncertainty (Uncertain (..), uValue)

laws :: [(String, Property)]
laws =
  [ ("SelectorComposability: PSPopulation agrees with fitPopulationCells",
     property prop_populationAgrees)
  , ("SelectorComposability: PSFisherInformation agrees with fitCertaintyWeightedCells",
     property prop_fisherAgrees)
  , ("SelectorComposability: scoreCells is deterministic under repetition",
     property prop_scoreDeterministic)
  , ("SelectorComposability: PSHybrid [(1, X)] scores equal X scores (after normalization)",
     property prop_hybridUnity)
  , ("SelectorComposability: zero-weight entry in PSHybrid has no effect",
     property prop_hybridZeroWeightNoEffect)
  , ("SelectorComposability: fitWithSelector budget k returns at most k cells",
     property prop_budgetRespected)
  , ("StageComposition: runAllStages produces bytes on fixture DNGs",
     withMaxSuccess 1 prop_stagesProduceGif)
  , ("StageComposition: runAllStages agrees with runPipelineColor4 (same GIF bytes)",
     withMaxSuccess 1 prop_stagesAgreeWithComposite)
  ]

-- ---------------------------------------------------------------------
-- Selector laws
-- ---------------------------------------------------------------------

genColor4U :: Gen (Color4 (Uncertain Double))
genColor4U = Color4
  <$> genU <*> genU <*> genU <*> genU
  where
    genU = Uncertain <$> choose (0, 1) <*> choose (0.05, 1.0)

genContext :: Gen ScoringContext
genContext = do
  n <- choose (8, 64)
  samples <- V.fromList <$> vectorOf n genColor4U
  let frameIdx = VU.replicate n 0
  pure (mkScoringContext samples frameIdx 1)

prop_populationAgrees :: Property
prop_populationAgrees = forAll genContext $ \ctx ->
  let k    = 16
      palS = fitWithSelector PSPopulation k ctx
      pts  = V.map (fmap uValue) (scSamples ctx)
      palF = fitPopulationCells k pts
  in p4cCells palS === p4cCells palF

prop_fisherAgrees :: Property
prop_fisherAgrees = forAll genContext $ \ctx ->
  let k    = 16
      palS = fitWithSelector PSFisherInformation k ctx
      palF = fitCertaintyWeightedCells k (scSamples ctx)
  in p4cCells palS === p4cCells palF

prop_scoreDeterministic :: Property
prop_scoreDeterministic = forAll genContext $ \ctx ->
  forAll genSelector $ \sel ->
    scoreCells sel ctx === scoreCells sel ctx

-- | A small selector generator that doesn't recurse into PSHybrid to
-- avoid infinite-size generators.
genSelector :: Gen PaletteSelector
genSelector = elements
  [ PSPopulation
  , PSFisherInformation
  , PSMutualInformationTime
  , PSOklabDeltaE 0.1
  , PSBirkhoffBeauty
  , PSDyadicBellEMD 5
  ]

prop_hybridUnity :: Property
prop_hybridUnity = forAll genContext $ \ctx ->
  forAll genSelector $ \sel ->
    let direct = scoreCells sel ctx
        hybrid = scoreCells (PSHybrid [(1.0, sel)]) ctx
        diffs  = VU.zipWith (\a b -> abs (a - b)) direct hybrid
    in counterexample ("max diff: " <> show (VU.maximum diffs))
         (VU.maximum diffs < 1e-9)

prop_hybridZeroWeightNoEffect :: Property
prop_hybridZeroWeightNoEffect = forAll genContext $ \ctx ->
  forAll genSelector $ \sel ->
    let a = scoreCells (PSHybrid [(1.0, sel)]) ctx
        b = scoreCells (PSHybrid [(1.0, sel), (0.0, PSPopulation)]) ctx
        diffs = VU.zipWith (\x y -> abs (x - y)) a b
    in counterexample ("max diff: " <> show (VU.maximum diffs))
         (VU.maximum diffs < 1e-9)

prop_budgetRespected :: Property
prop_budgetRespected = forAll genContext $ \ctx ->
  forAll genSelector $ \sel ->
    forAll (choose (1, 64)) $ \k ->
      p4cSize (fitWithSelector sel k ctx) <= k

-- ---------------------------------------------------------------------
-- Stage-composition laws
-- ---------------------------------------------------------------------

prop_stagesProduceGif :: Property
prop_stagesProduceGif = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      pure $ case runAllStages defaultConfig emptyBundle
                   PSPopulation 256 64 dngA dngB 0.20 of
        Left err -> counterexample ("runAllStages failed: " <> err) False
        Right s7 -> property (not (null (show (s7GifBytes s7))))
    _ -> pure (counterexample "failed to read fixture DNGs" False)

-- | The stage-separated runner must produce the same bytes as the
-- composite 'runPipelineColor4'. Uses @PSPopulation@ with the default
-- budget so it matches the composite's default selection mode.
prop_stagesAgreeWithComposite :: Property
prop_stagesAgreeWithComposite = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      let composite = runPipelineColor4 defaultConfig emptyBundle dngA dngB 0.20
          staged    = runAllStages     defaultConfig emptyBundle
                         PSPopulation 256 64 dngA dngB 0.20
      in pure $ case (composite, staged) of
           (Right bsC, Right s7) ->
             counterexample "composite and staged bytes differ"
               (bsC == s7GifBytes s7)
           _ -> counterexample "one or both pipelines failed" False
    _ -> pure (counterexample "failed to read fixture DNGs" False)

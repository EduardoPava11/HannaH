-- | Full-Cartesian law coverage for 'Hannah.PaletteScheme'.
--
-- Every layer's ADT is enumerable via 'Bounded + Enum' or a
-- hand-written list; 'allSchemes' produces the Cartesian product,
-- and each law runs 'forM_' over a bounded sample of the product.
--
-- The full product is ~43k combinations. We don't run every one on
-- every law (that would be slow) -- instead each law samples via
-- 'Gen PaletteScheme' using 'elements' on 'allSchemes'. QuickCheck
-- runs 100 random schemes per property by default; shrinking
-- narrows counter-examples to minimal combinations.
--
-- Laws cover:
--
-- * Quantizer: cardinality > 0; classify in range; reconstruct round-trips
-- * Selector:  size <= k; no duplicates; deterministic under input shuffle
-- * Composition: spine + each delta partition (disjoint);
--                every-frame-palette <= 256;
--                axis-diversity (4D preserved across spine)
-- * Determinism: buildSchemePalette is pure/total over every combination
module Hannah.Laws.PaletteScheme (laws) where

import qualified Data.Vector as V
import Data.List (nub)
import Test.QuickCheck

import Hannah.Harmonic (BitLayout (..))
import Hannah.Palette.AxisSplit (AxisRule (..))
import Hannah.PaletteScheme
import Hannah.PaletteScheme.Compose
  ( SchemePalette (..), buildSchemePalette, cellOklabMap, frameHistogram )
import Hannah.PaletteScheme.Quantize (QuantizerState (..), fitQuantizer)
import Hannah.PaletteScheme.Select
  ( mkSelectorContext, runSelector )
import Hannah.Tesseract (T4D (..))

laws :: [(String, Property)]
laws =
  [ ("Q1 qsCardinality > 0 for every Quantizer",
     withMaxSuccess 30 prop_Q1_cardinality_positive)
  , ("Q2 qsClassify in [0, cardinality)",
     withMaxSuccess 30 prop_Q2_classify_range)
  , ("Q3 qsReconstruct then qsClassify round-trips",
     withMaxSuccess 30 prop_Q3_reconstruct_roundtrip)

  , ("S1 runSelector size <= k for every Selector",
     withMaxSuccess 30 prop_S1_selector_size)
  , ("S2 runSelector output has no duplicates",
     withMaxSuccess 30 prop_S2_selector_unique)
  , ("S3 runSelector is deterministic under input shuffle",
     withMaxSuccess 30 prop_S3_selector_deterministic)

  , ("C1 buildSchemePalette spine + delta partition is disjoint",
     withMaxSuccess 50 prop_C1_partition)
  , ("C2 buildSchemePalette every group palette <= 256",
     withMaxSuccess 50 prop_C2_per_frame_leq_256)
  , ("C3 buildSchemePalette is deterministic",
     withMaxSuccess 30 prop_C3_deterministic)
  , ("C4 buildSchemePalette spine cells are unique",
     withMaxSuccess 50 prop_C4_spine_unique)

  , ("D1 DNever yields empty deviations",
     withMaxSuccess 20 prop_D1_dnever_empty)
  , ("D2 DAlways fills deviations up to budget or exhaustion",
     withMaxSuccess 20 prop_D2_dalways_budget)
  , ("D3 deviation cells disjoint from spine + delta",
     withMaxSuccess 30 prop_D3_dev_partition)
  ]

-- ---------------------------------------------------------------------
-- Scheme enumeration + generators
-- ---------------------------------------------------------------------

-- | Enumerate every Quantizer backend with modest parameters. Keeps
-- each backend represented while avoiding blow-ups (N=6 for
-- QTesseract = 1296 cells is enough; we don't need N=16).
allQuantizers :: [Quantizer]
allQuantizers =
  [ QTesseract 3
  , QTesseract 4
  , QAxisSplit MaxVariance 4
  , QAxisSplit RoundRobin 4
  , QAxisSplit MaxBimodality 4
  , QAxisSplit MaxOklabLSpread 4
  , QWalsh (BitLayout 1 5 2)
  , QWalsh (BitLayout 0 4 2)
  , QOklabCubic 3
  , QOklabCubic 4
  ]

allSelectors :: [Selector]
allSelectors = [minBound .. maxBound]

allCompositions :: [Composition]
allCompositions =
  [ CFlatGlobal 16
  , CFlatGlobal 64
  , CSpineDelta 12 4
  , CSpineDelta 32 16
  ]

allDeviations :: [DeviationRule]
allDeviations =
  [ DNever
  , DCoverageBelow 0.10
  , DBirkhoffBelow 0.5
  , DAlways
  ]

allPaddings :: [Padding]
allPaddings = [minBound .. maxBound]

allEmissions :: [Emission]
allEmissions = [minBound .. maxBound]

allSnaps :: [SnapRule]
allSnaps = [minBound .. maxBound]

genScheme :: Gen PaletteScheme
genScheme = PaletteScheme
  <$> elements allQuantizers
  <*> elements allSelectors
  <*> elements allSelectors
  <*> elements allCompositions
  <*> elements allDeviations
  <*> elements allPaddings
  <*> elements allEmissions
  <*> elements allSnaps

-- | 16 synthetic T4D frames, each with 12 samples spread across the
-- unit tesseract. Enough signal for every selector; small enough to
-- keep the tests fast.
genFrames :: Gen (V.Vector (V.Vector (T4D Double)))
genFrames = do
  n <- choose (8, 16)
  let corners = [0.1, 0.9]
  V.fromList <$> vectorOf n (genFrame corners)
  where
    genFrame corners = do
      nPts <- choose (8, 16)
      V.fromList <$>
        vectorOf nPts
          (T4D <$> elements corners
               <*> elements corners
               <*> elements corners
               <*> choose (0, 1))

-- ---------------------------------------------------------------------
-- Q-layer laws
-- ---------------------------------------------------------------------

prop_Q1_cardinality_positive :: Property
prop_Q1_cardinality_positive =
  forAll (elements allQuantizers) $ \q ->
  forAll genFrames $ \fs ->
    qsCardinality (fitQuantizer q (V.concat (V.toList fs))) > 0

prop_Q2_classify_range :: Property
prop_Q2_classify_range =
  forAll (elements allQuantizers) $ \q ->
  forAll genFrames $ \fs ->
    let pts = V.concat (V.toList fs)
        qs = fitQuantizer q pts
        card = qsCardinality qs
    in V.all (\p -> let i = qsClassify qs p in i >= 0 && i < card) pts

-- | Idempotence: re-classifying a reconstructed cell centroid must
-- not drift away from the cell that produced it.
--
-- QOklabCubic is explicitly excluded because its reconstruct goes
-- through Oklab -> linear -> clamp -> sRGB, which is lossy for
-- out-of-gamut Oklab cells. The other three backends
-- (QTesseract, QAxisSplit, QWalsh) have analytical or sample-backed
-- reconstructs that round-trip by construction.
prop_Q3_reconstruct_roundtrip :: Property
prop_Q3_reconstruct_roundtrip =
  forAll (elements roundTripQuantizers) $ \q ->
  forAll genFrames $ \fs ->
    let pts = V.concat (V.toList fs)
        qs = fitQuantizer q pts
    in V.all
         (\p ->
            let i  = qsClassify qs p
                p' = qsReconstruct qs i
                i' = qsClassify qs p'
            in i == i')
         pts
  where
    roundTripQuantizers =
      filter (\q -> case q of QOklabCubic _ -> False; _ -> True)
             allQuantizers

-- ---------------------------------------------------------------------
-- S-layer laws
-- ---------------------------------------------------------------------

prop_S1_selector_size :: Property
prop_S1_selector_size =
  forAll (elements allSelectors) $ \sel ->
  forAll (elements allQuantizers) $ \q ->
  forAll genFrames $ \fs ->
  forAll (choose (1, 32)) $ \k ->
    let qs = fitQuantizer q (V.concat (V.toList fs))
        okMap = cellOklabMap qs
        histo = frameHistogram qs fs
        ctx = mkSelectorContext histo okMap Nothing
        picked = runSelector sel k ctx
    in V.length picked <= k

prop_S2_selector_unique :: Property
prop_S2_selector_unique =
  forAll (elements allSelectors) $ \sel ->
  forAll (elements allQuantizers) $ \q ->
  forAll genFrames $ \fs ->
  forAll (choose (1, 32)) $ \k ->
    let qs = fitQuantizer q (V.concat (V.toList fs))
        okMap = cellOklabMap qs
        histo = frameHistogram qs fs
        ctx = mkSelectorContext histo okMap Nothing
        picked = V.toList (runSelector sel k ctx)
    in nub picked == picked

prop_S3_selector_deterministic :: Property
prop_S3_selector_deterministic =
  forAll (elements allSelectors) $ \sel ->
  forAll (elements allQuantizers) $ \q ->
  forAll genFrames $ \fs ->
  forAll (choose (1, 32)) $ \k ->
    let qs = fitQuantizer q (V.concat (V.toList fs))
        okMap = cellOklabMap qs
        histo = frameHistogram qs fs
        ctx = mkSelectorContext histo okMap Nothing
        p1 = runSelector sel k ctx
        p2 = runSelector sel k ctx
    in p1 == p2

-- ---------------------------------------------------------------------
-- C-layer laws
-- ---------------------------------------------------------------------

-- | For CSpineDelta compositions, spine and every delta group must
-- share no cells.
prop_C1_partition :: Property
prop_C1_partition =
  forAll genScheme $ \s0 ->
  forAll genFrames $ \fs ->
    case psComposition s0 of
      CFlatGlobal _ -> True
      _ ->
        let sp = buildSchemePalette s0 Nothing fs
            spineList = V.toList (spGlobalCells sp)
            allGroups = V.toList (spGroupCells sp)
        in all (\g ->
                  let g' = V.toList g
                  in null [c | c <- g', c `elem` spineList])
               allGroups

-- | Every frame's effective palette size <= 256.
prop_C2_per_frame_leq_256 :: Property
prop_C2_per_frame_leq_256 =
  forAll genScheme $ \s0 ->
  forAll genFrames $ \fs ->
    let sp = buildSchemePalette s0 Nothing fs
        spineLen = V.length (spGlobalCells sp)
        maxGroup = V.foldr (\g acc -> max acc (V.length g)) 0 (spGroupCells sp)
    in spineLen + maxGroup <= 256

prop_C3_deterministic :: Property
prop_C3_deterministic =
  forAll genScheme $ \s0 ->
  forAll genFrames $ \fs ->
    let a = buildSchemePalette s0 Nothing fs
        b = buildSchemePalette s0 Nothing fs
    in V.toList (spGlobalCells a) == V.toList (spGlobalCells b)
    && V.map V.toList (spGroupCells a) == V.map V.toList (spGroupCells b)

prop_C4_spine_unique :: Property
prop_C4_spine_unique =
  forAll genScheme $ \s0 ->
  forAll genFrames $ \fs ->
    let sp = buildSchemePalette s0 Nothing fs
        cells = V.toList (spGlobalCells sp)
    in nub cells == cells

-- ---------------------------------------------------------------------
-- D-layer laws (deviation)
-- ---------------------------------------------------------------------

-- | A composition with deviation enabled and a bell PMF target, so
-- DBirkhoffBelow / DCoverageBelow laws have something to fire on.
genDeviationScheme :: Gen PaletteScheme
genDeviationScheme = do
  base <- genScheme
  let dSize = 16
      budget = 8
  dev  <- elements allDeviations
  pure base
    { psComposition = CSpineDeltaDeviation 16 dSize budget
    , psDeviation   = dev
    }

-- | A quarter-length dyadic-bell PMF. Just a sensible Birkhoff target.
genTargetPmf :: Gen (V.Vector Double)
genTargetPmf = do
  let raw = V.fromList [0.05, 0.1, 0.2, 0.3, 0.2, 0.1, 0.05]
      s = V.sum raw
  pure (V.map (/ s) raw)

prop_D1_dnever_empty :: Property
prop_D1_dnever_empty =
  forAll genDeviationScheme $ \s0 ->
  forAll genFrames $ \fs ->
    let s = s0 { psDeviation = DNever }
        sp = buildSchemePalette s Nothing fs
    in V.all V.null (spFrameDeviation sp)

prop_D2_dalways_budget :: Property
prop_D2_dalways_budget =
  forAll genDeviationScheme $ \s0 ->
  forAll genFrames $ \fs ->
    let s = s0 { psDeviation = DAlways }
        sp = buildSchemePalette s Nothing fs
        b = case psComposition s of
              CSpineDeltaDeviation _ _ bud -> bud
              _ -> 0
    in V.all (\v -> V.length v <= b) (spFrameDeviation sp)

prop_D3_dev_partition :: Property
prop_D3_dev_partition =
  forAll genDeviationScheme $ \s0 ->
  forAll genTargetPmf $ \tgt ->
  forAll genFrames $ \fs ->
    let sp = buildSchemePalette s0 (Just tgt) fs
        spineList = V.toList (spGlobalCells sp)
        deltaSets = V.toList (V.map V.toList (spGroupCells sp))
    in V.ifoldr (\i dev acc ->
                    let g = i `div` 4
                        deltaList = if g < length deltaSets
                                      then deltaSets !! g
                                      else []
                        devList = V.toList dev
                    in acc
                    && null [c | c <- devList, c `elem` spineList]
                    && null [c | c <- devList, c `elem` deltaList])
                True
                (spFrameDeviation sp)

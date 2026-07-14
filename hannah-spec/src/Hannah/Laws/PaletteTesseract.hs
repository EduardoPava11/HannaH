-- | Laws for "Hannah.PaletteTesseract" -- the 4^4 = 256-cell palette
-- fitter. Covers the quantizer round-trip, the 4D-no-collapse
-- guarantee, size/monotonicity/uniqueness of the fitter output, and
-- the determinism and supersetness of the dilation pad.
module Hannah.Laws.PaletteTesseract (laws) where

import Test.QuickCheck
import qualified Data.Vector as V
import Data.List (nub)

import Hannah.PaletteTesseract
import Hannah.Tesseract (T4D (..))

laws :: [(String, Property)]
laws =
  [ ("T1 quantize4 (reconstruct4 c) == c",                property prop_T1_idempotent)
  , ("T2 cellCoords . mkCell round-trips on [0,4)",       property prop_T2_cellCoords_roundtrip)
  , ("T3 cellIndex in [0, 256)",                          property prop_T3_cellIndex_range)
  , ("T4 4D-no-collapse: every axis participates",        property prop_T4_axes_participate)
  , ("T5 fitTesseractCells size <= k",                    property prop_T5_size_leq_k)
  , ("T6 fitter is population-monotone",                  property prop_T6_population_monotone)
  , ("T7 fitter result has unique cells",                 property prop_T7_unique)
  , ("T8 fitter is deterministic under shuffle",          property prop_T8_deterministic)
  , ("T9 dilatePalette adds only fresh cells",            property prop_T9_dilate_fresh)
  ]

-- ---------- Generators ---------------------------------------------

genT4D :: Gen (T4D Double)
genT4D = T4D <$> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

-- | A bag of T4D points with size in [8, 64] so every test has
-- something to bucket but stays small enough to run fast.
genPoints :: Gen (V.Vector (T4D Double))
genPoints = do
  n <- choose (8, 64)
  V.fromList <$> vectorOf n genT4D

-- | T4D points concentrated at the 16 tesseract-corner cells
-- (`2^4 = 16` combinations of `{low, high}` per axis). Each corner is
-- replicated so the 16 corner cells have clearly higher population
-- than any spillover cells (there aren't any -- the sample points land
-- exactly on cell boundaries that floor to low/high bins). This gives
-- the fitter a non-trivial signal: the top-16 by population are
-- exactly those 16 corner cells, and they span 2 distinct bins on
-- every axis.
gen4DSpanning :: Gen (V.Vector (T4D Double))
gen4DSpanning = do
  let corners = [0.1, 0.9]
  pure $ V.fromList . concat $ replicate 8
    [ T4D r g b t | r <- corners, g <- corners, b <- corners, t <- corners ]

genCellIdx :: Gen Int
genCellIdx = choose (0, tesseractCardinality - 1)

genCell :: Gen Tesseract4Cell
genCell = do
  cR <- choose (0, tesseractBins - 1)
  cG <- choose (0, tesseractBins - 1)
  cB <- choose (0, tesseractBins - 1)
  cT <- choose (0, tesseractBins - 1)
  pure (mkCell cR cG cB cT)

-- ---------- Quantizer round-trips ----------------------------------

prop_T1_idempotent :: Property
prop_T1_idempotent = forAll genCell $ \c ->
  quantize4 (reconstruct4 c) == c

prop_T2_cellCoords_roundtrip :: Property
prop_T2_cellCoords_roundtrip =
  forAll (choose (0, tesseractBins - 1)) $ \cR ->
  forAll (choose (0, tesseractBins - 1)) $ \cG ->
  forAll (choose (0, tesseractBins - 1)) $ \cB ->
  forAll (choose (0, tesseractBins - 1)) $ \cT ->
    cellCoords (mkCell cR cG cB cT) == (cR, cG, cB, cT)

prop_T3_cellIndex_range :: Property
prop_T3_cellIndex_range = forAll genT4D $ \p ->
  let i = cellIndex (quantize4 p)
  in i >= 0 && i < tesseractCardinality

-- ---------- 4D-no-collapse ------------------------------------------

-- | Given T4D points with non-trivial variance on all four axes, the
-- fitter output must contain at least two distinct bin values on each
-- axis. This is the machine-checkable statement that T did not
-- collapse during the fit (analogous to `prop_4d_preserved` in
-- `Hannah.Laws.AxisSplit`).
prop_T4_axes_participate :: Property
prop_T4_axes_participate = forAll gen4DSpanning $ \pts ->
  let pal = fitTesseractCells 64 pts
      coords = map cellCoords (V.toList (tpCells pal))
      rs = nub (map (\(r, _, _, _) -> r) coords)
      gs = nub (map (\(_, g, _, _) -> g) coords)
      bs = nub (map (\(_, _, b, _) -> b) coords)
      ts = nub (map (\(_, _, _, t) -> t) coords)
  in length rs >= 2 && length gs >= 2 && length bs >= 2 && length ts >= 2

-- ---------- Size / monotonicity / uniqueness / determinism ---------

prop_T5_size_leq_k :: Property
prop_T5_size_leq_k =
  forAll genPoints $ \pts ->
  forAll (choose (1, tesseractCardinality)) $ \k ->
    tpSize (fitTesseractCells k pts) <= k

-- | Doubling the population of a cell in the input must not remove it
-- from the output. We implement this by picking one cell, appending
-- many copies of a point in that cell, and checking membership.
prop_T6_population_monotone :: Property
prop_T6_population_monotone =
  forAll genPoints $ \pts0 ->
  forAll genCellIdx $ \ci ->
  forAll (choose (64, 256)) $ \repl ->
    let c = cellFromIndex ci
        boost = V.replicate repl (reconstruct4 c)
        pts' = pts0 V.++ boost
        pal = fitTesseractCells 1 pts'  -- only the winner
    in V.elem c (tpCells pal)

prop_T7_unique :: Property
prop_T7_unique =
  forAll genPoints $ \pts ->
  forAll (choose (1, tesseractCardinality)) $ \k ->
    let cells = V.toList (tpCells (fitTesseractCells k pts))
    in nub cells == cells

-- | Determinism-under-shuffle: reversing the input vector gives the
-- same palette (ties broken identically).
prop_T8_deterministic :: Property
prop_T8_deterministic =
  forAll genPoints $ \pts ->
  forAll (choose (1, tesseractCardinality)) $ \k ->
    fitTesseractCells k pts == fitTesseractCells k (V.reverse pts)

-- ---------- Dilation -----------------------------------------------

-- | `dilatePalette` must return cells that are none of:
--
-- * the reserved set,
-- * the input palette's own cells.
--
-- And it must never return duplicates.
prop_T9_dilate_fresh :: Property
prop_T9_dilate_fresh =
  forAll genPoints $ \pts ->
  forAll (choose (1, 16)) $ \k ->
  forAll (choose (1, 16)) $ \wanted ->
    let pal = fitTesseractCells k pts
        reserved = emptyCellSet   -- no external reservation for this law
        extra = dilatePalette reserved wanted pal
        extras = V.toList (tpCells extra)
        palCells = V.toList (tpCells pal)
    in all (`notElem` palCells) extras
       && nub extras == extras
       && tpSize extra <= wanted

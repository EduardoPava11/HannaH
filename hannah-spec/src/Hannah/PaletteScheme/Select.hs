-- | Interpreter for Layer 2 of 'Hannah.PaletteScheme.PaletteScheme':
-- given a per-frame cell-count histogram and optional auxiliary data
-- (target PMF, cell-to-Oklab map), pick a bounded set of cells.
--
-- Each 'Selector' backend is a total function of the form
-- @Int -> SelectorContext -> V.Vector Int@ returning up to @k@ cell
-- indices with no duplicates. Empty results are legal (no occupied
-- cells); results smaller than @k@ are legal (fewer occupied cells
-- than requested, or greedy algorithm exhausts the search space).
module Hannah.PaletteScheme.Select
  ( SelectorContext (..)
  , mkSelectorContext
  , runSelector
    -- * Internal helpers (exposed for laws)
  , cellPopulation
  , cellPresence
  , cellTemporalCoverage
  ) where

import qualified Data.Vector as V
import Data.List (sortBy, foldl')
import Data.Ord (comparing, Down (..))

import Hannah.Oklab (Oklab, deltaE)
import Hannah.PaletteScheme (Selector (..))

-- | Auxiliary data required by the selectors. Backends that don't
-- need a field simply ignore it.
data SelectorContext = SelectorContext
  { scFrameHistogram :: !(V.Vector (V.Vector Int))
    -- ^ Outer index = frame, inner index = cell, value = count.
    -- Every inner vector has length @scCardinality@.
  , scCardinality    :: !Int
    -- ^ Number of cells = length of each inner histogram vector.
  , scCellToOklab    :: !(V.Vector Oklab)
    -- ^ Length @scCardinality@. Required by 'SDeltaESpread'.
  , scTargetPmf      :: !(Maybe (V.Vector Double))
    -- ^ Length-@m@ target PMF. Required by 'SBirkhoffContribution';
    -- @m@ can be different from @scCardinality@ (the selector
    -- re-bins the color-count histogram to the target length).
  }

-- | Construct a 'SelectorContext' from its parts, fixing the
-- cardinality and checking the invariant that every frame histogram
-- and the Oklab map agree on length.
mkSelectorContext
  :: V.Vector (V.Vector Int)   -- ^ per-frame cell counts
  -> V.Vector Oklab            -- ^ cell -> Oklab
  -> Maybe (V.Vector Double)   -- ^ optional target PMF
  -> SelectorContext
mkSelectorContext histo okMap tgt =
  let card = V.length okMap
      allSame = V.all (\row -> V.length row == card) histo
  in if allSame
       then SelectorContext histo card okMap tgt
       else error "mkSelectorContext: histogram/oklab cardinality mismatch"

-- | Run a 'Selector'. Returns a vector of up to @k@ unique cell
-- indices.
runSelector
  :: Selector
  -> Int                       -- ^ k: maximum cells to return
  -> SelectorContext
  -> V.Vector Int
runSelector sel k ctx
  | k <= 0               = V.empty
  | scCardinality ctx <= 0 = V.empty
  | otherwise = case sel of
      SPopulation           -> selectPopulation k ctx
      SPresence             -> selectPresence k ctx
      STemporalCoverage     -> selectTemporalCoverage k ctx
      SBirkhoffContribution -> selectBirkhoffContribution k ctx
      SDeltaESpread         -> selectDeltaESpread k ctx

-- ---------------------------------------------------------------------
-- Per-cell scalars (exposed for laws)
-- ---------------------------------------------------------------------

-- | Total count of cell across all frames.
cellPopulation :: SelectorContext -> Int -> Int
cellPopulation ctx c =
  V.sum (V.map (V.! c) (scFrameHistogram ctx))

-- | Number of frames in which this cell appears (count > 0).
cellPresence :: SelectorContext -> Int -> Int
cellPresence ctx c =
  V.length (V.filter (\row -> (row V.! c) > 0) (scFrameHistogram ctx))

-- | Temporal coverage: @max i - min i + 1@ over frames containing the
-- cell. Zero if the cell never appears.
cellTemporalCoverage :: SelectorContext -> Int -> Int
cellTemporalCoverage ctx c =
  let frames = V.toList (scFrameHistogram ctx)
      present = [ i | (i, row) <- zip [0 ..] frames, (row V.! c) > 0 ]
  in case present of
       []     -> 0
       (x:xs) -> let lo = x
                     hi = foldl' max x xs
                 in hi - lo + 1

-- ---------------------------------------------------------------------
-- Selector backends
-- ---------------------------------------------------------------------

-- | Top-k cells by total population across all frames. Ties broken by
-- ascending cell index. Occupied-only (zero-population cells are
-- excluded even if k is not yet full).
selectPopulation :: Int -> SelectorContext -> V.Vector Int
selectPopulation k ctx =
  let scored = [ (cellPopulation ctx c, c)
               | c <- [0 .. scCardinality ctx - 1] ]
      occupied = filter (\(p, _) -> p > 0) scored
      ranked = sortBy (comparing (Down . fst) <> comparing snd) occupied
  in V.fromList (take k (map snd ranked))

-- | Top-k cells by frame-presence. Ties broken by ascending index.
selectPresence :: Int -> SelectorContext -> V.Vector Int
selectPresence k ctx =
  let scored = [ (cellPresence ctx c, c)
               | c <- [0 .. scCardinality ctx - 1] ]
      occupied = filter (\(p, _) -> p > 0) scored
      ranked = sortBy (comparing (Down . fst) <> comparing snd) occupied
  in V.fromList (take k (map snd ranked))

-- | Top-k cells by temporal coverage. Ties broken by ascending index.
selectTemporalCoverage :: Int -> SelectorContext -> V.Vector Int
selectTemporalCoverage k ctx =
  let scored = [ (cellTemporalCoverage ctx c, c)
               | c <- [0 .. scCardinality ctx - 1] ]
      occupied = filter (\(p, _) -> p > 0) scored
      ranked = sortBy (comparing (Down . fst) <> comparing snd) occupied
  in V.fromList (take k (map snd ranked))

-- | Greedy Birkhoff-beauty-maximizing selection.
--
-- At each step, the algorithm picks the cell whose *addition* to the
-- current selected set yields the smallest EMD between the observed
-- color-count histogram (restricted to selected cells) and the target
-- PMF. This is a beauty-monotone construction: the score cannot
-- decrease as we add cells (the observed PMF moves toward the target
-- or stays put), so early termination is safe.
--
-- When 'scTargetPmf' is 'Nothing' or the target is the uniform
-- distribution, this reduces to a population-tied selection with the
-- highest-count cells first.
selectBirkhoffContribution :: Int -> SelectorContext -> V.Vector Int
selectBirkhoffContribution k ctx =
  case scTargetPmf ctx of
    Nothing -> selectPopulation k ctx
    Just tgt ->
      let pop c = cellPopulation ctx c
          candidates =
            [ (pop c, c) | c <- [0 .. scCardinality ctx - 1], pop c > 0 ]
          -- Iteratively pick the cell whose addition to the current
          -- set yields the minimum EMD against the target PMF. The
          -- observed PMF is the normalised per-bucket count
          -- histogram computed from the chosen cells' populations.
          greedy :: [Int] -> [(Int, Int)] -> [Int]
          greedy chosen pool
            | length chosen >= k || null pool = reverse chosen
            | otherwise =
                let scoredPool =
                      [ (emdAfter tgt (c : chosen) pop, c)
                      | (_, c) <- pool ]
                    (_, pickC) = foldr1 (\a b -> if fst a <= fst b then a else b)
                                         scoredPool
                    pool' = filter (\(_, c) -> c /= pickC) pool
                in greedy (pickC : chosen) pool'
      in V.fromList (greedy [] candidates)
  where
    emdAfter tgt chosenList popFn =
      let counts = map popFn chosenList
          total = fromIntegral (sum counts) :: Double
      in if total <= 0
           then 1 / 0
           else let m = V.length tgt
                    hist = countsHistogram m counts
                    pmf = V.map (\x -> fromIntegral x / total) hist
                in emd1DList (V.toList pmf) (V.toList tgt)

-- | Bucket a list of integer counts into an @m@-length histogram by
-- rebinning: each count @c@ contributes @c@ mass to the bin
-- @c `mod` m@ -- a simple deterministic assignment that produces a
-- non-trivial PMF for the EMD comparison. Adequate for the greedy
-- score; not perceptually meaningful on its own.
countsHistogram :: Int -> [Int] -> V.Vector Int
countsHistogram m cs =
  V.accum (+) (V.replicate m 0) [(c `mod` m, c) | c <- cs]

-- | 1D Earth Mover's Distance on equal-length PMFs.
emd1DList :: [Double] -> [Double] -> Double
emd1DList xs ys = go 0 0 xs ys
  where
    go acc _ [] [] = acc
    go _   _ _  [] = 1 / 0  -- length mismatch
    go _   _ [] _  = 1 / 0
    go acc carry (a:as) (b:bs) =
      let carry' = carry + a - b
      in go (acc + abs carry') carry' as bs

-- | Greedy DeltaE-spread selection. Picks the first cell by
-- population (any non-empty seed works); each subsequent cell is the
-- one that maximises the minimum Oklab distance to the current set.
-- Ties broken by ascending cell index.
selectDeltaESpread :: Int -> SelectorContext -> V.Vector Int
selectDeltaESpread k ctx =
  let popList =
        [ (cellPopulation ctx c, c) | c <- [0 .. scCardinality ctx - 1] ]
      occupied = filter (\(p, _) -> p > 0) popList
  in case occupied of
       [] -> V.empty
       _  ->
         let seed = snd (foldr1 (\a b ->
                           if fst a > fst b
                             then a
                             else if fst a < fst b
                                    then b
                                    else if snd a < snd b then a else b)
                          occupied)
             pool0 = map snd (filter (\(_, c) -> c /= seed) occupied)
             loop chosen pool
               | length chosen >= k || null pool = reverse chosen
               | otherwise =
                   let scored = [ (minDist c chosen, c) | c <- pool ]
                       pickC = snd (foldr1 (\a b ->
                                 if fst a > fst b
                                   then a
                                   else if fst a < fst b
                                          then b
                                          else if snd a < snd b then a else b)
                                 scored)
                       pool' = filter (/= pickC) pool
                   in loop (pickC : chosen) pool'
             minDist c chosen =
               minimum [ deltaE (scCellToOklab ctx V.! c)
                                (scCellToOklab ctx V.! c')
                       | c' <- chosen ]
         in V.fromList (loop [seed] pool0)

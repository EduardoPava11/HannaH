-- | The 4^4 = 256-cell tesseract palette.
--
-- Each color `(R, G, B, T)` quantizes to a single cell of a 4-per-axis
-- lattice over the unit tesseract; the `cellIndex` is the canonical
-- 8-bit index into that lattice. The palette /is/ the (population-
-- ranked) set of occupied cells.
--
-- This module replaces the `kmeansOklab`-based fitter in
-- "Hannah.PaletteSpine" with an algorithm that is axis-aligned by
-- construction: no Euclidean distance crosses axes, no centroid drifts
-- off the lattice, and `cellIndex` is directly usable as a GIF89a
-- palette index under the `R(2) | G(2) | B(2) | T(2)` bit layout.
--
-- Laws live in "Hannah.Laws.PaletteTesseract" (T1 .. T9).
module Hannah.PaletteTesseract
  ( -- * Lattice coordinate
    Tesseract4Cell
  , cellIndex
  , mkCell
  , cellFromIndex
  , cellCoords
  , tesseractBins
  , tesseractCardinality
    -- * Quantizer / reconstruct
  , quantize4
  , reconstruct4
    -- * Palette
  , TesseractPalette
  , tpCells
  , tpSize
  , tpAsT4D
  , tpAsOklab
  , tpFromCells
  , tpUnion
    -- * Fitter
  , fitTesseractCells
    -- * Cell set (membership helper)
  , CellSet
  , emptyCellSet
  , insertCell
  , memberCell
  , cellSetFromPalette
    -- * Dilation (delta padding)
  , dilatePalette
  ) where

import qualified Data.Vector as V
import Data.List (sortBy)
import Data.Ord (comparing, Down (..))

import Hannah.Oklab (LinRGB (..), Oklab, linearToOklab)
import Hannah.Tesseract (T4D (..))

-- | A cell in the 4^4 = 256 lattice over (R, G, B, T). Each axis is
-- partitioned into 4 equal-width bins on its native unit domain.
-- The `cellIndex` is a base-4 mixed-radix word:
--
-- >   cellIndex = cR + 4*cG + 16*cB + 64*cT
--
-- so `cellIndex ∈ [0, 256)`. R is the fastest axis, T the slowest --
-- matching how a Metal kernel will later unpack a 1-byte GIF89a
-- palette address.
newtype Tesseract4Cell = Tesseract4Cell { cellIndex :: Int }
  deriving (Eq, Ord, Show)

-- | Number of bins per axis.
tesseractBins :: Int
tesseractBins = 4

-- | Total number of cells (= tesseractBins ^ 4 = 256).
tesseractCardinality :: Int
tesseractCardinality = tesseractBins * tesseractBins * tesseractBins * tesseractBins

-- | Build a cell from its per-axis coordinates. Inputs are clamped to
-- `[0, tesseractBins)` so the result always lies in range.
mkCell :: Int -> Int -> Int -> Int -> Tesseract4Cell
mkCell cR cG cB cT =
  let c = clampBin cR + tesseractBins * clampBin cG
          + tesseractBins * tesseractBins * clampBin cB
          + tesseractBins * tesseractBins * tesseractBins * clampBin cT
  in Tesseract4Cell c
  where
    clampBin = max 0 . min (tesseractBins - 1)

-- | Build a cell from a raw `cellIndex` in `[0, 256)`. Inputs outside
-- that range are clamped (via 'mkCell'). Useful in tests and when
-- unpacking GIF89a palette addresses.
cellFromIndex :: Int -> Tesseract4Cell
cellFromIndex i =
  let j = max 0 (min (tesseractCardinality - 1) i)
      cR = j `mod` tesseractBins
      i1 = j `div` tesseractBins
      cG = i1 `mod` tesseractBins
      i2 = i1 `div` tesseractBins
      cB = i2 `mod` tesseractBins
      cT = i2 `div` tesseractBins
  in mkCell cR cG cB cT

-- | Inverse of 'mkCell': recover `(cR, cG, cB, cT)` from a cell.
cellCoords :: Tesseract4Cell -> (Int, Int, Int, Int)
cellCoords (Tesseract4Cell i) =
  let cR = i `mod` tesseractBins
      i1 = i `div` tesseractBins
      cG = i1 `mod` tesseractBins
      i2 = i1 `div` tesseractBins
      cB = i2 `mod` tesseractBins
      cT = i2 `div` tesseractBins
  in (cR, cG, cB, cT)

-- | Floor a T4D point onto the lattice. Values outside `[0, 1]` are
-- clamped to the outermost bin.
quantize4 :: T4D Double -> Tesseract4Cell
quantize4 (T4D r g b t) = mkCell (bin r) (bin g) (bin b) (bin t)
  where
    bin x =
      let x' = max 0 (min 1 x)
          i  = floor (x' * fromIntegral tesseractBins)
      in min (tesseractBins - 1) i

-- | The center of a cell: `(cX + 0.5) / tesseractBins` per axis.
-- `quantize4 (reconstruct4 c) == c` (law T1).
reconstruct4 :: Tesseract4Cell -> T4D Double
reconstruct4 c =
  let (cR, cG, cB, cT) = cellCoords c
      ctr i = (fromIntegral i + 0.5) / fromIntegral tesseractBins
  in T4D (ctr cR) (ctr cG) (ctr cB) (ctr cT)

-- ---------------------------------------------------------------------
-- Palette
-- ---------------------------------------------------------------------

-- | A palette is an ordered vector of occupied cells. Ordering is
-- deterministic (`fitTesseractCells` sorts by descending population,
-- ties broken by ascending `cellIndex`); duplicates are never present.
-- Size is bounded above by the fitter's `k` argument and by
-- 'tesseractCardinality'.
newtype TesseractPalette = TesseractPalette
  { tpCells :: V.Vector Tesseract4Cell }
  deriving (Eq, Show)

-- | Number of occupied cells in the palette.
tpSize :: TesseractPalette -> Int
tpSize = V.length . tpCells

-- | Project each cell to its T4D center.
tpAsT4D :: TesseractPalette -> V.Vector (T4D Double)
tpAsT4D = V.map reconstruct4 . tpCells

-- | Project each cell to its Oklab representation, via the sRGB->linear
-- decoder. The T axis is dropped (Oklab has no time).
tpAsOklab :: TesseractPalette -> V.Vector Oklab
tpAsOklab = V.map cellOklab . tpCells
  where
    cellOklab c =
      let T4D r g b _t = reconstruct4 c
          -- The cell-center coordinates are already in [0, 1] on a
          -- perceptual-linear-style basis (the lattice spans the unit
          -- sRGB cube); we treat them as sRGB-encoded and decode.
          lin = LinRGB (srgbDecode r) (srgbDecode g) (srgbDecode b)
      in linearToOklab lin
    srgbDecode x
      | x <= 0.04045 = x / 12.92
      | otherwise    = ((x + 0.055) / 1.055) ** 2.4

-- | Construct a palette from a vector of cells. Does /not/ sort or
-- deduplicate -- that is the fitter's job. Use as an escape hatch
-- (e.g. in laws that build known-good palettes).
tpFromCells :: V.Vector Tesseract4Cell -> TesseractPalette
tpFromCells = TesseractPalette

-- | Ordered union: cells from the first palette, followed by cells
-- from the second palette that are not already present. Preserves the
-- ordering of each input.
tpUnion :: TesseractPalette -> TesseractPalette -> TesseractPalette
tpUnion (TesseractPalette a) (TesseractPalette b) =
  let seen = cellSetFromList (V.toList a)
      extra = V.filter (\c -> not (memberCell c seen)) b
  in TesseractPalette (a V.++ extra)

-- ---------------------------------------------------------------------
-- Fitter
-- ---------------------------------------------------------------------

-- | Top-k occupied cells, by descending population.
--
-- If fewer than k cells are occupied, the result contains exactly the
-- occupied set (smaller than k); the fitter never pads. Padding for
-- the delta-palette use case is done by 'dilatePalette'.
--
-- Ties are broken by ascending `cellIndex` (deterministic).
fitTesseractCells
  :: Int                       -- ^ k: cap on palette size
  -> V.Vector (T4D Double)     -- ^ source points
  -> TesseractPalette
fitTesseractCells k pts
  | k <= 0 = TesseractPalette V.empty
  | otherwise =
      let histo = buildHistogram pts
          indexed = zip [0 .. tesseractCardinality - 1] (V.toList histo)
          occupied = filter ((> 0) . snd) indexed
          ranked = sortBy (comparing (Down . snd) <> comparing fst) occupied
          chosen = take k (map fst ranked)
      in TesseractPalette (V.fromList (map Tesseract4Cell chosen))

-- | Bucket a vector of T4D points into a 256-long count histogram.
-- Public only for laws/benchmarks; not part of the palette API.
buildHistogram :: V.Vector (T4D Double) -> V.Vector Int
buildHistogram pts =
  V.accum (+) (V.replicate tesseractCardinality 0)
    [ (cellIndex (quantize4 p), 1) | p <- V.toList pts ]

-- ---------------------------------------------------------------------
-- Cell membership set
-- ---------------------------------------------------------------------

-- | O(1) membership test over the 256-cell lattice, backed by a dense
-- `Vector Bool`. Union, intersection, etc. are not currently needed --
-- the only consumers are 'fitTesseractCells' (via 'dilatePalette') and
-- the spine-mask step in 'Hannah.PaletteSpine.buildTesseract'.
newtype CellSet = CellSet { unCellSet :: V.Vector Bool }
  deriving (Eq, Show)

emptyCellSet :: CellSet
emptyCellSet = CellSet (V.replicate tesseractCardinality False)

insertCell :: Tesseract4Cell -> CellSet -> CellSet
insertCell (Tesseract4Cell i) (CellSet v) =
  CellSet (v V.// [(i, True)])

memberCell :: Tesseract4Cell -> CellSet -> Bool
memberCell (Tesseract4Cell i) (CellSet v) = v V.! i

-- | Build a set from a list of cells.
cellSetFromList :: [Tesseract4Cell] -> CellSet
cellSetFromList = foldr insertCell emptyCellSet

-- | Build a set from a palette.
cellSetFromPalette :: TesseractPalette -> CellSet
cellSetFromPalette = cellSetFromList . V.toList . tpCells

-- ---------------------------------------------------------------------
-- Dilation (delta padding)
-- ---------------------------------------------------------------------

-- | If a palette is under-full, extend it deterministically with
-- lattice neighbours at ascending L1 hop distance (ascending
-- `cellIndex` as tiebreak). Never adds cells already in `reserved`
-- (typically: the spine's cells unioned with the palette's own cells).
--
-- Returns exactly the extra cells chosen (not the palette itself --
-- the caller unions). The result has length `min wanted k`, where `k`
-- is the number of cells available in the lattice outside `reserved`.
dilatePalette
  :: CellSet            -- ^ cells that MUST NOT be picked
  -> Int                -- ^ how many cells to add
  -> TesseractPalette   -- ^ the palette being extended (its own cells seed the frontier)
  -> TesseractPalette
dilatePalette reserved wanted pal
  | wanted <= 0 = TesseractPalette V.empty
  | otherwise =
      let -- Combined forbidden set: reserved + the palette itself.
          forbidden =
            foldr insertCell reserved (V.toList (tpCells pal))
          -- BFS frontier ordered by (hop distance, cellIndex).
          seeds = V.toList (tpCells pal)
          bfsResult = bfsExtend forbidden seeds wanted
          -- If BFS couldn't reach `wanted` (e.g. empty palette so no
          -- frontier, or the lattice-neighbour expansion hits dead
          -- ends), fall back to a deterministic lattice sweep across
          -- `cellIndex` 0..255 picking any cells still available.
          stillNeed = wanted - length bfsResult
          forbidden' = foldr insertCell forbidden bfsResult
          sweep = sweepExtend forbidden' stillNeed
      in TesseractPalette (V.fromList (bfsResult ++ sweep))

-- | Deterministic BFS across the 4D lattice, expanding from `seeds`
-- along unit-hop neighbours (±1 on one axis). Skips any cell in
-- `forbidden`. Stops after collecting `wanted` new cells OR when the
-- frontier is exhausted.
bfsExtend :: CellSet -> [Tesseract4Cell] -> Int -> [Tesseract4Cell]
bfsExtend forbidden0 seeds0 wanted = go forbidden0 seeds0 []
  where
    go _ _ acc | length acc >= wanted = reverse (take wanted (reverse acc))
    go forbidden frontier acc
      | null frontier = reverse acc
      | otherwise =
          let -- For each frontier cell, enumerate its unit-hop
              -- neighbours in a deterministic order (axis R±, G±, B±,
              -- T±, ascending offset then ascending cellIndex).
              neighbours = concatMap unitNeighbours frontier
              fresh = [ c | c <- neighbours, not (memberCell c forbidden) ]
              -- Dedupe while preserving first-seen order.
              uniq = dedupe fresh
              -- Respect the `wanted` cap when choosing from this ring.
              need = wanted - length acc
              picked = take need uniq
              forbidden' = foldr insertCell forbidden picked
              acc' = acc ++ picked
              -- Next frontier is everything we /could/ have picked this
              -- ring (picked or not), so BFS continues outward.
              nextFrontier = uniq
          in go forbidden' nextFrontier acc'

    dedupe = go' []
      where
        go' seen [] = reverse seen
        go' seen (x:xs)
          | x `elem` seen = go' seen xs
          | otherwise     = go' (x : seen) xs

-- | Linear sweep fallback: pick cells by ascending `cellIndex`,
-- skipping any in `forbidden`. Deterministic; reaches every cell in
-- the lattice. Used only when BFS dilation exhausts the frontier
-- before reaching the `wanted` count (most common case: empty input
-- palette, so BFS starts with no seeds).
sweepExtend :: CellSet -> Int -> [Tesseract4Cell]
sweepExtend _ wanted | wanted <= 0 = []
sweepExtend forbidden0 wanted =
  go forbidden0 0 wanted []
  where
    go _ _ 0 acc = reverse acc
    go _ i _ acc | i >= tesseractCardinality = reverse acc
    go forbidden i n acc =
      let c = cellFromIndex i
      in if memberCell c forbidden
           then go forbidden (i + 1) n acc
           else go (insertCell c forbidden) (i + 1) (n - 1) (c : acc)

-- | Enumerate the unit-hop neighbours of a cell in a deterministic
-- order: axes in order (R, G, B, T), direction -1 before +1, and
-- out-of-lattice neighbours skipped.
unitNeighbours :: Tesseract4Cell -> [Tesseract4Cell]
unitNeighbours c =
  let (cR, cG, cB, cT) = cellCoords c
      inRange x = x >= 0 && x < tesseractBins
      step :: Int -> Int -> Maybe Tesseract4Cell
      step axis delta =
        let (r', g', b', t') = case axis of
              0 -> (cR + delta, cG, cB, cT)
              1 -> (cR, cG + delta, cB, cT)
              2 -> (cR, cG, cB + delta, cT)
              _ -> (cR, cG, cB, cT + delta)
        in if all inRange [r', g', b', t']
             then Just (mkCell r' g' b' t')
             else Nothing
  in [ n | axis <- [0 .. 3 :: Int]
         , delta <- [-1, 1 :: Int]
         , Just n <- [step axis delta] ]

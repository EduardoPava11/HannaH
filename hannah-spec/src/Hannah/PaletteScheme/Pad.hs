-- | Interpreter for Layer 5 of 'Hannah.PaletteScheme.PaletteScheme':
-- extend an underflowing cell list to the requested size using the
-- scheme's 'Padding' rule.
--
-- Padding is the honest answer to "fewer cells were occupied than
-- the slot wants": each rule picks a different trade-off between
-- palette completeness and data fidelity.
--
-- * 'PNone'           - accept the short palette. GIF89a emits a
--   correspondingly small local color table; no synthetic cells.
-- * 'PFromOtherFrames'- borrow cells that appear in any frame's
--   histogram but were not picked. Preserves 4D-purity.
-- * 'PLatticeBFS'     - lattice-neighbour BFS with a linear sweep
--   fallback. May add cells that no sample quantized to; escape
--   hatch only.
-- * 'POklabNeighbors' - synthetic cells perceptually close (in
--   Oklab) to the picked set's centroid.
module Hannah.PaletteScheme.Pad
  ( padTo
  ) where

import qualified Data.Vector as V
import Data.List (sortBy)
import Data.Ord (comparing)

import Hannah.Oklab (Oklab (..))
import Hannah.PaletteScheme (Padding (..))
import Hannah.PaletteScheme.Select (SelectorContext (..))

-- | Extend @picked@ to at most @k@ cells, using the chosen 'Padding'
-- rule. Never adds cells in @reserved@ or in @picked@.
--
-- The caller supplies:
--
-- * @ctx@      - the 'SelectorContext' whose histogram scoped the
--   selection (used by 'PFromOtherFrames' to see which cells exist).
-- * @okMap@    - cell-to-Oklab; required by 'POklabNeighbors'.
-- * @reserved@ - cells that must not be picked (e.g. spine cells).
-- * @picked@   - the cells the selector already chose.
padTo
  :: Padding
  -> Int
  -> SelectorContext
  -> V.Vector Oklab
  -> V.Vector Int
  -> V.Vector Int
  -> V.Vector Int
padTo rule k ctx okMap reserved picked
  | V.length picked >= k = V.take k picked
  | otherwise = case rule of
      PNone            -> picked
      PFromOtherFrames -> padFromOtherFrames k ctx reserved picked
      PLatticeBFS      -> padLatticeBFS      k ctx reserved picked
      POklabNeighbors  -> padOklabNeighbors  k ctx okMap reserved picked

-- ---------------------------------------------------------------------
-- Implementations
-- ---------------------------------------------------------------------

padFromOtherFrames
  :: Int -> SelectorContext -> V.Vector Int -> V.Vector Int -> V.Vector Int
padFromOtherFrames k ctx reserved picked =
  let taken = V.toList reserved <> V.toList picked
      isTaken c = c `elem` taken
      occupied c =
        V.any (\row -> (row V.! c) > 0) (scFrameHistogram ctx)
      candidates =
        [ c | c <- [0 .. scCardinality ctx - 1]
            , not (isTaken c)
            , occupied c ]
      need = k - V.length picked
      extras = V.fromList (take need candidates)
  in picked V.++ extras

padLatticeBFS
  :: Int -> SelectorContext -> V.Vector Int -> V.Vector Int -> V.Vector Int
padLatticeBFS k ctx reserved picked =
  let taken = V.toList reserved <> V.toList picked
      isTaken c = c `elem` taken
      need = k - V.length picked
      extras = V.fromList
             $ take need
             $ filter (not . isTaken)
                      [0 .. scCardinality ctx - 1]
  in picked V.++ extras

padOklabNeighbors
  :: Int
  -> SelectorContext
  -> V.Vector Oklab
  -> V.Vector Int
  -> V.Vector Int
  -> V.Vector Int
padOklabNeighbors k ctx okMap reserved picked =
  let taken = V.toList reserved <> V.toList picked
      isTaken c = c `elem` taken
      (cL, cA, cB) = centroidOklab okMap picked
      dist c =
        let Oklab l a b = okMap V.! c
            dL = l - cL; dA = a - cA; dB = b - cB
        in sqrt (dL * dL + dA * dA + dB * dB)
      need = k - V.length picked
      candidates =
        [ (dist c, c)
        | c <- [0 .. scCardinality ctx - 1]
        , not (isTaken c) ]
      sorted = sortBy (comparing fst <> comparing snd) candidates
      extras = V.fromList (take need (map snd sorted))
  in picked V.++ extras

centroidOklab :: V.Vector Oklab -> V.Vector Int -> (Double, Double, Double)
centroidOklab okMap picked
  | V.null picked = (0.5, 0, 0)
  | otherwise =
      let n = fromIntegral (V.length picked) :: Double
          (sL, sA, sB) =
            V.foldl'
              (\(aL, aA, aB) c ->
                 let Oklab l a b = okMap V.! c
                 in (aL + l, aA + a, aB + b))
              (0, 0, 0) picked
      in (sL / n, sA / n, sB / n)

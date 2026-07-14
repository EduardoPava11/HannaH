-- | Bridge a 'SchemePalette' + per-frame T4D samples to the shape
-- @Hannah.GIF.encodeAnimatedGif@ wants: one 'Palette' and a list of
-- 'Data.Vector.Vector Int' frames.
--
-- Under 'EGlobalOnly' the bridge flattens the scheme's spine + deltas
-- + deviations into one global palette of up to 256 cells and
-- re-indexes every frame against that global palette. Steps 7 (per-
-- frame deviation) and 9 (local color tables) will extend this
-- bridge with the richer emission paths.
module Hannah.PaletteScheme.Bridge
  ( schemeToPalette
  , schemeFramesToIndices
    -- * Per-frame palette emission (ESpineGlobalDeltasLocal / EAllLocal)
  , schemeToPerFramePalettes
  , schemeFramesToLocalIndices
  ) where

import qualified Data.Vector as V
import Data.List (nub)

import Hannah.Palette (Palette, mkPalette)
import Hannah.PaletteScheme
import Hannah.PaletteScheme.Compose (SchemePalette (..))
import Hannah.PaletteScheme.Quantize (QuantizerState (..))
import Hannah.PaletteScheme.Snap (runSnap, effectivePaletteCells)
import Hannah.Tesseract (T4D (..))

-- | Build the global @Palette@ that the GIF encoder consumes.
--
-- The flattening rule is emission-dependent:
--
-- * 'EGlobalOnly'             - union of spine ++ all group-deltas ++
--   all deviations, truncated to 256 cells in that order.
-- * 'ESpineGlobalDeltasLocal' / 'EAllLocal' - the @global@ table is
--   the spine only (deltas and deviations go into per-frame local
--   tables, emitted by Step 9's encoder).
--
-- Returns the @Palette@ plus the ordered vector of cell indices that
-- make up its entries, so 'schemeFramesToIndices' can reuse it.
schemeToPalette :: SchemePalette -> (Palette, V.Vector Int)
schemeToPalette sp =
  let ordered = case psEmission (spScheme sp) of
                  EGlobalOnly -> globalUnion sp
                  _           -> spGlobalCells sp
      truncated = V.take 256 ordered
      qs = spQuantizer sp
      t4dPoints =
        V.map (qsReconstruct qs) truncated
  in (mkPalette t4dPoints, truncated)

-- | Union of spine ++ each group delta ++ each frame deviation, in
-- insertion order, duplicates dropped. Length may exceed 256 -- the
-- caller truncates.
globalUnion :: SchemePalette -> V.Vector Int
globalUnion sp =
  let spine = V.toList (spGlobalCells sp)
      deltas = concatMap V.toList (V.toList (spGroupCells sp))
      devs   = concatMap V.toList (V.toList (spFrameDeviation sp))
      deduped = nub (spine ++ deltas ++ devs)
  in V.fromList deduped

-- | Snap every sample of every frame to the global palette and
-- return one @V.Vector Int@ of palette indices per frame. The per-
-- frame vectors have length equal to the input frame vectors.
schemeFramesToIndices
  :: SchemePalette
  -> V.Vector Int                         -- ^ ordered global cells (from 'schemeToPalette')
  -> V.Vector (V.Vector (T4D Double))     -- ^ per-frame samples
  -> [V.Vector Int]
schemeFramesToIndices sp globalCells perFrame =
  [ mapToGlobal (runSnap sp i frame) frame i
  | (i, frame) <- zip [0 ..] (V.toList perFrame)
  ]
  where
    -- 'runSnap' returns indices into the frame's effective palette.
    -- We need indices into the GLOBAL @Palette@. Translate via
    -- @effectivePaletteCells sp i V.! effIdx -> cell -> globalIdx@.
    mapToGlobal snapIdxs frameSamples i =
      let effCells = effectivePaletteCells sp i
          cellToGlobal = buildCellToGlobal globalCells
          _ = frameSamples  -- silence warning when snap is exact
      in V.map
           (\effIdx ->
              let cell =
                    if effIdx >= 0 && effIdx < V.length effCells
                      then effCells V.! effIdx
                      else 0
              in fromMaybeIdx (lookupGlobal cellToGlobal cell))
           snapIdxs

-- | Cell-index to global-palette-index table. @-1@ for cells not in
-- the global palette (shouldn't happen under 'EGlobalOnly' because
-- the global union includes everything).
buildCellToGlobal :: V.Vector Int -> V.Vector Int
buildCellToGlobal globalCells =
  let cells = V.toList globalCells
      maxCell = if null cells then -1 else maximum cells
      size = maxCell + 1
  in if size <= 0
       then V.empty
       else V.replicate size (-1 :: Int)
             V.// [(c, i) | (i, c) <- zip [0 ..] cells]

lookupGlobal :: V.Vector Int -> Int -> Int
lookupGlobal tbl c
  | c >= 0 && c < V.length tbl = tbl V.! c
  | otherwise = -1

fromMaybeIdx :: Int -> Int
fromMaybeIdx i = if i < 0 then 0 else i

-- ---------------------------------------------------------------------
-- Per-frame emission (ESpineGlobalDeltasLocal, EAllLocal)
-- ---------------------------------------------------------------------

-- | Build one 'Palette' per frame. Each frame's palette is the cells
-- of its own effective palette ('effectivePaletteCells'), truncated
-- to 256.
schemeToPerFramePalettes :: SchemePalette -> [(Palette, V.Vector Int)]
schemeToPerFramePalettes sp =
  let qs = spQuantizer sp
      nFrames = spTotalFrames sp
  in [ let cells    = V.take 256 (effectivePaletteCells sp i)
           t4dPts   = V.map (qsReconstruct qs) cells
       in (mkPalette t4dPts, cells)
     | i <- [0 .. nFrames - 1] ]

-- | Snap every frame's samples against ITS OWN palette and return the
-- per-frame palette-indices. Matches the output of
-- 'schemeToPerFramePalettes'.
schemeFramesToLocalIndices
  :: SchemePalette
  -> [(Palette, V.Vector Int)]            -- ^ per-frame (palette, cells)
  -> V.Vector (V.Vector (T4D Double))     -- ^ per-frame samples
  -> [V.Vector Int]
schemeFramesToLocalIndices sp palList perFrame =
  let palVec = V.fromList palList
  in [ snapFrameLocal sp palVec i frame
     | (i, frame) <- zip [0 ..] (V.toList perFrame) ]

snapFrameLocal
  :: SchemePalette
  -> V.Vector (Palette, V.Vector Int)
  -> Int
  -> V.Vector (T4D Double)
  -> V.Vector Int
snapFrameLocal sp palVec i samples
  | i < 0 || i >= V.length palVec = V.replicate (V.length samples) 0
  | otherwise =
      let (_, cells) = palVec V.! i
          -- Reuse the Snap interpreter: feed it the scheme's effective
          -- palette for frame i, then reindex the returned
          -- effective-palette indices against the local palette (which
          -- are the same set, truncated to 256, in order).
          effSnapped = runSnap sp i samples
          effCells   = effectivePaletteCells sp i
          localTbl   = buildEffToLocal cells effCells
      in V.map (\effIdx ->
                  if effIdx >= 0 && effIdx < V.length localTbl
                    then let l = localTbl V.! effIdx
                         in if l >= 0 then l else 0
                    else 0)
               effSnapped

-- | Translate effective-palette indices (produced by 'runSnap') to
-- local-palette indices (i.e. positions in the per-frame palette
-- returned by 'schemeToPerFramePalettes').
buildEffToLocal :: V.Vector Int -> V.Vector Int -> V.Vector Int
buildEffToLocal localCells effCells =
  V.generate (V.length effCells) $ \effIdx ->
    let c = effCells V.! effIdx
        find j
          | j >= V.length localCells = -1
          | localCells V.! j == c    = j
          | otherwise                = find (j + 1)
    in find 0

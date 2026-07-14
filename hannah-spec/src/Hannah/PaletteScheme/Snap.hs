-- | Interpreter for Layer 7 of 'Hannah.PaletteScheme.PaletteScheme':
-- assign pixels in a frame to indices into that frame's effective
-- palette.
--
-- The "effective palette" of frame @i@ is the union of:
--
-- * spine cells (or flat-palette cells under 'CFlatGlobal')
-- * the frame's group-delta cells
-- * the frame's deviation cells (empty until Step 7)
--
-- Each 'SnapRule' backend returns a vector of palette-indices
-- (indices into the effective palette, not raw cell indices). The
-- mapping from effective-palette index to cell index is
-- @effectivePaletteCells sp frameIdx V.! effIdx@.
module Hannah.PaletteScheme.Snap
  ( effectivePaletteCells
  , runSnap
  ) where

import qualified Data.Vector as V

import Hannah.Oklab (Oklab (..), deltaE)
import Hannah.PaletteScheme
import Hannah.PaletteScheme.Compose (SchemePalette (..))
import Hannah.PaletteScheme.Quantize (QuantizerState (..))
import Hannah.Tesseract (T4D (..))

-- | The ordered list of cells that make up frame @frameIdx@'s
-- effective palette: spine ++ group-delta[frameIdx div 4] ++ deviation.
effectivePaletteCells :: SchemePalette -> Int -> V.Vector Int
effectivePaletteCells sp frameIdx =
  let spine = spGlobalCells sp
      g = frameIdx `div` 4
      delta =
        if g < V.length (spGroupCells sp)
          then spGroupCells sp V.! g
          else V.empty
      dev =
        if frameIdx < V.length (spFrameDeviation sp)
          then spFrameDeviation sp V.! frameIdx
          else V.empty
  in spine V.++ delta V.++ dev

-- | Assign each pixel of a frame to an index into that frame's
-- effective palette.
--
-- @samples@ is one T4D value per pixel. The result is the same length
-- as @samples@; each entry is a valid index into
-- @effectivePaletteCells sp frameIdx@.
runSnap
  :: SchemePalette
  -> Int                   -- ^ frame index
  -> V.Vector (T4D Double) -- ^ per-pixel samples for this frame
  -> V.Vector Int
runSnap sp frameIdx samples =
  let effCells = effectivePaletteCells sp frameIdx
      qs = spQuantizer sp
      okMap = spCellOklab sp
  in case psSnap (spScheme sp) of
       GOklabNearest   -> snapOklab   effCells okMap samples
       GT4DEuclidean   -> snapT4D     effCells qs samples
       GTesseractExact -> snapExact   effCells qs samples

-- | Snap by Oklab distance: the pixel's Oklab (derived from its T4D
-- sample via linear sRGB) picks the closest cell in the effective
-- palette.
snapOklab
  :: V.Vector Int
  -> V.Vector Oklab
  -> V.Vector (T4D Double)
  -> V.Vector Int
snapOklab effCells okMap samples
  | V.null effCells = V.replicate (V.length samples) 0
  | otherwise =
      V.map (\p -> nearestEffOklab effCells okMap (toOklab p)) samples

nearestEffOklab
  :: V.Vector Int -> V.Vector Oklab -> Oklab -> Int
nearestEffOklab effCells okMap o =
  let n = V.length effCells
  in V.minIndex (V.generate n $ \i ->
                    deltaE o (okMap V.! (effCells V.! i)))

-- | Convert a sample to Oklab. Drops T.
toOklab :: T4D Double -> Oklab
toOklab (T4D r g b _t) =
  let clamp = max 0 . min 1
      sD x | x <= 0.04045 = x / 12.92
           | otherwise    = ((x + 0.055) / 1.055) ** 2.4
      rL = sD (clamp r); gL = sD (clamp g); bL = sD (clamp b)
      -- Inline linearToOklab to avoid an extra import.
      lm = 0.4122214708 * rL + 0.5363325363 * gL + 0.0514459929 * bL
      mm = 0.2119034982 * rL + 0.6806995451 * gL + 0.1073969566 * bL
      sm = 0.0883024619 * rL + 0.2817188376 * gL + 0.6299787005 * bL
      cb x | x < 0     = negate ((negate x) ** (1/3))
           | otherwise = x ** (1/3)
      l_ = cb lm; m_ = cb mm; s_ = cb sm
  in Oklab (0.2104542553 * l_ + 0.7936177850 * m_ - 0.0040720468 * s_)
           (1.9779984951 * l_ - 2.4285922050 * m_ + 0.4505937099 * s_)
           (0.0259040371 * l_ + 0.7827717662 * m_ - 0.8086757660 * s_)

-- | Snap by 4D Euclidean distance. Uses all four axes in the metric
-- (and therefore couples them); present as a reference, not a
-- default for 4D-clean work.
snapT4D
  :: V.Vector Int
  -> QuantizerState
  -> V.Vector (T4D Double)
  -> V.Vector Int
snapT4D effCells qs samples
  | V.null effCells = V.replicate (V.length samples) 0
  | otherwise =
      let centroids = V.map (qsReconstruct qs) effCells
          d (T4D r1 g1 b1 t1) (T4D r2 g2 b2 t2) =
            let dR = r1 - r2; dG = g1 - g2; dB = b1 - b2; dT = t1 - t2
            in sqrt (dR * dR + dG * dG + dB * dB + dT * dT)
          nearest p =
            V.minIndex (V.map (d p) centroids)
      in V.map nearest samples

-- | Strict 4D-pure snap: quantize the pixel to its own cell, then
-- look up that cell's index within the effective palette. Pixels
-- whose quantized cell is not in the palette fall back to the
-- effective palette's index 0 (the first spine cell). That fallback
-- is the one explicit concession to the finite palette; everything
-- else stays axis-aligned.
snapExact
  :: V.Vector Int
  -> QuantizerState
  -> V.Vector (T4D Double)
  -> V.Vector Int
snapExact effCells qs samples
  | V.null effCells = V.replicate (V.length samples) 0
  | otherwise =
      let classify = qsClassify qs
          cellToEffIdx = buildCellToEff effCells
      in V.map
           (\p ->
              let cell = classify p
              in if cell >= 0 && cell < V.length cellToEffIdx
                   then let e = cellToEffIdx V.! cell
                        in if e >= 0 then e else 0
                   else 0)
           samples

-- | Reverse lookup: @cellToEff V.! c@ is the effective-palette index
-- if @c@ is in the palette, else @-1@.
buildCellToEff :: V.Vector Int -> V.Vector Int
buildCellToEff effCells =
  let maxCell = if V.null effCells then -1 else V.maximum effCells
      size = maxCell + 1
      empty = V.replicate size (-1 :: Int)
  in if size <= 0
       then V.empty
       else empty V.// [(c, i) | (i, c) <- zip [0 ..] (V.toList effCells)]

-- | Half-block Unicode renderer. One terminal cell becomes two pixels
-- stacked vertically: U+2580 UPPER HALF BLOCK with /foreground/ = upper
-- pixel color and /background/ = lower pixel color.
--
-- This is the portable baseline. Sixel and Kitty renderers will later
-- sit behind the same 'renderImage' contract.
module Hannah.TUI.Render.Blocks
  ( renderImage
  , cellsForPlane
  ) where

import qualified Data.Vector as V
import Graphics.Vty (Image, Color, defAttr, horizCat, vertCat, char,
                     withForeColor, withBackColor, rgbColor)

import Hannah.Oklab

-- | Render a 2D plane of 8-bit sRGB triples into a vty 'Image'. The
-- source plane must have even height (pairs of rows collapse into one
-- cell); odd-height inputs are bottom-padded with black.
renderImage :: V.Vector (V.Vector SRGB8) -> Image
renderImage rows =
  let paddedRows = pad rows
      pairs = [ (paddedRows V.! i, paddedRows V.! (i + 1))
              | i <- [0, 2 .. V.length paddedRows - 1] ]
  in vertCat (map lineFromPair pairs)

pad :: V.Vector (V.Vector SRGB8) -> V.Vector (V.Vector SRGB8)
pad v
  | odd (V.length v) =
      v `V.snoc` V.replicate (V.length (V.head v)) (SRGB8 0 0 0)
  | otherwise = v

lineFromPair :: (V.Vector SRGB8, V.Vector SRGB8) -> Image
lineFromPair (topRow, botRow) =
  horizCat [ cell t b | (t, b) <- zip (V.toList topRow) (V.toList botRow) ]

cell :: SRGB8 -> SRGB8 -> Image
cell top bot =
  char (withForeColor (withBackColor defAttr (toVtyColor bot)) (toVtyColor top)) '\x2580'

toVtyColor :: SRGB8 -> Color
toVtyColor (SRGB8 r g b) = rgbColor (fromIntegral r :: Int)
                                    (fromIntegral g :: Int)
                                    (fromIntegral b :: Int)

-- | Helper: expand a palette-indexed image (like a Fingerprint) into the
-- row-of-rows format 'renderImage' wants. Each indexed pixel becomes a
-- 2-wide horizontal block so the aspect ratio roughly matches Xcode's
-- square pixels.
cellsForPlane
  :: Int                      -- ^ width in pixels
  -> Int                      -- ^ height in pixels
  -> (Int -> Int -> SRGB8)    -- ^ sampler
  -> V.Vector (V.Vector SRGB8)
cellsForPlane w h sample =
  V.generate h $ \y ->
    V.generate (w * 2) $ \x -> sample (x `div` 2) y

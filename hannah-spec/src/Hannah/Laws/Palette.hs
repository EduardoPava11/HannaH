-- | Palette dual-rep laws.
--
-- The k-means / distance / assignment laws that used to live here
-- were deleted on 2026-04-21 alongside the kmeans functions
-- themselves; palette-building now routes through
-- "Hannah.PaletteScheme" and its dedicated laws in
-- "Hannah.Laws.PaletteScheme".
module Hannah.Laws.Palette (laws) where

import Test.QuickCheck
import qualified Data.Vector as V

import Hannah.Oklab (deltaE)
import Hannah.Palette
import Hannah.Tesseract

laws :: [(String, Property)]
laws =
  [ ("palette dual-rep: oklab == map t4dToOklab t4d",
     property prop_paletteDualRep)
  , ("palette sizes: |t4d| == |oklab| == paletteSize",
     property prop_paletteSizesMatch)
  , ("paletteCentroids is paletteT4D",
     property prop_centroidsAlias)
  ]

genT4D :: Gen (T4D Double)
genT4D = T4D <$> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

prop_paletteDualRep :: Property
prop_paletteDualRep =
  forAll (do n <- choose (1, 8); V.fromList <$> vectorOf n genT4D) $ \t4d ->
    let pal = mkPalette t4d
        expected = V.map t4dToOklab t4d
        zipped = V.zip (paletteOklab pal) expected
    in V.all (\(a, b) -> deltaE a b < 1e-12) zipped

prop_paletteSizesMatch :: Property
prop_paletteSizesMatch =
  forAll (do n <- choose (1, 8); V.fromList <$> vectorOf n genT4D) $ \t4d ->
    let pal = mkPalette t4d
    in V.length (paletteT4D pal) == V.length (paletteOklab pal)
       && paletteSize pal == V.length t4d

prop_centroidsAlias :: Property
prop_centroidsAlias =
  forAll (do n <- choose (1, 8); V.fromList <$> vectorOf n genT4D) $ \t4d ->
    let pal = mkPalette t4d
    in paletteCentroids pal == paletteT4D pal

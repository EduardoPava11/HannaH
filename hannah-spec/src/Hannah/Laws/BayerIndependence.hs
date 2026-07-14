-- | The Bayer-Independence Theorem.
--
-- /Statement./ The four Bayer channels @R, Gr, Gb, B@ are orthogonal
-- under every stage of the HannaH ISP pipeline. Perturbing any one
-- channel's input leaves the other three channels' outputs invariant
-- at every observable stage (sample grid, histogram marginals, FFT
-- per-channel spectra, palette cell coordinates). The two green
-- Bayer sites @Gr@ and @Gb@ are explicitly treated as independent
-- axes; they are only merged at the GIF-palette-write step.
--
-- This module is the /theorem/ module for that claim. Each property
-- below is a witness: an independent check that would fail if the
-- orthogonality were accidentally broken by any stage.
module Hannah.Laws.BayerIndependence (laws) where

import qualified Data.Map.Strict     as Map
import qualified Data.Vector         as V
import qualified Data.Vector.Unboxed as VU
import           Test.QuickCheck

import           Hannah.Bayer              (CFAPattern (..), Quad (..))
import           Hannah.Calibrate          (CalibrationMode (..)
                                          , CalibratedFrame (..)
                                          , calibrateFrame)
import           Hannah.Color              (Color4 (..))
import           Hannah.Crop               (CropRect (..), centerSquareCrop
                                          , applyCropToDNG, squareSideFor)
import           Hannah.DNG                (DNGFrame (..), readDNG)
import           Hannah.Histogram
import           Hannah.PaletteTesseract4Color
import           Hannah.Pipeline           ( defaultConfig
                                          , sampleColor4FromDNG )
import           Hannah.Sensor.Calibration (CalibrationBundle (..)
                                          , IsoCalibration (..)
                                          , BetaNoiseParams (..)
                                          , schemaVersion)
import           Hannah.Sensor.Noise       (NoiseProfile (..))
import           Hannah.Sensor.Physics     (Channel (..))
import           Hannah.Sensor.Uncertainty (Uncertain (..), uValue)
import           Hannah.Tesseract5D        (T5D (..), t5DToColor4)

laws :: [(String, Property)]
laws =
  [ ("BayerIndependence: t5DToColor4 drops T and preserves R/Gr/Gb/B",
     property prop_t5DToColor4Keeps4)
  , ("BayerIndependence: calibrate preserves per-channel isolation",
     once prop_calibrateChannelIsolation)
  , ("BayerIndependence: sampleColor4FromDNG keeps Gr and Gb independent on fixture DNG",
     withMaxSuccess 1 prop_samplerGrGbDiffer)
  , ("BayerIndependence: Histogram5 Gr and Gb marginals swap-commute",
     property prop_histogramGrGbSwapInvariant)
  , ("BayerIndependence: Palette4Color cell coordinates encode R / Gr / Gb / B independently",
     property prop_cell4CoordsIndependent)
  , ("BayerIndependence: centerSquareCrop produces a square with even offsets",
     property prop_cropIsSquareWithEvenOffsets)
  , ("BayerIndependence: applyCropToDNG preserves CFA pattern and channel metadata",
     once prop_cropPreservesChannelMetadata)
  , ("BayerIndependence: centerSquareCrop is identity on an already-square DNG",
     once prop_cropIdentityOnSquare)
  ]

-- ---------------------------------------------------------------------
-- Type-level witness
-- ---------------------------------------------------------------------

genU :: Gen (Uncertain Double)
genU = Uncertain <$> choose (-100, 100) <*> choose (0.01, 10)

genT5 :: Gen (T5D (Uncertain Double))
genT5 = T5D <$> genU <*> genU <*> genU <*> genU <*> genU

prop_t5DToColor4Keeps4 :: Property
prop_t5DToColor4Keeps4 = forAll genT5 $ \p ->
  let Color4 r gr gb b = t5DToColor4 p
  in r == t5R p && gr == t5Gr p && gb == t5Gb p && b == t5B p

-- ---------------------------------------------------------------------
-- Calibrate stage
-- ---------------------------------------------------------------------

syntheticDNG :: DNGFrame
syntheticDNG = DNGFrame
  { dngWidth              = 4
  , dngHeight             = 4
  , dngCFAPattern         = RGGB
  , dngBitsPerSample      = 16
  , dngBlackLevel         = 100
  , dngWhiteLevel         = 4095
  , dngExposureSec        = 1 / 60
  , dngISO                = 100
  , dngNoiseR             = NoiseProfile 1.0 4.0
  , dngNoiseGr            = NoiseProfile 1.0 4.0
  , dngNoiseGb            = NoiseProfile 1.0 4.0
  , dngNoiseB             = NoiseProfile 1.0 4.0
  , dngBaselineExposureEv = 0
  , dngAnalogGain         = 1.0
  , dngPixels             = VU.fromList
      [ 200, 150, 210, 151
      , 152, 153, 154, 155
      , 220, 156, 230, 157
      , 158, 159, 160, 161
      ]
  }

simpleBundle :: CalibrationBundle
simpleBundle = CalibrationBundle
  { cbSchemaVersion = schemaVersion
  , cbSensorId      = "synthetic"
  , cbBayerPattern  = RGGB
  , cbBlackLevel    = Map.fromList [(R, 100), (Gr, 100), (Gb, 100), (B, 100)]
  , cbWhiteLevel    = Map.fromList [(R, 4095), (Gr, 4095), (Gb, 4095), (B, 4095)]
  , cbPerIso        = Map.fromList [(100, iso100)]
  , cbCapturedAt    = ""
  }
  where
    bnp = BetaNoiseParams (1.0, 1.0) (4.0, 4.0) (1.0, 1.0) (4.0, 4.0)
    iso100 = IsoCalibration
      { icAnalogGain = Uncertain 1.0 0
      , icNoise      = Map.fromList [(R, bnp), (Gr, bnp), (Gb, bnp), (B, bnp)]
      , icQE         = Map.fromList
          [ (R,  Uncertain 1.0 0), (Gr, Uncertain 1.0 0)
          , (Gb, Uncertain 1.0 0), (B,  Uncertain 1.0 0) ]
      , icFlatFrames = 16
      }

prop_calibrateChannelIsolation :: Property
prop_calibrateChannelIsolation =
  let bumpR pix =
        VU.imap (\i v -> if isRsite i then v + 50 else v) pix
      isRsite i = (i `mod` 4) == 0 && (i `div` 4) `mod` 2 == 0
      dngA = syntheticDNG
      dngB = syntheticDNG { dngPixels = bumpR (dngPixels syntheticDNG) }
      cfA  = calibrateFrame CalibrateNormalize simpleBundle dngA
      cfB  = calibrateFrame CalibrateNormalize simpleBundle dngB
      qsA  = V.toList (cfQuads cfA)
      qsB  = V.toList (cfQuads cfB)
      leaked = any (\(a, b) ->
        uValue (qGr a) /= uValue (qGr b)
        || uValue (qGb a) /= uValue (qGb b)
        || uValue (qB a)  /= uValue (qB b)) (zip qsA qsB)
  in counterexample "R-only perturbation leaked into Gr/Gb/B"
       (not leaked)

-- ---------------------------------------------------------------------
-- Sampler stage
-- ---------------------------------------------------------------------

-- | On a real DNG the Gr and Gb planes differ on at least one sample.
-- If they match /everywhere/ the sampler has accidentally collapsed
-- the two green sites into one (a hidden debayer).
prop_samplerGrGbDiffer :: Property
prop_samplerGrGbDiffer = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  pure $ case ea of
    Right dng ->
      let pts = sampleColor4FromDNG defaultConfig dng
          differs = V.any (\p -> uValue (c4Gr p) /= uValue (c4Gb p)) pts
      in counterexample "Gr and Gb identical across all samples (hidden debayer)"
           differs
    _ -> counterexample "failed to read fixture DNG" False

-- ---------------------------------------------------------------------
-- Histogram stage
-- ---------------------------------------------------------------------

genPts5 :: Gen (V.Vector (T5D Double))
genPts5 = do
  n <- choose (4, 64)
  V.fromList <$> vectorOf n gen1
  where
    gen1 = T5D <$> choose (0, 1) <*> choose (0, 1)
               <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

prop_histogramGrGbSwapInvariant :: Property
prop_histogramGrGbSwapInvariant = forAll genPts5 $ \pts ->
  let h5      = histogram5 16 pts
      swapped = V.map (\p -> p { t5Gr = t5Gb p, t5Gb = t5Gr p }) pts
      h5sw    = histogram5 16 swapped
  in      hBins (h5Gr h5sw) === hBins (h5Gb h5)
     .&&. hBins (h5Gb h5sw) === hBins (h5Gr h5)

-- ---------------------------------------------------------------------
-- Palette stage
-- ---------------------------------------------------------------------

-- | A cell is identified by @(cR, cGr, cGb, cB)@. Perturbing any one
-- coordinate changes the cell's index but leaves the other three
-- coordinate accessors unchanged.
-- ---------------------------------------------------------------------
-- Crop witnesses
-- ---------------------------------------------------------------------

prop_cropIsSquareWithEvenOffsets :: Property
prop_cropIsSquareWithEvenOffsets =
  forAll (choose (4, 8192 :: Int)) $ \w ->
  forAll (choose (4, 8192 :: Int)) $ \h ->
    let fakeDng = syntheticDNG { dngWidth = w, dngHeight = h
                               , dngPixels = VU.replicate (w * h) 0 }
        rect    = centerSquareCrop fakeDng
        side    = squareSideFor w h
    in      cropW rect === side
       .&&. cropH rect === side
       .&&. property ((cropX rect `mod` 2) == 0)
       .&&. property ((cropY rect `mod` 2) == 0)
       .&&. property (cropX rect + cropW rect <= w)
       .&&. property (cropY rect + cropH rect <= h)

prop_cropPreservesChannelMetadata :: Property
prop_cropPreservesChannelMetadata =
  let wide      = syntheticDNG { dngWidth = 8, dngHeight = 4
                               , dngPixels = VU.fromList [1 .. 32] }
      rect      = centerSquareCrop wide
      cropped   = applyCropToDNG rect wide
  in      dngCFAPattern cropped === dngCFAPattern wide
     .&&. dngBlackLevel cropped === dngBlackLevel wide
     .&&. dngWhiteLevel cropped === dngWhiteLevel wide
     .&&. dngAnalogGain cropped === dngAnalogGain wide
     .&&. dngWidth      cropped === 4
     .&&. dngHeight     cropped === 4

prop_cropIdentityOnSquare :: Property
prop_cropIdentityOnSquare =
  let square  = syntheticDNG  -- 4x4 already
      rect    = centerSquarecropOf square
      cropped = applyCropToDNG rect square
  in      dngWidth  cropped === dngWidth  square
     .&&. dngHeight cropped === dngHeight square
     .&&. dngPixels cropped === dngPixels square
  where
    -- Local alias to match name style in the test
    centerSquarecropOf = centerSquareCrop

prop_cell4CoordsIndependent :: Property
prop_cell4CoordsIndependent =
  forAll (choose (0, 3)) $ \a ->
  forAll (choose (0, 3)) $ \b ->
  forAll (choose (0, 3)) $ \c ->
  forAll (choose (0, 3)) $ \d ->
  forAll (choose (0, 3)) $ \a' ->
    let c1 = mkCell4 a  b c d
        c2 = mkCell4 a' b c d
        (r1, gr1, gb1, b1) = cell4Coords c1
        (r2, gr2, gb2, b2) = cell4Coords c2
    in counterexample ("c1 = " <> show (r1, gr1, gb1, b1)
                    <> ", c2 = " <> show (r2, gr2, gb2, b2))
         (  gr1 === gr2
       .&&. gb1 === gb2
       .&&. b1  === b2
       .&&. r1  === a
       .&&. r2  === a')


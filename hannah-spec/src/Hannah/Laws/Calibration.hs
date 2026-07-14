{-# LANGUAGE OverloadedStrings #-}
-- | Laws for 'Hannah.Sensor.Calibration' covering the JSON round-trip
-- contract that the Swift @CalibrationBundle@ relies on.
module Hannah.Laws.Calibration (laws) where

import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as VU
import           Test.QuickCheck

import           Hannah.Bayer              (CFAPattern (..))
import           Hannah.DNG                (DNGFrame (..), applyCalibration)
import           Hannah.Sensor.Calibration
import           Hannah.Sensor.Noise       (NoiseProfile (..))
import           Hannah.Sensor.Physics     (Channel (..))
import           Hannah.Sensor.Uncertainty (Uncertain (..))

laws :: [(String, Property)]
laws =
  [ ("Calibration: encodeBundle . decodeBundle is identity on emptyBundle",
     once prop_roundtripEmpty)
  , ("Calibration: encodeBundle . decodeBundle is identity on a populated bundle",
     once prop_roundtripPopulated)
  , ("Calibration: lookupIso with empty cbPerIso returns Nothing",
     once prop_lookupIsoEmpty)
  , ("Calibration: lookupIso picks the closest-ISO entry",
     once prop_lookupIsoClosest)
  , ("Calibration: default lookups fall back when bundle is empty",
     once prop_defaultsFallBack)
  , ("Calibration: applyCalibration Nothing is identity on DNGFrame fields",
     once prop_applyCalibrationNothingIsIdentity)
  , ("Calibration: applyCalibration (Just bundle) replaces gain + noise + levels",
     once prop_applyCalibrationJustOverrides)
  ]

-- ---------------------------------------------------------------------
-- Round-trip
-- ---------------------------------------------------------------------

prop_roundtripEmpty :: Property
prop_roundtripEmpty =
  decodeBundle (encodeBundle emptyBundle) === Right emptyBundle

prop_roundtripPopulated :: Property
prop_roundtripPopulated =
  decodeBundle (encodeBundle exampleBundle) === Right exampleBundle

-- | Sample bundle covering every codec path: multi-channel black /
-- white, two ISOs, populated BetaNoiseParams + QE.
exampleBundle :: CalibrationBundle
exampleBundle = CalibrationBundle
  { cbSchemaVersion = schemaVersion
  , cbSensorId      = "iPhone17Pro:rear-48mp"
  , cbBayerPattern  = RGGB
  , cbBlackLevel    = Map.fromList
      [ (R, 528), (Gr, 528), (Gb, 528), (B, 528) ]
  , cbWhiteLevel    = Map.fromList
      [ (R, 16383), (Gr, 16383), (Gb, 16383), (B, 16383) ]
  , cbPerIso        = Map.fromList
      [ (100, iso100), (800, iso800) ]
  , cbCapturedAt    = "2026-04-22T12:00:00Z"
  }
  where
    bnp = BetaNoiseParams
      { bnpAlphaPost = (1.02, 1.04)
      , bnpBetaPost  = (15.0, 17.0)
      , bnpCi95Alpha = (0.98, 1.06)
      , bnpCi95Beta  = (14.0, 18.0)
      }
    noise = Map.fromList [(R, bnp), (Gr, bnp), (Gb, bnp), (B, bnp)]
    qe    = Map.fromList
      [ (R,  Uncertain 0.42 0.02)
      , (Gr, Uncertain 0.55 0.02)
      , (Gb, Uncertain 0.55 0.02)
      , (B,  Uncertain 0.38 0.02)
      ]
    iso100 = IsoCalibration
      { icAnalogGain = Uncertain 1.02 0.01
      , icNoise      = noise
      , icQE         = qe
      , icFlatFrames = 32
      }
    iso800 = IsoCalibration
      { icAnalogGain = Uncertain 7.40 0.15
      , icNoise      = noise
      , icQE         = qe
      , icFlatFrames = 24
      }

-- ---------------------------------------------------------------------
-- Lookups
-- ---------------------------------------------------------------------

prop_lookupIsoEmpty :: Property
prop_lookupIsoEmpty =
  property (lookupIso 100 emptyBundle === Nothing)

prop_lookupIsoClosest :: Property
prop_lookupIsoClosest =
  case lookupIso 400 exampleBundle of
    Nothing -> counterexample "lookupIso returned Nothing unexpectedly" False
    Just ic -> counterexample
                 ("expected ISO 100 entry (closer to 400 than 800); got " <> show ic)
                 (icFlatFrames ic === 32)

prop_defaultsFallBack :: Property
prop_defaultsFallBack =
      lookupBlackLevel R emptyBundle 528   === 528
 .&&. lookupWhiteLevel R emptyBundle 16383 === 16383
 .&&. lookupQE R 100 emptyBundle (Uncertain 0.5 0) === Uncertain 0.5 0

-- ---------------------------------------------------------------------
-- applyCalibration laws (Phase 3)
-- ---------------------------------------------------------------------

-- | Synthetic DNGFrame with distinctive field values we can inspect
-- after merging with calibration.
exampleDNG :: DNGFrame
exampleDNG = DNGFrame
  { dngWidth              = 8
  , dngHeight             = 8
  , dngCFAPattern         = RGGB
  , dngBitsPerSample      = 16
  , dngBlackLevel         = 123
  , dngWhiteLevel         = 45678
  , dngExposureSec        = 1 / 240
  , dngISO                = 100
  , dngNoiseR             = NoiseProfile 0.5 8.0
  , dngNoiseGr            = NoiseProfile 0.5 8.0
  , dngNoiseGb            = NoiseProfile 0.5 8.0
  , dngNoiseB             = NoiseProfile 0.5 8.0
  , dngBaselineExposureEv = 0
  , dngAnalogGain         = 2.5
  , dngPixels             = VU.replicate 64 0
  }

-- | 'applyCalibration Nothing' is the identity on every field we care
-- about (width / height / pixels are compared elsewhere; here we focus
-- on the sensor-physics fields the bundle overrides).
prop_applyCalibrationNothingIsIdentity :: Property
prop_applyCalibrationNothingIsIdentity =
  let result = applyCalibration Nothing exampleDNG
  in      dngAnalogGain result === dngAnalogGain exampleDNG
     .&&. dngBlackLevel result === dngBlackLevel exampleDNG
     .&&. dngWhiteLevel result === dngWhiteLevel exampleDNG
     .&&. dngNoiseR     result === dngNoiseR     exampleDNG
     .&&. dngNoiseGr    result === dngNoiseGr    exampleDNG
     .&&. dngNoiseGb    result === dngNoiseGb    exampleDNG
     .&&. dngNoiseB     result === dngNoiseB     exampleDNG

-- | When the bundle supplies per-channel values, 'applyCalibration'
-- writes them into the DNGFrame. Verifies the lookup chain actually
-- fires.
prop_applyCalibrationJustOverrides :: Property
prop_applyCalibrationJustOverrides =
  let bundle = exampleBundleForMerge
      result = applyCalibration (Just bundle) exampleDNG
  in      dngAnalogGain result === 1.02                      -- overridden
     .&&. dngBlackLevel result === 528                       -- overridden
     .&&. dngWhiteLevel result === 16383                     -- overridden
     .&&. noiseAlpha (dngNoiseR result) === 0.98             -- overridden (CI low)
     .&&. noiseBeta  (dngNoiseR result) === 14.0             -- overridden (CI low)

-- | Reused from the roundtrip law, exposed here so the override law
-- doesn't duplicate the fixture.
exampleBundleForMerge :: CalibrationBundle
exampleBundleForMerge = CalibrationBundle
  { cbSchemaVersion = schemaVersion
  , cbSensorId      = "iPhone17Pro:rear-48mp"
  , cbBayerPattern  = RGGB
  , cbBlackLevel    = Map.fromList [(R, 528), (Gr, 528), (Gb, 528), (B, 528)]
  , cbWhiteLevel    = Map.fromList [(R, 16383), (Gr, 16383), (Gb, 16383), (B, 16383)]
  , cbPerIso        = Map.fromList [(100, iso100)]
  , cbCapturedAt    = "2026-04-22T12:00:00Z"
  }
  where
    bnp = BetaNoiseParams
      { bnpAlphaPost = (1.02, 1.04)
      , bnpBetaPost  = (15.0, 17.0)
      , bnpCi95Alpha = (0.98, 1.06)
      , bnpCi95Beta  = (14.0, 18.0)
      }
    iso100 = IsoCalibration
      { icAnalogGain = Uncertain 1.02 0.01
      , icNoise      = Map.fromList [(R, bnp), (Gr, bnp), (Gb, bnp), (B, bnp)]
      , icQE         = Map.fromList
          [ (R,  Uncertain 0.42 0.02)
          , (Gr, Uncertain 0.55 0.02)
          , (Gb, Uncertain 0.55 0.02)
          , (B,  Uncertain 0.38 0.02)
          ]
      , icFlatFrames = 32
      }

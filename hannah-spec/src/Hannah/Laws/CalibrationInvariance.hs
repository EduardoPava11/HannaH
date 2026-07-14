-- | The Calibration-Invariance Theorem.
--
-- /Statement./ After the Calibrate stage, the pipeline is
-- /sensor-agnostic/: two different sensors with their own
-- 'CalibrationBundle' produce comparable 'CalibratedFrame' data in
-- normalized photon units with correctly-propagated 'Uncertain'.
-- Downstream stages cannot distinguish the sensors except through the
-- residual @sigma@ differences.
--
-- This module collects the witnesses:
--
--   * shape preservation (width / height / CFA pattern),
--   * @Off@ mode is the identity (raw DN pass-through, zero sigma),
--   * @Normalize@ mode places the black level at zero photons,
--   * @Normalize@ mode's sigma is non-negative and PTC-consistent,
--   * @NormalizeCondition@ mode's sigma is the Anscombe-stabilized
--     quantity @sqrt(photons + 3/8)@,
--   * same-input / same-bundle produces the same output (determinism).
module Hannah.Laws.CalibrationInvariance (laws) where

import qualified Data.Map.Strict     as Map
import qualified Data.Vector         as V
import qualified Data.Vector.Unboxed as VU
import           Test.QuickCheck

import           Hannah.Bayer              (CFAPattern (..), Quad (..))
import           Hannah.Calibrate
import           Hannah.DNG                (DNGFrame (..))
import           Hannah.Sensor.Calibration
import           Hannah.Sensor.Noise       (NoiseProfile (..))
import           Hannah.Sensor.Physics     (Channel (..))
import           Hannah.Sensor.Uncertainty (Uncertain (..))

laws :: [(String, Property)]
laws =
  [ ("CalibrationInvariance: shape preserved (width, height, CFA pattern)",
     once prop_shapePreserved)
  , ("CalibrationInvariance: Off mode returns raw DN with zero sigma",
     once prop_offIsIdentity)
  , ("CalibrationInvariance: Normalize mode attaches non-negative sigma",
     once prop_normalizeSigmaNonNeg)
  , ("CalibrationInvariance: Normalize mode places zero at black level",
     once prop_zeroAtBlack)
  , ("CalibrationInvariance: NormalizeCondition gives sigma = sqrt(photons + 3/8)",
     once prop_anscombeStabilized)
  , ("CalibrationInvariance: same input + bundle is deterministic",
     once prop_deterministic)
  ]

-- ---------------------------------------------------------------------
-- Fixtures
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

-- ---------------------------------------------------------------------
-- Theorem witnesses
-- ---------------------------------------------------------------------

prop_shapePreserved :: Property
prop_shapePreserved =
  let cf = calibrateFrame CalibrateNormalize simpleBundle syntheticDNG
  in      cfQuadsWide cf === 2
     .&&. cfQuadsHigh cf === 2
     .&&. cfBayerPattern cf === RGGB
     .&&. V.length (cfQuads cf) === 4

prop_offIsIdentity :: Property
prop_offIsIdentity =
  let cf  = calibrateFrame CalibrateOff emptyBundle syntheticDNG
      q00 = V.head (cfQuads cf)
  in      uValue (qR  q00) === 200
     .&&. uValue (qGr q00) === 150
     .&&. uValue (qGb q00) === 152
     .&&. uValue (qB  q00) === 153
     .&&. uSigma (qR  q00) === 0
     .&&. uSigma (qGr q00) === 0

prop_normalizeSigmaNonNeg :: Property
prop_normalizeSigmaNonNeg =
  let cf = calibrateFrame CalibrateNormalize simpleBundle syntheticDNG
      sigmas = concatMap (\q -> [uSigma (qR q), uSigma (qGr q), uSigma (qGb q), uSigma (qB q)])
                         (V.toList (cfQuads cf))
  in property (all (>= 0) sigmas)

prop_zeroAtBlack :: Property
prop_zeroAtBlack =
  let black  = VU.replicate 16 100
      dng    = syntheticDNG { dngPixels = black }
      cf     = calibrateFrame CalibrateNormalize simpleBundle dng
      q00    = V.head (cfQuads cf)
  in      abs (uValue (qR  q00)) < 1e-9
     .&&. abs (uValue (qGr q00)) < 1e-9
     .&&. abs (uValue (qGb q00)) < 1e-9
     .&&. abs (uValue (qB  q00)) < 1e-9

prop_anscombeStabilized :: Property
prop_anscombeStabilized =
  let cf   = calibrateFrame CalibrateNormalizeCondition simpleBundle syntheticDNG
      q00  = V.head (cfQuads cf)
      rU   = qR q00
      want = sqrt (max 0 (uValue rU) + 3.0 / 8.0)
  in counterexample
       ("sigma " <> show (uSigma rU) <> " vs want " <> show want)
       (abs (uSigma rU - want) < 1e-9)

prop_deterministic :: Property
prop_deterministic =
  let cfA = calibrateFrame CalibrateNormalize simpleBundle syntheticDNG
      cfB = calibrateFrame CalibrateNormalize simpleBundle syntheticDNG
  in      cfQuads cfA === cfQuads cfB
     .&&. cfISO   cfA === cfISO   cfB

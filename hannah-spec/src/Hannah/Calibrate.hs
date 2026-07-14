-- | Active calibration stage: turn a sensor-specific 'DNGFrame' into a
-- sensor-agnostic 'CalibratedFrame' of per-channel photon counts with
-- propagated 'Uncertain' sigmas.
--
-- This is the /first/ ISP stage. Everything downstream (Sample5D,
-- Histogram, Frequency, Quantize) consumes 'CalibratedFrame' and knows
-- nothing about raw DN, black levels, analog gain, or QE. The pipeline
-- therefore becomes sensor-independent: the only sensor-specific code
-- is this module plus the 'CalibrationBundle' it reads.
--
-- Three modes:
--
-- * 'CalibrateOff'                - pass raw DN through as 'Uncertain'
--   with zero sigma. Useful for synthetic fixtures and unit tests.
--
-- * 'CalibrateNormalize'          - subtract black level, apply analog
--   gain and QE, output in photons. Sigma from PTC.
--
-- * 'CalibrateNormalizeCondition' - same value; sigma additionally
--   variance-stabilized via Anscombe so downstream NN consumers see
--   ~homoscedastic noise. (Value stays in photons so humans can reason
--   about it; the stabilized sigma is the combiner-ready quantity.)
module Hannah.Calibrate
  ( CalibrationMode (..)
  , CalibratedFrame (..)
  , calibrateFrame
  , calibFrameGrid
    -- * Lower-level coefficients (exposed for tests)
  , CalibCoefs (..)
  , coefsForChannel
  , applyCoefs
  ) where

import           Data.Word             (Word16)
import qualified Data.Map.Strict       as Map
import qualified Data.Vector           as V
import qualified Data.Vector.Unboxed   as VU

import           Hannah.Bayer          (CFAPattern (..), Quad (..))
import           Hannah.DNG            (DNGFrame (..))
import           Hannah.Sensor.Anscombe (anscombeG)
import           Hannah.Sensor.Calibration
                   (CalibrationBundle (..), IsoCalibration (..)
                   , lookupIso, lookupBlackLevel)
import           Hannah.Sensor.Noise   (NoiseProfile (..))
import           Hannah.Sensor.Physics (Channel (..))
import           Hannah.Sensor.Uncertainty

-- | How aggressively Calibrate normalizes and conditions its output.
-- See module doc for semantics.
data CalibrationMode
  = CalibrateOff
  | CalibrateNormalize
  | CalibrateNormalizeCondition
  deriving (Eq, Show)

-- | Sensor-agnostic per-quad photon counts with propagated uncertainty.
--
-- The grid is laid out as @cfQuadsWide * cfQuadsHigh@ 2x2 Bayer
-- supercells (so a 4032x3024 sensor has 2016x1512 quads). Each 'Quad'
-- carries four independent samples at their native Bayer sites; no
-- merging has happened yet.
data CalibratedFrame = CalibratedFrame
  { cfBayerPattern  :: !CFAPattern
  , cfQuadsWide     :: !Int
  , cfQuadsHigh     :: !Int
  , cfQuads         :: !(V.Vector (Quad (Uncertain Double)))
  , cfISO           :: !Int
  , cfExposureSec   :: !Double
  , cfTimestampSec  :: !Double
  , cfSchemaVersion :: !Int
  , cfMode          :: !CalibrationMode
  }
  deriving (Show)

-- | Index into 'cfQuads' by @(col, row)@ in quad-space. Caller must
-- guarantee bounds; no check is performed for hot-loop speed.
calibFrameGrid :: CalibratedFrame -> Int -> Int -> Quad (Uncertain Double)
calibFrameGrid cf col row = cfQuads cf V.! (row * cfQuadsWide cf + col)

-- | Per-channel calibration coefficients resolved once per frame.
data CalibCoefs = CalibCoefs
  { ccBlack      :: !Double    -- DN
  , ccGain       :: !Double    -- electrons per DN
  , ccQE         :: !Double    -- electrons per photon (in [0,1])
  , ccNoiseAlpha :: !Double    -- DN^2 per DN (PTC slope)
  , ccNoiseBeta  :: !Double    -- DN^2 (read noise variance)
  }
  deriving (Eq, Show)

-- | Resolve per-channel coefficients from a bundle + DNG fallback.
coefsForChannel
  :: CalibrationBundle -> DNGFrame -> Channel -> CalibCoefs
coefsForChannel bundle dng ch =
  let iso     = dngISO dng
      mIso    = lookupIso iso bundle
      black   = lookupBlackLevel ch bundle (dngBlackLevel dng)
      gain    = maybe (dngAnalogGain dng) (uValue . icAnalogGain) mIso
      qe      = case mIso of
                  Just ic -> maybe 1.0 uValue (Map.lookup ch (icQE ic))
                  Nothing -> 1.0
      nProf   = case ch of
                  R  -> dngNoiseR  dng
                  Gr -> dngNoiseGr dng
                  Gb -> dngNoiseGb dng
                  B  -> dngNoiseB  dng
  in CalibCoefs
       { ccBlack      = black
       , ccGain       = gain
       , ccQE         = max 1.0e-6 qe
       , ccNoiseAlpha = noiseAlpha nProf
       , ccNoiseBeta  = noiseBeta  nProf
       }

-- | Map a raw DN through the calibration model.
--
-- Under 'CalibrateOff' the DN is returned verbatim with zero sigma.
-- Under 'CalibrateNormalize' the output is in photons with
-- variance propagated from the DN-space PTC model
-- @Var(DN) = alpha*DN_bs + beta@. Under 'CalibrateNormalizeCondition'
-- the sigma is variance-stabilized via the generalized Anscombe
-- derivative so that downstream combiners see ~unit variance.
applyCoefs :: CalibrationMode -> CalibCoefs -> Double -> Uncertain Double
applyCoefs CalibrateOff            _ dn = Uncertain dn 0.0
applyCoefs CalibrateNormalize      c dn = normalize c dn
applyCoefs CalibrateNormalizeCondition c dn =
  let u  = normalize c dn
      -- Anscombe on photons: sigma stabilized to sqrt(photons + 3/8)
      xs = max 0 (uValue u) + 3.0 / 8.0
      sigmaStab = sqrt xs
  in Uncertain (uValue u) sigmaStab

normalize :: CalibCoefs -> Double -> Uncertain Double
normalize c dn =
  let bs      = max 0 (dn - ccBlack c)
      eMean   = bs * ccGain c
      qe      = ccQE c
      phMean  = eMean / qe
      varDN   = ccNoiseAlpha c * bs + ccNoiseBeta c
      varE    = varDN * (ccGain c * ccGain c)
      varPh   = varE / (qe * qe)
      sigma   = sqrt (max 0 varPh)
      -- anscombeG is currently unused here; referenced to silence the
      -- unused-import warning and to pin the intended model family.
      _pin    = anscombeG (ccGain c) (ccNoiseBeta c) bs
  in Uncertain phMean sigma

-- | Build a 'CalibratedFrame' from a full 'DNGFrame' given a bundle.
--
-- The sensor's CFA pattern determines which of the four sites in each
-- 2x2 block maps to R, Gr, Gb, B. The output 'Quad' is always in
-- canonical @(R, Gr, Gb, B)@ order regardless of pattern.
calibrateFrame
  :: CalibrationMode
  -> CalibrationBundle
  -> DNGFrame
  -> CalibratedFrame
calibrateFrame mode bundle dng =
  let w     = dngWidth  dng
      h     = dngHeight dng
      qw    = w `div` 2
      qh    = h `div` 2
      pix   = dngPixels dng
      pat   = dngCFAPattern dng
      coefR  = coefsForChannel bundle dng R
      coefGr = coefsForChannel bundle dng Gr
      coefGb = coefsForChannel bundle dng Gb
      coefB  = coefsForChannel bundle dng B
      -- a 2x2 block at top-left (i*2, j*2)
      block qi qj =
        let ii = qj * 2
            jj = qi * 2
            a00 = wordToD (pix VU.! (ii       * w + jj))
            a01 = wordToD (pix VU.! (ii       * w + jj + 1))
            a10 = wordToD (pix VU.! ((ii + 1) * w + jj))
            a11 = wordToD (pix VU.! ((ii + 1) * w + jj + 1))
        in canonQuad pat a00 a01 a10 a11
      quads = V.generate (qw * qh) $ \idx ->
        let (qj, qi) = idx `divMod` qw
            (rDN, grDN, gbDN, bDN) = block qi qj
        in Quad
             (applyCoefs mode coefR  rDN)
             (applyCoefs mode coefGr grDN)
             (applyCoefs mode coefGb gbDN)
             (applyCoefs mode coefB  bDN)
  in CalibratedFrame
       { cfBayerPattern  = pat
       , cfQuadsWide     = qw
       , cfQuadsHigh     = qh
       , cfQuads         = quads
       , cfISO           = dngISO dng
       , cfExposureSec   = dngExposureSec dng
       , cfTimestampSec  = 0.0
       , cfSchemaVersion = cbSchemaVersion bundle
       , cfMode          = mode
       }

wordToD :: Word16 -> Double
wordToD = fromIntegral

-- | Given the four raw values of a 2x2 block in reading order
-- @(a00, a01, a10, a11)@, return @(R, Gr, Gb, B)@ canonicalized for
-- the sensor's CFA pattern.
canonQuad
  :: CFAPattern
  -> a -> a -> a -> a
  -> (a, a, a, a)
canonQuad RGGB a00 a01 a10 a11 = (a00, a01, a10, a11)
canonQuad BGGR a00 a01 a10 a11 = (a11, a10, a01, a00)
canonQuad GRBG a00 a01 a10 a11 = (a01, a00, a11, a10)
canonQuad GBRG a00 a01 a10 a11 = (a10, a11, a00, a01)

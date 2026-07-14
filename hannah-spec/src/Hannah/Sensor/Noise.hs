-- | Poisson + Gaussian sensor noise model, matching the DNG NoiseProfile tag.
module Hannah.Sensor.Noise
  ( NoiseProfile (..)
  , varNoise
  , sigmaNoise
  , shotVariance
  , readVariance
  , signalFromDN
    -- * Quantum-efficiency model (Phase 0 slot; wired in Phase 5)
  , QEModel (..)
  , qeUnity
    -- * Variance model (Phase 0 slot; wired in Phase 5)
  , VarianceModel (..)
  , electronVariance
  ) where

import Hannah.Sensor.Physics     (Channel)
import Hannah.Sensor.Uncertainty (Uncertain (..))

-- NoiseProfile per channel: Var(DN | mean) = alpha * mean + beta
-- where alpha captures photon-shot scaling and beta captures read noise.
data NoiseProfile = NoiseProfile
  { noiseAlpha :: !Double
  , noiseBeta  :: !Double
  }
  deriving (Eq, Show)

varNoise :: NoiseProfile -> Double -> Double
varNoise (NoiseProfile a b) mean = a * max 0 mean + b

sigmaNoise :: NoiseProfile -> Double -> Double
sigmaNoise np mean = sqrt (varNoise np mean)

-- Pure shot-noise variance: Var(N) = N (Poisson identity).
shotVariance :: Double -> Double
shotVariance n = max 0 n

-- Read-noise variance in electrons-squared.
readVariance :: NoiseProfile -> Double
readVariance (NoiseProfile _ b) = b

-- Convert a raw DN (digital number) to electrons given black level and gain.
--   signal_e = gain_e_per_DN * (dn - black_level)
signalFromDN :: Double -> Double -> Int -> Double
signalFromDN gain_ePerDN black dn =
  gain_ePerDN * (fromIntegral dn - black)

-- | How the Bayer-quad DN to electron conversion models quantum
-- efficiency.
--
-- * 'QEUnity'   - QE collapsed into the analog gain; textbook simplification
--   of the compound Poisson-Binomial. Matches the existing @Var = alpha*mu + beta@
--   formula. **Default.**
--
-- * 'QEExplicit qe' - keep QE as a per-channel learnable parameter; the
--   compound variance @mu_ph*qe*(1-qe) + mu_ph*qe@ is used downstream.
--   Wired in Phase 5 (@electronsFromDN@). With @qe == 1@ the compound
--   variance reduces to 'QEUnity', which is the identity law.
data QEModel
  = QEUnity
  | QEExplicit !(Channel -> Uncertain Double)

instance Show QEModel where
  show QEUnity        = "QEUnity"
  show (QEExplicit _) = "QEExplicit <fn>"

-- | Only 'QEUnity' compares structurally; opaque function cases are
-- never equal. Sufficient for the identity law
-- (@QEExplicit (const 1) ~= QEUnity@) which is checked numerically.
instance Eq QEModel where
  QEUnity == QEUnity = True
  _       == _       = False

-- | Canonical 'QEUnity' accessor (spelled out so Swift mirrors have a
-- parallel static).
qeUnity :: QEModel
qeUnity = QEUnity

-- | How electron-count variance is computed per pixel.
--
-- * 'VariancePoissonGaussian' - @Var = alpha*mu + beta@ (the current
--   model; DNG NoiseProfile semantics).
-- * 'VarianceCompoundBinomial' - explicit compound Poisson-Binomial
--   @Var_e = mu_ph*qe*(1-qe) + mu_ph*qe@. Requires 'QEExplicit'.
--   Wired in Phase 5.
data VarianceModel
  = VariancePoissonGaussian
  | VarianceCompoundBinomial
  deriving (Eq, Show)

-- | Compute electron-count variance per the configured 'QEModel'.
--
-- Under 'QEUnity' this returns @max 1 mu@, matching the current
-- @sampleDNG@ formula byte-for-byte. Under 'QEExplicit qeOf' it
-- returns the compound Poisson-Binomial variance
-- @mu_ph * qe * (1 - qe) + mu_ph * qe@ where @mu_ph = mu / qe@. With
-- @qe == 1@ the binomial term vanishes and the formula reduces to
-- @mu@, agreeing with the unity branch up to the @max 1@ floor
-- (identity law @QEExplicit (const 1) ~= QEUnity@).
--
-- Note: this function sees the @Channel@ only to look up per-channel
-- QE; the @NoiseProfile@ argument is threaded through for Phase-5 /
-- Phase-6 variance models that will consume it. Today the profile is
-- unused under both constructors so the default path is preserved.
electronVariance
  :: QEModel
  -> NoiseProfile
  -> Channel
  -> Double    -- ^ electron mean @mu = gain * (DN - black)@
  -> Double
electronVariance QEUnity _np _ch mu = max 1 mu
electronVariance (QEExplicit qeOf) _np ch mu =
  let qe   = uValue (qeOf ch)
      muPh = if qe > 0 then mu / qe else mu
      varE = muPh * qe * (1 - qe) + muPh * qe
  in max 1 varE

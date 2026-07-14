-- | Per-pixel time-axis estimators. T is a physical quantity (seconds),
-- not a frame index. All estimators return an 'Uncertain Double' with a
-- sigma floor imposed by the Heisenberg energy-time bound.
module Hannah.Time
  ( TimeEstimator (..)
  , estimateT
  , poissonMLE
    -- * Phase 7 helpers (exposed for laws / Swift cross-parity)
  , clopperPearsonPoisson95
  , chi2QuantileWilsonHilferty
  , z95
  ) where

import Hannah.Sensor.Anscombe   (anscombeG, anscombeGInv)
import Hannah.Sensor.Physics
import Hannah.Sensor.Uncertainty

-- | Which statistical tool to use when collapsing photon count + exposure
-- into a per-pixel time coordinate.
data TimeEstimator
  = PoissonInterarrival
    -- ^ Maximum-likelihood: T = t_exposure / N_hat. Default.
  | EffectiveIntegration !Double
    -- ^ Calibration mode: T = N_hat / Phi_ref, given a reference flux.
  | HeisenbergPrecision
    -- ^ Report only the quantum-mechanical precision floor.
  | PoissonInterarrivalCP !Int
    -- ^ Phase-7 slot: Clopper-Pearson 95% CI in the low-count regime
    -- (@nHat < threshold@), Gaussian sigma propagation above. In Phase 0
    -- this constructor is present but falls through to
    -- 'PoissonInterarrival' behaviour so defaults stay byte-identical.
  | AnscombePoissonMLE
    -- ^ Phase-7 slot: run MLE in the generalized-Anscombe stabilized
    -- domain, inverse-Anscombe the result. Phase-0 stub falls through
    -- to 'PoissonInterarrival'.
  deriving (Eq, Show)

-- Maximum-likelihood estimator of photon count given DN and physical constants.
-- Trivially N_hat = electrons / QE (we absorb QE into the caller).
poissonMLE :: Double -> Double
poissonMLE x = max 0 x

-- Estimate T and its sigma for a single pixel.
--
-- Arguments:
--   estimator - chosen tool
--   channel   - Bayer channel (wavelength for Heisenberg floor)
--   tExp      - exposure time in seconds
--   nHat      - photon count estimate (electrons / QE)
--   varN      - variance of nHat (from NoiseProfile)
estimateT
  :: TimeEstimator
  -> Channel
  -> Double
  -> Double
  -> Double
  -> Uncertain Double
estimateT est ch tExp nHat varN =
  let sigmaN   = sqrt (max 0 varN)
      floorSec = heisenbergFloorSec ch (max 1 nHat)
      poissonGaussian =
        let t  = if nHat > 0 then tExp / nHat else tExp
            sT = if nHat > 0 then (tExp / (nHat * nHat)) * sigmaN else 1 / 0
        in clampSigma floorSec (Uncertain t sT)
  in case est of
       PoissonInterarrival        -> poissonGaussian
       EffectiveIntegration phiRef ->
         let t  = nHat / phiRef
             sT = sigmaN / phiRef
         in clampSigma floorSec (Uncertain t sT)
       HeisenbergPrecision ->
         Uncertain floorSec floorSec

       -- Phase 7: Clopper-Pearson exact interval on the Poisson count
       -- in the low-count regime. Gaussian sigma propagation is
       -- unreliable when nHat < ~20 because the distribution's skew
       -- hasn't converged to normal; CP inverts the exact Poisson CDF
       -- (via a Wilson-Hilferty chi-squared quantile approximation).
       PoissonInterarrivalCP threshold
         | nHat < fromIntegral threshold ->
             let (kLo, kHi) = clopperPearsonPoisson95 nHat
                 tVal = if nHat > 0 then tExp / nHat else tExp
                 -- T = tExp / n is monotone decreasing in n, so the
                 -- T interval is (tExp / kHi, tExp / kLo).
                 tLo  = if kHi > 0 then tExp / kHi else 0
                 tHi  = if kLo > 0 then tExp / kLo else 1 / 0
                 -- Convert 95% half-width to a 1-sigma equivalent so
                 -- downstream weightedMeanU sees a comparable scale.
                 sT   = (tHi - tLo) / (2 * z95)
             in clampSigma floorSec (Uncertain tVal sT)
         | otherwise -> poissonGaussian

       -- Phase 7: Generalized-Anscombe MLE. Apply Anscombe VST (for
       -- pure Poisson here: alpha=1, beta=0), invert to get the
       -- asymptotically-unbiased nHat back, and propagate sigma via
       -- the stabilized-domain unit variance through the Jacobian
       -- of the inverse transform. At high nHat this agrees with
       -- 'PoissonInterarrival' within ~0.2%; at low nHat the VST
       -- regularises the sigma floor (sqrt(nHat + 3/8) vs sqrt(max 1 nHat)).
       AnscombePoissonMLE ->
         let z      = anscombeG 1 0 nHat
             nHatA  = anscombeGInv 1 0 z
             t      = if nHatA > 0 then tExp / nHatA else tExp
             -- In the stabilized domain Var(z) ~= 1; back-transform by
             -- d(nHat)/dz = (alpha * z / 2) * 2 / alpha = z; so
             -- sigma(nHat) ~= z / 2 ~= sqrt(nHat + 3/8).
             sigmaNA = sqrt (max 0 nHat + 3 / 8)
             sT     = if nHatA > 0 then (tExp / (nHatA * nHatA)) * sigmaNA else 1 / 0
         in clampSigma floorSec (Uncertain t sT)

-- ---------------------------------------------------------------------
-- Phase 7 helpers: exact Poisson CI via Wilson-Hilferty
-- ---------------------------------------------------------------------

-- | 95% standard-normal quantile. Used for the 1-alpha/2 tails of
-- the Clopper-Pearson interval.
z95 :: Double
z95 = 1.959963984540054

-- | Upper-tail Wilson-Hilferty approximation of the chi-squared
-- quantile with @nu@ degrees of freedom at standard-normal quantile
-- @zp@. Error is typically well under 1% for @nu >= 2@; the formula
-- is exact in the limit @nu -> infinity@.
--
-- @chi2(p, nu) ~= nu * (1 - 2/(9*nu) + z_p * sqrt(2/(9*nu)))^3@
chi2QuantileWilsonHilferty :: Double -> Double -> Double
chi2QuantileWilsonHilferty zp nu
  | nu <= 0   = 0
  | otherwise =
      let a    = 2 / (9 * nu)
          term = 1 - a + zp * sqrt a
      in max 0 (nu * (term ** 3))

-- | 95% Clopper-Pearson interval on a Poisson count @k@. Returns
-- @(kLow, kHigh)@ with @0 <= kLow <= k <= kHigh@. At @k = 0@ the
-- lower bound collapses to 0 and the upper bound is the -log(alpha/2)
-- closed form for a Poisson zero-count.
--
-- For @k > 0@: uses chi-squared identities
--   kLow  = 0.5 * chi2(alpha/2,   2*k)
--   kHigh = 0.5 * chi2(1-alpha/2, 2*(k+1))
-- (see Garwood 1936). For alpha = 0.05 the two quantiles here are the
-- 2.5% and 97.5% tails.
clopperPearsonPoisson95 :: Double -> (Double, Double)
clopperPearsonPoisson95 k
  | k <= 0 = (0, 3.688879454113936)  -- -log(0.025)
  | otherwise =
      let kLo = 0.5 * chi2QuantileWilsonHilferty (-z95) (2 * k)
          kHi = 0.5 * chi2QuantileWilsonHilferty  z95  (2 * (k + 1))
      in (max 0 kLo, max kHi (max 0 kLo))

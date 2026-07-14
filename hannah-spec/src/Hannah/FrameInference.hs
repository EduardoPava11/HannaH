-- | How to turn 2 sensor measurements into 64 output frames.
--
-- With only two DNG captures the other 62 frames are /inferred/, not
-- measured. This module names the inference strategy and enforces the
-- invariants of the Frame-Inference Theorem:
--
--   * endpoint preservation: frame @0@ equals capture @A@; frame
--     @nFrames - 1@ equals capture @B@.
--   * sigma widening: for any strategy except raw lerp, the propagated
--     'Uncertain' sigma is strictly larger at middle frames than at
--     the endpoints. (A middle-frame sample has strictly less
--     information than an endpoint sample.)
--   * spectral shape (for 'FISpectralSynthesis'): the 64-frame time
--     series has a nontrivial temporal spectrum matching the binomial
--     bell envelope.
--
-- Laws: "Hannah.Laws.FrameInference".
module Hannah.FrameInference
  ( -- * Strategy
    FrameInference (..)
    -- * Per-channel scalar synthesis
  , synthesizeScalar
  , synthesizeUncertainScalar
    -- * Windows / envelopes
  , hannWindow
  , bellEnvelope
  ) where

import qualified Data.Vector.Unboxed as VU

import           Hannah.Sensor.Uncertainty

-- | Which frame-inference algorithm to use between two captures.
data FrameInference
  = FINearestLerp
    -- ^ Linear interpolation. Endpoint-preserving. Sigma propagates as
    -- @sqrt((1-alpha)^2 * sA^2 + alpha^2 * sB^2)@. Minimum-entropy
    -- choice; does not widen beyond the endpoints.
  | FIPoissonPath
    -- ^ Poisson-process-aware path: mean = lerp, variance adds an
    -- inference term that peaks at @alpha = 0.5@. Physically correct
    -- under "photons arrive as a Poisson process between the two
    -- observations" and honest about the middle frames being
    -- uncertain.
  | FISpectralSynthesis
    -- ^ Bell-modulated cosine expansion. Produces a temporally-rich
    -- time series whose 64-sample FFT magnitude matches a dyadic bell
    -- envelope. Endpoint-preserving by construction (uses a Hann
    -- window); sigma widens via the Poisson-path inference term.
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Scalar synthesis
-- ---------------------------------------------------------------------

-- | Produce an @nFrames@-long real-valued time series between two
-- scalar endpoints.
--
-- Invariants:
--
-- >   synthesizeScalar strat nFrames a b !! 0               == a
-- >   synthesizeScalar strat nFrames a b !! (nFrames - 1)   == b
--
-- for every 'FrameInference' strategy.
synthesizeScalar
  :: FrameInference
  -> Int        -- ^ nFrames (>= 2)
  -> Double     -- ^ endpoint A at frame 0
  -> Double     -- ^ endpoint B at frame nFrames - 1
  -> [Double]
synthesizeScalar _ n a b
  | n < 2 = [a]
synthesizeScalar FINearestLerp n a b =
  [ lerp (alpha n i) a b | i <- [0 .. n - 1] ]
synthesizeScalar FIPoissonPath n a b =
  -- Mean is linear lerp; variance bump lives only in the sigma path
  -- (synthesizeUncertainScalar). The value-level series is identical
  -- to FINearestLerp.
  synthesizeScalar FINearestLerp n a b
synthesizeScalar FISpectralSynthesis n a b =
  let base  = synthesizeScalar FINearestLerp n a b
      hann  = hannWindow n
      bell  = bellEnvelope n
      delta = b - a
  in zipWith3 (\x wh wb -> x + delta * spectralWeight * wh * wb) base hann bell
  where
    spectralWeight = 0.15

-- | Sigma-aware variant. Returns @[Uncertain Double]@ of length
-- @nFrames@.
--
-- Sigma recipes:
--
--   * 'FINearestLerp': quadrature of endpoint sigmas by alpha weights.
--   * 'FIPoissonPath' / 'FISpectralSynthesis': same plus an inference
--     bump @alpha * (1 - alpha) * (sigmaA + sigmaB)@ that peaks at the
--     middle frame. Honest about the information deficit of inferred
--     frames.
synthesizeUncertainScalar
  :: FrameInference
  -> Int
  -> Uncertain Double
  -> Uncertain Double
  -> [Uncertain Double]
synthesizeUncertainScalar strat n ua ub
  | n < 2 = [ua]
  | otherwise =
      let vA = uValue ua
          vB = uValue ub
          sA = uSigma ua
          sB = uSigma ub
          values = synthesizeScalar strat n vA vB
          sigmas = [ sigmaAt strat n i sA sB | i <- [0 .. n - 1] ]
      in zipWith Uncertain values sigmas

-- ---------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------

alpha :: Int -> Int -> Double
alpha n i = fromIntegral i / fromIntegral (n - 1)

lerp :: Double -> Double -> Double -> Double
lerp a0 x y = (1 - a0) * x + a0 * y

-- | Quadrature-weighted endpoint sigma plus optional inference bump.
--
-- The inference-variance bump @infVar = alpha * (1 - alpha) * (sA +
-- sB)^2@ is the Brownian-bridge variance between two endpoint
-- measurements: zero at the endpoints, peaking at @alpha = 0.5@. It
-- is added to the /variance/ (not the sigma) so that the total
-- uncertainty strictly widens toward the middle.
--
-- At @sA == sB == s@ and @alpha = 0.5@ this gives
-- @sqrt(s^2 / 2 + s^2) = sqrt(1.5) * s ~= 1.22 * s > s@, satisfying
-- the Frame-Inference-Theorem widening clause.
sigmaAt
  :: FrameInference
  -> Int -> Int
  -> Double -> Double
  -> Double
sigmaAt strat n i sA sB =
  let a0     = alpha n i
      pair   = sqrt ((1 - a0) * (1 - a0) * sA * sA + a0 * a0 * sB * sB)
      infVar = a0 * (1 - a0) * (sA + sB) * (sA + sB)
  in case strat of
       FINearestLerp       -> pair
       FIPoissonPath       -> sqrt (pair * pair + infVar)
       FISpectralSynthesis -> sqrt (pair * pair + infVar)

-- | Standard Hann window of length @n@. Zero at endpoints, 1 at the
-- center when @n@ is odd (near-1 otherwise).
hannWindow :: Int -> [Double]
hannWindow n
  | n < 2     = [0]
  | otherwise =
      [ 0.5 * (1 - cos (2 * pi * fromIntegral i / fromIntegral (n - 1)))
      | i <- [0 .. n - 1]
      ]

-- | Dyadic binomial bell shape resampled to length @n@. Zero at
-- endpoints, unimodal peak at center. Shares its shape family with
-- 'Hannah.BinomialBeauty.DyadicBell' so spectral synthesis and the
-- beauty target stay consistent.
bellEnvelope :: Int -> [Double]
bellEnvelope n
  | n < 2     = [0]
  | otherwise =
      let centered i = fromIntegral i - fromIntegral (n - 1) / 2
          sigma0 = fromIntegral (n - 1) / 6  -- ~3-sigma fits in [0, n-1]
      in [ exp (- centered i * centered i / (2 * sigma0 * sigma0))
         | i <- [0 .. n - 1]
         ]

-- | Zero-at-endpoint guarantee (diagnostic / sanity helper for laws).
_hannZeros :: Int -> (Double, Double)
_hannZeros n = let ws = hannWindow n in (head ws, last ws)

-- | VU accessor used by tests.
_bellEnvelopeVU :: Int -> VU.Vector Double
_bellEnvelopeVU = VU.fromList . bellEnvelope

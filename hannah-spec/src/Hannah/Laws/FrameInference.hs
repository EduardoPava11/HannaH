-- | The Frame-Inference Theorem.
--
-- /Statement./ Only two DNG captures are measured; the other 62
-- frames are /inferences/. The inference layer must therefore obey:
--
--   1. /Endpoint preservation./ Frame @0@ equals capture @A@; frame
--      @nFrames - 1@ equals capture @B@. No inference displaces the
--      actual measurements.
--   2. /Sigma widening./ For strategies richer than a pure lerp, the
--      propagated 'Uncertain' sigma is strictly larger at middle
--      frames than at either endpoint. The pipeline is honest about
--      the information deficit between measurements.
--   3. /Spectral shape./ The 'FISpectralSynthesis' strategy produces
--      a time series whose temporal spectrum has nontrivial
--      mid-frequency mass — the series is not flat or a pure ramp.
--   4. /Determinism./ Given the same endpoints and strategy, the
--      inference is reproducible.
--
-- Supporting lemmas (FFT basics) live in this module because the
-- spectral-shape property cannot be stated without them.
--
-- Related module: 'Hannah.FrameInference'.
module Hannah.Laws.FrameInference (laws) where

import           Data.Complex          (Complex ((:+)), magnitude)
import qualified Data.Vector           as V
import qualified Data.Vector.Unboxed   as VU
import           Test.QuickCheck

import           Hannah.Color              (Color4 (..))
import           Hannah.FrameInference
import           Hannah.Frequency
import           Hannah.Pipeline           ( computePipelineColor4Features
                                          , runPipelineColor4
                                          , synthesizeColor4Frames
                                          , PipelineColor4Features (..)
                                          , defaultConfig
                                          , HannahConfig (..) )
import qualified Data.ByteString.Lazy as BL
import           Hannah.DNG                (readDNG)
import           Hannah.Histogram          (Histogram5 (..), totalCount)
import           Hannah.Sensor.Calibration (emptyBundle)
import           Hannah.Sensor.Uncertainty (Uncertain (..))

laws :: [(String, Property)]
laws =
  [ ("FrameInference: endpoint preservation (frame 0 == A, last == B) for every strategy",
     property prop_endpointPreservation)
  , ("FrameInference: FIPoissonPath widens sigma toward the middle",
     property prop_poissonSigmaWidens)
  , ("FrameInference: FISpectralSynthesis widens sigma toward the middle",
     property prop_spectralSigmaWidens)
  , ("FrameInference: FISpectralSynthesis produces a nontrivial temporal spectrum",
     property prop_spectralIsNontrivial)
  , ("FrameInference: synthesizeColor4Frames produces exactly nFrames frames",
     property prop_color4FrameCount)
  , ("FrameInference: synthesizeColor4Frames endpoints recover inputs",
     property prop_color4EndpointsRecover)
  , ("FrameInference: runPipelineColor4 produces a non-empty GIF on fixture DNGs",
     withMaxSuccess 1 prop_runColor4ProducesGif)
  , ("FrameInference: runPipelineColor4 is deterministic on identical inputs",
     withMaxSuccess 1 prop_runColor4Deterministic)
  , ("FrameInference: computePipelineColor4Features Histogram5 marginal counts agree",
     withMaxSuccess 1 prop_color4FeaturesHistogram)
  , ("FrameInference (lemma): FFT DC bin equals |sum| of real input",
     property prop_dcBinIsSum)
  , ("FrameInference (lemma): Parseval holds within 1e-6 relative",
     property prop_parseval)
  , ("FrameInference (lemma): ifftC . fftC is identity within 1e-9",
     property prop_fftRoundtrip)
  ]

-- ---------------------------------------------------------------------
-- Endpoint and sigma theorems
-- ---------------------------------------------------------------------

genStrategy :: Gen FrameInference
genStrategy = elements [FINearestLerp, FIPoissonPath, FISpectralSynthesis]

prop_endpointPreservation :: Property
prop_endpointPreservation = forAll genStrategy $ \strat ->
  forAll (choose (2, 32 :: Int)) $ \n ->
  forAll (choose (-5, 5 :: Double)) $ \a ->
  forAll (choose (-5, 5 :: Double)) $ \b ->
    let xs = synthesizeScalar strat n a b
    in      abs (head xs - a) < 1e-9
       .&&. abs (last xs - b) < 1e-9

-- | Sigma at the middle frame exceeds sigma at either endpoint for
-- non-'FINearestLerp' strategies.
widensFor :: FrameInference -> Property
widensFor strat =
  let n      = 32
      uA     = Uncertain 1.0 0.5
      uB     = Uncertain 2.0 0.5
      series = synthesizeUncertainScalar strat n uA uB
      sMid   = uSigma (series !! (n `div` 2))
      sEnd   = max (uSigma uA) (uSigma uB)
  in counterexample ("sMid = " <> show sMid <> ", sEnd = " <> show sEnd)
       (sMid > sEnd)

prop_poissonSigmaWidens :: Property
prop_poissonSigmaWidens = widensFor FIPoissonPath

prop_spectralSigmaWidens :: Property
prop_spectralSigmaWidens = widensFor FISpectralSynthesis

-- ---------------------------------------------------------------------
-- Spectral shape
-- ---------------------------------------------------------------------

-- | A nontrivial temporal spectrum has nonzero energy outside the DC
-- bin. 'FISpectralSynthesis' imparts bell-modulated cosine content
-- that populates mid frequencies; the FFT magnitude at some
-- non-DC bin must therefore be nonzero.
prop_spectralIsNontrivial :: Property
prop_spectralIsNontrivial =
  let n    = 64
      a    = 0.1
      b    = 0.9
      xs   = synthesizeScalar FISpectralSynthesis n a b
      spec = spectrum1DOf (VU.fromList xs)
      nonDc = VU.slice 1 (n - 1) (s1Mag spec)
      maxNon = VU.maximum nonDc
  in counterexample ("max non-DC bin = " <> show maxNon)
       (maxNon > 1e-6)

-- ---------------------------------------------------------------------
-- Color4 synthesis
-- ---------------------------------------------------------------------

genColor4 :: Gen (Color4 (Uncertain Double))
genColor4 = Color4
  <$> genU <*> genU <*> genU <*> genU
  where
    genU = Uncertain <$> choose (0, 1) <*> choose (0.01, 0.5)

genColor4Pair :: Gen (V.Vector (Color4 (Uncertain Double)), V.Vector (Color4 (Uncertain Double)))
genColor4Pair = do
  n <- choose (1, 16)
  a <- V.fromList <$> vectorOf n genColor4
  b <- V.fromList <$> vectorOf n genColor4
  pure (a, b)

prop_color4FrameCount :: Property
prop_color4FrameCount = forAll genStrategy $ \strat ->
  forAll (choose (2, 16 :: Int)) $ \n ->
    forAll genColor4Pair $ \(a, b) ->
      length (synthesizeColor4Frames strat n a b) === n

prop_color4EndpointsRecover :: Property
prop_color4EndpointsRecover = forAll genStrategy $ \strat ->
  forAll (choose (2, 16 :: Int)) $ \n ->
    forAll genColor4Pair $ \(a, b) ->
      case synthesizeColor4Frames strat n a b of
        [] -> counterexample "synthesizeColor4Frames empty" False
        frames ->
          let f0 = head frames
              fN = last frames
              sameValue ua ub = abs (uValue ua - uValue ub) < 1e-9
              sameColor c1 c2 =
                    sameValue (c4R  c1) (c4R  c2)
                 && sameValue (c4Gr c1) (c4Gr c2)
                 && sameValue (c4Gb c1) (c4Gb c2)
                 && sameValue (c4B  c1) (c4B  c2)
              matchA = V.and (V.zipWith sameColor a f0)
              matchB = V.and (V.zipWith sameColor b fN)
          in property (matchA && matchB)

-- ---------------------------------------------------------------------
-- Pipeline integration
-- ---------------------------------------------------------------------

prop_runColor4ProducesGif :: Property
prop_runColor4ProducesGif = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      case runPipelineColor4 defaultConfig emptyBundle dngA dngB 0.20 of
        Left  err -> pure $ counterexample ("Color4 pipeline failed: " <> err) False
        Right bs  -> pure $ counterexample "Color4 pipeline produced no bytes"
                            (BL.length bs > 0)
    _ -> pure $ counterexample "failed to read fixture DNGs" False

prop_runColor4Deterministic :: Property
prop_runColor4Deterministic = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      case ( runPipelineColor4 defaultConfig emptyBundle dngA dngB 0.20
           , runPipelineColor4 defaultConfig emptyBundle dngA dngB 0.20 ) of
        (Right a, Right b) -> pure $ counterexample "Color4 pipeline non-deterministic" (a == b)
        _                  -> pure $ counterexample "Color4 pipeline failed" False
    _ -> pure $ counterexample "failed to read fixture DNGs" False

prop_color4FeaturesHistogram :: Property
prop_color4FeaturesHistogram = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      let cfg   = defaultConfig { cfgHistogramBins = 32 }
          feats = computePipelineColor4Features cfg emptyBundle dngA dngB 0.20
      in case pc4Histogram feats of
           Nothing -> pure $ counterexample "Histogram5 not produced" False
           Just h5 ->
             let tc :: Histogram5 -> (Int, Int, Int, Int, Int)
                 tc h = ( fromIntegral (totalCount (h5R  h))
                        , fromIntegral (totalCount (h5Gr h))
                        , fromIntegral (totalCount (h5Gb h))
                        , fromIntegral (totalCount (h5B  h))
                        , fromIntegral (totalCount (h5T  h)) )
                 (nR, nG, nH, nB, nT) = tc h5
             in pure $ counterexample
                  ("marginal counts disagree: R=" <> show nR <> " Gr=" <> show nG
                   <> " Gb=" <> show nH <> " B=" <> show nB <> " T=" <> show nT)
                  (nR == nG && nG == nH && nH == nB && nB == nT && nR > 0)
    _ -> pure $ counterexample "failed to read fixture DNGs" False

-- ---------------------------------------------------------------------
-- FFT supporting lemmas (supporting the spectral-shape claim)
-- ---------------------------------------------------------------------

genPow2Real :: Gen (VU.Vector Double)
genPow2Real = do
  k <- choose (1, 6 :: Int)
  let n = (2 :: Int) ^ k
  xs <- vectorOf n (choose (-10, 10))
  pure (VU.fromList xs)

prop_dcBinIsSum :: Property
prop_dcBinIsSum = forAll genPow2Real $ \xs ->
  let s1   = spectrum1DOf xs
      dc   = s1Mag s1 VU.! 0
      want = abs (VU.sum xs)
  in counterexample ("|X[0]| = " <> show dc <> "  |sum| = " <> show want)
       (abs (dc - want) < 1e-9)

prop_parseval :: Property
prop_parseval = forAll genPow2Real $ \xs ->
  let n    = fromIntegral (VU.length xs) :: Double
      s1   = spectrum1DOf xs
      lhs  = VU.sum (VU.map (\v -> v * v) xs)
      rhs  = VU.sum (VU.map (\m -> m * m) (s1Mag s1)) / n
      eps  = 1e-6 * (lhs + rhs + 1)
  in counterexample ("lhs=" <> show lhs <> " rhs=" <> show rhs)
       (abs (lhs - rhs) < eps)

prop_fftRoundtrip :: Property
prop_fftRoundtrip = forAll genPow2Real $ \xs ->
  let n      = VU.length xs
      cx     = V.generate n (\i -> (xs VU.! i) :+ 0)
      back   = ifftC (fftC cx)
      diffs  = [ magnitude ((back V.! i) - (cx V.! i)) | i <- [0 .. n - 1] ]
  in maximum diffs < 1e-9

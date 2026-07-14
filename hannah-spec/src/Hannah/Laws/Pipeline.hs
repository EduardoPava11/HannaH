-- | Pipeline laws: frame-delay accounting, interpolation shape, and
-- end-to-end byte-identity against the committed golden GIF.
module Hannah.Laws.Pipeline (laws) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector          as V
import qualified Data.Vector.Unboxed  as VU
import           Data.Word            (Word16)
import           Test.QuickCheck

import Hannah.Bayer             (CFAPattern (..))
import Hannah.DNG
import Hannah.GIF               (deriveDelaysCs)
import Hannah.Pipeline
import Hannah.Pyramid           (Level (..), pyramidS)
import Hannah.Sensor.Anscombe   (AnscombeMode (..))
import Hannah.Sensor.Noise      (NoiseProfile (..), QEModel (..), VarianceModel (..))
import Hannah.Sensor.Physics    (Channel (..))
import Hannah.Sensor.Uncertainty (Uncertain (..), uValue)
import Hannah.Time              (clopperPearsonPoisson95, estimateT)
import Hannah.Tesseract         (T4D (..))
import Hannah.Time              (TimeEstimator (..))

laws :: [(String, Property)]
laws =
  [ ("deriveDelaysCs yields exactly K delays",
     property prop_delaysCount)
  , ("every frame delay >= 1 cs",
     property prop_delaysMin)
  , ("sum of delays (cs) = round(deltaT*100) when feasible",
     property prop_delaysSum)
  , ("interpolateFrames produces exactly K frames",
     property prop_interpolateKFrames)
  , ("interpolateFrames endpoints recover input",
     property prop_interpolateEndpoints)
  , ("runPipeline byte-identical to golden (defaultScheme on fixture DNGs)",
     withMaxSuccess 1 prop_goldenByteIdentity)
  , ("HannahConfig defaults equal their off-constructor spellings",
     property prop_defaultsIdentity)
  , ("PoissonInterarrivalCP threshold=0 equals PoissonInterarrival on fixtures",
     withMaxSuccess 1 prop_cpAtZeroThresholdIsPoissonGaussian)
  , ("AnscombePoissonMLE agrees with PoissonInterarrival within 2% at high nHat",
     once prop_anscombeAgreesAtHighN)
  , ("Clopper-Pearson 95% interval is non-negative and contains the point estimate",
     once prop_cpIntervalContainsPointAndNonNegative)
  , ("sampleBoxAverageTile collapses to sampleSingleQuad at 1x1 tiles",
     withMaxSuccess 1 prop_boxCollapsesAt1x1)
  , ("QEExplicit (const 1) matches QEUnity byte-for-byte on fixtures",
     withMaxSuccess 1 prop_qeUnityIdentity)
  ]
-- Phase 10-12 theorems that previously lived here have moved to the
-- dedicated theorem modules:
--   Hannah.Laws.BayerIndependence
--   Hannah.Laws.CalibrationInvariance
--   Hannah.Laws.CertaintyMonotone
--   Hannah.Laws.FrameInference

-- ---------- delay laws ---------------------------------------------

prop_delaysCount :: Property
prop_delaysCount = forAll (choose (1 :: Int, 256)) $ \k ->
                   forAll (choose (0.01 :: Double, 5.0)) $ \dt ->
  length (deriveDelaysCs dt k) == k

prop_delaysMin :: Property
prop_delaysMin = forAll (choose (1 :: Int, 256)) $ \k ->
                 forAll (choose (0.01 :: Double, 5.0)) $ \dt ->
  all (>= 1) (deriveDelaysCs dt k)

prop_delaysSum :: Property
prop_delaysSum = forAll (choose (2 :: Int, 64)) $ \k ->
                 forAll (choose (0.5 :: Double, 5.0)) $ \dt ->
  let got  = sum (deriveDelaysCs dt k)
      want = max k (round (dt * 100) :: Int)
  in got == want

-- ---------- interpolate laws ---------------------------------------

genT4D :: Gen (T4D Double)
genT4D = T4D <$> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

genPair :: Gen (V.Vector (T4D Double), V.Vector (T4D Double))
genPair = do
  n <- choose (4, 16)
  a <- V.fromList <$> vectorOf n genT4D
  b <- V.fromList <$> vectorOf n genT4D
  pure (a, b)

prop_interpolateKFrames :: Property
prop_interpolateKFrames = forAll genPair $ \(a, b) ->
                          forAll (choose (2, 32)) $ \k ->
  length (interpolateFrames k a b) == k

prop_interpolateEndpoints :: Property
prop_interpolateEndpoints = forAll genPair $ \(a, b) ->
                            forAll (choose (2, 8)) $ \k ->
  let frames = interpolateFrames k a b
      first_ = head frames
      last_  = last frames
      approx (T4D r1 g1 b1 t1) (T4D r2 g2 b2 t2) =
            abs (r1 - r2) < 1e-9
         && abs (g1 - g2) < 1e-9
         && abs (b1 - b2) < 1e-9
         && abs (t1 - t2) < 1e-9
  in V.and (V.zipWith approx first_ a)
  && V.and (V.zipWith approx last_  b)

-- ---------- Phase 0: defaults identity -----------------------------

-- | Confirm that spelling every Phase-0 slot at its "off" constructor
-- equals 'defaultConfig'. If someone reshuffles the defaults, this law
-- catches it before any downstream byte-identity law fires.
prop_defaultsIdentity :: Property
prop_defaultsIdentity =
  once $
    let explicit = defaultConfig
          { cfgBayerSampler  = SingleQuad
          , cfgQEModel       = QEUnity
          , cfgVarianceModel = VariancePoissonGaussian
          , cfgAnscombe      = AnscombeOff
          , cfgCalibration   = Nothing
          }
    in explicit === defaultConfig

-- | With the Clopper-Pearson threshold set to 0, every pixel falls
-- above the threshold and uses the Gaussian-propagation path. Byte
-- output must match 'PoissonInterarrival'. Guards the opt-in contract:
-- activating the CP estimator cannot corrupt users who haven't opted
-- in to low-count treatment.
prop_cpAtZeroThresholdIsPoissonGaussian :: Property
prop_cpAtZeroThresholdIsPoissonGaussian = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      let cfgG  = defaultConfig { cfgEstimator = PoissonInterarrival }
          cfgCP = defaultConfig { cfgEstimator = PoissonInterarrivalCP 0 }
          runG  = runPipeline cfgG  dngA dngB 0.20
          runCP = runPipeline cfgCP dngA dngB 0.20
      in pure $ counterexample
           ("CP threshold 0 must byte-match PoissonInterarrival; "
            <> show (fmap BL.length runG, fmap BL.length runCP))
           (runG == runCP)
    _ -> pure $ counterexample "failed to read fixture DNGs" False

-- | Anscombe-MLE is the asymptotically-unbiased Poisson estimator. At
-- high photon counts (@nHat > 100@) its value should match the naive
-- Gaussian path within 2% relative error.
prop_anscombeAgreesAtHighN :: Property
prop_anscombeAgreesAtHighN =
  let tExp = 1 / 120 :: Double
      nHats = [100, 500, 1000, 5000, 10000] :: [Double]
      relErrs = [ relErr n | n <- nHats ]
      relErr n =
        let varN = max 1 n
            tG  = uValue (estimateT PoissonInterarrival R tExp n varN)
            tA  = uValue (estimateT AnscombePoissonMLE  R tExp n varN)
        in abs (tA - tG) / tG
  in counterexample ("relErrs = " <> show relErrs)
       (all (< 0.02) relErrs)

-- | For every Poisson count 0..20 the 95% CI returned by
-- 'clopperPearsonPoisson95' must satisfy @0 <= kLo <= k <= kHi@.
prop_cpIntervalContainsPointAndNonNegative :: Property
prop_cpIntervalContainsPointAndNonNegative =
  let ks = [0, 1, 2, 5, 10, 20, 50, 100] :: [Double]
      check k =
        let (kLo, kHi) = clopperPearsonPoisson95 k
        in  kLo >= 0 && kLo <= k && k <= kHi
  in counterexample ("violation among " <> show ks) (all check ks)

-- | Synthesize a deterministic DNGFrame sized so that each tile at
-- 'cfgLevel' resolves to exactly one Bayer quad. Used by the Phase-1
-- collapse law.
syntheticDNGFor1x1 :: Level -> DNGFrame
syntheticDNGFor1x1 lvl =
  let s  = pyramidS lvl
      w  = 2 * s  -- makes (w `div` 2) == s, tile = 1 quad
      h  = 2 * s
      -- Deterministic varying DN so the collapse law is non-trivial
      -- (a constant frame would trivially collapse).
      vec = VU.generate (w * h) $ \i ->
              let base = 100 + (i `mod` 97) * 17
              in fromIntegral (base `mod` 65535) :: Word16
  in DNGFrame
       { dngWidth              = w
       , dngHeight             = h
       , dngCFAPattern         = RGGB
       , dngBitsPerSample      = 16
       , dngBlackLevel         = 0
       , dngWhiteLevel         = 65535
       , dngExposureSec        = 1 / 120
       , dngISO                = 100
       , dngNoiseR             = NoiseProfile 1.0 16.0
       , dngNoiseGr            = NoiseProfile 1.0 16.0
       , dngNoiseGb            = NoiseProfile 1.0 16.0
       , dngNoiseB             = NoiseProfile 1.0 16.0
       , dngBaselineExposureEv = 0
       , dngAnalogGain         = 1.0
       , dngPixels             = vec
       }

-- | When every tile reduces to a single Bayer quad,
-- 'sampleBoxAverageTile' is byte-identical to 'sampleSingleQuad'. The
-- per-quad averaging becomes a no-op and the variance divisor is 1.
prop_boxCollapsesAt1x1 :: Property
prop_boxCollapsesAt1x1 =
  once $
    let dng   = syntheticDNGFor1x1 L6
        cfg0  = defaultConfig { cfgBayerSampler = SingleQuad }
        cfg1  = defaultConfig { cfgBayerSampler = BoxAverageTile }
        ptsA  = sampleDNG cfg0 dng 0
        ptsB  = sampleDNG cfg1 dng 0
        approx (T4D r1 g1 b1 t1) (T4D r2 g2 b2 t2) =
             abs (r1 - r2) < 1e-12
          && abs (g1 - g2) < 1e-12
          && abs (b1 - b2) < 1e-12
          && abs (t1 - t2) < 1e-12
    in counterexample ("length mismatch: " <> show (V.length ptsA, V.length ptsB))
         (V.length ptsA == V.length ptsB)
       .&&. V.and (V.zipWith approx ptsA ptsB)

-- | 'QEExplicit (const 1)' is the identity of 'QEUnity' up to the
-- @max 1@ variance floor. Run the pipeline under both and compare GIF
-- bytes; must match.
prop_qeUnityIdentity :: Property
prop_qeUnityIdentity = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      let cfgU   = defaultConfig { cfgQEModel = QEUnity }
          cfgE1  = defaultConfig { cfgQEModel = QEExplicit (const (Uncertain 1 0)) }
          runU   = runPipeline cfgU  dngA dngB 0.20
          runE1  = runPipeline cfgE1 dngA dngB 0.20
      in pure $ counterexample
           ("QEUnity / QEExplicit(1) must match; " <>
            show (fmap BL.length runU, fmap BL.length runE1))
           (runU == runE1)
    _ -> pure $ counterexample "failed to read fixture DNGs" False

-- ---------- Golden byte-identity -----------------------------------

-- | Read the committed golden GIF, run the pipeline on the fixture
-- DNGs with @defaultConfig@, and compare. If the comparison fails
-- the pipeline produced DIFFERENT bytes than the golden; verify the
-- change is intentional before regenerating.
prop_goldenByteIdentity :: Property
prop_goldenByteIdentity = ioProperty $ do
  ea <- readDNG "fixtures/dng/a.dng"
  eb <- readDNG "fixtures/dng/b.dng"
  golden <- BL.readFile "golden/pipeline/default-scheme.gif"
  case (ea, eb) of
    (Right dngA, Right dngB) ->
      case runPipeline defaultConfig dngA dngB 0.20 of
        Left  err -> pure $ counterexample ("pipeline failed: " <> err) False
        Right bs  ->
          pure $ counterexample
            ("got " <> show (BL.length bs) <> "B; golden = "
             <> show (BL.length golden) <> "B; mismatch")
            (bs == golden)
    _ -> pure $ counterexample "failed to read fixture DNGs" False

-- Phase 10-12 laws live in:
--
--   "Hannah.Laws.BayerIndependence"   - R, Gr, Gb, B orthogonality
--   "Hannah.Laws.CalibrationInvariance" - sensor-agnostic contract
--   "Hannah.Laws.CertaintyMonotone"   - 1/sigma^2 selection semantics
--   "Hannah.Laws.FrameInference"      - 2 -> 64 synthesis theorem
--
-- The 6 Phase-10/11/12 integration laws that briefly lived in this
-- module were redistributed into those theorem modules on
-- 2026-04-23.

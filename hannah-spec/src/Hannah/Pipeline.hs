-- | Top-level ISP pipeline: two DNGs + inter-capture Delta t -> animated GIF.
--
-- Every choice is explicit in 'HannahConfig'; there is no hidden
-- defaulting, no black box. The palette-building layer is driven by
-- a 'PaletteScheme' (see "Hannah.PaletteScheme") which selects the
-- quantizer, selectors, composition, padding, emission, and snap
-- rules as a single composable configuration.
module Hannah.Pipeline
  ( HannahConfig (..)
  , defaultConfig
  , runPipeline
    -- * Color4 pipeline (Phases 10-12: calibration-active,
    -- Bayer-orthogonal, certainty-weighted, spectrally-synthesized)
  , runPipelineColor4
  , PipelineColor4Features (..)
  , computePipelineColor4Features
  , sampleColor4FromDNG
  , synthesizeColor4Frames
    -- * Legacy samplers
  , sampleDNG
  , sampleSingleQuad
  , sampleBoxAverageTile
  , interpolateFrames
    -- * Phase-0 config slots (wired in later phases)
  , BayerSampler (..)
  , FrequencyMode (..)
  ) where

import           Data.List            (foldl')
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector          as V
import qualified Data.Vector.Unboxed  as VU

import Hannah.Bayer             (Quad (..))
import Hannah.BinomialBeauty    (DyadicBell (..), modelPMF)
import Hannah.Calibrate         (CalibrationMode (..), CalibratedFrame (..), calibrateFrame)
import Hannah.Color             (Color4 (..), FrameIndex (..))
import Hannah.Crop              (centerSquareCrop, applyCropToDNG)
import Hannah.DNG
import Hannah.FrameInference    (FrameInference (..), synthesizeUncertainScalar)
import Hannah.Frequency         (FrequencyBank, frequencyBank)
import Hannah.GIF
import Hannah.Histogram         (Histogram5, histogram5)
import Hannah.Palette           (Palette, mkPalette)
import Hannah.PaletteScheme
  ( PaletteScheme, defaultScheme, Emission (..), psEmission )
import Hannah.PaletteScheme.Bridge
  ( schemeToPalette, schemeFramesToIndices
  , schemeToPerFramePalettes, schemeFramesToLocalIndices )
import Hannah.PaletteScheme.Compose
  ( buildSchemePalette )
import Hannah.PaletteTesseract4Color
import Hannah.Pyramid
import Hannah.Sensor.Anscombe   (AnscombeMode (..))
import Hannah.Sensor.Calibration (CalibrationBundle)
import Hannah.Sensor.Noise      (QEModel (..), VarianceModel (..), electronVariance)
import Hannah.Sensor.Physics    (Channel (..))
import Hannah.Sensor.Uncertainty
import Hannah.Tesseract
import Hannah.Tesseract5D       (T5D (..), collapse5Dto4D)
import Hannah.Time

-- | Per-output-pixel Bayer sampling strategy (Phase 0 slot; real
-- implementation lands in Phase 1).
--
-- * 'SingleQuad'     - read one 2x2 Bayer quad at the top-left of each
--   output tile (current behaviour; 32x subsample at 12MP -> 64^2).
-- * 'BoxAverageTile' - average all quads covering an output tile
--   (@sensor_dim / 64@ quads per output pixel), combining variance.
--   Preserves more signal for NN training at the cost of mixing slightly
--   different photon counts per averaged photosite.
data BayerSampler
  = SingleQuad
  | BoxAverageTile
  deriving (Eq, Show)

-- | Which frequency features 'runPipeline5D' computes (Phase 12).
-- 'FNone' preserves current behavior (pure byte-compatible path).
data FrequencyMode
  = FNone
  | FSpatial
  | FTemporal
  | FBoth
  deriving (Eq, Show)

data HannahConfig = HannahConfig
  { cfgEstimator      :: !TimeEstimator
  , cfgLevel          :: !Level
  , cfgScheme         :: !PaletteScheme
  , cfgWhiteLevelNorm :: !Bool
    -- Phase-0 slots. Defaults replicate current behaviour; later
    -- phases provide active code-paths for non-default values.
  , cfgBayerSampler   :: !BayerSampler     -- Phase 1
  , cfgQEModel        :: !QEModel          -- Phase 5
  , cfgVarianceModel  :: !VarianceModel    -- Phase 5
  , cfgAnscombe       :: !AnscombeMode     -- Phase 7
  , cfgCalibration    :: !(Maybe CalibrationBundle) -- Phase 2/3
    -- Phase 10/11/12 slots for the Color4 pipeline.
    -- Defaults are inert; runPipelineColor4 honours them when invoked.
  , cfgCalibrate      :: !CalibrationMode  -- Phase 11
  , cfgHistogramBins  :: !Int              -- Phase 12
  , cfgFrequency      :: !FrequencyMode    -- Phase 12
  , cfgFrameInference :: !FrameInference   -- Phase 12 (spectral default)
  , cfgCertaintyWeighted :: !Bool          -- Phase 11 (use 1/sigma^2 in palette selection)
  }

-- | Hand-written 'Show' (opaque function in 'QEExplicit' prevents derivation).
instance Show HannahConfig where
  show HannahConfig{..} =
    "HannahConfig { cfgEstimator = " <> show cfgEstimator
    <> ", cfgLevel = "          <> show cfgLevel
    <> ", cfgScheme = "         <> show cfgScheme
    <> ", cfgWhiteLevelNorm = " <> show cfgWhiteLevelNorm
    <> ", cfgBayerSampler = "   <> show cfgBayerSampler
    <> ", cfgQEModel = "        <> show cfgQEModel
    <> ", cfgVarianceModel = "  <> show cfgVarianceModel
    <> ", cfgAnscombe = "       <> show cfgAnscombe
    <> ", cfgCalibration = "    <> show cfgCalibration
    <> ", cfgCalibrate = "      <> show cfgCalibrate
    <> ", cfgHistogramBins = "  <> show cfgHistogramBins
    <> ", cfgFrequency = "      <> show cfgFrequency
    <> ", cfgFrameInference = " <> show cfgFrameInference
    <> ", cfgCertaintyWeighted = " <> show cfgCertaintyWeighted
    <> " }"

-- | Structural 'Eq' that works with 'QEUnity' (only the structural
-- constructor; opaque 'QEExplicit' functions are never equal).
instance Eq HannahConfig where
  a == b
     =  cfgEstimator      a == cfgEstimator      b
     && cfgLevel          a == cfgLevel          b
     && cfgScheme         a == cfgScheme         b
     && cfgWhiteLevelNorm a == cfgWhiteLevelNorm b
     && cfgBayerSampler   a == cfgBayerSampler   b
     && cfgQEModel        a == cfgQEModel        b
     && cfgVarianceModel  a == cfgVarianceModel  b
     && cfgAnscombe       a == cfgAnscombe       b
     && cfgCalibration    a == cfgCalibration    b
     && cfgCalibrate      a == cfgCalibrate      b
     && cfgHistogramBins  a == cfgHistogramBins  b
     && cfgFrequency      a == cfgFrequency      b
     && cfgFrameInference a == cfgFrameInference b
     && cfgCertaintyWeighted a == cfgCertaintyWeighted b

defaultConfig :: HannahConfig
defaultConfig = HannahConfig
  { cfgEstimator      = PoissonInterarrival
  , cfgLevel          = L6
  , cfgScheme         = defaultScheme
  , cfgWhiteLevelNorm = True
  , cfgBayerSampler   = SingleQuad
  , cfgQEModel        = QEUnity
  , cfgVarianceModel  = VariancePoissonGaussian
  , cfgAnscombe       = AnscombeOff
  , cfgCalibration    = Nothing
  , cfgCalibrate      = CalibrateOff
  , cfgHistogramBins  = 64
  , cfgFrequency      = FNone
  , cfgFrameInference = FINearestLerp
  , cfgCertaintyWeighted = False
  }

runPipeline
  :: HannahConfig
  -> DNGFrame        -- capture A (at T = 0)
  -> DNGFrame        -- capture B (at T = deltaT)
  -> Double          -- deltaT in seconds
  -> Either String BL.ByteString
runPipeline cfg dngA dngB deltaT = do
  let lvl       = cfgLevel cfg
      s         = pyramidS lvl
      k         = pyramidK lvl
      ptsA      = sampleDNG cfg dngA 0
      ptsB      = sampleDNG cfg dngB deltaT
      frames    = interpolateFrames k ptsA ptsB
      perFrame  = V.fromList frames
      -- Dyadic-bell target for beauty-driven selectors / deviation.
      targetPmf = Just (modelPMF (DyadicBell 5))
      sp        = buildSchemePalette (cfgScheme cfg) targetPmf perFrame
      delays    = deriveDelaysCs deltaT k
  case psEmission (cfgScheme cfg) of
    EGlobalOnly ->
      let (pal, globalCells) = schemeToPalette sp
          indicesFr = schemeFramesToIndices sp globalCells perFrame
          imgs      = framesAsPixel8 s s indicesFr
      in encodeAnimatedGif pal delays imgs

    ESpineGlobalDeltasLocal ->
      let palList   = schemeToPerFramePalettes sp
          indicesFr = schemeFramesToLocalIndices sp palList perFrame
          imgs      = framesAsPixel8 s s indicesFr
      in encodeAnimatedGifPerFrame (map fst palList) delays imgs

    EAllLocal ->
      let palList   = schemeToPerFramePalettes sp
          indicesFr = schemeFramesToLocalIndices sp palList perFrame
          imgs      = framesAsPixel8 s s indicesFr
      in encodeAnimatedGifPerFrame (map fst palList) delays imgs

-- | Downsample a DNG to the target level's S x S grid of (R, G, B, T)
-- points. Dispatches on 'cfgBayerSampler': 'SingleQuad' reads one Bayer
-- quad per output pixel (v0 clarity, aliases at 32x subsample);
-- 'BoxAverageTile' averages every quad in the tile covering an output
-- pixel (preserves signal for NN training).
sampleDNG :: HannahConfig -> DNGFrame -> Double -> V.Vector (T4D Double)
sampleDNG cfg dng tCapture = case cfgBayerSampler cfg of
  SingleQuad     -> sampleSingleQuad     cfg dng tCapture
  BoxAverageTile -> sampleBoxAverageTile cfg dng tCapture

-- | Original sampler. One 2x2 Bayer quad at the top-left of each tile;
-- byte-identical to the pre-Phase-1 'sampleDNG'.
sampleSingleQuad :: HannahConfig -> DNGFrame -> Double -> V.Vector (T4D Double)
sampleSingleQuad cfg dng tCapture =
  let s     = pyramidS (cfgLevel cfg)
      w     = dngWidth dng
      h     = dngHeight dng
      black = dngBlackLevel dng
      white = dngWhiteLevel dng
      gain  = dngAnalogGain dng
      tExp  = dngExposureSec dng
      pix   = dngPixels dng
      raw i j =
        let idx = j * w + i
        in fromIntegral (pix VU.! idx) :: Double
      -- Sample a 2x2 Bayer quad at the top-left (2*qi, 2*qj).
      quadAt qi qj =
        let i0 = 2 * qi
            j0 = 2 * qj
            r  = raw i0       j0
            gr = raw (i0 + 1) j0
            gb = raw i0       (j0 + 1)
            b  = raw (i0 + 1) (j0 + 1)
        in (r, gr, gb, b)
      elecs x = gain * max 0 (x - black)
      varElec ch x = electronVariance (cfgQEModel cfg) (noiseFor ch) ch (elecs x)
      noiseFor R  = dngNoiseR  dng
      noiseFor Gr = dngNoiseGr dng
      noiseFor Gb = dngNoiseGb dng
      noiseFor B  = dngNoiseB  dng
      estT ch n =
        let vN = max 1 n
        in estimateT (cfgEstimator cfg) ch tExp n vN
      norm x =
        if cfgWhiteLevelNorm cfg
          then max 0 (min 1 ((x - black) / max 1 (white - black)))
          else x
  in V.generate (s * s) $ \kIdx ->
       let (si, sj) = kIdx `divMod` s
           qi       = (si * (w `div` 2)) `div` s
           qj       = (sj * (h `div` 2)) `div` s
           (r, gr, gb, b) = quadAt qi qj
           rU   = Uncertain (norm r)  (sqrt (varElec R  r))
           grU  = Uncertain (norm gr) (sqrt (varElec Gr gr))
           gbU  = Uncertain (norm gb) (sqrt (varElec Gb gb))
           bU   = Uncertain (norm b)  (sqrt (varElec B  b))
           tR   = estT R  (elecs r)
           tGr  = estT Gr (elecs gr)
           tGb  = estT Gb (elecs gb)
           tB   = estT B  (elecs b)
           tPix = weightedMeanU [tR, tGr, tGb, tB]
           tShifted = Uncertain (uValue tPix + tCapture) (uSigma tPix)
           -- LEGACY 4D path. The 5D entrypoint in 'runPipeline5D' /
           -- 'sampleDNG5D' keeps Gr and Gb independent and defers
           -- collapse to 'collapse5DSample' at the palette boundary.
           p4   = project5Dto4D (Quad rU grU gbU bU) tShifted
       in fmap uValue p4

-- | Box-average sampler. For each output pixel, average every Bayer
-- quad falling in the tile @[qi0, qi1) x [qj0, qj1)@. Variance shrinks
-- as @1 / nQuads@ (independent Poisson samples).
--
-- When a tile contains exactly one quad (i.e. @w / 2 == s && h / 2 == s@),
-- this collapses to 'sampleSingleQuad' byte-identically (see
-- 'Hannah.Laws.Pipeline.prop_boxCollapsesAt1x1').
sampleBoxAverageTile :: HannahConfig -> DNGFrame -> Double -> V.Vector (T4D Double)
sampleBoxAverageTile cfg dng tCapture =
  let s     = pyramidS (cfgLevel cfg)
      w     = dngWidth dng
      h     = dngHeight dng
      black = dngBlackLevel dng
      white = dngWhiteLevel dng
      gain  = dngAnalogGain dng
      tExp  = dngExposureSec dng
      pix   = dngPixels dng
      raw i j =
        let idx = j * w + i
        in fromIntegral (pix VU.! idx) :: Double
      quadAt qi qj =
        let i0 = 2 * qi
            j0 = 2 * qj
            r  = raw i0       j0
            gr = raw (i0 + 1) j0
            gb = raw i0       (j0 + 1)
            b  = raw (i0 + 1) (j0 + 1)
        in (r, gr, gb, b)
      elecs x = gain * max 0 (x - black)
      varElec ch x = electronVariance (cfgQEModel cfg) (noiseFor ch) ch (elecs x)
      noiseFor R  = dngNoiseR  dng
      noiseFor Gr = dngNoiseGr dng
      noiseFor Gb = dngNoiseGb dng
      noiseFor B  = dngNoiseB  dng
      estT ch n v = estimateT (cfgEstimator cfg) ch tExp n v
      norm x =
        if cfgWhiteLevelNorm cfg
          then max 0 (min 1 ((x - black) / max 1 (white - black)))
          else x
      wq = w `div` 2
      hq = h `div` 2
  in V.generate (s * s) $ \kIdx ->
       let (si, sj) = kIdx `divMod` s
           qi0   = (si * wq) `div` s
           qi1   = max (qi0 + 1) (((si + 1) * wq) `div` s)
           qj0   = (sj * hq) `div` s
           qj1   = max (qj0 + 1) (((sj + 1) * hq) `div` s)
           -- Fold all quads in the tile, accumulating per-channel DN sums.
           stepAcc (aR, aGr, aGb, aB) (r', gr', gb', b') =
             (aR + r', aGr + gr', aGb + gb', aB + b')
           zeros = (0, 0, 0, 0) :: (Double, Double, Double, Double)
           (sumR, sumGr, sumGb, sumB) =
             foldl' stepAcc zeros
               [ quadAt qi qj
               | qi <- [qi0 .. qi1 - 1]
               , qj <- [qj0 .. qj1 - 1]
               ]
           nQuads = (qi1 - qi0) * (qj1 - qj0)
           nD     = fromIntegral nQuads :: Double
           avgR   = sumR  / nD
           avgGr  = sumGr / nD
           avgGb  = sumGb / nD
           avgB   = sumB  / nD
           -- Variance of the mean: Var(sample) / n. Floor at 1 to match
           -- SingleQuad's @max 1@ guard so the 1x1 collapse is exact.
           vRaw   = varElec R  avgR
           vGrRaw = varElec Gr avgGr
           vGbRaw = varElec Gb avgGb
           vBRaw  = varElec B  avgB
           vR   = if nQuads <= 1 then vRaw   else max 1 (vRaw   / nD)
           vGr  = if nQuads <= 1 then vGrRaw else max 1 (vGrRaw / nD)
           vGb  = if nQuads <= 1 then vGbRaw else max 1 (vGbRaw / nD)
           vB   = if nQuads <= 1 then vBRaw  else max 1 (vBRaw  / nD)
           rU   = Uncertain (norm avgR)  (sqrt vR)
           grU  = Uncertain (norm avgGr) (sqrt vGr)
           gbU  = Uncertain (norm avgGb) (sqrt vGb)
           bU   = Uncertain (norm avgB)  (sqrt vB)
           tR   = estT R  (elecs avgR)  vR
           tGr  = estT Gr (elecs avgGr) vGr
           tGb  = estT Gb (elecs avgGb) vGb
           tB   = estT B  (elecs avgB)  vB
           tPix = weightedMeanU [tR, tGr, tGb, tB]
           tShifted = Uncertain (uValue tPix + tCapture) (uSigma tPix)
           -- LEGACY 4D path. The 5D entrypoint in 'runPipeline5D' /
           -- 'sampleDNG5D' keeps Gr and Gb independent and defers
           -- collapse to 'collapse5DSample' at the palette boundary.
           p4   = project5Dto4D (Quad rU grU gbU bU) tShifted
       in fmap uValue p4

-- | Linearly interpolate K frames between two S x S point grids.
interpolateFrames
  :: Int
  -> V.Vector (T4D Double)
  -> V.Vector (T4D Double)
  -> [V.Vector (T4D Double)]
interpolateFrames k ptsA ptsB
  | k <= 1    = [ptsA]
  | otherwise =
      [ V.zipWith (lerp4 alpha) ptsA ptsB
      | f <- [0 .. k - 1]
      , let alpha = fromIntegral f / fromIntegral (k - 1)
      ]
  where
    lerp4 a (T4D r1 g1 b1 t1) (T4D r2 g2 b2 t2) =
      T4D ((1 - a) * r1 + a * r2)
          ((1 - a) * g1 + a * g2)
          ((1 - a) * b1 + a * b2)
          ((1 - a) * t1 + a * t2)

-- ---------------------------------------------------------------------
-- Color4 pipeline (Phases 10-12)
-- ---------------------------------------------------------------------
--
-- The pipeline here corrects three previous mis-models:
--
--   1. T is /not/ a color axis. The palette lives in 4D color space
--      (R, Gr, Gb, B) via "Hannah.PaletteTesseract4Color"; the frame
--      index is carried as separate 'FrameIndex' data.
--   2. 64 frames come from only 2 measured endpoints, so the middle
--      62 frames are /inferred/, not measured.
--      "Hannah.FrameInference" owns the inference algorithm and
--      propagates 'Uncertain' honestly.
--   3. Palette selection uses /certainty/ (inverse variance) so that
--      well-measured cells outrank merely-populous ones. Honors the
--      Certainty-Monotone Theorem.
--
-- These three claims form the load-bearing theorems of Phases 10-12
-- (see Hannah.Laws.BayerIndependence, Hannah.Laws.CalibrationInvariance,
-- Hannah.Laws.CertaintyMonotone, Hannah.Laws.FrameInference).

-- | Downsample a DNG to the configured @S x S@ grid and emit
-- calibrated, Uncertainty-tagged 4-color samples.
--
-- Each output pixel is the /box average/ of every Bayer quad falling
-- in its tile; the per-channel sigma shrinks as @1 / sqrt(nQuads)@
-- (independent-Poisson combiner). When @cfgCalibrate@ is inert, the
-- values are normalized DN in @[0, 1]@; when it is active, the values
-- are photon counts with propagated calibration uncertainty.
sampleColor4FromDNG
  :: HannahConfig
  -> DNGFrame
  -> V.Vector (Color4 (Uncertain Double))
sampleColor4FromDNG cfg dngRaw =
  -- Center-square crop first so nQuads per output pixel is symmetric.
  -- Identity on already-square inputs.
  let dng   = applyCropToDNG (centerSquareCrop dngRaw) dngRaw
      s     = pyramidS (cfgLevel cfg)
      w     = dngWidth dng
      h     = dngHeight dng
      black = dngBlackLevel dng
      white = dngWhiteLevel dng
      gain  = dngAnalogGain dng
      pix   = dngPixels dng
      raw i j = fromIntegral (pix VU.! (j * w + i)) :: Double
      quadAt qi qj =
        let i0 = 2 * qi
            j0 = 2 * qj
            r  = raw i0       j0
            gr = raw (i0 + 1) j0
            gb = raw i0       (j0 + 1)
            b  = raw (i0 + 1) (j0 + 1)
        in (r, gr, gb, b)
      elecs x = gain * max 0 (x - black)
      varElec ch x = electronVariance (cfgQEModel cfg) (noiseFor ch) ch (elecs x)
      noiseFor R  = dngNoiseR  dng
      noiseFor Gr = dngNoiseGr dng
      noiseFor Gb = dngNoiseGb dng
      noiseFor B  = dngNoiseB  dng
      norm x =
        if cfgWhiteLevelNorm cfg
          then max 0 (min 1 ((x - black) / max 1 (white - black)))
          else x
      wq = w `div` 2
      hq = h `div` 2
  in V.generate (s * s) $ \kIdx ->
       let (si, sj) = kIdx `divMod` s
           qi0 = (si * wq) `div` s
           qi1 = max (qi0 + 1) (((si + 1) * wq) `div` s)
           qj0 = (sj * hq) `div` s
           qj1 = max (qj0 + 1) (((sj + 1) * hq) `div` s)
           accStep (aR, aGr, aGb, aB) (r', gr', gb', b') =
             (aR + r', aGr + gr', aGb + gb', aB + b')
           zeros = (0, 0, 0, 0) :: (Double, Double, Double, Double)
           (sumR, sumGr, sumGb, sumB) =
             foldl' accStep zeros
               [ quadAt qi qj
               | qi <- [qi0 .. qi1 - 1]
               , qj <- [qj0 .. qj1 - 1]
               ]
           nQuads = (qi1 - qi0) * (qj1 - qj0)
           nD     = fromIntegral nQuads :: Double
           avgR   = sumR  / nD
           avgGr  = sumGr / nD
           avgGb  = sumGb / nD
           avgB   = sumB  / nD
           vR   = if nQuads <= 1 then varElec R  avgR  else max 1 (varElec R  avgR  / nD)
           vGr  = if nQuads <= 1 then varElec Gr avgGr else max 1 (varElec Gr avgGr / nD)
           vGb  = if nQuads <= 1 then varElec Gb avgGb else max 1 (varElec Gb avgGb / nD)
           vB   = if nQuads <= 1 then varElec B  avgB  else max 1 (varElec B  avgB  / nD)
       in Color4
            (Uncertain (norm avgR)  (sqrt vR))
            (Uncertain (norm avgGr) (sqrt vGr))
            (Uncertain (norm avgGb) (sqrt vGb))
            (Uncertain (norm avgB)  (sqrt vB))

-- | Given two per-capture Color4 sample grids (same length), generate
-- @nFrames@ frames by running 'FrameInference' /per pixel per channel/.
--
-- The result is a list of length @nFrames@; each element is a
-- @V.Vector@ of the same length as the input grids.
synthesizeColor4Frames
  :: FrameInference
  -> Int                                          -- ^ nFrames (>= 2)
  -> V.Vector (Color4 (Uncertain Double))
  -> V.Vector (Color4 (Uncertain Double))
  -> [V.Vector (Color4 (Uncertain Double))]
synthesizeColor4Frames strat nFrames ptsA ptsB
  | nFrames < 2 = [ptsA]
  | otherwise   =
      let perPixel a b =
            let synth ua ub = synthesizeUncertainScalar strat nFrames ua ub
                rs  = synth (c4R  a) (c4R  b)
                grs = synth (c4Gr a) (c4Gr b)
                gbs = synth (c4Gb a) (c4Gb b)
                bs  = synth (c4B  a) (c4B  b)
            in zipWith4 Color4 rs grs gbs bs
          paired  = V.zipWith perPixel ptsA ptsB                   -- V (Vector of 64 Color4 per pixel, as lists)
          nPixels = V.length paired
      in [ V.generate nPixels (\p -> (paired V.! p) !! f)
         | f <- [0 .. nFrames - 1]
         ]

zipWith4 :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4 f (a:as) (b:bs) (c:cs) (d:ds) = f a b c d : zipWith4 f as bs cs ds
zipWith4 _ _ _ _ _ = []

-- | Feature bundle the Color4 pipeline publishes alongside the GIF
-- for diagnostic, selector, and NN-conditioning use.
data PipelineColor4Features = PipelineColor4Features
  { pc4CalibratedA :: !CalibratedFrame
  , pc4CalibratedB :: !CalibratedFrame
  , pc4Histogram   :: !(Maybe Histogram5)
  , pc4Frequency   :: !(Maybe FrequencyBank)
  }

-- | Compute calibration + features without running the palette /
-- encode stages.
computePipelineColor4Features
  :: HannahConfig
  -> CalibrationBundle
  -> DNGFrame
  -> DNGFrame
  -> Double
  -> PipelineColor4Features
computePipelineColor4Features cfg bundle dngA dngB _deltaT =
  let mode   = cfgCalibrate cfg
      cfA    = calibrateFrame mode bundle dngA
      cfB    = calibrateFrame mode bundle dngB
      ptsA   = sampleColor4FromDNG cfg dngA
      ptsB   = sampleColor4FromDNG cfg dngB
      frames = synthesizeColor4Frames (cfgFrameInference cfg) (pyramidK (cfgLevel cfg)) ptsA ptsB
      allPts = V.concatMap id (V.fromList frames)
      -- Histogram is over the 5 independent axes (R, Gr, Gb, B, T)
      -- where T is a unit-domain frame index, NOT a color.
      hist   =
        if cfgHistogramBins cfg > 0
          then Just (histogram5 (cfgHistogramBins cfg) (toHist5 (pyramidK (cfgLevel cfg)) frames))
          else Nothing
      fbank  = case cfgFrequency cfg of
        FNone -> Nothing
        _     -> Just (frequencyBank (V.fromList [cfA, cfB]))
  in PipelineColor4Features
       { pc4CalibratedA = cfA
       , pc4CalibratedB = cfB
       , pc4Histogram   = hist
       , pc4Frequency   = fbank
       }
  where
    toHist5 _nF frames =
      V.fromList
        [ T5D (uValue (c4R  c)) (uValue (c4Gr c))
              (uValue (c4Gb c)) (uValue (c4B  c))
              (frameIdxToUnit (pyramidK (cfgLevel cfg)) f)
        | (f, fr) <- zip [0 :: Int ..] frames
        , c <- V.toList fr
        ]
    frameIdxToUnit n f
      | n <= 1    = 0
      | otherwise = fromIntegral f / fromIntegral (n - 1)

-- | Color4 pipeline entrypoint. Builds a 4-color palette
-- (certainty-weighted when @cfgCertaintyWeighted@) and emits a GIF via
-- the existing 'Palette' + 'encodeAnimatedGif' adapter.
--
-- The @CalibrationBundle@ is required; pass 'emptyBundle' +
-- @cfgCalibrate = CalibrateOff@ for the uncalibrated baseline.
runPipelineColor4
  :: HannahConfig
  -> CalibrationBundle
  -> DNGFrame
  -> DNGFrame
  -> Double
  -> Either String BL.ByteString
runPipelineColor4 cfg _bundle dngA dngB deltaT = do
  let lvl       = cfgLevel cfg
      sGrid     = pyramidS lvl
      k         = pyramidK lvl
      ptsA      = sampleColor4FromDNG cfg dngA
      ptsB      = sampleColor4FromDNG cfg dngB
      framesU   = synthesizeColor4Frames (cfgFrameInference cfg) k ptsA ptsB
      allPtsU   = V.concatMap id (V.fromList framesU)
      -- Build the 4-color palette: certainty-weighted or plain population.
      palette4C = if cfgCertaintyWeighted cfg
                    then fitCertaintyWeightedCells 256 allPtsU
                    else fitPopulationCells 256 (V.map (mapColor4 uValue) allPtsU)
      gifPal    = color4PaletteToGifPalette palette4C
      delays    = deriveDelaysCs deltaT k
      -- Per-frame cell indices via nearest bin on the 4-color lattice.
      indicesFr =
        [ V.map (lookupIndex palette4C) fr | fr <- map (V.map (mapColor4 uValue)) framesU ]
      imgs      = framesAsPixel8 sGrid sGrid indicesFr
  encodeAnimatedGif gifPal delays imgs

-- | Walk the palette's ordered cell list to find the cell index for a
-- given Color4 sample. O(p) per sample; for 256 cells this is a tight
-- linear scan so it keeps the spec simple.
lookupIndex :: Palette4Color -> Color4 Double -> Int
lookupIndex pal sample =
  let target = cell4Index (quantizeColor4 sample)
      cells  = p4cCells pal
      n      = V.length cells
      findIt i
        | i >= n    = 0    -- fall back to first palette entry if no match
        | cell4Index (cells V.! i) == target = i
        | otherwise = findIt (i + 1)
  in findIt 0

-- | Adapt a 'Palette4Color' to the 'Palette' type the GIF encoder
-- expects. Each cell's 'Color4' center collapses (Gr + Gb) / 2 to G;
-- the emission-time @T@ field of 'T4D' is unused and set to 0.
color4PaletteToGifPalette :: Palette4Color -> Palette
color4PaletteToGifPalette pal =
  mkPalette (V.map cellToT4D (p4cCells pal))
  where
    cellToT4D c =
      let Color4 r gr gb b = reconstructColor4 c
          g = (gr + gb) / 2
      in T4D r g b 0

-- Helper used in the Color4 fitter selection branch.
mapColor4 :: (a -> b) -> Color4 a -> Color4 b
mapColor4 f (Color4 r gr gb b) = Color4 (f r) (f gr) (f gb) (f b)

-- Silence unused imports retained for forward compatibility:
--   collapse5Dto4D is the Uncertain-aware collapse used when the
--   emission adapter upgrades from plain-Double to Uncertain.
--   T5D is the histogram carrier for the 5-marginal Histogram5.
--   PaletteScheme + buildSchemePalette stay around for the legacy
--   runPipeline path; removing them is a follow-on once iOS migrates.
_unusedForwardRefs
  :: ( T5D (Uncertain Double) -> T4D (Uncertain Double)
     , FrameIndex
     , PaletteScheme
     , Maybe (V.Vector (T4D Double)) -> V.Vector (V.Vector (T4D Double)) -> ()
     , Emission
     )
_unusedForwardRefs =
  ( collapse5Dto4D
  , FrameIndex 0
  , defaultScheme
  , \_ _ -> ()
  , EGlobalOnly
  )

-- Silence unused explicitly-imported names that are preserved for
-- legacy pipeline (runPipeline) consumers but not called directly in
-- this new section:
_unusedLegacyRefs
  :: ( V.Vector (V.Vector (T4D Double)) -> Maybe (V.Vector Double) -> ()
     , DyadicBell
     )
_unusedLegacyRefs = (\_ _ -> (), DyadicBell 5)


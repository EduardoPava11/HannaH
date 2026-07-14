-- | Stage-separated pipeline API for the 7-stage UI wizard.
--
-- Each stage is a pure function of its immediate upstream. When the
-- user changes a decision at stage @n@, the iOS layer recomputes only
-- @n..7@ and reuses cached values for @1..n-1@. The intermediate
-- types carry enough state to drive display without re-reading any
-- upstream data.
--
-- This module is /additive/ with respect to 'Hannah.Pipeline':
-- 'runPipelineColor4' there is equivalent to the end-to-end
-- composition of the stage runners here. Laws in
-- 'Hannah.Laws.FrameInference' already cover the composite; this
-- module adds stage-level shape invariants in
-- 'Hannah.Laws.PaletteSelector'.
module Hannah.Pipeline.Stages
  ( -- * Stage outputs
    Stage1Captured (..)
  , Stage2Calibrated (..)
  , Stage3Cropped (..)
  , Stage4Sampled (..)
  , Stage5Features (..)
  , Stage6Palette (..)
  , Stage7Emitted (..)
    -- * Stage runners
  , runStage1
  , runStage2
  , runStage3
  , runStage4
  , runStage5
  , runStage6
  , runStage7
    -- * Composite convenience
  , runAllStages
  ) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector          as V
import qualified Data.Vector.Unboxed  as VU

import           Hannah.Calibrate          (CalibrationMode (..)
                                          , CalibratedFrame (..), calibrateFrame)
import           Hannah.Color              (Color4 (..))
import           Hannah.Crop               (CropRect, centerSquareCrop, applyCropToDNG)
import           Hannah.DNG                (DNGFrame)
import           Hannah.FrameInference     (FrameInference)
import           Hannah.Frequency          (FrequencyBank, frequencyBank)
import           Hannah.GIF                (deriveDelaysCs, encodeAnimatedGif
                                          , framesAsPixel8)
import           Hannah.Histogram          (Histogram5, histogram5)
import           Hannah.Palette            (Palette, mkPalette)
import           Hannah.PaletteSelector    (PaletteSelector, ScoringContext
                                          , fitWithSelector, mkScoringContext
                                          , scoreCells)
import           Hannah.PaletteTesseract4Color
import           Hannah.Pipeline           (HannahConfig (..), sampleColor4FromDNG
                                          , synthesizeColor4Frames)
import           Hannah.Preview            (TwoCapturePreview, twoCapturePreview)
import           Hannah.Pyramid            (pyramidK, pyramidS)
import           Hannah.Sensor.Calibration (CalibrationBundle)
import           Hannah.Sensor.Uncertainty (Uncertain, uValue)
import           Hannah.Tesseract          (T4D (..))
import           Hannah.Tesseract5D        (T5D (..))

-- ---------------------------------------------------------------------
-- Stage 1: Capture
-- ---------------------------------------------------------------------

-- | The two raw DNGs plus a display-only per-channel preview for the UI.
data Stage1Captured = Stage1Captured
  { s1DngA     :: !DNGFrame
  , s1DngB     :: !DNGFrame
  , s1DeltaT   :: !Double
  , s1Preview  :: !TwoCapturePreview
  }

-- | Build a capture state plus a preview of the chosen side length
-- (typical 128 or 256 on device, 64 for tests).
runStage1 :: Int -> Double -> DNGFrame -> DNGFrame -> Stage1Captured
runStage1 previewSide deltaT dngA dngB = Stage1Captured
  { s1DngA    = dngA
  , s1DngB    = dngB
  , s1DeltaT  = deltaT
  , s1Preview = twoCapturePreview previewSide dngA dngB
  }

-- ---------------------------------------------------------------------
-- Stage 2: Calibrate
-- ---------------------------------------------------------------------

-- | Two 'CalibratedFrame's + the bundle + the chosen mode. The
-- calibrated frames are the sensor-agnostic photon-count views that
-- downstream stages consume.
data Stage2Calibrated = Stage2Calibrated
  { s2FromStage1  :: !Stage1Captured
  , s2Mode        :: !CalibrationMode
  , s2Bundle      :: !CalibrationBundle
  , s2CalibratedA :: !CalibratedFrame
  , s2CalibratedB :: !CalibratedFrame
  }

runStage2
  :: CalibrationMode
  -> CalibrationBundle
  -> Stage1Captured
  -> Stage2Calibrated
runStage2 mode bundle s1 = Stage2Calibrated
  { s2FromStage1  = s1
  , s2Mode        = mode
  , s2Bundle      = bundle
  , s2CalibratedA = calibrateFrame mode bundle (s1DngA s1)
  , s2CalibratedB = calibrateFrame mode bundle (s1DngB s1)
  }

-- ---------------------------------------------------------------------
-- Stage 3: Crop
-- ---------------------------------------------------------------------

-- | Center-square-crop both DNGs. Stage 2's CalibratedFrames are NOT
-- re-cropped here because the sampler in Stage 4 re-crops the raw
-- DNG anyway (cropping is idempotent on already-square inputs). This
-- stage exists so the UI can show the crop region before sampling.
data Stage3Cropped = Stage3Cropped
  { s3FromStage2  :: !Stage2Calibrated
  , s3CropRectA   :: !CropRect
  , s3CropRectB   :: !CropRect
  , s3CroppedDngA :: !DNGFrame
  , s3CroppedDngB :: !DNGFrame
  }

runStage3 :: Stage2Calibrated -> Stage3Cropped
runStage3 s2 =
  let s1        = s2FromStage1 s2
      rectA     = centerSquareCrop (s1DngA s1)
      rectB     = centerSquareCrop (s1DngB s1)
      croppedA  = applyCropToDNG rectA (s1DngA s1)
      croppedB  = applyCropToDNG rectB (s1DngB s1)
  in Stage3Cropped
       { s3FromStage2  = s2
       , s3CropRectA   = rectA
       , s3CropRectB   = rectB
       , s3CroppedDngA = croppedA
       , s3CroppedDngB = croppedB
       }

-- ---------------------------------------------------------------------
-- Stage 4: Sample
-- ---------------------------------------------------------------------

-- | Per-endpoint 'Color4' samples on the @S x S@ output grid.
data Stage4Sampled = Stage4Sampled
  { s4FromStage3 :: !Stage3Cropped
  , s4Config     :: !HannahConfig
  , s4GridSide   :: !Int
  , s4SamplesA   :: !(V.Vector (Color4 (Uncertain Double)))
  , s4SamplesB   :: !(V.Vector (Color4 (Uncertain Double)))
  }

runStage4 :: HannahConfig -> Stage3Cropped -> Stage4Sampled
runStage4 cfg s3 =
  let sSide = pyramidS (cfgLevel cfg)
      -- Sample from the cropped DNGs so the sampler-side crop is a no-op.
      ptsA  = sampleColor4FromDNG cfg (s3CroppedDngA s3)
      ptsB  = sampleColor4FromDNG cfg (s3CroppedDngB s3)
  in Stage4Sampled
       { s4FromStage3 = s3
       , s4Config     = cfg
       , s4GridSide   = sSide
       , s4SamplesA   = ptsA
       , s4SamplesB   = ptsB
       }

-- ---------------------------------------------------------------------
-- Stage 5: Features (frames + histogram + FFT)
-- ---------------------------------------------------------------------

-- | The 64 synthesized frames plus the diagnostic features the UI
-- displays on the Histogram+FFT screen.
data Stage5Features = Stage5Features
  { s5FromStage4  :: !Stage4Sampled
  , s5Strategy    :: !FrameInference
  , s5NumFrames   :: !Int
  , s5Frames      :: ![V.Vector (Color4 (Uncertain Double))]
  , s5Histogram   :: !(Maybe Histogram5)
  , s5Frequency   :: !(Maybe FrequencyBank)
  }

runStage5 :: Stage4Sampled -> Stage5Features
runStage5 s4 =
  let cfg      = s4Config s4
      strat    = cfgFrameInference cfg
      nFrames  = pyramidK (cfgLevel cfg)
      frames   = synthesizeColor4Frames strat nFrames (s4SamplesA s4) (s4SamplesB s4)
      allPts   = V.concatMap id (V.fromList frames)
      -- Histogram5 is over the 5 independent 1D marginals where T is
      -- the (unit-domain) frame index — NOT a color.
      hist =
        if cfgHistogramBins cfg > 0
          then Just (histogram5 (cfgHistogramBins cfg) (flattenForHistogram nFrames frames))
          else Nothing
      s2    = s3FromStage2 (s4FromStage3 s4)
      fbank =
        case cfgFrequency cfg of
          _ -> if nFrames < 2
                 then Nothing
                 else Just (frequencyBank
                              (V.fromList [s2CalibratedA s2, s2CalibratedB s2]))
  in Stage5Features
       { s5FromStage4 = s4
       , s5Strategy   = strat
       , s5NumFrames  = nFrames
       , s5Frames     = frames
       , s5Histogram  = hist
       , s5Frequency  = fbank
       }
  where
    _unused :: V.Vector (Color4 (Uncertain Double))
    _unused = V.empty

-- ---------------------------------------------------------------------
-- Stage 6: Palette
-- ---------------------------------------------------------------------

-- | The selected palette plus per-cell scores (so the UI can show a
-- cell-ranking visualization).
data Stage6Palette = Stage6Palette
  { s6FromStage5 :: !Stage5Features
  , s6Selector   :: !PaletteSelector
  , s6Budget     :: !Int                     -- max palette size (<= 256)
  , s6Palette    :: !Palette4Color
  , s6Scores     :: !(VU.Vector Double)      -- per cell, length 256
  }

runStage6
  :: PaletteSelector
  -> Int          -- ^ budget (palette size cap)
  -> Stage5Features
  -> Stage6Palette
runStage6 sel budget s5 =
  let ctx = buildScoringContext s5
      pal = fitWithSelector sel budget ctx
      scs = scoreCells sel ctx
  in Stage6Palette
       { s6FromStage5 = s5
       , s6Selector   = sel
       , s6Budget     = budget
       , s6Palette    = pal
       , s6Scores     = scs
       }

-- ---------------------------------------------------------------------
-- Stage 7: Emission
-- ---------------------------------------------------------------------

-- | Final GIF bytes + the upstream state it was produced from.
data Stage7Emitted = Stage7Emitted
  { s7FromStage6 :: !Stage6Palette
  , s7GifBytes   :: !BL.ByteString
  }

runStage7 :: Stage6Palette -> Either String Stage7Emitted
runStage7 s6 =
  let s5       = s6FromStage5 s6
      s4       = s5FromStage4 s5
      cfg      = s4Config s4
      sSide    = s4GridSide s4
      nFrames  = s5NumFrames s5
      deltaT   = s1DeltaT (s2FromStage1 (s3FromStage2 (s4FromStage3 s4)))
      palette  = s6Palette s6
      gifPal   = color4PaletteToGifPalette palette
      delays   = deriveDelaysCs deltaT nFrames
      indicesFr =
        [ V.map (lookupIndex palette) fr
        | fr <- map (V.map (fmap uValue)) (s5Frames s5)
        ]
      imgs     = framesAsPixel8 sSide sSide indicesFr
  in case encodeAnimatedGif gifPal delays imgs of
       Left err -> Left err
       Right bs -> Right Stage7Emitted
         { s7FromStage6 = s6
         , s7GifBytes   = bs
         }

-- ---------------------------------------------------------------------
-- Composite
-- ---------------------------------------------------------------------

-- | Run every stage in sequence with a single pass through the config.
-- Equivalent to 'Hannah.Pipeline.runPipelineColor4' for the default
-- budget (256) but produces the intermediate state for diagnostics
-- and law checks.
runAllStages
  :: HannahConfig
  -> CalibrationBundle
  -> PaletteSelector
  -> Int                    -- ^ palette budget
  -> Int                    -- ^ preview side
  -> DNGFrame -> DNGFrame -> Double
  -> Either String Stage7Emitted
runAllStages cfg bundle sel budget previewSide dngA dngB deltaT =
  let s1 = runStage1 previewSide deltaT dngA dngB
      s2 = runStage2 (cfgCalibrate cfg) bundle s1
      s3 = runStage3 s2
      s4 = runStage4 cfg s3
      s5 = runStage5 s4
      s6 = runStage6 sel budget s5
  in runStage7 s6

-- ---------------------------------------------------------------------
-- Internal helpers
-- ---------------------------------------------------------------------

-- | Build the scoring context for Stage 6 from Stage 5 state.
buildScoringContext :: Stage5Features -> ScoringContext
buildScoringContext s5 =
  let frames   = s5Frames s5
      nFrames  = s5NumFrames s5
      samples  = V.fromList (concatMap V.toList frames)
      frameIdx = VU.fromList
        [ f
        | (f, fr) <- zip [0 :: Int ..] frames
        , _ <- V.toList fr
        ]
  in mkScoringContext samples frameIdx nFrames

-- | Re-exported from the Pipeline internals through a local helper.
color4PaletteToGifPalette :: Palette4Color -> Palette
color4PaletteToGifPalette pal =
  mkPalette (V.map cellToT4D (p4cCells pal))
  where
    cellToT4D c =
      let Color4 r gr gb b = reconstructColor4 c
          g = (gr + gb) / 2
      in T4D r g b 0

lookupIndex :: Palette4Color -> Color4 Double -> Int
lookupIndex pal sample =
  let target = cell4Index (quantizeColor4 sample)
      cells  = p4cCells pal
      n      = V.length cells
      findIt i
        | i >= n    = 0
        | cell4Index (cells V.! i) == target = i
        | otherwise = findIt (i + 1)
  in findIt 0

-- | Flatten frames into a single @T5D Double@ vector for 'histogram5'.
-- T is the normalized frame index, not a color axis.
flattenForHistogram
  :: Int
  -> [V.Vector (Color4 (Uncertain Double))]
  -> V.Vector (T5D Double)
flattenForHistogram nFrames frames =
  V.fromList
    [ T5D
        (uValue (c4R  c)) (uValue (c4Gr c))
        (uValue (c4Gb c)) (uValue (c4B  c))
        tNorm
    | (f, fr) <- zip [0 :: Int ..] frames
    , c <- V.toList fr
    , let tNorm =
            if nFrames <= 1
              then 0
              else fromIntegral f / fromIntegral (nFrames - 1)
    ]

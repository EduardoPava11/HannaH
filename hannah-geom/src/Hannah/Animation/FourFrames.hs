-- | The 4-frame-group cascade timeline. Given 4 'FrameDesc' values,
-- produce a 'Timeline' that, at every time @s@ seconds, emits the
-- current cascade state: which frame is active, how many colors are
-- visible, and what the spine stage is.
--
-- Both the TUI 'StudioMode' and the iOS @StudioView@ consume this.
module Hannah.Animation.FourFrames
  ( FourFrameInput (..)
  , PlaybackFrame (..)
  , PlaybackStage (..)
  , mkFourFrameTimeline
  ) where

import Hannah.Animation.Catalog
import Hannah.Animation.Timeline
import Hannah.Geom.CubeSlice (FrameDesc)

-- | Exactly four frames, plus which splitter configuration to use
-- downstream. (The splitter itself lives in @Hannah.Geom.MidCircleCascade@.)
data FourFrameInput = FourFrameInput
  { ffFrames     :: !(FrameDesc, FrameDesc, FrameDesc, FrameDesc)
  , ffSnapRadius :: !Double
  }
  deriving (Eq, Show)

-- | Which stage of the cascade the viewer is on.
data PlaybackStage
  = Stage Int           -- ^ 0..3, a specific frame's pyramid
  | StageSpine          -- ^ the 4 × 64 aggregation into a 256-color spine
  | StageDone           -- ^ after the spine reveal
  deriving (Eq, Show)

-- | Everything a view needs at a given absolute playback second.
data PlaybackFrame = PlaybackFrame
  { pfStage       :: !PlaybackStage
  , pfFrameIdx    :: !Int                -- ^ 0..3 (valid when pfStage = Stage i)
  , pfCascadeDepth :: !Int               -- ^ 1..6 (number of doublings done)
  , pfCascadeT01   :: !Double            -- ^ progress within the current stage 0..1
  , pfSpineReveal  :: !Double            -- ^ 0..1 (spine palette opacity)
  }
  deriving (Eq, Show)

-- | Build the timeline. Duration = 'fourFrameCascadeTotal' from the
-- catalog. Every value is programmatic; no hidden knobs.
mkFourFrameTimeline :: FourFrameInput -> Timeline PlaybackFrame
mkFourFrameTimeline _ = Timeline
  { tlDuration = fourFrameCascadeTotal
  , tlSample   = sampleAt
  }
  where
    stageDuration = fromIntegral cascadeLevels * cascadeStep   -- 1.08 s
    spineTail     = 0.600
    total         = fourFrameCascadeTotal

    -- Raw parameter t is in [0,1]; convert back to seconds, compute
    -- which stage the seconds fall into.
    sampleAt tParam =
      let sec = tParam * total
      in if sec <= 4 * stageDuration
           then frameStage sec
           else spineStage (sec - 4 * stageDuration)

    frameStage sec =
      let frame = min 3 (floor (sec / stageDuration) :: Int)
          local = sec - fromIntegral frame * stageDuration   -- 0..stageDuration
          depthF = local / cascadeStep
          depth  = min cascadeLevels (ceiling depthF :: Int)
      in PlaybackFrame
           { pfStage        = Stage frame
           , pfFrameIdx     = frame
           , pfCascadeDepth = max 1 depth
           , pfCascadeT01   = depthF / fromIntegral cascadeLevels
           , pfSpineReveal  = 0
           }

    spineStage localSec =
      let r = min 1 (localSec / spineTail)
      in PlaybackFrame
           { pfStage        = if r >= 1 then StageDone else StageSpine
           , pfFrameIdx     = 3
           , pfCascadeDepth = cascadeLevels
           , pfCascadeT01   = 1
           , pfSpineReveal  = r
           }

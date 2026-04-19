-- | The 4-frame cascade playback view. Given 4 'FrameDesc' values, it
-- steps the group-cascade at 30 Hz, showing each frame's slice + its
-- growing palette, then reveals the aggregated 256-color spine.
--
-- Interaction: @p@ play/pause, @r@ restart, @1..4@ jump to a frame's
-- start, @x@ cycle axis, @q@ quit.
module Hannah.TUI.Views.StudioMode
  ( runStudioMode
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Vector as V
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime, addUTCTime)
import Text.Printf (printf)

import qualified Brick as B
import qualified Brick.BChan as BCh
import qualified Brick.Main as M
import Brick.Widgets.Border.Style (unicodeRounded)
import qualified Brick.Widgets.Center as C
import qualified Brick.Widgets.ProgressBar as Pr
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP
import qualified Graphics.Vty.Config as VCfg

import Hannah.Animation.Catalog (fourFrameCascadeTotal, cascadeLevels)
import Hannah.Animation.FourFrames
import Hannah.Animation.Timeline (runAtSeconds)

import Hannah.Bayer.Dither (bayer2)
import Hannah.Fingerprint (Fingerprint (..), extractFingerprint)
import Hannah.Geom.CubeSlice
import Hannah.Geom.MidCircleCascade (MidCircleHistSplit (..))
import Hannah.Oklab

import Hannah.TUI.Panel
import Hannah.TUI.Theme
import Hannah.TUI.Widgets.CubeSliceView (cubeSliceWidget)
import Hannah.TUI.Widgets.Fingerprint (fingerprintWidget)

data Name = NStudio
  deriving (Eq, Ord, Show)

data Tick = Tick

data St = St
  { stGroup    :: !(FrameDesc, FrameDesc, FrameDesc, FrameDesc)
  , stSlices   :: !(V.Vector (Plane Oklab))
  , stFps      :: !(V.Vector Fingerprint)
  , stStarted  :: !UTCTime
  , stPaused   :: !Bool
  , stPausedAt :: !Double                -- seconds at which pause began
  , stNow      :: !Double
  }

splitter :: MidCircleHistSplit
splitter = MidCircleHistSplit { mchsSnapRadius = 0.05 }

sliceSide :: Int
sliceSide = 128   -- small enough to render 4 × at 30Hz

pyramidSide :: Int
pyramidSide = 1024

initialGroup :: (FrameDesc, FrameDesc, FrameDesc, FrameDesc)
initialGroup =
  ( FrameDesc AxisDiagonal 0.30
  , FrameDesc AxisDiagonal 0.40
  , FrameDesc AxisDiagonal 0.55
  , FrameDesc AxisDiagonal 0.70
  )

precompute :: (FrameDesc, FrameDesc, FrameDesc, FrameDesc)
           -> (V.Vector (Plane Oklab), V.Vector Fingerprint)
precompute (a, b, c, d) =
  let fds    = V.fromList [a, b, c, d]
      slices = V.map (renderSlice sliceSide) fds
      fps    = V.map (\fd -> extractFingerprint bayer2 splitter
                              (renderSlice pyramidSide fd)) fds
  in (slices, fps)

-- ---------------------------------------------------------------------
-- Drawing
-- ---------------------------------------------------------------------

draw :: St -> [B.Widget Name]
draw s =
  let tl   = mkFourFrameTimeline (FourFrameInput (stGroup s) 0.05)
      pf   = runAtSeconds tl (stNow s)
  in [ B.withBorderStyle unicodeRounded $ B.vBox
         [ header
         , frameRow s pf
         , stageBar pf
         , spineRow s pf
         , footer
         ]
     ]

header :: B.Widget Name
header =
  B.padLeftRight 1 $
    B.hBox [ accent "HannaH · Studio"
           , B.padLeft B.Max (secondary "4-frame cascade playback")
           ]

frameRow :: St -> PlaybackFrame -> B.Widget Name
frameRow s pf =
  let slices = stSlices s
      cells = [ sliceCell i (slices V.! i) pf | i <- [0 .. 3] ]
  in B.hBox cells

sliceCell :: Int -> Plane Oklab -> PlaybackFrame -> B.Widget Name
sliceCell idx plane pf =
  let activeNow = case pfStage pf of
        Stage k   -> k == idx
        StageSpine -> False
        StageDone  -> False
        -- StageDone  -> False
      title = "frame " <> show (idx + 1)
      body  = B.vBox
        [ B.padAll 1 (C.hCenter (cubeSliceWidget 30 14 plane Nothing))
        , B.padLeftRight 1 (paletteReveal idx pf)
        ]
  in B.hLimit 34 $
       (if activeNow
          then panelAxis AxisDiagonal title body
          else panel title body)

-- Show how far this frame's cascade has progressed: 2/4/8/16/32/64.
paletteReveal :: Int -> PlaybackFrame -> B.Widget Name
paletteReveal idx pf =
  let active = case pfStage pf of
        Stage k -> k == idx
        _       -> False
      depth =
        case pfStage pf of
          Stage k | k == idx -> pfCascadeDepth pf
          Stage k | k > idx  -> cascadeLevels
          StageSpine          -> cascadeLevels
          StageDone           -> cascadeLevels
          _                   -> 0
      colors = if depth == 0 then 0 else (2 ^ depth :: Int)
      marker = if active then "▶" else " " :: String
      label  = printf "  %s %d colors" marker colors :: String
  in B.hBox
       [ if active then focus label else secondary label
       ]

stageBar :: PlaybackFrame -> B.Widget Name
stageBar pf =
  let stageLabel = case pfStage pf of
        Stage k     -> "Stage: frame " <> show (k + 1) <> " of 4"
        StageSpine  -> "Stage: spine aggregation"
        StageDone   -> "Stage: complete"
      progress = case pfStage pf of
        Stage k     -> (fromIntegral k + pfCascadeT01 pf) / 5.0
        StageSpine  -> (4 + pfSpineReveal pf) / 5.0
        StageDone   -> 1.0
  in panel "Progress" $ B.padAll 1 $
       Pr.progressBar (Just stageLabel) (realToFrac progress)

spineRow :: St -> PlaybackFrame -> B.Widget Name
spineRow s pf =
  let fps     = stFps s
      reveal  = pfSpineReveal pf
      title   = if reveal > 0
                  then "Spine palette (4 × 64 = 256 colors)"
                  else "Spine palette — reveals after all 4 frames"
      chip fp = fingerprintWidget fp
  in panel title $ B.padAll 1 $
       if reveal <= 0
         then dim "  (waiting for stage 4)  "
         else B.hBox (map (\i -> B.padLeftRight 1 (chip (fps V.! i))) [0..3])

footer :: B.Widget Name
footer =
  B.padLeftRight 1 $ B.hBox
    [ kbdHint "p"     "play/pause"
    , kbdHint "r"     "restart"
    , kbdHint "1-4"   "jump"
    , kbdHint "x"     "axis"
    , kbdHint "q"     "quit"
    ]

-- ---------------------------------------------------------------------
-- Events
-- ---------------------------------------------------------------------

handle :: B.BrickEvent Name Tick -> B.EventM Name St ()
handle (B.VtyEvent ev) = case ev of
  V.EvKey (V.KChar 'q') _ -> M.halt
  V.EvKey V.KEsc        _ -> M.halt
  V.EvKey (V.KChar 'p') _ -> togglePause
  V.EvKey (V.KChar ' ') _ -> togglePause
  V.EvKey (V.KChar 'r') _ -> restart
  V.EvKey (V.KChar 'x') _ -> cycleAxis
  V.EvKey (V.KChar c)   _
    | c `elem` ("1234" :: String) -> jumpFrame (read [c] - 1)
  _ -> pure ()
handle (B.AppEvent Tick) = do
  s <- B.get
  if stPaused s
    then pure ()
    else do
      t <- tickSecondsSinceStart s
      let clamped = min t fourFrameCascadeTotal
      B.put s { stNow = clamped }
handle _ = pure ()

tickSecondsSinceStart :: St -> B.EventM Name St Double
tickSecondsSinceStart s = do
  now <- liftIO getCurrentTime
  pure (realToFrac (diffUTCTime now (stStarted s)))

togglePause :: B.EventM Name St ()
togglePause = do
  s <- B.get
  now <- liftIO getCurrentTime
  if stPaused s
    then do
      -- resume: shift start time forward by the pause duration
      let pauseLen = stPausedAt s - stNow s
      B.put s
        { stPaused   = False
        , stStarted  = addRealSeconds (stStarted s) pauseLen
        , stPausedAt = 0
        }
    else do
      elapsed <- pure (realToFrac (diffUTCTime now (stStarted s))
                         :: Double)
      B.put s
        { stPaused   = True
        , stPausedAt = elapsed
        }

addRealSeconds :: UTCTime -> Double -> UTCTime
addRealSeconds t d = addUTCTime (realToFrac d) t

restart :: B.EventM Name St ()
restart = do
  now <- liftIO getCurrentTime
  B.modify $ \s -> s
    { stStarted  = now
    , stPaused   = False
    , stPausedAt = 0
    , stNow      = 0
    }

jumpFrame :: Int -> B.EventM Name St ()
jumpFrame k = do
  now <- liftIO getCurrentTime
  let secs = fromIntegral k * (fourFrameCascadeTotal / 5)
  B.modify $ \s -> s
    { stStarted  = addRealSeconds now (negate secs)
    , stPaused   = False
    , stPausedAt = 0
    , stNow      = secs
    }

cycleAxis :: B.EventM Name St ()
cycleAxis = do
  s <- B.get
  let (a, b, c, d) = stGroup s
      newAxis = nextAxis (frameAxis a)
      shift (FrameDesc _ t) = FrameDesc newAxis t
      g' = (shift a, shift b, shift c, shift d)
      (sls, fps) = precompute g'
  now <- liftIO getCurrentTime
  B.put s
    { stGroup    = g'
    , stSlices   = sls
    , stFps      = fps
    , stStarted  = now
    , stPaused   = False
    , stPausedAt = 0
    , stNow      = 0
    }

-- ---------------------------------------------------------------------
-- App
-- ---------------------------------------------------------------------

appDef :: B.App St Tick Name
appDef = B.App
  { B.appDraw         = draw
  , B.appChooseCursor = B.neverShowCursor
  , B.appHandleEvent  = handle
  , B.appStartEvent   = pure ()
  , B.appAttrMap      = const glassAttrMap
  }

-- | Entry point.
runStudioMode :: IO ()
runStudioMode = do
  chan <- BCh.newBChan 20
  _ <- forkIO $ forever $ do
    threadDelay (1000000 `div` 30)   -- 30 Hz
    BCh.writeBChan chan Tick
  let vtyBuilder = VCP.mkVty VCfg.defaultConfig
  vty <- vtyBuilder
  t0 <- getCurrentTime
  let group = initialGroup
      (sls, fps) = precompute group
      initial = St
        { stGroup    = group
        , stSlices   = sls
        , stFps      = fps
        , stStarted  = t0
        , stPaused   = False
        , stPausedAt = 0
        , stNow      = 0
        }
  void $ M.customMain vty vtyBuilder (Just chan) appDef initial

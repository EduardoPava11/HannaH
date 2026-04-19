-- | The cube-slice explorer. Three sections:
--
--   * left  — 64-frame list (Brick.Widgets.List handles j/k/PgUp/PgDn)
--   * center — slice + live fingerprint
--   * right — palette + circles (diagonal axis only)
--
-- Everything is rendered through the design-language helpers in
-- 'Hannah.TUI.Panel' / 'Hannah.TUI.Theme'. No ad-hoc greys.
module Hannah.TUI.Views.ExploreMode
  ( runExploreMode
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, void)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Linear (V2 (..))
import Text.Printf (printf)

import qualified Brick as B
import qualified Brick.AttrMap as B
import qualified Brick.BChan as BCh
import qualified Brick.Main as M
import Brick.Util (on)
import Brick.Widgets.Border (hBorder)
import Brick.Widgets.Border.Style (unicodeRounded)
import qualified Brick.Widgets.Center as C
import qualified Brick.Widgets.List as L
import qualified Brick.Widgets.ProgressBar as Pr
import Lens.Micro (Lens', lens)
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP
import qualified Graphics.Vty.Config as VCfg

import Hannah.Bayer.Dither (bayer2)
import Hannah.ColorDouble (OklabPalette, paletteSize)
import Hannah.Fingerprint (Fingerprint (..), extractFingerprint)
import Hannah.Geom.Antipode (antipodePair)
import Hannah.Geom.ChromPlane (PlaneCoord (..))
import Hannah.Geom.Circles (rMax, rMid, rMin)
import Hannah.Geom.CubeSlice
import Hannah.Geom.Frames64 (frames64)
import Hannah.Geom.GamutPolygon (gamutAt)
import Hannah.Geom.MidCircleCascade (MidCircleHistSplit (..),
                                     oklabToPlane)
import Hannah.Oklab

import Hannah.TUI.Widgets.MathLab (MathSnapshot (..), mathLab)

import Hannah.TUI.Panel
import Hannah.TUI.Theme
import Hannah.TUI.Widgets.CircleView (circleView)
import Hannah.TUI.Widgets.CubeSliceView (CircleOverlay (..),
                                         cubeSliceWidget)
import Hannah.TUI.Widgets.Fingerprint (fingerprintWidget)
import Hannah.TUI.Widgets.Palette (paletteRibbon)

-- ---------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------

data Name = NFrames | NSlice | NFingerprint | NPalette
  deriving (Eq, Ord, Show)

data Tick = Tick

-- | The display resolution for the slice — small and cheap.
displayResolution :: Int
displayResolution = 256

-- | The source resolution for the fingerprint. 1024² produces the real
-- 16×16×64 fingerprint through the 6-step pyramid; we cache the result
-- so repeated visits to the same frame are free.
fingerprintSourceResolution :: Int
fingerprintSourceResolution = 1024

splitter :: MidCircleHistSplit
splitter = MidCircleHistSplit { mchsSnapRadius = 0.05 }

data St = St
  { stAxis     :: !CubeAxis
  , stList     :: !(L.List Name FrameDesc)
  , stLevel    :: !Int
  , stAutoPlay :: !Bool
  , stSlice    :: !(Plane Oklab)
  , stFp       :: !Fingerprint
  , stFpCache  :: !(Map.Map (CubeAxis, Int) Fingerprint)
  , stMathView :: !Bool        -- ^ Tab toggles: False = palette/circles; True = MathLab
  }

listLens :: Lens' St (L.List Name FrameDesc)
listLens = lens stList (\s v -> s { stList = v })

recompute :: St -> St
recompute s = case L.listSelectedElement (stList s) of
  Nothing      -> s
  Just (i, fd) ->
    let sl = renderSlice displayResolution fd
        key = (stAxis s, i)
        (fp, cache') = case Map.lookup key (stFpCache s) of
          Just existing -> (existing, stFpCache s)
          Nothing ->
            let src = renderSlice fingerprintSourceResolution fd
                f = extractFingerprint bayer2 splitter src
            in (f, Map.insert key f (stFpCache s))
    in s { stSlice = sl, stFp = fp, stFpCache = cache' }

truncatedPalette :: Int -> OklabPalette -> OklabPalette
truncatedPalette lv pal =
  V.take (min (paletteSize pal) (2 ^ max 1 lv)) pal

-- | Dots where the next round of antipode children would land. Empty
-- when the axis is not the chromatic (diagonal) axis.
currentOverlay :: St -> Maybe CircleOverlay
currentOverlay s = do
  (_, fd) <- L.listSelectedElement (stList s)
  case stAxis s of
    AxisDiagonal ->
      let t   = frameT fd
          g   = gamutAt t
          pal = truncatedPalette (stLevel s) (fpPalette (stFp s))
          dots = concatMap (antipodeDots t) (V.toList pal)
      in Just CircleOverlay
           { coExtent = 0.9
           , coRMin   = rMin g
           , coRMax   = rMax g
           , coRMid   = rMid g
           , coDots   = dots
           }
    _ -> Nothing

antipodeDots :: Double -> Oklab -> [V2 Double]
antipodeDots tTarget parent =
  let pc = (oklabToPlane parent) { pcT = tTarget }
      (a, b) = antipodePair pc
  in [V2 (pcU a) (pcV a), V2 (pcU b) (pcV b)]

-- ---------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------

draw :: St -> [B.Widget Name]
draw s =
  [ B.withBorderStyle unicodeRounded $
      B.vBox
        [ topBar s
        , body s
        , footer s
        ]
  ]

topBar :: St -> B.Widget Name
topBar s =
  B.padLeftRight 1 $ B.hBox
    [ accent "HannaH · Cube Explorer"
    , B.padLeft B.Max $ secondary
        ("  axis: " <> axisLabel (stAxis s)
         <> "   slice: " <> show (selectedIndex s + 1) <> "/64")
    ]

body :: St -> B.Widget Name
body s =
  B.hBox
    [ framesPanel s
    , B.vBox
        [ B.hBox
            [ slicePanel s
            , rightColumn s
            ]
        , bottomRow s
        ]
    ]

framesPanel :: St -> B.Widget Name
framesPanel s =
  B.hLimit 22 $
    panelAxis (stAxis s) "Frames" $
      L.renderList renderRow True (stList s)
  where
    renderRow selected fd =
      let txt = printf "%s  t=%.3f"
                  (axisShortLabel (frameAxis fd)) (frameT fd)
                :: String
      in if selected
           then withFocus  (" ▶  " <> txt)
           else withNormal ("    " <> txt)
    withFocus  = focus
    withNormal = secondary

slicePanel :: St -> B.Widget Name
slicePanel s =
  panelAxis (stAxis s) ("Slice · " <> axisLabel (stAxis s)) $
    B.padAll 1 $ C.hCenter $
      cubeSliceWidget 48 22 (stSlice s) (currentOverlay s)

rightColumn :: St -> B.Widget Name
rightColumn s
  | stMathView s = mathColumn s
  | otherwise    = paletteColumn s

paletteColumn :: St -> B.Widget Name
paletteColumn s =
  B.hLimit 44 $ panel "Palette · Circles" $
    B.vBox
      [ B.padAll 1 $ paletteRibbon 0
          (truncatedPalette (stLevel s) (fpPalette (stFp s)))
      , hBorder
      , case currentOverlay s of
          Just ov -> B.padAll 1 (circleView 40 10 ov)
          Nothing -> B.padAll 1 $ dim
            "Circles appear on the\nDiagonal axis (press x)."
      ]

mathColumn :: St -> B.Widget Name
mathColumn s =
  B.hLimit 54 $ panelAxis (stAxis s) "Math Lab" $
    case mathSnapshot s of
      Just snap -> mathLab 52 24 snap
      Nothing   -> B.padAll 2 (dim "No frame selected.")

-- Build a MathSnapshot from the current state. Uses the first palette
-- color as "parent" (the user can change palette depth with 1-6).
mathSnapshot :: St -> Maybe MathSnapshot
mathSnapshot s = do
  (_, fd) <- L.listSelectedElement (stList s)
  let t = frameT fd
      g = gamutAt t
      pal = truncatedPalette (stLevel s) (fpPalette (stFp s))
      parent = if V.null pal then Oklab 0.5 0 0 else V.head pal
      pc  = oklabToPlane parent
      lrgb = oklabToLinear parent
  Just MathSnapshot
    { msT            = t
    , msGamut        = g
    , msPalette      = pal
    , msParentOklab  = parent
    , msParentPlane  = pc
    , msParentLinRGB = lrgb
    }

bottomRow :: St -> B.Widget Name
bottomRow s =
  B.hBox
    [ B.hLimit 40 $ panel "Oklab stats" $
        B.padAll 1 $ statsCol (stSlice s)
    , panel "Fingerprint 16×16" $
        B.padAll 1 $ C.hCenter $ fingerprintWidget (stFp s)
    ]

statsCol :: Plane Oklab -> B.Widget Name
statsCol plane =
  let vs = planeData plane
      n  = fromIntegral (V.length vs) :: Double
      (sL, sA, sB) = V.foldl'
        (\(l, a, b) (Oklab l' a' b') -> (l + l', a + a', b + b'))
        (0, 0, 0) vs
      mL = sL / n; mA = sA / n; mB = sB / n
      fmt :: Double -> String
      fmt x = printf "%+.4f" x
  in B.vBox
       [ metricRow "L mean" (fmt mL)
       , metricRow "a mean" (fmt mA)
       , metricRow "b mean" (fmt mB)
       , B.padTop (B.Pad 1) (dim (printf "pixels: %d" (V.length vs) :: String))
       ]

footer :: St -> B.Widget Name
footer s =
  B.vBox
    [ B.hBox
        [ B.hLimit 36 $ panel "Axis" $
            B.padAll 1 $ B.hBox
              [ axisChip (stAxis s) AxisR
              , axisChip (stAxis s) AxisG
              , axisChip (stAxis s) AxisB
              , axisChip (stAxis s) AxisDiagonal
              ]
        , levelPanel s
        , B.hLimit 22 $ panel "Auto" $
            B.padAll 1 $
              if stAutoPlay s
                then accent "▶ playing"
                else dim    "⏸ paused "
        ]
    , B.padLeftRight 1 $ B.hBox
        [ kbdHint "j/k"   "frame"
        , kbdHint "1-6"   "level"
        , kbdHint "a"     "auto"
        , kbdHint "space" "pause"
        , kbdHint "x"     "axis"
        , kbdHint "tab"   "math"
        , kbdHint "q"     "quit"
        ]
    ]

levelPanel :: St -> B.Widget Name
levelPanel s =
  let lv    = stLevel s
      ratio = fromIntegral lv / 6 :: Float
      label = "level " <> show lv <> "/6  ("
              <> show (2 ^ lv :: Int) <> " colors)"
  in panel "Cascade depth" $ B.padAll 1 $
       Pr.progressBar (Just label) ratio

selectedIndex :: St -> Int
selectedIndex s = maybe 0 id (L.listSelected (stList s))

-- ---------------------------------------------------------------------
-- Event handling
-- ---------------------------------------------------------------------

handle :: B.BrickEvent Name Tick -> B.EventM Name St ()
handle (B.VtyEvent ev) = case ev of
  V.EvKey (V.KChar 'q') _ -> M.halt
  V.EvKey V.KEsc        _ -> M.halt
  V.EvKey (V.KChar 'a') _ -> B.modify toggleAuto
  V.EvKey (V.KChar ' ') _ -> B.modify toggleAuto
  V.EvKey (V.KChar 'x') _ -> cycleAxis
  V.EvKey (V.KChar '\t') _ ->
    B.modify (\s -> s { stMathView = not (stMathView s) })
  V.EvKey V.KBackTab _ ->
    B.modify (\s -> s { stMathView = not (stMathView s) })
  V.EvKey (V.KChar c)   _
    | c `elem` ("123456" :: String) ->
        B.modify (\s -> s { stLevel = read [c] })
  _ -> do
    B.zoom listLens (L.handleListEventVi L.handleListEvent ev)
    B.modify recompute
handle (B.AppEvent Tick) = B.modify $ \s ->
  if stAutoPlay s
    then s { stLevel = wrapLevel (stLevel s + 1) }
    else s
handle _ = pure ()

toggleAuto :: St -> St
toggleAuto s = s { stAutoPlay = not (stAutoPlay s) }

wrapLevel :: Int -> Int
wrapLevel n
  | n > 6 = 1
  | n < 1 = 6
  | otherwise = n

cycleAxis :: B.EventM Name St ()
cycleAxis = B.modify $ \s ->
  let newAxis = nextAxis (stAxis s)
      newList = L.listMoveTo 32 (L.list NFrames (frames64 newAxis) 1)
  in recompute (s { stAxis = newAxis, stList = newList })

-- fingerprint cache survives axis changes so scrubbing back is free;
-- only cleared by process exit.

-- ---------------------------------------------------------------------
-- App
-- ---------------------------------------------------------------------

appDef :: B.App St Tick Name
appDef = B.App
  { B.appDraw         = draw
  , B.appChooseCursor = B.neverShowCursor
  , B.appHandleEvent  = handle
  , B.appStartEvent   = pure ()
  , B.appAttrMap      = const themeAttrMap
  }

themeAttrMap :: B.AttrMap
themeAttrMap = B.applyAttrMappings
  [ (L.listSelectedAttr,        V.withStyle V.defAttr V.bold)
  , (L.listAttr,                V.defAttr)
  , (Pr.progressIncompleteAttr, tokenDim     `on` tokenSurfaceHi)
  , (Pr.progressCompleteAttr,
      (tokenSurface `on` tokenAccent) `V.withStyle` V.bold)
  ]
  glassAttrMap

-- | Entry point for @hannah-tui explore@.
runExploreMode :: IO ()
runExploreMode = do
  chan <- BCh.newBChan 10
  _ <- forkIO $ forever $ do
    threadDelay (500 * 1000)
    BCh.writeBChan chan Tick
  let vtyBuilder = VCP.mkVty VCfg.defaultConfig
  vty <- vtyBuilder
  let initial = recompute St
        { stAxis     = AxisDiagonal
        , stList     = L.listMoveTo 32 (L.list NFrames (frames64 AxisDiagonal) 1)
        , stLevel    = 6
        , stAutoPlay = False
        , stSlice    = planeGenerate 1 1 (\_ _ -> Oklab 0 0 0)
        , stFp       = Fingerprint
                         (planeGenerate 16 16 (\_ _ -> 0))
                         (V.replicate 64 (Oklab 0 0 0))
        , stFpCache  = Map.empty
        , stMathView = False
        }
  void $ M.customMain vty vtyBuilder (Just chan) appDef initial


-- | Interactive cube-slice explorer. Three-pane Brick app built on
-- 'Brick.Widgets.List', 'Brick.Widgets.Border', 'Brick.Widgets.Center',
-- and 'Brick.Widgets.ProgressBar'. Frame navigation (j/k/PgUp/PgDn/etc.)
-- is handled by the List widget directly.
module Hannah.TUI.Views.ExploreMode
  ( runExploreMode
  , openExploreWith
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (void, forever)
import qualified Data.Vector as V
import Linear (V2 (..))
import Text.Printf (printf)

import qualified Brick as B
import qualified Brick.AttrMap as B
import qualified Brick.BChan as BCh
import qualified Brick.Main as M
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Border.Style (unicodeRounded)
import qualified Brick.Widgets.Center as C
import qualified Brick.Widgets.List as L
import qualified Brick.Widgets.ProgressBar as Pr
import Lens.Micro (Lens', lens, (^.))
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP
import qualified Graphics.Vty.Config as VCfg

import Hannah.Bayer.Dither (bayer2)
import Hannah.ColorDouble (OklabPalette, paletteSize)
import Hannah.ColorDouble.Coproduct (CatCoproduct (..))
import Hannah.Fingerprint (Fingerprint (..), extractFingerprint)
import Hannah.Geom.Antipode (antipodePair)
import Hannah.Geom.ChromPlane (PlaneCoord (..))
import Hannah.Geom.Circles (rMax, rMid, rMin)
import Hannah.Geom.CubeSlice
import Hannah.Geom.Frames64 (frames64)
import Hannah.Geom.GamutPolygon (gamutAt)
import Hannah.Geom.MidCircleCascade (oklabToPlane)
import Hannah.Oklab

import Hannah.TUI.Theme
import Hannah.TUI.Widgets.CascadeProgress (cascadeProgress)
import Hannah.TUI.Widgets.CircleView (circleView)
import Hannah.TUI.Widgets.CubeSliceView (CircleOverlay (..),
                                         cubeSliceWidget)
import Hannah.TUI.Widgets.Fingerprint (fingerprintWidget)
import Hannah.TUI.Widgets.Palette (paletteRibbon)

-- | Names for widget-specific state.
data Name = NFrames | NSlice | NHist | NFp | NPalette
  deriving (Eq, Ord, Show)

-- | Auto-play tick event.
data Tick = Tick

-- | Side length we render slices at. Small enough to cache cheaply,
-- big enough to feed the fingerprint at visible fidelity.
sliceSide :: Int
sliceSide = 256

-- | Application state.
data St = St
  { stAxis      :: !CubeAxis
  , stList      :: !(L.List Name FrameDesc)
  , stLevel     :: !Int              -- cascade depth, 1..6
  , stAutoPlay  :: !Bool
  , stSlice     :: !(Plane Oklab)
  , stFp        :: !Fingerprint
  , stStatusMsg :: !String
  }

-- | Recompute the cached slice and fingerprint from the current frame.
recompute :: St -> St
recompute s =
  case L.listSelectedElement (stList s) of
    Nothing -> s
    Just (_, fd) ->
      let sl = renderSlice sliceSide fd
          fp = extractFingerprint bayer2 CatCoproduct
                 (renderSlice 1024 fd)
      in s { stSlice = sl, stFp = fp }

-- | Drop the fingerprint palette down to the first @2^level@ entries.
truncatedPalette :: Int -> OklabPalette -> OklabPalette
truncatedPalette lv pal =
  V.take (min (paletteSize pal) (2 ^ max 1 lv)) pal

-- | Build a circle overlay for the current frame, if the axis is the
-- diagonal one (only axis where the chrominance circles make sense).
currentOverlay :: St -> Maybe CircleOverlay
currentOverlay s
  | stAxis s /= AxisDiagonal = Nothing
  | otherwise = do
      (_, fd) <- L.listSelectedElement (stList s)
      let t   = frameT fd
          g   = gamutAt t
          pal = truncatedPalette (stLevel s) (fpPalette (stFp s))
          dots = concatMap (antipodeDotPair t) (V.toList pal)
      Just CircleOverlay
        { coExtent = 0.9
        , coRMin   = rMin g
        , coRMax   = rMax g
        , coRMid   = rMid g
        , coDots   = dots
        }

antipodeDotPair :: Double -> Oklab -> [V2 Double]
antipodeDotPair tTarget parent =
  let pc = (oklabToPlane parent) { pcT = tTarget }
      (a, b) = antipodePair pc
  in [ V2 (pcU a) (pcV a), V2 (pcU b) (pcV b) ]

-- ---------------------------------------------------------------------
-- Drawing
-- ---------------------------------------------------------------------

draw :: St -> [B.Widget Name]
draw s =
  [ B.withBorderStyle unicodeRounded $
      B.vBox
        [ topBar s
        , B.hBox
            [ frameListPanel s
            , B.vBox
                [ B.hBox
                    [ slicePanel s
                    , rightPanel s
                    ]
                , histogramAndFingerprintPanel s
                ]
            ]
        , cascadePanel s
        , helpBar
        ]
  ]

topBar :: St -> B.Widget Name
topBar s =
  B.hBox
    [ B.padLeftRight 1 $ B.withAttr attrAccent $
        B.str "HannaH · Cube Explorer"
    , B.padLeft B.Max $ B.padRight (B.Pad 2) $ B.withAttr attrDim $
        B.str (stStatusMsg s)
    ]

frameListPanel :: St -> B.Widget Name
frameListPanel s =
  B.hLimit 22 $
    borderWithLabel (B.str " Frames ") $
      L.renderList renderFrameItem True (stList s)

renderFrameItem :: Bool -> FrameDesc -> B.Widget Name
renderFrameItem sel fd =
  let body = B.str (printf "  %s  t=%.3f" (axisShortLabel (frameAxis fd))
                                              (frameT fd) :: String)
  in if sel
       then B.withAttr attrAccent $ B.str "▶ " B.<+> body
       else B.withAttr attrDim    $ B.str "  " B.<+> body

slicePanel :: St -> B.Widget Name
slicePanel s =
  borderWithLabel (B.str (" Slice · " <> axisLabel (stAxis s) <> " ")) $
    B.padAll 1 $
      cubeSliceWidget 48 24 (stSlice s) (currentOverlay s)

rightPanel :: St -> B.Widget Name
rightPanel s =
  B.hLimit 42 $
    borderWithLabel (B.str " Palette / Circles ") $
      B.vBox
        [ B.padAll 1 $ paletteRibbon 0
            (truncatedPalette (stLevel s) (fpPalette (stFp s)))
        , hBorder
        , case currentOverlay s of
            Just ov -> B.padAll 1 (circleView 38 12 ov)
            Nothing -> B.padAll 1 $ B.withAttr attrDim $
              B.str "Circles appear on the\nDiagonal axis (press x)."
        ]

histogramAndFingerprintPanel :: St -> B.Widget Name
histogramAndFingerprintPanel s =
  B.hBox
    [ B.hLimit 40 $ borderWithLabel (B.str " Oklab stats ") $
        B.padAll 1 $ oklabStatsWidget (stSlice s)
    , borderWithLabel (B.str " Fingerprint 16×16 ") $
        B.padAll 1 $ C.hCenter $ fingerprintWidget (stFp s)
    ]

-- A compact text readout of slice statistics (mean L, a, b). Kept simple
-- so the layout is stable on narrow terminals.
oklabStatsWidget :: Plane Oklab -> B.Widget Name
oklabStatsWidget plane =
  let vs = planeData plane
      n  = fromIntegral (V.length vs) :: Double
      (sL, sA, sB) = V.foldl'
        (\(l, a, b) (Oklab l' a' b') -> (l + l', a + a', b + b'))
        (0, 0, 0) vs
      mL = sL / n; mA = sA / n; mB = sB / n
  in B.vBox
        [ labeled "L" mL
        , labeled "a" mA
        , labeled "b" mB
        , B.padTop (B.Pad 1) $ B.withAttr attrDim $
            B.str (printf "pixels: %d" (V.length vs) :: String)
        ]
  where
    labeled k v =
      B.hBox
        [ B.withAttr attrDim (B.str (" " <> k <> " mean "))
        , B.str (printf "%+.4f" v :: String)
        ]

cascadePanel :: St -> B.Widget Name
cascadePanel s =
  B.hBox
    [ B.hLimit 34 $ borderWithLabel (B.str " Axis ") $
        B.padAll 1 $ B.hBox
          [ axisChip (stAxis s) AxisR
          , axisChip (stAxis s) AxisG
          , axisChip (stAxis s) AxisB
          , axisChip (stAxis s) AxisDiagonal
          ]
    , cascadeProgress (stLevel s)
    , B.hLimit 24 $ borderWithLabel (B.str " Auto ") $
        B.padAll 1 $ B.withAttr (if stAutoPlay s then attrAccent else attrDim) $
          B.str (if stAutoPlay s then "▶ playing" else "⏸ paused")
    ]

axisChip :: CubeAxis -> CubeAxis -> B.Widget Name
axisChip active this =
  let lbl = axisShortLabel this
      attr = if active == this then attrAccent else attrDim
  in B.padLeftRight 1 (B.withAttr attr (B.str lbl))

helpBar :: B.Widget Name
helpBar =
  B.withAttr attrDim $
    B.padLeftRight 1 $
      B.str
        "j/k frame · 1-6 level · a auto · space pause · x axis · q quit"

-- ---------------------------------------------------------------------
-- Events
-- ---------------------------------------------------------------------

handle :: B.BrickEvent Name Tick -> B.EventM Name St ()
handle (B.VtyEvent ev) = case ev of
  V.EvKey (V.KChar 'q') _ -> M.halt
  V.EvKey V.KEsc _        -> M.halt
  V.EvKey (V.KChar 'a') _ -> B.modify (\s -> s { stAutoPlay = not (stAutoPlay s) })
  V.EvKey (V.KChar ' ') _ -> B.modify (\s -> s { stAutoPlay = not (stAutoPlay s) })
  V.EvKey (V.KChar 'x') _ -> cycleAxis
  V.EvKey (V.KChar c) _
    | c `elem` ("123456" :: String) ->
        B.modify (\s -> recompute (s { stLevel = read [c] }))
  _ -> do
    B.zoom listLens (L.handleListEventVi L.handleListEvent ev)
    B.modify recompute
handle (B.AppEvent Tick) = do
  s <- B.get
  if stAutoPlay s
    then B.modify (\ss -> ss { stLevel = wrap (stLevel ss + 1) })
    else pure ()
handle _ = pure ()

wrap :: Int -> Int
wrap n
  | n > 6     = 1
  | n < 1     = 6
  | otherwise = n

cycleAxis :: B.EventM Name St ()
cycleAxis = do
  s <- B.get
  let newAxis = nextAxis (stAxis s)
      newList = L.list NFrames (frames64 newAxis) 1
      ss = s { stAxis = newAxis
             , stList = L.listMoveTo 32 newList
             , stStatusMsg = "Axis → " <> axisLabel newAxis
             }
  B.put (recompute ss)

-- Lens over the list field; uses microlens, which brick already depends on.
listLens :: Lens' St (L.List Name FrameDesc)
listLens = lens stList (\s v -> s { stList = v })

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
  , (Pr.progressIncompleteAttr, V.defAttr)
  , (Pr.progressCompleteAttr,   V.withStyle V.defAttr V.bold)
  ]
  glassAttrMap

-- | Entry point: @hannah-tui explore@.
runExploreMode :: IO ()
runExploreMode = openExploreWith AxisDiagonal 32

-- | Open on a specific axis + frame index (0..63).
openExploreWith :: CubeAxis -> Int -> IO ()
openExploreWith axis0 frame0 = do
  chan <- BCh.newBChan 10
  _ <- forkIO $ forever $ do
    threadDelay (500 * 1000)  -- 500 ms
    BCh.writeBChan chan Tick
  let vtyBuilder = VCP.mkVty VCfg.defaultConfig
  vty <- vtyBuilder
  let initial = recompute St
        { stAxis      = axis0
        , stList      = L.listMoveTo frame0
                           (L.list NFrames (frames64 axis0) 1)
        , stLevel     = 6
        , stAutoPlay  = False
        , stSlice     = planeGenerate 1 1 (\_ _ -> Oklab 0 0 0)
        , stFp        = Fingerprint
                          (planeGenerate 16 16 (\_ _ -> 0))
                          (V.replicate 64 (Oklab 0 0 0))
        , stStatusMsg = "Axis: " <> axisLabel axis0
        }
  void $ M.customMain vty vtyBuilder (Just chan) appDef initial

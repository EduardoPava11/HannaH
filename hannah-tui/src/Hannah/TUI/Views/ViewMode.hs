-- | 'view' mode: display a single fingerprint (plus its palette) centered
-- on screen. Press 'q' or Esc to quit.
module Hannah.TUI.Views.ViewMode
  ( runViewMode
  , sampleFingerprint
  ) where

import qualified Data.Vector as V
import qualified Brick as B
import qualified Brick.Main as M
import Brick.Widgets.Center (center, hCenter)
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP
import qualified Graphics.Vty.Config as VCfg

import Hannah.Bayer.Dither (bayer2)
import Hannah.ColorDouble.Coproduct (CatCoproduct (..))
import Hannah.Fingerprint (Fingerprint, fpPalette, extractFingerprint)
import Hannah.Oklab

import Hannah.TUI.Theme
import Hannah.TUI.Widgets.Fingerprint (fingerprintWidget)
import Hannah.TUI.Widgets.Palette (paletteRibbon)

data Name = FingerprintName | PaletteName
  deriving (Eq, Ord, Show)

data St = St { stFp :: !Fingerprint }

draw :: St -> [B.Widget Name]
draw s =
  [ B.withAttr attrChrome $
      center $ B.vBox
        [ B.str "HannaH — View Mode"
        , B.padTop (B.Pad 1) $
            hCenter $ fingerprintWidget (stFp s)
        , B.padTop (B.Pad 1) $
            hCenter $ paletteRibbon 0 (fpPalette (stFp s))
        , B.padTop (B.Pad 2) $
            B.withAttr attrDim $
              B.str "q / Esc: quit"
        ]
  ]

handle :: B.BrickEvent Name e -> B.EventM Name St ()
handle (B.VtyEvent (V.EvKey (V.KChar 'q') _)) = M.halt
handle (B.VtyEvent (V.EvKey V.KEsc _))        = M.halt
handle _                                        = pure ()

app :: B.App St e Name
app = B.App
  { B.appDraw         = draw
  , B.appChooseCursor = B.neverShowCursor
  , B.appHandleEvent  = handle
  , B.appStartEvent   = pure ()
  , B.appAttrMap      = const glassAttrMap
  }

-- | Entry point for @hannah-tui view@.
runViewMode :: IO ()
runViewMode = do
  let builder = VCP.mkVty VCfg.defaultConfig
  vty <- builder
  _ <- M.customMain vty builder Nothing app (St sampleFingerprint)
  pure ()

-- | A deterministic sample fingerprint so the view mode is useful even
-- without a real image fed in. Uses a gradient 1024² synthetic frame
-- plus the Coproduct splitter.
sampleFingerprint :: Fingerprint
sampleFingerprint =
  let w = 1024 :: Int
      h = 1024 :: Int
      img = planeGenerate w h $ \x y ->
        Oklab
          (fromIntegral x / fromIntegral (w - 1))
          ((fromIntegral y / fromIntegral (h - 1)) * 0.4 - 0.2)
          ((fromIntegral ((x + y) `mod` 256) / 255.0) * 0.4 - 0.2)
  in extractFingerprint bayer2 CatCoproduct img


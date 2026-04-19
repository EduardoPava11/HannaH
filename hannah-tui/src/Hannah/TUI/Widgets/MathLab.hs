-- | Composed "Math Lab" panel: live geometric + trigonometric readouts
-- for the currently-selected frame and palette parent.
module Hannah.TUI.Widgets.MathLab
  ( mathLab
  , MathSnapshot (..)
  ) where

import Text.Printf (printf)
import qualified Brick as B
import qualified Data.Vector as V
import Linear (V2 (..))

import Hannah.ColorDouble (OklabPalette)
import Hannah.Geom.ChromPlane (PlaneCoord (..))
import Hannah.Geom.Circles (rMax, rMid, rMin)
import Hannah.Geom.GamutPolygon (Gamut (..), gamutAt, gamutVertices)
import Hannah.Geom.Metrics
import Hannah.Oklab

import Hannah.TUI.Panel
import Hannah.TUI.Widgets.FunctionPlot (plotFunction)
import Hannah.TUI.Widgets.MatrixView (labeledMatrix3x3)

-- | Snapshot of everything the math lab needs.
data MathSnapshot = MathSnapshot
  { msT            :: !Double        -- current lightness
  , msGamut        :: !Gamut
  , msPalette      :: !OklabPalette  -- full palette so we can show first entry
  , msParentOklab  :: !Oklab
  , msParentPlane  :: !PlaneCoord
  , msParentLinRGB :: !LinRGB
  }

mathLab :: Int -> Int -> MathSnapshot -> B.Widget n
mathLab _ rows ms =
  let polyVerts = gamutVertices (msGamut ms)
      (pr, pth) = polar (V2 (pcU (msParentPlane ms)) (pcV (msParentPlane ms)))
      thDeg     = toDegrees pth
      rmin = rMin (msGamut ms)
      rmid = rMid (msGamut ms)
      rmax = rMax (msGamut ms)
      area = gamutArea (msGamut ms)
      perim = gamutPerimeter (msGamut ms)
      iso  = gamutCompactness (msGamut ms)
  in B.vBox
       [ panel "Lightness slice" $ B.padLeftRight 1 $ B.vBox
           [ metricRow "t"             (fmt4 (msT ms))
           , metricRow "vertices"      (show (V.length polyVerts))
           , metricRow "polygon kind"
               (if V.length polyVerts == 6 then "hexagon" else "triangle")
           ]
       , panel "Circles of the plane" $ B.padLeftRight 1 $ B.vBox
           [ metricRow "r_min (inscribed)"     (fmt4 rmin)
           , metricRow "r_mid = (min+max)/2"   (fmt4 rmid)
           , metricRow "r_max (circumscribed)" (fmt4 rmax)
           , metricRow "area  (shoelace)"      (fmt4 area)
           , metricRow "perim.               " (fmt4 perim)
           , metricRow "iso 4πA/P² ∈ [0,1]"    (fmt4 iso)
           ]
       , panel "Parent color" $ B.padLeftRight 1 $ B.vBox
           [ metricRow "Oklab L"  (fmtSigned (okL (msParentOklab ms)))
           , metricRow "Oklab a"  (fmtSigned (okA (msParentOklab ms)))
           , metricRow "Oklab b"  (fmtSigned (okB (msParentOklab ms)))
           , metricRow "linear R" (fmt4 (lR (msParentLinRGB ms)))
           , metricRow "linear G" (fmt4 (lG (msParentLinRGB ms)))
           , metricRow "linear B" (fmt4 (lB (msParentLinRGB ms)))
           , metricRow "polar r" (fmt4 pr)
           , metricRow "polar θ (rad)" (fmtSigned pth)
           , metricRow "polar θ (deg)" (fmtSigned thDeg)
           , metricRow "sin θ" (fmtSigned (sin pth))
           , metricRow "cos θ" (fmtSigned (cos pth))
           ]
       , panel "r_mid(t) over [0,1]" $ B.padAll 1 $
           plotFunction (max 20 (rows * 2)) 6 (0.0, 1.0)
                        (\u -> rMid (gamutAt u))
                        (Just (msT ms))
       , panel "Oklab matrices" $ B.padLeftRight 1 $ B.vBox
           [ labeledMatrix3x3 "RGBlin → LMS"
               ["R", "G", "B"] ["L", "M", "S"]
               oklabLinearToLMS
           , B.padTop (B.Pad 1) $
               labeledMatrix3x3 "∛LMS → Lab"
                 ["l'", "m'", "s'"] ["L", "a", "b"]
                 oklabLMSToLab
           ]
       ]
  where
    fmt4 :: Double -> String
    fmt4 = printf "%.4f"
    fmtSigned :: Double -> String
    fmtSigned = printf "%+.4f"

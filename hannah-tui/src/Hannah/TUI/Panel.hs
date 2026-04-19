-- | Composable panels + text helpers that enforce the HannaH design
-- language. All chrome goes through these so the TUI can't drift back
-- into unreadable grey-on-grey.
module Hannah.TUI.Panel
  ( -- * Surfaces
    panel
  , panelAxis
    -- * Typography
  , primary
  , secondary
  , dim
  , accent
  , focus
    -- * Structural bits
  , metricRow
  , axisChip
  , kbdHint
  ) where

import Brick (AttrName, Widget, Padding (..), padLeftRight, padRight,
              str, withAttr, (<+>))
import qualified Brick.Widgets.Border as Br

import Hannah.Geom.CubeSlice (CubeAxis (..), axisShortLabel)
import Hannah.TUI.Theme

-- ---------------------------------------------------------------------
-- Surfaces
-- ---------------------------------------------------------------------

-- | Bordered card with an accent-colored title.
panel :: String -> Widget n -> Widget n
panel title body =
  Br.borderWithLabel (withAttr attrAccent (str (" " <> title <> " "))) body

-- | Same, but the border label uses the axis-identity color so the
-- UI visually tracks the currently-selected axis.
panelAxis :: CubeAxis -> String -> Widget n -> Widget n
panelAxis axis title body =
  Br.borderWithLabel
    (withAttr (axisAttr axis) (str (" " <> title <> " ")))
    body

-- ---------------------------------------------------------------------
-- Typography
-- ---------------------------------------------------------------------

primary, secondary, dim, accent, focus :: String -> Widget n
primary   = withAttr attrPrimary   . str
secondary = withAttr attrSecondary . str
dim       = withAttr attrDim       . str
accent    = withAttr attrAccent    . str
focus     = withAttr attrFocus     . str

-- ---------------------------------------------------------------------
-- Structural
-- ---------------------------------------------------------------------

-- | Two-column key / value row used throughout the stats panels.
metricRow :: String -> String -> Widget n
metricRow key val =
  padRight Max (secondary (" " <> key <> " ")) <+> primary (val <> " ")

-- | Axis "pill" rendered in the axis's own sRGB color; active axis
-- gets inverted focus styling.
axisChip :: CubeAxis -> CubeAxis -> Widget n
axisChip active this =
  let body = " " <> axisShortLabel this <> " "
      tagAttr
        | active == this = attrFocus
        | otherwise      = axisAttr this
  in padLeftRight 1 (withAttr tagAttr (str body))

-- | Single keyboard-hint glyph followed by its description. Accent-
-- colored key, secondary-colored description.
kbdHint :: String -> String -> Widget n
kbdHint keys description =
  withAttr attrAccent (str keys)
    <+> secondary (" " <> description <> "   ")

-- ---------------------------------------------------------------------
-- Internal
-- ---------------------------------------------------------------------

axisAttr :: CubeAxis -> AttrName
axisAttr AxisR        = attrAxisR
axisAttr AxisG        = attrAxisG
axisAttr AxisB        = attrAxisB
axisAttr AxisDiagonal = attrAxisD

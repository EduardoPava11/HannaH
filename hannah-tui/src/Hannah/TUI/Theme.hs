-- | The HannaH design language: sRGB *is* the theme.
--
-- Every chrome color is a named token with a fixed sRGB value. Axis
-- identity is expressed by the **actual** sRGB primary the axis
-- represents. Backgrounds are warm deep black; text is bright white;
-- no more unreadable grey-on-grey.
--
-- The same tokens are mirrored one-for-one in
-- @HannaH/HannaH/Design/Tokens.swift@ so the iOS app renders with
-- identical colors.
module Hannah.TUI.Theme
  ( -- * Tokens
    tokenSurface
  , tokenSurfaceHi
  , tokenFgPrimary
  , tokenFgSecondary
  , tokenDim
  , tokenAxisR
  , tokenAxisG
  , tokenAxisB
  , tokenAxisD
  , tokenAccent
  , tokenFocus
    -- * Axis mapping
  , axisColor
    -- * AttrNames
  , attrPrimary
  , attrSecondary
  , attrDim
  , attrAccent
  , attrFocus
  , attrAxisR
  , attrAxisG
  , attrAxisB
  , attrAxisD
  , attrCardBg
    -- * Map
  , glassAttrMap
  ) where

import Brick.AttrMap
import Brick.Util (on, fg)
import Graphics.Vty (Attr, Color, defAttr, rgbColor, withStyle, bold)
import qualified Graphics.Vty as V

import Hannah.Geom.CubeSlice (CubeAxis (..))

-- ---------------------------------------------------------------------
-- Tokens  (keep in byte-for-byte sync with Tokens.swift)
-- ---------------------------------------------------------------------

-- Surface scale: progressively lighter "glass" tiers.
tokenSurface, tokenSurfaceHi :: Color
tokenSurface   = rgbColor (17 :: Int) 17  21
tokenSurfaceHi = rgbColor (29 :: Int) 29  34

-- Text scale: high-contrast primary, softer secondary, dim for chrome.
tokenFgPrimary, tokenFgSecondary, tokenDim :: Color
tokenFgPrimary   = rgbColor (242 :: Int) 242 245
tokenFgSecondary = rgbColor (174 :: Int) 174 184
tokenDim         = rgbColor (116 :: Int) 116 126

-- Axis identity — sRGB primaries, iOS-system hues.
tokenAxisR, tokenAxisG, tokenAxisB, tokenAxisD :: Color
tokenAxisR = rgbColor (255 :: Int)  69  58   -- iOS red
tokenAxisG = rgbColor ( 48 :: Int) 209  88   -- iOS green
tokenAxisB = rgbColor ( 10 :: Int) 132 255   -- iOS blue
tokenAxisD = rgbColor (191 :: Int)  90 242   -- iOS purple (Diagonal / chroma)

-- Accent (selection, progress, interactive) and focus (high-urgency).
tokenAccent, tokenFocus :: Color
tokenAccent = rgbColor ( 94 :: Int) 206 185  -- HannaH teal
tokenFocus  = rgbColor (255 :: Int) 214  10  -- iOS yellow

-- | Return the axis's own sRGB color. Used to paint borders, chips,
-- and progress fills so the UI's accent tracks the selected axis.
axisColor :: CubeAxis -> Color
axisColor AxisR        = tokenAxisR
axisColor AxisG        = tokenAxisG
axisColor AxisB        = tokenAxisB
axisColor AxisDiagonal = tokenAxisD

-- ---------------------------------------------------------------------
-- AttrNames
-- ---------------------------------------------------------------------

attrPrimary, attrSecondary, attrDim, attrAccent, attrFocus,
  attrAxisR, attrAxisG, attrAxisB, attrAxisD, attrCardBg :: AttrName
attrPrimary   = attrName "primary"
attrSecondary = attrName "secondary"
attrDim       = attrName "dim"
attrAccent    = attrName "accent"
attrFocus     = attrName "focus"
attrAxisR     = attrName "axisR"
attrAxisG     = attrName "axisG"
attrAxisB     = attrName "axisB"
attrAxisD     = attrName "axisD"
attrCardBg    = attrName "cardBg"

-- ---------------------------------------------------------------------
-- AttrMap
-- ---------------------------------------------------------------------

glassAttrMap :: AttrMap
glassAttrMap = attrMap baseAttr
  [ (attrPrimary,   tokenFgPrimary   `on` tokenSurface)
  , (attrSecondary, tokenFgSecondary `on` tokenSurface)
  , (attrDim,       tokenDim         `on` tokenSurface)
  , (attrAccent,    (tokenAccent     `on` tokenSurface) `withStyle` bold)
  , (attrFocus,     (tokenFocus      `on` tokenSurface) `withStyle` bold)
  , (attrAxisR,     tokenAxisR       `on` tokenSurface)
  , (attrAxisG,     tokenAxisG       `on` tokenSurface)
  , (attrAxisB,     tokenAxisB       `on` tokenSurface)
  , (attrAxisD,     tokenAxisD       `on` tokenSurface)
  , (attrCardBg,    fg tokenFgPrimary)
  ]
  where
    baseAttr :: Attr
    baseAttr = V.withBackColor (V.withForeColor defAttr tokenFgPrimary)
                               tokenSurface

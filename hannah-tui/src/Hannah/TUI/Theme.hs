-- | Apple-Glass-inspired theme for the HannaH TUI.
--
-- Terminals can't do true translucency, but we approximate the iOS 26
-- Liquid Glass aesthetic with: near-black background, subtle surface
-- tint, off-white text, and one accent color for interactive elements.
-- All colors are emitted as 24-bit truecolor so this expects a modern
-- terminal (the minimum HannaH targets anyway).
module Hannah.TUI.Theme
  ( Glass (..)
  , glass
  , glassAttrMap
  , attrChrome
  , attrAccent
  , attrDim
  , attrSurface
  ) where

import Brick.AttrMap
import Brick.Util (on)
import Graphics.Vty (Attr, Color, defAttr, rgbColor, withStyle, bold)
import qualified Graphics.Vty as V

data Glass = Glass
  { glassBg      :: !Color   -- canvas
  , glassSurface :: !Color   -- card fill
  , glassFg      :: !Color   -- primary text
  , glassAccent  :: !Color   -- selection / CTA
  , glassDim     :: !Color   -- chrome / secondary text
  }

-- | Fixed, opinionated palette. No configuration knobs yet.
glass :: Glass
glass = Glass
  { glassBg      = rgbColor ( 10 :: Int) 10 12
  , glassSurface = rgbColor ( 26 :: Int) 26 30
  , glassFg      = rgbColor (232 :: Int) 232 236
  , glassAccent  = rgbColor ( 94 :: Int) 206 185    -- muted iOS teal
  , glassDim     = rgbColor ( 90 :: Int) 90 96
  }

attrChrome, attrAccent, attrDim, attrSurface :: AttrName
attrChrome  = attrName "chrome"
attrAccent  = attrName "accent"
attrDim     = attrName "dim"
attrSurface = attrName "surface"

-- | Brick attrMap for the TUI. Keep this small; per-pixel image colors
-- are applied directly to vty's Image, bypassing the attrMap.
glassAttrMap :: AttrMap
glassAttrMap = attrMap baseAttr
  [ (attrChrome,   glassFg glass `on` glassBg glass)
  , (attrAccent,   (glassAccent glass `on` glassBg glass) `withStyle` bold)
  , (attrDim,      glassDim glass `on` glassBg glass)
  , (attrSurface,  glassFg glass `on` glassSurface glass)
  ]
  where
    baseAttr :: Attr
    baseAttr = V.withForeColor (V.withBackColor defAttr (glassBg glass))
                                (glassFg glass)

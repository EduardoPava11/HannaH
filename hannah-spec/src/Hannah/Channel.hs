{-# LANGUAGE FlexibleInstances  #-}
{-# LANGUAGE TypeSynonymInstances #-}
-- | R · G · B · T channel algebra.
--
-- Every type that participates in the HannaH palette journey must be
-- able to answer two questions:
--
-- 1. "Which point in linear sRGB do I name?" — 'SRGBRepresentable'.
-- 2. "Do I carry a time coordinate alongside colour?" — 'RGBTRepresentable'.
--
-- The type classes formalise the informal invariant that the spec's
-- algebraic types ('LinRGB', 'Oklab', 'SRGB8', @V3 Double@, @V4 Double@,
-- @T4D Double@) all represent the same underlying sRGB-plus-time
-- space and can round-trip between each other without losing colour
-- identity (up to gamma quantisation and Oklab precision).
--
-- Round-trip laws live in "Hannah.Laws.Channel" ('Ch1' … 'Ch4').
-- See @docs/harmonic-journey-paths.md@ for how the classes tie
-- R · G · B · T into the three pipeline paths.
module Hannah.Channel
  ( -- * Channel identifiers
    Channel (..)
    -- * Colour round-trip
  , SRGBRepresentable (..)
    -- * Colour + time
  , RGBTRepresentable (..)
    -- * Convenience
  , toOklab
  , fromOklab
  , channelOf
  ) where

import Linear (V3 (..), V4 (..))

import Hannah.Oklab
import Hannah.Tesseract (T4D (..))

-- | Opaque enumeration of the four HannaH channels. Useful as a tag
-- on axis pickers, widget selectors, and law generators.
data Channel = R | G | B | T
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Types that can name a point in linear-light sRGB. The law is
-- @'fromLinearRGB' . 'toLinearRGB' = id@ up to clamping and numerical
-- precision inside the unit cube (see 'Ch1'/'Ch2').
class SRGBRepresentable a where
  toLinearRGB   :: a -> LinRGB
  fromLinearRGB :: LinRGB -> a

-- | Types that additionally carry a time coordinate (the T in RGBT).
-- The colour channels and the time channel are independent: 'setTime'
-- must not perturb what 'toLinearRGB' would have returned.
class SRGBRepresentable a => RGBTRepresentable a where
  timeOf  :: a -> Double
  setTime :: Double -> a -> a

-- | Shortcut: project to 'Oklab' via linear sRGB.
toOklab :: SRGBRepresentable a => a -> Oklab
toOklab = linearToOklab . toLinearRGB

-- | Shortcut: build from 'Oklab' via linear sRGB.
fromOklab :: SRGBRepresentable a => Oklab -> a
fromOklab = fromLinearRGB . oklabToLinear

-- | Pick a channel value from an 'RGBTRepresentable'. For R\/G\/B the
-- read goes through linear sRGB; for T it uses 'timeOf'.
channelOf :: RGBTRepresentable a => Channel -> a -> Double
channelOf ch x = case ch of
  R -> let LinRGB r _ _ = toLinearRGB x in r
  G -> let LinRGB _ g _ = toLinearRGB x in g
  B -> let LinRGB _ _ b = toLinearRGB x in b
  T -> timeOf x

------------------------------------------------------------------------
-- Instances
------------------------------------------------------------------------

instance SRGBRepresentable LinRGB where
  toLinearRGB   = id
  fromLinearRGB = id

instance SRGBRepresentable SRGB8 where
  toLinearRGB   = srgb8ToLinear
  fromLinearRGB = linearToSrgb8

instance SRGBRepresentable Oklab where
  toLinearRGB   = oklabToLinear
  fromLinearRGB = linearToOklab

instance SRGBRepresentable (V3 Double) where
  toLinearRGB   (V3 r g b) = LinRGB r g b
  fromLinearRGB (LinRGB r g b) = V3 r g b

-- | @V4@'s @w@ component is treated as the time coordinate.
instance SRGBRepresentable (V4 Double) where
  toLinearRGB   (V4 r g b _) = LinRGB r g b
  fromLinearRGB (LinRGB r g b) = V4 r g b 0

instance RGBTRepresentable (V4 Double) where
  timeOf  (V4 _ _ _ t) = t
  setTime t' (V4 r g b _) = V4 r g b t'

instance SRGBRepresentable (T4D Double) where
  toLinearRGB   (T4D r g b _) = LinRGB r g b
  fromLinearRGB (LinRGB r g b) = T4D r g b 0

instance RGBTRepresentable (T4D Double) where
  timeOf  (T4D _ _ _ t) = t
  setTime t' (T4D r g b _) = T4D r g b t'

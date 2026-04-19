-- | Named durations + easing for every animation the HannaH TUI and
-- iOS app share. Hand-edited; every change lands in this file and the
-- matching @HannaH/HannaH/Design/Animation/Catalog.swift@.
module Hannah.Animation.Catalog
  ( cascadeStep
  , cascadeStepEase
  , frameTween
  , frameTweenEase
  , antipodePulse
  , antipodePulseEase
  , cursorSlide
  , cursorSlideEase
  , fourFrameCascadeTotal
  , cascadeLevels
  ) where

import Hannah.Animation.Ease

-- | One doubling step of the cascade (2 → 4, 4 → 8, …). Seconds.
cascadeStep :: Double
cascadeStep = 0.180

cascadeStepEase :: Ease
cascadeStepEase = EaseOutCubic

-- | The lightness-tween when the user scrubs to a new frame. Seconds.
frameTween :: Double
frameTween = 0.260

frameTweenEase :: Ease
frameTweenEase = EaseInOutCubic

-- | Period of the antipode-dot pulse (opacity sine). Seconds.
antipodePulse :: Double
antipodePulse = 0.900

antipodePulseEase :: Ease
antipodePulseEase = Sine

-- | How long the @r_mid(t)@ function-plot cursor slides between t
-- values. Seconds.
cursorSlide :: Double
cursorSlide = 0.200

cursorSlideEase :: Ease
cursorSlideEase = EaseOutCubic

-- | Cascade levels: the pyramid doubles 6 times (2 → 4 → 8 → 16 → 32 → 64).
cascadeLevels :: Int
cascadeLevels = 6

-- | Total duration of one Studio-mode cycle: 4 frames, each with 6
-- cascade steps, plus a short aggregate stage at the end.
fourFrameCascadeTotal :: Double
fourFrameCascadeTotal =
  fromIntegral (4 * cascadeLevels) * cascadeStep   -- 4 × 6 × 0.180 = 4.32 s
    + 0.600                                         -- spine aggregate tail

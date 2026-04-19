-- | Easing curves shared between the Haskell TUI and the SwiftUI iOS
-- app. Every curve is a pure function @[0,1] -> [0,1]@ with
-- @ease 0 = 0@ and @ease 1 = 1@.
--
-- The same enum is mirrored in @HannaH/HannaH/Design/Animation/Ease.swift@;
-- any change to a curve's shape must land in both files in the same
-- commit.
module Hannah.Animation.Ease
  ( Ease (..)
  , applyEase
  , easeAll
  ) where

data Ease
  = Linear
  | EaseOutCubic
  | EaseInOutCubic
  | Sine
  deriving (Eq, Show, Enum, Bounded)

-- | Apply an easing curve. Input and output are clamped to @[0, 1]@.
applyEase :: Ease -> Double -> Double
applyEase e t =
  let tt = max 0 (min 1 t)
  in case e of
       Linear         -> tt
       EaseOutCubic   -> 1 - (1 - tt) ** 3
       EaseInOutCubic
         | tt < 0.5  -> 4 * tt * tt * tt
         | otherwise -> 1 - ((-2 * tt + 2) ** 3) / 2
       Sine           -> 0.5 - 0.5 * cos (pi * tt)

-- | The canonical enumeration, used in laws.
easeAll :: [Ease]
easeAll = [minBound .. maxBound]

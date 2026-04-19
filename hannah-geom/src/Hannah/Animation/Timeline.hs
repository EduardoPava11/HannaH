-- | A tiny, programmable animation model.
--
-- A 'Timeline' is a duration, an easing curve, and a sampler that maps
-- an already-eased parameter @t \\in [0, 1]@ to whatever value is being
-- animated (a color, a pair of coordinates, a whole palette). Timelines
-- compose in parallel ('compose') and in sequence ('sequential').
--
-- This is the single source of truth for *what* animates. Renderers
-- (Brick / SwiftUI / Metal) decide *how* often to sample.
module Hannah.Animation.Timeline
  ( Timeline (..)
  , still
  , tween
  , runAt
  , runAtSeconds
  , compose
  , sequential
  , delay
  , loop
  ) where

-- | An animation of @a@ values over @[0, duration]@ seconds.
data Timeline a = Timeline
  { tlDuration :: !Double                -- ^ seconds; ≥ 0
  , tlSample   :: !(Double -> a)         -- ^ consumes eased @t \\in [0,1]@
  }

instance Functor Timeline where
  fmap f tl = tl { tlSample = f . tlSample tl }

-- | A zero-duration timeline that always returns the same value.
still :: a -> Timeline a
still x = Timeline { tlDuration = 0, tlSample = const x }

-- | Linear interpolation (before easing) between two endpoint values of
-- an arbitrary type that supports it via the supplied @lerp@ function.
-- The easing curve is baked into the sampler.
tween
  :: Double                  -- ^ duration in seconds
  -> (Double -> Double)      -- ^ ease, e.g. @applyEase EaseOutCubic@
  -> (Double -> a)           -- ^ produces the value at eased param
  -> Timeline a
tween d easeFn produce = Timeline
  { tlDuration = max 0 d
  , tlSample   = produce . easeFn
  }

-- | Sample a timeline at a raw parameter in @[0, 1]@ (no seconds).
runAt :: Timeline a -> Double -> a
runAt tl t = tlSample tl (max 0 (min 1 t))

-- | Sample a timeline at absolute seconds since its start.
runAtSeconds :: Timeline a -> Double -> a
runAtSeconds tl s
  | tlDuration tl <= 0 = tlSample tl 1
  | otherwise          = runAt tl (s / tlDuration tl)

-- | Parallel composition: the resulting timeline's duration is the
-- longest child; every child is sampled at the same absolute seconds.
compose :: [Timeline a] -> Timeline [a]
compose tls = Timeline
  { tlDuration = if null tls then 0 else maximum (map tlDuration tls)
  , tlSample   = \_ -> map (`runAt` 1) tls  -- endpoint by default
  }

-- | Sequential composition: back-to-back along time.
sequential :: [Timeline a] -> Timeline a
sequential []        = still (error "sequential: empty list")
sequential [tl]      = tl
sequential tls       = Timeline
  { tlDuration = total
  , tlSample   = \t ->
      let s = t * total
      in sampleAt s tls
  }
  where
    total = sum (map tlDuration tls)
    sampleAt _ []        = error "sequential: unreachable"
    sampleAt s (x:rest)
      | s <= tlDuration x || null rest = runAtSeconds x s
      | otherwise                      = sampleAt (s - tlDuration x) rest

-- | Delay a timeline by @d@ seconds: before @d@ the animation returns
-- its start value; after @d + duration@ it returns its end value.
delay :: Double -> Timeline a -> Timeline a
delay d tl = sequential [still (runAt tl 0) `withDur` max 0 d, tl]
  where
    withDur x newDur = x { tlDuration = newDur }

-- | Loop a timeline. Any evaluation of @runAtSeconds looped s@ uses
-- @s `mod` duration@. Duration of the returned value is set to one
-- period so compositional use stays sensible.
loop :: Timeline a -> Timeline a
loop tl
  | tlDuration tl <= 0 = tl
  | otherwise = Timeline
      { tlDuration = tlDuration tl
      , tlSample   = \t ->
          let eased = t - fromIntegral (floor t :: Int)
          in tlSample tl eased
      }

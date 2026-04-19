-- | QuickCheck properties for the animation framework.
module Hannah.Animation.Laws (laws) where

import Test.QuickCheck

import Hannah.Animation.Catalog
import Hannah.Animation.Ease
import Hannah.Animation.FourFrames
import Hannah.Animation.Timeline
import Hannah.Geom.CubeSlice (CubeAxis (..), FrameDesc (..))

laws :: [(String, Property)]
laws =
  [ ("A1: ease 0 = 0 and ease 1 = 1 for every curve",
     property prop_easeEndpoints)
  , ("A2: Sine ease is symmetric at t = 0.5",
     property prop_sineMidpoint)
  , ("A3: Timeline sampled at 0 and 1 returns endpoints",
     property prop_timelineEndpoints)
  , ("A4: compose duration = max of children",
     property prop_composeDuration)
  , ("A5: sequential duration = sum of children",
     property prop_sequentialDuration)
  , ("A6: fourFrameTimeline duration matches catalog",
     property prop_fourFrameDuration)
  ]

prop_easeEndpoints :: Property
prop_easeEndpoints = property $
  all (\e -> approxEq 0 (applyEase e 0)
          && approxEq 1 (applyEase e 1))
      easeAll

prop_sineMidpoint :: Property
prop_sineMidpoint = property $
  approxEq 0.5 (applyEase Sine 0.5)

prop_timelineEndpoints :: Property
prop_timelineEndpoints =
  forAll (choose (0.1, 2.0)) $ \d ->
    let tl = tween d (applyEase Linear) (\t -> t :: Double)
    in approxEq 0 (runAt tl 0) && approxEq 1 (runAt tl 1)

prop_composeDuration :: Property
prop_composeDuration =
  forAll (choose (0.0, 2.0)) $ \a ->
  forAll (choose (0.0, 2.0)) $ \b ->
    let x = tween a (applyEase Linear) id
        y = tween b (applyEase Linear) id
    in approxEq (max a b) (tlDuration (compose [x, y]))

prop_sequentialDuration :: Property
prop_sequentialDuration =
  forAll (choose (0.0, 2.0)) $ \a ->
  forAll (choose (0.0, 2.0)) $ \b ->
    let x = tween a (applyEase Linear) id
        y = tween b (applyEase Linear) id
    in approxEq (a + b) (tlDuration (sequential [x, y]))

prop_fourFrameDuration :: Property
prop_fourFrameDuration = property $
  let input = FourFrameInput
        { ffFrames =
            ( FrameDesc AxisDiagonal 0.30
            , FrameDesc AxisDiagonal 0.40
            , FrameDesc AxisDiagonal 0.55
            , FrameDesc AxisDiagonal 0.70
            )
        , ffSnapRadius = 0.05
        }
      tl = mkFourFrameTimeline input
  in approxEq fourFrameCascadeTotal (tlDuration tl)

approxEq :: Double -> Double -> Bool
approxEq a b = abs (a - b) < 1e-9

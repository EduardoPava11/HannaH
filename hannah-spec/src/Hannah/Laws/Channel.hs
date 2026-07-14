-- | Laws for "Hannah.Channel": every sRGB-representable type
-- round-trips through linear sRGB without colour loss; every
-- RGBT-representable type additionally round-trips the time
-- coordinate independently of the colour.
module Hannah.Laws.Channel (laws) where

import Test.QuickCheck
import Linear (V3 (..), V4 (..))

import Hannah.Channel
import Hannah.Oklab
import Hannah.Tesseract (T4D (..))

laws :: [(String, Property)]
laws =
  [ ("Ch1: LinRGB round-trips exactly",
     property prop_linRGBRoundtrip)
  , ("Ch2: Oklab round-trips within 1e-6",
     property prop_oklabRoundtrip)
  , ("Ch3: V3 / V4 / T4D round-trip exactly (colour channels only)",
     property prop_vectorRoundtrips)
  , ("Ch4: setTime / timeOf round-trip for V4 and T4D",
     property prop_timeRoundtrip)
  , ("Ch5: channelOf T = timeOf (agrees for V4 and T4D)",
     property prop_channelOfTime)
  ]

-- Keep samples strictly inside the unit cube to avoid sRGB encoding
-- clamping at the round-trip boundary.
genUnit :: Gen Double
genUnit = choose (0.01, 0.99)

genLin :: Gen LinRGB
genLin = LinRGB <$> genUnit <*> genUnit <*> genUnit

close :: Double -> Double -> Bool
close a b = abs (a - b) < 1e-9

linClose :: LinRGB -> LinRGB -> Bool
linClose (LinRGB r1 g1 b1) (LinRGB r2 g2 b2) =
  close r1 r2 && close g1 g2 && close b1 b2

prop_linRGBRoundtrip :: Property
prop_linRGBRoundtrip = forAll genLin $ \c ->
  linClose c (toLinearRGB (fromLinearRGB c :: LinRGB))

prop_oklabRoundtrip :: Property
prop_oklabRoundtrip = forAll genLin $ \c ->
  let o = fromLinearRGB c :: Oklab
      LinRGB r1 g1 b1 = c
      LinRGB r2 g2 b2 = toLinearRGB o
  in abs (r1 - r2) < 1e-6
  && abs (g1 - g2) < 1e-6
  && abs (b1 - b2) < 1e-6

prop_vectorRoundtrips :: Property
prop_vectorRoundtrips = forAll genLin $ \c ->
  let v3 = fromLinearRGB c :: V3 Double
      v4 = fromLinearRGB c :: V4 Double
      t4 = fromLinearRGB c :: T4D Double
  in linClose c (toLinearRGB v3)
  && linClose c (toLinearRGB v4)
  && linClose c (toLinearRGB t4)

prop_timeRoundtrip :: Property
prop_timeRoundtrip =
  forAll genLin $ \c ->
  forAll genUnit $ \t ->
    let v4 = setTime t (fromLinearRGB c :: V4 Double)
        t4 = setTime t (fromLinearRGB c :: T4D Double)
    in close (timeOf v4) t
    && close (timeOf t4) t
    -- Setting time must not perturb colour:
    && linClose c (toLinearRGB v4)
    && linClose c (toLinearRGB t4)

prop_channelOfTime :: Property
prop_channelOfTime =
  forAll genLin $ \c ->
  forAll genUnit $ \t ->
    let v4 = setTime t (fromLinearRGB c :: V4 Double)
        t4 = setTime t (fromLinearRGB c :: T4D Double)
    in close (channelOf T v4) (timeOf v4)
    && close (channelOf T t4) (timeOf t4)

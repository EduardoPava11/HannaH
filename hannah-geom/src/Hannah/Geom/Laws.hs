-- | QuickCheck laws for the chrominance-plane geometry.
module Hannah.Geom.Laws (laws) where

import Test.QuickCheck
import qualified Data.Vector as V
import Linear

import Hannah.ColorDouble
import Hannah.Geom.Antipode
import Hannah.Geom.ChromPlane
import Hannah.Geom.Circles
import Hannah.Geom.GamutPolygon
import Hannah.Geom.MidCircleCascade
import Hannah.Oklab

laws :: [(String, Property)]
laws =
  [ ("G1: rMin <= rMid <= rMax",
     property prop_circleOrdering)
  , ("G2: midCircleSamples land on rMid",
     property prop_samplesOnMid)
  , ("G3: antipodes are 2*rMid apart",
     property prop_antipodeSeparation)
  , ("G4: one split doubles palette size",
     withMaxSuccess 10 prop_splitDoubles)
  , ("G5: snapRadius = 0 gives pure antipodal placement",
     withMaxSuccess 10 prop_snapZeroIsAntipodal)
  , ("ChromPlane: project then unproject is identity (in-gamut)",
     property prop_projectUnproject)
  , ("Gamut hexagon for 1/3 < t < 2/3 has 6 vertices",
     property prop_hexagonVertexCount)
  ]

-- | Keep the test lightness strictly inside (0,1) so the gamut is
-- non-degenerate.
genT :: Gen Double
genT = choose (0.05, 0.95)

genRGB :: Gen (V3 Double)
genRGB = V3 <$> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

prop_circleOrdering :: Property
prop_circleOrdering = forAll genT $ \t ->
  let g   = gamutAt t
      rn  = rMin g
      rx  = rMax g
      rm  = rMid g
  in rn <= rm + 1e-9 && rm <= rx + 1e-9

prop_samplesOnMid :: Property
prop_samplesOnMid = forAll genT $ \t ->
  let g   = gamutAt t
      rm  = rMid g
      pts = midCircleSamples 12 g
  in V.all (\p -> abs (norm p - rm) < 1e-9) pts

prop_antipodeSeparation :: Property
prop_antipodeSeparation =
  forAll genT $ \t ->
  forAll (choose (-0.2, 0.2)) $ \u ->
  forAll (choose (-0.2, 0.2)) $ \v ->
  let pc = PlaneCoord t u v
      (a, b) = antipodePair pc
      sep = sqrt ((pcU a - pcU b)^(2 :: Int) + (pcV a - pcV b)^(2 :: Int))
      rm  = rMid (gamutAt t)
  in abs (sep - 2 * rm) < 1e-9

-- Build a tiny synthetic (palette, reference) pair.
genPalAndRef :: Gen (OklabPalette, Plane Oklab)
genPalAndRef = do
  n <- elements [2, 4, 8]
  pal <- V.fromList <$> vectorOf n (Oklab <$> choose (0.2, 0.8)
                                          <*> choose (-0.2, 0.2)
                                          <*> choose (-0.2, 0.2))
  w <- choose (4, 6)
  h <- choose (4, 6)
  pts <- V.fromList <$> vectorOf (w * h)
           (Oklab <$> choose (0.2, 0.8)
                  <*> choose (-0.2, 0.2)
                  <*> choose (-0.2, 0.2))
  pure (pal, Plane w h pts)

prop_splitDoubles :: Property
prop_splitDoubles = forAll genPalAndRef $ \(pal, ref) ->
  let (newPal, _) = double (MidCircleHistSplit 0.05) pal ref
  in V.length newPal == 2 * V.length pal

prop_snapZeroIsAntipodal :: Property
prop_snapZeroIsAntipodal = forAll genPalAndRef $ \(pal, ref) ->
  let (withHist, _) = double (MidCircleHistSplit 0) pal ref
      -- With snap=0 each bucket's pair must equal antipodePair exactly.
      matches = V.imap check pal
      check k parent =
        let (aPC, bPC) = antipodePair (oklabToPlane parent)
            a = planeToOklab aPC
            b = planeToOklab bPC
            got0 = withHist V.! (2 * k)
            got1 = withHist V.! (2 * k + 1)
        in oklabClose a got0 && oklabClose b got1
  in V.and matches

oklabClose :: Oklab -> Oklab -> Bool
oklabClose (Oklab l1 a1 b1) (Oklab l2 a2 b2) =
  abs (l1 - l2) < 1e-9 && abs (a1 - a2) < 1e-9 && abs (b1 - b2) < 1e-9

prop_projectUnproject :: Property
prop_projectUnproject = forAll genRGB $ \p ->
  let pc = projectRGB p
      V3 r g b = unprojectRGB pc
      V3 x y z = p
  in abs (r - x) < 1e-9 && abs (g - y) < 1e-9 && abs (b - z) < 1e-9

prop_hexagonVertexCount :: Property
prop_hexagonVertexCount = forAll (choose (0.35, 0.65)) $ \t ->
  V.length (gamutVertices (gamutAt t)) == 6

-- | QuickCheck laws for the chrominance-plane geometry.
module Hannah.Geom.Laws (laws) where

import Test.QuickCheck
import qualified Data.Vector as V
import Linear

import Hannah.ColorDouble
import Hannah.Geom.Antipode
import Hannah.Geom.ChromPlane
import Hannah.Geom.Circles
import Hannah.Geom.CubeSlice
import Hannah.Geom.Frames64
import Hannah.Geom.GamutPolygon
import Hannah.Geom.Harmonic
import Hannah.Geom.Metrics
import Hannah.Geom.MidCircleCascade
import Hannah.Oklab
import Linear (V2 (..))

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
  , ("G6: frames64 always has length 64",
     property prop_frames64Length)
  , ("G7: framePositions strictly monotonic in (0, 1)",
     property prop_framePositionsMonotonic)
  , ("G8: renderSlice (R/G/B axes) produces a square plane",
     withMaxSuccess 10 prop_renderSliceSquare)
  , ("M1: gamutArea > 0 for non-degenerate gamuts",
     property prop_areaPositive)
  , ("M2: isoperimetric compactness ≤ 1",
     property prop_compactnessBounded)
  , ("M3: polar round-trip identity",
     property prop_polarRoundtrip)
  , ("M4: toDegrees · toRadians = id",
     property prop_degRadRoundtrip)
  , ("H1: Walsh–Hadamard Parseval (unnormalized)",
     withMaxSuccess 25 prop_walshParseval)
  , ("H2: Walsh involution = N * identity",
     withMaxSuccess 25 prop_walshInvolution)
  , ("H3: Haar inverse round-trips",
     withMaxSuccess 25 prop_haarRoundtrip)
  , ("H4: SymmetricSplit split/collapse round-trip",
     property prop_symmetricSplitCollapse)
  , ("H5: antipodePair = splitChildren . antipodeAsSplit (in RGB)",
     property prop_antipodeSubsumes)
  , ("H6: sliceBits/assembleBits round-trip (default layout)",
     property prop_bitsRoundtrip)
  , ("H7: defaultLayout addresses 256 leaves",
     property prop_layoutCardinality)
  , ("H8: shConeEmpty has zero mass / axis / half-angle pi/2",
     property prop_shConeEmpty)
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

prop_frames64Length :: Property
prop_frames64Length = property $
  all (\axis -> V.length (frames64 axis) == frameCount)
      [AxisR, AxisG, AxisB, AxisDiagonal]

prop_framePositionsMonotonic :: Property
prop_framePositionsMonotonic = property $
  let xs = V.toList framePositions
      pairs = zip xs (drop 1 xs)
  in all (\(a, b) -> b > a && a > 0 && b < 1) pairs

prop_renderSliceSquare :: Property
prop_renderSliceSquare =
  forAll (elements [AxisR, AxisG, AxisB]) $ \axis ->
  forAll (choose (0.1, 0.9)) $ \t ->
  forAll (elements [4, 8, 16 :: Int]) $ \side ->
    let p = renderSlice side (FrameDesc axis t)
    in planeW p == side && planeH p == side
       && V.length (planeData p) == side * side

prop_areaPositive :: Property
prop_areaPositive = forAll (choose (0.1, 0.9)) $ \t ->
  gamutArea (gamutAt t) > 0

prop_compactnessBounded :: Property
prop_compactnessBounded = forAll (choose (0.1, 0.9)) $ \t ->
  let c = gamutCompactness (gamutAt t)
  in c >= 0 && c <= 1 + 1e-9

prop_polarRoundtrip :: Property
prop_polarRoundtrip =
  forAll (choose (-0.4, 0.4)) $ \u ->
  forAll (choose (-0.4, 0.4)) $ \v ->
  let V2 u' v' = fromPolar (polar (V2 u v))
  in abs (u - u') < 1e-12 && abs (v - v') < 1e-12

prop_degRadRoundtrip :: Property
prop_degRadRoundtrip = forAll (choose (-360, 360)) $ \d ->
  abs (d - toDegrees (toRadians d)) < 1e-12

-- --- Harmonic laws -----------------------------------------------------

genPow2 :: Gen Int
genPow2 = (2 ^) <$> choose (1 :: Int, 4)

genSignalV3 :: Int -> Gen (V.Vector (V3 Double))
genSignalV3 n = V.fromList <$> vectorOf n
  (V3 <$> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1))

v3close :: Double -> V3 Double -> V3 Double -> Bool
v3close eps (V3 a1 a2 a3) (V3 b1 b2 b3) =
  abs (a1 - b1) < eps && abs (a2 - b2) < eps && abs (a3 - b3) < eps

sqNormV3 :: V3 Double -> Double
sqNormV3 (V3 a b c) = a*a + b*b + c*c

prop_walshParseval :: Property
prop_walshParseval = forAll genPow2 $ \n -> forAll (genSignalV3 n) $ \v ->
  let WalshCoeffs w = walshForward v
      lhs = V.sum (V.map sqNormV3 w)
      rhs = fromIntegral n * V.sum (V.map sqNormV3 v)
  in abs (lhs - rhs) < 1e-6 * (1 + abs rhs)

prop_walshInvolution :: Property
prop_walshInvolution = forAll genPow2 $ \n -> forAll (genSignalV3 n) $ \v ->
  let v'        = walshInverse (walshForward v)
      nd        = fromIntegral n :: Double
      expected  = V.map (fmap (nd *)) v
  in V.and (V.zipWith (v3close 1e-9) v' expected)

prop_haarRoundtrip :: Property
prop_haarRoundtrip = forAll genPow2 $ \n -> forAll (genSignalV3 n) $ \v ->
  let v' = haarInverse (haarForward v)
  in V.and (V.zipWith (v3close 1e-9) v' v)

prop_symmetricSplitCollapse :: Property
prop_symmetricSplitCollapse =
  forAll genRGB $ \c -> forAll genRGB $ \d ->
    let ss    = SymmetricSplit c d :: SymmetricSplit (V3 Double)
        kids  = splitChildren ss
        ss'   = collapseChildren kids
    in v3close 1e-12 (ssCenter ss') (ssCenter ss)
    && v3close 1e-12 (ssDetail ss') (ssDetail ss)

prop_antipodeSubsumes :: Property
prop_antipodeSubsumes =
  forAll (choose (0.05, 0.95)) $ \t ->
  forAll (choose (-0.2, 0.2)) $ \uu ->
  forAll (choose (-0.2, 0.2)) $ \vv ->
    let pc         = PlaneCoord t uu vv
        (aPC, bPC) = antipodePair pc
        (aR,  bR)  = splitChildren (antipodeAsSplit pc)
    in v3close 1e-9 aR (unprojectRGB aPC)
    && v3close 1e-9 bR (unprojectRGB bPC)

prop_bitsRoundtrip :: Property
prop_bitsRoundtrip =
  forAll (choose (0 :: Int, 255)) $ \c ->
    let l  = defaultLayout
        dc = DyadicCode c
    in assembleBits l (sliceBits l dc) == dc

prop_layoutCardinality :: Property
prop_layoutCardinality =
  property (layoutCardinality defaultLayout == 256)

prop_shConeEmpty :: Property
prop_shConeEmpty = forAll (elements [White, Black]) $ \o ->
  let c = shConeEmpty o
  in shBand0 c == 0
  && shWeight c == 0
  && v3close 1e-12 (shConeAxis c) (V3 0 0 0)
  && abs (shConeHalfAngle c - pi / 2) < 1e-12

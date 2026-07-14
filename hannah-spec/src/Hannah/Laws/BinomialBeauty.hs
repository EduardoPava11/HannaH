-- | Laws for the binomial-beauty aesthetic scoring.
--
-- Rewritten on 2026-04-21 to drive the scorers with synthetic count
-- vectors directly (the former fingerprint pipeline was deleted).
module Hannah.Laws.BinomialBeauty (laws) where

import Test.QuickCheck
import qualified Data.Vector as V

import Hannah.BinomialBeauty
import Hannah.BinomialEMD
import Hannah.BirkhoffBinomial

laws :: [(String, Property)]
laws =
  [ ("dyadicShape n is palindromic (Bi1)",
     property prop_shapePalindromic)
  , ("dyadicShape n has length 2*(n+2) (Bi1')",
     property prop_shapeLength)
  , ("modelPMF sums to 1 for FingerprintBinomial (Bi3)",
     property prop_fingerprintPmfNormalized)
  , ("modelPMF sums to 1 for DyadicBell (Bi3)",
     property prop_dyadicPmfNormalized)
  , ("emd1D is non-negative and zero at equals (Bi4)",
     withMaxSuccess 50 prop_emdMetric)
  , ("emd1D is symmetric (Bi4')",
     withMaxSuccess 50 prop_emdSymmetric)
  , ("orderScoreFromCounts lies in [0, 1]",
     withMaxSuccess 30 prop_orderInRange)
  , ("complexityBFromCounts lies in [0, 1]",
     withMaxSuccess 30 prop_complexityInRange)
  , ("birkhoffBFromCounts agrees with separate order/complexity",
     withMaxSuccess 30 prop_birkhoffAgreement)
  ]

-- ---------- Generators ---------------------------------------------

genPeak :: Gen Int
genPeak = choose (1, 8)

-- | Palette-color count vector for 64 entries summing to 256.
-- Matches the shape the former 'Fingerprint' path produced.
genCounts64 :: Gen (V.Vector Int)
genCounts64 = do
  raw <- vectorOf 64 (choose (0, 16 :: Int))
  let s = sum raw
  -- Scale to sum 256 (+/- 1 rounding slop).
  let scaled =
        if s == 0
          then replicate 64 4
          else map (\c -> max 0 (round (fromIntegral c * 256.0 / fromIntegral s :: Double)))
                   raw
  pure (V.fromList scaled)

genPmfPair :: Gen (V.Vector Double, V.Vector Double)
genPmfPair = do
  n <- choose (4, 16)
  a <- vectorOf n (choose (0, 1 :: Double))
  b <- vectorOf n (choose (0, 1 :: Double))
  let na = normalize (V.fromList a)
      nb = normalize (V.fromList b)
  pure (na, nb)

-- ---------- Laws ---------------------------------------------------

prop_shapePalindromic :: Property
prop_shapePalindromic = forAll genPeak $ \n ->
  let s = dyadicShape n in V.toList s == reverse (V.toList s)

prop_shapeLength :: Property
prop_shapeLength = forAll genPeak $ \n ->
  V.length (dyadicShape n) == 2 * (n + 2)

prop_fingerprintPmfNormalized :: Property
prop_fingerprintPmfNormalized = property $
  abs (V.sum (modelPMF FingerprintBinomial) - 1) < 1e-9

prop_dyadicPmfNormalized :: Property
prop_dyadicPmfNormalized = forAll genPeak $ \n ->
  abs (V.sum (modelPMF (DyadicBell n)) - 1) < 1e-9

prop_emdMetric :: Property
prop_emdMetric = forAll genPmfPair $ \(p, q) ->
  let d = emd1D p q
  in d >= 0 && emd1D p p < 1e-9

prop_emdSymmetric :: Property
prop_emdSymmetric = forAll genPmfPair $ \(p, q) ->
  abs (emd1D p q - emd1D q p) < 1e-9

prop_orderInRange :: Property
prop_orderInRange = forAll genCounts64 $ \counts ->
  let o = orderScoreFromCounts (DyadicBell 5) counts
  in o >= 0 && o <= 1

prop_complexityInRange :: Property
prop_complexityInRange = forAll genCounts64 $ \counts ->
  let c = complexityBFromCounts counts
  in c >= 0 && c <= 1

prop_birkhoffAgreement :: Property
prop_birkhoffAgreement = forAll genCounts64 $ \counts ->
  let (m, o, c) = birkhoffBFromCounts (DyadicBell 5) counts
      o' = orderBFromCounts (DyadicBell 5) counts
      c' = complexityBFromCounts counts
  in abs (o - o') < 1e-12
  && abs (c - c') < 1e-12
  && abs (m - o / max c 1e-6) < 1e-12

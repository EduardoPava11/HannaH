-- | 1D Earth-Mover (Wasserstein-1) distance between histograms, plus
-- the Birkhoff-order score derived from it.
--
-- Reference: Rubner, Tomasi, Guibas, /A Metric for Distributions with
-- Applications to Image Databases/ (1998). For 1D PMFs of equal
-- length, EMD = sum of absolute differences of CDFs.
--
-- Why EMD over KL: KL explodes whenever an observed bin is 0 but the
-- target places mass there. Our palette-color count histograms
-- regularly have 0 in outer bins. EMD stays finite and respects bin
-- ordering.
--
-- Ingestion is count-vector based (one integer per palette index);
-- the former 'Hannah.Fingerprint' dependency was removed during the
-- 2026-04-21 "align the legacy" cleanup.
module Hannah.BinomialEMD
  ( emd1D
  , maxEmd
  , beautyEMDFromCounts
  , orderScoreFromCounts
  ) where

import qualified Data.Vector as V
import Hannah.BinomialBeauty

-- | Wasserstein-1 distance between two normalized PMFs of equal
-- length. O(n). Both inputs should sum to 1; no normalisation here.
emd1D :: V.Vector Double -> V.Vector Double -> Double
emd1D p q
  | V.length p /= V.length q =
      error "emd1D: length mismatch"
  | otherwise =
      let diffs = V.zipWith (-) p q
          cdfDiff = V.scanl1 (+) diffs
      in V.sum (V.map abs cdfDiff)

-- | Upper bound on @emd1D p q@ when both are PMFs of length @n@.
maxEmd :: Int -> Double
maxEmd n = fromIntegral (max 0 (n - 1))

-- | EMD from a palette-color count vector (one entry per palette
-- index, value = how many pixels land on that entry) to the target
-- model. The observed histogram is the count-of-count histogram,
-- rebinned to the model's bin count.
beautyEMDFromCounts :: BinomialModel m => m -> V.Vector Int -> Double
beautyEMDFromCounts m counts =
  let observed = countHistogram counts
      obsPMF =
        let rebinned = rebinToLength (modelBins m) observed
            s        = V.sum rebinned
        in if s <= 0
             then V.replicate (modelBins m) 0
             else V.map (/ s) rebinned
      tgtPMF = modelPMF m
  in emd1D obsPMF tgtPMF

-- | Birkhoff Order score in @[0, 1]@: @1 - EMD / maxEMD@. Higher
-- means the observed histogram is closer to the target.
orderScoreFromCounts :: BinomialModel m => m -> V.Vector Int -> Double
orderScoreFromCounts m counts =
  let n  = modelBins m
      mx = maxEmd n
  in if mx <= 0
       then 0
       else max 0 (1 - beautyEMDFromCounts m counts / mx)

-- ---------------------------------------------------------------------
-- count-of-count histogram + rebinning (formerly in FingerprintHistogram)
-- ---------------------------------------------------------------------

-- | Bucket palette-color counts into a length-(max+1) "histogram of
-- counts": index @k@ = how many palette entries have exactly @k@
-- pixel mappings.
countHistogram :: V.Vector Int -> V.Vector Int
countHistogram counts
  | V.null counts = V.empty
  | otherwise =
      let mx = V.maximum counts
      in V.accum (+) (V.replicate (mx + 1) 0)
                     [(c, 1) | c <- V.toList counts]

-- | Resample a non-normalised integer histogram to a target length,
-- preserving total mass.
rebinToLength :: Int -> V.Vector Int -> V.Vector Double
rebinToLength n src
  | n <= 0       = V.empty
  | V.null src   = V.replicate n 0
  | V.length src == n = V.map fromIntegral src
  | otherwise =
      let m = V.length src
          s = V.map fromIntegral src
          step i =
            let lo = fromIntegral (i * m)     / fromIntegral n
                hi = fromIntegral ((i + 1) * m) / fromIntegral n
                jl = floor lo :: Int
                jh = min (m - 1) (floor hi :: Int)
            in if jl == jh
                 then (hi - lo) * (s V.! jl)
                 else
                   let first = (fromIntegral (jl + 1) - lo) * (s V.! jl)
                       mid   = if jh > jl + 1
                                 then V.sum (V.slice (jl + 1) (jh - jl - 1) s)
                                 else 0
                       last_ = (hi - fromIntegral jh) * (s V.! jh)
                   in first + mid + last_
      in V.generate n step

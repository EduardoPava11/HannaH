-- | Birkhoff aesthetic measure @M = O / C@, with Order redefined as
-- /closeness to a dyadic-bell target/ (not /distance from uniform/).
-- Complexity stays as normalised Shannon entropy (Rigau, Feixas,
-- Sbert 2007).
--
-- Inputs are raw palette-color count vectors -- one integer per
-- palette index, value = how many pixels mapped to that index. This
-- replaces the former 'Hannah.Fingerprint'-based interface (dropped
-- 2026-04-21 during the "align the legacy" cleanup).
module Hannah.BirkhoffBinomial
  ( orderBFromCounts
  , complexityBFromCounts
  , birkhoffBFromCounts
  , shannonEntropyNorm
  ) where

import qualified Data.Vector as V

import Hannah.BinomialBeauty
import Hannah.BinomialEMD (orderScoreFromCounts)

-- | Order: closeness to the chosen 'BinomialModel' target. In @[0, 1]@.
orderBFromCounts :: BinomialModel m => m -> V.Vector Int -> Double
orderBFromCounts = orderScoreFromCounts

-- | Complexity: normalised Shannon entropy of the palette-color
-- distribution, in @[0, 1]@. High when all palette entries are used
-- evenly.
complexityBFromCounts :: V.Vector Int -> Double
complexityBFromCounts counts =
  let total = fromIntegral (V.sum counts) :: Double
      n     = V.length counts
      logN  = log (fromIntegral n)
  in if total <= 0 || logN <= 0
       then 0
       else shannonEntropyNorm counts / logN

-- | Shannon entropy of an integer histogram, in nats (not
-- normalised). Zero bins contribute zero.
shannonEntropyNorm :: V.Vector Int -> Double
shannonEntropyNorm h =
  let total = fromIntegral (V.sum h) :: Double
  in if total <= 0
       then 0
       else V.sum $ V.map
              (\c -> let p = fromIntegral c / total
                     in if p <= 0 then 0 else negate (p * log p))
              h

-- | Birkhoff on a binomial target: returns @(M, O, C)@. M = O / max(C, eps).
--
-- A count vector with a bell-shaped distribution and reasonable
-- entropy lands at high M. A flat / random vector has high C and
-- low O, so M stays low. A single-color vector has high O (point
-- mass trivially matches) but near-zero C, so M is numerically
-- large -- callers can cap or regularise.
birkhoffBFromCounts
  :: BinomialModel m => m -> V.Vector Int -> (Double, Double, Double)
birkhoffBFromCounts m counts =
  let o  = orderBFromCounts m counts
      c  = complexityBFromCounts counts
      m' = o / max c 1e-6
  in (m', o, c)

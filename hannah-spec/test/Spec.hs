module Main (main) where

import Test.QuickCheck
import System.Exit (exitFailure, exitSuccess)
import Control.Monad (foldM)

import qualified Hannah.Laws.Physics      as LPhys
import qualified Hannah.Laws.Noise        as LNoise
import qualified Hannah.Laws.Uncertainty  as LUnc
import qualified Hannah.Laws.Bayer        as LBay
import qualified Hannah.Laws.Tesseract    as LTes
import qualified Hannah.Laws.Pyramid      as LPyr
import qualified Hannah.Laws.Palette      as LPal
import qualified Hannah.Laws.Pipeline     as LPip
import qualified Hannah.Laws.Calibration  as LCal
import qualified Hannah.Laws.Oklab        as LOk
import qualified Hannah.Laws.PaletteTesseract as LPT
import qualified Hannah.Laws.PaletteScheme as LPSch
import qualified Hannah.Laws.Channel as LCh
import qualified Hannah.Laws.BinomialBeauty as LBB
import qualified Hannah.Laws.BayerIndependence    as LBI
import qualified Hannah.Laws.CalibrationInvariance as LCI
import qualified Hannah.Laws.CertaintyMonotone    as LCM
import qualified Hannah.Laws.FrameInference       as LFI
import qualified Hannah.Laws.PaletteSelector      as LPS

allLaws :: [(String, [(String, Property)])]
allLaws =
  [ ("Physics",         LPhys.laws)
  , ("Noise",           LNoise.laws)
  , ("Uncertainty",     LUnc.laws)
  , ("Bayer",           LBay.laws)
  , ("Tesseract",       LTes.laws)
  , ("Pyramid",         LPyr.laws)
  , ("Palette",         LPal.laws)
  , ("Pipeline",        LPip.laws)
  , ("Calibration",     LCal.laws)
  , ("Oklab",           LOk.laws)
  , ("PaletteTesseract", LPT.laws)
  , ("PaletteScheme",   LPSch.laws)
  , ("Channel",         LCh.laws)
  , ("BinomialBeauty",  LBB.laws)
  , ("BayerIndependence",    LBI.laws)
  , ("CalibrationInvariance", LCI.laws)
  , ("CertaintyMonotone",    LCM.laws)
  , ("FrameInference",       LFI.laws)
  , ("PaletteSelector",      LPS.laws)
  ]

runOne :: String -> (String, Property) -> IO Bool
runOne group (name, p) = do
  putStr ("  " <> group <> " / " <> name <> " ... ")
  r <- quickCheckWithResult stdArgs { maxSuccess = 100, chatty = False } p
  case r of
    Success{} -> putStrLn "OK"  >> pure True
    _         -> putStrLn "FAIL" >> pure False

main :: IO ()
main = do
  putStrLn "hannah-spec laws"
  oks <- foldM (\acc (g, ls) ->
                   foldM (\a l -> (&& a) <$> runOne g l) acc ls)
               True allLaws
  if oks then exitSuccess else exitFailure

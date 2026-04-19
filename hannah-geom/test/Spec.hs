module Main (main) where

import Test.QuickCheck
import System.Exit (exitFailure, exitSuccess)
import Control.Monad (foldM)

import qualified Hannah.Animation.Laws as LAnim
import qualified Hannah.Geom.Laws as LGeom

allLaws :: [(String, [(String, Property)])]
allLaws =
  [ ("Geom",      LGeom.laws)
  , ("Animation", LAnim.laws)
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
  putStrLn "hannah-geom laws"
  oks <- foldM (\acc (g, ls) ->
                   foldM (\a l -> (&& a) <$> runOne g l) acc ls)
               True allLaws
  if oks then exitSuccess else exitFailure

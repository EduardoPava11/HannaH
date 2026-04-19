module Main (main) where

import System.Environment (getArgs)
import Hannah.TUI.App

main :: IO ()
main = do
  args <- getArgs
  runMode (parseMode args)

-- | Top-level app entry: selects a mode and runs it.
module Hannah.TUI.App
  ( Mode (..)
  , parseMode
  , runMode
  ) where

import Hannah.TUI.Views.ExploreMode (runExploreMode)
import Hannah.TUI.Views.ViewMode (runViewMode)

data Mode = ModeView | ModeExplore | ModeCascade
  deriving (Eq, Show)

parseMode :: [String] -> Mode
parseMode ("view":_)    = ModeView
parseMode ("explore":_) = ModeExplore
parseMode ("cascade":_) = ModeCascade
parseMode _             = ModeView

runMode :: Mode -> IO ()
runMode ModeView    = runViewMode
runMode ModeExplore = runExploreMode
runMode ModeCascade = runExploreMode   -- cascade is now a play mode inside Explore


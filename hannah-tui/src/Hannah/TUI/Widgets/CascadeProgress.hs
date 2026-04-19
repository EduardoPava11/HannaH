-- | Cascade-depth progress indicator. Shows which of the 6 doubling
-- levels has been reached (palette size = 2^level).
module Hannah.TUI.Widgets.CascadeProgress
  ( cascadeProgress
  ) where

import Brick (Widget, str, vLimit, (<+>))
import qualified Brick.Widgets.Border as Br
import qualified Brick.Widgets.ProgressBar as Br

-- | Render a progress bar with the label @Level N/6  (P colors)@. Uses
-- Brick's built-in 'progressBar' rather than hand-rolled glyphs.
cascadeProgress :: Int -> Widget n
cascadeProgress lv =
  let p :: Float
      p = fromIntegral (max 0 (min 6 lv)) / 6
      label = "Level " <> show lv <> "/6  (" <> show (2 ^ max 1 lv :: Int) <> " colors)"
      bar = Br.progressBar (Just label) p
  in vLimit 3 (Br.border (str " " <+> bar <+> str " "))

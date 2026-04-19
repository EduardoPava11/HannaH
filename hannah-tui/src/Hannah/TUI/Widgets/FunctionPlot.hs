-- | ASCII function plotter. Samples @f@ over the x-range, fits to the
-- supplied terminal cell box, and draws the curve with Unicode block
-- characters. Optionally overlays a vertical cursor at @x = x0@.
module Hannah.TUI.Widgets.FunctionPlot
  ( plotFunction
  , plotSamples
  ) where

import qualified Data.Vector as V
import Brick (Widget, raw)
import Graphics.Vty (Image, Color, defAttr, char, horizCat, vertCat,
                     withForeColor)

import Hannah.TUI.Theme (tokenAccent, tokenFocus, tokenDim)

-- | @plotFunction cols rows (xLo, xHi) f cursor@:
--
--   * samples @f@ at @cols@ evenly-spaced points over @[xLo, xHi]@,
--   * normalizes the values to the cell grid,
--   * draws the curve with U+2581–U+2588 vertical blocks,
--   * if @cursor@ is provided, paints a vertical line in the focus
--     color at that @x@.
plotFunction
  :: Int
  -> Int
  -> (Double, Double)
  -> (Double -> Double)
  -> Maybe Double
  -> Widget n
plotFunction cols rows (xLo, xHi) f cursor =
  let xs = [ xLo + (xHi - xLo) * fromIntegral i / fromIntegral (cols - 1)
           | i <- [0 .. cols - 1] ]
      ys = V.fromList (map f xs)
  in plotSamples cols rows ys (cursorColumn cols xLo xHi <$> cursor)

cursorColumn :: Int -> Double -> Double -> Double -> Int
cursorColumn cols xLo xHi x =
  let t = (x - xLo) / (xHi - xLo)
      i = round (t * fromIntegral (cols - 1))
  in max 0 (min (cols - 1) i)

-- | Plot a pre-sampled vector of y-values.
plotSamples :: Int -> Int -> V.Vector Double -> Maybe Int -> Widget n
plotSamples cols rows ys cursor
  | V.null ys = raw (char defAttr ' ')
  | otherwise =
      let yLo = V.minimum ys
          yHi = V.maximum ys
          range = max (yHi - yLo) 1e-12
          normalized = V.map (\y -> (y - yLo) / range) ys
          grid = buildGrid cols rows normalized cursor
      in raw (rowsToImage grid)

-- | Rows are drawn top-down. Each cell is either a curve block or blank.
buildGrid :: Int -> Int -> V.Vector Double -> Maybe Int -> [[Cell]]
buildGrid cols rows ys cursor =
  let totalSteps = rows * 8  -- 8 block levels per cell
      cellFor colIdx rowIdx =
        let yNorm = if colIdx < V.length ys then ys V.! colIdx else 0
            step  = round (yNorm * fromIntegral totalSteps) :: Int
            topStep  = (rows - rowIdx) * 8
            botStep  = (rows - rowIdx - 1) * 8
            block
              | step >= topStep = '\x2588'  -- full
              | step <= botStep = ' '
              | otherwise       = verticalBlock (step - botStep)
            isCursor = maybe False (== colIdx) cursor
        in if isCursor
             then Cell '\x2502' tokenFocus
             else if block == ' '
                    then Cell ' ' tokenDim
                    else Cell block tokenAccent
  in [ [ cellFor c r | c <- [0 .. cols - 1] ] | r <- [0 .. rows - 1] ]

verticalBlock :: Int -> Char
verticalBlock n
  | n <= 0 = ' '
  | n == 1 = '\x2581'
  | n == 2 = '\x2582'
  | n == 3 = '\x2583'
  | n == 4 = '\x2584'
  | n == 5 = '\x2585'
  | n == 6 = '\x2586'
  | n == 7 = '\x2587'
  | otherwise = '\x2588'

data Cell = Cell !Char !Color

rowsToImage :: [[Cell]] -> Image
rowsToImage = vertCat . map lineImage
  where
    lineImage = horizCat . map cellImage

cellImage :: Cell -> Image
cellImage (Cell c col) = char (withForeColor defAttr col) c

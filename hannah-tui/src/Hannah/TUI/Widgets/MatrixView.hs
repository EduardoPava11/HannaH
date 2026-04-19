-- | 3×3 matrix display with row/column labels. Used to expose the
-- exact linear transforms behind sRGB → linear → LMS → Oklab.
module Hannah.TUI.Widgets.MatrixView
  ( matrix3x3
  , labeledMatrix3x3
  ) where

import Text.Printf (printf)
import Brick (Widget, str, vBox, hBox, withAttr, padLeft, Padding (..))

import Hannah.TUI.Theme (attrAccent, attrSecondary, attrPrimary)

-- | A bare 3×3 matrix with @%+.4f@ formatting. Wrapped in brackets.
matrix3x3 :: [[Double]] -> Widget n
matrix3x3 rows =
  vBox (zipWith renderRow (rowBrackets (length rows)) rows)
  where
    renderRow bracket cells =
      let body = hBox (map cellW cells)
      in hBox
           [ withAttr attrSecondary (str [fst bracket, ' '])
           , body
           , withAttr attrSecondary (str [' ', snd bracket])
           ]
    cellW v = padLeft (Pad 1) (withAttr attrPrimary (str (printf "%+.4f" v)))

    rowBrackets :: Int -> [(Char, Char)]
    rowBrackets 1 = [ ('[', ']') ]
    rowBrackets 2 = [ ('⎡', '⎤'), ('⎣', '⎦') ]
    rowBrackets _ = [ ('⎡', '⎤'), ('⎢', '⎥'), ('⎣', '⎦') ]

-- | A 3×3 matrix with column and row labels; prints the matrix name
-- above the bracketed values.
labeledMatrix3x3
  :: String     -- ^ title, e.g. @\"RGB → LMS\"@
  -> [String]   -- ^ 3 column labels
  -> [String]   -- ^ 3 row labels
  -> [[Double]]
  -> Widget n
labeledMatrix3x3 title cols rows mat =
  vBox
    [ withAttr attrAccent    (str title)
    , withAttr attrSecondary (str ("      " <> concatMap (printf "%10s") cols))
    , hBox
        [ vBox (map (withAttr attrSecondary . str . printf "  %-3s ") rows)
        , matrix3x3 mat
        ]
    ]

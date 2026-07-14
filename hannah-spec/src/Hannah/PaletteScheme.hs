-- | Palette-building DSL.
--
-- A 'PaletteScheme' is a seven-layer configuration that says HOW to
-- build a global palette from per-frame (R, G, B, T) samples, while
-- treating each axis with its own care. The layers are independently
-- swappable and each option is law-checked so combinations can be
-- exercised via 'Gen PaletteScheme'.
--
-- Layers (top-to-bottom in data flow):
--
-- 1. 'Quantizer'    : (R, G, B, T) -> discrete cell address
-- 2. 'Selector'     : (cell, histogram) -> bounded set of cells
-- 3. 'Composition'  : how spine / per-group-delta / per-frame deviation fit together
-- 4. 'DeviationRule': when (if ever) a single frame pulls extra cells
-- 5. 'Padding'      : how to fill a palette that came up short
-- 6. 'Emission'     : GIF89a global vs local color-table emission
-- 7. 'SnapRule'     : how a rendered plane assigns pixels to palette cells
--
-- This module declares the ADTs and 'defaultScheme'. Each subsequent
-- step in the implementation plan ('docs/palette-scheme-dsl.md')
-- wires one layer's interpreter; Step 4 is the 'Gen PaletteScheme'
-- + property-based laws covering the full Cartesian product.
module Hannah.PaletteScheme
  ( -- * Layer 1: Quantizer
    Quantizer (..)
    -- * Layer 2: Selector
  , Selector (..)
    -- * Layer 3: Composition
  , Composition (..)
    -- * Layer 4: Deviation
  , DeviationRule (..)
    -- * Layer 5: Padding
  , Padding (..)
    -- * Layer 6: Emission
  , Emission (..)
    -- * Layer 7: Snap
  , SnapRule (..)
    -- * The scheme
  , PaletteScheme (..)
  , defaultScheme
  ) where

import Hannah.Harmonic         (BitLayout, defaultLayout)
import Hannah.Palette.AxisSplit (AxisRule (..))

-- ---------------------------------------------------------------------
-- Layer 1 - Quantizer
-- ---------------------------------------------------------------------

-- | How R, G, B, T map to a discrete palette-cell address.
--
-- * 'QTesseract n'     - uniform @n^4@ lattice (@n = 4@ is the
--   canonical tesseract with 256 cells).  4D-clean.
-- * 'QAxisSplit'       - adaptive recursive median cuts on one axis
--   per level, driven by an 'AxisRule' from "Hannah.Palette.AxisSplit".
--   4D-clean and content-aware.
-- * 'QWalsh'           - bit-slice projection via a 'BitLayout'; the
--   same choice @StrategyWalsh@ uses in the legacy "PaletteSpine".
--   4D only when the layout reserves frame bits.
-- * 'QOklabCubic n'    - uniform @n^3@ lattice in Oklab-3D.  NOT
--   4D-clean (drops T by design); present as an escape hatch for
--   perceptual baselines, NEVER as a default.
data Quantizer
  = QTesseract   !Int
  | QAxisSplit   !AxisRule !Int   -- ^ rule + depth (= total splits)
  | QWalsh       !BitLayout
  | QOklabCubic  !Int
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Layer 2 - Selector
-- ---------------------------------------------------------------------

-- | How to pick a bounded set of cells from a per-frame histogram.
--
-- * 'SPopulation'          - top-k by total point-count across all
--   frames.  Rewards dense colors regardless of temporal spread.
-- * 'SPresence'            - top-k by the number of frames in which
--   the cell is occupied.  Rewards /persistent/ colors.
-- * 'STemporalCoverage'    - top-k by the span
--   @max(frameIdx) - min(frameIdx) + 1@ over frames containing the
--   cell.  Rewards colors that bridge the full capture.
-- * 'SBirkhoffContribution'- greedy selection maximizing Birkhoff M
--   against a target PMF; each pick is the cell whose addition most
--   improves the beauty score.  Ties broken by population.
-- * 'SDeltaESpread'        - greedy selection maximizing the minimum
--   pairwise Oklab distance among the chosen set.  Rewards visual
--   variety at the cost of ignoring frequency.
data Selector
  = SPopulation
  | SPresence
  | STemporalCoverage
  | SBirkhoffContribution
  | SDeltaESpread
  deriving (Eq, Show, Enum, Bounded)

-- ---------------------------------------------------------------------
-- Layer 3 - Composition
-- ---------------------------------------------------------------------

-- | How spine / per-group-delta / per-frame deviation nest.
--
-- * 'CFlatGlobal k'              - a single flat palette of size @k@.
-- * 'CSpineDelta s d'            - global spine of size @s@ and one
--   per-group delta of size @d@; per-frame palette is @s + d@.
-- * 'CSpineDeltaDeviation s d b' - like 'CSpineDelta' plus a per-frame
--   deviation budget of @b@; a frame that trips the 'DeviationRule'
--   gets up to @b@ additional cells on its own.  @s + d + b <= 256@.
data Composition
  = CFlatGlobal          !Int
  | CSpineDelta          !Int !Int
  | CSpineDeltaDeviation !Int !Int !Int
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Layer 4 - Deviation
-- ---------------------------------------------------------------------

-- | When, if ever, a single frame pulls its own extra palette cells.
-- Only meaningful under 'CSpineDeltaDeviation'.
--
-- * 'DNever'          - no frame deviates.  Equivalent to 'CSpineDelta'.
-- * 'DCoverageBelow t'- deviate when the fraction of the frame's pixels
--   whose Oklab nearest-cell distance exceeds threshold @t@ is large
--   enough.  /"Too many pixels can't be drawn faithfully."/
-- * 'DBirkhoffBelow t'- deviate when the frame's Birkhoff M (order /
--   complexity) against the target PMF drops below @t@.
--   /"This frame breaks the beauty curve."/
-- * 'DAlways'         - every frame gets its own deviation slot.
data DeviationRule
  = DNever
  | DCoverageBelow  !Double
  | DBirkhoffBelow  !Double
  | DAlways
  deriving (Eq, Show)

-- ---------------------------------------------------------------------
-- Layer 5 - Padding
-- ---------------------------------------------------------------------

-- | What to do when the selected cell set is smaller than the target
-- size for its slot (spine or delta).
--
-- * 'PNone'           - accept the short palette.  Honest, preserves
--   4D-purity absolutely, but GIF89a frames will have smaller local
--   tables.
-- * 'PFromOtherFrames'- borrow cells that exist in other frames'
--   histograms but were not picked into the current slot.  Still real
--   capture data; preserves 4D-purity.
-- * 'PLatticeBFS'     - synthetic lattice neighbours of occupied cells
--   (BFS by L1 hop distance, with a linear sweep fallback).  Fills the
--   palette but introduces cells that no pixel quantizes to.  Escape
--   hatch; never the default.
-- * 'POklabNeighbors' - synthetic perceptually-close cells in Oklab.
--   Fills the palette and keeps neighbours perceptually plausible, at
--   the cost of breaking axis-alignment.
data Padding
  = PNone
  | PFromOtherFrames
  | PLatticeBFS
  | POklabNeighbors
  deriving (Eq, Show, Enum, Bounded)

-- ---------------------------------------------------------------------
-- Layer 6 - Emission
-- ---------------------------------------------------------------------

-- | How the computed palette (spine + deltas + deviations) reaches
-- GIF89a bytes.
--
-- * 'EGlobalOnly'             - single global color table.  Fits
--   'CFlatGlobal' exactly; under 'CSpineDelta' / 'CSpineDeltaDeviation'
--   the encoder must flatten to one palette, losing per-frame
--   expression.  This is what @Hannah.GIF.encodeAnimatedGif@ supports
--   today.
-- * 'ESpineGlobalDeltasLocal' - spine as the GIF global table; each
--   frame emits a local color table built from its effective palette.
--   Requires the encoder extension planned in Step 9.
-- * 'EAllLocal'               - no global table; every frame carries
--   its own.  Maximum per-frame freedom, worst compression.
data Emission
  = EGlobalOnly
  | ESpineGlobalDeltasLocal
  | EAllLocal
  deriving (Eq, Show, Enum, Bounded)

-- ---------------------------------------------------------------------
-- Layer 7 - Snap
-- ---------------------------------------------------------------------

-- | How a rendered plane of continuous (R, G, B, T) values assigns
-- pixel indices into the effective palette.
--
-- * 'GOklabNearest'    - nearest palette cell by Oklab-3D Euclidean
--   distance (T ignored for the snap).  Matches the current
--   @Hannah.Compose.assignNearest@.
-- * 'GT4DEuclidean'    - nearest cell by 4D Euclidean distance across
--   (R, G, B, T).  Uses all four axes but couples them in the metric.
-- * 'GTesseractExact'  - snap each pixel to the cell @quantize4@
--   would assign it to, without any distance computation.  Strict
--   4D-pure; requires the palette to be the image's quantized
--   occupancy.
data SnapRule
  = GOklabNearest
  | GT4DEuclidean
  | GTesseractExact
  deriving (Eq, Show, Enum, Bounded)

-- ---------------------------------------------------------------------
-- The scheme
-- ---------------------------------------------------------------------

-- | All seven layers of the DSL, bundled. Construct one to describe
-- the full palette-building pipeline.
data PaletteScheme = PaletteScheme
  { psQuantizer     :: !Quantizer
  , psSpineSelector :: !Selector
  , psDeltaSelector :: !Selector
  , psComposition   :: !Composition
  , psDeviation     :: !DeviationRule
  , psPadding       :: !Padding
  , psEmission      :: !Emission
  , psSnap          :: !SnapRule
  }
  deriving (Eq, Show)

-- | The default baseline.  Honors the user's choices (2026-04-21):
-- Tesseract 4^4 quantizer; persistence-driven spine; population-
-- driven deltas; classic 192/64 spine/delta composition; no per-frame
-- deviation yet; padding that borrows real data from other frames;
-- single-global-table emission until the encoder supports locals;
-- Oklab-nearest snap.
--
-- This baseline is 4D-clean end-to-end AS LONG AS Step 6 routes it
-- through the interpreter (not via the legacy 'Hannah.Palette.kmeans'
-- call in 'Hannah.Pipeline.runPipeline').
defaultScheme :: PaletteScheme
defaultScheme = PaletteScheme
  { psQuantizer     = QTesseract 4
  , psSpineSelector = SPresence
  , psDeltaSelector = SPopulation
  , psComposition   = CSpineDelta 192 64
  , psDeviation     = DNever
  , psPadding       = PFromOtherFrames
  , psEmission      = EGlobalOnly
  , psSnap          = GOklabNearest
  }

-- | Kept at the top level so tests can pin on the legacy layout
-- choice without re-importing "Hannah.Harmonic".
_defaultLayout :: BitLayout
_defaultLayout = defaultLayout

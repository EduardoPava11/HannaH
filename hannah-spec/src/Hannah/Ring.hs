-- | Ring buffer semantics for the 7-level camera pyramid.
--
-- Two clocks coexist:
--
--   * Live clock (always running).  A 4-element sliding window
--     advanced by each incoming camera frame (20 Hz).  When
--     'ringPhase' returns to 0 a reconstruction fires (5 Hz).
--     This is what 'hannah-studio' renders.
--
--   * REC clock (engaged only on user REC press).  A 64-element
--     capture window built of 16 groups of 4 frames, feeding the
--     existing BoxVotes / SpineDelta paths unchanged.  The capture
--     vector is 'Nothing' whenever 'RecState' is 'Idle'.
--
-- This module is polymorphic in the frame payload so it can ring
-- either raw L0 frames, palette-indexed L_n frames, or aggregate
-- Pyramid records.  The convention used by the pipeline is to
-- ring full 'Hannah.Pyramid.Camera' pyramids.
module Hannah.Ring
  ( -- * State
    RecState (..)
  , RingBuffer (..)
    -- * Construction
  , emptyRing
    -- * Live clock
  , stepLive
  , atGroupBoundary
    -- * REC clock
  , armREC
  , tickREC
  , isRecording
  , isDone
  ) where

import qualified Data.Vector as V

-- | Recording state machine.  'Recording group frame' means we are
-- currently writing the 'frame'-th slot of the 'group'-th group,
-- 0 <= group < 16 and 0 <= frame < 4.
data RecState
  = Idle
  | Armed
  | Recording !Int !Int
  | Done
  deriving (Eq, Show)

-- | Ring buffer carrying any frame-shaped payload.
data RingBuffer f = RingBuffer
  { ringLive    :: !(V.Vector f)
    -- ^ Always length 4.  Slot 'ringPhase' holds the most recent
    -- frame; the other slots the previous three in arrival order.
  , ringPhase   :: !Int
    -- ^ 0..3.  Advances 0 -> 1 -> 2 -> 3 -> 0 on each 'stepLive'.
  , ringRec     :: !RecState
  , ringCapture :: !(Maybe (V.Vector f))
    -- ^ Length 64 during 'Recording' or 'Done'; 'Nothing' otherwise.
  }

-- | Initial ring, pre-seeded with four copies of a neutral frame.
-- Used at startup before the first camera frame arrives.
emptyRing :: f -> RingBuffer f
emptyRing f = RingBuffer
  { ringLive    = V.replicate 4 f
  , ringPhase   = 3   -- so first stepLive advances to phase 0
  , ringRec     = Idle
  , ringCapture = Nothing
  }

-- | True at the instant the live phase has just rolled back to 0,
-- i.e. after the 4th frame of the current group has landed.  Live
-- reconstruction fires exactly at this condition (5 Hz).
atGroupBoundary :: RingBuffer f -> Bool
atGroupBoundary r = ringPhase r == 0

-- | Advance the live window by one camera frame.  Also advances the
-- REC clock if currently recording: the new frame is appended to
-- 'ringCapture' at position (group * 4 + frame).
stepLive :: f -> RingBuffer f -> RingBuffer f
stepLive f r =
  let phase' = (ringPhase r + 1) `mod` 4
      live'  = ringLive r V.// [(phase', f)]
      (rec', cap') = advanceREC f (ringRec r) (ringCapture r)
  in r { ringLive = live', ringPhase = phase', ringRec = rec', ringCapture = cap' }

advanceREC :: f -> RecState -> Maybe (V.Vector f) -> (RecState, Maybe (V.Vector f))
advanceREC f Armed _                      = (Recording 0 0, Just (V.replicate 64 f))
advanceREC f (Recording g i) (Just cap)   =
  let cap' = cap V.// [(g * 4 + i, f)]
      (g', i') = nextREC g i
      rec' = if g' >= 16 then Done else Recording g' i'
  in (rec', Just cap')
advanceREC _ s cap                        = (s, cap)

nextREC :: Int -> Int -> (Int, Int)
nextREC g i
  | i + 1 < 4 = (g, i + 1)
  | otherwise = (g + 1, 0)

-- | Arm the recorder.  The next 'stepLive' allocates the 64-frame
-- capture vector and enters 'Recording 0 0'.
armREC :: RingBuffer f -> RingBuffer f
armREC r = r { ringRec = Armed }

-- | Manually advance the REC clock without feeding a new live frame.
-- Not normally used; 'stepLive' handles the common case.
tickREC :: f -> RingBuffer f -> RingBuffer f
tickREC f r =
  let (rec', cap') = advanceREC f (ringRec r) (ringCapture r)
  in r { ringRec = rec', ringCapture = cap' }

isRecording :: RingBuffer f -> Bool
isRecording r = case ringRec r of Recording _ _ -> True; _ -> False

isDone :: RingBuffer f -> Bool
isDone r = ringRec r == Done

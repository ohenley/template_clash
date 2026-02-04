module Scheduler where

import Base

-- Which continuation to run, and for how many kernel steps
data SchedDecision
  = Run ContId Int   -- run this cont for N steps
  | Stop             -- quiescent

type Scheduler = World -> SchedDecision


-- Fair: one step at a time (max interleaving, stream-friendly, lazy-friendly)
schedN :: Int -> Scheduler
schedN s w
  | s <= 0    = Stop
  | otherwise =
      case runs (control w) of
        (RunItem _ k:_) -> Run k s
        []    -> Stop

schedFair :: Scheduler
schedFair  = schedN 1

schedBatch :: Scheduler
schedBatch = schedN 100

schedEager :: Scheduler
schedEager = schedN 1000   -- still bounded, still safe


-- -- Eager: run one continuation in big batches
-- -- You can tune this number; maxBound is "run until block/termination"
-- schedEager :: Scheduler
-- schedEager w =
--   case runs (control w) of
--     (k:_) -> Run k maxBound
--     []    -> Stop

-- Main.hs
module Main where

import Base
import Noize
import Coordinator
import Examples
import Scheduler

-- ===== Machine state (OUTSIDE the kernel) =====

data Machine = Machine
  { mworld :: World
  , mcoord :: Coordinator
  }

-- ===== One full machine step =====

cycleOnce :: Scheduler -> Machine -> Machine
cycleOnce sched (Machine w c) =
  let (w1, reqs) = stepWithScheduler sched w
      (c1, evs)  = commit c reqs
      w2         = inject w1 evs
  in Machine w2 c1

-- ===== Quiescence check (DRIVER ONLY) =====

isQuiescent :: World -> Bool
isQuiescent w =
  null (runs (control w)) &&
  null (inbox (boundary w))

-- ===== Run loop =====

-- runUntilQuiescent :: Scheduler -> Int -> Machine -> IO ()
-- runUntilQuiescent sched fuel m0 = go 0 fuel m0
--  where
--   go i k m
--    | k <= 0 = putStrLn "fuel exhausted"
--    | isQuiescent (mworld m) = putStrLn "quiescent"
--    | otherwise = do
--       putStrLn $ "\n=== step " ++ show i ++ " ==="

--       let w0 = mworld m
--       let (w1, reqs) = stepWithScheduler sched w
--       let (c1, evs)  = commit (mcoord m) reqs
--       let w2         = inject w1 evs
--       let m'         = Machine w2 c1

--       putStrLn "-- requests:"
--       print reqs

--       putStrLn "-- events:"
--       print evs

--       putStrLn "-- runs:"
--       print (runs (control w2))

--       putStrLn "-- debugs:"
--       print (logMsgs (debug (mworld m')))


--       go (i + 1) (k - 1) m'


runMachine :: Scheduler -> Coordinator -> World -> IO World
runMachine sched coord w = do
  putStrLn "=== step ==="
  print (runs (control w))

  let (w1, reqs) = stepWithScheduler sched w
      (coord', evs) = commit coord reqs
      w2 = inject w1 evs

  putStrLn "-- requests:"
  print reqs
  putStrLn "-- events:"
  print evs

  if null reqs && null (runs (control w2)) && null (inbox (boundary w2))
     then do
       putStrLn "quiescent"
       pure w2
     else
       runMachine sched coord' w2


printRuns :: World -> IO ()
printRuns w = do
  putStrLn "-- runs:"
  print (runs (control w))


-- ===== Main =====

-- main :: IO ()
-- main = do
--   let machine =
--         Machine
--           { mworld = exampleWorld
--           , mcoord = emptyCoordinator
--           }
--   runUntilQuiescent 20 machine

initialCoordinator :: Coordinator
initialCoordinator = emptyCoordinator


main :: IO ()
main = do
  putStrLn "== Running with schedFair =="
  _ <- runMachine schedFair initialCoordinator exampleWorld

  putStrLn "\n== Running with schedEager =="
  _ <- runMachine schedEager initialCoordinator exampleWorld

  pure ()
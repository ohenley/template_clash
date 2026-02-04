{-# LANGUAGE DeriveGeneric #-}

module Noize where

import Prelude
import GHC.Generics (Generic)
import qualified Data.Map as M
import Base
import Scheduler

type Store = M.Map String Int


-- data Event =
--   | Completed ReqId Outcome
--   | Failed ReqId FaultInfo
--   | Notified Source Signal
--   | Observed AssertionResult

-- stepKont :: World -> ContId -> (World, [Request])


-- stepYield :: World -> ContId -> (World, [Request])
-- stepYield w k =
--   let w' = reschedule k w
--   in (w', [])

-- ============================================================
-- Continuation execution rules
-- ============================================================
runOneKontById :: ContId -> World -> (World, [Request])
runOneKontById k w =
  let ctl = control w
  in case runs ctl of
       [] ->
         -- Kernel idle step: ε (no requests)
         (w, [])

       ks ->
         case M.lookup k (konts ctl) of
           Nothing ->
             -- Runnable points to missing kont: fault + drop it from runs
             let ks'  = removeOnce k ks
                 ctl' = ctl { runs = ks' }
             in (pushFault ("missing kont " <> show k) (w { control = ctl' }), [])

           Just KDone ->
             -- Finished kont: drop it from runs and kont store
             let ks'  = removeOnce k ks
                 ctl' = ctl { runs = ks', konts = M.delete k (konts ctl) }
             in (w { control = ctl' }, [])

           Just (KStep intent kNext) ->
             -- Remove k from runs, pass remaining to dispatcher
             let ks' = removeOnce k ks
             in dispatchIntent w k ks' intent kNext

runOneKont :: World -> (World, [Request])
runOneKont w =
  case runs (control w) of
    (RunItem _ k:_) -> runOneKontById k w
    []    -> (w, [])

stepWithScheduler :: Scheduler -> World -> (World, [Request])
stepWithScheduler sched w =
  case boundary w of
    Boundary (e:es) ob ->
      let w0 = w { boundary = (boundary w) { inbox = es } }
      in handleEvent w0 e

    Boundary [] _ ->
      case sched w of
        Stop ->
          (w, [])

        Run k n ->
          stepN n k w

stepN :: Int -> ContId -> World -> (World, [Request])
stepN n k w
  | n <= 0 = (w, [])
  | otherwise =
      let (w1, r1) = runOneKontById k w
      in stepRest (n - 1) w1 r1

stepRest :: Int -> World -> [Request] -> (World, [Request])
stepRest n w acc
  | n <= 0 = (w, acc)
  | otherwise =
      let (w1, r1) = runOneKont w
      in stepRest (n - 1) w1 (acc ++ r1)



-- ============================================================
-- Event handling rules (Reply is the important one)
-- ============================================================
handleEvent :: World -> Event -> (World, [Request])
handleEvent w ev =
  case ev of
    Reply reqId _payload ->
      -- Minimal semantics: Reply just makes the blocked continuation runnable.
      -- (We ignore payload for now because Kont has no value parameter yet.)
      case M.lookup reqId (pending (control w)) of
        Nothing ->
          -- Unknown reply: treat as a fault (could also ignore)
          (pushFault ("unexpected Reply " <> show reqId) w, [])
        Just kNext ->
          let ctl  = control w
              pend = M.delete reqId (pending ctl)
              ctl' = ctl { pending = pend
                         , runs    = enqueueOnce (runId kNext) (runs ctl)
                         }
          in (w { control = ctl' }, [])

    Occur _ ->
      (w, [])

    Timer _ ->
      (w, [])

    DeadlineMiss _ ->
      (w, [])

    Fault msg ->
      -- A fault event is already a fact; keep going.
      (pushFault msg w, [])



removeOnce :: ContId -> [RunItem] -> [RunItem]
removeOnce _ [] = []
removeOnce k (x:xs)
  | runId x == k = xs
  | otherwise    = x : removeOnce k xs





enqueueOnce :: ContId -> [RunItem] -> [RunItem]
enqueueOnce k qs
  | k `elem` fmap runId qs = qs
  | otherwise   = qs ++ [mkRunItem k]

dispatchOp :: World -> ContId -> [RunItem] -> Op -> ContId -> (World, [Request])
dispatchOp w runningContId remainingRuns op kNext =
  case op of
    Yield ->
      let ctl' = (control w) { runs = enqueueOnce kNext remainingRuns }
      in (w { control = ctl' }, [])

    ReadRegion rid addr len ->
      -- Deferred op: emit request, block kNext on a fresh ReqId.
      let (w', reqId) = freshReqId w
          meta = ReqMeta { rmOrigin = runningContId
                         , rmMark   = lastMark (debug w')
                         }
          ctl  = control w'
          ctl' = ctl { runs = remainingRuns
                     , pending = M.insert reqId (mkRunItem kNext) (pending ctl)
                     }
          req = MemRead meta rid addr len reqId
      in (w' { control = ctl' }, [req])

    WriteRegion rid addr bytes ->
      -- Deferred op: emit request, block kNext on a fresh ReqId.
      let (w', reqId) = freshReqId w
          meta = ReqMeta { rmOrigin = runningContId
                         , rmMark   = lastMark (debug w')
                         }
          ctl  = control w'
          ctl' = ctl { runs = remainingRuns
                     , pending = M.insert reqId (mkRunItem kNext) (pending ctl)
                     }
          req = MemWrite meta rid addr bytes reqId
      in (w' { control = ctl' }, [req])


evalQuery :: Query -> World -> DebugValue
evalQuery QRuns w =
  VRuns (runs (control w))

evalQuery QPending w =
  VPending (M.toList (pending (control w)))

evalQuery QInboxDepth w =
  VInboxDepth (length (inbox (boundary w)))

dispatchIntent :: World -> ContId -> [RunItem] -> Intent -> ContId -> (World, [Request])
dispatchIntent w runningContId remaining intent kNext =
  case intent of
    Mark lab ->
      -- Pure bookkeeping; no requests; schedule next.
      let d    = debug w
          d'   = d { lastMark = Just lab
                   , logMsgs  = logMsgs d ++ [DMark lab]
                   }
          ctl' = (control w) { runs = enqueueOnce kNext remaining }
      in (w { control = ctl', debug = d' }, [])

    Inspect q ->
      let val  = evalQuery q w
          d    = debug w
          d'   = d { logMsgs = logMsgs d ++ [DInspect q val] }
          ctl' = (control w) { runs = enqueueOnce kNext remaining }
      in (w { control = ctl', debug = d' }, [])

    Do op ->
      dispatchOp w runningContId remaining op kNext



-- ============================================================
-- Helpers
-- ============================================================

freshReqId :: World -> (World, ReqId)
freshReqId w =
  let ctl = control w
      n   = nextReqSeq ctl
      ctl' = ctl { nextReqSeq = n + 1 }
  in (w { control = ctl' }, ReqId n)

pushFault :: String -> World -> World
pushFault msg w =
  let b = boundary w
  in w { boundary = b { inbox = inbox b ++ [Fault msg] } }





-- ============================================================
-- -- Deterministic environment simulator
-- -- ============================================================

-- commit :: [Request] -> [Event]
-- commit = concatMap handle
--   where
--     handle :: Request -> [Event]
--     handle req =
--       case req of
--         MemRead  RegionId Int Int ReqId          -- region, addr, len, req
--         MemOp _ Read _ dummyBytes reqId ->
--           -- Deterministic fake read result:
--           -- echo back the requested length as data
--           [Reply reqId dummyBytes]

--         MemOp _ Write _ _ reqId ->
--           -- Writes succeed with an empty acknowledgment
--           [Reply reqId []]

--         DeviceOut _ _ ->
--           -- Output-only device ops produce no reply
--           []


inject :: World -> [Event] -> World
inject w es =
  let b = boundary w
  in w { boundary = b { inbox = inbox b ++ es } }


-- -- ============================================================
-- -- One full machine cycle: step → commit → inject
-- -- ============================================================

-- cycleOnce :: World -> World
-- cycleOnce w0 =
--   let (w1, reqs) = step w0
--       evs        = commit reqs
--       w2         = inject w1 evs
--   in w2



-- -- Predicates range over World snapshots
-- HasCap p c w        -- process p owns capability c
-- Runnable k w        -- continuation k is in run queue
-- RegionWritable r w  -- region r allows writes
-- MailboxExists ch w
-- InboxHas e w


--   data Event k where
--   EDevice :: DeviceId -> Payload -> Event 'External
--   EReply  :: ReqId    -> Result  -> Event 'Internal
--   EFault  :: FaultInfo           -> Event 'Meta
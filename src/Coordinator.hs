-- Coordinator.hs
module Coordinator
  ( Coordinator
  , emptyCoordinator
  , commit
  ) where

import qualified Data.Map as M
import Noize
import Base

type Mem  = M.Map (RegionId, Addr) Byte

data Coordinator = Coordinator
  { coordMem :: Mem
  }

emptyCoordinator :: Coordinator
emptyCoordinator =
  Coordinator { coordMem = M.empty }

commit :: Coordinator -> [Request] -> (Coordinator, [Event])
commit c reqs =
  let (mem', evs) = foldl stepReq (coordMem c, []) reqs
  in (c { coordMem = mem' }, evs)

stepReq :: (Mem, [Event]) -> Request -> (Mem, [Event])
stepReq (mem, evs) r =
  case r of
    MemRead _meta rid addr len reqId ->
      let bytes =
            [ M.findWithDefault 0 (rid, addr + i) mem
            | i <- [0 .. len - 1]
            ]
      in (mem, evs ++ [Reply reqId bytes])

    MemWrite _meta rid addr bytes reqId ->
      let mem' =
            foldl (\m (i,b) -> M.insert (rid, addr + i) b m)
                  mem
                  (zip [0..] bytes)
      in (mem', evs ++ [Reply reqId []])

    DeviceOut _ _ _ ->
      (mem, evs)

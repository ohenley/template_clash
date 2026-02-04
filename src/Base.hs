{-# LANGUAGE DeriveGeneric #-}

module Base where

import Prelude
import GHC.Generics (Generic)
import qualified Data.Map as M

newtype ReqId = ReqId Int
  deriving (Eq, Ord, Show, Generic)

newtype ContId = ContId Int
   deriving (Eq, Ord, Show, Generic)

newtype ProcId = ProcId Int
   deriving (Eq, Ord, Show, Generic)

newtype ChanId = ChanId Int
   deriving (Eq, Ord, Show, Generic)

newtype RegionId = RegionId Int
   deriving (Eq, Ord, Show, Generic)

newtype DeviceId = DeviceId Int
   deriving (Eq, Ord, Show, Generic)

newtype Time = Time Int
   deriving (Eq, Ord, Show, Generic)

newtype Prio = Prio Int
   deriving (Eq, Ord, Show, Generic)

data RunItem = RunItem
  { runPrio :: Prio
  , runId   :: ContId
  }
  deriving (Eq, Show, Generic)

defaultPrio :: Prio
defaultPrio = Prio 0

mkRunItem :: ContId -> RunItem
mkRunItem cid = RunItem defaultPrio cid

newtype Deadline = Deadline Time
   deriving (Eq, Ord, Show, Generic)

newtype Budget = Budget Int
  deriving (Eq, Ord, Show, Generic)

type Byte = Int
type Addr = Int

newtype Label = Label String
  deriving (Show, Eq, Ord)

data Query
  = QRuns
  | QPending
  | QInboxDepth
  deriving (Show, Eq)

data DebugMsg
  = DMark Label
  | DInspect Query DebugValue
  deriving (Show, Eq)

data DebugValue
  = VRuns [RunItem]
  | VPending [(ReqId, RunItem)]
  | VInboxDepth Int
  deriving (Show, Eq)

data Debug = Debug
  { lastMark :: Maybe Label
  , logMsgs  :: [DebugMsg]
  }
  deriving (Show, Eq)

data ReqMeta = ReqMeta
  { rmOrigin :: ContId
  , rmMark   :: Maybe Label
  }
  deriving (Show, Eq)

data Op
  = Yield
  | ReadRegion RegionId Int Int
  | WriteRegion RegionId Int [Int]
  deriving (Show, Eq)

data Intent
  = Do Op
  | Mark Label
  | Inspect Query
  deriving (Show, Eq)

data Kont
  = KDone
  | KStep Intent ContId
  deriving (Show, Eq)

data Control = Control
  { konts      :: M.Map ContId Kont
  , runs       :: [RunItem]
  , pending    :: M.Map ReqId RunItem
  , nextReqSeq :: Int                
  , procs      :: M.Map ProcId ()
  }

data Authority = Authority
   { caps :: M.Map Int ()
   , pols :: M.Map Int ()
   }

data Coordination = Coordination
   { mails :: M.Map ChanId [Int]
   }

data Resources = Resources
   { regions :: M.Map RegionId ()
   , handles :: M.Map Int ()
   }

data Boundary = Boundary
   { inbox :: [Event]
   , outbox :: [Request]
   }

data World = World
   { wid :: Int
   , control :: Control
   , authority :: Authority
   , coordination :: Coordination
   , resources :: Resources
   , boundary :: Boundary
   , debug   :: Debug
   }

data Payload
  = PBytes [Int]
  | PText String
  deriving (Eq, Show, Generic)

data Result
  = ROk
  | RValue String
  | RError String
  deriving (Eq, Show, Generic)

data FaultInfo = FaultInfo
  { faultCode    :: Int
  , faultMessage :: String
  }
  deriving (Eq, Show, Generic)

data Request
  = MemRead  ReqMeta RegionId Int Int ReqId
  | MemWrite ReqMeta RegionId Int [Byte] ReqId
  | DeviceOut ReqMeta DeviceId [Byte]
  deriving (Show, Eq)

data Occ a = Occ
  { occTime     :: Time
  , occSource   :: DeviceId
  , occPayload  :: a
  , occDeadline :: Maybe Deadline
  , occPrio     :: Prio
  }
  deriving (Show, Eq)



data Event
  = Reply ReqId [Byte]
  | Occur (Occ [Byte])
  | Timer Time
  | DeadlineMiss Deadline 
  | Fault String
  deriving (Show, Eq)
{-# LANGUAGE DeriveGeneric #-}

module Examples where

import Prelude
import GHC.Generics (Generic)
import qualified Data.Map as M
import Base
import Noize
import IIL
import CompileIIL

exampleIIL :: IIL
exampleIIL =
  seqs
    [ MarkI (Label "start")
    , DoI (WriteRegion (RegionId 0) 0 [10,20,30])
    , MarkI (Label "after-write")
    , DoI (ReadRegion (RegionId 0) 0 3)
    , MarkI (Label "done")
    ]

exampleWorld :: World
exampleWorld =
  let (entry, kontsMap) = compileIIL exampleIIL
  in World
       { wid = 0
       , control = Control
           { konts = kontsMap
           , runs = [mkRunItem entry]
           , pending = M.empty
           , nextReqSeq = 0
           , procs = M.empty
           }
       , authority = Authority M.empty M.empty
       , coordination = Coordination M.empty
       , resources = Resources M.empty M.empty
       , boundary = Boundary [] []
       , debug = Debug { lastMark = Nothing, logMsgs = [] }
       }


exampleYield :: World
exampleYield =
  World
    { wid = 0
    , control = Control
        { konts = M.fromList
            [ (ContId 0, KStep (Do Yield) (ContId 1))
            , (ContId 1, KDone)
            ]
        , runs = [mkRunItem (ContId 0)]
        , pending = M.empty
        , nextReqSeq = 0
        , procs = M.empty
        }
    , authority = Authority M.empty M.empty
    , coordination = Coordination M.empty
    , resources = Resources M.empty M.empty
    , boundary = Boundary [] []
    , debug = Debug { lastMark = Nothing, logMsgs = [] }
    }


exampleRead :: World
exampleRead =
  World
    { wid = 0
    , control = Control
        { konts = M.fromList
            [ (ContId 0, KStep (Do (ReadRegion (RegionId 0) 0 3)) (ContId 1))
            , (ContId 1, KDone)
            ]
        , runs = [mkRunItem (ContId 0)]
        , pending = M.empty
        , nextReqSeq = 0
        , procs = M.empty
        }
    , authority = Authority M.empty M.empty
    , coordination = Coordination M.empty
    , resources = Resources M.empty M.empty
    , boundary = Boundary [] []
    , debug = Debug { lastMark = Nothing, logMsgs = [] }
    }

exampleWriteRead :: World
exampleWriteRead =
  World
    { wid = 0
    , control = Control
        { konts = M.fromList
            [ (ContId 0,
                KStep (Do (WriteRegion (RegionId 0) 0 [10,20,30])) (ContId 1)
              )
            , (ContId 1,
                KStep (Do (ReadRegion (RegionId 0) 0 3)) (ContId 2)
              )
            , (ContId 2, KDone)
            ]
        , runs = [mkRunItem (ContId 0)]
        , pending = M.empty
        , nextReqSeq = 0
        , procs = M.empty
        }
    , authority = Authority M.empty M.empty
    , coordination = Coordination M.empty
    , resources = Resources M.empty M.empty
    , boundary = Boundary [] []
    , debug = Debug { lastMark = Nothing, logMsgs = [] }
    }

exampleDebug :: World
exampleDebug =
  World
    { wid = 0
    , control = Control
        { konts = M.fromList
            [ (ContId 0, KStep (Mark (Label "start")) (ContId 1))
            , (ContId 1, KStep (Inspect QRuns) (ContId 2))
            , (ContId 2, KStep (Do (WriteRegion (RegionId 0) 0 [1,2,3])) (ContId 3))
            , (ContId 3, KStep (Mark (Label "after-write")) (ContId 4))
            , (ContId 4, KStep (Inspect QPending) (ContId 5))
            , (ContId 5, KStep (Do (ReadRegion (RegionId 0) 0 3)) (ContId 6))
            , (ContId 6, KDone)
            ]
        , runs = [mkRunItem (ContId 0)]
        , pending = M.empty
        , nextReqSeq = 0
        , procs = M.empty
        }
    , authority = Authority M.empty M.empty
    , coordination = Coordination M.empty
    , resources = Resources M.empty M.empty
    , boundary = Boundary [] []
    , debug = Debug { lastMark = Nothing, logMsgs = [] }
    }

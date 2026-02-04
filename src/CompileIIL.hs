module CompileIIL
  ( compileIIL
  ) where

import qualified Data.Map as M
import Base
import Noize
import IIL

-- Result: entry ContId + Kont store
compileIIL :: IIL -> (ContId, M.Map ContId Kont)
compileIIL iil =
  let (entry, _exit, konts) = go iil 0
  in (entry, konts)

-- go :: IIL -> nextFresh -> (entry, exit, konts)
go :: IIL -> Int -> (ContId, ContId, M.Map ContId Kont)
go expr n =
  case expr of
    DoI op ->
      let entry = ContId n
          exit  = ContId (n + 1)
          konts = M.fromList
            [ (entry, KStep (Do op) exit)
            , (exit,  KDone)
            ]
      in (entry, exit, konts)

    MarkI lab ->
      let entry = ContId n
          exit  = ContId (n + 1)
          konts = M.fromList
            [ (entry, KStep (Mark lab) exit)
            , (exit,  KDone)
            ]
      in (entry, exit, konts)

    InspectI q ->
      let entry = ContId n
          exit  = ContId (n + 1)
          konts = M.fromList
            [ (entry, KStep (Inspect q) exit)
            , (exit,  KDone)
            ]
      in (entry, exit, konts)

    Seq a b ->
      let (aEntry, aExit, aMap) = go a n
          n' = n + M.size aMap
          (bEntry, bExit, bMap) = go b n'

          -- Patch aExit to jump to bEntry
          patchedA =
            case M.lookup aExit aMap of
              Just KDone ->
                M.insert aExit (KStep (Mark (Label "fallthrough")) bEntry) aMap
              Just (KStep intent _) ->
                M.insert aExit (KStep intent bEntry) aMap
              Nothing ->
                error "compileIIL: internal error: aExit not found"

          merged = M.union patchedA bMap
      in (aEntry, bExit, merged)

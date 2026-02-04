module IIL
  ( IIL(..)
  , seqs
  ) where

import Base
--import Noize (Op)  -- uses your existing Op

data IIL
  = Seq IIL IIL
  | DoI Op
  | MarkI Label
  | InspectI Query
  deriving (Show, Eq)

-- Convenience: build a left-associated sequence from a list
seqs :: [IIL] -> IIL
seqs []     = error "seqs: empty"
seqs [x]    = x
seqs (x:xs) = Seq x (seqs xs)

-- | What a running config looks like. Also plumbing.
module Mivnixl.Eval.Value
  ( Value (..)
  ) where

import Data.Text (Text)

data Value
  = VText Text
  | VInt Int
  | VBool Bool
  | VList [Value]
  | VRecord [(Text, Value)]
  deriving (Show, Eq)

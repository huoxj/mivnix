-- | The syntax tree. You are not meant to read this file; it is plumbing.
-- One constructor per syntactic form that exists in the language.
module Mivnixl.Syntax.Expr
  ( Expr (..)
  ) where

import Data.Text (Text)

data Expr
  = EText Text
  | EInt Int
  | EBool Bool
  | EList [Expr]
  | ERecord [(Text, Expr)]
  | EVar Text
  | ELet [(Text, Expr)] Expr
  | EFn Text Expr
  | EApp Expr Expr
  -- | 'True' is @//?@ (right side wins), 'False' is @//@ (conflict is an error).
  | EMerge Bool Expr Expr
  deriving (Show)

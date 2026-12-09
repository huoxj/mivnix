-- | The syntax tree. Every node carries where it came from.
module Mivnixl.Syntax.Expr
  ( Expr (..)
  , ExprKind (..)
  ) where

import Data.Text (Text)

import Mivnixl.Syntax.Source (Span)

data Expr = Expr
  { exprSpan :: !Span
  , exprKind :: ExprKind
  }
  deriving (Show)

data ExprKind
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

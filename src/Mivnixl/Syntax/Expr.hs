{-# LANGUAGE OverloadedStrings #-}

-- | The syntax tree. Every node carries where it came from.
module Mivnixl.Syntax.Expr
  ( Expr (..)
  , ExprKind (..)
  ) where

import Data.Text (Text)

import Mivnixl.Syntax.Source (Span)
import Mivnixl.Type.Rep (Type)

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
  -- | @{ ... }@ is not recursive; @rec { ... }@ lets fields see each other.
  | ERecord Bool [(Text, Expr)]
  -- | @let x : T = e; ... in body@ -- the annotation is optional.
  | ELet [(Text, Maybe Type, Expr)] Expr
  | EVar Text
  | EFn Text Expr
  | EApp Expr Expr
  -- | 'True' is @//?@ (right side wins), 'False' is @//@ (conflict is an error).
  | EMerge Bool Expr Expr
  -- | @e : T@
  | EAnn Expr Type
  deriving (Show)

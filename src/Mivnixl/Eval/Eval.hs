{-# LANGUAGE OverloadedStrings #-}

-- | Evaluation: turn an 'Expr' into a 'Value'.
--
-- Segment 1 is deliberately naive: we evaluate eagerly, right now, in order.
-- That is wrong in two ways we will fix in segment 2 and 3 (you will feel it).
module Mivnixl.Eval.Eval
  ( Env
  , eval
  , evalTop
  ) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import Mivnixl.Eval.Value
import Mivnixl.Syntax.Expr

type Env = M.Map Text Value

evalTop :: Expr -> Either Text Value
evalTop = eval M.empty

eval :: Env -> Expr -> Either Text Value
eval env expr = case expr of

  -- Boilerplate, already done.
  EText t -> Right (VText t)
  EInt i -> Right (VInt i)
  EBool b -> Right (VBool b)
  EList es -> VList <$> traverse (eval env) es

  -- ------------------------------------------------------------------ TODO 1
  -- A record is a field name + a value for each field.
  ERecord fields -> todo "ERecord"

  -- ------------------------------------------------------------------ TODO 2
  -- Look the name up in @env@. If it is missing, give an error message that
  -- mentions the name. (In segment 3 you will want this message to say where
  -- in the file it happened; for now a plain message is enough.)
  EVar name -> todo "EVar"

  -- ------------------------------------------------------------------ TODO 3
  -- @let a = 1; b = a + 1 in body@ : evaluate each binding in turn, adding it
  -- to the environment, then evaluate the body. Non-recursive for now.
  -- Hint: 'foldl' over the bindings, threading an 'Either Text Env'.
  -- Hint: 'M.insert'.
  ELet binds body -> todo "ELet"

  -- Not yet: these are segments 2 (nothing), 4, 7.
  EFn _ _ -> notYet "functions"
  EApp _ _ -> notYet "function application"
  EMerge _ _ _ -> notYet "merge (//)"

notYet :: Text -> Either Text a
notYet w = Left ("not implemented yet: " <> w <> " (coming in a later segment)")

todo :: Text -> Either Text a
todo w = Left ("TODO (you): implement " <> w)

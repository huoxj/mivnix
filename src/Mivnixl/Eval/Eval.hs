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
import Control.Monad (foldM)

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

  ERecord fields -> VRecord <$> traverse (evalField env) fields
    where
      evalField env (name, e) = (name,) <$> eval env e

  EVar name -> case M.lookup name env of
    Just v -> Right v
    Nothing -> Left ("variable not in scope: " <> name)

  ELet binds body -> do
    env' <- foldM addBinding env binds
    eval env' body
    where
      addBinding env (name, e) = do
        v <- eval env e
        Right(M.insert name v env)

  -- Not yet: these are segments 2 (nothing), 4, 7.
  EFn _ _ -> notYet "functions"
  EApp _ _ -> notYet "function application"
  EMerge _ _ _ -> notYet "merge (//)"

notYet :: Text -> Either Text a
notYet w = Left ("not implemented yet: " <> w <> " (coming in a later segment)")

todo :: Text -> Either Text a
todo w = Left ("TODO (you): implement " <> w)

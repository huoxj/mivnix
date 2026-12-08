{-# LANGUAGE OverloadedStrings #-}

-- | Laziness: expressions are not evaluated when they are bound, only when
-- their value is actually demanded.
--
-- A thunk is "a recipe plus the kitchen it was written in": the expression,
-- and the environment it should be evaluated in. Three states, and the middle
-- one is the interesting one:
--
--   Pending     -- allocated, never forced
--   InProgress  -- currently being forced (a black hole: this is a loop)
--   Done v      -- forced, remember it forever
module Mivnixl.Eval.Eval
  ( evalTop
  ) where

import Control.Monad.State.Strict
import qualified Data.Map.Strict as M
import Data.Text (Text)

import Mivnixl.Eval.Value
import Mivnixl.Syntax.Expr

-- | An environment maps names to thunks, not to values. That single change is
-- the whole trick: binding something never evaluates it.
type Env = M.Map Text Thunk

data Thunk = Thunk
  { thunkId :: Int
  , thunkName :: Text
  , thunkEnv :: Env
  , thunkExpr :: Expr
  }

data Cell = Pending | InProgress | Done Value

data EvalState = EvalState
  { nextId :: !Int
  , cells :: M.Map Int Cell
  , stack :: [Int] -- thunks currently being forced, innermost first
  }

type Eval = StateT EvalState (Either Text)

evalTop :: Expr -> Either Text Value
evalTop e = fst <$> runStateT (eval M.empty e) (EvalState 0 M.empty [])

failEval :: Text -> Eval a
failEval = lift . Left

-- ------------------------------------------------------------------- thunks

freshId :: Eval Int
freshId = state (\s -> (nextId s, s {nextId = nextId s + 1}))

-- | Allocate a thunk for each binding, then tie the knot: every thunk's
-- environment is @env'@, which contains all of them. This is exactly what
-- makes @let@ recursive, and it is free because Haskell is lazy itself.
bindRec :: Env -> [(Text, Expr)] -> Eval Env
bindRec outer binds = do
  ids <- traverse (const freshId) binds
  let env' = M.union (M.fromList [(nm, Thunk i nm env' e) | ((nm, e), i) <- zip binds ids]) outer
  pure env'

-- | Demand the value of a thunk.
force :: Thunk -> Eval Value
force t = do
  cs <- gets cells
  case M.findWithDefault Pending (thunkId t) cs of
    Done v -> pure v
    InProgress -> failEval ("infinite loop while evaluating " <> thunkName t)
    -- ------------------------------------------------------------------ TODO
    -- You are standing at the moment where laziness actually happens.
    --
    --  1. mark this thunk InProgress and push it on the stack
    --     (hint: 'modify'', 'cells', 'stack')
    --  2. evaluate its body: 'eval (thunkEnv t) (thunkExpr t)'
    --  3. remember the result: mark it 'Done' and pop the stack
    --  4. return it
    --
    -- Why step 1 first? Because the body may demand this very thunk again,
    -- and that is the only way we can notice a loop.
    Pending -> todo "force: the Pending case"

-- --------------------------------------------------------------- evaluation

eval :: Env -> Expr -> Eval Value
eval env expr = case expr of

  EText t -> pure (VText t)
  EInt i -> pure (VInt i)
  EBool b -> pure (VBool b)

  -- shortcut: list elements are eager, configs never have self-referential
  -- lists; upgrade when that bites.
  EList es -> VList <$> traverse (eval env) es

  -- A record's fields can see each other, in any order: the fields are bound
  -- as thunks first, then demanded one by one.
  ERecord fields -> do
    env' <- bindRec env fields
    VRecord <$> traverse (\(nm, _) -> (nm,) <$> force (env' M.! nm)) fields

  EVar nm -> case M.lookup nm env of
    Nothing -> failEval ("variable not in scope: " <> nm)
    Just t -> force t

  ELet binds body -> bindRec env binds >>= \env' -> eval env' body

  -- Not yet: these are segments 4 and 7.
  EFn _ _ -> notYet "functions"
  EApp _ _ -> notYet "function application"
  EMerge _ _ _ -> notYet "merge (//)"

notYet :: Text -> Eval a
notYet w = failEval ("not implemented yet: " <> w <> " (coming in a later segment)")

todo :: Text -> Eval a
todo w = failEval ("TODO (you): " <> w)

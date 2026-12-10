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
import qualified Data.Text as T

import Mivnixl.Eval.Merge
import Mivnixl.Eval.Value
import Mivnixl.Syntax.Expr
import Mivnixl.Syntax.Source

-- | An environment maps names to thunks, not to values. That single change is
-- the whole trick: binding something never evaluates it.
type Env = M.Map Text Thunk

data Thunk = Thunk
  { thunkId :: Int
  , thunkName :: Text
  , thunkSpan :: Span
  , thunkEnv :: Env
  , thunkExpr :: Expr
  }

data Cell = Pending | InProgress | Done Value

data EvalState = EvalState
  { nextId :: !Int
  , cells :: M.Map Int Cell
  , stack :: [Thunk] -- thunks currently being forced, innermost first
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
  let env' =
        M.union
          (M.fromList [(nm, Thunk i nm (exprSpan e) env' e) | ((nm, e), i) <- zip binds ids])
          outer
  pure env'

-- | Demand the value of a thunk.
force :: Thunk -> Eval Value
force t = do
  cs <- gets cells
  case M.findWithDefault Pending (thunkId t) cs of
    Done v -> pure v
    InProgress -> cycleError t
    Pending -> do
      modify' $ \s ->
        s
          { cells = M.insert (thunkId t) InProgress (cells s)
          , stack = t : stack s
          }
      v <- eval (thunkEnv t) (thunkExpr t)
      modify' $ \s ->
        s
          { cells = M.insert (thunkId t) (Done v) (cells s)
          , stack = drop 1 (stack s)
          }
      pure v

-- | We hit a thunk that is already being forced. The stack holds everyone who
-- is currently waiting, innermost first, so the loop is that stack from the top
-- down to this thunk.
--
-- ---------------------------------------------------------------------- TODO
-- Write the two lines that dig the loop out of the stack and report it.
--
--   * 't' is the thunk we just met again; it is still on the stack.
--   * 'gets stack' gives you @[innermost, ..., outermost]@, so the loop
--     members are the ones *above* 't' in that list (they were pushed after
--     it), plus 't' itself at both ends.
--   * 'renderCycle' (below) takes the list of thunks in loop order and
--     formats it; it wants the loop to start at 't'.
--
-- Expect:
--
-- > error: circular reference
-- >   a (line 3) -> b (line 4) -> c (line 5) -> a
cycleError :: Thunk -> Eval Value
cycleError _t = do
  st <- gets stack
  let ring = _t : reverse (takeWhile (\t -> thunkId t /= thunkId _t) st)
  failEval (renderCycle ring)

renderCycle :: [Thunk] -> Text
renderCycle ring =
  "circular reference\n  "
    <> T.intercalate " -> " (map labelled ring <> closing)
  where
    closing = case ring of
      (t : _) -> [thunkName t]
      [] -> []
    labelled t = thunkName t <> " (line " <> T.pack (show (lineOf (thunkSpan t))) <> ")"

-- --------------------------------------------------------------- evaluation

eval :: Env -> Expr -> Eval Value
eval env (Expr sp kind) = case kind of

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
    Nothing -> failEval (atSpan sp ("variable not in scope: " <> nm))
    Just t -> force t

  ELet binds body -> bindRec env binds >>= \env' -> eval env' body

  -- Not yet: these are segments 4 and 7.
  EFn _ _ -> notYet "functions"
  EApp _ _ -> notYet "function application"
  EMerge rightBiased l r -> do
    lv <- eval env l
    rv <- eval env r
    let site = MergeSite (exprSpan l) (exprSpan r)
    either failEval pure (mergeValues rightBiased site [] lv rv)

notYet :: Text -> Eval a
notYet w = failEval ("not implemented yet: " <> w <> " (coming in a later segment)")

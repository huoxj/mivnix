{-# LANGUAGE OverloadedStrings #-}

-- | Unification, with a union-find over type variables.
--
-- Two tables: @parent@ links a variable to a variable (cheap, always safe), and
-- @bound@ links a variable to a real type (needs the occurs check).
module Mivnixl.Type.Unify
  ( TC
  , runTC
  , freshVar
  , unify
  , unifyAt
  , resolveType
  , failTC
  ) where

import Control.Monad (zipWithM_)
import Control.Monad.State.Strict
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Mivnixl.Syntax.Source
import Mivnixl.Type.Rep

data TCState = TCState
  { nextVar :: !Int
  , parents :: IM.IntMap Int
  -- | Invariant: never maps to a bare 'TVar'. Variable-to-variable links live
  -- in 'parents'. Keeping that true is what makes 'shallow' a single step.
  , bounds :: IM.IntMap Type
  }

type TC = StateT TCState (Either Text)

runTC :: TC a -> Either Text a
runTC m = fst <$> runStateT m (TCState 0 IM.empty IM.empty)

failTC :: Text -> TC a
failTC = lift . Left

freshVar :: TC Type
freshVar = do
  n <- gets nextVar
  modify' (\s -> s {nextVar = n + 1})
  pure (TVar n)

-- ------------------------------------------------------------------ union-find

-- | Walk to the representative of a variable, compressing the path on the way.
findVar :: Int -> TC Int
findVar i = do
  ps <- gets parents
  case IM.lookup i ps of
    Nothing -> pure i
    Just j -> do
      r <- findVar j
      modify' (\s -> s {parents = IM.insert i r (parents s)})
      pure r

-- | Resolve the top of a type: variables chase their representative and any
-- type bound to it. One level only; 'resolveType' goes all the way down.
shallow :: Type -> TC Type
shallow (TVar i) = do
  r <- findVar i
  bs <- gets bounds
  case IM.lookup r bs of
    Just t -> pure t
    Nothing -> pure (TVar r)
shallow t = pure t

resolveType :: Type -> TC Type
resolveType t = do
  t' <- shallow t
  case t' of
    TVar i -> pure (TVar i)
    TCon n ts -> TCon n <$> traverse resolveType ts
    TFun a b -> TFun <$> resolveType a <*> resolveType b
    TRec fs -> TRec <$> traverse (\(k, v) -> (k,) <$> resolveType v) fs

-- ------------------------------------------------------------------ occurs check

-- | Bind a variable to a type, but only if that would not make the type
-- infinite: @a = a -> b@ has no finite solution.
occursBind :: Int -> Type -> TC ()
occursBind i t = case t of
  -- Would break the 'bounds' invariant: aliases belong in 'parents'.
  TVar _ -> failTC "internal error: tried to bind a variable to a variable"
  _ -> do
    r <- findVar i
    bad <- occursIn r t
    if bad
      then failTC ("infinite type: " <> renderType (TVar r) <> " occurs in " <> renderType t)
      else modify' (\s -> s {bounds = IM.insert r t (bounds s)})

-- | Does variable @i@ appear anywhere inside @t@?
-- > let f = fn(x) => x x; in f
-- > error: ... infinite type: a occurs in a -> b
occursIn :: Int -> Type -> TC Bool
occursIn i t = do
  t' <- shallow t
  case t' of
    TVar j -> pure (i == j)
    TCon _ xs -> anyOccursIn xs
    TFun a r -> anyOccursIn [a, r]
    TRec fs -> anyOccursIn (fmap snd fs)
  where
    anyOccursIn :: [Type] -> TC Bool
    anyOccursIn xs = fmap or (mapM (occursIn i) xs)

-- -------------------------------------------------------------------- unify

unify :: Type -> Type -> TC ()
unify a b = do
  a' <- shallow a
  b' <- shallow b
  case (a', b') of
    (TVar i, TVar j)
      | i == j -> pure ()
      | otherwise -> modify' (\s -> s {parents = IM.insert i j (parents s)})
    (TVar i, _) -> occursBind i b'
    (_, TVar j) -> occursBind j a'
    (TCon n xs, TCon m ys)
      | n == m && length xs == length ys -> zipWithM_ unify xs ys
      | otherwise -> mismatch a' b'
    (TFun a1 a2, TFun b1 b2) -> unify a1 b1 >> unify a2 b2
    (TRec fa, TRec fb)
      | map fst (sortOn fst fa) == map fst (sortOn fst fb) ->
          zipWithM_ (\(_, x) (_, y) -> unify x y) (sortOn fst fa) (sortOn fst fb)
      | otherwise -> mismatch a' b'
    _ -> mismatch a' b'

mismatch :: Type -> Type -> TC a
mismatch a b =
  failTC ("type mismatch: expected " <> renderType a <> ", got " <> renderType b)

-- | Unify, but blame a source position.
unifyAt :: Span -> Type -> Type -> TC ()
unifyAt sp a b = unify a b `catchTC` \msg -> failTC (atSpan sp msg)

catchTC :: TC a -> (Text -> TC a) -> TC a
catchTC m h = do
  st <- get
  case runStateT m st of
    Left e -> h e
    Right (x, st') -> put st' >> pure x

{-# LANGUAGE OverloadedStrings #-}

-- | Bidirectional type checking.
--
-- Two directions, and the difference is what you already know or have to
-- find out:
--
--   infer env e      -> TC Type     we must come up with the type
--   check env e t    -> TC ()       someone told us @t@, verify it
--
-- The reason to have both: in check mode the *shape* of @t@ can be pushed
-- into @e@. For a function body that means the parameter gets a type for
-- free; in infer mode it would have to be guessed.
--
-- No generalisation yet: every @let@ binding is monomorphic, so a binding has
-- one type for the whole file.
module Mivnixl.Type.Infer
  ( checkProgram
  ) where

import Control.Monad (forM, zipWithM_)
import qualified Data.Map.Strict as M
import Data.Text (Text)

import Mivnixl.Syntax.Expr
import Mivnixl.Syntax.Source
import Mivnixl.Type.Rep
import Mivnixl.Type.Unify

type Env = M.Map Text Type

checkProgram :: Expr -> Either Text ()
checkProgram e = runTC (infer M.empty e >> pure ())

-- -------------------------------------------------------------------- infer

infer :: Env -> Expr -> TC Type
infer env (Expr sp kind) = case kind of

  EText _ -> pure tText
  EInt _ -> pure tInt
  EBool _ -> pure tBool

  EList es -> do
    a <- freshVar
    mapM_ (\e -> check env e a) es
    pure (tList a)

  ERecord rec fields
    | rec -> do
        -- recursive: every field gets a hole first, so siblings are visible
        holes <- traverse (const freshVar) fields
        let env' = M.union (M.fromList (zip (map fst fields) holes)) env
        _ <- forM (zip fields holes) $ \((_, v), hole) -> infer env' v >>= unifyAt sp hole
        TRec <$> traverse (\((k, _), hole) -> (k,) <$> resolveType hole) (zip fields holes)
    | otherwise -> TRec <$> traverse (\(k, v) -> (k,) <$> infer env v) fields

  EVar n -> case M.lookup n env of
    Just t -> pure t
    Nothing -> failTC (atSpan sp ("variable not in scope: " <> n))

  EAnn e t -> check env e t >> pure t

  ELet binds body -> do
    env' <- inferLet env sp binds
    infer env' body

  EFn param body -> do
    a <- freshVar
    b <- infer (M.insert param a env) body
    pure (TFun a b)

  -- ------------------------------------------------------------------ TODO 1
  -- Applying a function. Three steps, and the third one is the new idea:
  --
  --   * the function has some type @tf@
  --   * the argument has some type @ta@
  --   * @tf@ must be @ta -> result@ for a fresh @result@
  --
  -- 'freshVar', 'unifyAt' and 'sp' are all you need.
  EApp _ _ -> todo "infer: EApp"

  -- shortcut: merge stays untyped until schema types exist (segment 6), so it
  -- can be applied to anything and produces something unknown.
  EMerge {} -> freshVar

-- | @let ... in ...@: every binding gets a hole first, then the holes are
-- filled in. Binding the holes before looking at the bodies is what lets a
-- binding refer to itself and to its siblings.
inferLet :: Env -> Span -> [(Text, Maybe Type, Expr)] -> TC Env
inferLet env sp binds = do
  holes <- traverse (const freshVar) binds
  let env' = M.union (M.fromList (zip (map (\(n, _, _) -> n) binds) holes)) env
  zipWithM_ (one env') binds holes
  pure env'
  where
    one env' (_, Just t, rhs) hole = unifyAt sp t hole >> check env' rhs t
    one env' (_, Nothing, rhs) hole = infer env' rhs >>= unifyAt sp hole

-- -------------------------------------------------------------------- check

check :: Env -> Expr -> Type -> TC ()
check env (Expr sp kind) expected = case kind of
  EFn param body -> do
    e' <- resolveType expected
    (a, b) <- case e' of
      TFun a b -> pure (a, b)
      _ -> do
        a <- freshVar
        b <- freshVar
        unifyAt sp (TFun a b) e'
        pure (a, b)
    check (M.insert param a env) body b

  EList es -> do
    e' <- resolveType expected
    a <- case e' of
      TCon "List" [a] -> pure a
      _ -> do
        a <- freshVar
        unifyAt sp (tList a) e'
        pure a
    mapM_ (\e -> check env e a) es

  -- Records are closed: every field in the literal must exist in the expected
  -- type, with the same type, and nothing may be missing.
  ERecord rec fields | not rec -> do
    e' <- resolveType expected
    case e' of
      TRec schema -> do
        _ <- forM fields $ \(k, v) -> case lookup k schema of
          Just t -> check env v t
          Nothing -> failTC (atField sp k "unknown field in record type")
        let missing = [k | (k, _) <- schema, k `notElem` map fst fields]
        case missing of
          [] -> pure ()
          _ -> failTC (atSpan sp ("missing field" <> plural missing <> ": " <> commas missing))
      _ -> fallback

  _ -> fallback
  where
    fallback = do
      actual <- infer env (Expr sp kind)
      unifyAt sp expected actual

atField :: Span -> Text -> Text -> Text
atField sp k msg = atSpan sp (msg <> " `" <> k <> "`")

plural :: [Text] -> Text
plural [_] = ""
plural _ = "s"

commas :: [Text] -> Text
commas = foldr1 (\a b -> a <> ", " <> b)

todo :: Text -> TC a
todo w = failTC ("TODO (you): " <> w)

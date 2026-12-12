{-# LANGUAGE OverloadedStrings #-}

-- | Types, and how to print them back at a human.
module Mivnixl.Type.Rep
  ( Type (..)
  , tInt
  , tText
  , tBool
  , tAction
  , tList
  , renderType
  ) where

import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

-- | @TVar@ is a hole to be filled in later; the number is its identity.
-- Records are closed: no "and maybe other fields".
data Type
  = TVar !Int
  | TCon Text [Type]
  | TFun Type Type
  | TRec [(Text, Type)]
  deriving (Eq, Show)

tInt, tText, tBool, tAction :: Type
tInt = TCon "Int" []
tText = TCon "Text" []
tBool = TCon "Bool" []
tAction = TCon "Action" []

tList :: Type -> Type
tList t = TCon "List" [t]

-- | Print a type, naming holes @a@, @b@, @c@ in order of appearance.
renderType :: Type -> Text
renderType t = go t
  where
    go (TVar i) = nameOf i
    go (TCon "List" [x]) = "List " <> atom x
    go (TCon n []) = n
    go (TCon n ts) = n <> " " <> T.intercalate " " (map atom ts)
    go (TFun a b) = atom a <> " -> " <> go b
    go (TRec fs) = "{" <> T.intercalate ", " [k <> " : " <> go v | (k, v) <- fs] <> "}"

    atom x@(TFun _ _) = "(" <> go x <> ")"
    atom x@(TRec _) = "(" <> go x <> ")"
    atom x = go x

    nameOf i = case lookup i (zip (nub (typeVars t)) letters) of
      Just n -> n
      Nothing -> "?"

    letters = map T.singleton ['a' .. 'z'] ++ map (\c -> T.pack [c, '0']) ['a' .. 'z']

typeVars :: Type -> [Int]
typeVars (TVar i) = [i]
typeVars (TCon _ ts) = concatMap typeVars ts
typeVars (TFun a b) = typeVars a ++ typeVars b
typeVars (TRec fs) = concatMap (typeVars . snd) fs

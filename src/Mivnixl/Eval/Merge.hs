{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-} -- the stub below does not use them yet

-- | Deep merge of two values. Pure: no forcing, no thunks, just two already
-- computed values and a decision.
module Mivnixl.Eval.Merge
  ( MergeSite (..)
  , mergeValues
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Mivnixl.Eval.Value
import Mivnixl.Syntax.Source

-- | Where the two operands of this merge came from. Reported when a leaf
-- conflict happens, so the user can see both sides.
data MergeSite = MergeSite
  { siteLeft :: Span
  , siteRight :: Span
  }

-- | @mergeValues rightBiased site path l r@
--
-- @path@ is the field path walked so far, outermost first, used only for error
-- messages. It is the only part of this function you cannot guess from the
-- signature.
--
-- @rightBiased@ is 'True' for @//?@ and 'False' for @//@.
--
-- ---------------------------------------------------------------------- TODO
-- The rules, in order:
--
--   1. both are 'VRecord': merge key by key. Keys in only one side are kept
--      as they are. Keys in both recurse with the path extended by the key.
--      (hint: 'Data.List.lookup')
--   2. @rightBiased@: the right value wins.
--   3. equal values ('==', free from the 'Eq' instance): keep either.
--   4. otherwise: 'mergeConflict' reports and fails.
--
-- Watch the output order: keep the left record's field order, then append the
-- fields that only the right side has. Our lowerer sorts anyway, but a stable
-- merge makes the error messages and diffs readable.
mergeValues :: Bool -> MergeSite -> [Text] -> Value -> Value -> Either Text Value
mergeValues rb site path lvalue rvalue = case (lvalue, rvalue) of
  (VRecord lfs, VRecord rfs) -> let 
    base = traverse walk lfs where
      walk (k, lv) = case lookup k rfs of
        Just rv -> case mergeValues rb site (path ++ [k]) lv rv of
          Left err -> Left err
          Right v -> Right (k, v)
        Nothing -> Right (k, lv)
    extra = filter (\(k, _) -> lookup k lfs == Nothing) rfs
    in case base of
      Right goodbase -> Right $ VRecord $ goodbase ++ extra
      Left err -> Left err
  (_, _) -> if rb || lvalue == rvalue then Right rvalue
    else Left (mergeConflict site path lvalue rvalue)


-- | @merge conflict at opts.window.width@, with both sides and where they came
-- from. Values are rendered short on purpose: this is an error message.
mergeConflict :: MergeSite -> [Text] -> Value -> Value -> Text
mergeConflict site path l r =
  "merge conflict at "
    <> fieldPath path
    <> "\n  left  ("
    <> describeSpan (siteLeft site)
    <> ") = "
    <> renderValue l
    <> "\n  right ("
    <> describeSpan (siteRight site)
    <> ") = "
    <> renderValue r

fieldPath :: [Text] -> Text
fieldPath [] = "<root>"
fieldPath parts = T.intercalate "." parts

renderValue :: Value -> Text
renderValue (VText t) = "\"" <> t <> "\""
renderValue (VInt i) = T.pack (show i)
renderValue (VBool True) = "true"
renderValue (VBool False) = "false"
renderValue (VList vs) = "[" <> T.intercalate ", " (map renderValue vs) <> "]"
renderValue (VRecord fs) = "{" <> T.intercalate ", " (map fst fs) <> "}"

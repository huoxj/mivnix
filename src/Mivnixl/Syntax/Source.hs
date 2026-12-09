{-# LANGUAGE OverloadedStrings #-}

-- | Source positions. Plumbing, but every diagnostic depends on it.
module Mivnixl.Syntax.Source
  ( LineCol (..)
  , Span (..)
  , fromSourcePos
  , lineOf
  , spanJoin
  , atSpan
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Text.Parsec.Pos (SourcePos, sourceColumn, sourceLine)

data LineCol = LineCol {lcLine :: !Int, lcCol :: !Int}
  deriving (Eq, Show)

data Span = Span {spanStart :: !LineCol, spanEnd :: !LineCol}
  deriving (Eq, Show)

fromSourcePos :: SourcePos -> LineCol
fromSourcePos p = LineCol (sourceLine p) (sourceColumn p)

lineOf :: Span -> Int
lineOf = lcLine . spanStart

spanJoin :: Span -> Span -> Span
spanJoin a b = Span (spanStart a) (spanEnd b)

-- | Prefix a message with a position: @line 4, column 13: ...@
atSpan :: Span -> Text -> Text
atSpan sp msg =
  "line " <> tshow (lcLine (spanStart sp)) <> ", column " <> tshow (lcCol (spanStart sp)) <> ": " <> msg

tshow :: Int -> Text
tshow = T.pack . show

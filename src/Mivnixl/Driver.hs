{-# LANGUAGE OverloadedStrings #-}

-- | Glue: file in, Lua file out. Plumbing.
module Mivnixl.Driver
  ( checkFile
  , buildFile
  ) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Text.Parsec (ParseError, errorPos, sourceColumn, sourceLine)

import Mivnixl.Eval.Eval (evalTop)
import Mivnixl.Eval.Value (Value)
import Mivnixl.Lower (lowerConfig)
import Mivnixl.Syntax.Parser (parseConfig)

load :: FilePath -> IO (Either T.Text Value)
load path = do
  src <- TIO.readFile path
  pure $ case parseConfig path src of
    Left err -> Left (renderParseError src err)
    Right ast -> evalTop ast

checkFile :: FilePath -> IO (Either T.Text ())
checkFile p = fmap (either Left (const (Right ()))) (load p)

buildFile :: FilePath -> FilePath -> IO (Either T.Text ())
buildFile src out = do
  r <- load src
  case r of
    Left e -> pure (Left e)
    Right v -> do
      createDirectoryIfMissing True (takeDirectory out)
      TIO.writeFile out (lowerConfig v)
      pure (Right ())

-- | @path:line:col: message@ plus the offending line and a caret.
renderParseError :: T.Text -> ParseError -> T.Text
renderParseError src err =
  T.pack (show err) <> "\n" <> lineAndCaret
  where
    pos = errorPos err
    theLine = case lines (T.unpack src) of
      ls | ln >= 1 && ln <= length ls -> ls !! (ln - 1)
         | otherwise -> ""
    ln = sourceLine pos
    col = sourceColumn pos
    pad = replicate (max 0 (col - 1)) ' '
    lineAndCaret = T.pack (theLine <> "\n" <> pad <> "^")

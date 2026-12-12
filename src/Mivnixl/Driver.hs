{-# LANGUAGE OverloadedStrings #-}

-- | Glue: file in, Lua file out. Plumbing.
--
-- @check@ is static: parse + type check. @build@ additionally evaluates and
-- lowers, so runtime problems (cycles) only show up there.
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
import Mivnixl.Lower (lowerConfig)
import Mivnixl.Syntax.Expr (Expr)
import Mivnixl.Syntax.Parser (parseConfig)
import Mivnixl.Type.Infer (checkProgram)

loadAst :: FilePath -> IO (Either T.Text Expr)
loadAst path = do
  src <- TIO.readFile path
  pure $ case parseConfig path src of
    Left err -> Left (renderParseError src err)
    Right ast -> ast <$ checkProgram ast

checkFile :: FilePath -> IO (Either T.Text ())
checkFile p = fmap (either Left (const (Right ()))) (loadAst p)

buildFile :: FilePath -> FilePath -> IO (Either T.Text ())
buildFile src out = do
  r <- loadAst src
  case r of
    Left e -> pure (Left e)
    Right ast -> case evalTop ast of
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

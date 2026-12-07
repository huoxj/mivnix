{-# LANGUAGE OverloadedStrings #-}

-- | Lexer + parser in one go (parsec does both). Plumbing: you do not need
-- to read this file. It turns source text into 'Expr'.
module Mivnixl.Syntax.Parser
  ( parseConfig
  ) where

import Control.Monad (void)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Parsec
import Text.Parsec.Text (Parser)

import Mivnixl.Syntax.Expr

parseConfig :: FilePath -> Text -> Either ParseError Expr
parseConfig name = parse (ws *> pExpr <* eof) name

-- ---------------------------------------------------------------- whitespace

ws :: Parser ()
ws = skipMany (void (satisfy isSpace) <|> comment)
  where
    comment = void (char '#') *> skipMany (void (satisfy (/= '\n')))

tok :: Parser a -> Parser a
tok p = p <* ws

symbol :: Text -> Parser ()
symbol s = tok (void (string (T.unpack s)))

reserved :: [Text]
reserved = ["let", "in", "fn", "true", "false", "import", "record", "class", "instance", "deriving"]

identChar :: Char -> Bool
identChar c = isAlphaNum c || c == '_' || c == '\'' || c == '-'

ident :: Parser Text
ident = tok $ do
  c <- satisfy (\c -> isAlpha c || c == '_')
  cs <- many (satisfy identChar)
  pure (T.pack (c : cs))

varName :: Parser Text
varName = tok $ try $ do
  n <- ident
  if n `elem` reserved then fail ("reserved word: " ++ T.unpack n) else pure n

-- ------------------------------------------------------------------- grammar

pExpr :: Parser Expr
pExpr = pLet <|> pMerge

pLet :: Parser Expr
pLet = do
  try (keyword "let")
  bs <- pBind `sepBy1` tok (void (oneOf ";,"))
  _ <- optional (tok (void (oneOf ";,")))
  keyword "in"
  ELet bs <$> pExpr

pBind :: Parser (Text, Expr)
pBind = do
  n <- varName
  symbol "="
  (n,) <$> pExpr

pMerge :: Parser Expr
pMerge = chainl1 pApp pOp
  where
    -- //? must be tried before //
    pOp = (EMerge True <$ try (symbol "//?")) <|> (EMerge False <$ symbol "//")

pApp :: Parser Expr
pApp = do
  f <- pAtom
  as <- many pAtom
  pure (foldl EApp f as)

pAtom :: Parser Expr
pAtom = pRecord <|> pList <|> pParen <|> pText <|> pInt <|> pBool <|> pFn <|> (EVar <$> varName)

pRecord :: Parser Expr
pRecord = do
  symbol "{"
  fs <- many (try (pField <* optional (tok (void (oneOf ",;"))) <* ws))
  symbol "}"
  pure (ERecord fs)
  where
    pField = do
      n <- pFieldName
      symbol "="
      (n,) <$> pExpr

-- | Field names may be bare identifiers or quoted strings (for keys with dots etc).
pFieldName :: Parser Text
pFieldName = pStringLit <|> ident

pList :: Parser Expr
pList = do
  symbol "["
  es <- pExpr `sepBy` tok (void (char ','))
  _ <- optional (tok (void (char ',')))
  symbol "]"
  pure (EList es)

pParen :: Parser Expr
pParen = do
  symbol "("
  e <- pExpr
  symbol ")"
  pure e

pBool :: Parser Expr
pBool = (EBool True <$ keyword "true") <|> (EBool False <$ keyword "false")

pInt :: Parser Expr
pInt = tok $ do
  ds <- many1 (satisfy isDigit)
  pure (EInt (read ds))

pText :: Parser Expr
pText = EText <$> pStringLit

pStringLit :: Parser Text
pStringLit = tok $ do
  _ <- char '"'
  cs <- many (escaped <|> satisfy (/= '"'))
  _ <- char '"'
  pure (T.pack cs)
  where
    escaped = do
      _ <- char '\\'
      c <- anyChar
      pure $ case c of
        'n' -> '\n'
        't' -> '\t'
        'r' -> '\r'
        '0' -> '\0'
        _ -> c

pFn :: Parser Expr
pFn = do
  keyword "fn"
  symbol "("
  x <- varName
  symbol ")"
  symbol "=>"
  EFn x <$> pExpr

keyword :: Text -> Parser ()
keyword k = tok $ void $ try $ string (T.unpack k) *> notFollowedBy (satisfy identChar)

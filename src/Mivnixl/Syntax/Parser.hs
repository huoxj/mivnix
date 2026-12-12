{-# LANGUAGE OverloadedStrings #-}

-- | Lexer + parser in one go (parsec does both). Plumbing: you do not need
-- to read this file. It turns source text into 'Expr', with spans filled in.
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
import Mivnixl.Syntax.Source
import Mivnixl.Type.Rep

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

sepTok :: Parser ()
sepTok = tok (void (oneOf ";,"))

reserved :: [Text]
reserved = ["let", "in", "fn", "rec", "true", "false", "import", "record", "class", "instance", "deriving"]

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

keyword :: Text -> Parser ()
keyword k = tok $ void $ try $ string (T.unpack k) *> notFollowedBy (satisfy identChar)

-- | Wrap whatever this production returns with the span it occupied.
at :: Parser ExprKind -> Parser Expr
at p = do
  s <- getPosition
  k <- p
  en <- getPosition
  pure (Expr (Span (fromSourcePos s) (fromSourcePos en)) k)

mk :: Span -> ExprKind -> Expr
mk = Expr

-- ------------------------------------------------------------------- grammar

pExpr :: Parser Expr
pExpr = pLet <|> pAnnot

-- | @e : T@. Loose, so it can wrap a whole expression: @{ a = 1 : Int }@.
pAnnot :: Parser Expr
pAnnot = do
  e <- pMerge
  mt <- optionMaybe (symbol ":" *> pType)
  case mt of
    Nothing -> pure e
    Just t -> do
      en <- getPosition
      pure (Expr (Span (spanStart (exprSpan e)) (fromSourcePos en)) (EAnn e t))

pLet :: Parser Expr
pLet = at $ do
  try (keyword "let")
  bs <- pBind `sepEndBy1` sepTok
  keyword "in"
  ELet bs <$> pExpr

pBind :: Parser (Text, Maybe Type, Expr)
pBind = do
  n <- varName
  mt <- optionMaybe (symbol ":" *> pType)
  symbol "="
  (n, mt,) <$> pExpr

pMerge :: Parser Expr
pMerge = pApp >>= go
  where
    go l =
      ( do
          op <- pOp
          r <- pApp
          go (mk (spanJoin (exprSpan l) (exprSpan r)) (op l r))
      )
        <|> pure l
    -- //? must be tried before //
    pOp = (EMerge True <$ try (symbol "//?")) <|> (EMerge False <$ symbol "//")

pApp :: Parser Expr
pApp = pAtom >>= go
  where
    go fn =
      ( do
          a <- pAtom
          go (mk (spanJoin (exprSpan fn) (exprSpan a)) (EApp fn a))
      )
        <|> pure fn

pAtom :: Parser Expr
pAtom = pParen <|> at (pRecord <|> pList <|> pText <|> pInt <|> pBool <|> pFn <|> (EVar <$> varName))

pParen :: Parser Expr
pParen = do
  symbol "("
  e <- pExpr
  symbol ")"
  pure e

pRecord :: Parser ExprKind
pRecord = do
  rec <- optionMaybe (keyword "rec")
  symbol "{"
  fs <- pField `sepEndBy` sepTok
  symbol "}"
  pure (ERecord (maybe False (const True) rec) fs)
  where
    pField = do
      n <- pFieldName
      symbol "="
      (n,) <$> pExpr

-- | Field names may be bare identifiers or quoted strings (for keys with dots etc).
pFieldName :: Parser Text
pFieldName = pStringLit <|> ident

pList :: Parser ExprKind
pList = do
  symbol "["
  es <- pExpr `sepEndBy` tok (void (char ','))
  symbol "]"
  pure (EList es)

pBool :: Parser ExprKind
pBool = (EBool True <$ keyword "true") <|> (EBool False <$ keyword "false")

pInt :: Parser ExprKind
pInt = tok $ do
  ds <- many1 (satisfy isDigit)
  pure (EInt (read ds))

pText :: Parser ExprKind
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

pFn :: Parser ExprKind
pFn = do
  keyword "fn"
  symbol "("
  x <- varName
  symbol ")"
  symbol "=>"
  EFn x <$> pExpr

-- ---------------------------------------------------------------- type syntax

pType :: Parser Type
pType = do
  a <- pTypeAtom
  marr <- optionMaybe (symbol "->" *> pType) -- right associative
  pure (maybe a (TFun a) marr)

pTypeAtom :: Parser Type
pTypeAtom =
  (TCon "Int" [] <$ keyword "Int")
    <|> (TCon "Text" [] <$ keyword "Text")
    <|> (TCon "Bool" [] <$ keyword "Bool")
    <|> (TCon "Action" [] <$ keyword "Action")
    <|> (tList <$> (keyword "List" *> pTypeAtom))
    <|> pRecordType
    <|> (symbol "(" *> pType <* symbol ")")

pRecordType :: Parser Type
pRecordType = do
  symbol "{"
  fs <- pTypeField `sepEndBy` sepTok
  symbol "}"
  pure (TRec fs)
  where
    pTypeField = do
      n <- pFieldName
      symbol ":"
      (n,) <$> pType

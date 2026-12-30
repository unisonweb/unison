{-# LANGUAGE OverloadedStrings #-}

-- | Shared anonymous records. The prefix distinguishes these from effect
-- lists, blocks, and documentation literals in the individual grammars.
module Unison.Syntax.Surface.Record (fields, rowFields, render) where

import Data.Char (isAlphaNum)
import Data.Map qualified as Map
import Data.Text qualified as Text
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char.Lexer qualified as L
import Unison.Prelude
import Unison.Reference (Reference)
import Unison.Util.Pretty (Pretty)
import Unison.Util.Pretty qualified as PP
import Unison.Util.SyntaxText qualified as S

type Parser = P.Parsec Void String

fields :: Parser () -> Parser a -> Parser (Map Text a)
fields sc value = L.symbol sc "@{" *> entries sc value <* L.symbol sc "}"

rowFields :: Parser () -> Parser a -> Parser (Map Text a, Maybe a)
rowFields sc value = do
  _ <- L.symbol sc "@{"
  fs <- entries sc value
  row <- optional (L.symbol sc "|" *> value)
  _ <- L.symbol sc "}"
  pure (fs, row)

entries :: Parser () -> Parser a -> Parser (Map Text a)
entries sc value = do
  pairs <- entry `P.sepBy` L.symbol sc ","
  let result = Map.fromList pairs
  when (Map.size result /= length pairs) (fail "duplicate record field")
  pure result
  where
    entry = do
      key <- L.lexeme sc (P.takeWhile1P (Just "field name") (\c -> isAlphaNum c || c `elem` ("_!'" :: String)))
      _ <- L.symbol sc ":"
      (Text.pack key,) <$> value

type Doc = Pretty (S.SyntaxText' Reference)

render :: (a -> Doc) -> Map Text a -> Maybe a -> Doc
render pp fs row =
  "@{" <> PP.sep ", " (map field (Map.toAscList fs)) <> foldMap ((" | " <>) . pp) row <> "}"
  where
    field (name, value) = PP.withSyntax (S.RecordFieldName name) (PP.text name) <> PP.withSyntax S.RecordFieldValueColon ": " <> pp value

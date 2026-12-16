{-# LANGUAGE OverloadedStrings #-}

module Unison.Syntax.TypeParser
  ( computationType,
    effectList,
    valueType,
    valueTypeLeaf,
  )
where

import Control.Monad.Reader (asks)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Text.Megaparsec qualified as P
import Unison.ABT qualified as ABT
import Unison.Builtin.Decls qualified as DD
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann (..))
import Unison.Prelude
import Unison.Syntax.Lexer qualified as L
import Unison.Syntax.Lexer.Unison qualified as LU
import Unison.Syntax.Name qualified as Name (toText, toVar)
import Unison.Syntax.Parser
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Var (Var)

-- A parsed type is annotated with its starting and ending position in the
-- source text.
type TypeP v m = P v m (Type v Ann)

-- Value types cannot have effects, unless those effects appear to
-- the right of a function arrow:
--   valueType ::= Int | Text | App valueType valueType | Arrow valueType computationType
valueType :: (Monad m, Var v) => TypeP v m
valueType = do
  enabled <- asks allowImplicitSyntax
  if enabled then forAll qualifiedType <|> qualifiedType else forAll type1 <|> type1

-- Parse the entire context speculatively, so ordinary parentheses and tuples
-- retain their existing meaning when there is no constraint arrow.
qualifiedType :: (Monad m, Var v) => TypeP v m
qualifiedType = do
  constraints <- optional (P.try context)
  body <- case constraints of
    Nothing -> type1
    Just _ -> computationType
  pure (foldr (\c rest -> Type.implicitArrow (ann c <> ann rest) c rest) body (fromMaybe [] constraints))
  where
    context = do
      constraints <- P.try parenthesized <|> single
      _ <- queryToken \case
        LU.SymbolyId (HQ'.NameOnly name) | Name.toText name == "=>" -> Just ()
        _ -> Nothing
      pure constraints
    single =
      type2 >>= \case
        DD.TupleType' _ -> empty
        typ -> pure [typ]
    parenthesized = do
      _ <- openBlockWith "("
      _ <- optional semi
      constraints <- sepBy1 (P.try (optional semi *> reserved "," <* optional semi)) type2
      _ <- optional semi
      _ <- closeBlock
      pure constraints

-- Computation
-- computationType ::= [{effect*}] valueType
computationType :: (Monad m, Var v) => TypeP v m
computationType = P.try effect <|> valueType

valueTypeLeaf :: (Monad m, Var v) => TypeP v m
valueTypeLeaf =
  tupleOrParenthesizedType valueType <|> typeAtom <|> sequenceTyp <|> recordType

-- Examples: Optional, Optional#abc, woot, #abc
typeAtom :: (Monad m, Var v) => TypeP v m
typeAtom =
  hqPrefixId >>= \tok -> case L.payload tok of
    HQ.NameOnly n -> pure $ Type.var (ann tok) (Name.toVar n)
    hq -> do
      names <- asks names
      let matches = Names.lookupHQType Names.IncludeSuffixes hq names
      if Set.size matches /= 1
        then P.customFailure (UnknownType tok matches)
        else pure $ Type.ref (ann tok) (Set.findMin matches)

type1 :: (Monad m, Var v) => TypeP v m
type1 = arrow type2a

type2a :: (Monad m, Var v) => TypeP v m
type2a = delayed <|> type2

delayed :: (Monad m, Var v) => TypeP v m
delayed = do
  q <- reserved "'"
  t <- P.try effect <|> (pt <$> type2a)
  pure $
    Type.arrow
      (Ann (L.start q) (end $ ann t))
      (DD.thunkArgType (ann q))
      t
  where
    -- if no abilities listed on 't, assume '{} t
    pt t = Type.effect (ann t) [] t

type2 :: (Monad m, Var v) => TypeP v m
type2 = do
  hd <- valueTypeLeaf
  tl <- many (P.try effectList <|> valueTypeLeaf)
  pure $ foldl' (\a b -> Type.app (ann a <> ann b) a b) hd tl

-- ex : {State Text, IO} (List Int)
effect :: (Monad m, Var v) => TypeP v m
effect = do
  es <- effectList
  t <- type2
  pure (Type.effect1 (ann es <> ann t) es t)

effectList :: (Monad m, Var v) => TypeP v m
effectList = do
  open <- openBlockWith "{"
  es <- sepBy (reserved ",") valueType
  close <- closeBlock
  pure $ Type.effects (ann open <> ann close) es

sequenceTyp :: (Monad m, Var v) => TypeP v m
sequenceTyp = do
  open <- openBlockWith "["
  t <- valueType
  close <- closeBlock
  let a = ann open <> ann close
  pure $ Type.app a (Type.list a) t

tupleOrParenthesizedType :: (Var v) => TypeP v m -> TypeP v m
tupleOrParenthesizedType rec = do
  (spanAnn, ty) <- tupleOrParenthesized rec DD.unitType pair
  pure (ty {ABT.annotation = ABT.annotation ty <> spanAnn})
  where
    pair t1 t2 =
      let a = ann t1 <> ann t2
       in Type.app a (Type.app (ann t1) (DD.pairType a) t1) t2

recordType :: (Monad m, Var v) => TypeP v m
recordType = do
  open <- openBlockWith "{"
  fields <- sepBy (reserved ",") recordField
  fb <-
    optional (reserved "|") >>= \case
      Nothing -> pure Type.NoExtraFields
      Just _bar -> Type.HasExtraFields <$> valueType
  close <- closeBlock
  checkForDuplicateRecordFields (fst <$> fields)
  let a = ann open <> ann close
  -- `{ a: Nat | { b: Text | r } }` is the same type as `{ a: Nat, b: Text | r }`,
  -- so flatten it here to keep a single canonical form.
  pure $ Type.normalize $ Type.record a fb (Map.fromList (first L.payload <$> fields))
  where
    recordField = do
      nameTok <- recordFieldName
      _ <- reserved ":"
      t <- valueType
      pure (nameTok, t)

--  valueType ::= ... | Arrow valueType computationType
arrow :: (Monad m, Var v) => TypeP v m -> TypeP v m
arrow rec =
  let eff = mkArr <$> optional (P.try effectList)
      mkArr Nothing a b = Type.arrow (ann a <> ann b) a b
      mkArr (Just es) a b = Type.arrow (ann a <> ann b) a (Type.effect1 (ann es <> ann b) es b)
   in chainr1 (P.try effect <|> rec) (reserved "->" *> eff)

-- "forall a b . List a -> List b -> Maybe Text"
forAll :: (Var v) => TypeP v m -> TypeP v m
forAll rec = do
  kw <- reserved "forall" <|> reserved "∀"
  vars <- fmap (fmap L.payload) . some $ prefixDefinitionName
  _ <- reserved "."
  t <- rec
  pure $ Type.foralls (ann kw <> ann t) vars t

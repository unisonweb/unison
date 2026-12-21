{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Unison.Syntax.Parser
  ( Annotated (..),
    Err,
    Error (..),
    -- FIXME: Don’t export the data constructor
    Input (..),
    P,
    ParsingEnv (..),
    UniqueName (..),
    anyToken,
    blank,
    bytesToken,
    chainl1,
    chainr1,
    chainl1Accum,
    character,
    closeBlock,
    optionalCloseBlock,
    doc,
    failCommitted,
    failureIf,
    hqInfixId,
    hqPrefixId,
    importRelativeSymbolyId,
    importRelativeWordyId,
    importSymbolyId,
    importWordyId,
    label,
    matchToken,
    mkAnn,
    numeric,
    openBlock,
    openBlockWith,
    peekAny,
    positionalVar,
    prefixDefinitionName,
    prefixTermName,
    queryToken,
    reserved,
    resolveUniqueTypeGuid,
    root,
    rootFile,
    run',
    run,
    runFile,
    runFile',
    recordGivenVar,
    getGivenVars,
    recordClassDeclVar,
    getClassDeclVars,
    ParserState (..),
    semi,
    Unison.Syntax.Parser.seq,
    Unison.Syntax.Parser.seq',
    sepBy,
    sepBy1,
    string,
    symbolyDefinitionName,
    tok,
    tokenToPair,
    tupleOrParenthesized,
    uniqueBase32Namegen,
    uniqueName,
    varOrNullaryConstructor,
    wordyDefinitionName,
    wordyPatternName,
    recordFieldName,
    recordSetFieldName,
    checkForDuplicateRecordFields,
  )
where

import Control.Monad.Reader (ReaderT (..), ask)
import Control.Monad.Reader.Class (asks)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify, runStateT)
import Crypto.Random qualified as Random
import Data.Bool (bool)
import Data.Bytes.Put (runPutS)
import Data.Bytes.Serial (serialize)
import Data.Bytes.VarInt (VarInt (..))
import Data.Char qualified as Char
import Data.Kind (Type)
import Data.List.NonEmpty qualified as Nel
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Text.Megaparsec (runParserT)
import Text.Megaparsec qualified as P
import U.Codebase.Reference (ReferenceType (..))
import U.Util.Base32Hex qualified as Base32Hex
import Unison.ABT qualified as ABT
import Unison.DataDeclaration (Modifier (Unique))
import Unison.Hash qualified as Hash
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Hashable qualified as Hashable
import Unison.Name as Name
import Unison.NameSegment (NameSegment)
import Unison.NameSegment qualified as NameSegment
import Unison.Names (Names)
import Unison.Names.ResolutionResult qualified as Names
import Unison.Parser.Ann (Ann (..), Annotated (..))
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pattern
import Unison.Prelude
import Unison.Reference (Reference)
import Unison.Referent (Referent)
import Unison.Syntax.Lexer.Unison qualified as L
import Unison.Syntax.Name qualified as Name (toVar, unsafeParseVar)
import Unison.Syntax.Parser.Doc qualified as Doc
import Unison.Syntax.Parser.Doc.Data qualified as Doc
import Unison.Syntax.Var qualified as Var
import Unison.Term (MatchCase (..))
import Unison.UnisonFile.Error qualified as UF
import Unison.Util.Bytes (Bytes)
import Unison.Var (Var)
import Unison.Var qualified as Var

debug :: Bool
debug = False

-- | Parser-side state for tracking which surface-syntax forms each
-- name originated from. Currently two parallel sets:
--
--   * @givenBoundVars@ — variables that must be treated as lexical
--     givens, populated by 'recordGivenVar'. This includes both
--     @given@-keyword bindings and the synthetic @_implicit_*@
--     dictionary binders that 'wrapImplicitParams' injects for any
--     binding whose declared type begins with @=>@. The typechecker
--     uses this to identify given origins without inspecting the
--     binding's type shape.
--
--   * @classDeclVars@ — type names declared with the @class@
--     keyword, populated by 'recordClassDeclVar'. The 'add' /
--     'update' commands consult this set so the namespace can be
--     marked with the class sentinel, which @view@ then reads when
--     rendering the declaration.
data ParserState v = ParserState
  { givenBoundVars :: Set v,
    classDeclVars :: Set v
  }

instance (Ord v) => Semigroup (ParserState v) where
  ParserState g1 c1 <> ParserState g2 c2 = ParserState (g1 <> g2) (c1 <> c2)

instance (Ord v) => Monoid (ParserState v) where
  mempty = ParserState Set.empty Set.empty

-- | The parser monad. The inner 'StateT' carries a 'ParserState v'
-- of names accumulated during the parse — see the docs on
-- 'ParserState' for the individual fields. The 'StateT' is /below/
-- 'ParsecT' so that registrations do not get rolled back on parser
-- backtracking; this is safe because each registration site is
-- committed (no @try@) once the relevant keyword has been consumed.
type P v m = P.ParsecT (Error v) Input (StateT (ParserState v) (ReaderT (ParsingEnv m) m))

type Err v = P.ParseError Input (Error v)

data ParsingEnv (m :: Type -> Type) = ParsingEnv
  { uniqueNames :: UniqueName,
    -- | Return a GUID to reuse for a unique type of the given name, if any.
    --
    -- This callback is called for every `unique type` declaration that does not explicitly specify a GUID.
    --
    -- The name (e.g. `Foo` in `unique type Foo`) is passed in, and if the function returns a Just, that GUID is used;
    -- otherwise, a random one is generated from `uniqueNames`.
    uniqueTypeGuid :: Name -> m (Maybe Text),
    names :: Names,
    -- The namespace block we are currently parsing under, and the file-bound namespace-prefixed type and constructor
    -- names in scope (we've already parsed all type declarations by the time we need this, in the term parser).
    --
    -- Ideally these ought to have no affect on parsing: "applying" a namespace should be a pre-processing pass. All
    -- bindings are prefixed with the namespace (easy), and all free variables that match a binding are prefixed (also
    -- easy).
    --
    -- ... but our "parser" is also doing parse-time name resolution for hash-qualified names, type references,
    -- constructors in patterns, and term/type links.
    --
    -- For constructors in patterns, when parsing a pattern `Foo.Bar` in a namespace `baz`, if `baz.Foo.Bar` is among
    -- the file-bound namespace-prefixed constructor names in scope, then resolve to that constructor. Otherwise,
    -- proceed as normal to look for `Foo.Bar` in the names environment.
    --
    -- For type links, similar deal: we (only because we parse and hash all types before terms) could conceivably
    -- properly handle code like
    --
    --   namespace foo
    --   type Bar = ...
    --   baz = ... typeLink Bar ...
    --
    -- And for term links we are certainly out of luck: we can't look up a resolved file-bound term by hash *during
    -- parsing*. That's an issue with term links in general, unrelated to namespaces, but perhaps complicated by
    -- namespaces nonetheless.
    --
    -- New development: this namespace is now also used during decl parsing, because in order to accurately reuse a
    -- unique type guid we need to look up by namespaced name.
    maybeNamespace :: Maybe Name,
    localNamespacePrefixedTypesAndConstructors :: Names
  }

newtype UniqueName = UniqueName (L.Pos -> Int -> Maybe Text)

instance Semigroup UniqueName where
  UniqueName f <> UniqueName g =
    UniqueName \pos len -> f pos len <|> g pos len

instance Monoid UniqueName where
  mempty = UniqueName (\_ _ -> Nothing)

uniqueBase32Namegen :: forall gen. (Random.DRG gen) => gen -> UniqueName
uniqueBase32Namegen rng =
  UniqueName \pos lenInBase32Hex -> go pos lenInBase32Hex rng
  where
    -- if the identifier starts with a number, try again, since
    -- we want the name to work as a valid wordyId
    go :: L.Pos -> Int -> gen -> Maybe Text
    go pos lenInBase32Hex rng0 =
      let (bytes, rng) = Random.randomBytesGenerate 32 rng0
          posBytes = runPutS do
            serialize $ VarInt (L.line pos)
            serialize $ VarInt (L.column pos)
          h = Hashable.accumulate' $ bytes <> posBytes
          b58 = Hash.toBase32HexText h
       in if Char.isDigit (Text.head b58)
            then go pos lenInBase32Hex rng
            else Just . Text.take lenInBase32Hex $ b58

uniqueName :: (Monad m, Var v) => Int -> P v m Text
uniqueName lenInBase32Hex = do
  UniqueName mkName <- asks uniqueNames
  pos <-
    asum
      [ L.start <$> P.lookAhead anyToken,
        -- if we're at EOF, we still want to be able to generate a unique name. so, just use a dummy pos that's not
        -- equal to any other pos
        pure (L.Pos (-1) (-1))
      ]
  let none = Base32Hex.toText . Base32Hex.fromByteString . encodeUtf8 . Text.pack $ show pos
  pure . fromMaybe none $ mkName pos lenInBase32Hex

resolveUniqueTypeGuid :: (Monad m, Var v) => v -> P v m Modifier
resolveUniqueTypeGuid name0 = do
  ParsingEnv {maybeNamespace, uniqueTypeGuid} <- lift (lift ask)
  let name = Name.unsafeParseVar (maybe id (Var.namespaced2 . Name.toVar) maybeNamespace name0)
  guid <-
    lift (lift (lift (uniqueTypeGuid name))) >>= \case
      Nothing -> uniqueName 32
      Just guid -> pure guid
  pure (Unique guid)

data Error v
  = SignatureNeedsAccompanyingBody (L.Token v)
  | DisallowedAbsoluteName (L.Token Name)
  | EmptyBlock (L.Token String)
  | UnknownTerm (L.Token (HQ.HashQualified Name)) (Set Referent)
  | UnknownType (L.Token (HQ.HashQualified Name)) (Set Reference)
  | UnknownId (L.Token (HQ.HashQualified Name)) (Set Referent) (Set Reference)
  | ExpectedBlockOpen String (L.Token L.Lexeme)
  | EmptyWatch Ann
  | UseInvalidPrefixSuffix (Either (L.Token Name) (L.Token Name)) (Maybe [L.Token Name])
  | UseEmpty (L.Token String) -- an empty `use` statement
  | DidntExpectExpression (L.Token L.Lexeme) (Maybe (L.Token L.Lexeme))
  | TypeDeclarationErrors [UF.Error v Ann]
  | -- | MissingTypeModifier (type|ability) name
    MissingTypeModifier (L.Token String) (L.Token v)
  | -- | A type was found in a position that requires a term
    TypeNotAllowed (L.Token (HQ.HashQualified Name))
  | ResolutionFailures [Names.ResolutionFailure Ann]
  | DuplicateTypeNames [(v, [Ann])]
  | DuplicateTermNames [(v, [Ann])]
  | -- | PatternArityMismatch expectedArity actualArity location
    PatternArityMismatch Int Int Ann
  | FloatPattern Ann
  | -- Bound the same variable twice
    DuplicateBinders Ann Ann v
  | -- | Pattern found in function declaration head (e.g. `f [] = ...`)
    -- Carries the function name and the location of the pattern token.
    PatternInFunctionDeclaration v Ann
  | -- | The same field name appeared twice in one record type, literal, or
    -- pattern. Args are the first occurrence, the second, and the name.
    DuplicateRecordField Ann Ann Text
  deriving (Show, Eq, Ord)

tokenToPair :: L.Token a -> (Ann, a)
tokenToPair t = (ann t, L.payload t)

newtype Input = Input {inputStream :: [L.Token L.Lexeme]}
  deriving stock (Eq, Ord, Show)
  deriving newtype (P.Stream, P.VisualStream)

instance (Annotated a) => Annotated (ABT.Term f v a) where
  ann = ann . ABT.annotation

instance (Annotated a) => Annotated (Pattern a) where
  ann = ann . Pattern.loc

instance (Annotated a, Annotated b) => Annotated (MatchCase a b) where
  ann (MatchCase p _ b) = ann p <> ann b

label :: (Ord v, Show a) => String -> P v m a -> P v m a
label = P.label

traceRemainingTokens :: (Ord v) => String -> P v m ()
traceRemainingTokens label = do
  remainingTokens <- lookAhead $ many anyToken
  let _ = trace ("REMAINDER " ++ label ++ ":\n" ++ L.debugPreParse (L.preParse remainingTokens)) ()
  pure ()

mkAnn :: (Annotated a, Annotated b) => a -> b -> Ann
mkAnn x y = ann x <> ann y

tok :: (Ann -> a -> b) -> L.Token a -> b
tok f (L.Token a start end) = f (Ann start end) a

peekAny :: (Ord v) => P v m (L.Token L.Lexeme)
peekAny = P.lookAhead P.anySingle

lookAhead :: (Ord v) => P v m a -> P v m a
lookAhead = P.lookAhead

anyToken :: (Ord v) => P v m (L.Token L.Lexeme)
anyToken = P.anySingle

failCommitted :: (Ord v) => Error v -> P v m x
failCommitted e = do
  void anyToken <|> void P.eof
  P.customFailure e

root :: (Ord v) => P v m a -> P v m a
root p = (openBlock *> p) <* closeBlock <* P.eof

rootFile :: (Ord v) => P v m a -> P v m a
rootFile p = p <* P.eof

run' :: (Monad m, Ord v) => P v m a -> String -> String -> ParsingEnv m -> m (Either (Err v) a)
run' p s name env =
  let lex = bool id (traceWith L.debugPreParse) debug . L.preParse $ L.lexer name s
      pTraced = traceRemainingTokens "parser receives" *> p
   in runReaderT (evalStateT (runParserT pTraced name . Input $ toList lex) mempty) env <&> \case
        Left err -> Left (Nel.head (P.bundleErrors err))
        Right x -> Right x

run :: (Monad m, Ord v) => P v m a -> String -> ParsingEnv m -> m (Either (Err v) a)
run p s = run' p s ""

-- | Variant of 'run'' that also returns the 'ParserState' of names
-- accumulated by registrations during parsing. Callers that need
-- these side channels (e.g. 'Unison.Syntax.FileParser.file') use this
-- instead of plain 'run'' so the typechecker can identify
-- @given@-keyword origins and the @add@ command can mark
-- @class@-declared types in namespace metadata.
runFile' :: (Monad m, Ord v) => P v m a -> String -> String -> ParsingEnv m -> m (Either (Err v) (a, ParserState v))
runFile' p s name env =
  let lex = bool id (traceWith L.debugPreParse) debug . L.preParse $ L.lexer name s
      pTraced = traceRemainingTokens "parser receives" *> p
   in runReaderT (runStateT (runParserT pTraced name . Input $ toList lex) mempty) env <&> \case
        (Left err, _) -> Left (Nel.head (P.bundleErrors err))
        (Right x, gs) -> Right (x, gs)

runFile :: (Monad m, Ord v) => P v m a -> String -> ParsingEnv m -> m (Either (Err v) (a, ParserState v))
runFile p s = runFile' p s ""

-- | Record that a variable was bound via the @given@ keyword. Called
-- from 'Unison.Syntax.TermParser.givenBindingBody' (and the file-level
-- @given@ decl path) so the typechecker can recognise @given@ origins
-- without inspecting the binding's type shape.
recordGivenVar :: (Ord v, Monad m) => v -> P v m ()
recordGivenVar v = lift (modify (\s -> s {givenBoundVars = Set.insert v (givenBoundVars s)}))

-- | Fetch the current accumulated set of @given@-bound variable names.
-- Mostly useful for tests; production callers use 'runFile' / 'runFile''
-- to capture the full 'ParserState' at the end of a parse.
getGivenVars :: (Monad m) => P v m (Set v)
getGivenVars = lift (gets givenBoundVars)

-- | Record that a type variable was declared with the @class@
-- keyword. Called from 'Unison.Syntax.DeclParser' when the @class@
-- alternative of the type-or-class header fires. The 'add' /
-- 'update' commands consult this set via 'classDeclVars' in
-- 'ParserState' to mark the type in namespace metadata (via
-- 'Unison.Codebase.Classes.markClassAt') so @view@ can later
-- recover the @class@ keyword on the round-trip.
recordClassDeclVar :: (Ord v, Monad m) => v -> P v m ()
recordClassDeclVar v = lift (modify (\s -> s {classDeclVars = Set.insert v (classDeclVars s)}))

-- | Fetch the current accumulated set of @class@-declared type
-- variable names.
getClassDeclVars :: (Monad m) => P v m (Set v)
getClassDeclVars = lift (gets classDeclVars)

-- | Virtual pattern match on a lexeme.
queryToken :: (Ord v) => (L.Lexeme -> Maybe a) -> P v m (L.Token a)
queryToken f = P.token (traverse f) Set.empty

-- | Consume a block opening and return the string that opens the block.
openBlock :: (Ord v) => P v m (L.Token String)
openBlock = queryToken getOpen
  where
    getOpen (L.Open s) = Just s
    getOpen _ = Nothing

openBlockWith :: (Ord v) => String -> P v m (L.Token ())
openBlockWith s = void <$> P.satisfy ((L.Open s ==) . L.payload)

-- | Match a particular lexeme exactly, and consume it.
matchToken :: (Ord v) => L.Lexeme -> P v m (L.Token L.Lexeme)
matchToken x = P.satisfy ((==) x . L.payload)

-- | Consume a virtual semicolon
semi :: (Ord v) => P v m (L.Token ())
semi = label "newline or semicolon" $ queryToken go
  where
    go (L.Semi _) = Just ()
    go _ = Nothing

-- | Consume the end of a block
closeBlock :: (Ord v) => P v m (L.Token ())
closeBlock = void <$> matchToken L.Close

-- | With layout, blocks might “close” without an explicit outdent (e.g., not even a newline at the end of a
--  `Doc.Transclude`). This allows those blocks to be closed by EOF.
optionalCloseBlock :: (Ord v) => P v m (L.Token ())
optionalCloseBlock = closeBlock <|> (\() -> L.Token () mempty mempty) <$> P.eof

-- | A `Name` is blank when it is unqualified and begins with a `_` (also implying that it is wordy)
isBlank :: Name -> Bool
isBlank n = isUnqualified n && Text.isPrefixOf "_" (NameSegment.toUnescapedText $ lastSegment n)

-- | A HQ Name is blank when its Name is blank and it has no hash.
isBlank' :: HQ'.HashQualified Name -> Bool
isBlank' = \case
  HQ'.NameOnly n -> isBlank n
  HQ'.HashQualified _ _ -> False

wordyPatternName :: (Var v) => P v m (L.Token v)
wordyPatternName = queryToken \case
  L.WordyId (HQ'.NameOnly n) -> if isBlank n then Nothing else Just $ Name.toVar n
  _ -> Nothing

-- | Parse a prefix identifier e.g. Foo or (+), discarding any hash
prefixDefinitionName :: (Var v) => P v m (L.Token v)
prefixDefinitionName =
  wordyDefinitionName <|> parenthesize symbolyDefinitionName

-- | Parse a prefix identifier e.g. Foo or (+), rejecting any hash
--   This is useful for term declarations, where type signatures and term names should not have hashes.
prefixTermName :: (Var v) => P v m (L.Token v)
prefixTermName = wordyTermName <|> parenthesize symbolyTermName
  where
    wordyTermName = queryToken \case
      L.WordyId (HQ'.NameOnly n) -> Just $ Name.toVar n
      _ -> Nothing
    symbolyTermName = queryToken \case
      L.SymbolyId (HQ'.NameOnly n) -> Just $ Name.toVar n
      _ -> Nothing

-- | Parse a wordy identifier e.g. Foo, discarding any hash
wordyDefinitionName :: (Var v) => P v m (L.Token v)
wordyDefinitionName = queryToken \case
  L.WordyId n -> Just $ Name.toVar (HQ'.toName n)
  _ -> Nothing

recordFieldName :: (Var v) => P v m (L.Token Text)
recordFieldName = queryToken \case
  L.WordyId (HQ'.NameOnly (Name.segments -> (seg Nel.:| []))) -> Just (NameSegment.toUnescapedText seg)
  _ -> Nothing

-- | The @foo@ in @foo.set@, for the record-update operator @r\@foo.set v@.
-- A field name is a single segment, so @foo.set@ lexes as one qualified name
-- and is pulled apart here.
recordSetFieldName :: (Var v) => P v m (L.Token Text)
recordSetFieldName = queryToken \case
  L.WordyId (HQ'.NameOnly (Name.segments -> (seg Nel.:| [setSeg])))
    | NameSegment.toUnescapedText setSeg == "set" -> Just (NameSegment.toUnescapedText seg)
  _ -> Nothing

-- | Reject a record type, literal, or pattern that names the same field twice.
-- Without this the field map is built with `Map.fromList`, which silently keeps
-- the last binding.
checkForDuplicateRecordFields :: (Ord v) => [L.Token Text] -> P v m ()
checkForDuplicateRecordFields = go []
  where
    go _ [] = pure ()
    go seen (t : ts) =
      let name = L.payload t
       in case lookup name seen of
            Just ann0 -> P.customFailure (DuplicateRecordField ann0 (ann t) name)
            -- Appending keeps `seen` in source order, so the error points at
            -- the first occurrence rather than the nearest one.
            Nothing -> go (seen <> [(name, ann t)]) ts

-- | Parse a wordyId as a Name, rejecting any hash
importWordyId :: (Ord v) => P v m (L.Token Name)
importWordyId = queryToken \case
  L.WordyId (HQ'.NameOnly n) -> Just n
  _ -> Nothing

-- | Parse a wordyId as a relative Name, rejecting any hash
importRelativeWordyId :: (Ord v) => P v m (L.Token Name)
importRelativeWordyId = queryToken \case
  L.WordyId (HQ'.NameOnly n) | Name.isRelative n -> Just n
  _ -> Nothing

-- | The `+` in: use Foo.bar + as a Name
importSymbolyId :: (Ord v) => P v m (L.Token Name)
importSymbolyId = queryToken \case
  L.SymbolyId (HQ'.NameOnly n) -> Just n
  _ -> Nothing

-- | The `+` in: use Foo.bar + as a relative Name
importRelativeSymbolyId :: (Ord v) => P v m (L.Token Name)
importRelativeSymbolyId = queryToken \case
  L.SymbolyId (HQ'.NameOnly n) | Name.isRelative n -> Just n
  _ -> Nothing

-- | Parse a symboly ID like >>= or &&, discarding any hash
symbolyDefinitionName :: (Var v) => P v m (L.Token v)
symbolyDefinitionName = queryToken $ \case
  L.SymbolyId n -> Just $ Name.toVar (HQ'.toName n)
  _ -> Nothing

-- | Expect parentheses around a token, includes the parentheses within the start/end
--   annotations of the resulting token.
parenthesize :: (Ord v) => P v m (L.Token a) -> P v m (L.Token a)
parenthesize p = do
  (start, a) <- P.try do
    start <- L.start <$> openBlockWith "("
    a <- p
    pure (start, a)
  end <- L.end <$> closeBlock
  pure (L.Token {payload = L.payload a, start, end})

hqPrefixId, hqInfixId :: (Ord v) => P v m (L.Token (HQ.HashQualified Name))
hqPrefixId = hqWordyId_ <|> parenthesize hqSymbolyId_
hqInfixId = hqSymbolyId_

-- | Parse a hash-qualified alphanumeric identifier
hqWordyId_ :: (Ord v) => P v m (L.Token (HQ.HashQualified Name))
hqWordyId_ = queryToken \case
  L.WordyId n -> Just $ HQ'.toHQ n
  L.Hash h -> Just $ HQ.HashOnly h
  _ -> Nothing

-- | Parse a hash-qualified symboly ID like >>=#foo or &&
hqSymbolyId_ :: (Ord v) => P v m (L.Token (HQ.HashQualified Name))
hqSymbolyId_ = queryToken \case
  L.SymbolyId n -> Just (HQ'.toHQ n)
  _ -> Nothing

-- Syntax  | Returns | Meaning
-- ------- +---------+----------------------------------------
-- Foo     | Right   | Could be a var or a nullary constructor
-- Foo#Bar | Left    | Definitely a nullary constructor
-- #Bar    | Left    | Definitely a nullary constructor
-- (+)     | Left    | Definitely a nullary constructor (wait really? why?)
varOrNullaryConstructor :: (Ord v) => P v m (L.Token (Either (HQ.HashQualified Name) Name))
varOrNullaryConstructor =
  wordy <|> symboly
  where
    wordy =
      queryToken \case
        L.WordyId (HQ'.NameOnly n) -> if isBlank n then Nothing else Just (Right n)
        L.WordyId n -> Just (Left (HQ'.toHQ n))
        L.Hash h -> Just (Left (HQ.HashOnly h))
        _ -> Nothing
    symboly =
      (fmap . fmap) Left (parenthesize hqSymbolyId_)

-- | Parse a reserved word
reserved :: (Ord v) => String -> P v m (L.Token String)
reserved w = label w $ queryToken getReserved
  where
    getReserved (L.Reserved w') | w == w' = Just w
    getReserved _ = Nothing

-- | Parse a placeholder or typed hole
blank :: (Ord v) => P v m (L.Token NameSegment)
blank = label "blank" $ queryToken getBlank
  where
    getBlank (L.WordyId n) = if isBlank' n then Just (Name.lastSegment $ HQ'.toName n) else Nothing
    getBlank _ = Nothing

numeric :: (Ord v) => P v m (L.Token String)
numeric = queryToken getNumeric
  where
    getNumeric (L.Numeric s) = Just s
    getNumeric _ = Nothing

bytesToken :: (Ord v) => P v m (L.Token Bytes)
bytesToken = queryToken getBytes
  where
    getBytes (L.Bytes bs) = Just bs
    getBytes _ = Nothing

sepBy :: (Ord v) => P v m a -> P v m b -> P v m [b]
sepBy sep pb = P.sepBy pb sep

sepBy1 :: (Ord v) => P v m a -> P v m b -> P v m [b]
sepBy1 sep pb = P.sepBy1 pb sep

sepEndBy :: (Ord v) => P v m a -> P v m b -> P v m [b]
sepEndBy sep pb = P.sepEndBy pb sep

character :: (Ord v) => P v m (L.Token Char)
character = queryToken getChar
  where
    getChar (L.Character c) = Just c
    getChar _ = Nothing

string :: (Ord v) => P v m (L.Token Text)
string = queryToken getString
  where
    getString (L.Textual s) = Just (Text.pack s)
    getString _ = Nothing

doc ::
  (Ord v) =>
  P v m (L.Token (Doc.UntitledSection (Doc.Tree (L.Token (ReferenceType, HQ'.HashQualified Name)) [L.Token L.Lexeme])))
doc = queryToken \case
  L.Doc d -> pure d
  _ -> Nothing

-- | Parses a tuple of 'a's, or a single parenthesized 'a'
--
-- returns the result of combining elements with 'pair', alongside the annotation containing
-- the full parenthesized expression.
tupleOrParenthesized :: (Ord v) => P v m a -> (Ann -> a) -> (a -> a -> a) -> P v m (Ann {- spanAnn -}, a)
tupleOrParenthesized p unit pair = do
  seq' "(" go p
  where
    go ann [t] = (ann, t)
    go ann (t : ts) = (ann, foldr pair (unit mempty) (t Nel.:| ts))
    go ann [] = (ann, unit ann)

seq :: (Ord v) => (Ann -> [a] -> a) -> P v m a -> P v m a
seq = seq' "["

seq' :: (Ord v) => String -> (Ann -> [a] -> b) -> P v m a -> P v m b
seq' openStr f p = do
  open <- openBlockWith openStr <* redundant
  es <- sepEndBy (P.try $ optional semi *> reserved "," <* redundant) p
  close <- redundant *> closeBlock
  pure (f (ann open <> ann close) es)
  where
    redundant = P.skipMany (P.eitherP (reserved ",") semi)

chainr1 :: (Ord v) => P v m a -> P v m (a -> a -> a) -> P v m a
chainr1 p op = go1
  where
    go1 = p >>= go2
    go2 hd = do { op <- op; op hd <$> go1 } <|> pure hd

-- | Parse `p` 1+ times, combining with `op`
chainl1 :: (Ord v) => P v m a -> P v m (a -> a -> a) -> P v m a
chainl1 p op = foldl (flip ($)) <$> p <*> P.many (flip <$> op <*> p)

-- chainl1Accum is like chainl1, but it accumulates intermediate results
-- instead of applying them immediately. It's used to implement infix
-- operators that may or may not have precedence rules.
chainl1Accum ::
  (P.Stream u, Ord s) =>
  P.ParsecT s u m a ->
  P.ParsecT s u m (a -> a -> a) ->
  P.ParsecT s u m (a, [a -> a])
chainl1Accum p op = do
  x <- p
  fs <- rest mempty
  pure (x, toList fs)
  where
    -- a Seq, since a list appended to at the end is quadratic in the
    -- number of operators
    rest fs =
      ( do
          f <- op
          y <- p
          rest (fs Seq.|> flip f y)
      )
        <|> return fs

-- | If `p` would succeed, this fails uncommitted.
--   Otherwise, `failIfOk` used to produce the output
failureIf :: (Ord v) => P v m (P v m b) -> P v m a -> P v m b
failureIf failIfOk p = do
  dontwant <- P.try . P.lookAhead $ failIfOk
  p <- P.try $ P.lookAhead (optional p)
  when (isJust p) $ fail "failureIf"
  dontwant

-- | Gives this var an id based on its position - a useful trick to
--   obtain a variable whose id won't match any other id in the file
--  `positionalVar a Var.missingResult`
positionalVar :: (Annotated a, Var v) => a -> v -> v
positionalVar a v =
  let s = start (ann a)
      line = fromIntegral $ L.line s
      col = fromIntegral $ L.column s
   in -- this works as long as no lines more than 50k characters
      Var.freshenId (line * 50000 + col) v

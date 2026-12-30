module Unison.Syntax.TermPrinter
  ( emptyAc,
    pretty,
    prettyBlock,
    prettyBlock',
    pretty',
    prettyBinding,
    prettyBinding',
    prettyBindingForDiff,
    prettyBindingWithoutTypeSignature,
    prettyBindingExplicit,
    prettyExplicit,
    prettyExplicitWithoutTypeSignature,
    prettyBindingExplicitWithoutTypeSignature,
    prettyGivenBindingExplicit,
    prettySource,
    prettyBindingSource,
    prettyDoc2,
    pretty0,
    literalMarkerKey,
    literalPatternKey,
    runPretty,
    prettyPattern,
  )
where

import Control.Lens (unsnoc)
import Control.Monad.Reader (ask, local)
import Control.Monad.State (evalState)
import Control.Monad.State qualified as State
import Data.Char (isPrint)
import Data.Foldable qualified as Foldable
import Data.List hiding (unsnoc, unzip)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (unpack)
import Data.Text qualified as Text
import Data.Vector ()
import Text.Show.Unicode qualified as U
import Unison.ABT (annotation, reannotateUp, pattern AbsN')
import Unison.ABT qualified as ABT
import Unison.Blank qualified as Blank
import Unison.Builtin.Decls (pattern TuplePattern, pattern TupleTerm')
import Unison.Builtin.Decls qualified as DD
import Unison.ConstructorReference (GConstructorReference (..))
import Unison.ConstructorReference qualified as ConstructorReference
import Unison.ConstructorType qualified as CT
import Unison.Hash qualified as Hash
import Unison.HashQualified qualified as HQ
import Unison.HashQualifiedPrime qualified as HQ'
import Unison.Kind qualified as Kind
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.Parser.Ann qualified as Ann
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pattern
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv (..))
import Unison.PrettyPrintEnv qualified as PrettyPrintEnv
import Unison.PrettyPrintEnv.FQN (Imports, Prefix, Suffix, elideFQN)
import Unison.PrettyPrintEnv.MonadPretty
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Syntax.HashQualified qualified as HQ (parseText, unsafeFromVar)
import Unison.Syntax.Lexer.Unison (showEscapeChar)
import Unison.Syntax.Name qualified as Name (isSymboly, parseText, parseTextEither, toText, unsafeParseText, unsafeParseVar)
import Unison.Syntax.NamePrinter (styleHashQualified'')
import Unison.Syntax.NameSegment qualified as NameSegment (toEscapedText)
import Unison.Syntax.Precedence (InfixPrecedence (..), Precedence (..), increment, isTopLevelPrecedence, operatorPrecedence)
import Unison.Syntax.TypePrinter qualified as TypePrinter
import Unison.Term
import Unison.Type (Type, pattern ForallsNamed')
import Unison.Type qualified as Type
import Unison.Util.Bytes qualified as Bytes
import Unison.Util.List qualified as List
import Unison.Util.Monoid (foldMapM, intercalateMap, intercalateMapM)
import Unison.Util.Pretty (ColorText, Pretty, Width)
import Unison.Util.Pretty qualified as PP
import Unison.Util.SyntaxText qualified as S
import Unison.Var (Var)
import Unison.Var qualified as Var
import Prelude hiding (unzip)

type SyntaxText = S.SyntaxText' Reference

-- | Gets rid of unsightly "_eta" expansion in the pretty-printed output
etaReduce :: (Var v) => Term3 v a -> Term3 v a
etaReduce (LamNamed' v (App' f (Var' v'))) | v == v' && Var.name v == "_eta" = f
etaReduce tm = tm

goPretty :: (Var v) => PrettyPrintEnv -> Term2 v at ap v a -> Pretty SyntaxText
goPretty ppe tm = runPretty (avoidShadowing tm ppe) $ pretty0 emptyAc $ printAnnotate ppe tm

pretty :: (HasCallStack, Var v) => PrettyPrintEnv -> Term v a -> Pretty ColorText
pretty ppe = PP.syntaxToColor . goPretty ppe

prettyBlock :: (Var v) => Bool -> PrettyPrintEnv -> Term v a -> Pretty ColorText
prettyBlock elideUnit ppe = PP.syntaxToColor . prettyBlock' elideUnit ppe

prettyBlock' :: (HasCallStack, Var v) => Bool -> PrettyPrintEnv -> Term v a -> Pretty SyntaxText
prettyBlock' elideUnit ppe tm =
  runPretty (avoidShadowing tm ppe) . pretty0 (emptyBlockAc {elideUnit = elideUnit}) $ printAnnotate ppe tm

pretty' :: (HasCallStack, Var v) => Width -> PrettyPrintEnv -> Term v a -> ColorText
pretty' width n = PP.render width . pretty n

-- Information about the context in which a term appears, which affects how the
-- term should be rendered.
data AmbientContext = AmbientContext
  { -- The operator precedence of the enclosing context (a number from 0 to 11,
    -- or -1 to render without outer parentheses unconditionally).
    -- Function application has precedence 10.
    precedence :: !Precedence,
    blockContext :: !BlockContext,
    infixContext :: !InfixContext,
    imports :: !Imports,
    docContext :: !DocLiteralContext,
    -- `True` if a `()` at the end of a block should be elided
    elideUnit :: !Bool
  }

-- Description of the position of this ABT node, when viewed in the
-- surface syntax.
data BlockContext
  = -- This ABT node is at the top level of a TermParser.block.
    Block
  | -- This ABT node is the first within the body of a `->` lambda.
    LamStart
  | Normal
  deriving (Eq, Show)

data InfixContext
  = -- This ABT node is an infix operator being used in infix position.
    Infix
  | NonInfix
  deriving (Eq, Show)

data DocLiteralContext
  = -- We won't try and render this ABT node or anything under it as a {{ {type Doc} literal }}
    NoDoc
  | -- We'll keep checking as we recurse down
    MaybeDoc
  deriving (Eq, Show)

{- Explanation of precedence handling

   We illustrate precedence rules as follows.

     >=Application
       (Application)f (Application)x

   This example shows that a function application f x is enclosed in
   parentheses whenever the ambient precedence around it is >= Application, and that
   when printing its two components, an ambient precedence of Application is used in
   both places.

   The pretty-printer uses the following rules for printing terms.

     >=Top
       let x = (Bottom)y
           (Statement)z

     >=Prefix
       ! (Prefix)x
       ' (Prefix)x
       (Prefix)x ?

     >=(Application)
       (Application)f (Application)x (Application)y ...
       termLink t
       typeLink t

     >=(Infix +)
       (Infix +)x + (Infix +)y + ... (Infix +)z

     Printing an infix operator in infix position has the following additional
     rule: If the operator has a lower precedence than the ambient precedence,
     it is enclosed in parentheses. If the operator has no precedence rule,
     its precedence is assumed to be higher than any operator to its right, and
     lower than any operator to its left.

     >(Control)
       x -> (Control)y

     >=(Control)
       if (Annotation)a then (Annotation)b else (Annotation)c
       handle (Annoration)b with (Annotation)h
       case (Control)x of
         a | (Control)g -> (Control)b

     >=(Annotation)
       (Application)a : (Annotation)Int

   And the following for patterns.

     >=Prefix
       x@(Prefix)p

     >=Application
       Con (Application)p (Application)q ...

     -- never any external parens added around the following
       { p }
       { Eff 10p 10q ... -> 0k }

-}

isBindingSoftHangable :: (Var v) => Term2 v at ap v a -> Bool
isBindingSoftHangable (isSoftHangable -> True) = True
isBindingSoftHangable (Apps' _ (unsnoc -> Just (_, last))) = isSoftHangable last
isBindingSoftHangable _ = False

pretty0 ::
  forall v m.
  (MonadPretty v m) =>
  AmbientContext ->
  Term3 v PrintAnnotation ->
  m (Pretty SyntaxText)
pretty0 a tm | isTopLevelPrecedence (precedence a) && not (isBindingSoftHangable tm) = do
  -- we allow use clause insertion here even when it otherwise wouldn't be
  -- (as long as the tm isn't soft hangable, if it gets soft hung then
  -- adding use clauses beforehand will mess things up)
  tmp <- pretty0 (a {imports = im, precedence = Bottom}) tm
  pure $ PP.lines (uses <> [tmp])
  where
    (im, uses) = calcImports (imports a) tm
pretty0 a tm | explicitDictionaries (annotation tm) = do
  let unmarked = ABT.annotate ((annotation tm) {explicitDictionaries = False}) tm
  body <- pretty0 (a {precedence = Application, blockContext = Normal, infixContext = NonInfix}) unmarked
  pure (PP.parenthesizeIf (precedence a >= Application) (fmt S.ControlKeyword "give " <> body))
-- Preserve explicit heads rather than hiding them in infix or literal sugar.
pretty0 a (Apps' head arguments) | explicitDictionaries (annotation head) = do
  let argumentContext = a {precedence = Application, blockContext = Normal, infixContext = NonInfix}
  head <- pretty0 argumentContext head
  arguments <- PP.spaced <$> traverse (pretty0 argumentContext) arguments
  pure (PP.parenthesizeIf (precedence a >= Application) (PP.hang head arguments))
pretty0
  a@AmbientContext
    { precedence = p,
      blockContext = bc,
      infixContext = ic,
      imports = im,
      docContext = doc
    }
  tm =
    let term = etaReduce tm
     in specialCases term \case
          Var' v -> do
            env <- ask
            let name =
                  if Set.member v env.freeTerms && Set.member v env.boundTerms
                    then HQ.fromName (Name.makeAbsolute (Name.unsafeParseVar v))
                    else elideFQN im $ HQ.unsafeFromVar (Var.reset v)
            pure . parenIfInfix name ic $ styleHashQualified'' (fmt S.Var) name
          Ref' r -> do
            env <- ask
            let name = elideFQN im $ PrettyPrintEnv.termName env.ppe (Referent.Ref r)
            pure . parenIfInfix name ic $ styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN env.ppe (Referent.Ref r)) (Referent.Ref r)) name
          TermLink' r -> do
            env <- ask
            let name = elideFQN im $ PrettyPrintEnv.termName env.ppe r
            pure . paren (p >= Application) $
              fmt S.LinkKeyword "termLink "
                <> parenIfInfix name ic (styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN env.ppe r) r) name)
          TypeLink' r -> do
            env <- ask
            let name = elideFQN im $ PrettyPrintEnv.typeName env.ppe r
            pure . paren (p >= Application) $
              fmt S.LinkKeyword "typeLink "
                <> parenIfInfix name ic (styleHashQualified'' (fmt $ S.TypeReference (PrettyPrintEnv.typeFQN env.ppe r) r) name)
          Ann' tm t -> do
            tm' <- pretty0 (ac Application Normal im doc) tm
            tp' <- (if preserveAbilityAnnotations (annotation term) then TypePrinter.prettyRaw else TypePrinter.pretty0) im 0 t
            pure . paren (p >= Annotation) $ tm' <> PP.hang (fmt S.TypeAscriptionColon " :") tp'
          Int' i -> pure . fmt S.NumericLiteral . l $ (if i >= 0 then ("+" ++ show i) else (show i))
          Nat' u -> pure . fmt S.NumericLiteral . l $ show u
          Float' f -> pure . fmt S.NumericLiteral . l $ show f
          -- TODO How to handle Infinity, -Infinity and NaN?  Parser cannot parse
          --      them.  Haskell doesn't have literals for them either.  Is this
          --      function only required to operate on terms produced by the parser?
          --      In which case the code is fine as it stands.  If it can somehow run
          --      on values produced by execution (or, one day, on terms produced by
          --      metaprograms), then it needs to be able to print them (and then the
          --      parser ought to be able to parse them, to maintain symmetry.)
          Boolean' b -> pure . fmt S.BooleanLiteral $ if b then l "true" else l "false"
          Text' s -> do
            env <- ask
            -- Use raw strings (triple-quoted) for multiline text when:
            -- 1. forceRawStrings is True (for diff output), OR
            -- 2. We're not wrapped in something else (p < Annotation)
            -- AND the text contains newlines and only printable chars
            let useRawAllowed = env.forceRawStrings || p < Annotation
                canUseRaw = useRawAllowed && Text.elem '\n' s && Text.all ok s
                ok ch = isPrint ch || ch == '\n'
                -- Picks smallest number of surrounding """ to be unique
                quotes = Text.pack (replicate numQuotes '"')
                numQuotes = max 3 $ longestRun '"' s + 1
                longestRun :: Char -> Text -> Int
                longestRun c = maximum . (0 :) . map Text.length . filter ((== c) . Text.head) . Text.group
            pure $
              if canUseRaw
                then fmt S.TextLiteral $ PP.text quotes <> "\n" <> PP.text s <> "\n" <> PP.text quotes
                else fmt S.TextLiteral $ l $ U.ushow s
          Char' c -> pure
            . fmt S.CharLiteral
            . l
            $ case showEscapeChar c of
              Just c -> "?\\" ++ [c]
              Nothing -> '?' : [c]
          Blank' id -> pure $ fmt S.Blank $ l "_" <> l (fromMaybe "" (Blank.nameb id))
          Constructor' ref -> do
            env <- ask
            let name = elideFQN im $ PrettyPrintEnv.termName env.ppe conRef
                conRef = Referent.Con ref CT.Data
            pure $ styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN env.ppe conRef) conRef) name
          Request' ref -> do
            env <- ask
            let name = elideFQN im $ PrettyPrintEnv.termName env.ppe conRef
                conRef = Referent.Con ref CT.Effect
            pure $ styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN env.ppe conRef) conRef) name
          Handle' h body -> do
            pb <- pretty0 (ac Annotation Block im doc) body
            ph <- pretty0 (ac Annotation Block im doc) h
            let hangHandler = case h of
                  -- handle ... with cases
                  LamsNamedMatch' [] _ -> \a b -> a <> " " <> b
                  _ -> PP.hang
            pure . paren (p >= Control) $
              if PP.isMultiLine pb || PP.isMultiLine ph
                then
                  PP.lines
                    [ fmt S.ControlKeyword "handle" `PP.hang` pb,
                      fmt S.ControlKeyword "with" `hangHandler` ph
                    ]
                else
                  PP.spaced
                    [ fmt S.ControlKeyword "handle"
                        `PP.hang` pb
                        <> PP.softbreak
                        <> fmt S.ControlKeyword "with"
                          `hangHandler` ph
                    ]
          Delay' x@(Match' scrutinee cs)
            | not (isDestructuringBind scrutinee cs) -> do
                px <- pretty0 (ac Annotation Block im doc) x
                let hang = if isSoftHangable x then PP.softHang else PP.hang
                pure . paren (p > Control) $
                  fmt S.ControlKeyword "do" `hang` px
          Delay' x -> do
            let (im0', uses0) = calcImports im x
            let allowUses = isLet x || (p == Bottom) || isDestructure x
                  where
                    isDestructure (Match' scrutinee cs) = isDestructuringBind scrutinee cs
                    isDestructure _ = False
            let im' = if allowUses then im0' else im
            let uses = if allowUses then uses0 else []
            let soft = isSoftHangable x && null uses && p < Annotation
            let hang = if soft then PP.softHang else PP.hang
            px <- pretty0 (ac Annotation Block im' doc) x
            -- this makes sure we get proper indentation if `px` spills onto
            -- multiple lines, since `do` introduces layout block
            let indent = PP.Width (if soft then 2 else 0) + (if soft && p < Application then 1 else 0)
            pure . paren (p > Control) $
              fmt S.ControlKeyword "do" `hang` PP.lines (uses <> [PP.indentNAfterNewline indent px])
          List' xs -> do
            env <- ask
            let listLink p = fmt (S.TypeReference (PrettyPrintEnv.typeFQN env.ppe Type.listRef) Type.listRef) p
            let comma = listLink ", " `PP.orElse` ("\n" <> listLink ", ")
            pelems <- traverse (fmap (PP.indentNAfterNewline 2) . pretty0 (ac Annotation Normal im doc)) xs
            let open = listLink "[" `PP.orElse` listLink "[ "
            let close = listLink "]" `PP.orElse` ("\n" <> listLink "]")
            pure $ PP.group (open <> PP.sep comma pelems <> close)
          Record' fields -> do
            renderedFields <- for (Map.toList fields) \(fieldName, v) ->
              do
                pretty0 (ac Annotation Normal im doc) v
                <&> (\v -> fmt (S.RecordFieldName fieldName) (PP.text fieldName) <> fmt S.RecordFieldValueColon ": " <> v)
                <&> PP.indentNAfterNewline 2
            pure $ PP.group $ PP.surroundCommas "{" "}" renderedFields
          If' cond t f ->
            do
              pcond <- pretty0 (ac Control Block im doc) cond
              pt <- pretty0 (ac Annotation Block im doc) t
              pf <- pretty0 (ac Annotation Block im doc) f
              pure . paren (p >= Control) $
                if PP.isMultiLine pcond
                  then
                    PP.lines
                      [ fmt S.ControlKeyword "if" `PP.hang` pcond,
                        fmt S.ControlKeyword "then" `PP.hang` pt,
                        fmt S.ControlKeyword "else" `PP.hang` pf
                      ]
                  else
                    if PP.isMultiLine pt || PP.isMultiLine pf
                      then
                        PP.lines
                          [ fmt S.ControlKeyword "if " <> pcond <> fmt S.ControlKeyword " then" `PP.hang` pt,
                            fmt S.ControlKeyword "else" `PP.hang` pf
                          ]
                      else
                        PP.spaced
                          [ (fmt S.ControlKeyword "if" `PP.hang` pcond) <> (fmt S.ControlKeyword " then" `PP.hang` pt),
                            fmt S.ControlKeyword "else" `PP.hang` pf
                          ]
          LetBlock bs e ->
            let (im', uses) = calcImports im term
             in printLet a {imports = im'} bc bs e uses
          -- `r@foo.set v` is a record update; it binds like a projection.
          RecordSet' field r v -> do
            pr <- goNormal Top r
            pv <- goNormal Top v
            pure $
              pr
                <> fmt S.DelimiterChar "@"
                <> fmt (S.RecordFieldName field) (PP.text field)
                <> fmt S.TypeOperator ".set"
                <> " "
                <> pv
          -- `r@a@{f: e, ...}` is a record-set block.
          RecordSetBlock' path fields target -> do
            -- `Top` so anything that parenthesizes at all gets parens: a block
            -- binds to a leaf, so its target does too.
            ptarget <- goNormal Top target
            -- Each value is abstracted over the variables the block introduces; print
            -- the body, whose field names are the block's own.
            renderedFields <- for fields \(fieldName, e) -> do
              let value = snd (ABT.unabsA e)
              pe <- pretty0 (ac Annotation Normal im doc) value
              pure $
                fmt (S.RecordFieldName fieldName) (PP.text fieldName)
                  <> fmt S.RecordFieldValueColon ": "
                  <> pe
            let ppath =
                  foldMap
                    (\fieldName -> fmt S.DelimiterChar "@" <> fmt (S.RecordFieldName fieldName) (PP.text fieldName))
                    path
            pure $
              ptarget
                <> ppath
                <> fmt S.DelimiterChar "@"
                <> PP.group (PP.surroundCommas "{" "}" (fmap (PP.indentNAfterNewline 2) renderedFields))
          -- `@foo` reads a field of the record being updated: a projection on the
          -- variable a record-set block binds to it.
          (asRecordTargetProjection -> Just field) ->
            pure $ fmt S.DelimiterChar "@" <> fmt (S.RecordFieldName field) (PP.text field)
          -- A single-field record match is what `base@field` desugars to, so
          -- print it back that way rather than as the underlying match.
          (asRecordProjection -> Just (base, field)) -> do
            -- `Top` so anything that parenthesizes at all gets parens; a
            -- projection binds tighter than application and than `!`/`'`.
            pbase <- goNormal Top base
            pure $
              pbase
                <> fmt S.DelimiterChar "@"
                <> fmt (S.RecordFieldName field) (PP.text field)
          -- Some matches are rendered as a destructuring bind, like
          --   match foo with (a,b) -> blah
          -- becomes
          --   (a,b) = foo
          --   blah
          -- See `isDestructuringBind` definition.
          Match' scrutinee cs@[MatchCase pat guard (AbsN' vs body)]
            | p <= Control && isDestructuringBind scrutinee cs -> do
                env <- ask
                let letIntro = case bc of
                      LamStart -> \x -> fmt S.ControlKeyword "let" `PP.hang` x
                      _ -> id
                lhs <- do
                  let (lhs, _) = prettyPattern env.ppe (ac Annotation Block im doc) Application vs pat
                  guard' <- printGuard guard
                  pure $ PP.group lhs `PP.hang` guard'
                let eq = fmt S.BindingEquals "="
                rhs <- pretty0 (ac Bottom Block im doc) scrutinee
                letIntro <$> do
                  prettyBody <- pretty0 (ac Bottom Block im doc) body
                  pure $
                    PP.lines
                      [ (lhs <> eq) `PP.hang` rhs,
                        prettyBody
                      ]
            where
              printGuard Nothing = pure mempty
              printGuard (Just g') = do
                let (_, g) = ABT.unabs g'
                prettyg <- pretty0 (ac Control Normal im doc) g
                pure $ fmt S.DelimiterChar "| " <> prettyg
          Match' scrutinee branches ->
            do
              ps <- pretty0 (ac Control Normal im doc) scrutinee
              pbs <- printCase im doc (arity1Branches branches) -- don't print with `cases` syntax
              pure . paren (p >= Control) $
                if PP.isMultiLine ps
                  then
                    PP.lines
                      [ fmt S.ControlKeyword "match " `PP.hang` ps,
                        fmt S.ControlKeyword " with" `PP.hang` pbs
                      ]
                  else (fmt S.ControlKeyword "match " <> ps <> fmt S.ControlKeyword " with") `PP.hang` pbs
          Apps' f args -> paren (p >= Application) <$> (PP.hang <$> goNormal (InfixOp Highest) f <*> PP.spacedTraverse (goNormal Application) args)
          t -> pure $ l "TermPrinter:pretty0: Unhandled term: " <> l (show t)
    where
      goNormal prec tm = pretty0 (ac prec Normal im doc) tm
      specialCases term go = do
        prettyDoc2_ a term >>= \case
          Just d -> pure d
          Nothing -> case term of
            -- @($ meta splice $) inner@ — the splice sentinel that
            -- 'toQuotedSource' produces for @meta.Builder.Splice@ wrappers
            -- inside a quote. Rendered back as the @${ ... }@ source
            -- form.
            App' (Var' v) inner
              | Var.name v == "$ meta splice $" -> do
                  inner' <- pretty0 (ac Bottom Normal im doc) inner
                  pure
                    ( fmt S.ControlKeyword "${"
                        <> inner'
                        <> fmt S.ControlKeyword "}"
                    )
            -- @($ literal splice $) inner@ — sentinel produced by
            -- 'toUnisonTemplateSource' for @literal.splice@ wrappers
            -- in @$unison@ construction code. Rendered as @{{ ... }}@.
            App' (Var' v) inner
              | Var.name v == "$ literal splice $" -> do
                  inner' <- pretty0 (ac Bottom Normal im doc) inner
                  pure
                    ( fmt S.ControlKeyword "{{"
                        <> inner'
                        <> fmt S.ControlKeyword "}}"
                    )
            -- @($ literal string splice $) inner@ — sentinel produced
            -- by 'toUnisonTemplateSource' for @$s@ string splices in
            -- @$unison@ construction code. Rendered as @$s{{ ... }}@.
            App' (Var' v) inner
              | Var.name v == "$ literal string splice $" -> do
                  inner' <- pretty0 (ac Bottom Normal im doc) inner
                  pure
                    ( fmt S.ControlKeyword "$s{{"
                        <> inner'
                        <> fmt S.ControlKeyword "}}"
                    )
            -- @($ literal spliced $) seg ty@ — sentinel produced by
            -- 'toUnisonTemplateSource' for @$spliced@ segment splices
            -- in @$unison@ construction code. Rendered as
            -- @$spliced{{ seg, ty }}@.
            App' (App' (Var' v) seg) ty
              | Var.name v == "$ literal spliced $" -> do
                  seg' <- pretty0 (ac Bottom Normal im doc) seg
                  ty' <- pretty0 (ac Bottom Normal im doc) ty
                  pure
                    ( fmt S.ControlKeyword "$spliced{{"
                        <> seg'
                        <> fmt S.ControlKeyword ", "
                        <> ty'
                        <> fmt S.ControlKeyword "}}"
                    )
            -- @($ literal list splice $) inner@ — sentinel produced by
            -- 'toUnisonTemplateSource' for @$list@ list splices in
            -- @$unison@ construction code. Rendered as @$list{{ ... }}@.
            App' (Var' v) inner
              | Var.name v == "$ literal list splice $" -> do
                  inner' <- pretty0 (ac Bottom Normal im doc) inner
                  pure
                    ( fmt S.ControlKeyword "$list{{"
                        <> inner'
                        <> fmt S.ControlKeyword "}}"
                    )
            -- Stage 2b provenance marker:
            -- @literal.mark expansion handlerRef@. For @$unison@,
            -- recover the template from construction code; for
            -- ordinary providers, use the formatted body precomputed
            -- into the pretty-print env (keyed by 'literalMarkerKey').
            -- Falls through to ordinary printing on any failure.
            App' (App' (Ref' (Reference.Builtin "literal.mark")) expansion) (Ref' handlerRef) -> do
              env <- ask
              let fallback = notDoc go
              if handlerRef == Reference.Builtin "unison"
                then case toUnisonTemplateSource env.ppe expansion of
                  Just inner -> do
                    inner' <- pretty0 (ac Bottom Normal im doc) inner
                    pure (PP.group (fmt S.ControlKeyword "$unison{{" <> inner' <> fmt S.ControlKeyword "}}"))
                  Nothing -> fallback
                else case Map.lookup (literalMarkerKey term) (PrettyPrintEnv.literalFormats env.ppe) of
                  Just body -> do
                    let headName = case HQ.toName (PrettyPrintEnv.termName env.ppe (Referent.Ref handlerRef)) of
                          Just n -> Name.toText n
                          Nothing -> ""
                    pure (PP.string (Text.unpack (Text.pack "$" <> headName <> Text.pack "{{" <> body <> Text.pack "}}")))
                  Nothing -> fallback
            _ -> do
              env <- ask
              case toQuotedSource env.ppe term of
                Just inner -> do
                  inner' <- pretty0 (ac Bottom Normal im doc) inner
                  pure (PP.group (fmt S.ControlKeyword "[| " <> inner' <> fmt S.ControlKeyword " |]"))
                Nothing -> notDoc go
        where
          notDoc go = do
            env <- ask
            let -- This predicate controls which binary functions we render as infix
                -- operators. At the moment the policy is just to render symbolic
                -- operators as infix.
                binaryOpsPred :: Term3 v PrintAnnotation -> Bool
                binaryOpsPred = \case
                  Ref' r -> isSymbolic $ PrettyPrintEnv.termName env.ppe (Referent.Ref r)
                  Var' v -> isSymbolic $ HQ.unsafeFromVar v
                  _ -> False
                -- Gets the precedence of an infix operator, if it has one.
                termPrecedence :: Term3 v PrintAnnotation -> Maybe Precedence
                termPrecedence = \case
                  Ref' r ->
                    HQ.toName (PrettyPrintEnv.termName env.ppe (Referent.Ref r))
                      >>= operatorPrecedence
                        . NameSegment.toEscapedText
                        . Name.lastSegment
                  Var' v ->
                    HQ.toName (HQ.unsafeFromVar v)
                      >>= operatorPrecedence
                        . NameSegment.toEscapedText
                        . Name.lastSegment
                  _ -> Nothing
                prettyBinaryApp ctx term =
                  case (term, binaryOpsPred) of
                    BinaryAppPred' f a b ->
                      let prec = termPrecedence f
                          p = precedence ctx
                          im = imports ctx
                          doc = docContext ctx
                       in case unBinaryAppsPred' (term, binaryOpsPred) of
                            -- Only render infix operators as a table
                            -- if there's more than one of the same
                            -- operator in a row.
                            Just (apps@(_ : _ : _), lastArg) -> do
                              prettyLast <- pretty0 (ac (fromMaybe (InfixOp Highest) prec) Normal im doc) lastArg
                              prettyApps <- binaryApps apps prettyLast
                              pure $ paren (p > fromMaybe (InfixOp Lowest) prec) prettyApps
                            _ -> do
                              prettyF <- pretty0 (AmbientContext Application Normal Infix im doc False) f
                              prettyA <- prettyBinaryApp (ac (fromMaybe (InfixOp Lowest) prec) Normal im doc) a
                              -- We increment the precedence for the right-hand side
                              -- since we want parens if the right-hand side is an
                              -- infix operator app with the same precedence as the
                              -- current operator.
                              prettyB <- prettyBinaryApp (ac (maybe (InfixOp Highest) increment prec) Normal im doc) b
                              pure . parenNoGroup (p > fromMaybe (InfixOp Lowest) prec) $
                                (prettyA <> " " <> prettyF <> " " <> prettyB) `PP.orElse` (prettyA <> "\n" <> PP.indent "  " (prettyF <> " " <> prettyB))
                    _ -> pretty0 ctx term
                unBinaryAppsPred' ::
                  ( Term3 v PrintAnnotation,
                    Term3 v PrintAnnotation -> Bool
                  ) ->
                  Maybe
                    ( [ ( Term3 v PrintAnnotation,
                          Term3 v PrintAnnotation
                        )
                      ],
                      Term3 v PrintAnnotation
                    )
                unBinaryAppsPred' (t, isInfix) =
                  go t isInfix
                  where
                    go t pred =
                      case unBinaryAppPred (t, pred) of
                        Just (f, x, y) ->
                          -- We only chain together infix operators in a table
                          -- if they are literally the same operator.
                          let inChain g = isInfix g && (g == f)
                              l = unBinaryAppsPred' (x, inChain)
                           in case l of
                                Just (as, xLast) -> Just ((xLast, f) : as, y)
                                Nothing -> Just ([(x, f)], y)
                        Nothing -> Nothing

                -- Render a binary infix operator sequence, like [(a2, f2), (a1, f1)],
                -- meaning (a1 `f1` a2) `f2` (a3 rendered by the caller), producing
                -- "a1 `f1` a2 `f2`".  Except the operators are all symbolic, so we won't
                -- produce any backticks.  We build the result out from the right,
                -- starting at `f2`.
                binaryApps ::
                  [(Term3 v PrintAnnotation, Term3 v PrintAnnotation)] ->
                  Pretty SyntaxText ->
                  m (Pretty SyntaxText)
                binaryApps xs last =
                  do
                    let xs' = reverse xs
                    psh <- join <$> traverse (uncurry (r (InfixOp Lowest))) (take 1 xs')
                    pst <- join <$> traverse (uncurry (r (InfixOp Highest))) (drop 1 xs')
                    let ps = psh <> pst
                    let unbroken = PP.spaced (ps <> [last])
                        broken = PP.hang (head ps) . PP.column2 . psCols $ tail ps <> [last]
                    pure (unbroken `PP.orElse` broken)
                  where
                    psCols ps = case take 2 ps of
                      [x, y] -> (x, y) : psCols (drop 2 ps)
                      [x] -> [(x, "")]
                      [] -> []
                      _ -> undefined
                    r p a f =
                      sequenceA
                        [ pretty0 (ac (if isBlock a then Top else fromMaybe p (termPrecedence f)) Normal im doc) a,
                          pretty0 (AmbientContext Application Normal Infix im doc False) f
                        ]
            case (term, binaryOpsPred) of
              -- A saturated record section prints as the infix form:
              -- `(@foo) x` as `x@foo`, `(@foo.set) x y` as `x@foo.set y`;
              -- a bare or partially applied section stays prefix.
              (Apps' (asRecordSection -> Just (RecordGetter _ r body)) [arg], _) ->
                pretty0 a (ABT.subst r arg body)
              (Apps' (asRecordSection -> Just (RecordSetter _ r v body)) [arg1, arg2], _) ->
                pretty0 a (ABT.substs [(r, arg1), (v, arg2)] body)
              (DD.Doc, _)
                | doc == MaybeDoc ->
                    if isDocLiteral term
                      then do
                        env <- ask
                        pure (prettyDoc env.ppe im term)
                      else pretty0 (a {docContext = NoDoc}) term
              (TupleTerm' [x], _) -> do
                let conRef = DD.pairCtorRef
                env <- ask
                let name = elideFQN im (PrettyPrintEnv.termName env.ppe conRef)
                let pair = parenIfInfix name ic $ styleHashQualified'' (fmt (S.TermReference (PrettyPrintEnv.termFQN env.ppe conRef) conRef)) name
                x' <- pretty0 (ac Application Normal im doc) x
                pure . paren (p >= Application) $
                  pair
                    `PP.hang` PP.spaced [x', fmt (S.TermReference (PrettyPrintEnv.termFQN env.ppe DD.unitCtorRef) DD.unitCtorRef) "()"]
              (TupleTerm' xs, _) -> do
                env <- ask
                let tupleLink p = fmt (S.TypeReference (PrettyPrintEnv.typeFQN env.ppe DD.pairRef) DD.pairRef) p
                let comma = tupleLink ", " `PP.orElse` ("\n" <> tupleLink ", ")
                pelems <- traverse (fmap (PP.indentNAfterNewline 2) . goNormal Annotation) xs
                let clist = PP.sep comma pelems
                let open = tupleLink "(" `PP.orElse` tupleLink "( "
                let close = tupleLink ")" `PP.orElse` ("\n" <> tupleLink ")")
                pure $ PP.group (open <> clist <> close)
              (App' f@(Builtin' "Any.Any") arg, _) ->
                paren (p >= Application) <$> (PP.hang <$> goNormal (InfixOp Highest) f <*> goNormal Application arg)
              (DD.Rewrites' rs, _) -> do
                let kw = fmt S.ControlKeyword "@rewrite"
                    arr = fmt S.ControlKeyword "==>"
                    control = fmt S.ControlKeyword
                    sub kw lhs = PP.sep " " <$> sequence [pure $ control kw, goNormal Annotation lhs, pure arr]
                    go (DD.RewriteTerm' lhs rhs) = PP.hang <$> sub "term" lhs <*> goNormal Annotation rhs
                    go (DD.RewriteCase' lhs rhs) = PP.hang <$> sub "case" lhs <*> goNormal Annotation rhs
                    go (DD.RewriteSignature' vs lhs rhs) = do
                      lhs <- TypePrinter.pretty0 im 0 lhs
                      PP.hang (PP.sep " " (stuff lhs)) <$> TypePrinter.pretty0 im 0 rhs
                      where
                        stuff lhs =
                          [control "signature"]
                            <> [fmt S.Var (PP.text (Var.name v)) | v <- vs]
                            <> (if null vs then [] else [fmt S.TypeOperator "."])
                            <> [lhs, arr]
                    go tm = goNormal Application tm
                PP.hang kw <$> fmap PP.lines (traverse go rs)
              (Bytes' bs, _) ->
                pure $ PP.group $ fmt S.BytesLiteral "0xs" <> PP.shown (Bytes.fromWord8s (map fromIntegral bs))
              binApp@(BinaryAppPred' {}) -> do
                v <- PP.group <$> prettyBinaryApp a (fst binApp)
                pure v
              (And' a b, _) -> do
                let prec = operatorPrecedence "&&"
                    prettyF = fmt S.ControlKeyword "&&"
                prettyA <- pretty0 (ac (fromMaybe (InfixOp Lowest) prec) Normal im doc) a
                prettyB <- pretty0 (ac (fromMaybe (InfixOp Highest) prec) Normal im doc) b
                pure . parenNoGroup (p > fromMaybe (InfixOp Lowest) prec) $
                  (prettyA <> " " <> prettyF <> " " <> prettyB)
                    `PP.orElse` (prettyA <> "\n" <> PP.indent "  " (prettyF <> " " <> prettyB))
              (Or' a b, _) -> do
                let prec = operatorPrecedence "||"
                    prettyF = fmt S.ControlKeyword "||"
                prettyA <- pretty0 (ac (fromMaybe (InfixOp Lowest) prec) Normal im doc) a
                prettyB <- pretty0 (ac (fromMaybe (InfixOp Highest) prec) Normal im doc) b
                pure . parenNoGroup (p > fromMaybe (InfixOp Lowest) prec) $
                  (prettyA <> " " <> prettyF <> " " <> prettyB)
                    `PP.orElse` (prettyA <> "\n" <> PP.indent "  " (prettyF <> " " <> prettyB))
              {-
              When a delayed computation block is passed to a function as the last argument
              in a context where the ambient precedence is low enough, we can elide parentheses
              around it and use a "soft hang" to put the `'let` on the same line as the function call.
              This looks nice.

                forkAt usEast 'let
                  x = thing1
                  y = thing2
                  ...

              instead of the ugly but effective

                forkAt
                  usEast
                  ('let
                    x = thing1
                    y = thing2
                    ...)
              -}
              (App' x (Constructor' (ConstructorReference DD.UnitRef 0)), _) | isLeaf x -> do
                px <- pretty0 (ac (if isBlock x then Annotation else InfixOp Highest) Normal im doc) x
                pure . paren (p >= Prefix || isBlock x && p >= (InfixOp Lowest)) $
                  px <> fmt S.Unit (l "()")
              (Apps' f (unsnoc -> Just (args, lastArg)), _)
                | isSoftHangable lastArg -> do
                    fun <- goNormal (InfixOp Highest) f
                    args' <- traverse (goNormal Application) args
                    lastArg' <- goNormal Annotation lastArg
                    let softTab = PP.softbreak <> ("" `PP.orElse` "  ")
                    pure . paren (p >= (InfixOp Lowest)) $
                      PP.group (PP.group (PP.group (PP.sep softTab (fun : args') <> softTab)) <> lastArg')
              _other -> case (term, nonForcePred) of
                AppsPred' f args ->
                  paren (p >= Application) <$> do
                    f' <- pretty0 (ac Application Normal im doc) f
                    args' <- PP.spacedTraverse (pretty0 (ac Application Normal im doc)) args
                    pure $ f' `PP.hang` args'
                _other -> case (term, \v -> nonUnitArgPred v && not (isDelay term)) of
                  -- A standalone section lambda prints as the section; a
                  -- saturated application was handled by the `Apps'` cases above.
                  (asRecordSection -> Just section, _) ->
                    let field = sectionField section
                        dotSet = case section of
                          RecordGetter {} -> mempty
                          RecordSetter {} -> fmt S.TypeOperator ".set"
                     in pure $
                          fmt S.Parenthesis "("
                            <> fmt S.DelimiterChar "@"
                            <> fmt (S.RecordFieldName field) (PP.text field)
                            <> dotSet
                            <> fmt S.Parenthesis ")"
                  (LamsNamedMatch' [] branches, _) -> do
                    pbs <- printCase im doc branches
                    pure . paren (p >= InfixOp Lowest) $
                      PP.group (fmt S.ControlKeyword "cases") `PP.hang` pbs
                  LamsNamedPred' vs body -> do
                    prettyBody <- pretty0 (ac Control LamStart im doc) body
                    let hang = case body of
                          Delay' (Lets' _ _) -> PP.softHang
                          Lets' _ _ -> PP.softHang
                          Match' _ _ -> PP.softHang
                          _ -> PP.hang
                    pure . paren (p >= InfixOp Lowest) $
                      PP.group (varList vs <> fmt S.ControlKeyword " ->") `hang` prettyBody
                  _other -> go term

      isDelay (Delay' _) = True
      isDelay _ = False

      varList = intercalateMap PP.softbreak prettyBinder

      nonForcePred :: Term3 v PrintAnnotation -> Bool
      nonForcePred = \case
        Constructor' (ConstructorReference DD.DocRef _) -> False
        _ -> True

      nonUnitArgPred :: (Var v) => v -> Bool
      nonUnitArgPred v = Var.name v /= "()"

printLet ::
  (MonadPretty v m) =>
  AmbientContext ->
  BlockContext ->
  [LetBindings v (Term3 v PrintAnnotation)] ->
  Term3 v PrintAnnotation ->
  [Pretty SyntaxText] ->
  m (Pretty SyntaxText)
printLet context sc bs e uses = do
  bs <- traverse (printLetBindings bindingContext) bs
  body <- body e
  pure . paren (sc /= Block && context.precedence >= Top) . letIntro $ PP.lines (uses <> concat bs <> body)
  where
    bindingContext :: AmbientContext
    bindingContext =
      ac Bottom Normal context.imports context.docContext
    body = \case
      Constructor' (ConstructorReference DD.UnitRef 0) | context.elideUnit -> pure []
      e -> List.singleton <$> pretty0 (ac Annotation Normal context.imports context.docContext) e
    letIntro = case sc of
      Block -> id
      _ -> (fmt S.ControlKeyword "let" `PP.hang`)

printLetBindings ::
  (MonadPretty v m) =>
  AmbientContext ->
  LetBindings v (Term3 v PrintAnnotation) ->
  m [Pretty SyntaxText]
printLetBindings context = \case
  LetBindings bindings -> traverse (printLetBinding context) bindings
  LetrecBindings bindings ->
    -- We order let-rec bindings alphabetically rather than hash-ordered when printing
    -- improve diffing alignment (and sanity). They'll be re-ordered back to hash order when
    -- parsed.
    let orderedBindings = sort bindings
        boundVars = map fst orderedBindings
     in traverse (printLetrecBinding context boundVars) orderedBindings

printLetBinding :: (MonadPretty v m) => AmbientContext -> (v, Term3 v PrintAnnotation) -> m (Pretty SyntaxText)
printLetBinding context (v, binding)
  | Var.isAction v = pretty0 context binding
  | otherwise =
      renderPrettyBinding <$> withBoundTerm v (prettyBinding0' context (HQ.unsafeFromVar v1) binding)
  where
    v1 = Var.reset v

printLetrecBinding :: (MonadPretty v m) => AmbientContext -> [v] -> (v, Term3 v PrintAnnotation) -> m (Pretty SyntaxText)
printLetrecBinding context vs (v, binding) =
  renderPrettyBinding <$> withBoundTerms vs (prettyBinding0' context (HQ.unsafeFromVar (Var.reset v)) binding)

prettyPattern ::
  forall v loc.
  (Var v) =>
  PrettyPrintEnv ->
  AmbientContext ->
  Precedence ->
  [v] ->
  Pattern loc ->
  (Pretty SyntaxText, [v])
-- vs is the list of pattern variables used by the pattern, plus possibly a
-- tail of variables it doesn't use.  This tail is the second component of
-- the return value.
prettyPattern n c@AmbientContext {imports = im} p vs patt = case patt of
  Pattern.Char _ c ->
    ( fmt S.CharLiteral $
        l $ case showEscapeChar c of
          Just c -> "?\\" ++ [c]
          Nothing -> '?' : [c],
      vs
    )
  Pattern.Unbound _ -> (fmt S.DelimiterChar $ l "_", vs)
  Pattern.Var _ ->
    case vs of
      (v : tail_vs) -> (fmt S.Var $ l $ Var.nameStr (Var.reset v), tail_vs)
      _ -> error "prettyPattern: Expected at least one var"
  Pattern.Boolean _ b -> (fmt S.BooleanLiteral $ if b then l "true" else l "false", vs)
  Pattern.Int _ i -> (fmt S.NumericLiteral $ (if i >= 0 then l "+" else mempty) <> l (show i), vs)
  Pattern.Nat _ u -> (fmt S.NumericLiteral $ l $ show u, vs)
  Pattern.Float _ f -> (fmt S.NumericLiteral $ l $ show f, vs)
  Pattern.Text _ t -> (fmt S.TextLiteral $ l $ show t, vs)
  Pattern.Bytes _ b -> (fmt S.BytesLiteral $ l ("0xs" <> show b), vs)
  TuplePattern pats
    | length pats /= 1 ->
        let (pats_printed, tail_vs) = patterns Bottom vs pats
         in (PP.parenthesizeCommas pats_printed, tail_vs)
  Pattern.Constructor _ ref [] ->
    (styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN n conRef) conRef) name, vs)
    where
      name = elideFQN im $ PrettyPrintEnv.termName n conRef
      conRef = Referent.Con ref CT.Data
  Pattern.Constructor _ ref pats ->
    let (pats_printed, tail_vs) = patternsSep Application PP.softbreak vs pats
        name = elideFQN im $ PrettyPrintEnv.termName n conRef
        conRef = Referent.Con ref CT.Data
     in ( paren (p >= Application) $
            styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN n conRef) conRef) name
              `PP.hang` pats_printed,
          tail_vs
        )
  Pattern.RecordLiteral _loc fields -> do
    let (renderedFields, vs') =
          fields
            & Map.toList
            & flip
              foldl'
              ([], vs)
              ( \(acc, currentVS) (fieldName, p) ->
                  let (renderedPat, tailVS) = do
                        prettyPattern n c Bottom currentVS p
                      renderedField =
                        fmt (S.RecordFieldName fieldName) (PP.text fieldName)
                          <> fmt S.RecordFieldValueColon ": "
                          <> renderedPat
                   in (acc <> [renderedField], tailVS)
              )
     in ( PP.group
            ( PP.surroundCommas
                (fmt S.DelimiterChar "{")
                (fmt S.DelimiterChar "}")
                (map (PP.indentNAfterNewline 2) renderedFields)
            ),
          vs'
        )
  Pattern.As _ pat ->
    case vs of
      (v : tail_vs) ->
        let (printed, eventual_tail) = prettyPattern n c Prefix tail_vs pat
         in (paren (p >= Prefix) (fmt S.Var (l $ Var.nameStr (Var.reset v)) <> fmt S.DelimiterChar (l "@") <> printed), eventual_tail)
      _ -> error "prettyPattern: Expected at least one var"
  Pattern.EffectPure _ pat ->
    let (printed, eventual_tail) = prettyPattern n c Bottom vs pat
     in (PP.sep " " [fmt S.DelimiterChar "{", printed, fmt S.DelimiterChar "}"], eventual_tail)
  Pattern.EffectBind _ ref pats k_pat ->
    let (pats_printed, tail_vs) = patternsSep Application PP.softbreak vs pats
        (k_pat_printed, eventual_tail) = prettyPattern n c Annotation tail_vs k_pat
        name = elideFQN im $ PrettyPrintEnv.termName n conRef
        conRef = Referent.Con ref CT.Effect
     in ( PP.group
            ( PP.sep " " . PP.nonEmpty $
                [ fmt S.DelimiterChar "{",
                  styleHashQualified'' (fmt (S.TermReference (PrettyPrintEnv.termFQN n conRef) conRef)) name,
                  pats_printed,
                  fmt S.ControlKeyword "->",
                  k_pat_printed,
                  fmt S.DelimiterChar "}"
                ]
            ),
          eventual_tail
        )
  Pattern.SequenceLiteral _ pats ->
    let (pats_printed, tail_vs) = patternsSep Bottom (fmt S.DelimiterChar ", ") vs pats
     in (fmt S.DelimiterChar "[" <> pats_printed <> fmt S.DelimiterChar "]", tail_vs)
  Pattern.SequenceOp _ l op r ->
    let (pl, lvs) = prettyPattern n c p vs l
        (pr, rvs) = prettyPattern n c (increment p) lvs r
        f i s = (paren (p >= i) (pl <> " " <> fmt (S.Op op) s <> " " <> pr), rvs)
     in case op of
          Pattern.Cons -> f Annotation "+:"
          Pattern.Snoc -> f Annotation ":+"
          Pattern.Concat -> f Annotation "++"
  Pattern.Marked loc r inner
    | r /= Reference.Builtin "unison",
      Just body <- Map.lookup (literalPatternKey (Pattern.Marked loc r inner)) (PrettyPrintEnv.literalFormats n) ->
        let headName = case HQ.toName (PrettyPrintEnv.termName n (Referent.Ref r)) of
              Just nm -> Name.toText nm
              Nothing -> ""
            binderCount = length (Pattern.foldMap' (\case Pattern.Var _ -> [()]; Pattern.As _ _ -> [()]; _ -> []) inner)
         in (fmt S.ControlKeyword (l ("$" <> Text.unpack headName <> "{{" <> Text.unpack body <> "}}")), drop binderCount vs)
  Pattern.Marked _ r inner
    | r == Reference.Builtin "unison" ->
        -- For @$unison@, render the expanded inner pattern back inside
        -- @$unison{{...}}@ (issue #9). Antiquotation boundaries and
        -- quotation-mode sugar were evaluated away during expansion,
        -- so they are shown at their expanded value; exact recovery
        -- is tracked separately (issue #14).
        let (printed, eventual_tail) = prettyPattern n c Bottom vs inner
         in (PP.group (fmt S.ControlKeyword "$unison{{" <> printed <> fmt S.ControlKeyword "}}"), eventual_tail)
  Pattern.Marked _ _ inner -> prettyPattern n c p vs inner
  Pattern.LiteralForm _ h b ->
    (fmt S.ControlKeyword (l ("$" <> Text.unpack h <> "{{" <> Text.unpack b <> "}}")), vs)
  where
    l :: (IsString s) => String -> s
    l = fromString
    patterns p vs (pat : pats) =
      let (printed, tail_vs) =
            prettyPattern n c p vs pat
          (rest_printed, eventual_tail) = patterns p tail_vs pats
       in (printed : rest_printed, eventual_tail)
    patterns _ vs [] = ([], vs)
    patternsSep p sep vs pats = case patterns p vs pats of
      (printed, tail_vs) -> (PP.sep sep printed, tail_vs)

type MatchCase' ann tm = ([Pattern ann], Maybe tm, tm)

arity1Branches :: [MatchCase ann tm] -> [MatchCase' ann tm]
arity1Branches bs = [([pat], guard, body) | MatchCase pat guard body <- bs]

-- Groups adjacent cases with the same pattern together,
-- for easier pretty-printing, for instance:
--
--   Foo x y | blah1 x -> body1
--   Foo x y | blah2 y -> body2
--
-- becomes
--
--   Foo x y, [x,y], [(blah1 x, body1), (blah2 y, body2)]
groupCases ::
  (Ord v) =>
  [MatchCase' () (Term3 v ann)] ->
  [([Pattern ()], [v], [(Maybe (Term3 v ann), ([v], Term3 v ann))])]
groupCases ms =
  ms
    & List.groupMap
      ( \case
          (p, g, AbsN' vs body) -> ((p, vs), (g, body))
      )
    & foldMap \((p, vs), guardRows) ->
      [(p, vs, second (vs,) <$> toList guardRows)]

printCase ::
  forall m v.
  (MonadPretty v m) =>
  Imports ->
  DocLiteralContext ->
  [MatchCase' () (Term3 v PrintAnnotation)] ->
  m (Pretty SyntaxText)
printCase im doc ms =
  PP.orElse
    <$> (PP.lines . alignGrid True <$> grid)
    <*> (PP.lines . alignGrid False <$> grid)
  where
    justify rows =
      zip (fmap fst . PP.align' $ fmap alignPatterns rows) $ fmap gbs rows
      where
        alignPatterns (p, _, _) = (p, Just "")
        gbs (_, gs, bs) = zip gs bs
    nojustify = map f
      where
        f (p, gs, bs) = (p, zip gs bs)
    alignGrid alignArrows grid =
      fmap alignCase $ if alignArrows then justify grid else nojustify grid
      where
        alignCase (p, gbs) =
          if not (null (drop 1 gbs))
            then PP.hang p guardBlock
            else p <> guardBlock
          where
            guardBlock =
              PP.lines $
                fmap
                  ( \(g, (a, b)) ->
                      PP.hang
                        ( PP.group
                            (g <> (if alignArrows then "" else " ") <> a)
                        )
                        b
                  )
                  justified
            justified = PP.leftJustify $ fmap (\(g, b) -> (g, (arrow, b))) gbs
    grid = traverse go (groupCases ms)
    patLhs :: PrettyPrintEnv -> [v] -> [Pattern ()] -> Pretty SyntaxText
    patLhs ppe vs = \cases
      [pat] -> PP.group (fst (prettyPattern ppe (ac Annotation Block im doc) Bottom vs pat))
      pats -> PP.group
        . PP.sep (PP.indentAfterNewline "  " $ "," <> PP.softbreak)
        . (`evalState` vs)
        . for pats
        $ \pat -> do
          vs <- State.get
          let (p, rem) = prettyPattern ppe (ac Annotation Block im doc) Bottom vs pat
          State.put rem
          pure p
    arrow = fmt S.ControlKeyword "->"
    -- If there's multiple guarded cases for this pattern, prints as:
    -- MyPattern x y
    --   | guard 1        -> 1
    --   | otherguard x y -> 2
    --   | otherwise      -> 3
    go (pats, vs, unzip -> (guards, bodies)) = do
      guards' <- traverse printGuard guards
      bodies' <- traverse printBody bodies
      env <- ask
      pure (patLhs env.ppe vs pats, guards', bodies')
      where
        noGuards = all (== Nothing) guards
        printGuard Nothing | noGuards = pure mempty
        printGuard Nothing =
          pure $ fmt S.DelimiterChar "|" <> " " <> fmt S.ControlKeyword "otherwise"
        printGuard (Just (ABT.AbsN' _ g)) =
          -- strip off any Abs-chain around the guard, guard variables are rendered
          -- like any other variable, ex: case Foo x y | x < y -> ...
          PP.spaceIfNeeded (fmt S.DelimiterChar "|")
            <$> pretty0 (ac Control Normal im doc) g
        printBody (vs, body) = withBoundTerms vs (pretty0 (ac Annotation Block im doc) body)

-- A pretty term binding, split into the type signature (possibly empty) and the term.
data PrettyBinding = PrettyBinding
  { typeSignature :: Maybe (Pretty SyntaxText),
    term :: Pretty SyntaxText
  }

-- Render a pretty binding.
renderPrettyBinding :: PrettyBinding -> Pretty SyntaxText
renderPrettyBinding PrettyBinding {typeSignature, term} =
  case typeSignature of
    Nothing -> term
    Just ty -> PP.lines [ty, term]

-- Render a pretty binding without a type signature.
renderPrettyBindingWithoutTypeSignature :: PrettyBinding -> Pretty SyntaxText
renderPrettyBindingWithoutTypeSignature PrettyBinding {term} =
  term

-- | Render a binding, producing output of the form
--
-- foo : t -> u
-- foo a = ...
--
-- The first line is only output if the term has a type annotation as the
-- outermost constructor.
--
-- Binary functions with symbolic names are output infix, as follows:
--
-- (+) : t -> t -> t
-- a + b = ...
prettyBinding ::
  (Var v) =>
  PrettyPrintEnv ->
  HQ.HashQualified Name ->
  Term2 v at ap v a ->
  Pretty SyntaxText
prettyBinding =
  prettyBinding_ renderPrettyBinding

-- | Preserve parser intent when rewriting source before typechecking. Unlike
-- canonical core printing, this must not pin ordinary inferred applications.
prettySource :: (Var v) => PrettyPrintEnv -> Term v Ann.Ann -> Pretty SyntaxText
prettySource ppe tm = runPretty (avoidShadowing tm ppe) (pretty0 (emptyAc {precedence = Application}) (printSourceAnnotate ppe tm))

prettyBindingSource :: (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Ann.Ann -> Term v Ann.Ann -> Pretty SyntaxText
prettyBindingSource ppe name binder tm =
  runPretty (avoidShadowing tm ppe) $ do
    let printed = printSourceAnnotate ppe tm
        marked = ABT.annotate ((annotation printed) {givenBinding = Ann.sourceRole binder == Just Ann.GivenBinder}) printed
    renderPrettyBinding <$> prettyBinding0' (ac Basement Block Map.empty MaybeDoc) name marked

printSourceAnnotate :: (Var v) => PrettyPrintEnv -> Term v Ann.Ann -> Term3 v PrintAnnotation
printSourceAnnotate ppe = printAnnotateWith intent ppe . ABT.rebuildUp' markBindings . amap (False,)
  where
    intent (given, a) printed = printed {givenBinding = given, explicitDictionaries = Ann.sourceRole a == Just Ann.ExplicitDictionaries}
    mark a tm = ABT.annotate (Ann.sourceRole (snd a) == Just Ann.GivenBinder, snd (annotation tm)) tm
    markBindings tm = case tm of
      LetRecNamedAnnotatedTop' top location bindings body ->
        letRec top location [(binder, mark (fst binder) value) | (binder, value) <- bindings] body
      ABT.Tm' (Let top value binder@(ABT.Abs'' v body)) ->
        singleLet top (annotation tm) (annotation binder) (v, mark (annotation binder) value) body
      _ -> tm

-- | Canonical source for elaborated core. Preserve the qualified public type,
-- print explicit dictionary lambdas, and pin every reference and local use.
-- Use this when a binding or one of its dependencies has implicit arrows.
prettyBindingExplicit ::
  (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Term v a -> Type v a -> Pretty SyntaxText
prettyBindingExplicit = prettyBindingExplicitWith False renderPrettyBinding

-- | Canonical source for a marked given, preserving both its public type and
-- its already chosen dictionaries. The given marker is namespace provenance.
prettyGivenBindingExplicit ::
  (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Term v a -> Type v a -> Pretty SyntaxText
prettyGivenBindingExplicit = prettyBindingExplicitWith True renderPrettyBinding

-- | Test watches acquire their fixed type annotation when parsed. Omitting the
-- printed signature avoids adding a second annotation and changing their hash.
prettyBindingExplicitWithoutTypeSignature ::
  (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Term v a -> Type v a -> Pretty SyntaxText
prettyBindingExplicitWithoutTypeSignature = prettyBindingExplicitWith False renderPrettyBindingWithoutTypeSignature

prettyBindingExplicitWith ::
  (Var v) => Bool -> (PrettyBinding -> Pretty SyntaxText) -> PrettyPrintEnv -> HQ.HashQualified Name -> Term v a -> Type v a -> Pretty SyntaxText
prettyBindingExplicitWith isGiven render ppe name body typ =
  let explicit = explicitTerm ppe body
      annotated = ann ((annotation explicit) {explicitDictionaries = False}) explicit (void typ)
   in runPretty (avoidShadowing explicit ppe) $
        if isGiven
          then do
            signature <- TypePrinter.prettyRaw Map.empty (-1) (void typ)
            expression <- pretty0 (ac Basement Block Map.empty MaybeDoc) explicit
            let binder = parenIfInfix name NonInfix (styleHashQualified'' (fmt (S.HashQualifier name)) name)
            pure $ PP.group (fmt S.ControlKeyword "given " <> binder <> fmt S.TypeAscriptionColon " :" `PP.hang` signature <> fmt S.BindingEquals " =") `PP.hang` expression
          else render <$> prettyBinding0' (ac Basement Block Map.empty MaybeDoc) name annotated

-- | Canonical expressions for unnamed watches. Parentheses keep a type
-- annotation inside the watch expression when the source is parsed again.
prettyExplicit :: (Var v) => PrettyPrintEnv -> Term v a -> Type v a -> Pretty SyntaxText
prettyExplicit ppe body typ =
  let explicit = explicitTerm ppe body
      annotated = ann ((annotation explicit) {explicitDictionaries = False}) explicit (void typ)
   in runPretty (avoidShadowing explicit ppe) (pretty0 (emptyAc {precedence = Application}) annotated)

prettyExplicitWithoutTypeSignature :: (Var v) => PrettyPrintEnv -> Term v a -> Pretty SyntaxText
prettyExplicitWithoutTypeSignature ppe body =
  let explicit = explicitTerm ppe body
   in runPretty (avoidShadowing explicit ppe) (pretty0 (emptyAc {precedence = Application}) explicit)

explicitTerm :: (Var v) => PrettyPrintEnv -> Term v a -> Term3 v PrintAnnotation
explicitTerm ppe body =
  let core = printableLocals . typeMap Type.toExplicitArrows $ case body of
        Ann' inner _ -> inner
        _ -> body
      printed = ABT.rebuildUp' mark (ABT.amap (\a -> a {preserveAbilityAnnotations = True}) (printAnnotate ppe core))
   in ABT.annotate ((annotation printed) {explicitDictionaries = True}) printed
  where
    mark term = case term of
      Var' _ -> tagged
      Ref' _ -> tagged
      Constructor' _ -> tagged
      Request' _ -> tagged
      _ -> term
      where
        tagged = ABT.annotate ((annotation term) {explicitDictionaries = True}) term

-- Give binders and their uses the same printable name, retaining lexical scope.
-- Baking fresh IDs alone is insufficient: x with ID 1 can collide with x1.
printableLocals :: (Var v) => Term v a -> Term v a
printableLocals term = evalState (go Map.empty term) (Set.map Var.bakeId (ABT.freeVars term))
  where
    go names node = case ABT.out node of
      ABT.Var v -> pure (ABT.annotatedVar (annotation node) (Map.findWithDefault v v names))
      ABT.Abs v body -> do
        used <- State.get
        let choose candidate
              | Set.member candidate used = choose (Var.bakeId (Var.freshIn used candidate))
              | otherwise = candidate
            name = choose $ case Var.typeOf v of
              Var.Delay -> Var.named "_delay"
              Var.User "()" -> Var.named "_delay"
              _ -> Var.bakeId v
        State.put (Set.insert name used)
        ABT.abs' (annotation node) name <$> go (Map.insert v name names) body
      ABT.Cycle body -> ABT.cycle' (annotation node) <$> go names body
      ABT.Tm functor -> ABT.tm' (annotation node) <$> traverse (go names) functor

-- | Like 'prettyBinding', but elides the type signature (if any).
prettyBindingWithoutTypeSignature ::
  (Var v) =>
  PrettyPrintEnv ->
  HQ.HashQualified Name ->
  Term2 v at ap v a ->
  Pretty SyntaxText
prettyBindingWithoutTypeSignature =
  prettyBinding_ renderPrettyBindingWithoutTypeSignature

prettyBinding_ ::
  (Var v) =>
  (PrettyBinding -> Pretty SyntaxText) ->
  PrettyPrintEnv ->
  HQ.HashQualified Name ->
  Term2 v at ap v a ->
  Pretty SyntaxText
prettyBinding_ go ppe n tm =
  runPretty (avoidShadowing tm ppe) . fmap go $ prettyBinding0 (ac Basement Block Map.empty MaybeDoc) n tm

-- | Like 'prettyBinding', but uses raw strings for multiline text literals.
-- This is useful for diff output where we want actual newlines for better diffing.
prettyBindingForDiff ::
  (Var v) =>
  PrettyPrintEnv ->
  HQ.HashQualified Name ->
  Term2 v at ap v a ->
  Pretty SyntaxText
prettyBindingForDiff ppe n tm =
  runPrettyForDiff (avoidShadowing tm ppe) . fmap renderPrettyBinding $ prettyBinding0 (ac Basement Block Map.empty MaybeDoc) n tm

prettyBinding' ::
  (Var v) =>
  PrettyPrintEnv ->
  Width ->
  HQ.HashQualified Name ->
  Term v a ->
  ColorText
prettyBinding' ppe width v = PP.render width . PP.syntaxToColor . prettyBinding ppe v

prettyBinding0 ::
  (HasCallStack, MonadPretty v m) =>
  AmbientContext ->
  HQ.HashQualified Name ->
  Term2 v at ap v a ->
  m PrettyBinding
prettyBinding0 ac v tm = do
  env <- ask
  local (set #freeTerms (ABT.freeVars tm)) (prettyBinding0' ac v (printAnnotate env.ppe tm))

prettyBinding0' ::
  (MonadPretty v m) =>
  AmbientContext ->
  HQ.HashQualified Name ->
  Term3 v PrintAnnotation ->
  m PrettyBinding
prettyBinding0' a@AmbientContext {imports = im, docContext = doc} v term =
  go (symbolic && isBinary term) term
  where
    go infix' binding =
      case binding of
        _ | explicitDictionaries (annotation binding) -> do
          body <- pretty0 a binding
          pure (PrettyBinding Nothing (PP.group (renderName v <> fmt S.BindingEquals " =") `PP.hang` body))
        Ann' tm tp | givenBinding (annotation binding) -> do
          signature <- TypePrinter.prettyRaw im (-1) tp
          expression <- pretty0 a tm
          pure (PrettyBinding Nothing (PP.group (fmt S.ControlKeyword "given " <> renderName v <> fmt S.TypeAscriptionColon " :" `PP.hang` signature <> fmt S.BindingEquals " =") `PP.hang` expression))
        Ann' tm tp -> do
          -- If the term is an annotated function,
          -- we want to print the type signature on the previous line.
          -- The TypePrinter.pretty0 function prints the type, and uses a
          -- Reader monad with (Set v) in it to track which type variables are
          -- bound in the outer scope. We use that to determine if the type
          -- printer should avoid capture of those variables.
          let avoidCapture = case tp of
                ForallsNamed' vs _ -> addTypeVars vs
                _ -> id
          tp' <- (if preserveAbilityAnnotations (annotation binding) then TypePrinter.prettyRaw else TypePrinter.pretty0) im (-1) tp
          tm' <- avoidCapture (prettyBinding0' a v tm)
          pure
            PrettyBinding
              { typeSignature = Just (PP.group (renderName v <> PP.hang (fmt S.TypeAscriptionColon " :") tp')),
                term = PP.group (renderPrettyBinding tm')
              }
        -- A binding of the section syntax prints as `name = (@foo)`.
        (asRecordSection -> Just _) -> do
          prettyBody <- pretty0 (ac (precedence a) Block im doc) binding
          pure $
            PrettyBinding
              { typeSignature = Nothing,
                term =
                  PP.group $
                    PP.group (renderName v <> fmt S.BindingEquals " =") `PP.hang` prettyBody
              }
        LamsNamedMatch' vs branches -> do
          branches' <- printCase im doc branches
          pure
            PrettyBinding
              { typeSignature = Nothing,
                term =
                  PP.group $
                    PP.group
                      ( defnLhs v vs
                          <> fmt S.BindingEquals " ="
                          <> " "
                          <> fmt
                            S.ControlKeyword
                            "cases"
                      )
                      `PP.hang` branches'
              }
        LamsNamedOrDelay' vs body -> do
          prettyBody <- pretty0 (ac (precedence a) Block im doc) body
          case body of
            -- allow soft hangs when first line is a function application
            -- that ends in a delay or other soft-hangable element
            --   foo = fork loc do
            --     ...
            --   foo =
            --     fork loc do
            --       ...
            Apps' _f args
              | Just (_, last) <- unsnoc args,
                isSoftHangable last ->
                  pure $
                    PrettyBinding
                      { typeSignature = Nothing,
                        term =
                          PP.group $
                            PP.group (defnLhs v vs <> fmt S.BindingEquals " = ")
                              <> prettyBody
                                `PP.orElse` ("\n" <> PP.indentN 2 prettyBody)
                      }
            _ ->
              pure $
                -- Special case for 'let being on the same line
                let hang = if isSoftHangable body then PP.softHang else PP.hang
                 in PrettyBinding
                      { typeSignature = Nothing,
                        term =
                          PP.group $
                            PP.group (defnLhs v vs <> fmt S.BindingEquals " =") `hang` prettyBody
                      }
        t -> error ("prettyBinding0: unexpected term: " ++ show t)
      where
        defnLhs v vs
          | infix' = case vs of
              x : y : _ ->
                PP.sep
                  " "
                  [ fmt S.Var $ prettyBinder x,
                    styleHashQualified'' (fmt $ S.HashQualifier v) $ elideFQN im v,
                    fmt S.Var $ prettyBinder y
                  ]
              [x] ->
                PP.sep
                  " "
                  [ renderName v,
                    fmt S.Var $ prettyBinder x
                  ]
              _ -> l "error"
          | null vs = renderName v
          | otherwise = renderName v `PP.hang` args vs
        args = PP.spacedMap $ fmt S.Var . prettyBinder
        renderName n =
          let n' = elideFQN im n
           in parenIfInfix n' NonInfix $ styleHashQualified'' (fmt $ S.HashQualifier n') n'
    symbolic = isSymbolic v
    isBinary = \case
      Ann' tm _ -> isBinary tm
      LamsNamedMatch' vs _ -> length vs == 1
      LamsNamedOrDelay' vs _ -> length vs == 2
      _ -> False -- unhittable

isDocLiteral :: Term3 v PrintAnnotation -> Bool
isDocLiteral term = case term of
  DD.DocJoin segs -> all isDocLiteral segs
  DD.DocBlob _ -> True
  DD.DocLink (DD.LinkTerm (TermLink' _)) -> True
  DD.DocLink (DD.LinkType (TypeLink' _)) -> True
  DD.DocSource (DD.LinkTerm (TermLink' _)) -> True
  DD.DocSource (DD.LinkType (TypeLink' _)) -> True
  DD.DocSignature (TermLink' _) -> True
  DD.DocEvaluate (TermLink' _) -> True
  Ref' _ -> True -- @[include]
  _ -> False

-- Similar to DisplayValues.displayDoc, but does not follow and expand references.
prettyDoc :: (Var v) => PrettyPrintEnv -> Imports -> Term3 v a -> Pretty SyntaxText
prettyDoc n im term =
  mconcat
    [ fmt S.DocDelimiter $ l "{{ ",
      go term,
      spaceUnlessBroken,
      fmt S.DocDelimiter $ l "}}"
    ]
  where
    go (DD.DocJoin segs) = foldMap go segs
    go (DD.DocBlob txt) = PP.paragraphyText (escaped txt)
    go (DD.DocLink (DD.LinkTerm (TermLink' r))) =
      curlyRef . fmt (S.TermReference (PrettyPrintEnv.termFQN n r) r) $ fmtTerm r
    go (DD.DocLink (DD.LinkType (TypeLink' r))) =
      curlyRef $ fmt S.DocKeyword (l "type ") <> fmt (S.TypeReference (PrettyPrintEnv.typeFQN n r) r) (fmtType r)
    go (DD.DocSource (DD.LinkTerm (TermLink' r))) =
      atKeyword "source" $ fmtTerm r
    go (DD.DocSource (DD.LinkType (TypeLink' r))) =
      atKeyword "source" $ fmtType r
    go (DD.DocSignature (TermLink' r)) =
      atKeyword "signature" $ fmtTerm r
    go (DD.DocEvaluate (TermLink' r)) =
      atKeyword "eval" $ fmtTerm r
    go (Ref' r) = curlyRef . curlyRef . fmtTerm $ Referent.Ref r
    go _ = l $ "(invalid doc literal: " ++ show term ++ ")"
    fmtName s = styleHashQualified'' (fmt $ S.HashQualifier s) $ elideFQN im s
    fmtTerm r = fmtName $ PrettyPrintEnv.termName n r
    fmtType r = fmtName $ PrettyPrintEnv.typeName n r
    atKeyword w content =
      fmt S.DocDelimiter (l "@") <> fmt S.DocKeyword (l w) <> curlyRef content
    curlyRef content = fmt S.DocDelimiter (l "{") <> content <> fmt S.DocDelimiter (l "}")
    escaped = Text.replace "{{" "`{{`" . Text.replace "}}" "`}}`"
    spaceUnlessBroken = PP.orElse " " ""

paren :: Bool -> Pretty SyntaxText -> Pretty SyntaxText
paren b s = PP.group $ parenNoGroup b s

parenNoGroup :: Bool -> Pretty SyntaxText -> Pretty SyntaxText
parenNoGroup True s = fmt S.Parenthesis "(" <> s <> fmt S.Parenthesis ")"
parenNoGroup False s = s

parenIfInfix ::
  HQ.HashQualified Name ->
  InfixContext ->
  (Pretty SyntaxText -> Pretty SyntaxText)
parenIfInfix name ic =
  if isSymbolic name && ic == NonInfix then paren True else id

l :: (IsString s) => String -> Pretty s
l = fromString

isSymbolic :: HQ.HashQualified Name -> Bool
isSymbolic =
  maybe False Name.isSymboly . HQ.toName

emptyAc :: AmbientContext
emptyAc = ac Bottom Normal Map.empty MaybeDoc

emptyBlockAc :: AmbientContext
emptyBlockAc = ac Bottom Block Map.empty MaybeDoc

ac :: Precedence -> BlockContext -> Imports -> DocLiteralContext -> AmbientContext
ac prec bc im doc = AmbientContext prec bc NonInfix im doc False

fmt :: S.Element r -> Pretty (S.SyntaxText' r) -> Pretty (S.SyntaxText' r)
fmt = PP.withSyntax

{-
   # FQN elision

   The term pretty-printer inserts `use` statements in some circumstances, to
   avoid the need for using fully-qualified names (FQNs) everywhere.  The
   following is an explanation and specification, as developed in issue #285.

   As an example, instead of

     foo p q r =
       if p then Util.bar q else Util.bar r

   we actually output the following.

     foo p q r =
       use Util bar
       if p then bar q else bar r

   Here, the `use` statement `use Util bar` has been inserted at the start of
   the block statement containing the `if`.  Within that scope, `Util.bar` can
   be referred to just with `bar`.  We say `Util` is the prefix, and `bar` is
   the suffix.

   When choosing where to place `use` statements, the pretty-printer tries to
   - float them down, deeper into the syntax tree, to keep them visually close
     to the use sites ('usages') of the names involved, but also tries to
   - minimize the number of repetitions of `use` statements for the same names
     by floating them up, towards the top of the syntax tree, so that one
     `use` statement takes effect over more name usages.

   It avoids producing output like the following.

     foo p q r =
       use My bar
       if p then bar q else Your.bar r

   Here `My.bar` is imported with a `use` statement, but `Your.bar` is not.
   We avoid this because it would be easy to misread `bar` as meaning
   `Your.bar`.  Instead both names are output fully qualified.

   This means that a `use` statement is only emitted for a name
   when the suffix is unique, across all the names referenced in the scope of
   the `use` statement.

   We don't emit a `use` statement for a name if it only occurs once within
   the scope (unless it's an infix operator, since they look nicer without
   a namespace qualifier.)

   The emitted code does not depend on Type-Driven Name Resolution (TDNR).
   For example, we emit
     foo =
       use Nat +
       1 + 2
   even though TDNR means that `foo = 1 + 2` would have had the same
   meaning.  That avoids the reader having to run typechecker logic in their
   head in order to know what functions are being called.

   Multi-level name qualification is allowed - like `Foo.Bar.baz`.  The
   pretty-printer tries to strip off as many sections of the prefix as
   possible, without causing a clash with other names.  If more sections
   can be stripped off, further down the tree, then it does this too.

   ## Specification

   We output a `use` statement for prefix P and suffix S at a given scope if
     - the scope is a block statement (so the `use` is syntactically valid)
     - the number of usages of the thing referred to by P.S within the scope
       - is > 1, or
       - is 1, and S is an infix operator
     - [uniqueness] there is no other Q with Q.S used in that scope
     - there is no longer prefix PP (and suffix s, with PP.s == P.S) which
       satisfies uniqueness
     - [narrowness] there is no block statement further down inside this one
       which contains all of the usages.

   Use statements in a block statement are sorted alphabetically by prefix.
   Suffixes covered by a single use statement are sorted alphabetically.
   Note that each `use` line cannot be line-broken.  Ideally they would
   fit the available space by splitting into multiple separate `use` lines.

   ## Algorithm

   Bubbling up from the leaves of the syntax tree, we calculate for each
   node, a `Map Suffix (Map Prefix Int)` (the 'usages map'), where the `Int`
   is the number of usages of Prefix.Suffix at/under that node.  (Note that
   a usage of `A.B.c` corresponds to two entries in the outer map.)  See
   `printAnnotate`.

   Once we have this decoration on all the terms, we start pretty-printing.
   As we recurse back down through the tree, we keep a `Map Name Suffix` (the
   'imports map'), to record the effect of all the `use` statements we've added
   in the nodes above.  When outputting names, we check this map to work out
   how to render them, using any suffix we find, or else falling back to the
   FQN.  At each block statement, each suffix in that term's usages map is a
   candidate to be imported with a use statement, subject to the various
   rules in the specification.

   # Debugging

   Start by enabling the tracing in elideFQN in PrettyPrintEnv.hs.

   There's also tracing in allInSubBlock to help when the narrowness check
   is playing up.

   # Semantics of imports

   Here is some background on how imports work.

   `use XYZ blah` brings `XYZ.blah` into scope, bound to the name `blah`. More
   generally, `use` is followed by a FQN prefix, then the local suffix.
   Concatenate the FQN prefix with the local suffix, with a dot between them,
   and you get the FQN, which is bound to the name equal to the local suffix.

   `use XYZ blah qux` is equivalent to the two statements (and this
   generalizes for any N symbols):
     use XYZ blah
     use XYZ qux

   This syntax works the same even if XYZ or blah have dots in them, so:
   `use Util.External My.Foo` brings `Util.External.My.Foo` into scope, bound
   to the name `My.Foo`.

   That's it. No wildcard imports, imports that do renaming, etc. We can
   consider adding some features like this later.
-}

data PrintAnnotation = PrintAnnotation
  { -- For each suffix that appears in/under this term, the set of prefixes
    -- used with that suffix, and how many times each occurs.
    usages :: Map Suffix (Map Prefix Int),
    explicitDictionaries :: Bool,
    preserveAbilityAnnotations :: Bool,
    givenBinding :: Bool
  }
  deriving (Show)

instance Semigroup PrintAnnotation where
  a <> b =
    PrintAnnotation
      { usages = Map.unionWith f (usages a) (usages b),
        explicitDictionaries = explicitDictionaries a || explicitDictionaries b,
        preserveAbilityAnnotations = preserveAbilityAnnotations a || preserveAbilityAnnotations b,
        givenBinding = False
      }
    where
      f a' b' = Map.unionWith (+) a' b'

instance Monoid PrintAnnotation where
  mempty = PrintAnnotation {usages = Map.empty, explicitDictionaries = False, preserveAbilityAnnotations = False, givenBinding = False}

suffixCounterTerm :: (HasCallStack, Var v) => PrettyPrintEnv -> Set Name -> Set Name -> Term2 v at ap v a -> PrintAnnotation
suffixCounterTerm n usedTm usedTy = \case
  Ref' r -> countHQ usedTm $ PrettyPrintEnv.termName n (Referent.Ref r)
  Constructor' r | noImportRefs (r ^. ConstructorReference.reference_) -> mempty
  Constructor' r -> countHQ usedTm $ PrettyPrintEnv.termName n (Referent.Con r CT.Data)
  Request' r -> countHQ usedTm $ PrettyPrintEnv.termName n (Referent.Con r CT.Effect)
  Ann' _ t -> countTypeUsages n usedTy t
  Match' _ bs ->
    let pat (MatchCase p _ _) = p
     in foldMap (countPatternUsages n usedTm . pat) bs
  _ -> mempty

suffixCounterType :: (HasCallStack, Var v) => PrettyPrintEnv -> Set Name -> Type v a -> PrintAnnotation
suffixCounterType n used = \case
  -- Display variables can contain type syntax such as (), rather than a
  -- namespace name. Only actual names can contribute to an import clause.
  Type.Var' v -> foldMap (countHQ used) (HQ.parseText (Var.name v))
  Type.Ref' r | noImportRefs r || r == Type.listRef -> mempty
  Type.Ref' r -> countHQ used $ PrettyPrintEnv.typeName n r
  _ -> mempty

printAnnotate :: (HasCallStack, Var v, Ord v) => PrettyPrintEnv -> Term2 v at ap v a -> Term3 v PrintAnnotation
printAnnotate = printAnnotateWith (const id)

-- Apply semantic flags after collecting usages, so a child's intent cannot
-- accidentally spread to its parents.
printAnnotateWith :: (HasCallStack, Var v, Ord v) => (a -> PrintAnnotation -> PrintAnnotation) -> PrettyPrintEnv -> Term2 v at ap v a -> Term3 v PrintAnnotation
printAnnotateWith decorate n tm =
  fmap (uncurry decorate) (go annotated)
  where
    annotated = reannotateUp (suffixCounterTerm n usedTermNames usedTypeNames) tm
    -- See `countHQ` to see how these are used to make sure that
    -- a `use` clause doesn't introduce shadowing of a local variable
    usedTermNames =
      Set.fromList [n | v <- ABT.allVars tm, n <- varToName v]
    usedTypeNames =
      Set.fromList [n | Ann' _ ty <- ABT.subterms tm, v <- ABT.allVars ty, n <- varToName v]
    varToName = toList . Name.parseText . Var.name . Var.reset
    go :: (Ord v) => Term2 v at ap v b -> Term2 v () () v b
    go = extraMap' id (const ()) (const ())
    isLiteral :: Term2 v at ap v a -> Bool
    isLiteral (Bytes' _) = True
    isLiteral _ = False
    reannotateUp g t = case ABT.out t of
      ABT.Var v -> ABT.annotatedVar (annotation t, g t) v
      ABT.Cycle body ->
        let body' = reannotateUp g body
         in ABT.cycle' (annotation t, snd (annotation body')) body'
      ABT.Abs v body ->
        let body' = reannotateUp g body
         in ABT.abs' (annotation t, snd (annotation body')) v body'
      ABT.Tm body ->
        -- literals like 0xsaaff don't contribute to the annotations
        -- even though they desugar to function calls
        let body' = reannotateUp g <$> body
            ann = if isLiteral t then mempty else g t <> foldMap (snd . annotation) body'
         in ABT.tm' (annotation t, ann) body'

countTypeUsages :: (Var v, Ord v) => PrettyPrintEnv -> Set Name -> Type v a -> PrintAnnotation
countTypeUsages n usedTy t = snd $ annotation $ reannotateUp (suffixCounterType n usedTy) t

countPatternUsages :: (HasCallStack) => PrettyPrintEnv -> Set Name -> Pattern loc -> PrintAnnotation
countPatternUsages n usedTm = Pattern.foldMap' f
  where
    f = \case
      Pattern.Unbound _ -> mempty
      Pattern.Var _ -> mempty
      Pattern.Boolean _ _ -> mempty
      Pattern.Int _ _ -> mempty
      Pattern.Nat _ _ -> mempty
      Pattern.Float _ _ -> mempty
      Pattern.Text _ _ -> mempty
      Pattern.Char _ _ -> mempty
      Pattern.Bytes _ _ -> mempty
      Pattern.As _ _ -> mempty
      Pattern.SequenceLiteral _ _ -> mempty
      Pattern.SequenceOp {} -> mempty
      Pattern.EffectPure _ _ -> mempty
      Pattern.EffectBind _ r _ _ -> countHQ usedTm $ PrettyPrintEnv.patternName n r
      Pattern.Constructor _ r _ ->
        if noImportRefs (r ^. ConstructorReference.reference_)
          then mempty
          else countHQ usedTm $ PrettyPrintEnv.patternName n r
      Pattern.RecordLiteral _loc fields ->
        foldMap (countPatternUsages n usedTm) fields
      Pattern.Marked _ _ _ -> mempty
      Pattern.LiteralForm _ _ _ -> mempty

countHQ :: (HasCallStack) => Set Name -> HQ.HashQualified Name -> PrintAnnotation
countHQ used (HQ.NameOnly n)
  -- Names that are marked 'used' aren't considered for `use` clause insertion
  -- So if a variable 'foo' is used, then we won't insert a `use` clause for
  -- the reference `Qux.quaffle.foo`.
  | Just n' <- Set.lookupLE n used, Name.endsWith n n' = mempty
countHQ _ hq =
  HQ.toName hq & foldMap \n ->
    if Name.isRelative n
      then
        PrintAnnotation
          { usages =
              Map.fromList do
                (p, s) <- Name.splits n
                pure (Name.toText s, Map.singleton (map NameSegment.toEscapedText p) 1),
            explicitDictionaries = False,
            preserveAbilityAnnotations = False,
            givenBinding = False
          }
      else mempty

joinName :: Prefix -> Suffix -> Name
joinName p s = Name.unsafeParseText $ dotConcat $ p ++ [s]

dotConcat :: [Text] -> Text
dotConcat = Text.concat . intersperse "."

-- This predicate is used to keep certain refs out of the FQN elision annotations,
-- so that we don't get `use` statements for them.
--
-- Don't do `use () ()` or `use Pair Pair`.  Tuple syntax generates ().() and Pair.Pair
-- under the covers anyway.  This does mean that if someone is using Pair.Pair directly,
-- then they'll miss out on FQN elision for that.
--
-- Don't do `use builtin.Doc Blob`, `use builtin.Link Term`, or similar.  That avoids
-- unnecessary use statements above Doc literals and termLink/typeLink.
noImportRefs :: Reference -> Bool
noImportRefs r =
  r
    `elem` [ DD.pairRef,
             DD.unitRef,
             DD.docRef,
             DD.linkRef
           ]

infixl 0 |>

(|>) :: a -> (a -> b) -> b
x |> f = f x

-- This function gets used each time we start printing a new block statement.
-- It decides what extra imports to introduce (returning the full new set), and
-- determines some pretty-printed lines that looks like
--    use A x
--    use B y
-- providing a `[Pretty SyntaxText] -> Pretty SyntaxText` that prepends those
-- lines to the list of lines provided, and then concatenates them.
calcImports ::
  (Var v, Ord v) =>
  Imports ->
  Term3 v PrintAnnotation ->
  (Imports, [Pretty SyntaxText])
calcImports im tm = (im', render $ getUses result)
  where
    -- The guts of this function is a pipeline of transformations and filters, starting from the
    -- PrintAnnotation we built up in printAnnotate.
    -- In `result`, the Name matches Prefix ++ Suffix; and the Int is the number of usages in this scope.
    -- `result` lists all the names we're going to import, and what Prefix we'll use for each.
    result :: Map Name (Prefix, Suffix, Int)
    result =
      usages'
        |> uniqueness
        |> enoughUsages
        |> groupAndCountLength
        |> longestPrefix
        |> avoidRepeatsAndClashes
        |> narrowestPossible
    usages' :: Map Suffix (Map Prefix Int)
    usages' = usages $ annotation tm
    -- Keep only names P.S where there is no other Q with Q.S also used in this scope.
    uniqueness :: Map Suffix (Map Prefix Int) -> Map Suffix (Prefix, Int)
    uniqueness m =
      m
        |> Map.filter (\ps -> Map.size ps == 1)
        |> Map.map (head . Map.toList)
    -- Keep only names where the number of usages in this scope
    --   - is > 1, or
    --   - is 1, and S is an infix operator.
    -- Also drop names with an empty prefix.
    lookupOrDie s m = fromMaybe msg (Map.lookup s m)
      where
        msg = error $ "TermPrinter.enoughUsages " <> show (s, m)

    enoughUsages :: Map Suffix (Prefix, Int) -> Map Suffix (Prefix, Int)
    enoughUsages m =
      Map.keys m
        |> filter
          ( \s ->
              let (p, i) = lookupOrDie s m
               in (i > 1 || either (const False) Name.isSymboly (Name.parseTextEither s)) && not (null p)
          )
        |> map (\s -> (s, lookupOrDie s m))
        |> Map.fromList
    -- Group by `Prefix ++ Suffix`, and then by `length Prefix`
    groupAndCountLength :: Map Suffix (Prefix, Int) -> Map (Name, Int) (Prefix, Suffix, Int)
    groupAndCountLength m =
      Map.toList m
        |> map
          ( \(s, (p, i)) ->
              let n = joinName p s
                  l = length p
               in ((n, l), (p, s, i))
          )
        |> Map.fromList
    -- For each k1, choose the v with the largest k2.
    longestPrefix :: (Show k1, Show k2, Ord k1, Ord k2) => Map (k1, k2) v -> Map k1 v
    longestPrefix m =
      let k1s = Set.map fst $ Map.keysSet m
          k2s =
            k1s
              |> Map.fromSet
                ( \k1' ->
                    Map.keysSet m
                      |> Set.filter (\(k1, _) -> k1 == k1')
                      |> Set.map snd
                )
          maxk2s = Map.map maximum k2s
          err k1 k2 =
            error $
              "TermPrinter.longestPrefix not found "
                <> show (k1, k2)
                <> " in "
                <> show maxk2s
       in Map.mapWithKey (\k1 k2 -> fromMaybe (err k1 k2) $ Map.lookup (k1, k2) m) maxk2s
    -- Don't do another `use` for a name for which we've already done one, unless the
    -- new suffix is shorter.
    avoidRepeatsAndClashes :: Map Name (Prefix, Suffix, Int) -> Map Name (Prefix, Suffix, Int)
    avoidRepeatsAndClashes = Map.filterWithKey $
      \n (_, s', _) -> case Map.lookup n im of
        Just s -> Text.length s' < Text.length s
        Nothing -> True
    -- Is there a strictly smaller block term underneath this one, containing all the usages
    -- of some of the names?  Skip emitting `use` statements for those, so we can do it
    -- further down, closer to the use sites.
    narrowestPossible :: Map Name (Prefix, Suffix, Int) -> Map Name (Prefix, Suffix, Int)
    narrowestPossible m = m |> Map.filter (\(p, s, i) -> not $ allInSubBlock tm p s i)
    -- `union` is left-biased, so this can replace existing imports.
    im' = getImportMapAdditions result `Map.union` im
    getImportMapAdditions :: Map Name (Prefix, Suffix, Int) -> Map Name Suffix
    getImportMapAdditions = Map.map (\(_, s, _) -> s)
    getUses :: Map Name (Prefix, Suffix, Int) -> Map Prefix (Set Suffix)
    getUses m =
      Map.elems m
        |> map (\(p, s, _) -> (p, Set.singleton s))
        |> Map.fromListWith Set.union
    render m =
      Map.mapWithKey
        ( \p ss ->
            fmt S.UseKeyword (l "use ")
              <> fmt S.UsePrefix (intercalateMap (l ".") (l . unpack) p)
              <> l " "
              <> fmt S.UseSuffix (intercalateMap (l " ") (l . unpack) (Set.toList ss))
        )
        m
        |> Map.toList
        |> map snd

-- Given a block term and a name (Prefix, Suffix) of interest, is there a
-- strictly smaller blockterm within it, containing all usages of that name?
-- A blockterm is a place where the syntax lets us put a use statement, like the
-- branches of an if/then/else.
-- We traverse the block terms by traversing the whole subtree with ABT.find,
-- and paying attention to those subterms that look like a blockterm.
-- This is complicated by the fact that you can't always tell if a term is a
-- blockterm just by looking at it: in some cases you can only tell when you can
-- see it in the context of the wider term that contains it. So actually we
-- traverse the tree, at each term looking for child terms that are block terms,
-- and see if any of those contain all the usages of the name.
-- Cut out the occurrences of "const id $" to get tracing.
allInSubBlock ::
  (Var v, Ord v) =>
  Term3 v PrintAnnotation ->
  Prefix ->
  Suffix ->
  Int ->
  Bool
allInSubBlock tm p s i =
  let found = concat $ ABT.find finder tm
      result = any (/= tm) found
      tr =
        id
   in tr result
  where
    getUsages t =
      annotation t
        |> usages
        |> Map.lookup s
        |> fmap (Map.lookup p)
        |> join
        |> fromMaybe 0
    finder t =
      let result =
            let i' = getUsages t
             in if i' < i
                  then ABT.Prune
                  else
                    let found = filter hit $ immediateChildBlockTerms t
                     in if i' == i && not (null found)
                          then ABT.Found found
                          else ABT.Continue
          -- children =
          --   concatMap
          --     (\t -> "child: " ++ show t ++ "\n")
          --     ( immediateChildBlockTerms t
          --     )
          tr =
            id
       in tr result
    hit t = getUsages t == i

-- Return any blockterms at or immediately under this term. Has to match the
-- places in the syntax that get a call to `calcImports` in `pretty0`.
-- AST nodes that do a calcImports in pretty0, in order to try and emit a `use`
-- statement, need to be emitted also by this function, otherwise the `use`
-- statement may come out at an enclosing scope instead.
immediateChildBlockTerms ::
  forall a ap at v vt. (Var vt, Var v) => Term2 vt at ap v a -> [Term2 vt at ap v a]
immediateChildBlockTerms = \case
  LetBlock bs e -> concatMap doLet bs ++ handleDelay e
  _ -> []
  where
    handleDelay (Delay' b) | isLet b = [b]
    handleDelay _ = []
    doLet :: LetBindings v (Term2 vt at ap v a) -> [Term2 vt at ap v a]
    doLet = \case
      LetBindings bindings -> concatMap doLet2 bindings
      LetrecBindings bindings -> concatMap doLet2 bindings
    doLet2 (v, Ann' tm _) = doLet2 (v, tm)
    -- we don't consider 'body' to be a place we can insert a `use`
    -- clause unless it's already a let block. This avoids silliness like:
    --   x = 1 + 1
    -- turning into
    --   x =
    --    use Nat +
    --    1 + 1
    doLet2 (v, LamsNamedOpt' _ body) = [body | not (Var.isAction v), isLet body]
    doLet2 t = error (show t) []

isSoftHangable :: (Var v) => Term2 vt at ap v a -> Bool
-- isSoftHangable (Delay' d) = isLet d || isSoftHangable d || case d of
--    Match' scrute cases -> isDestructuringBind scrute cases
--    _ -> False
isSoftHangable (Delay' _) = True --
isSoftHangable (LamsNamedMatch' [] _) = True
isSoftHangable (Match' scrute cases) = not (isDestructuringBind scrute cases)
isSoftHangable _ = False

isLet :: Term2 vt at ap v a -> Bool
isLet (Let1Named' {}) = True
isLet (LetRecNamed' {}) = True
isLet _ = False

-- Matches with a single case, no variable shadowing, and where the pattern
-- has no literals are treated as destructuring bind, for instance:
--   match blah with (x,y) -> body
-- BECOMES
--   (x,y) = blah
--   body
-- BUT
--   match (y,x) with (x,y) -> body
-- Has shadowing, is rendered as a regular `match`.
--   match blah with 42 -> body
-- Pattern has (is) a literal, rendered as a regular match (rather than `42 = blah; body`)

-- | Recognize the term that `base@field` desugars to: a match with one
-- irrefutable single-field record pattern whose body is just the bound
-- variable. Printing it back as a projection keeps `view` showing the syntax
-- that was written.
-- | Recognises `@foo`: a read of the `foo` field of the record being updated, which
-- is a projection on the variable a record-set block binds to that record.
asRecordTargetProjection :: (Var v) => Term3 v PrintAnnotation -> Maybe Text
asRecordTargetProjection = \case
  Match' (Var' target) [MatchCase (Pattern.RecordLiteral _ fields) Nothing (AbsN' [v] (Var' v'))]
    | Var.name target == recordSetTargetName,
      v == v',
      [(field, Pattern.Var _)] <- Map.toList fields ->
        Just field
  _ -> Nothing

asRecordProjection ::
  (Var v) => Term3 v a -> Maybe (Term3 v a, Text)
asRecordProjection = \case
  Match' scrutinee [MatchCase (Pattern.RecordLiteral _ fields) Nothing (AbsN' [v] (Var' v'))]
    | v == v',
      [(field, Pattern.Var _)] <- Map.toList fields ->
        Just (scrutinee, field)
  _ -> Nothing

-- | Recognize the record sections @(\@foo)@ and @(\@foo.set)@, which the parser
-- desugars to @r -> r\@foo@ and @r v -> r \@foo.set v@ — a body mentioning
-- nothing but its own binders, so matching them cannot capture. Each
-- constructor carries the field name, those binders, and the term they act on
-- (the projection, or the set): what a saturated application reduces to.
data RecordSection v a
  = -- | @(\@foo)@ reads the field.
    RecordGetter Text v (Term3 v a)
  | -- | @(\@foo.set)@ writes it.
    RecordSetter Text v v (Term3 v a)

sectionField :: RecordSection v a -> Text
sectionField = \case
  RecordGetter field _ _ -> field
  RecordSetter field _ _ _ -> field

asRecordSection :: (Var v) => Term3 v a -> Maybe (RecordSection v a)
asRecordSection = \case
  LamNamed' r body@(asRecordProjection -> Just (Var' r', field))
    | r == r' -> Just (RecordGetter field r body)
  LamNamed' r (LamNamed' v inner@(RecordSet' field (Var' r') (Var' v')))
    | r == r', v == v' -> Just (RecordSetter field r v inner)
  _ -> Nothing

isDestructuringBind :: (Ord v) => ABT.Term f v a -> [MatchCase loc (ABT.Term f v a)] -> Bool
isDestructuringBind scrutinee [MatchCase pat _ (ABT.AbsN' vs _)] =
  all (`Set.notMember` ABT.freeVars scrutinee) vs && not (hasLiteral pat)
  where
    hasLiteral p = case p of
      Pattern.Int _ _ -> True
      Pattern.Boolean _ _ -> True
      Pattern.Nat _ _ -> True
      Pattern.Float _ _ -> True
      Pattern.Text _ _ -> True
      Pattern.Char _ _ -> True
      Pattern.Bytes _ _ -> True
      Pattern.Constructor _ _ ps -> any hasLiteral ps
      Pattern.RecordLiteral _loc fields ->
        any hasLiteral fields
      Pattern.As _ p -> hasLiteral p
      Pattern.EffectPure _ p -> hasLiteral p
      Pattern.EffectBind _ _ ps pk -> any hasLiteral (pk : ps)
      Pattern.SequenceLiteral _ ps -> any hasLiteral ps
      Pattern.SequenceOp _ p _ p2 -> hasLiteral p || hasLiteral p2
      Pattern.Marked _ _ p -> hasLiteral p
      Pattern.LiteralForm _ _ _ -> False
      Pattern.Var _ -> False
      Pattern.Unbound _ -> False
isDestructuringBind _ _ = False

isBlock :: (Var v, Ord v) => Term2 vt at ap v a -> Bool
isBlock tm =
  case tm of
    If' {} -> True
    Handle' _ _ -> True
    Match' _ _ -> True
    LetBlock _ _ -> True
    DDelay' _ -> True
    Delay' _ -> True
    _ -> False

-- A `LetBindings` is either:
--

-- * A list of nonrecusrive lets (e.g. let x = ... in let y = ... in let z = ... in ...), where each binding is in

--   scope for all subsequent bindings.
--
--   In made-up syntax:
--
--     let
--       x = ...
--     in
--       let
--         y = ...
--       in
--         let
--           z = ...
--         in
--           body
--

-- * A single letrec's bindings, where each binding is in scope for all subsequent bindings.

--
--   In made-up syntax:
--
--     letrec
--       x = ...
--       y = ...
--       z = ...
--     in
--       body
data LetBindings v term
  = LetBindings [(v, term)]
  | LetrecBindings [(v, term)]

-- | A group of let bindings (with all bound variables cached at the top level for efficiency).
--
-- The sequence has an invariant: no two `LetBindings` in a row (that would be a single `LetBindings`).
--
-- For example, the bindings
--
--   a = ...
--   b = ...
--   c = ...
--   d = ...
--   e = ...
--   f = ...
--   body
--
-- might be two lets `a` and `b`, followed by a letrec `c` and `d`, followed by a different letrec `e`, `f`:
--
--   let
--     a = ...
--   in
--     let
--       b = ...
--     in
--       letrec
--         c = ...
--         d = ...
--       in
--         letrec
--           e = ...
--           f = ...
--         in
--           body
data LetBindingsGroups v term
  = LetBindingsGroups (Set v) (Seq (LetBindings v term))

instance (Ord v) => Semigroup (LetBindingsGroups v term) where
  LetBindingsGroups vs1 bs1 <> LetBindingsGroups vs2 bs2 =
    LetBindingsGroups (Set.union vs1 vs2) (bs1 <> bs2)

letBindingsToLetBindingsGroups :: (Ord v) => [(v, term)] -> LetBindingsGroups v term
letBindingsToLetBindingsGroups bindings =
  LetBindingsGroups (Set.fromList (map fst bindings)) (Seq.singleton (LetBindings bindings))

letrecBindingsToLetBindingsGroups :: (Ord v) => [(v, term)] -> LetBindingsGroups v term
letrecBindingsToLetBindingsGroups bindings =
  LetBindingsGroups (Set.fromList (map fst bindings)) (Seq.singleton (LetrecBindings bindings))

pattern LetBlock ::
  (Ord v) =>
  [LetBindings v (Term2 vt at ap v a)] ->
  Term2 vt at ap v a ->
  Term2 vt at ap v a
pattern LetBlock bindings body <-
  (unLetBlock -> Just (LetBindingsGroups _ (Foldable.toList @Seq -> bindings), body))

-- Collects nested let/let rec blocks into one minimally nested block.
-- Handy because `let` and `let rec` blocks get rendered the same way.
-- We preserve nesting when the inner block shadows definitions in the
-- outer block.
unLetBlock ::
  forall a ap at v vt.
  (Ord v) =>
  Term2 vt at ap v a ->
  Maybe (LetBindingsGroups v (Term2 vt at ap v a), Term2 vt at ap v a)
unLetBlock = rec
  where
    dontIntersect :: LetBindingsGroups v term -> LetBindingsGroups v term -> Bool
    dontIntersect (LetBindingsGroups xs _) (LetBindingsGroups ys _) =
      Set.disjoint xs ys

    rec :: Term2 vt at ap v a -> Maybe (LetBindingsGroups v (Term2 vt at ap v a), Term2 vt at ap v a)
    rec t = case unLetRecNamed t of
      Nothing -> nonrec t
      Just (_isTop, bindings0, body) ->
        let bindings = letrecBindingsToLetBindingsGroups bindings0
         in case rec body of
              Just (innerBindings, innerBody)
                | dontIntersect bindings innerBindings ->
                    Just (bindings <> innerBindings, innerBody)
              _ -> Just (bindings, body)

    nonrec :: Term2 vt at ap v a -> Maybe (LetBindingsGroups v (Term2 vt at ap v a), Term2 vt at ap v a)
    nonrec t = case unLet t of
      Nothing -> Nothing
      Just (bindings0, body) ->
        let bindings = letBindingsToLetBindingsGroups [(v, b) | (_, v, b) <- bindings0]
         in case rec body of
              Just (innerBindings, innerBody)
                | dontIntersect bindings innerBindings ->
                    Just (bindings <> innerBindings, innerBody)
              _ -> Just (bindings, body)

pattern LamsNamedMatch' ::
  (Var v) =>
  [v] ->
  [([Pattern ap], Maybe (Term2 vt at ap v a), Term2 vt at ap v a)] ->
  Term2 vt at ap v a
pattern LamsNamedMatch' vs branches <- (unLamsMatch' -> Just (vs, branches))

-- This function is used to detect places where lambda case syntax can be used.
-- When given lambdas of a form that corresponds to a lambda case, it returns
-- `Just (varsBeforeCases, branches)`. Leading vars are the vars that should be
-- shown to the left of the `-> cases`.
--
-- For instance, if given this term:
--
--   x y z -> match z with
--     [] -> "empty"
--     (h +: t) -> "nonempty"
--
-- this function will return Just ([x,y], [[] -> "empty", (h +: t) -> "nonempty"])
-- and it would be rendered as
--
--   x y -> cases []     -> "empty"
--                h +: t -> "nonempty"
--
-- Given this term
--
--   x y z -> match (y, z) with
--     ("a", "b") -> "abba"
--     (x, y) -> y ++ x
--
-- this function will return Just ([x], [ "a" "b" -> "abba", x y -> y ++ x])
-- and it would be rendered as `x -> cases "a", "b" -> "abba"
--                                         x,    y  -> y ++ x
--
-- This function returns `Nothing` in cases where the term it is given isn't
-- a lambda, or when the lambda isn't in the correct form for lambda cases.
-- (For instance, `x -> match (x, 42) with ...` can't be written using
-- lambda case)
unLamsMatch' ::
  (Var v) =>
  Term2 vt at ap v a ->
  Maybe ([v], [([Pattern ap], Maybe (Term2 vt at ap v a), Term2 vt at ap v a)])
unLamsMatch' t = case unLamsUntilDelay' t of
  -- x -> match x with pat -> ...
  --   becomes
  -- cases pat -> ...
  Just (reverse -> (v1 : vs), Match' (Var' v1') branches)
    | -- if `v1'` is referenced in any of the branches, we can't use lambda case
      -- syntax as we need to keep the `v1'` name that was introduced
      v1 == v1' && Set.notMember v1' (Set.unions $ freeVars <$> branches) ->
        Just (reverse vs, [([p], guard, body) | MatchCase p guard body <- branches])
  -- x y z -> match (x,y,z) with (pat1, pat2, pat3) -> ...
  --   becomes
  -- cases pat1 pat2 pat3 -> ...`
  Just (reverse -> vs@(_ : _), Match' (TupleTerm' scrutes) branches)
    | multiway vs (reverse scrutes)
        &&
        -- (as above) if any of the vars are referenced in any of the branches,
        -- we need to keep the names introduced by the lambda and can't use
        -- lambda case syntax
        all notFree (take len vs)
        && all isRightArity branches
        && len /= 0 -> -- all patterns need to match arity of scrutes
        Just (reverse (drop len vs), branches')
    where
      isRightArity (MatchCase (TuplePattern ps) _ _) = length ps == len
      isRightArity MatchCase {} = False
      len = length scrutes
      fvs = Set.unions $ freeVars <$> branches
      notFree v = Set.notMember v fvs
      branches' = [(ps, guard, body) | MatchCase (TuplePattern ps) guard body <- branches]
  _ -> Nothing
  where
    -- multiway vs tms checks that length tms <= length vs, and their common prefix
    -- is all matching variables
    multiway _ [] = True
    multiway (h : t) (Var' h2 : t2) | h == h2 = multiway t t2
    multiway _ _ = False
    freeVars (MatchCase _ g rhs) =
      let guardVars = maybe Set.empty ABT.freeVars g
          rhsVars = ABT.freeVars rhs
       in Set.union guardVars rhsVars

pattern Bytes' :: [Word64] -> Term2 v at ap v a
pattern Bytes' bs <- (toBytes -> Just bs)

toBytes :: Term2 v at ap v a -> Maybe [Word64]
toBytes (App' (Builtin' "Bytes.fromList") (List' bs)) =
  toList <$> traverse go bs
  where
    go (Nat' n) = Just n
    go _ = Nothing
toBytes _ = Nothing

-- | Pretty-print a Doc2 (if the term is a Doc2). As a convenience, strips type annotation (if any).
prettyDoc2 :: (Var v) => PrettyPrintEnv -> Term2 v at ap v a -> Maybe (Pretty SyntaxText)
prettyDoc2 ppe =
  \(stripAnn -> doc) ->
    runPretty (avoidShadowing doc ppe) (prettyDoc2_ emptyAc (printAnnotate ppe doc))
  where
    stripAnn = \case
      Ann' t _ -> t
      t -> t

prettyDoc2_ ::
  forall v m.
  (MonadPretty v m) =>
  AmbientContext ->
  Term3 v PrintAnnotation ->
  m (Maybe (Pretty SyntaxText))
prettyDoc2_ ac tm = do
  env <- ask
  let brace p =
        if PP.isMultiLine p
          then fmt S.DocDelimiter "{{" <> PP.newline <> p <> PP.newline <> fmt S.DocDelimiter "}}"
          else fmt S.DocDelimiter "{{" <> PP.softbreak <> p <> PP.softbreak <> fmt S.DocDelimiter "}}"
      bail tm = brace <$> pretty0 ac tm
      contains :: Char -> Pretty SyntaxText -> Bool
      contains c p =
        PP.toPlain 0 (PP.syntaxToColor p)
          & Text.elem c
      -- Finds the longest run of a character and return one bigger than that
      longestRun c s =
        case filter (\s -> Text.take 2 s == Text.pack [c, c]) $
          Text.group (PP.toPlain 0 $ PP.syntaxToColor s) of
          [] -> 2
          x -> 1 + maximum (map Text.length x)
      oneMore c inner = replicate (longestRun c inner) c
      makeFence inner = PP.string $ replicate (max 3 $ longestRun '`' inner) '`'
      go :: Width -> Term3 v PrintAnnotation -> m (Pretty SyntaxText)
      go hdr = \case
        (toDocTransclude env.ppe -> Just d) ->
          bail d
        (toDocUntitledSection env.ppe -> Just ds) ->
          sepBlankline ds
        (toDocSection env.ppe -> Just (title, ds)) -> do
          prettyTitle <- rec title
          prettyDs <- intercalateMapM "\n\n" (go (hdr + 1)) ds
          pure $
            PP.lines
              [ PP.string (replicate (PP.widthToInt hdr) '#') <> " " <> prettyTitle,
                "",
                PP.indentN (hdr + 1) prettyDs
              ]
        (toDocParagraph env.ppe -> Just ds) ->
          PP.wrap . mconcat <$> traverse rec ds
        (toDocBulletedList env.ppe -> Just ds) -> do
          PP.lines <$> traverse item ds
          where
            item d = ("* " <>) . PP.indentAfterNewline "  " <$> rec d
        (toDocNumberedList env.ppe -> Just (n, ds)) ->
          PP.column2 <$> traverse item (zip [n ..] ds)
          where
            item (n, d) = (PP.group (PP.shown n <> "."),) <$> rec d
        (toDocWord env.ppe -> Just t) ->
          pure $ PP.text t
        (toDocCode env.ppe -> Just d) -> do
          inner <- rec d
          let quotes =
                -- Prefer ` if there aren't any in the inner text,
                -- otherwise use one more than the longest run of ' in the inner text
                if contains '`' inner
                  then PP.string $ oneMore '\'' inner
                  else PP.string "`"
          pure $ PP.group $ quotes <> inner <> quotes
        (toDocJoin env.ppe -> Just ds) -> foldMapM rec ds
        (toDocItalic env.ppe -> Just d) -> do
          inner <- rec d
          let underscores = PP.string $ oneMore '_' inner
          pure $ PP.group $ underscores <> inner <> underscores
        (toDocBold env.ppe -> Just d) -> do
          inner <- rec d
          let stars = PP.string $ oneMore '*' inner
          pure $ PP.group $ stars <> inner <> stars
        (toDocStrikethrough env.ppe -> Just d) -> do
          inner <- rec d
          let quotes = PP.string $ oneMore '~' inner
          pure $ PP.group $ quotes <> inner <> quotes
        (toDocGroup env.ppe -> Just d) ->
          PP.group <$> rec d
        (toDocColumn env.ppe -> Just ds) ->
          PP.lines <$> traverse rec ds
        (toDocNamedLink env.ppe -> Just (name, target)) ->
          do
            name' <- rec name
            target' <- rec target
            pure $ PP.group $ "[" <> name' <> "](" <> target' <> ")"
        (toDocLink env.ppe -> Just e) -> pure . PP.group $ case e of
          Left r -> "{type " <> tyName r <> "}"
          Right r -> "{" <> tmName r <> "}"
        (toDocEval env.ppe -> Just tm) ->
          do
            inner <- pretty0 ac tm
            let fence = makeFence inner
            pure $ PP.lines [fence, inner, fence]
        (toDocEvalInline env.ppe -> Just tm) ->
          do
            inner <- pretty0 ac tm
            pure $ "@eval{" <> inner <> "}"
        (toDocExample env.ppe -> Just tm) ->
          do
            inner <- pretty0 ac tm
            pure $ "``" <> inner <> "``"
        (toDocExampleBlock env.ppe -> Just tm) ->
          do
            inner <- pretty0 ac' tm
            let fence = makeFence inner
            pure $ PP.lines ["@typecheck " <> fence, inner, fence]
          where
            ac' = ac {elideUnit = True}
        (toDocSource env.ppe -> Just es) ->
          pure . PP.group $ "    @source{" <> intercalateMap ", " go es <> "}"
          where
            go (Left r, _anns) = "type " <> tyName r
            go (Right r, _anns) = tmName r
        (toDocFoldedSource env.ppe -> Just es) ->
          pure . PP.group $ "    @foldedSource{" <> intercalateMap ", " go es <> "}"
          where
            go (Left r, _anns) = "type " <> tyName r
            go (Right r, _anns) = tmName r
        (toDocSignatureInline env.ppe -> Just tm) ->
          pure . PP.group $ "@inlineSignature{" <> tmName tm <> "}"
        (toDocSignature env.ppe -> Just tms) ->
          let name = if length tms == 1 then "@signature" else "@signatures"
           in pure . PP.group $ "    " <> name <> "{" <> intercalateMap ", " tmName tms <> "}"
        (toDocCodeBlock env.ppe -> Just (typ, txt)) ->
          pure $
            let txt' = PP.text txt
                fence = makeFence txt'
             in PP.group $
                  PP.lines
                    [ fence <> " " <> PP.text typ,
                      PP.group txt',
                      fence
                    ]
        (toDocVerbatim env.ppe -> Just txt) ->
          pure $
            PP.group $
              PP.lines
                [ "'''",
                  PP.group $ PP.text txt,
                  "'''"
                ]
        -- todo : emit fewer gratuitous columns, maybe a wrapIfMany combinator
        tm -> bail tm
        where
          im = imports ac
          tyName r = styleHashQualified'' (fmt $ S.TypeReference (PrettyPrintEnv.typeFQN env.ppe r) r) . elideFQN im $ PrettyPrintEnv.typeName env.ppe r
          tmName r = styleHashQualified'' (fmt $ S.TermReference (PrettyPrintEnv.termFQN env.ppe r) r) . elideFQN im $ PrettyPrintEnv.termName env.ppe r
          rec = go hdr
          sepBlankline = intercalateMapM "\n\n" rec
  case tm of
    -- these patterns can introduce a {{ .. }} block
    (toDocUntitledSection env.ppe -> Just _) -> Just . brace <$> go 1 tm
    (toDocSection env.ppe -> Just _) -> Just . brace <$> go 1 tm
    (toDocParagraph env.ppe -> Just _) -> Just . brace <$> go 1 tm
    _ -> pure Nothing

toDocJoin :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
toDocJoin ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docJoin" r = Just (toList tms)
toDocJoin _ _ = Nothing

toDocUntitledSection :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
toDocUntitledSection ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docUntitledSection" r = Just (toList tms)
toDocUntitledSection _ _ = Nothing

toDocColumn :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
toDocColumn ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docColumn" r = Just (toList tms)
toDocColumn _ _ = Nothing

toDocGroup :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocGroup ppe (App' (Ref' r) doc)
  | nameEndsWith ppe ".docGroup" r = Just doc
toDocGroup _ _ = Nothing

toDocWord :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Text
toDocWord ppe (App' (Ref' r) (Text' txt))
  | nameEndsWith ppe ".docWord" r = Just txt
toDocWord _ _ = Nothing

toDocBold :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocBold ppe (App' (Ref' r) doc)
  | nameEndsWith ppe ".docBold" r = Just doc
toDocBold _ _ = Nothing

toDocCode :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocCode ppe (App' (Ref' r) doc)
  | nameEndsWith ppe ".docCode" r = Just doc
toDocCode _ _ = Nothing

toDocCodeBlock :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Text, Text)
toDocCodeBlock ppe (Apps' (Ref' r) [Text' typ, Text' txt])
  | nameEndsWith ppe ".docCodeBlock" r = Just (typ, txt)
toDocCodeBlock _ _ = Nothing

toDocVerbatim :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Text
toDocVerbatim ppe (App' (Ref' r) (toDocWord ppe -> Just txt))
  | nameEndsWith ppe ".docVerbatim" r = Just txt
toDocVerbatim _ _ = Nothing

toDocEval :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocEval ppe (App' (Ref' r) (DDelay' tm))
  | nameEndsWith ppe ".docEval" r = Just tm
  | r == _oldDocEval = Just tm
toDocEval _ _ = Nothing

-- Old hashes for docEval, docEvalInline w/ incorrect type signatures.
-- They are still used by some existing docs so the pretty-printer
-- recognizes it.
--
-- See https://github.com/unisonweb/unison/issues/2238
_oldDocEval, _oldDocEvalInline :: Reference
_oldDocEval = Reference.unsafeFromText "#m2bmkdos2669tt46sh2gf6cmb4td5le8lcqnmsl9nfaqiv7s816q8bdtjdbt98tkk11ejlesepe7p7u8p0asu9758gdseffh0t78m2o"
_oldDocEvalInline = Reference.unsafeFromText "#7pjlvdu42gmfvfntja265dmi08afk08l54kpsuu55l9hq4l32fco2jlrm8mf2jbn61esfsi972b6e66d9on4i5bkmfchjdare1v5npg"

-- for docs, we consider a delay to be any function that ignores its arg
pattern DDelay' :: (Var v) => Term2 vt at ap v a -> Term2 vt at ap v a
pattern DDelay' body <- (unDDelay -> Just body)

unDDelay :: (Var v) => Term2 vt at ap v a -> Maybe (Term2 vt at ap v a)
unDDelay tm = case ABT.out tm of
  ABT.Tm (Lam (ABT.Term _ _ (ABT.Abs v body)))
    | Set.notMember v (ABT.freeVars body) -> Just body
  _ -> Nothing

toDocEvalInline :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocEvalInline ppe (App' (Ref' r) (DDelay' tm))
  | nameEndsWith ppe ".docEvalInline" r = Just tm
  | r == _oldDocEvalInline = Just tm
toDocEvalInline _ _ = Nothing

toDocExample, toDocExampleBlock :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocExample = toDocExample' ".docExample"
toDocExampleBlock = toDocExample' ".docExampleBlock"

toDocExample' :: (Var v) => Text -> PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocExample' suffix ppe (Apps' (Ref' r) [Nat' n, l@(LamsNamed' vs tm)])
  | nameEndsWith ppe suffix r,
    ABT.freeVars l == mempty,
    ok tm =
      Just (lamWithoutBindingAnns (ABT.annotation l) (drop (fromIntegral n + 1) vs) tm)
  where
    ok (Apps' f _) = ABT.freeVars f == mempty
    ok tm = ABT.freeVars tm == mempty
toDocExample' _ _ _ = Nothing

toDocTransclude :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocTransclude ppe (App' (Ref' r) tm)
  | nameEndsWith ppe ".docTransclude" r = Just tm
toDocTransclude _ _ = Nothing

toDocLink :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Either Reference Referent)
toDocLink ppe (App' (Ref' r) tm)
  | nameEndsWith ppe ".docLink" r = case tm of
      (toDocEmbedTermLink ppe -> Just tm) -> Just (Right tm)
      (toDocEmbedTypeLink ppe -> Just tm) -> Just (Left tm)
      _ -> Nothing
toDocLink _ _ = Nothing

toDocNamedLink :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation, Term3 v PrintAnnotation)
toDocNamedLink ppe (Apps' (Ref' r) [name, target])
  | nameEndsWith ppe ".docNamedLink" r = Just (name, target)
toDocNamedLink _ _ = Nothing

toDocItalic :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocItalic ppe (App' (Ref' r) doc)
  | nameEndsWith ppe ".docItalic" r = Just doc
toDocItalic _ _ = Nothing

toDocStrikethrough :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
toDocStrikethrough ppe (App' (Ref' r) doc)
  | nameEndsWith ppe ".docStrikethrough" r = Just doc
toDocStrikethrough _ _ = Nothing

toDocParagraph :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
toDocParagraph ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docParagraph" r = Just (toList tms)
toDocParagraph _ _ = Nothing

toDocEmbedTermLink :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Referent
toDocEmbedTermLink ppe (App' (Ref' r) (DDelay' (Referent' tm)))
  | nameEndsWith ppe ".docEmbedTermLink" r = Just tm
toDocEmbedTermLink _ _ = Nothing

toDocEmbedTypeLink :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Reference
toDocEmbedTypeLink ppe (App' (Ref' r) (TypeLink' typeref))
  | nameEndsWith ppe ".docEmbedTypeLink" r = Just typeref
toDocEmbedTypeLink _ _ = Nothing

toDocSourceAnnotations :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Referent]
toDocSourceAnnotations _ppe _tm = Just [] -- todo fetch annotations

toDocSourceElement :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Either Reference Referent, [Referent])
toDocSourceElement ppe (Apps' (Ref' r) [tm, toDocSourceAnnotations ppe -> Just annotations])
  | nameEndsWith ppe ".docSourceElement" r =
      (,annotations) <$> ok tm
  where
    ok tm =
      Right <$> toDocEmbedTermLink ppe tm
        <|> Left <$> toDocEmbedTypeLink ppe tm
toDocSourceElement _ _ = Nothing

toDocSource' ::
  (Var v) =>
  Text ->
  PrettyPrintEnv ->
  Term3 v PrintAnnotation ->
  Maybe [(Either Reference Referent, [Referent])]
toDocSource' suffix ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe suffix r =
      case [tm | Just tm <- toDocSourceElement ppe <$> toList tms] of
        tms' | length tms' == length tms -> Just tms'
        _ -> Nothing
toDocSource' _ _ _ = Nothing

toDocSource,
  toDocFoldedSource ::
    (Var v) =>
    PrettyPrintEnv ->
    Term3 v PrintAnnotation ->
    Maybe [(Either Reference Referent, [Referent])]
toDocSource = toDocSource' ".docSource"
toDocFoldedSource = toDocSource' ".docFoldedSource"

toDocSignatureInline :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Referent
toDocSignatureInline ppe (App' (Ref' r) (toDocEmbedSignatureLink ppe -> Just tm))
  | nameEndsWith ppe ".docSignatureInline" r = Just tm
toDocSignatureInline _ _ = Nothing

toDocEmbedSignatureLink :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe Referent
toDocEmbedSignatureLink ppe (App' (Ref' r) (DDelay' (Referent' tm)))
  | nameEndsWith ppe ".docEmbedSignatureLink" r = Just tm
toDocEmbedSignatureLink _ _ = Nothing

-- toDocEmbedAnnotation :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe (Term3 v PrintAnnotation)
-- toDocEmbedAnnotation ppe (App' (Ref' r) tm)
--   | nameEndsWith ppe ".docEmbedAnnotation" r = Just tm
-- toDocEmbedAnnotation _ _ = Nothing

-- toDocEmbedAnnotations :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
-- toDocEmbedAnnotations ppe (App' (Ref' r) (List' tms))
--   | nameEndsWith ppe ".docEmbedAnnotations" r =
--     case [ann | Just ann <- toDocEmbedAnnotation ppe <$> toList tms] of
--       tms' | length tms' == length tms -> Just tms'
--       _ -> Nothing
-- toDocEmbedAnnotations _ _ = Nothing

toDocSignature :: (Var v) => PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Referent]
toDocSignature ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docSignature" r =
      case [tm | Just tm <- toDocEmbedSignatureLink ppe <$> toList tms] of
        tms' | length tms' == length tms -> Just tms'
        _ -> Nothing
toDocSignature _ _ = Nothing

toDocBulletedList :: PrettyPrintEnv -> Term3 v PrintAnnotation -> Maybe [Term3 v PrintAnnotation]
toDocBulletedList ppe (App' (Ref' r) (List' tms))
  | nameEndsWith ppe ".docBulletedList" r = Just (toList tms)
toDocBulletedList _ _ = Nothing

toDocNumberedList ::
  PrettyPrintEnv ->
  Term3 v PrintAnnotation ->
  Maybe (Word64, [Term3 v PrintAnnotation])
toDocNumberedList ppe (Apps' (Ref' r) [Nat' n, List' tms])
  | nameEndsWith ppe ".docNumberedList" r = Just (n, toList tms)
toDocNumberedList _ _ = Nothing

toDocSection ::
  PrettyPrintEnv ->
  Term3 v PrintAnnotation ->
  Maybe (Term3 v PrintAnnotation, [Term3 v PrintAnnotation])
toDocSection ppe (Apps' (Ref' r) [title, List' tms])
  | nameEndsWith ppe ".docSection" r = Just (title, toList tms)
toDocSection _ _ = Nothing

nameEndsWith :: PrettyPrintEnv -> Text -> Reference -> Bool
nameEndsWith ppe suffix r = case PrettyPrintEnv.termName ppe (Referent.Ref r) of
  HQ.NameOnly n ->
    let tn = Name.toText n
     in tn == Text.drop 1 suffix || Text.isSuffixOf suffix tn
  _ -> False

-- | Match a constructor reference by name, tolerant of PPE
-- shortening. Suffix is the fully-qualified tail (no leading dot,
-- e.g. @"meta.Term.Term"@); we accept the PPE-printed name if it is
-- equal to the suffix, ends with @"." <> suffix@, OR is the
-- right-most segment of suffix on its own (so PPE-shortened names
-- like @"Tm"@ still match @"meta.ABT.Tm"@).
ctorNameEndsWith :: PrettyPrintEnv -> Text -> ConstructorReference.ConstructorReference -> CT.ConstructorType -> Bool
ctorNameEndsWith ppe suffix cref ct =
  let hq = PrettyPrintEnv.termName ppe (Referent.Con cref ct)
   in case HQ.toName hq of
        Just n ->
          let tn = Name.toText n
              segs = Text.splitOn "." tn
              suffixSegs = Text.splitOn "." suffix
           in tn == suffix
                || Text.isSuffixOf ("." <> suffix) tn
                || segs `List.isSuffixOf` suffixSegs
                || suffixSegs `List.isSuffixOf` segs
        Nothing -> False

-- Recover only the builder syntax introduced by the parser. A first-order
-- meta.Term must print as data, since a quote now has a different type.
toQuotedSource ::
  forall v.
  (Var v) =>
  PrettyPrintEnv ->
  Term3 v PrintAnnotation ->
  Maybe (Term3 v PrintAnnotation)
toQuotedSource ppe = \case
  App' (Constructor' r) inner | isBuilder "Quote" r -> unwrapTermNode inner
  _ -> Nothing
  where
    a :: PrintAnnotation
    a = mempty

    -- 'Term3' uses unit for pattern annotations; build patterns with ().
    pa :: ()
    pa = ()

    isBuilder op cr = ctorNameEndsWith ppe ("meta.Builder." <> op) cr CT.Data

    binder = Var.named

    unwrapTermNode tm = case tm of
      Var' v
        | Just n <- Text.stripPrefix "$quoted " (Var.name v) ->
            Just (var a (binder n))
      App' (Constructor' r) inner
        | isBuilder "Splice" r -> Just (app a (var a (Var.named "$ meta splice $")) inner)
        | isBuilder "Node" r -> unwrapTermF inner
        | isBuilder "Cycle" r -> do
            let (names, innerNode) = peelMetaAbs inner
            case innerNode of
              App' (Constructor' node) (App' (App' (Constructor' cr) xs) body)
                | isBuilder "Node" node,
                  ctorNameEndsWith ppe "meta.TermF.LetRec" cr CT.Data -> do
                    bindings <- unwrapList unwrapTermNode xs
                    body' <- unwrapTermNode body
                    let rec = ABT.tm' a (LetRec False bindings body')
                    Just (ABT.cycle' a (foldr (ABT.abs' a . binder) rec names))
              _ -> Nothing
      App' (App' (Constructor' r) (Text' name)) (LamNamed' _ body)
        | isBuilder "Bind" r -> lam a (a, binder name) <$> unwrapTermNode body
      _ -> Nothing

    -- @meta.TermF.{App, Lam, Lit, Ref, ...}@
    unwrapTermF tm = case tm of
      App' (App' (Constructor' cr) f) x
        | ctorNameEndsWith ppe "meta.TermF.App" cr CT.Data -> do
            f' <- unwrapTermNode f
            x' <- unwrapTermNode x
            Just (app a f' x')
      App' (Constructor' cr) inner
        | ctorNameEndsWith ppe "meta.TermF.Lam" cr CT.Data ->
            unwrapTermNode inner
      App' (Constructor' cr) lit
        | ctorNameEndsWith ppe "meta.TermF.Lit" cr CT.Data ->
            unwrapLit lit
      App' (Constructor' cr) refVal
        | ctorNameEndsWith ppe "meta.TermF.Ref" cr CT.Data ->
            unwrapReferenceAsVar refVal
      App' (Constructor' cr) ctorRefVal
        | ctorNameEndsWith ppe "meta.TermF.Constructor" cr CT.Data -> do
            (ref, cid) <- unwrapMetaCtorRef ctorRefVal
            Just (constructor a (ConstructorReference ref cid))
      App' (Constructor' cr) ctorRefVal
        | ctorNameEndsWith ppe "meta.TermF.Request" cr CT.Data -> do
            (ref, cid) <- unwrapMetaCtorRef ctorRefVal
            Just (request a (ConstructorReference ref cid))
      -- @meta.TermF.Let binding (meta.ABT.Abs name body)@
      App' (App' (Constructor' cr) bindingTm) absTm
        | ctorNameEndsWith ppe "meta.TermF.Let" cr CT.Data -> do
            binding <- unwrapTermNode bindingTm
            let (binders, innerMeta) = peelMetaAbs absTm
            body <- unwrapTermNode innerMeta
            case binders of
              [name] ->
                Just
                  (ABT.tm' a (Let False binding (ABT.abs' a (binder name) body)))
              _ -> Nothing
      -- @meta.TermF.If c t f@
      App' (App' (App' (Constructor' cr) c) th) el
        | ctorNameEndsWith ppe "meta.TermF.If" cr CT.Data -> do
            c' <- unwrapTermNode c
            t' <- unwrapTermNode th
            f' <- unwrapTermNode el
            Just (ABT.tm' a (If c' t' f'))
      -- @meta.TermF.Handle h body@
      App' (App' (Constructor' cr) h) body
        | ctorNameEndsWith ppe "meta.TermF.Handle" cr CT.Data -> do
            h' <- unwrapTermNode h
            body' <- unwrapTermNode body
            Just (ABT.tm' a (Handle h' body'))
      -- @meta.TermF.Match scrut [cases]@
      App' (App' (Constructor' cr) scrut) casesTm
        | ctorNameEndsWith ppe "meta.TermF.Match" cr CT.Data -> do
            scrut' <- unwrapTermNode scrut
            cases' <- unwrapList unwrapMatchCase casesTm
            Just (ABT.tm' a (Match scrut' cases'))
      App' (Constructor' cr) fields
        | ctorNameEndsWith ppe "meta.TermF.Record" cr CT.Data ->
            record a <$> unwrapRecord unwrapTermNode fields
      Apps' (Constructor' cr) [Text' field, target, value]
        | ctorNameEndsWith ppe "meta.TermF.RecordSet" cr CT.Data ->
            recordSet a field <$> unwrapTermNode target <*> unwrapTermNode value
      Apps' (Constructor' cr) [path, fields, target]
        | ctorNameEndsWith ppe "meta.TermF.RecordSetBlock" cr CT.Data -> do
            labels <- unwrapList (\case Text' label -> Just label; _ -> Nothing) path
            updates <- unwrapList (unwrapField unwrapUpdate) fields
            ABT.tm' a . RecordSetBlock labels updates <$> unwrapTermNode target
      -- @meta.TermF.List [elems]@
      App' (Constructor' cr) elemsTm
        | ctorNameEndsWith ppe "meta.TermF.List" cr CT.Data -> do
            elems <- unwrapList unwrapTermNode elemsTm
            Just (list a elems)
      _ -> Nothing

    unwrapUpdate tm = do
      ([name], body) <- pure (peelMetaAbs tm)
      ABT.abs' a (binder name) <$> unwrapTermNode body

    unwrapField :: (Term3 v PrintAnnotation -> Maybe x) -> Term3 v PrintAnnotation -> Maybe (Text, x)
    unwrapField f (TupleTerm' [Text' label, value]) = (,) label <$> f value
    unwrapField _ _ = Nothing

    unwrapRecord :: (Term3 v PrintAnnotation -> Maybe x) -> Term3 v PrintAnnotation -> Maybe (Map.Map Text x)
    unwrapRecord f tm = do
      fields <- unwrapList (unwrapField f) tm
      let result = Map.fromList fields
      if Map.keys result == fmap fst fields then Just result else Nothing

    -- @[x, y, z]@ → @[x', y', z']@ when each @x@ decodes via @f@.
    unwrapList ::
      (Term3 v PrintAnnotation -> Maybe x) ->
      Term3 v PrintAnnotation ->
      Maybe [x]
    unwrapList f tm = case tm of
      List' xs -> traverse f (Foldable.toList xs)
      _ -> Nothing

    -- @meta.MatchCase.MatchCase pat (None | Some guardAbs) bodyAbs@.
    -- The body and (optional) guard each carry an Abs chain over the
    -- pattern's bound variables; we peel both and reattach the binders
    -- as v1 'Abs' nodes so the existing Match' printer handles them.
    unwrapMatchCase tm = case tm of
      App' (App' (App' (Constructor' cr) patTm) guardTm) bodyTm
        | ctorNameEndsWith ppe "meta.MatchCase.MatchCase" cr CT.Data -> do
            pat <- unwrapPattern patTm
            let (bodyBinders, bodyInner) = peelMetaAbs bodyTm
            body' <- unwrapTermNode bodyInner
            let bodyVs = (\n -> (a, binder n)) <$> bodyBinders
                bodyWrapped = ABT.absChain' bodyVs body'
            guard' <- unwrapGuard guardTm
            Just (MatchCase pat guard' bodyWrapped)
      _ -> Nothing

    unwrapGuard tm = case tm of
      Constructor' cr
        | ctorNameEndsWith ppe "Optional.None" cr CT.Data ->
            Just Nothing
      App' (Constructor' cr) inner
        | ctorNameEndsWith ppe "Optional.Some" cr CT.Data -> do
            let (binders, gInner) = peelMetaAbs inner
            g <- unwrapTermNode gInner
            let vs = (\n -> (a, binder n)) <$> binders
            Just (Just (ABT.absChain' vs g))
      _ -> Nothing

    peelMetaAbs tm = case tm of
      App' (App' (Constructor' r) (Text' name)) (LamNamed' _ body)
        | isBuilder "Bind" r ->
            let (rest, inner) = peelMetaAbs body
             in (name : rest, inner)
      _ -> ([], tm)

    unwrapPattern tm = case tm of
      Constructor' cr
        | ctorNameEndsWith ppe "meta.Pattern.PUnbound" cr CT.Data ->
            Just (Pattern.Unbound pa)
        | ctorNameEndsWith ppe "meta.Pattern.PVar" cr CT.Data ->
            Just (Pattern.Var pa)
      App' (Constructor' cr) (Text' _name)
        | ctorNameEndsWith ppe "meta.Pattern.PVar" cr CT.Data ->
            Just (Pattern.Var pa)
      App' (Constructor' cr) (Boolean' b)
        | ctorNameEndsWith ppe "meta.Pattern.PBoolean" cr CT.Data ->
            Just (Pattern.Boolean pa b)
      App' (Constructor' cr) (Int' i)
        | ctorNameEndsWith ppe "meta.Pattern.PInt" cr CT.Data ->
            Just (Pattern.Int pa i)
      App' (Constructor' cr) (Nat' n)
        | ctorNameEndsWith ppe "meta.Pattern.PNat" cr CT.Data ->
            Just (Pattern.Nat pa n)
      App' (Constructor' cr) (Float' f)
        | ctorNameEndsWith ppe "meta.Pattern.PFloat" cr CT.Data ->
            Just (Pattern.Float pa f)
      App' (Constructor' cr) (Text' s)
        | ctorNameEndsWith ppe "meta.Pattern.PText" cr CT.Data ->
            Just (Pattern.Text pa s)
      App' (Constructor' cr) (Char' c)
        | ctorNameEndsWith ppe "meta.Pattern.PChar" cr CT.Data ->
            Just (Pattern.Char pa c)
      App' (App' (App' (Constructor' cr) refTm) (Nat' cid)) patList
        | ctorNameEndsWith ppe "meta.Pattern.PConstructor" cr CT.Data -> do
            ref <- unwrapMetaReference refTm
            pats <- unwrapList unwrapPattern patList
            Just (Pattern.Constructor pa (ConstructorReference ref (fromIntegral cid)) pats)
      App' (App' (Constructor' cr) (Text' _name)) inner
        | ctorNameEndsWith ppe "meta.Pattern.PAs" cr CT.Data -> do
            inner' <- unwrapPattern inner
            Just (Pattern.As pa inner')
      App' (Constructor' cr) fields
        | ctorNameEndsWith ppe "meta.Pattern.PRecord" cr CT.Data ->
            Pattern.RecordLiteral pa <$> unwrapRecord unwrapPattern fields
      App' (Constructor' cr) patList
        | ctorNameEndsWith ppe "meta.Pattern.PSequenceLiteral" cr CT.Data -> do
            pats <- unwrapList unwrapPattern patList
            Just (Pattern.SequenceLiteral pa pats)
      App' (App' (App' (Constructor' cr) l) op) r
        | ctorNameEndsWith ppe "meta.Pattern.PSequenceOp" cr CT.Data -> do
            l' <- unwrapPattern l
            op' <- unwrapSeqOp op
            r' <- unwrapPattern r
            Just (Pattern.SequenceOp pa l' op' r')
      App' (Constructor' cr) inner
        | ctorNameEndsWith ppe "meta.Pattern.PEffectPure" cr CT.Data -> do
            inner' <- unwrapPattern inner
            Just (Pattern.EffectPure pa inner')
      App' (App' (App' (App' (Constructor' cr) refTm) (Nat' cid)) patList) cont
        | ctorNameEndsWith ppe "meta.Pattern.PEffectBind" cr CT.Data -> do
            ref <- unwrapMetaReference refTm
            pats <- unwrapList unwrapPattern patList
            cont' <- unwrapPattern cont
            Just
              ( Pattern.EffectBind
                  pa
                  (ConstructorReference ref (fromIntegral cid))
                  pats
                  cont'
              )
      _ -> Nothing

    unwrapSeqOp tm = case tm of
      Constructor' cr
        | ctorNameEndsWith ppe "meta.SeqOp.PCons" cr CT.Data -> Just Pattern.Cons
        | ctorNameEndsWith ppe "meta.SeqOp.PSnoc" cr CT.Data -> Just Pattern.Snoc
        | ctorNameEndsWith ppe "meta.SeqOp.PConcat" cr CT.Data -> Just Pattern.Concat
      _ -> Nothing

    unwrapMetaReference tm = case tm of
      App' (Constructor' cr) (Text' name)
        | ctorNameEndsWith ppe "meta.Reference.ReferenceBuiltin" cr CT.Data ->
            Just (Reference.Builtin name)
      App' (App' (Constructor' cr) (App' (Constructor' hc) bytesTm)) (Nat' i)
        | ctorNameEndsWith ppe "meta.Reference.ReferenceDerived" cr CT.Data,
          ctorNameEndsWith ppe "meta.Hash.Hash" hc CT.Data -> do
            ws <- unwrapBytesList bytesTm
            let bs = Bytes.toByteString (Bytes.fromWord8s ws)
                h = Hash.fromByteString bs
            Just (Reference.DerivedId (Reference.Id h (fromIntegral i)))
      _ -> Nothing

    unwrapBytesList tm = case tm of
      App' f (List' xs)
        | isBytesFromList f -> traverse asNat (Foldable.toList xs)
      _ -> Nothing
      where
        asNat (Nat' n) = Just (fromIntegral n)
        asNat _ = Nothing
        isBytesFromList = \case
          Var' v -> Var.name v == "Bytes.fromList"
          Ref' (Reference.Builtin "Bytes.fromList") -> True
          _ -> False

    unwrapMetaCtorRef tm = case tm of
      App' (App' (Constructor' cr) refTm) (Nat' cid)
        | ctorNameEndsWith ppe "meta.ConstructorReference.ConstructorReference" cr CT.Data -> do
            ref <- unwrapMetaReference refTm
            Just (ref, fromIntegral cid)
      _ -> Nothing

    -- @meta.Literal.LitNat <Nat>@ etc.
    unwrapLit tm = case tm of
      App' (Constructor' cr) (Nat' n)
        | ctorNameEndsWith ppe "meta.Literal.LitNat" cr CT.Data ->
            Just (nat a n)
      App' (Constructor' cr) (Int' i)
        | ctorNameEndsWith ppe "meta.Literal.LitInt" cr CT.Data ->
            Just (int a i)
      App' (Constructor' cr) (Float' f)
        | ctorNameEndsWith ppe "meta.Literal.LitFloat" cr CT.Data ->
            Just (float a f)
      App' (Constructor' cr) (Boolean' b)
        | ctorNameEndsWith ppe "meta.Literal.LitBoolean" cr CT.Data ->
            Just (boolean a b)
      App' (Constructor' cr) (Text' s)
        | ctorNameEndsWith ppe "meta.Literal.LitText" cr CT.Data ->
            Just (text a s)
      App' (Constructor' cr) (Char' c)
        | ctorNameEndsWith ppe "meta.Literal.LitChar" cr CT.Data ->
            Just (char a c)
      _ -> Nothing

    -- @meta.Reference.ReferenceBuiltin "Nat.+"@ -> print as the bare
    -- name so the quote round-trips through the parser's name
    -- resolution.
    unwrapReferenceAsVar tm = case tm of
      App' (Constructor' cr) (Text' name)
        | ctorNameEndsWith ppe "meta.Reference.ReferenceBuiltin" cr CT.Data ->
            Just (var a (Var.named name))
      _ -> Nothing

-- | Canonical key for a stage 2b literal marker application,
-- used to match formatted bodies precomputed by the hosting
-- command to marker subterms at print time. The encoding ignores
-- annotations and bound variable names (de Bruijn indices), so
-- the stored term and the printer's annotated term agree.
literalMarkerKey :: (Var v) => Term2 vt at ap v a -> Text
literalMarkerKey tm = go (0 :: Int) ([] :: [(v, Int)]) tm
  where
    go depth env tm = case ABT.out tm of
      ABT.Var v -> case lookup v env of
        Just ix -> "V" <> tShow ix
        Nothing -> "F" <> tShow (Text.length (Var.name v)) <> ":" <> Var.name v
      ABT.Abs v body -> "A(" <> go (depth + 1) ((v, depth) : env) body <> ")"
      ABT.Cycle body -> "C(" <> go depth env body <> ")"
      ABT.Tm f -> "T(" <> goF depth env f <> ")"

    goF depth env f = case f of
      App x y -> "App(" <> go depth env x <> "," <> go depth env y <> ")"
      Lam body -> "Lam(" <> go depth env body <> ")"
      Let _ bnd body -> "Let(" <> go depth env bnd <> "," <> go depth env body <> ")"
      LetRec _ bs body -> "LetRec(" <> foldMap (go depth env) bs <> ";" <> go depth env body <> ")"
      If c t e -> "If(" <> go depth env c <> "," <> go depth env t <> "," <> go depth env e <> ")"
      And x y -> "And(" <> go depth env x <> "," <> go depth env y <> ")"
      Or x y -> "Or(" <> go depth env x <> "," <> go depth env y <> ")"
      Match scrut cases -> "Match(" <> go depth env scrut <> foldMap (goCase depth env) cases <> ")"
      Handle h body -> "Handle(" <> go depth env h <> "," <> go depth env body <> ")"
      Ann tm _ty -> go depth env tm
      List xs -> "List[" <> foldMap (go depth env) (toList xs) <> "]"
      Ref r -> "Ref(" <> tShow r <> ")"
      Constructor cr -> "Ctor(" <> tShow cr <> ")"
      Request cr -> "Req(" <> tShow cr <> ")"
      Int n -> "I(" <> tShow n <> ")"
      Nat n -> "N(" <> tShow n <> ")"
      Float n -> "Fl(" <> tShow n <> ")"
      Boolean b -> "B(" <> tShow b <> ")"
      Text t -> "S" <> tShow (Text.length t) <> ":" <> t
      Char c -> "Ch(" <> tShow c <> ")"
      Blank _ -> "Blank"
      TermLink r -> "TL(" <> tShow r <> ")"
      TypeLink r -> "TyL(" <> tShow r <> ")"
      Record fields -> "Rec(" <> foldMap (\(name, tm) -> tShow (Text.length name) <> ":" <> name <> go depth env tm) (Map.toAscList fields) <> ")"
      RecordSet field target value -> "RecSet(" <> field <> "," <> go depth env target <> "," <> go depth env value <> ")"
      RecordSetBlock path fields target -> "RecSetBlock(" <> foldMap id path <> foldMap (\(name, tm) -> name <> go depth env tm) fields <> go depth env target <> ")"

    goCase depth env mc =
      "{"
        <> goPattern mc.matchPattern
        <> (case mc.matchGuard of Nothing -> ""; Just g -> "?" <> go depth env g)
        <> go depth env mc.matchBody
        <> "}"

    goPattern :: Pattern.Pattern a -> Text
    goPattern pat = case pat of
      Pattern.Unbound _ -> "PUnbound"
      Pattern.Var _ -> "PVar"
      Pattern.Boolean _ b -> "PBool(" <> tShow b <> ")"
      Pattern.Int _ n -> "PInt(" <> tShow n <> ")"
      Pattern.Nat _ n -> "PNat(" <> tShow n <> ")"
      Pattern.Float _ n -> "PFloat(" <> tShow n <> ")"
      Pattern.Text _ t -> "PText(" <> tShow (Text.length t) <> ":" <> t <> ")"
      Pattern.Char _ c -> "PChar(" <> tShow c <> ")"
      Pattern.Bytes _ bs -> "PBytes(" <> tShow bs <> ")"
      Pattern.Constructor _ cr pats -> "PCtor(" <> tShow cr <> foldMap goPattern pats <> ")"
      Pattern.As _ p -> "PAs(" <> goPattern p <> ")"
      Pattern.EffectPure _ p -> "PEffectPure(" <> goPattern p <> ")"
      Pattern.EffectBind _ cr pats cont -> "PEffectBind(" <> tShow cr <> foldMap goPattern pats <> goPattern cont <> ")"
      Pattern.SequenceLiteral _ pats -> "PSeqLit(" <> foldMap goPattern pats <> ")"
      Pattern.SequenceOp _ l op r -> "PSeqOp(" <> goPattern l <> tShow op <> goPattern r <> ")"
      Pattern.RecordLiteral _ fields -> "PRecord(" <> foldMap (\(name, p) -> name <> goPattern p) (Map.toAscList fields) <> ")"
      Pattern.Marked _ r p -> "PMarked(" <> tShow r <> goPattern p <> ")"
      Pattern.LiteralForm _ h b -> "PLiteralForm(" <> h <> b <> ")"

-- | Canonical key for a stage 3 marked pattern, used to match
-- formatted bodies precomputed by the hosting command to
-- marked patterns at print time. The encoding ignores
-- locations, so the stored pattern and the printer's
-- annotated pattern agree.
literalPatternKey :: Pattern.Pattern loc -> Text
literalPatternKey pat = "pat:" <> go pat
  where
    go = \case
      Pattern.Unbound _ -> "PUnbound"
      Pattern.Var _ -> "PVar"
      Pattern.Boolean _ b -> "PBool(" <> tShow b <> ")"
      Pattern.Int _ n -> "PInt(" <> tShow n <> ")"
      Pattern.Nat _ n -> "PNat(" <> tShow n <> ")"
      Pattern.Float _ n -> "PFloat(" <> tShow n <> ")"
      Pattern.Text _ t -> "PText(" <> tShow (Text.length t) <> ":" <> t <> ")"
      Pattern.Char _ c -> "PChar(" <> tShow c <> ")"
      Pattern.Bytes _ bs -> "PBytes(" <> tShow bs <> ")"
      Pattern.Constructor _ cr pats -> "PCtor(" <> tShow cr <> foldMap go pats <> ")"
      Pattern.As _ p -> "PAs(" <> go p <> ")"
      Pattern.EffectPure _ p -> "PEffectPure(" <> go p <> ")"
      Pattern.EffectBind _ cr pats cont -> "PEffectBind(" <> tShow cr <> foldMap go pats <> go cont <> ")"
      Pattern.SequenceLiteral _ pats -> "PSeqLit(" <> foldMap go pats <> ")"
      Pattern.SequenceOp _ l op r -> "PSeqOp(" <> go l <> tShow op <> go r <> ")"
      Pattern.RecordLiteral _ fields -> "PRecord(" <> foldMap (\(name, p) -> name <> go p) (Map.toAscList fields) <> ")"
      Pattern.Marked _ r p -> "PMarked(" <> tShow r <> go p <> ")"
      Pattern.LiteralForm _ h b -> "PLiteralForm(" <> h <> b <> ")"

-- | Recover @$unison@ template source from a stored expansion:
-- the desugared @meta.Term meta.TermF@ construction code is
-- unwrapped back into an ordinary term (mirroring
-- 'toQuotedSource' for Builder quotes), with @literal.splice@
-- wrappers becoming the @$ literal splice $@" sentinel that the
-- printer renders as antiquotations. Returns 'Nothing' for
-- shapes that cannot be recovered, leaving ordinary printing.
toUnisonTemplateSource ::
  forall v.
  (Var v) =>
  PrettyPrintEnv ->
  Term3 v PrintAnnotation ->
  Maybe (Term3 v PrintAnnotation)
toUnisonTemplateSource ppe = unwrapMetaTermNode
  where
    a :: PrintAnnotation
    a = mempty

    pa :: ()
    pa = ()

    isMeta suffix cr = ctorNameEndsWith ppe suffix cr CT.Data

    binder = Var.named

    unwrapMetaTermNode tm = case tm of
      App' (Ref' (Reference.Builtin "literal.splice")) inner ->
        -- The antiquated subterm is ordinary provider code computing
        -- a term value; keep it as-is inside the sentinel.
        Just (app a (var a (Var.named "$ literal splice $")) inner)
      App' (App' (Constructor' cr) _frees) abt
        | isMeta "meta.Term.Term" cr ->
            unwrapAbt abt
      _ -> Nothing

    unwrapAbt tm = case tm of
      App' (Constructor' cr) nameTm
        | isMeta "meta.ABT.Var" cr -> do
            n <- unwrapName nameTm
            Just (var a (binder n))
      App' (App' (Constructor' cr) nameTm) bodyTm
        | isMeta "meta.ABT.Abs" cr -> do
            n <- unwrapName nameTm
            body <- unwrapMetaTermNode bodyTm
            Just (lam a (a, binder n) body)
      App' (Constructor' cr) inner
        | isMeta "meta.ABT.Cycle" cr -> do
            let (names, innerNode) = peelMetaAbsMeta inner
            case innerNode of
              App' (App' (Constructor' node) _frees) (App' (Constructor' tmNode) (App' (App' (Constructor' cr2) xs) body))
                | isMeta "meta.Term.Term" node,
                  isMeta "meta.ABT.Tm" tmNode,
                  isMeta "meta.TermF.LetRec" cr2 -> do
                    bindings <- unwrapList unwrapMetaTermNode xs
                    body' <- unwrapMetaTermNode body
                    let rec = ABT.tm' a (LetRec False bindings body')
                    Just (ABT.cycle' a (foldr (ABT.abs' a . binder) rec names))
              _ -> do
                    inner' <- unwrapMetaTermNode innerNode
                    pure (ABT.cycle' a (foldr (ABT.abs' a . binder) inner' names))
      App' (Constructor' cr) f
        | isMeta "meta.ABT.Tm" cr ->
            unwrapTermF f
      _ -> Nothing

    unwrapName tm = case tm of
      App' (Constructor' cr) (Text' n)
        | isMeta "meta.Name.Name" cr -> Just n
      _ -> Nothing

    peelMetaAbsMeta tm = case tm of
      App' (App' (Constructor' cr) _frees) abt
        | isMeta "meta.Term.Term" cr ->
            case abt of
              App' (App' (Constructor' ar) nameTm) body
                | isMeta "meta.ABT.Abs" ar ->
                    case unwrapName nameTm of
                      Just n ->
                        let (rest, inner) = peelMetaAbsMeta body
                         in (n : rest, inner)
                      Nothing -> ([], tm)
              _ -> ([], tm)
      _ -> ([], tm)

    unwrapTermF tm = case tm of
      App' (App' (Constructor' cr) f) x
        | isMeta "meta.TermF.App" cr -> do
            f' <- unwrapMetaTermNode f
            x' <- unwrapMetaTermNode x
            Just (app a f' x')
      App' (Constructor' cr) inner
        | isMeta "meta.TermF.Lam" cr ->
            unwrapMetaTermNode inner
      App' (Constructor' cr) lit
        | isMeta "meta.TermF.Lit" cr ->
            case unwrapLit lit of
              Just recovered -> Just recovered
              Nothing -> case lit of
                App' (Constructor' litCr) payload
                  | isMeta "meta.Literal.LitText" litCr ->
                      -- A non-literal @LitText@ payload can only come
                      -- from a @$s@ string splice: keep the antiquated
                      -- provider term as-is inside the sentinel.
                      Just (app a (var a (Var.named "$ literal string splice $")) payload)
                _ -> Nothing
      App' (App' (Constructor' cr) segTm) tyTm
        | isMeta "meta.TermF.Spliced" cr ->
            -- Segment and expected-type components are antiquated
            -- provider terms; keep them as-is inside the sentinel.
            Just (app a (app a (var a (Var.named "$ literal spliced $")) segTm) tyTm)
      App' (Constructor' cr) refVal
        | isMeta "meta.TermF.Ref" cr ->
            unwrapReferenceAsVar refVal
      App' (Constructor' cr) ctorRefVal
        | isMeta "meta.TermF.Constructor" cr -> do
            (ref, cid) <- unwrapMetaCtorRef ctorRefVal
            Just (constructor a (ConstructorReference ref cid))
      App' (Constructor' cr) ctorRefVal
        | isMeta "meta.TermF.Request" cr -> do
            (ref, cid) <- unwrapMetaCtorRef ctorRefVal
            Just (request a (ConstructorReference ref cid))
      App' (App' (Constructor' cr) bindingTm) absTm
        | isMeta "meta.TermF.Let" cr -> do
            binding <- unwrapMetaTermNode bindingTm
            let (binders, innerMeta) = peelMetaAbsMeta absTm
            body <- unwrapMetaTermNode innerMeta
            case binders of
              [name] ->
                Just
                  (ABT.tm' a (Let False binding (ABT.abs' a (binder name) body)))
              _ -> Nothing
      App' (App' (App' (Constructor' cr) c) th) el
        | isMeta "meta.TermF.If" cr -> do
            c' <- unwrapMetaTermNode c
            t' <- unwrapMetaTermNode th
            el' <- unwrapMetaTermNode el
            Just (ABT.tm' a (If c' t' el'))
      App' (App' (Constructor' cr) h) body
        | isMeta "meta.TermF.Handle" cr -> do
            h' <- unwrapMetaTermNode h
            body' <- unwrapMetaTermNode body
            Just (ABT.tm' a (Handle h' body'))
      App' (App' (Constructor' cr) scrut) casesTm
        | isMeta "meta.TermF.Match" cr -> do
            scrut' <- unwrapMetaTermNode scrut
            cases' <- unwrapList unwrapMatchCase casesTm
            Just (ABT.tm' a (Match scrut' cases'))
      App' (Constructor' cr) fields
        | isMeta "meta.TermF.Record" cr ->
            record a <$> unwrapRecord unwrapMetaTermNode fields
      Apps' (Constructor' cr) [Text' field, target, value]
        | isMeta "meta.TermF.RecordSet" cr ->
            recordSet a field <$> unwrapMetaTermNode target <*> unwrapMetaTermNode value
      Apps' (Constructor' cr) [path, fields, target]
        | isMeta "meta.TermF.RecordSetBlock" cr -> do
            labels <- unwrapList (\case Text' label -> Just label; _ -> Nothing) path
            updates <- unwrapList (unwrapField unwrapUpdate) fields
            ABT.tm' a . RecordSetBlock labels updates <$> unwrapMetaTermNode target
      App' (Constructor' cr) elemsTm
        | isMeta "meta.TermF.List" cr ->
            case unwrapList unwrapMetaTermNode elemsTm of
              Just elems -> Just (list a elems)
              Nothing ->
                -- A non-literal @TermF.List@ payload can only come
                -- from a @$list@ list splice: keep the antiquated
                -- provider term as-is inside the sentinel.
                Just (app a (var a (Var.named "$ literal list splice $")) elemsTm)
      App' (App' (Constructor' cr) xs) body
        | isMeta "meta.TermF.LetRec" cr -> do
            bindings <- unwrapList unwrapMetaTermNode xs
            body' <- unwrapMetaTermNode body
            Just (ABT.tm' a (LetRec False bindings body'))
      App' (App' (Constructor' cr) innerTm) tyTm
        | isMeta "meta.TermF.Ann" cr -> do
            inner' <- unwrapMetaTermNode innerTm
            ty' <- unwrapMetaType tyTm
            Just (ABT.tm' a (Ann inner' ty'))
      _ -> Nothing

    unwrapUpdate tm = do
      ([name], body) <- pure (peelMetaAbsMeta tm)
      ABT.abs' a (binder name) <$> unwrapMetaTermNode body

    unwrapField f (TupleTerm' [Text' label, value]) = (,) label <$> f value
    unwrapField _ _ = Nothing

    unwrapRecord f tm = do
      fields <- unwrapList (unwrapField f) tm
      let result = Map.fromList fields
      if Map.keys result == fmap fst fields then Just result else Nothing

    unwrapList f tm = case tm of
      List' xs -> traverse f (Foldable.toList xs)
      _ -> Nothing

    unwrapMatchCase tm = case tm of
      App' (App' (App' (Constructor' cr) patTm) guardTm) bodyTm
        | isMeta "meta.MatchCase.MatchCase" cr -> do
            pat <- unwrapPattern patTm
            let (bodyBinders, bodyInner) = peelMetaAbsMeta bodyTm
            body' <- unwrapMetaTermNode bodyInner
            let bodyVs = (\n -> (a, binder n)) <$> bodyBinders
                bodyWrapped = ABT.absChain' bodyVs body'
            guard' <- unwrapGuard guardTm
            Just (MatchCase pat guard' bodyWrapped)
      _ -> Nothing

    unwrapGuard tm = case tm of
      Constructor' cr
        | isMeta "Optional.None" cr ->
            Just Nothing
      App' (Constructor' cr) inner
        | isMeta "Optional.Some" cr -> do
            let (binders, gInner) = peelMetaAbsMeta inner
            g <- unwrapMetaTermNode gInner
            let vs = (\n -> (a, binder n)) <$> binders
            Just (Just (ABT.absChain' vs g))
      _ -> Nothing

    unwrapPattern tm = case tm of
      Constructor' cr
        | isMeta "meta.Pattern.PUnbound" cr ->
            Just (Pattern.Unbound pa)
        | isMeta "meta.Pattern.PVar" cr ->
            Just (Pattern.Var pa)
      App' (Constructor' cr) (Text' _name)
        | isMeta "meta.Pattern.PVar" cr ->
            Just (Pattern.Var pa)
      App' (Constructor' cr) (Boolean' b)
        | isMeta "meta.Pattern.PBoolean" cr ->
            Just (Pattern.Boolean pa b)
      App' (Constructor' cr) (Int' i)
        | isMeta "meta.Pattern.PInt" cr ->
            Just (Pattern.Int pa i)
      App' (Constructor' cr) (Nat' n)
        | isMeta "meta.Pattern.PNat" cr ->
            Just (Pattern.Nat pa n)
      App' (Constructor' cr) (Float' f)
        | isMeta "meta.Pattern.PFloat" cr ->
            Just (Pattern.Float pa f)
      App' (Constructor' cr) (Text' s)
        | isMeta "meta.Pattern.PText" cr ->
            Just (Pattern.Text pa s)
      App' (Constructor' cr) (Char' c)
        | isMeta "meta.Pattern.PChar" cr ->
            Just (Pattern.Char pa c)
      App' (App' (App' (Constructor' cr) refTm) (Nat' cid)) patList
        | isMeta "meta.Pattern.PConstructor" cr -> do
            ref <- unwrapMetaReference refTm
            pats <- unwrapList unwrapPattern patList
            Just (Pattern.Constructor pa (ConstructorReference ref (fromIntegral cid)) pats)
      App' (App' (Constructor' cr) (Text' _name)) inner
        | isMeta "meta.Pattern.PAs" cr -> do
            inner' <- unwrapPattern inner
            Just (Pattern.As pa inner')
      App' (Constructor' cr) fields
        | isMeta "meta.Pattern.PRecord" cr ->
            Pattern.RecordLiteral pa <$> unwrapRecord unwrapPattern fields
      App' (Constructor' cr) patList
        | isMeta "meta.Pattern.PSequenceLiteral" cr -> do
            pats <- unwrapList unwrapPattern patList
            Just (Pattern.SequenceLiteral pa pats)
      App' (App' (App' (Constructor' cr) l) op) r
        | isMeta "meta.Pattern.PSequenceOp" cr -> do
            l' <- unwrapPattern l
            op' <- unwrapSeqOp op
            r' <- unwrapPattern r
            Just (Pattern.SequenceOp pa l' op' r')
      App' (Constructor' cr) inner
        | isMeta "meta.Pattern.PEffectPure" cr -> do
            inner' <- unwrapPattern inner
            Just (Pattern.EffectPure pa inner')
      App' (App' (App' (App' (Constructor' cr) refTm) (Nat' cid)) patList) cont
        | isMeta "meta.Pattern.PEffectBind" cr -> do
            ref <- unwrapMetaReference refTm
            pats <- unwrapList unwrapPattern patList
            cont' <- unwrapPattern cont
            Just
              ( Pattern.EffectBind
                  pa
                  (ConstructorReference ref (fromIntegral cid))
                  pats
                  cont'
              )
      _ -> Nothing

    unwrapSeqOp tm = case tm of
      Constructor' cr
        | isMeta "meta.SeqOp.PCons" cr -> Just Pattern.Cons
        | isMeta "meta.SeqOp.PSnoc" cr -> Just Pattern.Snoc
        | isMeta "meta.SeqOp.PConcat" cr -> Just Pattern.Concat
      _ -> Nothing

    unwrapMetaReference tm = case tm of
      App' (Constructor' cr) (Text' name)
        | isMeta "meta.Reference.ReferenceBuiltin" cr ->
            Just (Reference.Builtin name)
      App' (App' (Constructor' cr) (App' (Constructor' hc) bytesTm)) (Nat' i)
        | isMeta "meta.Reference.ReferenceDerived" cr,
          isMeta "meta.Hash.Hash" hc -> do
            ws <- unwrapBytesList bytesTm
            let bs = Bytes.toByteString (Bytes.fromWord8s ws)
                h = Hash.fromByteString bs
            Just (Reference.DerivedId (Reference.Id h (fromIntegral i)))
      _ -> Nothing

    -- Recover an annotation type from a @meta.Term meta.TypeF@
    -- construction (issue #5), mirroring 'unwrapMetaTermNode' for
    -- @TermF.Ann@ type arguments. Types are built with the unit
    -- annotation @pa@, matching the 'Term3' erased-type form.
    -- Returns 'Nothing' for shapes
    -- that cannot be inverted, leaving ordinary printing.
    unwrapMetaType tm = case tm of
      App' (App' (Constructor' cr) _frees) abt
        | isMeta "meta.Term.Term" cr ->
            unwrapTypeAbt abt
      _ -> Nothing

    unwrapTypeAbt tm = case tm of
      App' (Constructor' cr) nameTm
        | isMeta "meta.ABT.Var" cr -> do
            n <- unwrapName nameTm
            Just (Type.var pa (binder n))
      App' (App' (Constructor' cr) nameTm) bodyTm
        | isMeta "meta.ABT.Abs" cr -> do
            n <- unwrapName nameTm
            body <- unwrapMetaType bodyTm
            Just (ABT.abs' pa (binder n) body)
      App' (Constructor' cr) inner
        | isMeta "meta.ABT.Cycle" cr ->
            ABT.cycle' pa <$> unwrapMetaType inner
      App' (Constructor' cr) f
        | isMeta "meta.ABT.Tm" cr ->
            unwrapTypeF f
      _ -> Nothing

    unwrapTypeF tm = case tm of
      App' (Constructor' cr) refVal
        | isMeta "meta.TypeF.Ref" cr ->
            Type.ref pa <$> unwrapMetaReference refVal
      App' (App' (Constructor' cr) f) x
        | isMeta "meta.TypeF.App" cr ->
            Type.app pa <$> unwrapMetaType f <*> unwrapMetaType x
      App' (App' (Constructor' cr) i) o
        | isMeta "meta.TypeF.Arrow" cr ->
            Type.arrow pa <$> unwrapMetaType i <*> unwrapMetaType o
      App' (App' (Constructor' cr) i) o
        | isMeta "meta.TypeF.ImplicitArrow" cr -> do
            i' <- unwrapMetaType i
            o' <- unwrapMetaType o
            Just (ABT.tm' pa (Type.ImplicitArrow i' o'))
      App' (App' (Constructor' cr) e) t
        | isMeta "meta.TypeF.Effect" cr -> do
            e' <- unwrapMetaType e
            t' <- unwrapMetaType t
            Just (ABT.tm' pa (Type.Effect e' t'))
      App' (Constructor' cr) elemsTm
        | isMeta "meta.TypeF.Effects" cr ->
            ABT.tm' pa . Type.Effects <$> unwrapList unwrapMetaType elemsTm
      App' (App' (Constructor' cr) rowTm) fieldsTm
        | isMeta "meta.TypeF.Record" cr -> do
            row' <- unwrapRecordTail rowTm
            fields <- unwrapRecord unwrapMetaType fieldsTm
            Just (Type.record pa row' fields)
      App' (Constructor' cr) bodyTm
        | isMeta "meta.TypeF.Forall" cr ->
            ABT.tm' pa . Type.Forall <$> unwrapMetaType bodyTm
      App' (Constructor' cr) bodyTm
        | isMeta "meta.TypeF.IntroOuter" cr ->
            ABT.tm' pa . Type.IntroOuter <$> unwrapMetaType bodyTm
      App' (App' (Constructor' cr) innerTm) kindTm
        | isMeta "meta.TypeF.Ann" cr -> do
            inner' <- unwrapMetaType innerTm
            kind' <- unwrapMetaKind kindTm
            Just (ABT.tm' pa (Type.Ann inner' kind'))
      _ -> Nothing

    unwrapRecordTail tm = case tm of
      Constructor' cr
        | isMeta "Optional.None" cr ->
            Just Type.NoExtraFields
      App' (Constructor' cr) inner
        | isMeta "Optional.Some" cr ->
            Type.HasExtraFields <$> unwrapMetaType inner
      _ -> Nothing

    unwrapMetaKind tm = case tm of
      Constructor' cr
        | isMeta "meta.Kind.KStar" cr ->
            Just Kind.Star
      App' (App' (Constructor' cr) k1) k2
        | isMeta "meta.Kind.KArrow" cr ->
            Kind.Arrow <$> unwrapMetaKind k1 <*> unwrapMetaKind k2
      _ -> Nothing

    unwrapBytesList tm = case tm of
      App' f (List' xs)
        | isBytesFromList f -> traverse asNat (Foldable.toList xs)
      _ -> Nothing
      where
        asNat (Nat' n) = Just (fromIntegral n)
        asNat _ = Nothing
        isBytesFromList = \case
          Var' v -> Var.name v == "Bytes.fromList"
          Ref' (Reference.Builtin "Bytes.fromList") -> True
          _ -> False

    unwrapMetaCtorRef tm = case tm of
      App' (App' (Constructor' cr) refTm) (Nat' cid)
        | isMeta "meta.ConstructorReference.ConstructorReference" cr -> do
            ref <- unwrapMetaReference refTm
            Just (ref, fromIntegral cid)
      _ -> Nothing

    unwrapLit tm = case tm of
      App' (Constructor' cr) (Nat' n)
        | isMeta "meta.Literal.LitNat" cr ->
            Just (nat a n)
      App' (Constructor' cr) (Int' i)
        | isMeta "meta.Literal.LitInt" cr ->
            Just (int a i)
      App' (Constructor' cr) (Float' f)
        | isMeta "meta.Literal.LitFloat" cr ->
            Just (float a f)
      App' (Constructor' cr) (Boolean' b)
        | isMeta "meta.Literal.LitBoolean" cr ->
            Just (boolean a b)
      App' (Constructor' cr) (Text' s)
        | isMeta "meta.Literal.LitText" cr ->
            Just (text a s)
      App' (Constructor' cr) (Char' c)
        | isMeta "meta.Literal.LitChar" cr ->
            Just (char a c)
      _ -> Nothing

    unwrapReferenceAsVar tm = case tm of
      App' (Constructor' cr) (Text' name)
        | isMeta "meta.Reference.ReferenceBuiltin" cr ->
            Just (var a (Var.named name))
      _ -> Nothing

-- Modifies a PrettyPrintEnv to avoid picking a name for a term or type ref
-- which is the same as a locally introduced variable. For example:
--
--   qux.quaffle = 23
--
--   example : Text -> Nat
--   example quaffle = qux.quaffle + 1
--
-- Here, we want the pretty-printer to use the name 'qux.quaffle' even though
-- 'quaffle' would otherwise be a unique suffix.
--
-- Algorithm is the following:
--   1. Form the set of all local variables used anywhere in the term
--   2. When picking a name for a term, see if it is contained in this set.
--      If yes: use a minimally qualified name which is longer than the suffixed name,
--              but doesn't conflict with any local vars. If even the fully-qualified
--              name conflicts with any local vars, make it absolute. (This relies on
--              disallowing absolute names for local variables).
--      If no: use the suffixed name for the term
--
-- The algorithm does the same for type references in signatures.
--
-- This algorithm is conservative in the sense that it doesn't take into account
-- the binding structure of the term. If the variable 'quaffle' is used as a local
-- variable anywhere in the term, then 'quaffle' will not be considered a unique suffix
-- even in places where the local 'quaffle' isn't in scope.
--
-- To do better this, you'd have to track bound variables in the pretty-printer and
-- fold this logic into the core pretty-printing implementation. This conservative
-- algorithm has the advantage of being purely a preprocessing step.
avoidShadowing :: (Var v, Var vt) => Term2 vt at ap v a -> PrettyPrintEnv -> PrettyPrintEnv
avoidShadowing tm (PrettyPrintEnv terms types formats) =
  PrettyPrintEnv terms' types' formats
  where
    terms' r = tweak usedTermNames <$> terms r
    types' r = tweak usedTypeNames <$> types r
    usedTermNames =
      Set.fromList [n | v <- ABT.allVars tm, n <- varToName v]
    usedTypeNames =
      Set.fromList [n | Ann' _ ty <- ABT.subterms tm, v <- ABT.allVars ty, n <- varToName v]
    tweak :: Set Name -> (HQ'.HashQualified Name, HQ'.HashQualified Name) -> (HQ'.HashQualified Name, HQ'.HashQualified Name)
    tweak used (HQ'.NameOnly fullName, HQ'.NameOnly suffixedName)
      | Set.member suffixedName used =
          let resuffixifiedName :: Name
              resuffixifiedName =
                fullName
                  & Name.suffixes
                  -- Drop the suffixes that we know are shorter than the suffixified name
                  & List.drop (Name.countSegments suffixedName)
                  -- Find the first (shortest) suffix that isn't in the used set
                  & find (\n -> n `Set.notMember` used)
                  -- If there isn't one, use the absolut-ified full name
                  & fromMaybe (Name.makeAbsolute fullName)
           in (HQ'.NameOnly fullName, HQ'.NameOnly resuffixifiedName)
    tweak _ p = p
    varToName :: (Var v) => v -> [Name]
    varToName = toList . Name.parseText . Var.name . Var.reset

prettyBinder :: (IsString s, Var v) => v -> Pretty s
prettyBinder var =
  let text = Var.name var
   in case Name.parseText text of
        Just name | Name.isSymboly name -> "(" <> PP.text text <> ")"
        _ -> PP.text text

isLeaf :: Term2 vt at ap v a -> Bool
isLeaf (Var' {}) = True
isLeaf (Constructor' {}) = True
isLeaf (Request' {}) = True
isLeaf (Ref' {}) = True
isLeaf _ = False

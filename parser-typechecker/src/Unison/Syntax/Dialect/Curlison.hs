{-# LANGUAGE OverloadedStrings #-}

-- | The Curlison /renderer/: 'Surface' -> @Pretty SyntaxText@.
--
-- A curly-brace, comma-and-parens dialect: function application is @f(a, b)@, lambdas are @(a, b) => body@, @if@ is a
-- ternary @c ? t : e@, blocks are @{ x = e; body }@, and @match@ is @match (s) { pat => body }@. Like the other
-- dialects it is a pure tree-walk over 'Surface' (all resolution\/hygiene happened in
-- 'Unison.Syntax.Surface.Lower'). Binary symbolic operators render infix with /minimal/ parentheses driven by the
-- operator precedence carried on 'SBinOp' (e.g. @a + b * c@, @(a + b) * c@); the matching parser
-- ('Unison.Syntax.Dialect.Curlison.Parser') climbs the same precedence table so the two round-trip.
module Unison.Syntax.Dialect.Curlison
  ( prettyTerm,
    prettyBinding,
    prettyBindingWithoutTypeSignature,
    prettyType,
    prettySignatures,
    prettyDecl,
    prettyDeclW,
    prettyDoc2,
  )
where

import Control.Monad.Writer (Writer)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Unison.DataDeclaration (Decl)
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnvDecl (PrettyPrintEnvDecl)
import Unison.Reference (Reference, TypeReference)
import Unison.Referent (Referent)
import Unison.Syntax.DeclPrinter (AccessorName, RenderUniqueTypeGuids)
import Unison.Syntax.Name qualified as Name (toText)
import Unison.Syntax.NamePrinter (prettyHashQualified, prettyName)
import Unison.Syntax.Precedence (InfixPrecedence (Level), Precedence (Application, Bottom, InfixOp), increment, operatorPrecedence)
import Unison.Syntax.Surface
import Unison.Syntax.Surface.Lower qualified as Lower
import Unison.Syntax.Surface.Record qualified as Record
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Term (Term2)
import Unison.Type (Type)
import Unison.Util.Pretty (Pretty)
import Unison.Util.Pretty qualified as PP
import Unison.Util.SyntaxText qualified as S
import Unison.Var (Var)

type SyntaxText = S.SyntaxText' Reference

fmt :: S.Element Reference -> Pretty SyntaxText -> Pretty SyntaxText
fmt = PP.withSyntax

ctrl :: Pretty SyntaxText -> Pretty SyntaxText
ctrl = fmt S.ControlKeyword

parens :: Pretty SyntaxText -> Pretty SyntaxText
parens p = fmt S.Parenthesis "(" <> p <> fmt S.Parenthesis ")"

commas :: [Pretty SyntaxText] -> Pretty SyntaxText
commas = PP.sep (fmt S.DelimiterChar ", ")

renderName :: SName -> Pretty SyntaxText
renderName = prettyHashQualified

renderPlain :: Name -> Pretty SyntaxText
renderPlain n = fmt S.Var (prettyName n)

renderLit :: SLit -> Pretty SyntaxText
renderLit = \case
  SInt i -> fmt S.NumericLiteral (PP.string ((if i >= 0 then "+" else "") <> show i))
  SNat n -> fmt S.NumericLiteral (PP.string (show n))
  SFloat f -> fmt S.NumericLiteral (PP.string (show f))
  SBool b -> fmt S.BooleanLiteral (if b then "true" else "false")
  SText t -> fmt S.TextLiteral (PP.string (show t))
  SChar c -> fmt S.CharLiteral (PP.string ('\'' : c : "'"))

-- Terms ---------------------------------------------------------------------------------------------------------------

-- | Precedences for the two built-in boolean operators (looked up the same way the parser does).
andPrec, orPrec :: Precedence
andPrec = fromMaybe (InfixOp (Level 1)) (operatorPrecedence "&&")
orPrec = fromMaybe (InfixOp (Level 0)) (operatorPrecedence "||")

-- | Render a term at the top level (no surrounding operator), i.e. with the loosest ambient precedence.
renderTerm :: STerm -> Pretty SyntaxText
renderTerm = renderTermP Bottom

-- | Render a term whose result sits in a context of the given ambient precedence. Infix operators wrap themselves in
-- parentheses exactly when their own precedence is looser than the context (and the right operand is rendered one level
-- tighter, so equal-precedence chains stay left-associative on re-parse). All other forms are self-delimiting.
renderTermP :: Precedence -> STerm -> Pretty SyntaxText
renderTermP ctx (STerm _ f) = case f of
  SLit l -> renderLit l
  SName n -> renderName n
  SBinOp n p a b -> wrapIf (p < ctx) (infixOp p (renderName n) a b)
  SAnd a b -> wrapIf (andPrec < ctx) (infixOp andPrec "&&" a b)
  SOr a b -> wrapIf (orPrec < ctx) (infixOp orPrec "||" a b)
  -- Forcing a delayed computation `f ()` prints as `f()` (an empty argument list).
  SApp h [STerm _ (STuple [])] -> renderTermP Application h <> parens mempty
  SApp h args -> renderTermP Application h <> parens (commas (map renderTerm args))
  SLam ps body -> parens (commas [renderPlain p | SParam _ p <- ps]) <> " " <> fmt S.ControlKeyword "=>" <> " " <> renderTerm body
  SLet bs body -> block bs body
  SLetRec bs body -> block bs body
  SIf c t e -> parens (renderTerm c <> " ? " <> renderTerm t <> " : " <> renderTerm e)
  SMatch s cs -> ctrl "match" <> " " <> matchScrutinee s <> " " <> braceBlock (map renderCase cs)
  SHandle h e -> ctrl "handle" <> " " <> parens (renderTerm e) <> " " <> ctrl "with" <> " " <> parens (renderTerm h)
  SDelay e -> ctrl "delay" <> parens (renderTerm e)
  SList xs -> fmt S.DelimiterChar "[" <> commas (map renderTerm xs) <> fmt S.DelimiterChar "]"
  STuple xs -> parens (commas (map renderTerm xs))
  SAnn e t -> parens (renderTerm e <> " : " <> renderType t)
  SRecord fields -> Record.render renderTerm fields Nothing
  SHole -> fmt S.Blank "_"
  STermLink n -> ctrl "termLink" <> parens (renderName n)
  STypeLink n -> ctrl "typeLink" <> parens (renderName n)
  SDocLit t -> fmt S.DocDelimiter (PP.text t)
  where
    wrapIf cond p = if cond then parens p else p
    infixOp p opName a b = renderTermP p a <> " " <> opName <> " " <> renderTermP (increment p) b
    -- The match scrutinee is parenthesized (`match (s)`); a tuple scrutinee reuses its own parens (`match (a, b)`,
    -- not `match ((a, b))`).
    matchScrutinee (STerm _ (STuple xs)) = parens (commas (map renderTerm xs))
    matchScrutinee s = parens (renderTerm s)

-- | A @{ name = e; … ; body }@ block.
block :: [SBinding] -> STerm -> Pretty SyntaxText
block bs body = braceBlock (map stmtLine bs ++ [renderTerm body])

-- | A statement line in a block: a discarded statement (bound to @_@) prints as a bare expression; a typed local
-- function (an ascribed lambda) prints in function form, like a top-level definition; anything else as @name = e@.
stmtLine :: SBinding -> Pretty SyntaxText
stmtLine b
  | Name.toText (bName b) == "_" = renderTerm (bValue b)
  | STerm _ (SAnn (STerm _ (SLam params body)) ty) <- bValue b,
    Just (tvs, argTys, effs, retTy) <- splitFunctionType (length params) ty =
      renderCFunction (renderPlain (bName b)) tvs retTy effs params argTys body
  | otherwise = renderPlain (bName b) <> " " <> fmt S.BindingEquals "=" <> " " <> renderTerm (bValue b)

-- | A @{ … }@ block whose items are each terminated with @;@.
braceBlock :: [Pretty SyntaxText] -> Pretty SyntaxText
braceBlock items = braceBlockRaw (map (<> fmt S.DelimiterChar ";") items)

-- | A @{ … }@ block whose items already carry their own terminators (so a nested function, which ends in @}@, needs no
-- trailing @;@).
braceBlockRaw :: [Pretty SyntaxText] -> Pretty SyntaxText
braceBlockRaw items =
  fmt S.DelimiterChar "{"
    <> PP.indentNAfterNewline 2 (PP.newline <> PP.lines items)
    <> PP.newline
    <> fmt S.DelimiterChar "}"

-- | A block binding rendered as a statement: terminated with @;@, unless it's a nested function (function form ends in
-- @}@, Java\/C method style — no trailing @;@).
bindingStmt :: SBinding -> Pretty SyntaxText
bindingStmt b = stmtLine b <> if isLocalFunc b then mempty else fmt S.DelimiterChar ";"

-- | Whether 'stmtLine' renders this binding in nested-function form (an ascribed multi-arg lambda, not discarded).
isLocalFunc :: SBinding -> Bool
isLocalFunc b = case bValue b of
  STerm _ (SAnn (STerm _ (SLam params _)) ty)
    | Name.toText (bName b) /= "_" -> isJust (splitFunctionType (length params) ty)
  _ -> False

renderCase :: SCase -> Pretty SyntaxText
renderCase (SCase pat guard body) =
  let guardP = maybe mempty (\g -> " " <> ctrl "if" <> " " <> renderTerm g) guard
   in renderPattern pat <> guardP <> " " <> fmt S.ControlKeyword "=>" <> " " <> renderTerm body

renderPattern :: SPattern -> Pretty SyntaxText
renderPattern (SPattern _ p) = case p of
  SPRecord fields -> Record.render renderPattern fields Nothing
  SPWild -> fmt S.DelimiterChar "_"
  SPVar n -> renderPlain n
  SPLit l -> renderLit l
  SPCtor n [] -> renderName n
  SPCtor n subs -> renderName n <> parens (commas (map renderPattern subs))
  SPAs n sub -> renderPlain n <> fmt S.DelimiterChar "@" <> renderPattern sub
  SPList subs -> fmt S.DelimiterChar "[" <> commas (map renderPattern subs) <> fmt S.DelimiterChar "]"
  SPSeqOp l op r -> parens (renderPattern l <> " " <> seqOp op <> " " <> renderPattern r)
  SPTuple subs -> parens (commas (map renderPattern subs))
  SPEffect n subs k -> fmt S.DelimiterChar "{" <> renderName n <> parens (commas (map renderPattern subs)) <> " -> " <> renderPattern k <> fmt S.DelimiterChar "}"
  SPEffectPure sub -> fmt S.DelimiterChar "{" <> renderPattern sub <> fmt S.DelimiterChar "}"
  where
    seqOp = \case SCons -> "+:"; SSnoc -> ":+"; SConcat -> "++"

-- Types ---------------------------------------------------------------------------------------------------------------

renderType :: SType -> Pretty SyntaxText
renderType st@(SType _ t) = case t of
  STyRecord fields row -> Record.render renderType fields row
  STyVar n -> renderPlain n
  STyRef n -> renderName n
  STyForall vs body -> ctrl "forall" <> fmt S.DelimiterChar "<" <> commas (map renderPlain vs) <> fmt S.DelimiterChar ">" <> " " <> renderType body
  STyApp f args -> renderType f <> fmt S.DelimiterChar "<" <> commas (map renderType args) <> fmt S.DelimiterChar ">"
  STyEffects es -> renderEffects es
  STyTuple xs -> parens (commas (map renderType xs))
  STyEffectful es t -> renderEffects es <> " " <> renderType t
  STyArrow {} -> parens (arrowSpine st)
  where
    -- Effects sit on the arrow: `a ->{e} b`, not `a{e} -> b`.
    arrowSpine (SType _ (STyArrow i mes o)) =
      renderType i <> " " <> fmt S.TypeOperator "->" <> maybe mempty renderEffects mes <> " " <> arrowSpine o
    arrowSpine other = renderType other

renderEffects :: [SType] -> Pretty SyntaxText
renderEffects es = fmt S.AbilityBraces "{" <> commas (map renderType es) <> fmt S.AbilityBraces "}"

-- Declarations --------------------------------------------------------------------------------------------------------

-- | @structural type Color { Red; Green; Blue }@ / @type List<a> { Nil; Cons(a, List<a>) }@ /
-- @record Point { x : Nat; y : Nat }@.
renderSDecl :: SDecl -> Pretty SyntaxText
renderSDecl sd
  | Just fields <- recordFields sd =
      headerWith (ctrl "record") <> " " <> braceBlock [renderPlain f <> " : " <> renderType t | (f, t) <- fields]
  | otherwise =
      headerWith kw <> " " <> braceBlock (map (renderCtor (dIsAbility sd)) (dConstructors sd))
  where
    kw = if dIsAbility sd then ctrl "ability" else ctrl "type"
    tyParams = case dTypeParams sd of
      [] -> mempty
      vs -> fmt S.DelimiterChar "<" <> commas (map renderPlain vs) <> fmt S.DelimiterChar ">"
    headerWith k = renderModifier (dModifier sd) <> k <> " " <> renderPlain (dName sd) <> tyParams

-- | When a declaration is a record, pair each field name with its (positional) field type.
recordFields :: SDecl -> Maybe [(Name, SType)]
recordFields sd = do
  fields <- dFields sd
  ctor <- case dConstructors sd of [c] -> Just c; _ -> Nothing
  pure (zip fields (ctorArgTypes (cType ctor)))

-- | Renders the modifier (with a trailing space). @unique@ is the default, so unique types render no modifier and no
-- GUID — matching the regular syntax; the GUID is recovered by name on re-parse.
renderModifier :: SModifier -> Pretty SyntaxText
renderModifier = \case
  SStructural -> fmt S.DataTypeModifier "structural" <> " "
  SUnique _ -> mempty

renderCtor :: Bool -> SConstructor -> Pretty SyntaxText
renderCtor isAbility (SConstructor _ name ty)
  | isAbility = renderPlain name <> " : " <> renderType ty
  | otherwise = case ctorArgTypes ty of
      [] -> renderPlain name
      args -> renderPlain name <> parens (commas (map renderType args))

ctorArgTypes :: SType -> [SType]
ctorArgTypes (SType _ (STyForall _ b)) = ctorArgTypes b
ctorArgTypes (SType _ (STyArrow i _ o)) = i : ctorArgTypes o
ctorArgTypes _ = []

-- Dialect-facing entry points -----------------------------------------------------------------------------------------

-- | Render terms embedded in docs (code blocks) in this dialect, recursively (so nested docs stay in-dialect too).
docRender :: PrettyPrintEnv -> TermPrinter.DialectTermRenderer
docRender ppe = TermPrinter.DialectTermRenderer (\t -> renderTerm (Lower.lowerTermD (Just (docRender ppe)) ppe t))

-- | Lower a term with this dialect's doc-code renderer in effect.
lowerT :: (Var v) => PrettyPrintEnv -> Term2 v at ap v a -> STerm
lowerT ppe = Lower.lowerTermD (Just (docRender ppe)) ppe

prettyTerm :: (Var v) => PrettyPrintEnv -> Term2 v at ap v a -> Pretty SyntaxText
prettyTerm ppe = renderTerm . lowerT ppe

-- | Render a Doc2 term as a doc literal, with embedded code in this dialect. (Used when @view@ shows a definition's
-- associated doc.)
prettyDoc2 :: (Var v) => PrettyPrintEnv -> Term2 v at ap v a -> Maybe (Pretty SyntaxText)
prettyDoc2 ppe = TermPrinter.prettyDoc2With (Just (docRender ppe)) ppe

prettyType :: (Var v) => PrettyPrintEnv -> Type v a -> Pretty SyntaxText
prettyType ppe = renderType . Lower.lowerType ppe

-- | Render @name : type@ signatures (for @find@\/slurp).
prettySignatures :: (Var v) => PrettyPrintEnv -> [(Referent, HQ.HashQualified Name, Type v a)] -> [Pretty SyntaxText]
prettySignatures ppe ts =
  [prettyHashQualified n <> " " <> fmt S.TypeAscriptionColon ":" <> " " <> renderType (Lower.lowerType ppe t) | (_, n, t) <- ts]

prettyDecl :: (Var v) => PrettyPrintEnvDecl -> RenderUniqueTypeGuids -> TypeReference -> HQ.HashQualified Name -> Decl v a -> Pretty SyntaxText
prettyDecl pped _guid r hq decl = renderSDecl (Lower.lowerDecl pped r hq decl)

prettyDeclW :: (Var v) => PrettyPrintEnvDecl -> RenderUniqueTypeGuids -> TypeReference -> HQ.HashQualified Name -> Decl v a -> Writer (Set AccessorName) (Pretty SyntaxText)
prettyDeclW pped guid r hq decl = pure (prettyDecl pped guid r hq decl)

-- | A Curlison (curly-brace) binding:
--
--   * a typed function (a typed lambda) becomes @\<tyvars\> RetType name(ArgType a, …) { …; return body; }@ (the
--     @\<tyvars\>@ generics are omitted when the type is monomorphic),
--   * a typed value becomes @Type name = value;@, and
--   * an untyped value (rare; the type is normally known) becomes @name = value;@.
prettyBinding :: (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Term2 v at ap v a -> Pretty SyntaxText
prettyBinding ppe hq term =
  case lowerT ppe term of
    STerm _ (SAnn (STerm _ (SLam params body)) ty)
      | Just (tvs, argTys, effs, retTy) <- splitFunctionType (length params) ty ->
          renderCFunction (prettyHashQualified hq) tvs retTy effs params argTys body
    STerm _ (SAnn e ty) -> renderType ty <> " " <> defAssign hq e <> fmt S.DelimiterChar ";"
    s -> defAssign hq s <> fmt S.DelimiterChar ";"

-- | Render a Curlison function definition: @\<tvs\> RetTy name(ArgTy p, …) throws {e} { …; return body; }@. Shared by
-- top-level bindings and typed local helpers, so both look the same.
renderCFunction :: Pretty SyntaxText -> [Name] -> SType -> Maybe [SType] -> [SParam] -> [SType] -> STerm -> Pretty SyntaxText
renderCFunction namePretty tvs retTy effs params argTys body =
  generics tvs
    <> renderType retTy
    <> " "
    <> namePretty
    <> parens (commas [renderType t <> " " <> renderPlain p | (SParam _ p, t) <- zip params argTys])
    <> throwsClause effs
    <> " "
    <> braceBlockRaw (funcStmts body)
  where
    generics [] = mempty
    generics vs = fmt S.DelimiterChar "<" <> commas (map renderPlain vs) <> fmt S.DelimiterChar "> "
    throwsClause Nothing = mempty
    throwsClause (Just es) = " " <> ctrl "throws" <> " " <> renderEffects es

-- | The statements of a function body (each self-terminated): the bindings of a leading let-block, then
-- @return <result>;@.
funcStmts :: STerm -> [Pretty SyntaxText]
funcStmts body = case body of
  STerm _ (SLet bs e) -> map bindingStmt bs ++ [ret e]
  STerm _ (SLetRec bs e) -> map bindingStmt bs ++ [ret e]
  e -> [ret e]
  where
    ret e = ctrl "return" <> " " <> renderTerm e <> fmt S.DelimiterChar ";"

-- | For a typed @n@-parameter lambda, peel any leading @forall@ (returning the type variables) and then exactly @n@
-- argument arrows, returning the argument types, the function's overall effect (the abilities on the final arrow —
-- a multi-arg lambda always carries its body's effect there, with pure intermediate arrows), and the result type.
-- 'Nothing' if the type doesn't have @n@ arrows with pure leading ones — those fall back to a value binding.
splitFunctionType :: Int -> SType -> Maybe ([Name], [SType], Maybe [SType], SType)
splitFunctionType n ty =
  let (tvs, body) = peelForalls ty
   in (\(args, effs, ret) -> (tvs, args, effs, ret)) <$> splitArrows n body

peelForalls :: SType -> ([Name], SType)
peelForalls (SType _ (STyForall vs b)) = let (vs', b') = peelForalls b in (vs ++ vs', b')
peelForalls t = ([], t)

-- | Peel exactly @n@ argument arrows. The final (innermost) arrow may carry an effect (the function's effect);
-- the leading arrows must be pure. Returns (arg types, final-arrow effect, result type).
splitArrows :: Int -> SType -> Maybe ([SType], Maybe [SType], SType)
splitArrows n (SType _ (STyArrow i effs o))
  | n == 1 = Just ([i], effs, o)
  | n > 1 = case effs of
      Nothing -> do
        (args, es, ret) <- splitArrows (n - 1) o
        pure (i : args, es, ret)
      Just _ -> Nothing
splitArrows _ _ = Nothing

prettyBindingWithoutTypeSignature :: (Var v) => PrettyPrintEnv -> HQ.HashQualified Name -> Term2 v at ap v a -> Pretty SyntaxText
prettyBindingWithoutTypeSignature ppe hq term = defAssign hq (peelAnn (lowerT ppe term))
  where
    peelAnn = \case STerm _ (SAnn e _) -> e; s -> s

defAssign :: HQ.HashQualified Name -> STerm -> Pretty SyntaxText
defAssign hq s =
  prettyHashQualified hq <> " " <> fmt S.BindingEquals "=" <> " " <> renderTerm s

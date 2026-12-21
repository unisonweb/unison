{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- Typechecker is derived from the paper: "Complete and Easy Bidirectional Typechecking for Higher-Rank Polymorphism" by
-- Jana Dunfield and Neelakantan Krishnaswami
--
-- https://arxiv.org/abs/1306.6032

module Unison.Typechecker.Context
  ( synthesizeClosed,
    ErrorNote (..),
    CompilerBug (..),
    InfoNote (..),
    Cause (..),
    Context,
    Ctx.elements,
    Warn (..),
    ActualArgCount,
    ExpectedArgCount,
    ConstructorId,
    Element (..),
    PathElement (..),
    Term,
    Type,
    TypeVar,
    Result (..),
    PatternMatchCoverageCheckAndKindInferenceSwitch (..),
    errorTerms,
    innermostErrorTerm,
    lookupAnn,
    lookupSolved,
    apply,
    isEqual,
    isSubtype,
    fitsScheme,
    isRedundant,
    Suggestion (..),
    Replacement (..),
    SuggestionMatch (..),
    isExact,
    typeErrors,
    infoNotes,
    Unknown (..),
    relax,
    generalizeAndUnTypeVar,
    -- Lexical given environment plumbing.
    getLexicalGivens,
    extendLexicalGiven,
    withLexicalGivens,
  )
where

import Control.Lens (_2)
import Control.Monad.Fail qualified as MonadFail
import Control.Monad.Fix (MonadFix (..))
import Control.Monad.State
  ( MonadState,
    StateT,
    evalState,
    evalStateT,
    get,
    gets,
    put,
    runStateT,
    state,
  )
import Data.Containers.ListUtils (nubOrdOn)
import Data.Foldable qualified as Foldable
import Data.Functor.Compose
import Data.List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as Nel
import Data.Map qualified as Map
import Data.Monoid (Ap (..))
import Data.Semialign qualified as Align
import Data.Sequence qualified as Seq
import Data.Sequence.NonEmpty (NESeq)
import Data.Sequence.NonEmpty qualified as NESeq
import Data.Set qualified as Set
import Data.Set.NonEmpty (NESet)
import Data.Text qualified as Text
import Data.These (These (..))
import Unison.ABT qualified as ABT
import Unison.Blank qualified as B
import Unison.Builtin.Decls qualified as DDB
import Unison.Codebase.BuiltinAnnotation (BuiltinAnnotation)
import Unison.ConstructorReference
  ( ConstructorReference,
    GConstructorReference (..),
    reference_,
  )
import Unison.DataDeclaration
  ( DataDeclaration,
    EffectDeclaration,
  )
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.ConstructorId (ConstructorId)
import Unison.KindInference qualified as KindInference
import Unison.Name (Name)
import Unison.Parser.Ann qualified as Ann
import Unison.Pattern (Pattern)
import Unison.Pattern qualified as Pattern
import Unison.PatternMatchCoverage (checkMatch)
import Unison.PatternMatchCoverage.Class (EnumeratedConstructors (..), Pmc, traverseConstructorTypes)
import Unison.PatternMatchCoverage.Class qualified as Pmc
import Unison.PatternMatchCoverage.ListPat qualified as ListPat
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (Reference)
import Unison.Reference qualified as Reference
import Unison.Referent (Referent)
import Unison.Syntax.TypePrinter qualified as TP
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker.Components (minimize')
import Unison.Typechecker.Context.Structure (BadContext (..), Context, CtxSegment, Element (..), apply, context0, lookupAnn, lookupSolved, variable)
import Unison.Typechecker.Context.Structure qualified as Ctx
import Unison.Typechecker.GivenResolver qualified as GR
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Typechecker.TypeVar qualified as TypeVar
import Unison.Typechecker.Variance (Variance (..), defaultVariances)
import Unison.Var (Var)
import Unison.Var qualified as Var

type TypeVar v loc = TypeVar.TypeVar (B.Blank loc) v

type Type v loc = Type.Type (TypeVar v loc) loc

type Term v loc = Term.Term' (TypeVar v loc) v loc

type Monotype v loc = Type.Monotype (TypeVar v loc) loc

type RedundantTypeAnnotation = Bool

type Wanted v loc = [(Maybe (Term v loc), Type v loc)]

pattern Universal :: v -> Element v loc
pattern Universal v = Var (TypeVar.Universal v)

pattern Existential :: B.Blank loc -> v -> Element v loc
pattern Existential b v <- Var (TypeVar.Existential b v)

existential :: v -> Element v loc
existential v = Var (TypeVar.Existential B.Blank v)

existential' :: (Ord v) => a -> B.Blank loc -> v -> Type.Type (TypeVar v loc) a
existential' a blank v = ABT.annotatedVar a (TypeVar.Existential blank v)

existentialp :: (Ord v) => a -> v -> Type v a
existentialp a = existential' a B.Blank

universal' :: (Ord v) => a -> v -> Type.Type (TypeVar v loc) a
universal' a v = ABT.annotatedVar a (TypeVar.Universal v)

-- | The typechecking state.
--
-- 'lexicalGivens' threads the in-scope givens (top-level @given@
-- declarations and local @let given@ bindings) through every binding
-- form. The keys are term references identifying the given's binding;
-- the values are the given's full type. The map is consulted by the
-- resolver.
data Env v loc = Env
  { freshId :: Word64,
    ctx :: Context v loc,
    -- | In-scope given references with their declared types.
    -- Populated by 'synthesizeClosed' from the caller's top-level
    -- given set; extended by every binding form via
    -- 'withLexicalGivens'. Consumed by the resolver.
    lexicalGivens :: Map Reference (Type v loc),
    -- | Variable names that the parser recorded as originating from
    -- the @given@ keyword. Consulted by
    -- 'extendLexicalGivenFromBinding', 'noteGivenDeclLet', and the
    -- letrec hook in 'annotateLetRecBindings'' to identify @given@
    -- bindings without inspecting type shape, so premise-free
    -- declarations like @given local : Ord a = …@ are recognised
    -- correctly. Seeded by 'synthesizeClosed' from the caller (which
    -- in turn is fed by the parser's side channel via
    -- 'UF.UnisonFile.givenBindings').
    givenBindings :: Set v
  }

type DataDeclarations v loc = Map Reference (DataDeclaration v loc)

type EffectDeclarations v loc = Map Reference (EffectDeclaration v loc)

data Result v loc a
  = Success !(Seq (InfoNote v loc)) !a
  | TypeError !(NESeq (ErrorNote v loc)) !(Seq (InfoNote v loc))
  | CompilerBug
      !(CompilerBug v loc)
      !(Seq (ErrorNote v loc)) -- type errors before hitting the bug
      !(Seq (InfoNote v loc)) -- info notes before hitting the bug
  deriving (Functor)

instance Applicative (Result v loc) where
  pure = Success mempty
  CompilerBug bug es is <*> _ = CompilerBug bug es is
  r <*> CompilerBug bug es' is' = CompilerBug bug (typeErrors r <> es') (infoNotes r <> is')
  TypeError es is <*> r' = TypeError (es NESeq.|>< (typeErrors r')) (is <> infoNotes r')
  Success is _ <*> TypeError es' is' = TypeError es' (is <> is')
  Success is f <*> Success is' a = Success (is <> is') (f a)
  {-# INLINE (<*>) #-}

instance Monad (Result v loc) where
  s@(Success _ a) >>= f = s *> f a
  TypeError es is >>= _ = TypeError es is
  CompilerBug bug es is >>= _ = CompilerBug bug es is
  {-# INLINE (>>=) #-}

instance MonadFix (Result v loc) where
  mfix f =
    let res = f theA
        theA = case res of
          Success _ a -> a
          _ -> error "mfix Result: forced an unsuccessful value"
     in res

btw' :: InfoNote v loc -> Result v loc ()
btw' note = Success (Seq.singleton note) ()

warn' :: Warn v loc -> Result v loc ()
warn' w = Success (Seq.singleton $ Warning w) ()

typeError :: Cause v loc -> Result v loc a
typeError cause = TypeError (pure $ ErrorNote cause mempty) mempty

compilerBug :: CompilerBug v loc -> Result v loc a
compilerBug bug = CompilerBug bug mempty mempty

typeErrors :: Result v loc a -> Seq (ErrorNote v loc)
typeErrors = \case
  TypeError es _ -> NESeq.toSeq es
  CompilerBug _ es _ -> es
  Success _ _ -> mempty

infoNotes :: Result v loc a -> Seq (InfoNote v loc)
infoNotes = \case
  TypeError _ is -> is
  CompilerBug _ _ is -> is
  Success is _ -> is

mapErrors :: (ErrorNote v loc -> ErrorNote v loc) -> Result v loc a -> Result v loc a
mapErrors f r = case r of
  TypeError es is -> TypeError (f <$> es) is
  CompilerBug bug es is -> CompilerBug bug (f <$> es) is
  s@(Success _ _) -> s

-- Allows modifying the stored notes in a scoped way.
-- This is based on the `pass` function in e.g. Control.Monad.Writer
adjustResultNotes ::
  Result v loc (a, InfoNote v loc -> InfoNote v loc) ->
  Result v loc a
adjustResultNotes (Success notes (r, f)) = Success (fmap f notes) r
adjustResultNotes (TypeError e i) = TypeError e i
adjustResultNotes (CompilerBug c e i) = CompilerBug c e i

data PatternMatchCoverageCheckAndKindInferenceSwitch
  = PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled
  | PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled

newtype MT v loc f a = MT
  { runM ::
      -- for debug output
      PrettyPrintEnv ->
      PatternMatchCoverageCheckAndKindInferenceSwitch ->
      -- calculated variances for arguments of various types
      Map Reference [Variance] ->
      -- Data declarations in scope
      DataDeclarations v loc ->
      -- Effect declarations in scope
      EffectDeclarations v loc ->
      -- Stack of definitions being checked
      [v] ->
      Env v loc ->
      f (a, Env v loc)
  }
  deriving stock (Functor)

-- | Typechecking monad
type M v loc = MT v loc (Result v loc)

-- | Typechecking computation that, unless it crashes
-- with a compiler bug, always produces a value.
type TotalM v loc = MT v loc (Either (CompilerBug v loc))

liftResult :: Result v loc a -> M v loc a
liftResult r = MT (\_ _ _ _ _ _ env -> (,env) <$> r)

liftTotalM :: TotalM v loc a -> M v loc a
liftTotalM (MT m) = MT $ \ppe pmcSwitch vars datas effects defs env ->
  case m ppe pmcSwitch vars datas effects defs env of
    Left bug -> CompilerBug bug mempty mempty
    Right a -> Success mempty a

checkVarianceWith ::
  Map Reference [Variance] ->
  Type v loc ->
  Maybe [Variance]
checkVarianceWith vars = \case
  Type.Ref' r -> Map.lookup r vars
  Type.Apps' (Type.Ref' r) args ->
    drop n <$> Map.lookup r vars
    where
      n = length args
  _ -> Nothing

checkVariance :: Type v loc -> M v loc (Maybe [Variance])
checkVariance ty = MT \_ _ vars _ _ _ env ->
  Success mempty (checkVarianceWith vars ty, env)

getVariances :: M v loc (Map Reference [Variance])
getVariances = MT \_ _ vars _ _ _ env -> Success mempty (vars, env)

-- Allows modifying the stored notes in a scoped way.
-- This is based on the `pass` function in e.g. Control.Monad.Writer
adjustNotes ::
  M v loc (a, InfoNote v loc -> InfoNote v loc) -> M v loc a
adjustNotes (MT m) =
  MT $ \ppe pmcSwitch vars datas effects defs env ->
    adjustResultNotes
      (twiddle <$> m ppe pmcSwitch vars datas effects defs env)
  where
    twiddle ((a, c), b) = ((a, b), c)

-- errorNote :: Cause v loc -> M v loc ()
-- errorNote = liftResult . errorNote

btw :: InfoNote v loc -> M v loc ()
btw = liftResult . btw'

warn :: Warn v loc -> M v loc ()
warn = liftResult . warn'

modEnv :: (Env v loc -> Env v loc) -> M v loc ()
modEnv f = modEnv' $ ((),) . f

modEnv' :: (Env v loc -> (a, Env v loc)) -> M v loc a
modEnv' f = MT (\_ _ _ _ _ _ env -> pure . f $ env)

data Unknown = Data | Effect deriving (Show)

data CompilerBug v loc
  = UnknownDecl Unknown Reference (Map Reference (DataDeclaration v loc))
  | UnknownConstructor Unknown ConstructorReference (DataDeclaration v loc)
  | UndeclaredTermVariable v (Context v loc)
  | RetractFailure (Element v loc) (Context v loc)
  | EmptyLetRec (Term v loc) -- the body of the empty let rec
  | PatternMatchFailure
  | EffectConstructorHadMultipleEffects (Type v loc)
  | FreeVarsInTypeAnnotation (Set (TypeVar v loc))
  | UnannotatedReference Reference
  | MalformedPattern (Pattern loc)
  | UnknownTermReference Reference
  | UnknownExistentialVariable v (Context v loc)
  | -- `IllegalContextExtension ctx elem msg`
    --     extending `ctx` with `elem` would make `ctx` ill-formed, as explained by `msg`
    IllegalContextExtension (Context v loc) (Element v loc) String
  | OtherBug String
  deriving (Show)

data PathElement v loc
  = InSynthesize (Term v loc)
  | InSubtype (Type v loc) (Type v loc)
  | InSubAbilities [Type v loc] [Type v loc] -- want, have
  | InEquate (Type v loc) (Type v loc)
  | InCheck (Term v loc) (Type v loc)
  | InInstantiateL v (Type v loc)
  | InInstantiateR (Type v loc) v
  | InSynthesizeApp (Type v loc) (Term v loc) Int
  | InFunctionCall [v] (Term v loc) (Type v loc) [Term v loc]
  | InAndApp
  | InOrApp
  | InIfCond
  | InIfBody loc -- location of `then` expression
  | InVectorApp loc -- location of 1st vector element
  | InMatch loc -- location of 1st case body
  | InMatchGuard
  | InMatchBody
  | InActionRestriction
  | InRecordLiteral loc -- location of record
  | InRecordField (loc {- location of field being checked -}) (Text {- name of field -})
  deriving (Show)

type ExpectedArgCount = Int

type ActualArgCount = Int

data SuggestionMatch
  = Exact
  | RightNameWrongType
  | WrongNameRightType
  | SimilarNameRightType
  | SimilarNameWrongType
  deriving (Ord, Eq, Show)

data Suggestion v loc = Suggestion
  { suggestionName :: Name,
    suggestionType :: Type v loc,
    suggestionReplacement :: Replacement v,
    suggestionMatch :: SuggestionMatch
  }
  deriving stock (Eq, Show)

isExact :: Suggestion v loc -> Bool
isExact Suggestion {..} = suggestionMatch == Exact

data Replacement v
  = ReplacementRef Referent
  | ReplacementVar v
  deriving stock (Eq, Ord, Show)

data ErrorNote v loc = ErrorNote
  { cause :: Cause v loc,
    path :: Seq (PathElement v loc)
  }
  deriving (Show)

-- `Decision v loc fqn` is a decision to replace the name v at location loc
-- with the fully qualified name fqn.
data InfoNote v loc
  = SolvedBlank (B.Recorded loc) v (Type v loc)
  | Decision v loc (Term.Term v loc)
  | TopLevelComponent [(v, Type.Type v loc, RedundantTypeAnnotation)]
  | Warning (Warn v loc)
  | -- The inferred type of a let or argument binding, and the scope of that binding as a loc.
    -- Note that if interpreting the type of a 'v' at a given usage site, it is the caller's
    -- job to use the binding with the smallest containing scope so as to respect variable
    -- shadowing.
    -- This is used in the LSP.
    VarBinding v loc (Type v loc)
  | -- | The usage of a particular variable. We report the variable and its location so we can match a given source location with a specific symbol later in the LSP.
    VarMention v loc
  | -- | A constraint goal emitted at an 'ImplicitArrow' apply-site.
    -- The elaborator consumes these notes, runs given-resolution, and
    -- substitutes the chosen dictionary term back into the AST.
    -- Mirrors the 'SolvedBlank'/'Decision'/'applyTdnrDecisions'
    -- pattern that TDNR already uses (see
    -- 'parser-typechecker/src/Unison/FileParsers.hs:329').
    --
    -- 'goalLoc' is the source location of the apply-site (the function
    -- whose type begins with @=>@).
    -- 'goalType' is the constraint type to resolve — the LHS of the
    -- 'ImplicitArrow' at the moment the goal was emitted (so it carries
    -- whatever type-information surrounding inference has pinned).
    -- 'goalScope' is a snapshot of the lexical given environment at
    -- the apply-site (see 'getLexicalGivens'); the resolver consults
    -- this for local @given@ bindings introduced by enclosing scopes.
    ConstraintGoal
      { goalLoc :: loc,
        goalType :: Type v loc,
        goalScope :: Map Reference (Type v loc)
      }
  | -- | The result of running given-resolution
    -- ('Unison.Typechecker.GivenResolver') on a 'ConstraintGoal'.
    --
    -- 'implicitGoalLoc' is the apply-site location copied from the
    -- corresponding 'ConstraintGoal' (so the post-pass that
    -- substitutes the resolved dictionary term back into the AST
    -- knows where to write).
    --
    -- 'implicitGoalType' is the (post-substitution) constraint type
    -- the resolver was asked to satisfy. Stored on the note so the
    -- post-pass and error renderer do not need to re-derive it from
    -- the surrounding context.
    --
    -- 'implicitDecision' records the resolver's verdict: a winning
    -- 'GR.ResolutionTree' on success, or a structured
    -- 'GR.ResolveError' on failure. 'Right' decisions are substituted
    -- into the AST; 'Left' decisions are rendered alongside other
    -- type errors.
    --
    -- Mirrors the 'SolvedBlank'/'Decision'/'applyTdnrDecisions' shape
    -- used by TDNR (see 'parser-typechecker/src/Unison/FileParsers.hs:329').
    SolvedImplicit
      { implicitGoalLoc :: loc,
        implicitGoalType :: Type.Type v loc,
        implicitDecision ::
          Either (GR.ResolveError v loc) (GR.ResolutionTree v loc)
      }
  | -- | A record left behind by 'applyGivenDecisions' identifying a
    -- synthesized implicit argument. The LSP consumes these notes to
    -- render hover and goto-definition responses for synthesized
    -- 'App' nodes.
    --
    -- 'implicitArgLoc' is the source location of the function being
    -- applied (i.e. the head of the apply chain whose type begins
    -- with @=>@). This is the position the user can place a cursor
    -- on; the synthesized dictionary argument itself has no source
    -- range.
    --
    -- 'implicitArgRef' is the 'Reference' of the resolved given
    -- (the root of the 'ResolutionTree'). For a derived hash, the
    -- LSP can resolve to a name and definition location; for a
    -- builtin given, the LSP shows a builtin marker.
    ImplicitArgRef
      { implicitArgLoc :: loc,
        implicitArgRef :: Reference
      }
  | -- | Emitted when the typechecker validates a top-level binding
    -- whose declared type begins (after stripping 'Forall') with one
    -- or more 'ImplicitArrow' constructors — the shape of a @given@
    -- declaration's signature, i.e. @C1 a, C2 b => T@. The note
    -- records the variable, its source location, the declared type,
    -- and the /conclusion/ type (declared type with all leading
    -- 'ImplicitArrow' parameters stripped). 'synthesizeFile' consumes
    -- this note to identify which top-level definitions should be
    -- marked as givens in the namespace metadata via
    -- 'Unison.Codebase.Givens.markGivenAt' (the actual marking
    -- happens in the UCM command surface).
    --
    -- There is no global registry; the namespace is the instance
    -- set. The note exists only to plumb a @v -> conclusion@ mapping
    -- out of the typechecker so callers can do the marking; nothing
    -- in the typechecker itself is sensitive to it.
    --
    -- Body validation: inference checks the body against the declared
    -- type via the existing 'Term.Ann\'' path. The
    -- @checkWanted exact want m (Type.ImplicitArrow' i conc)@ clause
    -- recurses on the conclusion, so the body's inferred type is
    -- already required to match the conclusion. This note is emitted
    -- after that check has succeeded, so its presence is itself the
    -- positive signal of a valid given declaration.
    GivenDecl
      { givenLoc :: loc,
        givenVar :: v,
        givenDeclaredType :: Type v loc,
        givenConclusion :: Type v loc
      }
  deriving (Show)

topLevelComponent :: (Var v) => [(v, Type.Type v loc, RedundantTypeAnnotation)] -> InfoNote v loc
topLevelComponent = TopLevelComponent . fmap (over _2 removeSyntheticTypeVars)

-- Given a list of Elements that are going to be discarded from a
-- context, substitutes the informataion into the solved blank types
-- of an InfoNote. This should give better TDNR results, because it
-- allows the stored solutions to incorporate information from later
-- in the type checking process, instead of it being entirely reliant
-- on information in the local scope of the reference to be resolved.
--
-- Note: this does not take any care to abstract over the variables
-- stored in the notes, so it is _heavily_ reliant on the fact that we
-- never reuse variable names/numberings in the typechecker. If this
-- becomes untrue, then we need to revisit this and instead properly
-- generalize types stored in the notes.
substituteSolved ::
  (Var v, Ord loc) =>
  CtxSegment v loc ->
  InfoNote v loc ->
  InfoNote v loc
substituteSolved ctx = \case
  (SolvedBlank b v t) -> SolvedBlank b v (subst t)
  VarBinding v loc t -> VarBinding v loc (subst t)
  -- Propagate context substitution into the constraint goal's type
  -- and into the captured given-scope so that later inference (TDNR,
  -- additional unification) can refine the types the resolver will
  -- eventually look at.
  ConstraintGoal loc t scope ->
    ConstraintGoal loc (subst t) (subst <$> scope)
  -- Like 'ConstraintGoal', a given-decl note records types that may
  -- still contain unsolved existentials at emission time; later
  -- inference may refine them. Apply the context substitution to both
  -- the declared type and the conclusion so consumers downstream see
  -- fully-solved shapes.
  GivenDecl loc v declared conc ->
    GivenDecl loc v (subst declared) (subst conc)
  i -> i
  where
    -- Bound once per segment, so the segment's solutions are collected once
    -- however many notes are substituted.
    subst = Ctx.applySegment ctx

-- The typechecker generates synthetic type variables as part of type inference.
-- This function converts these synthetic type variables to regular named type
-- variables guaranteed to not collide with any other type variables.
--
-- It also attempts to pick "nice" type variable names, based on what sort of
-- synthetic type variable it is and what type variable names are not already
-- being used.
removeSyntheticTypeVars :: (Var v) => Type.Type v loc -> Type.Type v loc
removeSyntheticTypeVars typ =
  flip evalState (Set.fromList (ABT.allVars typ), mempty) $ ABT.vmapM go typ
  where
    go v
      | Var.User _ <- Var.typeOf v = pure v -- user-provided type variables left alone
      | otherwise = do
          (used, curMappings) <- get
          case Map.lookup v curMappings of
            Nothing -> do
              let v' = pickName used (Var.typeOf v)
              put (Set.insert v' used, Map.insert v v' curMappings)
              pure v'
            Just v' -> pure v'
    pickName used vt = ABT.freshIn used . Var.named $ case vt of
      -- for each type of variable, we have some preferred variable
      -- names that we like, if they aren't already being used
      Var.Inference Var.Ability -> pick ["g", "h", "m", "p"]
      Var.Inference Var.Input -> pick ["a", "b", "c", "i", "j"]
      Var.Inference Var.Output -> pick ["r", "o"]
      Var.Inference Var.Other -> pick ["t", "u", "w"]
      Var.Inference Var.TypeConstructor -> pick ["f", "k", "d"]
      Var.Inference Var.TypeConstructorArg -> pick ["v", "w", "y"]
      Var.User n -> n
      _ -> defaultName
      where
        used1CharVars =
          Set.fromList $
            ABT.allVars typ >>= \v ->
              case Text.unpack (Var.name . Var.reset $ v) of
                [ch] -> [Text.singleton ch]
                _ -> []
        pick ns@(n : _) = fromMaybe n $ find (`Set.notMember` used1CharVars) ns
        pick [] = error "impossible"
        defaultName = "x"

data Warn v loc
  = AbilityConcreteSubset [Type v loc] [Type v loc] (Term v loc) (Context v loc)
  deriving (Show)

data Cause v loc
  = TypeMismatch (Context v loc)
  | IllFormedType (Context v loc)
  | UnknownSymbol loc v
  | UnknownTerm loc v [Suggestion v loc] (Type v loc)
  | AbilityCheckFailure [Type v loc] [Type v loc] (Context v loc) -- ambient, requested
  | AbilityEqFailure [Type v loc] [Type v loc] (Context v loc)
  | EffectConstructorWrongArgCount ExpectedArgCount ActualArgCount ConstructorReference
  | MalformedEffectBind (Type v loc) (Type v loc) [Type v loc] -- type of ctor, type of ctor result
  -- Type of ctor, number of arguments we got
  | PatternArityMismatch loc (Type v loc) Int
  | -- A variable is defined twice in the same block
    DuplicateDefinitions (NonEmpty (v, NESet loc))
  | -- A let rec where things that aren't guarded cyclicly depend on each other
    UnguardedLetRecCycle [v] [(v, Term v loc)]
  | ConcatPatternWithoutConstantLength loc (Type v loc)
  | HandlerOfUnexpectedType loc (Type v loc)
  | DataEffectMismatch Unknown Reference (DataDeclaration v loc)
  | UncoveredPatterns loc (NonEmpty (Pattern ()))
  | RedundantPattern loc
  | KindInferenceFailure (KindInference.KindError v loc)
  | InaccessiblePattern loc
  | -- A `run>` watch whose type isn't a valid `'{IO, Exception} a`. Carries the
    -- watch's location and its (offending) inferred type.
    RunWatchTypeMismatch loc (Type.Type v loc)
  | MissingRecordField
      (Text {- the missing field name -})
      (Type v loc {- the type we expected the field to have -})
      (Type v loc {- the record which is missing the field -})
      (Type v loc {- the record which requires the field -})
  | UnexpectedRecordField
      (Text {- the extra/unexpected field name -})
      (Type v loc {- the type we inferred for the field -})
      (Type v loc {- the record which does not want the field -})
      (Type v loc {- the record which has the extra field -})
  | PatternMatchedMissingField
      (Text {- the field name we tried to match, but wasn't in the type -})
      (Pattern loc {- the place we matched on the missing field -})
      (Type v loc {- The type of the record which is missing the field -})
  | RecordPatternMatchOnNonRecordType
      (Pattern loc {- the place we matched on the non-record -})
      (Type v loc {- The type which is not a record -})
  deriving (Show)

errorTerms :: ErrorNote v loc -> [Term v loc]
errorTerms n =
  Foldable.toList (path n) >>= \e -> case e of
    InCheck e _ -> [e]
    InSynthesizeApp _ e _ -> [e]
    InSynthesize e -> [e]
    _ -> []

innermostErrorTerm :: ErrorNote v loc -> Maybe (Term v loc)
innermostErrorTerm n = listToMaybe $ errorTerms n

solveBlank :: B.Recorded loc -> v -> Type v loc -> M v loc ()
solveBlank blank v typ = btw $ SolvedBlank blank v typ

-- Add `p` onto the end of the `path` of this `ErrorNote`
scope' :: PathElement v loc -> ErrorNote v loc -> ErrorNote v loc
scope' p (ErrorNote cause path) = ErrorNote cause (path `mappend` pure p)

-- Add `p` onto the end of the `path` of any `ErrorNote`s emitted by the action
scope :: PathElement v loc -> M v loc a -> M v loc a
scope p (MT m) = MT \ppe pmcSwitch vars datas effects defs env ->
  mapErrors (scope' p) (m ppe pmcSwitch vars datas effects defs env)

occursAnn :: (Var v) => (Ord loc) => TypeVar v loc -> Context v loc -> Bool
occursAnn v ctx = any p (Ctx.annotations ctx)
  where
    p (_, _, ty) = v `Set.member` ABT.freeVars (apply ctx ty)

-- | Delete from the end of this context up to and including
-- the given `Element`. Returns `Nothing` if the element is not found.
retract0 :: (Var v, Ord loc) => Element v loc -> Context v loc -> Maybe (Context v loc, CtxSegment v loc)
retract0 e = Ctx.retract (variable e)

-- | Adds a marker to the end of the context, runs the `body` and then discards
-- from the end of the context up to and including the marker. Returns the result
-- of `body` and the discarded context (not including the marker), respectively.
-- Freshened `markerHint` is used to create the marker.
markThenRetract ::
  (Var v, Ord loc) =>
  v ->
  M v loc a ->
  M v loc (a, CtxSegment v loc)
markThenRetract hint body =
  markThenCallWithRetract hint \retract -> adjustNotes do
    r <- body
    ctx <- retract
    let solvedCtx = substituteSolved ctx
    pure ((r, ctx), solvedCtx)

markThenRetract0 :: (Var v, Ord loc) => v -> M v loc a -> M v loc ()
markThenRetract0 markerHint body = () <$ markThenRetract markerHint body

markThenCallWithRetract ::
  (Var v, Ord loc) =>
  v ->
  (M v loc (CtxSegment v loc) -> M v loc a) ->
  M v loc a
markThenCallWithRetract hint k = do
  v <- freshenVar hint
  extendContext (Marker v)
  k (doRetract (Marker v))
  where
    doRetract :: (Var v, Ord loc) => Element v loc -> M v loc (CtxSegment v loc)
    doRetract e = do
      ctx <- getContext
      case retract0 e ctx of
        Nothing -> compilerCrash (RetractFailure e ctx)
        Just (t, discarded) -> do
          let go (v, (b, sa)) = solveBlank b v (inst sa)
              inst = apply ctx
          Foldable.traverse_ go (Map.toList (Ctx.recorded discarded))
          setContext t
          pure discarded

-- unsolved' :: Context v loc -> [(B.Blank loc, v)]
-- unsolved' (Context ctx) = [(b,v) | (Existential b v, _) <- ctx]

replace ::
  (Var v) =>
  Element v loc ->
  CtxSegment v loc ->
  Context v loc ->
  M v loc (Context v loc)
replace e es ctx =
  either (compilerCrash . explainRejected) pure (Ctx.replace (variable e) es ctx)

-- | ordered Γ α β = True <=> Γ[α^][β^]
ordered :: (Var v, Ord loc) => Context v loc -> v -> v -> Bool
ordered = Ctx.ordered

-- env0 :: Env v loc
-- env0 = Env 0 context0

debugEnabled :: Bool
debugEnabled = False

debugShow :: (Show a) => a -> Bool
debugShow e | debugEnabled = traceShow e False
debugShow _ = False

debugTrace :: Text -> Bool
debugTrace e | debugEnabled = trace (Text.unpack e) False
debugTrace _ = False

showType :: (Var v) => Type.Type v a -> Text
showType ty = TP.prettyStr 120 PPE.empty ty

debugType :: (Var v) => String -> Type.Type v a -> Bool
debugType tag ty
  | debugEnabled = debugTrace $ "(" <> tShow tag <> "," <> showType ty <> ")"
  | otherwise = False

debugTypes :: (Var v) => Text -> Type.Type v a -> Type.Type v a -> Bool
debugTypes tag t1 t2
  | debugEnabled = debugTrace $ "(" <> tShow tag <> ",\n  " <> showType t1 <> ",\n  " <> showType t2 <> ")"
  | otherwise = False

debugPatternsEnabled :: Bool
debugPatternsEnabled = False

_logContext :: (Ord loc, Var v) => String -> M v loc ()
_logContext msg = when debugEnabled $ do
  ctx <- getContext
  let !_ = trace ("\n" ++ msg ++ ": " ++ show ctx) ()
  setContext ctx

getContext :: M v loc (Context v loc)
getContext = gets ctx

setContext :: Context v loc -> M v loc ()
setContext ctx = modEnv (\e -> e {ctx = ctx})

-- | Read the lexical given environment. The map is keyed by the term
-- reference of each in-scope given.
getLexicalGivens :: M v loc (Map Reference (Type v loc))
getLexicalGivens = gets lexicalGivens

-- | Extend the lexical given environment with a single given binding.
extendLexicalGiven :: Reference -> Type v loc -> M v loc ()
extendLexicalGiven r ty =
  modEnv (\e -> e {lexicalGivens = Map.insert r ty (lexicalGivens e)})

-- | Run an action in a scope that may extend the lexical given
-- environment, restoring the prior environment on exit. Wraps every
-- binding form ('Lam', 'Let1', 'LetRec', match arm) so that lexical
-- scoping of givens is correctly modeled. The save/restore pattern
-- matches how 'Context' is mark/retracted in the typechecker.
withLexicalGivens :: M v loc a -> M v loc a
withLexicalGivens act = do
  saved <- getLexicalGivens
  a <- act
  modEnv (\e -> e {lexicalGivens = saved})
  pure a

-- | Peel leading @=>@ arrows (and any intervening 'Forall' binders)
-- off a synthesised type, emitting a 'ConstraintGoal' info note for
-- each. The returned type is the conclusion after every implicit
-- has been stripped, so subsequent typechecking sees the function
-- as if its implicit arguments had been applied already. The
-- corresponding dictionary insertions are performed by
-- 'Unison.Typechecker.GivenApply' as a post-pass: it visits each
-- 'Var'\'@/@'Ref'\'' leaf in the elaborated term, looks up its
-- /original/ type, and wraps the leaf with @App leaf <dict>@ for
-- each @=>@ found there.
--
-- 'goalLoc_' is the source location reported on each
-- 'ConstraintGoal'; pass the location of the reference itself.
peelLeadingImplicits ::
  (Var v, Ord loc) =>
  loc ->
  Type v loc ->
  M v loc (Type v loc)
peelLeadingImplicits goalLoc_ = go
  where
    go ty = case ty of
      Type.ImplicitArrow' i conc -> do
        ctx <- getContext
        scope_ <- getLexicalGivens
        let goalTy = apply ctx i
            goalScope = apply ctx <$> scope_
        btw $ ConstraintGoal goalLoc_ goalTy goalScope
        go conc
      _ -> pure ty

-- | Demote /every/ leading 'ImplicitArrow' to a regular 'Arrow'. Used
-- to elaborate the @give@ keyword: writing @give f@ converts all
-- leading @=>@ slots in f's type into plain explicit parameters, so
-- the user can supply each dictionary positionally at the call site
-- instead of leaving them to the resolver. Stops at the first
-- non-@=>@ constructor. For finer-grained overrides, the user uses
-- @let given@ shadowing instead.
lowerLeadingImplicit :: (Ord v) => Type v loc -> Type v loc
lowerLeadingImplicit ty = case ty of
  Type.ImplicitArrow' i o ->
    Type.arrow (ABT.annotation ty) i (lowerLeadingImplicit o)
  _ -> ty

-- | Ask whether a variable name was bound via the @given@ keyword.
-- The lookup compares against 'Var.reset' of @v@ because the
-- parser-side set holds the un-freshened names while the typechecker
-- may pass in freshened or non-freshened variants.
isGivenBoundVar :: (Var v) => v -> M v loc Bool
isGivenBoundVar v =
  gets (Set.member (Var.reset v) . givenBindings)

modifyContext :: (Context v loc -> M v loc (Context v loc)) -> M v loc ()
modifyContext f = do
  c <- getContext
  c <- f c
  setContext c

modifyContextChecked ::
  (Var v) =>
  (CtxSegment v loc -> Context v loc -> M v loc (Context v loc)) ->
  CtxSegment v loc ->
  M v loc ()
modifyContextChecked act seg =
  allReserved seg >>= \case
    Nothing -> modifyContext (act seg)
    Just e ->
      getContext >>= \ctx ->
        compilerCrash $
          IllegalContextExtension ctx e $
            "Extending context with a variable that is not reserved "
              <> "by the typechecking environment. That means "
              <> "`freshenVar` is allowed to return it as a fresh "
              <> "variable, which would be wrong."

markRetained :: (Var v, Ord loc) => Set v -> M v loc ()
markRetained keep = setContext . Ctx.markRetained keep =<< getContext

appendContext :: (Var v) => [Element v loc] -> M v loc ()
appendContext = extendsContext

extendContext :: (Var v) => Element v loc -> M v loc ()
extendContext e = extendsContext [e]

-- | Mark the current context inconsistent (the DK indexed-types paper's `⊥`):
-- the branch-local equalities are contradictory, so the enclosing pattern-match
-- branch is unreachable. Appended within the branch's scope (after `checkCase`'s
-- marker) and dropped on retraction.
markInconsistent :: (Var v) => M v loc ()
markInconsistent = do
  v <- freshenVar Var.inferOther
  appendContext [Inconsistent v]

extendsContext :: (Var v) => CtxSegment v loc -> M v loc ()
extendsContext seg = modifyContextChecked extends seg

-- Replaces an element `e` with a sequence of elements `es` in the current
-- context.
replaceContext ::
  (Var v) => Element v loc -> [Element v loc] -> M v loc ()
replaceContext e es = modifyContextChecked (replace e) es

isReservedIn :: (Var v) => v -> Env v loc -> Bool
isReservedIn v e = freshId e > Var.freshId v

allReserved ::
  (Var v) => CtxSegment v loc -> M v loc (Maybe (Element v loc))
allReserved seg = do
  env <- get
  let unreserved e = maybe False (not . (`isReservedIn` env)) (Ctx.declares e)
  pure (find unreserved seg)

-- | Whether the variable is bound in the context as an existential, solved or
-- not.
isExistentialIn :: (Ord v) => Context v loc -> v -> Bool
isExistentialIn ctx v = Ctx.existentialIn Ctx.AtEnd v ctx

-- | "Reserves" the given variables in this typechecking environment,
-- i.e. ensures that they won't be returned from `freshenVar` as fresh.
reserveAll :: (Var v, Foldable t) => t v -> M v loc ()
reserveAll vs =
  let maxId = foldr (max . Var.freshId) 0 vs
   in modEnv (\e -> e {freshId = freshId e `max` maxId + 1})

freshenVar :: (Var v) => v -> M v0 loc v
freshenVar v =
  modEnv'
    ( \e ->
        let id = freshId e in (Var.freshenId id v, e {freshId = freshId e + 1})
    )

freshenTypeVar :: (Var v) => TypeVar v loc -> M v loc v
freshenTypeVar v =
  modEnv'
    ( \e ->
        let id = freshId e
         in (Var.freshenId id (TypeVar.underlying v), e {freshId = id + 1})
    )

-- todo: do we want this to return a location for the aspect of the type that was not well formed
-- todo: or maybe a note / list of notes, or an M

-- | Check that the type is well formed wrt the given `Context`, see Figure 7 of paper
wellformedType :: (Var v) => Context v loc -> Type v loc -> Bool
wellformedType = wellformedTypeIn Ctx.AtEnd

-- | 'wellformedType' at a place in the context: only variables declared before
-- that place count as declared.
wellformedTypeIn :: (Var v) => Ctx.Scope -> Context v loc -> Type v loc -> Bool
wellformedTypeIn sc c = go Set.empty
  where
    -- `bnd` holds the variables bound by the quantifiers passed on the way
    -- down, which are well scoped without being in the context.
    go bnd t = case t of
      Type.Var' tv | Set.member tv bnd -> True
      Type.Var' (TypeVar.Existential _ v) -> Ctx.existentialIn sc v c
      Type.Var' (TypeVar.Universal v) -> Ctx.universalIn sc v c
      Type.Ref' _ -> True
      Type.Arrow' i o -> go bnd i && go bnd o
      Type.ImplicitArrow' i o -> go bnd i && go bnd o
      Type.Ann' t' _ -> go bnd t'
      Type.App' x y -> go bnd x && go bnd y
      Type.Effect1' e a -> go bnd e && go bnd a
      Type.Effects' es -> all (go bnd) es
      Type.IntroOuterNamed' _ t' -> go bnd t'
      Type.ForallNamed' tv t' -> go (Set.insert tv bnd) t'
      Type.Record' fb fields ->
        all (go bnd) fields && all (go bnd) fb
      _ -> error $ "Match failure in wellformedType: " ++ show t

-- | Open closed record types in negative position to a named row variable,
-- reusing the same variable for records of the same shape. A record type in
-- negative position means "at least these fields", so it is sugar for
-- @{ … | rest }@; the named row is what a caller's extra fields flow into.
--
-- The row variables are generated as existentials (see 'isOpenedRow'):
-- those that remain unsolved once the definition body has been checked are
-- generalized over by the usual machinery (see 'generalizeExistentials'),
-- while a row the body forces to a concrete shape (e.g. by returning a
-- parameter as a closed record) stays solved.
--
-- A shape that also occurs in positive position is left closed: opening it
-- would let extra fields leak into a result the signature doesn't mention
-- them in. So @{x} -> {x}@ stays exact, while @{x} -> {x} -> Nat@ shares one
-- row between the parameters. The positive shapes are collected up front, so
-- no occurrence order is privileged.
--
-- This runs wherever signatures are introduced (alongside `addAbilities`, in
-- `prepare` and `checkScoped`), never at call sites: the stored type already
-- says which rows are open -- via @forall@-bound variables that each use
-- freshens -- and anything still closed is exact.
openNegativeRows ::
  forall v loc.
  (Var v, Ord loc) =>
  Map Reference [Variance] ->
  Type v loc ->
  M v loc (Type v loc)
openNegativeRows vars t =
  fst <$> runStateT (go True t) Map.empty
  where
    positiveShapes = collectPositive True t

    go :: Bool -> Type v loc -> StateT (Map (Map Text (Type v loc)) v) (M v loc) (Type v loc)
    go positive t = case t of
      Type.Ann' t' k -> Type.ann (loc t) <$> go positive t' <*> pure k
      Type.Arrow' i o -> Type.arrow (loc t) <$> go (not positive) i <*> go positive o
      Type.Effect1' e o -> Type.effect1 (loc t) <$> go positive e <*> go positive o
      Type.Effects' es -> Type.effects (loc t) <$> traverse (go positive) es
      Type.App' f x ->
        let x' = case checkVarianceWith vars f of
              Just (Pos : _) -> go positive x
              Just (Neg : _) -> go (not positive) x
              _ -> pure x
         in Type.app (loc t) <$> go positive f <*> x'
      Type.Record' fb fields -> do
        fb' <- case fb of
          Type.NoExtraFields
            | not positive,
              Set.notMember fields positiveShapes -> do
                m <- get
                case Map.lookup fields m of
                  Just rest -> pure (Type.HasExtraFields (existentialp (loc t) rest))
                  Nothing -> do
                    rest <- lift (extendExistential Var.inferOpenedRowType)
                    put (Map.insert fields rest m)
                    pure (Type.HasExtraFields (existentialp (loc t) rest))
          _ -> traverse (go positive) fb
        fields' <- traverse (go positive) fields
        pure (Type.record (loc t) fb' fields')
      Type.ForallNamed' v t' -> Type.forAll (loc t) v <$> go positive t'
      Type.IntroOuterNamed' v t' -> Type.introOuter (loc t) v <$> go positive t'
      _ -> pure t

    -- Mirror of `go`'s traversal, gathering the shapes of positive records.
    collectPositive positive t = case t of
      Type.Ann' t' _ -> collectPositive positive t'
      Type.Arrow' i o -> collectPositive (not positive) i <> collectPositive positive o
      Type.Effect1' e o -> collectPositive positive e <> collectPositive positive o
      Type.Effects' es -> foldMap (collectPositive positive) es
      Type.App' f x ->
        collectPositive positive f <> case checkVarianceWith vars f of
          Just (Pos : _) -> collectPositive positive x
          Just (Neg : _) -> collectPositive (not positive) x
          _ -> mempty
      Type.Record' fb fields ->
        (if positive then Set.singleton fields else mempty)
          <> foldMap (collectPositive positive) fields
          <> foldMap (collectPositive positive) fb
      Type.ForallNamed' _ t' -> collectPositive positive t'
      Type.IntroOuterNamed' _ t' -> collectPositive positive t'
      _ -> mempty

-- | A row variable introduced by opening a closed record in a negative
-- position (see 'openNegativeRows'). It is an ordinary existential for
-- solving, but 'checkPattern' and 'goRecord' must
-- not grow it with fields the signature didn't mention.
isOpenedRow :: (Var v) => v -> Bool
isOpenedRow v = Var.typeOf v == Var.Inference Var.OpenedRowType

-- | Remove @forall@-bound row variables that occur only in negative positions
-- (as a record's row). This is the exact inverse of 'openNegativeRows': such
-- rows are implied by the rewrite of closed record types in negative
-- positions and are re-added at each call site, so the @forall@ says nothing.
-- A row that occurs anywhere else -- as @r\@age.set@ does, where the result's
-- row is the argument's -- ties its positions together and is kept.
--
-- This is a display-side cleanup only: stored types keep their rows (see
-- `generalizeExistentials`), so each use site gets a fresh row variable to
-- solve with the caller's extra fields.
--
-- The polarity walk matches `subtype`'s variance handling: the type of a value
-- starts out positive, an arrow flips in its domain, and a type constructor's
-- argument takes the polarity of the parameter. Under an invariant or unknown
-- parameter, the variable must be absent for the row to be implied.
closeNegativeRows :: (Var v) => Map Reference [Variance] -> Type v loc -> Type v loc
closeNegativeRows vars t
  | Set.null toStrip = t
  | otherwise = go True t
  where
    toStrip =
      Set.fromList
        [ TypeVar.underlying v
        | sub <- ABT.subterms t,
          Type.ForallNamed' v body <- [sub],
          onlyNegativeRow v body
        ]
    go positive ty = case ty of
      Type.ForallNamed' v body
        | Set.member (TypeVar.underlying v) toStrip -> go positive body
        | otherwise -> Type.forAll (loc ty) v (go positive body)
      Type.Arrow' i o -> Type.arrow (loc ty) (go (not positive) i) (go positive o)
      Type.Effect1' e o -> Type.effect1 (loc ty) (go positive e) (go positive o)
      Type.Effects' es -> Type.effects (loc ty) (fmap (go positive) es)
      Type.App' f x ->
        let x' = case checkVarianceWith vars f of
              Just (Pos : _) -> go positive x
              Just (Neg : _) -> go (not positive) x
              _ -> x
         in Type.app (loc ty) (go positive f) x'
      Type.Record' fb fields -> Type.record (loc ty) (goFb positive fb) (fmap (go positive) fields)
      Type.IntroOuterNamed' v body -> Type.introOuter (loc ty) v (go positive body)
      _ -> ty
    goFb positive fb = case fb of
      Type.HasExtraFields (Type.Var' v)
        | Set.member (TypeVar.underlying v) toStrip && not positive -> Type.NoExtraFields
      _ -> fmap (go positive) fb

    onlyNegativeRow v body = goOcc True body
      where
        goOcc positive ty = case ty of
          Type.Var' v' -> TypeVar.underlying v' /= TypeVar.underlying v
          Type.Arrow' i o -> goOcc (not positive) i && goOcc positive o
          Type.Effect1' e o -> goOcc positive e && goOcc positive o
          Type.Effects' es -> all (goOcc positive) es
          Type.App' f x ->
            let x' = case checkVarianceWith vars f of
                  Just (Pos : _) -> goOcc positive x
                  Just (Neg : _) -> goOcc (not positive) x
                  _ -> notMemberUnderlying v x
             in goOcc positive f && x'
          Type.Record' fb fields -> fbOk positive fb && all (goOcc positive) fields
          Type.ForallNamed' v' b | TypeVar.underlying v' /= TypeVar.underlying v -> goOcc positive b
          Type.IntroOuterNamed' _ b -> goOcc positive b
          _ -> True
        fbOk positive fb = case fb of
          Type.HasExtraFields (Type.Var' v') | TypeVar.underlying v' == TypeVar.underlying v -> not positive
          Type.HasExtraFields row -> goOcc positive row
          _ -> True
        notMemberUnderlying v x = TypeVar.underlying v `Set.notMember` Set.map TypeVar.underlying (ABT.freeVars x)

addNotes :: (Var v) => CtxSegment v loc -> M v loc ()
addNotes seg =
  getAp
    . Map.foldMapWithKey (\v (l, t) -> Ap $ noteVarBinding v l t)
    $ Map.fromList [(v, (l, t)) | Ann v l t <- seg]

explainExtErr ::
  (Var v) =>
  Context v loc ->
  Element v loc ->
  BadContext ->
  CompilerBug v loc
explainExtErr ctx e = IllegalContextExtension ctx e . msg
  where
    v = variable e

    edesc
      | Marker _ <- e = "marker variable "
      | otherwise = "variable "

    tmsg t = "type " <> show t <> " is not well-formed in the context"

    msg DuplicateVariable =
      edesc <> show v <> " already defined in the context"
    msg NotRedeclared =
      "the replacement for " <> edesc <> show v <> " does not declare it again"
    msg _
      | Ann _ _ t <- e = tmsg t
      | Solved _ _ (Type.getPolytype -> t) <- e = tmsg t
      | otherwise = "a variable occurrence is not well-scoped"

explainRejected :: (Var v) => Ctx.Rejected v loc -> CompilerBug v loc
explainRejected (Ctx.Rejected ctx e err) = explainExtErr ctx e err

extends ::
  (Var v) =>
  CtxSegment v loc ->
  Context v loc ->
  M v loc (Context v loc)
extends r l = do
  addNotes r
  either (compilerCrash . explainRejected) pure (Ctx.extends r l)

-- | doesn't combine notes
orElse :: M v loc a -> M v loc a -> M v loc a
orElse m1 m2 = MT go
  where
    go ppe pmcSwitch vars datas effects defs env =
      runM m1 ppe pmcSwitch vars datas effects defs env
        <|> runM m2 ppe pmcSwitch vars datas effects defs env
    s@(Success _ _) <|> _ = s
    TypeError _ _ <|> r = r
    CompilerBug _ _ _ <|> r = r -- swallowing bugs for now: when checking whether a type annotation
    -- is redundant, typechecking without that annotation might result in
    -- a CompilerBug that we want `orElse` to recover from

-- getMaybe :: Result v loc a -> Result v loc (Maybe a)
-- getMaybe = hoistMaybe Just

-- hoistMaybe :: (Maybe a -> Maybe b) -> Result v loc a -> Result v loc b
-- hoistMaybe f (Result es is a) = Result es is (f a)

getPrettyPrintEnv :: M v loc PrettyPrintEnv
getPrettyPrintEnv = MT \ppe _ _ _ _ _ env -> pure (ppe, env)

getDataDeclarations :: M v loc (DataDeclarations v loc)
getDataDeclarations = MT \_ _ _ datas _ _ env -> pure (datas, env)

getEffectDeclarations :: M v loc (EffectDeclarations v loc)
getEffectDeclarations = MT \_ _ _ _ effects _ env -> pure (effects, env)

getCurrentDefs :: M v loc [v]
getCurrentDefs = MT \_ _ _ _ _ defs env -> pure (defs, env)

insideDef :: v -> M v loc r -> M v loc r
insideDef v (MT m) =
  MT $ \ppe pmc vars datas effs defs env ->
    m ppe pmc vars datas effs (v : defs) env

getPatternMatchCoverageCheckAndKindInferenceSwitch :: M v loc PatternMatchCoverageCheckAndKindInferenceSwitch
getPatternMatchCoverageCheckAndKindInferenceSwitch =
  MT \_ pmcSwitch _ _ _ _ env -> pure (pmcSwitch, env)

compilerCrash :: CompilerBug v loc -> M v loc a
compilerCrash bug = liftResult $ compilerBug bug

failWith :: Cause v loc -> M v loc a
failWith cause = liftResult $ typeError cause

compilerCrashResult :: CompilerBug v loc -> Result v loc a
compilerCrashResult bug = CompilerBug bug mempty mempty

getDataDeclaration :: Reference -> M v loc (DataDeclaration v loc)
getDataDeclaration r = do
  ddecls <- getDataDeclarations
  case Map.lookup r ddecls of
    Nothing ->
      getEffectDeclarations >>= \edecls ->
        case Map.lookup r edecls of
          Nothing -> compilerCrash (UnknownDecl Data r ddecls)
          Just decl ->
            liftResult . typeError $
              DataEffectMismatch Effect r (DD.toDataDecl decl)
    Just decl -> pure decl

getEffectDeclaration :: Reference -> M v loc (EffectDeclaration v loc)
getEffectDeclaration r = do
  edecls <- getEffectDeclarations
  case Map.lookup r edecls of
    Nothing ->
      getDataDeclarations >>= \ddecls ->
        case Map.lookup r ddecls of
          Nothing ->
            compilerCrash $
              UnknownDecl Effect r (DD.toDataDecl <$> edecls)
          Just decl ->
            liftResult . typeError $ DataEffectMismatch Data r decl
    Just decl -> pure decl

getDataConstructorType :: (Var v, Ord loc) => ConstructorReference -> M v loc (Type v loc)
getDataConstructorType = getConstructorType' Data getDataDeclaration

getDataConstructors :: forall v loc. (Var v) => Type v loc -> M v loc (EnumeratedConstructors (TypeVar v loc) v loc)
getDataConstructors typ
  | Type.Forall' body <- typ = do
      v <- ABT.freshen body freshenTypeVar
      appendContext [existential v]
      let ev = existential' () B.Blank v
      getDataConstructors $ ABT.bindInheritAnnotation body ev
  | Type.Ref' r <- typ, r == Type.booleanRef = pure BooleanType
  | Type.Request' effects resultType <- typ =
      let phi effect =
            case theRef effect of
              Just r -> Map.fromList . map (\(v, cr, t) -> (cr, (v, t))) . crFromDecl r . DD.toDataDecl <$> getEffectDeclaration r
              Nothing -> pure Map.empty
          crefs = getAp (foldMap (Ap . phi) effects)
       in AbilityType resultType <$> crefs
  | Type.App' (Type.Ref' r) arg <- typ,
    r == Type.listRef =
      let xs =
            [ (ListPat.Cons, [arg]),
              (ListPat.Nil, [])
            ]
       in pure (SequenceType xs)
  | Type.Record' _fb fields <- typ = pure (RecordType fields)
  | Just r <- theRef typ = ConstructorType . crFromDecl r <$> getDataDeclaration r
  | otherwise = pure OtherType
  where
    crFromDecl :: Reference -> DataDeclaration v loc -> [(v, ConstructorReference, Type v loc)]
    crFromDecl r decl =
      [(v, ConstructorReference r i, ABT.vmap TypeVar.Universal t) | (i, (v, t)) <- zip [0 ..] (DD.constructors decl)]
    theRef t = case t of
      Type.Apps' (Type.Ref' r@Reference.DerivedId {}) _targs -> Just r
      Type.Ref' r@Reference.DerivedId {} -> Just r
      _ -> Nothing

getEffectConstructorType :: (Var v, Ord loc) => ConstructorReference -> M v loc (Type v loc)
getEffectConstructorType = getConstructorType' Effect go
  where
    go r = DD.toDataDecl <$> getEffectDeclaration r

-- Encountered an unknown constructor in the typechecker; unknown constructors
-- should have been detected earlier though.
getConstructorType' ::
  (Var v) =>
  Unknown ->
  (Reference -> M v loc (DataDeclaration v loc)) ->
  ConstructorReference ->
  M v loc (Type v loc)
getConstructorType' kind get (ConstructorReference r cid) = do
  decl <- get r
  case drop (fromIntegral cid) (DD.constructors decl) of
    [] -> compilerCrash $ UnknownConstructor kind (ConstructorReference r cid) decl
    (_v, typ) : _ -> pure $ ABT.vmap TypeVar.Universal typ

extendUniversal :: (Var v) => v -> M v loc v
extendUniversal v = do
  v' <- freshenVar v
  extendContext (Universal v')
  pure v'

extendExistential :: (Var v) => v -> M v loc v
extendExistential v = do
  v' <- freshenVar v
  extendContext (Var (TypeVar.Existential B.Blank v'))
  pure v'

extendExistentialTV :: (Var v) => v -> M v loc (TypeVar v loc)
extendExistentialTV v =
  TypeVar.Existential B.Blank <$> extendExistential v

notMember :: (Var v, Ord loc) => v -> Set (TypeVar v loc) -> Bool
notMember v s =
  Set.notMember (TypeVar.Universal v) s
    && Set.notMember (TypeVar.Existential B.Blank v) s

loc :: ABT.Term f v loc -> loc
loc = ABT.annotation

-- | Post-processes an action that wants abilities by filtering out
-- some handled abilities.
withEffects ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  M v loc (Wanted v loc) ->
  M v loc (Wanted v loc)
withEffects handled act = do
  want <- expandWanted =<< act
  handled <- expandAbilities handled
  pruneWanted [] want handled

synthesizeApps ::
  (Foldable f, Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  Term v loc ->
  Type v loc ->
  f (Term v loc) ->
  M v loc (Type v loc, Wanted v loc)
synthesizeApps fun ft args =
  foldM go (ft, []) $ Foldable.toList args `zip` [1 ..]
  where
    go (ft, want) arg = do
      ctx <- getContext
      (t, rwant) <- synthesizeApp fun (apply ctx ft) arg
      (t,) <$> coalesceWanted rwant want

-- | Synthesize the type of the given term, `arg` given that a function of
-- the given type `ft` is being applied to `arg`. Update the context in
-- the process.
-- e.g. in `(f:t) x` -- finds the type of (f x) given t and x.
synthesizeApp ::
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  Term v loc ->
  Type v loc ->
  (Term v loc, Int) ->
  M v loc (Type v loc, Wanted v loc)
synthesizeApp tm ft arg
  | debugEnabled && traceShow ("synthesizeApp" :: String, tm, ft, arg) False =
      undefined
synthesizeApp fun (Type.stripIntroOuters -> Type.Effect'' es ft) argp@(arg, argNum) =
  scope (InSynthesizeApp ft arg argNum) $ do
    (t, w) <- go ft
    (t,) <$> coalesceWanted ((Just fun,) <$> es) w
  where
    go (Type.Forall' body) = do
      -- Forall1App
      v <- ABT.freshen body freshenTypeVar
      appendContext [existential v]
      let ft2 = ABT.bindInheritAnnotation body (existential' () B.Blank v)
      synthesizeApp fun ft2 argp
    go (Type.Arrow' i o0) = do
      -- ->App
      defs <- getCurrentDefs
      let (es, o) = Type.stripEffect o0
          -- If we're type checking a recursive call to a definition
          -- currently being checked, require that the concrete
          -- abilities are not a subset for arguments, to try to rule
          -- out quadratic handler behavior
          exact
            | Term.Apps' (Term.Var' f) _ <- fun = any (== f) defs
            | otherwise = False
      (o,) <$> checkWantedScoped exact ((Just fun,) <$> es) arg i
    -- =>App. The user did *not* supply this argument; the elaborator
    -- will fill it by given-resolution. We emit a 'ConstraintGoal'
    -- info note carrying the implicit parameter's type plus a
    -- snapshot of the in-scope givens, then recurse on the conclusion
    -- with the *same* user argument. (Mirrors how 'Forall1App'
    -- instantiates and recurses without consuming the surface
    -- argument.) Multi-constraint signatures — nested 'ImplicitArrow's
    -- — are handled by repeated recursion: each step emits one goal
    -- and peels one arrow.
    go (Type.ImplicitArrow' i conc) = do
      ctx <- getContext
      scope_ <- getLexicalGivens
      let goalTy = apply ctx i
          goalScope = apply ctx <$> scope_
          goalLoc_ = loc ft
      btw $ ConstraintGoal goalLoc_ goalTy goalScope
      synthesizeApp fun conc argp
    go (Type.Var' (TypeVar.Existential b a)) = do
      -- a^App
      [i, e, o] <- traverse freshenVar [Var.named "i", Var.inferAbility, Var.named "o"]
      let it = existential' (loc ft) B.Blank i
          ot = existential' (loc ft) B.Blank o
          et = existential' (loc ft) B.Blank e
          soln =
            Type.Monotype
              ( Type.arrow
                  (loc ft)
                  it
                  (Type.effect (loc ft) [et] ot)
              )
          ctxMid =
            [ existential o,
              existential e,
              existential i,
              Solved b a soln
            ]
      replaceContext (existential a) ctxMid
      synthesizeApp fun (Type.getPolytype soln) argp
    go _ = getContext >>= \ctx -> failWith $ TypeMismatch ctx

-- For arity 3, creates the type `∀ a . a -> a -> a -> Sequence a`
-- For arity 2, creates the type `∀ a . a -> a -> Sequence a`
vectorConstructorOfArity :: (Var v, Ord loc) => loc -> Int -> M v loc (Type v loc)
vectorConstructorOfArity loc arity = do
  let elementVar = Var.named "elem"
      args = replicate arity (loc, Type.var loc elementVar)
      resultType = Type.app loc (Type.list loc) (Type.var loc elementVar)
      vt = Type.forAll loc elementVar (Type.arrows args resultType)
  pure vt

generalizeAndUnTypeVar :: (Var v) => Type v a -> Type.Type v a
generalizeAndUnTypeVar t | debugType "generalizeAndUnTypeVar" t = undefined
generalizeAndUnTypeVar t =
  Type.cleanup . ABT.vmap TypeVar.underlying . Type.generalize (Set.toList $ ABT.freeVars t) $ t

generalizeExistentials' ::
  (Var v) => Type v a -> Type v a
generalizeExistentials' t =
  Type.generalize (filter isExistential . Set.toList $ ABT.freeVars t) t
  where
    isExistential TypeVar.Existential {} = True
    isExistential _ = False

noteTopLevelType ::
  (Ord loc, Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  ABT.Subst f v a ->
  Term v loc ->
  Type v loc ->
  M v loc ()
noteTopLevelType e binding typ0 = do
  vars <- getVariances
  let typ = closeNegativeRows vars typ0
  case binding of
    Term.Ann' strippedBinding _ -> do
      inferred <- (Just <$> discardInfoNotes (synthesizeTop strippedBinding)) `orElse` pure Nothing
      case inferred of
        Nothing -> do
          btw $
            topLevelComponent
              [(Var.reset (ABT.variable e), generalizeAndUnTypeVar typ, False)]
        Just inferred -> do
          redundant <- isRedundant typ inferred
          btw $
            topLevelComponent
              [(Var.reset (ABT.variable e), generalizeAndUnTypeVar typ, redundant)]
    -- The signature didn't exist, so was definitely redundant
    _ -> do
      btw $
        topLevelComponent
          [(Var.reset (ABT.variable e), generalizeAndUnTypeVar typ, True)]

-- | Emit a 'GivenDecl' info note when the binding's user-provided
-- type begins (after stripping any leading 'Forall' binders) with one
-- or more 'ImplicitArrow' parameters.
--
-- A binding without an explicit type annotation cannot be a @given@
-- declaration in the surface syntax (the parser always generates
-- @Term.Ann'@ for @given@ decls), so the no-annotation branch is a
-- no-op.
--
-- The body has just been checked against the annotated type @t@
-- (via 'synthesizeBinding' → 'synthesize' → 'checkScoped'). The
-- 'checkWanted' clause for 'ImplicitArrow' recurses into the
-- conclusion type, so the body's inferred type already matches the
-- conclusion when this function runs. The note's @declaredType@ is
-- the user-written annotation; the @conclusion@ is that annotation
-- with its leading 'Forall' / 'ImplicitArrow' prefix stripped.
--
-- 'synthesizeFile' (and downstream UCM tooling) consume these notes
-- to identify candidates for @mark.given@ namespace tagging via
-- 'Unison.Codebase.Givens.markGivenAt'. There is no global registry;
-- the namespace metadata is the instance set.
noteGivenDeclLet ::
  (Var v, Ord loc) =>
  ABT.Subst f v loc ->
  Term v loc ->
  Type v loc ->
  M v loc ()
noteGivenDeclLet e binding _inferredType = do
  -- The binding is a @given@ declaration iff the parser tagged its
  -- variable, regardless of whether the type begins with @=>@. (A
  -- shape check on 'unImplicitArrows' would silently drop
  -- premise-free givens such as @given local : Ord a = …@.)
  isGiven <- isGivenBoundVar (ABT.variable e)
  case binding of
    Term.Ann' _stripped declared
      | isGiven ->
          let (_premises, conc) = Type.unImplicitArrows declared
           in btw $
                GivenDecl
                  (ABT.annotation binding)
                  (Var.reset (ABT.variable e))
                  declared
                  conc
    _ -> pure ()

-- | Detect a @let given@ binding and extend the lexical given
-- environment so the body of the @let@ sees the binding as a
-- candidate for implicit resolution.
--
-- A binding qualifies as a @given@ if its declared type (after
-- stripping any leading 'Forall' binders) begins with one or more
-- 'ImplicitArrow' parameters — exactly the test 'noteGivenDeclLet'
-- uses to emit 'GivenDecl' info notes. This is the same shape
-- produced by the parser's 'givenBindingBody': @let given x : T = ...@
-- desugars to a regular type-annotated let-binding whose annotation
-- type begins with @=>@.
--
-- The 'Reference' is synthesized from the bound variable. Local
-- lexical givens never become codebase 'Reference's — they can't be
-- referenced from outside the @let@'s scope — so a 'Reference.Builtin'
-- tag suffices for the resolver to identify which given was chosen.
-- The 'GivenApply' rewriter does not substitute local vars for these
-- synthetic refs, but the 'SolvedImplicit' info note carries the
-- correct identification.
--
-- Returns 'True' iff a lexical given was registered. Callers can use
-- the return value for diagnostic logging; today only the 'when'
-- discipline matters.
extendLexicalGivenFromBinding ::
  (Var v, Ord loc) =>
  -- | Whether this binding is at file top level. Top-level givens are
  -- already promoted to the resolver's ambient pool by 'FileParsers',
  -- so registering them here as lexical too would tie with truly-local
  -- givens (e.g. an inner @=>I@-injected @_implicit_*@) on the
  -- 'Lexical 0' scope tag and surface a spurious "ambiguous" diagnostic.
  -- Only register lexically when the binding is genuinely nested.
  Bool ->
  ABT.Subst f v loc ->
  Term v loc ->
  M v loc Bool
extendLexicalGivenFromBinding isTop e binding = do
  -- Register a lexical given iff the parser tagged this variable as
  -- originating from the @given@ keyword. A predicate based on type
  -- shape ("begins with @=>@ after stripping foralls") would silently
  -- drop premise-free givens like @given local : Ord a = …@.
  isGiven <- isGivenBoundVar (ABT.variable e)
  case binding of
    Term.Ann' _stripped declared | isGiven && not isTop -> do
      let v = Var.reset (ABT.variable e)
          ref = Reference.Builtin ("Local.given." <> Var.name v)
      extendLexicalGiven ref declared
      pure True
    _ -> pure False

-- | Take note of the types and locations of all bindings, including let bindings, letrec
-- bindings, lambda argument bindings and top-level bindings.
-- This information is used to provide information to the LSP after typechecking.
noteVarBinding :: (Var v) => v -> loc -> Type v loc -> M v loc ()
noteVarBinding v loc t = btw $ VarBinding v loc t

noteVarMention :: (Var v) => v -> loc -> M v loc ()
noteVarMention v loc = do
  btw $ VarMention v loc

synthesizeTop ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Term v loc ->
  M v loc (Type v loc)
synthesizeTop tm = do
  (ty, want) <- synthesize tm
  ctx <- getContext
  want <- substAndDefaultWanted want (Ctx.elements ctx)
  when (not $ null want) . failWith $ do
    AbilityCheckFailure
      []
      (Type.flattenEffects . snd =<< want)
      ctx
  applyM ty

-- | Synthesize the type of the given term, updating the context in
-- the process.  Also collect wanted abilities.
-- | Figure 11 from the paper
synthesize ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Term v loc ->
  M v loc (Type v loc, Wanted v loc)
synthesize e | debugShow ("synthesize" :: String, e) = undefined
synthesize e = scope (InSynthesize e) $
  case minimize' e of
    Left es -> failWith (DuplicateDefinitions es)
    Right e -> do
      (Type.Effect'' es t, want) <- synthesizeWanted e
      want <- coalesceWanted (fmap (Just e,) es) want
      pure (t, want)

-- | Helper function for turning an ability request's type into the
-- results used by type checking.
wantRequest ::
  (Var v) =>
  (Ord loc) =>
  Term v loc ->
  Type v loc ->
  (Type v loc, Wanted v loc)
wantRequest loc ty =
  let ~(es, t) = Type.unEffect0 ty
   in (t, fmap (Just loc,) es)

-- | This is the main worker for type synthesis. It was factored out
-- of the `synthesize` function. It handles the various actual
-- synthesis cases for terms, while the `synthesize` function wraps
-- this in some common pre/postprocessing.
--
-- The return value is the synthesized type together with a list of
-- wanted abilities.
synthesizeWanted ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  (Ann.IsLoweredAnn loc) =>
  Term v loc ->
  M v loc (Type v loc, Wanted v loc)
synthesizeWanted trm@(Term.Var' v) = do
  noteVarMention v (ABT.annotation trm)
  getContext >>= \ctx ->
    case lookupAnn ctx v of -- Var
      Nothing -> compilerCrash $ UndeclaredTermVariable v ctx
      -- variables accesses are pure
      Just t -> do
        -- Note: we ungeneralize the type for ease of discarding. The
        -- current algorithm isn't sensitive to keeping things
        -- quantified, so it should be valid to not worry about
        -- re-generalizing.
        --
        -- Polymorphic ability variables in covariant positions in an
        -- occurrence's type only add useless degrees of freedom to the
        -- solver. They allow an occurrence to 'want' any row, but the
        -- occurrence might as well be chosen to 'want' the empty row,
        -- since that can be satisfied the most easily. The solver
        -- generally has no way of deciding that these arbitrary degrees
        -- of freedom are unnecessary later, and will get confused about
        -- which variable ot instantiate, so we ought to discard them
        -- early.
        (vs, t) <- ungeneralize' t
        vars <- getVariances
        -- When a variable's declared type
        -- begins with one or more @=>@ arrows, peel each one off
        -- eagerly here and emit a 'ConstraintGoal' info note for the
        -- elaborator. This handles the case where the user references
        -- a function with implicit parameters in a /non-application/
        -- context — e.g. @Monoid.zero@ used directly as a value. The
        -- D3 'GivenApply' rewrite walks each 'Term.Var\'' leaf and
        -- wraps it with the resolved dictionary, so the runtime sees
        -- the dictionaries applied positionally. When the var IS in
        -- an application context, the implicit-arrows have already
        -- been stripped here, so 'synthesizeApp' doesn't double-emit.
        --
        -- If the reference is the operand of @give@ (parser wraps
        -- its annotation with 'Ann.Lowered'), /skip/
        -- 'peelLeadingImplicits' and instead demote leading @=>@
        -- arrows to @->@ in the type. The resulting type behaves
        -- like a regular function and the dictionary becomes an
        -- ordinary positional argument supplied at the call site.
        t' <-
          if Ann.isLoweredAnn (ABT.annotation trm)
            then pure (lowerLeadingImplicit t)
            else peelLeadingImplicits (ABT.annotation trm) t
        pure (discardCovariant vars (Set.fromList vs) t', [])
synthesizeWanted (Term.Ref' h) =
  compilerCrash $ UnannotatedReference h
synthesizeWanted trm@(Term.Ann' (Term.Ref' _) t)
  -- innermost Ref annotation assumed to be correctly provided by
  -- `synthesizeClosed`
  --
  -- Top level references don't have their own effects.
  | Set.null s = do
      t <- existentializeArrows t
      -- See note about ungeneralizing above in the Var case.
      t <- ungeneralize t
      -- Stored types have their implied rows stripped (see
      -- `closeNegativeRows`), so re-open them here: each use gets fresh
      -- rows for the caller's extra fields to solve. Rows left unsolved
      -- are generalized by the enclosing scope as usual.
      vars <- getVariances
      t <- openNegativeRows vars t
      -- Mirror the 'Var\'' branch: peel leading @=>@ arrows eagerly
      -- so that a top-level reference used outside an application
      -- gets its implicit dictionaries inserted by 'GivenApply'.
      -- If the surface reference was wrapped with @give@, demote
      -- leading @=>@ to @->@ instead of peeling them.
      t <-
        if Ann.isLoweredAnn (ABT.annotation trm)
          then pure (lowerLeadingImplicit t)
          else peelLeadingImplicits (ABT.annotation trm) t
      (,[]) <$> discard t
  | otherwise = compilerCrash $ FreeVarsInTypeAnnotation s
  where
    s = ABT.freeVars t
    discard ty = getVariances <&> \vars -> discardCovariant vars fvs ty
      where
        fvs = foldMap p $ ABT.freeVars ty
        p (TypeVar.Existential _ v) = Set.singleton v
        p _ = mempty
synthesizeWanted (Term.Constructor' r) =
  -- Constructors do not have effects
  (,[]) . Type.purifyArrows <$> getDataConstructorType r
synthesizeWanted tm@(Term.Request' r) =
  fmap (wantRequest tm) . ungeneralize . Type.purifyArrows
    =<< getEffectConstructorType r
synthesizeWanted (Term.Let1Top' top binding boundVarAnn e) = do
  (tbinding, wb) <- synthesizeBinding top binding
  v' <- ABT.freshen e freshenVar
  when (Var.isAction (ABT.variable e)) . scope InActionRestriction $
    -- enforce that actions in a block have type ()
    subtype tbinding (DDB.unitType (ABT.annotation binding))
  appendContext [Ann v' boundVarAnn tbinding]
  -- 'withLexicalGivens' opens a fresh lexical scope for the body. If
  -- the binding is a @given@ declaration (recognised by
  -- 'extendLexicalGivenFromBinding' via the same shape-check
  -- 'noteGivenDeclLet' uses) we register it before synthesizing the
  -- body, so the resolver at any 'ConstraintGoal' in the body sees
  -- the local given as a candidate. The 'withLexicalGivens' wrapper
  -- restores the prior environment when the body finishes,
  -- guaranteeing lexical-only visibility.
  (t, w) <-
    withLexicalGivens $ do
      _ <- extendLexicalGivenFromBinding top e binding
      synthesize (ABT.bindInheritAnnotation e (Term.var () v'))
  t <- applyM t
  when top $ noteTopLevelType e binding tbinding
  -- Emit a 'GivenDecl' info note for the top-level binding when its
  -- declared type has the shape of a @given@ signature. After
  -- 'minimize' (in 'Unison.Typechecker.Components') a singleton
  -- non-recursive top-level letrec is rewritten as a 'singleLet'
  -- (i.e. 'Let1Top''), so this branch is the one that fires for
  -- parsed @given f : C => T = body@ files. The annotated type
  -- carries the original 'ImplicitArrow's; 'tbinding' is the inferred
  -- type after 'addAbilities' / 'existentializeArrows' and
  -- ability-row insertion, which preserves the leading constraint
  -- chain — we use the user-written annotation when available so the
  -- conclusion is reported in surface shape.
  when top $ noteGivenDeclLet e binding tbinding
  want <- coalesceWanted w wb
  -- doRetract $ Ann v' tbinding
  pure (t, want)
synthesizeWanted (Term.LetRecNamed' [] body) = synthesizeWanted body
synthesizeWanted (Term.LetRecAnnotatedTop' isTop letrec) = do
  -- Each letrec opens a lexical given scope; any @given@ statements
  -- introduced inside the cycle must not leak past the surrounding
  -- term.
  ((t, want), ctx2) <- markThenRetract (Var.named "let-rec-marker") . withLexicalGivens $ do
    e <- annotateLetRecBindings isTop letrec
    synthesize e
  want <- substAndDefaultWanted want ctx2
  vars <- getVariances
  pure (generalizeExistentials ctx2 vars t, want)
synthesizeWanted (Term.Handle' h body) = do
  -- To synthesize a handle block, we first synthesize the handler h,
  -- then push its allowed abilities onto the current ambient set when
  -- checking the body. Assuming that works, we also verify that the
  -- handler only uses abilities in the current ambient set.
  (ht, hwant) <- synthesize h
  ht <- ungeneralize =<< applyM ht
  ctx <- getContext
  case ht of
    -- common case, like `h : Request {Remote} a -> b`, brings
    -- `Remote` into ambient when checking `body`
    Type.Arrow' (Type.Apps' (Type.Ref' ref) [et, i]) o | ref == Type.effectRef -> do
      let es = Type.flattenEffects et
      bwant <- withEffects es $ checkWanted Nothing [] body i
      o <- applyM o
      let (oes, o') = Type.stripEffect o
      want <- coalesceWanted (fmap (Just h,) oes ++ bwant) hwant
      pure (o', want)
    -- degenerate case, like `handle x -> 10 in ...`
    -- todo: reviewme - I think just generate a type error in this case
    -- Currently assuming no effects are handled.
    Type.Arrow' (i@(Type.Var' (TypeVar.Existential _ v@(lookupSolved ctx -> Nothing)))) o -> do
      r <- extendExistential v
      let rt = existentialp (loc i) r
          e0 =
            Type.apps
              (Type.ref (loc i) Type.effectRef)
              [(loc i, Type.effects (loc i) []), (loc i, rt)]
      subtype i e0
      o <- applyM o
      let (oes, o') = Type.stripEffect o
      want <- checkWanted Nothing (fmap (Just h,) oes) body rt
      pure (o', want)
    -- another degenerate case, handler has completely unknown type
    v0@(Type.Var' (TypeVar.Existential _ _)) -> do
      r <- extendExistential Var.inferInput
      e <- extendExistential Var.inferAbility
      o <- extendExistential Var.inferOutput
      let lo = loc v0
          rt = existentialp lo r
          ot = existentialp lo o
          et = existentialp lo e
          eff =
            Type.apps
              (Type.ref lo Type.effectRef)
              [(lo, Type.effects lo [et]), (lo, rt)]
          hndt = Type.arrow lo eff ot
      subtype hndt v0
      ot <- applyM ot
      let (oes, ot') = Type.stripEffect ot
      want <- checkWanted Nothing (fmap (Just h,) oes) body rt
      pure (ot', want)
    _ -> failWith $ HandlerOfUnexpectedType (loc h) ht
synthesizeWanted (Term.Ann' e t) = checkScoped e t
synthesizeWanted tm@(Term.Apps' f args) = do
  -- ->EEEEE
  (ft, fwant) <- synthesize f
  ctx <- getContext
  (vs, ft) <- ungeneralize' ft
  (at, awant) <-
    scope (InFunctionCall vs f ft args) $
      synthesizeApps tm (apply ctx ft) args
  (at,) <$> coalesceWanted awant fwant

-- From here down, the term location is used in the result, so it is
-- more convenient to use pattern guards.
synthesizeWanted e
  -- literals
  | Term.Float' _ <- e = pure (Type.float l, []) -- 1I=>
  | Term.Int' _ <- e = pure (Type.int l, []) -- 1I=>
  | Term.Nat' _ <- e = pure (Type.nat l, []) -- 1I=>
  | Term.Boolean' _ <- e = pure (Type.boolean l, [])
  | Term.Text' _ <- e = pure (Type.text l, [])
  | Term.Char' _ <- e = pure (Type.char l, [])
  | Term.TermLink' _ <- e = pure (Type.termLink l, [])
  | Term.TypeLink' _ <- e = pure (Type.typeLink l, [])
  | Term.Blank' blank <- e = do
      let freshType = case blank of
            B.Recorded (B.MissingResultPlaceholder _) -> Var.missingResult
            _ -> Var.blank
      v <- freshenVar freshType
      appendContext [Var (TypeVar.Existential blank v)]
      pure (existential' l blank v, [])
  | Term.Record' fields <- e = scope (InRecordLiteral (ABT.annotation e)) $ do
      -- Record literals have an exact field set.
      let fb = Type.NoExtraFields
      (fieldTypes, wantedSets) <-
        fields
          & Map.traverseWithKey
            ( \fieldName v -> do
                scope (InRecordField (ABT.annotation v) fieldName) $ do
                  (t, w) <- synthesize v
                  -- A field's inferred type is a monotype: a polymorphic
                  -- field type comes only from a signature, by checking
                  -- (the record case of 'checkWanted'). Some terms
                  -- synthesize to a type with a leading forall (an empty
                  -- list literal, a constructor, an annotation), which
                  -- would otherwise become a polymorphic field.
                  t <- ungeneralize t
                  pure (t, [w])
            )
          <&> Align.unzip
      -- Unify ability wants for the whole record
      wanteds <- foldM coalesceWanted [] (fold wantedSets)
      pure (Type.record l fb fieldTypes, wanteds)
  | Term.RecordSetBlock' _ _ _ <- e =
      -- A record-set block is sugar for a match over a chain of `RecordSet`s; it
      -- has no typing rules of its own.
      synthesize (Term.expandRecordSetBlock e)
  | Term.RecordSet' fieldName record newValue <- e = scope (InRecordLiteral (ABT.annotation e)) $ do
      -- These are created before the record is synthesized on purpose: the
      -- record's type may still be an unbound variable, whose solution is
      -- written in place in the context, and a solution can only mention
      -- variables bound before it.
      fieldV <- extendExistential Var.inferRecordFieldType
      rowV <- extendExistential Var.inferRecordRowType
      -- The record must already have the field; an update changes only that
      -- field's type, so a missing field is an error rather than an extension.
      (recordType, wRecord) <- synthesize record
      let wanted =
            Type.record
              l
              (Type.HasExtraFields (existentialp l rowV))
              (Map.singleton fieldName (existentialp l fieldV))
      subtype recordType wanted
      -- Solving the constraint above fills the row in with the record's other
      -- fields, so the result is the same record with one field replaced.
      rowType <- applyM (existentialp l rowV)
      -- a monotype, as for a record literal's fields
      (newFieldType, wValue) <- synthesize newValue
      newFieldType <- ungeneralize newFieldType
      let result =
            Type.normalize $
              Type.record
                l
                (Type.HasExtraFields rowType)
                (Map.singleton fieldName newFieldType)
      (result,) <$> coalesceWanted wValue wRecord
  | Term.List' v <- e = do
      ft <- vectorConstructorOfArity l (Foldable.length v)
      case Foldable.toList v of
        [] -> pure (ft, [])
        v1 : _ ->
          scope (InVectorApp (ABT.annotation v1)) $
            synthesizeApps e ft v

  -- ->I=> (Full Damas Milner rule)
  -- \| Term.Lam' body <- e = do
  | (ABT.Tm' (Term.Lam (ABT.Abs' boundVarAnn body))) <- e = do
      -- arya: are there more meaningful locations we could put into and
      -- pull out of the abschain?)
      [arg, i, e, o] <-
        sequence
          [ ABT.freshen body freshenVar,
            freshenVar (ABT.variable body),
            freshenVar Var.inferAbility,
            freshenVar Var.inferOutput
          ]
      let it = existential' l B.Blank i
          ot = existential' l B.Blank o
          et = existential' l B.Blank e
      appendContext $
        [existential i, existential e, existential o, Ann arg boundVarAnn it]

      when (Var.typeOf i == Var.Delay) $ do
        -- '(1 + 1) turns into a lambda with an arg variable of type Var.Delay
        -- here's where the typechecker assumes this must be of type 'thunkArgType'
        subtype it (DDB.thunkArgType l)
      body' <- pure $ ABT.bindInheritAnnotation body (Term.var () arg)
      -- A lambda body opens a fresh lexical given scope. The body
      -- cannot currently introduce its own givens (no @given@ binder
      -- is available in expression position), but threading the env
      -- here keeps the shape uniform with let / letrec / match arms.
      withLexicalGivens $
        if Term.isLam body'
          then checkWithAbilities Nothing [] body' ot
          else checkWithAbilities Nothing [et] body' ot
      ctx <- getContext
      let t = apply ctx $ Type.arrow l it (Type.effect l [et] ot)

      pure (t, [])
  | Term.If' cond t f <- e = do
      cwant <- scope InIfCond $ check cond (Type.boolean l)
      (ty, bwant) <-
        scope (InIfBody $ ABT.annotation t) $
          synthesizeApps e (Type.iff2 l) [t, f]
      (ty,) <$> coalesceWanted bwant cwant
  | Term.And' a b <- e =
      scope InAndApp $ synthesizeApps e (Type.andor' l) [a, b]
  | Term.Or' a b <- e =
      scope InOrApp $ synthesizeApps e (Type.andor' l) [a, b]
  | Term.Match' scrutinee cases <- e = do
      (scrutineeType, swant) <- synthesize scrutinee
      outputTypev <- freshenVar (Var.named "match-output")
      let outputType = existential' l B.Blank outputTypev
      appendContext [existential outputTypev]
      cwant <-
        scope (InMatch (ABT.annotation outputType)) $
          checkCases scrutineeType outputType cases
      want <- coalesceWanted cwant swant
      ctx <- getContext
      let matchType = apply ctx outputType
      getPatternMatchCoverageCheckAndKindInferenceSwitch >>= \case
        PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled -> ensurePatternCoverage e matchType scrutinee scrutineeType cases
        PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled -> pure ()
      pure $ (matchType, want)
  where
    l = loc e
synthesizeWanted _e = compilerCrash PatternMatchFailure

-- | Synthesizes a type for a local binding, for use in synthesizing
-- or checking `Let1` expressions. There is a bit of wrapping around
-- the call to `synthesize` to attempt to generalize certain
-- definitions.
--
-- We want to generalize self-contained definitions when possible, so
-- that things like:
--
--   id x = x
--   id ()
--   id "hello"
--
-- will work. However, note that just checking that the definition is
-- self contained is insufficient, because:
--
--   r = IO.ref '(bug "whatever")
--
-- is self-contained (in the free variable sense), but would yield a
-- polymorphic reference. So, I think it is also necessary to check
-- that the binding has no wanted abilities. This automatically covers
-- the local function definitions we want.
--
-- ---
--
-- The current strategy for generalization is a bit sophisticated as
-- well. We want to generalize local definitions when possible.
-- However, when doing type directed name resolution, we _don't_ want
-- to generalize over variables that will help us figure out which
-- selection to make.
--
-- So, when we _do_ generalize, we first partition the discarded
-- context into the portion that is involved in TDNR solutions, and
-- the portion that isn't. We generalize the variables that aren't
-- involved in TDNR, and re-push the variables that are, so that they
-- can be refined later. This is a bit unusual for the algorithm we
-- use, but it seems like it should be safe.
synthesizeBinding ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Bool ->
  Term v loc ->
  M v loc (Type v loc, Wanted v loc)
synthesizeBinding top binding = do
  markThenCallWithRetract Var.inferOther \retract -> adjustNotes do
    (tb, wb) <- synthesize binding
    if not (null wb)
      then fmap (\t -> ((t, wb), id)) (applyM tb)
      else
        if top
          then do
            ctx <- retract
            vars <- getVariances
            pure ((generalizeExistentials ctx vars tb, []), substituteSolved ctx)
          else do
            ctx <- retract
            -- Note: this is conservative about what we avoid
            -- generalizing. Right now only TDNR causes variables to be
            -- retained. It might be possible to make this happen for any
            -- `Recorded` to do more inference for unknown variable errors
            -- (or whatever the other cases are for), at the expense of
            -- less generalization in the process of reporting those.
            let retain (B.Recorded B.Resolve {}) = True
                retain B.Retain = True
                retain _ = False

                keep = foldl' k Set.empty ctx
                k s (Existential b v)
                  | retain b = Set.insert v s
                k s (Solved b _ (Type.getPolytype -> sa))
                  | retain b = Set.union vs s
                  where
                    vs = freeExistentials (Ctx.applySegment ctx sa)
                k s _ = s

                freeExistentials =
                  Set.map TypeVar.underlying . Set.filter p . ABT.freeVars
                  where
                    p (TypeVar.Existential {}) = True
                    p _ = False

                p (Existential _ v)
                  | v `Set.member` keep =
                      Left . Var $ TypeVar.Existential B.Retain v
                p e = Right e
                (repush, discard) = partitionEithers (map p ctx)
            extendsContext repush
            markRetained keep
            vars <- getVariances
            let tf = generalizeExistentials discard vars (Ctx.applySegment ctx tb)
            pure ((tf, []), substituteSolved ctx)

getDataConstructorsAtType :: forall v loc. (Ord loc, Var v) => Type v loc -> M v loc (EnumeratedConstructors (TypeVar v loc) v loc)
getDataConstructorsAtType t0 = do
  dataConstructors <- getDataConstructors t0
  case t0 of
    Type.Request' ets _res ->
      let effectMap :: Map Reference (Type v loc)
          effectMap =
            Map.fromList
              . mapMaybe
                ( \e -> case e of
                    Type.Apps' (Type.Ref' r@Reference.DerivedId {}) _targs -> Just (r, e)
                    Type.Ref' r@Reference.DerivedId {} -> Just (r, e)
                    _ -> Nothing
                )
              $ ets
       in case dataConstructors of
            -- An ability is a GADT: operations can pin its index differently
            -- (e.g. `emitNat : Nat ->{Eff Nat} ()`). For a concrete scrutinee
            -- index, an operation whose effect can't unify with it is impossible
            -- here and is dropped, exactly as a data GADT drops impossible
            -- constructors. For an abstract index every operation stays possible.
            AbilityType resultType m ->
              AbilityType resultType
                <$> Map.traverseMaybeWithKey
                  ( \cr (v, t) -> case Map.lookup (view reference_ cr) effectMap of
                      Nothing -> pure (Just (v, t))
                      Just scrutAbility -> do
                        t' <- ungeneralize t
                        case t' of
                          Type.EffectfulArrows' _ xs
                            | (Just [e], _) <- last xs ->
                                if abilityPinsIndex scrutAbility
                                  then (equate scrutAbility e *> (Just . (v,) <$> applyM t')) `orElse` pure Nothing
                                  else pure (Just (v, t'))
                          _ -> pure (Just (v, t))
                  )
                  m
            other -> traverseConstructorTypes (\_ _ t -> fixType t) other
    -- For a GADT, a constructor whose result type is incompatible with the
    -- scrutinee is impossible here, so it is dropped from the enumerated set:
    -- coverage then neither requires it nor (since the typechecker has already
    -- rejected matching it) ever sees it. For an ordinary ADT nothing is
    -- dropped and behavior is unchanged.
    --
    -- This index-aware narrowing only applies when the scrutinee is /principal/
    -- (no unsolved existentials). For a non-principal scrutinee we mustn't use
    -- the index to rule constructors out (the DK indexed-types paper), so all
    -- constructors stay possible and must be covered.
    _ -> case dataConstructors of
      -- Non-principal GADT scrutinee: keep every constructor, with general
      -- argument types and without pinning the scrutinee's type. Ordinary types
      -- (no index-pinning constructors) keep the original behavior, which nested
      -- coverage relies on.
      ConstructorType cs
        | hasUnsolvedExistentials t0 && any (\(_, _, t) -> gadtConstructorPinsIndex t) cs ->
            ConstructorType <$> for cs \(v, cr, t) -> (v,cr,) <$> ungeneralize t
        | otherwise ->
            ConstructorType . catMaybes
              <$> for cs \(v, cr, t) -> fmap (v,cr,) <$> specialize t
      _ -> traverseConstructorTypes (\_ _ t -> fixType t) dataConstructors
  where
    -- Specialize a constructor's type to the scrutinee. First try unifying the
    -- scrutinee directly with the constructor's result type (this always works
    -- for ordinary ADTs and for GADT constructors whose index already matches).
    -- If that fails, retry with the scrutinee's rigid index variables opened to
    -- existentials, so a constructor that /could/ apply when the index is still
    -- abstract — e.g. matching @NatLit : Expr Nat@ against scrutinee @Expr a@ —
    -- is kept and specialized. If even that fails the constructor's index
    -- clashes with the scrutinee's, so it is impossible here and dropped.
    specialize :: Type v loc -> M v loc (Maybe (Type v loc))
    specialize t =
      (Just <$> fixType t)
        `orElse` ((Just <$> fixTypeOpen t) `orElse` pure Nothing)
    fixType t = do
      t <- ungeneralize t
      subtype t0 (resultTypeOf t)
      applyM t
    fixTypeOpen t = do
      t <- ungeneralize t
      t0' <- existentializeUniversals t0
      subtype t0' (resultTypeOf t)
      applyM t
    -- Replace each rigid (universal) variable of the scrutinee type with a fresh
    -- existential so it can unify against a more specific constructor index.
    existentializeUniversals :: Type v loc -> M v loc (Type v loc)
    existentializeUniversals ty = do
      subs <- for [u | TypeVar.Universal u <- Set.toList (Type.freeVars ty)] \u -> do
        e <- extendExistential u
        pure (TypeVar.Universal u, existentialp (ABT.annotation ty) e)
      pure (ABT.substsInheritAnnotation subs ty)

data PmcState vt v loc = PmcState
  { variables :: !(Set v),
    constructorCache :: !(Map (Type v loc) (EnumeratedConstructors vt v loc))
  }

instance (Ord loc, Var v) => Pmc (TypeVar v loc) v loc (StateT (PmcState (TypeVar v loc) v loc) (M v loc)) where
  getPrettyPrintEnv = lift getPrettyPrintEnv
  getConstructors typ = do
    st@PmcState {constructorCache} <- get
    let f = \case
          Nothing -> Compose $ (\t -> (t, Just t)) <$> lift (getDataConstructorsAtType typ)
          Just t -> Compose $ pure (t, Just t)
    (result, newCache) <- getCompose (Map.alterF f typ constructorCache)
    put st {constructorCache = newCache}
    pure result
  getConstructorVarTypes t cref = do
    Pmc.getConstructors t >>= \case
      AbilityType _ m -> case Map.lookup cref m of
        Just (_, conArgs) -> pure (extractArgs conArgs)
        -- The operation was filtered out as impossible for this scrutinee's
        -- ability index, yet it's explicitly matched (a dead handler branch);
        -- its argument types still come from its declared type.
        Nothing -> extractArgs <$> lift (ungeneralize =<< getEffectConstructorType cref)
      -- Look up by constructor reference rather than by position: the
      -- enumerated list may have been filtered (GADTs), so list index no longer
      -- corresponds to constructor id.
      ConstructorType cs -> case find (\(_, cr', _) -> cr' == cref) cs of
        Just (_, _, conArgs) -> pure (extractArgs conArgs)
        -- The constructor isn't in the enumerated set because it was filtered out
        -- as impossible for this scrutinee's index, yet it's explicitly matched
        -- (a dead GADT branch). Its argument types still come from its declared
        -- type, so coverage can desugar the (unreachable) pattern.
        Nothing -> extractArgs <$> lift (ungeneralize =<< getDataConstructorType cref)
      BooleanType -> pure []
      OtherType -> pure []
      SequenceType {} -> pure []
      -- Records have no `ConstructorReference`, so this is never reached for
      -- them; `withConstructors` gets the field types from `RecordType`.
      RecordType {} -> pure []
    where
      extractArgs (Type.Arrows' xs) = init xs
      extractArgs _ = []

  -- Implemented via 'gadtRefinements', the same logic the typechecker uses for
  -- branch refinement. Only index-pinning constructors carry an equation;
  -- short-circuiting the rest avoids allocating fresh variables (which would
  -- perturb gensym numbering elsewhere).
  getConstructorIndexRefinements t cref = lift do
    ctorTy <- getDataConstructorType cref
    if gadtConstructorPinsIndex ctorTy
      then do
        ctorTy' <- ungeneralize ctorTy
        t' <- applyM t
        result <- applyM (resultTypeOf ctorTy')
        pure [(TypeVar.Universal v, ty) | Refined v ty <- gadtRefinements t' result]
      else pure []
  fresh = do
    st@PmcState {variables} <- get
    let v = Var.freshIn variables (Var.typed Var.Pattern)
    put (st {variables = Set.insert v variables})
    pure v

ensurePatternCoverage ::
  forall v loc.
  (Ord loc, Var v) =>
  Term v loc ->
  Type v loc ->
  Term v loc ->
  Type v loc ->
  [Term.MatchCase loc (Term v loc)] ->
  MT v loc (Result v loc) ()
ensurePatternCoverage theMatch _theMatchType _scrutinee scrutineeType cases = do
  let matchLoc = ABT.annotation theMatch
  scrutineeType <- applyM scrutineeType
  let pmcState :: PmcState (TypeVar v loc) v loc =
        PmcState
          { variables = ABT.freeVars theMatch,
            constructorCache = mempty
          }
  (redundant, _inaccessible, uncovered) <- flip evalStateT pmcState do
    checkMatch scrutineeType cases
  let checkUncovered = maybe (pure ()) (failWith . UncoveredPatterns matchLoc) $ Nel.nonEmpty uncovered
      checkRedundant = foldr ((*>) . failWith . RedundantPattern) (pure ()) redundant
  checkUncovered *> checkRedundant

checkCases ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Type v loc ->
  Type v loc ->
  [Term.MatchCase loc (Term v loc)] ->
  M v loc (Wanted v loc)
checkCases _ _ [] = pure []
checkCases scrutType outType cases = do
  mes <- requestType (cases <&> \(Term.MatchCase p _ _) -> p)
  for_ mes $ \es -> do
    -- An ability is a GADT: an indexed operation (e.g. `emitNat : Nat ->{Eff Nat}
    -- ()`) pins the ability's index, and different operations of one ability can
    -- pin it differently, handled in different branches. The up-front "scrutinee
    -- provides every operation's effect" check must not require all those indices
    -- at once (contradictory), so we drop each pinned index to a fresh existential
    -- and recover the precise index per branch (DK `elimeq`, in @EffectBind@).
    es' <- traverse generalizeAbilityIndex es
    applyM scrutType >>= \sty -> ensureReqEffects sty es'
  scrutType' <- applyM =<< ungeneralize scrutType
  coalesceWanteds =<< traverse (checkCase scrutType' outType) cases

-- Checks a scrutinee type against a list of effects from e.g. a list of cases
-- from a handler.
--
-- This opportunistically destructures the scrutinee type if it is of the form
-- `Request es r` in an effort to avoid introducing ability unification
-- variables that will be more difficult to infer. In such cases, we just run an
-- ability check directly against `es`. This works better, for instance, where a
-- signature has been given for the handler, and es = {A,B,g}, for a universal
-- g. In such a situation, we have no good way of solving via the general check
-- for {A,B,e} < {A,B,g} with a fresh `e` existential, but the `e` is actually
-- useless in this scenario.
ensureReqEffects :: (Var v) => (Ord loc) => Type v loc -> [Type v loc] -> M v loc ()
ensureReqEffects (Type.Apps' (Type.Ref' req) [hes, _]) res
  | req == Type.effectRef = expandAbilities [hes] >>= \hes -> abilityCheck' hes res
ensureReqEffects sty res = do
  v <- freshenVar Var.inferPatternPureV
  g <- freshenVar Var.inferAbility
  let lo = loc sty
      vt = existentialp lo v
      gt = existentialp lo g
      es' = gt : res
  appendContext [existential g, existential v]
  subtype (Type.effectV lo (lo, Type.effects lo es') (lo, vt)) sty

getEffect ::
  (Var v) => (Ord loc) => ConstructorReference -> M v loc (Type v loc)
getEffect ref = do
  ect <- getEffectConstructorType ref
  uect <- ungeneralize ect
  let final (Type.Arrow' _ o) = final o
      final t = t
  case final uect of
    Type.Effect'' [et] _ -> pure et
    t@(Type.Effect'' _ _) ->
      compilerCrash $ EffectConstructorHadMultipleEffects t

requestType ::
  (Var v) => (Ord loc) => [Pattern loc] -> M v loc (Maybe [Type v loc])
requestType ps =
  traverse (traverse getEffect . nubOrdOn (view reference_)) $
    Foldable.foldlM (\acc p -> (++ acc) <$> single p) [] ps
  where
    single (Pattern.As _ p) = single p
    single Pattern.EffectPure {} = Just []
    single (Pattern.EffectBind _ ref _ _) = Just [ref]
    single _ = Nothing

checkCase ::
  forall v loc.
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  Type v loc ->
  Type v loc ->
  Term.MatchCase loc (Term v loc) ->
  M v loc (Wanted v loc)
checkCase scrutineeType outputType (Term.MatchCase pat guard rhs) = do
  scrutineeType <- applyM scrutineeType
  outputType <- applyM outputType
  -- Each match arm opens its own lexical scope for givens.
  -- Pattern-introduced bindings are not themselves givens (@given@ is
  -- reserved to top-level decls and let-blocks), but a future arm-body
  -- @let given@ must not leak across arms.
  markThenRetractWanted Var.inferOther . withLexicalGivens $ do
    let peel t = case t of
          ABT.AbsN' vars bod -> (vars, bod)
        (rhsvs, rhsbod) = peel rhs
        mayGuard = snd . peel <$> guard
    (substs, remains) <- runStateT (checkPattern scrutineeType pat) rhsvs
    unless (null remains) $ compilerCrash (MalformedPattern pat)
    -- If matching this pattern made the context inconsistent, the branch is
    -- unreachable (its index equalities are contradictory). Per the DK
    -- indexed-types paper (`⊥`) it is vacuously well-typed, so we don't check the
    -- guard or body and it demands no abilities.
    dead <- Ctx.inconsistent <$> getContext
    if dead
      then pure []
      else do
        let subst = ABT.substsInheritAnnotation (second (Term.var ()) <$> substs)
            rhs' = subst rhsbod
            guard' = subst <$> mayGuard
        gwant <- for guard' $ \g ->
          scope InMatchGuard $
            checkWantedScoped False [] g (Type.boolean (loc g))
        outputType <- applyM outputType
        scope InMatchBody $
          checkWantedScoped False (fromMaybe [] gwant) rhs' outputType

-- For example:
--   match scrute with
--     (x, [42,y,Foo z]) -> blah x y z
--
-- scrutineeType will just be the type of `scrute`
-- The starting state will be the variables [x,y,z] (extracted from the Abs-chain on the RHS of the ->)
-- The output (assuming no type errors) is [(x,x'), (y,y'), (z,z')]
-- where x', y', z' are freshened versions of x, y, z. These will be substituted
-- into `blah x y z` to produce `blah x' y' z'` before typechecking it.

-- | Whether a type could still turn out to be a record: either it already is
-- one, or it isn't yet determined. Used to decide whether a record pattern is
-- definitely being matched against something that isn't a record, which
-- deserves a better error than a generic type mismatch.
couldBeRecord :: (Var v) => Type v loc -> Bool
couldBeRecord = \case
  Type.Record' {} -> True
  Type.Var' _ -> True
  Type.Forall' _ -> True
  Type.Ann' t _ -> couldBeRecord t
  Type.Effect1' _ t -> couldBeRecord t
  _ -> False

checkPattern ::
  (Var v, Ord loc) =>
  Type v loc ->
  Pattern loc ->
  StateT [v] (M v loc) [(v, v)]
checkPattern tx ty | (debugEnabled || debugPatternsEnabled) && traceShow ("checkPattern" :: String, tx, ty) False = undefined
checkPattern scrutineeType p =
  case p of
    Pattern.RecordLiteral recordLoc fieldPatterns -> do
      -- The scrutinee may already be solved to a concrete type by an
      -- enclosing pattern or an annotation, so look through solutions before
      -- inspecting it.
      scrutineeType <- lift $ Type.stripIntroOuters <$> applyM scrutineeType
      -- Create unification variables for each field in the pattern
      inferredFieldTypes <- lift $ for fieldPatterns \pat -> do
        fieldTypeV <- freshenVar Var.inferOther
        let vt = existentialp (Pattern.loc pat) fieldTypeV
        appendContext [existential fieldTypeV]
        pure vt
      -- The scrutinee's type may be a record whose row is still an unsolved
      -- variable. Such a record can *grow* to include a field the pattern needs
      -- but doesn't have yet, which is how `r -> (r@a, r@b)` learns that the
      -- argument has both `a` and `b`: the first projection learns about `a` and
      -- leaves the row a variable, and the second adds `b` to that row.
      --
      -- The scrutinee type was applied to the context above, so this only fires
      -- for fields that really aren't there yet: a field already present would
      -- mean the row variable is already solved, and re-solving it would be both
      -- pointless and a way to loop.
      case scrutineeType of
        Type.Record' (Type.HasExtraFields (Type.Var' (TypeVar.Existential b v))) typeFields
          -- A signature-introduced row stands for fields the body may not
          -- depend on, so the pattern can't grow it; it falls through to the
          -- missing-field error below.
          | not (isOpenedRow v) -> do
              let missing = Map.difference inferredFieldTypes typeFields
              unless (Map.null missing) $ do
                rowV <- lift $ extendExistential Var.inferRecordRowType
                let grown =
                      Type.record
                        recordLoc
                        (Type.HasExtraFields (existentialp recordLoc rowV))
                        missing
                lift $ instantiateL b v (Type.normalize grown)
        _ -> pure ()
      -- The growth above may have changed the scrutinee's type, so re-apply
      -- before inspecting it. If we already know what we're matching, we can
      -- produce a much better error than the `subtype` check below would.
      scrutineeType <- lift $ Type.stripIntroOuters <$> applyM scrutineeType
      case scrutineeType of
        Type.Record' _fb typeFields ->
          -- Matching a field the record doesn't have. A row that could grow was
          -- grown above, so getting here means it genuinely can't: the record is
          -- closed, or its row is rigid (a `forall` row or a signature-opened
          -- row; see `isOpenedRow`).
          for_ (Map.toList (Map.difference fieldPatterns typeFields)) \(fieldName, fieldPat) ->
            lift . failWith $ PatternMatchedMissingField fieldName fieldPat scrutineeType
        _
          | couldBeRecord scrutineeType -> pure ()
          | otherwise -> lift . failWith $ RecordPatternMatchOnNonRecordType p scrutineeType
      -- Record patterns allow extra unmatched fields, and the scrutinee's type
      -- may not be known yet, so give the pattern a named row variable: that way
      -- instantiating an unknown scrutinee solves it to `{ field: v | row }` with
      -- `row` still solvable, rather than sealing it with `...`.
      rowV <- lift $ freshenVar Var.inferRecordFieldType
      lift $ appendContext [existential rowV]
      let fb = Type.HasExtraFields (existentialp recordLoc rowV)
      -- Build the type of the pattern, filled with those unification variables
      let patternRecordType = Type.record recordLoc fb inferredFieldTypes
      lift $ subtype scrutineeType patternRecordType
      -- Solving the subtype constraint above may have solved some of the field
      -- variables; the recursive calls need the solutions, since `subtype`
      -- doesn't apply the context to its arguments itself.
      inferredFieldTypes <- lift $ traverse applyM inferredFieldTypes
      -- Check each field pattern against the variable for that field. The two
      -- maps have the same key set by construction, so this is a zip.
      vs <-
        Map.intersectionWith (,) inferredFieldTypes fieldPatterns
          & traverse (\(fieldTyp, fieldPat) -> checkPattern fieldTyp fieldPat)
      pure $ fold vs
    Pattern.Unbound _ -> pure []
    Pattern.Var loc -> do
      v <- getAdvance p
      v' <- lift $ freshenVar v
      lift . appendContext $ [Ann v' loc scrutineeType]
      pure [(v, v')]
    -- Ex: [42, y, Foo z]
    Pattern.SequenceLiteral loc ps -> do
      vt <- lift $ do
        v <- freshenVar Var.inferOther
        let vt = existentialp loc v
        appendContext [existential v]
        -- ['a] <: scrutineeType, where 'a is fresh existential
        subtype scrutineeType (Type.app loc (Type.list loc) vt)
        applyM vt
      join <$> traverse (checkPattern vt) ps
    Pattern.SequenceOp loc l op r -> do
      let (locL, locR) = (Pattern.loc l, Pattern.loc r)
      vt <- lift $ do
        v <- freshenVar Var.inferOther
        let vt = existentialp loc v
        appendContext [existential v]
        -- todo: `Type.list loc` is super-probably wrong;
        -- I'm thinking it should be Ann.Intrinsic, but we don't
        -- have access to that here.
        subtype scrutineeType (Type.app loc (Type.list loc) vt)
        applyM vt
      case op of
        Pattern.Cons -> do
          lvs <- checkPattern vt l
          -- todo: same `Type.list loc` thing
          rvs <- checkPattern (Type.app locR (Type.list locR) vt) r
          pure $ lvs ++ rvs
        Pattern.Snoc -> do
          -- todo: same `Type.list loc` thing
          lvs <- checkPattern (Type.app locL (Type.list locL) vt) l
          rvs <- checkPattern vt r
          pure $ lvs ++ rvs
        Pattern.Concat ->
          case (l, r) of
            (p, _) | isConstLen p -> f
            (_, p) | isConstLen p -> f
            (_, _) ->
              lift . failWith $
                ConcatPatternWithoutConstantLength loc (Type.app loc (Type.list loc) vt)
          where
            f = liftA2 (++) (g locL l) (g locR r)
            -- todo: same `Type.list loc` thing
            g l p = checkPattern (Type.app l (Type.list l) vt) p

            -- Only pertains to sequences, returns False if not a sequence
            isConstLen :: Pattern loc -> Bool
            isConstLen p = case p of
              Pattern.SequenceLiteral _ _ -> True
              Pattern.SequenceOp _ l op r -> case op of
                Pattern.Snoc -> isConstLen l
                Pattern.Cons -> isConstLen r
                Pattern.Concat -> isConstLen l && isConstLen r
              Pattern.As _ p -> isConstLen p
              _ -> False
    -- TODO: provide a scope here for giving a good error message
    Pattern.Boolean loc _ ->
      lift $ subtype scrutineeType (Type.boolean loc) $> mempty
    Pattern.Int loc _ ->
      lift $ subtype scrutineeType (Type.int loc) $> mempty
    Pattern.Nat loc _ ->
      lift $ subtype scrutineeType (Type.nat loc) $> mempty
    Pattern.Float loc _ ->
      lift $ subtype scrutineeType (Type.float loc) $> mempty
    Pattern.Text loc _ ->
      lift $ subtype scrutineeType (Type.text loc) $> mempty
    Pattern.Char loc _ ->
      lift $ subtype scrutineeType (Type.char loc) $> mempty
    Pattern.Bytes loc _ ->
      lift $ subtype scrutineeType (Type.bytes loc) $> mempty
    Pattern.Constructor loc ref args -> do
      dct <- lift $ getDataConstructorType ref
      udct <- lift $ skolemize forcedData dct
      unless (Type.arity udct == length args)
        . lift
        . failWith
        $ PatternArityMismatch loc dct (length args)
      let step (Type.Arrow' i o, vso) pat =
            (\vso' -> (o, vso ++ vso')) <$> checkPattern i pat
          step _ _ =
            lift . failWith $ PatternArityMismatch loc dct (length args)
      (overall, vs) <- foldM step (udct, []) args
      lift $ do
        st0 <- applyM scrutineeType
        overall0 <- applyM overall
        -- Principality (DK indexed-types paper): a GADT match refines the
        -- scrutinee's type index only when the scrutinee's type is *principal* —
        -- it has no unsolved existential variables. Otherwise we must not let
        -- the pattern's shape drive type inference.
        if gadtConstructorPinsIndex dct && hasUnsolvedExistentials st0
          then do
            -- Non-principal scrutinee, index-pinning constructor: /drop/ the
            -- index equation (DK indexed-types paper: non-principal match) rather than pin
            -- the scrutinee's type from the pattern. We unify against a copy of
            -- the constructor's result whose index is fresh existentials, so the
            -- match still binds the constructor's fields and typechecks, but
            -- introduces no refinement. A branch that genuinely needs the
            -- refinement then fails on its own (the branches disagree), which is
            -- the signal that the scrutinee needs a type annotation.
            overallGen <- generalizeIndex overall0
            subtype st0 overallGen
          else
            if gadtConstructorPinsIndex dct
              then do
                -- Principal, index-pinning constructor: incorporate the index
                -- equation (DK `elimeq`). A contradictory equation makes the
                -- branch dead (`⊥`); `checkCase` then types its body vacuously. A
                -- consistent one yields branch-local 'Refined' equations (applied
                -- after the enclosing `checkCase` marker, dropped on retract).
                -- The equation comes from the /declared/ index, so a field-type
                -- error in `subtype` below is reported rather than mistaken for a
                -- dead branch.
                idxResult <- resultTypeOf <$> ungeneralize dct
                case gadtIndexEquation st0 idxResult of
                  Nothing -> markInconsistent
                  Just refs -> do
                    appendContext refs
                    st <- applyM scrutineeType
                    ov <- applyM overall
                    subtype st ov
              else do
                -- Ordinary (non-pinning) ADT constructor: no index to refine, so
                -- behavior is unchanged.
                st <- applyM scrutineeType
                subtype st overall
      pure vs
    Pattern.As loc p' -> do
      v <- getAdvance p
      v' <- lift $ freshenVar v
      lift . appendContext $ [Ann v' loc scrutineeType]
      ((v, v') :) <$> checkPattern scrutineeType p'
    -- ex: { a } -> a
    -- ex: { (x, 42) } -> a
    Pattern.EffectPure loc p
      -- Avoid creating extra effect variables when the scrutinee is already
      -- known to be a Request.
      --
      -- TODO: this should actually _always_ be the case, because we do a pass
      -- across the entire case statement refining the scrutinee type. The
      -- 'otherwise' still needs to be covered for exhaustivity, however.
      | Type.Apps' (Type.Ref' req) [_, r] <- scrutineeType,
        req == Type.effectRef ->
          checkPattern r p
      | otherwise -> do
          vt <- lift $ do
            v <- freshenVar Var.inferPatternPureV
            e <- freshenVar Var.inferPatternPureE
            let vt = existentialp loc v
            let et = existentialp loc e
            appendContext [existential v, existential e]
            subtype scrutineeType (Type.effectV loc (loc, et) (loc, vt))
            applyM vt
          checkPattern vt p
    -- ex: { Stream.emit x -> k } -> ...
    Pattern.EffectBind loc ref args k -> do
      -- scrutineeType should be a supertype of `Effect e vt`
      -- for fresh existentials `e` and `vt`
      ect <- lift $ getEffectConstructorType ref
      uect <- lift $ skolemize forcedEffect ect
      unless (Type.arity uect == length args)
        . lift
        . failWith
        . PatternArityMismatch loc ect
        $ length args
      let step (Type.Arrow' i o, vso) pat =
            (\vso' -> (o, vso ++ vso')) <$> checkPattern i pat
          step _ _ =
            lift . failWith $ PatternArityMismatch loc ect (length args)
      (ctorOutputType, vs) <- foldM step (uect, []) args
      st <- lift $ applyM scrutineeType
      case ctorOutputType of
        -- an effect ctor should have exactly 1 effect!
        Type.Effect'' [et] it
          -- expecting scrutineeType to be `Effect et vt`
          | Type.Apps' _ [eff, vt] <- st -> do
              -- An ability is a GADT, so handling an operation gets the same DK
              -- `elimeq` treatment as the data `Constructor` case. The scrutinee
              -- effect is a /row/ (a handler may handle several abilities); we
              -- incorporate the index equation between the operation's declared
              -- effect and the one ability in the row sharing its head, leaving
              -- the rest of the row alone. A contradictory equation marks the
              -- branch dead (`⊥`); an ordinary (non-indexed) ability is skipped
              -- and reduces to plain `abilityCheck'`. The continuation is typed at
              -- the refined ability.
              eff' <- lift do
                eff0 <- applyM eff
                et0 <- applyM et
                when (abilityPinsIndex et0) do
                  opEffect <- getEffect ref
                  case find (\a -> headMatch a opEffect) (Type.flattenEffects eff0) of
                    Nothing -> pure ()
                    Just a -> case gadtIndexEquation a opEffect of
                      Nothing -> markInconsistent
                      Just refs -> appendContext refs
                eff1 <- applyM eff
                et1 <- applyM et
                abilityCheck' [eff1] [et1]
                applyM eff
              it' <- lift $ applyM it
              let kt =
                    Type.arrow
                      (Pattern.loc k)
                      it'
                      (Type.effect (Pattern.loc k) [eff'] vt)
              (vs ++) <$> checkPattern kt k
          | otherwise -> lift . compilerCrash $ PatternMatchFailure
        _ ->
          lift . compilerCrash $
            EffectConstructorHadMultipleEffects
              ctorOutputType
  where
    getAdvance :: Pattern loc -> StateT [v] (M v loc) v
    getAdvance p = do
      vs <- get
      case vs of
        [] -> lift $ compilerCrash (MalformedPattern p)
        (v : vs) -> do
          put vs
          pure v

-- GADT typechecking below follows the DK indexed-types paper: Dunfield &
-- Krishnaswami, "Sound and Complete Bidirectional Typechecking for Higher-Rank
-- Polymorphism and Indexed Types" (arXiv:1601.05106). It's referenced by that
-- short name in the comments here. The correspondence: matching a constructor
-- eliminates an asserting type `A ∧ P`, adding its proposition `P` (a type-index
-- equation) to the branch; a consistent `P` refines ('gadtRefinements' +
-- 'Refined'), an inconsistent `P` makes the branch dead ('markInconsistent'),
-- and the equation is only added when the scrutinee is principal (no unsolved
-- existentials).

-- | Given a scrutinee type and a constructor's result type (in that order),
-- find the equalities a rigid (universal) scrutinee variable must satisfy, as
-- branch-local 'Refined' elements (e.g. `NatLit : Expr Nat` against `Expr a`
-- yields `a ~ Nat`). Used by coverage to read off a constructor's index
-- equation; the typechecker incorporates the equation with the fuller
-- 'gadtIndexEquation', which also handles variable~variable equalities.
--
-- Only /scrutinee-side/ universals are refined: existentials on either side are
-- left to ordinary unification, and an equality whose right-hand side mentions
-- the variable being refined (occurs failure) is skipped. For an ordinary ADT
-- this finds nothing.
gadtRefinements :: forall v loc. (Var v) => Type v loc -> Type v loc -> [Element v loc]
gadtRefinements = go
  where
    go :: Type v loc -> Type v loc -> [Element v loc]
    go s c = case (s, c) of
      (Type.Var' (TypeVar.Universal v), _)
        | not (isExistential c),
          Set.notMember v (Set.map TypeVar.underlying (Type.freeVars c)) ->
            [Refined v c]
      (Type.App' s1 s2, Type.App' c1 c2) -> go s1 c1 ++ go s2 c2
      (Type.Arrow' s1 s2, Type.Arrow' c1 c2) -> go s1 c1 ++ go s2 c2
      (Type.Effect1' s1 s2, Type.Effect1' c1 c2) -> go s1 c1 ++ go s2 c2
      -- Anything else (a head mismatch, or a genuinely higher-order equation
      -- like `f a ~ Nat` where a variable-headed application meets a type it
      -- can't be decomposed against) yields no refinement and is left for
      -- `subtype` to solve or reject.
      _ -> []
    isExistential = \case
      Type.Var' (TypeVar.Existential _ _) -> True
      _ -> False

-- | The result of an arrow chain (the type itself if it is not a function).
resultTypeOf :: Type v loc -> Type v loc
resultTypeOf t = case t of
  Type.Arrows' xs -> last xs
  _ -> t

-- | Incorporate the type-index equation a GADT match imposes — the DK
-- indexed-types paper's equation elimination (`elimeq`). Unifies the scrutinee's
-- index against the constructor's (freshly existentialized) declared result
-- index, treating the constructor's variables as solvable existentials and the
-- scrutinee's rigid variables as refinable. Returns:
--
--   * @Nothing@ — the equation is contradictory (two distinct rigid type
--     constructors are forced equal in an index position), so the branch is
--     unreachable (`⊥`).
--   * @Just refs@ — the branch-local 'Refined' equations to add. These include
--     /variable~variable/ equations (e.g. matching @Refl : Equ a a@ against
--     scrutinee @Equ a b@ yields @b ~ a@), which a purely structural pass can't
--     express because the repeated index variable becomes one shared existential.
--
-- Driving the decision from the declared index keeps it independent of the
-- constructor's field patterns, so a field-type error is reported as such rather
-- than mistaken for a dead branch.
gadtIndexEquation :: forall v loc. (Var v) => Type v loc -> Type v loc -> Maybe [Element v loc]
gadtIndexEquation scrutIndex ctorIndex = go Map.empty [] [(scrutIndex, ctorIndex)]
  where
    go :: Map v (Type v loc) -> [Element v loc] -> [(Type v loc, Type v loc)] -> Maybe [Element v loc]
    go _ refs [] = Just refs
    go esub refs ((a0, b0) : rest) =
      let a = subst esub a0
          b = subst esub b0
       in if a == b
            then go esub refs rest
            else case (a, b) of
              -- Solve a constructor existential to the other side.
              (Type.Var' (TypeVar.Existential _ e), _) -> go (Map.insert e b esub) refs rest
              (_, Type.Var' (TypeVar.Existential _ e)) -> go (Map.insert e a esub) refs rest
              -- Refine a rigid scrutinee variable (occurs check), including to
              -- another rigid variable.
              (Type.Var' (TypeVar.Universal u), _)
                | u `Set.notMember` underlyingVars b -> go esub (Refined u b : refs) rest
              (_, Type.Var' (TypeVar.Universal u))
                | u `Set.notMember` underlyingVars a -> go esub (Refined u a : refs) rest
              -- Decompose structurally.
              (Type.App' a1 a2, Type.App' b1 b2) -> go esub refs ((a1, b1) : (a2, b2) : rest)
              (Type.Arrow' a1 a2, Type.Arrow' b1 b2) -> go esub refs ((a1, b1) : (a2, b2) : rest)
              (Type.Effect1' a1 a2, Type.Effect1' b1 b2) -> go esub refs ((a1, b1) : (a2, b2) : rest)
              -- Distinct rigid structure ⇒ contradiction. Anything we can't
              -- decide (a variable still involved, a higher-order shape) is left
              -- for `subtype`, never treated as ⊥.
              _
                | definitelyDistinctIndex a b -> Nothing
                | otherwise -> go esub refs rest
    subst esub t = case t of
      Type.Var' (TypeVar.Existential _ e) | Just t' <- Map.lookup e esub -> subst esub t'
      _ -> t
    underlyingVars t = Set.map TypeVar.underlying (Type.freeVars t)
    definitelyDistinctIndex a b = case (a, b) of
      (Type.Ref' r1, Type.Ref' r2) -> r1 /= r2
      (Type.App' f1 x1, Type.App' f2 x2) -> definitelyDistinctIndex f1 f2 || definitelyDistinctIndex x1 x2
      (Type.Ref' _, Type.App' _ _) -> True
      (Type.App' _ _, Type.Ref' _) -> True
      _ -> False

-- | Is this a GADT (index-pinning) constructor: one whose /declared/ result
-- type specializes a type index (like @NatLit : Expr Nat@, or a repeated index
-- like @Refl : Equ a a@), rather than applying the data type to fully general,
-- distinct type variables? Ordinary ADT constructors (@Some : a -> Optional a@,
-- @Cons : a -> List a -> List a@) and existential-only constructors
-- (@MkShowable : a -> (a -> Text) -> Showable@) are not pinning. Only a pinning
-- constructor can refine a scrutinee's index, and only when the scrutinee is
-- principal.
--
-- Computed from the constructor's /declared/ type (with its outer @forall@),
-- before skolemization, so that inference solving the constructor's result
-- variables to concrete types can't mislead the test.
gadtConstructorPinsIndex :: (Var v) => Type v loc -> Bool
gadtConstructorPinsIndex ctorType = case result of
  -- The index is "general" (not pinned) when the data type is applied to
  -- distinct type variables — i.e. the constructor is parametric in the index.
  Type.Apps' (Type.Ref' _) args -> not (allDistinctVars args)
  Type.Ref' _ -> False
  _ -> True
  where
    body = case ctorType of
      Type.ForallsNamed' _ b -> b
      _ -> ctorType
    result = resultTypeOf body

-- | Are these type arguments all distinct type variables (a fully general index
-- like @a b@, rather than something pinned like @Nat@)?
allDistinctVars :: (Var v) => [Type v loc] -> Bool
allDistinctVars args =
  let vs = [v | Type.Var' v <- args]
   in length vs == length args && Set.size (Set.fromList vs) == length vs

-- | Does an ability type apply its type constructor to something other than
-- distinct type variables (e.g. @Eff Nat@, not @Eff a@) — i.e. is it a GADT-style
-- /indexed/ ability? The analog of 'gadtConstructorPinsIndex' for abilities.
abilityPinsIndex :: (Var v) => Type v loc -> Bool
abilityPinsIndex et = case et of
  Type.Apps' (Type.Ref' _) args -> not (allDistinctVars args)
  _ -> False

-- | For the up-front handler ability check, replace an index-pinning operation
-- effect's index with fresh existentials (DK indexed-types paper: drop the
-- proposition), so the scrutinee need only provide the ability at /some/ index;
-- the precise index is then refined per branch (see the @EffectBind@ case).
-- Ordinary (non-indexed) operation effects are unchanged.
generalizeAbilityIndex :: (Var v, Ord loc) => Type v loc -> M v loc (Type v loc)
generalizeAbilityIndex et
  | abilityPinsIndex et = generalizeIndex et
  | otherwise = pure et

-- | Replace the type-index arguments of a (data-type-headed) result type with
-- fresh existential variables, discarding any equation the constructor would
-- otherwise impose on the scrutinee's index. Used to "drop the proposition" for
-- a non-principal GADT pattern match.
generalizeIndex :: (Var v, Ord loc) => Type v loc -> M v loc (Type v loc)
generalizeIndex ty = case ty of
  Type.Apps' f@(Type.Ref' _) args -> do
    args' <- for args \a -> do
      e <- extendExistential Var.inferOther
      pure (existentialp (ABT.annotation a) e)
    pure (foldl' (Type.app (ABT.annotation ty)) f args')
  _ -> pure ty

-- | Whether a type still contains unsolved existential variables. A type with
-- none is /principal/ in the sense of the DK indexed-types paper: it is the
-- only type that could have been inferred. (Call on a context-applied type, so
-- that solved existentials have already been substituted away.)
hasUnsolvedExistentials :: (Var v) => Type v loc -> Bool
hasUnsolvedExistentials t = any isExistential (Set.toList (Type.freeVars t))
  where
    isExistential = \case
      TypeVar.Existential {} -> True
      _ -> False

applyM :: (Var v, Ord loc) => Type v loc -> M v loc (Type v loc)
applyM t = (`apply` t) <$> getContext

resetContextAfter :: a -> M v loc a -> M v loc a
resetContextAfter x a = do
  ctx <- getContext
  a <- a `orElse` pure x
  setContext ctx
  pure a

-- | Run an action and discard any info notes it emits. Used to
-- suppress notes from speculative typechecking passes that aren't
-- part of the official typecheck (e.g. the annotation-free second
-- pass in 'annotateLetRecBindings' used purely for redundancy
-- detection). Without this, that pass's 'ConstraintGoal' notes
-- carry incomplete lexical-given snapshots — '=>I' never fires when
-- the user's annotation is ignored, so any constraint goal raised
-- inside such a body lacks the implicit-dictionary binder that the
-- annotated pass registered, and the resolver fails on bogus
-- "missing given" diagnostics that have no surface cause.
discardInfoNotes :: M v loc a -> M v loc a
discardInfoNotes (MT m) =
  MT $ \ppe pmc vars datas effects defs env ->
    clear (m ppe pmc vars datas effects defs env)
  where
    clear (Success _ a) = Success mempty a
    clear (TypeError e _) = TypeError e mempty
    clear (CompilerBug c e _) = CompilerBug c e mempty

type LetRecInfo v loc =
  (v -> M v loc v) -> M v loc ([((loc, v), Term v loc)], Term v loc)

-- | Synthesize and generalize the type of each binding in a let rec.
-- Updates the context so that all bindings are annotated with
-- their type. Also returns the freshened version of `body`.
-- See usage in `synthesize` and `check` for `LetRec'` case.
annotateLetRecBindings ::
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  Term.IsTop -> LetRecInfo v loc -> M v loc (Term v loc)
annotateLetRecBindings isTop letrec =
  -- If this is a top-level letrec, then emit a TopLevelComponent note,
  -- which asks if the user-provided type annotations were needed.
  if isTop
    then do
      -- First, typecheck (using annotateLetRecBindings') the bindings with any
      -- user-provided annotations.
      (body, vts) <- annotateLetRecBindings' isTop letrec True
      -- Then, try typechecking again, but ignoring any user-provided annotations.
      -- This will infer whatever type.  If it altogether fails to typecheck here
      -- then, ...(1)
      --
      -- 'discardInfoNotes' is required: without the user's annotation
      -- '=>I' (the introduction rule for ImplicitArrow) never fires on
      -- a binding like @given f : C => T = body@, so any
      -- 'ConstraintGoal' raised inside @body@ during this pass would
      -- be emitted with an incomplete lexical-given snapshot and
      -- silently poison the resolver. The pass exists solely to
      -- detect whether the user's annotations were redundant; its
      -- side-effect notes are not part of the official typecheck.
      withoutAnnotations <-
        resetContextAfter Nothing . discardInfoNotes $
          Just <$> annotateLetRecBindings' isTop letrec False
      -- convert from typechecker TypeVar back to regular `v` vars
      vars <- getVariances
      let unTypeVar (v, t) = (v, generalizeAndUnTypeVar (closeNegativeRows vars t))
      case withoutAnnotations of
        Just (_, vts') -> do
          r <- and <$> zipWithM isRedundant (fmap snd vts) (fmap snd vts')
          btw $ topLevelComponent ((\(v, b) -> (Var.reset v, b, r)) . unTypeVar <$> vts)
        -- ...(1) we'll assume all the user-provided annotations were needed
        Nothing ->
          btw $
            topLevelComponent ((\(v, b) -> (Var.reset v, b, False)) . unTypeVar <$> vts)
      pure body
    else do
      -- If this isn't a top-level letrec, then we don't have to do anything special
      (body, _vts) <- annotateLetRecBindings' isTop letrec True
      pure body

-- A wrapper type for demuxed binding information in a let. Only used
-- locally.
data Bindings v loc
  = Bindings
  { bnds :: [Term v loc], -- actual bindings
    bndTyps :: [Type v loc], -- types for the bindings
    bndVars :: [v], -- variables the bindings are bound to
    bndVarLocs :: [loc] -- locations of said variables
  }

demuxBindings :: [(Term v loc, Type v loc, v, loc)] -> Bindings v loc
demuxBindings = uncurry4 Bindings . unzip4

-- Calculates the associations between variables and their bindings in
-- a `Bindings`, discarding some of the other information.
namedBindings :: Bindings v loc -> [(v, Term v loc)]
namedBindings bs = bndVars bs `zip` bnds bs

-- Helper function for checking recursive let bindings. This is the
-- part of the check that processes the type of the _bindings_, and
-- returns information that can be used to subsequently check the
-- body.
--
-- To achieve better results, this classifies the bindings into two
-- categories
--
--   1. Bindings given with completely closed types, that need no
--      parts inferred.
--   2. Bindings that need at least some part of the type inferred.
--
-- The first category can be checked _last_, under the presumption
-- that the given types are accurate, because the checking of the
-- second category has no effect on the types in the first category.
-- This allows us to _generalize_ the types in the second category
-- before checking the first category. This is necessary when you have
-- examples like:
--
--   f x = g x
--   g : a -> b
--   g x = f x
--
-- because otherwise the inferred type of `f` will seem too concrete
-- for the checking of `g` to succeed.
--
-- Note however that "closed" can be somewhat deceptive. The type of
-- `g` above is actually not closed, because it is shorthand for the
-- type `a ->{e} b`, where the `e` needs to be inferred. To avoid this
-- defeating the whole approach, it's advisable to be somewhat
-- conservative with making up these inference variables. For instance
--
--   f : a -> b -> c ->{E} d
--   f x y z = ...
--
-- can be immediately completed to `a ->{} b ->{} c ->{E} d` instead
-- of making up variables for the two positions that must be pure.
annotateLetRecBindings' ::
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  -- | Whether the enclosing letrec is at file top level. See the
  -- comment on 'extendLexicalGivenFromBinding' for why top-level
  -- givens must not be added to the lexical pool.
  Bool ->
  LetRecInfo v loc ->
  Bool ->
  M v loc (Term v loc, [(v, Type v loc)])
annotateLetRecBindings' isTop letrec useAnn = do
  (binds, body) <- letrec freshenVar

  ((allbnds, abnds, ubnds), ctx) <-
    markThenRetract Var.inferOther $ do
      binds <- traverse prepare binds
      let (unanns, anns) = partitionEithers binds
          ubnds = demuxBindings unanns
          abnds = demuxBindings anns
          allbnds = demuxBindings $ map (either id id) binds

      -- check un-annotated bindings against their types
      appendContext (varAnns allbnds)

      Foldable.for_ (vbts ubnds) \(v, b, t) -> do
        -- elements of a cycle need to be pure, otherwise order of
        -- effects is unclear and chaos ensues.

        -- ensure actions in blocks have type ()
        when (Var.isAction v) . scope InActionRestriction $
          subtype t (DDB.unitType (ABT.annotation b))
        insideDef v $ checkScopedWith b t []
        -- Emit a 'GivenDecl' info note for bindings whose declared
        -- type begins with one or more 'ImplicitArrow' parameters
        -- (after stripping any leading 'Forall'). Bindings that
        -- landed in 'ubnds' rather than 'abnds' did so because the
        -- type carried free existential variables introduced by
        -- 'addAbilities' / 'existentializeArrows' (which 'prepare'
        -- runs before its closedness check) — that does not change
        -- the structural shape of the leading constraint chain. See
        -- the symmetric emission below in the 'abnds' loop.
        emitGivenDeclNote v b t

      pure (allbnds, abnds, ubnds)

  -- compute generalized types for bindings that needed inference
  vars <- getVariances
  let bindingArities = Term.arity <$> bnds ubnds
      gen bty _arity =
        generalizeExistentials ctx vars bty
      gbndTyps = zipWith gen (bndTyps ubnds) bindingArities
      genAnns =
        zipWith3 Ann (bndVars ubnds) (bndVarLocs ubnds) gbndTyps

      allAnns = genAnns ++ varAnns abnds

  appendContext allAnns

  -- check annotated bindings
  _ <- markThenRetract Var.inferOther $ do
    Foldable.for_ (vbts abnds) \(v, b, t) -> do
      when (Var.isAction v) . scope InActionRestriction $
        subtype t (DDB.unitType (ABT.annotation b))
      insideDef v $ checkScopedWith b t []
      -- Emit a 'GivenDecl' info note when the declared type has the
      -- shape of a @given@ signature — i.e. begins (after an optional
      -- 'Forall' prefix) with one or more 'ImplicitArrow' parameters.
      -- The body has just been checked against @t@; the
      -- 'checkWanted' clause for 'ImplicitArrow' recursed into the
      -- conclusion, so the body's inferred type already matches that
      -- conclusion. The note exists so 'synthesizeFile' (and
      -- ultimately the UCM command surface) can identify this
      -- binding as a candidate for namespace-level @mark.given@
      -- tagging via 'Unison.Codebase.Givens.markGivenAt'. There is no
      -- global registry; we only plumb the (var, conclusion) pair.
      emitGivenDeclNote v b t

  ensureGuardedCycle (namedBindings allbnds)

  let vTypes =
        zip (bndVars ubnds) gbndTyps
          ++ zip (bndVars abnds) (bndTyps abnds)

  -- Register every binding whose variable was tagged by the parser
  -- as a @given@ origin into the lexical given environment so the
  -- body (synthesised by the caller after we return) sees them as
  -- candidates. This handles both file-internal top-level @given@
  -- declarations (the whole file becomes a top-level letrec) and
  -- @given@ bindings inside mutually-recursive blocks. The
  -- surrounding 'withLexicalGivens' in the caller of
  -- 'annotateLetRecBindings'' restores the prior environment when the
  -- letrec scope closes.
  --
  -- The predicate is by parser-tagged name, not by type shape, so
  -- premise-free declarations like @given local : Ord a = …@ are
  -- recognised.
  Foldable.for_ vTypes \(v, t) -> do
    isGiven <- isGivenBoundVar v
    when (isGiven && not isTop) $ do
      let ref = Reference.Builtin ("Local.given." <> Var.name (Var.reset v))
      extendLexicalGiven ref t

  pure (body, vTypes)
  where
    closed = Set.null . ABT.freeVars
    indicate t = if closed t then Right else Left

    varAnns bs = zipWith3 Ann (bndVars bs) (bndVarLocs bs) (bndTyps bs)

    vbts bs = zip3 (bndVars bs) (bnds bs) (bndTyps bs)

    prepare ((vloc, v), binding)
      -- If a term has an annotation add any missing ability
      -- annotations. We indicate whether the type is completely
      -- closed, because such types can be separated out of the
      -- binding cycle. Opening closed records in negative positions to
      -- named rows here -- before `indicate` classifies the binding --
      -- introduces the row existentials the body may solve, and the
      -- unsolved remainder is generalized over by
      -- `generalizeExistentials` below.
      | useAnn,
        Term.Ann' e t <- binding = do
          t <- addAbilities (countLambdas e) =<< applyM t
          vars <- getVariances
          t <- openNegativeRows vars t
          pure $ indicate t (Term.ann (loc binding) e t, t, v, vloc)
      -- If the term is a lambda, we immediately make a refined type
      -- for better inference.
      | Term.Lam' {} <- binding =
          Left . (binding,,v,vloc)
            <$> existentialFunctionTypeFor binding
      -- otherwise just make up a fresh existential and proceed
      | otherwise = do
          vt <- extendExistential v
          pure $ Left (binding, existential' (loc binding) B.Blank vt, v, vloc)

-- | Helper for 'annotateLetRecBindings''. Emit a 'GivenDecl' info
-- note when @t@ begins (after an optional 'Forall' prefix) with one
-- or more 'ImplicitArrow' parameters — that is, the shape of a
-- @given@ declaration's signature. No-op for bindings whose declared
-- type has no leading @=>@ constraints.
--
-- Body validation: the body has already been checked against the
-- declared type @t@ at the call site (via 'checkScopedWith'). The
-- 'checkWanted' clause for 'ImplicitArrow' recursed into the
-- conclusion, so the body's inferred type already matches the
-- stripped conclusion type when @emitGivenDeclNote@ runs. The note
-- carries the conclusion verbatim for the convenience of
-- 'synthesizeFile' and downstream consumers.
emitGivenDeclNote ::
  (Var v, Ord loc) =>
  v ->
  Term v loc ->
  Type v loc ->
  M v loc ()
emitGivenDeclNote v b t = do
  -- Emit the note iff the parser tagged the bound variable as a
  -- @given@ origin. The conclusion is computed by stripping any
  -- leading @=>@ premises (which may be absent for premise-free
  -- givens like @given local : Ord a = …@; in that case
  -- 'unImplicitArrows' returns @([], t)@ so @conc == t@).
  isGiven <- isGivenBoundVar v
  when isGiven $
    let (_premises, conc) = Type.unImplicitArrows t
     in btw $ GivenDecl (loc b) v t conc

ensureGuardedCycle :: (Var v) => [(v, Term v loc)] -> M v loc ()
ensureGuardedCycle bindings =
  let -- We make sure that nonLambdas can depend only on lambdas, not on each other
      nonLambdas = Set.fromList [v | (v, b) <- bindings, Term.arity b == 0]
      (notok, ok) = partition f bindings
      f (v, b) =
        if Set.member v nonLambdas
          then not $ Set.null (ABT.freeVars b `Set.intersection` nonLambdas)
          else False
   in if length ok == length bindings
        then pure ()
        else failWith $ UnguardedLetRecCycle (fst <$> notok) bindings

-- Create a n existential type for a lambda term.
--
-- Note: for lambdas like `x y z -> ...` only the abilities after z
-- will ever be non-empty, so we can just make up empty ability lists
-- for repeated lambdas.
existentialFunctionTypeFor ::
  (Ord loc, Var v) => Term v loc -> M v loc (Type v loc)
existentialFunctionTypeFor lam@(Term.LamsNamed' vs _) = do
  let expl = existentialp (loc lam)
  us <- traverse extendExistential vs
  e <- extendExistential Var.inferAbility
  o <- extendExistential Var.inferOutput
  let f u t =
        Type.arrow
          (loc lam)
          (expl u)
          (Type.effect (loc lam) [] t)
  pure $ foldr f (Type.effect (loc lam) [expl e] (expl o)) us
existentialFunctionTypeFor e = do
  v <- extendExistential Var.inferOutput
  pure $ existentialp (loc e) v

existentializeArrows :: (Var v) => Type v loc -> M v loc (Type v loc)
existentializeArrows t = do
  let newVar = extendExistentialTV Var.inferAbility
  t <- Type.existentializeArrows newVar t
  pure t

-- Adds ability lists to arrows in a type that lack them. Unlike
-- `existentializeArrows`, this takes a count for a corresponding
-- repeated lambda, like
--
--    w x y z -> ...
--
-- since it is impossible for abilities to be used except after `z` in
-- such a case, this avoids making up variables for them. The `Int`
-- argument specifies how many repeated variables there are in the
-- corresponding term.
addAbilities :: (Var v) => Int -> Type v loc -> M v loc (Type v loc)
addAbilities ct ty
  | a <- ABT.annotation ty,
    Type.ForallsNamed' vs ty <- ty =
      Type.foralls a vs <$> addAbilities ct ty
  -- Note: Arrow'' matches even with no abilities, providing []
  | ct > 1,
    Type.Arrow'' a es b <- ty = do
      a <- existentializeArrows a
      b <- addAbilities (ct - 1) b
      pure $ Type.arrow ann a (Type.effect ann es b)
  | otherwise = existentializeArrows ty
  where
    ann = ABT.annotation ty

-- Counts the number of iterated lambdas in a term; for use with the
-- above `addAbilities`
countLambdas :: Term v loc -> Int
countLambdas tm
  | Term.LamsNamed' vs _ <- tm = length vs
  | otherwise = 0

ungeneralize :: (Var v, Ord loc) => Type v loc -> M v loc (Type v loc)
ungeneralize t = snd <$> ungeneralize' t

ungeneralize' :: (Var v, Ord loc) => Type v loc -> M v loc ([v], Type v loc)
ungeneralize' (Type.ForallNamed' v t) = do
  (vs, t) <- tweakEffects v t
  first (vs ++) <$> ungeneralize' t
ungeneralize' t = pure ([], t)

-- Tries to massage types like:
--
--     (a ->{e} b ->{e} c) ->{e} d
--
-- by rewriting them into:
--
--     (a ->{e1} b ->{e2} c) ->{e1,e2} d
--
-- The strategy is to find all negative occurrences of `e` and
-- introduce a new variable for each, and then replace any
-- non-negative occurrences with the row of all negative
-- variables. The reason this is valid is that `e` can be
-- instantiated with the entire row, and then all the negative
-- rows can be pared down to the single variable via subtyping.
--
-- This is meant to occur when a polymorphic type is
-- de-generalized, and replaces simple freshening of the
-- polymorphic variable.
tweakEffects ::
  forall v loc.
  (Var v) =>
  (Ord loc) =>
  TypeVar v loc ->
  Type v loc ->
  M v loc ([v], Type v loc)
tweakEffects v0 t0
  | isEffectVar v0 t0 && isVariant v0 t0 =
      rewrite (Just False) t0 >>= \case
        ([], ty) ->
          freshenTypeVar v0 >>= \out -> finish [out] ty
        (vs, ty) -> finish vs ty
  | otherwise =
      freshenTypeVar v0 >>= \out -> finish [out] t0
  where
    negative = fromMaybe False

    typ [v] = existential' () B.Blank v
    typ vs = Type.effects () $ existential' () B.Blank <$> vs

    finish vs ty = do
      appendContext (existential <$> vs)
      pure (vs, ABT.substInheritAnnotation v0 (typ vs) ty)

    rewrite ::
      Maybe Bool ->
      ABT.Term Type.F (TypeVar v loc) a ->
      MT v loc (Result v loc) ([v], Type.Type (TypeVar v loc) a)
    rewrite p ty
      | Type.ForallNamed' v t <- ty,
        v0 /= v =
          second (Type.forAll a v) <$> rewrite p t
      | Type.Arrow' i o <- ty = do
          (vis, i) <- rewrite (not <$> p) i
          (vos, o) <- rewrite p o
          pure (vis ++ vos, Type.arrow a i o)
      | Type.Effect1' e t <- ty = do
          (ves, e) <- rewrite p e
          (vts, t) <- rewrite p t
          pure (ves ++ vts, Type.effect1 a e t)
      | Type.Effects' es <- ty = do
          ess <- traverse (rewrite p) es
          let es = snd <$> ess; ves = fst =<< ess
          pure (ves, Type.effects a es)
      | Type.Var' v <- ty,
        v0 == v && negative p = do
          u <- freshenTypeVar v0
          pure ([u], existential' (loc ty) B.Blank u)
      | Type.App' f x <- ty = do
          (vfs, f) <- rewrite p f
          (vxs, x) <- rewrite Nothing x
          pure (vfs ++ vxs, Type.app (loc ty) f x)
      | Type.Record' fb fields <- ty = do
          (vs, fields') <- getCompose $ for fields (Compose . rewrite p)
          (vfb, fb') <- case fb of
            Type.HasExtraFields row -> do
              (v, row') <- rewrite p row
              pure (v, Type.HasExtraFields row')
            _ -> pure ([], fb)
          pure (vfb ++ vs, Type.record (loc ty) fb' fields')
      | otherwise = pure ([], ty)
      where
        a = loc ty

isEffectVar :: (Var v) => TypeVar v loc -> Type v loc -> Bool
isEffectVar u (Type.ForallNamed' v t)
  | u == v = False
  | otherwise = isEffectVar u t
isEffectVar u (Type.Arrow'' i es o) =
  any p es || isEffectVar u i || isEffectVar u o
  where
    p (Type.Var' v) = v == u
    p _ = False
isEffectVar _ _ = False

-- Checks that a variable only occurs in variant positions. This may mean that
-- it occurs in both covariant and contravariant positions, so long as it
-- doesn't occur in a single position that is invariant, like the `x` in `F x`.
isVariant :: (Var v) => TypeVar v loc -> Type v loc -> Bool
isVariant u = walk True
  where
    walk var (Type.ForallNamed' v t)
      | u == v = True
      | otherwise = walk var t
    walk var (Type.Arrow'' i es o) =
      walk var i && walk var o && all (walk var) es
    walk var (Type.App' f x) = walk var f && walk False x
    walk var (Type.Var' v) = u /= v || var
    walk var (Type.Record' fb fields) = all (walk var) fb && all (walk var) fields
    walk _ _ = True

skolemize ::
  (Var v) =>
  (Ord loc) =>
  (Type v loc -> Set (TypeVar v loc)) ->
  Type v loc ->
  M v loc (Type v loc)
skolemize forced (Type.ForallsNamed' vs ty) = do
  urn <- for uvs $ \u -> (,) u <$> freshenTypeVar u
  srn <- for svs $ \u -> (,) u <$> freshenTypeVar u
  let uctx = existential . snd <$> urn
      sctx = Universal . snd <$> srn
      rn =
        (fmap (existential' () B.Blank) <$> urn)
          ++ (fmap (universal' ()) <$> srn)
  appendContext $ uctx ++ sctx
  pure $ foldl (flip $ uncurry ABT.substInheritAnnotation) ty rn
  where
    fovs = forced ty
    (uvs, svs) = partition (`Set.member` fovs) vs
skolemize _ ty = pure ty

forcedEffect :: Type v loc -> Set (TypeVar v loc)
forcedEffect (Type.Arrow' _ o) = forcedEffect o
forcedEffect (Type.Effect1' es _) = Type.freeVars es
forcedEffect _ = Set.empty

forcedData :: Type v loc -> Set (TypeVar v loc)
forcedData (Type.Arrow' _ o) = forcedData o
forcedData ty = Type.freeVars ty

-- | Apply the context to the input type, then convert any unsolved existentials
-- to universals. Open rows are kept as @forall@-bound variables in the stored
-- type (call sites instantiate them afresh); see `closeNegativeRows` for the
-- display-side cleanup.
generalizeExistentials ::
  (Var v, Ord loc) =>
  CtxSegment v loc ->
  Map Reference [Variance] ->
  Type v loc ->
  Type v loc
generalizeExistentials ctx vars ty0 = generalizeP pred ctx ty
  where
    gens = Ctx.unsolvedExistentials ctx

    ty = discardCovariant vars gens $ Ctx.applySegment ctx ty0
    fvs = Type.freeVars ty

    pred e
      | pe@(Just (tv, _)) <- existentialP e,
        tv `Set.member` fvs =
          pe
      | otherwise = Nothing

generalizeP ::
  (Var v) =>
  (Ord loc) =>
  (Element v loc -> Maybe (TypeVar v loc, v)) ->
  CtxSegment v loc ->
  Type v loc ->
  Type v loc
generalizeP p ctx0 ty = foldr gen (Ctx.applySegment ctx0 ty) ctx
  where
    ctx = mapMaybe p ctx0

    gen (tv, v) t
      | tv `ABT.isFreeIn` t =
          -- location of the forall is just the location of the input type
          -- and the location of each quantified variable is just inherited
          -- from its source location
          Type.forAll
            (loc t)
            (TypeVar.Universal v)
            (ABT.substInheritAnnotation tv (universal' () v) t)
      -- don't bother introducing a forall if type variable is unused
      | otherwise = t

existentialP :: Element v loc -> Maybe (TypeVar v loc, v)
existentialP (Var (TypeVar.Existential _ v)) =
  Just (TypeVar.Existential B.Blank v, v)
existentialP _ = Nothing

variableP :: Element v loc -> Maybe (TypeVar v loc, v)
variableP (Var (TypeVar.Existential _ v)) =
  Just (TypeVar.Existential B.Blank v, v)
variableP (Var tv@(TypeVar.Universal v)) = Just (tv, v)
variableP _ = Nothing

-- This checks `e` against the type `t`, but if `t` is a `∀`, any ∀-quantified
-- variables are freshened and substituted into `e`. This should be called whenever
-- a term is being checked against a type due to a user-provided signature on `e`.
-- See its usage in `synthesize` and `annotateLetRecBindings`.
checkScoped ::
  forall v loc.
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  Term v loc ->
  Type v loc ->
  M v loc (Type v loc, Wanted v loc)
checkScoped e (Type.Forall' body) = do
  v <- ABT.freshen body freshenTypeVar
  ((ty, want), pop) <- markThenRetract v $ do
    x <- extendUniversal v
    let e' = Term.substTypeVar (ABT.variable body) (universal' () x) e
    checkScoped e' (ABT.bindInheritAnnotation body (universal' () x))
  want <- substAndDefaultWanted want pop
  pure (generalizeP variableP pop ty, want)
checkScoped e t = do
  t <- addAbilities (countLambdas e) t
  vars <- getVariances
  t <- openNegativeRows vars t
  (t,) <$> check e t

checkScopedWith ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Term v loc ->
  Type v loc ->
  [Type v loc] ->
  M v loc Bool
checkScopedWith tm ty ab = do
  (_, want) <- checkScoped tm ty
  subAbilities want ab

markThenRetractWanted ::
  (Var v) =>
  (Ord loc) =>
  v ->
  M v loc (Wanted v loc) ->
  M v loc (Wanted v loc)
markThenRetractWanted v m =
  markThenRetract v m >>= uncurry substAndDefaultWanted

-- This function handles merging two sets of wanted abilities, along
-- with some pruning of the set. This means that coalescing a list
-- with the empty list may result in a distinct list, but coalescing
-- again afterwards should not further change things.
--
-- With respect to the above, it is presumed that the second argument
-- (`old`) has already been coalesced in this manner. So only the
-- contents of `new` may be reduced, and coalescing with the empty
-- list as `new` will just yield the `old` list.
--
-- There are two main operations performed while merging. First, an
-- ability (currently) may only occur once in a row, so if it occurs
-- twice in a list, those two occurrences are unified. Second, some
-- references to ability polymorphic functions can lead to arbitrary
-- variables being 'wanted'. However, if these variables do not occur
-- in the context, and we are thus not trying to infer them, it is
-- pointless to add them to the wanted abilities, just making types
-- more complicated, and inference harder. So in that scenario, we
-- default the variable to {} and omit it.
coalesceWanted' ::
  (Var v) =>
  (Ord loc) =>
  (TypeVar v loc -> Bool) ->
  Wanted v loc ->
  Wanted v loc ->
  M v loc (Wanted v loc)
coalesceWanted' _ [] old = pure old
coalesceWanted' keep ((loc, n) : new) old
  | Just (_, o) <- find (headMatch n . snd) old = do
      equate n o
      coalesceWanted new old
  | Type.Var' u <- n = do
      (new, old) <-
        -- Only add existential variables to the wanted list if they
        -- occur in a type we're trying to infer in the context. If
        -- they don't, they were added as instantiations of polymorphic
        -- types that might as well just be instantiated to {}.
        if keep u
          then pure (new, (loc, n) : old)
          else do
            _ <- defaultAbility n
            pure (new, old)
      coalesceWanted new old
  | otherwise = coalesceWanted' keep new ((loc, n) : old)

-- Wrapper for coalesceWanted' that ensures both lists are fully
-- expanded and calculates some necessary information for the main
-- procedure.
coalesceWanted ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  Wanted v loc ->
  M v loc (Wanted v loc)
coalesceWanted new old = do
  new <- expandWanted new
  old <- expandWanted old
  ctx <- getContext
  let invars (Type.Var' _) = mempty
      invars t = Type.freeVars t
      ivs = (foldMap . foldMap) invars (new ++ old)
      keep v@TypeVar.Existential {} = Set.member v ivs || occursAnn v ctx
      keep _ = True
  coalesceWanted' keep new old

coalesceWanteds ::
  (Var v) => (Ord loc) => [Wanted v loc] -> M v loc (Wanted v loc)
coalesceWanteds = foldM (flip coalesceWanted) []

-- | This implements the subtraction of handled effects from the
-- wanted effects of its body. Similar to merging, it presumes that
-- only one occurrence of each concrete ability is in play in the
-- scope, and will impose subtyping relations between the wanted and
-- handled abilities.
pruneWanted ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  Wanted v loc ->
  [Type v loc] ->
  M v loc (Wanted v loc)
pruneWanted acc [] _ = pure acc
pruneWanted acc ((loc, w) : want) handled
  | Just h <- find (headMatch w) handled = do
      subtype w h
      want <- expandWanted want
      handled <- expandAbilities handled
      pruneWanted acc want handled
  | otherwise = pruneWanted ((loc, w) : acc) want handled

-- | Processes wanted effects with respect to a portion of context
-- that is being discarded. This has the following consequences:
--   - All solved variables are substituted into the wanted abilities
--   - Effects that would involve escaping universal variables cause
--     an error, because they cannot possibly be satisfied.
--   - Unsolved existential abilities are defaulted to the empty row
--   - Abilities containing unsolved existentials that are going out
--     of scope cause an error, because it is unclear what they ought
--     to be solved to.
substAndDefaultWanted ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  CtxSegment v loc ->
  M v loc (Wanted v loc)
substAndDefaultWanted want ctx
  | want <- (fmap . fmap) (Ctx.applySegment ctx) want,
    want <- filter q want,
    repush <- filter keep ctx =
      extendsContext repush *> coalesceWanted want []
  where
    isExistential TypeVar.Existential {} = True
    isExistential _ = False

    -- get the free variables of things that aren't just variables
    necessary (Type.Var' _) = mempty
    necessary t = Set.filter isExistential $ Type.freeVars t

    keeps = foldMap (necessary . snd) want
    keep (Var v) = v `Set.member` keeps
    keep _ = False

    outScope = Ctx.existentialVars ctx

    q (_, Type.Var' u) = TypeVar.underlying u `Set.notMember` outScope
    q _ = True

-- Defaults unsolved ability variables to the empty row
defaultAbility :: (Var v) => (Ord loc) => Type v loc -> M v loc Bool
defaultAbility e@(Type.Var' (TypeVar.Existential b v)) =
  (True <$ instantiateL b v eff0) `orElse` pure False
  where
    eff0 = Type.effects (loc e) []
defaultAbility _ = pure False

-- Discards existential ability variables that only occur in covariant
-- position in the type. This is a useful step before generalization,
-- because it eliminates unnecessary variable parameterization.
--
-- Expects a fully substituted type, so that it is unnecessary to
-- check if an existential in the type has been solved.
discardCovariant ::
  (Var v) =>
  Map Reference [Variance] ->
  Set v ->
  Type v loc ->
  Type v loc
discardCovariant _ _ ty | debugType "discardCovariant" ty = undefined
discardCovariant vars gens ty =
  ABT.rewriteDown (strip $ keepVarsT True ty) ty
  where
    keepVarsV pos (Pos, t) = keepVarsT pos t
    keepVarsV pos (Neg, t) = keepVarsT (not pos) t
    -- TODO: handle Any if we ever decide to have phantom variance.
    -- In that case, no variables in a phantom position need to be kept.
    --
    -- Below is the invariant case, where all variables need to be kept.
    keepVarsV _ (_, t) = foldMap exi $ Type.freeVars t

    keepVarsT pos (Type.Arrow' i o) =
      keepVarsT (not pos) i <> keepVarsT pos o
    keepVarsT pos (Type.Effect1' e o) =
      keepVarsT pos e <> keepVarsT pos o
    keepVarsT pos (Type.Effects' es) = foldMap (keepVarsE pos) es
    keepVarsT pos (Type.ForallNamed' _ t) = keepVarsT pos t
    keepVarsT pos (Type.IntroOuterNamed' _ t) = keepVarsT pos t
    keepVarsT pos (Type.Apps' f xs)
      | Just vs <- checkVarianceWith vars f,
        length vs == length xs =
          keepVarsT pos f <> foldMap (keepVarsV pos) (zip vs xs)
    -- Records place no field in a negative position, so every field is
    -- treated the same way as the covariant part of an application.
    keepVarsT pos (Type.Record' fb fields) =
      foldMap (keepVarsT pos) fields <> foldMap (keepVarsT pos) fb
    keepVarsT _ t = foldMap exi $ Type.freeVars t

    exi (TypeVar.Existential _ v) = Set.singleton v
    exi _ = mempty

    keepVarsE pos (Type.Var' (TypeVar.Existential _ v))
      | pos, v `Set.member` gens = mempty
      | otherwise = Set.singleton v
    keepVarsE pos e = keepVarsT pos e

    strip keep t@(Type.Effect1' es0 o) =
      Type.effect (loc t) (discard keep $ Type.flattenEffects es0) o
    strip _ t = t

    discard keep es = filter p es
      where
        p (Type.Var' (TypeVar.Existential _ v)) = v `Set.member` keep
        p _ = True

-- Ability inference prefers minimal sets of abilities when
-- possible. However, such inference may disqualify certain TDNR
-- candicates due to a subtyping check with an overly minimal type.
-- It may be that the candidate's type would work fine, because the
-- inference was overly conservative about guessing which abilities
-- are in play.
--
-- `relax` adds an existential variable to the final inferred
-- abilities for such a function type if there isn't already one,
-- changing:
--
--   T ->{..} U ->{..} V
--
-- into:
--
--   T ->{..} U ->{e, ..} V
--
-- (where the `..` are presumed to be concrete) so that it can
-- behave better in the check.
--
-- It's possible this would allow an ability set that doesn't work,
-- but this is only used for type directed name resolution. A
-- separate type check must pass if the candidate is allowed, which
-- will ensure that the location has the right abilities.
relax ::
  (Var v) =>
  (Ord loc) =>
  Map Reference [Variance] ->
  Type v loc ->
  Type v loc
relax vars t = evalState (relax' vars True fv t) fvs
  where
    fvs = foldMap f $ Type.freeVars t
    f (TypeVar.Existential _ v) = Set.singleton v
    f _ = mempty
    fv = state \avoid ->
      let v = ABT.freshIn avoid $ Var.inferAbility
       in (v, Set.insert v avoid)

-- The worker for `relax`.
--
-- The boolean argument controls whether a non-arrow type is relaxed.
-- For example, the type:
--
--   Nat
--
-- is relaxed to:
--
--   {e} Nat
--
-- if True. This is desirable when doing TDNR, because a potential
-- effect reference may have type `{A} T` while the inferred necessary
-- type is just `T`. However, it is undesirable to add these variables
-- when relax' is used during variable instantiation, because it just
-- adds ability inference ambiguity.
relax' ::
  (Monad f) =>
  (Var v) =>
  (Ord loc) =>
  Map Reference [Variance] ->
  Bool ->
  f v ->
  Type v loc ->
  f (Type v loc)
relax' vars nonArrow fv = rebuild True
  where
    open (Type.Var' (TypeVar.Existential {})) = True
    open _ = False
    ftv loc = Type.var loc . TypeVar.Existential B.Blank <$> fv

    rebuild top t
      | Type.Arrow' i o <- t =
          Type.arrow (ABT.annotation t) i <$> rebuild False o
      | Type.ForallsNamed' vs b <- t =
          Type.foralls loc vs <$> rebuild False b
      | Type.Effect' es r <- t,
        Type.Arrow' i o <- r =
          Type.effect loc es . Type.arrow (ABT.annotation t) i
            <$> rebuild False o
      | Type.Effect' es r <- t =
          if any open es
            then pure t
            else ftv loc <&> \tv -> Type.effect loc (tv : es) r
      | Type.App' f x <- t = do
          f <- rebuild False f
          x <- case checkVarianceWith vars f of
            Just (Pos : _) -> rebuild False x
            _ -> pure x
          pure $ Type.app loc f x
      | Type.Record' fb fields <- t = do
          fields <- traverse (rebuild False) fields
          fb <- traverse (rebuild False) fb
          pure $ Type.record loc fb fields
      | top, nonArrow = ftv loc <&> \tv -> Type.effect loc [tv] t
      | otherwise = pure t
      where
        loc = ABT.annotation t

-- Adds a mark to the checker context before calling `checkWanted`.
-- The boolean argument is for exact ability match cases explained in
-- the documentation for `checkWanted`.
checkWantedScoped ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Bool ->
  Wanted v loc ->
  Term v loc ->
  Type v loc ->
  M v loc (Wanted v loc)
checkWantedScoped exact want m ty =
  scope (InCheck m ty) $ checkWanted mexact want m ty
  where
    mexact | exact = Just m | otherwise = Nothing

-- Checks if the term has the given type. Accumulates a wanted
-- abilities set, both accepting an incoming set and producing an
-- updated set.
--
-- The Maybe argument determines whether an exact ability match is
-- required for function matches. This is to check for suspicious
-- ability handler situations like:
--
--   foo : '{X, Y} r -> r
--   foo t = handle handlerX t with cases
--     { Y -> k } -> foo k
--
-- this has bad performance because it installs an additional
-- `handlerX` every time a Y effect happens, so stack capture ends up
-- having linear cost in the number of Y effects. The idea is to
-- detect this case by `k` having a subset of the abilities in the
-- type of `foo`.
--
-- If the Maybe is a Just, the suspicious condition emits a warning,
-- with the given term as the problem location.
checkWanted ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Maybe (Term v loc) ->
  Wanted v loc ->
  Term v loc ->
  Type v loc ->
  M v loc (Wanted v loc)
-- When the parser wraps an implicit-parameter binding's body in a
-- '\_implicit_*' lambda (see 'wrapImplicitParams') and the user has
-- written an explicit signature, the term that reaches 'checkWanted'
-- is @Ann (Lam _ ...) (forall .. => ..)@. After 'checkScoped' strips
-- the Forall the type is 'ImplicitArrow'', but the term is still an
-- 'Ann'-wrapped lambda — the downstream 'Lam' + ImplicitArrow''
-- clause doesn't fire, so '=>I' is skipped and the goal is emitted
-- by the 'ImplicitArrow'' fallback below with an empty lexical-given
-- scope. Strip the redundant annotation in this specific shape so
-- '=>I' can register the binder as a local lexical given.
checkWanted exact want (Term.Ann' e@(Term.Lam' _ _) _) ty@(Type.ImplicitArrow' _ _) =
  checkWanted exact want e ty
-- ForallI
checkWanted exact want m (Type.Forall' body) = do
  v <- ABT.freshen body freshenTypeVar
  markThenRetractWanted v $ do
    x <- extendUniversal v
    checkWanted exact want m $
      ABT.bindInheritAnnotation body (universal' () x)
-- =>I on the check side. When the term is a lambda whose binder
-- corresponds to the leading 'ImplicitArrow'
-- (i.e. the parser injected a leading lambda for an implicit
-- dictionary; see 'Unison.Syntax.TermParser.wrapImplicitParams'), we
-- treat this as the introduction rule for implicit parameters: bind
-- the lambda's variable to the constraint type and register it as a
-- local lexical given before recursing on the body against the
-- conclusion. This makes the implicit dictionary visible to any
-- constraint goal raised inside the body so polymorphic constraints
-- like @Monoid m@ can be discharged against the function's own
-- @=>@ parameter rather than relying on an ambient given that does
-- not exist for arbitrary @m@.
checkWanted exact want (Term.Lam' boundVarAnn body) (Type.ImplicitArrow' i conc) = do
  x <- ABT.freshen body freshenVar
  markThenRetract0 x . withLexicalGivens $ do
    extendContext (Ann x boundVarAnn i)
    -- The synthetic reference shape matches
    -- 'extendLexicalGivenFromBinding' so that the elaborator's
    -- 'GivenApply.buildDictionary' strips the @Local.given.@ prefix
    -- and emits a 'Term.var' pointing at this lambda's binder.
    let ref = Reference.Builtin ("Local.given." <> Var.name (Var.reset x))
    extendLexicalGiven ref i
    body <- pure $ ABT.bindInheritAnnotation body (Term.var () x)
    checkWanted exact want body conc
  pure want
-- =>App on the check side. Checking a term against an
-- 'ImplicitArrow' type doesn't ask the user to write the implicit
-- argument; the elaborator fills it. We emit a 'ConstraintGoal' info
-- note for the implicit slot and continue checking the term against
-- the conclusion.
checkWanted exact want m ty@(Type.ImplicitArrow' i conc) = do
  ctx <- getContext
  scope_ <- getLexicalGivens
  let goalTy = apply ctx i
      goalScope = apply ctx <$> scope_
      goalLoc_ = loc ty
  btw $ ConstraintGoal goalLoc_ goalTy goalScope
  checkWanted exact want m conc
-- =>I
-- Lambdas are pure, so they add nothing to the wanted set
checkWanted exact want (Term.Lam' boundVarAnn body) (Type.Arrow'' i es o) = do
  x <- ABT.freshen body freshenVar
  -- Lambda body opens a fresh lexical given scope; symmetric with
  -- the synthesis path above.
  markThenRetract0 x . withLexicalGivens $ do
    extendContext (Ann x boundVarAnn i)
    body <- pure $ ABT.bindInheritAnnotation body (Term.var () x)
    checkWithAbilities exact es body o
  pure want
checkWanted exact want tm@(Term.Var' _) ty@(Type.Arrow'' i es o) =
  synthesize tm >>= \case
    -- special case to detect quadratic abilities
    (ts@(Type.Arrow'' j fs p), wnew) -> do
      ctx <- getContext
      sub <- scope (InSubtype ts ty) do
        -- morally this is a subtype call, but we've expanded it to
        -- get some better information.
        subtype (apply ctx i) (apply ctx j)
        ctx <- getContext
        sub <- subAbilities ((Nothing,) . apply ctx <$> fs) (apply ctx <$> es)
        ctx <- getContext
        sub <$ subtype (apply ctx p) (apply ctx o)
      exactAbilitiesWarning fs es exact sub
      coalesceWanted wnew want
    (u, wnew) -> do
      ctx <- getContext
      subtype (apply ctx u) (apply ctx ty)
      coalesceWanted wnew want
checkWanted exact want (Term.Let1Top' top binding boundVarAnn m) t = do
  (tbinding, wbinding) <- synthesizeBinding top binding
  want <- coalesceWanted wbinding want
  v <- ABT.freshen m freshenVar
  -- Open a fresh lexical given scope for the body and, when the
  -- binding is a @given@ declaration (per
  -- 'extendLexicalGivenFromBinding'), register it before checking the
  -- body. Mirrors the symmetric synthesis path.
  markThenRetractWanted v . withLexicalGivens $ do
    _ <- extendLexicalGivenFromBinding top m binding
    when (Var.isAction (ABT.variable m)) . scope InActionRestriction $
      -- enforce that actions in a block have type ()
      subtype tbinding (DDB.unitType (ABT.annotation binding))
    extendContext (Ann v boundVarAnn tbinding)
    checkWanted exact want (ABT.bindInheritAnnotation m (Term.var () v)) t
checkWanted exact want (Term.LetRecNamed' [] m) t =
  checkWanted exact want m t
-- letrec can't have effects, so it doesn't extend the wanted set
checkWanted exact want (Term.LetRecAnnotatedTop' isTop lr) t =
  -- Opens a fresh lexical given scope for the letrec cycle.
  markThenRetractWanted (Var.named "let-rec-marker") . withLexicalGivens $ do
    e <- annotateLetRecBindings isTop lr
    checkWanted exact want e t
checkWanted _ want e@(Term.Match' scrut cases) t = do
  (scrutType, swant) <- synthesize scrut
  want <- coalesceWanted swant want
  cwant <- checkCases scrutType t cases
  want <- coalesceWanted cwant want
  ctx <- getContext
  let matchType = apply ctx t
  getPatternMatchCoverageCheckAndKindInferenceSwitch >>= \case
    PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled ->
      ensurePatternCoverage e matchType scrut scrutType cases
    PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled ->
      pure ()
  pure want
checkWanted exact want (Term.If' cond t f) ty = do
  want <-
    scope InIfCond
      . checkWanted exact want cond
      . Type.boolean
      $ loc cond
  ty <- applyM ty
  want <- scope (InIfBody $ loc t) $ checkWantedScoped bexact want t ty
  ty <- applyM ty
  scope (InIfBody $ loc f) $ checkWantedScoped bexact want f ty
  where
    bexact = isJust exact
checkWanted exact want (Term.List' es) lty
  | Type.App' (Type.Ref' r) te <- lty,
    r == Type.listRef =
      let f want e = checkWantedScoped bexact want e =<< applyM te
       in Foldable.foldlM f want es
  | Type.Var' (TypeVar.Existential _ v) <- lty = do
      ev <- extendExistential v
      let te = existentialp (loc lty) ev
      subtype (Type.app' (Type.ref (loc lty) Type.listRef) te) lty
      let f want e = checkWantedScoped bexact want e =<< applyM te
      Foldable.foldlM f want es
  where
    bexact = isJust exact
-- A record literal checked against a record type with exactly its fields,
-- some of them polymorphic (a signature made them so, as a constructor's
-- does for `type Monad f = Monad { pure : forall a . a -> f a, ... }`):
-- each field is checked against its field type. Synthesizing instead gives
-- each field a monotype, which is no subtype of a polymorphic one. Any
-- other expected type falls through to synthesizing, whose record case
-- coalesces every field's wanted abilities, and which keeps the errors a
-- mismatch reports about the whole record (a list's elements of different
-- record types, say).
checkWanted exact want e@(Term.Record' fields) (Type.Record' Type.NoExtraFields fieldTypes)
  | Map.keysSet fields == Map.keysSet fieldTypes,
    any isForall fieldTypes =
      scope (InRecordLiteral (ABT.annotation e)) $
        Foldable.foldlM field want (Map.toList (Map.intersectionWith (,) fields fieldTypes))
  where
    field want (fieldName, (v, t)) =
      scope (InRecordField (ABT.annotation v) fieldName) $
        checkWantedScoped (isJust exact) want v =<< applyM t
    isForall = \case
      Type.Forall' _ -> True
      _ -> False
checkWanted _ want e t = do
  (u, wnew) <- synthesize e
  ctx <- getContext
  subtype (apply ctx u) (apply ctx t)
  coalesceWanted wnew want

-- | Check that under the current context:
--     `m` has type `t` with abilities `es`,
-- updating the context in the process.
--
-- The result specifies whether the wanted abilities are a proper
-- subset of the specified available abilities.
checkWithAbilities ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Maybe (Term v loc) ->
  [Type v loc] ->
  Term v loc ->
  Type v loc ->
  M v loc ()
checkWithAbilities exact es m t = do
  want <- check m t
  sub <- subAbilities want es
  exactAbilitiesWarning (map snd want) es exact sub

exactAbilitiesWarning ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  [Type v loc] ->
  Maybe (Term v loc) ->
  Bool ->
  M v loc ()
exactAbilitiesWarning want es (Just tm) True = do
  want <- expandAbilities want
  es <- expandAbilities es
  cx <- getContext
  warn $ AbilityConcreteSubset want es tm cx
exactAbilitiesWarning _ _ _ _ = pure ()

-- traverse_ defaultAbility es

-- | Check that under the given context:
--     `m` has type `t`
-- updating the context in the process.
check ::
  (Var v, Semigroup loc, Ann.IsLoweredAnn loc) =>
  (Ord loc) =>
  Term v loc ->
  Type v loc ->
  M v loc (Wanted v loc)
check m t | debugShow ("check" :: String, m, t) = undefined
check m0 t0 = scope (InCheck m0 t0) $ do
  ctx <- getContext
  case minimize' m0 of
    Left m -> failWith $ DuplicateDefinitions m
    Right m
      | not (wellformedType ctx t0) ->
          failWith $ IllFormedType ctx
      | Type.Var' TypeVar.Existential {} <- t0 ->
          applyM t0 >>= checkWanted Nothing [] m
      | otherwise ->
          checkWanted Nothing [] m (Type.stripIntroOuters t0)

-- | `subtype ctx t1 t2` returns successfully if `t1` is a subtype of `t2`.
-- This may have the effect of altering the context, since unsolved existentials
-- will be instantiated as needed.
subtype :: forall v loc. (Var v, Ord loc) => Type v loc -> Type v loc -> M v loc ()
subtype tx ty | debugTypes "subtype" tx ty = undefined
subtype tx ty = scope (InSubtype tx ty) $ do
  ctx <- getContext
  go (ctx :: Context v loc) (Type.stripIntroOuters tx) (Type.stripIntroOuters ty)
  where
    -- Rules from figure 9
    go :: Context v loc -> Type v loc -> Type v loc -> M v loc ()
    go _ (Type.Ref' r) (Type.Ref' r2) | r == r2 = pure () -- `Unit`
    go ctx t1@(Type.Var' (TypeVar.Universal v1)) t2@(Type.Var' (TypeVar.Universal v2)) -- `Var`
      | v1 == v2 && wellformedType ctx t1 && wellformedType ctx t2 =
          pure ()
    go ctx t1@(Type.Var' (TypeVar.Existential _ v1)) t2@(Type.Var' (TypeVar.Existential _ v2)) -- `Exvar`
      | v1 == v2 && wellformedType ctx t1 && wellformedType ctx t2 =
          pure ()
    go _ (Type.Arrow' i1 o1) (Type.Arrow' i2 o2) = do
      -- `-->`
      subtype i2 i1
      ctx' <- getContext
      subtype (apply ctx' o1) (apply ctx' o2)
    go _ (Type.ImplicitArrow' i1 o1) (Type.ImplicitArrow' i2 o2) = do
      -- Implicit arrows behave like explicit arrows for subtyping:
      -- contravariant input, covariant output.
      subtype i2 i1
      ctx' <- getContext
      subtype (apply ctx' o1) (apply ctx' o2)
    go _ (Type.ImplicitArrow' _ o1) o2 =
      -- A function with a leading constraint is a subtype of its
      -- conclusion. This only makes the *type-level* subsumption
      -- succeed; the dictionary itself is inserted independently, by
      -- the synthesis-side peeling of every `=>`-typed 'Var'/'Ref'
      -- ('peelLeadingImplicits' and the `=>App` rule in
      -- 'synthesizeApp'), which is what emits the 'ConstraintGoal'
      -- notes 'GivenApply' consumes. 'subtype' emits no goal itself, so
      -- it never drops a dictionary that wasn't already scheduled for
      -- insertion elsewhere. Without this clause a recursive self-call
      -- inside a `=>`-typed binding fails, because the body's inferred
      -- type (post-`=>I`) doesn't structurally match the declared
      -- signature.
      subtype o1 o2
    go _ o1 (Type.ImplicitArrow' _ o2) =
      -- Symmetric: a value can satisfy a constrained expectation because
      -- the constraint is discharged by resolution at the use site (the
      -- `=>I` rule / apply-site goals), not by this subsumption check.
      subtype o1 o2
    go _ (Type.App' x1 y1) (Type.App' x2 y2) = do
      -- analogue of `-->`
      subtype x1 x2
      x1 <- applyM x1
      y1 <- applyM y1
      y2 <- applyM y2
      checkVariance x1 >>= \case
        Just (Pos : _) -> subtype y1 y2
        Just (Neg : _) -> subtype y2 y1
        Just (Inv : _) -> equate y1 y2
        -- Note: to allow 'phantom' type arguments to vary arbitrarily,
        -- replace this with `pure ()`
        Just (Any : _) -> equate y1 y2
        _ -> equate y1 y2
    go _ t (Type.Forall' t2) = do
      v <- ABT.freshen t2 freshenTypeVar
      markThenRetract0 v $ do
        v' <- extendUniversal v
        t2 <- pure $ ABT.bindInheritAnnotation t2 (universal' () v')
        subtype t t2
    go _ (Type.Forall' t) t2 = do
      v0 <- ABT.freshen t freshenTypeVar
      markThenRetract0 v0 $ do
        v <- extendExistential v0
        t <- pure $ ABT.bindInheritAnnotation t (existential' () B.Blank v)
        t1 <- applyM t
        subtype t1 t2
    go _ (Type.Effect1' e1 a1) (Type.Effect1' e2 a2) = do
      subtype e1 e2
      ctx <- getContext
      subtype (apply ctx a1) (apply ctx a2)
    go _ a (Type.Effect1' _e2 a2) = subtype a a2
    go _ (Type.Effect1' es a) a2 = do
      subtype es (Type.effects (loc es) [])
      subtype a a2
    go ctx (Type.Var' (TypeVar.Existential b v)) t -- `InstantiateL`
      | isExistentialIn ctx v
          && notMember v (Type.freeVars t) = do
          instantiateL b v t
    go ctx t (Type.Var' (TypeVar.Existential b v)) -- `InstantiateR`
      | isExistentialIn ctx v
          && notMember v (Type.freeVars t) = do
          vars <- getVariances
          t <- relax' vars False (extendExistential Var.inferAbility) t
          instantiateR t b v
    go _ r1 r2
      | Type.Record' _ _ <- r1,
        Type.Record' _ _ <- r2 = do
          -- Look through solved row variables and flatten nested rows before
          -- comparing, mirroring `checkPattern`: an already-solved (or itself a
          -- record) row must be compared by its fields, not re-solved or skipped.
          ctx <- getContext
          goRecord ctx (Type.normalize (apply ctx r1)) (Type.normalize (apply ctx r2))
    go _ (Type.Effects' es1) (Type.Effects' es2) =
      void $ subAbilities ((,) Nothing <$> es1) es2
    go _ t t2@(Type.Effects' _) | expand t = subtype (Type.effects (loc t) [t]) t2
    go _ t@(Type.Effects' _) t2 | expand t2 = subtype t (Type.effects (loc t2) [t2])
    go ctx _ _ = failWith $ TypeMismatch ctx

    goRecord :: Context v loc -> Type v loc -> Type v loc -> M v loc ()
    goRecord ctx r1@(Type.Record' fb1 fields1) r2@(Type.Record' fb2 fields2)
      -- A field r2 requires that r1 doesn't have is normally a hard error, but
      -- when r1 is an open record whose row is still an unsolved variable, r1 can
      -- grow to include it: the row variable stands for fields we don't know
      -- about yet, and solving it is the same growth `checkPattern` does when a
      -- record pattern needs a field the scrutinee doesn't have yet.
      --
      -- Without this, a *second* update of the same record is rejected once the
      -- first one has sealed its field set: `{f1: t | r} <: {f2: u | r'}`
      -- grows `r` to `{f2: u | r1}`. The retry below sees a record whose fields
      -- include everything r2 asks for, so it terminates.
      | not (Map.null missing),
        Type.HasExtraFields (Type.Var' (TypeVar.Existential b v)) <- fb1,
        isExistentialIn ctx v,
        -- An opened row can't gain fields the opened row didn't
        -- mention; it falls through to the missing-field error below.
        not (isOpenedRow v) = do
          rowV <- extendExistential Var.inferRecordRowType
          let loc1 = loc r1
              grown =
                Type.record
                  loc1
                  (Type.HasExtraFields (existentialp loc1 rowV))
                  missing
          instantiateL b v (Type.normalize grown)
          ctx' <- getContext
          go ctx' r1 r2
      | otherwise = do
          leftover <-
            Align.align fields1 fields2
              & Map.traverseWithKey
                ( \fieldName -> \case
                    -- An extra field is only a problem when r2 is closed; when it
                    -- is open the field flows into the row comparison below.
                    This t1 -> case fb2 of
                      Type.NoExtraFields -> failWith $ UnexpectedRecordField fieldName t1 r2 r1
                      Type.HasExtraFields _ -> pure (Just t1)
                    -- A missing field is always an error (the growth case above
                    -- already handled a row that could grow).
                    That t2 -> failWith $ MissingRecordField fieldName t2 r1 r2
                    These t1 t2 -> subtype t1 t2 $> Nothing
                )
              <&> Map.mapMaybe id
          -- The rows subtype: the leftover fields plus r1's row must be a subtype
          -- of r2's row (a closed record stands for an empty row), so
          -- `{x | rest} <: {x | other}` becomes `rest <: other` and
          -- `{x | rest} <: {x}` becomes `rest <: {}`.
          let lhsRow = case (fb1, Map.null leftover) of
                (Type.HasExtraFields rest, True) -> rest
                (Type.NoExtraFields, True) -> Type.record (loc r1) Type.NoExtraFields Map.empty
                (fb, False) -> Type.record (loc r1) fb leftover
              rhsRow = case fb2 of
                Type.HasExtraFields other -> other
                Type.NoExtraFields -> Type.record (loc r1) Type.NoExtraFields Map.empty
          when (not (isEmpty lhsRow && isEmpty rhsRow)) $ subtype lhsRow rhsRow
      where
        missing = Map.difference fields2 fields1
        isEmpty (Type.Record' Type.NoExtraFields fields) = Map.null fields
        isEmpty _ = False
    goRecord ctx _ _ = failWith $ TypeMismatch ctx

    expand :: Type v loc -> Bool
    expand t = case t of
      Type.Var' _ -> True
      Type.App' _ _ -> True
      Type.Ref' _ -> True
      _ -> False

equate :: (Var v) => (Ord loc) => Type v loc -> Type v loc -> M v loc ()
equate t1 t2 = scope (InEquate t1 t2) $ do
  ctx <- getContext
  guardWF ctx t1
  guardWF ctx t2
  equate0 t1 t2
  where
    guardWF ctx t@(Type.Var' _)
      | not $ wellformedType ctx t =
          failWith (TypeMismatch ctx)
    guardWF _ _ = pure ()

equate0 ::
  (Var v) =>
  (Ord loc) =>
  Type v loc ->
  Type v loc ->
  M v loc ()
equate0 (Type.Ref' r1) (Type.Ref' r2) | r1 == r2 = pure ()
equate0 t1@(Type.Var' tv1) t2@(Type.Var' tv2)
  | TypeVar.Universal v1 <- tv1,
    TypeVar.Universal v2 <- tv2,
    v1 == v2 =
      pure ()
  | TypeVar.Existential b1 v1 <- tv1,
    TypeVar.Existential b2 v2 <- tv2 =
      if v1 == v2
        then pure ()
        else do
          ctx <- getContext
          if ordered ctx v1 v2
            then instantiateL b2 v2 t1
            else instantiateL b1 v1 t2
  | TypeVar.Existential b v1 <- tv1 =
      instantiateL b v1 t2
  | TypeVar.Existential b v2 <- tv2 =
      instantiateL b v2 t1
equate0 (Type.Forall' t01) (Type.Forall' t02) = do
  v <- ABT.freshen t02 freshenTypeVar
  markThenRetract0 v $ do
    v <- universal' () <$> extendUniversal v
    let t1 = ABT.bindInheritAnnotation t01 v
        t2 = ABT.bindInheritAnnotation t02 v
    equate t1 t2
equate0 (Type.App' x1 y1) (Type.App' x2 y2) = do
  equate x1 x2
  y1 <- applyM y1
  y2 <- applyM y2
  equate y1 y2
equate0 (Type.Arrow' i1 o1) (Type.Arrow' i2 o2) = do
  equate i1 i2
  o1 <- applyM o1
  o2 <- applyM o2
  equate o1 o2
equate0 (Type.Effect1' e1 a1) (Type.Effect1' e2 a2) = do
  equate e1 e2
  a1 <- applyM a1
  a2 <- applyM a2
  equate a1 a2
equate0 (Type.Var' (TypeVar.Existential b v)) t
  | notMember v (Type.freeVars t) =
      -- subtyping relaxes here, should equality
      instantiateL b v t
equate0 t (Type.Var' (TypeVar.Existential b v))
  | notMember v (Type.freeVars t) =
      -- subtyping relaxes here, should equality
      instantiateL b v t
equate0 (Type.Effects' es1) (Type.Effects' es2) =
  equateAbilities es1 es2
equate0 r1@(Type.Record' fb1 fields1) r2@(Type.Record' fb2 fields2) =
  do
    -- Equality is invariant, so unlike `subtype` an open record is not
    -- interchangeable with a closed one even when the fields line up.
    ctx <- getContext
    case (fb1, fb2) of
      (Type.NoExtraFields, Type.NoExtraFields) -> pure ()
      (Type.HasExtraFields row1, Type.HasExtraFields row2) -> equate row1 row2
      _ -> failWith $ TypeMismatch ctx
    Align.align fields1 fields2
      & Map.traverseWithKey
        ( \fieldName -> \case
            -- r1 has a field r2 doesn't, so r1 carries the extra one.
            This fieldType -> failWith $ UnexpectedRecordField fieldName fieldType r2 r1
            -- r1 lacks a field r2 has.
            That fieldType -> failWith $ MissingRecordField fieldName fieldType r1 r2
            These t1 t2 -> equate t1 t2
        )
      & void
equate0 y1 y2 = do
  subtype y1 y2
  y1 <- applyM y1
  y2 <- applyM y2
  -- performing the subtype check in both directions means
  -- the types must be equal
  subtype y2 y1

-- | Give an instantiated record its own row variable, mirroring how each field
-- gets a fresh existential. Returns the fresh existential together with the row
-- type it stands for, and the behavior to use in the instantiated record.
freshenRow ::
  (Var v, Ord loc) =>
  loc ->
  Type.RecordTail (Type v loc) ->
  M v loc (Maybe (v, Type v loc), Type.RecordTail (Type v loc))
freshenRow l fb = case fb of
  Type.HasExtraFields row@(Type.Var' _) -> do
    rv <- freshenVar (nameFrom Var.inferRecordFieldType row)
    pure (Just (rv, row), Type.HasExtraFields (existentialp l rv))
  _ -> pure (Nothing, fb)

-- | Instantiate the given existential such that it is
-- a subtype of the given type, updating the context
-- in the process.
instantiateL :: (Var v, Ord loc) => B.Blank loc -> v -> Type v loc -> M v loc ()
instantiateL _ v t | debugEnabled && traceShow ("instantiateL" :: String, v, t) False = undefined
instantiateL blank v (Type.stripIntroOuters -> t) =
  scope (InInstantiateL v t) $
    getContext >>= \ctx -> case Type.monotype t of
      Just t ->
        solve ctx v t >>= \case
          Just ctx -> setContext ctx -- InstLSolve
          Nothing -> go ctx
      Nothing -> go ctx
  where
    go ctx = case t of
      Type.Var' (TypeVar.Existential _ v2)
        | ordered ctx v v2 -> -- InstLReach (both are existential, set v2 = v)
            solve ctx v2 (Type.Monotype (existentialp (loc t) v))
              >>= maybe (failWith $ TypeMismatch ctx) setContext
      Type.Arrow' i o -> do
        -- InstLArr
        [i', o'] <- traverse freshenVar [nameFrom Var.inferInput i, nameFrom Var.inferOutput o]
        let s =
              Solved
                blank
                v
                ( Type.Monotype
                    ( Type.arrow
                        (loc t)
                        (existentialp (loc i) i')
                        (existentialp (loc o) o')
                    )
                )
        replaceContext
          (existential v)
          [existential o', existential i', s]
        instantiateR i B.Blank i' -- todo: not sure about this, could also be `blank`
        applyM o >>= instantiateL B.Blank o'
      Type.App' x y -> do
        -- analogue of InstLArr
        [x', y'] <- traverse freshenVar [nameFrom Var.inferTypeConstructor x, nameFrom Var.inferTypeConstructorArg y]
        let s =
              Solved
                blank
                v
                ( Type.Monotype
                    ( Type.app
                        (loc t)
                        (existentialp (loc x) x')
                        (existentialp (loc y) y')
                    )
                )
        replaceContext
          (existential v)
          [existential y', existential x', s]
        applyM x >>= instantiateL B.Blank x'
        applyM y >>= instantiateL B.Blank y'
      Type.Record' fb fields -> do
        -- For now, treat record instantiation similarly to a Constructor Application,
        -- we require that record types match exactly, no record field subsets are allowed yet.
        -- First generate a new var and existential for each field's type
        (fieldVars, fieldExistentials) <-
          for
            fields
            ( \tp -> do
                v' <- freshenVar (nameFrom Var.inferRecordFieldType tp)
                pure $ (v', existentialp (loc tp) v')
            )
            <&> Align.unzip
        let recordLoc = ABT.annotation t
        (mRow, fb') <- freshenRow (loc t) fb
        -- We can assert that the result type is equal to the record filled with the existentials
        let solved = Solved blank v (Type.Monotype (Type.record recordLoc fb' fieldExistentials))
        -- Now, update the context, replacing the existential of the current var to
        -- include the new field existentials and the solved type, which depends on them.
        replaceContext
          (existential v)
          ((existential <$> Map.elems fieldVars) <> foldMap (\(rv, _) -> [existential rv]) mRow <> [solved])
        -- Finally, instantiate each field type to the corresponding existential
        -- Any missing fields are simply not instantiated
        for_ (Align.zip fields fieldVars) \(fieldTyp, fieldVar) ->
          applyM fieldTyp >>= instantiateL B.Blank fieldVar
        for_ mRow \(rv, rowTyp) ->
          applyM rowTyp >>= instantiateL B.Blank rv
      Type.Effect1' es vt -> do
        es' <- freshenVar Var.inferAbility
        vt' <- freshenVar Var.inferOther
        let t' =
              Type.effect1
                (loc t)
                (existentialp (loc es) es')
                (existentialp (loc vt) vt')
            s = Solved blank v (Type.Monotype t')
        replaceContext
          (existential v)
          [existential es', existential vt', s]
        applyM es >>= instantiateL B.Blank es'
        applyM vt >>= instantiateL B.Blank vt'
      Type.Effects' es -> do
        es' <- traverse (\e -> freshenVar (nameFrom Var.inferAbility e)) es
        let locs = loc <$> es
            t' = Type.effects (loc t) (uncurry existentialp <$> locs `zip` es')
            s = Solved blank v $ Type.Monotype t'
        replaceContext
          (existential v)
          ((existential <$> es') ++ [s])
        Foldable.for_ (es' `zip` es) $ \(e', e) ->
          applyM e >>= instantiateL B.Blank e'
      Type.Forall' body -> do
        -- InstLIIL
        v0 <- ABT.freshen body freshenTypeVar
        markThenRetract0 v0 $ do
          v1 <- extendUniversal v0
          instantiateL B.Blank v (ABT.bindInheritAnnotation body (universal' () v1))
      _ -> failWith $ TypeMismatch ctx

nameFrom :: (Var v) => v -> Type v loc -> v
nameFrom _ (Type.Var' v) = TypeVar.underlying (Var.reset v)
nameFrom ifNotVar _ = ifNotVar

refineEffectVar ::
  (Var v) =>
  (Ord loc) =>
  loc ->
  [Type v loc] ->
  B.Blank loc ->
  v ->
  Type v loc ->
  M v loc ()
refineEffectVar _ es _ v _
  | debugShow ("refineEffectVar" :: Text, es, v) = undefined
refineEffectVar _ [] _ _ _ = pure ()
refineEffectVar l es blank v tv
  | ev <- TypeVar.Existential blank v,
    any (\e -> ev `Set.member` Type.freeVars e) es =
      getContext >>= failWith . AbilityCheckFailure [tv] es
  | otherwise = do
      slack <- freshenVar Var.inferAbility
      evs <- traverse (\e -> freshenVar (nameFrom Var.inferAbility e)) es
      let locs = loc <$> es
          es' = zipWith existentialp locs evs
          t' = Type.effects l (existentialp l slack : es')
          s = Solved blank v (Type.Monotype t')
          vs = existential slack : fmap existential evs
      replaceContext (existential v) (vs ++ [s])
      Foldable.for_ (es `zip` evs) $ \(e, ev) ->
        getContext >>= \ctx -> instantiateR (apply ctx e) B.Blank ev

-- | Instantiate the given existential such that it is
-- a supertype of the given type, updating the context
-- in the process.
instantiateR :: (Var v, Ord loc) => Type v loc -> B.Blank loc -> v -> M v loc ()
instantiateR t _ v | debugEnabled && traceShow ("instantiateR" :: String, t, v) False = undefined
instantiateR (Type.stripIntroOuters -> t) blank v =
  scope (InInstantiateR t v) $
    getContext >>= \ctx -> case Type.monotype t of
      Just t ->
        solve ctx v t >>= \case
          Just ctx -> setContext ctx -- InstRSolve
          Nothing -> go ctx
      Nothing -> go ctx
  where
    go ctx = case t of
      Type.Var' (TypeVar.Existential _ v2)
        | ordered ctx v v2 -> -- InstRReach (both are existential, set v2 = v)
            solve ctx v2 (Type.Monotype (existentialp (loc t) v))
              >>= maybe (failWith $ TypeMismatch ctx) setContext
      Type.Arrow' i o -> do
        -- InstRArrow
        [i', o'] <- traverse freshenVar [nameFrom Var.inferInput i, nameFrom Var.inferOutput o]
        let s =
              Solved
                blank
                v
                ( Type.Monotype
                    ( Type.arrow
                        (loc t)
                        (existentialp (loc i) i')
                        (existentialp (loc o) o')
                    )
                )
        replaceContext
          (existential v)
          [existential o', existential i', s]
        ctx <- instantiateL B.Blank i' i >> getContext
        instantiateR (apply ctx o) B.Blank o'
      Type.App' x y -> do
        -- analogue of InstRArr
        -- example foo a <: v' will
        -- 1. create foo', a', add these to the context
        -- 2. add v' = foo' a' to the context
        -- 3. recurse to refine the types of foo' and a'
        [x', y'] <- traverse freshenVar [nameFrom Var.inferTypeConstructor x, nameFrom Var.inferTypeConstructorArg y]
        let s = Solved blank v (Type.Monotype (Type.app (loc t) (existentialp (loc x) x') (existentialp (loc y) y')))
        replaceContext (existential v) [existential y', existential x', s]
        applyM x >>= \x -> instantiateR x B.Blank x'
        applyM y >>= \y -> instantiateR y B.Blank y'
      Type.Record' fb fields -> do
        -- For now, treat record instantiation similarly to a Constructor Application
        --
        -- { name : n } <: v' will
        -- 1. create result', n', add these to the context
        -- 2. add result' = { name : n' } to the context
        -- 3. recurse to refine the type of n'
        (fieldVars, fieldExistentials) <-
          for
            fields
            ( \tp -> do
                v' <- freshenVar (nameFrom Var.inferRecordFieldType tp)
                pure $ (v', existentialp (loc tp) v')
            )
            <&> Align.unzip
        let recordLoc = ABT.annotation t
        (mRow, fb') <- freshenRow (loc t) fb
        -- We can assert that the result type is equal to the record filled with the existentials
        let solved = Solved blank v (Type.Monotype (Type.record recordLoc fb' fieldExistentials))
        -- Now, update the context, replacing the existential of the current var to
        -- include the new field existentials and the solved type, which depends on them.
        replaceContext
          (existential v)
          ((existential <$> Map.elems fieldVars) <> foldMap (\(rv, _) -> [existential rv]) mRow <> [solved])
        -- Finally, instantiate each field type to the corresponding existential.
        -- Note this is the R direction, matching the surrounding function; the
        -- two agree for monotype fields but not for arrow- or forall-typed ones.
        for_ (Align.zip fields fieldVars) \(fieldTyp, fieldVar) ->
          applyM fieldTyp >>= \fieldTyp -> instantiateR fieldTyp B.Blank fieldVar
        for_ mRow \(rv, rowTyp) ->
          applyM rowTyp >>= \rowTyp -> instantiateR rowTyp B.Blank rv
      Type.Effect1' es vt -> do
        es' <- freshenVar (nameFrom Var.inferAbility es)
        vt' <- freshenVar (nameFrom Var.inferTypeConstructorArg vt)
        let t' =
              Type.effect1
                (loc t)
                (existentialp (loc es) es')
                (existentialp (loc vt) vt')
            s = Solved blank v (Type.Monotype t')
        replaceContext
          (existential v)
          [existential es', existential vt', s]
        applyM es >>= \es -> instantiateR es B.Blank es'
        applyM vt >>= \vt -> instantiateR vt B.Blank vt'
      Type.Effects' es -> do
        es' <- traverse (\e -> freshenVar (nameFrom Var.inferAbility e)) es
        let locs = loc <$> es
            t' = Type.effects (loc t) (uncurry existentialp <$> locs `zip` es')
            s = Solved blank v $ Type.Monotype t'
        replaceContext
          (existential v)
          ((existential <$> es') ++ [s])
        Foldable.for_ (es `zip` es') $ \(e, e') -> do
          ctx <- getContext
          instantiateR (apply ctx e) B.Blank e'
      Type.Forall' body -> do
        -- InstRAIIL
        x' <- ABT.freshen body freshenTypeVar
        markThenRetract0 x' $ do
          extendContext (existential x')
          instantiateR (ABT.bindInheritAnnotation body (existential' () B.Blank x')) B.Blank v
      _ -> failWith $ TypeMismatch ctx

-- | solve (ΓL,α^,ΓR) α τ = (ΓL,α^ = τ,ΓR)
-- Solve the given existential variable to the given monotype.
-- If the given monotype is not well-formed at the context location
-- where the existential variable is introduced, return `Nothing`.
-- Fail with type mismatch if the existential is already solved to something else.
-- Fail with a compiler bug if the existential does not appear in the context at all.
solve :: (Var v, Ord loc) => Context v loc -> v -> Monotype v loc -> M v loc (Maybe (Context v loc))
solve ctx v t = case lookupSolved ctx v of
  Just t2 ->
    -- okay to solve something again if it's to an identical type
    if same t t2
      then pure (Just ctx)
      else failWith $ TypeMismatch ctx
    where
      same t1 t2 = apply ctx (Type.getPolytype t1) == apply ctx (Type.getPolytype t2)
  Nothing -> case (Ctx.lookupElement v ctx, Ctx.scopeOf v ctx) of
    (Just (Existential blank _), Just sc)
      | wellformedTypeIn sc ctx (Type.getPolytype t) ->
          either (compilerCrash . explainRejected) (pure . Just) (Ctx.replace v [Solved blank v t] ctx)
      | otherwise -> pure Nothing
    _ -> compilerCrash $ UnknownExistentialVariable v ctx

expandAbilities ::
  (Var v) => (Ord loc) => [Type v loc] -> M v loc [Type v loc]
expandAbilities =
  fmap (concatMap Type.flattenEffects) . traverse applyM

expandWanted ::
  (Var v) => (Ord loc) => Wanted v loc -> M v loc (Wanted v loc)
expandWanted =
  (fmap . concatMap) (\(l, es) -> (,) l <$> Type.flattenEffects es)
    . (traverse . traverse) applyM

matchConcrete ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  [Type v loc] ->
  [Type v loc] ->
  [Type v loc] ->
  M v loc ([Type v loc], [Type v loc])
matchConcrete common acc [] _ = pure (reverse acc, common)
matchConcrete common acc (l : ls) rs
  | Just v <- find (headMatch l) common = do
      equate v l
      ls <- expandAbilities ls
      rs <- expandAbilities rs
      matchConcrete common acc ls rs
  | Just v <- find (headMatch l) rs = do
      equate v l
      ls <- expandAbilities ls
      rs <- expandAbilities rs
      matchConcrete (l : common) acc ls rs
  | otherwise = matchConcrete common (l : acc) ls rs

-- Matches a concrete sequence of wanted abilities against a similar
-- sequence of available abilities. Since abilities cannot occur in a
-- set multiple times, every occurrence in the wanted and available
-- abilities must unify, so we unify them here. This can cause variables
-- in both the wanted and available abilities to become solved.
--
-- The result is the wanted abilities that do not occur directly in the
-- available abilities.
pruneConcrete ::
  (Var v) =>
  (Ord loc) =>
  (Maybe (Term v loc) -> Type v loc -> M v loc ()) ->
  Wanted v loc ->
  [Type v loc] ->
  M v loc (Wanted v loc)
pruneConcrete missing = go []
  where
    go wacc [] _ = pure (reverse wacc)
    go wacc ((loc, w) : ws) have
      | Just v <- find (headMatch w) have = do
          subtype v w `orElse` missing loc w
          ws <- expandWanted ws
          have <- expandAbilities have
          go wacc ws have
      | otherwise = go ((loc, w) : wacc) ws have

-- Checks whether any of the abilities available in `have` are not
-- necessary for a list of wanted abilities. If so, this may indicate
-- that a handler will result in quadratic behavior.
checkConcreteAbilitySubset ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  [Type v loc] ->
  Bool
checkConcreteAbilitySubset [] have = any (not . abstract) have
  where
    abstract (Type.Var' _) = True
    abstract _ = False
checkConcreteAbilitySubset ((_loc, w) : want) have =
  checkConcreteAbilitySubset want have'
  where
    have'
      | (hpre, _ : hpost) <- break (headMatch w) have = hpre ++ hpost
      | otherwise = have

matchVariables ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  [Type v loc] ->
  [Type v loc] ->
  [Type v loc] ->
  ([Type v loc], [Type v loc], [Type v loc])
matchVariables com acc (l : ls) rs
  | isExistential l && any (== l) rs =
      matchVariables (l : com) acc (filter (/= l) ls) (filter (/= l) rs)
  | otherwise = matchVariables com (l : acc) ls rs
  where
    isExistential (Type.Var' TypeVar.Existential {}) = True
    isExistential _ = False
matchVariables com acc [] rs = (com, reverse acc, rs)

pruneVariables ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  Wanted v loc ->
  M v loc (Wanted v loc)
pruneVariables acc [] = pure $ reverse acc
pruneVariables acc ((loc, v) : vs) = do
  discard <- defaultAbility v
  vs <- expandWanted vs
  if discard
    then pruneVariables acc vs
    else pruneVariables ((loc, v) : acc) vs

pruneAbilities ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  [Type v loc] ->
  M v loc (Bool, Wanted v loc)
pruneAbilities want0 have0
  | debugShow ("pruneAbilities" :: Text, want0, have0) = undefined
pruneAbilities want0 have0 = do
  pwant <- fixpoint want0 have0
  want <- expandWanted want0
  have <- expandAbilities have0
  pure (checkConcreteAbilitySubset want have, pwant)
  where
    fixpoint want have = do
      pwant <- pruneConcrete missing want have
      if pwant /= want
        then do
          want <- expandWanted pwant
          have <- expandAbilities have
          fixpoint want have
        else
          if dflt
            then expandWanted =<< pruneVariables [] pwant
            else pure pwant

    missing loc w = maybe id (scope . InSynthesize) loc $ do
      ctx <- getContext
      failWith $
        AbilityCheckFailure
          (Type.flattenEffects . apply ctx =<< have0)
          [w]
          ctx

    dflt = not $ any isExistential have0

isExistential :: Type v loc -> Bool
isExistential (Type.Var' TypeVar.Existential {}) = True
isExistential _ = False

matchAbilities ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  [Type v loc] ->
  M v loc ([Type v loc], [Type v loc], [Type v loc])
matchAbilities ls0 rs0 = do
  (ls, com) <- matchConcrete [] [] ls0 rs0
  rs <- expandAbilities rs0
  (rs, _) <- matchConcrete com [] rs ls
  ls <- expandAbilities ls
  if ls /= ls0 || rs /= rs0
    then matchAbilities ls rs
    else pure $ matchVariables [] [] ls rs

equateAbilities ::
  (Var v) =>
  (Ord loc) =>
  [Type v loc] ->
  [Type v loc] ->
  M v loc ()
equateAbilities abs1 abs2
  | debugShow ("equateAbilities" :: Text, abs1, abs2) = undefined
equateAbilities ls rs =
  matchAbilities ls rs >>= \(com, ls, rs) ->
    let (vls, cls) = partition isExistential ls
        (vrs, crs) = partition isExistential rs
        mlSlack
          | [t@(Type.Var' (TypeVar.Existential b v))] <- vls =
              Just (loc t, b, v)
          | otherwise = Nothing
        mrSlack
          | [t@(Type.Var' (TypeVar.Existential b v))] <- vrs =
              Just (loc t, b, v)
          | otherwise = Nothing
     in case liftA2 (,) mlSlack mrSlack of
          Just ((ll, bl, lSlack), (lr, br, rSlack)) ->
            refine True [(ll, bl, lSlack), (lr, br, rSlack)] [crs, cls]
          _
            | [t@(Type.Var' (TypeVar.Existential bc cv))] <- com,
              null vls,
              null vrs ->
                refine True [(loc t, bc, cv)] [cls ++ crs]
            | [] <- com, null rs, null cls -> for_ vls defaultAbility
            | [] <- com, null ls, null crs -> for_ vrs defaultAbility
            | [] <- com, Just pl <- mlSlack, null cls -> refine False [pl] [rs]
            | [] <- com, Just pr <- mrSlack, null crs -> refine False [pr] [ls]
            | otherwise -> getContext >>= failWith . AbilityEqFailure ls rs
  where
    refine common lbvs ess = do
      cv <- traverse freshenVar cn
      ctx <- getContext
      let (_, _, early) = minimumBy (cmp ctx) lbvs
          frsh e = freshenVar (nameFrom Var.inferAbility e)
      vss <- (traverse . traverse) frsh ess
      let evss = zipWith zip ess vss
          p ((_, _, u), _) = u == early
          bigList = case break p $ zip lbvs vss of
            (l, x : r) -> x : l ++ r
            _ -> error "impossible"
      for_ bigList $ \((l, b, v), us) ->
        let pre
              | v == early = fmap existential $ cv ++ join vss
              | otherwise = []
            t = Type.effects l (fmap (existentialp l) $ cv ++ us)
            s = Solved b v (Type.Monotype t)
         in replaceContext (existential v) (pre ++ [s])
      Foldable.for_ evss $ \evs -> Foldable.for_ evs $ \(e, v) ->
        getContext >>= \ctx -> instantiateR (apply ctx e) B.Blank v
      where
        cmp ctx (_, _, u) (_, _, v)
          | u == v = EQ
          | ordered ctx u v = LT
          | otherwise = GT
        cn | common = [Var.inferAbility] | otherwise = []

-- Does a subtyping check between the wanted abilities and the abilities
-- we have available. The boolean result indicates whether the concrete
-- wanted abilities were a _proper_ subset of the concrete abilities we
-- have, which could be suspicious in some situations.
subAbilities ::
  (Var v) =>
  (Ord loc) =>
  Wanted v loc ->
  [Type v loc] ->
  M v loc Bool
subAbilities want have
  | debugShow ("subAbilities" :: Text, want, have) = undefined
subAbilities want have = do
  want <- expandWanted want
  have <- expandAbilities have
  (extra, want) <- traverse expandWanted =<< pruneAbilities want have
  have <- expandAbilities have
  scope
    (InSubAbilities (snd <$> want) have)
    case (want, mapMaybe ex have) of
      ([], _) -> pure extra
      (want@((_, w) : _), [(b, ve, tv)]) ->
        extra <$ refineEffectVar (loc w) (snd <$> want) b ve tv
      ((src, w) : _, _) -> die src w
  where
    ex t@(Type.Var' (TypeVar.Existential b v)) = Just (b, v, t)
    ex _ = Nothing
    die src w = maybe id (scope . InSynthesize) src do
      ctx <- getContext
      failWith $
        AbilityCheckFailure
          (Type.flattenEffects . apply ctx =<< have)
          [w]
          ctx

-- This function deals with collecting up a list of used abilities
-- during inference. Example: when inferring `x -> Stream.emit 42`, an
-- ambient existential `e` ability is created for the lambda.  In the
-- body of the lambda, requests are made for various abilities and
-- this branch finds the first unsolved ambient ability, `e`, and
-- solves that to `{r, e'}` where `e'` is another fresh existential.
-- In this way, a lambda whose body uses multiple effects can be
-- inferred properly.
subAmbient ::
  (Var v) =>
  (Ord loc) =>
  M v loc () ->
  [Type v loc] ->
  Type v loc ->
  M v loc ()
subAmbient die ambient r
  -- find unsolved existential, 'e, that appears in ambient
  | (b, e') : _ <- unsolveds = do
      -- introduce fresh existential 'e2 to context
      e2' <- extendExistential e'
      let et2 = Type.effects (loc r) [r, existentialp (loc r) e2']
      instantiateR et2 b e' `orElse` die
  | otherwise = die
  where
    unsolveds = (ambient >>= Type.flattenEffects >>= vars)
    vars (Type.Var' (TypeVar.Existential b v)) = [(b, v)]
    vars _ = []

abilityCheckSingle ::
  (Var v) =>
  (Ord loc) =>
  M v loc () ->
  [Type v loc] ->
  Type v loc ->
  M v loc ()
abilityCheckSingle die ambient r
  -- Look in ambient for exact match of head of `r`
  --   Ex: given `State Nat`, `State` is the head
  --   Ex: given `IO`,        `IO` is the head
  --   Ex: given `a`, where there's an exact variable
  -- If yes for `a` in ambient, do `subtype a r` and done.
  | Just a <- find (headMatch r) ambient =
      subtype a r `orElse` die
  -- It's an unsolved existential, instantiate it to all of ambient
  | Type.Var' tv@(TypeVar.Existential b v) <- r =
      let et2 = Type.effects (loc r) ambient
          acyclic
            | Set.member tv (Type.freeVars et2) =
                -- just need to trigger `orElse` in this case
                getContext >>= failWith . TypeMismatch
            | otherwise = instantiateR et2 b v
       in -- instantiate it to `{}` if can't cover all of ambient
          acyclic
            `orElse` instantiateR (Type.effects (loc r) []) b v
            `orElse` die
  | otherwise = subAmbient die ambient r

headMatch :: (Var v) => (Ord loc) => Type v loc -> Type v loc -> Bool
headMatch (Type.App' f _) (Type.App' f2 _) = headMatch f f2
headMatch r r2 = r == r2

abilityCheck' ::
  (Var v) => (Ord loc) => [Type v loc] -> [Type v loc] -> M v loc ()
abilityCheck' ambient0 requested0 = go ambient0 requested0
  where
    go _ [] = pure ()
    go ambient0 (r0 : rs) =
      applyM r0 >>= \case
        Type.Effects' es -> go ambient0 (es ++ rs)
        r -> do
          ambient <-
            concatMap Type.flattenEffects
              <$> traverse applyM ambient0
          abilityCheckSingle die ambient r
          go ambient rs

    die = do
      ctx <- getContext
      failWith $
        AbilityCheckFailure
          (apply ctx <$> ambient0)
          (apply ctx <$> requested0)
          ctx

verifyDataDeclarations :: (Var v, Ord loc) => DataDeclarations v loc -> Result v loc ()
verifyDataDeclarations decls = forM_ (Map.toList decls) $ \(_ref, decl) -> do
  let ctors = DD.constructors decl
  forM_ ctors $ \(_ctorName, typ) -> verifyClosed typ id

-- | public interface to the typechecker
--
-- 'givens' is the initial lexical given environment seeded from the
-- caller's top-level @given@ declarations. Every binding form
-- ('Lam', 'Let1', 'LetRec', match arm) saves and restores it via
-- 'withLexicalGivens'.
synthesizeClosed ::
  (BuiltinAnnotation loc, Var v, Ord loc, Show loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  PrettyPrintEnv ->
  PatternMatchCoverageCheckAndKindInferenceSwitch ->
  Map Reference [Variance] ->
  [Type v loc] ->
  -- | Initial lexical given environment (top-level givens in scope).
  Map Reference (Type v loc) ->
  -- | Parser-collected names of @given@-bound variables. The letrec /
  -- let predicates consult this instead of inspecting type shape so
  -- premise-free givens are recognised.
  Set v ->
  TL.TypeLookup v loc ->
  Term v loc ->
  Result v loc (Type v loc)
synthesizeClosed ppe pmcSwitch vars abilities givens gbs lookupType term0 =
  let datas = TL.dataDecls lookupType
      effects = TL.effectDecls lookupType
      term = annotateRefs (TL.typeOfTerm' lookupType) term0
   in case term of
        Left missingRef ->
          compilerCrashResult (UnknownTermReference missingRef)
        Right term -> run ppe pmcSwitch vars datas effects $ do
          -- Seed the lexical given environment from the caller before
          -- recursing into the term. The save/restore in every binder
          -- preserves this seed at the outermost lexical scope.
          modEnv (\e -> e {lexicalGivens = givens, givenBindings = gbs})
          liftResult $
            verifyDataDeclarations datas
              *> verifyDataDeclarations (DD.toDataDecl <$> effects)
              *> verifyClosedTerm term
          doKindInference ppe datas effects term
          synthesizeClosed' abilities term

doKindInference ::
  ( Var v,
    Ord loc,
    BuiltinAnnotation loc,
    Show loc
  ) =>
  PrettyPrintEnv ->
  DataDeclarations v loc ->
  Map Reference (EffectDeclaration v loc) ->
  Term v loc ->
  MT v loc (Result v loc) ()
doKindInference ppe datas effects term = do
  getPatternMatchCoverageCheckAndKindInferenceSwitch >>= \case
    PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled -> pure ()
    PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled -> do
      let kindInferRes = do
            let decls = (Left <$> effects) <> (Right <$> datas)
            st <- KindInference.inferDecls ppe decls
            KindInference.kindCheckAnnotations ppe st (TypeVar.lowerTerm term)
      case kindInferRes of
        Left (ke Nel.:| _kes) -> failWith (KindInferenceFailure ke)
        Right () -> pure ()

verifyClosedTerm :: forall v loc. (Ord v) => Term v loc -> Result v loc ()
verifyClosedTerm t = do
  ok1 <- verifyClosed t id
  let freeTypeVars = Map.toList $ Term.freeTypeVarAnnotations t
      reportError (v, locs) = for_ locs $ \loc ->
        typeError (UnknownSymbol loc (TypeVar.underlying v))
  for_ freeTypeVars reportError
  when (not ok1 || (not . null) freeTypeVars) $ compilerBug (OtherBug "impossible")

verifyClosed :: (Traversable f, Ord v) => ABT.Term f v a -> (v -> v2) -> Result v2 a Bool
verifyClosed t toV2 =
  let isBoundIn v t = Set.member v (snd (ABT.annotation t))
      loc t = fst (ABT.annotation t)
      go t@(ABT.Var' v) | not (isBoundIn v t) = typeError (UnknownSymbol (loc t) $ toV2 v)
      go _ = pure True
   in all id <$> ABT.foreachSubterm go (ABT.annotateBound t)

annotateRefs ::
  (Applicative f, Var v) =>
  (Reference -> f (Type.Type v loc)) ->
  Term v loc ->
  f (Term v loc)
annotateRefs synth = ABT.visit f
  where
    f r@(Term.Ref' h) = Just (Term.ann ra (Term.ref ra h) <$> (ge <$> synth h))
      where
        ra = ABT.annotation r
        ge t = ABT.vmap TypeVar.Universal $ t
    f _ = Nothing

run ::
  (Var v, Ord loc, Functor f) =>
  PrettyPrintEnv ->
  PatternMatchCoverageCheckAndKindInferenceSwitch ->
  Map Reference [Variance] ->
  DataDeclarations v loc ->
  EffectDeclarations v loc ->
  MT v loc f a ->
  f a
run ppe pmcSwitch vars datas effects m =
  fmap fst
    . runM m ppe pmcSwitch vars datas effects []
    -- The lexical given environment starts empty; 'synthesizeClosed'
    -- seeds it from the caller's top-level given set before invoking
    -- 'synthesizeClosed''. Every binding form then threads it via
    -- 'withLexicalGivens'.
    --
    -- 'givenBindings' likewise starts empty and is seeded from the
    -- parser side channel by 'synthesizeClosed'.
    $ Env 1 context0 Map.empty Set.empty

synthesizeClosed' ::
  (Var v, Ord loc, Semigroup loc, Ann.IsLoweredAnn loc) =>
  [Type v loc] ->
  Term v loc ->
  M v loc (Type v loc)
synthesizeClosed' abilities term = do
  -- save current context, for restoration when done
  ctx0 <- getContext
  setContext context0
  (t, ctx) <- markThenRetract (Var.named "start") $ do
    -- retract will cause notes to be written out for
    -- any `Blank`-tagged existentials passing out of scope
    (t, want) <- synthesize term
    scope (InSynthesize term) $
      t <$ subAbilities want abilities
  setContext ctx0 -- restore the initial context
  vars <- getVariances
  pure $ generalizeExistentials ctx vars t

-- Check if the given typechecking action succeeds.
succeeds :: M v loc a -> TotalM v loc Bool
succeeds m =
  MT \ppe pmccSwitch vars datas effects defs env ->
    case runM m ppe pmccSwitch vars datas effects defs env of
      Success _ _ -> Right (True, env)
      TypeError _ _ -> Right (False, env)
      CompilerBug bug _ _ -> Left bug

-- Check if `t1` is a subtype of `t2`. Doesn't update the typechecking context.
isSubtype' :: (Var v, Ord loc) => Type v loc -> Type v loc -> TotalM v loc Bool
isSubtype' type1 type2 = succeeds $ do
  let vars = Set.toList $ Set.union (ABT.freeVars type1) (ABT.freeVars type2)
  reserveAll (TypeVar.underlying <$> vars)
  appendContext (Var <$> vars)
  subtype type1 type2

-- See documentation at 'Unison.Typechecker.fitsScheme'
fitsScheme :: (Var v, Ord loc) => Type v loc -> Type v loc -> Either (CompilerBug v loc) Bool
fitsScheme type1 type2 = run PPE.empty PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled defaultVariances Map.empty Map.empty $
  succeeds $ do
    let vars = Set.toList $ Set.union (ABT.freeVars type1) (ABT.freeVars type2)
    reserveAll (TypeVar.underlying <$> vars)
    appendContext (Var <$> vars)
    type2 <- ungeneralize type2
    subtype type1 type2

-- `isRedundant userType inferredType` returns `True` if the `userType`
-- is equal "up to inferred abilities" to `inferredType`.
--
-- Example: `userType` is `Nat -> Nat`, `inferredType` is `∀ a . a ->{IO} a`.
--           In this case, the signature isn't redundant, and we return
--           `False`.
-- Example: `userType` is (`∀ a . a -> a`) and inferred is `∀ z e . z ->{e} z`.
--           In this case, the signature IS redundant, and we return `True`.
isRedundant ::
  (Var v, Ord loc) =>
  Type v loc ->
  Type v loc ->
  M v loc Bool
isRedundant userType0 inferredType0 = do
  ctx0 <- getContext
  -- the inferred type may have some unsolved existentials, which we generalize over
  -- before doing the comparison, otherwise it will just test equal to any
  -- concrete instantiation of those existentials. For instance, the
  -- inferred type `a -> a` for a existential `a` should get generalized
  -- to `∀ a . a -> a` before comparison to `Nat -> Nat`, otherwise the
  -- typechecker will solve `a = Nat` and call the types equal!
  userType <- existentializeArrows userType0
  inferredType <- generalizeExistentials' <$> applyM inferredType0
  -- We already know `inferred <: userType`, otherwise the user's given
  -- type would have caused the program not to typecheck! Ex: if user writes
  -- `: Nat -> Nat` when it has an inferred type of `a -> a`. So we only
  -- need to check the other direction to determine redundancy.
  (liftTotalM $ isSubtype' userType inferredType) <* setContext ctx0

-- Public interface to `isSubtype`
isSubtype ::
  (Var v, Ord loc) => Type v loc -> Type v loc -> Either (CompilerBug v loc) Bool
isSubtype t1 t2 =
  run PPE.empty PatternMatchCoverageCheckAndKindInferenceSwitch'Enabled defaultVariances Map.empty Map.empty (isSubtype' t1 t2)

isEqual ::
  (Var v, Ord loc) => Type v loc -> Type v loc -> Either (CompilerBug v loc) Bool
isEqual t1 t2 =
  (&&) <$> isSubtype t1 t2 <*> isSubtype t2 t1

instance (Monad f) => Monad (MT v loc f) where
  return = pure
  m >>= f = MT \ppe pmccSwitch vars datas effects defs env0 -> do
    (a, env1) <- runM m ppe pmccSwitch vars datas effects defs env0
    runM (f a) ppe pmccSwitch vars datas effects defs $! env1

instance (Monad f) => MonadFail.MonadFail (MT v loc f) where
  fail = error

instance (Monad f) => Applicative (MT v loc f) where
  pure a = MT (\_ _ _ _ _ _ env -> pure (a, env))
  (<*>) = ap

instance (Monad f) => MonadState (Env v loc) (MT v loc f) where
  get = MT \_ _ _ _ _ _ env -> pure (env, env)
  put env = MT \_ _ _ _ _ _ _ -> pure ((), env)

instance (MonadFix f) => MonadFix (MT v loc f) where
  mfix f = MT \ppe pmccSwitch v a b c d ->
    let res = mfix (\ ~(wubble, _finalenv) -> runM (f wubble) ppe pmccSwitch v a b c d)
     in res

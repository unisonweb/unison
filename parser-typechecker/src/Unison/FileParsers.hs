module Unison.FileParsers
  ( ShouldUseTndr (..),
    computeTypecheckingEnvironment,
    computeTypecheckingEnvironmentWithGivens,
    synthesizeFile,
    synthesizeFileWithGivens,
    synthesizeFileInNamespace,
  )
where

import Control.Lens
import Control.Monad.State (evalStateT)
import Data.Foldable qualified as Foldable
import Data.List (partition)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map qualified as Map
import Data.Ord (clamp)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Unison.ABT qualified as ABT
import Unison.Blank qualified as Blank
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.MainTerm qualified as MainTerm
import Unison.ConstructorReference qualified as ConstructorReference
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment qualified as NameSegment
import Unison.Names qualified as Names
import Unison.Names.ResolvesTo (ResolvesTo (..))
import Unison.Parser.Ann (Ann)
import Unison.Parser.Ann qualified as Ann
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference (TermReference, TypeReference)
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Result (CompilerBug (..), Note (..), ResultT, pattern Result)
import Unison.Result qualified as Result
import Unison.Syntax.Lexer (Pos (..))
import Unison.Syntax.Name qualified as Name (toText, unsafeParseText, unsafeParseVar)
import Unison.Syntax.Parser qualified as Parser
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.Context qualified as Context
import Unison.Typechecker.Extractor (RedundantTypeAnnotation)
import Unison.Typechecker.GivenElaboration qualified as GivenElaboration
import Unison.Typechecker.GivenFinish qualified as GivenFinish
import Unison.Typechecker.GivenGoal qualified as GivenGoal
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Typechecker.Variance qualified as Variance
import Unison.UnisonFile (definitionLocation)
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Defns (Defns (..), DefnsF)
import Unison.Util.List qualified as List
import Unison.Util.Map qualified as Map (upsert)
import Unison.Util.Relation (Relation)
import Unison.Util.Relation qualified as Rel
import Unison.Var (Var)
import Unison.Var qualified as Var
import Unison.WatchKind (WatchKind)
import Unison.WatchKind qualified as WK

type Term v = Term.Term v Ann

type Type v = Type.Type v Ann

type UnisonFile v = UF.UnisonFile v Ann

-- each round of TDNR emits its own TopLevelComponent notes, so we remove
-- duplicates (based on var name and location), preferring the later note as
-- that will have the latest typechecking info
convertNotes :: (Ord v) => Typechecker.Notes v ann -> Seq (Note v ann)
convertNotes (Typechecker.Notes bugs es is) =
  (CompilerBug . TypecheckerBug <$> bugs) <> (TypeError <$> es) <> (TypeInfo <$> Seq.fromList is')
  where
    is' = snd <$> List.uniqueBy' f ([(1 :: Word) ..] `zip` Foldable.toList is)
    f (_, Context.TopLevelComponent cs) = Right [v | (v, _, _) <- cs]
    f (i, _) = Left i

-- | Should we use type-directed name resolution?
data ShouldUseTndr m
  = ShouldUseTndr'No
  | ShouldUseTndr'Yes (Parser.ParsingEnv m)

-- | Load namespace dictionary types with the ordinary dependencies so inserted
-- references are available to core verification. Only file-level given names
-- shadow ambient aliases. Missing dictionary types are reported to the caller.
computeTypecheckingEnvironmentWithGivens ::
  (Var v, Monad m) =>
  ShouldUseTndr m ->
  [Type v] ->
  (DefnsF Set TermReference TypeReference -> m (TL.TypeLookup v Ann)) ->
  Map TermReference (Set Name) ->
  UnisonFile v ->
  m (Either (Set TermReference) (Typechecker.Env v Ann, [Given.Given v Ann]))
computeTypecheckingEnvironmentWithGivens tdnr abilities load names uf = do
  let shadowed = Set.fromList [Name.unsafeParseVar v | (v, ann, _) <- UF.termBindings uf, Ann.sourceRole ann == Just Ann.GivenBinder]
      references = Map.keysSet (Givens.withoutShadowedNames shadowed names)
  env <- computeTypecheckingEnvironment tdnr abilities (load . (Defns references mempty <>)) uf
  let types = TL.typeOfTerms (Typechecker.typeLookup env)
      missing = references `Set.difference` Map.keysSet types
      pool = [Given.givenFromType (Given.Global ref) Given.Ambient typ | ref <- Set.toList references, Just typ <- [Map.lookup ref types]]
  pure (if Set.null missing then Right (env, pool) else Left missing)

-- | Load the complete namespace pool, elaborate, and verify through one entry
-- point. Missing marked types are a located error, never a partial search pool.
synthesizeFileInNamespace ::
  (Var v, Monad m) =>
  ShouldUseTndr m ->
  [Type v] ->
  (DefnsF Set TermReference TypeReference -> m (TL.TypeLookup v Ann)) ->
  Map TermReference (Set Name) ->
  UnisonFile v ->
  m (Result.Result (Seq (Note v Ann)) (UF.TypecheckedUnisonFile v Ann))
synthesizeFileInNamespace tdnr abilities load names file = do
  prepared <- computeTypecheckingEnvironmentWithGivens tdnr abilities load names file
  pure $ case prepared of
    Right (env, pool) -> synthesizeFileWithGivens env pool file
    Left missing ->
      let location = Ann.Ann (Pos 1 1) (Pos 1 1)
          problem = Context.ImplicitGoalFailure location (GivenGoal.MissingGivenTypes missing)
       in Result.makeResult (Seq.singleton (TypeError (Context.ErrorNote problem mempty))) Nothing

-- | Compute a typechecking environment, given:
--
--     * Whether or not to use type-directed name resolution during type checking.
--     * The abilities that are considered to already have ambient handlers.
--     * A function to compute a @TypeLookup@ for the given set of type- or term-references.
--     * The parsing environment that was used to parse the parsed Unison file.
--     * The parsed Unison file for which the typechecking environment is applicable.
computeTypecheckingEnvironment ::
  forall m v.
  (Var v, Monad m) =>
  ShouldUseTndr m ->
  [Type v] ->
  (DefnsF Set TermReference TypeReference -> m (TL.TypeLookup v Ann)) ->
  UnisonFile v ->
  m (Typechecker.Env v Ann)
computeTypecheckingEnvironment shouldUseTndr ambientAbilities typeLookupf uf =
  case shouldUseTndr of
    ShouldUseTndr'No -> do
      tl <- typeLookupf (UF.dependencies uf)
      pure
        Typechecker.Env
          { ambientAbilities = ambientAbilities,
            typeLookup = tl,
            termsByShortname = Map.empty,
            freeNameToFuzzyTermsByShortName = Map.empty,
            topLevelComponents = Map.empty,
            variances = Variance.fromTypeLookup tl
          }
    ShouldUseTndr'Yes parsingEnv -> do
      let resolveName :: Name -> Relation Name (ResolvesTo Referent)
          resolveName =
            Names.resolveNameIncludingNames
              (Names.shadowing1 (Names.terms (UF.toNames uf)) (Names.terms (Parser.names parsingEnv)))
              localNames

          localNames = Set.map Name.unsafeParseVar (UF.toTermAndWatchNames uf)
          -- We exclude names from indirect dependencies for fuzzy searching during name resolution,
          -- that is dependencies under lib.*.lib for performance
          -- TODO: We may consider exposing user configuration to enable searching through indirect dependencies
          globalNamesShadowed = excludeNamesFromIndirectDeps $ Names.shadowing (UF.toNames uf) (Parser.names parsingEnv)
            where
              excludeNamesFromIndirectDeps = Names.filter (Name.classifyNameLocation >>> excludeIndirectDeps)
              excludeIndirectDeps = (\case Name.NameLocation'IndirectDep -> False; _otherwise -> True)

          freeNames :: [Name]
          freeNames =
            Name.unsafeParseVar <$> Set.toList (Term.freeVars $ UF.typecheckingTerm uf)

          possibleDepsExact :: [(Name, Name, ResolvesTo Referent)]
          possibleDepsExact = do
            freeName <- freeNames
            (name, ref) <- Rel.toList (resolveName freeName)
            [(name, freeName, ref)]

          getFreeNameDepsFuzzy :: Name -> [(Name, Name, ResolvesTo Referent)]
          getFreeNameDepsFuzzy freeName = do
            let wantedTopNFuzzyMatches = 3
            -- We use fuzzy matching by edit distance here because it is usually more appropriate
            -- than FZF-style fuzzy finding for offering suggestions for typos or other user errors.
            let fuzzyMatches =
                  take wantedTopNFuzzyMatches $
                    fuzzyFindByEditDistanceRanked globalNamesShadowed localNames freeName

            let names = fuzzyMatches ^.. each . _2
            let resolvedNames = Rel.toList . resolveName =<< names
            let getShortName longname = Name.unsafeParseText (NameSegment.toUnescapedText $ Name.lastSegment longname)

            map (\(longname, ref) -> (longname, getShortName longname, ref)) resolvedNames

          freeNameDepsFuzzy :: Map Name [(Name, Name, ResolvesTo Referent)]
          freeNameDepsFuzzy =
            Map.fromList [(freeName, getFreeNameDepsFuzzy freeName) | freeName <- freeNames]

          getPossibleRefs :: [(Name, Name, ResolvesTo Referent)] -> Defns (Set TermReference) (Set TypeReference)
          getPossibleRefs =
            List.foldl'
              ( \acc -> \case
                  (_, _, ResolvesToNamespace ref0) ->
                    case ref0 of
                      Referent.Con ref _ -> acc & over #types (Set.insert (ref ^. ConstructorReference.reference_))
                      Referent.Ref ref -> acc & over #terms (Set.insert ref)
                  (_, _, ResolvesToLocal _) -> acc
              )
              (Defns Set.empty Set.empty)

      typeLookup <-
        fmap
          (UF.declsToTypeLookup uf <>)
          ( typeLookupf
              ( UF.dependencies uf
                  <> getPossibleRefs possibleDepsExact
                  <> getPossibleRefs (join $ Map.elems freeNameDepsFuzzy)
              )
          )

      let getTermsByShortname :: [(Name, Name, ResolvesTo Referent)] -> Map Name [Either Name (Typechecker.NamedReference v Ann)]
          getTermsByShortname =
            List.foldl'
              ( \acc -> \case
                  (name, shortname, ResolvesToLocal _) -> let v = Left name in Map.upsert (maybe [v] (v :)) shortname acc
                  (name, shortname, ResolvesToNamespace ref) ->
                    case TL.typeOfReferent typeLookup ref of
                      Just ty ->
                        let v = Right (Typechecker.NamedReference name ty (Context.ReplacementRef ref))
                         in Map.upsert (maybe [v] (v :)) shortname acc
                      Nothing -> acc
              )
              Map.empty

      let termsByShortname = getTermsByShortname possibleDepsExact
      let freeNameToFuzzyTermsByShortName = Map.mapWithKey (\_ v -> getTermsByShortname v) freeNameDepsFuzzy

      pure
        Typechecker.Env
          { ambientAbilities,
            typeLookup,
            termsByShortname,
            freeNameToFuzzyTermsByShortName,
            topLevelComponents = Map.empty,
            variances = Variance.fromTypeLookup typeLookup
          }

-- | 'fuzzyFindByEditDistanceRanked' finds matches for the given 'name' within 'names' by edit distance.
--
-- Returns a list of 3-tuples composed of an edit-distance Score, a Name, and a List of term and type references.
--
-- Adapted from Unison.Server.Backend.fuzzyFind
--
-- TODO: Consider moving to Unison.Names
--
-- TODO: Take type similarity into account when ranking matches
fuzzyFindByEditDistanceRanked ::
  Names.Names ->
  Set Name ->
  Name ->
  [(Int, Name)]
fuzzyFindByEditDistanceRanked globalNames localNames name =
  let query =
        (Text.unpack . nameToText) name

      -- Use 'nameToTextFromLastNSegments' so edit distance is not biased towards shorter fully-qualified names
      -- and the name being queried is only partially qualified.
      fzfGlobalNames =
        Names.queryEditDistances nameToTextFromLastNSegments query globalNames
      fzfLocalNames =
        Names.queryEditDistances' nameToTextFromLastNSegments query localNames
      fzfNames = fzfGlobalNames ++ fzfLocalNames

      -- Keep only matches with a sufficiently low edit-distance score
      filterByScore = filter (\(score, _, _) -> score < maxScore)

      -- Prefer lower edit distances and then prefer shorter names by segment count
      rank (score, name, _) = (score, length $ Name.segments name)

      -- Remove dupes based on refs
      dedupe =
        List.nubOrdOn (\(_, _, refs) -> refs)

      dropRef = map (\(x, y, _) -> (x, y))

      refine =
        dropRef . dedupe . sortOn rank . filterByScore
   in refine fzfNames
  where
    nNameSegments = max 1 $ NonEmpty.length $ Name.segments name

    takeLast :: Int -> NonEmpty.NonEmpty a -> [a]
    takeLast n xs = NonEmpty.drop (NonEmpty.length xs - n) xs
    nameFromLastNSegments =
      Name.fromSegments
        . NonEmpty.fromList
        . takeLast nNameSegments
        . Name.segments

    -- Convert to lowercase for case-insensitive fuzzy matching
    nameToText = Text.toLower . Name.toText
    nameToTextFromLastNSegments = nameToText . nameFromLastNSegments

    ceilingDiv :: Int -> Int -> Int
    ceilingDiv x y = (x + 1) `div` y
    -- Expect edit distances (number of typos) to be about half the length of the name being queried
    -- But clamp max edit distance to work well with very short names
    -- and keep ranking reasonably fast when a verbose name is queried
    maxScore = clamp (3, 16) $ Text.length (nameToText name) `ceilingDiv` 2

synthesizeFile ::
  forall m v.
  (Monad m, Var v) =>
  Typechecker.Env v Ann ->
  UnisonFile v ->
  ResultT (Seq (Note v Ann)) m (UF.TypecheckedUnisonFile v Ann)
synthesizeFile env0 uf = do
  let term = UF.typecheckingTerm uf
      -- substitute Blanks for any remaining free vars in UF body
      tdnrTerm = Term.prepareTDNR term
      unisonFilePPE = PPE.makePPE (PPE.hqNamer 10 (Names.shadowing (UF.toNames uf) Builtin.names)) PPE.dontSuffixify
      Result notes mayType =
        evalStateT (Typechecker.synthesizeAndResolve unisonFilePPE env0) tdnrTerm
  -- If typechecking succeeded, reapply the TDNR decisions to user's term:
  Result.makeResult (convertNotes notes) mayType >>= \_typ -> do
    let infos = Foldable.toList $ Typechecker.infos notes
    (topLevelComponents :: [[(v, Term v, Type v)]]) <-
      let topLevelBindings :: Map v (Term v)
          topLevelBindings = Map.mapKeys Var.reset $ extractTopLevelBindings tdnrTerm
          extractTopLevelBindings :: (Term.Term v a -> Map v (Term.Term v a))
          extractTopLevelBindings (Term.LetRecNamedAnnotatedTop' True _ bs body) =
            Map.fromList (first snd <$> bs) <> extractTopLevelBindings body
          extractTopLevelBindings _ = Map.empty
          tlcsFromTypechecker :: [[(v, Type.Type v Ann, RedundantTypeAnnotation)]]
          tlcsFromTypechecker =
            List.uniqueBy'
              (fmap vars)
              [t | Context.TopLevelComponent t <- infos]
            where
              vars (v, _, _) = v
          addTypesToTopLevelBindings :: (v, c, c1) -> ResultT (Seq (Note v Ann)) m (v, Term v, c)
          addTypesToTopLevelBindings (v, typ, _redundant) = do
            tm <- case Map.lookup v topLevelBindings of
              Nothing -> Result.compilerBug $ Result.TopLevelComponentNotFound v term
              Just x -> pure x
            -- The Var.reset removes any freshening added during typechecking
            pure (Var.reset v, tm, typ)
       in traverse (traverse addTypesToTopLevelBindings) tlcsFromTypechecker
    let doTdnr = applyTdnrDecisions infos
    let doTdnrInComponent (v, t, tp) = (v, doTdnr t, tp)
    let tdnredTlcs =
          topLevelComponents
            & (fmap . fmap)
              ( \vtt ->
                  vtt
                    & doTdnrInComponent
                    & \(v, t, tp) -> (v, fromMaybe (error $ "Symbol from typechecked file not present in parsed file" <> show v) (definitionLocation v uf), t, tp)
              )
    finishFile uf tdnredTlcs
  where
    applyTdnrDecisions ::
      [Context.InfoNote v Ann] ->
      Term v ->
      Term v
    applyTdnrDecisions infos tdnrTerm = ABT.visitPure resolve tdnrTerm
      where
        decisions = Map.fromList [((Var.nameStr v, loc), replacement) | Context.Decision v loc replacement <- infos]
        -- resolve (v,loc) in a matching Blank to whatever `fqn` maps to in `names`
        resolve t = case t of
          Term.Blank' (Blank.Recorded (Blank.Resolve loc' name))
            | Just replacement <- Map.lookup (name, loc') decisions ->
                -- loc of replacement already chosen correctly by whatever made the
                -- Decision
                Just $ replacement
          _ -> Nothing

-- | Opt-in file elaboration. The lookup must include the ambient dictionaries
-- as well as the file's ordinary dependencies. Accept only verified core, with
-- the qualified public signatures and dependency groups produced after insertion.
synthesizeFileWithGivens ::
  (Monad m, Var v) =>
  Typechecker.Env v Ann ->
  [Given.Given v Ann] ->
  UnisonFile v ->
  ResultT (Seq (Note v Ann)) m (UF.TypecheckedUnisonFile v Ann)
synthesizeFileWithGivens env _ uf
  | Map.null (UF.terms uf) && null (UF.allWatches uf) =
      synthesizeFile env uf
synthesizeFileWithGivens env ambient uf =
  let term = UF.typecheckingTerm uf
      ppe = PPE.makePPE (PPE.hqNamer 10 (Names.shadowing (UF.toNames uf) Builtin.names)) PPE.dontSuffixify
   in case GivenElaboration.synthesize ppe env ambient term of
        Left problem -> Result.makeResult (convertNotes (GivenElaboration.errorNotes problem)) Nothing
        Right (verified, notes) -> do
          _ <- Result.makeResult (convertNotes notes) (Just ())
          located <- for (GivenFinish.components verified) $ traverse \(v, body, typ) ->
            case definitionLocation v uf of
              Nothing -> Result.compilerBug (TopLevelComponentNotFound v term)
              Just loc ->
                -- Internal ascriptions describe explicit core. Keep a root
                -- public annotation; hashing supplies the checked signature.
                let core = case body of
                      Term.Ann' inner signature -> Term.ann (ABT.annotation body) (Term.typeMap Type.toExplicitArrows inner) signature
                      _ -> Term.typeMap Type.toExplicitArrows body
                 in pure (v, loc, core, typ)
          finishFile uf located

-- Shared watch classification and validation for both checking entry points.
finishFile ::
  (Monad m, Var v) =>
  UnisonFile v ->
  [[(v, Ann, Term v, Type v)]] ->
  ResultT (Seq (Note v Ann)) m (UF.TypecheckedUnisonFile v Ann)
finishFile uf tdnredTlcs = do
  let (watches', terms') = partition isWatch tdnredTlcs
      isWatch = all (\(v, _, _, _) -> Set.member v watchedVars)
      watchedVars = Set.fromList [v | (v, _a, _) <- UF.allWatches uf]
      tlcKind [] = error "empty TLC, should never occur"
      tlcKind tlc@((v, _, _, _) : _) =
        let hasE :: WatchKind -> Bool
            hasE k = elem v . fmap (view _1) $ Map.findWithDefault [] k (UF.watches uf)
         in case Foldable.find hasE (Map.keys $ UF.watches uf) of
              Nothing -> error "wat"
              Just kind -> (kind, tlc)
      watchTlcs = map tlcKind watches'
  -- `run>` watches must have a type that fits `'{IO, Exception} a` (the same
  -- type the `run` command accepts), since they are forced during evaluation.
  -- The thunk itself typechecks as an ordinary pure binding, so we validate
  -- the inferred type here and emit a located type error if it doesn't fit.
  let badRunWatches =
        [ (loc, typ)
        | (WK.RunWatch, tlc) <- watchTlcs,
          (_v, loc, _tm, typ) <- tlc,
          not (Typechecker.fitsScheme typ (MainTerm.builtinMain loc))
        ]
  for_ badRunWatches \(loc, typ) ->
    Result.tell1 (TypeError (Context.ErrorNote (Context.RunWatchTypeMismatch loc typ) mempty))
  unless (null badRunWatches) empty
  pure $
    UF.typecheckedUnisonFile
      (UF.dataDeclarationsId uf)
      (UF.effectDeclarationsId uf)
      (UF.typeAliasesId uf)
      terms'
      watchTlcs

module Unison.Codebase.Editor.HandleInput.ShowDefinition
  ( handleShowDefinition,
    showDefinitions,
    renderToFile,
    renderToFileWith,
    DefinitionPrinters (..),
    ordinaryPrinters,
    guardedPrinters,
    implicitPrinters,
    mapPrinters,
    cliDefinitionPrinters,
    renderCodePrettyWith,
  )
where

import Control.Lens
import Control.Monad.Reader (ask)
import Control.Monad.State qualified as State
import Control.Monad.Writer (runWriter)
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.List.NonEmpty qualified as List (NonEmpty)
import Data.List.NonEmpty qualified as List.NonEmpty
import Data.List.NonEmpty qualified as NEL
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import System.Directory qualified as Directory
import System.FilePath (takeExtension)
import Unison.Builtin.Decls qualified as DD
import Unison.Cli.Monad (Cli)
import Unison.Cli.Monad qualified as Cli
import Unison.ABT qualified as ABT
import Unison.Cli.LiteralExpansion (runLiteralFormat, runLiteralPatternFormat)
import Unison.Pattern qualified as Pattern
import Unison.Cli.MonadUtils qualified as Cli
import Unison.Cli.NamesUtils qualified as Cli
import Unison.Cli.Pretty qualified as Pretty
import Unison.Cli.UpdateUtils (requiresImplicitSyntax)
import Unison.Codebase (Codebase)
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.Branch.Names qualified as Branch
import Unison.Codebase.Editor.DisplayObject (DisplayObject)
import Unison.Codebase.Editor.DisplayObject qualified as DisplayObject
import Unison.Codebase.Editor.Input (OutputLocation (..), RelativeToFold (..), ShowDefinitionScope (..))
import Unison.Codebase.Editor.Output
import Unison.Codebase.SourceMarks qualified as SourceMarks
import Unison.DataDeclaration (Decl)
import Unison.HashQualified qualified as HQ
import Unison.Name (Name)
import Unison.Name qualified as Name
import Unison.NameSegment qualified as NameSegment
import Unison.Names qualified as Names
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnv.Util qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference (TermReference, TermReferenceId, TypeReference)
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Server.Backend qualified as Backend
import Unison.Server.NameSearch.FromNames qualified as NameSearch
import Unison.Symbol (Symbol)
import Unison.Syntax.DeclPrinter qualified as DeclPrinter
import Unison.ConstructorReference qualified as GConstructorReference
import Unison.ConstructorType qualified as CT
import Unison.Hash32 qualified as Hash32
import Unison.Syntax.Name qualified as Name (toText, toVar)
import Unison.Syntax.NamePrinter (SyntaxText)
import Unison.Syntax.SourceFilePrinter (SourcePrintingError (..))
import Unison.Syntax.TermPrinter qualified as TermPrinter
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.UnisonFile qualified as UnisonFile
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty (Pretty)
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Set qualified as Set
import Unison.Util.SyntaxText qualified as ST
import Unison.WatchKind qualified as WatchKind

-- | Handle a @ShowDefinitionI@ input command, i.e. `view` or `edit`.
handleShowDefinition :: OutputLocation -> ShowDefinitionScope -> List.NonEmpty (HQ.HashQualified Name) -> Cli ()
handleShowDefinition outputLoc showDefinitionScope originalQuery = do
  env <- ask

  let originalQuerySet :: Set (HQ.HashQualified Name)
      originalQuerySet =
        Set.fromList (List.NonEmpty.toList originalQuery)

  -- Take the user's original query, de-dupe (unlikely that they repeated something), and maybe add docs per above.
  let query :: Set (HQ.HashQualified Name)
      query =
        Foldable.foldl'
          ( \acc hqName ->
              acc
                & Set.insert hqName
                & case hqName of
                  HQ.NameOnly name
                    | Name.lastSegment name /= NameSegment.docSegment ->
                        Set.insert (HQ.NameOnly (Name.snoc name NameSegment.docSegment))
                  _ -> id
          )
          Set.empty
          originalQuery

  let hasAbsoluteQuery = any (any Name.isAbsolute) query
  (names, unbiasedPPED) <- case (hasAbsoluteQuery, showDefinitionScope) of
    -- TODO: We should instead print each definition using the names from its project-branch root.
    (True, _) -> do
      root <- Cli.getCurrentProjectRoot
      let root0 = Branch.head root
      let names = Names.makeAbsolute (Branch.toNames root0)
      let pped = PPED.makePPED (PPE.hqNamer 10 names) (suffixify names)
      pure (names, pped)
    (_, ShowDefinitionGlobal) -> do
      -- TODO: Maybe rewrite to be properly global
      root <- Cli.getCurrentProjectRoot
      let root0 = Branch.head root
      let names = Names.makeAbsolute $ Branch.toNames root0
      let pped = PPED.makePPED (PPE.hqNamer 10 names) (suffixify names)
      pure (names, pped)
    (_, ShowDefinitionLocal) -> do
      currentNames <- Cli.currentNames
      let pped = PPED.makePPED (PPE.hqNamer 10 currentNames) (suffixify currentNames)
      pure (currentNames, pped)
  let pped = PPED.biasTo (mapMaybe HQ.toName (Set.toList query)) unbiasedPPED
  Backend.DefinitionResults terms types misses0 <- do
    let nameSearch = NameSearch.makeNameSearch 10 names
    Cli.runTransaction $
      Backend.definitionsByName
        env.codebase
        nameSearch
        includeCycles
        Names.IncludeSuffixes
        query
  -- Removed missed docs that the user didn't ask for from `misses`
  let misses =
        -- Unlikely that both original query list and misses list are both very long, but make a set out of original
        -- query anyway, to replace pathological O(n^2) with O(n log n)
        filter (`Set.member` originalQuerySet) misses0
  showDefinitions outputLoc (`Set.member` originalQuerySet) pped terms types misses
  where
    suffixify =
      case outputLoc of
        ConsoleLocation -> PPE.suffixifyByHash
        FileLocation _ _ -> PPE.suffixifyByHashName
        LatestFileLocation _ -> PPE.suffixifyByHashName

    -- `view`: don't include cycles; `edit`: include cycles
    includeCycles =
      case outputLoc of
        ConsoleLocation -> Backend.DontIncludeCycles
        FileLocation _ _ -> Backend.IncludeCycles
        LatestFileLocation _ -> Backend.IncludeCycles

-- | Stage 2b literal printing: for every provenance marker in
-- the shown terms (other than @$unison@, whose templates the
-- printer recovers directly), run the marker handler's
-- @formatExpression@ on the marked expansion and key the
-- resulting body by canonical marker key for the printer.
computeLiteralFormats :: Cli.Env -> PPE.PrettyPrintEnv -> [Term Symbol Ann] -> IO (Map.Map Text (Pretty SyntaxText))
computeLiteralFormats env ppe terms = go Map.empty entries
  where
    termEntries =
      [ (TermPrinter.literalMarkerKey markerTm, handlerRef, Left expansion)
        | tm <- terms,
          markerTm <- tm : ABT.subterms tm,
          Just (handlerRef, expansion) <- [markerParts markerTm]
        ]
    patternEntries =
      [ (TermPrinter.literalPatternKey markedPat, handlerRef, Right (innerPat, binderNames))
        | tm <- terms,
          (markedPat, binderNames) <- collectMarkedPatterns tm,
          Pattern.Marked _ handlerRef innerPat <- [markedPat],
          handlerRef /= Reference.Builtin "unison"
        ]
    entries = termEntries ++ patternEntries
    markerParts tm = case tm of
      Term.App' (Term.App' (Term.Ref' (Reference.Builtin "literal.mark")) expansion) (Term.Ref' handlerRef)
        | handlerRef /= Reference.Builtin "unison" -> Just (handlerRef, expansion)
      _ -> Nothing
    collectMarkedPatterns tm =
      [ entry
        | sub <- tm : ABT.subterms tm,
          ABT.Tm (Term.Match _ cases) <- [ABT.out sub],
          casePat <- cases,
          entry <- snd (walk (snd <$> fst (ABT.unabsA casePat.matchBody)) casePat.matchPattern)
        ]
      where
        binderCount pat = length (Pattern.foldMap' (\case Pattern.Var _ -> [()]; Pattern.As _ _ -> [()]; _ -> []) pat)
        walk ns pat = go ns pat
          where
            go ns0 pat0 = case pat0 of
              Pattern.Marked _ _ inner ->
                let (_ns', results) = go ns0 inner
                 in (drop (binderCount pat0) ns0, (pat0, take (binderCount pat0) ns0) : results)
              Pattern.Var _ -> (drop 1 ns0, [])
              Pattern.As _ p -> go (drop 1 ns0) p
              Pattern.Constructor _ _ ps -> goMany ns0 ps
              Pattern.RecordLiteral _ fields -> goMany ns0 (Map.elems fields)
              Pattern.EffectPure _ p -> go ns0 p
              Pattern.EffectBind _ _ ps k ->
                let (ns1, r1) = goMany ns0 ps
                    (ns2, r2) = go ns1 k
                 in (ns2, r1 ++ r2)
              Pattern.SequenceLiteral _ ps -> goMany ns0 ps
              Pattern.SequenceOp _ l _op r -> goMany ns0 [l, r]
              _ -> (ns0, [])
            goMany ns0 [] = (ns0, [])
            goMany ns0 (q : qs) =
              let (ns1, r1) = go ns0 q
                  (ns2, r2) = goMany ns1 qs
               in (ns2, r1 ++ r2)
    go acc [] = pure acc
    go acc ((key, handlerRef, expansion) : rest) = do
      result <- case expansion of
        Left tm -> runLiteralFormat env handlerRef tm
        Right (pat, names) -> runLiteralPatternFormat env handlerRef pat names
      case result of
        Right bodyPretty
          | not (Pretty.isEmpty bodyPretty) ->
            let body' = case expansion of
                  Left tm -> prettyTextToSyntax (fmap (demangleHashes ppe tm) bodyPretty)
                  Right _ -> prettyTextToSyntax bodyPretty
             in go (Map.insert key body' acc) rest
        _ -> go acc rest

-- | Display-time demangling of hash references in a formatted
-- literal body: a pure formatter can only emit a derived
-- reference's hash text (see `Meta.hashText`), which is opaque
-- to readers. Replace full and short (`#<10 chars>`) hash forms
-- of derived references occurring in the expansion with the
-- preferred name for that reference in the current branch, as
-- the printer itself would print the reference. This is
-- display-only: the stored term and its hash are unaffected,
-- and a name that resolves differently in another branch can
-- never change semantics, only this rendering.
demangleHashes :: PPE.PrettyPrintEnv -> Term Symbol Ann -> Text -> Text
demangleHashes ppe tm body = List.foldl' step body (derivedRefsOf tm)
  where
    step acc ref = case PPE.termFQN ppe ref of
      Nothing -> acc
      Just name ->
        let full = "#" <> hashTextOf (Referent.toReference ref)
            short = Text.take 11 full
            nameText = Name.toText name
         in Text.replace short nameText (Text.replace full nameText acc)
    hashTextOf r = case Reference.toHash r of
      Just h -> Hash32.toText (Hash32.fromHash h)
      Nothing -> ""
    derivedRefsOf t =
      [ r
      | sub <- t : ABT.subterms t,
        r <- refsOf sub
      ]
    refsOf sub = case sub of
      Term.Ref' ref@(Reference.DerivedId _) -> [Referent.Ref ref]
      Term.Constructor' cr@(GConstructorReference.ConstructorReference (Reference.DerivedId _) _) ->
        [Referent.Con cr CT.Data, Referent.Con cr CT.Effect]
      _ -> []

-- | Convert a handler's @Pretty Text@ result (issue #13) into
-- the structured @Pretty SyntaxText@ bodies stored in the
-- 'PPE.literalFormats' map, annotating each text leaf as a text
-- literal. Hash demangling is applied to the text leaves before
-- conversion (see 'demangleHashes').
prettyTextToSyntax :: Pretty Text -> Pretty SyntaxText
prettyTextToSyntax = fmap (\t -> ST.syntax ST.TextLiteral (fromString (Text.unpack t)))

insertLiteralFormats :: Map.Map Text (Pretty SyntaxText) -> PPED.PrettyPrintEnvDecl -> PPED.PrettyPrintEnvDecl
insertLiteralFormats formats pped =
  pped
    { PPED.unsuffixifiedPPE = upd (PPED.unsuffixifiedPPE pped),
      PPED.suffixifiedPPE = upd (PPED.suffixifiedPPE pped)
    }
  where
    upd ppe =
      PPE.PrettyPrintEnv
        (PPE.termNames ppe)
        (PPE.typeNames ppe)
        (Map.union formats (PPE.literalFormats ppe))

-- | Show the provided definitions to console or scratch file.
-- The caller is responsible for ensuring that the definitions include cycles if that's
-- the desired behavior.
showDefinitions ::
  OutputLocation ->
  (HQ.HashQualified Name -> Bool) ->
  PPED.PrettyPrintEnvDecl ->
  Map TermReference (DisplayObject (Type Symbol Ann) (Term Symbol Ann)) ->
  Map TypeReference (DisplayObject () (Decl Symbol Ann)) ->
  [HQ.HashQualified Name] ->
  Cli ()
showDefinitions outputLoc nameInOriginalQuery pped0 terms types misses = do
  Cli.Env {codebase, writeSource} <- ask
  fullEnv <- ask
  formats <- liftIO (computeLiteralFormats fullEnv (PPED.suffixifiedPPE pped0) (mapMaybe DisplayObject.toMaybe (Map.elems terms)))
  let pped = insertLiteralFormats formats pped0
  outputPath <- getOutputPath
  -- Don't clobber a file that isn't Unison code, if a command is given one by mistake.
  case outputLoc of
    FileLocation path _ -> do
      exists <- liftIO (Directory.doesFileExist path)
      when (exists && takeExtension path /= ".u") do
        Cli.returnEarly (EditDestinationNotUnisonFile path)
    _ -> pure ()
  case outputPath of
    _ | null terms && null types -> pure ()
    Nothing -> do
      printers <- cliDefinitionPrinters pped False
      renderToConsole (printers (const False)) nameInOriginalQuery pped terms types
    Just (fp, relToFold) -> do
      mayTF <- use #latestTypecheckedFile
      -- The definitions to leave out are the ones the file already has. For a file named on the command line
      -- (`edit.to`), that is the file itself, whether or not it was the last one loaded.
      alreadyInFile <- case outputLoc of
        FileLocation path _ -> maybe mayTF (Just . Left) <$> parseExistingFile path
        _ -> pure mayTF
      printers <- cliDefinitionPrinters pped True
      numRendered <- renderToFileWith printers codebase nameInOriginalQuery writeSource alreadyInFile fp relToFold pped terms types

      when (numRendered > 0) do
        -- We set latestFile to be programmatically generated, if we
        -- are viewing these definitions to a file - this will skip the
        -- next update for that file (which will happen immediately)
        #latestFile ?= (fp, True)
      Cli.respond $ LoadedDefinitionsToSourceFile fp numRendered

  when (not (null misses)) (Cli.respond (SearchTermsNotFound misses))
  where
    -- The file at the path, parsed, if it exists and parses (a file in mid-edit may not: then nothing is known about it).
    parseExistingFile :: FilePath -> Cli (Maybe (UnisonFile.UnisonFile Symbol Ann))
    parseExistingFile path = do
      Cli.Env {loadSource} <- ask
      liftIO (loadSource (Text.pack path)) >>= \case
        Cli.LoadSuccess text -> do
          currentBranch <- Cli.getCurrentBranch0
          pp <- Cli.getCurrentProjectPath
          parsingEnv <- Cli.makeParsingEnv pp (Branch.toNames currentBranch)
          either (const Nothing) Just <$> Cli.runTransaction (Parsers.parseFile path (Text.unpack text) parsingEnv)
        _ -> pure Nothing

    -- Get the file path to send the definition(s) to. `Nothing` means the terminal.
    getOutputPath :: Cli (Maybe (FilePath, RelativeToFold))
    getOutputPath =
      case outputLoc of
        ConsoleLocation -> pure Nothing
        FileLocation path relToFold -> pure (Just (path, relToFold))
        LatestFileLocation relToFold -> do
          loopState <- State.get
          pure case loopState ^. #latestFile of
            Nothing -> Just ("scratch.u", relToFold)
            Just (path, _) -> Just (path, relToFold)

-- | Printing may fail before source is written. Type printers report bindings
-- regenerated by their declaration, so those terms are not emitted twice.
data DefinitionPrinters m = DefinitionPrinters
  { term :: (HQ.HashQualified Name, TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann)) -> m (Pretty SyntaxText),
    typ :: (HQ.HashQualified Name, TypeReference, DisplayObject () (Decl Symbol Ann)) -> m (Pretty SyntaxText, Set Name),
    inlineDoc :: TermReference -> Bool
  }

ordinaryPrinters :: (Applicative m) => PPED.PrettyPrintEnvDecl -> Bool -> (TermReferenceId -> Bool) -> DefinitionPrinters m
ordinaryPrinters pped isSourceFile isTest =
  DefinitionPrinters
    { term = \definition@(_, ref, _) -> pure (Pretty.prettyTerm pped isSourceFile (maybe False isTest (Reference.toId ref)) definition),
      typ = \definition -> pure (Pretty.prettyType pped definition, Set.empty),
      inlineDoc = const True
    }

-- | A disabled parser cannot reload explicit dictionary syntax. Check the
-- entire rendered selection before allowing the caller to write any text.
guardedPrinters ::
  (MonadIO m) =>
  Codebase IO Symbol Ann ->
  (forall a. SourcePrintingError -> m a) ->
  PPED.PrettyPrintEnvDecl ->
  Bool ->
  (TermReferenceId -> Bool) ->
  DefinitionPrinters m
guardedPrinters cb abort pped source isTest =
  let ordinary = ordinaryPrinters pped source isTest
      check terms types =
        whenM (liftIO (Codebase.runTransaction cb (requiresImplicitSyntax cb terms types))) (abort ImplicitSyntaxDisabled)
   in ordinary
        { term = \definition@(_, _, display) -> do
            case display of
              DisplayObject.UserObject (Term.Ann' body ty) -> check [(body, ty)] []
              _ -> pure ()
            ordinary.term definition,
          typ = \definition@(_, _, display) -> do
            case display of
              DisplayObject.UserObject decl -> check [] [decl]
              _ -> pure ()
            ordinary.typ definition
        }

-- | Canonical source makes every checked dictionary application explicit.
-- Exact name/reference membership controls only the given/class declarations.
implicitPrinters :: SourceMarks.Marks -> PPED.PrettyPrintEnvDecl -> Bool -> (TermReferenceId -> Bool) -> DefinitionPrinters (Either SourcePrintingError)
implicitPrinters marks pped isSourceFile isTest =
  let ordinary = ordinaryPrinters pped isSourceFile isTest
      marked members name ref = maybe False (\n -> Set.member (n, ref) members) (HQ.toName name)
      guid = if isSourceFile then DeclPrinter.RenderUniqueTypeGuids'Yes else DeclPrinter.RenderUniqueTypeGuids'No
   in DefinitionPrinters
        { term = \definition@(name, ref, display) -> case display of
            DisplayObject.UserObject (Term.Ann' body typ) ->
              let given = marked marks.terms name ref
                  test = not given && maybe False isTest (Reference.toId ref)
                  printer
                    | given = TermPrinter.prettyGivenBindingExplicit
                    | test = TermPrinter.prettyBindingExplicitWithoutTypeSignature
                    | otherwise = TermPrinter.prettyBindingExplicit
                  ppe = PPE.biasTo (maybeToList (HQ.toName name)) (PPE.declarationPPE pped ref)
               in Right ((if test then "test> " else mempty) <> printer ppe name body typ)
            DisplayObject.UserObject _ -> Left (MissingTermAnnotation name)
            _ -> ordinary.term definition,
          typ = \definition@(name, ref, display) -> case display of
            DisplayObject.UserObject decl -> do
              printer <-
                if marked marks.types name ref
                  then case (HQ.toName name, decl) of
                    (Just className, Right dataDecl) -> maybe (Left (MissingClassFields className)) Right (DeclPrinter.prettyClassDeclW pped guid ref name dataDecl)
                    (Just className, _) -> Left (MissingClassFields className)
                    _ -> Right (DeclPrinter.prettyDeclW pped guid ref name decl)
                  else Right (DeclPrinter.prettyDeclW pped guid ref name decl)
              pure (runWriter printer)
            _ -> ordinary.typ definition,
          inlineDoc = \ref -> not (any ((== ref) . snd) marks.terms)
        }

mapPrinters :: (forall a. m a -> n a) -> DefinitionPrinters m -> DefinitionPrinters n
mapPrinters transform printers =
  DefinitionPrinters (transform . printers.term) (transform . printers.typ) printers.inlineDoc

-- | Relative names use the current namespace; absolute queries use root marks.
-- Keeping those coordinates distinct prevents unrelated aliases sharing marks.
cliDefinitionPrinters :: PPED.PrettyPrintEnvDecl -> Bool -> Cli ((TermReferenceId -> Bool) -> DefinitionPrinters Cli)
cliDefinitionPrinters pped isSourceFile = do
  implicitSyntax <- Cli.implicitSyntaxEnabled
  if not implicitSyntax
    then do
      env <- ask
      pure (guardedPrinters env.codebase (Cli.returnEarly . SourceFileRenderingFailure) pped isSourceFile)
    else do
      current <- Cli.getCurrentBranch0
      root <- Branch.head <$> Cli.getCurrentProjectRoot
      let absolute = bimap (Set.map (first Name.makeAbsolute)) (Set.map (first Name.makeAbsolute)) (SourceMarks.fromBranch root)
          marks = SourceMarks.fromBranch current <> absolute
      pure (mapPrinters (either (Cli.returnEarly . SourceFileRenderingFailure) pure) . implicitPrinters marks pped isSourceFile)

renderCodePrettyWith ::
  (Monad m) =>
  DefinitionPrinters m ->
  (HQ.HashQualified Name -> Bool) ->
  PPED.PrettyPrintEnvDecl ->
  Map TermReference (DisplayObject (Type Symbol Ann) (Term Symbol Ann)) ->
  Map TypeReference (DisplayObject () (Decl Symbol Ann)) ->
  Defns (Set Symbol) (Set Symbol) ->
  m (Maybe (Pretty Pretty.ColorText, Int))
renderCodePrettyWith printers nameInOriginalQuery pped terms types excludeNames = do
  let -- Associate each term and type with their best unsuffixified name
      namedTerms :: Map (HQ.HashQualified Name) (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann))
      namedTerms =
        nameTerms pped.unsuffixifiedPPE excludeNames.terms terms

      namedTypes :: Map (HQ.HashQualified Name) (TypeReference, DisplayObject () (Decl Symbol Ann))
      namedTypes =
        nameTypes pped.unsuffixifiedPPE excludeNames.types types

      -- Partition those into two groups: those that end in a .doc segment, and those that don't
      -- Note that the doc-named terms aren't necessarily docs (though they they likely all are)
      docNamedTerms :: Map (HQ.HashQualified Name) (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann))
      notDocNamedTerms :: Map (HQ.HashQualified Name) (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann))
      (docNamedTerms, notDocNamedTerms) =
        Map.partitionWithKey
          ( \hqName _ ->
              case hqName of
                HQ.NameOnly name -> Name.lastSegment name == NameSegment.docSegment
                _ -> False
          )
          namedTerms

      -- Define a helper that resolves a name like `foo.bar` to its rendered doc at `foo.bar.doc` (if there is one)
      lookupDocForName :: HQ.HashQualified Name -> Maybe (Pretty SyntaxText)
      lookupDocForName hqName = do
        name <- HQ.asNameOnly hqName
        (ref, DisplayObject.UserObject docTerm) <-
          Map.lookup (HQ.NameOnly (Name.snoc name NameSegment.docSegment)) docNamedTerms
        guard (printers.inlineDoc ref)
        TermPrinter.prettyDoc2 pped.suffixifiedPPE docTerm

      -- For each of the not-doc terms, e.g. foo.bar, pair with its doc, i.e. foo.bar.doc (if it's there)
      termsWithMaybeDocs ::
        Map
          (HQ.HashQualified Name)
          ( (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann)),
            Maybe (Pretty SyntaxText)
          )
      termsWithMaybeDocs =
        notDocNamedTerms & Map.mapWithKey \name term ->
          (term, lookupDocForName name)

      -- Same for types - pair with their docs as well
      typesWithMaybeDocs ::
        Map
          (HQ.HashQualified Name)
          ( (TypeReference, DisplayObject () (Decl Symbol Ann)),
            Maybe (Pretty SyntaxText)
          )
      typesWithMaybeDocs =
        namedTypes & Map.mapWithKey \name typ ->
          (typ, lookupDocForName name)

      -- Now we can identify all of the doc-named things that didn't get paired up with a type or term. Very commonly,
      -- these will be due to the user simply having asked for the doc of something but not its term, e.g.
      -- `edit foo.doc`. We might also have doc-named things that just aren't docs.
      docNamedTermsWithNoAssociatedDefinition ::
        Map (HQ.HashQualified Name) (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann))
      docNamedTermsWithNoAssociatedDefinition =
        let namesOfDocsAssociatedWithDefns :: Map (HQ.HashQualified Name) (defn, Maybe doc) -> Set (HQ.HashQualified Name)
            namesOfDocsAssociatedWithDefns =
              Map.foldlWithKey'
                ( \acc name -> \case
                    (_, Just _) -> Set.insert ((`Name.snoc` NameSegment.docSegment) <$> name) acc
                    _ -> acc
                )
                Set.empty
         in Map.withoutKeys
              docNamedTerms
              ( Set.union
                  (namesOfDocsAssociatedWithDefns termsWithMaybeDocs)
                  (namesOfDocsAssociatedWithDefns typesWithMaybeDocs)
              )

      -- And now we can add those docs back into `termsWithTheirDocs`, themselves without docs of course
      --
      -- Here's also where we end up using our magic "should include this" predicate from the sky. Here's the
      -- motivation, by example:
      --
      -- 1. The user has `lib.base.List.sort` and `List.sort.doc` (you might think that's nuts but we have a transcript
      --    that does this!)
      -- 2. The user types `view List.sort`
      -- 3. This gets auto-expanded to `view List.sort List.sort.doc`
      -- 3. We therefore find `base.List.sort` and `List.sort.doc`
      --
      -- In this case, we have a doc with no associated definition (`List.sort.doc`), but the user didn't ask for it.
      -- So, we probably shouldn't show it. This is also highlighting a potential issue with this "add .doc to
      -- everything the user asked for" idea for this implementation. Perhaps instead we should do the normal query
      -- the user asked for, and then chase down those things' docs in a follow-up.
      termsWithMaybeDocs1 ::
        Map
          (HQ.HashQualified Name)
          ( (TermReference, DisplayObject (Type Symbol Ann) (Term Symbol Ann)),
            Maybe (Pretty SyntaxText)
          )
      termsWithMaybeDocs1 =
        docNamedTermsWithNoAssociatedDefinition
          & Map.filterWithKey (\name (ref, _) -> nameInOriginalQuery name || not (printers.inlineDoc ref))
          & Map.map (,Nothing)
          & Map.union termsWithMaybeDocs

  renderedTypes <-
    for (List.sortBy (\(n0, _) (n1, _) -> Name.compareAlphabetical n0 n1) (Map.toList typesWithMaybeDocs)) \(name, ((ref, typ), maybeDoc)) -> do
      (printed, accessors) <- printers.typ (name, ref, typ)
      pure (maybe mempty (<> Pretty.newline) maybeDoc <> printed, accessors)
  let accessors = foldMap snd renderedTypes
      selectedTerms = Map.filterWithKey (\name _ -> maybe True (`Set.notMember` accessors) (HQ.toName name)) termsWithMaybeDocs1
  prettyTerms <-
    for (List.sortBy (\(n0, _) (n1, _) -> Name.compareAlphabetical n0 n1) (Map.toList selectedTerms)) \(name, ((ref, term), maybeDoc)) ->
      (maybe mempty (<> Pretty.newline) maybeDoc <>) <$> printers.term (name, ref, term)
  let printed = map fst renderedTypes ++ prettyTerms
  pure (NEL.nonEmpty printed $> (Pretty.syntaxToColor (Pretty.sep "\n\n" printed), length printed))

renderToConsole ::
  DefinitionPrinters Cli ->
  (HQ.HashQualified Name -> Bool) ->
  PPED.PrettyPrintEnvDecl ->
  Map TermReference (DisplayObject (Type Symbol Ann) (Term Symbol Ann)) ->
  Map TypeReference (DisplayObject () (Decl Symbol Ann)) ->
  Cli ()
renderToConsole printers nameInOriginalQuery pped terms types = do
  rendered <- renderCodePrettyWith printers nameInOriginalQuery pped terms types (Defns Set.empty Set.empty)
  Cli.respond (DisplayDefinitions (maybe mempty fst rendered))

-- | Render definitions to a file.
-- Returns whether anything was rendered.
-- Definitions can be obtained via definitionsByName
renderToFile ::
  (MonadIO m, Monoid a) =>
  Codebase IO Symbol a ->
  (HQ.HashQualified Name -> Bool) ->
  (Text -> Text -> Bool -> IO ()) ->
  Maybe (Either (UnisonFile.UnisonFile Symbol Ann) (UnisonFile.TypecheckedUnisonFile Symbol a)) ->
  FilePath ->
  RelativeToFold ->
  PPED.PrettyPrintEnvDecl ->
  Map TermReference (DisplayObject (Type Symbol Ann) (Term Symbol Ann)) ->
  Map TypeReference (DisplayObject () (Decl Symbol Ann)) ->
  (m Int)
renderToFile codebase nameInOriginalQuery writeSource mayTF fp relToFold pped terms types =
  renderToFileWith (ordinaryPrinters pped True) codebase nameInOriginalQuery writeSource mayTF fp relToFold pped terms types

renderToFileWith ::
  (MonadIO m, Monoid a) =>
  ((TermReferenceId -> Bool) -> DefinitionPrinters m) ->
  Codebase IO Symbol a ->
  (HQ.HashQualified Name -> Bool) ->
  (Text -> Text -> Bool -> IO ()) ->
  Maybe (Either (UnisonFile.UnisonFile Symbol Ann) (UnisonFile.TypecheckedUnisonFile Symbol a)) ->
  FilePath ->
  RelativeToFold ->
  PPED.PrettyPrintEnvDecl ->
  Map TermReference (DisplayObject (Type Symbol Ann) (Term Symbol Ann)) ->
  Map TypeReference (DisplayObject () (Decl Symbol Ann)) ->
  (m Int)
renderToFileWith printers codebase nameInOriginalQuery writeSource mayTF fp relToFold pped terms types = do
  -- Of all the names we were asked to show, if this is a `WithinFold` showing, then exclude the ones that are
  -- already bound in the file
  let excludeNames =
        case relToFold of
          AboveFold -> Defns Set.empty Set.empty
          WithinFold ->
            case mayTF of
              Nothing -> Defns Set.empty Set.empty
              Just (Left unisonFile) ->
                let boundTermNames = Map.keysSet unisonFile.terms
                    boundTestWatchNames =
                      Map.toList unisonFile.watches
                        & foldMap \case
                          (WatchKind.TestWatch, watches) -> Set.fromList (map (view _1) watches)
                          _ -> Set.empty
                    boundDataDeclNames = Map.keysSet unisonFile.dataDeclarationsId
                    boundEffectDeclNames = Map.keysSet unisonFile.effectDeclarationsId
                 in Defns
                      { terms = boundTermNames <> boundTestWatchNames,
                        types = boundDataDeclNames <> boundEffectDeclNames
                      }
              Just (Right typecheckedUnisonFile) -> UnisonFile.namespaceBindings typecheckedUnisonFile

  -- We build an 'isTest' check to prepend "test>" to tests in a scratch file.
  testRefs <-
    liftIO $ Codebase.runTransaction codebase do
      Codebase.filterTermsByReferenceIdHavingType
        codebase
        (DD.testResultListType mempty)
        (Map.keysSet terms & Set.mapMaybe Reference.toId)
  let isTest r = Set.member r testRefs
  mayRenderedCodePretty <- renderCodePrettyWith (printers isTest) nameInOriginalQuery pped terms types excludeNames
  case mayRenderedCodePretty of
    Just (renderedCodePretty, numRendered) -> do
      let (renderedCodeText) = Pretty.toPlain 80 renderedCodePretty
      liftIO $
        writeSource (Text.pack fp) renderedCodeText case relToFold of
          AboveFold -> True
          WithinFold -> False
      pure numRendered
    Nothing -> pure 0

-- | `nameTerms ppe excludeNames terms` keys each term in `terms` by its best name in `ppe`, but terms whose best name
-- is in the set `exclude` are thrown away.
nameTerms ::
  PPE.PrettyPrintEnv ->
  Set Symbol ->
  Map TermReference term ->
  Map (HQ.HashQualified Name) (TermReference, term)
nameTerms ppe =
  nameDefns (PPE.termName ppe . Referent.Ref)

-- | `nameTypes ppe excludeNames types` keys each type in `types` by its best name in `ppe`, but types whose best name
-- is in the set `exclude` are thrown away.
nameTypes ::
  PPE.PrettyPrintEnv ->
  Set Symbol ->
  Map TypeReference typ ->
  Map (HQ.HashQualified Name) (TypeReference, typ)
nameTypes ppe =
  nameDefns (PPE.typeName ppe)

nameDefns ::
  forall defn ref.
  (ref -> HQ.HashQualified Name) ->
  Set Symbol ->
  Map ref defn ->
  Map (HQ.HashQualified Name) (ref, defn)
nameDefns toName exclude =
  Map.foldlWithKey' f Map.empty
  where
    f ::
      Map (HQ.HashQualified Name) (ref, defn) ->
      ref ->
      defn ->
      Map (HQ.HashQualified Name) (ref, defn)
    f acc ref term =
      case HQ.toName hqName of
        Just name | Set.member (Name.toVar name) exclude -> acc
        _ -> Map.insert hqName (ref, term) acc
      where
        hqName =
          toName ref

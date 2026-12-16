module Unison.DataDeclaration.Dependencies
  ( -- Too many variants of decl dependencies. Read carefully to choose the right one.
    DD.declTypeDependencies,
    DD.typeDependencies,
    DD.labeledTypeDependencies,
    DD.labeledDeclTypeDependencies,
    DD.labeledDeclDependenciesIncludingSelf,
    labeledDeclDependenciesIncludingSelfAndFieldAccessors,
    hashFieldAccessors,
    hashClassFieldAccessors,
  )
where

import Control.Lens
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Set.Lens (setOf)
import Unison.ABT qualified as ABT
import Unison.DataDeclaration qualified as DD
import Unison.DataDeclaration.Records (generateRecordAccessors, generateRecordGetters)
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.LabeledDependency qualified as LD
import Unison.Parser.Ann (Ann (External), SourceRole (ExplicitDictionaries), withSourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv (PrettyPrintEnv)
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Reference (TermReferenceId, TypeReference)
import Unison.Referent (Referent)
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Syntax.Var qualified as Var (namespaced)
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Type (Type)
import Unison.Type qualified as Type
import Unison.Typechecker qualified as Typechecker
import Unison.Typechecker.GivenElaboration qualified as Elaboration
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.TypeLookup (TypeLookup (..))
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Typechecker.Variance (defaultVariances)
import Unison.Util.Tuple qualified as Tuple
import Unison.Var (Var)
import Unison.Var qualified as Var

-- | Generate the LabeledDependencies for everything in a Decl, including the Decl itself, all
-- its constructors, all referenced types, and all possible record accessors.
--
-- Note that we can't actually tell whether the Decl was originally a record or not, so we
-- include all possible accessors, but they may or may not exist in the codebase.
labeledDeclDependenciesIncludingSelfAndFieldAccessors :: (Var v) => TypeReference -> (DD.Decl v a) -> Set LD.LabeledDependency
labeledDeclDependenciesIncludingSelfAndFieldAccessors selfRef decl =
  DD.labeledDeclDependenciesIncludingSelf selfRef decl
    <> case decl of
      Left _effect -> mempty
      Right dataDecl ->
        fieldAccessorRefs selfRef dataDecl
          & maybe Set.empty (Set.map LD.TermReferent)

-- | Generate Referents for all possible field accessors of a Decl.
--
-- Returns @Nothing@ if this couldn't be a record because it doesn't contain exactly one constructor, or because the
-- record contains a field with a higher rank type (and thus fails type inference).
fieldAccessorRefs :: forall v a. (Var v) => TypeReference -> DD.DataDeclaration v a -> Maybe (Set Referent)
fieldAccessorRefs declRef dd = do
  [(_, typ)] <- Just (DD.constructors dd)

  -- This name isn't important, we just need a name to generate field names from.
  -- The field names are thrown away afterwards.
  let typeName = Var.named "Type"
  -- These names are arbitrary and don't show up anywhere.
  let vars :: [v]
      -- We add `n` to the end of the variable name as a quick fix to #4752, but we suspect there's a more
      -- fundamental fix to be made somewhere in the term printer to automatically suffix a var name with its
      -- freshened id if it would be ambiguous otherwise.
      vars = [Var.freshenId (fromIntegral n) (Var.named ("_" <> tShow n)) | n <- [0 .. Type.arity typ - 1]]

  accessors <- hashFieldAccessors PPE.empty typeName vars declRef dd

  Just (setOf (folded . _1 . to Referent.fromTermReferenceId) accessors)

-- | Generate Referents for all possible field accessors of a Decl.
--
-- Returns @Nothing@ if inferring/typechecking of any accessor fails, which shouldn't normally happen, but does when
-- record fields are higher rank, because the higher rank types can't be inferred.
--
-- See https://github.com/unisonweb/unison/issues/498
hashFieldAccessors ::
  forall v a.
  (Var.Var v) =>
  PrettyPrintEnv ->
  v ->
  [v] ->
  TypeReference ->
  DD.DataDeclaration v a ->
  Maybe (Map v (TermReferenceId, Term v (), Type v ()))
hashFieldAccessors = hashFieldAccessorsWith False

-- | Reconstruct the qualified getter hashes used by class declarations.
hashClassFieldAccessors :: (Var.Var v) => PrettyPrintEnv -> v -> [v] -> TypeReference -> DD.DataDeclaration v a -> Maybe (Map v (TermReferenceId, Term v (), Type v ()))
hashClassFieldAccessors = hashFieldAccessorsWith True

hashFieldAccessorsWith :: forall v a. (Var.Var v) => Bool -> PrettyPrintEnv -> v -> [v] -> TypeReference -> DD.DataDeclaration v a -> Maybe (Map v (TermReferenceId, Term v (), Type v ()))
hashFieldAccessorsWith classMode ppe declName vars declRef dd = do
  -- The data declaration's single constructor type is
  -- @forall ddTyvars. t1 -> t2 -> … -> tn -> SelfType@. Peel the
  -- input arrow chain to get each field's declared type so the
  -- generator can attach proper type annotations.
  let ddTyvars = DD.bound dd
      fieldTypes :: [Type v a]
      fieldTypes = case DD.constructors dd of
        [(_, ctorType)] -> peelArrowInputs (snd (Type.unforall' ctorType))
        _ -> []
      fields :: [(v, (), Type v ())]
      fields = zipWith (\v t -> (v, (), () <$ t)) vars fieldTypes
      accessors :: [(v, (), Term v ())]
      accessors =
        (if classMode then generateRecordGetters else generateRecordAccessors) Var.namespaced id fields ddTyvars declName declRef

  guard (not classMode || (not (null fields) && length fieldTypes == length vars))

  typecheckedAccessors <-
    for accessors \(v, _a, term) -> do
      if classMode
        then do
          Term.Ann' body declared <- Just (Term.amap (const External) term)
          qualified <- qualify declared
          let explicit node = ABT.annotate (withSourceRole ExplicitDictionaries (ABT.annotation node)) node
              variables node = case node of Term.Var' _ -> explicit node; _ -> node
              checked = Term.ann External (explicit (ABT.rebuildUp' variables body)) qualified
              source = Term.letRec' True [(v, External, checked)] (Term.nat External 0)
              env = Typechecker.Env [] (TL.amap (const External) (Typechecker.typeLookup typecheckingEnv)) mempty mempty mempty defaultVariances
          (verified, _) <- either (const Nothing) Just (Elaboration.synthesizeWith Typechecker.PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled ppe env [] source)
          [(name, core, typ)] <- Just (concat (Finish.components verified))
          Just (name, (Term.amap (const ()) (Term.typeMap Type.toExplicitArrows core), void typ, ()))
        else do
          typ <- typecheck term
          Just (v, (term, typ, ()))

  typecheckedAccessors
    & Map.fromList
    & Hashing.hashTermComponents
    & Hashing.crashOnHashingWarning
    & Map.map Tuple.drop4th
    & Just
  where
    qualify :: Type v Ann -> Maybe (Type v Ann)
    qualify (Type.ForallNamed' v body) = Type.forAll External v <$> qualify body
    qualify (Type.Arrow' input result) = Just (Type.implicitArrow External input result)
    qualify _ = Nothing

    typecheck :: Term v () -> Maybe (Type v ())
    typecheck term = do
      typ <- Result.result (Typechecker.synthesize ppe Typechecker.PatternMatchCoverageCheckAndKindInferenceSwitch'Disabled typecheckingEnv term)
      -- Note: Typechecker.synthesize doesn't normalize the output
      -- type. We do so here using `Type.cleanup`, mirroring what's
      -- done when typechecking a whole file and ensuring we get the
      -- same inferred type.
      Just (Type.cleanup typ)

    -- Peel a chain of @t1 -> t2 -> … -> tn -> result@ down to
    -- @[t1, …, tn]@.
    peelArrowInputs :: Type v a -> [Type v a]
    peelArrowInputs ty = case ty of
      Type.Arrow' i o -> i : peelArrowInputs o
      _ -> []

    typecheckingEnv :: Typechecker.Env v ()
    typecheckingEnv =
      Typechecker.Env
        { ambientAbilities = mempty,
          typeLookup =
            TypeLookup
              { typeOfTerms = mempty,
                dataDecls = Map.singleton declRef (void dd),
                effectDecls = mempty,
                typeAliases = mempty
              },
          termsByShortname = mempty,
          freeNameToFuzzyTermsByShortName = Map.empty,
          topLevelComponents = Map.empty,
          variances = defaultVariances
        }

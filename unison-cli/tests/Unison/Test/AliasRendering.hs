module Unison.Test.AliasRendering (test) where

import Control.Exception (bracket)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest (Test, crash, expect, io, scope)
import System.IO.Temp qualified as Temp
import Unison.Builtin qualified as Builtin
import Unison.Codebase qualified as Codebase
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.Init qualified as Init
import Unison.Codebase.SqliteCodebase qualified as SC
import Unison.HashQualified qualified as HQ
import Unison.LabeledDependency qualified as LD
import Unison.NamesWithHistory qualified as Names
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Runtime.Interface qualified as Runtime
import Unison.Runtime.JIT qualified as JIT
import Unison.Server.Backend qualified as Backend
import Unison.Server.Local.Definitions qualified as Definitions
import Unison.Server.NameSearch.FromNames (makeNameSearch)
import Unison.Server.Types qualified as Server
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.AnnotatedText (AnnotatedText (..), Segment (..))
import Unison.Var qualified as Var

test :: Test ()
test = scope "alias-rendering.persisted" do
  let parsing = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing mempty False
      parsed = runIdentity (Parsers.parseFile "aliases.u" "type alias Count = Nat\ntype alias Outer = Count" parsing) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann)
  file <- either (crash . show) pure parsed
  let entries = [UF.typeAliasesId file Map.! Var.named name | name <- ["Count", "Outer"]]
      countId = fst (UF.typeAliasesId file Map.! Var.named "Count")
      outerId = fst (UF.typeAliasesId file Map.! Var.named "Outer")
      countRef = Reference.fromId countId
      outerRef = Reference.fromId outerId
      names = UF.toNames file <> Builtin.names
      pped = PPED.makePPED (PPE.namer names) (PPE.suffixifyByHash names)
      search = makeNameSearch 10 names
      outerName = Name.unsafeParseText "Outer"
  result <- io $ Temp.withSystemTempDirectory "alias-rendering" \dir ->
    Init.withCreatedCodebase SC.init "alias-rendering" dir SC.DoLock \codebase -> do
      Codebase.runTransaction codebase $ traverse_ (uncurry (Codebase.putTypeAlias codebase)) entries
      (header, dependencies, components) <- Codebase.runTransaction codebase do
        header <- Backend.typeDeclHeader codebase (PPED.suffixifiedPPE pped) countRef
        definitions <- Backend.definitionsByName codebase search Backend.IncludeCycles Names.ExactName (Set.singleton (HQ.NameOnly outerName))
        components <- traverse Codebase.componentReferencesForReference [countRef, outerRef]
        pure (header, Backend.definitionResultsDependencies definitions, components)
      definition <- bracket (JIT.newJIT =<< JIT.readConfig) JIT.jitShutdown \jit ->
        Runtime.withRuntime jit True Runtime.Persistent \runtime ->
          runExceptT $ runReaderT (Backend.runBackend (Definitions.typeDefinitionByName codebase pped search 80 runtime outerName)) Backend.BackendEnv
      pure (header, dependencies, definition, components)
  (header, dependencies, definition, components) <- either (crash . show) pure result
  expect (components == [Set.singleton countRef, Set.singleton outerRef])
  expect (rendered header == Just "type alias Count")
  expect (dependencies == Set.fromList [LD.TypeReference outerRef, LD.TypeReference countRef])
  case definition of
    Right (Just value) -> expect (rendered (Server.typeDefinition value) == Just "type alias Outer = Count")
    other -> crash ("Expected a rendered stored alias: " <> show other)
  where
    rendered = \case
      UserObject (AnnotatedText segments) -> Just (foldMap segment segments)
      _ -> Nothing

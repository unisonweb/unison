module Unison.Test.AliasMerge (test) where

import Data.Map.Strict qualified as Map
import EasyTest (Test, expect, scope, tests)
import Unison.Builtin qualified as Builtin
import Unison.DeclNameLookup (DeclNameLookup (..))
import Unison.Merge.Synhash qualified as Synhash
import Unison.Merge.Synhashed (Synhashed (..))
import Unison.Merge.TypeDefinition (TypeDefinition (..))
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference qualified as Reference
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Term (Term)
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Defns (Defns (..))
import Unison.Var qualified as Var

hashAlias :: String -> Synhashed Reference.TypeReference
hashAlias source =
  let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing mempty False
      file = either (error . show) id (runIdentity (Parsers.parseFile "alias-hash.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann))
      (ref, alias) = fromMaybe (error "missing alias") (Map.lookup (Var.named "Alias") (UF.typeAliasesId file))
      name = Name.unsafeParseText "Alias"
      ppe = PPE.makePPE (PPE.namer (UF.toNames file <> Builtin.names)) PPE.dontSuffixify
      defs = Defns Map.empty (Map.singleton name (Reference.fromId ref))
      hydrated = Defns (Map.empty :: Map Reference.Id (Term Symbol Ann)) (Map.singleton ref (Alias alias))
      declNames = DeclNameLookup Map.empty (Map.singleton name [])
   in (Synhash.synhashDefns id ppe hydrated declNames defs).types Map.! name

test :: Test ()
test = scope "alias-merge.synhash" $ tests [scope label (expect ((hashAlias left == hashAlias right) == expectedSame)) | (label, expectedSame, left, right) <- checks]
  where
    checks =
      [ ("alpha-renamed parameters", True, "type alias Alias a = a -> a", "type alias Alias b = b -> b"),
        ("unused parameter arity", False, "type alias Alias a = Nat", "type alias Alias a b = Nat"),
        ("changed body", False, "type alias Alias = Nat", "type alias Alias = Text"),
        ("propagated dependency", True, "type alias Element = Nat\ntype alias Alias = Element", "type alias Element = Text\ntype alias Alias = Element"),
        ("changed parameter positions", False, "type alias Alias a b = a -> b", "type alias Alias a b = b -> a")
      ]

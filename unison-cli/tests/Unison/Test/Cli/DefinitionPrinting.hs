module Unison.Test.Cli.DefinitionPrinting (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.Codebase.Editor.DisplayObject (DisplayObject (..))
import Unison.Codebase.Editor.HandleInput.ShowDefinition (DefinitionPrinters (..), renderCodePrettyWith)
import Unison.Names qualified as Names
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Type qualified as Type
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty
import Unison.Util.Relation qualified as Relation

test :: Test ()
test =
  scope "cli.definition-printing" $
    let name = Name.unsafeParseText
        ref = Reference.Builtin
        names = Names.Names (Relation.fromList [(name n, Referent.Ref (ref n)) | n <- ["Box.get", "answer"]]) (Relation.singleton (name "Box") (ref "Box"))
        ppe = PPE.makePPE (PPE.namer names) PPE.dontSuffixify
        pped = PPED.PrettyPrintEnvDecl ppe ppe
        terms = Map.fromList [(ref n, BuiltinObject (Type.nat mempty)) | n <- ["Box.get", "answer"]]
        types = Map.singleton (ref "Box") (BuiltinObject ())
        printers :: DefinitionPrinters (Either Text)
        printers =
          DefinitionPrinters
            { term = \(_, reference, _) -> Right (Pretty.shown reference),
              typ = \_ -> Right ("class Box", Set.singleton (name "Box.get")),
              inlineDoc = const True
            }
        render selected = renderCodePrettyWith selected (const True) pped terms types (Defns Set.empty Set.empty)
     in tests
          [ scope "generated-getters-are-not-duplicated" $ case render printers of
              Left err -> crash (Text.unpack err)
              Right Nothing -> crash "no definitions were printed"
              Right (Just (printed, count)) -> do
                expectEqual count 2
                expect (not ("Box.get" `Text.isInfixOf` Pretty.toPlain 80 printed)),
            scope "type-rendering-failure-prevents-partial-output" $ case render printers {typ = \_ -> Left "missing class fields"} of
              Left err -> expectEqual err "missing class fields"
              Right _ -> crash "failed class rendering produced source",
            scope "term-rendering-failure-prevents-partial-output" $ case render printers {term = \_ -> Left "missing signature"} of
              Left err -> expectEqual err "missing signature"
              Right _ -> crash "failed term rendering produced source"
          ]

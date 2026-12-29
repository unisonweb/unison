module Unison.Test.Merge.Render (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.DeclNameLookup qualified as DeclNames
import Unison.Hash qualified as Hash
import Unison.Merge.Render qualified as Render
import Unison.Merge.ThreeWay (GThreeWay (..), ThreeWay (..))
import Unison.Merge.TwoWay (TwoWay (..))
import Unison.Merge.Updated (GUpdated (..))
import Unison.Name (Name)
import Unison.Parser.Ann (Ann (External))
import Unison.PartialDeclNameLookup qualified as Partial
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty

test :: Test ()
test =
  let name = Name.unsafeParseText "conflict"
      dependent = Name.unsafeParseText "dependent"
      ref n = Reference.Id (Hash.fromByteString "merge-render-test") n
      definition n = (ref n, (Term.nat External n, Type.nat External))
      hydrated = ThreeWay (Defns (Map.singleton name (definition 0)) mempty) (Defns (Map.fromList [(name, definition 1), (dependent, definition 3)]) mempty) (Defns (Map.singleton name (definition 2)) mempty)
      names = (\defs -> Defns (Referent.Ref . Reference.fromId . fst <$> defs.terms) mempty) <$> hydrated
      lookups = GThreeWay Partial.empty DeclNames.empty DeclNames.empty
      conflicts = TwoWay (Defns (Set.singleton name) mempty) (Defns (Set.singleton name) mempty)
      dependents = TwoWay (Defns (Set.singleton dependent) mempty) (Defns mempty mempty)
      run renderer = Render.renderUnisonFilesWith renderer (TwoWay "alice" "bob") lookups names hydrated (Updated mempty mempty) conflicts dependents
      renderer :: Render.RenderDefinitions (Either Name)
      renderer _ _ _ defs = Right (Defns (Map.mapWithKey render defs.terms) mempty)
      render name (reference@(Reference.Id _ index), _) = Pretty.text ((if reference == ref 1 then "given " else "") <> Name.toText name <> " = " <> tShow index)
      success action = either (crash . show) action (run renderer)
   in scope "merge.render" $
        tests
          [ scope "custom-renderer-reaches-conflicts-and-dependents" $
              success \(combined, _, _) -> do
                let text = Pretty.toPlain 80 combined
                expect ("given conflict = 1" `Text.isInfixOf` text)
                expect ("conflict = 2" `Text.isInfixOf` text)
                expect ("dependent = 3" `Text.isInfixOf` text),
            scope "solo-files-and-conflict-texts-retain-each-reference" $
              success \(_, solo, texts) -> do
                expectEqual (Map.lookup name texts.lca) (Just "conflict = 0")
                expectEqual (Map.lookup name texts.alice) (Just "given conflict = 1")
                expectEqual (Map.lookup name texts.bob) (Just "conflict = 2")
                for_ [solo.lca, solo.alice, solo.bob] \file ->
                  expect ("dependent = 3" `Text.isInfixOf` Pretty.toPlain 80 file),
            scope "rendering-error-prevents-partial-output" $
              case run (\lookup ppe needsGuid defs -> if Map.member dependent defs.terms then Left dependent else renderer lookup ppe needsGuid defs) of
                Left missing -> expectEqual missing dependent
                Right _ -> crash "rendering failure produced a partial merge file"
          ]

module Unison.Test.Merge.ImplicitRender (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.DeclNameLookup qualified as DeclNames
import Unison.Hash qualified as Hash
import Unison.Merge.ImplicitRender qualified as Render
import Unison.Merge.ThreeWay (GThreeWay (..), ThreeWay (..))
import Unison.Merge.TwoWay (TwoWay (..))
import Unison.Merge.Updated (GUpdated (..))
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
  let dictionary = Name.unsafeParseText "dictionary"
      dependent = Name.unsafeParseText "dependent"
      ref n = Reference.Id (Hash.fromByteString "implicit-merge-render-test") n
      definition n = (ref n, (Term.nat External n, Type.nat External))
      base = Defns (Map.singleton dictionary (definition 0)) mempty
      alice = Defns (Map.fromList [(dictionary, definition 0), (dependent, definition 1)]) mempty
      hydrated = ThreeWay base alice base
      names = (\defs -> Defns (Referent.Ref . Reference.fromId . fst <$> defs.terms) mempty) <$> hydrated
      lookups = GThreeWay Partial.empty DeclNames.empty DeclNames.empty
      conflicts = TwoWay (Defns (Set.singleton dictionary) mempty) (Defns (Set.singleton dictionary) mempty)
      dependents = TwoWay (Defns (Set.singleton dependent) mempty) (Defns mempty mempty)
      marked yes = Defns (if yes then Set.fromList [(dictionary, Reference.fromId (ref 0)), (dependent, Reference.fromId (ref 1))] else mempty) mempty
      render marks = Render.renderUnisonFiles marks (TwoWay "alice" "bob") lookups names hydrated (Updated mempty mempty) conflicts dependents
      isGiven name text = ("given " <> name) `Text.isInfixOf` text
   in scope "merge.implicit-render" $
        tests
          [ scope "all-three-way-memberships-reach-the-written-result" $
              for_ [(base, alice, bob) | base <- [False, True], alice <- [False, True], bob <- [False, True]] \(base, alice, bob) ->
                case render (ThreeWay (marked base) (marked alice) (marked bob)) of
                  Left err -> crash (show err)
                  Right (combined, solo, texts) -> do
                    let merged = if alice == base then bob else alice
                    expectEqual (isGiven "dictionary" (Pretty.toPlain 80 combined)) merged
                    expectEqual (isGiven "dependent" (Pretty.toPlain 80 combined)) merged
                    for_ [(base, solo.lca, texts.lca), (alice, solo.alice, texts.alice), (bob, solo.bob, texts.bob)] \(expected, file, definitions) -> do
                      expectEqual (isGiven "dictionary" (Pretty.toPlain 80 file)) expected
                      expectEqual (isGiven "dependent" (Pretty.toPlain 80 file)) expected
                      expectEqual (isGiven "dictionary" (definitions Map.! dictionary)) expected,
            scope "a-mark-for-a-replaced-reference-does-not-transfer-by-name" $
              let wrongReference = Defns (Set.singleton (dictionary, Reference.fromId (ref 99))) mempty
               in case render (ThreeWay wrongReference wrongReference wrongReference) of
                    Left err -> crash (show err)
                    Right (combined, solo, _) -> do
                      expect (not (isGiven "dictionary" (Pretty.toPlain 80 combined)))
                      for_ solo \file -> expect (not (isGiven "dictionary" (Pretty.toPlain 80 file)))
          ]

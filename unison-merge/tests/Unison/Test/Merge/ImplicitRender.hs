module Unison.Test.Merge.ImplicitRender (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.DeclNameLookup qualified as DeclNames
import Unison.Hash qualified as Hash
import Unison.Merge.Diffblob qualified as Diffblob
import Unison.Merge.ImplicitRender qualified as Render
import Unison.Merge.ThreeWay (GThreeWay (..), ThreeWay (..))
import Unison.Merge.TwoWay (TwoWay (..))
import Unison.Merge.Updated (GUpdated (..))
import Unison.Merge.Updated qualified as Updated
import Unison.NameSegment qualified as NameSegment
import Unison.Parser.Ann (Ann (External))
import Unison.PartialDeclNameLookup qualified as Partial
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Syntax.Name qualified as Name
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.UnconflictedLocalDefnsView qualified as View
import Unison.Util.Defns (Defns (..))
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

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
          [ scope "arrow-only-diff" do
              let x = Var.named "x"
                  body = Term.lam External (External, x) (Term.var External x)
                  n = Type.nat External
                  ordinary = Type.arrow External n n
                  implicit = Type.implicitArrow External n n
                  view i = View.fromDefns (Defns (Map.singleton dictionary (Referent.Ref (Reference.fromId (ref i)))) mempty)
                  changed old new = do
                    let defs = Defns (Map.fromList [(ref 0, (body, old)), (ref 1, (body, new))]) mempty
                    diff <-
                      Diffblob.makeFastForwardDiffblob
                        (const (pure defs))
                        (const (pure (Updated mempty mempty)))
                        (Updated (view 0) (view 1))
                        (Updated mempty mempty :: Updated.Updated (Map.Map NameSegment.NameSegment Int))
                        (Updated DeclNames.empty DeclNames.empty)
                    pure (Map.member dictionary diff.diffsFromLCA.bob.terms)
              expect =<< changed ordinary implicit
              expect =<< changed implicit ordinary
              -- Inference alone can change an ordinary signature during propagation.
              expect . not =<< changed ordinary (Type.arrow External (Type.boolean External) (Type.boolean External)),
            scope "all-three-way-memberships-reach-the-written-result" $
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

module Unison.Test.SourceBindingPrinting (test) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.HashQualified qualified as HQ
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann (..), sourceRole)
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermParser qualified as Parser
import Unison.Syntax.TermPrinter qualified as Printer
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker qualified as TC
import Unison.Typechecker.GivenElaboration qualified as Elaboration
import Unison.Typechecker.GivenFinish qualified as Finish
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.Util.Pretty qualified as PP
import Unison.Util.Relation qualified as Relation

-- Compare elaborated hashes, not only pretty text: adding an unintended give
-- changes dictionary inference, and dropping a local given prevents resolution.
test :: Test ()
test =
  scope "source-binding-printing" $
    let summon = Reference.Builtin "test.summon"
        dictionary = Reference.Builtin "test.dictionary"
        n = Type.nat External
        namespace = Builtin.names <> Names.Names (Relation.fromList [(Name.unsafeParseText "test.summon", Referent.Ref summon), (Name.unsafeParseText "test.dictionary", Referent.Ref dictionary)]) mempty
        ppe = PPE.makePPE (PPE.hqNamer 10 namespace) PPE.dontSuffixify
        parser = Parser.ParsingEnv mempty (const (pure Nothing)) namespace Nothing mempty True
        lookup = Builtin.typeLookup <> TL.TypeLookup (Map.fromList [(summon, Type.implicitArrow External n n), (dictionary, n)]) mempty mempty mempty
        env = TC.Env [] lookup mempty mempty mempty mempty
        ambient = [Given.givenFromType (Given.Global dictionary) Given.Ambient n]
        parse source = either (crash . ((source <> "\n") <>) . show) pure (runIdentity (Parser.run (Parser.root Parser.binding) source parser))
        check ((a, name), body) = do
          bound <- either (crash . show) pure (Term.bindNames Name.unsafeParseVar Name.toVar mempty namespace (Term.letRec' True [(name, a, Term.generalizeTypeSignatures body)] (Term.nat External 0)))
          case Elaboration.synthesize ppe env ambient bound of
            Left err -> crash (show err)
            Right (verified, _) -> pure [(ref, void typ) | (ref, _, typ, _) <- Map.elems (Hashing.crashOnHashingWarning (Hashing.hashTermComponents (Map.fromList [(v, (t, ty, ())) | (v, t, ty) <- concat (Finish.components verified)])))]
        roundtrip source = do
          before@((a, name), body) <- parse source
          let printed = Text.unpack (PP.toPlain 80 (PP.syntaxToColor (Printer.prettyBindingSource ppe (HQ.NameOnly (Name.unsafeParseVar name)) a (body :: Term.Term Symbol Ann))))
          after@((b, _), _) <- parse printed
          expectEqual (sourceRole a) (sourceRole b)
          original <- check before
          reloaded <- check after
          expectEqual original reloaded
     in tests
          [ scope "ordinary-inference-stays-enabled" $ roundtrip "f : Nat\nf = test.summon",
            scope "explicit-head-stays-explicit" $ roundtrip "f = give test.summon 13",
            scope "explicit-lambda-stays-explicit" $ roundtrip "f : Nat => Nat\nf = give (x -> x)",
            scope "top-level-given" $ roundtrip "given f : Nat = 13",
            scope "qualified-given" $ roundtrip "given f : Nat => Nat = test.summon",
            scope "local-given" $ roundtrip "f : Nat\nf = let\n  given dictionary : Nat = 13\n  test.summon",
            scope "shadowing-is-local" $ roundtrip "f : Nat\nf = let\n  given dictionary : Nat = 13\n  result = let\n    dictionary = 42\n    test.summon\n  result",
            scope "explicit-argument-does-not-tag-parent" $ roundtrip "f = (x -> x) (give test.summon 13)",
            scope "independent-sibling-givens" $ roundtrip "f = let\n  left : Nat\n  left = let\n    given dictionary : Nat = 13\n    test.summon\n  right : Nat\n  right = let\n    given dictionary : Nat = 42\n    test.summon\n  (left, right)"
          ]

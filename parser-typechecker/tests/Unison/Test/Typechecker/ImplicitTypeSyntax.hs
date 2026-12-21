module Unison.Test.Typechecker.ImplicitTypeSyntax (test) where

import Data.Text qualified as Text
import EasyTest
import Unison.Builtin.Decls qualified as DD
import Unison.Parser.Ann (Ann)
import Unison.Prelude
import Unison.PrettyPrintEnv qualified as PPE
import Unison.Symbol (Symbol)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TypeParser qualified as Parser
import Unison.Syntax.TypePrinter qualified as Printer
import Unison.Type qualified as Type
import Unison.Var qualified as Var

test :: Test ()
test =
  let env enabled = Parser.ParsingEnv mempty (const (pure Nothing)) mempty Nothing False mempty enabled
      parse enabled text = runIdentity (Parser.run (Parser.root Parser.valueType) text (env enabled)) :: Either (Parser.Err Symbol) (Type.Type Symbol Ann)
      a = Type.var () (Var.named "a") :: Type.Type Symbol ()
      b = Type.var () (Var.named "b")
      c = Type.var () (Var.named "c")
      arrow = Type.arrow ()
      implicit = Type.implicitArrow ()
      pair = Type.app () (Type.app () (DD.pairType ()) a) (Type.app () (Type.app () (DD.pairType ()) b) (DD.unitType ()))
      roundtrip typ = do
        let source = Text.unpack (Printer.prettyStr 80 PPE.empty typ)
        case parse True source of
          Right parsed -> expectEqual (void parsed) typ
          Left err -> crash (source <> "\n" <> show err)
   in scope "implicit-type-syntax" $
        tests
          [ scope "mixed-arrows-roundtrip" $
              traverse_ roundtrip [implicit a (arrow b c), arrow a (implicit b c), arrow (implicit a b) c, implicit (arrow a b) c, implicit a (implicit b c)],
            scope "tuple-and-unit-dictionaries-roundtrip" $
              traverse_ roundtrip [implicit pair c, implicit (DD.unitType ()) c, implicit pair (implicit a c)],
            scope "forall-roundtrip" $
              case parse True "forall a. a => a -> a" of
                Right parsed -> expectEqual (void parsed) (Type.forAll () (Var.named "a") (implicit a (arrow a a)))
                Left err -> crash (show err),
            scope "constraint-chain-is-right-associative" $
              case parse True "a => b => c" of
                Right parsed -> expectEqual (void parsed) (implicit a (implicit b c))
                Left err -> crash (show err),
            scope "qualified-computation-roundtrip" $
              roundtrip (implicit a (Type.effect () [b] c)),
            scope "explicit-pure-qualified-result" $
              case parse True "a => {} b" of
                Right parsed -> expectEqual (void parsed) (implicit a (Type.effect () [] b))
                Left err -> crash (show err),
            scope "ordinary-types-unchanged" $
              for_ ["a -> b", "(a, b)", "a", "forall a. a -> a"] \source ->
                expectEqual (void <$> parse True source) (void <$> parse False source),
            scope "inactive-by-default" $
              case parse False "a => b" of
                Left _ -> ok
                Right _ -> crash "implicit syntax enabled in ordinary parser",
            scope "incomplete-contexts-rejected" $
              for_ ["a =>", "(a,,b) => c", "=> a", "() => a"] \source ->
                case parse True source of
                  Left _ -> ok
                  Right _ -> crash ("invalid constraint accepted: " <> source)
          ]

module Unison.Test.ParsedClassPrinting (test) where

import Control.Monad.Writer (runWriter)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.HashQualified qualified as HQ
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole, withSourceRole)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Symbol (Symbol)
import Unison.Syntax.ClassFields qualified as Fields
import Unison.Syntax.DeclPrinter qualified as Printer
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.UnisonFile.Names qualified as UF
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

test :: Test ()
test =
  let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
      parse source = either (crash . ((source <> "\n") <>) . show) pure (runIdentity (Parsers.parseFile "parsed-class.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann))
      inspect prelude source action = do
        file <- parse (prelude <> source)
        case Map.lookup (Var.named "Box") (UF.dataDeclarations file) of
          Nothing -> crash "missing parsed class"
          Just (ref, decl) -> action file ref decl
      check label prelude source expected = scope label $
        inspect prelude source \file ref decl -> do
          let name = Name.unsafeParseText "Box"
              names = Builtin.names <> UF.toNames file
              ppe = PPE.makePPE (PPE.hqNamer 10 names) PPE.dontSuffixify
          for_ [UF.termBindings file, reverse (UF.termBindings file)] \bindings -> do
            fields <- maybe (crash "missing parsed field names") pure (Fields.parsedFields name decl bindings)
            expectEqual (map fst fields) (Name.unsafeParseText <$> expected)
            rendered <- maybe (crash "could not render parsed class") pure (Printer.prettyClassDeclWithFieldsW (PPED.PrettyPrintEnvDecl ppe ppe) Printer.RenderUniqueTypeGuids'Yes ref (HQ.NameOnly name) decl fields)
            let text = Text.unpack (Pretty.toPlain 80 (Pretty.syntaxToColor (fst (runWriter rendered))))
            again <- parse (prelude <> text)
            expectEqual (Map.map fst (UF.dataDeclarations again)) (Map.map fst (UF.dataDeclarations file))
            let tags f = [(v, sourceRole a) | (v, a, _) <- UF.termBindings f]
            expectEqual (tags again) (tags file)
   in scope "parsed-class-printing" $
        tests
          [ check "field-order" "" "structural class Box = { z : Nat, a : Text }" ["z", "a"],
            check "polymorphic-class" "" "structural class Box a = { get : a }" ["get"],
            check "higher-rank-field" "" "structural class Box = { identity : forall a. a -> a }" ["identity"],
            check "higher-kinded-class" "" "structural class Box f = { map : forall a b. (a -> b) -> f a -> f b }" ["map"],
            check "effectful-field" "" "structural class Box = { run : Nat ->{IO} Nat }" ["run"],
            check "unique-class" "" "unique[abc123] class Box = { first : Nat }" ["first"],
            check "qualified-field" "" "structural class Box = { value : Nat => Nat }" ["value"],
            check "external-field" "structural type Token = Token\n" "structural class Box = { value : Token }" ["value"],
            scope "missing-or-duplicate-index-is-rejected" $
              inspect "" "structural class Box = { z : Nat, a : Text }" \file _ decl -> do
                let bindings = UF.termBindings file
                    recover = Fields.parsedFields (Name.unsafeParseText "Box") decl
                expect (isNothing (recover (drop 1 bindings)))
                expect (isNothing (recover [(v, withSourceRole (ClassField 0) a, t) | (v, a, t) <- bindings])),
            scope "different-namespace-cannot-supply-a-field" $
              inspect "" "structural class Box = { value : Nat }\nstructural class BoxOther = { value : Text }" \file _ decl -> do
                let unrelated = [(v, a, t) | (v, a, t) <- UF.termBindings file, v == Var.named "BoxOther.value"]
                expect (isNothing (Fields.parsedFields (Name.unsafeParseText "Box") decl unrelated))
          ]

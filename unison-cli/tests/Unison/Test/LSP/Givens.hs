module Unison.Test.LSP.Givens (test) where

import Data.Map.Strict qualified as Map
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.FileParsers qualified as Files
import Unison.LSP.Queries qualified as Queries
import Unison.LabeledDependency qualified as LD
import Unison.Lexer.Pos (Pos (..))
import Unison.Names qualified as Names
import Unison.Parser.Ann (Ann (..))
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.Type qualified as Type
import Unison.Typechecker.GivenResolver qualified as Given
import Unison.Typechecker.TypeLookup qualified as TL
import Unison.UnisonFile qualified as UF
import Unison.Var qualified as Var

test :: Test ()
test =
  scope "implicit-source-positions" $
    let function = Reference.Builtin "test.summon"
        dictionary = Reference.Builtin "test.dictionary"
        factory = Reference.Builtin "test.factory"
        n = Type.nat External
        t = Type.text External
        names = Names.addTerm (Name.unsafeParseText "test.summon") (Referent.Ref function) Builtin.names
        parser = Parser.ParsingEnv mempty (const (pure Nothing)) names Nothing mempty True
        check label dictionaries source pos = scope label do
          let lookup = Builtin.typeLookup <> TL.TypeLookup (Map.fromList ((function, Type.implicitArrow External n n) : dictionaries)) mempty mempty mempty
              ambient = [Given.givenFromType (Given.Global ref) Given.Ambient typ | (ref, typ) <- dictionaries]
          case runIdentity (Parsers.parseFile "hover.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann) of
            Left err -> crash (show err)
            Right file -> do
              let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure lookup)) file)
              case Files.synthesizeFileWithGivens env ambient file of
                Result.Result _ (Just checked) -> case Map.lookup (Var.named "result") (UF.hashTermsId checked) of
                  Just (_, _, _, body, _) -> case Queries.findSmallestEnclosingNode pos body of
                    Just (Queries.TermNode term) -> expectEqual (Queries.refInTerm term) (Just (LD.TermReference function))
                    node -> crash (show node)
                  _ -> crash "missing result"
                Result.Result notes Nothing -> crash (show notes)
     in tests
          [ check "ambient-dictionary-does-not-steal-hover" [(dictionary, n)] "result : Nat\nresult = test.summon" (Pos 2 12),
            check "local-dictionary-does-not-steal-hover" [] "given local : Nat = 42\nresult : Nat\nresult = test.summon" (Pos 3 12),
            check "recursive-dictionaries-have-no-source-position" [(factory, Type.implicitArrow External t n), (dictionary, t)] "result : Nat\nresult = test.summon" (Pos 2 12)
          ]

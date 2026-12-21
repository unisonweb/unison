module Unison.Test.SourceFileRewriting (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Builtin qualified as Builtin
import Unison.FileParsers qualified as Files
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.PrettyPrintEnv.Names qualified as PPE
import Unison.PrettyPrintEnvDecl qualified as PPED
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.SourceFilePrinter qualified as Printer
import Unison.Syntax.SourceFileRewrite qualified as Rewrite
import Unison.Term qualified as Term
import Unison.UnisonFile qualified as UF
import Unison.Util.Pretty qualified as Pretty
import Unison.Var qualified as Var

test :: Test ()
test =
  let parser = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
      parse source = either (crash . show) pure (runIdentity (Parsers.parseFile "rewrite.u" source parser) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann))
      ppe = PPE.makePPE (PPE.hqNamer 10 Builtin.names) PPE.dontSuffixify
      render file = either (crash . show) (pure . Text.unpack . Pretty.toPlain 80) (Printer.render (PPED.PrettyPrintEnvDecl ppe ppe) file)
      check file =
        let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parser) [] (const (pure Builtin.typeLookup)) file)
         in case Files.synthesizeFileWithGivens env [] file of
              Result.Result _ (Just checked) -> pure checked
              Result.Result notes Nothing -> crash (show notes)
      source = "structural class Box = { value : Nat }\nanswer = 1\nunchanged = 3"
      replace tm = case tm of
        Term.Nat' 3 -> Nothing
        _ -> Just (Term.nat (ABT.annotation tm) 2)
   in scope "source-file-rewriting" $
        tests
          [ scope "synthetic-getters-are-not-rewritten" $ do
              file <- parse source
              let (changed, rewritten) = Rewrite.rewrite mempty replace file
              expectEqual changed [Var.named "answer"]
              expectEqual (Map.lookup (Var.named "Box.value") (UF.terms rewritten)) (Map.lookup (Var.named "Box.value") (UF.terms file))
              printed <- render rewritten
              reloaded <- parse printed
              checked <- check reloaded
              expectEqual (Map.size (UF.hashTermsId checked)) 3,
            scope "changed-only-output-retains-class-field-metadata" $ do
              file <- parse source
              let (changed, rewritten) = Rewrite.rewrite mempty replace file
                  selected = Rewrite.restrictToBindings (Set.fromList changed) rewritten
              printed <- render selected
              reloaded <- parse printed
              checked <- check reloaded
              expectEqual (Map.keysSet (UF.hashTermsId checked)) (Set.fromList (Var.named <$> ["Box.value", "answer"])),
            scope "caller-exclusions-still-apply" $ do
              file <- parse source
              let (changed, _) = Rewrite.rewrite (Set.singleton (Var.named "answer")) replace file
              expectEqual changed []
          ]

module Unison.Test.Typechecker.GivenSyntax (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Parser.Ann (Ann, SourceRole (..), sourceRole)
import Unison.Prelude
import Unison.Symbol (Symbol)
import Unison.Syntax.Parser qualified as Parser
import Unison.Syntax.TermParser qualified as Parser
import Unison.Term qualified as Term
import Unison.Type qualified as Type
import Unison.Typechecker.GivenSites qualified as Sites
import Unison.Var qualified as Var

test :: Test ()
test =
  let env enabled = Parser.ParsingEnv mempty (const (pure Nothing)) mempty Nothing False mempty enabled
      parse enabled source = runIdentity (Parser.run (Parser.root Parser.term) source (env enabled)) :: Either (Parser.Err Symbol) (Term.Term Symbol Ann)
      binding source = runIdentity (Parser.run (Parser.root Parser.binding) source (env True)) :: Either (Parser.Err Symbol) ((Ann, Symbol), Term.Term Symbol Ann)
      inspect enabled source action = either (crash . show) action (parse enabled source)
      nodes node = node : foldMap nodes (ABT.out node)
      roles = mapMaybe (sourceRole . ABT.annotation) . nodes
   in scope "given-syntax" $
        tests
          [ scope "given-mark-belongs-to-the-binder" $
              case binding "given dict : Nat = 42" of
                Right ((location, name), body) -> do
                  expectEqual name (Var.named "dict")
                  expectEqual (sourceRole location) (Just GivenBinder)
                  expectEqual (roles body) []
                Left err -> crash (show err),
            scope "qualified-declaration-does-not-inject-lambdas" $
              case binding "given f : Nat => Nat -> Nat = x -> x" of
                Right (_, Term.Ann' (Term.LamNamed' _ Term.Var' {}) Type.ImplicitArrow' {}) -> ok
                Right _ -> crash "parser changed user lambdas"
                Left err -> crash (show err),
            scope "local-given-mark-survives-block-construction" $
              inspect True "let\n  given dict : Nat = 42\n  dict" \term ->
                expectEqual (Map.size (Sites.markedBinders (Sites.prepare term))) 1,
            scope "unmarked-inner-shadow-does-not-become-given" $
              inspect True "let\n  given dict : Nat = 42\n  result = let\n    dict = 13\n    dict\n  result" \term ->
                expectEqual (Map.size (Sites.markedBinders (Sites.prepare term))) 1,
            scope "give-marks-only-the-application-head" $
              inspect True "give f 13" \case
                Term.App' head argument -> do
                  expectEqual (sourceRole (ABT.annotation head)) (Just ExplicitDictionaries)
                  expectEqual (roles argument) []
                _ -> crash "wrong explicit application",
            scope "give-parenthesized-application-marks-whole-expression" $
              inspect True "give (f 13)" \term -> do
                expectEqual (sourceRole (ABT.annotation term)) (Just ExplicitDictionaries)
                expectEqual (roles term) [ExplicitDictionaries],
            scope "escaped-give-remains-an-ordinary-name" $
              inspect True "`give` f" \term -> expectEqual (roles term) [],
            scope "give-in-argument-does-not-mark-the-parent" $
              inspect True "f (give g)" \term -> do
                expectEqual (sourceRole (ABT.annotation term)) Nothing
                expectEqual (Set.size (Sites.explicitSites (Sites.prepare term))) 1,
            scope "nested-parentheses-retain-the-marker" $
              inspect True "((give f))" \term -> expectEqual (roles term) [ExplicitDictionaries],
            scope "tuple-construction-keeps-child-markers-local" $
              inspect True "(give f, g)" \term -> do
                expectEqual (sourceRole (ABT.annotation term)) Nothing
                expectEqual (roles term) [ExplicitDictionaries],
            scope "disabled-give-remains-an-ordinary-name" $
              inspect False "give f" \term -> expectEqual (roles term) []
          ]

module Unison.Test.Typechecker.GivenSites (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.ABT qualified as ABT
import Unison.Parser.Ann (Ann (..), SiteId (..), SourceRole (..), atSite, siteId, withSourceRole)
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Symbol (Symbol)
import Unison.Term qualified as Term
import Unison.Typechecker.GivenSites
import Unison.Var qualified as Var

test :: Test ()
test =
  let x = Var.named "x" :: Symbol
      y = Var.named "y"
      v = Term.var External
      nested = Term.lam External (External, x) (Term.app External (v x) (Term.lam External (External, x) (Term.app External (v x) (v y))))
      prepared = prepare nested
      nodes node = node : foldMap nodes (ABT.out node)
      identities = map (siteId . ABT.annotation) . nodes . preparedTerm
      fresh = Map.elems (binderRenamings prepared)
   in scope "given-sites" $
        tests
          [ scope "same-location-distinct-sites" $ do
              let ids = identities prepared
              expect (all isJust ids)
              expectEqual (length ids) (Set.size (Set.fromList ids))
              expectEqual (map ABT.annotation (nodes (preparedTerm prepared))) (map ABT.annotation (nodes nested)),
            scope "binders-not-renamed-before-checking" $ do
              expectEqual (preparedTerm prepared) nested
              expectEqual [name | node <- nodes (preparedTerm prepared), ABT.Abs name _ <- [ABT.out node]] [x, x],
            scope "shadowed-binders-have-fresh-identities" $ do
              expectEqual (length fresh) 2
              expectEqual (Set.size (Set.fromList fresh)) 2
              expect (Set.disjoint (Set.fromList fresh) (Set.fromList (ABT.allVars nested))),
            scope "top-level-names-preserved" $ do
              let file = Term.letRec' True [(x, External, nested)] (v x)
                  p = prepare file
              expectEqual (Map.size (binderRenamings p)) 2
              expectEqual (preparedTerm p) file,
            scope "local-recursive-bindings-are-freshened" $ do
              let block = Term.letRec' False [(x, External, v y), (y, External, v x)] (v x)
              expectEqual (Map.size (binderRenamings (prepare block))) 2,
            scope "expression-depths-enclose-generated-parameters" $ do
              let p = prepare (Term.lam External (External, x) (Term.letRec' False [(y, External, v x)] (v y)))
                  levels = expressionDepths p
                  depth node = levels Map.! fromMaybe (error "test site missing") (siteId (ABT.annotation node))
              case preparedTerm p of
                lambda@(Term.LamNamed' _ block@(Term.LetRecNamed' [(_, binding)] body)) -> do
                  expectEqual (depth lambda) 0
                  expectEqual (depth block) 1
                  expectEqual (depth binding) 2
                  expectEqual (depth body) 2
                _ -> crash "wrong scope fixture",
            scope "nested-lexical-depths" $
              expectEqual (Map.elems (binderDepths prepared)) [1, 2],
            scope "recursive-group-shares-one-depth" $ do
              let block = Term.letRec' False [(x, External, v y), (y, External, v x)] (v x)
                  file = Term.letRec' True [(x, External, v y), (y, External, v x)] (v x)
              expectEqual (Map.elems (binderDepths (prepare block))) [1, 1]
              expectEqual (Map.elems (binderDepths (prepare file))) [0, 0],
            scope "renaming-preserves-binding-and-free-variables" $ do
              let renamed = renameLocals prepared
              expectEqual renamed nested
              expectEqual (ABT.freeVars renamed) (Set.singleton y)
              case renamed of
                Term.LamNamed' outer (Term.App' (Term.Var' outerUse) (Term.LamNamed' inner (Term.App' (Term.Var' innerUse) (Term.Var' free)))) -> do
                  expect (outer /= inner)
                  expectEqual outer outerUse
                  expectEqual inner innerUse
                  expectEqual free y
                _ -> crash "unexpected renamed tree",
            scope "renaming-mutual-recursion" $ do
              let block = Term.letRec' False [(x, External, v y), (y, External, v x)] (v x)
                  renamed = renameLocals (prepare block)
              expectEqual renamed block
              case renamed of
                Term.LetRecNamed' [(a, Term.Var' bUse), (b, Term.Var' aUse)] (Term.Var' result) -> do
                  expectEqual a aUse
                  expectEqual b bUse
                  expectEqual result a
                  expect (a /= x && b /= y)
                _ -> crash "unexpected recursive block",
            scope "top-level-reference-not-captured-by-local-name" $ do
              let file = Term.letRec' True [(x, External, Term.lam External (External, x) (v x))] (v x)
              case renameLocals (prepare file) of
                Term.LetRecNamed' [(top, Term.LamNamed' local (Term.Var' localUse))] (Term.Var' result) -> do
                  expectEqual top x
                  expectEqual result x
                  expect (local /= x)
                  expectEqual local localUse
                _ -> crash "unexpected file",
            scope "source-mark-identifies-only-the-marked-binder" $ do
              let p = prepare (Term.lam External (withSourceRole GivenBinder External, x) (Term.lam External (External, x) (v x)))
              expectEqual (Map.size (markedBinders p)) 1
              expectEqual (map snd (Map.elems (markedBinders p))) [1]
              expect (all (/= x) (map fst (Map.elems (markedBinders p)))),
            scope "top-level-given-keeps-its-public-identity" $ do
              let p = prepare (Term.letRec' True [(x, withSourceRole GivenBinder External, v y)] (v x))
              expectEqual (Map.elems (markedBinders p)) [(x, 0)],
            scope "explicit-dictionary-mark-is-one-expression" $ do
              let p = prepare (Term.app External (Term.var (withSourceRole ExplicitDictionaries External) x) (v y))
              case preparedTerm p of
                Term.App' head _ -> expectEqual (explicitSites p) (Set.fromList (toList (siteId (ABT.annotation head))))
                _ -> crash "wrong explicit fixture",
            scope "recursive-givens-visible-in-every-rhs" $ do
              let p = prepare (Term.letRec' False [(x, External, v y), (y, External, v x)] (v x))
                  marked = Map.keysSet (binderRenamings p)
                  visible = visibleGivens p marked
              case preparedTerm p of
                Term.LetRecNamed' bindings body ->
                  for_ (body : map snd bindings) \node ->
                    expectEqual (Map.lookup ((fromMaybe (error "test site missing")) (siteId (ABT.annotation node))) visible) (Just marked)
                _ -> crash "wrong recursive fixture",
            scope "nonrecursive-given-only-visible-in-body" $ do
              let p = prepare (Term.let1' False [(x, v y)] (v x))
                  marked = Map.keysSet (binderRenamings p)
                  visible = visibleGivens p marked
              case preparedTerm p of
                Term.Let1Named' _ rhs body -> do
                  expectEqual (Map.lookup ((fromMaybe (error "test site missing")) (siteId (ABT.annotation rhs))) visible) (Just Set.empty)
                  expectEqual (Map.lookup ((fromMaybe (error "test site missing")) (siteId (ABT.annotation body))) visible) (Just marked)
                _ -> crash "wrong nonrecursive fixture",
            scope "givens-do-not-leak-to-siblings" $ do
              let p = prepare (Term.app External (Term.lam External (External, x) (v x)) (Term.lam External (External, y) (v y)))
                  marked = Map.keysSet (binderRenamings p)
                  visible = visibleGivens p marked
              case preparedTerm p of
                Term.App' (Term.LamNamed' _ left) (Term.LamNamed' _ right) -> do
                  let at node = visible Map.! (fromMaybe (error "test site missing")) (siteId (ABT.annotation node))
                  expectEqual (Set.size (at left)) 1
                  expectEqual (Set.size (at right)) 1
                  expect (Set.disjoint (at left) (at right))
                _ -> crash "wrong sibling fixture",
            scope "unmarked-shadow-does-not-replace-given" $ do
              let marked = Set.singleton (fst (Map.findMin (binderRenamings prepared)))
                  visible = visibleGivens prepared marked
                  innermost = last (nodes (preparedTerm prepared))
              expectEqual (Map.lookup ((fromMaybe (error "test site missing")) (siteId (ABT.annotation innermost))) visible) (Just marked),
            scope "name-resolution-retains-prepared-identities" $ do
              let p = prepare (Term.lam External (External, x) (Term.resolve External External "value"))
                  replace node@Term.Blank' {} = Just (Term.ref (ABT.annotation node) (Reference.Builtin "value"))
                  replace _ = Nothing
                  resolved = ABT.visitPure replace (preparedTerm p)
              case acceptResolvedTerm p resolved of
                Just result -> do
                  expectEqual (preparedTerm result) resolved
                  expectEqual (binderRenamings result) (binderRenamings p)
                  expectEqual (expressionDepths result) (expressionDepths p)
                Nothing -> crash "valid name replacement rejected",
            scope "name-resolution-cannot-change-binders" $ do
              let p = prepare nested
              expect (isNothing (acceptResolvedTerm p (renameLocals p))),
            scope "name-resolution-cannot-change-source-roles" $ do
              let p = prepare (v x)
                  source = preparedTerm p
                  marked = ABT.annotate (withSourceRole ExplicitDictionaries (ABT.annotation source)) source
              expect (isNothing (acceptResolvedTerm p marked)),
            scope "name-resolution-cannot-reorder-expressions" $ do
              let p = prepare (Term.app External (v x) (v y))
              case preparedTerm p of
                node@(Term.App' left right) ->
                  expect (isNothing (acceptResolvedTerm p (Term.app (ABT.annotation node) right left)))
                _ -> crash "wrong application fixture",
            scope "name-resolution-cannot-replace-an-existing-reference" $ do
              let p = prepare (Term.ref External (Reference.Builtin "before") :: Term.Term Symbol Ann)
                  replacement = Term.ref (ABT.annotation (preparedTerm p)) (Reference.Builtin "after")
              expect (isNothing (acceptResolvedTerm p replacement)),
            scope "name-resolution-cannot-drop-identities" $ do
              let p = prepare (Term.resolve External External "value" :: Term.Term Symbol Ann)
              expect (isNothing (acceptResolvedTerm p (Term.ref External (Reference.Builtin "value")))),
            scope "deterministic-and-replaces-old-identities" $ do
              let stale = ABT.amap (atSite (SiteId 99)) nested
              expectEqual (identities (prepare stale)) (identities prepared)
              expectEqual (binderRenamings (prepare stale)) (binderRenamings prepared)
          ]

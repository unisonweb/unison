-- | Identify dictionary insertion sites and local binders before typechecking.
module Unison.Typechecker.GivenSites
  ( PreparedTerm,
    prepare,
    preparedTerm,
    binderRenamings,
    renameLocals,
    binderDepths,
    expressionDepths,
    visibleGivens,
    markedBinders,
    explicitSites,
    acceptResolvedTerm,
  )
where

import Control.Monad.State.Strict (evalState, state)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.ABT qualified as ABT
import Unison.Blank qualified as Blank
import Unison.Parser.Ann (Ann, SiteId (..), SourceRole (..), atSite, siteId, sourceRole)
import Unison.Prelude
import Unison.Term (Term)
import Unison.Term qualified as Term
import Unison.Var (Var)
import Unison.Var qualified as Var

data PreparedTerm v = PreparedTerm
  { preparedTerm :: Term v Ann,
    binderRenamings :: Map SiteId v,
    binderDepths :: Map SiteId Int,
    expressionDepths :: Map SiteId Int
  }

-- | Assign identities even when nodes share a source range. Plan fresh local
-- names without changing binders yet: duplicate binding/pattern diagnostics
-- must run on the original names. File-level names remain unchanged.
prepare :: (Var v) => Term v Ann -> PreparedTerm v
prepare original = PreparedTerm numbered renamings (depths 0 numbered) (expressionLevels 0 numbered)
  where
    numbered = flip evalState 0 $ ABT.rewriteDown_ identify original
    identify node = state $ \next ->
      let location = atSite (SiteId next) (ABT.annotation node)
          numbered = case node of
            Term.Blank' blank -> ABT.tm' location (Term.Blank (location <$ blank))
            _ -> ABT.annotate location node
       in (numbered, next + 1)
    nodes node = node : foldMap nodes (ABT.out node)
    allNodes = nodes numbered
    topSites =
      Set.fromList
        [ site
        | Term.LetRecNamedAnnotatedTop' True _ bindings _ <- allNodes,
          ((location, _), _) <- bindings,
          Just site <- [siteId location]
        ]
    locals =
      [ (site, v)
      | node <- allNodes,
        ABT.Abs v _ <- [ABT.out node],
        Just site <- [siteId (ABT.annotation node)],
        Set.notMember site topSites
      ]
    depths depth node = case node of
      Term.LetRecNamedAnnotatedTop' top _ bindings body ->
        let here = if top then depth else depth + 1
         in Map.fromList [(site, here) | ((location, _), _) <- bindings, Just site <- [siteId location]]
              <> foldMap (depths here) (body : map snd bindings)
      _ -> case ABT.out node of
        ABT.Abs _ body ->
          Map.fromList [(site, depth + 1) | Just site <- [siteId (ABT.annotation node)]] <> depths (depth + 1) body
        other -> foldMap (depths depth) other
    -- An implicit parameter introduced at depth d is inside that expression's
    -- enclosing scope, but outside any explicit binders in its source body.
    expressionLevels depth node =
      Map.fromList [(site, depth) | Just site <- [siteId (ABT.annotation node)]] <> case node of
        Term.LetRecNamedAnnotatedTop' top _ bindings body ->
          foldMap (expressionLevels (if top then depth else depth + 1)) (body : map snd bindings)
        _ -> case ABT.out node of
          ABT.Abs _ body -> expressionLevels (depth + 1) body
          other -> foldMap (expressionLevels depth) other
    renamings = Map.fromList $
      flip evalState (Set.fromList (ABT.allVars original)) $
        for locals \(site, v) -> state $ \used ->
          let fresh = Var.freshIn used v
           in ((site, fresh), Set.insert fresh used)

-- | Bind parser marks to identities, never to a set of textual variable names.
markedBinders :: PreparedTerm v -> Map SiteId (v, Int)
markedBinders PreparedTerm {preparedTerm, binderRenamings, binderDepths} = go preparedTerm
  where
    go node =
      let entry = case ABT.out node of
            ABT.Abs v _
              | sourceRole (ABT.annotation node) == Just GivenBinder ->
                  Map.fromList [(site, (Map.findWithDefault v site binderRenamings, depth)) | Just site <- [siteId (ABT.annotation node)], Just depth <- [Map.lookup site binderDepths]]
            _ -> Map.empty
       in entry <> foldMap go (ABT.out node)

explicitSites :: PreparedTerm v -> Set SiteId
explicitSites PreparedTerm {preparedTerm} = go preparedTerm
  where
    go node =
      Set.fromList [site | sourceRole (ABT.annotation node) == Just ExplicitDictionaries, Just site <- [siteId (ABT.annotation node)]]
        <> foldMap go (ABT.out node)

-- | Adopt TDNR's leaf replacements while retaining planned binder identities.
-- Re-preparing the resolved term could change the fresh-name supply or site IDs.
-- Reject changes to scopes, source roles, types, or the expression structure.
acceptResolvedTerm :: (Var v) => PreparedTerm v -> Term v Ann -> Maybe (PreparedTerm v)
acceptResolvedTerm prepared resolved =
  if compatible (preparedTerm prepared) resolved then Just (prepared {preparedTerm = resolved}) else Nothing
  where
    compatible original replacement =
      let a = ABT.annotation original; b = ABT.annotation replacement
       in a == b && siteId a == siteId b && sourceRole a == sourceRole b && case original of
            Term.Blank' (Blank.Recorded Blank.Resolve {}) ->
              original == replacement || case replacement of
                Term.Var' _ -> True
                Term.Ref' _ -> True
                Term.Constructor' _ -> True
                Term.Request' _ -> True
                _ -> False
            _ -> case (ABT.out original, ABT.out replacement) of
              (ABT.Var v, ABT.Var w) -> v == w
              (ABT.Abs v body, ABT.Abs w body') -> v == w && compatible body body'
              (ABT.Cycle body, ABT.Cycle body') -> compatible body body'
              (ABT.Tm f, ABT.Tm g) -> void f == void g && sameTop f g && and (zipWith compatible (toList f) (toList g))
              _ -> False
    sameTop (Term.Let top _ _) (Term.Let top' _ _) = top == top'
    sameTop (Term.LetRec top _ _) (Term.LetRec top' _ _) = top == top'
    sameTop _ _ = True

-- | Capture source scope before inference splits recursive blocks into dependency
-- groups. A forward given remains visible even when its type is inferred later.
visibleGivens :: PreparedTerm v -> Set SiteId -> Map SiteId (Set SiteId)
visibleGivens PreparedTerm {preparedTerm} marked = go Set.empty preparedTerm
  where
    go visible node =
      let here = siteId (ABT.annotation node)
          entry = Map.fromList [(site, visible) | Just site <- [here]]
       in entry <> case ABT.out node of
            ABT.Abs _ body ->
              let inside = maybe visible (\site -> if Set.member site marked then Set.insert site visible else visible) here
               in go inside body
            other -> foldMap (go visible) other

-- | Use this after checking, so generated dictionary references can refer to
-- unique local bindings without being captured by a same-named inner binder.
renameLocals :: (Ord v) => PreparedTerm v -> Term v Ann
renameLocals PreparedTerm {preparedTerm, binderRenamings} = go Map.empty preparedTerm
  where
    go names node =
      let location = ABT.annotation node
       in case ABT.out node of
            ABT.Var v -> ABT.annotatedVar location (Map.findWithDefault v v names)
            ABT.Abs v body ->
              let fresh = fromMaybe v (siteId location >>= (`Map.lookup` binderRenamings))
               in ABT.abs' location fresh (go (Map.insert v fresh names) body)
            ABT.Cycle body -> ABT.cycle' location (go names body)
            ABT.Tm functor -> ABT.tm' location (go names <$> functor)

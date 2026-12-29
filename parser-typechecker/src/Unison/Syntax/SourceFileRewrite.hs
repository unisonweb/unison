-- | Source rewrites leave compiler-generated class getters with their declaration.
module Unison.Syntax.SourceFileRewrite (rewrite, restrictToBindings) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Unison.Parser.Ann (Ann, SourceRole (ClassField), sourceRole)
import Unison.Prelude
import Unison.Term (Term)
import Unison.UnisonFile qualified as UF
import Unison.Var (Var)

-- | A class's getters are regenerated from its fields when source is printed.
-- Rewriting those synthetic bodies would otherwise silently lose changes.
rewrite :: (Var v) => Set v -> (Term v Ann -> Maybe (Term v Ann)) -> UF.UnisonFile v Ann -> ([v], UF.UnisonFile v Ann)
rewrite leaveAlone transform file = UF.rewrite (leaveAlone <> classGetters file) transform file

-- | Keep the metadata required to print declarations even when the caller only
-- wants changed user bindings. Watches retain the ordinary rewrite behavior.
restrictToBindings :: (Var v) => Set v -> UF.UnisonFile v Ann -> UF.UnisonFile v Ann
restrictToBindings selected file =
  file {UF.terms = Map.restrictKeys (UF.terms file) (selected <> classGetters file)}

classGetters :: (Var v) => UF.UnisonFile v Ann -> Set v
classGetters file = Set.fromList [v | (v, a, _) <- UF.termBindings file, Just (ClassField _) <- [sourceRole a]]

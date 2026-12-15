module Main where

import EasyTest
import System.Environment (getArgs)
import Unison.Test.Merge.ImplicitRender qualified as ImplicitRender
import Unison.Test.Merge.NamespaceMarks qualified as NamespaceMarks
import Unison.Test.Merge.Render qualified as Render

main :: IO ()
main = do
  let suite = tests [NamespaceMarks.test, Render.test, ImplicitRender.test]
  args <- getArgs
  case args of
    [] -> run suite
    [prefix] -> runOnly prefix suite
    _ -> error "expected at most one test prefix"

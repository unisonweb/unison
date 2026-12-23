module Main where

import EasyTest
import System.Environment (getArgs)
import Unison.Test.Merge.NamespaceMarks qualified as NamespaceMarks

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> run NamespaceMarks.test
    [prefix] -> runOnly prefix NamespaceMarks.test
    _ -> error "expected at most one test prefix"

module Unison.Test.Codebase.FileMarks (test) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import EasyTest
import Unison.Builtin qualified as Builtin
import Unison.Codebase.Branch qualified as Branch
import Unison.Codebase.BranchUtil qualified as BranchUtil
import Unison.Codebase.Classes qualified as Classes
import Unison.Codebase.FileMarks qualified as Marks
import Unison.Codebase.Givens qualified as Givens
import Unison.Codebase.Path qualified as Path
import Unison.FileParsers qualified as Files
import Unison.Hashing.V2.Convert qualified as Hashing
import Unison.Parser.Ann (Ann)
import Unison.Parsers qualified as Parsers
import Unison.Prelude
import Unison.Reference qualified as Reference
import Unison.Referent qualified as Referent
import Unison.Result qualified as Result
import Unison.Symbol (Symbol)
import Unison.Syntax.Name qualified as Name
import Unison.Syntax.Parser qualified as Parser
import Unison.UnisonFile qualified as UF
import Unison.Util.Defns (Defns (..))

-- Use checked source provenance, rather than hand-made marker annotations.
test :: Test ()
test =
  scope "codebase.file-marks" $
    let parsingEnv = Parser.ParsingEnv mempty (const (pure Nothing)) Builtin.names Nothing False mempty True
        checked source action = case runIdentity (Parsers.parseFile "marks.u" source parsingEnv) of
          Left err -> crash (show err)
          Right file ->
            let env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parsingEnv) [] (const (pure Builtin.typeLookup)) file)
             in case Files.synthesizeFileWithGivens env [] file of
                  Result.Result _ (Just checkedFile) -> action checkedFile
                  Result.Result notes Nothing -> crash (show notes)
        split = Path.splitFromName . Name.unsafeParseVar
        adds file =
          let Defns terms types = UF.namespaceBindingsMap file
           in [BranchUtil.makeAddTermName (split name) (Reference.fromId <$> ref) | (name, ref) <- Map.toList terms]
                <> [BranchUtil.makeAddTypeName (split name) (Reference.fromId ref) | (name, ref) <- Map.toList types]
        apply file = Branch.batchUpdates (adds file <> Marks.updates file) (Branch.empty0 :: Branch.Branch0 Identity)
        givenNames = Set.unions . Map.elems . Givens.givenTermNames
        names = Set.fromList . map Name.unsafeParseText
        fixture = "namespace nested\nstructural class Box = { get : Nat }\ngiven box : Box = Box.Box 42\nordinary = 13"
     in tests
          [ scope "marks-exact-checked-definitions" $ checked fixture \file -> do
              let marked = apply file
                  child = Branch.getAt0 (Path.fromName (Name.unsafeParseText "nested")) marked
              expectEqual (givenNames marked) (names ["nested.box"])
              case Map.elems (UF.dataDeclarationsId' file) of
                [(ref, _)] -> expect (Classes.isClass (Reference.fromId ref) child)
                _ -> crash "missing checked class",
            scope "missing-definitions-are-not-introduced" $ checked fixture \file ->
              expectEqual (Hashing.hashBranch0 (Branch.batchUpdates (Marks.updates file) (Branch.empty0 :: Branch.Branch0 Identity))) (Hashing.hashBranch0 (Branch.empty0 :: Branch.Branch0 Identity)),
            scope "replaced-references-are-not-marked" $ checked "given value : Nat = 42" \file -> do
              let wrong = Branch.batchUpdates [BranchUtil.makeAddTermName (Path.splitFromName (Name.unsafeParseText "value")) (Referent.Ref (Reference.Builtin "Nat.+"))] (Branch.empty0 :: Branch.Branch0 Identity)
              expectEqual (givenNames (Branch.batchUpdates (Marks.updates file) wrong)) Set.empty,
            scope "ordinary-declarations-have-no-marks" $ checked "structural type Box = { get : Nat }\nvalue = 42" \file ->
              expect (null (Marks.updates file)),
            scope "duplicate-application-is-idempotent" $ checked fixture \file -> do
              let marked = apply file
              expectEqual (Hashing.hashBranch0 (Branch.batchUpdates (Marks.updates file) marked)) (Hashing.hashBranch0 marked),
            scope "unmarked-left-biased-binding-wins" $ do
              let parse source = runIdentity (Parsers.parseFile "merge.u" source parsingEnv) :: Either (Parser.Err Symbol) (UF.UnisonFile Symbol Ann)
              case (parse "value = 13", parse "given value : Nat = 42") of
                (Right ordinary, Right given) -> do
                  let file = UF.leftBiasedMerge ordinary given
                      env = runIdentity (Files.computeTypecheckingEnvironment (Files.ShouldUseTndr'Yes parsingEnv) [] (const (pure Builtin.typeLookup)) file)
                  case Files.synthesizeFileWithGivens env [] file of
                    Result.Result _ (Just checkedFile) -> expect (null (Marks.updates checkedFile))
                    Result.Result notes Nothing -> crash (show notes)
                _ -> crash "parse failed"
          ]

-- | What a backend that runs a loop's block a batch at a time can skip
-- ("Unison.Runtime.Loop.IR"), found here and written
-- into the program as 'Note's (of a block: at its start; of a variable:
-- before each store of it), so that the backend decides nothing:
--
-- * 'Straight': a variable stored into an array whose definition can
--   write the array itself, instead of a column that is then copied;
--
-- * 'NoColumns': a block every variable of which is the enclosing
--   block's, a run of an array, or written straight to where it goes;
--
-- * 'AnyOrder': a block that stores nothing and has no loop in it.
--
-- It reads the program as the backend will run it: a 'Piece' here is one
-- whose compiled code is ready (the others' statements are as they were,
-- with no 'Piece' before them), so this is the last thing done to a
-- program, each time an instance of it is made.
module Unison.Runtime.Loop.IR.Notes
  ( notes,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Set qualified as Set
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.PrimitiveArray.Lambda (Lam (..), planBits)

type S = (Stmt V Block, [V])

-- | A block's statements, by the pieces they are in.
data Unit
  = -- | a kernel: its 'Let's, and the variables of them read after it
    UKernel [S] [V]
  | -- | a stage: its statements (a running total's: the total last), the
    -- variables it defines, and the closes it works out
    UStage [S] [V] [Total V]
  | UOne S

-- | The program with each loop's block noted.
notes :: Program -> Program
notes (Program ins blk0) = Program ins (outer blk0)
  where
    given = Set.fromList [v | (v, t) <- ins, t /= InWord]
    -- (the arrays whose elements are words: what computes a word can
    -- write it there itself. Into another array a store narrows it.)
    wordArrays = Set.fromList [v | (v, t) <- ins, wordsInput t]
    outer = \case
      Then' s vs rest -> Then' (within s) vs (outer rest)
      End' e -> End' e
    within = \case
      Nested l o body -> Nested l o (inner body)
      s -> s
    inner blk0'
      | sequential blk0' = outer blk0'
    inner blk0' =
      let blk = outer blk0'
          imported = Set.fromList [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v given]
          (us, ending, done) = units blk
          stores = [(w, off, p) | UOne (Emit (StoreAt _ off) [Var w] p, _) <- us]
          -- a stored variable that something before the store gives as
          -- words it can write anywhere
          straight = nubOrd [w | (before, UOne (Emit (StoreAt a _) [Var w] _, _)) <- zip (prefixes us) us, Set.member a wordArrays, any (gives w) before, w `notElem` narrowed]
          -- (a variable also stored into an array of fewer bits keeps its
          -- column, which that store reads)
          narrowed = [w | UOne (Emit (StoreAt a _) [Var w] _, _) <- us, Set.notMember a wordArrays]
          -- one that is written at its place: every slot's, from a place
          -- that is one number for the segment
          direct w = w `elem` straight && or [p == LitB True && fixed off | (w', off, p) <- stores, w' == w]
          fixed = \case
            Lit _ -> True
            Var v -> Set.member v imported
            LitB _ -> False
          from run v = Set.member v imported || Set.member v run
          isRun run = \case
            Var v -> Set.member v run
            _ -> False
          wholeRun run t = reach t == 0 && whole t == Nothing && present t == LitB True && all (isRun run) (inputs t)
          -- whether no variable needs a column
          streams run = \case
            [] -> case ending of
              -- (a close a stage doesn't work out reads every slot of runs)
              Finish cs -> and [maybe False (wholeRun run) (totalOf c) | (i, c) <- zip [0 :: Int ..] cs, i `notElem` done]
              Results _ -> False
            u : more ->
              let next = streams run more
               in case u of
                    UOne (Let _ (LoadRun _ _), [v]) -> streams (Set.insert v run) more
                    UKernel lets outs ->
                      all (from run) (outside lets [])
                        && and [t /= TBool && direct v | (Let t _, [v]) <- lets, v `elem` outs]
                        && next
                    UStage ss vs ts -> all (from run) (outside ss ts) && all direct vs && next
                    UOne (Emit (StoreAt _ _) [Var w] _, _) -> w `elem` straight && next
                    UOne (Let _ (Apply _ as), [v]) -> all (from run) [x | Var x <- as] && direct v && next
                    UOne (Scan t, [v]) -> wholeRun run t && direct v && next
                    UOne (ScanLeft t, [v]) -> wholeRun run t && direct v && next
                    -- (these are nothing to a backend)
                    UOne (Note {}, _) -> next
                    _ -> False
          every = concat [case u of UKernel ss _ -> ss; UStage ss _ _ -> ss; UOne s -> [s] | u <- us]
          anyOrder = not (or [case s of Emit {} -> True; Nested {} -> True; _ -> False | (s, _) <- every])
          -- (a total that carries on from a segment to the next: the
          -- segments in order, a batch a segment's)
          carried =
            or [reach t /= 0 | (s, _) <- every, Just t <- [case s of Scan t -> Just t; ScanLeft t -> Just t; _ -> Nothing]]
              || (case ending of Finish cs -> any (maybe False ((/= 0) . reach) . totalOf) cs; Results _ -> False)
          found = if carried then [] else [NoColumns | streams Set.empty us] ++ [AnyOrder | anyOrder]
          -- (a variable's note is where the variable is defined: before
          -- each store of it)
          marked = \case
            Then' s@(Emit (StoreAt _ _) [Var w] _) vs rest
              | w `elem` straight -> Then' (Note (Straight w)) [] (Then' s vs (marked rest))
            Then' s vs rest -> Then' s vs (marked rest)
            End' e -> End' e
       in foldr (\x r -> Then' (Note x) [] r) (marked blk) found
    totalOf = \case
      Reduce t -> Just t
      Fold t -> Just t
      Exited _ -> Nothing
    totalReads t = [v | Var v <- initial t ++ inputs t ++ [present t] ++ captured t]
    -- the variables some statements (and totals) read that they don't define
    outside ss ts =
      let defined = concatMap snd ss
       in nubOrd [v | v <- [x | (s, _) <- ss, Var x <- stmtAtoms s] ++ concatMap totalReads ts, v `notElem` defined]
    gives w = \case
      UKernel lets outs -> w `elem` outs && or [v == w | (Let TWord _, [v]) <- lets]
      UStage _ vs _ -> w `elem` vs
      UOne (Let _ (Apply lam _), [v]) -> v == w && not (planBits (lamPlan lam))
      UOne (Scan t, [v]) -> v == w && length (initial t) == 1
      UOne (ScanLeft t, [v]) -> v == w && length (initial t) == 1
      _ -> False
    prefixes xs = [take i xs | i <- [0 .. length xs - 1]]
    -- a block's units, its ending, and the closes that stages work out
    units :: Block -> ([Unit], Ending V, [Int])
    units = \case
      -- (the steps' function: its statements are the block's as they are)
      Then' (Piece OfSteps _) _ more -> units more
      Then' (Piece kind n) _ more ->
        let (ss, rest) = split n more
            (us, e, done) = units rest
            closes = case e of
              Finish cs -> cs
              Results _ -> []
         in case kind of
              OfLets -> (UKernel ss [v | (_, [v]) <- ss, Set.member v (ABTN.freeVars rest)] : us, e, done)
              OfRunning -> (UStage ss (concat (take 1 (reverse (map snd ss)))) [] : us, e, done)
              OfCloses is -> (UStage ss [] [t | (i, c) <- zip [0 :: Int ..] closes, i `elem` is, Just t <- [totalOf c]] : us, e, is ++ done)
              OfStore -> (UStage ss [] [] : us, e, done)
      Then' s vs rest -> let (us, e, done) = units rest in (UOne (s, vs) : us, e, done)
      End' e -> ([], e, [])
    split :: Int -> Block -> ([S], Block)
    split n b = case b of
      Then' s vs rest | n > 0 -> let (ss, r) = split (n - 1) rest in ((s, vs) : ss, r)
      _ -> ([], b)

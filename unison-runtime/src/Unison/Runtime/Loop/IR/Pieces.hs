-- | The last rewrite of the one IR ("Unison.Runtime.Loop.IR"): which statements of a loop's block compiled code takes
-- together. It reorders the statements of a block (keeping every
-- statement after what it reads, and the stores in their order) and puts
-- a 'Piece' before each group, so that a backend only has to follow them:
--
-- * a /kernel/: 'Let's that only compute, as one function over a batch;
--
-- * a /stage of Lets/: 'Let's with the slot's number among them, as one
--   loop over a segment, the number in a register and not a column;
--
-- * a /stage/: the statements that only a total reads (a 'Scan', a
--   'ScanLeft', or closes of the block's 'Finish' of one kind), with the
--   total, as one loop over a segment;
--
-- * /steps/: a block run a slot at a time, as one loop over a segment's
--   slots in order, its own pieces in it as they are (the piece is
--   before them, of all of them).
--
-- An 'Until' that only a total reads is a statement of the total's stage.
-- The slot's number is worked out again in each piece that reads it
-- ('recomputed').
--
-- The program means what it did: a 'Piece' means nothing, and a backend
-- with no compiled code for one runs its statements as they are.
module Unison.Runtime.Loop.IR.Pieces
  ( pieces,
  )
where

import Control.Monad (forM)
import Control.Monad.State.Strict (State, evalState, state)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Kernel (Item (..), TotalKind (..), kernelable, stage)
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

type S = (Stmt V Block, [V])

-- | The program with the statements of each loop's block grouped into
-- pieces. (The program's own block runs once: it has none.)
pieces :: Program -> Program
pieces (Program ins blk0) = Program ins (again (outer Map.empty blk0))
  where
    -- (names for the copies: after every name of the program)
    again blk = evalState (recomputed blk) (1 + maximum (0 : [n | Symbol n _ <- map fst ins ++ names blk]))
    names = \case
      Then' s vs rest -> vs ++ (case s of Nested _ _ body -> names body; _ -> []) ++ names rest
      End' _ -> []
    inputs = Set.fromList [v | (v, t) <- ins, t /= InWord]
    -- the arrays a stage can load from itself, with what their elements are
    loadable = Map.fromList [(v, t) | (v, it) <- ins, Just t <- [loadTag it]]
    typed tys s vs = case (s, vs) of
      (Let t _, [v]) -> Map.insert v t tys
      (Until _, [v]) -> Map.insert v TBool tys
      (Carried _ as, _) -> foldr (\(v, (t, _)) -> Map.insert v t) tys (zip vs as)
      _ -> foldr (\v -> Map.insert v TWord) tys vs
    build (ss, e) = foldr (\(s, vs) r -> Then' s vs r) (End' e) ss
    outer tys = \case
      Then' s vs rest -> Then' (within tys s) vs (outer (typed tys s vs) rest)
      End' e -> End' e
    within tys = \case
      Nested l o body -> Nested l o (inner tys body)
      s -> s
    inner outerTys blk
      -- (a block run a slot at a time: its steps one function too, where
      -- that compiles; the statements are the block's either way)
      | sequential blk = let (ss, e) = go tys0 Set.empty [] blk in build ((Piece OfSteps (length ss), []) : ss, e)
      | otherwise = build (go tys0 Set.empty [] blk)
      where
        -- (the enclosing block's variables that the block reads)
        imported = [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v inputs]
        tys0 = Map.fromList [(v, Map.findWithDefault TWord v outerTys) | v <- imported]
        -- (Lets with the slot's number among them: whether they compile
        -- as one function)
        flushIn tys = flush (\its -> viable tys its (KLets [v | ILet _ _ v <- its]) [])
        viable tys items kind ts =
          isJust (stage (\v -> Map.findWithDefault TWord v tys) imported (`Map.lookup` loadable) items kind ts)
        -- Statements that only compute, of something that varies in the
        -- block, wait (in order) for the first statement that reads one of
        -- them. If that is a total, those that only it reads go with it,
        -- as a stage; of the others, each run of Lets that a kernel can
        -- take is one.
        go tys here pend = \case
          blk'@(Then' s vs rest) ->
            let reads = [v | Var v <- stmtAtoms s] ++ (case s of Nested _ _ body -> Set.toList (ABTN.freeVars body); _ -> [])
                waits = any (`elem` itemVars pend) reads
                tys' = typed tys s vs
                here' = foldr Set.insert here vs
                running = case s of
                  -- (one that carries on from a segment to the next is
                  -- the interpreter's)
                  Scan t | reach t == 0 -> Just (KScan, t)
                  -- (a scanLeft carried along a flattened loop is a
                  -- stage's too: it goes on from the segment before)
                  -- (one that starts again where a Boolean of the segment
                  -- out there says, too: 'IR.Kernel.stage' says if it can)
                  ScanLeft t | reach t >= 0 -> Just (KScanLeft, t)
                  _ -> Nothing
                delays = \case
                  Index -> True
                  Load a _ -> Map.member a loadable
                  LoadRun a _ -> Map.member a loadable
                  LoadStep a _ _ -> Map.member a loadable
                  e -> kernelable e && any (`Set.member` here) [u | Var u <- expAtoms e]
                after more = let (ss, e) = go tys' here' [] rest in (more ++ ss, e)
             in case (s, vs) of
                  (Let t e, [v]) | delays e -> go tys' here' (pend ++ [ILet t e v]) rest
                  -- (an Until waits: if only a total reads it, it is
                  -- worked out in the total's own loop)
                  (Until a, [v]) | waits -> go tys' here' (pend ++ [IUntil a v]) rest
                  (Check p ok, []) | waits -> go tys here (pend ++ [ICheck p ok]) rest
                  -- (a store waits too: what comes after it may be worked
                  -- out with what it stores)
                  (Emit sink ws p, []) | waits -> go tys here (pend ++ [IEmit sink ws p]) rest
                  _
                    | Just (kind, t) <- running ->
                        let inl = inlined pend (readsOf t) (ABTN.freeVars rest) True
                         in if viable tys (map snd inl) kind [t] && null (readersOf (map snd inl) (without pend inl))
                              then after (flushIn tys (without pend inl) ++ [(Piece OfRunning (length inl + 1), [])] ++ map (plain . snd) inl ++ [(s, vs)])
                              else after (flushIn tys pend ++ [(s, vs)])
                    | waits -> let (ss, e) = go tys here [] blk' in (flushIn tys pend ++ ss, e)
                    | otherwise -> let (ss, e) = go tys' here' pend rest in ((within tys s, vs) : ss, e)
          -- a loop that only stores, into or from an array of fewer than
          -- 64 bits: the store and what it reads are one stage
          End' (Finish []) | Just l <- storing tys pend -> (l, Finish [])
          End' (Finish cs) ->
            let -- (by their places in the Finish; an Exited is the
                -- interpreter's)
                totals = [(i, kt) | (i, c) <- zip [0 :: Int ..] cs, Just kt <- [case c of Reduce t -> Just (KReduce, t); Fold t -> Just (KFold, t); Exited _ -> Nothing]]
                others i = Set.fromList (concat [readsOf t | (j, (_, t)) <- totals, j /= i])
                ts1 = map (snd . snd) totals
                -- (totals of one kind are one stage, if that compiles)
                inlAll = inlined pend (concatMap readsOf ts1) Set.empty True
                merged = case nubOrd (map (fst . snd) totals) of
                  [kind] | length cs > 1, length totals == length cs, all ((== 0) . reach) ts1, viable tys (map snd inlAll) kind ts1 -> Just inlAll
                  _ -> Nothing
                singles = case merged of
                  Just _ -> []
                  Nothing ->
                    [ (i, inl)
                    | (i, (kind, t)) <- totals,
                      let inl = inlined pend (readsOf t) (others i) (length cs == 1),
                      -- (a fold or a reduce carried from segment to segment)
                      reach t == 0 || (reach t > 0 && anew t == Nothing),
                      viable tys (map snd inl) kind [t]
                    ]
                inl = maybe (concatMap snd singles) id merged
                staged is l = (Piece (OfCloses is) (length l), []) : map (plain . snd) l
                stages = case merged of
                  Just l -> staged [0 .. length cs - 1] l
                  Nothing -> concat [staged [i] l | (i, l) <- singles]
             in -- (a statement left that reads what the stage would take, which
                -- the stage works out in its own loop: no stage, the statements
                -- as they are)
                if null (readersOf (map snd inl) (without pend inl))
                  then (flushIn tys (without pend inl) ++ stages, Finish cs)
                  else (flushIn tys pend, Finish cs)
          End' e -> (flushIn tys pend, e)

        -- Of the statements left when a stage takes some, those that read
        -- what it took.
        readersOf taken left =
          let vs = Set.fromList (itemVars taken)
           in [it | it <- left, any (`Set.member` vs) (itemReads it)]
        storing tys pend = case reverse pend of
          IEmit (StoreAt a _) [_] (LitB True) : before
            | all (\case IEmit {} -> False; _ -> True) before,
              any narrow (a : [x | ILet _ (LoadRun x _) _ <- before] ++ [x | ILet _ (Load x _) _ <- before] ++ [x | ILet _ (LoadStep x _ _) _ <- before]),
              viable tys pend KStore [] ->
                Just ((Piece OfStore (length pend), []) : map plain pend)
          _ -> Nothing
        narrow a = maybe False (>= 4) (Map.lookup a loadable)
    readsOf (Total _ zs xs p cs _ w a _) = [v | Var v <- zs ++ xs ++ [p] ++ cs ++ maybe [] pure w ++ maybe [] pure a]
    expAtoms e = stmtAtoms (Let TWord e :: Stmt V ())
    itemReads = \case
      ILet _ e _ -> [u | Var u <- expAtoms e]
      ICheck p ok -> [u | Var u <- [p, ok]]
      IEmit sink ws p -> [u | Var u <- ws ++ [p] ++ [o | StoreAt _ o <- [sink]]]
      IUntil a _ -> [u | Var u <- [a]]
    itemVars = concatMap (\case ILet _ _ v -> [v]; IUntil _ v -> [v]; _ -> [])
    plain :: Item -> S
    plain = \case
      ILet t e v -> (Let t e, [v])
      ICheck p ok -> (Check p ok, [])
      IEmit sink ws p -> (Emit sink ws p, [])
      IUntil a v -> (Until a, [v])
    -- the delayed statements (each with its place among them) that only
    -- a total reads (itself, or through others of them), given what is
    -- read elsewhere: they are worked out in the total's own loop. A
    -- check is, if the total is the only one they could go to
    inlined pend reads elsewhere checks =
      let pick (out, acc) it = case snd it of
            ILet _ _ v | Set.member v out -> (foldr Set.insert out (itemReads (snd it)), acc)
            IUntil _ v | Set.member v out -> (foldr Set.insert out (itemReads (snd it)), acc)
            ICheck {} | not checks -> (foldr Set.insert out (itemReads (snd it)), acc)
            IEmit {} -> (foldr Set.insert out (itemReads (snd it)), acc)
            _ -> (out, it : acc)
          candidates = snd (foldl pick (elsewhere, []) (reverse (zip [0 :: Int ..] pend)))
          need (wanted, acc) it = case snd it of
            ILet _ _ v | Set.notMember v wanted -> (wanted, acc)
            IUntil _ v | Set.notMember v wanted -> (wanted, acc)
            _ -> (foldr Set.insert wanted (itemReads (snd it)), it : acc)
       in snd (foldl need (Set.fromList reads, []) (reverse candidates))
    without pend inl = [it | (i, it) <- zip [0 :: Int ..] pend, i `notElem` map fst inl]
    kernels = \case
      -- (the slot's number: with the Lets that read it, a stage of Lets)
      ILet _ Index _ -> True
      ILet _ e _ -> kernelable e
      ICheck {} -> False
      IEmit {} -> False
      IUntil {} -> False
    -- the delayed statements in order: each run of Lets that a kernel
    -- can take as one, the others as they are
    flush :: ([Item] -> Bool) -> [Item] -> [S]
    flush staged pend
      | null pend = []
      | otherwise =
          -- first those a kernel can't take whose values are ready (they
          -- read nothing still delayed), in order (a store after one that
          -- waits: waits, so stores stay in order)
          let ready (out, left, blocked, held) it
                | not (kernels it), not (any (`Set.member` blocked) (itemReads it)), not (held && effect it) = (out ++ [it], left, blocked, held)
                | otherwise = (out, left ++ [it], foldr Set.insert blocked (itemVars [it]), held || effect it)
              (now, left, _, _) = foldl ready ([], [], Set.empty, False) pend
              effect = \case
                IEmit {} -> True
                _ -> False
              -- then, as one kernel, the Lets that read nothing delayed
              -- but each other
              join (ks, later, blocked) it
                | kernels it, not (any (`Set.member` blocked) (itemReads it)) = (ks ++ [it], later, blocked)
                | otherwise = (ks, later ++ [it], foldr Set.insert blocked (itemVars [it]))
              (ks, later, _) = foldl join ([], [], Set.empty) left
           in map plain now ++ case (now, ks, later) of
                -- (not expected: as they are)
                ([], [], it : more) -> plain it : flush staged more
                _ -> together ks ++ flush staged later
      where
        counts = \case
          ILet _ Index _ -> True
          _ -> False
        piece its = if null its then [] else (Piece OfLets (length its), []) : map plain its
        -- some Lets as one function: a kernel; with the slot's number
        -- among them, a stage of Lets if that compiles, and else the
        -- numbers as a column and the others a kernel
        together ks
          | not (any counts ks) = piece ks
          | not (all counts ks), staged ks = piece ks
          | otherwise = map plain (filter counts ks) ++ piece (filter (not . counts) ks)

-- | The slot's number is worked out again in each piece that reads it,
-- under a name of the piece's own: no piece then reads it as a column
-- that another statement wrote, and a statement that nothing reads any
-- more is dropped. (A slot's number costs nothing to work out; a column
-- of them is written and read, eight bytes a slot.)
recomputed :: Block -> State Word64 Block
recomputed blk = do
  let (ss, e) = unroll blk
  (gs, e') <- forward Map.empty (grouped ss) e
  pure (foldr (\(s, vs) r -> Then' s vs r) (End' e') (concatMap ungroup (backward gs e')))
  where
    unroll = \case
      Then' s vs rest -> let (ss, e) = unroll rest in ((s, vs) : ss, e)
      End' e -> ([], e)
    grouped = \case
      (Piece kind n, _) : more -> let (mine, rest) = splitAt n more in (Just kind, mine) : grouped rest
      s : more -> (Nothing, [s]) : grouped more
      [] -> []
    ungroup = \case
      (Just kind, ss) -> (Piece kind (length ss), []) : ss
      (Nothing, ss) -> ss
    readsOf (Total _ zs xs p cs _ w a _) = [v | Var v <- zs ++ xs ++ [p] ++ cs ++ maybe [] pure w ++ maybe [] pure a]
    totalOf = \case
      Reduce t -> Just t
      Fold t -> Just t
      Exited _ -> Nothing
    reads (s, _) = [v | Var v <- stmtAtoms s] ++ (case s of Nested _ _ body -> Set.toList (ABTN.freeVars body); _ -> [])
    -- (counted: the block's variables so far that are the slot's number)
    forward counted gs e = case gs of
      [] -> pure ([], e)
      (Nothing, [(Nested l o body, vs)]) : more -> do
        body' <- recomputed body
        (gs', e') <- forward counted more e
        pure ((Nothing, [(Nested l o body', vs)]) : gs', e')
      g@(Nothing, ss) : more -> do
        (gs', e') <- forward (foldr (\v -> Map.insert v ()) counted [v | (Let _ Index, [v]) <- ss]) more e
        pure (g : gs', e')
      (Just kind, ss) : more -> do
        let mine = case (kind, e) of
              (OfCloses is, Finish _) -> is
              _ -> []
            closes = case e of
              Finish cs -> cs
              Results _ -> []
            wanted = nubOrd (concatMap reads ss ++ concat [readsOf t | i <- mine, Just c <- [Seq.lookup i (Seq.fromList closes)], Just t <- [totalOf c]])
            need = [v | v <- wanted, Map.member v counted]
        copies <- forM need \v -> state (\n -> ((v, Symbol n (Var.User (T.pack "i"))), n + 1))
        let sub = Map.fromList copies
            name v = Map.findWithDefault v v sub
            atom = \case
              Var v -> Var (name v)
              a -> a
            ss' = [(Let TWord Index, [v']) | (_, v') <- copies] ++ [(mapAtoms atom s, vs) | (s, vs) <- ss]
            e1 = case e of
              Finish cs | not (null copies) -> Finish [if i `elem` mine then fmap name c else c | (i, c) <- zip [0 :: Int ..] cs]
              _ -> e
            counted' = foldr (\v -> Map.insert v ()) counted [v | (Let _ Index, [v]) <- ss]
        (gs', e') <- forward counted' more e1
        pure ((Just kind, ss') : gs', e')
    -- from the last: a slot's number that nothing after it reads is dropped
    backward gs e = snd (foldr step (Set.fromList (foldr (:) [] e), []) gs)
      where
        step (kind, ss) (used, acc) =
          let keep (s, vs) (u, kept) = case (s, vs) of
                (Let _ Index, [v]) | Set.notMember v u -> (u, kept)
                _ -> (foldr Set.insert u (reads (s, vs)), (s, vs) : kept)
              (used', ss') = foldr keep (used, []) ss
           in case (kind, ss') of
                (Just OfLets, []) -> (used', acc)
                (Nothing, []) -> (used', acc)
                _ -> (used', (kind, ss') : acc)

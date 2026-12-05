-- | The last rewrite of the one IR (docs/design/numerics/loop-ir.md,
-- section 9): which statements of a loop's block compiled code takes
-- together. It reorders the statements of a block (keeping every
-- statement after what it reads, and the stores in their order) and puts
-- a 'Piece' before each group, so that a backend only has to follow them:
--
-- * a /kernel/: 'Let's that only compute, as one function over a batch;
--
-- * a /stage/: the statements that only a total reads (a 'Scan', a
--   'ScanLeft', or closes of the block's 'Finish' of one kind), with the
--   total, as one loop over a segment.
--
-- The program means what it did: a 'Piece' means nothing, and a backend
-- with no compiled code for one runs its statements as they are.
module Unison.Runtime.Loop.IR.Pieces
  ( pieces,
  )
where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Kernel (Item (..), TotalKind (..), kernelable, stage)

type S = (Stmt V Block, [V])

-- | The program with the statements of each loop's block grouped into
-- pieces. (The program's own block runs once: it has none.)
pieces :: Program -> Program
pieces (Program ins blk0) = Program ins (outer Map.empty blk0)
  where
    inputs = Set.fromList [v | (v, t) <- ins, t /= InWord]
    -- the arrays a stage can load from itself, with what their elements are
    loadable = Map.fromList [(v, t) | (v, it) <- ins, Just t <- [loadTag it]]
    typed tys s vs = case (s, vs) of
      (Let t _, [v]) -> Map.insert v t tys
      _ -> foldr (\v -> Map.insert v TWord) tys vs
    build (ss, e) = foldr (\(s, vs) r -> Then' s vs r) (End' e) ss
    outer tys = \case
      Then' s vs rest -> Then' (within tys s) vs (outer (typed tys s vs) rest)
      End' e -> End' e
    within tys = \case
      Nested l o body -> Nested l o (inner tys body)
      s -> s
    inner outerTys blk = build (go tys0 Set.empty [] blk)
      where
        -- (the enclosing block's variables that the block reads)
        imported = [v | v <- Set.toList (ABTN.freeVars blk), Set.notMember v inputs]
        tys0 = Map.fromList [(v, Map.findWithDefault TWord v outerTys) | v <- imported]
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
                  Scan t -> Just (KScan, t)
                  ScanLeft t -> Just (KScanLeft, t)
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
                  (Check p ok, []) | waits -> go tys here (pend ++ [ICheck p ok]) rest
                  -- (a store waits too: what comes after it may be worked
                  -- out with what it stores)
                  (Emit sink ws p, []) | waits -> go tys here (pend ++ [IEmit sink ws p]) rest
                  _
                    | Just (kind, t) <- running ->
                        let inl = inlined pend (readsOf t) (ABTN.freeVars rest) True
                         in if viable tys (map snd inl) kind [t]
                              then after (flush (without pend inl) ++ [(Piece OfRunning (length inl + 1), [])] ++ map (plain . snd) inl ++ [(s, vs)])
                              else after (flush pend ++ [(s, vs)])
                    | waits -> let (ss, e) = go tys here [] blk' in (flush pend ++ ss, e)
                    | otherwise -> let (ss, e) = go tys' here' pend rest in ((within tys s, vs) : ss, e)
          -- a loop that only stores, into or from an array of fewer than
          -- 64 bits: the store and what it reads are one stage
          End' (Finish []) | Just l <- storing tys pend -> (l, Finish [])
          End' (Finish cs) ->
            let totals = [case c of Reduce t -> (KReduce, t); Fold t -> (KFold, t) | c <- cs]
                others i = Set.fromList (concat [readsOf t | (j, (_, t)) <- zip [0 :: Int ..] totals, j /= i])
                ts1 = map snd totals
                -- (totals of one kind are one stage, if that compiles)
                inlAll = inlined pend (concatMap readsOf ts1) Set.empty True
                merged = case nub (map fst totals) of
                  [kind] | length cs > 1, viable tys (map snd inlAll) kind ts1 -> Just inlAll
                  _ -> Nothing
                singles = case merged of
                  Just _ -> []
                  Nothing ->
                    [ (i, inl)
                      | (i, (kind, t)) <- zip [0 :: Int ..] totals,
                        let inl = inlined pend (readsOf t) (others i) (length cs == 1),
                        viable tys (map snd inl) kind [t]
                    ]
                inl = maybe (concatMap snd singles) id merged
                staged is l = (Piece (OfCloses is) (length l), []) : map (plain . snd) l
                stages = case merged of
                  Just l -> staged [0 .. length cs - 1] l
                  Nothing -> concat [staged [i] l | (i, l) <- singles]
             in (flush (without pend inl) ++ stages, Finish cs)
          End' e -> (flush pend, e)
        storing tys pend = case reverse pend of
          IEmit (StoreAt a _) [_] (LitB True) : before
            | all (\case IEmit {} -> False; _ -> True) before,
              any narrow (a : [x | ILet _ (LoadRun x _) _ <- before] ++ [x | ILet _ (Load x _) _ <- before] ++ [x | ILet _ (LoadStep x _ _) _ <- before]),
              viable tys pend KStore [] ->
                Just ((Piece OfStore (length pend), []) : map plain pend)
          _ -> Nothing
        narrow a = maybe False (>= 4) (Map.lookup a loadable)
    readsOf (Total _ zs xs p cs) = [v | Var v <- zs ++ xs ++ [p] ++ cs]
    expAtoms e = stmtAtoms (Let TWord e :: Stmt V ())
    itemReads = \case
      ILet _ e _ -> [u | Var u <- expAtoms e]
      ICheck p ok -> [u | Var u <- [p, ok]]
      IEmit sink ws p -> [u | Var u <- ws ++ [p] ++ [o | StoreAt _ o <- [sink]]]
    itemVars its = [v | ILet _ _ v <- its]
    plain :: Item -> S
    plain = \case
      ILet t e v -> (Let t e, [v])
      ICheck p ok -> (Check p ok, [])
      IEmit sink ws p -> (Emit sink ws p, [])
    -- the delayed statements (each with its place among them) that only
    -- a total reads (itself, or through others of them), given what is
    -- read elsewhere: they are worked out in the total's own loop. A
    -- check is, if the total is the only one they could go to
    inlined pend reads elsewhere checks =
      let pick (out, acc) it = case snd it of
            ILet _ _ v | Set.member v out -> (foldr Set.insert out (itemReads (snd it)), acc)
            ICheck {} | not checks -> (foldr Set.insert out (itemReads (snd it)), acc)
            IEmit {} -> (foldr Set.insert out (itemReads (snd it)), acc)
            _ -> (out, it : acc)
          candidates = snd (foldl pick (elsewhere, []) (reverse (zip [0 :: Int ..] pend)))
          need (wanted, acc) it = case snd it of
            ILet _ _ v | Set.notMember v wanted -> (wanted, acc)
            _ -> (foldr Set.insert wanted (itemReads (snd it)), it : acc)
       in snd (foldl need (Set.fromList reads, []) (reverse candidates))
    without pend inl = [it | (i, it) <- zip [0 :: Int ..] pend, i `notElem` map fst inl]
    kernels = \case
      ILet _ e _ -> kernelable e
      ICheck {} -> False
      IEmit {} -> False
    -- the delayed statements in order: each run of Lets that a kernel
    -- can take as one, the others as they are
    flush :: [Item] -> [S]
    flush pend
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
                ([], [], it : more) -> plain it : flush more
                _ -> (if null ks then [] else (Piece OfLets (length ks), []) : map plain ks) ++ flush later

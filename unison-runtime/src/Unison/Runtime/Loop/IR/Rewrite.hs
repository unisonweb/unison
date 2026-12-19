-- | Rewrites of the one IR ("Unison.Runtime.Loop.IR"):
-- each a function from a program to a program with the same meaning,
-- under a condition it checks itself. None is needed for a program to
-- run; they are what makes it fast.
--
-- A program's parameters (a run's lengths, offsets, captured numbers) are
-- variables, so a rewrite decides nothing by their values: what depends
-- on them is a check the rewritten program makes when it runs.
module Unison.Runtime.Loop.IR.Rewrite
  ( rewrite,
    rewriteWith,
    abandons,
    directStore,
    readsArrays,
    storeLoops,
    slices,
  )
where

import Control.Monad (forM, unless)
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.PrimitiveArray.Fused (fusedAvailable)
import Unison.Runtime.PrimitiveArray.Lambda (Affine (..), Lam (..), PlanInfo (..), lamAddConstParts, lamAffine, lamPassthrough, lamSum2Parts, planFails)
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

-- | Consecutive reads as runs (their bounds checked once, outside the
-- loop), checks of a bound that slides with the slot hoisted, short loops
-- unrolled, constants folded, statements nothing reads removed. Nothing if
-- a check can only fail (the run would be abandoned).
rewrite :: Block -> IO (Maybe Block)
rewrite blk = fmap fst <$> rewriteWith True blk

-- | 'rewrite', and whether it made a guarded run (a read whose index
-- takes a @Nat.drop@: one whose check fails where the drop stops at 0,
-- abandoning the program). Given False, it makes none: such a read stays
-- a read of each slot, with its own check, which a program abandoned for
-- a guard is lowered again with ("IR.Walk").
rewriteWith :: Bool -> Block -> IO (Maybe (Block, Bool))
rewriteWith guarded blk = do
  compiled <- fusedAvailable
  supply <- newIORef (1 :: Word64)
  made <- newIORef False
  b1 <- runs (Runs supply guarded made) (share blk)
  madeGuarded <- readIORef made
  case fold Map.empty b1 of
    Nothing -> pure Nothing
    Just b2 -> do
      b3 <- hoistChecks supply =<< invariants supply b2
      case fold Map.empty b3 of
        Nothing -> pure Nothing
        Just b4 -> do
          b5 <- unroll compiled supply =<< selects supply b4
          case fold Map.empty b5 of
            Nothing -> pure Nothing
            Just b6 -> fmap ((,madeGuarded) . dce) . fold Map.empty <$> invariants supply b6

type S = (Stmt V Block, [V])

fresh :: IORef Word64 -> IO V
fresh supply = atomicModifyIORef' supply \n -> (n + 1, Symbol n (Var.User (T.pack "r")))

prepend :: [S] -> Block -> Block
prepend ss rest = foldr (\(s, ws) r -> Then' s ws r) rest ss

stmtsOf :: Block -> [S]
stmtsOf = \case
  Then' s ws rest -> (s, ws) : stmtsOf rest
  End' _ -> []

letS :: IORef Word64 -> Ty -> Exp V -> IO (S, Atom V)
letS supply t e = do
  v <- fresh supply
  pure ((Let t e, [v]), Var v)

-- | The sum of some atoms and a number: the statements that work it out,
-- and its atom.
sumOf :: IORef Word64 -> [Atom V] -> Word64 -> IO ([S], Atom V)
sumOf supply atoms c = case (atoms, c) of
  ([], _) -> pure ([], Lit c)
  ([a], 0) -> pure ([], a)
  (a : rest, _) -> go [] a (rest ++ [Lit c | c /= 0])
  where
    go ss acc = \case
      [] -> pure (ss, acc)
      x : xs -> do
        (s, v) <- letS supply TWord (Add acc x)
        go (ss ++ [s]) v xs

-- | An atom of a block as so many times the slot's number, plus atoms
-- that don't vary in the block (not defined in it), plus a number.
affine :: Map.Map V (Exp V) -> Set.Set V -> Atom V -> Maybe (Word64, [Atom V], Word64)
affine defs local = \case
  Lit c -> Just (0, [], c)
  LitB _ -> Nothing
  Var v
    | Set.notMember v local -> Just (0, [Var v], 0)
    | otherwise -> case Map.lookup v defs of
        Just Index -> Just (1, [], 0)
        Just (Add a b) -> do
          (ia, xa, ca) <- affine defs local a
          (ib, xb, cb) <- affine defs local b
          Just (ia + ib, xa ++ xb, ca + cb)
        _ -> Nothing

-- * Reads of consecutive elements

-- | In every loop, a read whose index is the slot's number plus
-- something that doesn't vary in the loop, at every slot, becomes a run
-- from that base ('LoadRun'), and its check of each slot's index becomes
-- one check, in the enclosing block, that the whole run is in bounds. (A
-- check of the slots where something that doesn't vary in the loop holds:
-- the whole run's, where it holds.)
-- | What 'runs' is given: the variables' supply, whether a read whose
-- index takes a @Nat.drop@ may become a run (its guards: a check that
-- fails where the drop stops at 0), and where it says it made one.
data Runs = Runs (IORef Word64) Bool (IORef Bool)

runs :: Runs -> Block -> IO Block
runs ctx@(Runs supply guardedOk made) = \case
  Then' (Nested len open body) vs rest -> do
    (body', hoists) <- loop body
    rest' <- runs ctx rest
    checks <- concat <$> mapM hoisted hoists
    pure (prepend checks (Then' (Nested len open body') vs rest'))
    where
      -- the run's base, its array's size, and that base + length fits
      hoisted (arr, base, bv, extra, step, guards, (prS, pr)) = do
        -- (where the loop has a segment, and where the reads were checked)
        (sOpen, checked) <- case (pr, open) of
          (LitB True, _) -> pure (prS, open)
          (_, LitB True) -> pure (prS, pr)
          _ -> (\(st, v) -> (prS ++ [st], v)) <$> letS supply TBool (And open pr)
        (sumS0, b) <- sumOf supply base 0
        let sumS = extra ++ sumS0
        -- (the body names the base by one variable)
        let named = case b of
              Var v | v == bv -> []
              _ | length base == 1 -> []
              _ -> [(Let TWord (Add b (Lit 0)), [bv])]
        -- (what the index's own form needs: 'lamAffine')
        within <-
          concat <$> forM guards \(gk, gr) -> do
            (s0, ok) <- letS supply TBool (Within gr gk len (Lit (2 ^ (62 :: Int))))
            pure [s0, (Check checked ok, [])]
        if step == Lit 1
          then do
            (s1, sz) <- letS supply TWord (Size arr)
            (s2, end) <- letS supply TWord (Add len b)
            (s3, bad) <- letS supply TBool (Lt sz end)
            (s4, ok) <- letS supply TBool (Not bad)
            pure (sOpen ++ sumS ++ named ++ within ++ [s1, s2, s3, s4, (Check checked ok, [])])
          else do
            (s1, sz) <- letS supply TWord (Size arr)
            (s2, ok) <- letS supply TBool (Within b step len sz)
            pure (sOpen ++ sumS ++ named ++ within ++ [s1, s2, (Check checked ok, [])])
  Then' s vs rest -> Then' s vs <$> runs ctx rest
  End' e -> pure (End' e)
  where
    -- a loop's body: its runs found and rewritten, and what to check
    -- outside it
    loop body = do
      found <- newIORef []
      let go defs local = \case
            -- the check of an index against its array's size, at every slot
            Then' s@(Check pr (Var okv)) [] rest
              | Just (Lt ix (Var nv)) <- Map.lookup okv defs,
                Just (Size arr) <- Map.lookup nv defs ->
                  steady defs local pr >>= \case
                    Nothing -> Then' s [] <$> go defs local rest
                    Just prOut ->
                      baseOf defs local ix >>= \case
                        Just (base, extra, step, guards)
                          | guardedOk || null guards -> do
                              unless (null guards) (writeIORef made True)
                              bv <- fresh supply
                              modifyIORef' found (++ [(arr, ix, base, bv, extra, step, guards, prOut)])
                              go defs local rest
                        _ -> Then' s [] <$> go defs local rest
            Then' (Let TWord (Load arr ix)) [v] rest -> do
              fs <- readIORef found
              case [(base, bv, step) | (a, i, base, bv, _, step, _, _) <- fs, a == arr, i == ix] of
                (base, bv, step) : _ ->
                  let at = case base of
                        [a] -> a
                        _ -> Var bv
                      run = if step == Lit 1 then LoadRun arr at else LoadStep arr at step
                   in Then' (Let TWord run) [v] <$> go defs (Set.insert v local) rest
                [] -> Then' (Let TWord (Load arr ix)) [v] <$> go (Map.insert v (Load arr ix) defs) (Set.insert v local) rest
            Then' (Let t e) [v] rest -> Then' (Let t e) [v] <$> go (Map.insert v e defs) (Set.insert v local) rest
            Then' (Nested l o inner) ws rest -> do
              -- (a loop inside this one: the same, with this block the
              -- enclosing one; what it hoists is this block's)
              blk' <- runs ctx (Then' (Nested l o inner) ws (End' (Results [])))
              rest' <- go defs (foldr Set.insert local (concatMap snd (stmtsOf blk'))) rest
              pure (prepend (stmtsOf blk') rest')
            Then' s ws rest -> Then' s ws <$> go defs (foldr Set.insert local ws) rest
            End' e -> pure (End' e)
      body' <- go Map.empty Set.empty body
      fs <- readIORef found
      pure (body', [(arr, base, bv, extra, step, guards, pr) | (arr, _, base, bv, extra, step, guards, pr) <- fs])
    isIndex defs = \case
      Var j | Just Index <- Map.lookup j defs -> True
      _ -> False
    -- a Boolean the loop works out from what doesn't vary in it (where a
    -- slot is checked: its sides' presences, combined): the statements
    -- that work it out in the enclosing block, and it there
    steady defs local a
      | outer local a = pure (Just ([], a))
      | Var v <- a,
        Just e <- Map.lookup v defs =
          let two k x y =
                ((,) <$> steady defs local x <*> steady defs local y) >>= \case
                  (Just (sx, x'), Just (sy, y')) -> (\(st, w) -> Just (sx ++ sy ++ [st], w)) <$> letS supply TBool (k x' y')
                  _ -> pure Nothing
              one k x =
                steady defs local x >>= \case
                  Just (sx, x') -> (\(st, w) -> Just (sx ++ [st], w)) <$> letS supply TBool (k x')
                  _ -> pure Nothing
           in case e of
                And x y -> two And x y
                Or x y -> two Or x y
                Not x -> one Not x
                Eq x y | outer local x, outer local y -> two Eq x y
                Lt x y | outer local x, outer local y -> two Lt x y
                _ -> pure Nothing
      | otherwise = pure Nothing
    -- (an atom of the enclosing block, or a number)
    outer local = \case
      Var x -> Set.notMember x local
      _ -> True
    -- the base as a sum of atoms: a function's captured numbers are its
    -- first arguments
    -- (with statements for the enclosing block that the base needs)
    baseOf defs local = \case
      ix | isIndex defs ix -> pure (Just ([Lit 0], [], Lit 1, []))
      Var iv ->
        -- the slot's number, or the slot's number from somewhere that
        -- doesn't vary in the loop (a slot of a flattened loop, or of a
        -- piece of one): what it is from
        let shifted j
              | isIndex defs j = Just []
              | Var jv <- j = case Map.lookup jv defs of
                  Just (Add x i) | isIndex defs i, outer local x -> Just [x]
                  Just (Add i x) | isIndex defs i, outer local x -> Just [x]
                  _ -> Nothing
              | otherwise = Nothing
         in case Map.lookup iv defs of
              -- (the slot's number from where its segment starts: a slot of a
              -- flattened loop, for a loop beside it)
              Just (Add x j) | isIndex defs j, outer local x -> pure (Just ([x], [], Lit 1, []))
              Just (Add j x) | isIndex defs j, outer local x -> pure (Just ([x], [], Lit 1, []))
              Just (Apply lam as) ->
                let (caps, args) = splitAt (length (lamCaps lam)) as
                    capsQ = Seq.fromList caps
                    -- (the captured numbers of these places, if they are there)
                    cap js = maybe [] id (traverse (`Seq.lookup` capsQ) js)
                 in if not (all (outer local) caps) || any (\j -> j < 0 || j >= length caps) (concat [js | Just (_, js) <- [lamAddConstParts lam, lamSum2Parts lam]])
                      then pure Nothing
                      else case args of
                        [j] | Just from <- shifted j, Just (c, js) <- lamAddConstParts lam -> pure (Just (Lit c : cap js ++ from, [], Lit 1, []))
                        [x, j] | Just from <- shifted j, outer local x, Just (c, js) <- lamSum2Parts lam -> pure (Just (x : Lit c : cap js ++ from, [], Lit 1, []))
                        [j, x] | Just from <- shifted j, outer local x, Just (c, js) <- lamSum2Parts lam -> pure (Just (x : Lit c : cap js ++ from, [], Lit 1, []))
                        -- affine in the slot's number, the rest of the
                        -- enclosing block: a run by steps, from a base, each
                        -- worked out there
                        _
                          | [at] <- [i | (i, a) <- zip [0 ..] args, isIndex defs a],
                            all (outer local) [a | (i, a) <- zip [0 :: Int ..] args, i /= at] ->
                              lamAffine at lam >>= \case
                                Just (Affine k r guards) -> do
                                  let others = caps ++ [a | (i, a) <- zip [0 ..] args, i /= at]
                                      fixed = \case
                                        Left c -> pure ([], Lit c)
                                        Right lam' -> (\(st, v) -> ([st], v)) <$> letS supply TWord (Apply lam' others)
                                  (s1, step) <- fixed k
                                  (s2, b) <- fixed r
                                  gs <- forM guards \(gk, gr) -> do
                                    (g1, ka) <- fixed gk
                                    (g2, ra) <- fixed gr
                                    pure (g1 ++ g2, (ka, ra))
                                  pure (Just ([b], s1 ++ s2 ++ concatMap fst gs, step, map snd gs))
                                Nothing -> pure Nothing
                        _ -> pure Nothing
              _ -> pure Nothing
      _ -> pure Nothing

-- * What doesn't vary in a loop

-- | A 'Let' of a loop's body that reads nothing the body defines (and
-- isn't the slot's number, or a run, or a plan with a step that can
-- fail) is the same at every slot: it moves to the enclosing block,
-- before the loop. So does a 'Check' of such values. (From the innermost loop outwards, so it moves as far
-- out as it can.)
invariants :: IORef Word64 -> Block -> IO Block
invariants supply = \case
  Then' (Nested l o body) vs rest -> do
    (out, body') <- split Set.empty =<< invariants supply body
    rest' <- invariants supply rest
    pure (prepend out (Then' (Nested l o body') vs rest'))
    where
      split local = \case
        Then' s@(Let _ e) [v] r
          | still e,
            all (outer local) (stmtAtoms s) -> do
              (out, r') <- split local r
              pure ((s, [v]) : out, r')
        -- a check that is the same at every slot: once, if the loop has a
        -- slot
        Then' s@(Check p ok) [] r
          | all (outer local) (stmtAtoms s) -> do
              (s1, some) <- letS supply TBool (Truthy l)
              (s2, runs') <- letS supply TBool (And o some)
              (s3, p') <- letS supply TBool (And p runs')
              (out, r') <- split local r
              pure ([s1, s2, s3, (Check p' ok, [])] ++ out, r')
        Then' s ws r -> do
          (out, r') <- split (foldr Set.insert local ws) r
          pure (out, Then' s ws r')
        End' e -> pure ([], End' e)
  Then' s vs rest -> Then' s vs <$> invariants supply rest
  End' e -> pure (End' e)
  where
    outer local = \case
      Var x -> Set.notMember x local
      _ -> True
    -- (a read out of bounds gives 0 and nothing else: its check says
    -- whether the run goes on)
    still = \case
      Index -> False
      Load _ _ -> True
      LoadRun _ _ -> False
      LoadStep {} -> False
      Apply lam _ -> not (planFails (lamPlan lam))
      _ -> True

-- * Checks of a bound that grows with the slot

-- | A check, at every slot of a loop, that a number (the same for every
-- slot) is at least the slot's number plus something that doesn't vary in
-- the loop becomes one check, in the enclosing block, for the loop's last
-- slot. (What 'runs' leaves in a loop for a run of a loop inside it: a
-- window that slides with the outer slot.)
hoistChecks :: IORef Word64 -> Block -> IO Block
hoistChecks supply = \case
  Then' (Nested len open body) vs rest -> do
    found <- newIORef []
    let go defs local = \case
          Then' (Check (LitB True) (Var okv)) [] r
            | Just (Not (Var badv)) <- Map.lookup okv defs,
              Just (Lt size e) <- Map.lookup badv defs,
              Just (0, _, _) <- affine defs local size,
              Just (1, xs, c) <- affine defs local e -> do
                modifyIORef' found (++ [(size, xs, c)])
                go defs local r
          Then' (Let t e) [v] r -> Then' (Let t e) [v] <$> go (Map.insert v e defs) (Set.insert v local) r
          Then' (Nested l o inner) ws r -> do
            blk' <- hoistChecks supply (Then' (Nested l o inner) ws (End' (Results [])))
            r' <- go defs (foldr Set.insert local (concatMap snd (stmtsOf blk'))) r
            pure (prepend (stmtsOf blk') r')
          Then' s ws r -> Then' s ws <$> go defs (foldr Set.insert local ws) r
          End' e -> pure (End' e)
    body' <- go Map.empty Set.empty body
    rest' <- hoistChecks supply rest
    fs <- readIORef found
    checks <- concat <$> mapM hoisted fs
    pure (prepend checks (Then' (Nested len open body') vs rest'))
    where
      -- where the loop has a slot: size >= (len - 1) + the rest
      hoisted (size, xs, c) = do
        (ss, end) <- sumOf supply (len : xs) (c - 1)
        (s1, bad) <- letS supply TBool (Lt size end)
        (s2, ok) <- letS supply TBool (Not bad)
        (s3, some) <- letS supply TBool (Truthy len)
        (s4, p) <- letS supply TBool (And open some)
        pure (ss ++ [s1, s2, s3, s4, (Check p ok, [])])
  Then' s vs rest -> Then' s vs <$> hoistChecks supply rest
  End' e -> pure (End' e)

-- * Slots that aren't present, in a reduce or a scan

-- | A reduce or a scan takes its starting value where a slot isn't
-- present: that is a 'Select' of each of the element's words, and then
-- every slot is present.
selects :: IORef Word64 -> Block -> IO Block
selects supply = \case
  Then' (Nested l o body) vs rest -> (\b r -> Then' (Nested l o b) vs r) <$> selects supply body <*> selects supply rest
  Then' (Scan t) vs rest | some t -> do
    (ss, t') <- chosen t
    prepend ss . Then' (Scan t') vs <$> selects supply rest
  Then' s vs rest -> Then' s vs <$> selects supply rest
  End' (Finish cs) -> do
    rs <- mapM close cs
    pure (prepend (concatMap fst rs) (End' (Finish (map snd rs))))
  End' e -> pure (End' e)
  where
    some t = present t /= LitB True && length (inputs t) == length (initial t)
    close = \case
      Reduce t | some t -> fmap Reduce <$> chosen t
      c -> pure ([], c)
    chosen t = do
      sel <- mapM (\(x, z) -> letS supply TWord (Select (present t) x z)) (zip (inputs t) (initial t))
      pure (map fst sel, t {inputs = map snd sel, present = LitB True})

-- * Short loops unrolled

-- | A loop of a small constant number of slots whose body only computes
-- (no loop, check, scan or store in it) becomes its body that many times
-- in the enclosing block, the slot's number a constant in each, and its
-- totals the combining function applied that many times: a fold from its
-- start, a reduce (of fewer than 8, whose order is then a fold) from the
-- lanes' tree of its start.
--
-- A run of an array in the loop stays one in the enclosing loop if it
-- starts at the enclosing slot's number plus something fixed (and is the
-- same few elements for every enclosing slot if it starts at something
-- fixed); else it becomes reads at places far apart. Where loops are compiled (the given
-- flag), a loop with such a run is left as it is: its compiled form reads
-- each segment's run whole.
unroll :: Bool -> IORef Word64 -> Block -> IO Block
unroll compiled supply = go Map.empty Set.empty
  where
    stays defs local = \case
      (_, LoadRun _ b, _) | Just (m, _, _) <- affine defs local b -> m <= 1
      (_, LoadRun {}, _) -> False
      (_, LoadStep {}, _) -> False
      _ -> True
    go defs local = \case
      Then' (Nested (Lit k) open body) vs rest
        | k <= 16,
          Just (lets, sends, closes) <- simple body,
          not compiled || all (stays defs local) lets,
          all (ok k) closes,
          -- (a loop of one slot can send: a slot of the enclosing block
          -- where the loop is, after the last)
          null sends || (k == 1 && and [p == open || p == LitB True | (_, _, p) <- sends]) -> do
            (stmts, finals) <- expand defs local k lets [(Emit (Append b) ws open, ws) | (b, ws, _) <- sends] closes
            let local' = foldr Set.insert local (concatMap snd stmts)
                defs' = foldr (\(s, ws) m -> case (s, ws) of (Let _ e, [v]) -> Map.insert v e m; _ -> m) defs stmts
            rest' <- go defs' local' (subst (Map.fromList (zip vs finals)) rest)
            pure (prepend stmts rest')
      Then' (Nested l o body) vs rest -> do
        body' <- unroll compiled supply body
        Then' (Nested l o body') vs <$> go defs (foldr Set.insert local vs) rest
      Then' (Let t e) [v] rest -> Then' (Let t e) [v] <$> go (Map.insert v e defs) (Set.insert v local) rest
      Then' s vs rest -> Then' s vs <$> go defs (foldr Set.insert local vs) rest
      End' e -> pure (End' e)
    simple = \case
      -- (a run by a step that isn't a number of the program stays a loop's)
      Then' (Let _ (LoadStep _ _ s)) _ _ | (case s of Lit _ -> False; _ -> True) -> Nothing
      Then' (Let t e) [v] rest -> (\(ls, es, cs) -> ((t, e, v) : ls, es, cs)) <$> simple rest
      Then' (Emit (Store b) ws p) [] rest -> (\(ls, es, cs) -> (ls, (b, ws, p) : es, cs)) <$> simple rest
      Then' (Emit (Append b) ws p) [] rest -> (\(ls, es, cs) -> (ls, (b, ws, p) : es, cs)) <$> simple rest
      End' (Finish cs) -> Just ([], [], cs)
      _ -> Nothing
    ok k = \case
      Fold t -> reach t == 0
      Reduce t -> reach t == 0 && k < 8
      -- (a loop that knows how it ended stays a loop)
      Exited _ -> False
    -- the combining function on an accumulator and an element
    apply t acc xs = do
      rs <- mapM one (combine t)
      pure (concatMap fst rs, map snd rs)
      where
        args = acc ++ xs
        one lam = case lamPassthrough lam of
          Just j | a : _ <- drop j args -> pure ([], a)
          _ -> (\(s, a) -> ([s], a)) <$> letS supply TWord (Apply lam (captured t ++ args))
    expand defs local k lets sends closes = do
      -- where each total starts
      starts <- mapM start closes
      let loop j accs stmts
            | j == k = pure (stmts, concat accs)
            | otherwise = do
                (ren, bodyStmts) <- instantiate defs local j lets
                let at a = case a of
                      Var v -> Map.findWithDefault a v ren
                      _ -> a
                    sent = [(mapAtoms at s, []) | (s, _) <- sends]
                steps <- mapM (\(c, acc) -> step at c acc) (zip closes accs)
                loop (j + 1) (map snd steps) (stmts ++ bodyStmts ++ sent ++ concatMap fst steps)
      loop 0 (map snd starts) (concatMap fst starts)
    start = \case
      Fold t -> pure ([], initial t)
      Reduce t -> pure ([], initial t)
      Exited _ -> pure ([], [Lit 0])
    step at c acc = case c of
      Fold t -> do
        (ss, new) <- apply t acc (map at (inputs t))
        case at (present t) of
          LitB True -> pure (ss, new)
          LitB False -> pure ([], acc)
          p -> do
            sel <- mapM (\(n, a) -> letS supply TWord (Select p n a)) (zip new acc)
            pure (ss ++ map fst sel, map snd sel)
      Reduce t -> do
        -- (the start where a slot isn't present)
        (ps, xs) <- case at (present t) of
          LitB True -> pure ([], map at (inputs t))
          LitB False -> pure ([], initial t)
          p -> do
            sel <- mapM (\(x, z) -> letS supply TWord (Select p (at x) z)) (zip (inputs t) (initial t))
            pure (map fst sel, map snd sel)
        (ss, new) <- apply t acc xs
        pure (ps ++ ss, new)
      Exited _ -> pure ([], acc)
    -- the body's statements for slot j: each variable renamed, the
    -- slot's number a constant
    instantiate defs local j lets = do
      let step' (ren, out) (t, e, v) = do
            let at a = case a of
                  Var u -> Map.findWithDefault a u ren
                  _ -> a
                e' = case mapAtoms at (Let t e) of
                  Let _ x -> x
                  _ -> e
            case e' of
              Index -> pure (Map.insert v (Lit j) ren, out)
              -- a run from a base that the enclosing block knows: as the
              -- enclosing slot's number plus the rest, a run of the
              -- enclosing loop; else the one element at the base plus j
              LoadRun arr b -> case affine defs local b of
                Just (1, xs, c) -> do
                  (ss, base) <- sumOf supply xs (c + j)
                  bind ren (out ++ ss) v t (LoadRun arr base)
                _ -> do
                  (ss, ix) <- sumOf supply [b] j
                  bind ren (out ++ ss) v t (Load arr ix)
              LoadStep arr b (Lit c) -> do
                (ss, ix) <- sumOf supply [b] (j * c)
                bind ren (out ++ ss) v t (Load arr ix)
              _ -> bind ren out v t e'
          bind ren out v t e' = do
            v' <- fresh supply
            pure (Map.insert v (Var v') ren, out ++ [(Let t e', [v'])])
      foldM' step' (Map.empty, []) lets
    foldM' f z = \case
      [] -> pure z
      x : xs -> f z x >>= \z' -> foldM' f z' xs

-- | A block with variables replaced by atoms, wherever they are read.
subst :: Map.Map V (Atom V) -> Block -> Block
subst m
  | Map.null m = id
  | otherwise = go
  where
    at = \case
      Var v -> Map.findWithDefault (Var v) v m
      a -> a
    go = \case
      Then' (Nested l o body) vs rest -> Then' (Nested (at l) (at o) (go body)) vs (go rest)
      Then' s vs rest -> Then' (mapAtoms at s) vs (go rest)
      End' e -> End' (mapEndingAtoms at e)

-- * Constants

-- | Statements on constants worked out, and what they define replaced by
-- its value where it is read; a check that can't fail removed. Nothing
-- if a check can only fail.
--
-- In a loop's block, a Boolean of the enclosing blocks that holds
-- wherever the loop has a slot ('holding') is true.
fold :: Map.Map V (Atom V) -> Block -> Maybe Block
fold env0 = go env0 Map.empty
  where
    go env defs = \case
      Then' s0 vs rest ->
        let s = mapAtoms (sub env) s0
         in case s of
              Let _ e | [v] <- vs, Just a <- value e -> go (Map.insert v a env) defs rest
              -- (a word chosen between two numbers, compared with one: the
              -- condition, where only the first is that number)
              Let _ (Eq (Var t) (Lit k))
                | [v] <- vs,
                  Just (Select c (Lit a) (Lit b)) <- Map.lookup t defs,
                  Just r <- picked c a b k ->
                    go (Map.insert v r env) defs rest
              Let _ e | [v] <- vs -> Then' s vs <$> go env (Map.insert v e defs) rest
              Check (LitB False) _ -> go env defs rest
              Check _ (LitB True) -> go env defs rest
              Check (LitB True) (LitB False) -> Nothing
              Nested l o body -> do
                let known = holding defs l o
                    true = Map.fromList [(v, LitB True) | v <- Set.toList (ABTN.freeVars body), known v]
                body' <- go (Map.union true env) defs body
                Then' (Nested l o body') vs <$> go env defs rest
              _ -> Then' s vs <$> go env defs rest
      End' e -> Just (End' (mapEndingAtoms (sub env) e))
    sub env = \case
      Var v -> Map.findWithDefault (Var v) v env
      a -> a
    picked c a b k
      | a == k && b /= k = Just c
      | a == k = Just (LitB True)
      | b /= k = Just (LitB False)
      | otherwise = Nothing
    value = \case
      Add (Lit a) (Lit b) -> Just (Lit (a + b))
      Add a (Lit 0) -> Just a
      Add (Lit 0) b -> Just b
      Lt (Lit a) (Lit b) -> Just (LitB (a < b))
      Eq (Lit a) (Lit b) -> Just (LitB (a == b))
      Not (LitB a) -> Just (LitB (not a))
      And (LitB a) (LitB b) -> Just (LitB (a && b))
      And (LitB True) b -> Just b
      And a (LitB True) -> Just a
      And (LitB False) _ -> Just (LitB False)
      And _ (LitB False) -> Just (LitB False)
      Or (LitB a) (LitB b) -> Just (LitB (a || b))
      Or (LitB False) b -> Just b
      Or a (LitB False) -> Just a
      Or (LitB True) _ -> Just (LitB True)
      Or _ (LitB True) -> Just (LitB True)
      ToWord (LitB a) -> Just (Lit (if a then 1 else 0))
      Truthy (Lit a) -> Just (LitB (a /= 0))
      Select (LitB c) a b -> Just (if c then a else b)
      -- (of an atom and itself: what sharing leaves of two copies)
      Select _ a b | a == b -> Just a
      And a b | a == b -> Just a
      Or a b | a == b -> Just a
      Lt a b | a == b -> Just (LitB False)
      Eq a b | a == b -> Just (LitB True)
      _ -> Nothing

-- | Whether a Boolean of the enclosing blocks holds wherever a loop of
-- the given length and open flag has a slot (given what defines them):
-- what the flag holding implies, and what the length being more than 0
-- does. (A 'Select' of a condition known is its branch; @select c x 0@
-- more than 0 is @c@ and @x@ more than 0; a least of two more than 0 is
-- both; another select, what both branches do.)
holding :: Map.Map V (Exp V) -> Atom V -> Atom V -> V -> Bool
holding defs len open = \v -> Set.member v facts || implied depth v
  where
    depth = 8 :: Int
    def v = Map.lookup v defs
    -- (iterated: a condition found to hold picks a select's branch)
    facts = grow (3 :: Int) Set.empty
    grow n k =
      let k' = Set.unions [k, trueOf depth open, positive k depth len]
       in if n == 0 || k' == k then k' else grow (n - 1) k'
    trueOf d = \case
      Var v ->
        Set.insert v case def v of
          Just (And x y) | d > 0 -> trueOf (d - 1) x <> trueOf (d - 1) y
          _ -> Set.empty
      _ -> Set.empty
    positive k d = \case
      Var v | d > 0 -> case def v of
        Just (Select (Var c) x y)
          | Set.member c k -> positive k (d - 1) x
          | y == Lit 0 -> trueOf (d - 1) (Var c) <> positive k (d - 1) x
          | Just (Lt a b) <- def c, a == x, b == y -> positive k (d - 1) x <> positive k (d - 1) y
          | otherwise -> Set.intersection (positive k (d - 1) x) (positive k (d - 1) y)
        Just (ToWord b) -> trueOf (d - 1) b
        _ -> Set.empty
      _ -> Set.empty
    implied d v =
      d > 0 && case def v of
        Just (And x y) -> holds x && holds y
        Just (Or x y) -> holds x || holds y
        _ -> False
      where
        holds = \case
          Var w -> Set.member w facts || implied (d - 1) w
          LitB b -> b
          _ -> False

-- * Statements nothing reads

-- | A 'Let' whose variable nothing reads is removed, unless its plan has
-- a step that can fail (which abandons the run).
dce :: Block -> Block
dce = \case
  Then' s vs rest ->
    let rest' = dce rest
        used = any (`Set.member` ABTN.freeVars rest') vs
     in case s of
          Let _ e | not used, safe e -> rest'
          -- (it only says which slots come before a first)
          Until _ | not used -> rest'
          Nested l o body -> Then' (Nested l o (dce body)) vs rest'
          _ -> Then' s vs rest'
  End' e -> End' e
  where
    safe = \case
      Apply lam _ -> not (planFails (lamPlan lam))
      _ -> True

-- | Whether a run of the program's block can be abandoned once it has
-- started a loop: there is a check, or a plan with a step that can fail,
-- in a loop or after one. (Checks before the first loop abandon a run
-- that has done nothing yet.)
abandons :: Block -> Bool
abandons = go False
  where
    go started = \case
      Then' s _ rest -> case s of
        Nested _ _ body -> inside body || go True rest
        _ -> (started && stmt s) || go started rest
      End' _ -> False
    inside = \case
      Then' s _ rest -> stmt s || inside rest
      End' (Finish cs) -> or [checked t | c <- cs, Just t <- [case c of Reduce t -> Just t; Fold t -> Just t; Exited _ -> Nothing]]
      End' (Results _) -> False
    stmt = \case
      Let _ (Apply lam _) -> planFails (lamPlan lam)
      Let _ _ -> False
      Check _ _ -> True
      Nested _ _ body -> inside body
      Scan t -> checked t
      ScanLeft t -> checked t
      Emit {} -> False
      Until {} -> False
      Carried {} -> False
      Next {} -> False
      Leave {} -> False
      Piece {} -> False
      Note {} -> False
    checked t = any (planFails . lamPlan) (combine t)

-- * Stores into the array itself

-- | Whether the program reads one of the arrays' elements.
readsArrays :: [V] -> Block -> Bool
readsArrays arrs = go
  where
    go = \case
      Then' s _ rest -> hit s || go rest
      End' _ -> False
    hit = \case
      Let _ (Load a _) -> a `elem` arrs
      Let _ (LoadRun a _) -> a `elem` arrs
      Let _ (LoadStep a _ _) -> a `elem` arrs
      Nested _ _ body -> go body
      _ -> False

-- | How many loops of the program's own block store into an array itself.
storeLoops :: Block -> Int
storeLoops = \case
  Then' (Nested _ _ body) _ rest -> (if stores body then 1 else 0) + storeLoops rest
  Then' _ _ rest -> storeLoops rest
  End' _ -> 0
  where
    stores = \case
      Then' (Emit (StoreAt {}) _ _) _ _ -> True
      Then' _ _ rest -> stores rest
      End' _ -> False

-- | A store to a buffer, in a loop of the program's own block, becomes a
-- store into the array itself (from the given offset), if the program
-- reads the array only as runs in that loop. Checks before the loop say
-- the array has room and each run starts at the offset or after it (so
-- no read sees a written place). The block, and the loop's length. (That
-- nothing can abandon the run afterwards is the caller's to check:
-- 'abandons'.) The first argument numbers the stores of one program.
directStore :: Int -> V -> V -> Atom V -> Block -> IO (Maybe (Block, Atom V))
directStore nth buf arr off blk = do
  -- (the names of each store's checks are its own)
  supply <- newIORef (0x10000000 + 0x10000 * fromIntegral nth :: Word64)
  case top blk of
    Just (before, len, body', vs, rest) | reads blk == length (runsIn body') -> do
      (s1, sz) <- letS supply TWord (Size arr)
      (s2, end) <- letS supply TWord (Add off len)
      (s3, bad) <- letS supply TBool (Lt sz end)
      (s4, ok) <- letS supply TBool (Not bad)
      after <-
        concat
          <$> mapM
            ( \b -> do
                (t1, early) <- letS supply TBool (Lt b off)
                (t2, fine) <- letS supply TBool (Not early)
                pure [t1, t2, (Check (LitB True) fine, [])]
            )
            (runsIn body')
      let checks = [s1, s2, s3, s4, (Check (LitB True) ok, [])] ++ after
      pure (Just (prepend (before ++ checks) (Then' (Nested len (LitB True) body') vs rest), len))
    _ -> pure Nothing
  where
    top = \case
      Then' (Nested len (LitB True) body) vs rest
        | Just body' <- target body -> Just ([], len, body', vs, rest)
      Then' s vs rest -> (\(b, l, bd, ws, r) -> ((s, vs) : b, l, bd, ws, r)) <$> top rest
      End' _ -> Nothing
    -- the loop's body with the store replaced, if it is there
    target = \case
      Then' (Emit (Store b) [w] p) [] rest | b == buf -> Just (Then' (Emit (StoreAt arr off) [w] p) [] rest)
      Then' s vs rest -> Then' s vs <$> target rest
      End' _ -> Nothing
    -- the bases of the runs of the array that the loop's own statements
    -- read
    runsIn = \case
      Then' (Let _ (LoadRun a b)) _ rest | a == arr -> b : runsIn rest
      Then' _ _ rest -> runsIn rest
      End' _ -> []
    -- every read of the array in the program (a read that isn't a run
    -- counts for too many)
    reads = \case
      Then' s _ rest ->
        ( case s of
            Let _ (Load a _) | a == arr -> 1000000
            Let _ (LoadRun a _) | a == arr -> 1
            Nested _ _ body -> reads body
            _ -> 0
        )
          + reads rest
      End' _ -> 0 :: Int

-- * Runs sent as they are

-- | A loop of the program's own block that sends, at every slot, only
-- runs of arrays to a buffer sends nothing: the buffer's columns are the
-- arrays' slices (from each run's base, as long as the loop). The program
-- without those sends, giving back each slice's base and the loop's
-- length as more results; and for each such buffer, its columns (the
-- array, and where among the results its base is) and where the length
-- is.
slices :: Block -> (Block, [(V, [(V, Int)], Int)])
slices blk = case found of
  [] -> (blk, [])
  _ -> (dce (extend blk'), placed)
  where
    (blk', found) = outer blk
    n0 = results blk
    -- each buffer's atoms, after the results there are: the length, then
    -- the bases
    placed = go n0 found
      where
        go _ [] = []
        go at ((b, cols, _) : rest) =
          (b, [(arr, at + 1 + j) | (j, (arr, _)) <- zip [0 ..] cols], at) : go (at + 1 + length cols) rest
    more = concat [len : map snd cols | (_, cols, len) <- found]
    results = \case
      Then' _ _ rest -> results rest
      End' (Results as) -> length as
      End' _ -> 0
    extend = \case
      Then' s vs rest -> Then' s vs (extend rest)
      End' (Results as) -> End' (Results (as ++ more))
      End' e -> End' e
    outer = \case
      Then' (Nested len (LitB True) body) vs rest ->
        let (body', fs) = inner Map.empty body
            (rest', gs) = outer rest
         in (Then' (Nested len (LitB True) body') vs rest', [(b, cols, len) | (b, cols) <- fs] ++ gs)
      Then' s vs rest -> let (rest', fs) = outer rest in (Then' s vs rest', fs)
      End' e -> (End' e, [])
    inner runsOf = \case
      Then' s@(Let _ (LoadRun arr base)) [v] rest ->
        let (rest', fs) = inner (Map.insert v (arr, base) runsOf) rest in (Then' s [v] rest', fs)
      Then' (Emit sink ws (LitB True)) [] rest
        | Just b <- plain sink,
          not (null ws),
          Just cols <- traverse (\case Var v -> Map.lookup v runsOf; _ -> Nothing) ws ->
            let (rest', fs) = inner runsOf rest in (rest', (b, cols) : fs)
      Then' s vs rest -> let (rest', fs) = inner runsOf rest in (Then' s vs rest', fs)
      End' e -> (End' e, [])
    plain = \case
      Append b -> Just b
      Store b -> Just b
      StoreAt {} -> Nothing

-- * Statements worked out twice

-- | A statement that works out what one before it in its block already
-- did is removed, and what it defines read as what that one defined; and
-- variables a block carries that are equal at every slot are one.
--
-- A loop used twice is lowered twice ("IR.Producer"), each copy with its
-- own state: a stepped block reading one loop in two places carries two
-- positions into it, two running values, and computes all of it twice.
-- Carried variables are equal where they start from the same atom and
-- the 'Next' of each is the same, given that they are: so each block's
-- carried variables are taken to be equal where they start the same, the
-- block is worked out so, and those whose next values then differ are
-- told apart, until none do (as a compiler finds two loop variables
-- equal). Each step only splits a class, so it ends.
--
-- What is the same: a statement of the same kind on the same atoms (a
-- loop, by its body, its own variables numbered in order). An 'Emit' is
-- never, nor anything with one in it: two are two appends.
share :: Block -> Block
share = shareIn Map.empty

shareIn :: Map.Map V (Atom V) -> Block -> Block
shareIn ren blk = settle (Map.fromList [(v, w) | w <- take 1 carried, v <- carried])
  where
    stmts = stmtsOf blk
    carried = [v | (Carried _ _, vs) <- stmts, v <- vs]
    order = Map.fromList (zip carried [0 :: Int ..])
    starts = Map.fromList [(v, show (r, t, atomToks Map.empty (at ren a))) | (Carried r cs, vs) <- stmts, (v, (t, a)) <- zip vs cs]
    -- (first: told apart by type and start; then by next value, until
    -- nothing changes)
    settle classes0 =
      let classes1 = refine (starts Map.!) classes0
       in loop classes1
    loop classes =
      let (out, nexts) = cseBlock ren classes blk
          key v = maybe ("?" ++ show (order Map.! v)) show (Map.lookup v nexts)
          classes' = refine key classes
       in if Map.size (reps classes') == Map.size (reps classes) then out else loop classes'
    reps cs = Map.fromList [(r, ()) | r <- Map.elems cs]
    refine key cs =
      let groups = Map.fromListWith (++) [((cs Map.! v, key v), [v]) | v <- reverse carried]
       in Map.fromList [(v, minimumBy' g) | g <- Map.elems groups, v <- g]
    minimumBy' g = snd (minimum [(order Map.! v, v) | v <- g])

-- | A block with duplicates removed, given which of its carried variables
-- are taken to be equal (each to the first of its class): and what each
-- carried variable's next value is.
cseBlock :: Map.Map V (Atom V) -> Map.Map V V -> Block -> (Block, Map.Map V [Tok])
cseBlock ren0 classes = go ren0 Map.empty
  where
    go ren seen = \case
      End' e -> (End' (mapEndingAtoms (at ren) e), Map.empty)
      Then' s0 vs rest -> case s0 of
        Carried r cs ->
          let kept = [(v, (t, at ren a)) | (v, (t, a)) <- zip vs cs, Map.findWithDefault v v classes == v]
              ren' = foldr (\v -> Map.insert v (Var (classes Map.! v))) ren [v | v <- vs, Map.findWithDefault v v classes /= v]
              (rest', nx) = go ren' seen rest
           in (Then' (Carried r (map snd kept)) (map fst kept) rest', nx)
        Next ps ->
          let ps' = [(at ren v, at ren a) | (v, a) <- ps]
              mine = Map.fromList [(v, atomToks Map.empty (at ren a)) | (Var v, a) <- ps, Map.member v classes]
              kept = firstOf ps'
              (rest', nx) = go ren seen rest
           in (Then' (Next kept) vs rest', Map.union mine nx)
        _ ->
          let s = case s0 of
                Nested l o body -> Nested (at ren l) (at ren o) (shareIn ren body)
                _ -> mapAtoms (at ren) s0
           in case stmtKey s of
                Just k
                  | Just ws <- Map.lookup k seen,
                    length ws == length vs ->
                      go (foldr (\(v, w) -> Map.insert v (Var w)) ren (zip vs ws)) seen rest
                  | otherwise -> first' (Then' s vs) (go ren (Map.insert k vs seen) rest)
                Nothing -> first' (Then' s vs) (go ren seen rest)
    first' f (a, b) = (f a, b)
    -- (carried variables made one have one next value each)
    firstOf ps = reverse (snd (foldl (\(done, acc) (v, a) -> if v `elem` done then (done, acc) else (v : done, (v, a) : acc)) ([], []) ps))

at :: Map.Map V (Atom V) -> Atom V -> Atom V
at ren = \case
  Var v -> Map.findWithDefault (Var v) v ren
  a -> a

-- | What a statement is, as far as which others are the same: Nothing for
-- one that is never the same as another.
data Tok = TN Integer | TV V | TL Int
  deriving (Eq, Ord, Show)

stmtKey :: Stmt V Block -> Maybe [Tok]
stmtKey s = case s of
  Emit {} -> Nothing
  Leave {} -> Nothing
  Carried {} -> Nothing
  Next {} -> Nothing
  Piece {} -> Nothing
  Note {} -> Nothing
  Nested _ _ body | emits body -> Nothing
  _ -> stmtToks Map.empty 0 s
  where
    emits = \case
      Then' (Emit {}) _ _ -> True
      Then' (Nested _ _ b) _ rest -> emits b || emits rest
      Then' _ _ rest -> emits rest
      End' _ -> False

num :: (Integral a) => a -> Tok
num = TN . fromIntegral

atomToks :: Map.Map V Int -> Atom V -> [Tok]
atomToks loc = \case
  Var v -> [TN 0, maybe (TV v) TL (Map.lookup v loc)]
  Lit w -> [TN 1, num w]
  LitB b -> [TN 2, TN (if b then 1 else 0)]

listToks :: Map.Map V Int -> [Atom V] -> [Tok]
listToks loc as = num (length as) : concatMap (atomToks loc) as

varToks :: Map.Map V Int -> V -> Tok
varToks loc v = maybe (TV v) TL (Map.lookup v loc)

lamToks :: Lam -> [Tok]
lamToks l = let i = lamInfo l in num (length (piKey i)) : map num (piKey i) ++ num (length (piNums i)) : map num (piNums i)

expToks :: Map.Map V Int -> Exp V -> [Tok]
expToks loc = \case
  Apply l as -> [TN 0] ++ lamToks l ++ listToks loc as
  And a b -> TN 1 : both a b
  Or a b -> TN 2 : both a b
  Not a -> TN 3 : a1 a
  Select c a b -> TN 4 : a1 c ++ a1 a ++ a1 b
  Eq a b -> TN 5 : both a b
  Lt a b -> TN 6 : a1 a ++ a1 b
  ToWord a -> TN 7 : a1 a
  Truthy a -> TN 8 : a1 a
  Index -> [TN 9]
  Size v -> [TN 10, varToks loc v]
  Load v a -> [TN 11, varToks loc v] ++ a1 a
  Search v a -> [TN 12, varToks loc v] ++ a1 a
  LoadRun v a -> [TN 13, varToks loc v] ++ a1 a
  LoadStep v a b -> [TN 14, varToks loc v] ++ a1 a ++ a1 b
  Within a b c d -> TN 15 : concatMap a1 [a, b, c, d]
  Add a b -> TN 16 : both a b
  where
    a1 = atomToks loc
    -- (of an operation whose order doesn't matter)
    both a b = let (x, y) = (a1 a, a1 b) in if x <= y then x ++ y else y ++ x

totalToks :: Map.Map V Int -> Total V -> [Tok]
totalToks loc t =
  [num (length (combine t))]
    ++ concatMap lamToks (combine t)
    ++ listToks loc (initial t)
    ++ listToks loc (inputs t)
    ++ atomToks loc (present t)
    ++ listToks loc (captured t)
    ++ [num (reach t)]
    ++ maybe [TN 0] ((TN 1 :) . atomToks loc) (whole t)
    ++ [num (fromEnum (grouped t))]
    ++ maybe [TN 0] ((TN 1 :) . atomToks loc) (anew t)

-- | A statement's tokens, given the numbers of the variables bound in the
-- loop bodies it is in (and how many there are).
stmtToks :: Map.Map V Int -> Int -> Stmt V Block -> Maybe [Tok]
stmtToks loc n = \case
  Let t e -> Just ([TN 0, TN (if t == TWord then 0 else 1)] ++ expToks loc e)
  Check a b -> Just ([TN 1] ++ atomToks loc a ++ atomToks loc b)
  Nested l o body -> (([TN 2] ++ atomToks loc l ++ atomToks loc o) ++) <$> blockToks loc n body
  Scan t -> Just (TN 3 : totalToks loc t)
  ScanLeft t -> Just (TN 4 : totalToks loc t)
  Emit sink ws p ->
    Just
      ( [TN 5]
          ++ ( case sink of
                 Store b -> [TN 0, varToks loc b]
                 Append b -> [TN 1, varToks loc b]
                 StoreAt b o -> [TN 2, varToks loc b] ++ atomToks loc o
             )
          ++ listToks loc ws
          ++ atomToks loc p
      )
  Until a -> Just (TN 6 : atomToks loc a)
  Leave u h o -> Just ([TN 7] ++ atomToks loc u ++ atomToks loc h ++ [num o])
  Carried r cs -> Just ([TN 8, num r, num (length cs)] ++ concat [TN (if t == TWord then 0 else 1) : atomToks loc a | (t, a) <- cs])
  Next ps -> Just ([TN 9, num (length ps)] ++ concat [atomToks loc v ++ atomToks loc a | (v, a) <- ps])
  Piece {} -> Nothing
  Note {} -> Nothing

-- | A block's tokens, its variables numbered in the order they are bound.
blockToks :: Map.Map V Int -> Int -> Block -> Maybe [Tok]
blockToks loc n = \case
  End' (Finish cs) -> Just ([TN 0, num (length cs)] ++ concat [case c of Reduce t -> TN 0 : totalToks loc t; Fold t -> TN 1 : totalToks loc t; Exited u -> TN 2 : atomToks loc u | c <- cs])
  End' (Results as) -> Just (TN 1 : listToks loc as)
  Then' s vs rest -> do
    x <- stmtToks loc n s
    let loc' = foldr (uncurry Map.insert) loc (zip vs [n ..])
    ((TN 3 : x) ++) <$> blockToks loc' (n + length vs) rest

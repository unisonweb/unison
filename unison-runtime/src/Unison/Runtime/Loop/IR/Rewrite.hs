-- | Rewrites of the one IR (docs/design/numerics/loop-ir.md, section 9):
-- each a function from a program to a program with the same meaning,
-- under a condition it checks itself. None is needed for a program to
-- run; they are what makes it fast.
module Unison.Runtime.Loop.IR.Rewrite
  ( rewrite,
    abandons,
    directStore,
  )
where

import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.IR
import Unison.Runtime.PrimArray.Lambda (Lam (..), lamAddConst, lamPassthrough, lamSum2, planFails)
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

-- | The rewrites that need nothing of the run but its arrays' sizes:
-- consecutive reads as runs (their bounds checked once, outside the
-- loop), constants folded, statements nothing reads removed. Nothing if a
-- check can only fail (the run would be abandoned).
rewrite :: (V -> Maybe Word64) -> Block -> IO (Maybe Block)
rewrite sizeOf blk = do
  supply <- newIORef (1 :: Word64)
  b1 <- runs supply blk
  case fold sizeOf Map.empty b1 of
    Nothing -> pure Nothing
    Just b2 -> do
      b3 <- hoistChecks supply b2
      case fold sizeOf Map.empty b3 of
        Nothing -> pure Nothing
        Just b4 -> do
          b5 <- unroll supply b4
          pure (dce <$> fold sizeOf Map.empty b5)

fresh :: IORef Word64 -> IO V
fresh supply = atomicModifyIORef' supply \n -> (n + 1, Symbol (n + 0x100000000) (Var.User (T.pack "r")))

-- * Reads of consecutive elements

-- | Where a read's index is the slot's number in its segment plus
-- something that doesn't vary in the segment: a number, or an atom of the
-- enclosing block plus a number.
data Base = BLit Word64 | BSum (Atom V) Word64

-- | In every loop, a read whose index is a base plus the slot's number,
-- at every slot, becomes a run from the base ('LoadRun'), and its check
-- of each slot's index becomes one check, in the enclosing block, that
-- the whole run is in bounds.
runs :: IORef Word64 -> Block -> IO Block
runs supply = \case
  Then' (Nested len open body) vs rest -> do
    (body', hoists) <- loop body
    rest' <- runs supply rest
    -- for each run: its array's size, and that base + length fits
    checks <- concat <$> mapM hoisted hoists
    pure (foldr (\(s, ws) r -> Then' s ws r) (Then' (Nested len open body') vs rest') checks)
    where
      hoisted (arr, base, bv) = do
        sz <- fresh supply
        end <- fresh supply
        bad <- fresh supply
        ok <- fresh supply
        let (baseStmts, baseAtom) = case base of
              BLit c -> ([], Lit c)
              BSum x c -> ([(Let TWord (Add x (Lit c)), [bv])], Var bv)
        pure $
          baseStmts
            ++ [ (Let TWord (Size arr), [sz]),
                 (Let TWord (Add len baseAtom), [end]),
                 (Let TBool (Lt (Var sz) (Var end)), [bad]),
                 (Let TBool (Not (Var bad)), [ok]),
                 (Check open (Var ok), [])
               ]
  Then' s vs rest -> Then' s vs <$> runs supply rest
  End' e -> pure (End' e)
  where
    -- a loop's body: its runs found and rewritten, and what to check
    -- outside it
    loop body = do
      found <- newIORef []
      let go defs local = \case
            -- the check of an index against its array's size, at every slot
            Then' (Check (LitB True) (Var okv)) [] rest
              | Just (Lt ix (Var nv)) <- Map.lookup okv defs,
                Just (Size arr) <- Map.lookup nv defs,
                Just base <- baseOf defs local ix -> do
                  bv <- fresh supply
                  modifyIORef' found (++ [(arr, ix, base, bv)])
                  go defs local rest
            Then' (Let TWord (Load arr ix)) [v] rest -> do
              fs <- readIORef found
              case [(base, bv) | (a, i, base, bv) <- fs, a == arr, i == ix] of
                (base, bv) : _ ->
                  let at = case base of
                        BLit c -> Lit c
                        BSum _ _ -> Var bv
                   in Then' (Let TWord (LoadRun arr at)) [v] <$> go defs (Set.insert v local) rest
                [] -> Then' (Let TWord (Load arr ix)) [v] <$> go (Map.insert v (Load arr ix) defs) (Set.insert v local) rest
            Then' (Let t e) [v] rest -> Then' (Let t e) [v] <$> go (Map.insert v e defs) (Set.insert v local) rest
            Then' (Nested l o inner) ws rest -> do
              -- (a loop inside this one: the same, with this block the
              -- enclosing one)
              blk' <- runs supply (Then' (Nested l o inner) ws (End' (Results [])))
              let prefix = stmtsOf blk'
              rest' <- go defs (foldr Set.insert local ws) rest
              pure (foldr (\(s, xs) r -> Then' s xs r) rest' prefix)
            Then' s ws rest -> Then' s ws <$> go defs (foldr Set.insert local ws) rest
            End' e -> pure (End' e)
      body' <- go Map.empty Set.empty body
      fs <- readIORef found
      pure (body', [(arr, base, bv) | (arr, _, base, bv) <- fs])
    stmtsOf = \case
      Then' s ws rest -> (s, ws) : stmtsOf rest
      End' _ -> []
    isIndex defs = \case
      Var j | Just Index <- Map.lookup j defs -> True
      _ -> False
    -- (an atom of the enclosing block, or a number)
    outer local = \case
      Var x -> Set.notMember x local
      _ -> True
    baseOf defs local = \case
      ix | isIndex defs ix -> Just (BLit 0)
      Var iv -> case Map.lookup iv defs of
        Just (Apply lam [j]) | isIndex defs j, Just c <- lamAddConst lam -> Just (BLit c)
        Just (Apply lam [x, j]) | isIndex defs j, outer local x, Just c <- lamSum2 lam -> Just (BSum x c)
        Just (Apply lam [j, x]) | isIndex defs j, outer local x, Just c <- lamSum2 lam -> Just (BSum x c)
        _ -> Nothing
      _ -> Nothing

-- * Checks of a bound that grows with the slot

-- | A check, at every slot of a loop, that a number is at least the
-- slot's number plus a constant becomes one check, in the enclosing
-- block, for the loop's last slot. (What 'runs' leaves in a loop for a
-- run of a loop inside it: a window that slides with the outer slot.)
hoistChecks :: IORef Word64 -> Block -> IO Block
hoistChecks supply = \case
  Then' (Nested len open body) vs rest -> do
    found <- newIORef []
    let go defs = \case
          Then' (Check (LitB True) (Var okv)) [] r
            | Just (Not (Var badv)) <- Map.lookup okv defs,
              Just (Lt (Lit size) e) <- Map.lookup badv defs,
              Just (1, c) <- affine defs e,
              c >= 1 -> do
                modifyIORef' found (++ [(size, c)])
                go defs r
          Then' (Let t e) [v] r -> Then' (Let t e) [v] <$> go (Map.insert v e defs) r
          Then' (Nested l o inner) ws r -> do
            blk' <- hoistChecks supply (Then' (Nested l o inner) ws (End' (Results [])))
            r' <- go defs r
            pure (foldr (\(s, xs) k -> Then' s xs k) r' (stmtsOf blk'))
          Then' s ws r -> Then' s ws <$> go defs r
          End' e -> pure (End' e)
    body' <- go Map.empty body
    rest' <- hoistChecks supply rest
    fs <- readIORef found
    checks <- concat <$> mapM hoisted fs
    pure (foldr (\(s, ws) r -> Then' s ws r) (Then' (Nested len open body') vs rest') checks)
    where
      -- size >= (len - 1) + c
      hoisted (size, c) = do
        end <- fresh supply
        bad <- fresh supply
        ok <- fresh supply
        pure
          [ (Let TWord (Add len (Lit (c - 1))), [end]),
            (Let TBool (Lt (Lit size) (Var end)), [bad]),
            (Let TBool (Not (Var bad)), [ok]),
            (Check open (Var ok), [])
          ]
  Then' s vs rest -> Then' s vs <$> hoistChecks supply rest
  End' e -> pure (End' e)
  where
    stmtsOf = \case
      Then' s ws rest -> (s, ws) : stmtsOf rest
      End' _ -> []

-- | An atom as so many times the slot's number, plus a constant.
affine :: Map.Map V (Exp V) -> Atom V -> Maybe (Word64, Word64)
affine defs = \case
  Lit c -> Just (0, c)
  Var v -> case Map.lookup v defs of
    Just Index -> Just (1, 0)
    Just (Add a b) -> do
      (ia, ca) <- affine defs a
      (ib, cb) <- affine defs b
      Just (ia + ib, ca + cb)
    _ -> Nothing
  LitB _ -> Nothing

-- * Short loops unrolled

-- | A loop of a small constant number of slots whose body only computes
-- (no loop, check, scan or store in it) becomes its body that many times
-- in the enclosing block, the slot's number a constant in each, and its
-- totals the combining function applied that many times: a fold from its
-- start, a reduce (of fewer than 8, whose order is then a fold) from the
-- lanes' tree of its start.
unroll :: IORef Word64 -> Block -> IO Block
unroll supply = go Map.empty
  where
    go defs = \case
      Then' (Nested (Lit k) _ body) vs rest
        | k <= 16,
          Just (lets, closes) <- simple body,
          all (ok k) closes -> do
            (stmts, finals) <- expand defs k lets closes
            rest' <- go defs (subst (Map.fromList (zip vs finals)) rest)
            pure (foldr (\(s, ws) r -> Then' s ws r) rest' stmts)
      Then' (Nested l o body) vs rest -> do
        body' <- unroll supply body
        Then' (Nested l o body') vs <$> go defs rest
      Then' (Let t e) [v] rest -> Then' (Let t e) [v] <$> go (Map.insert v e defs) rest
      Then' s vs rest -> Then' s vs <$> go defs rest
      End' e -> pure (End' e)
    simple = \case
      Then' (Let t e) [v] rest -> (\(ls, cs) -> ((t, e, v) : ls, cs)) <$> simple rest
      End' (Finish cs) -> Just ([], cs)
      _ -> Nothing
    ok k = \case
      Fold _ -> True
      Reduce _ -> k < 8
    letV t e = do
      v <- fresh supply
      pure ((Let t e, [v]), Var v)
    -- the combining function on an accumulator and an element
    apply fs acc xs = do
      rs <- mapM one fs
      pure (concatMap fst rs, map snd rs)
      where
        args = acc ++ xs
        one lam = case lamPassthrough lam of
          Just j | j < length args -> pure ([], args !! j)
          _ -> (\(s, a) -> ([s], a)) <$> letV TWord (Apply lam args)
    expand defs k lets closes = do
      -- where each total starts
      starts <- mapM start closes
      let loop j accs stmts
            | j == k = pure (stmts, concat accs)
            | otherwise = do
                (ren, bodyStmts) <- instantiate defs j lets
                let at a = case a of
                      Var v -> Map.findWithDefault a v ren
                      _ -> a
                steps <- mapM (\(c, acc) -> step at c acc) (zip closes accs)
                loop (j + 1) (map snd steps) (stmts ++ bodyStmts ++ concatMap fst steps)
      loop 0 (map snd starts) (concatMap fst starts)
    start = \case
      Fold t -> pure ([], initial t)
      -- the lanes' tree of the start: all eight lanes hold it
      Reduce t -> do
        (s1, t1) <- apply (combine t) (initial t) (initial t)
        (s2, t2) <- apply (combine t) t1 t1
        (s3, t3) <- apply (combine t) t2 t2
        pure (s1 ++ s2 ++ s3, t3)
    step at c acc = case c of
      Fold t -> do
        (ss, new) <- apply (combine t) acc (map at (inputs t))
        case at (present t) of
          LitB True -> pure (ss, new)
          LitB False -> pure ([], acc)
          p -> do
            sel <- mapM (\(n, a) -> letV TWord (Select p n a)) (zip new acc)
            pure (ss ++ map fst sel, map snd sel)
      Reduce t -> do
        -- (the start where a slot isn't present)
        (ps, xs) <- case at (present t) of
          LitB True -> pure ([], map at (inputs t))
          LitB False -> pure ([], initial t)
          p -> do
            sel <- mapM (\(x, z) -> letV TWord (Select p (at x) z)) (zip (inputs t) (initial t))
            pure (map fst sel, map snd sel)
        (ss, new) <- apply (combine t) acc xs
        pure (ps ++ ss, new)
    -- the body's statements for slot j: each variable renamed, the
    -- slot's number a constant
    instantiate defs j lets = do
      let step' (ren, out) (t, e, v) = do
            let at a = case a of
                  Var u -> Map.findWithDefault a u ren
                  _ -> a
                e' = case mapAtoms at (Let t e) of
                  Let _ x -> x
                  _ -> e
            case e' of
              Index -> pure (Map.insert v (Lit j) ren, out)
              LoadRun arr (Lit c) -> bind ren out v t (Load arr (Lit (c + j)))
              LoadRun arr (Var bv)
                | Just (1, c) <- affine defs (Var bv) -> bind ren out v t (LoadRun arr (Lit (c + j)))
              LoadRun arr b -> do
                (s, ix) <- letV TWord (Add b (Lit j))
                v' <- fresh supply
                pure (Map.insert v (Var v') ren, out ++ [s, (Let TWord (Load arr ix), [v'])])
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
fold :: (V -> Maybe Word64) -> Map.Map V (Atom V) -> Block -> Maybe Block
fold sizeOf env = \case
  Then' s0 vs rest ->
    let s = mapAtoms sub s0
     in case s of
          Let _ e | [v] <- vs, Just a <- value e -> fold sizeOf (Map.insert v a env) rest
          Check (LitB False) _ -> fold sizeOf env rest
          Check _ (LitB True) -> fold sizeOf env rest
          Check (LitB True) (LitB False) -> Nothing
          Nested l o body -> do
            body' <- fold sizeOf env body
            Then' (Nested l o body') vs <$> fold sizeOf env rest
          _ -> Then' s vs <$> fold sizeOf env rest
  End' e -> Just (End' (mapEndingAtoms sub e))
  where
    sub = \case
      Var v -> fromMaybe (Var v) (Map.lookup v env)
      a -> a
    value = \case
      Add (Lit a) (Lit b) -> Just (Lit (a + b))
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
      Size a -> Lit <$> sizeOf a
      _ -> Nothing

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
          Nested l o body -> Then' (Nested l o (dce body)) vs rest'
          _ -> Then' s vs rest'
  End' e -> End' e
  where
    safe = \case
      Apply lam _ -> not (planFails (lamPlan lam))
      _ -> True

-- | Whether a run of the block can be abandoned once it has started: it
-- has a check, or a plan with a step that can fail.
abandons :: Block -> Bool
abandons = \case
  Then' s _ rest -> stmt s || abandons rest
  End' (Finish cs) -> any (\c -> checked (case c of Reduce t -> t; Fold t -> t)) cs
  End' (Results _) -> False
  where
    stmt = \case
      Let _ (Apply lam _) -> planFails (lamPlan lam)
      Let _ _ -> False
      Check _ _ -> True
      Nested _ _ body -> abandons body
      Scan t -> checked t
      ScanLeft t -> checked t
      Emit {} -> False
    checked t = any (planFails . lamPlan) (combine t)

-- * Stores into the array itself

-- | A store to a buffer, in a loop of the program's own block that runs
-- a known number of slots, becomes a store into the array itself (from
-- the given offset), if the array has room and no read of it could see a
-- written place: the program reads the array, if at all, only as runs in
-- that loop, from the offset or after it. The block, and how many slots
-- the loop has. (That nothing can abandon the run afterwards is the
-- caller's to check: 'abandons'.)
directStore :: V -> V -> Word64 -> Word64 -> Block -> Maybe (Block, Word64)
directStore buf arr off size blk = do
  (blk', n, allowed) <- top blk
  if reads blk == allowed then Just (blk', n) else Nothing
  where
    top = \case
      Then' (Nested (Lit n) (LitB True) body) vs rest
        | Just body' <- target body ->
            if off <= size && n <= size - off
              then Just (Then' (Nested (Lit n) (LitB True) body') vs rest, n, runsIn body)
              else Nothing
      Then' s vs rest -> (\(r, n, a) -> (Then' s vs r, n, a)) <$> top rest
      End' _ -> Nothing
    -- the loop's body with the store replaced, if it is there
    target = \case
      Then' (Emit (Store b) [w] p) [] rest | b == buf -> Just (Then' (Emit (StoreAt arr (Lit off)) [w] p) [] rest)
      Then' s vs rest -> Then' s vs <$> target rest
      End' _ -> Nothing
    -- the runs of the array that the loop's own statements read from the
    -- offset or after it
    runsIn = \case
      Then' (Let _ (LoadRun a (Lit c))) _ rest | a == arr, c >= off -> 1 + runsIn rest
      Then' _ _ rest -> runsIn rest
      End' _ -> 0 :: Int
    -- every read of the array in the program
    reads = \case
      Then' s _ rest ->
        ( case s of
            Let _ (Load a _) | a == arr -> 1000000
            Let _ (LoadRun a _) | a == arr -> 1
            Nested _ _ body -> reads body
            _ -> 0
        )
          + reads rest
      End' _ -> 0

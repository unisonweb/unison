{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Fused walks with a child space (docs/design/numerics/loops-plan.md,
-- L5): under the JIT, a walk whose root space has a child space below it
-- becomes one loop over the parents with a loop over each parent's
-- segment inside it, so that nothing the size of the child space is ever
-- stored. A parent's nodes are computed one slot at a time; a segment's,
-- eight slots at a time and then the rest, into the reduction or fold that
-- gives the parent its value.
--
-- A reduction keeps reduce's order (docs/design/numeric.md): eight
-- accumulators from z, each sixteen vectors of the segment combined in a
-- tree and then into the accumulators, the vectors left over in trees of
-- eight, four, two and one, the accumulators' lanes in their fixed tree,
-- and the last slots in order. The trees are built on a small stack, as a
-- binary counter is: a vector is combined with the tree on top while the
-- count of vectors is even.
--
-- Like a flat walk's loop ("Unison.Runtime.Loop.Fuse"), it is compiled once
-- for its shape, with arrays its arguments and numbers read from a table.
module Unison.Runtime.Loop.Nest
  ( Nested (..),
    budget,
    childRoom,
    nestedParts,
    bindNested,
    fuseNested,
    runNested,
  )
where

import Control.Monad (forM, forM_, unless, when, zipWithM_)
import Control.Monad.State.Strict (State, execState, gets, modify')
import Data.Int (Int64)
import Data.List (intercalate, nub, nubBy, sort)
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (MutableByteArray (..), mutableByteArrayContents)
import Data.Text qualified as T
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, ptrToWordPtr)
import GHC.Exts (MutableByteArray#, RealWorld)
import Unison.Runtime.Loop.Fuse (Desc (..), Export (..), Src (..), W (..), dummy, maxArrays)
import Unison.Runtime.PrimArray (MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedLoop, fusedReady)
import Unison.Runtime.PrimArray.Lambda (PlanInfo (..), planFit, planFloat, planIR, planScaledSum)

-- | A nested walk's loop, bound to a run's arrays and numbers.
data Nested = Nested (FunPtr ()) [MPrimArr] (ForeignPtr Word64) [W]

-- | The loop, its arrays, and the sources of its table.
nestedParts :: Nested -> (FunPtr (), [MPrimArr], [W])
nestedParts (Nested f as _ ss) = (f, as, ss)

-- | A loop bound to arrays and a table.
bindNested :: FunPtr () -> [MPrimArr] -> [Word64] -> IO Nested
bindNested f arrays table = do
  tbl <- mallocForeignPtrArray (max 1 (length table))
  withForeignPtr tbl \p -> pokeArray p table
  pure (Nested f arrays tbl [])

-- | The child slots a call of the loop does before it stops at the next
-- multiple of 128 parents (see 'Unison.Runtime.Loop.Blocks.inPlaceBlock').
budget :: Int
budget = 262144

-- | The child slots a call of a loop that stores them has room for
-- ('Unison.Runtime.Loop.Blocks.childCap').
childRoom :: Int
childRoom = 65536

-- | The longest segment the loop takes.
longest :: Int
longest = 4294967296

-- | The lines of the function so far (last first), and the block being
-- written, which a phi after a branch names.
data B = B [String] String

type G = State B

emit :: String -> G ()
emit s = modify' \(B ls c) -> B (("  " ++ s) : ls) c

block :: String -> G ()
block l = modify' \(B ls _) -> B ((l ++ ":") : ls) l

here :: G String
here = gets \(B _ c) -> c

splatG :: String -> String -> G ()
splatG x r = do
  emit (r ++ "i = insertelement <8 x i64> poison, i64 " ++ x ++ ", i64 0")
  emit (r ++ " = shufflevector <8 x i64> " ++ r ++ "i, <8 x i64> poison, <8 x i32> zeroinitializer")

-- | Where a node's values are computed: a parent's (one slot), or a
-- segment's under a reduction (eight slots, or one).
data Lv = Lv
  { lvVec :: Bool,
    lvPre :: String,
    -- | the slots' child indices
    lvLanes :: String,
    -- | the first slot's child index
    lvJ :: String,
    -- | a segment slice's offset under this reduction
    lvSeg :: Int -> String,
    -- | a scan's running value in this loop, and its next
    lvState :: Int -> String,
    lvNext :: Int -> String
  }

-- | The fused loop of a walk with a child space, if the JIT has it (asking
-- for it on first sight of the shape); Nothing also for a walk it doesn't
-- take.
fuseNested :: [Desc] -> [Export] -> IO (Maybe Nested)
fuseNested descs exports =
  -- a shape whose loop is ready was valid when it was asked for
  fusedReady shapeKey >>= \case
    Just f -> bind f
    Nothing
      | not valid -> pure Nothing
      | otherwise -> fusedLoop shapeKey ir >>= maybe (pure Nothing) bind
  where
    bind f = do
      tbl <- mallocForeignPtrArray (max 1 (length table))
      withForeignPtr tbl \p -> pokeArray p (map wVal table)
      pure (Just (Nested f arrays tbl table))
    idescs = zip [0 :: Int ..] descs
    -- the parent node holding the segments' lengths
    lps = nub [p | DExpand p <- descs]
    lp = case lps of p : _ -> p; [] -> 0
    -- which nodes are of the child space
    child = foldl (\cs d -> cs ++ [isChild cs d]) [] descs
    isChild cs = \case
      DIota -> False
      DSlice {} -> False
      DGather _ _ x -> cs !! x
      DPlan _ _ xs -> any (cs !!) xs
      DFilter _ _ x -> cs !! x
      DSpread _ x -> cs !! x
      DAlias x _ -> cs !! x
      DFilterOf _ _ _ x -> cs !! x
      DExpand {} -> True
      DChildIota -> True
      DBroadcast {} -> True
      DSegSlice {} -> True
      DReduceLeaf {} -> False
      DFoldLeaf {} -> False
      DSegScan {} -> True
    -- whether each node can have holes
    holes = foldl (\hs d -> hs ++ [holey hs d]) [] descs
    holey hs = \case
      DIota -> False
      DSlice {} -> False
      DGather _ _ x -> hs !! x
      DPlan _ _ xs -> any (hs !!) xs
      DFilter {} -> True
      DSpread Nothing _ -> True
      DSpread (Just _) x -> hs !! x
      DAlias x ms -> any (hs !!) (x : ms)
      DFilterOf {} -> True
      DExpand {} -> False
      DChildIota -> False
      DBroadcast p c -> hs !! p || hs !! c
      DSegSlice {} -> False
      -- a parent with no segment (its length a hole) has no value
      DReduceLeaf {} -> hs !! lp
      DFoldLeaf {} -> hs !! lp
      DSegScan _ _ _ _ _ _ xs -> any (hs !!) xs
    valid =
      length lps == 1
        && length arrays <= maxArrays
        && and (zipWith nodeOk [0 ..] descs)
        && not (child !! lp)
        && and [n < length descs && not (child !! n) | ToScratch n _ _ <- exports]
        && and [n < length descs && not (child !! n) | ToArray n _ _ <- exports]
        && and [n < length descs && child !! n | (n, _, _) <- childOuts]
        -- child slots are stored only by a loop that stores nothing of
        -- the parents (it stops wherever its room runs out), and says how
        -- many
        && (null childOuts || (length exports == length childOuts + 1 && length countOuts == 1))
        && (null countOuts || not (null childOuts))
    -- the child nodes stored (with their exports' places), and where the
    -- count goes
    childOuts = [(n, j, m) | (j, ToChild n _ m) <- zip [0 :: Int ..] exports]
    countOuts = [j | (j, ToChildCount _) <- zip [0 :: Int ..] exports]
    nodeOk i d =
      shapeOk i d
        -- the child space's nodes come after the lengths
        && (not (child !! i) || i > lp)
    shapeOk i = \case
      DIota -> True
      DSlice {} -> True
      DGather _ _ x -> x < i
      DPlan p _ xs -> piFusable p && all (< i) xs && not (null xs) && length (nub (map (child !!) xs)) == 1
      DFilter p _ x -> piFusable p && x < i
      DSpread _ x -> x < i
      DAlias x ms -> all (< i) (x : ms) && length (nub (map (child !!) (x : ms))) == 1
      DFilterOf p _ xs x -> piFusable p && all (< i) (x : xs) && length (nub (map (child !!) (x : xs))) == 1
      DExpand p -> p < i
      DChildIota -> True
      DBroadcast p c -> p < i && c < i && not (child !! p) && child !! c
      DSegSlice _ _ _ mp -> maybe True (\p -> p < i && not (child !! p) && not (holes !! p)) mp
      DReduceLeaf _ p _ k f xs -> piFusable p && all (< i) xs && all (child !!) xs && length xs == k && k >= 1 && f < k && f <= i
      DSegScan left _ p _ k g xs -> piFusable p && all (< i) xs && all (child !!) xs && not (null xs) && k >= 1 && g < k && g <= i && (left || length xs == k)
      -- (a fold's loop is a slot at a time: no scan in scan's order under it)
      DFoldLeaf _ _ _ _ _ xs | any (\j -> case descs !! j of DSegScan False _ _ _ _ _ _ -> True; _ -> False) (depsOf (filter (< i) xs)) -> False
      DFoldLeaf _ p _ k f xs -> piFusable p && all (< i) xs && all (child !!) xs && not (null xs) && k >= 1 && f < k && f <= i
    -- the user's arrays: the loop's arguments
    arrays =
      nubBy
        P.sameMPrimArr
        ([a | DSlice a _ <- descs] ++ [a | DGather a _ _ <- descs] ++ [a | DSegSlice a _ _ _ <- descs] ++ [a | ToArray _ a _ <- exports])
    argOf a = fromMaybe 0 (lookup True [(P.sameMPrimArr a b, i) | (i, b) <- zip [0 :: Int ..] arrays])
    -- the table: each node's numbers (its own, then its plan's), then each
    -- export's
    ownWords = \case
      DIota -> []
      DSlice _ c -> [c]
      DGather _ size _ -> [size]
      DPlan _ caps _ -> caps
      DFilter _ caps _ -> caps
      DSpread v _ -> [fromMaybe (konst 0) v]
      DAlias {} -> []
      DFilterOf _ caps _ _ -> caps
      DExpand {} -> []
      DChildIota -> []
      DBroadcast {} -> []
      DSegSlice _ size c _ -> [size, c]
      DReduceLeaf z _ caps _ _ _ -> z : caps
      DFoldLeaf z _ caps _ _ _ -> z : caps
      DSegScan _ z _ caps _ _ _ -> z : caps
    planOf = \case
      DPlan p _ _ -> Just p
      DFilter p _ _ -> Just p
      DFilterOf p _ _ _ -> Just p
      DReduceLeaf _ p _ _ _ _ -> Just p
      DFoldLeaf _ p _ _ _ _ -> Just p
      DSegScan _ _ p _ _ _ _ -> Just p
      _ -> Nothing
    nodeWords d = ownWords d ++ maybe [] (map konst . piNums) (planOf d)
    konst w = W w (SConst w)
    exportWords (j, e) = case e of
      ToScratch _ v m -> [W (addr v) (SScratch j False), maybe (konst 0) (\a -> W (addr a) (SScratch j True)) m]
      ToArray _ _ off -> [off]
      ToChild _ v m -> [W (addr v) (SScratch j False), maybe (konst 0) (\a -> W (addr a) (SScratch j True)) m]
      ToChildCount v -> [W (addr v) (SScratch j False)]
      ToRounds {} -> []
    addr (MPrimArr a) = fromIntegral (ptrToWordPtr (mutableByteArrayContents a))
    perNode = map nodeWords descs
    perExport = map exportWords (zip [0 :: Int ..] exports)
    slots = scanl (+) 0 (map length (perNode ++ perExport))
    table = concat (perNode ++ perExport)
    nodeSlot i = slots !! i
    exportSlot j = slots !! (length descs + j)
    -- what the IR depends on (1001: a nested walk's key)
    shapeKey :: [Int64]
    shapeKey =
      [1001, fromIntegral (length descs), fromIntegral (length arrays)]
        ++ concatMap descKey descs
        ++ concatMap exportKey exports
    int :: Int -> Int64
    int = fromIntegral
    descKey = \case
      DIota -> [1]
      DSlice a _ -> [2, int (argOf a)]
      DGather a _ x -> [3, int (argOf a), int x]
      DPlan p caps xs -> [4, int (length caps), int (length xs)] ++ map int xs ++ [piId p]
      DFilter p caps x -> [5, int (length caps), int x, piId p]
      DSpread v x -> [6, maybe 0 (const 1) v, int x]
      DAlias x ms -> [13, int x, int (length ms)] ++ map int ms
      DFilterOf p caps xs x -> [14, int (length caps), int (length xs)] ++ map int xs ++ [int x, piId p]
      DExpand p -> [7, int p]
      DChildIota -> [8]
      DBroadcast p c -> [9, int p, int c]
      DSegSlice a _ _ mp -> [10, int (argOf a), maybe 0 (int . (+ 1)) mp]
      DReduceLeaf _ p caps k f xs -> [11, int (length caps), int k, int f] ++ map int xs ++ [piId p]
      DSegScan left _ p caps k g xs -> [15, if left then 1 else 0, int (length caps), int k, int g, int (length xs)] ++ map int xs ++ [piId p]
      DFoldLeaf _ p caps k f xs -> [12, int (length caps), int k, int f, int (length xs)] ++ map int xs ++ [piId p]
    exportKey = \case
      ToScratch n _ m -> [1, int n, maybe 0 (const 1) m]
      ToArray n a _ -> [2, int n, int (argOf a)]
      ToChild n _ m -> [3, int n, maybe 0 (const 1) m]
      ToChildCount _ -> [4]
      ToRounds {} -> []
    -- A read whose index is a parent's value (times a number of the
    -- index's plan, if it has one) plus the child index: a slice of the
    -- array under each parent, as 'DSegSlice' is, whose index is never
    -- made. The parent's node, the number (a captured value of the
    -- index's node, or one of its plan's numbers), and the index's node.
    rowRead :: Int -> Maybe (Int, Maybe (Either Int Int), Int)
    rowRead j = case drop j descs of
      DGather _ _ x : _
        | not (holes !! x),
          DPlan p caps [u, v] : _ <- drop x descs,
          Just (xi, mk) <- planScaledSum (length caps) (piPlan p) ->
            let isK y = case drop y descs of
                  DChildIota : _ -> True
                  DExpand _ : _ -> True
                  _ -> False
                parentOf y = case drop y descs of
                  DBroadcast q _ : _ | q < j, not (child !! q), not (holes !! q) -> Just q
                  _ -> Nothing
                (scaledArg, otherArg) = if xi == 0 then (u, v) else (v, u)
             in case mk of
                  Just _ | isK otherArg -> (\q -> (q, mk, x)) <$> parentOf scaledArg
                  Nothing
                    | isK v -> (\q -> (q, Nothing, x)) <$> parentOf u
                    | isK u -> (\q -> (q, Nothing, x)) <$> parentOf v
                  _ -> Nothing
      _ -> Nothing
    -- the child nodes a reduction of x computes, in order
    depsOf xs = sort (nub (concatMap reach xs))
    reach x = x : concatMap reach (refs x)
    -- (a scan's leaves are computed with its first)
    refs x = case descs !! x of
      _ | Just _ <- rowRead x -> []
      d@(DSegScan _ _ _ _ _ g _) | g > 0 -> (x - g) : childRefs d
      d -> childRefs d
    childRefs = \case
      DGather _ _ y -> [y]
      DPlan _ _ ys -> ys
      DFilter _ _ y -> [y]
      DSpread _ y -> [y]
      DAlias y ms -> y : ms
      DFilterOf _ _ ys y -> y : ys
      DBroadcast _ c -> [c]
      DSegScan _ _ _ _ _ _ ys -> ys
      _ -> []
    ir sym = T.pack (unlines (declarations ++ planFns ++ mainFn))
      where
        plans = [(i, p) | (i, d) <- idescs, Just p <- [planOf d]]
        declarations =
          nubStr
            ( concat [fst (planIR (piPlan p) "x") | (_, p) <- plans]
                ++ [ "declare <8 x i64> @llvm.masked.gather.v8i64.v8p0(<8 x ptr>, i32, <8 x i1>, <8 x i64>)",
                     "declare i1 @llvm.vector.reduce.or.v8i1(<8 x i1>)",
                     "declare { i64, i1 } @llvm.umul.with.overflow.i64(i64, i64)"
                   ]
            )
        planFns = concat [snd (planIR (piPlan p) (fnName i)) | (i, p) <- plans]
        fnName i = sym ++ "_p" ++ show (i :: Int)
        mainFn =
          [ "define i64 @" ++ sym ++ "(" ++ intercalate ", " ["ptr %a" ++ show j | j <- [0 .. maxArrays - 1]] ++ ", ptr noalias readonly %k, i64 %base, i64 %m) {",
            "entry:"
          ]
            ++ (let B ls _ = execState gen (B [] "entry") in reverse ls)
            ++ ["}"]
        -- a node's own numbers, and where its plan's begin
        kw i o = "%k" ++ show (i :: Int) ++ "_" ++ show (o :: Int)
        kp i = "%kp" ++ show (i :: Int)
        pn i = "%pn" ++ show (i :: Int)
        pm i = "%pm" ++ show (i :: Int)
        gen :: G ()
        gen = do
          forM_ [0 .. maxArrays - 1] \j ->
            emit ("%d" ++ show j ++ " = getelementptr i8, ptr %a" ++ show j ++ ", i64 8")
          forM_ idescs \(i, d) -> do
            let own = length (ownWords d)
            forM_ [0 .. own - 1] \o -> do
              emit (kw i o ++ "p = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + o))
              emit (kw i o ++ " = load i64, ptr " ++ kw i o ++ "p")
            emit (kp i ++ " = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + own))
          -- where child slots go, and their count
          forM_ childOuts \(_, j, m) -> do
            emit ("%cvk" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j))
            emit ("%cvb" ++ show j ++ " = load ptr, ptr %cvk" ++ show j)
            emit ("%cv" ++ show j ++ " = getelementptr i8, ptr %cvb" ++ show j ++ ", i64 8")
            forM_ m \_ -> do
              emit ("%cmk" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + 1))
              emit ("%cmb" ++ show j ++ " = load ptr, ptr %cmk" ++ show j)
              emit ("%cm" ++ show j ++ " = getelementptr i8, ptr %cmb" ++ show j ++ ", i64 8")
          forM_ countOuts \j -> do
            emit ("%cntk = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j))
            emit "%cntb = load ptr, ptr %cntk"
            emit "%cntd = getelementptr i8, ptr %cntb, i64 8"
          -- a reduction's stack, and what a segment shorter than eight
          -- starts from: z's eight lanes combined
          forM_ idescs \(i, d) -> case d of
            DReduceLeaf _ _ caps k 0 _ -> do
              let r s' = "%r" ++ show i ++ "_" ++ s'
                  gs = [0 .. k - 1]
              forM_ gs \g -> do
                emit (r ("stk" ++ show g) ++ " = alloca [5 x <8 x i64>], align 64")
                splatG (kw (i + g) 0) (r ("zs" ++ show g))
              zcs <- combine i (length caps) k "z" (replicate 8 [kw (i + g) 0 | g <- gs])
              forM_ (zip gs zcs) \(g, zc) -> emit (r ("zc" ++ show g) ++ " = add i64 " ++ zc ++ ", 0")
            _ -> pure ()
          pre <- here
          emit "br label %ploop"
          block "ploop"
          emit ("%i = phi i64 [ 0, %" ++ pre ++ " ], [ %i1, %pnext ]")
          emit ("%tot = phi i64 [ 0, %" ++ pre ++ " ], [ %tot1, %pnext ]")
          emit "%pend = icmp sge i64 %i, %m"
          emit "br i1 %pend, label %done, label %pbody"
          block "pbody"
          emit "%ss = add i64 %base, %i"
          forM_ idescs \(i, d) -> unless (child !! i) (parentNode i d)
          zipWithM_ exportG [0 ..] exports
          unless (null childOuts) childG
          emit "br label %pnext"
          block "pnext"
          emit "%i1 = add i64 %i, 1"
          emit "%tot1 = add i64 %tot, %L"
          emit "%plow = and i64 %i1, 127"
          emit "%pedge = icmp eq i64 %plow, 0"
          emit ("%pover = icmp ugt i64 %tot1, " ++ show budget)
          emit "%pstop = and i1 %pedge, %pover"
          emit "br i1 %pstop, label %early, label %ploop"
          block "early"
          count "%tot1"
          emit "ret i64 %i1"
          block "fail"
          emit "ret i64 -1"
          block "done"
          count "%tot"
          emit "ret i64 %m"
        -- the number of child slots stored, where the caller reads it
        count v = forM_ countOuts \_ -> emit ("store i64 " ++ v ++ ", ptr %cntd")
        -- the parent's child slots, stored after the ones before: the
        -- nodes over the segment, eight slots at a time and then the rest
        childG = do
          let e = length descs
              lb s' = "r" ++ show e ++ "_" ++ s'
              r s' = "%" ++ lb s'
              (lvV, lvS) = childLvs e
              xs = [n | (n, _, _) <- childOuts]
              ds = depsOf xs
              v8 = "<8 x i64>"
              store vec lv at =
                forM_ childOuts \(n, j, m) -> do
                  let t s' = r ((if vec then "v" else "s") ++ "e" ++ show j ++ "_" ++ s')
                      ty = if vec then v8 else "i64"
                      val = "%" ++ lvPre lv ++ "n" ++ show n
                      msk = "%" ++ lvPre lv ++ "m" ++ show n
                  emit (t "p" ++ " = getelementptr i64, ptr %cv" ++ show j ++ ", i64 " ++ at)
                  emit ("store " ++ ty ++ " " ++ val ++ ", ptr " ++ t "p" ++ ", align 8")
                  forM_ m \_ -> do
                    emit (t "w" ++ " = zext " ++ (if vec then "<8 x i1> " else "i1 ") ++ (if holes !! n then msk else if vec then "splat (i1 true)" else "true") ++ " to " ++ ty)
                    emit (t "q" ++ " = getelementptr i64, ptr %cm" ++ show j ++ ", i64 " ++ at)
                    emit ("store " ++ ty ++ " " ++ t "w" ++ ", ptr " ++ t "q" ++ ", align 8")
          -- the room left: a segment that doesn't fit ends the call
          -- before it (the next starts with it), or fails it if it is the
          -- call's first
          emit (r "end" ++ " = add i64 %tot, %L")
          emit (r "full" ++ " = icmp ugt i64 " ++ r "end" ++ ", " ++ show childRoom)
          emit ("br i1 " ++ r "full" ++ ", label %" ++ lb "stop" ++ ", label %" ++ lb "go")
          block (lb "stop")
          emit (r "first" ++ " = icmp eq i64 %i, 0")
          emit ("br i1 " ++ r "first" ++ ", label %fail, label %" ++ lb "ret")
          block (lb "ret")
          count "%tot"
          emit "ret i64 %i"
          block (lb "go")
          segChecksOf e xs
          emit (r "nv" ++ " = lshr i64 %L, 3")
          pre <- here
          emit ("br label %" ++ lb "vloop")
          block (lb "vloop")
          emit (r "c" ++ " = phi i64 [ 0, %" ++ pre ++ " ], [ " ++ r "c1" ++ ", %" ++ lb "vlatch" ++ " ]")
          forM_ (scansOf ds) \j ->
            emit (lvState lvV j ++ " = phi i64 [ " ++ kw j 0 ++ ", %" ++ pre ++ " ], [ " ++ lvNext lvV j ++ ", %" ++ lb "vlatch" ++ " ]")
          emit (r "vend" ++ " = icmp uge i64 " ++ r "c" ++ ", " ++ r "nv")
          emit ("br i1 " ++ r "vend" ++ ", label %" ++ lb "tailpre" ++ ", label %" ++ lb "vbody")
          block (lb "vbody")
          emit (r "j0" ++ " = shl i64 " ++ r "c" ++ ", 3")
          splatG (r "j0") (r "j0s")
          emit (r "vl" ++ " = add " ++ v8 ++ " " ++ r "j0s" ++ ", <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>")
          forM_ ds \j -> nodeG lvV j (descs !! j)
          emit (r "vat" ++ " = add i64 %tot, " ++ r "j0")
          store True lvV (r "vat")
          emit ("br label %" ++ lb "vlatch")
          block (lb "vlatch")
          emit (r "c1" ++ " = add i64 " ++ r "c" ++ ", 1")
          emit ("br label %" ++ lb "vloop")
          block (lb "tailpre")
          emit (r "jst" ++ " = shl i64 " ++ r "nv" ++ ", 3")
          emit ("br label %" ++ lb "tloop")
          block (lb "tloop")
          emit (r "j" ++ " = phi i64 [ " ++ r "jst" ++ ", %" ++ lb "tailpre" ++ " ], [ " ++ r "j1" ++ ", %" ++ lb "tlatch" ++ " ]")
          forM_ (scansOf ds) \j ->
            emit (lvState lvS j ++ " = phi i64 [ " ++ lvState lvV j ++ ", %" ++ lb "tailpre" ++ " ], [ " ++ lvNext lvS j ++ ", %" ++ lb "tlatch" ++ " ]")
          emit (r "tend" ++ " = icmp uge i64 " ++ r "j" ++ ", %L")
          emit ("br i1 " ++ r "tend" ++ ", label %" ++ lb "done" ++ ", label %" ++ lb "tbody")
          block (lb "tbody")
          forM_ ds \j -> nodeG lvS j (descs !! j)
          emit (r "sat" ++ " = add i64 %tot, " ++ r "j")
          store False lvS (r "sat")
          emit ("br label %" ++ lb "tlatch")
          block (lb "tlatch")
          emit (r "j1" ++ " = add i64 " ++ r "j" ++ ", 1")
          emit ("br label %" ++ lb "tloop")
          block (lb "done")
        parentLv = Lv False "p" "%ss" "%ss" (const "0") (const "0") (const "0")
        parentNode i d = do
          case d of
            DReduceLeaf _ _ caps k 0 xs -> reduceG i (length caps) k xs
            DReduceLeaf {} -> pure ()
            DFoldLeaf _ _ caps k 0 xs -> foldG i (length caps) k xs
            DFoldLeaf {} -> pure ()
            _ -> nodeG parentLv i d
          when (i == lp) do
            if holes !! lp
              then emit ("%L = select i1 " ++ pm lp ++ ", i64 " ++ pn lp ++ ", i64 0")
              else emit ("%L = add i64 " ++ pn lp ++ ", 0")
            emit ("%Lbig = icmp ugt i64 %L, " ++ show longest)
            emit "br i1 %Lbig, label %fail, label %Lok"
            block "Lok"
        -- a call of node i's plan: its captured values, then the
        -- arguments; the result. A step that would fail leaves the loop.
        planCall :: Bool -> Int -> String -> String -> [String] -> [String] -> G String
        planCall vec i cont tmp caps args = do
          let ty = if vec then "<8 x i64>" else "i64"
              rty = "{ " ++ ty ++ ", i1 }"
          capVs <-
            if vec
              then forM (zip [0 :: Int ..] caps) \(c, x) -> do
                let r = tmp ++ "cv" ++ show c
                splatG x r
                pure r
              else pure caps
          let vs = case lookup i plans of
                Just p -> planFit (piPlan p) (if vec then "zeroinitializer" else "0") (capVs ++ args)
                Nothing -> []
          emit (tmp ++ "r = call " ++ rty ++ " @" ++ fnName i ++ (if vec then "_vbody(" else "_body(") ++ intercalate ", " [ty ++ " " ++ v | v <- vs] ++ ", ptr " ++ kp i ++ ")")
          emit (tmp ++ "f = extractvalue " ++ rty ++ " " ++ tmp ++ "r, 1")
          emit ("br i1 " ++ tmp ++ "f, label %fail, label %" ++ cont)
          block cont
          emit (tmp ++ "v = extractvalue " ++ rty ++ " " ++ tmp ++ "r, 0")
          pure (tmp ++ "v")
        -- reducer i's function of two values (words or vectors), each of k
        -- leaves: its k results (leaf g's plan is node i + g's), the last
        -- in block r<i>_<tag><k - 1>ok
        apply2 vec i ncaps k tag as bs =
          forM [0 .. k - 1] \g ->
            let r = "r" ++ show i ++ "_" ++ tag ++ show g
             in planCall vec (i + g) (r ++ "ok") ("%" ++ r) [kw (i + g) (1 + c) | c <- [0 .. ncaps - 1]] (as ++ bs)
        -- the eight lanes in their fixed tree
        combine i ncaps k tag as = do
          let f n = apply2 False i ncaps k (tag ++ show (n :: Int) ++ "_")
          p04 <- f 0 (as !! 0) (as !! 4)
          p26 <- f 1 (as !! 2) (as !! 6)
          p15 <- f 2 (as !! 1) (as !! 5)
          p37 <- f 3 (as !! 3) (as !! 7)
          p0 <- f 4 p04 p26
          p1 <- f 5 p15 p37
          f 6 p0 p1
        -- a node's value (and mask) at this level
        nodeG :: Lv -> Int -> Desc -> G ()
        nodeG lv i d = do
          let vec = lvVec lv
              ty = if vec then "<8 x i64>" else "i64"
              mty = if vec then "<8 x i1>" else "i1"
              val j = "%" ++ lvPre lv ++ "n" ++ show (j :: Int)
              msk j = "%" ++ lvPre lv ++ "m" ++ show (j :: Int)
              me = val i
              mm = msk i
              lbl x = lvPre lv ++ "n" ++ show i ++ "_" ++ x
              t x = "%" ++ lbl x
              true = if vec then "splat (i1 true)" else "true"
              false = if vec then "zeroinitializer" else "false"
              zero = if vec then "zeroinitializer" else "0"
              spl x r = if vec then splatG x r else emit (r ++ " = add i64 " ++ x ++ ", 0")
              same x = when (holes !! i) (emit (mm ++ " = and " ++ mty ++ " " ++ msk x ++ ", " ++ msk x))
              caps n = [kw i c | c <- [0 .. n - 1]]
              -- the node's mask: all of these
              andOf = \case
                [] -> pure ()
                (m0 : ms) -> do
                  let go prev (n', y) = do
                        let r = t ("mo" ++ show (n' :: Int))
                        emit (r ++ " = and " ++ mty ++ " " ++ prev ++ ", " ++ y)
                        pure r
                  final <- foldlM' go m0 (zip [0 ..] ms)
                  emit (mm ++ " = and " ++ mty ++ " " ++ final ++ ", " ++ final)
          case d of
            DIota -> emit (me ++ " = add i64 %ss, 0")
            DSlice a _ -> do
              emit (t "ix" ++ " = add i64 " ++ kw i 0 ++ ", %ss")
              emit (t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix")
              emit (me ++ " = load i64, ptr " ++ t "p" ++ ", align 8")
            DGather a _ _ | Just _ <- rowRead i -> do
              emit (t "ix" ++ " = add i64 " ++ lvSeg lv i ++ ", " ++ lvJ lv)
              emit (t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix")
              emit (me ++ " = load " ++ ty ++ ", ptr " ++ t "p" ++ ", align 8")
            DGather a _ x -> do
              spl (kw i 0) (t "size")
              emit (t "ok" ++ " = icmp ult " ++ ty ++ " " ++ val x ++ ", " ++ t "size")
              if holes !! x
                then do
                  emit (t "live" ++ " = and " ++ mty ++ " " ++ msk x ++ ", " ++ msk x)
                  emit (t "bad0" ++ " = xor " ++ mty ++ " " ++ t "ok" ++ ", " ++ true)
                  emit (t "bad" ++ " = and " ++ mty ++ " " ++ t "bad0" ++ ", " ++ t "live")
                else do
                  emit (t "live" ++ " = or " ++ mty ++ " " ++ true ++ ", " ++ false)
                  emit (t "bad" ++ " = xor " ++ mty ++ " " ++ t "ok" ++ ", " ++ true)
              if vec
                then do
                  emit (t "anybad" ++ " = call i1 @llvm.vector.reduce.or.v8i1(<8 x i1> " ++ t "bad" ++ ")")
                  emit ("br i1 " ++ t "anybad" ++ ", label %fail, label %" ++ lbl "g")
                  block (lbl "g")
                  emit (t "ptrs" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", <8 x i64> " ++ val x)
                  emit (me ++ " = call <8 x i64> @llvm.masked.gather.v8i64.v8p0(<8 x ptr> " ++ t "ptrs" ++ ", i32 8, <8 x i1> " ++ t "live" ++ ", <8 x i64> zeroinitializer)")
                else do
                  emit ("br i1 " ++ t "bad" ++ ", label %fail, label %" ++ lbl "g")
                  block (lbl "g")
                  emit ("br i1 " ++ t "live" ++ ", label %" ++ lbl "ld" ++ ", label %" ++ lbl "j")
                  block (lbl "ld")
                  emit (t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ val x)
                  emit (t "lv" ++ " = load i64, ptr " ++ t "p" ++ ", align 8")
                  emit ("br label %" ++ lbl "j")
                  block (lbl "j")
                  emit (me ++ " = phi i64 [ " ++ t "lv" ++ ", %" ++ lbl "ld" ++ " ], [ 0, %" ++ lbl "g" ++ " ]")
              same x
            DPlan _ cs xs -> do
              v <- planCall vec i (lbl "ok") (t "") (caps (length cs)) (map val xs)
              emit (me ++ " = add " ++ ty ++ " " ++ v ++ ", " ++ zero)
              when (holes !! i) case [msk x | x <- xs, holes !! x] of
                [] -> pure ()
                (m0 : ms) -> do
                  let go prev (n, y) = do
                        let r = t ("ma" ++ show (n :: Int))
                        emit (r ++ " = and " ++ mty ++ " " ++ prev ++ ", " ++ y)
                        pure r
                  final <- foldlM' go m0 (zip [0 ..] ms)
                  emit (mm ++ " = and " ++ mty ++ " " ++ final ++ ", " ++ final)
            DFilter _ cs x -> do
              v <- planCall vec i (lbl "ok") (t "") (caps (length cs)) [val x]
              emit (t "b" ++ " = trunc " ++ ty ++ " " ++ v ++ " to " ++ mty)
              emit (me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ zero)
              emit (mm ++ " = and " ++ mty ++ " " ++ t "b" ++ ", " ++ (if holes !! x then msk x else true))
            DAlias x ms -> do
              emit (me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ zero)
              when (holes !! i) (andOf [msk c | c <- x : ms, holes !! c])
            DFilterOf _ cs xs x -> do
              v <- planCall vec i (lbl "ok") (t "") (caps (length cs)) (map val xs)
              emit (t "b" ++ " = trunc " ++ ty ++ " " ++ v ++ " to " ++ mty)
              emit (me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ zero)
              andOf (t "b" : [msk c | c <- xs, holes !! c])
            DSpread Nothing _ -> do
              emit (me ++ " = add " ++ ty ++ " " ++ zero ++ ", " ++ zero)
              emit (mm ++ " = and " ++ mty ++ " " ++ false ++ ", " ++ false)
            DSpread (Just _) x -> do
              spl (kw i 0) me
              same x
            DExpand _ -> emit (me ++ " = add " ++ ty ++ " " ++ lvLanes lv ++ ", " ++ zero)
            DChildIota -> emit (me ++ " = add " ++ ty ++ " " ++ lvLanes lv ++ ", " ++ zero)
            DBroadcast p c -> do
              spl (pn p) me
              when (holes !! i) do
                let cm = if holes !! c then msk c else true
                if holes !! p
                  then
                    if vec
                      then emit (mm ++ " = select i1 " ++ pm p ++ ", <8 x i1> " ++ cm ++ ", <8 x i1> zeroinitializer")
                      else emit (mm ++ " = and i1 " ++ pm p ++ ", " ++ cm)
                  else emit (mm ++ " = and " ++ mty ++ " " ++ cm ++ ", " ++ cm)
            DSegSlice a _ _ _ -> do
              emit (t "ix" ++ " = add i64 " ++ lvSeg lv i ++ ", " ++ lvJ lv)
              emit (t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix")
              emit (me ++ " = load " ++ ty ++ ", ptr " ++ t "p" ++ ", align 8")
            DSegScan _ _ _ _ _ g _ | g > 0 -> pure ()
            DSegScan left _ _ cs k _ xs -> do
              -- the scan's leaves, at i to i + k - 1: all here
              let gs = [0 .. k - 1]
                  capsS g = [kw (i + g) (1 + c) | c <- [0 .. length cs - 1]]
                  z g = kw (i + g) 0
                  st g = lvState lv (i + g)
                  next g = lvNext lv (i + g)
                  out g = val (i + g)
                  tg x' g = t (x' ++ "_" ++ show g)
                  -- the function, a leaf's plan each, of the running value
                  -- (or a first value) and the next
                  apply vec' tag as bs = forM gs \g -> planCall vec' (i + g) (lbl (tag ++ "_" ++ show g ++ "ok")) (t (tag ++ "_" ++ show g)) (capsS g) (as ++ bs)
                  holey = [msk x | x <- xs, holes !! x]
              if left
                then
                  if vec
                    then do
                      -- a slot at a time, in order
                      (sEnd, outs) <-
                        foldlM'
                          ( \(sPrev, outPrev) l -> do
                              let tl x' = t (x' ++ show (l :: Int))
                              xl <- forM (zip [0 :: Int ..] xs) \(q, x) -> do
                                emit (tl ("x" ++ show q ++ "_") ++ " = extractelement <8 x i64> " ++ val x ++ ", i64 " ++ show l)
                                pure (tl ("x" ++ show q ++ "_"))
                              rs <- apply False ("l" ++ show l) sPrev xl
                              ss <- case holey of
                                m0 : _ -> do
                                  emit (tl "lv" ++ " = extractelement <8 x i1> " ++ m0 ++ ", i64 " ++ show l)
                                  forM (zip3 gs rs sPrev) \(g, r, sp) -> do
                                    emit (tl ("s" ++ show g ++ "_") ++ " = select i1 " ++ tl "lv" ++ ", i64 " ++ r ++ ", i64 " ++ sp)
                                    pure (tl ("s" ++ show g ++ "_"))
                                [] -> pure rs
                              os <- forM (zip3 gs ss outPrev) \(g, s', op) -> do
                                emit (tl ("o" ++ show g ++ "_") ++ " = insertelement <8 x i64> " ++ op ++ ", i64 " ++ s' ++ ", i64 " ++ show l)
                                pure (tl ("o" ++ show g ++ "_"))
                              pure (ss, os)
                          )
                          (map st gs, map (const "poison") gs)
                          [0 .. 7]
                      forM_ (zip3 gs sEnd outs) \(g, s', o) -> do
                        emit (out g ++ " = add <8 x i64> " ++ o ++ ", zeroinitializer")
                        emit (next g ++ " = add i64 " ++ s' ++ ", 0")
                    else do
                      rs <- apply False "c" (map st gs) (map val xs)
                      forM_ (zip gs rs) \(g, r) -> do
                        case holey of
                          m0 : _ -> emit (next g ++ " = select i1 " ++ m0 ++ ", i64 " ++ r ++ ", i64 " ++ st g)
                          [] -> emit (next g ++ " = add i64 " ++ r ++ ", 0")
                        emit (out g ++ " = add i64 " ++ next g ++ ", 0")
                else
                  if vec
                    then do
                      -- scan's order: a three-step tree within the eight,
                      -- then each with the running value; z in the holes
                      let v8 = "<8 x i64>"
                          shuffle r a b ixs = forM gs \g -> do
                            emit (tg r g ++ " = shufflevector " ++ v8 ++ " " ++ (a !! g) ++ ", " ++ v8 ++ " " ++ (if null b then "poison" else b !! g) ++ ", <8 x i32> <" ++ intercalate ", " ["i32 " ++ show (q :: Int) | q <- ixs] ++ ">")
                            pure (tg r g)
                      p0 <- forM (zip gs xs) \(g, x) -> do
                        case holey of
                          m0 : _ -> do
                            splatG (z g) (tg "zs" g)
                            emit (tg "p0" g ++ " = select <8 x i1> " ++ m0 ++ ", " ++ v8 ++ " " ++ val x ++ ", " ++ v8 ++ " " ++ tg "zs" g)
                          [] -> emit (tg "p0" g ++ " = add " ++ v8 ++ " " ++ val x ++ ", zeroinitializer")
                        pure (tg "p0" g)
                      a1 <- shuffle "a1" p0 [] [0, 0, 2, 2, 4, 4, 6, 6]
                      r1 <- apply True "r1" a1 p0
                      p1 <- shuffle "p1" p0 r1 [0, 9, 2, 11, 4, 13, 6, 15]
                      a2 <- shuffle "a2" p1 [] [1, 1, 1, 1, 5, 5, 5, 5]
                      r2 <- apply True "r2" a2 p1
                      p2 <- shuffle "p2" p1 r2 [0, 1, 10, 11, 4, 5, 14, 15]
                      a3 <- shuffle "a3" p2 [] [3, 3, 3, 3, 3, 3, 3, 3]
                      r3 <- apply True "r3" a3 p2
                      p3 <- shuffle "p3" p2 r3 [0, 1, 2, 3, 12, 13, 14, 15]
                      cs' <- forM gs \g -> splatG (st g) (tg "cs" g) >> pure (tg "cs" g)
                      os <- apply True "o" cs' p3
                      forM_ (zip gs os) \(g, o) -> do
                        emit (out g ++ " = add " ++ v8 ++ " " ++ o ++ ", zeroinitializer")
                        emit (next g ++ " = extractelement " ++ v8 ++ " " ++ o ++ ", i64 7")
                    else do
                      xz <- forM (zip gs xs) \(g, x) -> do
                        case holey of
                          m0 : _ -> emit (tg "xz" g ++ " = select i1 " ++ m0 ++ ", i64 " ++ val x ++ ", i64 " ++ z g)
                          [] -> emit (tg "xz" g ++ " = add i64 " ++ val x ++ ", 0")
                        pure (tg "xz" g)
                      rs <- apply False "c" (map st gs) xz
                      forM_ (zip gs rs) \(g, r) -> do
                        emit (next g ++ " = add i64 " ++ r ++ ", 0")
                        emit (out g ++ " = add i64 " ++ r ++ ", 0")
              -- every leaf has the elements' holes
              forM_ gs \g -> when (holes !! (i + g)) case holey of
                m0 : _ -> emit (msk (i + g) ++ " = and " ++ mty ++ " " ++ m0 ++ ", " ++ m0)
                [] -> pure ()
            DReduceLeaf {} -> pure ()
            DFoldLeaf {} -> pure ()
        -- a parent's segment slices, checked once: the whole segment
        -- inside the array
        segChecksOf i xs = forM_ (depsOf xs) \j -> case descs !! j of
          DGather {} | Just (q, mk, x) <- rowRead j -> do
            -- (the parent's value times the number, which mustn't wrap)
            let o = "%r" ++ show i ++ "_o" ++ show j
            case mk of
              Nothing -> emit (o ++ "_k = add i64 1, 0")
              Just (Left c) -> emit (o ++ "_k = add i64 " ++ kw x c ++ ", 0")
              Just (Right n') -> do
                emit (o ++ "_kq = getelementptr i64, ptr " ++ kp x ++ ", i64 " ++ show n')
                emit (o ++ "_k = load i64, ptr " ++ o ++ "_kq")
            emit (o ++ "_mo = call { i64, i1 } @llvm.umul.with.overflow.i64(i64 " ++ pn q ++ ", i64 " ++ o ++ "_k)")
            emit (o ++ " = extractvalue { i64, i1 } " ++ o ++ "_mo, 0")
            emit (o ++ "_v1 = extractvalue { i64, i1 } " ++ o ++ "_mo, 1")
            emit (o ++ "_e = add i64 " ++ o ++ ", %L")
            emit (o ++ "_v2 = icmp ult i64 " ++ o ++ "_e, " ++ o)
            emit (o ++ "_v3 = icmp ugt i64 " ++ o ++ "_e, " ++ kw j 0)
            emit (o ++ "_b1 = or i1 " ++ o ++ "_v1, " ++ o ++ "_v2")
            emit (o ++ "_b2 = or i1 " ++ o ++ "_b1, " ++ o ++ "_v3")
            emit (o ++ "_nz = icmp ne i64 %L, 0")
            emit (o ++ "_bad = and i1 " ++ o ++ "_b2, " ++ o ++ "_nz")
            emit ("br i1 " ++ o ++ "_bad, label %fail, label %" ++ drop 1 o ++ "_ok")
            block (drop 1 o ++ "_ok")
          DSegSlice _ _ _ mp -> do
            let o = "%r" ++ show i ++ "_o" ++ show j
            emit (o ++ " = add i64 " ++ kw j 1 ++ ", " ++ maybe "0" pn mp)
            emit (o ++ "_v1 = icmp ult i64 " ++ o ++ ", " ++ kw j 1)
            emit (o ++ "_e = add i64 " ++ o ++ ", %L")
            emit (o ++ "_v2 = icmp ult i64 " ++ o ++ "_e, " ++ o)
            emit (o ++ "_v3 = icmp ugt i64 " ++ o ++ "_e, " ++ kw j 0)
            emit (o ++ "_b1 = or i1 " ++ o ++ "_v1, " ++ o ++ "_v2")
            emit (o ++ "_b2 = or i1 " ++ o ++ "_b1, " ++ o ++ "_v3")
            emit (o ++ "_nz = icmp ne i64 %L, 0")
            emit (o ++ "_bad = and i1 " ++ o ++ "_b2, " ++ o ++ "_nz")
            emit ("br i1 " ++ o ++ "_bad, label %fail, label %" ++ drop 1 o ++ "_ok")
            block (drop 1 o ++ "_ok")
          _ -> pure ()
        childLvs i =
          let r s = "%r" ++ show i ++ "_" ++ s
              seg j = "%r" ++ show i ++ "_o" ++ show j
           in ( Lv True ("r" ++ show i ++ "v") (r "vl") (r "j0") seg (\j -> r ("st" ++ show j)) (\j -> r ("stn" ++ show j)),
                Lv False ("r" ++ show i ++ "s") (r "j") (r "j") seg (\j -> r ("ts" ++ show j)) (\j -> r ("tsn" ++ show j))
              )
        -- the scans among a reduction's nodes: each has a running value
        scansOf ds = [j | j <- ds, DSegScan {} <- [descs !! j]]
        result i s = do
          emit (pn i ++ " = add i64 " ++ s ++ ", 0")
          when (holes !! i) (emit (pm i ++ " = and i1 " ++ pm lp ++ ", " ++ pm lp))
        -- a parent's segment reduced, in reduce's order: values of k
        -- leaves (the child nodes xs; the results the leaves at i to
        -- i + k - 1, each with its starting word and its plan)
        reduceG i ncaps k xs = do
          let lb s' = "r" ++ show i ++ "_" ++ s'
              r s' = "%" ++ lb s'
              (lvV, lvS) = childLvs i
              ds = depsOf xs
              v8 = "<8 x i64>"
              gs = [0 .. k - 1]
              rg s' g = r (s' ++ show g)
              all' s' = map (rg s') gs
              lastOk tag = lb (tag ++ show (k - 1) ++ "ok")
              stackAt p g ix = emit (p ++ " = getelementptr [5 x <8 x i64>], ptr " ++ rg "stk" g ++ ", i64 0, i64 " ++ ix)
              holey = [x | x <- xs, holes !! x]
          segChecksOf i xs
          emit (r "nv" ++ " = lshr i64 %L, 3")
          emit (r "short" ++ " = icmp eq i64 " ++ r "nv" ++ ", 0")
          p0 <- here
          emit ("br i1 " ++ r "short" ++ ", label %" ++ lb "tailpre" ++ ", label %" ++ lb "vpre")
          block (lb "vpre")
          -- The whole vectors. With no scan among the nodes they go by
          -- trees made as the code is: a round's sixteen vectors read and
          -- combined in their tree, the partial trees (four at most) the
          -- loop's own values, then into the accumulators; and what is
          -- left in trees of eight, four, two and one, as reduce's order
          -- has them. (A scan's running value wants the vectors one after
          -- another: those keep the partial trees in memory, by a count.)
          let static = null (scansOf ds)
              -- the vector `u` on from the vector c: its nodes; the values
              -- reduced, z in the holes
              leaf tag c u = do
                let nm s' = r (tag ++ s' ++ "_" ++ show (u :: Int))
                    lv = lvV {lvPre = "r" ++ show i ++ "w" ++ tag ++ show u ++ "_", lvLanes = nm "vl", lvJ = nm "j0"}
                    xv x = "%" ++ lvPre lv ++ "n" ++ show x
                    xm x = "%" ++ lvPre lv ++ "m" ++ show x
                emit (nm "c" ++ " = add i64 " ++ c ++ ", " ++ show u)
                emit (nm "j0" ++ " = shl i64 " ++ nm "c" ++ ", 3")
                splatG (nm "j0") (nm "j0s")
                emit (nm "vl" ++ " = add " ++ v8 ++ " " ++ nm "j0s" ++ ", <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>")
                forM_ ds \j -> nodeG lv j (descs !! j)
                forM (zip gs xs) \(g, x) -> do
                  case holey of
                    h : _ -> emit (nm ("x" ++ show g) ++ " = select <8 x i1> " ++ xm h ++ ", " ++ v8 ++ " " ++ xv x ++ ", " ++ v8 ++ " " ++ rg "zs" g)
                    [] -> emit (nm ("x" ++ show g) ++ " = add " ++ v8 ++ " " ++ xv x ++ ", zeroinitializer")
                  pure (nm ("x" ++ show g))
              -- the tree of m vectors from the vector u on from c
              tree :: String -> String -> Int -> Int -> G [String]
              tree tag c 1 u = leaf tag c u
              tree tag c m u = do
                as <- tree tag c (m `div` 2) u
                bs <- tree tag c (m `div` 2) (u + m `div` 2)
                apply2 True i ncaps k (tag ++ "t" ++ show m ++ "_" ++ show u ++ "_") as bs
          finalAcc <-
            if static
              then do
                emit ("br label %" ++ lb "rl")
                block (lb "rl")
                emit (r "rc" ++ " = phi i64 [ 0, %" ++ lb "vpre" ++ " ], [ " ++ r "rc1" ++ ", %" ++ lb "rlatch" ++ " ]")
                forM_ gs \g ->
                  emit (rg "racc" g ++ " = phi " ++ v8 ++ " [ " ++ rg "zs" g ++ ", %" ++ lb "vpre" ++ " ], [ " ++ rg "racn" g ++ ", %" ++ lb "rlatch" ++ " ]")
                emit (r "rn" ++ " = add i64 " ++ r "rc" ++ ", 16")
                emit (r "rfit" ++ " = icmp ule i64 " ++ r "rn" ++ ", " ++ r "nv")
                emit ("br i1 " ++ r "rfit" ++ ", label %" ++ lb "rbody" ++ ", label %" ++ lb "d8")
                block (lb "rbody")
                tv <- tree "R" (r "rc") 16 0
                ra <- apply2 True i ncaps k "Ra" (all' "racc") tv
                emit ("br label %" ++ lb "rlatch")
                block (lb "rlatch")
                forM_ (zip gs ra) \(g, a) -> emit (rg "racn" g ++ " = add " ++ v8 ++ " " ++ a ++ ", zeroinitializer")
                emit (r "rc1" ++ " = add i64 " ++ r "rc" ++ ", 16")
                emit ("br label %" ++ lb "rl")
                -- what is left, the largest tree first
                let stage (c, accs) m = do
                      let tag = "D" ++ show (m :: Int)
                          dl s' = lb ("d" ++ show m ++ s')
                          dr s' = r ("d" ++ show m ++ s')
                      block (lb ("d" ++ show m))
                      emit (dr "n" ++ " = add i64 " ++ c ++ ", " ++ show m)
                      emit (dr "fit" ++ " = icmp ule i64 " ++ dr "n" ++ ", " ++ r "nv")
                      emit ("br i1 " ++ dr "fit" ++ ", label %" ++ dl "b" ++ ", label %" ++ dl "x")
                      block (dl "b")
                      tv' <- tree tag c m 0
                      da <- apply2 True i ncaps k (tag ++ "a") accs tv'
                      emit ("br label %" ++ dl "l")
                      block (dl "l")
                      emit ("br label %" ++ dl "x")
                      block (dl "x")
                      emit (dr "c" ++ " = phi i64 [ " ++ c ++ ", %" ++ lb ("d" ++ show m) ++ " ], [ " ++ dr "n" ++ ", %" ++ dl "l" ++ " ]")
                      outs <- forM (zip3 gs accs da) \(g, a0, a1) -> do
                        let o = r ("d" ++ show m ++ "acc" ++ show g)
                        emit (o ++ " = phi " ++ v8 ++ " [ " ++ a0 ++ ", %" ++ lb ("d" ++ show m) ++ " ], [ " ++ a1 ++ ", %" ++ dl "l" ++ " ]")
                        pure o
                      emit ("br label %" ++ (if m == 1 then lb "comb" else lb ("d" ++ show (m `div` 2))))
                      pure (dr "c", outs)
                (_, accs) <- foldlM' stage (r "rc", all' "racc") [8, 4, 2, 1]
                pure accs
              else do
              emit ("br label %" ++ lb "vloop")
              -- the whole vectors
              block (lb "vloop")
              emit (r "c" ++ " = phi i64 [ 0, %" ++ lb "vpre" ++ " ], [ " ++ r "c1" ++ ", %" ++ lb "vlatch" ++ " ]")
              forM_ gs \g ->
                emit (rg "acc" g ++ " = phi " ++ v8 ++ " [ " ++ rg "zs" g ++ ", %" ++ lb "vpre" ++ " ], [ " ++ rg "acc2_" g ++ ", %" ++ lb "vlatch" ++ " ]")
              emit (r "sp" ++ " = phi i64 [ 0, %" ++ lb "vpre" ++ " ], [ " ++ r "sp2" ++ ", %" ++ lb "vlatch" ++ " ]")
              forM_ (scansOf ds) \j ->
                emit (lvState lvV j ++ " = phi i64 [ " ++ kw j 0 ++ ", %" ++ lb "vpre" ++ " ], [ " ++ lvNext lvV j ++ ", %" ++ lb "vlatch" ++ " ]")
              emit (r "vend" ++ " = icmp uge i64 " ++ r "c" ++ ", " ++ r "nv")
              emit ("br i1 " ++ r "vend" ++ ", label %" ++ lb "drain" ++ ", label %" ++ lb "vbody")
              block (lb "vbody")
              emit (r "j0" ++ " = shl i64 " ++ r "c" ++ ", 3")
              splatG (r "j0") (r "j0s")
              emit (r "vl" ++ " = add " ++ v8 ++ " " ++ r "j0s" ++ ", <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>")
              forM_ ds \j -> nodeG lvV j (descs !! j)
              let xv x = "%" ++ lvPre lvV ++ "n" ++ show x
                  xm x = "%" ++ lvPre lvV ++ "m" ++ show x
              -- z in the holes (a tuple's leaves share their holes)
              forM_ (zip gs xs) \(g, x) -> case holey of
                h : _ -> emit (rg "x" g ++ " = select <8 x i1> " ++ xm h ++ ", " ++ v8 ++ " " ++ xv x ++ ", " ++ v8 ++ " " ++ rg "zs" g)
                [] -> emit (rg "x" g ++ " = add " ++ v8 ++ " " ++ xv x ++ ", zeroinitializer")
              emit (r "cnt0a" ++ " = and i64 " ++ r "c" ++ ", 15")
              emit (r "cnt0" ++ " = add i64 " ++ r "cnt0a" ++ ", 1")
              bodyEnd <- here
              emit ("br label %" ++ lb "merge")
              -- the vector into the trees: combined with the top one while
              -- the count is even
              block (lb "merge")
              forM_ gs \g ->
                emit (rg "v" g ++ " = phi " ++ v8 ++ " [ " ++ rg "x" g ++ ", %" ++ bodyEnd ++ " ], [ " ++ r ("ms" ++ show g ++ "v") ++ ", %" ++ lastOk "ms" ++ " ]")
              emit (r "cnt" ++ " = phi i64 [ " ++ r "cnt0" ++ ", %" ++ bodyEnd ++ " ], [ " ++ r "cnt1" ++ ", %" ++ lastOk "ms" ++ " ]")
              emit (r "msp" ++ " = phi i64 [ " ++ r "sp" ++ ", %" ++ bodyEnd ++ " ], [ " ++ r "msp1" ++ ", %" ++ lastOk "ms" ++ " ]")
              emit (r "odd" ++ " = and i64 " ++ r "cnt" ++ ", 1")
              emit (r "isodd" ++ " = icmp ne i64 " ++ r "odd" ++ ", 0")
              emit ("br i1 " ++ r "isodd" ++ ", label %" ++ lb "push" ++ ", label %" ++ lb "mstep")
              block (lb "mstep")
              emit (r "msp1" ++ " = sub i64 " ++ r "msp" ++ ", 1")
              forM_ gs \g -> do
                stackAt (rg "tp" g) g (r "msp1")
                emit (rg "top" g ++ " = load " ++ v8 ++ ", ptr " ++ rg "tp" g ++ ", align 64")
              _ <- apply2 True i ncaps k "ms" (all' "top") (all' "v")
              emit (r "cnt1" ++ " = lshr i64 " ++ r "cnt" ++ ", 1")
              emit ("br label %" ++ lb "merge")
              -- sixteen vectors make a round: into the accumulators
              block (lb "push")
              emit (r "full" ++ " = icmp eq i64 " ++ r "cnt0" ++ ", 16")
              emit ("br i1 " ++ r "full" ++ ", label %" ++ lb "round" ++ ", label %" ++ lb "store")
              block (lb "round")
              acs <- apply2 True i ncaps k "ac" (all' "acc") (all' "v")
              emit ("br label %" ++ lb "vlatch")
              block (lb "store")
              forM_ gs \g -> do
                stackAt (rg "sq" g) g (r "msp")
                emit ("store " ++ v8 ++ " " ++ rg "v" g ++ ", ptr " ++ rg "sq" g ++ ", align 64")
              emit (r "sp1" ++ " = add i64 " ++ r "msp" ++ ", 1")
              emit ("br label %" ++ lb "vlatch")
              block (lb "vlatch")
              forM_ (zip gs acs) \(g, ac) ->
                emit (rg "acc2_" g ++ " = phi " ++ v8 ++ " [ " ++ ac ++ ", %" ++ lastOk "ac" ++ " ], [ " ++ rg "acc" g ++ ", %" ++ lb "store" ++ " ]")
              emit (r "sp2" ++ " = phi i64 [ " ++ r "msp" ++ ", %" ++ lastOk "ac" ++ " ], [ " ++ r "sp1" ++ ", %" ++ lb "store" ++ " ]")
              emit (r "c1" ++ " = add i64 " ++ r "c" ++ ", 1")
              emit ("br label %" ++ lb "vloop")
              -- the trees left over, the largest first
              block (lb "drain")
              emit ("br label %" ++ lb "dloop")
              block (lb "dloop")
              emit (r "di" ++ " = phi i64 [ 0, %" ++ lb "drain" ++ " ], [ " ++ r "di1" ++ ", %" ++ lastOk "dr" ++ " ]")
              forM_ gs \g ->
                emit (rg "dacc" g ++ " = phi " ++ v8 ++ " [ " ++ rg "acc" g ++ ", %" ++ lb "drain" ++ " ], [ " ++ r ("dr" ++ show g ++ "v") ++ ", %" ++ lastOk "dr" ++ " ]")
              emit (r "dend" ++ " = icmp uge i64 " ++ r "di" ++ ", " ++ r "sp")
              emit ("br i1 " ++ r "dend" ++ ", label %" ++ lb "comb" ++ ", label %" ++ lb "dbody")
              block (lb "dbody")
              forM_ gs \g -> do
                stackAt (rg "dp" g) g (r "di")
                emit (rg "dt" g ++ " = load " ++ v8 ++ ", ptr " ++ rg "dp" g ++ ", align 64")
              _ <- apply2 True i ncaps k "dr" (all' "dacc") (all' "dt")
              emit (r "di1" ++ " = add i64 " ++ r "di" ++ ", 1")
              emit ("br label %" ++ lb "dloop")
              pure (all' "dacc")
          -- the lanes
          block (lb "comb")
          forM_ gs \g -> forM_ [0 .. 7 :: Int] \l ->
            emit (r ("a" ++ show g ++ "_" ++ show l) ++ " = extractelement " ++ v8 ++ " " ++ (finalAcc !! g) ++ ", i64 " ++ show l)
          s0 <- combine i ncaps k "k" [[r ("a" ++ show g ++ "_" ++ show l) | g <- gs] | l <- [0 .. 7 :: Int]]
          combEnd <- here
          emit ("br label %" ++ lb "tailpre")
          -- the last slots, in order
          block (lb "tailpre")
          forM_ (zip gs s0) \(g, s0g) ->
            emit (rg "sinit" g ++ " = phi i64 [ " ++ rg "zc" g ++ ", %" ++ p0 ++ " ], [ " ++ s0g ++ ", %" ++ combEnd ++ " ]")
          forM_ (scansOf ds) \j ->
            emit (r ("ts0" ++ show j) ++ " = phi i64 [ " ++ kw j 0 ++ ", %" ++ p0 ++ " ], [ " ++ lvState lvV j ++ ", %" ++ combEnd ++ " ]")
          emit (r "jst" ++ " = shl i64 " ++ r "nv" ++ ", 3")
          emit ("br label %" ++ lb "tloop")
          block (lb "tloop")
          emit (r "j" ++ " = phi i64 [ " ++ r "jst" ++ ", %" ++ lb "tailpre" ++ " ], [ " ++ r "j1" ++ ", %" ++ lastOk "tl" ++ " ]")
          forM_ gs \g ->
            emit (rg "s" g ++ " = phi i64 [ " ++ rg "sinit" g ++ ", %" ++ lb "tailpre" ++ " ], [ " ++ r ("tl" ++ show g ++ "v") ++ ", %" ++ lastOk "tl" ++ " ]")
          forM_ (scansOf ds) \j ->
            emit (lvState lvS j ++ " = phi i64 [ " ++ r ("ts0" ++ show j) ++ ", %" ++ lb "tailpre" ++ " ], [ " ++ lvNext lvS j ++ ", %" ++ lastOk "tl" ++ " ]")
          emit (r "tend" ++ " = icmp uge i64 " ++ r "j" ++ ", %L")
          emit ("br i1 " ++ r "tend" ++ ", label %" ++ lb "end" ++ ", label %" ++ lb "tbody")
          block (lb "tbody")
          forM_ ds \j -> nodeG lvS j (descs !! j)
          let sv x = "%" ++ lvPre lvS ++ "n" ++ show x
              sm x = "%" ++ lvPre lvS ++ "m" ++ show x
          forM_ (zip gs xs) \(g, x) -> case holey of
            h : _ -> emit (rg "xs" g ++ " = select i1 " ++ sm h ++ ", i64 " ++ sv x ++ ", i64 " ++ kw (i + g) 0)
            [] -> emit (rg "xs" g ++ " = add i64 " ++ sv x ++ ", 0")
          _ <- apply2 False i ncaps k "tl" (all' "s") (all' "xs")
          emit (r "j1" ++ " = add i64 " ++ r "j" ++ ", 1")
          emit ("br label %" ++ lb "tloop")
          block (lb "end")
          forM_ gs \g -> result (i + g) (rg "s" g)
        -- a parent's segment folded from the left, skipping holes: an
        -- accumulator of k words (the leaves at i to i + k - 1, each with
        -- its starting word and its plan), over the words of the elements
        foldG i ncaps k xs = do
          let lb s' = "r" ++ show i ++ "_" ++ s'
              r s' = "%" ++ lb s'
              (_, lvS) = childLvs i
              gs = [0 .. k - 1]
              -- a word that is a Float is carried as a double, so that it
              -- stays in a float register (the plans take and give words)
              fl g = maybe False (planFloat . piPlan) (lookup (i + g) plans)
              ty g = if fl g then "double" else "i64"
              acc g = r ("a" ++ show g)
              accW g = if fl g then r ("aw" ++ show g) else acc g
              holey = [x | x <- xs, holes !! x]
          segChecksOf i xs
          forM_ gs \g -> emit (r ("a0_" ++ show g) ++ " = bitcast i64 " ++ kw (i + g) 0 ++ " to " ++ ty g)
          p0 <- here
          emit ("br label %" ++ lb "floop")
          block (lb "floop")
          emit (r "j" ++ " = phi i64 [ 0, %" ++ p0 ++ " ], [ " ++ r "j1" ++ ", %" ++ lb "flatch" ++ " ]")
          forM_ gs \g ->
            emit (acc g ++ " = phi " ++ ty g ++ " [ " ++ r ("a0_" ++ show g) ++ ", %" ++ p0 ++ " ], [ " ++ r ("b" ++ show g) ++ ", %" ++ lb "flatch" ++ " ]")
          forM_ (scansOf (depsOf xs)) \j ->
            emit (lvState lvS j ++ " = phi i64 [ " ++ kw j 0 ++ ", %" ++ p0 ++ " ], [ " ++ lvNext lvS j ++ ", %" ++ lb "flatch" ++ " ]")
          emit (r "fend" ++ " = icmp uge i64 " ++ r "j" ++ ", %L")
          emit ("br i1 " ++ r "fend" ++ ", label %" ++ lb "end" ++ ", label %" ++ lb "fbody")
          block (lb "fbody")
          forM_ (depsOf xs) \j -> nodeG lvS j (descs !! j)
          let sv x = "%" ++ lvPre lvS ++ "n" ++ show x
              sm x = "%" ++ lvPre lvS ++ "m" ++ show x
          bodyEnd <- here
          case holey of
            x : _ -> emit ("br i1 " ++ sm x ++ ", label %" ++ lb "fstep" ++ ", label %" ++ lb "flatch")
            [] -> emit ("br label %" ++ lb "fstep")
          block (lb "fstep")
          forM_ gs \g -> when (fl g) (emit (accW g ++ " = bitcast double " ++ acc g ++ " to i64"))
          ws <- forM gs \g ->
            let tag = "fs" ++ show g
             in planCall False (i + g) (lb (tag ++ "ok")) (r tag) [kw (i + g) (1 + c) | c <- [0 .. ncaps - 1]] (map accW gs ++ map sv xs)
          vs <- forM (zip gs ws) \(g, w) -> do
            emit (r ("ft" ++ show g) ++ " = bitcast i64 " ++ w ++ " to " ++ ty g)
            pure (r ("ft" ++ show g))
          stepEnd <- here
          emit ("br label %" ++ lb "flatch")
          block (lb "flatch")
          forM_ (zip gs vs) \(g, v) ->
            emit
              ( r ("b" ++ show g) ++ " = phi " ++ ty g ++ " [ " ++ v ++ ", %" ++ stepEnd ++ " ]"
                  ++ (if null holey then "" else ", [ " ++ acc g ++ ", %" ++ bodyEnd ++ " ]")
              )
          emit (r "j1" ++ " = add i64 " ++ r "j" ++ ", 1")
          emit ("br label %" ++ lb "floop")
          block (lb "end")
          forM_ gs \g -> do
            emit (r ("ar" ++ show g) ++ " = bitcast " ++ ty g ++ " " ++ acc g ++ " to i64")
            result (i + g) (r ("ar" ++ show g))
        exportG :: Int -> Export -> G ()
        exportG j e = do
          let t x = "%e" ++ show j ++ "_" ++ x
          case e of
            ToScratch n _ m -> do
              emit (t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j))
              emit (t "base" ++ " = load ptr, ptr " ++ t "kp")
              emit (t "d" ++ " = getelementptr i8, ptr " ++ t "base" ++ ", i64 8")
              emit (t "p" ++ " = getelementptr i64, ptr " ++ t "d" ++ ", i64 %i")
              emit ("store i64 " ++ pn n ++ ", ptr " ++ t "p" ++ ", align 8")
              forM_ m \_ -> do
                emit (t "mkp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + 1))
                emit (t "mbase" ++ " = load ptr, ptr " ++ t "mkp")
                emit (t "md" ++ " = getelementptr i8, ptr " ++ t "mbase" ++ ", i64 8")
                emit (t "wi" ++ " = lshr i64 %i, 6")
                emit (t "bit" ++ " = and i64 %i, 63")
                emit (t "wp" ++ " = getelementptr i64, ptr " ++ t "md" ++ ", i64 " ++ t "wi")
                emit (t "old" ++ " = load i64, ptr " ++ t "wp")
                emit (t "one" ++ " = shl i64 1, " ++ t "bit")
                emit (t "inv" ++ " = xor i64 " ++ t "one" ++ ", -1")
                emit (t "cl" ++ " = and i64 " ++ t "old" ++ ", " ++ t "inv")
                emit (t "mb" ++ " = zext i1 " ++ (if holes !! n then pm n else "true") ++ " to i64")
                emit (t "sh" ++ " = shl i64 " ++ t "mb" ++ ", " ++ t "bit")
                emit (t "new" ++ " = or i64 " ++ t "cl" ++ ", " ++ t "sh")
                emit ("store i64 " ++ t "new" ++ ", ptr " ++ t "wp")
            ToChild {} -> pure ()
            ToChildCount {} -> pure ()
            ToRounds {} -> pure ()
            ToArray n a _ -> do
              emit (t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j))
              emit (t "off" ++ " = load i64, ptr " ++ t "kp")
              emit (t "o1" ++ " = add i64 " ++ t "off" ++ ", %base")
              emit (t "o2" ++ " = add i64 " ++ t "o1" ++ ", %i")
              emit (t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "o2")
              emit ("store i64 " ++ pn n ++ ", ptr " ++ t "p" ++ ", align 8")
    nubStr = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

foldlM' :: (Monad m) => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f = go
  where
    go acc [] = pure acc
    go acc (x : xs) = f acc x >>= \acc' -> go acc' xs

-- | Runs a nested walk's loop over the parents from base, at most m: the
-- number it did (fewer than m when their segments were long: the rest are
-- another call's), or -1 if a step would fail (then nothing it stored
-- counts).
runNested :: Nested -> Int -> Int -> IO Int
runNested (Nested f arrs tbl _) base m =
  withForeignPtr tbl \k ->
    case take maxArrays (arrs ++ repeat dummy) of
      [MPrimArr (MutableByteArray a0), MPrimArr (MutableByteArray a1), MPrimArr (MutableByteArray a2), MPrimArr (MutableByteArray a3), MPrimArr (MutableByteArray a4), MPrimArr (MutableByteArray a5)] ->
        fromIntegral <$> callWalk (castFunPtr f) a0 a1 a2 a3 a4 a5 k (fromIntegral base) (fromIntegral m)
      _ -> pure (-1)

type Arr = MutableByteArray# RealWorld

type WalkLoop = Arr -> Arr -> Arr -> Arr -> Arr -> Arr -> Ptr Word64 -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "dynamic" callWalk :: FunPtr WalkLoop -> WalkLoop

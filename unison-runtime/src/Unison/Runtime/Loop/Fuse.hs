{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Fused walks (docs/design/numerics/loops-plan.md, L4): under the JIT,
-- the passes of a walk ("Unison.Runtime.Loop.Blocks") become one loop over
-- the block, eight slots at a time, each node's value and mask in
-- registers, with only the values a result reads stored (into scratch, or
-- straight into the array a write writes). The results (reduce, fold,
-- collect) then run on those values as they do without the JIT.
--
-- A walk's loop is compiled once for its shape ('Unison.Runtime.PrimArray.Fused'),
-- and the shape leaves out everything a run binds: arrays are the loop's
-- arguments, and numbers (offsets, sizes, spread values, captured values,
-- a plan's literals) are read from a table of words.
module Unison.Runtime.Loop.Fuse
  ( Desc (..),
    Export (..),
    W (..),
    Src (..),
    plain,
    Fused,
    fusedParts,
    bindFused,
    fuse,
    runFused,
    FoldLoop,
    foldLoop,
    runFoldLoop,
    ScanLoop,
    scanLoop,
    runScanLoop,
    ScanTupleLoop,
    scanTupleLoop,
    runScanTupleLoop,
    TupleLoop,
    tupleLoop,
    runTupleLoop,
    maxArrays,
    dummy,
    storeV,
  )
where

import Data.Int (Int64)
import Data.List (intercalate, nubBy)
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (MutableByteArray (..), mutableByteArrayContents)
import Data.Text qualified as T
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (pokeArray, withArray)
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, ptrToWordPtr)
import GHC.Exts (MutableArray#, MutableByteArray#, RealWorld)
import System.IO.Unsafe (unsafePerformIO)
import System.Info (arch)
import Unison.Runtime.PrimArray (MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedLoop)
import Unison.Runtime.PrimArray.Lambda (Plan, PlanInfo (..), encode, fusable, numbered, planFit, planFloat, planIR)

-- | Where a number of a loop's table comes from in the run's graph, for
-- the cache of loops by a graph's shape ("Unison.Runtime.Loop.Shape"):
-- a later run of a graph of the same shape fills the table from its own
-- nodes. Nodes are named by their ids.
data Src
  = -- | the same in every run of the shape
    SConst !Word64
  | -- | the captured value of that index of the node's function
    SCap !Word64 !Int
  | -- | the value of the node, a scalar
    SScalar !Word64
  | -- | the size of the array the node reads
    SSizeOf !Word64
  | -- | the starting value of the node (a reduce or a fold)
    SZ !Word64
  | -- | the offset of the run's write
    SWriteOff
  | -- | the sum of these
    SSum [Src]
  | -- | the address of an export's scratch (False) or its mask's (True)
    SScratch !Int !Bool
  | -- | not known: a loop with this in its table isn't cached
    SUnknown
  deriving (Eq, Show)

-- | A number of a loop's table, and where it comes from.
data W = W {wVal :: !Word64, wSrc :: Src}

-- | A number whose source isn't tracked.
plain :: Word64 -> W
plain w = W w SUnknown

-- | A node of the walk, as the fused loop computes it; children are
-- positions of earlier nodes.
data Desc
  = DIota
  | -- | the array, at an offset
    DSlice MPrimArr W
  | -- | the array and its size, at the indices of a node
    DGather MPrimArr W Int
  | -- | a lambda's plan (not yet numbered), its captured values, and the
    -- nodes of its arguments
    DPlan PlanInfo [W] [Int]
  | -- | a predicate's plan, its captured values, and the node it filters
    DFilter PlanInfo [W] Int
  | -- | the scalar's value (Nothing: a gap), over the node's slots
    DSpread (Maybe W) Int
  | -- | a node's value as it is, a gap where any of the given nodes has
    -- one (a leaf of a tuple that is one of a function's arguments)
    DAlias Int [Int]
  | -- | a predicate's plan, its captured values and the nodes of its
    -- arguments (a tuple's leaves), and the leaf it filters
    DFilterOf PlanInfo [W] [Int] Int
  | -- | the first node's value where it has one, else the second's (a
    -- leaf of each of two nodes of one space: Loop.orElse)
    DOrElse Int Int
  | -- | a node's value where another (a sum's tag) is the number, a gap
    -- elsewhere (Loop.somes: the tag node, Some's tag, a field's leaf)
    DTagged Int Word64 Int
  | -- The rest are of a walk with a child space, which
    -- "Unison.Runtime.Loop.Nest" compiles.

    -- | the child space's index: a segment of slots under each parent, as
    -- long as the number the parent node holds (none under a gap)
    DExpand Int
  | -- | the child space's index again
    DChildIota
  | -- | a parent node's value over its segment, with the gaps of a node
    -- of the child space
    DBroadcast Int Int
  | -- | the array (and its size) read at a number, plus the parent node's
    -- value (which has no gaps) if there is one, plus the child index
    DSegSlice MPrimArr W W (Maybe Int)
  | -- | each segment reduced into its parent's slot, in reduce's order:
    -- one leaf of the result (the values tuples of so many leaves, this
    -- the leaf of that index; the leaves of the reduction's node one after
    -- another), with its starting word and its plan, of the captured
    -- values and the leaves of two values (the child nodes given)
    DReduceLeaf W PlanInfo [W] Int Int [Int]
  | -- | child nodes scanned within each segment: one word of the running
    -- value (so many words, this the one of that index; the scan's leaves
    -- one after another), with its starting word and its plan, of the
    -- captured values, the running value's words and the words of the
    -- elements (the child nodes given). From the left one slot at a time,
    -- skipping gaps (True: scanLeft), or in scan's order with z in the
    -- gaps (the elements then the running value's shape)
    DSegScan Bool W PlanInfo [W] Int Int [Int]
  | -- | each segment folded from the left, skipping gaps: one word of
    -- the accumulator (so many words, this the one of that index; the
    -- leaves of the fold's node, one after another), with its starting
    -- word and its plan, of the captured values, the accumulator's words
    -- and the words of the elements (nodes of the child space)
    DFoldLeaf W PlanInfo [W] Int Int [Int]

-- | A value the loop stores: the node, and where. Into scratch (a pinned
-- array, from the block's first slot; its mask, if the node has gaps,
-- into a pinned Bits array), or into an array a write writes, from an
-- offset plus the block's first slot (a node without gaps).
data Export
  = ToScratch Int MPrimArr (Maybe MPrimArr)
  | ToArray Int MPrimArr W
  | -- | (a nested walk's, "Unison.Runtime.Loop.Nest") a node of the child
    -- space: every child slot under the call's parents, one after
    -- another, into a pinned array; and whether each is a value (a word
    -- a slot, 0 for a gap), if the node has gaps
    ToChild Int MPrimArr (Maybe MPrimArr)
  | -- | where the call leaves the number of child slots it stored (the
    -- first word of a pinned array)
    ToChildCount MPrimArr
  | -- | a node reduced in reduce's order, by a plan of two values (with
    -- its captured values) from a starting value that also stands in the
    -- gaps: each whole round of 128 slots of a block (sixteen vectors
    -- combined in their tree, then into the eight accumulators) is done
    -- in registers, the accumulators kept in a pinned array of 8 between
    -- calls; the slots after the block's last whole round are stored
    -- (the starting value in the gaps) into a pinned array, at their
    -- slots, for the reduction's end (plan.c's reduce_finish)
    ToRounds Int PlanInfo [W] W MPrimArr MPrimArr

-- | Which copy of a walk's nodes IR is being made: for a vector of eight
-- slots, for one slot, or for vector u of a round of sixteen.
data Md = MV | MS | MR Int
  deriving (Eq)

-- | A walk's loop, bound to a run's arrays and numbers (and where the
-- numbers came from).
data Fused = Fused (FunPtr ()) [MPrimArr] (ForeignPtr Word64) [W]

-- | The loop, its arrays, and the sources of its table.
fusedParts :: Fused -> (FunPtr (), [MPrimArr], [W])
fusedParts (Fused f as _ ss) = (f, as, ss)

-- | A loop bound to arrays and a table.
bindFused :: FunPtr () -> [MPrimArr] -> [Word64] -> IO Fused
bindFused f arrays table = do
  tbl <- mallocForeignPtrArray (max 1 (length table))
  withForeignPtr tbl \p -> pokeArray p table
  pure (Fused f arrays tbl [])

maxArrays :: Int
maxArrays = 6

-- | The fused loop of a walk's nodes and exports, if the JIT has it
-- (asking for it on first sight of the shape).
fuse :: [Desc] -> [Export] -> IO (Maybe Fused)
fuse descs exports
  | not (all planOk descs) || or [not (piFusable p) | ToRounds _ p _ _ _ _ <- exports] = pure Nothing
  | length arrays > maxArrays = pure Nothing
  | or [True | ToChild {} <- exports] || or [True | ToChildCount {} <- exports] = pure Nothing
  | otherwise =
      fusedLoop shapeKey ir >>= \case
        Nothing -> pure Nothing
        Just f -> do
          tbl <- mallocForeignPtrArray (max 1 (length table))
          withForeignPtr tbl \p -> pokeArray p (map wVal table)
          pure (Just (Fused f arrays tbl table))
  where
    -- whether each node can have gaps
    gaps = foldl (\hs d -> hs ++ [gappy hs d]) [] descs
    gappy hs = \case
      DIota -> False
      DSlice {} -> False
      DGather _ _ x -> hs !! x
      DPlan _ _ xs -> any (hs !!) xs
      DFilter {} -> True
      DSpread Nothing _ -> True
      DSpread (Just _) x -> hs !! x
      DAlias x ms -> any (hs !!) (x : ms)
      DFilterOf {} -> True
      DOrElse a b -> hs !! a && hs !! b
      DTagged {} -> True
      _ -> False
    planOk = \case
      DPlan p _ _ -> piFusable p
      DFilter p _ _ -> piFusable p
      DFilterOf p _ _ _ -> piFusable p
      DExpand {} -> False
      DChildIota -> False
      DBroadcast {} -> False
      DSegSlice {} -> False
      DReduceLeaf {} -> False
      DFoldLeaf {} -> False
      DSegScan {} -> False
      _ -> True
    -- the user's arrays: the loop's arguments
    arrays =
      nubBy
        P.sameMPrimArr
        ([a | DSlice a _ <- descs] ++ [a | DGather a _ _ <- descs] ++ [a | ToArray _ a _ <- exports])
    argOf a = fromMaybe 0 (lookup True [(P.sameMPrimArr a b, i) | (i, b) <- zip [0 :: Int ..] arrays])
    -- the table: each node's numbers, then each export's
    (slots, table) = layout
    layout =
      let nodeWords = \case
            DIota -> []
            DSlice _ c -> [c]
            DGather _ size _ -> [size]
            DPlan p caps _ -> caps ++ map konst (piNums p)
            DFilter p caps _ -> caps ++ map konst (piNums p)
            DFilterOf p caps _ _ -> caps ++ map konst (piNums p)
            DSpread v _ -> [fromMaybe (konst 0) v]
            _ -> []
          konst w = W w (SConst w)
          perNode = map nodeWords descs
          perExport = map exportWords (zip [0 ..] exports)
          exportWords (j, e) = case e of
            ToScratch _ v m -> [W (addr v) (SScratch j False), maybe (konst 0) (\a -> W (addr a) (SScratch j True)) m]
            ToArray _ _ off -> [off]
            -- (the accumulators stand where a scratch's mask would)
            ToRounds _ p caps z acc v -> caps ++ map konst (piNums p) ++ [z, W (addr acc) (SScratch j True), W (addr v) (SScratch j False)]
            _ -> []
          addr (MPrimArr a) = fromIntegral (ptrToWordPtr (mutableByteArrayContents a))
          starts = scanl (+) 0 (map length (perNode ++ perExport))
       in (starts, concat (perNode ++ perExport))
    nodeSlot i = slots !! i
    exportSlot j = slots !! (length descs + j)
    -- what the IR depends on
    -- (1000: a walk's key, apart from the keys of the builtins' loops)
    shapeKey =
      [1000, fromIntegral (length descs), fromIntegral (length arrays)]
        -- (which nodes have gaps follows from these)
        ++ concat (zipWith descKey [0 ..] descs)
        ++ concatMap exportKey exports
    descKey (_ :: Int) = \case
      DIota -> [1]
      DSlice a _ -> [2, fromIntegral (argOf a)]
      DGather a _ x -> [3, fromIntegral (argOf a), fromIntegral x]
      DPlan p caps xs -> [4, fromIntegral (length caps), fromIntegral (length xs)] ++ map fromIntegral xs ++ planKey p
      DFilter p caps x -> [5, fromIntegral (length caps), fromIntegral x] ++ planKey p
      DSpread v x -> [6, maybe 0 (const 1) v, fromIntegral x]
      DAlias x ms -> [13, fromIntegral x, fromIntegral (length ms)] ++ map fromIntegral ms
      DFilterOf p caps xs x -> [14, fromIntegral (length caps), fromIntegral (length xs)] ++ map fromIntegral xs ++ [fromIntegral x] ++ planKey p
      DOrElse a b -> [15, fromIntegral a, fromIntegral b]
      DTagged tg k x -> [16, fromIntegral tg, fromIntegral k, fromIntegral x]
      _ -> []
    planKey p = [piId p]
    exportKey = \case
      ToScratch n _ m -> [1, fromIntegral n, maybe 0 (const 1) m]
      ToArray n a _ -> [2, fromIntegral n, fromIntegral (argOf a)]
      ToRounds n p caps _ _ _ -> [3, fromIntegral n, fromIntegral (length caps)] ++ planKey p
      _ -> []
    ir sym = T.pack (unlines (declarations ++ planFns ++ mainFn))
      where
        planDecls = [fst (planIR (piPlan p) "x") | p <- plans ++ [p | (_, _, p, _) <- rounds]]
        -- the reductions done in rounds: the export's index, its node,
        -- plan and captured values
        rounds = [(j, n, p, caps) | (j, ToRounds n p caps _ _ _) <- zip [0 :: Int ..] exports]
        rname j x = "re" ++ show j ++ "_" ++ x
        rfn j = sym ++ "_e" ++ show j
        -- f a b on vectors by export j's plan: the value %<name>
        rcomb j ncaps name a b =
          let rty = "{ <8 x i64>, i1 }"
              vs = case [p | (j', _, p, _) <- rounds, j' == j] of
                p : _ -> planFit (piPlan p) "zeroinitializer" (["%" ++ rname j ("cv" ++ show c) | c <- [0 .. ncaps - 1]] ++ [a, b])
                [] -> []
           in [ "  %" ++ name ++ "_r = call " ++ rty ++ " @" ++ rfn j ++ "_vbody(" ++ intercalate ", " ["<8 x i64> " ++ v | v <- vs] ++ ", ptr %" ++ rname j "kc" ++ ")",
                "  %" ++ name ++ "_f = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 1",
                "  br i1 %" ++ name ++ "_f, label %fail, label %" ++ name ++ "_ok",
                name ++ "_ok:",
                "  %" ++ name ++ " = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 0"
              ]
        -- a round's sixteen values in their tree (each level pairs
        -- neighbours, the earlier on the left), then into the
        -- accumulators: after vector u, the pairs it completes, so that
        -- few values wait at once (all sixteen first ran out of registers)
        rtreeAfter u (j, _, _, caps) =
          let ncaps = length caps
              item (l :: Int) (k :: Int)
                | l == 0 = "%r" ++ show k ++ "xe" ++ show j ++ "_x"
                | otherwise = "%" ++ tn (l - 1) k
              tn l k = rname j ("t" ++ show l ++ "_" ++ show k)
              done = [l | l <- [0 .. 3 :: Int], (u + 1) `mod` (2 ^ (l + 1)) == (0 :: Int)]
           in concat [rcomb j ncaps (tn l k) (item l (2 * k)) (item l (2 * k + 1)) | l <- done, let k = u `div` (2 ^ (l + 1))]
                ++ (if u == 15 then rcomb j ncaps (rname j "accn") ("%" ++ rname j "acc") ("%" ++ tn 3 0) else [])
        rsetup (j, _, p, caps) =
          let ncaps = length caps
              word o r = ["  %" ++ r ++ "p = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + o), "  %" ++ r ++ " = load i64, ptr %" ++ r ++ "p"]
              splat x r = ["  %" ++ r ++ "i = insertelement <8 x i64> poison, i64 %" ++ x ++ ", i64 0", "  %" ++ r ++ " = shufflevector <8 x i64> %" ++ r ++ "i, <8 x i64> poison, <8 x i32> zeroinitializer"]
              nk = length (piNums p)
           in concat [word c (rname j ("c" ++ show c)) ++ splat (rname j ("c" ++ show c)) (rname j ("cv" ++ show c)) | c <- [0 .. ncaps - 1]]
                ++ ["  %" ++ rname j "kc" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + ncaps)]
                ++ word (ncaps + nk) (rname j "z")
                ++ splat (rname j "z") (rname j "zv")
                ++ [ "  %" ++ rname j "ap" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + ncaps + nk + 1),
                     "  %" ++ rname j "ab" ++ " = load ptr, ptr %" ++ rname j "ap",
                     "  %" ++ rname j "ad" ++ " = getelementptr i8, ptr %" ++ rname j "ab" ++ ", i64 8",
                     "  %" ++ rname j "acc0" ++ " = load <8 x i64>, ptr %" ++ rname j "ad" ++ ", align 8",
                     "  %" ++ rname j "sp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + ncaps + nk + 2),
                     "  %" ++ rname j "sb" ++ " = load ptr, ptr %" ++ rname j "sp",
                     "  %" ++ rname j "sd" ++ " = getelementptr i8, ptr %" ++ rname j "sb" ++ ", i64 8"
                   ]
        roundLoop
          | null rounds = ["  br label %vloop"]
          | otherwise =
              concatMap rsetup rounds
                ++ [ "  br label %rloop",
                     "rloop:",
                     "  %ri = phi i64 [ 0, %entry ], [ %ri1, %rlast ]"
                   ]
                ++ ["  %" ++ rname j "acc" ++ " = phi <8 x i64> [ %" ++ rname j "acc0" ++ ", %entry ], [ %" ++ rname j "accn" ++ ", %rlast ]" | (j, _, _, _) <- rounds]
                ++ [ "  %rleft = sub i64 %m, %ri",
                     "  %rgo = icmp sge i64 %rleft, 128",
                     "  br i1 %rgo, label %rbody, label %rdone",
                     "rbody:"
                   ]
                ++ concat
                  [ [ "  %r" ++ su ++ "i = add i64 %ri, " ++ show (8 * u),
                      "  %r" ++ su ++ "vs = add i64 %base, %r" ++ su ++ "i",
                      "  %r" ++ su ++ "vsi = insertelement <8 x i64> poison, i64 %r" ++ su ++ "vs, i64 0",
                      "  %r" ++ su ++ "vss = shufflevector <8 x i64> %r" ++ su ++ "vsi, <8 x i64> poison, <8 x i32> zeroinitializer",
                      "  %r" ++ su ++ "vlane = add <8 x i64> %r" ++ su ++ "vss, <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>"
                    ]
                      ++ concat (zipWith (nodeIR (MR u)) [0 ..] descs)
                      ++ concat (zipWith (exportIR (MR u)) [0 ..] exports)
                      ++ concatMap (rtreeAfter u) rounds
                  | u <- [0 .. 15 :: Int],
                    let su = show u
                  ]
                ++ [ "  br label %rlast",
                     "rlast:",
                     "  %ri1 = add i64 %ri, 128",
                     "  br label %rloop",
                     "rdone:"
                   ]
                ++ ["  store <8 x i64> %" ++ rname j "acc" ++ ", ptr %" ++ rname j "ad" ++ ", align 8" | (j, _, _, _) <- rounds]
                ++ ["  br label %vloop"]
        (vfrom, vpred) = if null rounds then ("0", "%entry") else ("%ri", "%rdone")
        declarations =
          nubStr
            ( concat planDecls
                ++ [ "declare <8 x i64> @llvm.masked.gather.v8i64.v8p0(<8 x ptr>, i32, <8 x i1>, <8 x i64>)",
                     "declare i1 @llvm.vector.reduce.or.v8i1(<8 x i1>)"
                   ]
            )
        plans = [p | DPlan p _ _ <- descs] ++ [p | DFilter p _ _ <- descs] ++ [p | DFilterOf p _ _ _ <- descs]
        planFns = concat [snd (planIR (piPlan p) (fnName i)) | (i, p) <- planNodes] ++ concat [snd (planIR (piPlan p) (rfn j)) | (j, _, p, _) <- rounds]
        planNodes = [(i, p) | (i, d) <- zip [0 ..] descs, Just p <- [planOf d]]
        planOf = \case
          DPlan p _ _ -> Just p
          DFilter p _ _ -> Just p
          DFilterOf p _ _ _ -> Just p
          _ -> Nothing
        fnName i = sym ++ "_p" ++ show (i :: Int)
        mainFn =
          [ "define i64 @" ++ sym ++ "(" ++ intercalate ", " ["ptr %a" ++ show j | j <- [0 .. maxArrays - 1]] ++ ", ptr noalias readonly %k, i64 %base, i64 %m) {",
            "entry:"
          ]
            ++ ["  %d" ++ show j ++ " = getelementptr i8, ptr %a" ++ show j ++ ", i64 8" | j <- [0 .. maxArrays - 1]]
            ++ ["  %nv = and i64 %m, -8"]
            ++ roundLoop
            ++ [ "vloop:",
                 "  %i = phi i64 [ " ++ vfrom ++ ", " ++ vpred ++ " ], [ %i8, %vnext ]",
                 "  %vend = icmp sge i64 %i, %nv",
                 "  br i1 %vend, label %stail, label %vbody",
                 "vbody:",
                 "  %vs = add i64 %base, %i",
                 "  %vsi = insertelement <8 x i64> poison, i64 %vs, i64 0",
                 "  %vss = shufflevector <8 x i64> %vsi, <8 x i64> poison, <8 x i32> zeroinitializer",
                 "  %vlane = add <8 x i64> %vss, <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>"
               ]
            ++ concat (zipWith (nodeIR MV) [0 ..] descs)
            ++ concat (zipWith (exportIR MV) [0 ..] exports)
            ++ [ "  br label %vnext",
                 "vnext:",
                 "  %i8 = add i64 %i, 8",
                 "  br label %vloop",
                 "stail:",
                 "  %si = phi i64 [ %i, %vloop ], [ %si1, %snext ]",
                 "  %send = icmp sge i64 %si, %m",
                 "  br i1 %send, label %done, label %sbody",
                 "sbody:",
                 "  %ss = add i64 %base, %si"
               ]
            ++ concat (zipWith (nodeIR MS) [0 ..] descs)
            ++ concat (zipWith (exportIR MS) [0 ..] exports)
            ++ [ "  br label %snext",
                 "snext:",
                 "  %si1 = add i64 %si, 1",
                 "  br label %stail",
                 "fail:",
                 "  ret i64 1",
                 "done:",
                 "  ret i64 0",
                 "}"
               ]
        -- the value (%<p>n<i>) and mask (%<p>m<i>) of node i, eight lanes
        -- (vector) or one
        modeP = \case
          MV -> "v"
          MS -> "s"
          MR u -> "r" ++ show u ++ "x"
        nodeIR md i d =
          let vec = md /= MS
              p = modeP md
              ty = if vec then "<8 x i64>" else "i64"
              mty = if vec then "<8 x i1>" else "i1"
              val j = "%" ++ p ++ "n" ++ show j
              msk j = "%" ++ p ++ "m" ++ show j
              me = val i
              mm = msk i
              nm x = p ++ "n" ++ show i ++ "_" ++ x
              t x = "%" ++ nm x
              slot o = "%" ++ nm ("k" ++ show o)
              loadK o =
                [ "  " ++ t ("kp" ++ show o) ++ " = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + o),
                  "  " ++ slot o ++ " = load i64, ptr " ++ t ("kp" ++ show o)
                ]
              splat x r =
                if vec
                  then
                    [ "  " ++ r ++ "i = insertelement <8 x i64> poison, i64 " ++ x ++ ", i64 0",
                      "  " ++ r ++ " = shufflevector <8 x i64> " ++ r ++ "i, <8 x i64> poison, <8 x i32> zeroinitializer"
                    ]
                  else ["  " ++ r ++ " = add i64 " ++ x ++ ", 0"]
              slotIdx = case md of
                MV -> "%vs"
                MS -> "%ss"
                MR u -> "%r" ++ show u ++ "vs"
              lanes = case md of
                MV -> "%vlane"
                MS -> "%ss"
                MR u -> "%r" ++ show u ++ "vlane"
              -- the mask of a node of children, when any has gaps
              andMasks cs = case [msk c | c <- cs, gaps !! c] of
                [] -> []
                [x] -> ["  " ++ mm ++ " = and " ++ mty ++ " " ++ x ++ ", " ++ x]
                (x : rest) -> snd (foldl (\(prev, ls) (k, y) -> let r = if k == length rest then mm else t ("ma" ++ show k) in (r, ls ++ ["  " ++ r ++ " = and " ++ mty ++ " " ++ prev ++ ", " ++ y])) (x, []) (zip [1 ..] rest))
              callPlan p caps args =
                let capVals = [slot c | c <- [0 .. length caps - 1]]
                    capVs = if vec then [t ("cv" ++ show c) | c <- [0 .. length caps - 1]] else capVals
                    vs = planFit (piPlan p) (if vec then "zeroinitializer" else "0") (capVs ++ args)
                    rty = "{ " ++ ty ++ ", i1 }"
                 in concatMap loadK [0 .. length caps - 1]
                      ++ (if vec then concat [splat (slot c) (t ("cv" ++ show c)) | c <- [0 .. length caps - 1]] else [])
                      ++ [ "  " ++ t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + length caps),
                           "  " ++ t "r" ++ " = call " ++ rty ++ " @" ++ fnName i ++ (if vec then "_vbody(" else "_body(") ++ intercalate ", " [ty ++ " " ++ v | v <- vs] ++ ", ptr " ++ t "kp" ++ ")",
                           "  " ++ t "f" ++ " = extractvalue " ++ rty ++ " " ++ t "r" ++ ", 1",
                           "  br i1 " ++ t "f" ++ ", label %fail, label %" ++ nm "ok",
                           nm "ok" ++ ":",
                           "  " ++ t "v" ++ " = extractvalue " ++ rty ++ " " ++ t "r" ++ ", 0"
                         ]
           in case d of
                DIota -> ["  " ++ me ++ " = add " ++ ty ++ " " ++ lanes ++ ", " ++ (if vec then "zeroinitializer" else "0")]
                DSlice a _ ->
                  loadK 0
                    ++ [ "  " ++ t "ix" ++ " = add i64 " ++ slot 0 ++ ", " ++ slotIdx,
                         "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix",
                         "  " ++ me ++ " = load " ++ ty ++ ", ptr " ++ t "p" ++ ", align 8"
                       ]
                DGather a _ x ->
                  loadK 0
                    ++ splat (slot 0) (t "size")
                    ++ ["  " ++ t "ok" ++ " = icmp ult " ++ ty ++ " " ++ val x ++ ", " ++ t "size"]
                    ++ ( if gaps !! x
                           then
                             [ "  " ++ t "live" ++ " = and " ++ mty ++ " " ++ msk x ++ ", " ++ msk x,
                               "  " ++ t "bad0" ++ " = xor " ++ mty ++ " " ++ t "ok" ++ ", " ++ (if vec then "splat (i1 true)" else "true"),
                               "  " ++ t "bad" ++ " = and " ++ mty ++ " " ++ t "bad0" ++ ", " ++ t "live"
                             ]
                           else
                             [ "  " ++ t "live" ++ " = or " ++ mty ++ " " ++ (if vec then "splat (i1 true)" else "true") ++ ", " ++ (if vec then "zeroinitializer" else "false"),
                               "  " ++ t "bad" ++ " = xor " ++ mty ++ " " ++ t "ok" ++ ", " ++ (if vec then "splat (i1 true)" else "true")
                             ]
                       )
                    ++ ( if vec
                           then
                             [ "  " ++ t "anybad" ++ " = call i1 @llvm.vector.reduce.or.v8i1(<8 x i1> " ++ t "bad" ++ ")",
                               "  br i1 " ++ t "anybad" ++ ", label %fail, label %" ++ nm "g",
                               nm "g" ++ ":",
                               "  " ++ t "ptrs" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", <8 x i64> " ++ val x,
                               "  " ++ me ++ " = call <8 x i64> @llvm.masked.gather.v8i64.v8p0(<8 x ptr> " ++ t "ptrs" ++ ", i32 8, <8 x i1> " ++ t "live" ++ ", <8 x i64> zeroinitializer)"
                             ]
                           else
                             [ "  br i1 " ++ t "bad" ++ ", label %fail, label %" ++ nm "g",
                               nm "g" ++ ":",
                               "  br i1 " ++ t "live" ++ ", label %" ++ nm "ld" ++ ", label %" ++ nm "j",
                               nm "ld" ++ ":",
                               "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ val x,
                               "  " ++ t "lv" ++ " = load i64, ptr " ++ t "p" ++ ", align 8",
                               "  br label %" ++ nm "j",
                               nm "j" ++ ":",
                               "  " ++ me ++ " = phi i64 [ " ++ t "lv" ++ ", %" ++ nm "ld" ++ " ], [ 0, %" ++ nm "g" ++ " ]"
                             ]
                       )
                    ++ (if gaps !! i then ["  " ++ mm ++ " = and " ++ mty ++ " " ++ msk x ++ ", " ++ msk x] else [])
                DPlan p caps xs ->
                  callPlan p caps (map val xs)
                    ++ ["  " ++ me ++ " = add " ++ ty ++ " " ++ t "v" ++ ", " ++ (if vec then "zeroinitializer" else "0")]
                    ++ andMasks xs
                DFilter p caps x ->
                  callPlan p caps [val x]
                    ++ [ "  " ++ t "b" ++ " = trunc " ++ ty ++ " " ++ t "v" ++ " to " ++ mty,
                         "  " ++ me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ (if vec then "zeroinitializer" else "0")
                       ]
                    ++ ["  " ++ mm ++ " = and " ++ mty ++ " " ++ t "b" ++ ", " ++ (if gaps !! x then msk x else if vec then "splat (i1 true)" else "true")]
                DSpread Nothing _ ->
                  [ "  " ++ me ++ " = add " ++ ty ++ " " ++ (if vec then "zeroinitializer" else "0") ++ ", " ++ (if vec then "zeroinitializer" else "0"),
                    "  " ++ mm ++ " = and " ++ mty ++ " " ++ (if vec then "zeroinitializer" else "false") ++ ", " ++ (if vec then "zeroinitializer" else "false")
                  ]
                DSpread (Just _) x ->
                  loadK 0
                    ++ splat (slot 0) me
                    ++ (if gaps !! i then ["  " ++ mm ++ " = and " ++ mty ++ " " ++ msk x ++ ", " ++ msk x] else [])
                DAlias x ms ->
                  ["  " ++ me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ (if vec then "zeroinitializer" else "0")]
                    ++ andMasks (x : ms)
                DFilterOf p caps xs x ->
                  callPlan p caps (map val xs)
                    ++ [ "  " ++ t "b" ++ " = trunc " ++ ty ++ " " ++ t "v" ++ " to " ++ mty,
                         "  " ++ me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ (if vec then "zeroinitializer" else "0")
                       ]
                    ++ case [msk c | c <- xs, gaps !! c] of
                      [] -> ["  " ++ mm ++ " = and " ++ mty ++ " " ++ t "b" ++ ", " ++ t "b"]
                      cs ->
                        snd (foldl (\(prev, ls) (n', y) -> let r = if n' == length cs then mm else t ("fa" ++ show n') in (r, ls ++ ["  " ++ r ++ " = and " ++ mty ++ " " ++ prev ++ ", " ++ y])) (t "b", []) (zip [1 :: Int ..] cs))
                DOrElse a b
                  | gaps !! a ->
                      ["  " ++ me ++ " = select " ++ mty ++ " " ++ msk a ++ ", " ++ ty ++ " " ++ val a ++ ", " ++ ty ++ " " ++ val b]
                        ++ ["  " ++ mm ++ " = or " ++ mty ++ " " ++ msk a ++ ", " ++ msk b | gaps !! i]
                  | otherwise -> ["  " ++ me ++ " = add " ++ ty ++ " " ++ val a ++ ", " ++ (if vec then "zeroinitializer" else "0")]
                DTagged tg k x ->
                  [ "  " ++ me ++ " = add " ++ ty ++ " " ++ val x ++ ", " ++ (if vec then "zeroinitializer" else "0"),
                    "  " ++ t "eq" ++ " = icmp eq " ++ ty ++ " " ++ val tg ++ ", " ++ (if vec then "splat (i64 " ++ show k ++ ")" else show k),
                    "  " ++ mm ++ " = and " ++ mty ++ " " ++ t "eq" ++ ", " ++ (if gaps !! tg then msk tg else t "eq")
                  ]
                _ -> []
        exportIR md j e =
          let vec = md /= MS
              p = modeP md
              ty = if vec then "<8 x i64>" else "i64"
              mty = if vec then "<8 x i1>" else "i1"
              idx = case md of
                MV -> "%i"
                MS -> "%si"
                MR u -> "%r" ++ show u ++ "i"
              t x = "%" ++ p ++ "e" ++ show j ++ "_" ++ x
              val n = "%" ++ p ++ "n" ++ show n
              msk n = "%" ++ p ++ "m" ++ show n
           in case e of
                ToScratch n _ m ->
                  [ "  " ++ t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j),
                    "  " ++ t "base" ++ " = load ptr, ptr " ++ t "kp",
                    "  " ++ t "d" ++ " = getelementptr i8, ptr " ++ t "base" ++ ", i64 8",
                    "  " ++ t "p" ++ " = getelementptr i64, ptr " ++ t "d" ++ ", i64 " ++ idx
                  ]
                    ++ storeV vec ty (val n) (t "p") (t "h")
                    ++ case m of
                      Nothing -> []
                      Just _
                        | vec ->
                            [ "  " ++ t "mkp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + 1),
                              "  " ++ t "mbase" ++ " = load ptr, ptr " ++ t "mkp",
                              "  " ++ t "md" ++ " = getelementptr i8, ptr " ++ t "mbase" ++ ", i64 8",
                              "  " ++ t "byte" ++ " = bitcast <8 x i1> " ++ msk n ++ " to i8",
                              "  " ++ t "bi" ++ " = lshr i64 " ++ idx ++ ", 3",
                              "  " ++ t "bp" ++ " = getelementptr i8, ptr " ++ t "md" ++ ", i64 " ++ t "bi",
                              "  store i8 " ++ t "byte" ++ ", ptr " ++ t "bp"
                            ]
                        | otherwise ->
                            [ "  " ++ t "mkp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + 1),
                              "  " ++ t "mbase" ++ " = load ptr, ptr " ++ t "mkp",
                              "  " ++ t "md" ++ " = getelementptr i8, ptr " ++ t "mbase" ++ ", i64 8",
                              "  " ++ t "wi" ++ " = lshr i64 %si, 6",
                              "  " ++ t "bit" ++ " = and i64 %si, 63",
                              "  " ++ t "wp" ++ " = getelementptr i64, ptr " ++ t "md" ++ ", i64 " ++ t "wi",
                              "  " ++ t "old" ++ " = load i64, ptr " ++ t "wp",
                              "  " ++ t "one" ++ " = shl i64 1, " ++ t "bit",
                              "  " ++ t "inv" ++ " = xor i64 " ++ t "one" ++ ", -1",
                              "  " ++ t "cl" ++ " = and i64 " ++ t "old" ++ ", " ++ t "inv",
                              "  " ++ t "mb" ++ " = zext i1 " ++ msk n ++ " to i64",
                              "  " ++ t "sh" ++ " = shl i64 " ++ t "mb" ++ ", " ++ t "bit",
                              "  " ++ t "new" ++ " = or i64 " ++ t "cl" ++ ", " ++ t "sh",
                              "  store i64 " ++ t "new" ++ ", ptr " ++ t "wp"
                            ]
                ToArray n a _ ->
                  [ "  " ++ t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j),
                    "  " ++ t "off" ++ " = load i64, ptr " ++ t "kp",
                    "  " ++ t "o1" ++ " = add i64 " ++ t "off" ++ ", %base",
                    "  " ++ t "o2" ++ " = add i64 " ++ t "o1" ++ ", " ++ idx,
                    "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "o2"
                  ]
                    ++ storeV vec ty (val n) (t "p") (t "h")
                -- the value with the starting value in its gaps: one of a
                -- round's sixteen, or stored for the reduction's end
                ToRounds n _ _ _ _ _ ->
                  let z = "%" ++ rname j (if vec then "zv" else "z")
                   in [ if gaps !! n
                          then "  " ++ t "x" ++ " = select " ++ mty ++ " " ++ msk n ++ ", " ++ ty ++ " " ++ val n ++ ", " ++ ty ++ " " ++ z
                          else "  " ++ t "x" ++ " = add " ++ ty ++ " " ++ val n ++ ", " ++ (if vec then "zeroinitializer" else "0")
                      ]
                        ++ case md of
                          MR _ -> []
                          _ -> ["  " ++ t "p" ++ " = getelementptr i64, ptr %" ++ rname j "sd" ++ ", i64 " ++ idx] ++ storeV vec ty (t "x") (t "p") (t "h")
                _ -> []
    nubStr = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- | Stores a value: on arm64 eight lanes as four stores of two, in order,
-- which the backend pairs (as Lambda's loops do: one store of eight came
-- out a third slower).
storeV :: Bool -> String -> String -> String -> String -> [String]
storeV vec ty v p h
  | vec && arch == "aarch64" =
      concat
        [ [ "  " ++ h ++ show j ++ " = shufflevector <8 x i64> " ++ v ++ ", <8 x i64> poison, <2 x i32> <i32 " ++ show (2 * j) ++ ", i32 " ++ show (2 * j + 1) ++ ">",
            "  " ++ h ++ "q" ++ show j ++ " = getelementptr i64, ptr " ++ p ++ ", i64 " ++ show (2 * j),
            "  store <2 x i64> " ++ h ++ show j ++ ", ptr " ++ h ++ "q" ++ show j ++ ", align 8"
          ]
        | j <- [0 .. 3 :: Int]
        ]
  | otherwise = ["  store " ++ ty ++ " " ++ v ++ ", ptr " ++ p ++ ", align 8"]

-- | Runs a fused walk's loop over the block from base, m slots; False if
-- a step would fail (then nothing it stored counts).
runFused :: Fused -> Int -> Int -> IO Bool
runFused (Fused f arrs tbl _) base m =
  withForeignPtr tbl \k ->
    case take maxArrays (arrs ++ repeat dummy) of
      [MPrimArr (MutableByteArray a0), MPrimArr (MutableByteArray a1), MPrimArr (MutableByteArray a2), MPrimArr (MutableByteArray a3), MPrimArr (MutableByteArray a4), MPrimArr (MutableByteArray a5)] ->
        (== 0) <$> callWalk (castFunPtr f) a0 a1 a2 a3 a4 a5 k (fromIntegral base) (fromIntegral m)
      _ -> pure False

-- | An array for the loop's arguments a walk doesn't use.
dummy :: MPrimArr
dummy = unsafePerformIO (P.new P.Nats 0)
{-# NOINLINE dummy #-}

type Arr = MutableByteArray# RealWorld

type WalkLoop = Arr -> Arr -> Arr -> Arr -> Arr -> Arr -> Ptr Word64 -> Int64 -> Int64 -> IO Int64

foreign import ccall unsafe "dynamic" callWalk :: FunPtr WalkLoop -> WalkLoop

-- * Fused folds

-- | A fold's loop over a block (L4): each live slot through the plan's
-- one-element function, from the accumulator, in order; with outs, each
-- slot's accumulator (scanLeft). The plan's arguments are its captured
-- values, the accumulator, then the element's fields (one or two).
data FoldLoop = FoldLoop (FunPtr ()) (ForeignPtr Word64)

-- | The fused loop of a fold by the plan (with these captured values), if
-- the JIT has it.
foldLoop :: Plan -> [Word64] -> Int -> IO (Maybe FoldLoop)
foldLoop p caps nx
  | not (fusable p) = pure Nothing
  | otherwise = do
      let (np, ws) = numbered p
          ncaps = length caps
          key = [900, fromIntegral ncaps, fromIntegral nx] ++ encode np
          ir sym =
            let (ds, fs) = planIR np (sym ++ "_p")
                capLoads = concat [["  %c" ++ show j ++ "p = getelementptr i64, ptr %k, i64 " ++ show j, "  %c" ++ show j ++ " = load i64, ptr %c" ++ show j ++ "p"] | j <- [0 .. ncaps - 1]]
                -- a Float accumulator is carried as a double (the plan takes
                -- and gives words)
                fl = planFloat np
                ty = if fl then "double" else "i64"
                args = ["%c" ++ show j | j <- [0 .. ncaps - 1]] ++ [if fl then "%ai" else "%a"] ++ ["%x1", "%x2"]
                callArgs = planFit np "0" (take (ncaps + 1 + nx) args)
             in T.pack . unlines $
                  ds
                    ++ fs
                    ++ [ "define i64 @" ++ sym ++ "(ptr %accp, ptr %s1, i64 %o1, ptr %s2, i64 %o2, ptr %mask, i64 %hasmask, i64 %n, ptr noalias readonly %k, i64 %hasouts, ptr %outs) {",
                         "entry:"
                       ]
                    ++ capLoads
                    ++ [ "  %kc = getelementptr i64, ptr %k, i64 " ++ show ncaps,
                         "  %d1 = getelementptr i8, ptr %s1, i64 8",
                         "  %d2 = getelementptr i8, ptr %s2, i64 8",
                         "  %dm = getelementptr i8, ptr %mask, i64 8",
                         "  %do = getelementptr i8, ptr %outs, i64 8",
                         "  %a0 = load " ++ ty ++ ", ptr %accp",
                         "  br label %loop",
                         "loop:",
                         "  %i = phi i64 [ 0, %entry ], [ %i1, %next ]",
                         "  %a = phi " ++ ty ++ " [ %a0, %entry ], [ %a2, %next ]",
                         "  %end = icmp sge i64 %i, %n",
                         "  br i1 %end, label %done, label %body",
                         "body:",
                         "  %nomask = icmp eq i64 %hasmask, 0",
                         "  br i1 %nomask, label %step, label %chk",
                         "chk:",
                         "  %wi = lshr i64 %i, 6",
                         "  %wp = getelementptr i64, ptr %dm, i64 %wi",
                         "  %w = load i64, ptr %wp",
                         "  %bi = and i64 %i, 63",
                         "  %bit0 = lshr i64 %w, %bi",
                         "  %bit = and i64 %bit0, 1",
                         "  %isl = icmp ne i64 %bit, 0",
                         "  br i1 %isl, label %step, label %next",
                         "step:",
                         "  %i1x = add i64 %i, %o1",
                         "  %p1 = getelementptr i64, ptr %d1, i64 %i1x",
                         "  %x1 = load i64, ptr %p1",
                         "  %i2x = add i64 %i, %o2",
                         "  %p2 = getelementptr i64, ptr %d2, i64 %i2x",
                         "  %x2 = load i64, ptr %p2"
                       ]
                    ++ ["  %ai = bitcast double %a to i64" | fl]
                    ++ [ "  %r = call { i64, i1 } @" ++ sym ++ "_p_body(" ++ intercalate ", " ["i64 " ++ v | v <- callArgs] ++ ", ptr %kc)",
                         "  %f = extractvalue { i64, i1 } %r, 1",
                         "  br i1 %f, label %fail, label %ok",
                         "ok:",
                         "  %v = extractvalue { i64, i1 } %r, 0",
                         "  %vt = bitcast i64 %v to " ++ ty,
                         "  %wantout = icmp ne i64 %hasouts, 0",
                         "  br i1 %wantout, label %store, label %next",
                         "store:",
                         "  %op = getelementptr i64, ptr %do, i64 %i",
                         "  store i64 %v, ptr %op",
                         "  br label %next",
                         "next:",
                         "  %a2 = phi " ++ ty ++ " [ %a, %chk ], [ %vt, %ok ], [ %vt, %store ]",
                         "  %i1 = add i64 %i, 1",
                         "  br label %loop",
                         "fail:",
                         "  ret i64 1",
                         "done:",
                         "  store " ++ ty ++ " %a, ptr %accp",
                         "  ret i64 0",
                         "}"
                       ]
      fusedLoop key ir >>= \case
        Nothing -> pure Nothing
        Just f -> do
          tbl <- mallocForeignPtrArray (max 1 (ncaps + length ws))
          withForeignPtr tbl \q -> pokeArray q (caps ++ ws)
          pure (Just (FoldLoop f tbl))

-- | Runs a fused fold over a block: the accumulator in and out at acc;
-- the fields' arrays and offsets; the mask (or none); outs for scanLeft.
-- False if a step would fail.
runFoldLoop :: FoldLoop -> Ptr Word64 -> (MPrimArr, Int) -> (MPrimArr, Int) -> Maybe MPrimArr -> Int -> Maybe MPrimArr -> IO Bool
runFoldLoop (FoldLoop f tbl) acc (MPrimArr (MutableByteArray a1), o1) (MPrimArr (MutableByteArray a2), o2) mask n outs =
  withForeignPtr tbl \k -> case (fromMaybe dummy mask, fromMaybe dummy outs) of
    (MPrimArr (MutableByteArray mm), MPrimArr (MutableByteArray oo)) ->
      (== 0)
        <$> callFold (castFunPtr f) acc a1 (fromIntegral o1) a2 (fromIntegral o2) mm (maybe 0 (const 1) mask) (fromIntegral n) k (maybe 0 (const 1) outs) oo

type FoldFn = Ptr Word64 -> Arr -> Int64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> Ptr Word64 -> Int64 -> Arr -> IO Int64

foreign import ccall unsafe "dynamic" callFold :: FunPtr FoldFn -> FoldFn

-- * Fused folds whose accumulator is a tuple

-- | A fold's loop when its accumulator is a tuple of words (L6): each
-- live slot through one plan for each word of the accumulator, each a
-- function of the captured values, the accumulator's words and the
-- element's; with outs, each slot's accumulator (scanLeft), a word to an
-- array.
data TupleLoop = TupleLoop (FunPtr ()) (ForeignPtr Word64) Int

-- | The fused loop of a fold by the plans (one for each word of the
-- accumulator), with these captured values and elements of so many
-- words, if the JIT has it.
tupleLoop :: [Plan] -> [Word64] -> Int -> IO (Maybe TupleLoop)
tupleLoop ps caps nx
  | not (all fusable ps) || k < 1 = pure Nothing
  | otherwise = do
      let nps = map numbered ps
          keys = [encode np | (np, _) <- nps]
          key = [903, fromIntegral ncaps, fromIntegral nx, fromIntegral k] ++ concat [fromIntegral (length e) : e | e <- keys]
          starts = scanl (+) ncaps [length ws | (_, ws) <- nps]
          fi = [0 .. k - 1]
          ir sym =
            let parts = [planIR np (sym ++ "_p" ++ show f) | (f, (np, _)) <- zip fi nps]
                -- a word that is a Float is carried as a double (the plans
                -- take and give words)
                fls = [planFloat np | (np, _) <- nps]
                ty f = if fls !! f then "double" else "i64"
                args = ["i64 %c" ++ show j | j <- [0 .. ncaps - 1]] ++ ["i64 %a" ++ show f ++ (if fls !! f then "i" else "") | f <- fi] ++ ["i64 %x" ++ show j | j <- [0 .. nx - 1]]
                call f =
                  [ "  %r" ++ show f ++ " = call { i64, i1 } @" ++ sym ++ "_p" ++ show f ++ "_body(" ++ intercalate ", " (planFit (fst (nps !! f)) "i64 0" args) ++ ", ptr %k" ++ show f ++ ")",
                    "  %f" ++ show f ++ " = extractvalue { i64, i1 } %r" ++ show f ++ ", 1",
                    "  br i1 %f" ++ show f ++ ", label %fail, label %ok" ++ show f,
                    "ok" ++ show f ++ ":",
                    "  %v" ++ show f ++ " = extractvalue { i64, i1 } %r" ++ show f ++ ", 0",
                    "  %vt" ++ show f ++ " = bitcast i64 %v" ++ show f ++ " to " ++ ty f
                  ]
                lastOk = "%ok" ++ show (k - 1)
             in T.pack . unlines $
                  foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concatMap fst parts)
                    ++ concatMap snd parts
                    ++ [ "define i64 @" ++ sym ++ "(ptr %accp, ptr %srcs, ptr %offs, ptr %mask, i64 %hasmask, i64 %n, ptr noalias readonly %k, i64 %hasouts, ptr %outs) {",
                         "entry:"
                       ]
                    ++ fromList "srcs" "s" nx
                    ++ fromList "outs" "o" k
                    ++ concat [["  %c" ++ show j ++ "p = getelementptr i64, ptr %k, i64 " ++ show j, "  %c" ++ show j ++ " = load i64, ptr %c" ++ show j ++ "p"] | j <- [0 .. ncaps - 1]]
                    ++ ["  %k" ++ show f ++ " = getelementptr i64, ptr %k, i64 " ++ show st | (f, st) <- zip fi starts]
                    ++ concat
                      [ [ "  %offp" ++ sj ++ " = getelementptr i64, ptr %offs, i64 " ++ sj,
                          "  %off" ++ sj ++ " = load i64, ptr %offp" ++ sj,
                          "  %ds" ++ sj ++ "a = getelementptr i8, ptr %s" ++ sj ++ ", i64 8",
                          "  %ds" ++ sj ++ " = getelementptr i64, ptr %ds" ++ sj ++ "a, i64 %off" ++ sj
                        ]
                      | j <- [0 .. nx - 1],
                        let sj = show j
                      ]
                    ++ concat
                      [ [ "  %do" ++ sf ++ " = getelementptr i8, ptr %o" ++ sf ++ ", i64 8",
                          "  %ap" ++ sf ++ " = getelementptr i64, ptr %accp, i64 " ++ sf,
                          "  %z" ++ sf ++ " = load " ++ ty f ++ ", ptr %ap" ++ sf
                        ]
                      | f <- fi,
                        let sf = show f
                      ]
                    ++ [ "  %dm = getelementptr i8, ptr %mask, i64 8",
                         "  br label %loop",
                         "loop:",
                         "  %i = phi i64 [ 0, %entry ], [ %i1, %next ]"
                       ]
                    ++ ["  %a" ++ show f ++ " = phi " ++ ty f ++ " [ %z" ++ show f ++ ", %entry ], [ %n" ++ show f ++ ", %next ]" | f <- fi]
                    ++ [ "  %end = icmp sge i64 %i, %n",
                         "  br i1 %end, label %done, label %body",
                         "body:",
                         "  %nomask = icmp eq i64 %hasmask, 0",
                         "  br i1 %nomask, label %step, label %chk",
                         "chk:",
                         "  %wi = lshr i64 %i, 6",
                         "  %wp = getelementptr i64, ptr %dm, i64 %wi",
                         "  %w = load i64, ptr %wp",
                         "  %bi = and i64 %i, 63",
                         "  %bit0 = lshr i64 %w, %bi",
                         "  %bit = and i64 %bit0, 1",
                         "  %isl = icmp ne i64 %bit, 0",
                         "  br i1 %isl, label %step, label %next",
                         "step:"
                       ]
                    ++ concat [["  %xp" ++ sj ++ " = getelementptr i64, ptr %ds" ++ sj ++ ", i64 %i", "  %x" ++ sj ++ " = load i64, ptr %xp" ++ sj] | j <- [0 .. nx - 1], let sj = show j]
                    ++ ["  %a" ++ show f ++ "i = bitcast double %a" ++ show f ++ " to i64" | f <- fi, fls !! f]
                    ++ concatMap call fi
                    ++ [ "  %wantout = icmp ne i64 %hasouts, 0",
                         "  br i1 %wantout, label %store, label %next",
                         "store:"
                       ]
                    ++ concat [["  %q" ++ sf ++ " = getelementptr i64, ptr %do" ++ sf ++ ", i64 %i", "  store i64 %v" ++ sf ++ ", ptr %q" ++ sf] | f <- fi, let sf = show f]
                    ++ [ "  br label %next",
                         "next:"
                       ]
                    ++ ["  %n" ++ sf ++ " = phi " ++ ty f ++ " [ %a" ++ sf ++ ", %chk ], [ %vt" ++ sf ++ ", " ++ lastOk ++ " ], [ %vt" ++ sf ++ ", %store ]" | f <- fi, let sf = show f]
                    ++ [ "  %i1 = add i64 %i, 1",
                         "  br label %loop",
                         "fail:",
                         "  ret i64 1",
                         "done:"
                       ]
                    ++ ["  store " ++ ty f ++ " %a" ++ show f ++ ", ptr %ap" ++ show f | f <- fi]
                    ++ ["  ret i64 0", "}"]
      fusedLoop key ir >>= \case
        Nothing -> pure Nothing
        Just f -> do
          let table = caps ++ concat [ws | (_, ws) <- nps]
          tbl <- mallocForeignPtrArray (max 1 (length table))
          withForeignPtr tbl \q -> pokeArray q table
          pure (Just (TupleLoop f tbl k))
  where
    k = length ps
    ncaps = length caps

-- | Runs a fused tuple fold over a block: the accumulator's words in and
-- out at acc; each of the element's words from an array and its offset;
-- the mask (or none); the outs for scanLeft, an array for each word.
-- False if a step would fail.
runTupleLoop :: TupleLoop -> Ptr Word64 -> [(MPrimArr, Int)] -> Maybe MPrimArr -> Int -> Maybe [MPrimArr] -> IO Bool
runTupleLoop (TupleLoop f tbl nk) acc srcs mask n outs =
  withForeignPtr tbl \k ->
    withArray (map (fromIntegral . snd) srcs) \offs -> do
      P.ArrList ss <- P.arrList dummy (map fst srcs)
      -- (the loop finds every word's array, written or not)
      P.ArrList os <- P.arrList dummy (fromMaybe (replicate nk dummy) outs)
      case fromMaybe dummy mask of
        MPrimArr (MutableByteArray mm) ->
          (== 0) <$> callTuple (castFunPtr f) acc ss offs mm (maybe 0 (const 1) mask) (fromIntegral n) k (maybe 0 (const 1) outs) os

type Arrs = MutableArray# RealWorld (MutableByteArray# RealWorld)

type TupleFn = Ptr Word64 -> Arrs -> Ptr Int64 -> Arr -> Int64 -> Int64 -> Ptr Word64 -> Int64 -> Arrs -> IO Int64

foreign import ccall unsafe "dynamic" callTuple :: FunPtr TupleFn -> TupleFn

-- | The arrays of a list given to a loop ('P.ArrList'): entry j of
-- %<list> as %<name><j>.
fromList :: String -> String -> Int -> [String]
fromList list name n =
  concat
    [ [ "  %" ++ name ++ sj ++ "q = getelementptr ptr, ptr %" ++ list ++ ", i64 " ++ sj,
        "  %" ++ name ++ sj ++ "h = load ptr, ptr %" ++ name ++ sj ++ "q",
        "  %" ++ name ++ sj ++ " = getelementptr i8, ptr %" ++ name ++ sj ++ "h, i64 " ++ show P.arrPayload
      ]
    | j <- [0 .. n - 1],
      let sj = show j
    ]

-- * Fused scans

-- | A scan's loop by a plan (L4), in numeric.md's order: each block of 8
-- by a three-step tree and then with the running value, the last elements
-- serially. The plan's arguments are its captured values (at most one),
-- then the two it combines.
data ScanLoop = ScanLoop (FunPtr ()) (ForeignPtr Word64)

-- | The fused loop of a scan by the plan (with these captured values), if
-- the JIT has it.
scanLoop :: Plan -> [Word64] -> IO (Maybe ScanLoop)
scanLoop p caps
  | not (fusable p) || length caps > 1 = pure Nothing
  | otherwise = do
      let (np, ws) = numbered p
          ncaps = length caps
          key = [902, fromIntegral ncaps] ++ encode np
          v8 = "<8 x i64>"
          ir sym =
            let (ds, fs) = planIR np (sym ++ "_p")
                -- the plan on vectors (or words) a and b: the value %<r>v, in block <r>ok
                vcall r a b =
                  [ "  %" ++ r ++ "r = call { " ++ v8 ++ ", i1 } @" ++ sym ++ "_p_vbody(" ++ intercalate ", " [v8 ++ " " ++ x | x <- planFit np "zeroinitializer" (["%cv" | ncaps == 1] ++ [a, b])] ++ ", ptr %kc)",
                    "  %" ++ r ++ "f = extractvalue { " ++ v8 ++ ", i1 } %" ++ r ++ "r, 1",
                    "  br i1 %" ++ r ++ "f, label %fail, label %" ++ r ++ "ok",
                    r ++ "ok:",
                    "  %" ++ r ++ "v = extractvalue { " ++ v8 ++ ", i1 } %" ++ r ++ "r, 0"
                  ]
                shuffle r a b ixs = "  %" ++ r ++ " = shufflevector " ++ v8 ++ " " ++ a ++ ", " ++ v8 ++ " " ++ b ++ ", <8 x i32> <" ++ intercalate ", " ["i32 " ++ show (j :: Int) | j <- ixs] ++ ">"
             in T.pack . unlines $
                  ds
                    ++ fs
                    ++ [ "define i64 @" ++ sym ++ "(ptr %accp, ptr %src, i64 %soff, ptr %dst, i64 %doff, i64 %n, ptr noalias readonly %k) {",
                         "entry:",
                         "  %c0p = getelementptr i64, ptr %k, i64 0",
                         "  %cap = load i64, ptr %c0p",
                         "  %cvi = insertelement " ++ v8 ++ " poison, i64 %cap, i64 0",
                         "  %cv = shufflevector " ++ v8 ++ " %cvi, " ++ v8 ++ " poison, <8 x i32> zeroinitializer",
                         "  %kc = getelementptr i64, ptr %k, i64 " ++ show ncaps,
                         "  %ds0 = getelementptr i8, ptr %src, i64 8",
                         "  %ds = getelementptr i64, ptr %ds0, i64 %soff",
                         "  %dd0 = getelementptr i8, ptr %dst, i64 8",
                         "  %dd = getelementptr i64, ptr %dd0, i64 %doff",
                         "  %a0 = load i64, ptr %accp",
                         "  %nv = and i64 %n, -8",
                         "  br label %vloop",
                         "vloop:",
                         "  %i = phi i64 [ 0, %entry ], [ %i8, %ook ]",
                         "  %c = phi i64 [ %a0, %entry ], [ %c8, %ook ]",
                         "  %vend = icmp sge i64 %i, %nv",
                         "  br i1 %vend, label %stail, label %vbody",
                         "vbody:",
                         "  %xp = getelementptr i64, ptr %ds, i64 %i",
                         "  %p0 = load " ++ v8 ++ ", ptr %xp, align 8",
                         shuffle "a1" "%p0" "poison" [0, 0, 2, 2, 4, 4, 6, 6]
                       ]
                    ++ vcall "r1" "%a1" "%p0"
                    ++ [ shuffle "p1" "%p0" "%r1v" [0, 9, 2, 11, 4, 13, 6, 15],
                         shuffle "a2" "%p1" "poison" [1, 1, 1, 1, 5, 5, 5, 5]
                       ]
                    ++ vcall "r2" "%a2" "%p1"
                    ++ [ shuffle "p2" "%p1" "%r2v" [0, 1, 10, 11, 4, 5, 14, 15],
                         shuffle "a3" "%p2" "poison" [3, 3, 3, 3, 3, 3, 3, 3]
                       ]
                    ++ vcall "r3" "%a3" "%p2"
                    ++ [ shuffle "p3" "%p2" "%r3v" [0, 1, 2, 3, 12, 13, 14, 15],
                         "  %csi = insertelement " ++ v8 ++ " poison, i64 %c, i64 0",
                         "  %cs = shufflevector " ++ v8 ++ " %csi, " ++ v8 ++ " poison, <8 x i32> zeroinitializer"
                       ]
                    ++ vcall "o" "%cs" "%p3"
                    ++ ["  %op = getelementptr i64, ptr %dd, i64 %i"]
                    ++ storeV True v8 "%ov" "%op" "%oh"
                    ++ [ "  %c8 = extractelement " ++ v8 ++ " %ov, i64 7",
                         "  %i8 = add i64 %i, 8",
                         "  br label %vloop",
                         "stail:",
                         "  %si = phi i64 [ %i, %vloop ], [ %si1, %sok ]",
                         "  %sc = phi i64 [ %c, %vloop ], [ %sv, %sok ]",
                         "  %send = icmp sge i64 %si, %n",
                         "  br i1 %send, label %done, label %sbody",
                         "sbody:",
                         "  %sxp = getelementptr i64, ptr %ds, i64 %si",
                         "  %sx = load i64, ptr %sxp",
                         "  %sr = call { i64, i1 } @" ++ sym ++ "_p_body(" ++ intercalate ", " ["i64 " ++ x | x <- planFit np "0" (["%cap" | ncaps == 1] ++ ["%sc", "%sx"])] ++ ", ptr %kc)",
                         "  %sf = extractvalue { i64, i1 } %sr, 1",
                         "  br i1 %sf, label %fail, label %sok",
                         "sok:",
                         "  %sv = extractvalue { i64, i1 } %sr, 0",
                         "  %sop = getelementptr i64, ptr %dd, i64 %si",
                         "  store i64 %sv, ptr %sop",
                         "  %si1 = add i64 %si, 1",
                         "  br label %stail",
                         "fail:",
                         "  ret i64 1",
                         "done:",
                         "  store i64 %sc, ptr %accp",
                         "  ret i64 0",
                         "}"
                       ]
      fusedLoop key ir >>= \case
        Nothing -> pure Nothing
        Just f -> do
          tbl <- mallocForeignPtrArray (max 1 (ncaps + length ws))
          withForeignPtr tbl \q -> pokeArray q (caps ++ ws)
          pure (Just (ScanLoop f tbl))

-- | Runs a fused scan over a block: the running value in and out at acc,
-- n elements of src from an offset into dst from an offset. False if a
-- step would fail.
runScanLoop :: ScanLoop -> Ptr Word64 -> MPrimArr -> Int -> MPrimArr -> Int -> Int -> IO Bool
runScanLoop (ScanLoop f tbl) acc (MPrimArr (MutableByteArray src)) soff (MPrimArr (MutableByteArray dst)) doff n =
  withForeignPtr tbl \k -> (== 0) <$> callScan (castFunPtr f) acc src (fromIntegral soff) dst (fromIntegral doff) (fromIntegral n) k

type ScanFn = Ptr Word64 -> Arr -> Int64 -> Arr -> Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "dynamic" callScan :: FunPtr ScanFn -> ScanFn

-- * Fused scans of tuples

-- | A scan's loop when its values are tuples of words (up to four): as
-- 'ScanLoop', a plan for each word, each of the captured values and the
-- words of two values.
data ScanTupleLoop = ScanTupleLoop (FunPtr ()) (ForeignPtr Word64)

scanTupleLoop :: [Plan] -> [Word64] -> IO (Maybe ScanTupleLoop)
scanTupleLoop ps caps
  | not (all fusable ps) || k < 1 = pure Nothing
  | otherwise = do
      let nps = map numbered ps
          key = [904, fromIntegral ncaps, fromIntegral k] ++ concat [fromIntegral (length e) : e | (np, _) <- nps, let e = encode np]
          starts = scanl (+) ncaps [length ws | (_, ws) <- nps]
          gs = [0 .. k - 1]
          v8 = "<8 x i64>"
          ir sym =
            let parts = [planIR np (sym ++ "_p" ++ show g) | (g, (np, _)) <- zip gs nps]
                n' x g = "%" ++ x ++ show g
                -- the function on two values (vectors): leaf g's result
                -- %<r><g>v; the last in block <r><k - 1>ok
                vcall r as bs =
                  concat
                    [ [ "  %" ++ r ++ sg ++ "r = call { " ++ v8 ++ ", i1 } @" ++ sym ++ "_p" ++ sg ++ "_vbody(" ++ intercalate ", " [v8 ++ " " ++ x | x <- planFit (fst (nps !! g)) "zeroinitializer" (["%cv" ++ show c | c <- [0 .. ncaps - 1]] ++ as ++ bs)] ++ ", ptr %k" ++ sg ++ ")",
                        "  %" ++ r ++ sg ++ "f = extractvalue { " ++ v8 ++ ", i1 } %" ++ r ++ sg ++ "r, 1",
                        "  br i1 %" ++ r ++ sg ++ "f, label %fail, label %" ++ r ++ sg ++ "ok",
                        r ++ sg ++ "ok:",
                        "  %" ++ r ++ sg ++ "v = extractvalue { " ++ v8 ++ ", i1 } %" ++ r ++ sg ++ "r, 0"
                      ]
                    | g <- gs,
                      let sg = show g
                    ]
                scall r as bs =
                  concat
                    [ [ "  %" ++ r ++ sg ++ "r = call { i64, i1 } @" ++ sym ++ "_p" ++ sg ++ "_body(" ++ intercalate ", " ["i64 " ++ x | x <- planFit (fst (nps !! g)) "0" (["%c" ++ show c | c <- [0 .. ncaps - 1]] ++ as ++ bs)] ++ ", ptr %k" ++ sg ++ ")",
                        "  %" ++ r ++ sg ++ "f = extractvalue { i64, i1 } %" ++ r ++ sg ++ "r, 1",
                        "  br i1 %" ++ r ++ sg ++ "f, label %fail, label %" ++ r ++ sg ++ "ok",
                        r ++ sg ++ "ok:",
                        "  %" ++ r ++ sg ++ "v = extractvalue { i64, i1 } %" ++ r ++ sg ++ "r, 0"
                      ]
                    | g <- gs,
                      let sg = show g
                    ]
                shuffle r a b ixs = ["  " ++ n' r g ++ " = shufflevector " ++ v8 ++ " " ++ n' a g ++ ", " ++ v8 ++ " " ++ (if b == "poison" then "poison" else n' b g) ++ ", <8 x i32> <" ++ intercalate ", " ["i32 " ++ show (j :: Int) | j <- ixs] ++ ">" | g <- gs]
                names x = [n' x g | g <- gs]
                lastOk r = "%" ++ r ++ show (k - 1) ++ "ok"
             in T.pack . unlines $
                  foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concatMap fst parts)
                    ++ concatMap snd parts
                    ++ [ "define i64 @" ++ sym ++ "(ptr %accp, ptr %srcs, ptr %soffs, ptr %dsts, ptr %doffs, i64 %n, ptr noalias readonly %k) {",
                         "entry0:"
                       ]
                    ++ fromList "srcs" "s" k
                    ++ fromList "dsts" "d" k
                    ++ [ "  br label %entry",
                         "entry:"
                       ]
                    ++ concat
                      [ [ "  %c" ++ sc ++ "p = getelementptr i64, ptr %k, i64 " ++ sc,
                          "  %c" ++ sc ++ " = load i64, ptr %c" ++ sc ++ "p",
                          "  %cv" ++ sc ++ "i = insertelement " ++ v8 ++ " poison, i64 %c" ++ sc ++ ", i64 0",
                          "  %cv" ++ sc ++ " = shufflevector " ++ v8 ++ " %cv" ++ sc ++ "i, " ++ v8 ++ " poison, <8 x i32> zeroinitializer"
                        ]
                      | c <- [0 .. ncaps - 1],
                        let sc = show c
                      ]
                    ++ concat
                      [ [ "  %k" ++ sg ++ " = getelementptr i64, ptr %k, i64 " ++ show st,
                          "  %sop" ++ sg ++ " = getelementptr i64, ptr %soffs, i64 " ++ sg,
                          "  %so" ++ sg ++ " = load i64, ptr %sop" ++ sg,
                          "  %dsa" ++ sg ++ " = getelementptr i8, ptr %s" ++ sg ++ ", i64 8",
                          "  %ds" ++ sg ++ " = getelementptr i64, ptr %dsa" ++ sg ++ ", i64 %so" ++ sg,
                          "  %dop" ++ sg ++ " = getelementptr i64, ptr %doffs, i64 " ++ sg,
                          "  %dof" ++ sg ++ " = load i64, ptr %dop" ++ sg,
                          "  %dda" ++ sg ++ " = getelementptr i8, ptr %d" ++ sg ++ ", i64 8",
                          "  %dd" ++ sg ++ " = getelementptr i64, ptr %dda" ++ sg ++ ", i64 %dof" ++ sg,
                          "  %ap" ++ sg ++ " = getelementptr i64, ptr %accp, i64 " ++ sg,
                          "  %z" ++ sg ++ " = load i64, ptr %ap" ++ sg
                        ]
                      | (g, st) <- zip gs starts,
                        let sg = show g
                      ]
                    ++ [ "  %nv = and i64 %n, -8",
                         "  br label %vloop",
                         "vloop:",
                         "  %i = phi i64 [ 0, %entry ], [ %i8, " ++ lastOk "o" ++ " ]"
                       ]
                    ++ ["  " ++ n' "c_" g ++ " = phi i64 [ " ++ n' "z" g ++ ", %entry ], [ " ++ n' "cn" g ++ ", " ++ lastOk "o" ++ " ]" | g <- gs]
                    ++ [ "  %vend = icmp sge i64 %i, %nv",
                         "  br i1 %vend, label %stail, label %vbody",
                         "vbody:"
                       ]
                    ++ concat [["  " ++ n' "xp" g ++ " = getelementptr i64, ptr " ++ n' "ds" g ++ ", i64 %i", "  " ++ n' "p0_" g ++ " = load " ++ v8 ++ ", ptr " ++ n' "xp" g ++ ", align 8"] | g <- gs]
                    ++ shuffle "a1_" "p0_" "poison" [0, 0, 2, 2, 4, 4, 6, 6]
                    ++ vcall "r1_" (names "a1_") (names "p0_")
                    ++ ["  " ++ n' "p1_" g ++ " = shufflevector " ++ v8 ++ " " ++ n' "p0_" g ++ ", " ++ v8 ++ " %r1_" ++ show g ++ "v, <8 x i32> <i32 0, i32 9, i32 2, i32 11, i32 4, i32 13, i32 6, i32 15>" | g <- gs]
                    ++ shuffle "a2_" "p1_" "poison" [1, 1, 1, 1, 5, 5, 5, 5]
                    ++ vcall "r2_" (names "a2_") (names "p1_")
                    ++ ["  " ++ n' "p2_" g ++ " = shufflevector " ++ v8 ++ " " ++ n' "p1_" g ++ ", " ++ v8 ++ " %r2_" ++ show g ++ "v, <8 x i32> <i32 0, i32 1, i32 10, i32 11, i32 4, i32 5, i32 14, i32 15>" | g <- gs]
                    ++ shuffle "a3_" "p2_" "poison" [3, 3, 3, 3, 3, 3, 3, 3]
                    ++ vcall "r3_" (names "a3_") (names "p2_")
                    ++ ["  " ++ n' "p3_" g ++ " = shufflevector " ++ v8 ++ " " ++ n' "p2_" g ++ ", " ++ v8 ++ " %r3_" ++ show g ++ "v, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 12, i32 13, i32 14, i32 15>" | g <- gs]
                    ++ concat [["  " ++ n' "csi" g ++ " = insertelement " ++ v8 ++ " poison, i64 " ++ n' "c_" g ++ ", i64 0", "  " ++ n' "cs" g ++ " = shufflevector " ++ v8 ++ " " ++ n' "csi" g ++ ", " ++ v8 ++ " poison, <8 x i32> zeroinitializer"] | g <- gs]
                    ++ vcall "o" (names "cs") (names "p3_")
                    ++ concat
                      [ ["  " ++ n' "op" g ++ " = getelementptr i64, ptr " ++ n' "dd" g ++ ", i64 %i"]
                          ++ storeV True v8 ("%o" ++ show g ++ "v") (n' "op" g) (n' "oh" g ++ "_")
                          ++ ["  " ++ n' "cn" g ++ " = extractelement " ++ v8 ++ " %o" ++ show g ++ "v, i64 7"]
                      | g <- gs
                      ]
                    ++ [ "  %i8 = add i64 %i, 8",
                         "  br label %vloop",
                         "stail:",
                         "  %si = phi i64 [ %i, %vloop ], [ %si1, " ++ lastOk "t" ++ " ]"
                       ]
                    ++ ["  " ++ n' "sc" g ++ " = phi i64 [ " ++ n' "c_" g ++ ", %vloop ], [ %t" ++ show g ++ "v, " ++ lastOk "t" ++ " ]" | g <- gs]
                    ++ [ "  %send = icmp sge i64 %si, %n",
                         "  br i1 %send, label %done, label %sbody",
                         "sbody:"
                       ]
                    ++ concat [["  " ++ n' "sxp" g ++ " = getelementptr i64, ptr " ++ n' "ds" g ++ ", i64 %si", "  " ++ n' "sx" g ++ " = load i64, ptr " ++ n' "sxp" g] | g <- gs]
                    ++ scall "t" (names "sc") (names "sx")
                    ++ concat [["  " ++ n' "sop_" g ++ " = getelementptr i64, ptr " ++ n' "dd" g ++ ", i64 %si", "  store i64 %t" ++ show g ++ "v, ptr " ++ n' "sop_" g] | g <- gs]
                    ++ [ "  %si1 = add i64 %si, 1",
                         "  br label %stail",
                         "fail:",
                         "  ret i64 1",
                         "done:"
                       ]
                    ++ ["  store i64 " ++ n' "sc" g ++ ", ptr " ++ n' "ap" g | g <- gs]
                    ++ ["  ret i64 0", "}"]
      fusedLoop key ir >>= \case
        Nothing -> pure Nothing
        Just f -> do
          let table = caps ++ concat [ws | (_, ws) <- nps]
          tbl <- mallocForeignPtrArray (max 1 (length table))
          withForeignPtr tbl \q -> pokeArray q table
          pure (Just (ScanTupleLoop f tbl))
  where
    k = length ps
    ncaps = length caps

-- | Runs a fused scan of tuples over a block: the running value's words
-- in and out at acc; n elements, a word of each from an array and its
-- offset, into arrays from their offsets. False if a step would fail.
runScanTupleLoop :: ScanTupleLoop -> Ptr Word64 -> [(MPrimArr, Int)] -> [(MPrimArr, Int)] -> Int -> IO Bool
runScanTupleLoop (ScanTupleLoop f tbl) acc srcs dsts n =
  withForeignPtr tbl \k ->
    withArray (map (fromIntegral . snd) srcs) \soffs ->
      withArray (map (fromIntegral . snd) dsts) \doffs -> do
        P.ArrList ss <- P.arrList dummy (map fst srcs)
        P.ArrList ds <- P.arrList dummy (map fst dsts)
        (== 0) <$> callScanT (castFunPtr f) acc ss soffs ds doffs (fromIntegral n) k

type ScanTFn = Ptr Word64 -> Arrs -> Ptr Int64 -> Arrs -> Ptr Int64 -> Int64 -> Ptr Word64 -> IO Int64

foreign import ccall unsafe "dynamic" callScanT :: FunPtr ScanTFn -> ScanTFn

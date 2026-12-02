-- | Fused walks with a child space, eight parents at once
-- (docs/design/numerics/loops-plan.md, L5): where
-- "Unison.Runtime.Loop.Nest" takes a parent at a time and its segment
-- eight slots at a time, this takes eight parents whose segments are the
-- same length and steps through their segments together, one child slot
-- of each at a time. Every value of the child space is then a vector
-- across the parents, and a fold's or reduction's accumulators are too.
--
-- That is the better way round when what the parents read lies together
-- across the parents: the same slot for all eight (one load, broadcast),
-- or eight slots in a row (one load of a vector). A matrix product is the
-- case: under each output of a row, @a[i, k]@ is the same and @b[k, j]@
-- is the next along its row. The other way round (each parent reading a
-- row of its own) is "Unison.Runtime.Loop.Nest"'s: this loop would gather.
-- 'probeAcross' says which a run is, by its first eight parents.
--
-- Each parent's fold is still a fold from the left, and its reduction is
-- in reduce's order (docs/design/numeric.md): the order is over a
-- parent's own slots, and says nothing of which parents are worked on
-- together. So the results are the same to the bit. A reduction's
-- partial trees (a binary counter's stack, for each of its eight lanes)
-- are vectors here and live in memory.
--
-- Parents whose lengths differ, and the last few of a call, go one at a
-- time through the same code on single words.
module Unison.Runtime.Loop.Across
  ( Across (..),
    fuseAcross,
    probeAcross,
  )
where

import Data.Int (Int64)
import Data.List (intercalate, nub, nubBy)
import Data.Maybe (fromMaybe)
import Data.Primitive.ByteArray (mutableByteArrayContents)
import Data.Text qualified as T
import Foreign.ForeignPtr (mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (ptrToWordPtr)
import Unison.Runtime.Loop.Fuse (Desc (..), Export (..), Src (..), W (..), maxArrays, storeV)
import Unison.Runtime.Loop.Nest (Nested (..), budget, runNested)
import Unison.Runtime.PrimArray (MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedLoop)
import Unison.Runtime.PrimArray.Lambda (PlanInfo (..), planArgs, planGivesConst, planIR, planScaledSum)

-- | Whether a walk has such a loop: it isn't one this takes, its loop is
-- being compiled, or here it is.
data Across = NotAcross | AcrossPending | AcrossReady Nested

-- | Whether the run's first eight parents (from slot 0; the caller knows
-- there are eight) read slots that lie together across them, so that
-- this loop suits the run.
probeAcross :: Nested -> IO Bool
probeAcross f = (== 1) <$> runNested f 0 (-1)

-- | Which copy of the nodes: for eight parents (a vector) or one; the
-- group it is in, which names the loop over the segments (thirty-two
-- parents are four copies in one group, so that four accumulators are in
-- flight at once); its own names; and where its parents start in the
-- group.
-- A copy that is fast is of a group every read of which lies together
-- across its parents (found before its segments): its loads are of a
-- vector or of one word, and it has no gather to keep indices for.
data Md = Md {vecM :: Bool, fastM :: Bool, ctl :: String, pre :: String, lane0 :: Int}

-- | A group of 32 parents' four copies, fast; of eight, fast; of eight,
-- with gathers; one parent; and the probe's eight.
mW :: [Md]
mW = [Md True True "w" ("w" ++ show u) (8 * u) | u <- [0 .. wide - 1]]

-- | How many vectors of eight parents a wide group is.
wide :: Int
wide = 2

mU, mV, mS, mQ :: Md
mU = Md True True "u" "u" 0
mV = Md True False "v" "v" 0
mS = Md False False "s" "s" 0
mQ = Md True False "q" "q" 0

fuseAcross :: [Desc] -> [Export] -> IO Across
fuseAcross descs exports
  | not valid = pure NotAcross
  | otherwise =
      fusedLoop shapeKey ir >>= \case
        Nothing -> pure AcrossPending
        Just f -> do
          tbl <- mallocForeignPtrArray (max 1 (length table))
          withForeignPtr tbl \p -> pokeArray p (map wVal table)
          pure (AcrossReady (Nested f arrays tbl table))
  where
    n = length descs
    idescs = zip [0 :: Int ..] descs
    lps = nub [p | DExpand p <- descs]
    lp = case lps of p : _ -> p; [] -> 0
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
    isRed = \case
      DReduceLeaf {} -> True
      DFoldLeaf {} -> True
      _ -> False
    reds = [i | (i, d) <- idescs, isRed d]
    firstRed = minimum (n : reds)
    -- a parent node the child space reads: computed before the segments
    early p = p < firstRed && not (child !! p)
    valid =
      length lps == 1
        && not (null reds)
        && length arrays <= maxArrays
        && early lp
        -- every segment the same length, known from the graph (a run
        -- whose lengths differ would go a parent at a time here, a slot
        -- at a time: the other loop's is the better way then)
        && sameLength
        && and (zipWith nodeOk [0 ..] descs)
        && all exportOk exports
    sameLength = case drop lp descs of
      DPlan p caps _ : _ -> planGivesConst (length caps) (piPlan p)
      DSpread (Just _) _ : _ -> True
      _ -> False
    exportOk = \case
      ToScratch x _ _ -> x < n && not (child !! x)
      ToArray x _ _ -> x < n && not (child !! x)
      _ -> False
    nodeOk i d
      | child !! i = i > lp && childOk i d
      | otherwise = rootOk i d
    rootOk i = \case
      DIota -> True
      DSlice {} -> True
      DGather _ _ x -> x < i
      DPlan p caps xs -> piFusable p && all (< i) xs && not (null xs) && not (any (child !!) xs) && length caps + length xs <= planArgs
      DSpread (Just _) x -> x < i
      DAlias x [] -> x < i
      DFoldLeaf _ p caps k f xs ->
        piFusable p
          && all (\x -> x < i && child !! x) xs
          && not (null xs)
          && k >= 1
          && f < k
          && f <= i
          && length caps + k + length xs <= planArgs
          -- its words are together, in order
          && and [case drop (i - f + g) descs of DFoldLeaf _ _ _ k' g' _ : _ -> k' == k && g' == g; _ -> False | g <- [0 .. k - 1]]
      DReduceLeaf _ p caps 1 0 [x] -> piFusable p && x < i && child !! x && length caps + 2 <= planArgs
      _ -> False
    childOk i = \case
      DExpand p -> early p
      DChildIota -> True
      DBroadcast p c -> early p && c < i
      DSegSlice _ _ _ mp -> maybe True early mp
      DGather _ _ x -> x < i
      DPlan p caps xs -> piFusable p && all (\x -> x < i && child !! x) xs && not (null xs) && length caps + length xs <= planArgs
      DSpread (Just _) x -> x < i
      DAlias x ms -> all (\y -> y < i && child !! y) (x : ms)
      _ -> False
    -- a read of the child space whose index is a parent's value and a
    -- stride times the child's index (the node's index is such a plan of
    -- a broadcast and the child's index): the parent's node, whether it is
    -- the one scaled, and the scale's place in the table (none: 1). Its
    -- first index and stride are then a group's, worked out once, as a
    -- slice's are.
    stridden :: Int -> Maybe (Int, Bool, Maybe Int)
    stridden i = case drop i descs of
      DGather _ _ x : _
        | DPlan p caps [u, v] : _ <- drop x descs,
          Just (xi, mk) <- planScaledSum (length caps) (piPlan p) ->
            let place = \case
                  Left c -> nodeSlot x + c
                  Right j -> nodeSlot x + length caps + j
                isK y = case drop y descs of
                  DChildIota : _ -> True
                  DExpand _ : _ -> True
                  _ -> False
                parentOf y = case drop y descs of
                  DBroadcast q _ : _ | early q -> Just q
                  _ -> Nothing
                (scaledArg, otherArg) = if xi == 0 then (u, v) else (v, u)
             in case (parentOf scaledArg, isK otherArg, isK scaledArg, parentOf otherArg) of
                  (Just q, True, _, _) -> Just (q, True, place <$> mk)
                  (_, _, True, Just q) -> Just (q, False, place <$> mk)
                  _ -> Nothing
      _ -> Nothing
    -- the child nodes the reductions need (a read by a stride doesn't
    -- need its index's node)
    needed = go [] (concat [xs | DReduceLeaf _ _ _ _ _ xs <- descs] ++ concat [xs | DFoldLeaf _ _ _ _ _ xs <- descs])
      where
        go seen [] = seen
        go seen (x : rest)
          | x `elem` seen = go seen rest
          | otherwise = go (x : seen) (uses x ++ rest)
        uses x = case drop x descs of
          DGather _ _ y : _ -> maybe [y] (const []) (stridden x)
          DPlan _ _ ys : _ -> ys
          DAlias y _ : _ -> [y]
          _ -> []
    arrays =
      nubBy
        P.sameMPrimArr
        ([a | DSlice a _ <- descs] ++ [a | DGather a _ _ <- descs] ++ [a | DSegSlice a _ _ _ <- descs] ++ [a | ToArray _ a _ <- exports])
    argOf a = fromMaybe 0 (lookup True [(P.sameMPrimArr a b, i) | (i, b) <- zip [0 :: Int ..] arrays])
    -- the table: each node's numbers (its own, then its plan's), then each
    -- export's
    ownWords = \case
      DSlice _ c -> [c]
      DGather _ size _ -> [size]
      DPlan _ caps _ -> caps
      DSpread v _ -> [fromMaybe (konst 0) v]
      DSegSlice _ size c _ -> [size, c]
      DReduceLeaf z _ caps _ _ _ -> z : caps
      DFoldLeaf z _ caps _ _ _ -> z : caps
      _ -> []
    planOf = \case
      DPlan p _ _ -> Just p
      DReduceLeaf _ p _ _ _ _ -> Just p
      DFoldLeaf _ p _ _ _ _ -> Just p
      _ -> Nothing
    nodeWords d = ownWords d ++ maybe [] (map konst . piNums) (planOf d)
    konst w = W w (SConst w)
    exportWords (j, e) = case e of
      ToScratch _ v m -> [W (addr v) (SScratch j False), maybe (konst 0) (\b -> W (addr b) (SScratch j True)) m]
      ToArray _ _ off -> [off]
      _ -> []
    addr (MPrimArr a) = fromIntegral (ptrToWordPtr (mutableByteArrayContents a))
    perNode = map nodeWords descs
    perExport = map exportWords (zip [0 :: Int ..] exports)
    slots = scanl (+) 0 (map length (perNode ++ perExport))
    table = concat (perNode ++ perExport)
    nodeSlot i = slots !! i
    exportSlot j = slots !! (n + j)
    -- what the IR depends on (1002: this loop's key)
    shapeKey :: [Int64]
    shapeKey =
      [1002, int n, int (length arrays)]
        ++ concatMap descKey descs
        ++ concatMap exportKey exports
    int :: Int -> Int64
    int = fromIntegral
    descKey = \case
      DIota -> [1]
      DSlice a _ -> [2, int (argOf a)]
      DGather a _ x -> [3, int (argOf a), int x]
      DPlan p caps xs -> [4, int (length caps), int (length xs)] ++ map int xs ++ [piId p]
      DSpread v x -> [6, maybe 0 (const 1) v, int x]
      DAlias x ms -> [13, int x, int (length ms)] ++ map int ms
      DExpand p -> [7, int p]
      DChildIota -> [8]
      DBroadcast p c -> [9, int p, int c]
      DSegSlice a _ _ mp -> [10, int (argOf a), maybe 0 (int . (+ 1)) mp]
      DReduceLeaf _ p caps k f xs -> [11, int (length caps), int k, int f] ++ map int xs ++ [piId p]
      DFoldLeaf _ p caps k f xs -> [12, int (length caps), int k, int f, int (length xs)] ++ map int xs ++ [piId p]
      _ -> [0]
    exportKey = \case
      ToScratch x _ m -> [1, int x, maybe 0 (const 1) m]
      ToArray x a _ -> [2, int x, int (argOf a)]
      _ -> [0]

    ---------------------------------------------------------------------
    -- the IR
    v8 = "<8 x i64>"
    iota8 = "<i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>"
    isVec = vecM
    tyOf md = if isVec md then v8 else "i64"
    zero md = if isVec md then "zeroinitializer" else "0"
    val :: Md -> Int -> String
    val md j = "%" ++ pre md ++ "n" ++ show j
    -- a number of node i's table, hoisted: the word, or it in every lane
    tw :: Md -> Int -> Int -> String
    tw md i o = (if isVec md then "%tv" else "%t") ++ show i ++ "_" ++ show o
    fnName sym i = sym ++ "_p" ++ show (i :: Int)
    splat x r =
      [ "  " ++ r ++ "i = insertelement " ++ v8 ++ " poison, i64 " ++ x ++ ", i64 0",
        "  " ++ r ++ " = shufflevector " ++ v8 ++ " " ++ r ++ "i, " ++ v8 ++ " poison, <8 x i32> zeroinitializer"
      ]
    -- whether all lanes hold (a vector of i1), as %<r>
    allOf md x r
      | isVec md = ["  " ++ r ++ " = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> " ++ x ++ ")"]
      | otherwise = ["  " ++ r ++ " = and i1 " ++ x ++ ", " ++ x]
    copy md r x = ["  " ++ r ++ " = add " ++ tyOf md ++ " " ++ x ++ ", " ++ zero md]
    -- node i's plan on the arguments (after its captured values, which
    -- are its table's words from offset o): the value %<name>
    callP :: String -> Md -> Int -> Int -> Int -> String -> [String] -> [String]
    callP sym md i o ncaps name args =
      let ty = tyOf md
          rty = "{ " ++ ty ++ ", i1 }"
          vs = take planArgs ([tw md i (o + c) | c <- [0 .. ncaps - 1]] ++ args ++ repeat (zero md))
       in [ "  %" ++ name ++ "_r = call " ++ rty ++ " @" ++ fnName sym i ++ (if isVec md then "_vbody(" else "_body(") ++ intercalate ", " [ty ++ " " ++ v | v <- vs] ++ ", ptr %kp" ++ show i ++ ")",
            "  %" ++ name ++ "_f = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 1",
            "  br i1 %" ++ name ++ "_f, label %fail, label %" ++ name ++ "_ok",
            name ++ "_ok:",
            "  %" ++ name ++ " = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 0"
          ]
    -- a load of a word a lane at the indices (a vector): one load of
    -- eight when they are eight in a row from i0 (seq), one word in every
    -- lane when they are all i0 (eq), else a gather. The value %<name>.
    load3 :: Int -> String -> String -> String -> String -> String -> [String]
    load3 a name seqF eqF i0 idx =
      [ "  br i1 " ++ seqF ++ ", label %" ++ name ++ "_sq, label %" ++ name ++ "_nq",
        name ++ "_sq:",
        "  %" ++ name ++ "_sp = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
        "  %" ++ name ++ "_sv = load " ++ v8 ++ ", ptr %" ++ name ++ "_sp, align 8",
        "  br label %" ++ name ++ "_j",
        name ++ "_nq:",
        "  br i1 " ++ eqF ++ ", label %" ++ name ++ "_eq, label %" ++ name ++ "_g",
        name ++ "_eq:",
        "  %" ++ name ++ "_ep = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
        "  %" ++ name ++ "_ew = load i64, ptr %" ++ name ++ "_ep, align 8"
      ]
        ++ splat ("%" ++ name ++ "_ew") ("%" ++ name ++ "_ev")
        ++ [ "  br label %" ++ name ++ "_j",
             name ++ "_g:",
             "  %" ++ name ++ "_gp = getelementptr i64, ptr %d" ++ show a ++ ", " ++ v8 ++ " " ++ idx,
             "  %" ++ name ++ "_gv = call " ++ v8 ++ " @llvm.masked.gather.v8i64.v8p0(<8 x ptr> %" ++ name ++ "_gp, i32 8, <8 x i1> splat (i1 true), " ++ v8 ++ " zeroinitializer)",
             "  br label %" ++ name ++ "_j",
             name ++ "_j:",
             "  %" ++ name ++ " = phi " ++ v8 ++ " [ %" ++ name ++ "_sv, %" ++ name ++ "_sq ], [ %" ++ name ++ "_ev, %" ++ name ++ "_eq ], [ %" ++ name ++ "_gv, %" ++ name ++ "_g ]"
           ]
    -- the same where one of the two is known to hold (a fast copy)
    load2 :: Int -> String -> String -> String -> [String]
    load2 a name seqF i0 =
      [ "  br i1 " ++ seqF ++ ", label %" ++ name ++ "_sq, label %" ++ name ++ "_eq",
        name ++ "_sq:",
        "  %" ++ name ++ "_sp = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
        "  %" ++ name ++ "_sv = load " ++ v8 ++ ", ptr %" ++ name ++ "_sp, align 8",
        "  br label %" ++ name ++ "_j",
        name ++ "_eq:",
        "  %" ++ name ++ "_ep = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
        "  %" ++ name ++ "_ew = load i64, ptr %" ++ name ++ "_ep, align 8"
      ]
        ++ splat ("%" ++ name ++ "_ew") ("%" ++ name ++ "_ev")
        ++ [ "  br label %" ++ name ++ "_j",
             name ++ "_j:",
             "  %" ++ name ++ " = phi " ++ v8 ++ " [ %" ++ name ++ "_sv, %" ++ name ++ "_sq ], [ %" ++ name ++ "_ev, %" ++ name ++ "_eq ]"
           ]
    -- whether the indices (a vector) are eight in a row, or all the
    -- same, from their first: %<name>_seq, %<name>_eq, %<name>_0
    pattern8 name idx =
      [ "  %" ++ name ++ "_0 = extractelement " ++ v8 ++ " " ++ idx ++ ", i64 0"
      ]
        ++ splat ("%" ++ name ++ "_0") ("%" ++ name ++ "_0v")
        ++ [ "  %" ++ name ++ "_d = sub " ++ v8 ++ " " ++ idx ++ ", %" ++ name ++ "_0v",
             "  %" ++ name ++ "_sc = icmp eq " ++ v8 ++ " %" ++ name ++ "_d, " ++ iota8,
             "  %" ++ name ++ "_seq = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %" ++ name ++ "_sc)",
             "  %" ++ name ++ "_ec = icmp eq " ++ v8 ++ " %" ++ name ++ "_d, zeroinitializer",
             "  %" ++ name ++ "_eq = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %" ++ name ++ "_ec)"
           ]

    ir sym = T.pack (unlines (declarations ++ planFns ++ mainFn))
      where
        planNodes = [(i, p) | (i, d) <- idescs, Just p <- [planOf d]]
        declarations =
          nub
            ( concat [fst (planIR (piPlan p) "x") | (_, p) <- planNodes]
                ++ [ "declare <8 x i64> @llvm.masked.gather.v8i64.v8p0(<8 x ptr>, i32, <8 x i1>, <8 x i64>)",
                     "declare i1 @llvm.vector.reduce.and.v8i1(<8 x i1>)",
                     "declare { i64, i1 } @llvm.umul.with.overflow.i64(i64, i64)"
                   ]
            )
        planFns = concat [snd (planIR (piPlan p) (fnName sym i)) | (i, p) <- planNodes]
        call = callP sym

        -- a parent's node
        rootNode md i d =
          let p = pre md
              ty = tyOf md
              me = val md i
              nm x = p ++ "n" ++ show i ++ "_" ++ x
              t x = "%" ++ nm x
              vs = "%" ++ p ++ "vs"
           in case d of
                DIota
                  | isVec md -> ["  " ++ me ++ " = add " ++ v8 ++ " %" ++ p ++ "vss, " ++ iota8]
                  | otherwise -> copy md me vs
                DSlice a _ ->
                  [ "  " ++ t "ix" ++ " = add i64 %t" ++ show i ++ "_0, " ++ vs,
                    "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix",
                    "  " ++ me ++ " = load " ++ ty ++ ", ptr " ++ t "p" ++ ", align 8"
                  ]
                DGather a _ x ->
                  ["  " ++ t "okv" ++ " = icmp ult " ++ ty ++ " " ++ val md x ++ ", " ++ tw md i 0]
                    ++ allOf md (t "okv") (t "ok")
                    ++ ["  br i1 " ++ t "ok" ++ ", label %" ++ nm "g" ++ ", label %fail", nm "g" ++ ":"]
                    ++ ( if isVec md
                           then
                             [ "  " ++ t "ptrs" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", " ++ v8 ++ " " ++ val md x,
                               "  " ++ me ++ " = call " ++ v8 ++ " @llvm.masked.gather.v8i64.v8p0(<8 x ptr> " ++ t "ptrs" ++ ", i32 8, <8 x i1> splat (i1 true), " ++ v8 ++ " zeroinitializer)"
                             ]
                           else
                             [ "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ val md x,
                               "  " ++ me ++ " = load i64, ptr " ++ t "p" ++ ", align 8"
                             ]
                       )
                DPlan _ caps xs -> call md i 0 (length caps) (nm "c") (map (val md) xs) ++ copy md me (t "c")
                DSpread _ _ -> copy md me (tw md i 0)
                DAlias x _ -> copy md me (val md x)
                _ -> []

        -- a slice under the parents: its first index for each parent
        -- (%<p>b<i>), in bounds for the segment's length; and for eight
        -- parents how those lie (%<p>b<i>_seq, _eq, _0)
        sliceSetup md i d = case d of
          DSegSlice _ _ _ mp ->
            let p = pre md
                ty = tyOf md
                b = "%" ++ p ++ "b" ++ show i
                nm x = p ++ "b" ++ show i ++ "_" ++ x
                t x = "%" ++ nm x
                len = "%" ++ ctl md ++ "len"
             in ( case mp of
                    Just q -> ["  " ++ b ++ " = add " ++ ty ++ " " ++ val md q ++ ", " ++ tw md i 1]
                    Nothing -> copy md b (tw md i 1)
                )
                  -- (a segment of no slots reads nothing)
                  ++ [ "  " ++ t "lz" ++ " = icmp eq i64 " ++ len ++ ", 0",
                       "  " ++ t "fits" ++ " = icmp ule i64 " ++ len ++ ", %t" ++ show i ++ "_0",
                       "  " ++ t "lim" ++ " = sub i64 %t" ++ show i ++ "_0, " ++ len
                     ]
                  ++ (if isVec md then splat (t "lim") (t "limv") else copy md (t "limv") (t "lim"))
                  ++ ["  " ++ t "inv" ++ " = icmp ule " ++ ty ++ " " ++ b ++ ", " ++ t "limv"]
                  ++ allOf md (t "inv") (t "in")
                  ++ [ "  " ++ t "in2" ++ " = and i1 " ++ t "in" ++ ", " ++ t "fits",
                       "  " ++ t "good" ++ " = or i1 " ++ t "lz" ++ ", " ++ t "in2",
                       "  br i1 " ++ t "good" ++ ", label %" ++ nm "ok" ++ ", label %fail",
                       nm "ok" ++ ":"
                     ]
                  ++ (if isVec md then pattern8 (p ++ "b" ++ show i) b else [])
          _ -> []

        -- a read by a stride: its first index for each parent (%<p>b<i>)
        -- and its stride (%<p>b<i>_st), every index in bounds for the
        -- segment's length; and for eight parents how the first indices
        -- lie
        strideSetup md i d = case (d, stridden i) of
          (DGather {}, Just (q, parentScaled, mk)) ->
            let p = pre md
                ty = tyOf md
                b = "%" ++ p ++ "b" ++ show i
                nm x = p ++ "b" ++ show i ++ "_" ++ x
                t x = "%" ++ nm x
                len = "%" ++ ctl md ++ "len"
                scale = case mk of
                  Just slot ->
                    [ "  " ++ t "kp" ++ " = getelementptr i64, ptr %k, i64 " ++ show slot,
                      "  " ++ t "kw" ++ " = load i64, ptr " ++ t "kp"
                    ]
                  Nothing -> ["  " ++ t "kw" ++ " = add i64 1, 0"]
             in scale
                  ++ ( if parentScaled
                         then
                           (if isVec md then splat (t "kw") (t "kwv") else copy md (t "kwv") (t "kw"))
                             ++ [ "  " ++ b ++ " = mul " ++ ty ++ " " ++ val md q ++ ", " ++ t "kwv",
                                  "  " ++ t "st" ++ " = add i64 1, 0"
                                ]
                         else copy md b (val md q) ++ ["  " ++ t "st" ++ " = add i64 " ++ t "kw" ++ ", 0"]
                     )
                  -- the last index is the first plus the stride times
                  -- (the length - 1): below the size
                  ++ [ "  " ++ t "lz" ++ " = icmp eq i64 " ++ len ++ ", 0",
                       "  " ++ t "l1" ++ " = sub i64 " ++ len ++ ", 1",
                       "  " ++ t "mo" ++ " = call { i64, i1 } @llvm.umul.with.overflow.i64(i64 " ++ t "st" ++ ", i64 " ++ t "l1" ++ ")",
                       "  " ++ t "span" ++ " = extractvalue { i64, i1 } " ++ t "mo" ++ ", 0",
                       "  " ++ t "ovf" ++ " = extractvalue { i64, i1 } " ++ t "mo" ++ ", 1",
                       "  " ++ t "fits0" ++ " = icmp ult i64 " ++ t "span" ++ ", %t" ++ show i ++ "_0",
                       "  " ++ t "novf" ++ " = xor i1 " ++ t "ovf" ++ ", true",
                       "  " ++ t "fits" ++ " = and i1 " ++ t "fits0" ++ ", " ++ t "novf",
                       "  " ++ t "lim0" ++ " = sub i64 %t" ++ show i ++ "_0, " ++ t "span",
                       "  " ++ t "lim" ++ " = sub i64 " ++ t "lim0" ++ ", 1"
                     ]
                  ++ (if isVec md then splat (t "lim") (t "limv") else copy md (t "limv") (t "lim"))
                  ++ ["  " ++ t "inv" ++ " = icmp ule " ++ ty ++ " " ++ b ++ ", " ++ t "limv"]
                  ++ allOf md (t "inv") (t "in")
                  ++ [ "  " ++ t "in2" ++ " = and i1 " ++ t "in" ++ ", " ++ t "fits",
                       "  " ++ t "good" ++ " = or i1 " ++ t "lz" ++ ", " ++ t "in2",
                       "  br i1 " ++ t "good" ++ ", label %" ++ nm "ok" ++ ", label %fail",
                       nm "ok" ++ ":"
                     ]
                  ++ (if isVec md then pattern8 (p ++ "b" ++ show i) b else [])
          _ -> []

        -- a node of the child space at the slot %<p>k of every parent's
        -- segment; and (for eight parents) whether what it reads lies
        -- together across them
        childNode md i d =
          let p = pre md
              ty = tyOf md
              me = val md i
              nm x = p ++ "n" ++ show i ++ "_" ++ x
              t x = "%" ++ nm x
              k = "%" ++ ctl md ++ "k"
              kv = if isVec md then "%" ++ ctl md ++ "kv" else k
              b = "%" ++ p ++ "b" ++ show i
           in case d of
                DExpand _ -> (copy md me kv, [])
                DChildIota -> (copy md me kv, [])
                DBroadcast q _ -> (copy md me (val md q), [])
                DSegSlice a _ _ mp
                  | not (isVec md) ->
                      ( [ "  " ++ t "ix" ++ " = add i64 " ++ b ++ ", " ++ k,
                          "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix",
                          "  " ++ me ++ " = load i64, ptr " ++ t "p" ++ ", align 8"
                        ],
                        []
                      )
                  | Nothing <- mp ->
                      ( [ "  " ++ t "ix" ++ " = add i64 %t" ++ show i ++ "_1, " ++ k,
                          "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix",
                          "  " ++ t "w" ++ " = load i64, ptr " ++ t "p" ++ ", align 8"
                        ]
                          ++ splat (t "w") me,
                        []
                      )
                  | otherwise ->
                      ( ["  " ++ t "i0" ++ " = add i64 " ++ b ++ "_0, " ++ k]
                          ++ ( if fastM md
                                 then load2 (argOf a) (nm "l") (b ++ "_seq") (t "i0")
                                 else
                                   ["  " ++ t "idx" ++ " = add " ++ v8 ++ " " ++ b ++ ", " ++ kv]
                                     ++ load3 (argOf a) (nm "l") (b ++ "_seq") (b ++ "_eq") (t "i0") (t "idx")
                             )
                          ++ copy md me (t "l"),
                        [(b ++ "_seq", b ++ "_eq")]
                      )
                DGather a _ _
                  | Just _ <- stridden i ->
                      ( ["  " ++ t "off" ++ " = mul i64 " ++ b ++ "_st, " ++ k]
                          ++ ( if isVec md
                                 then
                                   ["  " ++ t "i0" ++ " = add i64 " ++ b ++ "_0, " ++ t "off"]
                                     ++ ( if fastM md
                                            then load2 (argOf a) (nm "l") (b ++ "_seq") (t "i0")
                                            else
                                              splat (t "off") (t "offv")
                                                ++ ["  " ++ t "idx" ++ " = add " ++ v8 ++ " " ++ b ++ ", " ++ t "offv"]
                                                ++ load3 (argOf a) (nm "l") (b ++ "_seq") (b ++ "_eq") (t "i0") (t "idx")
                                        )
                                     ++ copy md me (t "l")
                                 else
                                   [ "  " ++ t "ix" ++ " = add i64 " ++ b ++ ", " ++ t "off",
                                     "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "ix",
                                     "  " ++ me ++ " = load i64, ptr " ++ t "p" ++ ", align 8"
                                   ]
                             ),
                        [(b ++ "_seq", b ++ "_eq") | isVec md]
                      )
                DGather a _ x ->
                  ( ["  " ++ t "okv" ++ " = icmp ult " ++ ty ++ " " ++ val md x ++ ", " ++ tw md i 0]
                      ++ allOf md (t "okv") (t "ok")
                      ++ ["  br i1 " ++ t "ok" ++ ", label %" ++ nm "g" ++ ", label %fail", nm "g" ++ ":"]
                      ++ ( if isVec md
                             then pattern8 (nm "pt") (val md x) ++ load3 (argOf a) (nm "l") (t "pt_seq") (t "pt_eq") (t "pt_0") (val md x) ++ copy md me (t "l")
                             else
                               [ "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ val md x,
                                 "  " ++ me ++ " = load i64, ptr " ++ t "p" ++ ", align 8"
                               ]
                         ),
                    [(t "pt_seq", t "pt_eq") | isVec md]
                  )
                DPlan _ caps xs -> (call md i 0 (length caps) (nm "c") (map (val md) xs) ++ copy md me (t "c"), [])
                DSpread _ _ -> (copy md me (tw md i 0), [])
                DAlias x _ -> (copy md me (val md x), [])
                _ -> ([], [])

        -- a reduction's memory: its eight accumulators, its trees not
        -- yet whole (four levels of eight lanes), and its value once the
        -- lanes are combined
        rmem md i x = "%" ++ pre md ++ "r" ++ show i ++ "_" ++ x
        allocas =
          concat
            [ [ "  " ++ rmem md i "acc" ++ " = alloca [8 x " ++ tyOf md ++ "], align 64",
                "  " ++ rmem md i "stk" ++ " = alloca [32 x " ++ tyOf md ++ "], align 64",
                "  " ++ rmem md i "s" ++ " = alloca " ++ tyOf md ++ ", align 64"
              ]
            | md <- mW ++ [mU, mV, mS],
              (i, DReduceLeaf {}) <- idescs
            ]
        slotP md i arr size name ix = "  " ++ name ++ " = getelementptr [" ++ show (size :: Int) ++ " x " ++ tyOf md ++ "], ptr " ++ rmem md i arr ++ ", i64 0, i64 " ++ ix
        ld md r p = "  " ++ r ++ " = load " ++ tyOf md ++ ", ptr " ++ p ++ ", align 64"
        st md v p = "  store " ++ tyOf md ++ " " ++ v ++ ", ptr " ++ p ++ ", align 64"
        -- f a b by reduction i's function
        rf md i ncaps name a b = call md i 1 ncaps name [a, b]

        redInit md (i, d) = case d of
          DReduceLeaf {} ->
            concat
              [ [slotP md i "acc" 8 (rmem md i ("ia" ++ show l)) (show l), st md (tw md i 0) (rmem md i ("ia" ++ show l))]
              | l <- [0 .. 7 :: Int]
              ]
          _ -> []
        -- at the segment's last whole vector of eight slots: the trees
        -- not yet whole into the accumulators, the biggest first, then the
        -- accumulators' lanes in their tree
        redFinish md (i, d) = case d of
          DReduceLeaf _ _ caps _ _ _ ->
            let p = pre md
                nc = length caps
                nm x = p ++ "r" ++ show i ++ "_f" ++ x
                t x = "%" ++ nm x
                level (l :: Int) =
                  [ "  " ++ t ("b" ++ show l) ++ " = and i64 " ++ t "left" ++ ", " ++ show (2 ^ l :: Int),
                    "  " ++ t ("z" ++ show l) ++ " = icmp eq i64 " ++ t ("b" ++ show l) ++ ", 0",
                    "  br i1 " ++ t ("z" ++ show l) ++ ", label %" ++ nm ("skip" ++ show l) ++ ", label %" ++ nm ("do" ++ show l),
                    nm ("do" ++ show l) ++ ":"
                  ]
                    ++ concat
                      [ [ slotP md i "acc" 8 (t ("ap" ++ sl)) (show lane),
                          slotP md i "stk" 32 (t ("tp" ++ sl)) (show (8 * l + lane)),
                          ld md (t ("a" ++ sl)) (t ("ap" ++ sl)),
                          ld md (t ("t" ++ sl)) (t ("tp" ++ sl))
                        ]
                          ++ rf md i nc (nm ("c" ++ sl)) (t ("a" ++ sl)) (t ("t" ++ sl))
                          ++ [st md (t ("c" ++ sl)) (t ("ap" ++ sl))]
                      | lane <- [0 .. 7 :: Int],
                        let sl = show l ++ "_" ++ show lane
                      ]
                    ++ ["  br label %" ++ nm ("skip" ++ show l), nm ("skip" ++ show l) ++ ":"]
                lanes =
                  concat [[slotP md i "acc" 8 (t ("lp" ++ show l)) (show l), ld md (t ("l" ++ show l)) (t ("lp" ++ show l))] | l <- [0 .. 7 :: Int]]
                    ++ rf md i nc (nm "p04") (t "l0") (t "l4")
                    ++ rf md i nc (nm "p26") (t "l2") (t "l6")
                    ++ rf md i nc (nm "p15") (t "l1") (t "l5")
                    ++ rf md i nc (nm "p37") (t "l3") (t "l7")
                    ++ rf md i nc (nm "p0") (t "p04") (t "p26")
                    ++ rf md i nc (nm "p1") (t "p15") (t "p37")
                    ++ rf md i nc (nm "sv") (t "p0") (t "p1")
                    ++ [st md (t "sv") (rmem md i "s")]
             in [ "  " ++ t "vecs" ++ " = lshr i64 %" ++ ctl md ++ "k8, 3",
                  "  " ++ t "left" ++ " = and i64 " ++ t "vecs" ++ ", 15"
                ]
                  ++ concatMap level [3, 2, 1, 0]
                  ++ lanes
          _ -> []
        -- a slot's value into its reduction: into the binary counter of
        -- its lane (the slot's index mod 8), or after the last whole
        -- vector onto the combined value; into its fold
        redStep md (i, d) = case d of
          DReduceLeaf _ _ caps _ _ xs ->
            let p = pre md
                nc = length caps
                nm x = p ++ "r" ++ show i ++ "_" ++ x
                t x = "%" ++ nm x
                k = "%" ++ ctl md ++ "k"
                x0 = val md (head xs)
                level (l :: Int) cur =
                  [ "  " ++ t ("ix" ++ show l) ++ " = add i64 " ++ t "lane" ++ ", " ++ show (8 * l),
                    slotP md i "stk" 32 (t ("sp" ++ show l)) (t ("ix" ++ show l)),
                    "  " ++ t ("bit" ++ show l) ++ " = and i64 " ++ t "pos" ++ ", " ++ show (2 ^ l :: Int),
                    "  " ++ t ("zb" ++ show l) ++ " = icmp eq i64 " ++ t ("bit" ++ show l) ++ ", 0",
                    "  br i1 " ++ t ("zb" ++ show l) ++ ", label %" ++ nm ("put" ++ show l) ++ ", label %" ++ nm ("car" ++ show l),
                    nm ("put" ++ show l) ++ ":",
                    st md cur (t ("sp" ++ show l)),
                    "  br label %" ++ nm "end",
                    nm ("car" ++ show l) ++ ":",
                    ld md (t ("top" ++ show l)) (t ("sp" ++ show l))
                  ]
                    ++ rf md i nc (nm ("y" ++ show l)) (t ("top" ++ show l)) cur
             in [ "  " ++ t "tl" ++ " = icmp uge i64 " ++ k ++ ", %" ++ ctl md ++ "k8",
                  "  br i1 " ++ t "tl" ++ ", label %" ++ nm "tail" ++ ", label %" ++ nm "ins",
                  nm "tail" ++ ":",
                  ld md (t "s0") (rmem md i "s")
                ]
                  ++ rf md i nc (nm "s1") (t "s0") x0
                  ++ [ st md (t "s1") (rmem md i "s"),
                       "  br label %" ++ nm "end",
                       nm "ins" ++ ":",
                       "  " ++ t "lane" ++ " = and i64 " ++ k ++ ", 7",
                       "  " ++ t "vi" ++ " = lshr i64 " ++ k ++ ", 3",
                       "  " ++ t "pos" ++ " = and i64 " ++ t "vi" ++ ", 15"
                     ]
                  ++ level 0 x0
                  ++ level 1 (t "y0")
                  ++ level 2 (t "y1")
                  ++ level 3 (t "y2")
                  ++ [ slotP md i "acc" 8 (t "ap") (t "lane"),
                       ld md (t "a") (t "ap")
                     ]
                  ++ rf md i nc (nm "an") (t "a") (t "y3")
                  ++ [ st md (t "an") (t "ap"),
                       "  br label %" ++ nm "end",
                       nm "end" ++ ":"
                     ]
          DFoldLeaf _ _ caps kk f xs ->
            let p = pre md
                accs = ["%" ++ p ++ "a" ++ show (i - f + g) | g <- [0 .. kk - 1]]
                name = p ++ "fs" ++ show i
             in call md i 1 (length caps) name (accs ++ map (val md) xs)
                  ++ copy md ("%" ++ p ++ "an" ++ show i) ("%" ++ name)
          _ -> []
        redValue md (i, d) = case d of
          DReduceLeaf {} -> [ld md (val md i) (rmem md i "s")]
          DFoldLeaf {} -> copy md (val md i) ("%" ++ pre md ++ "a" ++ show i)
          _ -> []
        foldPhi md (i, d) = case d of
          DFoldLeaf {} ->
            let p = pre md
             in ["  %" ++ p ++ "a" ++ show i ++ " = phi " ++ tyOf md ++ " [ " ++ tw md i 0 ++ ", %" ++ ctl md ++ "ph ], [ %" ++ p ++ "an" ++ show i ++ ", %" ++ ctl md ++ "klast ]"]
          _ -> []

        exportIR :: Md -> Int -> Export -> [String]
        exportIR md j e =
          let p = pre md
              ty = tyOf md
              t x = "%" ++ p ++ "e" ++ show j ++ "_" ++ x
           in case e of
                ToScratch x _ m ->
                  [ "  " ++ t "i" ++ " = add i64 %i, " ++ show (lane0 md),
                    "  " ++ t "p" ++ " = getelementptr i64, ptr %ed" ++ show j ++ ", i64 " ++ t "i"
                  ]
                    ++ storeV (isVec md) ty (val md x) (t "p") (t "h")
                    -- (no node here has holes: every slot is a value)
                    ++ case m of
                      Nothing -> []
                      Just _
                        | isVec md ->
                            [ "  " ++ t "bi" ++ " = lshr i64 " ++ t "i" ++ ", 3",
                              "  " ++ t "bp" ++ " = getelementptr i8, ptr %em" ++ show j ++ ", i64 " ++ t "bi",
                              "  store i8 -1, ptr " ++ t "bp"
                            ]
                        | otherwise ->
                            [ "  " ++ t "wi" ++ " = lshr i64 " ++ t "i" ++ ", 6",
                              "  " ++ t "bit" ++ " = and i64 " ++ t "i" ++ ", 63",
                              "  " ++ t "wp" ++ " = getelementptr i64, ptr %em" ++ show j ++ ", i64 " ++ t "wi",
                              "  " ++ t "old" ++ " = load i64, ptr " ++ t "wp",
                              "  " ++ t "one" ++ " = shl i64 1, " ++ t "bit",
                              "  " ++ t "new" ++ " = or i64 " ++ t "old" ++ ", " ++ t "one",
                              "  store i64 " ++ t "new" ++ ", ptr " ++ t "wp"
                            ]
                ToArray x a _ ->
                  [ "  " ++ t "o1" ++ " = add i64 %eo" ++ show j ++ ", %base",
                    "  " ++ t "i" ++ " = add i64 %i, " ++ show (lane0 md),
                    "  " ++ t "o2" ++ " = add i64 " ++ t "o1" ++ ", " ++ t "i",
                    "  " ++ t "p" ++ " = getelementptr i64, ptr %d" ++ show (argOf a) ++ ", i64 " ++ t "o2"
                  ]
                    ++ storeV (isVec md) ty (val md x) (t "p") (t "h")
                _ -> []

        roots lo hi md = concat [rootNode md i d | (i, d) <- idescs, i >= lo, i < hi, not (child !! i), not (isRed d)]
        children' md = [(i, childNode md i d) | (i, d) <- idescs, child !! i, i `elem` needed]
        -- a copy's parents' own slots: %<p>vs the first's, and (for
        -- eight) %<p>vss that in every lane
        slotsOf md =
          let p = pre md
           in ( if ctl md == "q"
                  then ["  %" ++ p ++ "vs = add i64 %base, 0"]
                  else ["  %" ++ p ++ "vs0 = add i64 %base, %i", "  %" ++ p ++ "vs = add i64 %" ++ p ++ "vs0, " ++ show (lane0 md)]
              )
                ++ (if isVec md then splat ("%" ++ p ++ "vs") ("%" ++ p ++ "vss") else [])
        -- a group's nodes before the segments, and the segments' length
        -- (%<g>len: the first parent's)
        before mds =
          let g = ctl (head mds)
              md0 = head mds
           in concat [slotsOf md ++ roots 0 firstRed md | md <- mds]
                ++ ( if isVec md0
                       then ["  %" ++ g ++ "len = extractelement " ++ v8 ++ " " ++ val md0 lp ++ ", i64 0"]
                       else copy md0 ("%" ++ g ++ "len") (val md0 lp)
                   )
        -- whether a group's parents' lengths are all the same: %<g>same
        sameLen mds =
          let g = ctl (head mds)
              one md =
                ["  %" ++ pre md ++ "samev = icmp eq " ++ v8 ++ " " ++ val md lp ++ ", %" ++ g ++ "lenv"]
                  ++ allOf md ("%" ++ pre md ++ "samev") ("%" ++ pre md ++ "same1")
              ands = foldl (\(prev, ls) md -> let r = "%" ++ pre md ++ "same2" in (r, ls ++ ["  " ++ r ++ " = and i1 " ++ prev ++ ", %" ++ pre md ++ "same1"])) ("true", []) mds
           in splat ("%" ++ g ++ "len") ("%" ++ g ++ "lenv")
                ++ concatMap one mds
                ++ snd ands
                ++ ["  %" ++ g ++ "same = and i1 " ++ fst ands ++ ", " ++ fst ands]
        -- where a group's reads start, each in bounds; and whether every
        -- one of them lies together across its copy's parents: %<g>pat
        setups mds =
          let g = ctl (head mds)
              flags = [(b ++ "_seq", b ++ "_eq") | md <- mds, isVec md, i <- together, let b = "%" ++ pre md ++ "b" ++ show i]
              one (j :: Int, (s, e)) = ["  %" ++ g ++ "pf" ++ show j ++ " = or i1 " ++ s ++ ", " ++ e]
              ands = foldl (\(prev, ls) j -> let r = "%" ++ g ++ "pa" ++ show j in (r, ls ++ ["  " ++ r ++ " = and i1 " ++ prev ++ ", %" ++ g ++ "pf" ++ show j])) ("true", []) [0 .. length flags - 1]
           in concat [sliceSetup md i d ++ strideSetup md i d | md <- mds, (i, d) <- idescs, i `elem` needed]
                ++ concatMap one (zip [0 ..] flags)
                ++ snd ands
                ++ ["  %" ++ g ++ "pat = and i1 " ++ fst ands ++ ", " ++ fst ands]
        -- the reads whose first indices are a group's (a slice under a
        -- parent's value, a read by a stride)
        together = [i | (i, d) <- idescs, i `elem` needed, case d of DSegSlice _ _ _ (Just _) -> True; DGather {} -> stridden i /= Nothing; _ -> False]
        -- whether every read of the child space is such, or the same for
        -- every parent: then a group can be fast
        fastOk = and [case d of DGather {} -> stridden i /= Nothing; _ -> True | (i, d) <- idescs, child !! i, i `elem` needed]
        -- the segments of a group of parents, slot by slot, then the
        -- nodes after and what is stored (after the group's 'setups')
        segments mds =
          let g = ctl (head mds)
              md0 = head mds
              l x = g ++ x
              v x = "%" ++ g ++ x
              anyReduce = or [True | (_, DReduceLeaf {}) <- idescs]
              rs = [(i, d) | (i, d) <- idescs, isRed d]
              each f = concatMap f mds
           in ["  " ++ v "k8" ++ " = and i64 " ++ v "len" ++ ", -8"]
                ++ each (\md -> concatMap (redInit md) rs)
                ++ [ "  br label %" ++ l "ph",
                     l "ph" ++ ":",
                     "  br label %" ++ l "kl",
                     l "kl" ++ ":",
                     "  " ++ v "k" ++ " = phi i64 [ 0, %" ++ l "ph" ++ " ], [ " ++ v "k1" ++ ", %" ++ l "klast" ++ " ]"
                   ]
                ++ each (\md -> concatMap (foldPhi md) rs)
                ++ ( if anyReduce
                       then
                         [ "  " ++ v "atend" ++ " = icmp eq i64 " ++ v "k" ++ ", " ++ v "k8",
                           "  br i1 " ++ v "atend" ++ ", label %" ++ l "fin" ++ ", label %" ++ l "kc",
                           l "fin" ++ ":"
                         ]
                           ++ each (\md -> concatMap (redFinish md) rs)
                           ++ ["  br label %" ++ l "kc"]
                       else ["  br label %" ++ l "kc"]
                   )
                ++ [ l "kc" ++ ":",
                     "  " ++ v "kend" ++ " = icmp uge i64 " ++ v "k" ++ ", " ++ v "len",
                     "  br i1 " ++ v "kend" ++ ", label %" ++ l "after" ++ ", label %" ++ l "kb",
                     l "kb" ++ ":"
                   ]
                ++ (if isVec md0 then splat (v "k") (v "kv") else [])
                ++ each (\md -> concat [ls | (_, (ls, _)) <- children' md])
                ++ each (\md -> concatMap (redStep md) rs)
                ++ [ "  br label %" ++ l "klast",
                     l "klast" ++ ":",
                     "  " ++ v "k1" ++ " = add i64 " ++ v "k" ++ ", 1",
                     "  br label %" ++ l "kl",
                     l "after" ++ ":"
                   ]
                ++ each (\md -> concatMap (redValue md) rs ++ roots firstRed n md ++ concat (zipWith (exportIR md) [0 ..] exports))

        -- the probe: the first eight parents' nodes and the child
        -- space's first slot; 1 if every read lies together across them
        probe =
          let flags = concat [fs | (_, (_, fs)) <- children' mQ]
              pair (j :: Int) (s, e) = ["  %qf" ++ show j ++ " = or i1 " ++ s ++ ", " ++ e]
              ands = foldl (\(prev, ls) j -> let r = "%qa" ++ show j in (r, ls ++ ["  " ++ r ++ " = and i1 " ++ prev ++ ", %qf" ++ show j])) ("%qsame", []) [0 .. length flags - 1]
           in before [mQ]
                ++ sameLen [mQ]
                ++ [ "  %qempty = icmp eq i64 %qlen, 0",
                     "  %qskip = or i1 %qempty, %qsame",
                     "  br i1 %qsame, label %qgo, label %qno",
                     "qgo:",
                     "  br i1 %qempty, label %qyes, label %qrun",
                     "qrun:",
                     "  %qk = add i64 0, 0",
                     "  %qkv = add " ++ v8 ++ " zeroinitializer, zeroinitializer"
                   ]
                ++ concat [sliceSetup mQ i d ++ strideSetup mQ i d | (i, d) <- idescs, i `elem` needed]
                ++ concat [ls | (_, (ls, _)) <- children' mQ]
                ++ concat (zipWith pair [0 ..] flags)
                ++ snd ands
                ++ [ "  br i1 " ++ fst ands ++ ", label %qyes, label %qno",
                     "qyes:",
                     "  ret i64 1",
                     "qno:",
                     "  ret i64 0"
                   ]

        hoisted =
          concat
            [ concat
                [ [ "  %t" ++ show i ++ "_" ++ show o ++ "p = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + o),
                    "  %t" ++ show i ++ "_" ++ show o ++ " = load i64, ptr %t" ++ show i ++ "_" ++ show o ++ "p"
                  ]
                    ++ splat ("%t" ++ show i ++ "_" ++ show o) ("%tv" ++ show i ++ "_" ++ show o)
                | o <- [0 .. length (ownWords d) - 1]
                ]
                ++ ["  %kp" ++ show i ++ " = getelementptr i64, ptr %k, i64 " ++ show (nodeSlot i + length (ownWords d))]
            | (i, d) <- idescs
            ]
            ++ concat
              [ case e of
                  ToScratch _ _ m ->
                    [ "  %ek" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j),
                      "  %eb" ++ show j ++ " = load ptr, ptr %ek" ++ show j,
                      "  %ed" ++ show j ++ " = getelementptr i8, ptr %eb" ++ show j ++ ", i64 8"
                    ]
                      ++ case m of
                        Nothing -> []
                        Just _ ->
                          [ "  %emk" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j + 1),
                            "  %emb" ++ show j ++ " = load ptr, ptr %emk" ++ show j,
                            "  %em" ++ show j ++ " = getelementptr i8, ptr %emb" ++ show j ++ ", i64 8"
                          ]
                  ToArray {} ->
                    [ "  %ek" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show (exportSlot j),
                      "  %eo" ++ show j ++ " = load i64, ptr %ek" ++ show j
                    ]
                  _ -> []
              | (j, e) <- zip [0 :: Int ..] exports
              ]

        mainFn =
          [ "define i64 @" ++ sym ++ "(" ++ intercalate ", " ["ptr %a" ++ show j | j <- [0 .. maxArrays - 1]] ++ ", ptr noalias readonly %k, i64 %base, i64 %m) {",
            "entry:"
          ]
            ++ allocas
            ++ ["  %d" ++ show j ++ " = getelementptr i8, ptr %a" ++ show j ++ ", i64 8" | j <- [0 .. maxArrays - 1]]
            ++ hoisted
            ++ [ "  %isprobe = icmp eq i64 %m, -1",
                 "  br i1 %isprobe, label %probe, label %ploop",
                 "probe:"
               ]
            ++ probe
            ++ [ "ploop:",
                 "  %i = phi i64 [ 0, %entry ], [ %iw, %wdone ], [ %iu, %udone ], [ %iv, %vdone ], [ %is, %sdone ]",
                 "  %used = phi i64 [ 0, %entry ], [ %usedw, %wdone ], [ %usedu, %udone ], [ %usedv, %vdone ], [ %useds, %sdone ]",
                 "  %pend = icmp sge i64 %i, %m",
                 "  br i1 %pend, label %done, label %pchk",
                 "pchk:",
                 -- a call does so many child slots, then stops at the next
                 -- multiple of 128 parents
                 "  %over = icmp sge i64 %used, " ++ show budget,
                 "  %al = and i64 %i, 127",
                 "  %al0 = icmp eq i64 %al, 0",
                 "  %stop = and i1 %over, %al0",
                 "  br i1 %stop, label %early, label %pgo",
                 "early:",
                 "  ret i64 %i",
                 "pgo:",
                 "  %rem = sub i64 %m, %i",
                 "  %can32 = icmp sge i64 %rem, " ++ show (8 * wide),
                 "  %a32 = and i64 %i, " ++ show (8 * wide - 1),
                 "  %a320 = icmp eq i64 %a32, 0",
                 "  %try32 = and i1 %can32, %a320",
                 "  br i1 %try32, label %" ++ (if fastOk then "wgrp" else "p8") ++ ", label %p8"
               ]
            -- 32 parents, their lengths the same and their reads together
            ++ ( if fastOk
                   then
                     ["wgrp:"]
                       ++ before mW
                       ++ sameLen mW
                       ++ ["  br i1 %wsame, label %wset, label %p8", "wset:"]
                       ++ setups mW
                       ++ ["  br i1 %wpat, label %wrun, label %p8", "wrun:"]
                       ++ segments mW
                       ++ ["  br label %wdone"]
                   else []
               )
            ++ [ "wdone:",
                 "  %iw = add i64 %i, " ++ show (8 * wide),
                 "  %wslots = mul i64 " ++ (if fastOk then "%wlen" else "0") ++ ", " ++ show (8 * wide),
                 "  %usedw = add i64 %used, %wslots",
                 "  br label %ploop",
                 "p8:",
                 "  %can8 = icmp sge i64 %rem, 8",
                 "  %a8 = and i64 %i, 7",
                 "  %a80 = icmp eq i64 %a8, 0",
                 "  %try8 = and i1 %can8, %a80",
                 "  br i1 %try8, label %" ++ (if fastOk then "ugrp" else "vgrp") ++ ", label %sgrp"
               ]
            -- eight, the same
            ++ ( if fastOk
                   then
                     ["ugrp:"]
                       ++ before [mU]
                       ++ sameLen [mU]
                       ++ ["  br i1 %usame, label %uset, label %sgrp", "uset:"]
                       ++ setups [mU]
                       ++ ["  br i1 %upat, label %urun, label %vset0", "urun:"]
                       ++ segments [mU]
                       ++ ["  br label %udone", "vset0:", "  br label %vgrp"]
                   else []
               )
            ++ [ "udone:",
                 "  %iu = add i64 %i, 8",
                 "  %uslots = shl i64 " ++ (if fastOk then "%ulen" else "0") ++ ", 3",
                 "  %usedu = add i64 %used, %uslots",
                 "  br label %ploop",
                 -- eight, with reads that are gathers
                 "vgrp:"
               ]
            ++ before [mV]
            ++ sameLen [mV]
            ++ ["  br i1 %vsame, label %vrun, label %sgrp", "vrun:"]
            ++ setups [mV]
            ++ segments [mV]
            ++ [ "  br label %vdone",
                 "vdone:",
                 "  %iv = add i64 %i, 8",
                 "  %vslots = shl i64 %vlen, 3",
                 "  %usedv = add i64 %used, %vslots",
                 "  br label %ploop",
                 "sgrp:"
               ]
            ++ before [mS]
            ++ setups [mS]
            ++ segments [mS]
            ++ [ "  br label %sdone",
                 "sdone:",
                 "  %is = add i64 %i, 1",
                 "  %useds = add i64 %used, %slen",
                 "  br label %ploop",
                 "fail:",
                 "  ret i64 -1",
                 "done:",
                 "  ret i64 %m",
                 "}"
               ]

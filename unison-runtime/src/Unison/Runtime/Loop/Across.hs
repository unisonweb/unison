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
    runAcross,
  )
where

import Control.Monad (when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (intercalate, nub, nubBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Primitive.ByteArray (mutableByteArrayContents)
import Data.Text qualified as T
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (ptrToWordPtr)
import Foreign.Storable (peekElemOff)
import GHC.ForeignPtr (mallocForeignPtrAlignedBytes)
import Unison.Runtime.Loop.Fuse (Desc (..), Export (..), Src (..), W (..), maxArrays, storeV)
import Unison.Runtime.Loop.Nest (Nested (..), budget, runNested)
import Unison.Runtime.PrimArray (MPrimArr (..))
import Unison.Runtime.PrimArray qualified as P
import Unison.Runtime.PrimArray.Fused (fusedLoop)
import Unison.Runtime.PrimArray.Lambda (PlanInfo (..), planFit, planGivesConst, planIR, planScaledSum)

-- | Whether a walk has such a loop: it isn't one this takes, its loop is
-- being compiled, or here it is.
data Across = NotAcross | AcrossPending | AcrossReady Nested

-- | Whether the run's first eight parents (from slot 0; the caller knows
-- there are eight) read slots that lie together across them, so that
-- this loop suits the run.
probeAcross :: Nested -> IO Bool
probeAcross f = (== 1) <$> runNested f 0 (-1)

-- | The loop over a block of parents (from a base, so many: the number it
-- did, or -1), in the order that keeps what the parents read in the
-- cache.
--
-- The parents often lie in rows (a matrix product's outputs do): the
-- first indices of what they read go up by one along a row, or stay the
-- same, and start again at the next row. Taken in their own order, each
-- row of parents reads the whole of the other array. So a block is taken
-- in strips instead: sixteen parents of a row, then the sixteen under them
-- in the next row, and so on down the block, and only then the next
-- sixteen along. A strip reads the same slots for every row, which stay
-- in the cache. Each parent's result is its own, so the order the parents
-- are done in changes nothing (the loop refuses to take them so when it
-- writes an array it also reads).
--
-- The loop finds the rows' length itself, from the first parents of the
-- run (and finds none when a row's parents read too little for the order
-- to matter). A call of the loop does only so many child slots, as ever, and
-- says where it stopped: the block's results count once every strip is
-- done. The last strip of a row whose length isn't a multiple of sixteen
-- is its last sixteen parents, some for the second time.
--
-- When the segments are long, a strip's reads are still too many for the
-- cache: then each strip is done a stretch of the segments at a time,
-- every row of the block through one stretch before any goes on to the
-- next. A row's accumulators are kept between its stretches (a fold's
-- one, a reduction's eight: a stretch ends where a reduction's trees are
-- whole), so each parent's own order is as it was.
--
-- A block's length is the caller's; when the caller needs the number done
-- to be a multiple of 128 (a reduction or a scan of the results goes by
-- such blocks) the rows taken are fewer, to make it so.
runAcross :: Nested -> Bool -> IO (Int -> Int -> IO Int)
runAcross f free = do
  -- the rows' length (0: none; -1: not looked for yet), a parent that
  -- starts a row, the segments' length, and the vectors a row keeps
  -- between stretches
  rowLen <- newIORef (-1 :: Int)
  rowAt <- newIORef (0 :: Int)
  segLen <- newIORef (0 :: Int)
  rowKeeps <- newIORef (0 :: Int)
  kept <- newIORef Nothing
  ctl <- mallocForeignPtrArray 9 :: IO (ForeignPtr Int64)
  let ask ws m = withForeignPtr ctl \c -> do
        pokeArray c (map fromIntegral ws)
        runNested f (fromIntegral (ptrToWordPtr c)) m
      -- room for so many rows' accumulators
      keeps rows vecs = do
        let bytes = max 64 (rows * vecs * 64)
        readIORef kept >>= \case
          Just (fp, cap) | cap >= bytes -> pure fp
          _ -> do
            fp <- mallocForeignPtrAlignedBytes bytes 64 :: IO (ForeignPtr Word64)
            fp <$ writeIORef kept (Just (fp, bytes))
      strips base rows r = do
        len <- readIORef segLen
        vecs <- readIORef rowKeeps
        let stretch = if len >= stretchFrom then stretchSlots else 0
        st <- keeps (if stretch > 0 then rows else 0) vecs
        withForeignPtr st \sp -> do
          let go =
                -- (the loop keeps its place in the block's words)
                withForeignPtr ctl (\c -> runNested f (fromIntegral (ptrToWordPtr c)) (-2)) >>= \case
                  0 -> go
                  1 -> pure (rows * r)
                  -2 -> writeIORef rowLen 0 >> runNested f base (rows * r)
                  _ -> pure (-1)
          withForeignPtr ctl \c -> pokeArray c (map fromIntegral [base, r, rows, 0, 0, 0, stretch, len, fromIntegral (ptrToWordPtr sp)])
          go
  pure \base m -> do
    r0 <- readIORef rowLen
    r <-
      if r0 >= 0 || m < 32
        then pure r0
        else do
          found <- ask [base, min m 65536, 0, 0] (-3)
          let r' = if found >= 16 then found else 0
          when (r' > 0) do
            withForeignPtr ctl \c -> do
              writeIORef segLen . fromIntegral =<< peekElemOff c 2
              writeIORef rowKeeps . fromIntegral =<< peekElemOff c 3
          writeIORef rowLen r'
          writeIORef rowAt base
          pure r'
    at <- readIORef rowAt
    let rows0 = if r > 0 then m `div` r else 0
        -- so that the number done is a multiple of 128, or all of them
        unit = 128 `div` gcd r 128
        rows
          | free || rows0 * r == m = rows0
          | otherwise = rows0 - rows0 `mod` unit
    if r > 0 && rows >= 2 && (base - at) `mod` r == 0
      then strips base rows r
      else runNested f base m

-- | Which copy of the nodes: for eight parents (a vector) or one; the
-- group it is in, which names the loop over the segments (thirty-two
-- parents are four copies in one group, so that four accumulators are in
-- flight at once); its own names; and where its parents start in the
-- group.
-- A copy that is fast is of a group every read of which lies together
-- across its parents (found before its segments): its loads are of a
-- vector or of one word, and it has no gather to keep indices for.
data Md = Md {vecM :: Bool, fastM :: Bool, ctl :: String, pre :: String, lane0 :: Int, inst :: String, known :: [(Int, Bool)]}

-- A copy's nodes of the child space can be made more than once, for
-- different slots of the segments (a reduction's round, below): 'inst'
-- then names which, in the names of those nodes and of their slot. And
-- 'known' says, for the reads it lists, whether a read is of a vector
-- (eight slots in a row) or of one slot for every parent, where the code
-- is for one of the two and doesn't ask.
--

-- | A group of 32 parents' four copies, fast; of eight, fast; of eight,
-- with gathers; one parent; and the probe's eight.
mW :: [Md]
mW = [Md True True "w" ("w" ++ show u) (8 * u) "" [] | u <- [0 .. wide - 1]]

-- | Segments this long are done a stretch of so many slots at a time
-- ('runAcross'): a strip's part of a stretch is then in the first level
-- cache whatever the segments' length. A multiple of 128, where a
-- reduction's trees are whole.
stretchFrom, stretchSlots :: Int
stretchFrom = 256
stretchSlots = 128

-- | The child slots under a row of parents from which a block is taken
-- in strips ('runAcross'): the first level cache's worth of words.
stripSlots :: Int
stripSlots = 16384

-- | How many vectors of eight parents a wide group is.
wide :: Int
wide = 2

mU, mV, mS, mQ, mY :: Md
mU = Md True True "u" "u" 0 "" []
mV = Md True False "v" "v" 0 "" []
mS = Md False False "s" "s" 0 "" []
mQ = Md True False "q" "q" 0 "" []

-- | One parent, to find the rows' length.
mY = Md False False "y" "y" 0 "" []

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
      DOrElse a _ -> cs !! a
      DTagged _ _ x -> cs !! x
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
      DPlan p _ xs -> piFusable p && all (< i) xs && not (null xs) && not (any (child !!) xs)
      DSpread (Just _) x -> x < i
      DAlias x [] -> x < i
      DFoldLeaf _ p _ k f xs ->
        piFusable p
          && all (\x -> x < i && child !! x) xs
          && not (null xs)
          && k >= 1
          && f < k
          && f <= i
          -- its words are together, in order
          && and [case drop (i - f + g) descs of DFoldLeaf _ _ _ k' g' _ : _ -> k' == k && g' == g; _ -> False | g <- [0 .. k - 1]]
      DReduceLeaf _ p _ 1 0 [x] -> piFusable p && x < i && child !! x
      _ -> False
    childOk i = \case
      DExpand p -> early p
      DChildIota -> True
      DBroadcast p c -> early p && c < i
      DSegSlice _ _ _ mp -> maybe True early mp
      DGather _ _ x -> x < i
      DPlan p _ xs -> piFusable p && all (\x -> x < i && child !! x) xs && not (null xs)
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
    val md j = "%" ++ pre md ++ (if child !! j then inst md else "") ++ "n" ++ show j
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
          vs = case planOf =<< listToMaybe (drop i descs) of
            Just p -> planFit (piPlan p) (zero md) ([tw md i (o + c) | c <- [0 .. ncaps - 1]] ++ args)
            Nothing -> []
       in [ "  %" ++ name ++ "_r = call " ++ rty ++ " @" ++ fnName sym i ++ (if isVec md then "_vbody(" else "_body(") ++ intercalate ", " [ty ++ " " ++ v | v <- vs] ++ ", ptr %kp" ++ show i ++ ")",
            "  %" ++ name ++ "_f = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 1",
            "  br i1 %" ++ name ++ "_f, label %fail, label %" ++ name ++ "_ok",
            name ++ "_ok:",
            "  %" ++ name ++ " = extractvalue " ++ rty ++ " %" ++ name ++ "_r, 0"
          ]
    -- a load of a word a lane at the indices (a vector): one load of
    -- eight when they are eight in a row from i0 (seq), one word in every
    -- lane when they are all i0 (eq), else a gather. The value %<name>.
    load3 :: Int -> String -> String -> String -> String -> String -> Maybe (String, String) -> [String]
    load3 a name seqF eqF i0 idx lanes =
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
             name ++ "_g:"
           ]
        ++ ( case lanes of
               -- each parent's slot from its own first index (a word
               -- each, kept from the group's start) and the offset: eight
               -- loads, no address taken out of a vector
               Just (bl, off) ->
                 concat
                   [ [ "  %" ++ name ++ "_gi" ++ sl ++ " = add i64 " ++ bl ++ sl ++ ", " ++ off,
                       "  %" ++ name ++ "_gq" ++ sl ++ " = getelementptr i64, ptr %d" ++ show a ++ ", i64 %" ++ name ++ "_gi" ++ sl,
                       "  %" ++ name ++ "_gw" ++ sl ++ " = load i64, ptr %" ++ name ++ "_gq" ++ sl ++ ", align 8",
                       "  %" ++ name ++ "_gx" ++ sl ++ " = insertelement " ++ v8 ++ " " ++ (if l == 0 then "poison" else "%" ++ name ++ "_gx" ++ show (l - 1)) ++ ", i64 %" ++ name ++ "_gw" ++ sl ++ ", i64 " ++ sl
                     ]
                   | l <- [0 .. 7 :: Int],
                     let sl = show l
                   ]
                   ++ ["  %" ++ name ++ "_gv = add " ++ v8 ++ " %" ++ name ++ "_gx7, zeroinitializer"]
               Nothing ->
                 [ "  %" ++ name ++ "_gp = getelementptr i64, ptr %d" ++ show a ++ ", " ++ v8 ++ " " ++ idx,
                   "  %" ++ name ++ "_gv = call " ++ v8 ++ " @llvm.masked.gather.v8i64.v8p0(<8 x ptr> %" ++ name ++ "_gp, i32 8, <8 x i1> splat (i1 true), " ++ v8 ++ " zeroinitializer)"
                 ]
           )
        ++ [ "  br label %" ++ name ++ "_j",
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
    -- the same where which of the two is known as the code is made
    load1 :: Int -> String -> Bool -> String -> [String]
    load1 a name isSeq i0
      | isSeq =
          [ "  %" ++ name ++ "_sp = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
            "  %" ++ name ++ " = load " ++ v8 ++ ", ptr %" ++ name ++ "_sp, align 8"
          ]
      | otherwise =
          [ "  %" ++ name ++ "_ep = getelementptr i64, ptr %d" ++ show a ++ ", i64 " ++ i0,
            "  %" ++ name ++ "_ew = load i64, ptr %" ++ name ++ "_ep, align 8"
          ]
            ++ splat ("%" ++ name ++ "_ew") ("%" ++ name)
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
                     "declare { i64, i1 } @llvm.umul.with.overflow.i64(i64, i64)",
                     "declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)"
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
                  ++ (if isVec md then pattern8 (p ++ "b" ++ show i) b ++ laneBases b else [])
          _ -> []

        -- each parent's first index, a word each (for a read that is
        -- neither of a vector nor of one slot)
        laneBases b = ["  " ++ b ++ "_ln" ++ show l ++ " = extractelement " ++ v8 ++ " " ++ b ++ ", i64 " ++ show l | l <- [0 .. 7 :: Int]]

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
                  ++ (if isVec md then pattern8 (p ++ "b" ++ show i) b ++ laneBases b else [])
          _ -> []

        -- a node of the child space at the slot %<p>k of every parent's
        -- segment; and (for eight parents) whether what it reads lies
        -- together across them
        childNode md i d =
          let p = pre md
              ty = tyOf md
              me = val md i
              nm x = p ++ inst md ++ "n" ++ show i ++ "_" ++ x
              t x = "%" ++ nm x
              k = "%" ++ ctl md ++ inst md ++ "k"
              kv = if isVec md then "%" ++ ctl md ++ inst md ++ "kv" else k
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
                                 then maybe (load2 (argOf a) (nm "l") (b ++ "_seq") (t "i0")) (\sq -> load1 (argOf a) (nm "l") sq (t "i0")) (lookup i (known md))
                                 else
                                   ["  " ++ t "idx" ++ " = add " ++ v8 ++ " " ++ b ++ ", " ++ kv]
                                     ++ load3 (argOf a) (nm "l") (b ++ "_seq") (b ++ "_eq") (t "i0") (t "idx") (Just (b ++ "_ln", k))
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
                                            then maybe (load2 (argOf a) (nm "l") (b ++ "_seq") (t "i0")) (\sq -> load1 (argOf a) (nm "l") sq (t "i0")) (lookup i (known md))
                                            else
                                              splat (t "off") (t "offv")
                                                ++ ["  " ++ t "idx" ++ " = add " ++ v8 ++ " " ++ b ++ ", " ++ t "offv"]
                                                ++ load3 (argOf a) (nm "l") (b ++ "_seq") (b ++ "_eq") (t "i0") (t "idx") (Just (b ++ "_ln", t "off"))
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
                             then pattern8 (nm "pt") (val md x) ++ load3 (argOf a) (nm "l") (t "pt_seq") (t "pt_eq") (t "pt_0") (val md x) Nothing ++ copy md me (t "l")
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

        -- what a wide group keeps of each row of parents between two
        -- stretches of its segments (a block in strips whose segments are
        -- long: 'runAcross'): a fold's accumulator, a reduction's eight
        -- (its trees are whole at a multiple of 128 slots). In vectors of
        -- eight words, each copy's and node's place in a row's.
        stPlaces =
          let items = [((pre md, i), case d of DReduceLeaf {} -> 8; _ -> 1 :: Int) | md <- mW, (i, d) <- idescs, isRed d]
           in zip (map fst items) (scanl (+) 0 (map snd items))
        rowVecs = sum [case d of DReduceLeaf {} -> 8; _ -> 1 :: Int | _ <- mW, (_, d) <- idescs, isRed d]
        stPtr md i o name = "  " ++ name ++ " = getelementptr i8, ptr %wstate, i64 " ++ show (64 * (o + fromMaybe 0 (lookup (pre md, i) stPlaces)))
        -- (a reduction's are the call's own while it runs, so that the
        -- compiler knows nothing else is there: copied out and back)
        accCopy md i out =
          concat
            [ let a = rmem md i ("c" ++ (if out then "o" else "i") ++ show lane)
               in [ slotP md i "acc" 8 (a ++ "a") (show lane),
                    stPtr md i lane (a ++ "s")
                  ]
                    ++ ( if out
                           then [ld md (a ++ "v") (a ++ "a"), st md (a ++ "v") (a ++ "s")]
                           else [ld md (a ++ "v") (a ++ "s"), st md (a ++ "v") (a ++ "a")]
                       )
            | lane <- [0 .. 7 :: Int]
            ]
        -- a fold's accumulator kept, and taken up again
        foldKeep md (i, d) = case d of
          DFoldLeaf {} ->
            let pp = "%" ++ pre md ++ "ak" ++ show i
             in [stPtr md i 0 pp, "  store " ++ tyOf md ++ " %" ++ pre md ++ "a" ++ show i ++ ", ptr " ++ pp ++ ", align 64"]
          DReduceLeaf {} -> accCopy md i True
          _ -> []
        foldTake md (i, d) = case d of
          DFoldLeaf {} ->
            let pp = "%" ++ pre md ++ "at" ++ show i
             in [stPtr md i 0 pp, "  %" ++ pre md ++ "as" ++ show i ++ " = load " ++ tyOf md ++ ", ptr " ++ pp ++ ", align 64"]
          DReduceLeaf {} -> accCopy md i False
          _ -> []
        foldFirst md (i, d) = case d of
          DFoldLeaf {} -> ["  %" ++ pre md ++ "ai" ++ show i ++ " = phi " ++ tyOf md ++ " [ " ++ tw md i 0 ++ ", %winit ], [ %" ++ pre md ++ "as" ++ show i ++ ", %wtake ]"]
          _ -> []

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
        redFinish trees md (i, d) = case d of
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
                  -- (none when the whole vectors went by trees)
                  ++ (if trees then [] else concatMap level [3, 2, 1, 0])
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
                first = if ctl md == "w" then "%" ++ p ++ "ai" ++ show i else tw md i 0
             in ["  %" ++ p ++ "a" ++ show i ++ " = phi " ++ tyOf md ++ " [ " ++ first ++ ", %" ++ ctl md ++ "ph ], [ %" ++ p ++ "an" ++ show i ++ ", %" ++ ctl md ++ "klast ]"]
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
                    -- (no node here has gaps: every slot is a value)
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
           in ( case ctl md of
                  "q" -> ["  %" ++ p ++ "vs = add i64 %base0, 0"]
                  "y" -> ["  %" ++ p ++ "vs = add i64 %ybase, %yp"]
                  _ -> ["  %" ++ p ++ "vs0 = add i64 %base, %i", "  %" ++ p ++ "vs = add i64 %" ++ p ++ "vs0, " ++ show (lane0 md)]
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
              wideG = g == "w"
              -- A reduction's whole round (sixteen vectors of eight
              -- slots, 128 slots) without its counter: a lane at a time,
              -- the lane's sixteen slots combined in their tree as they
              -- are made, so that the partial trees (four at most) are
              -- the loop's own values, and then into the lane's
              -- accumulator. The same tree as a slot at a time builds;
              -- only which lane's is worked on first differs. For groups
              -- whose reads are all together, and no fold (a fold wants
              -- its slots in order).
              rounds = anyReduce && fastM md0 && isVec md0 && and [case d of DReduceLeaf {} -> True; _ -> False | (_, d) <- rs]
              -- (a variant x of the round's code is for one way the
              -- group's reads lie: 'known')
              leafMd x kn md u = md {inst = "z" ++ x ++ "_" ++ show (u :: Int) ++ "_", known = kn}
              -- (a slot's index is the group's, made once for its copies:
              -- the u-th vector from the slot kb, the lane rl)
              leafK x kb rl u =
                let kn = "%" ++ g ++ inst (leafMd x [] md0 u) ++ "k"
                 in [ "  " ++ kn ++ "a = add i64 " ++ kb ++ ", " ++ show (8 * u),
                      "  " ++ kn ++ " = add i64 " ++ kn ++ "a, " ++ rl
                    ]
                      ++ splat kn (kn ++ "v")
              -- a copy's tree of so many slots from the u-th of the lane:
              -- the code, and its value for each of the copy's reductions
              tree :: String -> [(Int, Bool)] -> Md -> Int -> Int -> ([String], [(Int, String)])
              tree x kn md 1 u = (concat [ls | (_, (ls, _)) <- children' (leafMd x kn md u)], [(i, val (leafMd x kn md u) y) | (i, DReduceLeaf _ _ _ _ _ (y : _)) <- rs])
              tree x kn md m u =
                let (c1, as) = tree x kn md (m `div` 2) u
                    (c2, bs) = tree x kn md (m `div` 2) (u + m `div` 2)
                    name i = pre md ++ "z" ++ x ++ "_" ++ show i ++ "_t" ++ show m ++ "_" ++ show u
                    comb = concat [rf md i (length caps) (name i) (fromMaybe "" (lookup i as)) (fromMaybe "" (lookup i bs)) | (i, DReduceLeaf _ _ caps _ _ _) <- rs]
                 in (c1 ++ c2 ++ comb, [(i, "%" ++ name i) | (i, DReduceLeaf {}) <- rs])
              -- a copy's lane: its tree of m vectors, into the lane's
              -- accumulators
              laneOf x kn m rl md =
                let (tc, tv) = tree x kn md m 0
                 in tc
                      ++ concat
                        [ let a = rmem md i ("ra" ++ x)
                              nw = pre md ++ "z" ++ x ++ "_" ++ show i ++ "_ran"
                           in [slotP md i "acc" 8 (a ++ "p") rl, ld md (a ++ "v") (a ++ "p")]
                                ++ rf md i (length caps) nw (a ++ "v") (fromMaybe "" (lookup i tv))
                                ++ [st md ("%" ++ nw) (a ++ "p")]
                        | (i, DReduceLeaf _ _ caps _ _ _) <- rs
                        ]
              -- the eight lanes of m vectors from the slot kb (entered
              -- from the block ent; leaves to the block out)
              lanes x kn m kb ent out =
                [ l ("lane" ++ x) ++ ":",
                  "  " ++ v ("rl" ++ x) ++ " = phi i64 [ 0, %" ++ ent ++ " ], [ " ++ v ("rl1" ++ x) ++ ", %" ++ l ("lanelast" ++ x) ++ " ]"
                ]
                  ++ concatMap (leafK x kb (v ("rl" ++ x))) [0 .. m - 1]
                  ++ each (laneOf x kn m (v ("rl" ++ x)))
                  ++ [ "  br label %" ++ l ("lanelast" ++ x),
                       l ("lanelast" ++ x) ++ ":",
                       "  " ++ v ("rl1" ++ x) ++ " = add i64 " ++ v ("rl" ++ x) ++ ", 1",
                       "  " ++ v ("rld" ++ x) ++ " = icmp eq i64 " ++ v ("rl1" ++ x) ++ ", 8",
                       "  br i1 " ++ v ("rld" ++ x) ++ ", label %" ++ out ++ ", label %" ++ l ("lane" ++ x)
                     ]
              -- every whole vector by one variant, from the slot given:
              -- the whole rounds, then what is left of the whole vectors
              -- in trees of eight, four, two and one, each into the
              -- accumulators (as reduce's order has them)
              variant from x kn =
                [ l ("rloop" ++ x) ++ ":",
                  "  " ++ v ("rk" ++ x) ++ " = phi i64 [ " ++ from ++ ", %" ++ l "rsw" ++ " ], [ " ++ v ("kr" ++ x) ++ ", %" ++ l ("rdone" ++ x) ++ " ]",
                  "  " ++ v ("rn" ++ x) ++ " = add i64 " ++ v ("rk" ++ x) ++ ", 128",
                  "  " ++ v ("rfit" ++ x) ++ " = icmp ule i64 " ++ v ("rn" ++ x) ++ ", " ++ v "rlim",
                  "  br i1 " ++ v ("rfit" ++ x) ++ ", label %" ++ l ("lane" ++ x) ++ ", label %" ++ l ("down" ++ x ++ "d8")
                ]
                  ++ lanes x kn 16 (v ("rk" ++ x)) (l ("rloop" ++ x)) (l ("rdone" ++ x))
                  ++ [ l ("rdone" ++ x) ++ ":",
                       "  " ++ v ("kr" ++ x) ++ " = add i64 " ++ v ("rk" ++ x) ++ ", 128",
                       "  br label %" ++ l ("rloop" ++ x)
                     ]
                  ++ concat
                    [ let y = x ++ "d" ++ show m
                          kin = if m == 8 then v ("rk" ++ x) else v ("sk" ++ x ++ "d" ++ show (2 * m))
                       in [ l ("down" ++ y) ++ ":",
                            "  " ++ v ("sn" ++ y) ++ " = add i64 " ++ kin ++ ", " ++ show (8 * m),
                            "  " ++ v ("sfit" ++ y) ++ " = icmp ule i64 " ++ v ("sn" ++ y) ++ ", " ++ v "rlim",
                            "  br i1 " ++ v ("sfit" ++ y) ++ ", label %" ++ l ("lane" ++ y) ++ ", label %" ++ l ("next" ++ y)
                          ]
                            ++ lanes y kn m kin (l ("down" ++ y)) (l ("did" ++ y))
                            ++ [ l ("did" ++ y) ++ ":",
                                 "  br label %" ++ l ("next" ++ y),
                                 l ("next" ++ y) ++ ":",
                                 "  " ++ v ("sk" ++ y) ++ " = phi i64 [ " ++ kin ++ ", %" ++ l ("down" ++ y) ++ " ], [ " ++ v ("sn" ++ y) ++ ", %" ++ l ("did" ++ y) ++ " ]",
                                 "  br label %" ++ l (if m == 1 then "rest" else "down" ++ x ++ "d" ++ show (m `div` 2))
                               ]
                    | m <- [8, 4, 2, 1 :: Int]
                    ]
              -- the ways a group's reads can lie that have code of their
              -- own (every copy's the same; up to two reads), and the code
              -- that asks at each read for the rest
              ways = if wideG && length together <= 2 then sequence [[(i, False), (i, True)] | i <- together] else []
              wayNo kn = sum [2 ^ j | (j, (_, True)) <- zip [0 :: Int ..] kn] :: Int
              -- which way this group's reads lie: its number, or one past
              -- the last when its copies differ
              whichWay =
                let flag md i = "%" ++ pre md ++ "b" ++ show i ++ "_seq"
                    agree = [(v ("rag" ++ show j ++ "_" ++ show c), flag md0 i, flag md i) | (j, i) <- zip [0 :: Int ..] together, (c, md) <- zip [0 :: Int ..] (drop 1 mds)]
                    eqs = ["  " ++ r ++ " = icmp eq i1 " ++ a ++ ", " ++ b | (r, a, b) <- agree]
                    ands = foldl (\(prev, ls) (j, (r, _, _)) -> let o = v ("raa" ++ show j) in (o, ls ++ ["  " ++ o ++ " = and i1 " ++ prev ++ ", " ++ r])) ("true", []) (zip [0 :: Int ..] agree)
                    bits = concat [["  " ++ v ("rb" ++ show j) ++ " = zext i1 " ++ flag md0 i ++ " to i64", "  " ++ v ("rs" ++ show j) ++ " = shl i64 " ++ v ("rb" ++ show j) ++ ", " ++ show j] | (j, i) <- zip [0 :: Int ..] together]
                    sums = foldl (\(prev, ls) j -> let o = v ("rp" ++ show j) in (o, ls ++ ["  " ++ o ++ " = or i64 " ++ prev ++ ", " ++ v ("rs" ++ show j)])) ("0", []) [0 .. length together - 1]
                 in eqs
                      ++ snd ands
                      ++ bits
                      ++ snd sums
                      ++ ["  " ++ v "rway" ++ " = select i1 " ++ fst ands ++ ", i64 " ++ fst sums ++ ", i64 " ++ show (length ways)]
              -- the whole rounds, before the slots that are left (a
              -- stretch starts at a round's start)
              roundCode from =
                (if null ways then [] else whichWay)
                  ++ [ "  br label %" ++ l "rsw",
                       l "rsw" ++ ":",
                       if null ways
                         then "  br label %" ++ l "rloopg"
                         else "  switch i64 " ++ v "rway" ++ ", label %" ++ l "rloopg" ++ " [ " ++ unwords ["i64 " ++ show (wayNo kn) ++ ", label %" ++ l ("rloop" ++ show (wayNo kn)) | kn <- ways] ++ " ]"
                     ]
                  ++ concat [variant from (show (wayNo kn)) kn | kn <- ways]
                  ++ variant from "g" []
                  ++ [ l "rest" ++ ":",
                       "  " ++ v "rk" ++ " = phi i64 " ++ intercalate ", " ["[ " ++ v ("sk" ++ x ++ "d1") ++ ", %" ++ l ("next" ++ x ++ "d1") ++ " ]" | x <- map (show . wayNo) ways ++ ["g"]]
                     ]
           in ["  " ++ v "k8" ++ " = and i64 " ++ v "len" ++ ", -8"]
                ++ ( if wideG
                       then
                         -- the slots this call does of the segments: all,
                         -- or the next stretch, from where the last ended
                         [ "  %wks0 = add i64 %k0, %K",
                           "  %wks1 = icmp ult i64 %wks0, %wlen",
                           "  %wksm = select i1 %wks1, i64 %wks0, i64 %wlen",
                           "  %wkstop = select i1 %chunked, i64 %wksm, i64 %wlen",
                           "  %wnotlast = icmp ult i64 %wkstop, %wlen",
                           -- (the last whole vector is the last stretch's)
                           "  %wk8x = select i1 %wnotlast, i64 -1, i64 %wk8",
                           -- (whole rounds end with the stretch, or with
                           -- the last whole vector)
                           "  %wrlim = select i1 %wnotlast, i64 %wkstop, i64 %wk8",
                           "  %wk0is0 = icmp eq i64 %k0, 0",
                           "  br i1 %wk0is0, label %winit, label %wtake",
                           "wtake:"
                         ]
                           ++ each (\md -> concatMap (foldTake md) rs)
                           ++ ["  br label %wph", "winit:"]
                           ++ each (\md -> concatMap (redInit md) rs)
                           ++ ["  br label %wph", "wph:"]
                           ++ each (\md -> concatMap (foldFirst md) rs)
                       else
                         each (\md -> concatMap (redInit md) rs)
                           ++ [ "  " ++ v "rlim" ++ " = add i64 " ++ v "k8" ++ ", 0",
                                "  br label %" ++ l "ph",
                                l "ph" ++ ":"
                              ]
                   )
                ++ (if rounds then roundCode (if wideG then "%k0" else "0") else [])
                ++ [ "  br label %" ++ l "kl",
                     l "kl" ++ ":",
                     "  " ++ v "k" ++ " = phi i64 [ " ++ (if rounds then v "rk" else if wideG then "%k0" else "0") ++ ", %" ++ l (if rounds then "rest" else "ph") ++ " ], [ " ++ v "k1" ++ ", %" ++ l "klast" ++ " ]"
                   ]
                ++ each (\md -> concatMap (foldPhi md) rs)
                ++ ( if anyReduce
                       then
                         [ "  " ++ v "atend" ++ " = icmp eq i64 " ++ v "k" ++ ", " ++ (if wideG then "%wk8x" else v "k8"),
                           "  br i1 " ++ v "atend" ++ ", label %" ++ l "fin" ++ ", label %" ++ l "kc",
                           l "fin" ++ ":"
                         ]
                           ++ each (\md -> concatMap (redFinish rounds md) rs)
                           ++ ["  br label %" ++ l "kc"]
                       else ["  br label %" ++ l "kc"]
                   )
                ++ [ l "kc" ++ ":",
                     "  " ++ v "kend" ++ " = icmp uge i64 " ++ v "k" ++ ", " ++ (if wideG then "%wkstop" else v "len"),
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
                ++ ( if wideG
                       then
                         -- a stretch that isn't the last: the accumulators
                         -- kept, nothing stored
                         ["  br i1 %wnotlast, label %wkeep, label %wlast", "wkeep:"]
                           ++ each (\md -> concatMap (foldKeep md) rs)
                           ++ ["  br label %wdone", "wlast:"]
                       else []
                   )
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

        -- whether a block's parents can be taken in strips: every read
        -- has a first index that is a group's, and nothing the loop
        -- writes is read
        tileable =
          fastOk
            && not (null together)
            && and [not (P.sameMPrimArr a b) | ToArray _ a _ <- exports, b <- [x | DSlice x _ <- descs] ++ [x | DGather x _ _ <- descs] ++ [x | DSegSlice x _ _ _ <- descs]]
        -- the rows' length: the parents from the first (of the block at
        -- %base0: its base, and how many to look at) whose reads' first
        -- indices each go up by one a parent or stay the same; a row's
        -- length if those that go up are back where they began at the
        -- parent after, else 0
        period
          | not tileable = ["  ret i64 0"]
          | otherwise =
              let rd = zip [0 :: Int ..] together
                  phis (j, _) =
                    [ "  %yf" ++ show j ++ " = phi i64 [ 0, %period ], [ %yf" ++ show j ++ "n, %ynext ]",
                      "  %yk" ++ show j ++ " = phi i64 [ 0, %period ], [ %yk" ++ show j ++ "n, %ynext ]"
                    ]
                  chk (j, i) =
                    let x = show j
                        b = "%yb" ++ show i
                     in [ "  %yd" ++ x ++ " = sub i64 " ++ b ++ ", %yf" ++ x,
                          "  %yf" ++ x ++ "n = select i1 %yis0, i64 " ++ b ++ ", i64 %yf" ++ x,
                          "  %yk" ++ x ++ "n = select i1 %yis1, i64 %yd" ++ x ++ ", i64 %yk" ++ x,
                          "  %ye" ++ x ++ " = mul i64 %yk" ++ x ++ "n, %yp",
                          "  %yo" ++ x ++ " = icmp eq i64 %yd" ++ x ++ ", %ye" ++ x,
                          "  %ys" ++ x ++ " = icmp ult i64 %yk" ++ x ++ "n, 2",
                          "  %yg" ++ x ++ " = and i1 %yo" ++ x ++ ", %ys" ++ x,
                          "  %yz" ++ x ++ " = icmp eq i64 %yd" ++ x ++ ", 0",
                          "  %yc" ++ x ++ " = icmp eq i64 %yk" ++ x ++ "n, 0",
                          "  %yr" ++ x ++ " = or i1 %yz" ++ x ++ ", %yc" ++ x
                        ]
                  allOf' nm name = foldl (\(prev, ls) (j, _) -> let r = "%" ++ name ++ show j in (r, ls ++ ["  " ++ r ++ " = and i1 " ++ prev ++ ", %" ++ nm ++ show j])) ("true", []) rd
                  goes = allOf' "yg" "yga"
                  back = allOf' "yr" "yra"
               in [ "  %ycb = inttoptr i64 %base0 to ptr",
                    "  %ybase = load i64, ptr %ycb",
                    "  %ylp = getelementptr i64, ptr %ycb, i64 1",
                    "  %ylim = load i64, ptr %ylp",
                    "  br label %yloop",
                    "yloop:",
                    "  %yp = phi i64 [ 0, %period ], [ %yp1, %ynext ]"
                  ]
                    ++ concatMap phis rd
                    ++ [ "  %yend = icmp sge i64 %yp, %ylim",
                         "  br i1 %yend, label %ynone, label %ybody",
                         "ybody:"
                       ]
                    ++ before [mY]
                    ++ setups [mY]
                    ++ [ "  %yis0 = icmp eq i64 %yp, 0",
                         "  %yis1 = icmp eq i64 %yp, 1"
                       ]
                    ++ concatMap chk rd
                    ++ snd goes
                    ++ snd back
                    ++ [ "  %ygo = or i1 %yis0, " ++ fst goes,
                         "  br i1 %ygo, label %ynext, label %ybreak",
                         "ynext:",
                         "  %yp1 = add i64 %yp, 1",
                         "  br label %yloop",
                         "ybreak:",
                         -- (what a row's parents read in all is at least
                         -- so many slots: less is in the first level
                         -- cache whatever the order)
                         "  %yfoot = mul i64 %yp, %ylen",
                         "  %ybig = icmp uge i64 %yfoot, " ++ show stripSlots,
                         "  %yper = and i1 " ++ fst back ++ ", %ybig",
                         "  %yres = select i1 %yper, i64 %yp, i64 0",
                         -- the segments' length, and what a row keeps
                         -- between stretches (in vectors)
                         "  %ylenp = getelementptr i64, ptr %ycb, i64 2",
                         "  store i64 %ylen, ptr %ylenp",
                         "  %yrvp = getelementptr i64, ptr %ycb, i64 3",
                         "  store i64 " ++ show rowVecs ++ ", ptr %yrvp",
                         "  ret i64 %yres",
                         "ynone:",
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
          [ "define i64 @" ++ sym ++ "(" ++ intercalate ", " ["ptr %a" ++ show j | j <- [0 .. maxArrays - 1]] ++ ", ptr noalias readonly %k, i64 %base0, i64 %m) {",
            "entry:"
          ]
            ++ allocas
            ++ ["  %d" ++ show j ++ " = getelementptr i8, ptr %a" ++ show j ++ ", i64 8" | j <- [0 .. maxArrays - 1]]
            ++ hoisted
            -- what is asked: the probe (-1), a block in strips (-2: its
            -- words are at %base0), the rows' length (-3), or so many
            -- parents from the base in their order
            ++ [ "  switch i64 %m, label %plain [ i64 -1, label %probe i64 -2, label %tin i64 -3, label %period ]",
                 "probe:"
               ]
            ++ probe
            ++ ["period:"]
            ++ period
            -- a block in strips: its base, its rows' length, how many
            -- rows, and where the call before stopped (a strip's first
            -- parent in a row, and the row)
            ++ [ "tin:",
                 "  %cbp = inttoptr i64 %base0 to ptr",
                 "  %cbb = load i64, ptr %cbp",
                 "  %cbRp = getelementptr i64, ptr %cbp, i64 1",
                 "  %cbR = load i64, ptr %cbRp",
                 "  %cbrowsp = getelementptr i64, ptr %cbp, i64 2",
                 "  %cbrows = load i64, ptr %cbrowsp",
                 "  %cbcp = getelementptr i64, ptr %cbp, i64 3",
                 "  %cbc = load i64, ptr %cbcp",
                 "  %cbrp = getelementptr i64, ptr %cbp, i64 4",
                 "  %cbr = load i64, ptr %cbrp",
                 -- the stretch of the segments it was in, how long a
                 -- stretch is (0: the whole segment), the segments'
                 -- length, and where the rows' accumulators are kept
                 "  %cbk0p = getelementptr i64, ptr %cbp, i64 5",
                 "  %cbk0 = load i64, ptr %cbk0p",
                 "  %cbKp = getelementptr i64, ptr %cbp, i64 6",
                 "  %cbK = load i64, ptr %cbKp",
                 "  %cbLp = getelementptr i64, ptr %cbp, i64 7",
                 "  %cbL = load i64, ptr %cbLp",
                 "  %cbstp = getelementptr i64, ptr %cbp, i64 8",
                 "  %cbst = load ptr, ptr %cbstp",
                 "  br label %pstart",
                 "plain:",
                 "  br label %pstart",
                 -- (parents in their order are one row)
                 "pstart:",
                 "  %base = phi i64 [ %base0, %plain ], [ %cbb, %tin ]",
                 "  %R = phi i64 [ %m, %plain ], [ %cbR, %tin ]",
                 "  %rows = phi i64 [ 1, %plain ], [ %cbrows, %tin ]",
                 "  %c0 = phi i64 [ 0, %plain ], [ %cbc, %tin ]",
                 "  %r0 = phi i64 [ 0, %plain ], [ %cbr, %tin ]",
                 "  %tiled = phi i1 [ false, %plain ], [ true, %tin ]",
                 "  %k00 = phi i64 [ 0, %plain ], [ %cbk0, %tin ]",
                 "  %K = phi i64 [ 0, %plain ], [ %cbK, %tin ]",
                 "  %L = phi i64 [ 0, %plain ], [ %cbL, %tin ]",
                 "  %state = phi ptr [ null, %plain ], [ %cbst, %tin ]",
                 "  %chunked = icmp ne i64 %K, 0",
                 "  br label %ploop",
                 "ploop:",
                 "  %c = phi i64 [ %c0, %pstart ], [ %cw, %wdone ], [ %iu, %udone ], [ %iv, %vdone ], [ %is, %sdone ]",
                 "  %r = phi i64 [ %r0, %pstart ], [ %rw, %wdone ], [ 0, %udone ], [ 0, %vdone ], [ 0, %sdone ]",
                 "  %k0 = phi i64 [ %k00, %pstart ], [ %k0w, %wdone ], [ 0, %udone ], [ 0, %vdone ], [ 0, %sdone ]",
                 "  %used = phi i64 [ 0, %pstart ], [ %usedw, %wdone ], [ %usedu, %udone ], [ %usedv, %vdone ], [ %useds, %sdone ]",
                 "  %pend = icmp sge i64 %c, %R",
                 "  br i1 %pend, label %done, label %pchk",
                 "pchk:",
                 -- a call does so many child slots, then stops: in the
                 -- parents' order at the next multiple of 128 parents, in
                 -- strips anywhere
                 "  %over = icmp sge i64 %used, " ++ show budget,
                 "  %al = and i64 %c, 127",
                 "  %al0 = icmp eq i64 %al, 0",
                 "  %al1 = or i1 %al0, %tiled",
                 "  %stop = and i1 %over, %al1",
                 "  br i1 %stop, label %early, label %pgo",
                 "early:",
                 "  br i1 %tiled, label %tearly, label %pearly",
                 "tearly:",
                 "  %tep = inttoptr i64 %base0 to ptr",
                 "  %tecp = getelementptr i64, ptr %tep, i64 3",
                 "  store i64 %c, ptr %tecp",
                 "  %terp = getelementptr i64, ptr %tep, i64 4",
                 "  store i64 %r, ptr %terp",
                 "  %tekp = getelementptr i64, ptr %tep, i64 5",
                 "  store i64 %k0, ptr %tekp",
                 "  ret i64 0",
                 "pearly:",
                 "  ret i64 %c",
                 "pgo:",
                 "  %ri = mul i64 %r, %R",
                 "  %i = add i64 %ri, %c",
                 "  %rem = sub i64 %R, %c",
                 "  %strow = mul i64 %r, " ++ show (64 * rowVecs) ++ "",
                 "  %wstate = getelementptr i8, ptr %state, i64 %strow",
                 "  %can32 = icmp sge i64 %rem, " ++ show (8 * wide),
                 "  %a32 = and i64 %c, " ++ show (8 * wide - 1),
                 "  %a320 = icmp eq i64 %a32, 0",
                 "  %a321 = or i1 %a320, %tiled",
                 "  %try32 = and i1 %can32, %a321",
                 "  br i1 %try32, label %" ++ (if fastOk then "wgrp" else "wfb") ++ ", label %wfb",
                 -- strips are all of the wide groups: else the block is
                 -- to be done in the parents' order
                 "wfb:",
                 "  br i1 %tiled, label %tno, label %p8",
                 "tno:",
                 "  ret i64 -2"
               ]
            -- 16 parents, their lengths the same and their reads together
            ++ ( if fastOk
                   then
                     ["wgrp:"]
                       ++ before mW
                       ++ sameLen mW
                       -- (a block in stretches was told the length)
                       ++ [ "  br i1 %wsame, label %wset0, label %wfb",
                            "wset0:",
                            "  %wlen0 = icmp eq i64 %wlen, %L",
                            "  %wunch = xor i1 %chunked, true",
                            "  %wlenok = or i1 %wlen0, %wunch",
                            "  br i1 %wlenok, label %wset, label %wfb",
                            "wset:"
                          ]
                       ++ setups mW
                       ++ ["  br i1 %wpat, label %wrun, label %wfb", "wrun:"]
                       ++ segments mW
                       ++ ["  br label %wdone"]
                   else []
               )
            -- the next row's; after the last row the next strip along,
            -- which in strips is the row's last 16 when fewer are left
            ++ [ "wdone:",
                 "  %r1 = add i64 %r, 1",
                 "  %rlast = icmp sge i64 %r1, %rows",
                 "  %rw = select i1 %rlast, i64 0, i64 %r1",
                 "  %cn = add i64 %c, " ++ show (8 * wide),
                 "  %remn = sub i64 %R, %cn",
                 "  %short = icmp slt i64 %remn, " ++ show (8 * wide),
                 "  %some = icmp sgt i64 %remn, 0",
                 "  %cl0 = and i1 %short, %some",
                 "  %cl = and i1 %cl0, %tiled",
                 "  %clast = sub i64 %R, " ++ show (8 * wide),
                 "  %cn1 = select i1 %cl, i64 %clast, i64 %cn",
                 -- (after the last row the next stretch of the same
                 -- strip, if there is one)
                 "  %k0n = add i64 %k0, %K",
                 "  %morek0 = icmp ult i64 %k0n, %L",
                 "  %morek = and i1 %morek0, %chunked",
                 "  %nomore = xor i1 %morek, true",
                 "  %adv = and i1 %rlast, %nomore",
                 "  %cw = select i1 %adv, i64 %cn1, i64 %c",
                 "  %kn = select i1 %morek, i64 %k0n, i64 0",
                 "  %k0w = select i1 %rlast, i64 %kn, i64 %k0",
                 "  %wdid = sub i64 " ++ (if fastOk then "%wkstop" else "0") ++ ", %k0",
                 "  %wslots = mul i64 %wdid, " ++ show (8 * wide),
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
                 "  br i1 %tiled, label %tdone, label %pdone",
                 -- every slot of a block done in strips is a value (the
                 -- strips' own stores of that were by parents out of
                 -- order)
                 "tdone:",
                 "  %tall = mul i64 %R, %rows",
                 "  %tall7 = add i64 %tall, 7",
                 "  %tbytes = lshr i64 %tall7, 3"
               ]
            ++ ["  call void @llvm.memset.p0.i64(ptr %em" ++ show j ++ ", i8 -1, i64 %tbytes, i1 false)" | (j, ToScratch _ _ (Just _)) <- zip [0 :: Int ..] exports]
            ++ [ "  ret i64 1",
                 "pdone:",
                 "  ret i64 %m",
                 "}"
               ]

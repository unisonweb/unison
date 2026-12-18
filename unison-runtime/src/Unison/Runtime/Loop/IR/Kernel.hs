-- | The LLVM backend of the one IR ("Unison.Runtime.Loop.IR"), in three kinds of function that the interpreter
-- (cbits/numeric/plan.c) calls in place of the statements they are:
--
-- * a 'kernel': consecutive 'Let's of a block that only compute, over the
--   block's batch of slots, eight slots at a time, every variable between
--   them in a register;
-- * a 'stage': a total (a fold, a reduce, a scan) with the statements
--   that only it reads, over each segment of the batch in turn;
-- * a 'stepper': a block run a slot at a time, over a segment's slots in
--   order, each step's loops calls of their stages.
--
-- The rest of a program (its loops, its stores into buffers) the
-- interpreter runs as before. Which statements go into which function is
-- decided where a program is encoded ("Unison.Runtime.Loop.IR.C"); the
-- translation here is one case for each construct: a variable is a vector
-- of eight words (a Boolean: of eight bits) where eight slots go at once
-- and a word (a bit) where one does; an expression is the instruction of
-- the same meaning; a planned function is its plan's own functions
-- ('Unison.Runtime.PrimitiveArray.Lambda.planIR').
module Unison.Runtime.Loop.IR.Kernel
  ( Kernel (..),
    kernelable,
    kernel,
    TotalKind (..),
    Item (..),
    stage,
    stepper,
  )
where

import Control.Monad (foldM, foldM_, forM, forM_, when)
import Control.Monad.State.Strict (State, modify', runState, state)
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int64)
import Data.List (elemIndex, intercalate)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import System.Info (arch)
import Unison.Runtime.Loop.IR
import Unison.Runtime.PrimitiveArray.Lambda (Lam (..), PlanInfo (..), lamPassthrough, planBits, planFails, planFit, planGivesFloat, planIR)

-- | Some 'Let's as a function: the variables it reads (a column each, or
-- one value for every slot) and the ones it gives (a column each), a key
-- that says its code, the code (given its symbol), and the numbers of its
-- plans.
--
-- The function: @i64 sym(i64 T, ptr ins, ptr strides, ptr outs, ptr k)@,
-- over T slots; an input is where its column starts and how far it moves
-- from one slot to the next (1, or 0 for one value: eight copies of it
-- there); a column of Booleans is a bit a slot. An input the kernel was
-- made to take as one value is where that value is (a word). It gives 1
-- if a plan's step failed.
data Kernel = Kernel
  { kIns :: [(V, Ty)],
    kOuts :: [(V, Ty)],
    kKey :: [Int64],
    kText :: String -> Text,
    kConsts :: [Word64],
    -- | for each input: 1 if the function reads it once (it has to be one
    -- value for the whole batch), 2 if it is the enclosing block's (the
    -- function reads it at each segment's slot of that block), else 0
    kModes :: [Int],
    -- | the arrays it reads itself, in the order it is given them
    kArrays :: [V],
    -- | how many words its state has, where it lays its state out itself
    -- (a reduce carried from segment to segment: the interpreter's layout,
    -- 'irjWords', and after it what its end reads)
    kStateWords :: Maybe Int,
    -- | the buffers it appends to itself, in the order it is given them (a
    -- stepper's)
    kBufs :: [V],
    -- | for each loop of a stepper's steps, in order: whether the stepper
    -- runs it itself (else it calls the loop's stage)
    kInline :: [Bool]
  }

-- * A reduce carried from segment to segment

-- | Its state, as the interpreter lays it out (@plan.c@'s @IRJ_*@), for
-- values of k words: the eight accumulators (lane by lane, a value's
-- words together); the elements not yet in them (fewer than 128), a
-- column of 128 for each word; how many; the number of the enclosing
-- segment it is of; whether it is still to be ended; how many are ended
-- (below); whether a round of 128 has been done; the starting value's
-- lanes' tree and whether that is worked out (the interpreter's own); the
-- reductions ended, each the enclosing segment's number and its words.
-- After that, what a stage keeps for the close that ends the reduction:
-- its end ('irjFn', a function of the state and where the result goes),
-- the numbers of its functions, and the batch's values it reads.
irjBuf, irjCount, irjSeen, irjLive, irjDone, irjRounds, irjEnded, irjWords, irjFn, irjK, irjRun :: Int -> Int
irjBuf k = 8 * k
irjCount k = irjBuf k + 128 * k
irjSeen k = irjCount k + 1
irjLive k = irjCount k + 2
irjDone k = irjCount k + 3
irjRounds k = irjCount k + 4
irjEnded k = irjCount k + 5 + k + 1
irjWords k = irjEnded k + irjSegments * (1 + k)
irjFn = irjWords
irjK k = irjFn k + 1
irjRun k = irjK k + 1

-- | How many reductions a batch can end (@plan.c@'s @IRSEG@).
irjSegments :: Int
irjSegments = 4096

-- | Whether an expression can be in a kernel.
kernelable :: Exp V -> Bool
kernelable = \case
  Apply lam _ -> piFusable (lamInfo lam)
  And {} -> True
  Or {} -> True
  Not {} -> True
  Select {} -> True
  Eq {} -> True
  Lt {} -> True
  ToWord {} -> True
  Truthy {} -> True
  Add {} -> True
  Index -> False
  Size {} -> False
  Load {} -> False
  Search {} -> False
  LoadRun {} -> False
  LoadStep {} -> False
  Within {} -> False

-- | The kernel of some 'Let's in order (each: its type, its expression,
-- the variable it defines), given the type of each variable they read
-- from outside, the ones that are read after them, and the ones it reads
-- that are one value for every slot (not a column: the loop reads them
-- once).
kernel :: (V -> Ty) -> [(Ty, Exp V, V)] -> [V] -> [V] -> Kernel
kernel tyOf lets outs single = Kernel ins [(v, t) | (t, _, v) <- lets, v `elem` outs] key text consts (map (const 0) ins) [] Nothing [] []
  where
    one i = fst (ins !! i) `elem` single
    defined = [v | (_, _, v) <- lets]
    ins =
      foldl
        (\acc v -> if v `elem` map fst acc || v `elem` defined then acc else acc ++ [(v, tyOf v)])
        []
        [v | (_, e, _) <- lets, Var v <- expAtoms e]
    outIxs = [j | (j, (_, _, v)) <- zip [0 :: Int ..] lets, v `elem` outs]
    infos = [(j, lamInfo lam) | (j, (_, Apply lam _, _)) <- zip [0 :: Int ..] lets]
    -- where each plan's numbers start among the kernel's
    starts = zip (map fst infos) (scanl (+) 0 [length (piNums i) | (_, i) <- infos])
    consts = concat [piNums i | (_, i) <- infos]
    tyCode t = if t == TBool then 1 else 0
    -- the key: what the code depends on
    key =
      [0x4b45524e, fromIntegral (length ins)]
        ++ concat [[tyCode t, if v `elem` single then 1 else 0] | (v, t) <- ins]
        ++ [fromIntegral (length lets)]
        ++ concat [tyCode t : expKey e | (t, e, _) <- lets]
        ++ [fromIntegral (length outIxs)]
        ++ map fromIntegral outIxs
    atomKey = \case
      Var v
        | Just i <- elemIndex v (map fst ins) -> [0, fromIntegral i]
        | Just j <- elemIndex v defined -> [1, fromIntegral j]
        | otherwise -> [4, 0]
      Lit w -> [2, fromIntegral w]
      LitB b -> [3, if b then 1 else 0]
    expKey e = case e of
      Apply lam as -> [1] ++ piKey (lamInfo lam) ++ [fromIntegral (length as)] ++ concatMap atomKey as
      And a b -> 2 : concatMap atomKey [a, b]
      Or a b -> 3 : concatMap atomKey [a, b]
      Not a -> 4 : atomKey a
      Select c a b -> 5 : concatMap atomKey [c, a, b]
      Eq a b -> 6 : concatMap atomKey [a, b]
      Lt a b -> 7 : concatMap atomKey [a, b]
      ToWord a -> 8 : atomKey a
      Truthy a -> 9 : atomKey a
      Add a b -> 21 : concatMap atomKey [a, b]
      _ -> [0]

    -- the code: p is a name's prefix for a slot's value ("x" an input and
    -- "v" a 'Let' in the loop over vectors; "y" and "s" in the loop over
    -- single slots)
    text sym =
      T.pack . unlines $
        foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concat [fst (planIR (piPlan i) "x") | (_, i) <- infos])
          ++ concat [snd (planIR (piPlan i) (fn j)) | (j, i) <- infos]
          ++ ["define i64 @" ++ sym ++ "(i64 %T, ptr %ins, ptr %strides, ptr %outs, ptr noalias readonly %k) {", "entry:"]
          ++ concat
            [ [ "  %inp" ++ si ++ " = getelementptr ptr, ptr %ins, i64 " ++ si,
                "  %in" ++ si ++ " = load ptr, ptr %inp" ++ si,
                "  %stp" ++ si ++ " = getelementptr i64, ptr %strides, i64 " ++ si,
                "  %st" ++ si ++ " = load i64, ptr %stp" ++ si
              ]
            | (i, _) <- zip [0 :: Int ..] ins,
              let si = show i
            ]
          ++ concat
            [ [ "  %outp" ++ so ++ " = getelementptr ptr, ptr %outs, i64 " ++ so,
                "  %out" ++ so ++ " = load ptr, ptr %outp" ++ so
              ]
            | (o, _) <- zip [0 :: Int ..] outIxs,
              let so = show o
            ]
          ++ ["  %k" ++ show j ++ " = getelementptr i64, ptr %k, i64 " ++ show at | (j, at) <- starts]
          -- (an input that is one value: read here, for both loops)
          ++ concat
            [ ["  %w" ++ si ++ " = load i64, ptr %in" ++ si]
                ++ ( if t == TBool
                       then
                         [ "  %y" ++ si ++ " = trunc i64 %w" ++ si ++ " to i1",
                           "  %xi" ++ si ++ " = insertelement <8 x i1> poison, i1 %y" ++ si ++ ", i64 0",
                           "  %x" ++ si ++ " = shufflevector <8 x i1> %xi" ++ si ++ ", <8 x i1> poison, <8 x i32> zeroinitializer"
                         ]
                       else
                         [ "  %y" ++ si ++ " = add i64 %w" ++ si ++ ", 0",
                           "  %xi" ++ si ++ " = insertelement " ++ v8 ++ " poison, i64 %y" ++ si ++ ", i64 0",
                           "  %x" ++ si ++ " = shufflevector " ++ v8 ++ " %xi" ++ si ++ ", " ++ v8 ++ " poison, <8 x i32> zeroinitializer"
                         ]
                   )
            | (i, (_, t)) <- zip [0 :: Int ..] ins,
              one i,
              let si = show i
            ]
          ++ [ "  %nv = lshr i64 %T, 3",
               "  br label %vhead",
               "vhead:",
               "  %i = phi i64 [ 0, %entry ], [ %i1, %vlatch ]",
               "  %vc = icmp ult i64 %i, %nv",
               "  br i1 %vc, label %vbody, label %thead0",
               "vbody:"
             ]
          ++ vload "" "%i"
          ++ concat [stmt True "" j t e | (j, (t, e, _)) <- zip [0 :: Int ..] lets]
          ++ concat
            [ if t == TBool
                then
                  [ "  %wb" ++ so ++ " = bitcast <8 x i1> %v" ++ show j ++ " to i8",
                    "  %wp" ++ so ++ " = getelementptr i8, ptr %out" ++ so ++ ", i64 %i",
                    "  store i8 %wb" ++ so ++ ", ptr %wp" ++ so
                  ]
                else
                  ["  %wp" ++ so ++ " = getelementptr " ++ v8 ++ ", ptr %out" ++ so ++ ", i64 %i"]
                    ++ storeV True v8 ("%v" ++ show j) ("%wp" ++ so) ("%wh" ++ so ++ "_")
            | (o, j) <- zip [0 :: Int ..] outIxs,
              let so = show o
                  (t, _, _) = lets !! j
            ]
          ++ [ "  br label %vlatch",
               "vlatch:",
               "  %i1 = add i64 %i, 1",
               "  br label %vhead",
               "thead0:",
               "  %e0 = shl i64 %nv, 3",
               "  br label %thead",
               "thead:",
               "  %e = phi i64 [ %e0, %thead0 ], [ %e1, %tlatch ]",
               "  %tc = icmp ult i64 %e, %T",
               "  br i1 %tc, label %tbody, label %done",
               "tbody:"
             ]
          ++ concat
            [ ["  %to" ++ si ++ " = mul i64 %e, %st" ++ si]
                ++ if t == TBool
                  then
                    [ "  %tq" ++ si ++ " = lshr i64 %to" ++ si ++ ", 3",
                      "  %yp" ++ si ++ " = getelementptr i8, ptr %in" ++ si ++ ", i64 %tq" ++ si,
                      "  %yb" ++ si ++ " = load i8, ptr %yp" ++ si,
                      "  %tr" ++ si ++ " = and i64 %to" ++ si ++ ", 7",
                      "  %tt" ++ si ++ " = trunc i64 %tr" ++ si ++ " to i8",
                      "  %ys" ++ si ++ " = lshr i8 %yb" ++ si ++ ", %tt" ++ si,
                      "  %y" ++ si ++ " = trunc i8 %ys" ++ si ++ " to i1"
                    ]
                  else
                    [ "  %yp" ++ si ++ " = getelementptr i64, ptr %in" ++ si ++ ", i64 %to" ++ si,
                      "  %y" ++ si ++ " = load i64, ptr %yp" ++ si
                    ]
            | (i, (_, t)) <- zip [0 :: Int ..] ins,
              not (one i),
              let si = show i
            ]
          ++ concat [stmt False "" j t e | (j, (t, e, _)) <- zip [0 :: Int ..] lets]
          ++ concat
            [ if t == TBool
                then
                  -- (a bit of a byte: the byte's first bit starts it)
                  [ "  %uq" ++ so ++ " = lshr i64 %e, 3",
                    "  %up" ++ so ++ " = getelementptr i8, ptr %out" ++ so ++ ", i64 %uq" ++ so,
                    "  %ur" ++ so ++ " = and i64 %e, 7",
                    "  %ut" ++ so ++ " = trunc i64 %ur" ++ so ++ " to i8",
                    "  %uz" ++ so ++ " = icmp eq i8 %ut" ++ so ++ ", 0",
                    "  %ul" ++ so ++ " = load i8, ptr %up" ++ so,
                    "  %uo" ++ so ++ " = select i1 %uz" ++ so ++ ", i8 0, i8 %ul" ++ so,
                    "  %ub" ++ so ++ " = zext i1 %s" ++ show j ++ " to i8",
                    "  %us" ++ so ++ " = shl i8 %ub" ++ so ++ ", %ut" ++ so,
                    "  %un" ++ so ++ " = or i8 %uo" ++ so ++ ", %us" ++ so,
                    "  store i8 %un" ++ so ++ ", ptr %up" ++ so
                  ]
                else
                  [ "  %up" ++ so ++ " = getelementptr i64, ptr %out" ++ so ++ ", i64 %e",
                    "  store i64 %s" ++ show j ++ ", ptr %up" ++ so
                  ]
            | (o, j) <- zip [0 :: Int ..] outIxs,
              let so = show o
                  (t, _, _) = lets !! j
            ]
          ++ [ "  br label %tlatch",
               "tlatch:",
               "  %e1 = add i64 %e, 1",
               "  br label %thead",
               "fail:",
               "  ret i64 1",
               "done:",
               "  ret i64 0",
               "}"
             ]
      where
        fn j = sym ++ "_p" ++ show j
        v8 = "<8 x i64>"
        b8 = "<8 x i1>"
        -- each input's eight slots at a vector's number (names end in sfx)
        vload sfx idx =
          concat
            [ ["  %o" ++ si ++ " = mul i64 " ++ idx ++ ", %st" ++ show i]
                ++ if t == TBool
                  then
                    [ "  %xp" ++ si ++ " = getelementptr i8, ptr %in" ++ show i ++ ", i64 %o" ++ si,
                      "  %xb" ++ si ++ " = load i8, ptr %xp" ++ si,
                      "  %x" ++ si ++ " = bitcast i8 %xb" ++ si ++ " to <8 x i1>"
                    ]
                  else
                    [ "  %xp" ++ si ++ " = getelementptr " ++ v8 ++ ", ptr %in" ++ show i ++ ", i64 %o" ++ si,
                      "  %x" ++ si ++ " = load " ++ v8 ++ ", ptr %xp" ++ si ++ ", align 8"
                    ]
            | (i, (_, t)) <- zip [0 :: Int ..] ins,
              not (one i),
              let si = show i ++ sfx
            ]
        -- an atom's name: in the loop over vectors (names end in sfx), or
        -- over single slots
        atom vec sfx = \case
          Var v
            | Just i <- elemIndex v (map fst ins) -> (if vec then "%x" else "%y") ++ show i ++ (if one i then "" else sfx)
            | Just j <- elemIndex v defined -> (if vec then "%v" else "%s") ++ show j ++ sfx
            | otherwise -> "poison"
          Lit w -> if vec then "splat (i64 " ++ lit w ++ ")" else lit w
          LitB b -> let s = if b then "true" else "false" in if vec then "splat (i1 " ++ s ++ ")" else s
        lit w = show (fromIntegral w :: Int64)
        -- a 'Let' of the given number
        stmt vec sfx j t e =
          let sj = show j ++ sfx
              r = (if vec then "%v" else "%s") ++ sj
              wt = if vec then v8 else "i64"
              bt = if vec then b8 else "i1"
              a = atom vec sfx
              bin instr ty x y = ["  " ++ r ++ " = " ++ instr ++ " " ++ ty ++ " " ++ a x ++ ", " ++ a y]
              pre = if vec then "v" else "t"
           in case e of
                Apply lam as ->
                  let np = piPlan (lamInfo lam)
                      rt = "{ " ++ wt ++ ", i1 }"
                      args = planFit np (if vec then "zeroinitializer" else "0") (map a as)
                      c = "%" ++ pre ++ "c" ++ sj
                      w = if t == TBool then "%" ++ pre ++ "w" ++ sj else r
                   in [ "  " ++ c ++ " = call " ++ rt ++ " @" ++ fn j ++ (if vec then "_vbody(" else "_body(") ++ intercalate ", " [wt ++ " " ++ x | x <- args] ++ ", ptr %k" ++ show j ++ ")",
                        "  %" ++ pre ++ "f" ++ sj ++ " = extractvalue " ++ rt ++ " " ++ c ++ ", 1",
                        "  br i1 %" ++ pre ++ "f" ++ sj ++ ", label %fail, label %" ++ pre ++ "ok" ++ sj,
                        pre ++ "ok" ++ sj ++ ":",
                        "  " ++ w ++ " = extractvalue " ++ rt ++ " " ++ c ++ ", 0"
                      ]
                        ++ ["  " ++ r ++ " = trunc " ++ wt ++ " " ++ w ++ " to " ++ bt | t == TBool]
                And x y -> bin "and" bt x y
                Or x y -> bin "or" bt x y
                Not x -> ["  " ++ r ++ " = xor " ++ bt ++ " " ++ a x ++ ", " ++ (if vec then "splat (i1 true)" else "true")]
                Select c x y ->
                  let ty = if t == TBool then bt else wt
                   in ["  " ++ r ++ " = select " ++ bt ++ " " ++ a c ++ ", " ++ ty ++ " " ++ a x ++ ", " ++ ty ++ " " ++ a y]
                Eq x y -> bin "icmp eq" wt x y
                Lt x y -> bin "icmp ult" wt x y
                ToWord x -> ["  " ++ r ++ " = zext " ++ bt ++ " " ++ a x ++ " to " ++ wt]
                Truthy x -> ["  " ++ r ++ " = icmp ne " ++ wt ++ " " ++ a x ++ ", " ++ (if vec then "zeroinitializer" else "0")]
                Add x y -> bin "add" wt x y
                _ -> []

expAtoms :: Exp V -> [Atom V]
expAtoms e = stmtAtoms (Let TWord e :: Stmt V ())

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

-- | The totals: what combines the slots of a segment.
--
-- 'KStore' is no total: the stage's last statement is a store into an
-- array, at every slot, and the stage is the loop that loads, computes
-- and stores each element of a segment, one at a time as it is written.
-- (LLVM makes of that loop one that goes many elements at a time, in
-- lanes as wide as the elements where the operations give the same low
-- bits in fewer: the sums, differences, products and bitwise operations
-- of Ints and Nats, and the arithmetic of Floats stored in 32 bits.)
--
-- 'KLets' is no total either: the stage is some 'Let's, and it gives the
-- given variables of them, a column each. It is what a 'kernel' is, for
-- statements that a kernel can't take: the slot's number and the reads of
-- an array, which are by the segment. Nothing of them is a column: only
-- what is read after the stage is written.
data TotalKind = KReduce | KFold | KScan | KScanLeft | KStore | KLets [V]
  deriving (Eq, Ord, Show)

-- | What a stage works out at each slot, before its total: a variable,
-- or a check (the run is abandoned where the first is true and the second
-- false).
data Item
  = ILet Ty (Exp V) V
  | ICheck (Atom V) (Atom V)
  | -- | a store (never a stage's: it waits with the others so that what
    -- it stores can be worked out with what comes after it)
    IEmit (Sink V) [Atom V] (Atom V)
  | -- | an 'Until': the variable is true at the slots of a segment up to
    -- and including the first where the atom is
    IUntil (Atom V) V

-- | How an input reaches a stage's function.
data Mode
  = -- | a value for each slot
    MSlot
  | -- | the enclosing block's: one value for each segment
    MSeg
  | -- | one value for the whole batch (a starting value, a captured number)
    MRun
  deriving (Eq)

-- * What the stage and the stepper write their functions with

v8 :: String
v8 = "<8 x i64>"

ln :: String -> G ()
ln l = modify' (\(n, as, ls) -> (n, as, l : ls))

fresh :: G String
fresh = state (\(n, as, ls) -> ("%t" ++ show n, (n + 1, as, ls)))

label :: G String
label = state (\(n, as, ls) -> ("b" ++ show n, (n + 1, as, ls)))

def :: String -> G String
def rhs = do
  r <- fresh
  ln ("  " ++ r ++ " = " ++ rhs)
  pure r

-- a place of the function's own (a register, once optimized)
alloca :: String -> G String
alloca ty = do
  r <- fresh
  modify' (\(n, as, ls) -> (n, ("  " ++ r ++ " = alloca " ++ ty ++ ", align 8") : as, ls))
  pure r

store :: String -> String -> String -> G ()
store ty v p = ln ("  store " ++ ty ++ " " ++ v ++ ", ptr " ++ p ++ ", align 8")

load :: String -> String -> G String
load ty p = def ("load " ++ ty ++ ", ptr " ++ p ++ ", align 8")

start :: String -> G ()
start l = ln (l ++ ":")

br :: String -> G ()
br l = ln ("  br label %" ++ l)

cbr :: String -> String -> String -> G ()
cbr c a b = ln ("  br i1 " ++ c ++ ", label %" ++ a ++ ", label %" ++ b)

failIf :: String -> G ()
failIf f = do
  ok <- label
  cbr f "fail" ok
  start ok

whenG :: String -> G () -> G ()
whenG c act = do
  yes <- label
  no <- label
  cbr c yes no
  start yes
  () <- act
  br no
  start no

-- for each number from one to (not including) another
loopG :: String -> String -> (String -> G ()) -> G ()
loopG from to act = do
  iv <- alloca "i64"
  store "i64" from iv
  h <- label
  b <- label
  e <- label
  br h
  start h
  i <- load "i64" iv
  c <- def ("icmp ult i64 " ++ i ++ ", " ++ to)
  cbr c b e
  start b
  act i
  i1 <- def ("add i64 " ++ i ++ ", 1")
  store "i64" i1 iv
  br h
  start e

-- (the body can say that it has done more than one)
loopBy :: String -> String -> (String -> G ()) -> G ()
loopBy more to act = do
  iv <- alloca "i64"
  store "i64" "0" iv
  h <- label
  b <- label
  e <- label
  br h
  start h
  i <- load "i64" iv
  c <- def ("icmp ult i64 " ++ i ++ ", " ++ to)
  cbr c b e
  start b
  store "i64" "0" more
  act i
  m <- load "i64" more
  i1 <- def ("add i64 " ++ i ++ ", 1")
  i2 <- def ("add i64 " ++ i1 ++ ", " ++ m)
  store "i64" i2 iv
  br h
  start e

iota :: String
iota = "<i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>"

allOf :: String -> G String
allOf c = def ("bitcast <8 x i1> " ++ c ++ " to i8") >>= \b -> def ("icmp eq i8 " ++ b ++ ", -1")

anyOf :: String -> G String
anyOf c = def ("bitcast <8 x i1> " ++ c ++ " to i8") >>= \b -> def ("icmp ne i8 " ++ b ++ ", 0")

splat :: String -> String -> G String
splat ty x = do
  a <- def ("insertelement <8 x " ++ ty ++ "> poison, " ++ ty ++ " " ++ x ++ ", i64 0")
  def ("shufflevector <8 x " ++ ty ++ "> " ++ a ++ ", <8 x " ++ ty ++ "> poison, <8 x i32> zeroinitializer")

shuf :: String -> String -> [Int] -> G String
shuf a b ixs = def ("shufflevector " ++ v8 ++ " " ++ a ++ ", " ++ v8 ++ " " ++ b ++ ", <8 x i32> <" ++ intercalate ", " ["i32 " ++ show i | i <- ixs :: [Int]] ++ ">")

wordAt :: String -> String -> G String
wordAt p i = def ("getelementptr i64, ptr " ++ p ++ ", i64 " ++ i)

-- a product or a sum, and whether it wrapped
wrapping :: String -> String -> String -> G (String, String)
wrapping op x y = do
  r <- def ("call { i64, i1 } @llvm." ++ op ++ ".with.overflow.i64(i64 " ++ x ++ ", i64 " ++ y ++ ")")
  v <- def ("extractvalue { i64, i1 } " ++ r ++ ", 0")
  o <- def ("extractvalue { i64, i1 } " ++ r ++ ", 1")
  pure (v, o)

lit :: (Integral a) => a -> String
lit w = show (fromIntegral w :: Int64)

atomN :: Bool -> Map.Map V String -> Atom V -> String
atomN vec env = \case
  Var v -> Map.findWithDefault "poison" v env
  Lit w -> if vec then "splat (i64 " ++ lit w ++ ")" else lit w
  LitB b -> let s = if b then "true" else "false" in if vec then "splat (i1 " ++ s ++ ")" else s

-- * The arrays a function reads itself ('kArrays')

-- | How an array's elements are stored, from what its 'loadTag' says (a
-- Nat array of words where it says nothing): so many bits each, of a kind
-- (0 Floats, 1 Ints, 2 Nats), and the type that is in the code.
elemBitsOf :: Maybe Int -> Int
elemBitsOf tag = 64 `div` (2 ^ maybe 0 (`div` 4) tag)

elemKindOf :: Maybe Int -> Int
elemKindOf = maybe 2 (`mod` 4)

elemTyOf :: Maybe Int -> String
elemTyOf tag
  | elemBitsOf tag == 64 = "i64"
  | elemKindOf tag == 0 = if elemBitsOf tag == 16 then "half" else "float"
  | otherwise = "i" ++ show (elemBitsOf tag)

-- | The lines that find the array at place i of the table at @arrs@: its
-- length, @%asz<i>@, and where its first element is, @%ab<i>@.
arrayLines :: String -> Int -> [String]
arrayLines arrs i =
  [ "  %arrp" ++ si ++ " = getelementptr ptr, ptr " ++ arrs ++ ", i64 " ++ si,
    "  %arr" ++ si ++ " = load ptr, ptr %arrp" ++ si,
    "  %ahd" ++ si ++ " = load i64, ptr %arr" ++ si,
    -- (the length: the header without its view bit, array.h)
    "  %ahs" ++ si ++ " = shl i64 %ahd" ++ si ++ ", 1",
    "  %asz" ++ si ++ " = lshr i64 %ahs" ++ si ++ ", 5",
    -- (its first element: after the header, or where a view says)
    "  %aown" ++ si ++ " = getelementptr i64, ptr %arr" ++ si ++ ", i64 1",
    "  %aisv" ++ si ++ " = icmp slt i64 %ahd" ++ si ++ ", 0",
    -- (a load of the header's word when it isn't a view: always there)
    "  %avp" ++ si ++ " = select i1 %aisv" ++ si ++ ", ptr %aown" ++ si ++ ", ptr %arr" ++ si,
    "  %avw" ++ si ++ " = load ptr, ptr %avp" ++ si,
    "  %ab" ++ si ++ " = select i1 %aisv" ++ si ++ ", ptr %avw" ++ si ++ ", ptr %aown" ++ si
  ]
  where
    si = show i

-- | An element as it is stored (of one slot, or eight) as a word (or
-- eight): with zeros for a Nat, the sign for an Int, exactly for a Float
-- in fewer bits. @wt@ and @ft@: the word's type and the Float's.
widenG :: Maybe Int -> String -> String -> String -> G String
widenG tag wt ft x
  | elemBitsOf tag == 64 = pure x
  | elemKindOf tag == 0 = def ("fpext " ++ from ++ " " ++ x ++ " to " ++ ft) >>= \d -> def ("bitcast " ++ ft ++ " " ++ d ++ " to " ++ wt)
  | elemKindOf tag == 1 = def ("sext " ++ from ++ " " ++ x ++ " to " ++ wt)
  | otherwise = def ("zext " ++ from ++ " " ++ x ++ " to " ++ wt)
  where
    from = if wt == "i64" then elemTyOf tag else "<8 x " ++ elemTyOf tag ++ ">"

-- a 'Let'
expG :: String -> Bool -> Map.Map V String -> Int -> Ty -> Exp V -> G String
expG sym vec env j t e =
  let wt = if vec then v8 else "i64"
      bt = if vec then "<8 x i1>" else "i1"
      a = atomN vec env
      bin instr ty x y = def (instr ++ " " ++ ty ++ " " ++ a x ++ ", " ++ a y)
   in case e of
        Apply lam as -> do
          let np = piPlan (lamInfo lam)
              rt = "{ " ++ wt ++ ", i1 }"
              args = planFit np (if vec then "zeroinitializer" else "0") (map a as)
          c <- def ("call " ++ rt ++ " @" ++ sym ++ "_p" ++ show (j :: Int) ++ (if vec then "_vbody(" else "_body(") ++ intercalate ", " [wt ++ " " ++ x | x <- args] ++ ", ptr %kp" ++ show j ++ ")")
          f <- def ("extractvalue " ++ rt ++ " " ++ c ++ ", 1")
          failIf f
          w <- def ("extractvalue " ++ rt ++ " " ++ c ++ ", 0")
          if t == TBool then def ("trunc " ++ wt ++ " " ++ w ++ " to " ++ bt) else pure w
        And x y -> bin "and" bt x y
        Or x y -> bin "or" bt x y
        Not x -> def ("xor " ++ bt ++ " " ++ a x ++ ", " ++ (if vec then "splat (i1 true)" else "true"))
        Select c x y ->
          let ty = if t == TBool then bt else wt
           in def ("select " ++ bt ++ " " ++ a c ++ ", " ++ ty ++ " " ++ a x ++ ", " ++ ty ++ " " ++ a y)
        Eq x y -> bin "icmp eq" wt x y
        Lt x y -> bin "icmp ult" wt x y
        ToWord x -> def ("zext " ++ bt ++ " " ++ a x ++ " to " ++ wt)
        Truthy x -> def ("icmp ne " ++ wt ++ " " ++ a x ++ ", " ++ (if vec then "zeroinitializer" else "0"))
        Add x y -> bin "add" wt x y
        _ -> pure "poison"

-- | What 'stage' writes its function with: the next name's number, the
-- entry block's allocations, and the lines so far (last first).
type G = State (Int, [String], [String])

-- | A total with the statements that only it reads, as a function over a
-- batch: for each piece of a segment, in order, the slots' values are
-- worked out (eight at a time where the total's order is of eights) and
-- combined, everything between in registers. Nothing if some part has no
-- compiled form (the interpreter then runs the statements). Besides what
-- a 'kernel' takes, a statement can be the slot's number, a read of an
-- array of words (the given test), or a check.
--
-- The function: @i64 sym(i64 T, ptr ins, ptr strides, ptr outs, ptr k,
-- ptr st, ptr seg)@. An input is as a 'kernel''s (where its column starts
-- and how far it moves from one slot to the next), or its one word, or
-- the enclosing block's column ('kModes'). @outs@: for a scan, a column for each word of its
-- running value; for a reduce or a fold, the enclosing block's column for
-- each word of the result, written at the segment's slot there. @st@: what
-- is kept from one piece of a segment to the next (a reduce: eight
-- accumulators for each word, word by word; else the running value).
-- @seg@: the number of pieces, then where each piece's enclosing slot,
-- its start in its segment, its count and its segment's length are.
-- @arrs@: where each of 'kArrays' is (its header, then its elements). It
-- gives 1 if a plan's step or a check failed.
--
-- The third argument says, for an array the stage can load from, what
-- its elements are ('loadTag'). The code is for that: a load of an
-- element stored in fewer than 64 bits is a load of that width and its
-- widening (with zeros for a Nat, the sign for an Int, exactly for a
-- Float in 32 bits), eight at a time where eight slots go at once.
--
-- Several totals of one kind, over the same slots, are one stage: their
-- accumulators' words side by side, each word by its own total's
-- function, in one loop.
stage :: (V -> Ty) -> [V] -> (V -> Maybe Int) -> [Item] -> TotalKind -> [Total V] -> Maybe Kernel
stage tyOf imports loadTagOf items kind totals
  | supported = Just (Kernel [(v, t) | (v, t, _) <- ins] letOuts key text consts [case m of { MSlot -> 0; MRun -> 1; MSeg -> 2 } | (_, _, m) <- ins] arrays (if carriedReduce then Just (irjRun k + length runVars) else Nothing) [] [])
  | otherwise = Nothing
  where
    -- (a stage of Lets: the variables it gives, each with its type)
    letOuts = case kind of
      KLets os -> [(v, t) | v <- os, (t, _, v') <- lets, v' == v]
      _ -> []
    lams = concatMap combine totals
    zs = concatMap initial totals
    xs = concatMap inputs totals
    caps = concatMap captured totals
    pres = case totals of
      t : _ -> present t
      [] -> LitB False
    -- each total: where its words start among the accumulators' and among
    -- the elements', and how many it has of each
    parts =
      [ (t, ao, length (initial t), xo, length (inputs t))
      | (t, ao, xo) <- zip3 totals (scanl (+) 0 (map (length . initial) totals)) (scanl (+) 0 (map (length . inputs) totals))
      ]
    -- (the total that gives the accumulators' word g)
    partOf g = head ([p | p@(_, ao, kp, _, _) <- parts, g >= ao, g < ao + kp] ++ take 1 parts)
    lets = [(t, e, v) | ILet t e v <- items]
    arrays = nubOrd ([a | ILet _ (Load a _) _ <- items] ++ [a | ILet _ (LoadRun a _) _ <- items] ++ [a | ILet _ (LoadStep a _ _) _ <- items] ++ [a | IEmit (StoreAt a _) _ _ <- items])
    arrIx a = maybe "0" show (elemIndex a arrays)
    loads a = isJust (loadTagOf a)
    -- how an array's elements are stored
    elemBits a = elemBitsOf (loadTagOf a)
    elemKind a = elemKindOf (loadTagOf a)
    elemTy a = elemTyOf (loadTagOf a)
    -- the array of the run (or the run by steps) that an item is
    arrOfItem j = case drop j items of
      ILet _ (LoadRun a _) _ : _ -> a
      ILet _ (LoadStep a _ _) _ : _ -> a
      _ -> error "Loop.IR.Kernel: not a run of an array"
    okItem = \case
      ILet _ Index _ -> True
      ILet _ (Load a _) _ -> loads a
      -- (a run starts at something of the segment, not of the slot)
      ILet _ (LoadRun a b) _ -> loads a && ofSegment b
      ILet _ (LoadStep a b st) _ -> loads a && ofSegment b && ofSegment st
      ILet _ e _ -> kernelable e
      ICheck _ _ -> True
      IUntil _ _ -> True
      -- (a store stage's store: of every slot, from a place that is the
      -- segment's)
      IEmit (StoreAt a off) [_] (LitB True) -> kind == KStore && loads a && ofSegment off
      IEmit {} -> False
    -- a store stage: one store, its last statement
    storing = case reverse items of
      IEmit (StoreAt {}) _ _ : before -> all (\case IEmit {} -> False; _ -> True) before
      _ -> False
    ofSegment = \case
      Var v -> v `elem` imports || v `elem` runVars
      Lit _ -> True
      LitB _ -> False
    itemAtoms = \case
      ILet _ e _ -> expAtoms e
      ICheck p ok -> [p, ok]
      IEmit sink ws p -> ws ++ [p] ++ [o | StoreAt _ o <- [sink]]
      IUntil a _ -> [a]
    -- the stage's Untils (by their places among its statements), each
    -- with the place of its word of the state: after the total's own
    untils = zip [j | (j, IUntil _ _) <- zip [0 :: Int ..] items] [untilBase ..]
    untilBase = case kind of
      KReduce -> 8 * k
      KStore -> 0
      KLets _ -> 0
      _ -> k :: Int
    k = length zs
    nx = length xs
    serial = kind == KFold || kind == KScanLeft
    -- How many enclosing loops the total is carried over (a fold or a
    -- scanLeft along a flattened loop): it starts again only where the
    -- segment of the loop that many out is a new one, and else goes on
    -- from what the segment before kept. The state has a word more for
    -- that segment's number, after the Untils'.
    carriedOver = maximum (0 : map reach totals)
    -- (a reduce carried from segment to segment: its state is laid out as
    -- the interpreter's, 'irjWords', which the close of the enclosing block
    -- that ends it reads)
    carriedReduce = kind == KReduce && carriedOver > 0
    seenWord = if carriedReduce then irjSeen k else untilBase + length untils
    -- (the accumulator's words that are Floats' as far as the code says)
    floats = [null (lamPassthrough lam) && planGivesFloat (lamPlan lam) | lam <- lams]
    -- whether eight whole segments of one length are done together, a
    -- slot of each at a time (a lane for each segment): a fold always (its
    -- eight chains of steps then run side by side), a reduce if it reads
    -- an array at places it works out (which are often next to each other
    -- across segments, as the columns of a matrix are)
    across =
      -- (an Until is of a segment's slots in order: one segment at a time)
      null untils
        && carriedOver == 0
        && acrossKind
    acrossKind =
      (kind == KFold && (pres == LitB True || not canFail))
        || (kind == KReduce && not (null ([() | ILet _ (Load _ _) _ <- items] ++ [() | ILet _ (LoadStep {}) _ <- items])))
    canFail = any (\l -> lamPassthrough l == Nothing && planFails (lamPlan l)) lams
    supported
      | kind == KStore = all okItem items && storing && null totals
      | KLets os <- kind =
          all okItem items
            && all (\case ILet {} -> True; _ -> False) items
            && not (null os)
            && length letOuts == length os
            && null totals
      | otherwise = supportedTotals
    supportedTotals =
      all okItem items
        && all (\l -> isJust (lamPassthrough l) || (piFusable (lamInfo l) && not (planBits (lamPlan l)))) lams
        && length lams == k
        && k >= 1
        && not (null totals)
        && all (\t -> present t == pres) totals
        -- (carried from segment to segment: one total, whose steps are in
        -- order; a scanLeft may also start again where a Boolean of the
        -- segment out there says, 'anew')
        && all (\t -> reach t >= 0 && (anew t == Nothing || (kind == KScanLeft && reach t > 0))) totals
        && all (\v -> v `elem` imports && tyOf v == TBool) anews
        && (carriedOver == 0 || ((serial || kind == KReduce) && length totals == 1))
        && (not carriedReduce || null untils)
        && (serial || ((pres == LitB True || carriedReduce) && all (\(_, _, kp, _, nxp) -> kp == nxp) parts))
        && all (\case LitB _ -> False; _ -> True) (zs ++ caps ++ xs)
        && all (\v -> tyOf v == TWord) runVars
    defined = concatMap (\case ILet _ _ v -> [v]; IUntil _ v -> [v]; _ -> []) items
    runVars = nubOrd [v | Var v <- zs ++ caps]
    -- (where a carried scanLeft starts again all the same: of the segment
    -- out there, so the stage reads it as the segment's)
    anewAtoms = [a | t <- totals, Just a <- [anew t]]
    anews = [v | Var v <- anewAtoms]
    ins =
      [(v, TWord, MRun) | v <- runVars]
        ++ [ (v, tyOf v, if v `elem` imports then MSeg else MSlot)
           | v <- nubOrd ([v | it <- items, Var v <- itemAtoms it] ++ [v | Var v <- xs ++ [pres]] ++ anews),
             v `notElem` defined,
             v `notElem` runVars
           ]
    inIx v = elemIndex v [u | (u, _, _) <- ins]
    letInfos = [(j, lamInfo lam) | (j, ILet _ (Apply lam _) _) <- zip [0 :: Int ..] items]
    lamInfos = [(g, lamInfo lam) | (g, lam) <- zip [0 :: Int ..] lams, Nothing <- [lamPassthrough lam]]
    allInfos = [("p" ++ show j, i) | (j, i) <- letInfos] ++ [("t" ++ show g, i) | (g, i) <- lamInfos]
    constStarts = zip (map fst allInfos) (scanl (+) 0 [length (piNums i) | (_, i) <- allInfos])
    consts = concat [piNums i | (_, i) <- allInfos]
    tyCode t = if t == TBool then 1 else 0 :: Int64
    key =
      [0x53544147, fromIntegral (fromEnum (kind == KReduce) + 2 * fromEnum (kind == KFold) + 3 * fromEnum (kind == KScan) + 4 * fromEnum (kind == KScanLeft) + 5 * fromEnum (kind == KStore) + 6 * fromEnum (not (null letOuts))), fromIntegral (length ins)]
        ++ concat [[tyCode t, case m of MSlot -> 0; MSeg -> 1; MRun -> 2] | (_, t, m) <- ins]
        ++ [fromIntegral (length items)]
        ++ concat [case it of ILet t e _ -> tyCode t : expKey e; ICheck a b -> 2 : atomKey a ++ atomKey b; IEmit (StoreAt a off) ws p -> 3 : maybe 0 fromIntegral (elemIndex a arrays) : atomKey off ++ concatMap atomKey ws ++ atomKey p; IEmit {} -> [3]; IUntil a _ -> 4 : atomKey a | it <- items]
        ++ (fromIntegral (length letOuts) : [maybe 0 fromIntegral (elemIndex v defined) | (v, _) <- letOuts])
        ++ [fromIntegral k]
        -- (how many loops the total is carried over: other code)
        ++ [fromIntegral carriedOver]
        ++ (fromIntegral (length anewAtoms) : concatMap atomKey anewAtoms)
        ++ concat [maybe (0 : piKey (lamInfo l)) (\p -> [1, fromIntegral p]) (lamPassthrough l) | l <- lams]
        ++ concatMap atomKey zs
        ++ [fromIntegral nx]
        ++ concatMap atomKey xs
        ++ atomKey pres
        ++ [fromIntegral (length caps)]
        ++ concatMap atomKey caps
        ++ concat [[fromIntegral kp, fromIntegral nxp, fromIntegral (length (captured t))] | (t, _, kp, _, nxp) <- parts]
        -- (what each array's elements are: the loads are for it)
        ++ [maybe 0 fromIntegral (loadTagOf a) | a <- arrays]
        ++ (if baked then fromIntegral (length consts) : map fromIntegral consts else [])
    -- Whether the numbers of the stage's functions (a lambda's literals)
    -- are written into its code, which is then for those numbers only,
    -- and not read from where the run gives them. A store stage's are:
    -- with the numbers before it, LLVM works a loop over elements of
    -- fewer than 64 bits in lanes of their width (a product by a number
    -- it doesn't know it keeps in 64).
    baked = kind == KStore && not (null consts)
    atomKey = \case
      Var v
        | Just i <- inIx v -> [0, fromIntegral i]
        | Just j <- elemIndex v defined -> [1, fromIntegral j]
        | otherwise -> [4, 0]
      Lit w -> [2, fromIntegral w]
      LitB b -> [3, if b then 1 else 0]
    expKey e = case e of
      Apply lam as -> [1] ++ piKey (lamInfo lam) ++ [fromIntegral (length as)] ++ concatMap atomKey as
      And a b -> 2 : concatMap atomKey [a, b]
      Or a b -> 3 : concatMap atomKey [a, b]
      Not a -> 4 : atomKey a
      Select c a b -> 5 : concatMap atomKey [c, a, b]
      Eq a b -> 6 : concatMap atomKey [a, b]
      Lt a b -> 7 : concatMap atomKey [a, b]
      ToWord a -> 8 : atomKey a
      Truthy a -> 9 : atomKey a
      Add a b -> 21 : concatMap atomKey [a, b]
      Index -> [10]
      Load a i -> 12 : maybe 0 fromIntegral (elemIndex a arrays) : atomKey i
      LoadRun a i -> 20 : maybe 0 fromIntegral (elemIndex a arrays) : atomKey i
      LoadStep a b st -> 25 : maybe 0 fromIntegral (elemIndex a arrays) : atomKey b ++ atomKey st
      _ -> [0]

    -- the function of two values (their words), with the batch's values
    -- (as words, as eights): the result's words, and whether a step failed
    combWith sym runS runV vec a b = do
      let capsOf v t = map (atomN v (if v then runV else runS)) (captured t)
      let wt = if vec then v8 else "i64"
          rt = "{ " ++ wt ++ ", i1 }"
      rs <- forM (zip [0 :: Int ..] lams) \(g, lam) -> do
        -- (its own total's words of the two values)
        let (t, ao, kp, xo, nxp) = partOf g
            own = take kp (drop ao a) ++ (if serial then take nxp (drop xo b) else take kp (drop ao b))
        case lamPassthrough lam of
          Just p -> pure (own !! p, Nothing)
          Nothing -> do
            let np = piPlan (lamInfo lam)
                args = planFit np (if vec then "zeroinitializer" else "0") (capsOf vec t ++ own)
            c <- def ("call " ++ rt ++ " @" ++ sym ++ "_t" ++ show g ++ (if vec then "_vbody(" else "_body(") ++ intercalate ", " [wt ++ " " ++ x | x <- args] ++ ", ptr %kt" ++ show g ++ ")")
            f <- def ("extractvalue " ++ rt ++ " " ++ c ++ ", 1")
            r <- def ("extractvalue " ++ rt ++ " " ++ c ++ ", 0")
            pure (r, Just f)
      fl <- foldM (\acc f -> def ("or i1 " ++ acc ++ ", " ++ f)) "false" [f | (_, Just f) <- rs]
      pure (map fst rs, fl)

    text sym =
      T.pack . unlines $
        foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concat ([fst (planIR (piPlan i) "x") | (_, i) <- allInfos] ++ [["declare { i64, i1 } @llvm.smul.with.overflow.i64(i64, i64)", "declare i8 @llvm.cttz.i8(i8, i1)", "declare i1 @llvm.vector.reduce.or.v8i1(<8 x i1>)"]]))
          ++ concat [snd (planIR (piPlan i) (sym ++ "_" ++ n)) | (n, i) <- allInfos]
          -- (a store stage's numbers are in its code: see 'baked')
          ++ ["@" ++ sym ++ "_k = private unnamed_addr constant [" ++ show (length consts) ++ " x i64] [" ++ intercalate ", " ["i64 " ++ lit w | w <- consts] ++ "]" | baked]
          -- (what a run reads where its piece is out of bounds: nothing uses it)
          ++ ["@" ++ sym ++ "_z = private unnamed_addr constant [8 x i64] zeroinitializer"]
          ++ ["define i64 @" ++ sym ++ "(i64 %T, ptr %ins, ptr %strides, ptr %outs, ptr noalias readonly %k, ptr %st, ptr %seg, ptr %arrs) {", "entry:"]
          ++ reverse allocas
          ++ reverse body
          ++ ["  ret i64 0", "fail:", "  ret i64 1", "}"]
          ++ ( if carriedReduce
                 then ["define i64 @" ++ sym ++ "_end(ptr %st, ptr %res) {", "entry:"] ++ reverse allocasE ++ reverse bodyE ++ ["  ret i64 0", "fail:", "  ret i64 1", "}"]
                 else []
             )
      where
        ((), (_, allocas, body)) = runState (gen sym) (0, [], [])
        ((), (_, allocasE, bodyE)) = runState (genEnd sym) (0, [], [])

    -- The end of a reduce carried from segment to segment, from its
    -- state: as a segment's end (what is kept in trees of 8, 4, 2 and 1
    -- eights, the lanes in their tree, the last elements one by one), or,
    -- of fewer than eight elements in all, from the starting value's
    -- lanes' tree. @i64 sym_end(ptr st, ptr res)@: 1 if a step failed.
    genEnd :: String -> G ()
    genEnd sym = do
      ln ("  %kpp = getelementptr i64, ptr %st, i64 " ++ show (irjK k))
      ln "  %k = load ptr, ptr %kpp"
      forM_ constStarts \(n, at) -> ln ("  %k" ++ n ++ " = getelementptr i64, ptr %k, i64 " ++ show at)
      runc <- forM (zip [0 :: Int ..] runVars) \(i, v) -> do
        w <- wordAt "%st" (show (irjRun k + i)) >>= load "i64"
        wv <- splat "i64" w
        pure (v, (w, wv))
      let runS = Map.fromList [(v, w) | (v, (w, _)) <- runc]
          runV = Map.fromList [(v, w) | (v, (_, w)) <- runc]
          comb' vec a b = do
            (r, f) <- combWith sym runS runV vec a b
            failIf f
            pure r
          zS = map (atomN False runS) zs
          sw o = wordAt "%st" (show o)
          bufAt g i = def ("add i64 " ++ i ++ ", " ++ show (irjBuf k + 128 * g)) >>= wordAt "%st"
          treeOf fetch h = do
            let push st v = case st of
                  (m, top) : more | m == fst v -> comb' True top (snd v) >>= \r -> push more (2 * m, r)
                  _ -> pure (v : st)
            st <- foldM (\st u -> fetch u >>= \x -> push st (1 :: Int, x)) [] [0 .. h - 1 :: Int]
            case st of
              [(_, r)] -> pure r
              _ -> pure (replicate k "poison")
      res <- forM [1 .. k] \_ -> alloca "i64"
      have <- sw (irjCount k) >>= load "i64"
      rounds <- sw (irjRounds k) >>= load "i64"
      none <- def ("icmp eq i64 " ++ rounds ++ ", 0")
      few <- def ("icmp ult i64 " ++ have ++ ", 8")
      short <- def ("and i1 " ++ none ++ ", " ++ few)
      lShort <- label
      lLong <- label
      lOut <- label
      -- (where the elements left one by one start: all of them, from the
      -- starting value's tree, or those after the last whole eight)
      fromP <- alloca "i64"
      cbr short lShort lLong
      start lShort
      za <- comb' False zS zS
      zb <- comb' False za za
      zc <- comb' False zb zb
      forM_ (zip zc res) \(w, p) -> store "i64" w p
      store "i64" "0" fromP
      br lOut
      start lLong
      acc <- forM [0 .. k - 1] \g -> do
        p <- alloca v8
        v <- foldM (\vec l -> sw (l * k + g) >>= load "i64" >>= \w -> def ("insertelement " ++ v8 ++ " " ++ vec ++ ", i64 " ++ w ++ ", i64 " ++ show l)) "poison" [0 .. 7]
        store v8 v p
        pure p
      nv <- def ("lshr i64 " ++ have ++ ", 3")
      posv <- alloca "i64"
      store "i64" "0" posv
      forM_ [8, 4, 2, 1 :: Int] \h -> do
        bit <- def ("and i64 " ++ nv ++ ", " ++ show h)
        c <- def ("icmp ne i64 " ++ bit ++ ", 0")
        whenG c do
          base <- load "i64" posv
          tr <- treeOf (\u -> def ("add i64 " ++ base ++ ", " ++ show (8 * u)) >>= \i -> forM [0 .. k - 1] \g -> bufAt g i >>= load v8) h
          cur <- mapM (load v8) acc
          r <- comb' True cur tr
          forM_ (zip r acc) \(w, p) -> store v8 w p
          def ("add i64 " ++ base ++ ", " ++ show (8 * h)) >>= \nx -> store "i64" nx posv
      lanes <- forM [0 .. 7 :: Int] \l -> forM acc \p -> load v8 p >>= \v -> def ("extractelement " ++ v8 ++ " " ++ v ++ ", i64 " ++ show l)
      p04 <- comb' False (lanes !! 0) (lanes !! 4)
      p26 <- comb' False (lanes !! 2) (lanes !! 6)
      p15 <- comb' False (lanes !! 1) (lanes !! 5)
      p37 <- comb' False (lanes !! 3) (lanes !! 7)
      pa <- comb' False p04 p26
      pb <- comb' False p15 p37
      r <- comb' False pa pb
      forM_ (zip r res) \(w, p) -> store "i64" w p
      def ("shl i64 " ++ nv ++ ", 3") >>= \d -> store "i64" d fromP
      br lOut
      start lOut
      done <- load "i64" fromP
      loopG done have \i -> do
        e <- forM [0 .. k - 1] \g -> bufAt g i >>= load "i64"
        cur <- mapM (load "i64") res
        rr <- comb' False cur e
        forM_ (zip rr res) \(w, p) -> store "i64" w p
      forM_ (zip [0 :: Int ..] res) \(g, p) -> load "i64" p >>= \v -> wordAt "%res" (show g) >>= store "i64" v

    -- an array's element so many from a place of it; an element there as
    -- a word, and the eight from there as words
    elemAt a p i = def ("getelementptr " ++ elemTy a ++ ", ptr " ++ p ++ ", i64 " ++ i)
    elemAlign a = show (elemBits a `div` 8)
    loadElem a p = def ("load " ++ elemTy a ++ ", ptr " ++ p ++ ", align " ++ elemAlign a) >>= widenTo "i64" "double" a
    loadElems a p =
      def ("load <8 x " ++ elemTy a ++ ">, ptr " ++ p ++ ", align " ++ elemAlign a) >>= widenTo v8 "<8 x double>" a
    widenTo wt ft a x = widenG (loadTagOf a) wt ft x
    -- a word as what the array stores for it: its low bits, or the
    -- nearest Float of 32 bits (one rounding)
    narrowTo a x
      | elemBits a == 64 = pure x
      | elemKind a == 0 = def ("bitcast i64 " ++ x ++ " to double") >>= \d -> def ("fptrunc double " ++ d ++ " to " ++ elemTy a)
      | otherwise = def ("trunc i64 " ++ x ++ " to " ++ elemTy a)

    -- an input's value (of eight slots, or of one) from the slot whose
    -- place in its column is off
    loadIn vec i t off
      | t == TWord = do
          p <- wordAt ("%in" ++ show i) off
          if vec then load v8 p else load "i64" p
      | otherwise = do
          q <- def ("lshr i64 " ++ off ++ ", 3")
          p <- def ("getelementptr i8, ptr %in" ++ show i ++ ", i64 " ++ q)
          r <- def ("and i64 " ++ off ++ ", 7")
          if vec
            then do
              w <- def ("load i16, ptr " ++ p ++ ", align 1")
              r16 <- def ("trunc i64 " ++ r ++ " to i16")
              sh <- def ("lshr i16 " ++ w ++ ", " ++ r16)
              b <- def ("trunc i16 " ++ sh ++ " to i8")
              def ("bitcast i8 " ++ b ++ " to <8 x i1>")
            else do
              w <- def ("load i8, ptr " ++ p ++ ", align 1")
              r8 <- def ("trunc i64 " ++ r ++ " to i8")
              sh <- def ("lshr i8 " ++ w ++ ", " ++ r8)
              def ("trunc i8 " ++ sh ++ " to i1")

    gen :: String -> G ()
    gen sym = do
      forM_ (zip [0 :: Int ..] ins) \(i, _) -> do
        let si = show i
        ln ("  %inp" ++ si ++ " = getelementptr ptr, ptr %ins, i64 " ++ si)
        ln ("  %in" ++ si ++ " = load ptr, ptr %inp" ++ si)
        ln ("  %stp" ++ si ++ " = getelementptr i64, ptr %strides, i64 " ++ si)
        ln ("  %st" ++ si ++ " = load i64, ptr %stp" ++ si)
      forM_ [0 .. k - 1] \g -> do
        let sg = show g
        ln ("  %outp" ++ sg ++ " = getelementptr ptr, ptr %outs, i64 " ++ sg)
        ln ("  %out" ++ sg ++ " = load ptr, ptr %outp" ++ sg)
      forM_ (zip [0 :: Int ..] letOuts) \(o, _) -> do
        let so = show o
        ln ("  %loutp" ++ so ++ " = getelementptr ptr, ptr %outs, i64 " ++ so)
        ln ("  %lout" ++ so ++ " = load ptr, ptr %loutp" ++ so)
      forM_ constStarts \(n, at) -> ln ("  %k" ++ n ++ " = getelementptr i64, ptr " ++ (if baked then "@" ++ sym ++ "_k" else "%k") ++ ", i64 " ++ show at)
      forM_ (zip [0 :: Int ..] arrays) \(i, _) -> mapM_ ln (arrayLines "%arrs" i)
      -- (what a read out of bounds reads: 0)
      zero <- alloca "i64"
      store "i64" "0" zero
      ln "  %nseg = load i64, ptr %seg"
      forM_ (zip [1 :: Int ..] ["segq", "segstart", "segcount", "seglen"]) \(i, n) -> do
        ln ("  %" ++ n ++ "p = getelementptr ptr, ptr %seg, i64 " ++ show i)
        ln ("  %" ++ n ++ " = load ptr, ptr %" ++ n ++ "p")
      -- (the numbers of the segments of the loop the total is carried over)
      when (carriedOver > 0) do
        ln "  %erasp = getelementptr ptr, ptr %seg, i64 5"
        ln "  %eras = load ptr, ptr %erasp"
        ln ("  %erap = getelementptr ptr, ptr %eras, i64 " ++ show (carriedOver - 1))
        ln "  %era = load ptr, ptr %erap"
      -- the values that are one for the batch: (as a word, as eight)
      runc <- forM [(i, v) | (i, (v, _, MRun)) <- zip [0 :: Int ..] ins] \(i, v) -> do
        w <- load "i64" ("%in" ++ show i)
        wv <- splat "i64" w
        pure (v, (w, wv))
      let runS = Map.fromList [(v, w) | (v, (w, _)) <- runc]
          runV = Map.fromList [(v, w) | (v, (_, w)) <- runc]
          zS = map (atomN False runS) zs
          comb = combWith sym runS runV
          comb' vec a b = do
            (r, f) <- comb vec a b
            failIf f
            pure r
      -- a reduce's starting value through the lanes' tree (what a segment
      -- shorter than eight starts from), and whether that failed
      zt <-
        if kind /= KReduce
          then pure Nothing
          else do
            (a, fa) <- comb False zS zS
            (b, fb) <- comb False a a
            (c, fc) <- comb False b b
            f1 <- def ("or i1 " ++ fa ++ ", " ++ fb)
            f2 <- def ("or i1 " ++ f1 ++ ", " ++ fc)
            pure (Just (c, f2))
      -- (a carried reduce: what its end reads, for the close that ends it)
      when carriedReduce do
        fp <- def ("ptrtoint ptr @" ++ sym ++ "_end to i64")
        wordAt "%st" (show (irjFn k)) >>= store "i64" fp
        kp <- def "ptrtoint ptr %k to i64"
        wordAt "%st" (show (irjK k)) >>= store "i64" kp
        forM_ (zip [0 :: Int ..] runVars) \(i, v) -> wordAt "%st" (show (irjRun k + i)) >>= store "i64" (Map.findWithDefault "0" v runS)
      tv <- alloca "i64"
      store "i64" "0" tv
      -- (how many more segments than one a turn of the loop has done)
      adv <- alloca "i64"
      loopBy adv "%nseg" \s -> do
        let field n = wordAt ("%" ++ n) s >>= load "i64"
        n <- field "segcount"
        from <- field "segstart"
        len <- field "seglen"
        q <- field "segq"
        t <- load "i64" tv
        end <- def ("add i64 " ++ from ++ ", " ++ n)
        lastP <- def ("icmp eq i64 " ++ end ++ ", " ++ len)
        firstP <- def ("icmp eq i64 " ++ from ++ ", 0")
        -- the enclosing block's values for this segment
        segc <- forM [(i, v, ty) | (i, (v, ty, MSeg)) <- zip [0 :: Int ..] ins] \(i, v, ty) -> do
          off <- def ("mul i64 " ++ q ++ ", %st" ++ show i)
          w <- loadIn False i ty off
          wv <- splat (if ty == TBool then "i1" else "i64") w
          pure (v, (w, wv))
        -- (where the running value starts again: at a segment's start,
        -- or, carried, at the first under a new segment out there, or
        -- where that segment's 'anew' says to)
        -- (and the number of the segment out there it went on from)
        (startP, was) <-
          if carriedOver == 0
            then pure (firstP, "0")
            else do
              era <- wordAt "%era" s >>= load "i64"
              seenP <- wordAt "%st" (show seenWord)
              seen <- load "i64" seenP
              new0 <- def ("icmp ne i64 " ++ era ++ ", " ++ seen)
              new <-
                foldM
                  (\acc v -> maybe (pure acc) (\(w, _) -> def ("or i1 " ++ acc ++ ", " ++ w)) (lookup v segc))
                  new0
                  anews
              whenG firstP (store "i64" era seenP)
              (,seen) <$> def ("and i1 " ++ firstP ++ ", " ++ new)
        -- whether each Until's segment has had its slot: no at the
        -- segment's start, and else what the piece before this one kept
        passedAt <- fmap Map.fromList . forM untils $ \(j, w) -> do
          place <- alloca "i64"
          kept <- wordAt "%st" (show w) >>= load "i64"
          v <- def ("select i1 " ++ firstP ++ ", i64 0, i64 " ++ kept)
          store "i64" v place
          pure (j, place)
        let segS = Map.fromList [(v, w) | (v, (w, _)) <- segc]
            segV = Map.fromList [(v, w) | (v, (_, w)) <- segc]
        -- where each run starts for this piece, and its step: 1. (The
        -- enclosing block has checked that the segment's whole run is in
        -- bounds wherever the run's slots are read for anything, so a piece
        -- that isn't is one whose reads nothing uses: a side of an alignWith
        -- that has ended. It reads zeros, as the interpreter's run does: the
        -- module's block of them, with a step of 0.)
        runp <- fmap Map.fromList . forM [(j, a, b) | (j, ILet _ (LoadRun a b) _) <- zip [0 :: Int ..] items] $ \(j, a, b) -> do
          let ai = arrIx a
          at0 <- def ("add i64 " ++ atomN False (Map.union segS runS) b ++ ", " ++ from)
          c1 <- def ("icmp ugt i64 " ++ at0 ++ ", %asz" ++ ai)
          room <- def ("sub i64 %asz" ++ ai ++ ", " ++ at0)
          c2 <- def ("icmp ugt i64 " ++ n ++ ", " ++ room)
          bad <- def ("or i1 " ++ c1 ++ ", " ++ c2)
          q0 <- elemAt a ("%ab" ++ ai) at0
          q <- def ("select i1 " ++ bad ++ ", ptr @" ++ sym ++ "_z, ptr " ++ q0)
          step <- def ("select i1 " ++ bad ++ ", i64 0, i64 1")
          pure (j, (q, step))
        -- and each run by steps: where it starts for this piece, and its
        -- step (the piece's elements in bounds, or the run is abandoned)
        stepp <- fmap Map.fromList . forM [(j, a, b, sa) | (j, ILet _ (LoadStep a b sa) _) <- zip [0 :: Int ..] items] $ \(j, a, b, sa) -> do
          let ai = arrIx a
              env = Map.union segS runS
              sv = atomN False env sa
              bs = atomN False env b
              -- (a place: at least 0 and below the size, as Ints, which a
              -- sum of something below the size and a product that didn't
              -- wrap is right for)
              outside x = do
                lo <- def ("icmp slt i64 " ++ x ++ ", 0")
                hi <- def ("icmp sge i64 " ++ x ++ ", %asz" ++ ai)
                def ("or i1 " ++ lo ++ ", " ++ hi)
          o0 <- def ("icmp uge i64 " ++ bs ++ ", %asz" ++ ai)
          (off, o1) <- wrapping "smul" from sv
          at0 <- def ("add i64 " ++ bs ++ ", " ++ off)
          o2 <- outside at0
          nm1 <- def ("sub i64 " ++ n ++ ", 1")
          (len', o3) <- wrapping "smul" nm1 sv
          o4 <- def ("add i64 " ++ at0 ++ ", " ++ len') >>= outside
          bad <- foldM (\x y -> def ("or i1 " ++ x ++ ", " ++ y)) o0 [o1, o2, o3, o4]
          some <- def ("icmp ne i64 " ++ n ++ ", 0")
          def ("and i1 " ++ bad ++ ", " ++ some) >>= failIf
          q' <- elemAt a ("%ab" ++ ai) at0
          pure (j, (q', sv))
        let -- the names of every variable at a slot (or eight from it)
            element vec pos = do
              loaded <- forM [(i, v, ty) | (i, (v, ty, MSlot)) <- zip [0 :: Int ..] ins] \(i, v, ty) -> do
                off <- def ("mul i64 " ++ pos ++ ", %st" ++ show i)
                x <- loadIn vec i ty off
                pure (v, x)
              rel <- def ("sub i64 " ++ pos ++ ", " ++ t)
              let env0 = Map.unions [Map.fromList loaded, if vec then segV else segS, if vec then runV else runS]
              foldM (item vec rel) env0 (zip [0 :: Int ..] items)
            item vec rel env (j, it) = case it of
              ICheck p ok -> do
                let bt = if vec then "<8 x i1>" else "i1"
                nok <- def ("xor " ++ bt ++ " " ++ atomN vec env ok ++ ", " ++ (if vec then "splat (i1 true)" else "true"))
                bad <- def ("and " ++ bt ++ " " ++ atomN vec env p ++ ", " ++ nok)
                f <-
                  if vec
                    then def ("bitcast <8 x i1> " ++ bad ++ " to i8") >>= \b -> def ("icmp ne i8 " ++ b ++ ", 0")
                    else pure bad
                failIf f
                pure env
              ILet _ Index v -> do
                i0 <- def ("add i64 " ++ from ++ ", " ++ rel)
                r <-
                  if vec
                    then splat "i64" i0 >>= \sv -> def ("add " ++ v8 ++ " " ++ sv ++ ", <i64 0, i64 1, i64 2, i64 3, i64 4, i64 5, i64 6, i64 7>")
                    else pure i0
                pure (Map.insert v r env)
              ILet _ (LoadRun a _) v -> do
                let (base, step) = Map.findWithDefault ("poison", "1") j runp
                at <- def ("mul i64 " ++ rel ++ ", " ++ step)
                q <- elemAt a base at
                r <- if vec then loadElems a q else loadElem a q
                pure (Map.insert v r env)
              ILet _ (LoadStep a _ _) v -> do
                let (p0, sv) = Map.findWithDefault ("poison", "0") j stepp
                    one r = def ("mul i64 " ++ r ++ ", " ++ sv) >>= elemAt a p0 >>= loadElem a
                r <-
                  if vec
                    then
                      foldM
                        ( \acc l -> do
                            w <- def ("add i64 " ++ rel ++ ", " ++ show l) >>= one
                            def ("insertelement " ++ v8 ++ " " ++ acc ++ ", i64 " ++ w ++ ", i64 " ++ show l)
                        )
                        "poison"
                        [0 .. 7 :: Int]
                    else one rel
                pure (Map.insert v r env)
              ILet _ (Load a ix) v -> do
                let ai = arrIx a
                    one i = do
                      c <- def ("icmp ult i64 " ++ i ++ ", %asz" ++ ai)
                      q <- elemAt a ("%ab" ++ ai) i
                      sel <- def ("select i1 " ++ c ++ ", ptr " ++ q ++ ", ptr " ++ zero)
                      loadElem a sel
                r <-
                  if vec
                    then
                      foldM
                        ( \acc l -> do
                            i <- def ("extractelement " ++ v8 ++ " " ++ atomN vec env ix ++ ", i64 " ++ show l)
                            w <- one i
                            def ("insertelement " ++ v8 ++ " " ++ acc ++ ", i64 " ++ w ++ ", i64 " ++ show l)
                        )
                        "poison"
                        [0 .. 7 :: Int]
                    else one (atomN vec env ix)
                pure (Map.insert v r env)
              IEmit {} -> pure env
              IUntil a v -> do
                let place = Map.findWithDefault "poison" j passedAt
                    h = atomN vec env a
                was <- load "i64" place
                before <- def ("icmp eq i64 " ++ was ++ ", 0")
                r <-
                  if not vec
                    then do
                      def ("zext i1 " ++ h ++ " to i64") >>= \hw -> def ("or i64 " ++ was ++ ", " ++ hw) >>= \now -> store "i64" now place
                      pure before
                    else do
                      -- (the lanes up to the first that has it, by their
                      -- numbers: a comparison of words, which a select of
                      -- words takes as it is; no lane if the segment has
                      -- had its slot)
                      limitP <- alloca "i64"
                      def ("select i1 " ++ before ++ ", i64 8, i64 -1") >>= \l -> store "i64" l limitP
                      some <- def ("call i1 @llvm.vector.reduce.or.v8i1(<8 x i1> " ++ h ++ ")")
                      whenG some do
                        bits <- def ("bitcast <8 x i1> " ++ h ++ " to i8")
                        first <- def ("call i8 @llvm.cttz.i8(i8 " ++ bits ++ ", i1 true)") >>= \f -> def ("zext i8 " ++ f ++ " to i64")
                        def ("select i1 " ++ before ++ ", i64 " ++ first ++ ", i64 -1") >>= \l -> store "i64" l limitP
                        store "i64" "1" place
                      limit <- load "i64" limitP
                      lim <- splat "i64" limit
                      def ("icmp sle " ++ v8 ++ " " ++ iota ++ ", " ++ lim)
                pure (Map.insert v r env)
              ILet ty e v -> (\r -> Map.insert v r env) <$> expG sym vec env j ty e
            elems vec pos = (\env -> (map (atomN vec env) xs, atomN vec env pres)) <$> element vec pos
            at i = def ("add i64 " ++ t ++ ", " ++ i)
            -- so many values (each from its number), in a tree: two of a
            -- height make one of the next as they come, so that few are
            -- held at once
            treeBy fetch h = do
              let push st v = case st of
                    (m, top) : rest | m == fst v -> comb' True top (snd v) >>= \r -> push rest (2 * m, r)
                    _ -> pure (v : st)
              st <- foldM (\st u -> fetch u >>= \x -> push st (1 :: Int, x)) [] [0 .. h - 1 :: Int]
              case st of
                [(_, r)] -> pure r
                _ -> pure (replicate k "poison")
            -- the running value's places, started where the segment does
            -- (by a branch: a segment that starts here doesn't wait for
            -- what the one before it kept)
            places ty zvals stAt = do
              ps <- forM zvals \_ -> alloca ty
              lFirst <- label
              lKept <- label
              lSet <- label
              cbr startP lFirst lKept
              start lFirst
              forM_ (zip ps zvals) \(p, z) -> store ty z p
              br lSet
              start lKept
              forM_ (zip [0 :: Int ..] ps) \(g, p) -> stAt g >>= load ty >>= \v -> store ty v p
              br lSet
              start lSet
              pure ps
            keep ty ps stAt = forM_ (zip [0 :: Int ..] ps) \(g, p) -> do
              v <- load ty p
              d <- stAt g
              store ty v d
            stWord g = wordAt "%st" (show g)
            stVec g = def ("getelementptr " ++ v8 ++ ", ptr %st, i64 " ++ show g)
            give ps = forM_ (zip [0 :: Int ..] ps) \(g, p) -> do
              v <- load "i64" p
              d <- wordAt ("%out" ++ show g) q
              store "i64" v d
        lAfter <- label
        when across do
          lTry <- label
          lGroup <- label
          lSingle <- label
          s8 <- def ("add i64 " ++ s ++ ", 8")
          fits <- def ("icmp ule i64 " ++ s8 ++ ", %nseg")
          cbr fits lTry lSingle
          start lTry
          -- eight whole segments of this one's length, of slots next to
          -- each other in the enclosing block
          let seg8 name = wordAt ("%" ++ name) s >>= load v8
          cnt <- seg8 "segcount"
          st8 <- seg8 "segstart"
          ln8 <- seg8 "seglen"
          q8 <- seg8 "segq"
          nS <- splat "i64" n
          qI <- splat "i64" q >>= \qS -> def ("add " ++ v8 ++ " " ++ qS ++ ", " ++ iota)
          c1 <- def ("icmp eq " ++ v8 ++ " " ++ cnt ++ ", " ++ nS)
          c2 <- def ("icmp eq " ++ v8 ++ " " ++ st8 ++ ", zeroinitializer")
          c3 <- def ("icmp eq " ++ v8 ++ " " ++ ln8 ++ ", " ++ nS)
          c4 <- def ("icmp eq " ++ v8 ++ " " ++ q8 ++ ", " ++ qI)
          c12 <- def ("and <8 x i1> " ++ c1 ++ ", " ++ c2)
          c34 <- def ("and <8 x i1> " ++ c3 ++ ", " ++ c4)
          okg <- def ("and <8 x i1> " ++ c12 ++ ", " ++ c34) >>= allOf
          cbr okg lGroup lSingle
          start lGroup
          -- the enclosing block's values, a lane for each segment
          grp <- forM [(i, v, ty) | (i, (v, ty, MSeg)) <- zip [0 :: Int ..] ins] \(i, v, ty) -> do
            off <- def ("mul i64 " ++ q ++ ", %st" ++ show i)
            w <- loadIn True i ty off
            pure (v, w)
          let envG = Map.union (Map.fromList grp) runV
          -- (each segment's runs are in bounds)
          forM_ [(a, b) | ILet _ (LoadRun a b) _ <- items] \(a, b) -> do
            szv <- splat "i64" ("%asz" ++ arrIx a)
            let bv = atomN True envG b
            b1 <- def ("icmp ugt " ++ v8 ++ " " ++ bv ++ ", " ++ szv)
            room <- def ("sub " ++ v8 ++ " " ++ szv ++ ", " ++ bv)
            b2 <- def ("icmp ugt " ++ v8 ++ " " ++ nS ++ ", " ++ room)
            def ("or <8 x i1> " ++ b1 ++ ", " ++ b2) >>= anyOf >>= failIf
          -- (each run by steps: one step for the eight, or they go one
          -- by one; every segment's run in bounds)
          stepG <- fmap Map.fromList . forM [(j, a, b, sa) | (j, ILet _ (LoadStep a b sa) _) <- zip [0 :: Int ..] items] $ \(j, a, b, sa) -> do
            let stv = atomN True envG sa
                bv = atomN True envG b
            s0 <- def ("extractelement " ++ v8 ++ " " ++ stv ++ ", i64 0")
            one' <- splat "i64" s0 >>= \sp -> def ("icmp eq " ++ v8 ++ " " ++ stv ++ ", " ++ sp) >>= allOf
            lOne <- label
            cbr one' lOne lSingle
            start lOne
            nm1 <- def ("sub i64 " ++ n ++ ", 1")
            (len', o1) <- wrapping "smul" nm1 s0
            lastV <- splat "i64" len' >>= \lv -> def ("add " ++ v8 ++ " " ++ bv ++ ", " ++ lv)
            szv <- splat "i64" ("%asz" ++ arrIx a)
            w0 <- def ("icmp uge " ++ v8 ++ " " ++ bv ++ ", " ++ szv)
            w1 <- def ("icmp slt " ++ v8 ++ " " ++ lastV ++ ", zeroinitializer")
            w2 <- def ("icmp sge " ++ v8 ++ " " ++ lastV ++ ", " ++ szv)
            w01 <- def ("or <8 x i1> " ++ w0 ++ ", " ++ w1)
            anyBad <- def ("or <8 x i1> " ++ w01 ++ ", " ++ w2) >>= anyOf
            bad <- def ("or i1 " ++ anyBad ++ ", " ++ o1)
            some <- def ("icmp ne i64 " ++ n ++ ", 0")
            def ("and i1 " ++ bad ++ ", " ++ some) >>= failIf
            pure (j, (bv, s0))
          -- each run's start for each of the eight, and whether the starts
          -- are next to each other, or all the same: an element of each is
          -- then one read
          runG <- fmap Map.fromList . forM ([(j, a, atomN True envG b) | (j, ILet _ (LoadRun a b) _) <- zip [0 :: Int ..] items] ++ [(j, a, fst (Map.findWithDefault ("poison", "0") j stepG)) | (j, ILet _ (LoadStep a _ _) _) <- zip [0 :: Int ..] items]) $ \(j, a, bv) -> do
            ps <- forM [0 .. 7 :: Int] \l -> do
              bl <- def ("extractelement " ++ v8 ++ " " ++ bv ++ ", i64 " ++ show l)
              elemAt a ("%ab" ++ arrIx a) bl
            b0 <- def ("extractelement " ++ v8 ++ " " ++ bv ++ ", i64 0") >>= splat "i64"
            next <- def ("add " ++ v8 ++ " " ++ b0 ++ ", " ++ iota) >>= \nx' -> def ("icmp eq " ++ v8 ++ " " ++ bv ++ ", " ++ nx') >>= allOf
            same <- def ("icmp eq " ++ v8 ++ " " ++ bv ++ ", " ++ b0) >>= allOf
            wide <- def ("or i1 " ++ next ++ ", " ++ same)
            pure (j, (ps, next, same, wide))
          let -- a run's element at a place from its start, for each of the eight
              -- (given which it is, for code that is for one way only)
              runAt cls j off = case cls >>= Map.lookup j of
                Just True -> elemAt (arrOfItem j) (head (runPs j)) off >>= loadElems (arrOfItem j)
                Just False -> elemAt (arrOfItem j) (head (runPs j)) off >>= loadElem (arrOfItem j) >>= splat "i64"
                Nothing -> runAtAny j off
              runPs j = let (ps, _, _, _) = Map.findWithDefault (["poison"], "false", "false", "false") j runG in ps
              runAtAny j off = do
                let (ps, next, same, _) = Map.findWithDefault ([], "false", "false", "false") j runG
                    aj = arrOfItem j
                    at' p = elemAt aj p off
                out <- alloca v8
                lC <- label
                lN <- label
                lE <- label
                lG <- label
                lJ <- label
                cbr next lC lN
                start lC
                at' (head ps) >>= loadElems aj >>= \v -> store v8 v out
                br lJ
                start lN
                cbr same lE lG
                start lE
                at' (head ps) >>= loadElem aj >>= splat "i64" >>= \v -> store v8 v out
                br lJ
                start lG
                v <-
                  foldM
                    ( \acc (l, p) -> do
                        w <- at' p >>= loadElem aj
                        def ("insertelement " ++ v8 ++ " " ++ acc ++ ", i64 " ++ w ++ ", i64 " ++ show l)
                    )
                    "poison"
                    (zip [0 :: Int ..] ps)
                store v8 v out
                br lJ
                start lJ
                load v8 out
              -- an array's words at eight places: one read if the places
              -- are next to each other, or all the same
              gather a idx bounds = do
                let ai = arrIx a
                    one i = do
                      d <- elemAt a ("%ab" ++ ai) i
                      if bounds
                        then do
                          c <- def ("icmp ult i64 " ++ i ++ ", %asz" ++ ai)
                          def ("select i1 " ++ c ++ ", ptr " ++ d ++ ", ptr " ++ zero) >>= loadElem a
                        else loadElem a d
                out <- alloca v8
                i0 <- def ("extractelement " ++ v8 ++ " " ++ idx ++ ", i64 0")
                s0 <- splat "i64" i0
                next <- def ("add " ++ v8 ++ " " ++ s0 ++ ", " ++ iota) >>= \nx' -> def ("icmp eq " ++ v8 ++ " " ++ idx ++ ", " ++ nx') >>= allOf
                inb <-
                  if bounds
                    then do
                      c <- def ("icmp ult i64 " ++ i0 ++ ", %asz" ++ ai)
                      room <- def ("sub i64 %asz" ++ ai ++ ", " ++ i0)
                      c' <- def ("icmp uge i64 " ++ room ++ ", 8")
                      def ("and i1 " ++ c ++ ", " ++ c')
                    else pure "true"
                nextOk <- def ("and i1 " ++ next ++ ", " ++ inb)
                lC <- label
                lN <- label
                lE <- label
                lG <- label
                lJ <- label
                cbr nextOk lC lN
                start lC
                elemAt a ("%ab" ++ ai) i0 >>= loadElems a >>= \v -> store v8 v out
                br lJ
                start lN
                same <- def ("icmp eq " ++ v8 ++ " " ++ idx ++ ", " ++ s0) >>= allOf
                cbr same lE lG
                start lE
                one i0 >>= splat "i64" >>= \v -> store v8 v out
                br lJ
                start lG
                v <-
                  foldM
                    ( \acc l -> do
                        i <- def ("extractelement " ++ v8 ++ " " ++ idx ++ ", i64 " ++ show l)
                        w <- one i
                        def ("insertelement " ++ v8 ++ " " ++ acc ++ ", i64 " ++ w ++ ", i64 " ++ show l)
                    )
                    "poison"
                    [0 .. 7 :: Int]
                store v8 v out
                br lJ
                start lJ
                load v8 out
              -- the names of every variable at a slot of each of the eight
              elementX cls i = do
                loaded <- forM [(ix, v, ty) | (ix, (v, ty, MSlot)) <- zip [0 :: Int ..] ins] \(ix, v, ty) -> do
                  let lt = if ty == TBool then "i1" else "i64"
                  x <-
                    foldM
                      ( \acc l -> do
                          pl <- def ("mul i64 " ++ n ++ ", " ++ show l)
                          p1 <- def ("add i64 " ++ t ++ ", " ++ pl)
                          p2 <- def ("add i64 " ++ p1 ++ ", " ++ i)
                          off <- def ("mul i64 " ++ p2 ++ ", %st" ++ show ix)
                          w <- loadIn False ix ty off
                          def ("insertelement <8 x " ++ lt ++ "> " ++ acc ++ ", " ++ lt ++ " " ++ w ++ ", i64 " ++ show l)
                      )
                      "poison"
                      [0 .. 7 :: Int]
                  pure (v, x)
                foldM (itemX cls i) (Map.union (Map.fromList loaded) envG) (zip [0 :: Int ..] items)
              itemX cls i env (j, it) = case it of
                ILet _ Index v -> (\r -> Map.insert v r env) <$> splat "i64" i
                ILet _ (LoadRun {}) v -> (\r -> Map.insert v r env) <$> runAt cls j i
                ILet _ (LoadStep {}) v -> do
                  let (_, s0) = Map.findWithDefault ("poison", "0") j stepG
                  off <- def ("mul i64 " ++ i ++ ", " ++ s0)
                  (\r -> Map.insert v r env) <$> runAt cls j off
                ILet _ (Load a ix) v -> (\r -> Map.insert v r env) <$> gather a (atomN True env ix) True
                _ -> item True "0" env (j, it)
              elemsX cls i = (\env -> (map (atomN True env) xs, atomN True env pres)) <$> elementX cls i
              giveV rs = forM_ (zip [0 :: Int ..] rs) \(g, w) -> do
                d <- wordAt ("%out" ++ show g) q
                h <- fresh
                mapM_ ln (storeV True v8 w d (h ++ "_"))
              reduceX cls = do
                -- reduce's order for each segment: its eight accumulators
                -- one at a time (the slots 8c + j for accumulator j), each
                -- of them a lane for each segment
                resV <- forM [1 .. k] \_ -> alloca v8
                let serialX fromI = loopG fromI n \i -> do
                      (x, _) <- elemsX cls i
                      cur <- mapM (load v8) resV
                      r <- comb' True cur x
                      forM_ (zip r resV) \(w, a) -> store v8 w a
                lShortG <- label
                lLongG <- label
                lOutG <- label
                shortG <- def ("icmp ult i64 " ++ n ++ ", 8")
                cbr shortG lShortG lLongG
                start lShortG
                forM_ zt \(zw, zf) -> do
                  failIf zf
                  forM_ (zip zw resV) \(w, a) -> splat "i64" w >>= \sv -> store v8 sv a
                serialX "0"
                br lOutG
                start lLongG
                accm <- forM [1 .. k] \_ -> alloca ("[8 x " ++ v8 ++ "]")
                let accAt m j = def ("getelementptr " ++ v8 ++ ", ptr " ++ m ++ ", i64 " ++ j)
                forM_ (zip accm zS) \(m, z) -> do
                  zv <- splat "i64" z
                  forM_ [0 .. 7 :: Int] \j -> accAt m (show j) >>= store v8 zv
                nrG <- def ("lshr i64 " ++ n ++ ", 7")
                nvG <- def ("lshr i64 " ++ n ++ ", 3")
                posG <- alloca "i64"
                loopG "0" "8" \j -> do
                  accj <- mapM (\m -> accAt m j) accm
                  let intoJ tr = do
                        cur <- mapM (load v8) accj
                        r <- comb' True cur tr
                        forM_ (zip r accj) \(w, a) -> store v8 w a
                      fetchAt base u = do
                        s1 <- def ("add i64 " ++ base ++ ", " ++ show (8 * u))
                        s2 <- def ("add i64 " ++ s1 ++ ", " ++ j)
                        fst <$> elemsX cls s2
                  loopG "0" nrG \r -> do
                    base <- def ("shl i64 " ++ r ++ ", 7")
                    treeBy (fetchAt base) 16 >>= intoJ
                  def ("shl i64 " ++ nrG ++ ", 7") >>= \p0 -> store "i64" p0 posG
                  forM_ [8, 4, 2, 1 :: Int] \h -> do
                    bit <- def ("and i64 " ++ nvG ++ ", " ++ show h)
                    c <- def ("icmp ne i64 " ++ bit ++ ", 0")
                    whenG c do
                      base <- load "i64" posG
                      treeBy (fetchAt base) h >>= intoJ
                      def ("add i64 " ++ base ++ ", " ++ show (8 * h)) >>= \nx' -> store "i64" nx' posG
                lanes <- forM [0 .. 7 :: Int] \l -> mapM (\m -> accAt m (show l) >>= load v8) accm
                p04 <- comb' True (lanes !! 0) (lanes !! 4)
                p26 <- comb' True (lanes !! 2) (lanes !! 6)
                p15 <- comb' True (lanes !! 1) (lanes !! 5)
                p37 <- comb' True (lanes !! 3) (lanes !! 7)
                pa <- comb' True p04 p26
                pb <- comb' True p15 p37
                r <- comb' True pa pb
                forM_ (zip r resV) \(w, a) -> store v8 w a
                def ("shl i64 " ++ nvG ++ ", 3") >>= serialX
                br lOutG
                start lOutG
                mapM (load v8) resV >>= giveV
          if serial
            then do
              accs <- forM zS \z -> do
                a <- alloca v8
                splat "i64" z >>= \zv -> store v8 zv a
                pure a
              loopG "0" n \i -> do
                (x, p) <- elemsX Nothing i
                cur <- mapM (load v8) accs
                r <- comb' True cur x
                forM_ (zip3 accs r cur) \(a, new, old) -> do
                  v <- if pres == LitB True then pure new else def ("select <8 x i1> " ++ p ++ ", " ++ v8 ++ " " ++ new ++ ", " ++ v8 ++ " " ++ old)
                  store v8 v a
              mapM (load v8) accs >>= giveV
            else do
              -- the same code once for each way the runs can lie (each next
              -- to each other, or shared), which is the same for the whole
              -- group, so that a read has nothing to decide; and once more
              -- for runs that lie any other way
              let js = Map.keys runG
                  ways = (if length js <= 2 then map (Just . Map.fromList . zip js) (mapM (const [True, False]) js) else []) ++ [Nothing]
              lDoneG <- label
              forM_ ways \cls -> do
                fits <-
                  foldM
                    ( \x (j, isNext) -> do
                        let (_, next, same, _) = Map.findWithDefault ([], "false", "false", "false") j runG
                        def ("and i1 " ++ x ++ ", " ++ (if isNext then next else same))
                    )
                    "true"
                    (maybe [] Map.toList cls)
                lThis <- label
                lElse <- label
                cbr fits lThis lElse
                start lThis
                reduceX cls
                br lDoneG
                start lElse
              br lSingle
              start lDoneG
          t8 <- def ("shl i64 " ++ n ++ ", 3")
          def ("add i64 " ++ t ++ ", " ++ t8) >>= \tn -> store "i64" tn tv
          store "i64" "7" adv
          br lAfter
          start lSingle
        case kind of
          KStore -> case reverse items of
            IEmit (StoreAt a off) [w] _ : _ -> do
              let ai = arrIx a
              -- (the piece's elements are in the array, or the run is
              -- abandoned: the checks before the loop say they are)
              at0 <- def ("add i64 " ++ atomN False (Map.union segS runS) off ++ ", " ++ from)
              c1 <- def ("icmp ugt i64 " ++ at0 ++ ", %asz" ++ ai)
              room <- def ("sub i64 %asz" ++ ai ++ ", " ++ at0)
              c2 <- def ("icmp ugt i64 " ++ n ++ ", " ++ room)
              def ("or i1 " ++ c1 ++ ", " ++ c2) >>= failIf
              d0 <- elemAt a ("%ab" ++ ai) at0
              loopG "0" n \i -> do
                pos <- at i
                env <- element False pos
                nw <- narrowTo a (atomN False env w)
                p <- elemAt a d0 i
                ln ("  store " ++ elemTy a ++ " " ++ nw ++ ", ptr " ++ p ++ ", align " ++ elemAlign a)
            _ -> pure ()
          KLets _ -> do
            -- The piece's slots, eight at a time from the first whose
            -- place in the batch is a multiple of eight (a column of
            -- Booleans is a bit a slot: eight are a byte of it), one at a
            -- time before that and after the last whole eight.
            let give vec env pos = forM_ (zip [0 :: Int ..] letOuts) \(o, (v, ty)) -> do
                  let x = atomN vec env (Var v)
                      out = "%lout" ++ show o
                  case (ty == TBool, vec) of
                    (False, _) -> wordAt out pos >>= store (if vec then v8 else "i64") x
                    (True, True) -> do
                      b <- def ("bitcast <8 x i1> " ++ x ++ " to i8")
                      q' <- def ("lshr i64 " ++ pos ++ ", 3")
                      p <- def ("getelementptr i8, ptr " ++ out ++ ", i64 " ++ q')
                      ln ("  store i8 " ++ b ++ ", ptr " ++ p ++ ", align 1")
                    (True, False) -> do
                      q' <- def ("lshr i64 " ++ pos ++ ", 3")
                      p <- def ("getelementptr i8, ptr " ++ out ++ ", i64 " ++ q')
                      r <- def ("and i64 " ++ pos ++ ", 7") >>= \r64 -> def ("trunc i64 " ++ r64 ++ " to i8")
                      w <- def ("load i8, ptr " ++ p ++ ", align 1")
                      m <- def ("shl i8 1, " ++ r)
                      nm <- def ("xor i8 " ++ m ++ ", -1")
                      cleared <- def ("and i8 " ++ w ++ ", " ++ nm)
                      bit <- def ("zext i1 " ++ x ++ " to i8") >>= \z -> def ("shl i8 " ++ z ++ ", " ++ r)
                      w' <- def ("or i8 " ++ cleared ++ ", " ++ bit)
                      ln ("  store i8 " ++ w' ++ ", ptr " ++ p ++ ", align 1")
                while cond act = do
                  h <- label
                  b <- label
                  e <- label
                  br h
                  start h
                  c <- cond
                  cbr c b e
                  start b
                  () <- act
                  br h
                  start e
            endP <- def ("add i64 " ++ t ++ ", " ++ n)
            posv <- alloca "i64"
            store "i64" t posv
            let single = do
                  pos <- load "i64" posv
                  env <- element False pos
                  give False env pos
                  def ("add i64 " ++ pos ++ ", 1") >>= \p1 -> store "i64" p1 posv
            while
              ( do
                  pos <- load "i64" posv
                  inside <- def ("icmp ult i64 " ++ pos ++ ", " ++ endP)
                  odd' <- def ("and i64 " ++ pos ++ ", 7") >>= \r -> def ("icmp ne i64 " ++ r ++ ", 0")
                  def ("and i1 " ++ inside ++ ", " ++ odd')
              )
              single
            while
              ( do
                  pos <- load "i64" posv
                  p8 <- def ("add i64 " ++ pos ++ ", 8")
                  def ("icmp ule i64 " ++ p8 ++ ", " ++ endP)
              )
              ( do
                  pos <- load "i64" posv
                  env <- element True pos
                  give True env pos
                  def ("add i64 " ++ pos ++ ", 8") >>= \p8 -> store "i64" p8 posv
              )
            while (load "i64" posv >>= \pos -> def ("icmp ult i64 " ++ pos ++ ", " ++ endP)) single
          KReduce | carriedReduce -> do
            -- A reduce carried from segment to segment (of a flattened
            -- loop), in reduce's order over the whole: rounds of 128 slots
            -- into the eight accumulators, a round's slots in a tree; a
            -- round that a segment ends in the middle of is finished from
            -- the elements kept in the state ('irjBuf'), with the next
            -- segment's. The close of the enclosing block ends it (the
            -- end: '@sym_end'); one that a new segment out there starts
            -- before that close has run is ended here, as the interpreter
            -- does.
            let sw o = wordAt "%st" (show o)
                bufAt g i = def ("add i64 " ++ i ++ ", " ++ show (irjBuf k + 128 * g)) >>= wordAt "%st"
                -- (a gap is the starting value)
                filled vec (ws, p)
                  | pres == LitB True = pure ws
                  | otherwise = do
                      zv <- if vec then mapM (splat "i64") zS else pure zS
                      forM (zip ws zv) \(w, z) -> def ("select " ++ (if vec then "<8 x i1> " else "i1 ") ++ p ++ ", " ++ (if vec then v8 else "i64") ++ " " ++ w ++ ", " ++ (if vec then v8 else "i64") ++ " " ++ z)
            whenG startP do
              live <- sw (irjLive k) >>= load "i64"
              done <- sw (irjDone k) >>= load "i64"
              c1 <- def ("icmp ne i64 " ++ live ++ ", 0")
              c2 <- def ("icmp ult i64 " ++ done ++ ", " ++ show irjSegments)
              c <- def ("and i1 " ++ c1 ++ ", " ++ c2)
              whenG c do
                e0 <- def ("mul i64 " ++ done ++ ", " ++ show (1 + k)) >>= \o -> def ("add i64 " ++ o ++ ", " ++ show (irjEnded k))
                wordAt "%st" e0 >>= store "i64" was
                e1 <- def ("add i64 " ++ e0 ++ ", 1") >>= wordAt "%st"
                fl <- def ("call i64 @" ++ sym ++ "_end(ptr %st, ptr " ++ e1 ++ ")")
                def ("icmp ne i64 " ++ fl ++ ", 0") >>= failIf
                def ("add i64 " ++ done ++ ", 1") >>= \d -> sw (irjDone k) >>= store "i64" d
              forM_ [0 .. 7] \l -> forM_ (zip [0 ..] zS) \(g, z) -> sw (l * k + g) >>= store "i64" z
              sw (irjCount k) >>= store "i64" "0"
              sw (irjRounds k) >>= store "i64" "0"
              sw (irjLive k) >>= store "i64" "1"
            -- the accumulators as eights: a word's eight lanes
            acc <- forM [0 .. k - 1] \g -> do
              p <- alloca v8
              v <- foldM (\vec l -> sw (l * k + g) >>= load "i64" >>= \w -> def ("insertelement " ++ v8 ++ " " ++ vec ++ ", i64 " ++ w ++ ", i64 " ++ show l)) "poison" [0 .. 7]
              store v8 v p
              pure p
            let into tr = do
                  cur <- mapM (load v8) acc
                  rr <- comb' True cur tr
                  forM_ (zip rr acc) \(w, p) -> store v8 w p
                -- the slot so many into the piece, kept at a place of the state's
                keepAt j d = do
                  pos <- at j
                  ws <- elems False pos >>= filled False
                  forM_ (zip [0 ..] ws) \(g, w) -> bufAt g d >>= store "i64" w
                -- so many slots from the one j0 into the piece, kept from
                -- the state's place d0: eight at a time, then one by one
                keepRange j0 d0 cnt = do
                  n8 <- def ("lshr i64 " ++ cnt ++ ", 3")
                  loopG "0" n8 \c -> do
                    c8 <- def ("shl i64 " ++ c ++ ", 3")
                    j <- def ("add i64 " ++ j0 ++ ", " ++ c8)
                    d <- def ("add i64 " ++ d0 ++ ", " ++ c8)
                    ws <- at j >>= elems True >>= filled True
                    forM_ (zip [0 ..] ws) \(g, w) -> bufAt g d >>= store v8 w
                  done8 <- def ("shl i64 " ++ n8 ++ ", 3")
                  loopG done8 cnt \i -> do
                    j <- def ("add i64 " ++ j0 ++ ", " ++ i)
                    def ("add i64 " ++ d0 ++ ", " ++ i) >>= keepAt j
                fromSlots base u = def ("add i64 " ++ base ++ ", " ++ show (8 * u)) >>= elems True >>= filled True
                fromKept u = forM [0 .. k - 1] \g -> bufAt g (show (8 * u)) >>= load v8
            have0 <- sw (irjCount k) >>= load "i64"
            haveP <- alloca "i64"
            store "i64" have0 haveP
            posP <- alloca "i64"
            store "i64" "0" posP
            -- the kept elements made a round first
            some <- def ("icmp ne i64 " ++ have0 ++ ", 0")
            whenG some do
              room <- def ("sub i64 128, " ++ have0)
              lt <- def ("icmp ult i64 " ++ n ++ ", " ++ room)
              m <- def ("select i1 " ++ lt ++ ", i64 " ++ n ++ ", i64 " ++ room)
              keepRange "0" have0 m
              h1 <- def ("add i64 " ++ have0 ++ ", " ++ m)
              store "i64" h1 haveP
              store "i64" m posP
              full <- def ("icmp eq i64 " ++ h1 ++ ", 128")
              whenG full do
                treeBy fromKept 16 >>= into
                store "i64" "0" haveP
                sw (irjRounds k) >>= store "i64" "1"
            -- whole rounds from the slots
            p0 <- load "i64" posP
            rest <- def ("sub i64 " ++ n ++ ", " ++ p0)
            nr <- def ("lshr i64 " ++ rest ++ ", 7")
            loopG "0" nr \rr -> do
              r7 <- def ("shl i64 " ++ rr ++ ", 7")
              base <- def ("add i64 " ++ p0 ++ ", " ++ r7) >>= at
              treeBy (fromSlots base) 16 >>= into
            anyR <- def ("icmp ne i64 " ++ nr ++ ", 0")
            whenG anyR (sw (irjRounds k) >>= store "i64" "1")
            -- the rest kept
            lo <- def ("shl i64 " ++ nr ++ ", 7") >>= \x -> def ("add i64 " ++ p0 ++ ", " ++ x)
            left <- def ("sub i64 " ++ n ++ ", " ++ lo)
            h <- load "i64" haveP
            keepRange lo h left
            def ("add i64 " ++ h ++ ", " ++ left) >>= \h2 -> sw (irjCount k) >>= store "i64" h2
            forM_ (zip [0 ..] acc) \(g, p) -> do
              v <- load v8 p
              forM_ [0 .. 7] \l -> do
                w <- def ("extractelement " ++ v8 ++ " " ++ v ++ ", i64 " ++ show l)
                sw (l * k + g) >>= store "i64" w
            -- (this block's slot gets nothing of use: the close out there
            -- ends the reduction)
            whenG lastP (forM_ [0 .. k - 1] \g -> wordAt ("%out" ++ show g) q >>= store "i64" "0")
          _ | serial -> do
            -- (an accumulator's word that a Float operation gives is kept
            -- as a Float: as a word, a select between the old and the new
            -- takes a sum out of its register and back at every slot)
            let tyAt g = if floats !! g then "double" else "i64"
                asWord g v = if floats !! g then def ("bitcast double " ++ v ++ " to i64") else pure v
                asAcc g v = if floats !! g then def ("bitcast i64 " ++ v ++ " to double") else pure v
                each = zip [0 :: Int ..]
            acc <- forM (each zS) \(g, z) -> asAcc g z >>= \zt -> head <$> places (tyAt g) [zt] (\_ -> stWord g)
            loopG "0" n \i -> do
              pos <- at i
              (x, p) <- elems False pos
              cur <- forM (each acc) \(g, a) -> load (tyAt g) a
              curW <- forM (each cur) \(g, c) -> asWord g c
              (r, f) <- comb False curW x
              pf <- def ("and i1 " ++ p ++ ", " ++ f)
              failIf pf
              forM_ (zip3 [0 :: Int ..] acc (zip r cur)) \(g, a, (new, old)) -> do
                newT <- asAcc g new
                v <- if pres == LitB True then pure newT else def ("select i1 " ++ p ++ ", " ++ tyAt g ++ " " ++ newT ++ ", " ++ tyAt g ++ " " ++ old)
                store (tyAt g) v a
                when (kind == KScanLeft) do
                  d <- wordAt ("%out" ++ show g) pos
                  store (tyAt g) v d
            -- (kept for the segment's next piece; carried, for the next segment)
            notLast <- if carriedOver > 0 then pure "true" else def ("xor i1 " ++ lastP ++ ", true")
            whenG notLast (forM_ (each acc) \(g, a) -> load (tyAt g) a >>= \v -> stWord g >>= store (tyAt g) v)
            when (kind == KFold) . whenG lastP $ forM_ (each acc) \(g, a) -> do
              v <- load (tyAt g) a
              d <- wordAt ("%out" ++ show g) q
              store (tyAt g) v d
          KScan -> do
            carry <- places "i64" zS stWord
            -- (over the eights the running value stays eight copies of
            -- itself: a word of it would leave the vector registers)
            carryV <- forM carry \cp -> do
              vp <- alloca v8
              w <- load "i64" cp >>= splat "i64"
              store v8 w vp
              pure vp
            nv <- def ("lshr i64 " ++ n ++ ", 3")
            loopG "0" nv \c -> do
              c8 <- def ("shl i64 " ++ c ++ ", 3")
              pos <- at c8
              (p0, _) <- elems True pos
              -- the Loop README's order: three steps within the eight, then
              -- each with the running value
              -- (the lanes a step leaves alone combine what the step does
              -- elsewhere, so that nothing fails that wouldn't; or, if the
              -- function can't fail, whatever is there)
              let step p (ia, ib, merge) = do
                    a <- mapM (\w -> shuf w "poison" ia) p
                    b <- if canFail then mapM (\w -> shuf w "poison" ib) p else pure p
                    r <- comb' True a b
                    mapM (\(w, rw) -> shuf w rw merge) (zip p r)
              p3 <-
                foldM
                  step
                  p0
                  ( if canFail
                      then
                        [ ([0, 0, 2, 2, 4, 4, 6, 6], [1, 1, 3, 3, 5, 5, 7, 7], [0, 9, 2, 11, 4, 13, 6, 15]),
                          ([1, 1, 1, 1, 5, 5, 5, 5], [2, 3, 2, 3, 6, 7, 6, 7], [0, 1, 8, 9, 4, 5, 12, 13]),
                          ([3, 3, 3, 3, 3, 3, 3, 3], [4, 5, 6, 7, 4, 5, 6, 7], [0, 1, 2, 3, 8, 9, 10, 11])
                        ]
                      else
                        [ ([0, 0, 2, 2, 4, 4, 6, 6], [], [0, 9, 2, 11, 4, 13, 6, 15]),
                          ([1, 1, 1, 1, 5, 5, 5, 5], [], [0, 1, 10, 11, 4, 5, 14, 15]),
                          ([3, 3, 3, 3, 3, 3, 3, 3], [], [0, 1, 2, 3, 12, 13, 14, 15])
                        ]
                  )
              cv <- mapM (load v8) carryV
              o <- comb' True cv p3
              forM_ (zip3 [0 :: Int ..] o carryV) \(g, w, cp) -> do
                d <- wordAt ("%out" ++ show g) pos
                h <- fresh
                mapM_ ln (storeV True v8 w d (h ++ "_"))
                l7 <- shuf w "poison" (replicate 8 7)
                store v8 l7 cp
            forM_ (zip carry carryV) \(cp, vp) -> do
              v <- load v8 vp
              w <- def ("extractelement " ++ v8 ++ " " ++ v ++ ", i64 0")
              store "i64" w cp
            done <- def ("shl i64 " ++ nv ++ ", 3")
            -- the last elements, fewer than 8: the same tree as far as it
            -- goes (the interpreter's scan_one), each with the running value
            left <- def ("sub i64 " ++ n ++ ", " ++ done)
            let held = mapM (const (alloca "i64")) carry
                put ps ws = forM_ (zip ps ws) \(q, w) -> store "i64" w q
                get = mapM (load "i64")
            prev <- held
            p1 <- held
            p3 <- held
            p5 <- held
            lastOut <- held
            forM_ [0 .. 6 :: Int] \j -> do
              has <- def ("icmp ugt i64 " ++ left ++ ", " ++ show j)
              whenG has do
                i <- def ("add i64 " ++ done ++ ", " ++ show j)
                pos <- at i
                (e, _) <- elems False pos
                let with a c = get a >>= \av -> comb' False av c
                v <- case j of
                  0 -> e <$ put prev e
                  1 -> do v <- with prev e; v <$ put p1 v
                  2 -> do v <- with p1 e; v <$ put prev e
                  3 -> do t <- with prev e; v <- with p1 t; v <$ put p3 v
                  4 -> do v <- with p3 e; v <$ put prev e
                  5 -> do t <- with prev e; put p5 t; with p3 t
                  _ -> do t <- with p5 e; with p3 t
                r <- with carry v
                put lastOut r
                forM_ (zip [0 :: Int ..] r) \(g, w) -> do
                  d <- wordAt ("%out" ++ show g) pos
                  store "i64" w d
            some <- def ("icmp ne i64 " ++ left ++ ", 0")
            whenG some (get lastOut >>= put carry)
            notLast <- def ("xor i1 " ++ lastP ++ ", true")
            whenG notLast (keep "i64" carry stWord)
          _ -> do
            -- reduce (the Loop README): rounds of sixteen eights in a tree, into
            -- the eight accumulators; at the segment's end what is left in
            -- trees of 8, 4, 2 and 1 eights, the lanes in their tree, and
            -- the last slots one by one. A whole segment shorter than
            -- eight: one by one from the starting value's tree
            res <- forM [1 .. k] \_ -> alloca "i64"
            let tree h base = treeBy (\u -> def ("add i64 " ++ base ++ ", " ++ show (8 * u)) >>= fmap fst . elems True) h
                serially fromI = loopG fromI n \i -> do
                  pos <- at i
                  (x, _) <- elems False pos
                  cur <- mapM (load "i64") res
                  r <- comb' False cur x
                  forM_ (zip r res) \(w, p) -> store "i64" w p
            short0 <- def ("icmp ult i64 " ++ n ++ ", 8")
            short1 <- def ("and i1 " ++ short0 ++ ", " ++ firstP)
            short <- def ("and i1 " ++ short1 ++ ", " ++ lastP)
            lShort <- label
            lLong <- label
            lFin <- label
            lWrite <- label
            lNext <- label
            cbr short lShort lLong
            start lShort
            forM_ zt \(zw, zf) -> do
              failIf zf
              forM_ (zip zw res) \(w, p) -> store "i64" w p
            serially "0"
            br lWrite
            start lLong
            zV <- mapM (splat "i64") zS
            acc <- places v8 zV stVec
            nr <- def ("lshr i64 " ++ n ++ ", 7")
            let into tr = do
                  cur <- mapM (load v8) acc
                  r <- comb' True cur tr
                  forM_ (zip r acc) \(w, p) -> store v8 w p
            loopG "0" nr \r -> do
              r7 <- def ("shl i64 " ++ r ++ ", 7")
              base <- at r7
              tree 16 base >>= into
            lKeep <- label
            cbr lastP lFin lKeep
            start lKeep
            keep v8 acc stVec
            br lNext
            start lFin
            posv <- alloca "i64"
            nr7 <- def ("shl i64 " ++ nr ++ ", 7")
            p0 <- at nr7
            store "i64" p0 posv
            nv <- def ("lshr i64 " ++ n ++ ", 3")
            forM_ [8, 4, 2, 1 :: Int] \h -> do
              bit <- def ("and i64 " ++ nv ++ ", " ++ show h)
              c <- def ("icmp ne i64 " ++ bit ++ ", 0")
              whenG c do
                base <- load "i64" posv
                tree h base >>= into
                next <- def ("add i64 " ++ base ++ ", " ++ show (8 * h))
                store "i64" next posv
            lanes <- forM [0 .. 7 :: Int] \l -> forM acc \p -> do
              v <- load v8 p
              def ("extractelement " ++ v8 ++ " " ++ v ++ ", i64 " ++ show l)
            p04 <- comb' False (lanes !! 0) (lanes !! 4)
            p26 <- comb' False (lanes !! 2) (lanes !! 6)
            p15 <- comb' False (lanes !! 1) (lanes !! 5)
            p37 <- comb' False (lanes !! 3) (lanes !! 7)
            pa <- comb' False p04 p26
            pb <- comb' False p15 p37
            r <- comb' False pa pb
            forM_ (zip r res) \(w, p) -> store "i64" w p
            done <- def ("shl i64 " ++ nv ++ ", 3")
            serially done
            br lWrite
            start lWrite
            give res
            br lNext
            start lNext
        forM_ untils \(j, w) -> do
          v <- load "i64" (Map.findWithDefault "poison" j passedAt)
          wordAt "%st" (show w) >>= store "i64" v
        t1 <- def ("add i64 " ++ t ++ ", " ++ n)
        store "i64" t1 tv
        br lAfter
        start lAfter

-- * Stepping blocks

-- | A block run a slot at a time (one with a 'Carried': a step of a
-- loop of rows joined) as a function over a segment's slots, from a
-- given one: each step's statements in order, as scalar code, the
-- carried variables, the Untils' state and the folds' running values in
-- registers, and each loop inside the block a call of its stage's
-- function (given: each 'Nested', in order, with the kernel of the one
-- stage its body is) over the loop's one segment. Nothing if some part
-- has no compiled form (the interpreter then runs the block slot by
-- slot, as it would).
--
-- What it can be: the 'Carried' first (carried over no enclosing loop),
-- then 'Let's a kernel can take, the slot's number or a read of an array
-- whose elements it knows ('loadTag', as a stage's), 'Until's, 'Leave's
-- (of the segment only), 'Check's, 'Nested's, a 'Next', and a 'Finish' of
-- folds of no enclosing loop either, and of the ends of reduces that a
-- loop's stage carries over the block's segments (which the interpreter
-- does, from that stage's state, when the segment is done).
--
-- The function: @i64 sym(ptr ins, ptr k, ptr st, ptr inner, i64 from,
-- i64 len, i64 max, ptr res, i64 era, ptr arrs)@. @arrs@: where each of
-- 'kArrays' is, as a stage's. @era@: the segment's number, which
-- a loop's stage that carries a total over the block's segments is told
-- (it starts again where the number is new). @ins@: where each of the block's imported
-- variables is (a word; a Boolean is 0 or 1). @st@: the carried
-- variables' words, the Untils' (whether the segment has had the slot
-- where its atom holds), the folds' (in the Finish's order): kept from
-- one call to the next; at @from@ 0 the segment starts and they are set
-- here. @inner@: for each loop, its stage's function, numbers, state and
-- arrays. It does slots from @from@ until @len@, @max@ of them, or the
-- slot a 'Leave' ends the segment with, and writes how many it did and
-- whether a 'Leave' ended it into @res@. It gives 1 if a plan's step, a
-- check or a stage failed.
stepper :: (V -> Ty) -> [V] -> (V -> Maybe Int) -> [Maybe Kernel] -> Block -> Maybe Kernel
stepper tyOf imports loadTagOf inners blk
  | supported = Just (Kernel [(v, tyOf v) | v <- imports] [] key text consts (map (const 1) imports) arrays Nothing bufs (map isNothing inners))
  | otherwise = Nothing
  where
    flat = \case
      Then' s vs rest -> (s, vs) : flat rest
      End' _ -> []
    ending = let go = \case Then' _ _ rest -> go rest; End' e -> e in go blk
    -- (what means nothing to a step)
    stmts = [(s, vs) | (s, vs) <- flat blk, meant s]
    meant = \case
      Piece {} -> False
      Note {} -> False
      _ -> True
    folds = case ending of
      Finish cs -> [t | Fold t <- cs]
      Results _ -> []
    nFinish = case ending of
      Finish cs -> length cs
      Results _ -> -1
    -- (the ends of reduces carried over the segments by a loop's stage)
    ends = case ending of
      Finish cs -> [t | Reduce t <- cs, reach t == -1]
      Results _ -> []
    carriedAs = case stmts of
      (Carried 0 as, vs) : _ -> zip vs as
      _ -> []
    untilVars = [v | (Until _, [v]) <- stmts]
    nesteds = [(l, o, vs, body) | (Nested l o body, vs) <- stmts]
    -- (the statements of each loop the stepper runs itself, in order)
    inlineBodies = [[(s, vs) | (s, vs) <- flat body, meant s] | ((_, _, _, body), Nothing) <- zip nesteds inners]
    -- (every statement it runs, numbered: the steps', then each loop's
    -- it runs itself)
    allStmts = stmts ++ concat inlineBodies
    bodyStarts = scanl (+) (length stmts) (map length inlineBodies)
    -- (the arrays its statements read, the buffers they append to)
    arrays = nubOrd [a | (Let _ (Load a _), _) <- allStmts]
    bufs = nubOrd [u | (Emit (Append u) _ _, _) <- allStmts]
    supported =
      not (null carriedAs)
        && length [() | (Carried {}, _) <- stmts] == 1
        && all okStmt stmts
        && nFinish == length folds + length ends
        && all okFold folds
        && length nesteds == length inners
        && and [length vs == length (kOuts kk) || null (kOuts kk) | ((_, _, vs, _), Just kk) <- zip nesteds inners]
        && and [m /= 0 && Map.member v envVars | Just kk <- inners, ((v, _), m) <- zip (kIns kk) (kModes kk)]
        && and [null vs && maybe False null (closesOf body) && all okInline (flat body) | ((_, _, vs, body), Nothing) <- zip nesteds inners]
    okStmt = \case
      (Carried 0 _, _) -> True
      (Until _, [_]) -> True
      (Leave _ _ 0, _) -> True
      (Nested {}, _) -> True
      (Next _, _) -> True
      (ScanLeft {}, _) -> False
      st -> okSimple st
    -- (what a step and a loop it runs itself can both have)
    okSimple = \case
      -- (carried from one of the loop's segments to the next, starting
      -- from what the steps import, and again where the steps say)
      (ScanLeft t, vs) ->
        okFold t {reach = 0, anew = Nothing}
          && reach t == 1
          && length vs == length (initial t)
          && all (\case Var v -> v `elem` imports; _ -> True) (initial t)
          && all (\case Var v -> v `notElem` concatMap (concatMap snd) inlineBodies; _ -> True) (anew t)
      (Let _ Index, [_]) -> True
      (Let _ (Load a _), [_]) -> isJust (loadTagOf a)
      (Let _ e, [_]) -> kernelable e
      (Check _ _, _) -> True
      (Emit (Append _) _ _, _) -> True
      _ -> False
    okInline st = not (meant (fst st)) || okSimple st
    closesOf b = case let go = \case Then' _ _ rest -> go rest; End' e -> e in go b of
      Finish cs -> Just cs
      Results _ -> Nothing
    okFold t =
      reach t == 0
        && whole t == Nothing
        && anew t == Nothing
        && length (combine t) == length (initial t)
        && all (\l -> isJust (lamPassthrough l) || (piFusable (lamInfo l) && not (planBits (lamPlan l)))) (combine t)
    -- every variable a step can read (a loop's stage reads them too)
    envVars = Map.fromList ([(v, tyOf v) | v <- imports] ++ concat [defined s vs | (s, vs) <- allStmts])
    defined s vs = case s of
      Carried _ as -> zip vs (map fst as)
      Let t _ -> [(v, t) | v <- vs]
      Until _ -> [(v, TBool) | v <- vs]
      _ -> [(v, TWord) | v <- vs]
    isBool v = Map.lookup v envVars == Just TBool
    -- the plans: each Let's (by its place among the statements), then
    -- each word of each fold's
    letInfos = [(j, lamInfo lam) | (j, (Let _ (Apply lam _), _)) <- zip [0 :: Int ..] allStmts]
    -- (the running values of the loops it runs itself, each carried from
    -- one of the loop's segments to the next: by the statement's number)
    scans = [(j, t) | (j, (ScanLeft t, _)) <- zip [0 :: Int ..] allStmts]
    foldLams = concatMap combine folds ++ concatMap (combine . snd) scans
    lamInfos = [(g, lamInfo lam) | (g, lam) <- zip [0 :: Int ..] foldLams, Nothing <- [lamPassthrough lam]]
    allInfos = [("p" ++ show j, i) | (j, i) <- letInfos] ++ [("t" ++ show g, i) | (g, i) <- lamInfos]
    constStarts = zip (map fst allInfos) (scanl (+) 0 [length (piNums i) | (_, i) <- allInfos])
    consts = concat [piNums i | (_, i) <- allInfos]

    -- the code's key: everything it is written from but the numbers
    order = imports ++ concat [vs | (_, vs) <- allStmts]
    ix v = maybe (-1) fromIntegral (elemIndex v order)
    tyKey t = if t == TBool then 1 else 0
    atomKey = \case
      Var v -> [0, ix v]
      Lit w -> [1, fromIntegral w]
      LitB b -> [2, if b then 1 else 0]
    expKey = \case
      Apply lam as -> [1] ++ piKey (lamInfo lam) ++ [fromIntegral (length as)] ++ concatMap atomKey as
      And a b -> 2 : concatMap atomKey [a, b]
      Or a b -> 3 : concatMap atomKey [a, b]
      Not a -> 4 : atomKey a
      Select c a b -> 5 : concatMap atomKey [c, a, b]
      Eq a b -> 6 : concatMap atomKey [a, b]
      Lt a b -> 7 : concatMap atomKey [a, b]
      ToWord a -> 8 : atomKey a
      Truthy a -> 9 : atomKey a
      Index -> [10]
      Add a b -> 21 : concatMap atomKey [a, b]
      Load a i -> 12 : maybe 0 fromIntegral (elemIndex a arrays) : atomKey i
      _ -> [0]
    stmtKey (s, vs) = case s of
      Carried _ as -> [1, fromIntegral (length as)] ++ concat [tyKey t : atomKey a | (t, a) <- as]
      Let t e -> [2, tyKey t] ++ expKey e
      Until a -> 3 : atomKey a
      Leave u h _ -> 4 : concatMap atomKey [u, h]
      Check p ok -> 5 : concatMap atomKey [p, ok]
      Nested l o _ -> [6] ++ concatMap atomKey [l, o] ++ [fromIntegral (length vs)]
      Next ps -> 7 : fromIntegral (length ps) : concat [atomKey v ++ atomKey a | (v, a) <- ps]
      Emit (Append u) ws p -> [11, maybe 0 fromIntegral (elemIndex u bufs), fromIntegral (length ws)] ++ concatMap atomKey (ws ++ [p])
      ScanLeft t -> [13, fromIntegral (length vs)] ++ foldKey t ++ maybe [0] (\a -> 1 : atomKey a) (anew t)
      _ -> [0]
    innerKey kk = [fromIntegral (length (kIns kk))] ++ concat [atomKey (Var v) ++ [fromIntegral m, tyKey t] | ((v, t), m) <- zip (kIns kk) (kModes kk)]
    foldKey t =
      [fromIntegral (length (combine t))]
        ++ concat [maybe (piKey (lamInfo l)) (\p -> [-1 - fromIntegral p]) (lamPassthrough l) | l <- combine t]
        ++ concatMap (\as -> fromIntegral (length as) : concatMap atomKey as) [initial t, inputs t, [present t], captured t]
    key =
      [41, fromIntegral (length imports)]
        ++ map (tyKey . tyOf) imports
        ++ concatMap stmtKey stmts
        ++ concatMap (maybe [-1] innerKey) inners
        -- (the loops it runs itself)
        ++ concat [fromIntegral (length b) : concatMap stmtKey b | b <- inlineBodies]
        ++ [12, fromIntegral (length bufs)]
        ++ [8, fromIntegral (length folds)]
        ++ concatMap foldKey folds
        ++ [9, fromIntegral (length ends)]
        -- (what each array's elements are: the loads are for it)
        ++ [10, fromIntegral (length arrays)]
        ++ [maybe 0 fromIntegral (loadTagOf a) | a <- arrays]

    text sym =
      T.pack . unlines $
        foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concat ([fst (planIR (piPlan i) "x") | (_, i) <- allInfos] ++ [["declare { i64, i1 } @llvm.smul.with.overflow.i64(i64, i64)"]]))
          ++ concat [snd (planIR (piPlan i) (sym ++ "_" ++ n)) | (n, i) <- allInfos]
          ++ ["define i64 @" ++ sym ++ "(ptr %ins, ptr noalias readonly %k, ptr %S, ptr %inner, i64 %from, i64 %len, i64 %max, ptr %res, i64 %era, ptr %arrs, ptr %sinks) {", "entry:"]
          ++ reverse allocas
          ++ reverse body
          ++ ["fail:", "  ret i64 1", "}"]
      where
        ((), (_, allocas, body)) = runState (gen sym) (0, [], [])

    -- (a Boolean as a word, a word as itself)
    asWord env a = case a of
      Var v | isBool v -> def ("zext i1 " ++ atomN False env a ++ " to i64")
      LitB b -> pure (if b then "1" else "0")
      _ -> pure (atomN False env a)

    gen :: String -> G ()
    gen sym = do
      -- the imported variables
      env0 <-
        Map.fromList <$> forM (zip [0 :: Int ..] imports) \(i, v) -> do
          p <- def ("getelementptr ptr, ptr %ins, i64 " ++ show i)
          q <- load "ptr" p
          w <- load "i64" q
          x <- if tyOf v == TBool then def ("trunc i64 " ++ w ++ " to i1") else pure w
          pure (v, x)
      forM_ constStarts \(n, at) -> ln ("  %k" ++ n ++ " = getelementptr i64, ptr %k, i64 " ++ show at)
      -- the arrays, and what a read out of bounds reads (0: a check
      -- before the read fails there, so the value is never used)
      forM_ (zip [0 :: Int ..] arrays) \(x, _) -> mapM_ ln (arrayLines "%arrs" x)
      zero <- alloca "i64"
      store "i64" "0" zero
      -- the state: carried words, Untils' words, folds' words
      let nc = length carriedAs
          nu = length untilVars
          foldWords = [length (initial t) | t <- folds]
          scanWords = [length (initial t) | (_, t) <- scans]
          nState = nc + nu + sum foldWords + sum scanWords
      cells <- forM [1 .. nState] \_ -> alloca "i64"
      let (carriedC, rest1) = splitAt nc cells
          (untilC, foldC0) = splitAt nu rest1
          (foldC1, scanC0) = splitAt (sum foldWords) foldC0
          foldC = splitPlaces foldWords foldC1
          scanC = splitPlaces scanWords scanC0
          -- (where a running value's words are, and its function's
          -- first plan's number)
          scanAt j = case [(cs, g) | ((j', _), cs, g) <- zip3 scans scanC (scanl (+) (length (concatMap combine folds)) [length (combine t) | (_, t) <- scans]), j' == j] of
            x : _ -> x
            [] -> ([], 0)
      begin <- label
      resume <- label
      top <- label
      fresh0 <- def "icmp eq i64 %from, 0"
      cbr fresh0 begin resume
      -- (a segment's start: the carried variables' atoms, no Until's slot
      -- yet, the folds' starting values)
      start begin
      forM_ (zip carriedC carriedAs) \(c, (_, (_, a))) -> asWord env0 a >>= \w -> store "i64" w c
      forM_ untilC \c -> store "i64" "0" c
      forM_ (zip foldC folds) \(cs, t) -> forM_ (zip cs (initial t)) \(c, a) -> asWord env0 a >>= \w -> store "i64" w c
      forM_ (zip scanC scans) \(cs, (_, t)) -> forM_ (zip cs (initial t)) \(c, a) -> asWord env0 a >>= \w -> store "i64" w c
      br top
      start resume
      forM_ (zip [0 :: Int ..] cells) \(i, c) -> do
        p <- def ("getelementptr i64, ptr %S, i64 " ++ show i)
        w <- load "i64" p
        store "i64" w c
      br top
      start top
      iv <- alloca "i64"
      nv <- alloca "i64"
      leftv <- alloca "i64"
      store "i64" "%from" iv
      store "i64" "0" nv
      store "i64" "0" leftv
      h <- label
      b <- label
      e <- label
      br h
      start h
      i <- load "i64" iv
      n <- load "i64" nv
      lf <- load "i64" leftv
      c1 <- def ("icmp ult i64 " ++ i ++ ", %len")
      c2 <- def ("icmp ult i64 " ++ n ++ ", %max")
      c3 <- def ("icmp eq i64 " ++ lf ++ ", 0")
      c12 <- def ("and i1 " ++ c1 ++ ", " ++ c2)
      c <- def ("and i1 " ++ c12 ++ ", " ++ c3)
      cbr c b e
      start b
      -- one step
      -- (the state threaded through a step's statements: what is read
      -- so far, the Next's pairs, the Untils' cells left, the loops'
      -- stages left)
      let step env pending us ns = \case
            [] -> pure (env, pending)
            (j, (s, vs)) : more -> case (s, vs, us) of
              (Carried _ _, _, _) -> do
                xs <- forM (zip carriedC carriedAs) \(cell, (v, (t, _))) -> do
                  w <- load "i64" cell
                  x <- if t == TBool then def ("trunc i64 " ++ w ++ " to i1") else pure w
                  pure (v, x)
                step (foldr (uncurry Map.insert) env xs) pending us ns more
              (Let {}, _, _) -> simple i env (j, (s, vs)) >>= \env' -> step env' pending us ns more
              (Emit {}, _, _) -> simple i env (j, (s, vs)) >>= \env' -> step env' pending us ns more
              -- (true up to and including the segment's first slot where
              -- the atom is)
              (Until a, [v], u : us') -> do
                w <- load "i64" u
                had <- def ("icmp ne i64 " ++ w ++ ", 0")
                x <- def ("xor i1 " ++ had ++ ", true")
                aw <- asWord env a
                w' <- def ("or i64 " ++ w ++ ", " ++ aw)
                store "i64" w' u
                step (Map.insert v x env) pending us' ns more
              -- (the segment ends with this slot if the Boolean is true)
              (Leave _ hh _, _, _) -> do
                l0 <- load "i64" leftv
                hw <- asWord env hh
                l1 <- def ("or i64 " ++ l0 ++ ", " ++ hw)
                store "i64" l1 leftv
                step env pending us ns more
              (Check p ok, _, _) -> checkStep env p ok >> step env pending us ns more
              (Nested l o _, _, _) -> case ns of
                -- (a loop the stepper runs itself: its body at each of its
                -- slots, which defines nothing outside it)
                Left b : ns' -> do
                  whenG (atomN False env o) do
                    -- (its running values start again where told to, at
                    -- its segment's start)
                    forM_ [(j', t) | (j', (ScanLeft t, _)) <- zip [bodyStarts !! b ..] (inlineBodies !! b)] \(j', t) ->
                      forM_ (anew t) \a -> whenG (atomN False env a) $
                        forM_ (zip (fst (scanAt j')) (initial t)) \(c, z) -> asWord env z >>= \w -> store "i64" w c
                    loopG "0" (atomN False env l) \k ->
                      foldM_ (simple k) env (zip [bodyStarts !! b ..] (inlineBodies !! b))
                  step env pending us ns' more
                Right jk : ns' -> do
                  (env', _) <- nestedStep env l o vs [jk]
                  step env' pending us ns' more
                [] -> error "Loop.IR.Kernel: a loop with no stage"
              (Next ps, _, _) -> step env (pending ++ ps) us ns more
              _ -> error "Loop.IR.Kernel: a statement a step doesn't have"
          -- a statement of a step or of a loop the stepper runs itself,
          -- given the slot's number
          simple at env (j, (s, vs)) = case (s, vs) of
            (Let _ Index, [v]) -> pure (Map.insert v at env)
            (Let _ (Load a ix), [v]) -> do
              let ai = maybe "0" show (elemIndex a arrays)
                  tag = loadTagOf a
                  x = atomN False env ix
              inside <- def ("icmp ult i64 " ++ x ++ ", %asz" ++ ai)
              q <- def ("getelementptr " ++ elemTyOf tag ++ ", ptr %ab" ++ ai ++ ", i64 " ++ x)
              p <- def ("select i1 " ++ inside ++ ", ptr " ++ q ++ ", ptr " ++ zero)
              r <- def ("load " ++ elemTyOf tag ++ ", ptr " ++ p ++ ", align " ++ show (elemBitsOf tag `div` 8)) >>= widenG tag "i64" "double"
              pure (Map.insert v r env)
            (Let t ex, [v]) -> do
              r <- expG sym False env j t ex
              pure (Map.insert v r env)
            (Check p ok, _) -> env <$ checkStep env p ok
            -- (the running value: the slot combined into it where present,
            -- what it is now either way)
            (ScanLeft t, _) -> do
              let (cs, g) = scanAt j
              combineInto env g cs t
              ws <- mapM (load "i64") cs
              pure (foldr (uncurry Map.insert) env (zip vs ws))
            -- (after a buffer's last, where present: its words at its
            -- count, the buffer made longer by the run's own function
            -- first where it is full)
            (Emit (Append u) ws p, _) -> do
              whenG (atomN False env p) do
                let ui = maybe 0 id (elemIndex u bufs)
                d <- def ("getelementptr i64, ptr %sinks, i64 " ++ show (5 * ui))
                countP <- def ("getelementptr i64, ptr " ++ d ++ ", i64 1")
                capP <- def ("getelementptr i64, ptr " ++ d ++ ", i64 2")
                count <- load "i64" countP
                cap <- load "i64" capP
                full <- def ("icmp uge i64 " ++ count ++ ", " ++ cap)
                whenG full do
                  growP <- def ("getelementptr i64, ptr " ++ d ++ ", i64 3")
                  grow <- load "ptr" growP
                  r <- def ("call i64 " ++ grow ++ "(ptr " ++ d ++ ")")
                  bad <- def ("icmp ne i64 " ++ r ++ ", 0")
                  failIf bad
                cols <- load "ptr" d
                forM_ (zip [0 :: Int ..] ws) \(c, w) -> do
                  x <- asWord env w
                  colP <- def ("getelementptr ptr, ptr " ++ cols ++ ", i64 " ++ show c)
                  col <- load "ptr" colP
                  at' <- def ("getelementptr i64, ptr " ++ col ++ ", i64 " ++ count)
                  store "i64" x at'
                count1 <- def ("add i64 " ++ count ++ ", 1")
                store "i64" count1 countP
              pure env
            _ -> pure env
          -- a total's next value where the slot is present, into its
          -- cells (its function's plans numbered from g)
          combineInto env g cs t =
            whenG (atomN False env (present t)) do
              accs <- mapM (load "i64") cs
              xs <- mapM (asWord env) (inputs t)
              caps <- mapM (asWord env) (captured t)
              rs <- forM (zip [g ..] (combine t)) \(g', lam) -> case lamPassthrough lam of
                Just p -> pure ((accs ++ xs) !! p)
                Nothing -> do
                  let np = piPlan (lamInfo lam)
                      args = planFit np "0" (caps ++ accs ++ xs)
                      rt = "{ i64, i1 }"
                  r <- def ("call " ++ rt ++ " @" ++ sym ++ "_t" ++ show g' ++ "_body(" ++ intercalate ", " ["i64 " ++ x | x <- args] ++ ", ptr %kt" ++ show g' ++ ")")
                  f <- def ("extractvalue " ++ rt ++ " " ++ r ++ ", 1")
                  failIf f
                  def ("extractvalue " ++ rt ++ " " ++ r ++ ", 0")
              forM_ (zip rs cs) \(r, cell) -> store "i64" r cell
          checkStep env p ok = do
            nok <- def ("xor i1 " ++ atomN False env ok ++ ", true")
            f <- def ("and i1 " ++ atomN False env p ++ ", " ++ nok)
            failIf f
          nestedStep env l o vs ns = case ns of
            (j, kk) : ns' -> do
              outsC <- forM vs \_ -> alloca "i64"
              forM_ outsC \cell -> store "i64" "0" cell
              let len = atomN False env l
              whenG (atomN False env o) do
                let nin = length (kIns kk)
                    nout = length vs
                insA <- alloca ("[" ++ show (max 1 nin) ++ " x ptr]")
                stridesA <- alloca ("[" ++ show (max 1 nin) ++ " x i64]")
                forM_ (zip [0 :: Int ..] (kIns kk)) \(x, (v, _)) -> do
                  cell <- alloca "i64"
                  w <- asWord env (Var v)
                  store "i64" w cell
                  p <- def ("getelementptr ptr, ptr " ++ insA ++ ", i64 " ++ show x)
                  ln ("  store ptr " ++ cell ++ ", ptr " ++ p ++ ", align 8")
                  sp <- def ("getelementptr i64, ptr " ++ stridesA ++ ", i64 " ++ show x)
                  store "i64" "0" sp
                outsA <- alloca ("[" ++ show (max 1 nout) ++ " x ptr]")
                forM_ (zip [0 :: Int ..] outsC) \(g, cell) -> do
                  p <- def ("getelementptr ptr, ptr " ++ outsA ++ ", i64 " ++ show g)
                  ln ("  store ptr " ++ cell ++ ", ptr " ++ p ++ ", align 8")
                -- (one segment: at the enclosing slot 0, from its start,
                -- all of it)
                segA <- alloca "[6 x i64]"
                zeroC <- alloca "i64"
                lenC <- alloca "i64"
                store "i64" "0" zeroC
                store "i64" len lenC
                store "i64" "1" segA
                forM_ (zip [1 :: Int ..] [zeroC, zeroC, lenC, lenC]) \(f, cell) -> do
                  p <- def ("getelementptr ptr, ptr " ++ segA ++ ", i64 " ++ show f)
                  ln ("  store ptr " ++ cell ++ ", ptr " ++ p ++ ", align 8")
                -- (the numbers of the segments out here: this one's, for a
                -- total carried over them)
                eraC <- alloca "i64"
                store "i64" "%era" eraC
                erasA <- alloca "[1 x ptr]"
                ln ("  store ptr " ++ eraC ++ ", ptr " ++ erasA ++ ", align 8")
                p5 <- def ("getelementptr ptr, ptr " ++ segA ++ ", i64 5")
                ln ("  store ptr " ++ erasA ++ ", ptr " ++ p5 ++ ", align 8")
                let field f = def ("getelementptr ptr, ptr %inner, i64 " ++ show (4 * j + f)) >>= load "ptr"
                fn <- field 0
                kp <- field 1
                stp <- field 2
                arrs <- field 3
                r <- def ("call i64 " ++ fn ++ "(i64 " ++ len ++ ", ptr " ++ insA ++ ", ptr " ++ stridesA ++ ", ptr " ++ outsA ++ ", ptr " ++ kp ++ ", ptr " ++ stp ++ ", ptr " ++ segA ++ ", ptr " ++ arrs ++ ")")
                f <- def ("icmp ne i64 " ++ r ++ ", 0")
                failIf f
              xs <- forM (zip vs outsC) \(v, cell) -> (v,) <$> load "i64" cell
              pure (foldr (uncurry Map.insert) env xs, ns')
            [] -> error "Loop.IR.Kernel: a loop with no stage"
      -- (each loop: the body the stepper runs itself, or its stage and
      -- its place among the stages)
      let loopsOf' js bs = \case
            Nothing : more -> Left bs : loopsOf' js (bs + 1) more
            Just kk : more -> Right (js, kk) : loopsOf' (js + 1) bs more
            [] -> []
      (env, pending) <- step env0 [] untilC (loopsOf' (0 :: Int) (0 :: Int) inners) (zip [0 :: Int ..] stmts)
      -- the folds, where present
      _ <-
        foldM
          ( \g (cs, t) -> do
              combineInto env g cs t
              pure (g + length (combine t))
          )
          0
          (zip foldC folds)
      -- the carried variables' next values
      nexts <- forM pending \(v, a) -> (v,) <$> asWord env a
      forM_ nexts \(v, w) -> case [cell | (cell, (u, _)) <- zip carriedC carriedAs, Var u == v] of
        cell : _ -> store "i64" w cell
        [] -> pure ()
      i1 <- def ("add i64 " ++ i ++ ", 1")
      n1 <- def ("add i64 " ++ n ++ ", 1")
      store "i64" i1 iv
      store "i64" n1 nv
      br h
      start e
      forM_ (zip [0 :: Int ..] cells) \(x, cell) -> do
        w <- load "i64" cell
        p <- def ("getelementptr i64, ptr %S, i64 " ++ show x)
        store "i64" w p
      nd <- load "i64" nv
      ld <- load "i64" leftv
      store "i64" nd "%res"
      r1 <- def "getelementptr i64, ptr %res, i64 1"
      store "i64" ld r1
      ln "  ret i64 0"

-- | A list in pieces of the given lengths.
splitPlaces :: [Int] -> [a] -> [[a]]
splitPlaces ns xs = case ns of
  [] -> []
  n : more -> let (a, b) = splitAt n xs in a : splitPlaces more b

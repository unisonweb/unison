-- | The LLVM backend of the one IR (docs/design/numerics/loop-ir.md,
-- section 8): consecutive 'Let's of a block that only compute become one
-- function over the block's batch of slots, eight slots at a time, every
-- variable between them in a register. The interpreter
-- (cbits/numeric/plan.c) calls it in place of those statements; the rest
-- of a program (its loops, totals, stores) it runs as before.
--
-- The translation is one case for each construct and decides nothing: a
-- variable is a vector of eight words (a Boolean: of eight bits) in the
-- loop over whole vectors and a word (a bit) in the loop over what is
-- left; an expression is the instruction of the same meaning; a planned
-- function is its plan's own functions
-- ('Unison.Runtime.PrimArray.Lambda.planIR').
module Unison.Runtime.Loop.IR.Kernel
  ( Kernel (..),
    kernelable,
    kernel,
  )
where

import Data.Int (Int64)
import Data.List (elemIndex, intercalate)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Unison.Runtime.Loop.Fuse (storeV)
import Unison.Runtime.Loop.IR
import Unison.Runtime.PrimArray.Lambda (Lam (..), PlanInfo (..), planFit, planIR)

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
    kConsts :: [Word64]
  }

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
  LoadRun {} -> False

-- | The kernel of some 'Let's in order (each: its type, its expression,
-- the variable it defines), given the type of each variable they read
-- from outside, the ones that are read after them, and the ones it reads
-- that are one value for every slot (not a column: the loop reads them
-- once).
--
-- With a reduce (the variable it reduces, its function of one word, the
-- numbers the function captured): the function also does the reduce's
-- rounds (numeric.md: 16 vectors in a tree, into the eight accumulators
-- at @acc@) over the whole rounds of the batch, and gives the variable's
-- column only for the slots after them.
kernel :: (V -> Ty) -> [(Ty, Exp V, V)] -> [V] -> [V] -> Maybe (V, Lam, [Atom V]) -> Kernel
kernel tyOf lets outs single red = Kernel ins [(v, t) | (t, _, v) <- lets, v `elem` outs] key text consts
  where
    one i = fst (ins !! i) `elem` single
    defined = [v | (_, _, v) <- lets]
    ins =
      foldl
        (\acc v -> if v `elem` map fst acc || v `elem` defined then acc else acc ++ [(v, tyOf v)])
        []
        ([v | (_, e, _) <- lets, Var v <- expAtoms e] ++ [v | Just (_, _, caps) <- [red], Var v <- caps])
    outIxs = [j | (j, (_, _, v)) <- zip [0 :: Int ..] lets, v `elem` outs]
    infos = [(j, lamInfo lam) | (j, (_, Apply lam _, _)) <- zip [0 :: Int ..] lets]
    -- where each plan's numbers start among the kernel's
    starts = zip (map fst infos) (scanl (+) 0 [length (piNums i) | (_, i) <- infos])
    consts0 = concat [piNums i | (_, i) <- infos]
    consts = consts0 ++ concat [piNums (lamInfo rl) | Just (_, rl, _) <- [red]]
    tyCode t = if t == TBool then 1 else 0
    -- the key: what the code depends on
    key =
      [0x4b45524e, fromIntegral (length ins)]
        ++ concat [[tyCode t, if v `elem` single then 1 else 0] | (v, t) <- ins]
        ++ [fromIntegral (length lets)]
        ++ concat [tyCode t : expKey e | (t, e, _) <- lets]
        ++ [fromIntegral (length outIxs)]
        ++ map fromIntegral outIxs
        ++ case red of
          Nothing -> [0]
          Just (x, rl, caps) -> [1, maybe (-1) fromIntegral (elemIndex x defined)] ++ piKey (lamInfo rl) ++ [fromIntegral (length caps)] ++ concatMap atomKey caps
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
        foldr (\d acc -> if d `elem` acc then acc else d : acc) [] (concat ([fst (planIR (piPlan i) "x") | (_, i) <- infos] ++ [fst (planIR (piPlan (lamInfo rl)) "x") | Just (_, rl, _) <- [red]]))
          ++ concat [snd (planIR (piPlan i) (fn j)) | (j, i) <- infos]
          ++ concat [snd (planIR (piPlan (lamInfo rl)) (sym ++ "_red")) | Just (_, rl, _) <- [red]]
          ++ ["define i64 @" ++ sym ++ "(i64 %T, ptr %ins, ptr %strides, ptr %outs, ptr noalias readonly %k, ptr %acc) {", "entry:"]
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
          ++ rounds
          ++ [ "  %nv = lshr i64 %T, 3",
               "  br label %vhead",
               "vhead:",
               "  %i = phi i64 [ " ++ (if null rounds then "0, %entry" else "%vstart, %rdone") ++ " ], [ %i1, %vlatch ]",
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
        -- the reduce's rounds: 16 vectors of the reduced variable, their
        -- tree, and that into the accumulators
        rounds = case red of
          Just (xv, rl, caps)
            | Just jx <- elemIndex xv defined ->
                let np = piPlan (lamInfo rl)
                    rt = "{ " ++ v8 ++ ", i1 }"
                    comb name x y =
                      [ "  %" ++ name ++ "c = call " ++ rt ++ " @" ++ sym ++ "_red_vbody(" ++ intercalate ", " [v8 ++ " " ++ q | q <- planFit np "zeroinitializer" (map (atom True "") caps ++ [x, y])] ++ ", ptr %kred)",
                        "  %" ++ name ++ "f = extractvalue " ++ rt ++ " %" ++ name ++ "c, 1",
                        "  br i1 %" ++ name ++ "f, label %fail, label %" ++ name ++ "ok",
                        name ++ "ok:",
                        "  %" ++ name ++ " = extractvalue " ++ rt ++ " %" ++ name ++ "c, 0"
                      ]
                    val u = "%v" ++ show jx ++ "r" ++ show (u :: Int)
                    -- each vector as it is worked out joins the tree (two
                    -- of a height make one of the next), so that few are
                    -- held at once
                    step (stack, n, ls) u =
                      let body =
                            ["  %ri" ++ show u ++ " = add i64 %rb, " ++ show u]
                              ++ vload ("r" ++ show u) ("%ri" ++ show u)
                              ++ concat [stmt True ("r" ++ show u) j t e | (j, (t, e, _)) <- zip [0 :: Int ..] lets]
                          join cur cnt st m acc
                            | even cnt, top : rest <- st =
                                let name = "rt" ++ show (m :: Int)
                                 in join ("%" ++ name) (cnt `div` 2) rest (m + 1) (acc ++ comb name top cur)
                            | otherwise = (cur : st, m, acc)
                          (stack', n', joined) = join (val u) (u + 1) stack n []
                       in (stack', n', ls ++ body ++ joined)
                    (final, _, treeLines) = foldl step ([], 0 :: Int, []) [0 .. 15 :: Int]
                    root = case final of
                      [r] -> r
                      _ -> "poison"
                 in [ "  %kred = getelementptr i64, ptr %k, i64 " ++ show (length consts0),
                      "  %nr = lshr i64 %T, 7",
                      "  %acc0 = load " ++ v8 ++ ", ptr %acc, align 8",
                      "  br label %rhead",
                      "rhead:",
                      "  %r = phi i64 [ 0, %entry ], [ %r1, %rlatch ]",
                      "  %ra = phi " ++ v8 ++ " [ %acc0, %entry ], [ %ran, %rlatch ]",
                      "  %rc = icmp ult i64 %r, %nr",
                      "  br i1 %rc, label %rbody, label %rdone",
                      "rbody:",
                      "  %rb = shl i64 %r, 4"
                    ]
                      ++ treeLines
                      ++ comb "ran" "%ra" root
                      ++ [ "  br label %rlatch",
                           "rlatch:",
                           "  %r1 = add i64 %r, 1",
                           "  br label %rhead",
                           "rdone:",
                           "  store " ++ v8 ++ " %ra, ptr %acc, align 8",
                           "  %vstart = shl i64 %nr, 4"
                         ]
          _ -> []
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

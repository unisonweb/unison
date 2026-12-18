-- | Lowering: from a graph of loops to the IR ("Unison.Runtime.Loop.IR"),
-- by producers, written as the reference implementation is
-- (@reference.u@): a loop is its top slot, and a slot
-- one level down is a slot of a /producer/, which is what the reference's
-- @Seg@ is. Depth is one recursion ('under', 'zipUnder'); everything else
-- is a function on one producer: 'pmap', 'zipP', 'joinP', 'cutP',
-- 'scanLeftP', 'indexP', and 'runP', which makes the loop.
--
-- A producer gives its slots a /run/ at a time: so many consecutive slots,
-- which are one loop of the IR. Its state is variables carried from run to
-- run. A range is one run; rows joined end to end are a run for each row
-- (an empty row: a run of no slots); two producers combined give runs as
-- long as the shorter of what each has left of its own. A producer that
-- is one run with no state also says so ('pWhole'), and is then one loop
-- with no loop around it.
--
-- = Refusing
--
-- Lowering is the one place that refuses a graph
-- ('Unison.Runtime.Loop.IR.Values.refuse'), and the whole run then takes
-- the generic path: where a function can't be planned
-- ("Unison.Runtime.PrimitiveArray.Lambda"), where a node's values are not
-- made of words (text, lists, functions), where a result reads every slot
-- of a loop that nothing ends (the generic path raises). @UNISON_LOOP_TRACE=1@
-- prints what refused.
module Unison.Runtime.Loop.IR.Producer
  ( Lowered (..),
    SinkOut (..),
    lowerProducers,
  )
where

import Control.Monad (foldM, forM, unless, when)
import Data.Function ((&))
import Data.List (mapAccumL)
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.Loop.Graph hiding (Op (Fold, Index, Reduce, Scan, ScanLeft, Search))
import Unison.Runtime.Loop.Graph qualified as G
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Survey (NodeInfo (..), Survey (..), nParams)
import Unison.Runtime.Loop.IR.Values (Acc (..), accOf, refuse, valueV)
import Unison.Runtime.PrimitiveArray (Kind (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Lambda
  ( Lam (..),
    PlanInfo (..),
    VShape (..),
    WTy (..),
    capturedCount,
    eraseV,
    joinV,
    lamArgument,
    lamConstPart,
    lamConstant,
    lamNatAdd,
    lamNatDrop,
    lamPassthrough,
    lamReads,
    lamReindex,
    lamWord,
    lambdaTypedR,
    normal,
    planBits,
    shapeWidth,
    sumLayout,
    fieldKeys,
    sumKeys,
  )
import Unison.Runtime.Stack (Val)
import Unison.Runtime.TypeTags qualified as TT
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

-- * What lowering gives

-- | What lowering gives: the program, the arrays and buffers its inputs
-- are, and where each result asked for is.
data Lowered = Lowered
  { program :: Program,
    -- | the variables of the run's words (its parameters) and of its
    -- arrays, each in the survey's order
    params :: [V],
    arrays :: [V],
    -- | for each sink, in the order given
    outs :: [SinkOut],
    -- | each buffer of stores: the offset it is stored from, and the
    -- array it is for
    stores :: [(V, Atom V, V)]
  }

-- | Where a sink's result is.
data SinkOut
  = -- | a value: its shape, where its words start among the program's
    -- results, and how many; after them, whether it is present
    OutValue VShape Int Int
  | -- | a buffer of slots stored at their places: the words of each (one,
    -- and then whether the slot is present)
    OutStore V VShape
  | -- | a buffer of the present slots, in order: each slot's words
    OutAppend V VShape

-- | The variable of a parameter (a word of the run), and of an array.
pvar, avar :: Int -> V
pvar j = Symbol (fromIntegral j) (Var.User (T.pack "p"))
avar i = Symbol (fromIntegral i) (Var.User (T.pack "a"))

-- | A value's words laid out as another shape of the same value has
-- them: a constructor's words (its tag, then its fields) as a sum of
-- several constructors has them (the tag, then the fields by place, 0
-- where the constructor has none).
relayout :: VShape -> VShape -> [Atom V] -> Maybe [Atom V]
relayout from to as = case (from, to) of
  (VWord _, VWord _) -> Just as
  (VTuple fs, VTuple ts)
    | length fs == length ts ->
        concat <$> sequence [relayout f t (take (width f) (drop o as)) | (f, t, o) <- zip3 fs ts (scanl (+) 0 (map width fs))]
  (VSum r [(c, fs)], VSum r' cs)
    | r == r',
      tag : fields <- as ->
        let lay = sumLayout r cs
            -- (the constructor's fields, each with its words, by its slot's key)
            own = Map.fromList (zip (fieldKeys r c fs) (zip fs (snd (mapAccumL (\o f -> (o + width f, take (width f) (drop o fields))) 0 fs))))
            place k l = case Map.lookup k own of
              Just (f, ws) -> relayout f l ws
              Nothing -> Just (replicate (width l) (Lit 0))
         in (tag :) . concat <$> sequence (zipWith place (sumKeys r cs) lay)
  _ -> Nothing
  where
    width = shapeWidth . eraseV

-- * Blocks being built

-- | A block being built: a number of its own, its statements (last
-- first), and its closes. A statement may be a loop still open: what
-- other results over the same slots can be worked out in ('runAt').
data B = B {bId :: Int, bStmts :: IORef [Item], bCloses :: IORef [(Close V, [V])]}

data Item
  = Plain (Stmt V Block) [V]
  | -- | a loop of one run: its length, where its parent has a segment,
    -- its body (still open), its slot's number there, and what its
    -- slots were made from
    Open (Atom V) (Atom V) B (Atom V) [Int]

{-# NOINLINE blockIds #-}
blockIds :: IORef Int
blockIds = unsafePerformIO (newIORef 0)

data Env = Env
  { -- | the second program: two loops as far as the longer are of two
    -- lengths. (The first takes them to be of one, which a 'Check' says;
    -- where it doesn't hold, the run is abandoned and this one made.)
    eAligned :: Bool,
    eSurvey :: Survey,
    eScalar :: Node Val -> Maybe (Maybe Val),
    eFresh :: IORef Word64,
    eInputs :: IORef [(V, InputTy)],
    eTop :: B,
    -- | the scalars worked out, in the program's block: once each
    eScalars :: IORef (IM.IntMap Opt),
    -- | a node's slot worked out in a block from the same slot below it:
    -- once (by the block, the node, and the slot's atoms)
    eSlots :: IORef (Map.Map (Int, Int, String) Opt)
  }

newB :: IO B
newB = B <$> atomicModifyIORef' blockIds (\n -> (n + 1, n)) <*> newIORef [] <*> newIORef []

emit :: B -> Stmt V Block -> [V] -> IO ()
emit b s vs = modifyIORef' (bStmts b) (Plain s vs :)

closeB :: B -> Close V -> [V] -> IO ()
closeB b c vs = modifyIORef' (bCloses b) (++ [(c, vs)])

-- | A loop's body, and the variables its closes give.
finish :: B -> IO (Block, [V])
finish b = do
  ss <- statements b
  cs <- readIORef (bCloses b)
  pure (foldr (\(s, vs) r -> Then' s vs r) (End' (Finish (map fst cs))) ss, concatMap snd cs)

-- | A block's statements, in order, its open loops closed.
statements :: B -> IO [(Stmt V Block, [V])]
statements b =
  readIORef (bStmts b)
    >>= mapM \case
      Plain s vs -> pure (s, vs)
      Open len open rb _ _ -> (\(blk, vs) -> (Nested len open blk, vs)) <$> finish rb
    & fmap reverse

-- | The variables some items of a block read, and those they define.
itemVars :: [Item] -> IO (Set.Set V, Set.Set V)
itemVars items = do
  parts <- forM items \case
    Plain s vs -> pure (reads s, Set.fromList vs)
    Open len open rb _ _ -> do
      (blk, vs) <- finish rb
      pure (reads (Nested len open blk), Set.fromList vs)
  pure (Set.unions (map fst parts), Set.unions (map snd parts))
  where
    reads s =
      Set.fromList [v | Var v <- stmtAtoms s] `Set.union` case s of
        Nested _ _ body -> ABTN.freeVars body
        _ -> Set.empty

fresh :: Env -> IO V
fresh env = atomicModifyIORef' (eFresh env) \n -> (n + 1, Symbol n (Var.User (T.pack "v")))

letB :: Env -> B -> Ty -> Exp V -> IO (Atom V)
letB env b t e = do
  v <- fresh env
  Var v <$ emit b (Let t e) [v]

bug :: String -> IO a
bug what = error ("Loop.IR.Producer: " ++ what)

andB, orB :: Env -> B -> Atom V -> Atom V -> IO (Atom V)
andB env b x y = case (x, y) of
  (LitB False, _) -> pure x
  (_, LitB False) -> pure y
  (LitB True, _) -> pure y
  (_, LitB True) -> pure x
  _ | x == y -> pure x
  _ -> letB env b TBool (And x y)
orB env b x y = case (x, y) of
  (LitB True, _) -> pure x
  (_, LitB True) -> pure y
  (LitB False, _) -> pure y
  (_, LitB False) -> pure x
  _ | x == y -> pure x
  _ -> letB env b TBool (Or x y)

notB :: Env -> B -> Atom V -> IO (Atom V)
notB env b = \case
  LitB v -> pure (LitB (not v))
  x -> letB env b TBool (Not x)

-- | One of two values of a type, by a Boolean.
sel :: Env -> B -> Ty -> Atom V -> Atom V -> Atom V -> IO (Atom V)
sel env b t c x y
  | x == y = pure x
  | otherwise = case (c, t) of
      (LitB True, _) -> pure x
      (LitB False, _) -> pure y
      (_, TWord) -> letB env b TWord (Select c x y)
      (_, TBool) -> do
        l <- andB env b c x
        r <- notB env b c >>= \n -> andB env b n y
        orB env b l r

addW, minW, dropW :: Env -> B -> Atom V -> Atom V -> IO (Atom V)
addW env b x y = case (x, y) of
  (Lit 0, _) -> pure y
  (_, Lit 0) -> pure x
  _ -> letB env b TWord (Add x y)
minW env b x y
  | x == y = pure x
  | x == Lit endless = pure y
  | y == Lit endless = pure x
  | otherwise = letB env b TBool (Lt x y) >>= \lt -> letB env b TWord (Select lt x y)
-- (the first less the second, or 0)
dropW env b x y
  | y == Lit 0 = pure x
  | x == Lit endless = pure x
  | otherwise = do
      d <- maybe (bug "no plan for Nat.drop") pure =<< lamNatDrop
      letB env b TWord (Apply d [x, y])

ltW :: Env -> B -> Atom V -> Atom V -> IO (Atom V)
ltW env b x y
  | y == Lit endless = pure (LitB True)
  | otherwise = letB env b TBool (Lt x y)

-- * Slots and producers

-- | A value: its words, laid out as its shape says.
data Val' = Val' {vWords :: [Atom V], vShape :: VShape}

-- | What a slot holds: a value, or (a slot of a level above the deepest)
-- the producer of the slots under it.
data Elem = EVal Val' | EProd Producer

-- | A slot: whether it holds anything (a gap doesn't), and what.
data Opt = Opt {oPresent :: Atom V, oElem :: Elem}

-- | How two loops are combined: as far as the shorter of two segments, or
-- the longer.
data How = Shorter | Longer | Exact
  deriving (Eq)

-- | How a run's slots are asked for: every slot of the run, in the run's
-- loop (the index is the loop's); or the run's first slot alone, in the
-- block the producer is stepped in (a producer of rows, stepped a row at a
-- time). What keeps something from slot to slot does it either way.
data Mode = Batch | Single
  deriving (Eq)

-- | A producer that is one run and keeps nothing: its length, and a slot
-- by its number. The first atom: whether the slot is one of the run at all
-- (a slot past the end of the shorter of two loops isn't, and reads
-- nothing).
--
-- The last: whether a slot is a function of its number alone, so that the
-- slots can be asked for in any order, in loops of their own (nothing is
-- kept from slot to slot).
data Whole = Whole {wLen :: Atom V, wBody :: Atom V -> B -> Atom V -> IO Opt, wPure :: Bool}

-- | The next run of a producer: whether there is one (false: it has
-- ended, for good); how many slots it has at most; a slot of it, by its
-- number in the run; and the state after so many of its slots have been
-- run (which may be fewer than it has: a producer combined with a shorter
-- run of another). The last: whether the run can end before its length (a
-- cut), which only running it finds.
data Run = Run
  { sAlive :: Atom V,
    sLen :: Atom V,
    sBody :: Mode -> Atom V -> B -> Atom V -> IO Opt,
    sAfter :: Atom V -> IO [Atom V],
    sStops :: Bool,
    -- | whether the producer is known, so far, to have no last slot. (Of
    -- rows joined, only running finds it: with a row that has none, they
    -- have none; with no such row, they are as long as their rows. It
    -- goes from false to true, never back.)
    sOpen :: Atom V
  }

-- | One level's slots: the reference's @Seg@. Whether it has a last slot
-- (@sizeIfBounded@); the variables it carries from run to run, with what
-- they start as (atoms of the block the producer is in); its next run,
-- given the block it is stepped in and the variables' values there.
data Producer = Producer
  { pSized :: Bool,
    -- | whether something can end it: a last slot, or a cut. What reads
    -- every slot of one that nothing can end doesn't end (and the generic
    -- path raises for it)
    pEnds :: Bool,
    pInit :: [(Ty, Atom V)],
    pNext :: B -> [Atom V] -> IO Run,
    pWhole :: Maybe Whole,
    -- | the same slots as rows joined end to end, run as a loop nest: what
    -- a producer of rows joined is, where its rows' producer and its rows
    -- are each one run or such a nest
    pNest :: Maybe Nest,
    -- | what its slots were made from, where that says their lengths and
    -- places: the nodes that made each level (an expand, the numbers from
    -- 0), through what keeps every slot where it is (a map, a filter, a
    -- running value). Two producers of one origin are slot for slot the
    -- same, rows and all.
    pOrigin :: Maybe [Int],
    -- | the same slots as two runs end to end, each one run whose slots are
    -- functions of their number: an alignWith of two loops of different
    -- lengths, as a run where both have slots and then one where only the
    -- longer does. Its whole form reads under a check at every slot what
    -- these read with none, and so does its stepped form, which is
    -- therefore the better one where a loop can be stepped (two root loops
    -- combined)
    pSplit :: Maybe (Whole, Whole)
  }

-- | Rows joined, as a loop nest: the rows' producer (whose slots hold the
-- rows); how many loops its slots are under, from its own block; whether
-- each row is one run, and has a last slot; and how many loops the joined
-- slots are under.
data Nest = Nest
  { nRows :: Producer,
    nRowsLoops :: Int,
    nRowsWhole :: Bool,
    nRowsSized :: Bool,
    nLoops :: Int
  }

-- | How many loops a producer's slots are under, from its own block: one
-- for one run, more for rows joined.
loopsOf :: Producer -> Int
loopsOf p = case (pWhole p, pNest p) of
  (Just _, _) -> 1
  (_, Just n) -> nLoops n
  _ -> error "Loop.IR.Producer: the loops of a producer that is stepped"

-- | The stepped form of a row of a loop nest, which only the nest runs.
noStep :: B -> [Atom V] -> IO Run
noStep _ _ = refuse

-- | Each row of a nest made something else, given how many loops the rows'
-- slots are under: what is pushed into the rows, one level further from
-- where it is kept.
pushRows :: Int -> (Int -> Producer -> Producer) -> Nest -> Nest
pushRows r g n = n {nRows = pmap (\_ o -> (\q -> o {oElem = EProd (g (r + nRowsLoops n) q)}) <$> prodOf o) (nRows n)}

-- | A function of each slot of a producer that is one run or a nest, which
-- may keep something from slot to slot: given how many enclosing loops
-- that is carried over.
smapAt :: Int -> (Int -> B -> Opt -> IO Opt) -> Producer -> Producer
smapAt r f p = case (pWhole p, pNest p) of
  (Just w, _) -> p {pWhole = Just w {wBody = \g rb i -> wBody w g rb i >>= f r rb, wPure = False}, pNest = Nothing, pNext = noStep, pSplit = Nothing}
  (_, Just n) -> p {pNest = Just (pushRows r (\r' q -> smapAt r' f q) n), pWhole = Nothing, pNext = noStep, pSplit = Nothing}
  _ -> error "Loop.IR.Producer: a function of the slots of a producer that is stepped"

nat :: VShape
nat = VWord (Just WNat)

natOpt :: Atom V -> Atom V -> Opt
natOpt gate i = Opt gate (EVal (Val' [i] nat))

-- | The numbers below a length.
rangeP :: Env -> Maybe [Int] -> Atom V -> Producer
rangeP env origin n = Producer True True [(TWord, Lit 0)] next (Just (Whole n (\gate _ i -> pure (natOpt gate i)) True)) Nothing origin Nothing
  where
    next b st = case st of
      [pos] -> do
        alive <- ltW env b pos n
        left <- dropW env b n pos
        pure
          Run
            { sAlive = alive,
              sLen = left,
              sBody = \_ gate rb i -> natOpt gate <$> addW env rb pos i,
              sAfter = \ran -> (: []) <$> addW env b pos ran,
              sStops = False,
              sOpen = LitB (n == Lit endless)
            }
      _ -> bug "a range's state"

-- | One run whose slots are functions of their number, stepped: its one
-- state is where it is, and its next run is the rest of it from there.
positional :: Env -> Whole -> B -> [Atom V] -> IO Run
positional env w b = \case
  [pos] -> do
    alive <- ltW env b pos (wLen w)
    left <- dropW env b (wLen w) pos
    pure
      Run
        { sAlive = alive,
          sLen = left,
          sBody = \_ gate rb i -> addW env rb pos i >>= wBody w gate rb,
          sAfter = \ran -> (: []) <$> addW env b pos ran,
          sStops = False,
          sOpen = LitB (wLen w == Lit endless)
        }
  _ -> bug "a run's state, stepped"

-- | The numbers from 0 on: no last slot.
natsP :: Env -> Producer
natsP env = (rangeP env (Just [-1]) (Lit endless)) {pSized = False, pEnds = False}

pmap :: (B -> Opt -> IO Opt) -> Producer -> Producer
pmap f p =
  p
    { pNext = \b st -> (\s -> s {sBody = \m gate rb i -> sBody s m gate rb i >>= f rb}) <$> pNext p b st,
      pWhole = mapW <$> pWhole p,
      pNest = pushRows 0 (\_ q -> pmap f q) <$> pNest p,
      pSplit = (\(w1, w2) -> (mapW w1, mapW w2)) <$> pSplit p
    }
  where
    mapW w = w {wBody = \gate rb i -> wBody w gate rb i >>= f rb}

-- | A producer under a slot that may be a gap: no slots where it is.
gateP :: Env -> B -> Atom V -> Producer -> IO Producer
gateP env b open p
  | open == LitB True = pure p
  | otherwise = do
      whole <- forM (pWhole p) \w -> (\n -> w {wLen = n}) <$> sel env b TWord open (wLen w) (Lit 0)
      nest <- forM (pNest p) \n -> (\rows -> n {nRows = rows}) <$> gateP env b open (nRows n)
      let gated w = (\n -> w {wLen = n}) <$> sel env b TWord open (wLen w) (Lit 0)
      split <- forM (pSplit p) \(w1, w2) -> (,) <$> gated w1 <*> gated w2
      pure p {pNext = \sb st -> pNext p sb st >>= \s -> (\a -> s {sAlive = a}) <$> andB env sb (sAlive s) open, pWhole = whole, pNest = nest, pOrigin = Nothing, pSplit = split}

-- | A slot of a producer, worked out where nothing is kept: what it holds
-- is of use only for its shape.
probe :: Env -> Producer -> IO Opt
probe env p = do
  scratch <- newB
  case (pWhole p, pNest p) of
    (Just w, _) -> wBody w (LitB True) scratch (Lit 0)
    (_, Just n) -> probe env (nRows n) >>= prodOf >>= probe env
    _ -> do
      s <- pNext p scratch (map snd (pInit p))
      sBody s Single (LitB True) scratch (Lit 0)

-- | Two producers, slot by slot: as far as the shorter, or the longer.
-- The function is given each side's slot, a gap where that side has none.
zipP :: Env -> B -> How -> (B -> Opt -> Opt -> IO Opt) -> Producer -> Producer -> IO Producer
zipP env b how f pa0 pb0 = do
  -- (the second program's alignWith of two loops of different lengths,
  -- each a function of its slot's number: stepped as one run where both
  -- have slots, read with no check at each slot, then one where only the
  -- longer does, and the other isn't read. Its whole form, with each side
  -- checked at every slot, is for where it can't be stepped)
  let split = case (pWhole pa0, pWhole pb0) of
        (Just wa, Just wb) ->
          how == Longer
            && eAligned env
            && wPure wa
            && wPure wb
            && wLen wa /= wLen wb
            && wLen wa /= Lit endless
            && wLen wb /= Lit endless
        _ -> False
      stepping p = case pWhole p of
        Just w | wPure w -> p {pInit = [(TWord, Lit 0)], pNext = positional env w}
        _ -> p
      (pa, pb) = if split then (stepping pa0, stepping pb0) else (pa0, pb0)
  whole <- case (pWhole pa, pWhole pb) of
    (Just wa, Just wb) -> do
      len <- case how of
        Longer
          | wLen wa == Lit endless || wLen wb == Lit endless -> pure (Lit endless)
          | wLen wa == wLen wb -> pure (wLen wa)
          -- (the first program: of one length, which a check says)
          | not (eAligned env) -> do
              same <- letB env b TBool (Eq (wLen wa) (wLen wb))
              wLen wa <$ emit b (Check (LitB True) same) []
          | otherwise -> letB env b TBool (Lt (wLen wa) (wLen wb)) >>= \lt -> letB env b TWord (Select lt (wLen wb) (wLen wa))
        Shorter -> minW env b (wLen wa) (wLen wb)
        Exact -> bug "an exact zip of two producers (the parent's slot says where their lengths agree)"
      let side w gate rb i
            | how == Longer && wLen w /= len && (eAligned env || len == Lit endless) = ltW env rb i (wLen w) >>= andB env rb gate >>= \g -> wBody w g rb i
            | otherwise = wBody w gate rb i
      pure (Just (Whole len (\gate rb i -> do oa <- side wa gate rb i; ob <- side wb gate rb i; f rb oa ob) (wPure wa && wPure wb)))
    _ -> pure Nothing
  -- (the same, as two runs: the first as long as the shorter side, the
  -- second the rest of the longer one, where each side is read only if it
  -- is the longer, which doesn't vary in the run)
  runs <- case (pWhole pa, pWhole pb, whole) of
    (Just wa, Just wb, Just w) | split -> do
      mn <- minW env b (wLen wa) (wLen wb)
      rest <- dropW env b (wLen w) mn
      longA <- ltW env b mn (wLen wa)
      longB <- ltW env b mn (wLen wb)
      let first gate rb i = do
            oa <- wBody wa gate rb i
            ob <- wBody wb gate rb i
            f rb oa ob
          second gate rb i = do
            j <- addW env rb mn i
            ga <- andB env rb gate longA
            gb <- andB env rb gate longB
            oa <- wBody wa ga rb j
            ob <- wBody wb gb rb j
            f rb oa ob
      pure (Just (Whole mn first True, Whole rest second True))
    _ -> pure Nothing
  let na = length (pInit pa)
      next sb st = do
        let (stA, stB) = splitAt na st
        a <- pNext pa sb stA
        c <- pNext pb sb stB
        alive <- case how of
          Longer -> orB env sb (sAlive a) (sAlive c)
          -- (As far as the shorter. Of two with a last slot it ends where
          -- either does, and so of two with none. Of one with and one
          -- without, it is as long as the one with: the other's slots are
          -- gaps once it has ended.)
          Shorter
            | sOpen a == LitB False && sOpen c == LitB False -> andB env sb (sAlive a) (sAlive c)
          Shorter -> do
            endA <- notB env sb (sAlive a)
            endC <- notB env sb (sAlive c)
            closedA <- notB env sb (sOpen a) >>= andB env sb endA
            closedC <- notB env sb (sOpen c) >>= andB env sb endC
            both <- andB env sb (sOpen a) (sOpen c)
            either' <- orB env sb endA endC
            bothOpen <- andB env sb both either'
            bothEnd <- andB env sb endA endC
            stop <- orB env sb closedA closedC >>= orB env sb bothOpen >>= orB env sb bothEnd
            notB env sb stop
          Exact -> bug "an exact zip of two producers (the parent's slot says where their lengths agree)"
        open <- (if how == Longer then orB else andB) env sb (sOpen a) (sOpen c)
        -- (a side that has ended doesn't bound the run)
        lenA <- sel env sb TWord (sAlive a) (sLen a) (Lit endless)
        lenC <- sel env sb TWord (sAlive c) (sLen c) (Lit endless)
        len <- minW env sb lenA lenC
        pure
          Run
            { sAlive = alive,
              sLen = len,
              sBody = \m gate rb i -> do
                -- (a run's gate is the step's: worked out in the stepping
                -- block, so that what the run's loop checks by it doesn't
                -- vary in the loop. Of a zip that stops where either side
                -- does, a run has slots only where both have: the gate is
                -- the run's own.)
                let both = how == Shorter && sOpen a == LitB False && sOpen c == LitB False
                ga <- if both then pure gate else andB env sb gate (sAlive a)
                gc <- if both then pure gate else andB env sb gate (sAlive c)
                oa <- sBody a m ga rb i
                oc <- sBody c m gc rb i
                f rb oa oc,
              sAfter = \ran -> do
                xa <- sAfter a ran
                xc <- sAfter c ran
                -- (a side that has ended keeps where it is, where the zip
                -- goes on without it: not where it stops with either)
                let stops = how == Shorter && sOpen a == LitB False && sOpen c == LitB False
                xa' <- if stops then pure xa else forM (zip3 (pInit pa) xa stA) \((t, _), new, old) -> sel env sb t (sAlive a) new old
                xc' <- if stops then pure xc else forM (zip3 (pInit pb) xc stB) \((t, _), new, old) -> sel env sb t (sAlive c) new old
                pure (xa' ++ xc'),
              sStops = sStops a || sStops c,
              sOpen = open
            }
  -- (rows joined, as far as the shorter of them and one run: a row is
  -- combined with the run's slots from the row's place on, which a running
  -- sum of the rows' lengths gives)
  let along n w nestFirst
        | how == Shorter && nRowsWhole n && nRowsSized n && wPure w =
            Just
              n
                { nRows =
                    smapAt
                      0
                      ( \r rb o -> offsetRow env r rb o \off _ q wq -> do
                          left <- dropW env rb (wLen w) off
                          len <- minW env rb (wLen wq) left
                          pure
                            q
                              { pWhole = Just $ flip (Whole len) (wPure wq) \g rb2 i -> do
                                  j <- addW env rb2 off i
                                  oq <- wBody wq g rb2 i
                                  ow <- wBody w g rb2 j
                                  if nestFirst then f rb2 oq ow else f rb2 ow oq,
                                pNest = Nothing,
                                pNext = noStep,
                                pSplit = Nothing,
                                pOrigin = Nothing
                              }
                      )
                      (nRows n)
                }
        | otherwise = Nothing
      sameOrigin = isJust (pOrigin pa) && pOrigin pa == pOrigin pb
  -- (two nests of one origin: their rows zipped, row by row)
  nest <- case (pNest pa, pNest pb, pWhole pb, pWhole pa) of
    (Just na, Just nb, _, _)
      | sameOrigin -> do
          rows <-
            zipP
              env
              b
              how
              ( \rb oa ob -> do
                  qa <- prodOf oa
                  qb <- prodOf ob
                  q <- zipP env rb how f qa qb
                  present <- (if how == Longer then orB else andB) env rb (oPresent oa) (oPresent ob)
                  pure (Opt present (EProd q))
              )
              (nRows na)
              (nRows nb)
          pure (Just na {nRows = rows, nRowsWhole = nRowsWhole na && nRowsWhole nb, nRowsSized = nRowsSized na && nRowsSized nb})
    (Just n, _, Just w, _) -> pure (along n w True)
    (_, Just n, _, Just w) -> pure (along n w False)
    _ -> pure Nothing
  -- (one run of slots that are functions of their number: stepped, one
  -- place for both)
  let positionalW = case whole of
        Just w | wPure w -> Just w
        _ -> Nothing
  pure
    Producer
      { pSized = if how == Longer then pSized pa && pSized pb else pSized pa || pSized pb,
        pEnds = if how == Longer then pEnds pa && pEnds pb else pEnds pa || pEnds pb,
        pInit = if split then pInit pa ++ pInit pb else maybe (pInit pa ++ pInit pb) (const [(TWord, Lit 0)]) positionalW,
        pNext = if split then next else maybe next (positional env) positionalW,
        pWhole = whole,
        pNest = nest,
        pOrigin = if sameOrigin then pOrigin pa else Nothing,
        pSplit = runs
      }

-- | Two producers' slots end to end, stepped: the first's runs while it
-- has them, then the second's. Each run's slots are worked out for both,
-- each where its side is the one stepped, and the one stepped is chosen:
-- the other's are gaps (a side whose runs are over reads nothing that is
-- used; past its end, a run reads zeros). A producer that is one run and a
-- function of its slots' numbers is stepped from its start.
concatP :: Env -> Producer -> Producer -> IO Producer
concatP env pa0 pb0 = do
  let stepping p = case pWhole p of
        Just w | wPure w -> p {pInit = [(TWord, Lit 0)], pNext = positional env w}
        _ -> p
      pa = stepping pa0
      pb = stepping pb0
      na = length (pInit pa)
      next sb st = do
        let (stA, stB) = splitAt na st
        a <- pNext pa sb stA
        c <- pNext pb sb stB
        let first = sAlive a
        second <- notB env sb first
        alive <- orB env sb first (sAlive c)
        len <- sel env sb TWord first (sLen a) (sLen c)
        open <- sel env sb TBool first (sOpen a) (sOpen c)
        pure
          Run
            { sAlive = alive,
              sLen = len,
              sBody = \m gate rb i -> do
                ga <- andB env sb gate first
                gc <- andB env sb gate second
                oa <- sBody a m ga rb i
                oc <- sBody c m gc rb i
                va <- valOf oa
                vc <- valOf oc
                unless (eraseV (vShape va) == eraseV (vShape vc)) refuse
                sh <- maybe refuse pure (joinV (vShape va) (vShape vc))
                ws <- forM (zip (vWords va) (vWords vc)) \(x, y) -> sel env rb TWord first x y
                p <- sel env rb TBool first (oPresent oa) (oPresent oc)
                pure (Opt p (EVal (Val' ws sh))),
              sAfter = \ran -> do
                xa <- sAfter a ran
                xc <- sAfter c ran
                -- (only the side stepped goes on)
                xa' <- forM (zip3 (pInit pa) xa stA) \((t, _), new, old) -> sel env sb t first new old
                xc' <- forM (zip3 (pInit pb) xc stB) \((t, _), new, old) -> sel env sb t first old new
                pure (xa' ++ xc'),
              sStops = sStops a || sStops c,
              sOpen = open
            }
  pure
    Producer
      { pSized = pSized pa && pSized pb,
        pEnds = pEnds pa && pEnds pb,
        pInit = pInit pa ++ pInit pb,
        pNext = next,
        pWhole = Nothing,
        pNest = Nothing,
        pOrigin = Nothing,
        pSplit = Nothing
      }

-- | A row of a nest, made something else given where it starts among the
-- joined slots: a running sum of the rows' lengths, at the rows' level,
-- carried over so many loops.
offsetRow :: Env -> Int -> B -> Opt -> (Atom V -> B -> Producer -> Whole -> IO Producer) -> IO Opt
offsetRow env r rb o g = do
  q <- prodOf o
  w <- maybe (bug "a row of a loop nest that isn't one run") pure (pWhole q)
  n <- sel env rb TWord (oPresent o) (wLen w) (Lit 0)
  add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
  run <- fresh env
  emit rb (Scan (Total [add] [Lit 0] [n] (LitB True) [] r Nothing Nothing)) [run]
  off <- dropW env rb (Var run) n
  q' <- g off rb q w
  pure o {oElem = EProd q'}

-- | Rows end to end: the reference's @Seg.join@. Its state: the rows'
-- producer's, the current row's, and whether it is in a row. A run is
-- what the current row gives next; where the row has ended (or there is
-- none: a gap, an empty run of rows), a run of no slots, after which the
-- rows' producer has gone on by one.
joinP :: Env -> Producer -> IO Producer
joinP env p = do
  first <- probe env p
  q0 <- case oElem first of
    EProd q -> pure q
    EVal _ -> bug "a join of a level of values"
  let no = length (pInit p)
      itys = map fst (pInit q0)
      ni = length itys
      zero t = if t == TBool then LitB False else Lit 0
      rowsSized = pSized p && pSized q0
      next sb st = do
        let (so, rest) = splitAt no st
            (si, more) = splitAt ni rest
        (have, opened) <- case more of
          [h, op] -> pure (h, op)
          _ -> bug "a join's state"
        o <- pNext p sb so
        some <- ltW env sb (Lit 0) (sLen o) >>= andB env sb (sAlive o)
        row <- sBody o Single some sb (Lit 0)
        q <- case oElem row of
          EProd q -> pure q
          EVal _ -> bug "a join of a level of values"
        -- (in a row: where it had got to; else the row's start)
        cur <- forM (zip3 itys si (pInit q)) \(t, kept, (_, start)) -> sel env sb t have kept start
        i <- pNext q sb cur
        inRow <- andB env sb some (oPresent row) >>= andB env sb (sAlive i)
        len <- sel env sb TWord inRow (sLen i) (Lit 0)
        -- (it has no last slot once a row has none, or the rows haven't;
        -- with every row and the rows of a last slot, never)
        openNow <-
          if rowsSized
            then pure (LitB False)
            else andB env sb inRow (sOpen i) >>= orB env sb opened >>= orB env sb (sOpen o)
        pure
          Run
            { sAlive = sAlive o,
              sLen = len,
              -- (a run of rows joined has slots only in a row: the gate is
              -- the run's own)
              sBody = \m gate rb ix -> sBody i m gate rb ix,
              sAfter = \ran -> do
                inext <- sAfter i ran
                -- (the row is done: the rows go on by one, or past a run
                -- of none)
                one <- sel env sb TWord some (Lit 1) (Lit 0)
                onext <- sAfter o one
                so' <- forM (zip3 (pInit p) onext so) \((t, _), new, old) -> sel env sb t inRow old new
                si' <- forM (zip3 itys inext cur) \(t, new, old) -> sel env sb t inRow new old
                pure (so' ++ si' ++ [inRow, openNow]),
              sStops = sStops i,
              sOpen = openNow
            }
  pure
    Producer
      { -- (what a takeThrough of it does: of rows with no last slot, it
        -- ends them)
        pSized = pSized p && pSized q0,
        -- (rows that nothing ends: the first never does)
        pEnds = pEnds p && pEnds q0,
        pInit = pInit p ++ [(t, zero t) | t <- itys] ++ [(TBool, LitB False), (TBool, LitB False)],
        pNext = next,
        pWhole = Nothing,
        pNest =
          if nestable p && nestable q0
            then Just (Nest p (loopsOf p) (isJust (pWhole q0)) (pSized q0) (loopsOf p + loopsOf q0))
            else Nothing,
        pOrigin = (\ro eo -> ro ++ [-2] ++ eo) <$> pOrigin p <*> pOrigin q0,
        pSplit = Nothing
      }

-- | A producer as a consumer that runs it from scratch, from its own
-- block, takes it: stepped, where that form is the better one.
steppedIfBetter :: Producer -> Producer
steppedIfBetter p
  | isJust (pSplit p) = p {pWhole = Nothing, pNest = Nothing, pSplit = Nothing}
  | otherwise = p

-- | How many slots a row has at least (on its longer side) for its
-- stepped form to be the better one: stepping costs about 35 ns a row,
-- and saves about 1.2 ns a slot.
steppedRowMin :: Word64
steppedRowMin = 32

-- | Whether a producer is one run or a nest.
nestable :: Producer -> Bool
nestable p = isJust (pWhole p) || isJust (pNest p)

-- | Up to the first slot that passes, and that one: @takeThrough@. Each
-- segment ends there, one with a last slot as one without; one that none
-- passes in ends where it did. It is stepped only: its length is the
-- run's to find.
cutP :: Env -> (B -> Opt -> IO (Atom V)) -> Producer -> Producer
cutP env passes p =
      Producer
        { -- (it has a last slot if what it cuts has: the slot that
          -- passes, or that one's last slot)
          pSized = pSized p,
          pEnds = True,
          pOrigin = Nothing,
          pSplit = Nothing,
          pInit = pInit p ++ [(TBool, LitB False)],
          pWhole = Nothing,
          pNest = Nothing,
          pNext = \sb st -> do
            let (st0, ended) = (init st, last st)
            s <- pNext p sb st0
            hit <- newIORef (HitBool (LitB False))
            alive <- notB env sb ended >>= andB env sb (sAlive s)
            pure
              s
                { sAlive = alive,
                  sBody = \m gate rb i -> do
                    o <- sBody s m gate rb i
                    passed <- passes rb o
                    case m of
                      Batch -> do
                        u <- untilB rb passed
                        -- (the run ends with the slot that passes)
                        emit rb (Leave u passed 0) []
                        writeIORef hit . HitCount =<< anyOf rb passed
                      Single -> writeIORef hit (HitBool passed)
                    pure o,
                  sAfter = \ran -> do
                    st' <- sAfter s ran
                    h <- readIORef hit >>= hitIn sb
                    (\e -> st' ++ [e]) <$> orB env sb ended h,
                  sStops = True
                }
        }
  where
    untilB rb passed = do
      u <- fresh env
      Var u <$ emit rb (Until passed) [u]
    -- whether a Boolean is true at a slot of the run: a count of them,
    -- which the run's loop gives when it is done
    anyOf rb passed = do
      w <- letB env rb TWord (ToWord passed)
      add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
      v <- fresh env
      Var v <$ closeB rb (Reduce (Total [add] [Lit 0] [w] (LitB True) [] 0 Nothing Nothing)) [v]
    hitIn sb = \case
      HitBool a -> pure a
      HitCount a -> letB env sb TBool (Eq a (Lit 0)) >>= notB env sb

-- | Whether a run had a slot that passed: a count of them (what the run's
-- loop gives), or, of a slot worked out alone, the Boolean.
data Hit = HitCount (Atom V) | HitBool (Atom V)

-- | Each slot's number in the segment: @Loop.index@.
indexP :: Env -> Producer -> Producer
indexP env p =
  Producer
    { pSized = pSized p,
      pEnds = pEnds p,
      pOrigin = pOrigin p,
      pSplit = Nothing,
      pInit = pInit p ++ [(TWord, Lit 0)],
      pWhole = (\w -> w {wBody = \gate rb i -> (\_ -> natOpt gate i) <$> wBody w gate rb i}) <$> pWhole p,
      -- (of rows joined: each row's numbers from its place among them)
      pNest = case pNest p of
        Just n
          | nRowsWhole n && nRowsSized n ->
              Just
                n
                  { nRows =
                      smapAt
                        0
                        ( \r rb o -> offsetRow env r rb o \off _ q w ->
                            pure q {pWhole = Just w {wBody = \g rb2 i -> wBody w g rb2 i >> (natOpt g <$> addW env rb2 off i)}, pNest = Nothing, pNext = noStep, pSplit = Nothing}
                        )
                        (nRows n)
                  }
        _ -> Nothing,
      pNext = \sb st -> do
        let (st0, pos) = (init st, last st)
        s <- pNext p sb st0
        pure
          s
            { sBody = \m gate rb i -> do
                _ <- sBody s m gate rb i
                natOpt gate <$> addW env rb pos i,
              sAfter = \ran -> do
                st' <- sAfter s ran
                (\n -> st' ++ [n]) <$> addW env sb pos ran
            }
    }

-- | A running value, left to right, skipping gaps: @scanLeft@ (and a
-- @scan@ by a function whose order can't be seen). What it needs of the
-- function: its plans, the starting value's words, the numbers it
-- captured, and the result's shape.
--
-- The number: how many enclosing loops the running value is carried over,
-- from the producer's own block (0: it starts again with each segment).
-- Of rows joined, run as a nest, it is carried from row to row.
--
-- A scan whose order can be seen: of one run, or of rows joined run as a
-- nest, or of a stepped producer's runs, its order's state is carried by
-- the backends (from row to row, from run to run). Of a slot alone (a
-- producer of rows, stepped a row at a time), the state is written out:
-- the running value before the slot's block of 8, the last slot at an
-- even place, lanes 1, 3 and 5 as the order's steps leave them, and the
-- slot's place in its block.
scanLeftP :: Env -> ([Lam], [Atom V], [Atom V], VShape) -> Bool -> Bool -> Int -> Producer -> Producer
scanLeftP env parts@(lams, zs, caps, zv) gaps ordered reach p =
  Producer
    { pSized = pSized p,
      pEnds = pEnds p,
      pOrigin = pOrigin p,
      pSplit = Nothing,
      -- (ordered: the order's state, for a slot alone, and whether a run
      -- of it has been: the order carried from run to run starts again
      -- where none has, which a producer of rows starts each row with)
      pInit = pInit p ++ (if ordered then concat (replicate 5 [(TWord, z) | z <- zs]) ++ [(TWord, Lit 0), (TBool, LitB False)] else [(TWord, z) | z <- zs] ++ [(TBool, LitB False)]),
      pWhole =
        (\w -> w {wBody = \gate rb i -> wBody w gate rb i >>= batch rb zs, wPure = False}) <$> pWhole p,
      pNest = pushRows reach (scanLeftP env parts gaps ordered) <$> pNest p,
      pNext = \sb st -> do
        let (st0, acc) = splitAt (length (pInit p)) st
        s <- pNext p sb st0
        after <- newIORef acc
        pure
          s
            { sBody = \m gate rb i -> do
                o <- sBody s m gate rb i
                case m of
                  -- (in scan's own order: carried from run to run by the
                  -- backends, the run's loop being in the stepping loop)
                  Batch
                    | ordered -> do
                        fresh <- notB env sb (last acc)
                        writeIORef after (init acc ++ [LitB True])
                        fst <$> batchCarried fresh rb o
                    -- (and in any order: carried by the backends too,
                    -- rather than worked out again for the next run. The
                    -- stepping loop may go over pieces of several
                    -- segments, so it starts again where no run has been)
                    | otherwise -> do
                        fresh <- notB env sb (last acc)
                        writeIORef after (init acc ++ [LitB True])
                        fst <$> batchCarried fresh rb o
                  Single | ordered -> do
                    (e, _) <- filled rb o
                    let k = length zs
                        part n = take k (drop (n * k) acc)
                        (c, prev, p1, p3, p5) = (part 0, part 1, part 2, part 3, part 4)
                        place = acc !! (5 * k)
                        pick b xs ys = forM (zip xs ys) \(x, y) -> sel env rb TWord b x y
                        eqL w = if place == Lit 0 && w == 0 then pure (LitB True) else letB env rb TBool (Eq place (Lit w))
                    a <- ap rb prev e
                    b1 <- ap rb p1 e
                    b2 <- ap rb p1 a
                    c1 <- ap rb p3 e
                    c2 <- ap rb p3 a
                    d1 <- ap rb p5 e >>= ap rb p3
                    d2 <- ap rb p5 a >>= ap rb p3
                    js <- mapM eqL [0 .. 7]
                    v <- foldM (\acc' (is, x) -> pick is x acc') e (drop 1 (zip js [e, a, b1, b2, c1, c2, d1, d2]))
                    out <- ap rb c v
                    let lastLane = js !! 7
                    odd' <- foldM (orB env rb) (LitB False) [js !! 1, js !! 3, js !! 5, lastLane]
                    even' <- notB env rb odd'
                    c' <- pick lastLane out c
                    prev' <- pick even' e prev
                    p1' <- pick (js !! 1) a p1
                    p3' <- pick (js !! 3) b2 p3
                    p5' <- pick (js !! 5) a p5
                    place1 <- addW env rb place (Lit 1)
                    place' <- sel env rb TWord lastLane (Lit 0) place1
                    writeIORef after (c' ++ prev' ++ p1' ++ p3' ++ p5' ++ [place', last acc])
                    pure (shown o out)
                  Single -> do
                    (xs, there) <- filled rb o
                    new <- ap rb (init acc) xs
                    kept <- forM (zip new (init acc)) \(n, a) -> sel env rb TWord there n a
                    writeIORef after (kept ++ [last acc])
                    pure (shown o kept),
              sAfter = \ran -> do
                st' <- sAfter s ran
                (st' ++) <$> readIORef after
            }
    }
  where
    -- the function, of two values' words
    ap rb as bs = forM lams \lam -> case lamPassthrough lam of
      Just j | j < length (as ++ bs) -> pure ((as ++ bs) !! j)
      _ -> letB env rb TWord (Apply lam (caps ++ as ++ bs))
    wordsOf o = case oElem o of
      EVal v -> pure (vWords v)
      EProd _ -> bug "a running value of a level of producers"
    shown o ws = Opt (oPresent o) (EVal (Val' ws zv))
    -- (to a scan, a gap is the starting value; a scanLeft passes over it)
    filled rb o = do
      xs <- wordsOf o
      if gaps
        then (,LitB True) <$> forM (zip xs zs) (\(x, z) -> sel env rb TWord (oPresent o) x z)
        else pure (xs, oPresent o)
    -- a run's slots, the running value from a starting value (of one run,
    -- or of rows joined, carried by the backends 'reach' loops out). A scan
    -- is one by a function whose order can't be seen, so its own order
    -- (which the backends do eight lanes at a time) is the same.
    batch rb from o = do
      (xs, there) <- filled rb o
      vs <- mapM (const (fresh env)) lams
      emit rb ((if gaps then Scan else ScanLeft) (Total lams from xs there caps reach Nothing Nothing)) vs
      pure (shown o (map Var vs))
    -- a stepped producer's run: the running value carried by the backends
    -- from run to run, starting again where no run has been
    batchCarried again rb o = do
      (xs, there) <- filled rb o
      vs <- mapM (const (fresh env)) lams
      emit rb ((if gaps then Scan else ScanLeft) (Total lams zs xs there caps 1 Nothing (Just again))) vs
      pure (shown o (map Var vs), [])

-- * Running a producer

-- | What takes a producer's slots: the words it keeps from run to run,
-- with what they start as; and what it does with a slot, in the run's
-- loop, given those words. That gives what gives the words after the run
-- (asked for once the run's loop is made: what its closes give is there
-- then).
--
-- The number given to the body: how many enclosing loops of the run's what
-- it keeps is carried over (a consumer of rows joined, run as a nest, keeps
-- it from row to row). And a consumer whose work can be done for each row
-- from scratch and the rows' results combined (a reduce by a function
-- whose order can't be seen) says how: what it does for a row, and what
-- combines the rows'.
--
-- The last: a reduce in its own order, streamed across rows joined (the
-- function's plans and captured numbers): each level of rows passes on
-- what the rows in it have, and the outermost ends it. Without it, each
-- level keeps the last row's.
data Consumer = Consumer
  { cInit :: [Atom V],
    cBody :: Int -> B -> [Atom V] -> Opt -> IO (IO [Atom V]),
    cSplit :: Maybe (Consumer, Consumer),
    cStream :: Maybe ([Lam], [Atom V])
  }

-- | The loop of a producer under a slot (which may be a gap), in the
-- slot's block: the consumer's words after it. A producer that is one run
-- is one loop; a nest, a loop of rows with each row's loop in it; any
-- other is a loop of its runs, a run to a slot, with the run's loop in it.
runP :: Env -> B -> Atom V -> Producer -> Consumer -> IO [Atom V]
runP env = runAt env 0

runAt :: Env -> Int -> B -> Atom V -> Producer -> Consumer -> IO [Atom V]
runAt env reach b open p c = runAtWith env reach b open p c

-- | A result over one run's slots, worked out in a loop of the block over
-- the same slots, if it has one still open: the same length, where the
-- same parent has segments, and slots made from the same things. Not if
-- what it reads is defined in the block after that loop (what it is
-- worked out from comes after the loop: a result of the loop, say); then
-- nothing is kept of the try.
fuse :: Env -> B -> Atom V -> Producer -> Whole -> (B -> Atom V -> IO a) -> IO (Maybe a)
fuse env b open p w body = case pOrigin p of
  Nothing -> pure Nothing
  Just origin -> do
    items <- readIORef (bStmts b)
    let matches = [(k, rb, i) | (k, Open l o rb i org) <- zip [0 :: Int ..] items, l == wLen w, o == open, org == origin]
    case matches of
      [] -> pure Nothing
      (k, rb, i) : _ -> do
        stmts0 <- readIORef (bStmts rb)
        closes0 <- readIORef (bCloses rb)
        slots0 <- readIORef (eSlots env)
        r <- body rb i
        stmts1 <- readIORef (bStmts rb)
        closes1 <- readIORef (bCloses rb)
        items1 <- readIORef (bStmts b)
        let added = take (length stmts1 - length stmts0) stmts1
            addedCloses = drop (length closes0) closes1
            later = take (k + length items1 - length items) items1
        (reads0, _) <- itemVars added
        let reads = Set.union reads0 (Set.fromList [v | (cl, _) <- addedCloses, Var v <- closeAtoms cl])
        (_, defined) <- itemVars later
        if Set.disjoint reads defined
          then pure (Just r)
          else do
            writeIORef (bStmts rb) stmts0
            writeIORef (bCloses rb) closes0
            writeIORef (eSlots env) slots0
            pure Nothing
  where
    closeAtoms = \case
      Reduce t -> totalAtoms t
      Fold t -> totalAtoms t
    totalAtoms t = initial t ++ inputs t ++ [present t] ++ captured t ++ maybe [] pure (whole t) ++ maybe [] pure (anew t)

-- | How many slots a run ran: its length, or, of one that may stop before
-- it, a count its loop gives.
ranOf :: Env -> B -> Run -> IO (Atom V)
ranOf env rb s
  | sStops s = do
      add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
      v <- fresh env
      Var v <$ closeB rb (Fold (Total [add] [Lit 0] [Lit 1] (LitB True) [] 0 (Just (LitB True)) Nothing)) [v]
  | otherwise = pure (sLen s)

runAtWith :: Env -> Int -> B -> Atom V -> Producer -> Consumer -> IO [Atom V]
runAtWith env reach b open p c = (unless (pEnds p) refuse >>) $ case (pWhole p, pNest p) of
  (_, Just n) | Nothing <- pWhole p -> case cSplit c of
    -- each row from scratch, and the rows' results combined
    Just (perRow, combine) ->
      runAt env reach b open (nRows n) $
        Consumer
          (cInit combine)
          ( \r rb st o -> do
              q <- prodOf o
              ts <- runAt env 0 rb (oPresent o) q perRow
              cBody combine r rb st (Opt (oPresent o) (EVal (Val' ts nat)))
          )
          Nothing
          Nothing
    -- what is kept carried from row to row; the rows' level keeps the
    -- last row's
    Nothing ->
      runAt env reach b open (nRows n) $
        Consumer
          (cInit c)
          ( \r rb st o -> do
              q <- prodOf o
              inner <- runAt env (r + 1) rb (oPresent o) q c
              case cStream c of
                -- (passed on, or, at the outermost level, ended)
                Just (lams, caps) -> do
                  vs <- mapM (const (fresh env)) lams
                  closeB rb (Reduce (Total lams st inner (LitB True) caps (if r == 0 then -1 else -2) Nothing Nothing)) vs
                  pure (pure (map Var vs))
                Nothing -> do
                  lastOf <- lamArgument 1
                  vs <- forM (zip inner st) \(v, s0) -> do
                    u <- fresh env
                    u <$ closeB rb (Fold (Total [lastOf] [s0] [v] (oPresent o) [] r Nothing Nothing)) [u]
                  pure (pure (map Var vs))
          )
          Nothing
          (cStream c)
  (Just w, _) -> do
    -- (with what other results over the same slots this block has in a
    -- loop already: 'fuse')
    fused <- fuse env b open p w (\rb i -> wBody w (LitB True) rb i >>= cBody c reach rb (cInit c))
    after <- case fused of
      Just after -> pure after
      Nothing -> do
        rb <- newB
        i <- letB env rb TWord Index
        o <- wBody w (LitB True) rb i
        after <- cBody c reach rb (cInit c) o
        modifyIORef' (bStmts b) (Open (wLen w) open rb i (maybe [] id (pOrigin p)) :)
        pure after
    st <- after
    case cStream c of
      -- (a reduction streamed from row to row: what ends it reads the
      -- loop's own close, and a row with no segment passes nothing on)
      Just _ -> pure st
      Nothing -> forM (zip st (cInit c)) \(new, old) -> sel env b TWord open new old
  _ | reach /= 0 -> bug "a producer that is stepped, run carried"
  -- a result whose work can be done for each run from scratch: each run's,
  -- and the runs' combined over the steps
  _ | Just (perRun, combine) <- cSplit c -> do
    sb <- newB
    vars <- mapM (const (fresh env)) (pInit p)
    emit sb (Carried 0 (pInit p)) vars
    let stP = map Var vars
    s <- pNext p sb stP
    ending <- notB env sb (sAlive s)
    u <- fresh env
    emit sb (Until ending) [u]
    emit sb (Leave (Var u) ending 0) []
    rb <- newB
    i <- letB env rb TWord Index
    o <- sBody s Batch (LitB True) rb i
    after <- cBody perRun 0 rb (cInit perRun) o
    ran <- ranOf env rb s
    (blk, vs) <- finish rb
    len <- sel env sb TWord (sAlive s) (sLen s) (Lit 0)
    emit sb (Nested len (sAlive s) blk) vs
    pNew' <- sAfter s ran
    ts <- after
    emit sb (Next (zip (map Var vars) pNew')) []
    combined <- cBody combine 0 sb (cInit combine) (Opt (sAlive s) (EVal (Val' ts nat)))
    (blk', vs') <- finish sb
    emit b (Nested (Lit endless) open blk') vs'
    res <- combined
    forM (zip res (cInit c)) \(new, old) -> sel env b TWord open new old
  -- a reduce in its own order: streamed from run to run, the run's loop in
  -- the stepping loop, and ended there
  _ | Just (lams, caps) <- cStream c -> do
    sb <- newB
    vars <- mapM (const (fresh env)) (pInit p)
    emit sb (Carried 0 (pInit p)) vars
    let stP = map Var vars
    s <- pNext p sb stP
    ending <- notB env sb (sAlive s)
    u <- fresh env
    emit sb (Until ending) [u]
    emit sb (Leave (Var u) ending 0) []
    rb <- newB
    i <- letB env rb TWord Index
    o <- sBody s Batch (LitB True) rb i
    after <- cBody c 1 rb (cInit c) o
    ran <- ranOf env rb s
    (blk, vs) <- finish rb
    len <- sel env sb TWord (sAlive s) (sLen s) (Lit 0)
    emit sb (Nested len (sAlive s) blk) vs
    pNew' <- sAfter s ran
    inner <- after
    emit sb (Next (zip (map Var vars) pNew')) []
    outs <- mapM (const (fresh env)) lams
    closeB sb (Reduce (Total lams (cInit c) inner (LitB True) caps (-1) Nothing Nothing)) outs
    (blk', vs') <- finish sb
    emit b (Nested (Lit endless) open blk') vs'
    forM (zip outs (cInit c)) \(v, old) -> sel env b TWord open (Var v) old
  _ -> do
    sb <- newB
    let tys = map fst (pInit p) ++ map (const TWord) (cInit c)
        np = length (pInit p)
    vars <- mapM (const (fresh env)) tys
    emit sb (Carried 0 (pInit p ++ [(TWord, a) | a <- cInit c])) vars
    let (stP, stC) = splitAt np (map Var vars)
    s <- pNext p sb stP
    ending <- notB env sb (sAlive s)
    u <- fresh env
    emit sb (Until ending) [u]
    emit sb (Leave (Var u) ending 0) []
    rb <- newB
    i <- letB env rb TWord Index
    o <- sBody s Batch (LitB True) rb i
    after <- cBody c 0 rb stC o
    ran <- ranOf env rb s
    (blk, vs) <- finish rb
    len <- sel env sb TWord (sAlive s) (sLen s) (Lit 0)
    emit sb (Nested len (sAlive s) blk) vs
    -- (on the step where it has ended, the loop leaves: what it would
    -- keep is of no use)
    pNew' <- sAfter s ran
    cNew' <- after
    emit sb (Next (zip (map Var vars) (pNew' ++ cNew'))) []
    -- (what the consumer has at the last run: the loop's own total)
    lastOf <- lamArgument 1
    outs <- forM (zip cNew' (cInit c)) \(new, start) -> do
      v <- fresh env
      v <$ closeB sb (Fold (Total [lastOf] [start] [new] (sAlive s) [] 0 Nothing Nothing)) [v]
    (blk', vs') <- finish sb
    emit b (Nested (Lit endless) open blk') vs'
    forM (zip outs (cInit c)) \(v, old) -> sel env b TWord open (Var v) old

-- * Loops

-- | A loop: its depth, and its one top slot, given the block it is
-- wanted in. At depth 0 the slot is a value; below, a producer whose
-- slots are a level shallower.
type Loop = (Int, B -> IO Opt)

-- | A function of the slots so many levels down: the reference's
-- @mapSlots@.
under :: Int -> (B -> Opt -> IO Opt) -> B -> Opt -> IO Opt
under 0 f = f
under k f = \_ o -> case oElem o of
  EProd p -> pure o {oElem = EProd (pmap (under (k - 1) f) p)}
  EVal _ -> bug "a level of values above the deepest"

-- | Two loops' slots so many levels down, combined at every level above:
-- the reference's @zipSlots@ and @alignSlots@.
zipUnder :: Env -> How -> Int -> (B -> Opt -> Opt -> IO Opt) -> B -> Opt -> Opt -> IO Opt
zipUnder _ _ 0 f = f
zipUnder env how k f = \b oa ob -> case (oElem oa, oElem ob) of
  (EProd pa, EProd pb) -> do
    (pa', pb', present) <- case how of
      Longer -> (,,) <$> gateP env b (oPresent oa) pa <*> gateP env b (oPresent ob) pb <*> orB env b (oPresent oa) (oPresent ob)
      Shorter -> (pa,pb,) <$> andB env b (oPresent oa) (oPresent ob)
      -- (a segment where both have one of the same length: of two whose
      -- lengths are known before their loops)
      -- (of two that always have a last slot: a loop counts the slots of
      -- one whose length isn't known before its loop)
      Exact
        | pSized pa && pSized pb -> do
            both <- andB env b (oPresent oa) (oPresent ob)
            la <- lengthOf env b both pa
            lb <- lengthOf env b both pb
            same <- if la == lb then pure (LitB True) else letB env b TBool (Eq la lb)
            present <- andB env b both same
            (,,present) <$> gateP env b present pa <*> gateP env b present pb
        -- (of one with no last slot and one with a length: the lengths
        -- differ, a gap; of two with none, the same: the reference's
        -- @Seg.sameLength@ compares the lengths a segment has before its
        -- loop)
        | pSized pa /= pSized pb -> (,,LitB False) <$> gateP env b (LitB False) pa <*> gateP env b (LitB False) pb
        | otherwise -> (pa,pb,) <$> andB env b (oPresent oa) (oPresent ob)
    Opt present . EProd <$> zipP env b (if how == Exact then Shorter else how) (zipUnder env how (k - 1) f) pa' pb'
  _ -> bug "two levels of values above the deepest"

-- | Two loops' slots so many levels down, the deepest level's segments
-- end to end (the first's, then the second's) and the levels above lined
-- up as an alignWith's are: the reference's @Loop.append@. A parent slot
-- is a gap where both are.
appendUnder :: Env -> Int -> B -> Opt -> Opt -> IO Opt
appendUnder env k b oa ob = case (oElem oa, oElem ob) of
  (EProd pa, EProd pb) -> do
    pa' <- gateP env b (oPresent oa) pa
    pb' <- gateP env b (oPresent ob) pb
    present <- orB env b (oPresent oa) (oPresent ob)
    -- (of a segment with no last slot: not yet, on either path)
    when (k == 1 && not (pSized pa && pSized pb)) refuse
    Opt present . EProd
      <$> if k == 1
        then concatP env pa' pb'
        else zipP env b Longer (appendUnder env (k - 1)) pa' pb'
  _ -> bug "two levels of values above the deepest"

-- | How many slots a producer has (gaps too), under a slot that may be a
-- gap: one run's length, else counted by a loop of its own.
lengthOf :: Env -> B -> Atom V -> Producer -> IO (Atom V)
lengthOf env b open p = case pWhole p of
  Just w -> pure (wLen w)
  Nothing -> do
    add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
    let count r rb st _ = do
          v <- fresh env
          closeB rb (Fold (Total [add] st [Lit 1] (LitB True) [] r Nothing Nothing)) [v]
          pure (pure [Var v])
        sums r rb st o = do
          v <- fresh env
          w <- valOf o
          closeB rb (Fold (Total [add] st (vWords w) (oPresent o) [] r Nothing Nothing)) [v]
          pure (pure [Var v])
        perRow = Consumer [Lit 0] count (Just (perRow, rows)) Nothing
        rows = Consumer [Lit 0] sums Nothing Nothing
    ns <- runP env b open p (Consumer [Lit 0] count (Just (perRow, rows)) Nothing)
    case ns of
      [n] -> pure n
      _ -> bug "a count of more than one word"

key :: Node v -> Int
key = fromIntegral . nodeId

info :: Env -> Node Val -> IO NodeInfo
info env nd = maybe (bug "a node the survey didn't see") pure (IM.lookup (key nd) (sNodes (eSurvey env)))

valOf :: Opt -> IO Val'
valOf o = case oElem o of
  EVal v -> pure v
  EProd _ -> bug "a producer where a value is"

prodOf :: Opt -> IO Producer
prodOf o = case oElem o of
  EProd p -> pure p
  EVal _ -> bug "a value where a producer is"

-- | One word of a step's result: a constant, an argument passed through,
-- a captured number, or the plan applied (to the captured numbers, then
-- the arguments).
stepWord :: Env -> B -> NodeInfo -> Int -> [Atom V] -> Lam -> IO (Atom V)
stepWord env b ni skip args lam
  | Just c <- lamConstant lam = pure (Lit c)
  | Just j <- lamPassthrough lam, a : _ <- drop j args = pure a
  | Just (Left i) <- lamConstPart lam, a : _ <- drop i caps = pure a
  | otherwise = letB env b TWord (Apply lam (caps ++ args))
  where
    caps = capsOf ni skip lam

-- | A function of values: an atom for each word of its result.
planned :: Env -> Node Val -> Int -> Val -> B -> [Val'] -> IO (Val', Int)
planned env nd skip f0 b vs = do
  f <- normal f0
  (sh, lams) <- maybe refuse pure =<< lambdaTypedR (map vShape vs) f
  let args = concatMap vWords vs
  unless (length lams == shapeWidth (eraseV sh)) refuse
  ni <- info env nd
  ws <- forM lams \lam -> do
    let caps = capsOf ni skip lam
    case lamPassthrough lam of
      Just j | j < length args -> pure (args !! j)
      _ | Just c <- niBaked ni, Just _ <- lamConstPart lam -> pure (Lit c)
      _ | Just (Right c) <- lamConstPart lam -> pure (Lit c)
      _ | Just (Left i) <- lamConstPart lam, i < length caps -> pure (caps !! i)
      _
        | planBits (lamPlan lam) -> letB env b TBool (Apply lam (caps ++ args)) >>= \bit -> letB env b TWord (ToWord bit)
        | otherwise -> letB env b TWord (Apply lam (caps ++ args))
  pure (Val' ws sh, capturedCount f)

capsOf :: NodeInfo -> Int -> Lam -> [Atom V]
capsOf ni skip lam = [Var (pvar (niParams ni + skip + i)) | i <- [0 .. length (lamCaps lam) - 1]]

-- | A test of a value: a Boolean.
tested :: Env -> Node Val -> Val -> B -> Val' -> IO (Atom V)
tested env nd f0 b v =
  (normal f0 >>= lambdaTypedR [vShape v]) >>= \case
    Just (_, [lam]) -> case lamPassthrough lam of
      Just j -> letB env b TBool (Truthy (vWords v !! j))
      Nothing
        | planBits (lamPlan lam) -> do
            ni <- info env nd
            letB env b TBool (Apply lam (capsOf ni 0 lam ++ vWords v))
        | otherwise -> refuse
    _ -> refuse

-- | A function that combines an accumulator and an element, and what it
-- starts from: its plans, the starting value's words, the numbers it
-- captured, and the accumulator's shape.
combining :: Env -> Node Val -> Bool -> Val -> Val -> VShape -> IO ([Lam], [Atom V], [Atom V], VShape)
combining env nd same z f0 xv = do
  f <- normal f0
  Acc zsh zs zv <- maybe refuse pure (accOf f same xv z)
  when (same && eraseV xv /= zsh) refuse
  (rv, lams0) <- maybe refuse pure =<< lambdaTypedR [zv, if same then zv else xv] f
  lams <- mapM lamWord lams0
  unless (eraseV rv == zsh && length lams == length zs) refuse
  v0 <- maybe refuse pure (valueV z)
  ni <- info env nd
  let w0 = shapeWidth (eraseV v0)
  start <- maybe refuse pure (relayout v0 zv [Var (pvar (niParams ni + i)) | i <- [0 .. w0 - 1]])
  let caps = case lams of
        lam : _ -> capsOf ni w0 lam
        [] -> []
  pure (lams, start, caps, zv)

-- | A node as a loop.
loopOf :: Env -> Node Val -> IO Loop
loopOf env nd = case eScalar env nd of
  Just Nothing -> pure (0, \_ -> pure (Opt (LitB False) (EVal (Val' [Lit 0] (VWord Nothing)))))
  Just (Just v) -> case valueV v of
    Just sh -> do
      at <- niParams <$> info env nd
      pure (0, \_ -> pure (Opt (LitB True) (EVal (Val' [Var (pvar (at + i)) | i <- [0 .. shapeWidth (eraseV sh) - 1]] sh))))
    Nothing -> refuse
  Nothing -> do
    (d, top) <- node
    -- (a scalar is worked out once, in the program's block: what is made
    -- while a loop's body is being made comes before the loop)
    if d /= 0
      then pure (d, top)
      else
        pure
          ( 0,
            \_ ->
              IM.lookup (key nd) <$> readIORef (eScalars env) >>= \case
                Just o -> pure o
                Nothing -> do
                  o <- top (eTop env)
                  o <$ modifyIORef' (eScalars env) (IM.insert (key nd) o)
          )
  where
    someC = TT.maskTags TT.someTag
    -- a function of a node's values, slot by slot: once for a slot of a
    -- block (a node read twice in one loop is worked out once)
    slots x f = do
      (d, top) <- loopOf env x
      let once b o = case oElem o of
            EVal v -> do
              let k = (bId b, key nd, show (oPresent o : vWords v))
              Map.lookup k <$> readIORef (eSlots env) >>= \case
                Just r -> pure r
                Nothing -> do
                  r <- f b o
                  r <$ modifyIORef' (eSlots env) (Map.insert k r)
            EProd _ -> f b o
      pure (d, \b -> top b >>= under d once b)
    -- a function of a node's deepest producers
    -- A transduce: a running value, left to right over the present slots,
    -- that is the step's result (a Loop.Step: its tag, its state's slot,
    -- its value's slot), its function applied to the result's state; the
    -- segment cut where the result has no state (Last, Stop); the output the
    -- result's value (Emit, Last). (A Stop ends the segment before its slot,
    -- which a cut can't: a check abandons the run where one happens, for the
    -- generic path.)
    transduceP z f p = do
      xv <- probe env p >>= valOf
      (z0, sv, bv, rsh, lamsW, tags, ni) <- stepPlan z f xv
      let emitC = TT.loopStepEmitId
          skipC = TT.loopStepSkipId
          lastC = TT.loopStepLastId
          stopC = TT.loopStepStopId
          ws = shapeWidth (eraseV sv)
          wb = shapeWidth (eraseV bv)
          wr = 1 + ws + wb
          w0 = shapeWidth (eraseV z0)
      transduceRest z0 sv bv rsh lamsW tags ni emitC skipC lastC stopC ws wb wr w0 p
    -- the step's plans, its result's shape, its state's and its value's, and
    -- the tags it can give
    stepPlan z f xv = do
      z0 <- maybe refuse pure (valueV z)
      fn <- normal f
      let emitC = TT.loopStepEmitId
          skipC = TT.loopStepSkipId
          lastC = TT.loopStepLastId
          -- (a Step's slots, as the function gives it: its state's, if any
          -- constructor it gives has one, and its value's)
          slots = \case
            VSum r cs | r == TT.loopStepTypeNumber -> Just (cs, sumLayout r cs)
            _ -> Nothing
          stateOf rsh = case slots rsh of
            Just (cs, sv : _) | any ((`elem` [emitC, skipC]) . fst) cs -> Just sv
            _ -> Nothing
          -- (the state's shape: z's, joined with what the function gives as
          -- the next state, until it gives no more: a state that starts as
          -- one constructor of a sum and becomes another)
          settle n sh = do
            (rsh, lams0) <- maybe refuse pure =<< lambdaTypedR [sh, vShape xv] fn
            sv <- maybe refuse pure (stateOf rsh)
            sh' <- maybe refuse pure (joinV sh sv)
            if sh' == sh then pure (sh, rsh, lams0) else if n > (0 :: Int) then settle (n - 1) sh' else refuse
      (v0, rsh, lams0) <- settle 4 z0
      (cs, sv, bv) <- case slots rsh of
        Just (cs, [sv, bv]) | any ((`elem` [emitC, lastC]) . fst) cs -> pure (cs, sv, bv)
        _ -> refuse
      lamsW <- mapM lamWord lams0
      let ws = shapeWidth (eraseV sv)
          wb = shapeWidth (eraseV bv)
          wr = 1 + ws + wb
          tags = map fst cs
      unless (eraseV sv == eraseV v0 && length lamsW == wr) refuse
      ni <- info env nd
      pure (z0, sv, bv, rsh, lamsW, tags, ni)
    -- the step's result, from the scalar's slot: once, from z
    transduceScalar z f b o = do
      xv <- valOf o
      (z0, sv, bv, _, lamsW, tags, ni) <- stepPlan z f xv
      let ws = shapeWidth (eraseV sv)
          wb = shapeWidth (eraseV bv)
          w0 = shapeWidth (eraseV z0)
      zs <- maybe refuse pure (relayout z0 sv [Var (pvar (niParams ni + i)) | i <- [0 .. w0 - 1]])
      (tagLam, valLams) <- case lamsW of
        t : rest -> pure (t, drop ws rest)
        [] -> refuse
      let args = zs ++ vWords xv
          word = stepWord env b ni w0 args
      -- (the value's words; the tag only where the value may be absent)
      vw <- mapM word valLams
      present <-
        if all (`elem` [TT.loopStepEmitId, TT.loopStepLastId]) tags
          then pure (oPresent o)
          else do
            tw <- word tagLam
            e <- letB env b TBool (Eq tw (Lit TT.loopStepEmitId))
            l <- letB env b TBool (Eq tw (Lit TT.loopStepLastId))
            orB env b e l >>= andB env b (oPresent o)
      pure (Opt present (EVal (Val' (take wb vw) bv)))
    transduceRest z0 sv _bv rsh lamsW tags ni emitC skipC lastC stopC ws wb wr w0 p = do
      let bv = _bv
      let -- (the tags it can give: of a function that always has a next state,
          -- never a cut; of one that always has a value, no gaps and no Stop)
          cuts = any (`elem` [lastC, stopC]) tags
          always = all (`elem` [emitC, lastC]) tags
          -- (whether it reads its state: if not, a function of the slot alone)
          readsState = or [any (\i -> i >= nc && i < nc + ws) (lamReads lam) | lam <- lamsW, let nc = length (lamCaps lam)]
          capsFor lam = capsOf ni w0 lam
      -- (a function of the slot alone: its value's words, and its tag only
      -- where something reads it, a cut or a gap; no state words, which
      -- nothing reads)
      let stateless rb o = do
            xw <- vWords <$> valOf o
            (tagLam, valLams) <- case lamsW of
              t : rest -> pure (t, drop ws rest)
              [] -> refuse
            let word = stepWord env rb ni w0 (replicate ws (Lit 0) ++ xw)
            tw <- if cuts || not always then word tagLam else pure (Lit emitC)
            vw <- mapM word valLams
            pure (Opt (oPresent o) (EVal (Val' ([tw] ++ replicate ws (Lit 0) ++ vw) rsh)))
      base <-
        if readsState && tags == [emitC]
          then do
            -- (a function that only Emits: the running value is its state
            -- alone, no tag; each word of the value is the state's word of
            -- the same plan, where there is one, else a running word of its
            -- own)
            rest <- case lamsW of
              _ : r -> pure r
              [] -> refuse
            let stLams = take ws rest
                valLams = drop ws rest
                samePlan a b = piKey (lamInfo a) == piKey (lamInfo b) && piNums (lamInfo a) == piNums (lamInfo b)
                findState l = lookup True (zip (map (samePlan l) stLams) [0 :: Int ..])
                picks = [maybe (Right l) Left (findState l) | l <- valLams]
                extras = [l | Right l <- picks]
                ne = length extras
            lams <- forM (stLams ++ extras) \lam -> do
              let nc = length (lamCaps lam)
              lamReindex (\i -> if i < nc + ws then i else i + ne) lam
            zs <- maybe refuse pure (relayout z0 sv [Var (pvar (niParams ni + i)) | i <- [0 .. w0 - 1]])
            let caps = case lams of
                  lam : _ -> capsFor lam
                  [] -> []
                accShape = VTuple (replicate (ws + ne) (VWord Nothing))
                scanned = scanLeftP env (lams, zs ++ replicate ne (Lit 0), caps, accShape) False False 0 p
                -- the value's words, from the running value's
                value o = do
                  acc <- vWords <$> valOf o
                  let at j = case drop j acc of
                        a : _ -> pure a
                        [] -> refuse
                  vw <- forM (zip picks [0 :: Int ..]) \case
                    (Left j, _) -> at j
                    (Right _, k) -> at (ws + length [() | Right _ <- take k picks])
                  pure (Opt (oPresent o) (EVal (Val' ([Lit emitC] ++ replicate ws (Lit 0) ++ vw) rsh)))
            pure (pmap (\_ o -> value o) scanned)
        else if readsState
          then do
            -- (f's plans read its captured numbers, the state's words, then
            -- the slot's: in the running value, the state's words follow its
            -- tag)
            lams <- forM lamsW \lam -> do
              let nc = length (lamCaps lam)
              lamReindex (\i -> if i < nc then i else if i < nc + ws then i + 1 else i - ws + wr) lam
            zs <- maybe refuse pure (relayout z0 sv [Var (pvar (niParams ni + i)) | i <- [0 .. w0 - 1]])
            let start = [Lit skipC] ++ zs ++ replicate wb (Lit 0)
                caps = case lams of
                  lam : _ -> capsFor lam
                  [] -> []
            pure (scanLeftP env (lams, start, caps, rsh) False False 0 p)
          else
            -- each slot's result from the slot alone (once for a slot of a
            -- block, as a map's: a node read twice in one loop)
            pure $ flip pmap p \rb o -> do
              let atoms = case oElem o of
                    EVal v -> vWords v
                    EProd _ -> []
                  key' = (bId rb, key nd, show (oPresent o : atoms))
              Map.lookup key' <$> readIORef (eSlots env) >>= \case
                Just r -> pure r
                Nothing -> do
                  r <- stateless rb o
                  r <$ modifyIORef' (eSlots env) (Map.insert key' r)
      let wordsAt o = vWords <$> valOf o
          isTag rb w c = letB env rb TBool (Eq (head w) (Lit c))
          ended rb o = do
            w <- wordsAt o
            l <- isTag rb w lastC
            e <- isTag rb w stopC >>= orB env rb l
            andB env rb (oPresent o) e
          out rb o = do
            w <- wordsAt o
            present <-
              if always
                then pure (oPresent o)
                else do
                  e <- isTag rb w emitC
                  has <- isTag rb w lastC >>= orB env rb e
                  when (stopC `elem` tags) do
                    stop <- isTag rb w stopC
                    ok <- notB env rb stop
                    emit rb (Check (oPresent o) ok) []
                  andB env rb (oPresent o) has
            pure (Opt present (EVal (Val' (take wb (drop (1 + ws) w)) bv)))
      pure (pmap out (if cuts then cutP env ended base else base))
    segments x f = do
      (d, top) <- loopOf env x
      when (d < 1) (bug "a loop of no level")
      pure (d, \b -> top b >>= under (d - 1) (\b' o -> prodOf o >>= f b' >>= \p -> pure o {oElem = EProd p}) b)
    zipped how x y f = do
      (dx, tx) <- loopOf env x
      (dy, ty) <- loopOf env y
      when (dx /= dy) (bug "two loops of different depths combined")
      -- (two root loops: where their producer's stepped form is the better
      -- one, it is the only one. A root's producer stepped is like any
      -- other a takeThrough makes; one level down, where rows are taken as
      -- one run each, the whole form stays)
      let stepped o = case oElem o of
            EProd p | dx == 1, isJust (pSplit p) -> o {oElem = EProd p {pWhole = Nothing, pNest = Nothing, pSplit = Nothing}}
            _ -> o
      pure (dx, \b -> do ox <- tx b; oy <- ty b; stepped <$> zipUnder env how dx f b ox oy)
    -- a segment's total, in its parent's slot
    total same mk z f x = do
      (d, top) <- loopOf env x
      when (d < 1) (bug "a total of a scalar")
      pure
        ( d - 1,
          \b ->
            top b
              >>= under
                (d - 1)
                ( \b' o -> do
                    p0 <- prodOf o
                    xv <- probe env p0 >>= valOf
                    (lams, start, caps, zv) <- combining env nd same z f (vShape xv)
                    let apply rb as = forM lams \lam -> case lamPassthrough lam of
                          Just k | k < length as -> pure (as !! k)
                          _ -> letB env rb TWord (Apply lam (caps ++ as))
                        -- the segment's total, of the producer p where open says it has one
                        wsOf p open = do
                          let whole = isJust (pWhole p)
                          if not same || whole
                            then
                              -- a fold, left to right; or a reduce of one loop, which is
                              -- in reduce's own order
                              runP env b' open p $ (\body -> Consumer start body Nothing Nothing) \r rb st slot -> do
                                when (same && r /= 0) (bug "a reduce carried")
                                v <- valOf slot
                                vs <- mapM (const (fresh env)) lams
                                closeB rb ((if same then mk else Fold) (Total lams st (vWords v) (oPresent slot) caps r Nothing Nothing)) vs
                                pure (pure (map Var vs))
                            else do
                                -- A reduce of more than one run: the runs' totals from
                                -- the starting value (the function's identity, which a
                                -- reduce promises), a gap as the starting value. (Any
                                -- order and grouping is reduce's.)
                                let ids = start
                                    -- the slots, a gap as the starting value
                                    filled rb slot = valOf slot >>= \v -> forM (zip (vWords v) start) \(x, z0) -> sel env rb TWord (oPresent slot) x z0
                                    totalOf mk' st xs present r rb = do
                                      vs <- mapM (const (fresh env)) lams
                                      closeB rb (mk' (Total lams st xs present caps r Nothing Nothing)) vs
                                      pure (pure (map Var vs))
                                    -- (of rows joined: each row reduced from the
                                    -- identity, and the rows' totals folded; a row
                                    -- that is itself rows joined, the same way. A
                                    -- reduce is only ever of one run.)
                                    perRow = Consumer ids (\r rb st slot -> when (r /= 0) (bug "a reduce carried") >> filled rb slot >>= \xs -> totalOf Reduce st xs (LitB True) r rb) (Just (perRow, rows)) Nothing
                                    rows = Consumer ids (\r rb st slot -> valOf slot >>= \v -> totalOf Fold st (vWords v) (oPresent slot) r rb) Nothing Nothing
                                runP env b' open p $ Consumer ids (\r rb st slot -> filled rb slot >>= \xs -> totalOf Fold st xs (LitB True) r rb) (Just (perRow, rows)) Nothing
                    -- (A segment of an alignWith of two of different lengths: two
                    -- runs, as a run where both have slots and one where only the
                    -- longer does, each read with no check at each slot.)
                    let closeWith mk' st xs present r rb = do
                          vs <- mapM (const (fresh env)) lams
                          closeB rb (mk' (Total lams st xs present caps r Nothing Nothing)) vs
                          pure (pure (map Var vs))
                        oneRun w = p0 {pWhole = Just w, pNest = Nothing, pNext = noStep, pInit = [], pOrigin = Nothing, pSplit = Nothing}
                        overRun st w body = runP env b' (oPresent o) (oneRun w) (Consumer st body Nothing Nothing)
                    ws <- case pSplit p0 of
                      -- A reduce: each run's total from the starting value (an
                      -- identity, which a reduce promises), a gap as the starting
                      -- value, then the first run's total with the second's. (A
                      -- foldLeft's function isn't associative: it can't start the
                      -- second run from anything but the first's total.)
                      Just (w1, w2) | same -> do
                        let body r rb st slot = do
                              xs <- valOf slot >>= \v -> forM (zip (vWords v) start) \(x, z0) -> sel env rb TWord (oPresent slot) x z0
                              closeWith Reduce st xs (LitB True) r rb
                        t1 <- overRun start w1 body
                        t2 <- overRun start w2 body
                        apply b' (t1 ++ t2)
                      -- A foldLeft: a row long enough to repay a stepped row's cost
                      -- is stepped, a shorter one is one run with each side checked
                      -- at every slot, picked row by row. (A root loop has one
                      -- segment: stepped.)
                      Just _
                        | Just w <- pWhole p0,
                          d > 1 -> do
                            long <- letB env b' TBool (Lt (Lit (steppedRowMin - 1)) (wLen w))
                            short <- notB env b' long
                            gl <- andB env b' (oPresent o) long
                            gs <- andB env b' (oPresent o) short
                            wl <- wsOf (steppedIfBetter p0) gl
                            wt <- wsOf p0 {pSplit = Nothing} gs
                            forM (zip wl wt) \(x, y) -> sel env b' TWord long x y
                      _ -> wsOf (steppedIfBetter p0) (oPresent o)
                    pure (Opt (oPresent o) (EVal (Val' ws zv)))
                )
                b
        )
    node = case nodeOp nd of
      Scalar _ -> bug "a scalar the run wasn't given"
      Naturals -> pure (1, \_ -> pure (Opt (LitB True) (EProd (natsP env))))
      Expand x -> do
        (d, top) <- loopOf env x
        pure (d + 1, \b -> top b >>= under d (\_ o -> valOf o >>= \v -> case vWords v of [n] -> pure o {oElem = EProd (rangeP env (Just [key nd]) n)}; _ -> refuse) b)
      G.Index x -> segments x (\_ p -> pure (indexP env p))
      -- (a search reads its array wherever the value is, and cannot fail)
      G.Search _ x -> slots x \b o -> do
        v <- valOf o
        q <- case vWords v of
          [w] -> pure w
          _ -> refuse
        a <- avar . niArray <$> info env nd
        w <- letB env b TWord (Search a q)
        pure o {oElem = EVal (Val' [w] nat)}
      Read arr x -> slots x \b o -> do
        v <- valOf o
        i <- case vWords v of
          [w] -> pure w
          _ -> refuse
        k <- P.kind arr
        a <- avar . niArray <$> info env nd
        n <- letB env b TWord (Size a)
        ok <- letB env b TBool (Lt i n)
        emit b (Check (oPresent o) ok) []
        w <- letB env b TWord (Load a i)
        pure o {oElem = EVal (Val' [w] (VWord (Just (kindTy k))))}
      -- (each word of an element from its column: the first is the
      -- node's array, the others after it. The columns are of one length,
      -- but each is checked, as a read's array is, so that each read can
      -- be rewritten as a read's is)
      ReadBoxed _ x -> slots x \b o -> do
        v <- valOf o
        i <- case vWords v of
          [w] -> pure w
          _ -> refuse
        sh <- maybe refuse pure (IM.lookup (key nd) (sShapes (eSurvey env)))
        a0 <- niArray <$> info env nd
        ws <- forM [0 .. shapeWidth (eraseV sh) - 1] \j -> do
          let a = avar (a0 + j)
          n <- letB env b TWord (Size a)
          ok <- letB env b TBool (Lt i n)
          emit b (Check (oPresent o) ok) []
          letB env b TWord (Load a i)
        pure o {oElem = EVal (Val' ws sh)}
      Map f x -> slots x \b o -> valOf o >>= \v -> (\(r, _) -> o {oElem = EVal r}) <$> planned env nd 0 f b [v]
      Filter f x -> slots x \b o -> do
        keep <- valOf o >>= tested env nd f b
        (\p -> o {oPresent = p}) <$> andB env b (oPresent o) keep
      Somes x -> slots x \b o -> do
        v <- valOf o
        case (vShape v, vWords v) of
          (VSum ty cs, tag : fields)
            | ty == TT.typeTag TT.someTag,
              Just [fv] <- lookup someC cs,
              f0 : _ <- sumLayout ty cs -> do
                unless (eraseV f0 == eraseV fv) refuse
                isSome <- letB env b TBool (Eq tag (Lit someC))
                p <- andB env b (oPresent o) isSome
                pure (Opt p (EVal (Val' (take (shapeWidth (eraseV fv)) fields) fv)))
          _ -> refuse
      ZipExact f x y -> zipped Exact x y \b ox oy -> do
        vx <- valOf ox
        vy <- valOf oy
        (r, _) <- planned env nd 0 f b [vx, vy]
        (\p -> Opt p (EVal r)) <$> andB env b (oPresent ox) (oPresent oy)
      ZipWith f x y -> zipped Shorter x y \b ox oy -> do
        vx <- valOf ox
        vy <- valOf oy
        (r, _) <- planned env nd 0 f b [vx, vy]
        (\p -> Opt p (EVal r)) <$> andB env b (oPresent ox) (oPresent oy)
      Concat x y -> do
        (dx, tx) <- loopOf env x
        (dy, ty) <- loopOf env y
        when (dx /= dy || dx < 1) (bug "Loop.append of loops of different depths, or of a scalar")
        pure (dx, \b -> do ox <- tx b; oy <- ty b; appendUnder env dx b ox oy)
      AlignWith fl fr fb x y -> zipped Longer x y \b ox oy -> do
        vx <- valOf ox
        vy <- valOf oy
        (l, nl) <- planned env nd 0 fl b [vx]
        (r, nr) <- planned env nd nl fr b [vy]
        (both, _) <- planned env nd (nl + nr) fb b [vx, vy]
        unless (eraseV (vShape l) == eraseV (vShape r) && eraseV (vShape l) == eraseV (vShape both)) refuse
        sh <- maybe refuse pure (joinV (vShape l) (vShape r) >>= joinV (vShape both))
        ws <- forM (zip3 (vWords l) (vWords r) (vWords both)) \(u, v, w) -> do
          inner <- sel env b TWord (oPresent oy) w u
          sel env b TWord (oPresent ox) inner v
        (\p -> Opt p (EVal (Val' ws sh))) <$> orB env b (oPresent ox) (oPresent oy)
      TakeThrough f x -> segments x \_ p -> pure (cutP env (\rb o -> do v <- valOf o; t <- tested env nd f rb v; andB env rb (oPresent o) t) p)
      Transduce z f x -> do
        (d, _) <- loopOf env x
        if d == 0
          then slots x \b o -> transduceScalar z f b o
          else segments x \_ p -> transduceP z f p
      -- rows of the lengths' values: row r of xs's slots from the lengths
      -- before it (a running sum of them), as far as xs has slots (gaps
      -- past its end); a gap in the lengths is a parent gap, and adds
      -- nothing. Of an xs whose slots are functions of their number: read at
      -- the row's place. (Otherwise: the generic path.)
      Unflatten ls xs -> do
        (dl, tl) <- loopOf env ls
        (dx, tx) <- loopOf env xs
        when (dl /= dx || dl < 1) (bug "an unflatten of loops of different depths")
        let rowsOf rb oa ob = do
              pl <- prodOf oa
              px <- prodOf ob
              wx <- maybe refuse pure (pWhole px)
              unless (wPure wx && (isJust (pWhole pl) || isJust (pNest pl))) refuse
              xlen <- sel env rb TWord (oPresent ob) (wLen wx) (Lit 0)
              add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
              let row r rb' o = do
                    v <- valOf o
                    n0 <- case vWords v of
                      [w] -> pure w
                      _ -> refuse
                    n <- sel env rb' TWord (oPresent o) n0 (Lit 0)
                    run <- fresh env
                    emit rb' (Scan (Total [add] [Lit 0] [n] (LitB True) [] r Nothing Nothing)) [run]
                    off <- dropW env rb' (Var run) n
                    let body gate rb2 i = do
                          j <- addW env rb2 off i
                          inb <- ltW env rb2 j xlen
                          g <- andB env rb2 gate inb
                          wBody wx g rb2 j
                    pure o {oElem = EProd (Producer True True [(TWord, Lit 0)] (positional env (Whole n body True)) (Just (Whole n body True)) Nothing Nothing Nothing)}
              pure (Opt (oPresent oa) (EProd (smapAt 0 row pl)))
        pure (dl + 1, \b -> do ol <- tl b; ox <- tx b; zipUnder env Longer (dl - 1) rowsOf b ol ox)
      G.ScanLeft z f x -> segments x \_ p -> do
        xv <- probe env p >>= valOf
        parts <- combining env nd False z f (vShape xv)
        pure (scanLeftP env parts False False 0 p)
      G.Scan z f x -> segments x \_ p -> do
        xv <- probe env p >>= valOf
        parts <- combining env nd True z f (vShape xv)
        pure (scanLeftP env parts True False 0 p)
      Broadcast p c -> do
        (dp, tp) <- loopOf env p
        (dc, tc) <- loopOf env c
        when (dc /= dp + 1) (bug "a broadcast across more than a level")
        pure
          ( dc,
            \b -> do
              op <- tp b
              oc <- tc b
              zipUnder env Shorter dp (\_ x y -> do q <- prodOf y; let pr = oPresent y in pure (Opt pr (EProd (pmap (\rb o -> (\g -> Opt g (oElem x)) <$> andB env rb (oPresent o) (oPresent x)) q)))) b op oc
          )
      -- (the first is a scalar as written; inside a flatMap's function it
      -- is a loop as deep as the flatMap's, whose slots are spread over
      -- the levels below them)
      Spread s t -> do
        (ds, ts) <- loopOf env s
        (dt, tt) <- loopOf env t
        when (dt < ds) (bug "a spread over a shallower loop")
        let over x b' o = (\g -> Opt g (oElem x)) <$> andB env b' (oPresent o) (oPresent x)
        pure (dt, \b -> do os <- ts b; ot <- tt b; zipUnder env Shorter ds (\b' x y -> under (dt - ds) (over x) b' y) b os ot)
      Under c l -> do
        (dc, tc) <- loopOf env c
        (dl, tl) <- loopOf env l
        pure (dc + dl, \b -> tl b >>= under dl (\b' o -> tc b' >>= \x -> (\g -> Opt g (oElem x)) <$> andB env b' (oPresent o) (oPresent x)) b)
      Flatten x -> do
        (d, top) <- loopOf env x
        when (d < 2) (bug "a flatten of fewer than two levels")
        pure (d - 1, \b -> top b >>= under (d - 2) (\_ o -> prodOf o >>= joinP env >>= \p -> pure o {oElem = EProd p}) b)
      Parents x -> do
        (d, top) <- loopOf env x
        when (d < 1) (bug "the parents of a scalar")
        pure (d - 1, \b -> top b >>= under (d - 1) (\_ o -> pure o {oElem = EVal (Val' [] (VTuple []))}) b)
      G.Reduce z f x -> total True Reduce z f x
      G.FoldLeft z f x -> total False Fold z f x
      -- (associative: left to right is one of its groupings)
      G.Fold z f x -> total False Fold z f x
      _ -> refuse

kindTy :: Kind -> WTy
kindTy = \case
  Floats -> WFloat
  Ints -> WInt
  Nats -> WNat
  Bits -> WBool

-- | The program that computes the given results, or a refusal
-- ('Unison.Runtime.Loop.IR.Values.Refused') of a graph this doesn't cover.
lowerProducers :: Bool -> Survey -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Lowered
lowerProducers aligned sv scalarOf sinks = do
  topB <- newB
  env <- Env aligned sv known <$> newIORef 1 <*> newIORef [] <*> pure topB <*> newIORef IM.empty <*> newIORef Map.empty
  results <- newIORef []
  stores <- newIORef []
  let buffer k = do
        v <- fresh env
        v <$ modifyIORef' (eInputs env) (++ [(v, InBuffer k)])
      -- every slot of the deepest level, appended to a buffer
      appended x one = do
        (d, top) <- loopOf env x
        when (d < 1) (bug "a result of the scalar's space")
        o <- top topB
        first <- deepest d o
        when (one && length (vWords first) /= 1) refuse
        buf <- buffer (length (vWords first))
        each d topB o \rb slot -> do
          v <- valOf slot
          emit rb (Emit (Append buf) (vWords v) (oPresent slot)) []
        pure (OutAppend buf (vShape first))
      deepest :: Int -> Opt -> IO Val'
      deepest 0 o = valOf o
      deepest d o = prodOf o >>= probe env >>= deepest (d - 1)
      each :: Int -> B -> Opt -> (B -> Opt -> IO ()) -> IO ()
      each 0 b o k = k b o
      each d b o k = do
        p <- prodOf o
        _ <- runP env b (oPresent o) p (Consumer [] (\_ rb _ slot -> each (d - 1) rb slot k >> pure (pure [])) Nothing Nothing)
        pure ()
  outs' <- forM sinks \sk -> case nodeOp sk of
    Collect _ x -> appended x True
    CollectBoxed x -> appended x False
    Partition _ _ x -> appended x False
    -- each slot at its place, present or not: the array's element where
    -- it is a value
    Write _ _ x -> do
      (d, top) <- loopOf env x
      when (d < 1) (bug "a result of the scalar's space")
      o <- top topB
      first <- deepest d o
      unless (length (vWords first) == 1) refuse
      buf <- buffer 1
      ni <- info env sk
      modifyIORef' stores (++ [(buf, Var (pvar (niParams ni)), avar (niArray ni))])
      each d topB o \rb slot -> do
        v <- valOf slot
        emit rb (Emit (Store buf) (vWords v) (oPresent slot)) []
      pure (OutStore buf (vShape first))
    -- the pairs of an index and a value, in order: applied after the run
    Scatter _ _ i x -> do
      (di, ti) <- loopOf env i
      (dx, tx) <- loopOf env x
      when (di /= dx || di < 1) (bug "a scatter of loops of different depths")
      oi <- ti topB
      ox <- tx topB
      o <-
        zipUnder
          env
          Shorter
          di
          ( \b oa ob -> do
              va <- valOf oa
              vb <- valOf ob
              pr <- andB env b (oPresent oa) (oPresent ob)
              pure (Opt pr (EVal (Val' (vWords va ++ vWords vb) (vShape vb))))
          )
          topB
          oi
          ox
      first <- deepest di o
      -- (an index of one word, then the value's words, however many)
      let nx = length (vWords first) - 1
      unless (nx >= 1) refuse
      buf <- buffer (1 + nx)
      each di topB o \rb slot -> do
        v <- valOf slot
        emit rb (Emit (Append buf) (vWords v) (oPresent slot)) []
      pure (OutAppend buf (vShape first))
    _ -> do
      (d, top) <- loopOf env sk
      when (d /= 0) (bug "a result that isn't a scalar")
      o <- top topB
      v <- valOf o
      at <- length <$> readIORef results
      present <- case oPresent o of
        LitB p -> pure (Lit (if p then 1 else 0))
        p -> letB env topB TWord (ToWord p)
      modifyIORef' results (++ vWords v ++ [present])
      pure (OutValue (vShape v) at (length (vWords v)))
  rs <- readIORef results
  ss <- statements topB
  let blk = foldr (\(s, vs) r -> Then' s vs r) (End' (Results rs)) ss
  bufs <- readIORef (eInputs env)
  kinds <- mapM (\a -> InArray <$> P.kind a <*> P.width a) (sArrays sv)
  let ps = map pvar [0 .. nParams sv - 1]
      as = map avar [0 .. length kinds - 1]
      ins = [(p, InWord) | p <- ps] ++ zip as kinds ++ bufs
  sts <- readIORef stores
  pure (Lowered (Program ins blk) ps as outs' sts)
  where
    -- (the sinks themselves are what is being computed)
    known nd
      | any ((== key nd) . key) sinks = Nothing
      | otherwise = scalarOf nd

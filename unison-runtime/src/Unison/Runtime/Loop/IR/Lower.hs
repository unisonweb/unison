-- | Lowering: from a graph of loops to the one IR
-- ("Unison.Runtime.Loop.IR").
--
-- Each node of the graph is visited once for each block it is needed in,
-- and what is recorded for it is only where its value is: the atoms of
-- its words, the Boolean atom that says whether a slot holds a value, and
-- its typed shape. A node's rule appends statements to its block and
-- never asks how its inputs were made, so a rule can't work for some
-- combinations of operations and fail for others.
--
-- = The example of "Unison.Runtime.Loop.IR", step by step
--
-- 1. @Loop.range n@ is @expand (scalar n)@. @scalar n@ records: in the
--    program's block, the word @n@, present. @expand@ appends a 'Nested'
--    of length @n@ there, with a new block for its body, and appends
--    @i = index@ to the body. It records: in the body, the word @i@,
--    present.
-- 2. @Loop.read xs@ appends the size, the comparison, the 'Check' and the
--    load. It records the word @x@, present.
-- 3. @Loop.filter@ appends its function applied to @x@, a Boolean @keep@.
--    Its words are its input's; its presence is @keep@. No slot is
--    removed.
-- 4. @Loop.map@ appends @y = x * 2@ and records the word @y@, with its
--    input's presence.
-- 5. @Loop.reduce@ adds a 'Reduce' to the ending of the block it reads
--    and records its result in the enclosing block.
-- 6. The run makes that a result of the program.
--
-- = Spaces
--
-- Two nodes combined slot by slot must be in one block. Several expands
-- that a @broadcast@ makes one space are merged into one 'Nested', under
-- a 'Check' that their lengths are equal ('unify'). A @zipWith@,
-- @alignWith@ or @zipExactWith@ of two spaces makes a third ('derive'):
-- one 'Nested' whose length is the shorter of the two lengths, the
-- longer, or theirs with no segment where they differ, each a 'Select'
-- or a comparison in the enclosing block, and whose body computes both
-- sides' nodes again. Nothing is checked. For @alignWith@ a slot past
-- the shorter side's end must not be read, so there what makes a slot of
-- a side is present only before that side's end ('maskOf'); that costs
-- reads their runs, so the program with masks is the second try
-- ('lower' with its first argument set), after one that assumes one
-- space under a 'Check'.
--
-- = Rounds
--
-- A block is built as a list of statements, each with a /round/: the
-- statements of round r, then the loops of round r (each a 'Nested'
-- statement over a child space), whose totals the statements of round
-- r + 1 can read. A loop that needs a total of its own space (a segment's
-- mean, subtracted from its elements) is a second loop over the same
-- space, in a later round, which computes what it needs again.
--
-- = Refusing
--
-- Lowering is the one place that refuses a graph
-- ('Unison.Runtime.Loop.IR.Values.refuse'): where a function can't be
-- planned ("Unison.Runtime.PrimitiveArray.Lambda"), where a node's
-- values are not made of words (text, lists, functions), and where a
-- space's lengths depend on a total over that space. The whole run then
-- takes the generic path. @UNISON_LOOP_TRACE=1@ prints what refused.
module Unison.Runtime.Loop.IR.Lower
  ( Lowered (..),
    SinkOut (..),
    lower,
    -- * for "Unison.Runtime.Loop.IR.Producer"
    pvar,
    avar,
    relayout,
  )
where

import Control.Monad (filterM, foldM, forM, forM_, unless, when)
import Data.Functor ((<&>))
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Word (Word64)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.Loop.Graph hiding (Op (Fold, Index, Reduce, Scan, ScanLeft, Search))
import Unison.Runtime.Loop.Graph qualified as G
import Unison.Runtime.Loop.IR
import Unison.Runtime.Loop.IR.Survey (NodeInfo (..), Survey (..), nParams)
import Unison.Runtime.Loop.IR.Values (Acc (..), accOf, refuse, valueV)
import Unison.Runtime.PrimitiveArray (Kind (..))
import Unison.Runtime.PrimitiveArray qualified as P
import Unison.Runtime.PrimitiveArray.Lambda
  ( Lam (..),
    VShape (..),
    WTy (..),
    capturedCount,
    eraseV,
    joinV,
    lamArgument,
    lamConstPart,
    lamNatAdd,
    lamNatDrop,
    lamOrderless,
    lamPassthrough,
    lamWord,
    lambdaTypedR,
    normal,
    planBits,
    shapeWidth,
    sumLayout,
  )
import Unison.Runtime.Stack (Val)
import Unison.Runtime.TypeTags qualified as TT
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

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

-- | What is recorded for a node in a block.
data L = L
  { lWords :: [Atom V],
    lPresent :: Atom V,
    lShape :: VShape,
    -- | the round of its block that its value is ready in
    lRound :: Int
  }

-- | A block being built.
data BlockB = BlockB
  { bId :: Int,
    bParent :: Maybe BlockB,
    -- | its space (0: the program's own block)
    bSpace :: Int,
    -- | the round of its parent that its loop is in
    bRound :: Int,
    -- | its loop's length and whether a slot has a segment, atoms of its
    -- parent
    bLen :: Atom V,
    bOpen :: Atom V,
    -- | its statements but the loops, last first, each with its round and
    -- what it defines
    bItems :: IORef [(Int, Stmt V Block, [V])],
    -- | its loops: each child block, by space and round
    bKids :: IORef [BlockB],
    -- | its closes, last first, each with what it defines in the parent
    bCloses :: IORef [(Close V, [V])],
    -- | for its space and each space it is combined from ('derive'): that
    -- space's own length and whether it has a segment, atoms of the parent
    bSides :: IM.IntMap (Atom V, Atom V),
    -- | for a space it is combined from: whether a slot is one of that
    -- space's ('maskOf'), once worked out
    bMasks :: IORef (IM.IntMap (Atom V)),
    -- | for the block of a flattened loop's deepest level: each slot's
    -- number in the flattened segment, once worked out ('positionIn')
    bPosition :: IORef (IM.IntMap (Atom V))
  }

-- | How two spaces of one depth are combined where two segments under
-- one parent slot have different lengths (Loop/README.md, Combining two
-- loops): the shorter (zipWith), the longer (alignWith), or
-- neither, leaving a parent gap (zipExactWith).
data How = Shorter | Longer | Exact
  deriving (Eq, Ord, Show)

data Env = Env
  { eScalar :: Node Val -> Maybe (Maybe Val),
    -- | whether the two loops of an @alignWith@ may be of different
    -- shapes ('lower')
    eAligned :: Bool,
    eSurvey :: Survey,
    -- | each node's space, as first given (see 'find')
    eSpace :: IORef (IM.IntMap Int),
    -- | spaces made one: a space's representative
    eLink :: IORef (IM.IntMap Int),
    -- | every space but the scalar's: its parent, what makes its
    -- segments, and the space whose loop its nodes are in if that isn't
    -- its own ('Space')
    eSpaces :: IORef (IM.IntMap Space),
    -- | the space there is for two spaces combined some way ('derive'),
    -- and for a space's levels joined ('Flatten')
    eDerivedOf :: IORef (Map.Map (How, Int, Int) Int),
    eFlatOf :: IORef (Map.Map (Int, Int) Int),
    -- | for such a space's loop in a block (by the block's number): where
    -- each of its segments starts in the flattened segment
    eStarts :: IORef (Map.Map (Int, Int) (Atom V)),
    -- | for the block of a pieces' loop, by its number: its cursors
    eCursors :: IORef (IM.IntMap Cursors),
    -- | for a pieces' loop about to be made in a block (the block's
    -- number and the loop's space): each side's length and whether it has
    -- a segment, values of that block
    eOuter :: IORef (Map.Map (Int, Int) [(Atom V, Atom V)]),
    -- | In a loop over pieces' block, a node of a side's rows is at the
    -- row that side is at. Two sides can have rows of one space (two
    -- loops flattened from one loop's rows), so what is lowered there is
    -- lowered for a side: the one being lowered for ('lowerIn'), and, for
    -- a loop in that block (a row's reduction), the side it was made for.
    -- | the copy there is of a space under a loop's space ('copyUnder'),
    -- by the space, the loop's space and the loop
    eCopies :: IORef (Map.Map (Int, Int, Int) Int),
    -- | the spaces that some @takeThrough@ is along
    -- | for a loop over pieces' block made under another loop's slots (by
    -- its number): how many enclosing loops what it carries is carried
    -- over. Its cursors over the sides that aren't of those slots, and
    -- its place, go on from one of the slots to the next.
    ePersist :: IORef (IM.IntMap Int),
    -- | for a loop over pieces (by its enclosing block's number and its
    -- space), and for its block (by the block's number): for each side,
    -- the length and whether there is a segment of each loop the side's
    -- row is combined from (a side that is loops combined as far as the
    -- longer: a slot is one of each only below its length)
    eOuterParts :: IORef (Map.Map (Int, Int) [[(Int, (Atom V, Atom V))]]),
    eParts :: IORef (IM.IntMap [[(Int, (Atom V, Atom V))]]),
    eCuts :: IORef [Node Val],
    -- | the @alignWith@s: a loop of one ends where the last of its loops
    -- does
    eLongs :: IORef [Node Val],
    -- | for a loop over pieces' block and a side whose rows end where
    -- @takeThrough@s of their own do (by their numbers): whether the row
    -- ended at the piece before, carried from slot to slot; the
    -- @takeThrough@s; and whether the row goes on past the first of them
    -- (it is as far as the longer of two loops)
    eEnded :: IORef (Map.Map (Int, Int) (V, [Node Val], Bool)),
    -- | for the block of a piece's slots and such a @takeThrough@: the
    -- slots up to its first pass, whether a slot passes, and their round
    eCutAt :: IORef (Map.Map (Int, Int) (Atom V, Atom V, Int)),
    -- | for a loop over pieces' block with such a side: how many slots
    -- the piece ran (the loop over its slots leaves where a row ends)
    eRan :: IORef (IM.IntMap V),
    eSide :: IORef (Maybe Int),
    eKidSide :: IORef (IM.IntMap Int),
    eFresh :: IORef Word64,
    eBlockIds :: IORef Int,
    eMemo :: IORef (Map.Map (Int, Int) L),
    -- | the nodes being lowered, each with its block
    eLowering :: IORef (Set.Set (Int, Int)),
    -- | for a @takeThrough@ lowered in a block: whether a slot is before
    -- its loop's end ('aliveIn')
    eAlive :: IORef (Map.Map (Int, Int) (Atom V)),
    eInputs :: IORef [(V, InputTy)],
    eTop :: BlockB
  }

-- | A space: the slots its segments are under (its parent's), what makes
-- its segments, and, where its nodes are lowered in another space's loop
-- (levels joined, or a loop combined with a flattened one), that space.
data Space = Space
  { spParent :: Int,
    spShape :: Shape,
    spPhys :: Maybe Int
  }

-- | What makes a space's segments. Every question about a space ("what is
-- its loop as long as", "is this other space's node one of its slots") is
-- a case on this.
data Shape
  = -- | a loop of its own: its expands, or @Loop.nats@ (several, once a
    -- 'Check' has said they are one space: 'unify')
    Own [Node Val]
  | -- | a segment of no last slot under every slot of its parent: what a
    -- loop's space is combined with, as far as the shorter, to put it
    -- under another parent (a @broadcast@ whose first loop isn't over
    -- the second's parent space)
    Wide
  | -- | another space's loop, under another parent (a loop from outside a
    -- function given to @flatMap@, under the function's loop): with a
    -- segment only where the loop has a slot, for its outermost level
    Copy Int (Maybe (Node Val))
  | -- | two spaces combined slot by slot ('derive'). Where one of them is
    -- flattened, its nodes are in the loop 'spPhys' says: a 'Clamp', or a
    -- 'PieceSlots'
    Zip How Int Int
  | -- | the two deepest levels of a space joined ('Flatten'): the space,
    -- whose nodes' loop its own nodes are in ('spPhys')
    Flat Int
  | -- | a flattened loop's deepest level, cut short by a loop it is
    -- combined with: the level, and the other loop's space. Its loop has,
    -- of each segment, the slots whose numbers in the flattened segment
    -- are below the other's length.
    Clamp Int Int
  | -- | a loop over pieces ('pieced'): how its sides are combined, and
    -- the sides
    Pieces Tree [Side]
  | -- | the slots of a piece, of that loop over pieces
    PieceSlots Int

-- | One of the loops that a loop over pieces combines: a cursor. A loop
-- that isn't flattened is one row: its space. A flattened loop: the spaces
-- of its row levels, from the outermost (two or more for a loop flattened
-- more than once), and the space of a row's slots.
data Side = Side
  { sdRows :: [Int],
    sdInner :: Int
  }

-- | How a loop over pieces' sides are combined: a side (by its place among
-- them), or spaces combined some way, each with its own tree (a @zipWith@
-- of an @alignWith@ and a third loop).
data Tree = TLeaf Int | TNode How [(Int, Tree)]

-- | Whether some of the sides are combined as far as the longer.
hasLonger :: Tree -> Bool
hasLonger = \case
  TLeaf _ -> False
  TNode how kids -> how == Longer || any (hasLonger . snd) kids

-- | A pieces' loop's state in its block. A side's cursor is the row it is
-- at, at each of its row levels, and its place in that row; a piece is the
-- slots in which no side changes row.
data Cursors = Cursors
  { cTree :: Tree,
    cSides :: [Side],
    -- | each side's outermost level's length (its rows; of a side of one
    -- row, the row's) and whether it has a segment: values of the
    -- enclosing block
    cOuter :: [(Atom V, Atom V)],
    -- | for each side, for each of its row levels (a side of one row: the
    -- one): the row it is at, and whether the slot is the first at that
    -- row (carried from slot to slot); whether the row is one of that
    -- level's own (below its length, with a segment); and whether it and
    -- every level above it is
    cRow, cFresh, cOwn, cWithin :: [[Atom V]],
    -- | each side's place in its row, and the place in the whole segment
    -- (carried)
    cPlace :: [Atom V],
    cPos :: Atom V,
    -- | the round the levels' own rows are known in
    cRound :: Int,
    -- | once the pieces are worked out ('pieceOf'): each side's row's
    -- length, whether the side has slots in the piece, whether the piece
    -- is the first of the side's row; the piece's length; the round
    cTail :: Maybe ([Atom V], [Atom V], [Atom V], Atom V, Int)
  }

-- | With UNISON_LOOP_PIECES=only, a flattened loop combined with another
-- is always a loop over pieces: the general way, where a faster one
-- would do (for testing the general way on everything).
piecesOnly :: Bool
piecesOnly = unsafePerformIO ((== Just "only") <$> lookupEnv "UNISON_LOOP_PIECES")
{-# NOINLINE piecesOnly #-}

key :: Node v -> Int
key = fromIntegral . nodeId

-- | The variable of a parameter (a word of the run), and of an array.
pvar, avar :: Int -> V
pvar j = Symbol (fromIntegral j) (Var.User (T.pack "p"))
avar i = Symbol (fromIntegral i) (Var.User (T.pack "a"))

-- | Something the lowering's own invariants rule out: not a refusal (a
-- graph the compiled path doesn't take), a fault.
bug :: String -> IO a
bug what = error ("Loop.IR.Lower: " ++ what)

-- | Where a node's parameters start, and its array.
info :: Env -> Node Val -> IO NodeInfo
info env nd = maybe (bug "a node the survey didn't see") pure (IM.lookup (key nd) (sNodes (eSurvey env)))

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
  (VSum r [(_, fs)], VSum r' cs)
    | r == r',
      tag : fields <- as ->
        let lay = sumLayout cs
            offs = scanl (+) 0 (map width fs)
            place j l
              | j < length fs = relayout (fs !! j) l (take (width (fs !! j)) (drop (offs !! j) fields))
              | otherwise = Just (replicate (width l) (Lit 0))
         in (tag :) . concat <$> sequence (zipWith place [0 ..] lay)
  _ -> Nothing
  where
    width = shapeWidth . eraseV

fresh :: Env -> IO V
fresh env = atomicModifyIORef' (eFresh env) \n -> (n + 1, Symbol n (Var.User (T.pack "v")))

-- | Appends a statement to a block, in a round.
emit :: BlockB -> Int -> Stmt V Block -> [V] -> IO ()
emit b r s vs = modifyIORef' (bItems b) ((r, s, vs) :)

-- | A statement that defines one variable.
letIn :: Env -> BlockB -> Int -> Ty -> Exp V -> IO (Atom V)
letIn env b r t e = do
  v <- fresh env
  emit b r (Let t e) [v]
  pure (Var v)

-- | Both Booleans.
andIn :: Env -> BlockB -> Int -> Atom V -> Atom V -> IO (Atom V)
andIn env b r p q = case (p, q) of
  (LitB True, _) -> pure q
  (_, LitB True) -> pure p
  (LitB False, _) -> pure p
  (_, LitB False) -> pure q
  _ | p == q -> pure p
  _ -> letIn env b r TBool (And p q)

-- * Spaces

find :: Env -> Int -> IO Int
find env s =
  IM.lookup s <$> readIORef (eLink env) >>= \case
    Just t | t /= s -> find env t
    _ -> pure s

spaceOf :: Env -> Node Val -> IO Int
spaceOf env nd = find env . fromMaybe 0 . IM.lookup (key nd) =<< readIORef (eSpace env)

-- | A space's record. (Not the scalar's, which has none: what asks has
-- ruled it out.)
spaceAt :: Env -> Int -> IO Space
spaceAt env s0 = do
  s <- find env s0
  maybe (error ("Loop.IR.Lower: no space " ++ show s)) pure . IM.lookup s =<< readIORef (eSpaces env)

-- | What makes a space's segments; the scalar's space is asked of no one.
shapeOf :: Env -> Int -> IO Shape
shapeOf env s = spShape <$> spaceAt env s

-- | A new space, with a number of its own (below every node's).
newSpace :: Env -> Space -> IO Int
newSpace env sp = do
  n <- IM.size <$> readIORef (eSpaces env)
  let s = negate (n + 1)
  s <$ modifyIORef' (eSpaces env) (IM.insert s sp)

-- | Whether a space's nodes are in another space's loop: levels joined,
-- or a loop combined with a flattened one.
isJoined :: Env -> Int -> IO Bool
isJoined env s0 = do
  s <- find env s0
  if s == 0 then pure False else isJust . spPhys <$> spaceAt env s

-- | The two spaces a space is combined from, and how.
zipOf :: Env -> Int -> IO (Maybe (How, Int, Int))
zipOf env s0 = do
  s <- find env s0
  if s == 0
    then pure Nothing
    else
      shapeOf env s <&> \case
        Zip how x y -> Just (how, x, y)
        _ -> Nothing

-- | Whether a space's loop is a loop over pieces, and whether it is a
-- piece's slots.
overPieces, pieceSlots :: Env -> Int -> IO Bool
overPieces env s0 = do
  s <- find env s0
  if s == 0
    then pure False
    else
      shapeOf env s <&> \case
        Pieces {} -> True
        _ -> False
pieceSlots env s0 = do
  s <- find env s0
  if s == 0
    then pure False
    else
      shapeOf env s <&> \case
        PieceSlots _ -> True
        _ -> False

-- | The space whose loop a space's nodes are in: its own, but for a
-- flattened space, whose nodes are in the loop of the deepest level it was
-- made from, and for a loop combined with a flattened one. (A space's
-- parent is the slots its segments are under: for a flattened space, two
-- loops out or more.)
phys :: Env -> Int -> IO Int
phys env s0 = do
  s <- find env s0
  if s == 0
    then pure 0
    else
      spPhys <$> spaceAt env s >>= \case
        Just x -> find env x
        Nothing -> pure s

-- | The spaces whose loops are between a space's parent and its nodes,
-- from the outermost: one, its own, but for a space whose nodes are in
-- another's loop.
levelsOf :: Env -> Int -> IO [Int]
levelsOf env s0 = do
  s <- find env s0
  spPhys <$> spaceAt env s >>= \case
    Nothing -> pure [s]
    Just x -> do
      top <- phys env =<< parentOf env s
      let go c acc
            | c == top = pure acc
            | c == 0 = error "Loop.IR.Lower: a space's loops are not under its parent"
            | otherwise = do
                p <- phys env =<< parentOf env c
                go p (c : acc)
      c <- find env x
      go c []

parentOf :: Env -> Int -> IO Int
parentOf _ 0 = pure 0
parentOf env s = find env . spParent =<< spaceAt env s

-- | Two spaces are one (their loops are combined slot by slot), and so
-- are their parents: for two loops of their own, whose lengths a 'Check'
-- compares. Any other space has no length of its own to compare: the
-- program that takes two spaces as one is refused, and the one that
-- combines them ('derive') is made.
unify :: Env -> Int -> Int -> IO ()
unify env a b = do
  ra <- find env a
  rb <- find env b
  unless (ra == rb) do
    -- (the scalar's space and a loop's: not something the types allow)
    when (ra == 0 || rb == 0) refuse
    sa <- spaceAt env ra
    sb <- spaceAt env rb
    case (spShape sa, spShape sb) of
      (Own ea, Own eb) -> do
        modifyIORef' (eLink env) (IM.insert rb ra)
        modifyIORef' (eSpaces env) (IM.insert ra sa {spShape = Own (ea ++ eb)})
        unify env (spParent sa) (spParent sb)
      _ -> refuse

-- | The space of two loops combined slot by slot: theirs if it is one,
-- else a space of its own, under their parents' combined the same way.
-- Its loop has, for each parent slot, the shorter of the two segments,
-- the longer, or neither where they differ ('childOf'); each side's nodes
-- are lowered in that loop as in their own, a node being a function of
-- its slot's number and the slots before it. Nothing is checked, and the
-- two spaces keep their own loops for what reads one of them alone (a
-- reduction, whose order is by the segment's length).
derive :: Env -> How -> Int -> Int -> IO Int
derive env how a b = do
  ra <- find env a
  rb <- find env b
  if ra == rb
    then pure ra
    else do
      when (ra == 0 || rb == 0) (bug "a loop combined with the scalar's space")
      pa <- parts ra
      pb <- parts rb
      let k = (how, min ra rb, max ra rb)
      known <- Map.lookup k <$> readIORef (eDerivedOf env)
      case known of
        -- (one of them combined with a part of itself, the same way)
        _ | Set.isSubsetOf pa pb -> pure rb
        _ | Set.isSubsetOf pb pa -> pure ra
        Just s -> pure s
        Nothing -> do
          qa <- parentOf env ra
          qb <- parentOf env rb
          -- a flattened loop with a loop that isn't one, as far as the
          -- shorter: the flattened loop's loops, in which the other's
          -- nodes are at each slot's number in the flattened segment
          -- ('positionIn') and there only below the other's length. (Two
          -- flattened loops, and the other ways of combining, are not
          -- lowered yet.)
          q <- derive env how qa qb
          fa <- spPhys <$> spaceAt env ra
          fb <- spPhys <$> spaceAt env rb
          -- (where the flattened loop's own loops won't do: a loop over
          -- the pieces of the two)
          flat <- case (fa, fb) of
            (Nothing, Nothing) -> pure Nothing
            (Just x, Nothing) -> Just <$> (flatWith ra x rb qa qb >>= maybe (pieced ra rb q) pure)
            (Nothing, Just x) -> Just <$> (flatWith rb x ra qb qa >>= maybe (pieced ra rb q) pure)
            (Just _, Just _) -> Just <$> pieced ra rb q
          s <- newSpace env (Space q (Zip how ra rb) flat)
          s <$ modifyIORef' (eDerivedOf env) (Map.insert k s)
  where
    -- (the flattened side, the space its nodes are in, the other loop's
    -- space, and the two parents: under one parent, the shorter, of two
    -- loops as one.) The space the combined loop's nodes are in: the
    -- flattened side's deepest level, cut short by the other loop
    flatWith f x o qf qo = do
      levels <- levelsOf env f
      same <- (==) <$> find env qf <*> find env qo
      plain <- (&&) <$> (isNothing <$> zipOf env f) <*> (not <$> pieceSlots env o)
      -- (rows with no last slot have no place to start the next from)
      endlessRows <- any (\e -> case nodeOp e of Naturals -> True; _ -> False) <$> expandsOf env x
      -- (beside a loop of its own, of one length: its length is a value of
      -- the block the rows are in the loop of)
      -- (an expand's, or the numbers from 0 on: any other loop is a side
      -- of a loop over pieces)
      single <-
        shapeOf env o <&> \case
          Own [e] -> case nodeOp e of
            Expand _ -> True
            Naturals -> True
            _ -> False
          _ -> False
      if not (how == Shorter && same && length levels == 2 && plain && single && not endlessRows && not piecesOnly)
        then pure Nothing
        else do
          inner <- find env x
          rows <- parentOf env inner
          Just <$> newSpace env (Space rows (Clamp inner o) Nothing)
    -- A loop over pieces: each side is a cursor (the row it is at, and
    -- its place in the row); a piece is the slots in which no side
    -- changes row; the loop over pieces has a loop over each piece's
    -- slots in it, which is where the combined loop's nodes are. A loop
    -- that isn't flattened is a side of one row. Gives the space of the
    -- inner loop.
    --
    -- A side whose rows are the slots of loops combined (a loop over
    -- pieces of their own, or a cut level) is the row at each of those
    -- slots: the loop over pieces is under them, one for each slot, and
    -- the other sides' cursors go on from one to the next ('ePersist').
    -- As far as the shorter only: the others' rest, as far as the longer,
    -- would follow the last of those slots.
    pieced ra rb q = do
      (ta, sa, na) <- sidesOf 0 ra
      (tb, sb, nb) <- sidesOf (length sa) rb
      under <- case catMaybes [na, nb] of
        [] -> pure q
        [p] | how == Shorter -> pure p
        _ -> refuse
      pl <- newSpace env (Space under (Pieces (TNode how [(ra, ta), (rb, tb)]) (sa ++ sb)) Nothing)
      newSpace env (Space pl (PieceSlots pl) Nothing)
    -- a space as sides: the tree, its leaves numbered from the given
    -- number, and the leaves
    sidesOf at s0 = do
      s <- find env s0
      sp <- spaceAt env s
      case (spShape sp, spPhys sp) of
        -- (a loop of its own: one row)
        (_, Nothing) -> pure (TLeaf at, [Side [] s], Nothing)
        -- (loops combined already: each a tree of its own)
        (Zip h x y, Just _) -> do
          (tx, sx, nx) <- sidesOf at x
          (ty, sy, ny) <- sidesOf (at + length sx) y
          under <- case catMaybes [nx, ny] of
            [] -> pure Nothing
            [p] | h == Shorter -> pure (Just p)
            _ -> refuse
          pure (TNode h [(x, tx), (y, ty)], sx ++ sy, under)
        (_, Just _) -> do
          levels <- levelsOf env s
          -- (each of its loops is a loop of its own: a row level's rows
          -- can be counted, one at a time)
          own <- forM levels \lv ->
            shapeOf env lv <&> \case
              Clamp {} -> False
              Pieces {} -> False
              PieceSlots _ -> False
              _ -> True
          unless (length levels >= 2) refuse
          if and own
            then pure (TLeaf at, [Side (init levels) (last levels)], Nothing)
            else do
              -- (its rows the slots of loops combined: the row at one of
              -- those slots, a loop of its own)
              unless (last own) refuse
              pure (TLeaf at, [Side [] (last levels)], Just (levels !! (length levels - 2)))
    -- the spaces a space is, combined this way
    parts s =
      zipOf env s >>= \case
        Just (h, x, y) | h == how -> Set.union <$> (parts =<< find env x) <*> (parts =<< find env y)
        _ -> pure (Set.singleton s)

-- | Whether a space's loop has the other's slots: it is the other, or is
-- made from it.
covers :: Env -> Int -> Int -> IO Bool
covers env c0 s0 = do
  c <- phys env c0
  s <- phys env s0
  if c == s
    then pure True
    else
      if c == 0
        then pure False
        else
          shapeOf env c >>= \case
            Own _ -> pure False
            Wide -> pure False
            Flat _ -> pure False
            Zip _ x y -> covers env x s >>= \inX -> if inX then pure True else covers env y s
            -- (a copy of a space: as that space)
            Copy x _ -> covers env x s
            Clamp x _ -> covers env x s
            -- (a loop over pieces: the rows of its flattened sides)
            Pieces _ sides -> or <$> mapM (\x -> covers env x s) (concatMap sdRows sides)
            -- (a piece's slots: each side's slots)
            PieceSlots pl ->
              shapeOf env pl >>= \case
                Pieces _ sides -> or <$> mapM (\sd -> covers env (sdInner sd) s) sides
                _ -> error "Loop.IR.Lower: a piece of no loop over pieces"

-- | The expand nodes whose values are a space's loop's lengths: its own,
-- or those of the spaces it is made from.
expandsOf :: Env -> Int -> IO [Node Val]
expandsOf env c0 = do
  c <- find env c0
  if c == 0
    then pure []
    else
      shapeOf env c >>= \case
        Own es -> pure es
        Wide -> pure []
        -- (its loops' lengths are other spaces')
        Flat _ -> pure []
        Zip _ x y -> (++) <$> expandsOf env x <*> expandsOf env y
        Copy x _ -> expandsOf env x
        Clamp x _ -> expandsOf env x
        -- (what its sides' rows, and the sides of one row, are as long as)
        Pieces _ sides -> concat <$> mapM (\sd -> expandsOf env (head (sdRows sd ++ [sdInner sd]))) sides
        -- (the flattened sides' rows)
        PieceSlots pl ->
          shapeOf env pl >>= \case
            Pieces _ sides -> concat <$> mapM (expandsOf env) (concat [drop 1 (sdRows sd ++ [sdInner sd]) | sd <- sides])
            _ -> error "Loop.IR.Lower: a piece of no loop over pieces"

-- | Gives every node reachable from the sinks its space.
spaces :: Env -> [Node Val] -> IO ()
spaces env sinks = mapM_ visit sinks
  where
    set nd s = modifyIORef' (eSpace env) (IM.insert (key nd) s)
    seen nd = IM.member (key nd) <$> readIORef (eSpace env)
    visit nd = do
      done <- seen nd
      unless done do
        -- a scalar the run has already: an input
        case eScalar env nd of
          Just _ -> set nd 0
          Nothing -> do
            mapM_ visit (children (nodeOp nd))
            go nd
    sp = spaceOf env
    go nd = case nodeOp nd of
      Scalar _ -> set nd 0
      -- (a space under the scalar, as an expand's is)
      Naturals -> set nd =<< newSpace env (Space 0 (Own [nd]) Nothing)
      Expand x -> do
        p <- sp x
        set nd =<< newSpace env (Space p (Own [nd]) Nothing)
      G.Index x -> set nd =<< sp x
      Read _ x -> set nd =<< sp x
      G.Search _ x -> set nd =<< sp x
      Map _ x -> set nd =<< sp x
      Filter _ x -> set nd =<< sp x
      TakeThrough _ x -> do
        s <- sp x
        modifyIORef' (eCuts env) (nd :)
        set nd s
      Somes x -> set nd =<< sp x
      G.Scan _ _ x -> set nd =<< sp x
      G.ScanLeft _ _ x -> set nd =<< sp x
      ZipWith _ a b -> both Shorter a b >>= set nd
      ZipExact _ a b -> both Exact a b >>= set nd
      AlignWith _ _ _ a b
        | eAligned env -> modifyIORef' (eLongs env) (nd :) >> both Longer a b >>= set nd
        -- (one space, which the loop's 'Check' says)
        | otherwise -> do
            modifyIORef' (eLongs env) (nd :)
            sa <- sp a
            sb <- sp b
            if sa == 0 && sb == 0 then set nd 0 else unify env sa sb >> sp a >>= set nd
      Optionally _ -> set nd 0
      Broadcast p c -> do
        ps <- sp p
        cs <- sp c
        when (cs == 0) (bug "a broadcast onto the scalar's space")
        cp <- parentOf env cs
        if ps == cp
          then set nd cs
          else
            if not (eAligned env)
              then do
                -- (one space, which the space's 'Check' says)
                when (ps == 0 || cp == 0) refuse
                unify env ps cp
                set nd =<< sp c
              else do
                -- the second loop's space under the two parents' combined,
                -- as far as the shorter: its own segments, where the first
                -- loop has a slot
                w <- newSpace env (Space ps Wide Nothing)
                set nd =<< derive env Shorter cs w
      Spread _ t -> set nd =<< sp t
      G.Reduce _ _ x -> set nd =<< (parentOf env =<< sp x)
      G.Fold _ _ x -> set nd =<< (parentOf env =<< sp x)
      Write _ _ _ -> set nd 0
      Collect _ _ -> set nd 0
      CollectBoxed _ -> set nd 0
      -- a space of its own, whose nodes are in the loops of the node's
      -- space and whose parent is that space's parent's
      Flatten x -> do
        c <- sp x
        when (c == 0) (bug "a flatten of the scalar's space")
        inner <- phys env c
        rows <- parentOf env c
        when (rows == 0) (bug "a flatten of a loop of one level")
        outer <- parentOf env rows
        Map.lookup (inner, outer) <$> readIORef (eFlatOf env) >>= \case
          Just s -> set nd s
          Nothing -> do
            s <- newSpace env (Space outer (Flat c) (Just inner))
            modifyIORef' (eFlatOf env) (Map.insert (inner, outer) s)
            set nd s
      Parents x -> do
        c <- sp x
        when (c == 0) (bug "parents of the scalar's space")
        set nd =<< parentOf env c
      -- (inlined before lowering: "IR.Inline")
      Placeholder -> bug "a flatMap's placeholder after inlining"
      FlatMap {} -> bug "a flatMap after inlining"
      -- a space of its own under the loop's, which is the root's: as long
      -- as the root, with a segment wherever the loop has a slot
      Under c l -> do
        sc <- sp c
        sl <- sp l
        when (sc == 0) (bug "a scalar under a loop, as a loop")
        set nd =<< copyUnder sc sl l
      Scatter _ _ i x -> both Shorter i x >> set nd 0
    both how a b = do
      sa <- sp a
      sb <- sp b
      derive env how sa sb
    -- A copy of a space under a loop's space: of each of its levels, from
    -- its root down, the first with a segment wherever the loop has a
    -- slot. A flattened space's copy is its loops' copies, flattened.
    copyUnder s0 tp l = do
      s <- find env s0
      let k = (s, tp, key l)
      Map.lookup k <$> readIORef (eCopies env) >>= \case
        Just u -> pure u
        Nothing -> do
          u <-
            shapeOf env s >>= \case
              -- two spaces combined: their copies, combined the same way
              Zip how x y -> do
                cx <- copyUnder x tp l
                cy <- copyUnder y tp l
                derive env how cx cy
              -- levels joined: the copy's levels, joined
              Flat x -> do
                cx <- copyUnder x tp l
                inner <- phys env cx
                rows <- parentOf env cx
                outer <- parentOf env rows
                newSpace env (Space outer (Flat cx) (Just inner))
              -- (a space's nodes are never of these: they are where other
              -- spaces' nodes are lowered)
              Clamp {} -> bug "a cut level, copied"
              Pieces {} -> bug "a loop over pieces, copied"
              PieceSlots _ -> bug "a piece's slots, copied"
              Own _ -> own s
              Wide -> own s
              Copy _ _ -> own s
          u <$ modifyIORef' (eCopies env) (Map.insert k u)
      where
        -- a loop of its own: the same loop, under its parent's copy
        own s = do
          p <- parentOf env s
          up <- if p == 0 then pure tp else copyUnder p tp l
          newSpace env (Space up (Copy s (if p == 0 then Just l else Nothing)) Nothing)

-- | Whether a space is the other, one it is combined from, or below one.
inside :: Env -> Int -> Int -> IO Bool
inside env c s0 = do
  s <- phys env s0
  covers env c s >>= \case
    True -> pure True
    False
      | s == 0 -> pure False
      | otherwise -> inside env c =<< parentOf env s

-- | The nodes of a space's parent that a node of the space (or below it)
-- reads, directly or through other nodes of the space and below: what
-- has to be ready in the enclosing block before the space's loop.
outerDeps :: Env -> Int -> [Node Val] -> IO ([Node Val], [Node Val])
outerDeps env c0 roots = do
  c <- phys env c0
  p <- phys env =<< parentOf env c
  seen <- newIORef IM.empty
  acc <- newIORef []
  far <- newIORef []
  -- (the loop a flattened one is combined with is lowered in its loops)
  other <-
    if c == 0
      then pure Nothing
      else
        shapeOf env c <&> \case
          Clamp x o -> Just (x, o)
          _ -> Nothing
  let visit nd = do
        done <- IM.member (key nd) <$> readIORef seen
        unless done do
          modifyIORef' seen (IM.insert (key nd) ())
          s <- spaceOf env nd
          isIn <- inside env c s
          beside <- case other of
            Just (_, o) | not isIn -> covers env o s
            _ -> pure False
          if isIn || beside
            then mapM_ visit (children (nodeOp nd))
            else do
              -- (a scalar the run has is an input: ready before anything)
              let computed = case (eScalar env nd, nodeOp nd) of
                    (Nothing, Scalar _) -> False
                    (Nothing, _) -> True
                    _ -> False
              inP <- if p == 0 then pure (s == 0) else covers env p s
              when computed (modifyIORef' (if inP then acc else far) (nd :))
  mapM_ visit roots
  -- the lengths of the space's own loops, each compared with the first
  es <- expandsOf env c
  when (p /= 0) $ forM_ es \e -> case nodeOp e of
    Expand x -> visit x
    _ -> pure ()
  (,) <$> (reverse <$> readIORef acc) <*> (reverse <$> readIORef far)

-- | Whether a value of a block is ready when the loops from it down to
-- another block start: the loop of the first that the second is in is in
-- a round that the value is ready in.
readyFor :: BlockB -> BlockB -> L -> Bool
readyFor b pb l
  | bId b == bId pb = True
  | otherwise = case bParent b of
      Just q
        | bId q == bId pb -> lRound l <= bRound b
        | otherwise -> readyFor q pb l
      Nothing -> False

-- | How many slots a space's segment has, in the block its loop would be
-- in: a value of that block (0 where a slot has no segment). A flattened
-- space's: the sizes of the segments it is made of, summed by loops over
-- the levels above the deepest.
fullLength :: Env -> BlockB -> Int -> IO L
fullLength env b s0 = do
  s <- find env s0
  flat <- isJoined env s
  derived <- zipOf env s
  case derived of
    Just (how, x, y) | flat -> do
      lx <- fullLength env b x
      ly <- fullLength env b y
      let r = max (lRound lx) (lRound ly)
      nx <- one lx
      ny <- one ly
      case how of
        Shorter
          | nx == ny -> pure (L [nx] (LitB True) nat r)
          | nx == Lit endless -> pure (L [ny] (LitB True) nat r)
          | ny == Lit endless -> pure (L [nx] (LitB True) nat r)
          | otherwise -> do
              lt <- letIn env b r TBool (Lt nx ny)
              n <- letIn env b r TWord (Select lt nx ny)
              pure (L [n] (LitB True) nat r)
        Longer
          | nx == ny -> pure (L [nx] (LitB True) nat r)
          | nx == Lit endless || ny == Lit endless -> pure (L [Lit endless] (LitB True) nat r)
          | otherwise -> do
              lt <- letIn env b r TBool (Lt nx ny)
              n <- letIn env b r TWord (Select lt ny nx)
              pure (L [n] (LitB True) nat r)
        -- (the two are as long as each other wherever there is a segment)
        Exact -> pure (L [nx] (LitB True) nat r)
    _ | flat -> levelsOf env s >>= sumLevels b
    _ -> plain b s
  where
    nat = VWord (Just WNat)
    one l = case lWords l of
      [w] -> pure w
      _ -> bug "a length of more than one word"
    plain blk s = do
      (q, measure) <- sized env blk s []
      (len, open, _) <- measure
      n <- case open of
        _ | len == Lit endless -> pure len
        LitB True -> pure len
        LitB False -> pure (Lit 0)
        _ -> letIn env blk q TWord (Select open len (Lit 0))
      pure (L [n] (LitB True) nat q)
    sumLevels blk = \case
      [] -> bug "a flattened space of no levels"
      [l] -> plain blk l
      l : ls -> do
        (deps, _) <- outerDeps env l []
        kid <- childOf env blk l deps
        inner <- sumLevels kid ls
        n <- one inner
        if n == Lit endless
          then pure (L [Lit endless] (LitB True) nat 0)
          else do
            add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
            v <- fresh env
            modifyIORef' (bCloses kid) ((Fold (Total [add] [Lit 0] [n] (LitB True) [] 0 Nothing Nothing), [v]) :)
            pure (L [Var v] (LitB True) nat (bRound kid + 1))

-- | The block of a space that some nodes of it can be lowered in: under
-- the block that what they read of the space's parent is ready in, in the
-- round it is ready.
blockFor :: Env -> Int -> [Node Val] -> IO BlockB
blockFor env c0 nodes
  | c0 == 0 = pure (eTop env)
  | otherwise = do
      c <- phys env c0
      p <- parentOf env c
      (deps, far) <- outerDeps env c nodes
      pb <- blockFor env p (deps ++ far)
      childOf env pb c deps

-- | The loop over a space in a block, in the round that the given nodes
-- of the block are ready.
childOf :: Env -> BlockB -> Int -> [Node Val] -> IO BlockB
childOf env pb c0 deps = do
  c <- phys env c0
  ls <- mapM (\d -> lowerIn env d pb) deps
  (q, measure) <- sized env pb c ls
  kids <- readIORef (bKids pb)
  -- (in a loop over pieces' block, a loop is of the side it was made for)
  overPl <- IM.member (bId pb) <$> readIORef (eCursors env)
  slotsOf <- if c == 0 then pure False else pieceSlots env c
  side <- if overPl && not slotsOf then readIORef (eSide env) else pure Nothing
  tags <- readIORef (eKidSide env)
  matching <- filterM (\k -> (\s -> s == c && bRound k == q && IM.lookup (bId k) tags == side) <$> find env (bSpace k)) kids
  case matching of
    k : _ -> pure k
    [] -> do
      (len, open, sides) <- measure
      i <- atomicModifyIORef' (eBlockIds env) \n -> (n + 1, n)
      k <- BlockB i (Just pb) c q len open <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> pure (IM.fromList sides) <*> newIORef IM.empty <*> newIORef IM.empty
      modifyIORef' (bKids pb) (++ [k])
      forM_ side \sd -> modifyIORef' (eKidSide env) (IM.insert (bId k) sd)
      -- (a piece that can be cut: its loop counts the slots it ran. One
      -- loop over the piece's slots is what the cursors go by.)
      when slotsOf $
        IM.lookup (bId pb) <$> readIORef (eRan env) >>= \case
          Nothing -> pure ()
          Just ran -> do
            others <- filterM (pieceSlots env . bSpace) kids
            unless (null others) refuse
            add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
            modifyIORef' (bCloses k) ((Fold (Total [add] [Lit 0] [Lit 1] (LitB True) [] 0 (Just (LitB True)) Nothing), [ran]) :)
      -- (a flattened loop's level cut short: each slot's number in the
      -- flattened segment is from where its segment starts)
      Map.lookup (bId pb, c) <$> readIORef (eStarts env) >>= \case
        Just start -> do
          i0 <- letIn env k 0 TWord Index
          i <- letIn env k 0 TWord (Add start i0)
          modifyIORef' (bPosition k) (IM.insert 0 i)
        Nothing -> pure ()
      -- a loop over pieces: its cursors, carried from slot to slot
      shapeOf env c >>= \case
        Pieces tree sides -> do
          outer <- maybe (bug "a loop over pieces made before it was sized") pure . Map.lookup (bId pb, c) =<< readIORef (eOuter env)
          vars <- forM sides \sd -> do
            let m = max 1 (length (sdRows sd))
            (,,) <$> mapM (const (fresh env)) [1 .. m] <*> mapM (const (fresh env)) [1 .. m] <*> fresh env
          pos <- fresh env
          -- (under another loop's slots: the cursor of a side that isn't
          -- of those slots, and the place in the whole, go on from one of
          -- the slots to the next)
          homes <- forM sides \sd -> snd <$> homeOf env pb (head (sdRows sd ++ [sdInner sd]))
          let away = maximum (0 : homes)
          when (away > 0) (modifyIORef' (ePersist env) (IM.insert (bId k) away))
          forM_ (zip vars homes) \((rs, fs, j), h) ->
            emit k 0 (Carried h (map (const (TWord, Lit 0)) rs ++ map (const (TBool, LitB True)) fs ++ [(TWord, Lit 0)])) (rs ++ fs ++ [j])
          emit k 0 (Carried away [(TWord, Lit 0)]) [pos]
          -- the outermost level: below the side's rows (a loop that isn't
          -- flattened is one row), where the side has a segment
          own1 <- forM (zip3 sides vars outer) \(sd, (rs, _, _), (n, o)) -> case rs of
            r : _ -> do
              lt <- letIn env k 0 TBool (Lt (Var r) (if null (sdRows sd) then Lit 1 else n))
              andIn env k 0 lt o
            [] -> error "Loop.IR.Lower: a side of no level"
          let cur0 = Cursors tree sides outer [map Var rs | (rs, _, _) <- vars] [map Var fs | (_, fs, _) <- vars] (map (: []) own1) (map (: []) own1) [Var j | (_, _, j) <- vars] (Var pos) 0 Nothing
          modifyIORef' (eCursors env) (IM.insert (bId k) cur0)
          -- the levels below: each row's rows, by the level above's nodes
          -- at the row it is at
          forM_ (zip [0 ..] sides) \(i, sd) -> forM_ (zip [1 ..] (drop 1 (sdRows sd))) \(l, lv) -> do
            (q, len, open) <- forSide env (Just i) do
              (q', measure) <- sized env k lv []
              (len', open', _) <- measure
              pure (q', len', open')
            cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId k) =<< readIORef (eCursors env)
            lt <- letIn env k q TBool (Lt (cRow cur !! i !! l) len)
            own <- andIn env k q lt open
            cum <- andIn env k q (last (cWithin cur !! i)) own
            let at j xs x = [if j' == j then ys ++ [x] else ys | (j', ys) <- zip [0 :: Int ..] xs]
            modifyIORef' (eCursors env) (IM.insert (bId k) cur {cOwn = at i (cOwn cur) own, cWithin = at i (cWithin cur) cum, cRound = max q (cRound cur)})
        _ -> pure ()
      -- a piece's slots: each one's place in the whole segment
      isPiece <- pieceSlots env c
      when isPiece do
        cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId pb) =<< readIORef (eCursors env)
        i0 <- letIn env k 0 TWord Index
        i <- letIn env k 0 TWord (Add (cPos cur) i0)
        modifyIORef' (bPosition k) (IM.insert 0 i)
        -- (the takeThroughs that end a side's row, first: where the loop
        -- leaves is known before anything is stored or carried, since a
        -- backend runs a statement over a batch's slots before the next)
        ended <- readIORef (eEnded env)
        forM_ [(i, v) | ((p, i), v) <- Map.toList ended, p == bId pb] \(i, (e, ts, _)) -> do
          mapM_ (\t -> lowerIn env t k) ts
          -- Where the row ends, by what its loop is made of: a loop is
          -- alive up to the first pass of each takeThrough along it; one
          -- as far as the shorter of two while both are, as far as the
          -- longer while either is. (Each takeThrough's space, and the
          -- row's, by the loops they are made of: a copy of a loop is as
          -- the loop.)
          let okey s0 = do
                s <- find env s0
                shapeOf env s >>= \case
                  Copy x _ -> okey x
                  Zip h x y -> (\a b -> "(" ++ show h ++ " " ++ a ++ " " ++ b ++ ")") <$> okey x <*> okey y
                  _ -> pure (show s)
          cuts <- forM ts \t -> do
            kt <- okey =<< spaceOf env t
            at <- maybe (bug "a takeThrough that ends a row, not lowered in the piece's slots") pure . Map.lookup (bId k, key t) =<< readIORef (eCutAt env)
            pure (kt, at)
          let r = maximum (0 : [q | (_, (_, _, q)) <- cuts])
              andB a c = andIn env k r a c
              orB a c = case (a, c) of
                (LitB False, _) -> pure c
                (_, LitB False) -> pure a
                (LitB True, _) -> pure a
                (_, LitB True) -> pure c
                _ -> letIn env k r TBool (Or a c)
              notB = \case
                LitB v -> pure (LitB (not v))
                a -> letIn env k r TBool (Not a)
              go s0 = do
                s <- find env s0
                (a0, l0) <-
                  shapeOf env s >>= \case
                    Copy x _ -> go x
                    Zip h x y -> do
                      (ax, lx) <- go x
                      (ay, ly) <- go y
                      if h == Longer
                        then do
                          -- (ends here: alive, and neither goes on past the slot)
                          onX <- notB lx >>= andB ax
                          onY <- notB ly >>= andB ay
                          a <- orB ax ay
                          l <- orB onX onY >>= notB >>= andB a
                          pure (a, l)
                        else do
                          a <- andB ax ay
                          l <- orB lx ly >>= andB a
                          pure (a, l)
                    _ -> pure (LitB True, LitB False)
                ks <- okey s
                isCopy <- shapeOf env s <&> \case Copy {} -> True; _ -> False
                -- (the takeThroughs along this loop itself)
                let own = if isCopy then [] else [at | (kt, at) <- cuts, kt == ks]
                a <- foldM andB a0 [f | (f, _, _) <- own]
                l <- foldM orB l0 [h | (_, h, _) <- own] >>= andB a
                pure (a, l)
          sides <- maybe (bug "a loop over pieces with no cursors") (pure . cSides) . IM.lookup (bId pb) =<< readIORef (eCursors env)
          (alive, lastOne) <- go (sdInner (sides !! i))
          case alive of
            LitB _ -> bug "a row that takeThroughs end, with none found along it"
            _ -> do
              add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
              w1 <- letIn env k r TWord (ToWord lastOne)
              cnt <- fresh env
              modifyIORef' (bCloses k) ((Fold (Total [add] [Lit 0] [w1] (LitB True) [] 0 (Just (LitB True)) Nothing), [cnt]) :)
              let q' = bRound k + 1
              none <- letIn env pb q' TBool (Eq (Var cnt) (Lit 0))
              hitB <- letIn env pb q' TBool (Not none)
              emit pb q' (Next [(Var e, hitB)]) []
              emit k r (Leave alive lastOne 0) []
      pure k
  where

-- | How many enclosing loops what a block carries is carried over.
persistOf :: Env -> BlockB -> IO Int
persistOf env b = IM.findWithDefault 0 (bId b) <$> readIORef (ePersist env)

-- | The block, a given one or one it is in, whose loop a space's loop is
-- under, and how many blocks out it is.
homeOf :: Env -> BlockB -> Int -> IO (BlockB, Int)
homeOf env pb lv = do
  p <- phys env =<< parentOf env lv
  let go blk n = do
        ok <- covers env (bSpace blk) p
        if ok then pure (blk, n :: Int) else maybe (bug "a side of a loop over pieces under no block's loop") (\q -> go q (n + 1)) (bParent blk)
  go pb 0

-- | A space's loop in a block: the round it is in, given what its nodes
-- read of the block, and what works out its length and whether a slot has
-- a segment (atoms of the block), with those of each space it is made
-- from.
sized :: Env -> BlockB -> Int -> [L] -> IO (Int, IO (Atom V, Atom V, [(Int, (Atom V, Atom V))]))
sized env pb c0 ls = do
  c <- find env c0
  shapeOf env c >>= \case
    -- a loop over pieces: as many slots as it takes (it leaves when its
    -- sides are done), where its sides have segments. Each side's rows,
    -- and the length of a side of one row, are values of this block.
    Pieces tree sides -> do
      -- (a side that isn't of this block's slots, where the loop over
      -- pieces is under another loop's: values of the block it is of)
      outs <- forM sides \sd -> do
        let lv = head (sdRows sd ++ [sdInner sd])
        (home, away) <- homeOf env pb lv
        (q', m) <- sized env home lv []
        pure (if away > 0 then 0 else q', m)
      -- (no segment where two loops combined as of one length aren't:
      -- their lengths worked out first, with the sides each is of)
      let exacts = \case
            TLeaf _ -> []
            TNode how kids -> [(concatMap (leavesOf . snd) kids, map fst kids) | how == Exact] ++ concatMap (exacts . snd) kids
          leavesOf = \case
            TLeaf i -> [i]
            TNode _ kids -> concatMap (leavesOf . snd) kids
      whole <- forM (exacts tree) \(leaves, spaces) -> (leaves,) <$> mapM (fullLength env pb) spaces
      let q = maximum (0 : map lRound ls ++ map fst outs ++ concatMap (map lRound . snd) whole)
      pure
        ( q,
          do
            ms <- mapM snd outs
            let both a b = andIn env pb q a b
                either' a b = case (a, b) of
                  (LitB True, _) -> pure a
                  (_, LitB True) -> pure b
                  (LitB False, _) -> pure b
                  (_, LitB False) -> pure a
                  _ -> letIn env pb q TBool (Or a b)
            -- (the sides of two loops whose lengths differ have no segment)
            same <- forM whole \(leaves, lens) -> case concatMap lWords lens of
              w : ws -> (leaves,) <$> foldM (\acc x -> if x == w then pure acc else letIn env pb q TBool (Eq w x) >>= both acc) (LitB True) ws
              [] -> pure (leaves, LitB True)
            opens <- forM (zip [0 :: Int ..] ms) \(i, (_, o, _)) -> foldM both o [e | (leaves, e) <- same, i `elem` leaves]
            let exists = \case
                  TLeaf i -> pure (opens !! i)
                  TNode how kids -> do
                    es <- mapM (exists . snd) kids
                    case es of
                      [] -> bug "a loop over pieces of no sides"
                      e : rest -> foldM (if how == Longer then either' else both) e rest
            open <- exists tree
            modifyIORef' (eOuter env) (Map.insert (bId pb, c) [(l, o) | ((l, _, _), o) <- zip ms opens])
            modifyIORef' (eOuterParts env) (Map.insert (bId pb, c) [ps | (_, _, ps) <- ms])
            pure (Lit endless, open, [])
        )
    -- a piece's slots: as many as the piece is long
    PieceSlots _ -> do
      (piece, r) <- pieceOf env pb
      pure (maximum (r : map lRound ls), pure (piece, LitB True, []))
    _ -> sizedOwn env pb c ls

-- | The pieces of a loop over pieces, in its block: each side's row's
-- length; the piece, as long as the least that a side's row has left;
-- where the cursors are at the next slot. Gives the piece's length and
-- the round it is ready in. (Worked out once for the block.)
--
-- A slot whose piece has no slots is one where some side is at the end of
-- a row (or at a row with no segment): each such side goes on to its next
-- row. The loop leaves when a side has no row left (the shorter of the
-- sides), or when none has (the longer).
pieceOf :: Env -> BlockB -> IO (Atom V, Int)
pieceOf env pl = do
  cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId pl) =<< readIORef (eCursors env)
  case cTail cur of
    Just (_, _, _, piece, r) -> pure (piece, r)
    Nothing -> do
      dropL <- maybe (bug "no plan for Nat.drop") pure =<< lamNatDrop
      outerParts <- case bParent pl of
        Just pb -> Map.findWithDefault [] (bId pb, bSpace pl) <$> readIORef (eOuterParts env)
        Nothing -> pure []
      rowsParts <- forM (zip3 [0 ..] (cSides cur) (cOuter cur)) \(i, sd, (n, _)) ->
        if null (sdRows sd)
          then pure ((n, LitB True, 0), concat (take 1 (drop i outerParts)))
          else forSide env (Just i) do
            (q, measure) <- sized env pl (sdInner sd) []
            (len, open, parts) <- measure
            pure ((len, open, q), parts)
      let rows = map fst rowsParts
      modifyIORef' (eParts env) (IM.insert (bId pl) (map snd rowsParts))
      -- A row that a takeThrough of its own can end is followed by the
      -- next row, from a slot that only the loop over its slots finds. So
      -- whether each such takeThrough ended the row at the piece before is
      -- carried from slot to slot (the loop over the piece's slots leaves
      -- there, and says so), and a row that has ended has nothing left.
      -- (Any other row with no last slot is taken to have nothing after
      -- it.)
      cutNodes <- readIORef (eCuts env)
      longs <- readIORef (eLongs env)
      -- (whether a row's loop has no last slot, by what it is made of:
      -- its length here can be a value worked out, of loops combined)
      let openRow s0 = do
            s <- find env s0
            shapeOf env s >>= \case
              Wide -> pure True
              -- (the numbers from 0 on: a loop of its own with no length)
              Own es -> pure (any (\e -> case nodeOp e of Naturals -> True; _ -> False) es)
              Copy x _ -> openRow x
              Zip how x y -> (if how == Longer then (||) else (&&)) <$> openRow x <*> openRow y
              _ -> pure False
      -- (a side with no length at all: no rows and no last slot, or rows
      -- with none that nothing ends)
      opens <- forM (zip3 (cSides cur) rows (cOuter cur)) \(sd, (len, _, _), (n, _)) ->
        if null (sdRows sd) then pure (n == Lit endless) else (\o -> o || len == Lit endless || n == Lit endless) <$> openRow (sdInner sd)
      enders <- forM (zip3 [0 :: Int ..] (cSides cur) rows) \(i, sd, (len, _, _)) -> do
        open <- if null (sdRows sd) then pure False else (|| len == Lit endless) <$> openRow (sdInner sd)
        if not open
          then pure []
          else do
            -- (along the row: one along the flattened loop, whose
            -- slots are the rows', ends the whole)
            let along t = do
                  st <- spaceOf env t
                  joined <- isJoined env st
                  if joined then pure False else covers env (sdInner sd) st
            ts <- filterM along cutNodes
            -- (a row that ends where the last of its loops does: not
            -- worked out here)
            -- (an alignWith's node along the row, or the row's loop
            -- made as far as the longer of two: a copy of such a loop is
            -- one of the copies)
            byNode <- or <$> mapM along longs
            let longerIn s0 = do
                  s <- find env s0
                  shapeOf env s >>= \case
                    Zip h x y -> if h == Longer then pure True else (||) <$> longerIn x <*> longerIn y
                    Copy x _ -> longerIn x
                    _ -> pure False
            longer <- longerIn (sdInner sd)
            -- (the program that takes an alignWith's two loops as one
            -- can't say where the last of them ends: the other does)
            when (byNode && not (eAligned env) && not (null ts)) refuse
            if null ts
              then pure []
              else do
                e <- fresh env
                over <- persistOf env pl
                emit pl 0 (Carried over [(TBool, LitB False)]) [e]
                [e] <$ modifyIORef' (eEnded env) (Map.insert (bId pl, i) (e, ts, longer))
      let anyCut = any (not . null) enders
      -- (and whether the side has been at a row at all: one with no rows
      -- has a length, none)
      hads <- forM enders \es ->
        if null es
          then pure Nothing
          else do
            h <- fresh env
            over <- persistOf env pl
            Just h <$ emit pl 0 (Carried over [(TBool, LitB False)]) [h]
      ran <- if anyCut then Just <$> fresh env else pure Nothing
      forM_ ran \v -> modifyIORef' (eRan env) (IM.insert (bId pl) v)
      let r = maximum (cRound cur : [q | (_, _, q) <- rows])
          new t e = letIn env pl r t e
          least a b
            | a == b = pure a
            | a == Lit endless = pure b
            | b == Lit endless = pure a
            | otherwise = new TBool (Lt a b) >>= \lt -> new TWord (Select lt a b)
          orIn a b = case (a, b) of
            (LitB True, _) -> pure a
            (_, LitB True) -> pure b
            (LitB False, _) -> pure b
            (_, LitB False) -> pure a
            _ -> new TBool (Or a b)
      per <- forM (zip3 (zip rows enders) (cWithin cur) (cPlace cur)) \(((len, open, _), es), within, j) -> do
        valid0 <- andIn env pl r (last within) open
        ended <- foldM orIn (LitB False) (map Var es)
        valid <- case ended of
          LitB False -> pure valid0
          _ -> new TBool (Not ended) >>= andIn env pl r valid0
        -- (a row with no last slot has as many left wherever it is at)
        left <- if len == Lit endless then pure len else new TWord (Apply dropL [len, j])
        rest <- case valid of
          LitB True -> pure left
          LitB False -> pure (Lit 0)
          _ -> new TWord (Select valid left (Lit 0))
        first <- new TBool (Eq j (Lit 0))
        pure (valid0, rest, first)
      -- (a side is done when its outermost level has no row left)
      done <- forM (cOwn cur) \own -> new TBool (Not (head own))
      -- The piece, over the tree: of loops combined as far as the shorter
      -- (or as of one length), the least that one has left, and they are
      -- done when one is; as far as the longer, the least of those not
      -- done, and done when all are.
      --
      -- (The third: whether it has no length, its rows ending where a
      -- takeThrough of their own does. Combined as far as the shorter
      -- with loops that have one, such a loop that is done doesn't end
      -- the others: they go on to their length, with nothing of it in
      -- their slots, as any loop with no last slot that has ended.)
      let walk = \case
            TLeaf i ->
              pure
                ( (\(_, rest, _) -> rest) (per !! i),
                  done !! i,
                  case hads !! i of
                    Just h -> Just (Var h)
                    -- (no length, and nothing ends it: never out of the way)
                    Nothing | opens !! i -> Just (LitB True)
                    Nothing -> Nothing
                )
            TNode how kids -> do
              rs <- mapM (walk . snd) kids
              let sizedOnes = [(x, d) | (x, d, Nothing) <- rs]
                  openOnes = [(x, d, h) | (x, d, Just h) <- rs]
              case (how, rs) of
                (_, []) -> bug "sides combined, of no sides"
                (Longer, (x, d, _) : more) -> do
                  bounded <- forM ((x, d) : [(x', d') | (x', d', _) <- more]) \(rest, dn) -> new TWord (Select dn (Lit endless) rest)
                  least0 <- foldM least (head bounded) (drop 1 bounded)
                  allDone <- foldM (andIn env pl r) d [d' | (_, d', _) <- more]
                  rest <- new TWord (Select allDone (Lit 0) least0)
                  pure (rest, allDone, Nothing)
                (_, _) | (x, d) : more <- sizedOnes, not (null openOnes) -> do
                  -- (done, having been at a row: out of the way. Done with
                  -- no rows: of length none, which ends the others)
                  gone <- forM openOnes \(_, dn, h) -> andIn env pl r dn h
                  never <- forM openOnes \(_, dn, h) -> new TBool (Not h) >>= andIn env pl r dn
                  others <- forM (zip openOnes gone) \((rest, _, _), g) -> new TWord (Select g (Lit endless) rest)
                  rest <- foldM least x (map fst more ++ others)
                  dn <- foldM orIn d (map snd more ++ never)
                  pure (rest, dn, Nothing)
                (_, (x, d, o) : more) -> (,,o) <$> foldM least x [x' | (x', _, _) <- more] <*> foldM orIn d [d' | (_, d', _) <- more]
      (piece, finished, _) <- walk (cTree cur)
      -- (every side at a row with no last slot: the piece has none, and
      -- the loop over its slots leaves where a takeThrough cuts it. There
      -- is nothing after it.)
      -- (With a row that a takeThrough of its own ends, the piece is cut
      -- there, and the next row follows.)
      unbounded <- new TBool (Lt (Lit (endless - 1)) piece)
      ending <- if anyCut then pure finished else new TBool (Or finished unbounded)
      -- (how far the cursors go: the piece, or, of one that can be cut,
      -- the slots it ran, known after its loop)
      let step = maybe piece Var ran
          r1 = if anyCut then r + 1 else r
          new1 t e = letIn env pl r1 t e
      stuck <- new TBool (Eq piece (Lit 0))
      -- A side at the end of a row (or at a row that isn't one of its
      -- level's) goes on: the deepest level whose row, and every one
      -- above, is its level's own goes to its next row, and the levels
      -- below start again.
      nexts <- forM (zip3 (zip3 (cRow cur) (cFresh cur) (cPlace cur)) per (zip (cOwn cur) (cWithin cur))) \((rowsAt, freshAt, j), (_, rest, _), (own, within)) -> do
        atEnd <- new TBool (Eq rest (Lit 0))
        base <- andIn env pl r stuck atEnd
        let m = length rowsAt
        advs <- forM [0 .. m - 1] \l -> do
          here <- andIn env pl r base (within !! l)
          if l == m - 1 then pure here else new TBool (Not (own !! (l + 1))) >>= andIn env pl r here
        resets <- forM [0 .. m - 1] \l -> foldM orIn (LitB False) (take l advs)
        moved <- foldM orIn (LitB False) advs
        levels <- forM (zip3 (zip rowsAt freshAt) advs resets) \((row, fr), adv, reset) -> do
          row1 <- new TWord (Add row (Lit 1))
          kept <- case reset of
            LitB False -> pure row
            _ -> new TWord (Select reset (Lit 0) row)
          row' <- new TWord (Select adv row1 kept)
          fr' <- orIn adv reset
          pure [(row, row'), (fr, fr')]
        j1 <- new1 TWord (Add j step)
        j' <- new1 TWord (Select moved (Lit 0) j1)
        pure (concat levels ++ [(j, j')])
      pos' <- new1 TWord (Add (cPos cur) step)
      emit pl r1 (Next (concat nexts ++ [(cPos cur, pos')])) []
      forM_ (zip hads per) \(mh, (valid0, _, _)) -> forM_ mh \h -> do
        h' <- orIn (Var h) valid0
        emit pl r (Next [(Var h, h')]) []
      u <- fresh env
      emit pl r (Until ending) [u]
      emit pl r (Leave (Var u) ending 0) []
      -- Whether a side has slots in a piece: every side has, of loops
      -- combined as far as the shorter. Else: it isn't done, and neither
      -- is a loop it is combined with as far as the shorter.
      let live = \case
            TLeaf i -> new TBool (Not (done !! i))
            TNode how kids -> do
              ls <- mapM (live . snd) kids
              case ls of
                [] -> bug "sides combined, of no sides"
                l0 : more -> foldM (if how == Longer then orIn else andIn env pl r) l0 more
          masksIn gate = \case
            TLeaf i -> do
              mine <- new TBool (Not (done !! i))
              (\m -> [(i, m)]) <$> andIn env pl r gate mine
            node@(TNode how kids) -> do
              gate' <- if how == Longer then pure gate else live node >>= andIn env pl r gate
              concat <$> mapM (masksIn gate' . snd) kids
      masks <-
        if hasLonger (cTree cur) || anyCut
          then map snd . sortOn fst <$> masksIn (LitB True) (cTree cur)
          else pure (map (const (LitB True)) per)
      modifyIORef' (eCursors env) (IM.insert (bId pl) cur {cTail = Just ([len | (len, _, _) <- rows], masks, [f | (_, _, f) <- per], piece, r)})
      pure (piece, r)

sizedOwn :: Env -> BlockB -> Int -> [L] -> IO (Int, IO (Atom V, Atom V, [(Int, (Atom V, Atom V))]))
sizedOwn env pb c ls = do
  tree <- lengths c
  let q = maximum (0 : map lRound (ls ++ leaves tree))
  pure (q, build q tree)
  where
    -- the lengths a space's loop is made from: its own loops', or those
    -- of the two spaces it combines
    lengths s0 = do
      s <- find env s0
      shapeOf env s >>= \case
        Zip how x y -> Both how s <$> lengths x <*> lengths y
        Copy x l -> Beneath s <$> lengths x <*> traverse (\n -> lowerIn env n pb) l
        Clamp x o -> do
          -- (the other loop's lengths: values of the block this one's
          -- loop is in the loop of)
          outer <- maybe (bug "a cut level in the program's block") pure (bParent pb)
          os <- expandsOf env o
          -- ('derive' makes a cut level only beside such a loop)
          when (null os) (bug "a cut level beside a loop with no length of its own")
          ls' <- forM os \e -> case nodeOp e of
            Expand y -> lowerIn env y outer
            Naturals -> pure (L [Lit endless] (LitB True) (VWord (Just WNat)) 0)
            _ -> bug "a cut level beside a loop that is neither an expand's nor the numbers'"
          -- (taken to be ready when this block's loop starts)
          when (any ((> bRound pb) . lRound) ls') refuse
          Short s o <$> lengths x <*> pure ls'
        Wide -> pure (Own' s [L [Lit endless] (LitB True) (VWord (Just WNat)) 0])
        Own es ->
          fmap (Own' s) . forM es $ \e -> case nodeOp e of
            Expand x -> lowerIn env x pb
            -- (no last slot: a loop that only a Leave ends)
            Naturals -> pure (L [Lit endless] (LitB True) (VWord (Just WNat)) 0)
            _ -> error "Loop.IR.Lower: a space's loop is not an expand's"
        -- (its nodes are in other spaces' loops: it has no loop to size)
        Flat _ -> error "Loop.IR.Lower: the length of a flattened space's loop"
        Pieces {} -> error "Loop.IR.Lower: a loop over pieces, sized as a loop of its own"
        PieceSlots _ -> error "Loop.IR.Lower: a piece's slots, sized as a loop of its own"
    leaves = \case
      Own' _ ls -> ls
      Both _ _ x y -> leaves x ++ leaves y
      Beneath _ x l -> maybe [] pure l ++ leaves x
      Short _ _ x _ -> leaves x
    -- a loop's length and whether a slot has a segment, in round q of the
    -- parent, and those of each space it is made from
    build q = \case
      -- every loop of the space has the same lengths: the first's are
      -- the loop's, the others' are checked against them
      Own' s ls -> case ls of
        [] -> bug "a loop of its own with no length"
        l0 : rest -> do
          len0 <- word l0
          forM_ rest \l -> do
            len <- word l
            unless (len == len0 && lPresent l == lPresent l0) do
              sameLen <- if len == len0 then pure (LitB True) else letIn env pb q TBool (Eq len len0)
              -- (both present, or neither)
              sameOpen <-
                if lPresent l == lPresent l0
                  then pure (LitB True)
                  else do
                    a <- letIn env pb q TBool (And (lPresent l) (lPresent l0))
                    o <- letIn env pb q TBool (Or (lPresent l) (lPresent l0))
                    n <- letIn env pb q TBool (Not o)
                    letIn env pb q TBool (Or a n)
              ok <- andIn env pb q sameLen sameOpen
              emit pb q (Check (LitB True) ok) []
          pure (len0, lPresent l0, [(s, (len0, lPresent l0))])
      Both how s x y -> do
        (la, oa, sa) <- build q x
        (lb, ob, sb) <- build q y
        (len, open) <- case how of
          -- a segment where both have one, as long as the shorter
          Shorter -> (,) <$> least la lb <*> andIn env pb q oa ob
          -- a segment where either has one, as long as the longer (a
          -- side with none: of no slots)
          Longer -> do
            la' <- orZero oa la
            lb' <- orZero ob lb
            (,) <$> most la' lb' <*> orIn oa ob
          -- a segment where both have one of the same length
          Exact -> do
            same <- equal la lb
            (la,) <$> (andIn env pb q oa ob >>= andIn env pb q same)
        pure (len, open, (s, (len, open)) : sa ++ sb)
      -- a flattened loop's segment, as far as the other loops' lengths
      -- from where it starts in the flattened segment (the sizes of the
      -- segments before it: a running sum)
      Short s o x others -> do
        (full, open, sides0) <- build q x
        -- (the other loop's own length, where it has one loop)
        let sides = sides0 ++ [(o, (n, lPresent l)) | [l] <- [others], [n] <- [lWords l]]
        when (full == Lit endless) (bug "a cut level of rows with no last slot")
        add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
        dropL <- maybe (bug "no plan for Nat.drop") pure =<< lamNatDrop
        size <- case open of
          LitB True -> pure full
          _ -> letIn env pb q TWord (Select open full (Lit 0))
        through <- fresh env
        emit pb q (Scan (Total [add] [Lit 0] [size] (LitB True) [] 0 Nothing Nothing)) [through]
        start <- letIn env pb q TWord (Apply dropL [Var through, size])
        modifyIORef' (eStarts env) (Map.insert (bId pb, s) start)
        (len, open') <-
          foldM
            ( \(len, o) l -> do
                n <- word l
                o' <- andIn env pb q o (lPresent l)
                if n == Lit endless
                  then pure (len, o')
                  else do
                    left <- letIn env pb q TWord (Apply dropL [n, start])
                    lt <- letIn env pb q TBool (Lt len left)
                    len' <- letIn env pb q TWord (Select lt len left)
                    pure (len', o')
            )
            (full, open)
            others
        pure (len, open', (s, (len, open')) : sides)
      -- the root's length, and a segment where the loop has a slot
      Beneath s x l -> do
        (len, open0, sides) <- build q x
        open <- maybe (pure open0) (andIn env pb q open0 . lPresent) l
        pure (len, open, (s, (len, open)) : sides)
      where
        least a b
          | a == b = pure a
          | a == Lit endless = pure b
          | b == Lit endless = pure a
          | Lit m <- a, Lit n <- b = pure (Lit (min m n))
          | otherwise = letIn env pb q TBool (Lt a b) >>= \lt -> letIn env pb q TWord (Select lt a b)
        most a b
          | a == b = pure a
          | a == Lit endless || b == Lit endless = pure (Lit endless)
          | a == Lit 0 = pure b
          | b == Lit 0 = pure a
          | Lit m <- a, Lit n <- b = pure (Lit (max m n))
          | otherwise = letIn env pb q TBool (Lt a b) >>= \lt -> letIn env pb q TWord (Select lt b a)
        orZero o l = case o of
          LitB True -> pure l
          LitB False -> pure (Lit 0)
          _ -> letIn env pb q TWord (Select o l (Lit 0))
        orIn a b = case (a, b) of
          (LitB True, _) -> pure a
          (_, LitB True) -> pure b
          (LitB False, _) -> pure b
          (_, LitB False) -> pure a
          _ | a == b -> pure a
          _ -> letIn env pb q TBool (Or a b)
        equal a b
          | a == b = pure (LitB True)
          | Lit _ <- a, Lit _ <- b = pure (LitB False)
          | otherwise = letIn env pb q TBool (Eq a b)
    word l = case lWords l of
      [w] -> pure w
      _ -> bug "a length of more than one word"

-- | What a space's loop is as long as: its own loops' lengths (nodes of
-- its parent, lowered), or two spaces' combined.
data Lengths
  = Own' Int [L]
  | Both How Int Lengths Lengths
  | -- | a space's, under a loop's slots: the loop's value in the parent
    Beneath Int Lengths (Maybe L)
  | -- | a flattened loop's deepest level's, cut short by other loops: their
    -- lengths, values of the block two out
    Short Int Int Lengths [L]

-- | Whether a slot of a block is one of a space the block's is combined
-- from: every slot of the shorter of two segments, or of two of one
-- length, is a slot of both; a slot of the longer is one of a side that
-- has a segment there, of more slots than the slot's number. What
-- makes a slot of a space (an expand's numbers, @Loop.nats@'s, the
-- numbers @Loop.index@ gives) is present only where this is true, so
-- nothing of the shorter side is read past its end.
maskOf :: Env -> BlockB -> Int -> IO (Atom V)
maskOf env b s0 = do
  s <- phys env s0
  IM.lookup s <$> readIORef (bMasks b) >>= \case
    Just m -> pure m
    Nothing -> do
      m <- pieceMask s >>= maybe (go s =<< find env (bSpace b)) pure
      m <$ modifyIORef' (bMasks b) (IM.insert s m)
  where
    -- in a piece's slots: whether the side a space is of has slots in the
    -- piece (the longer of the sides: a side that is done has none)
    pieceMask s = case bParent b of
      Just pl | s /= bSpace b -> do
        isPiece <- pieceSlots env (bSpace b)
        hasCursors <- IM.member (bId pl) <$> readIORef (eCursors env)
        if not (isPiece && hasCursors)
          then pure Nothing
          else do
            _ <- pieceOf env pl
            cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId pl) =<< readIORef (eCursors env)
            (_, masks, _, _, _) <- maybe (bug "a piece asked for before its loop over pieces has one") pure (cTail cur)
            hits <- forM (zip3 [0 :: Int ..] (cSides cur) masks) \(i, sd, m) -> (\ok -> [(i, sd, m) | ok]) <$> covers env (sdInner sd) s
            case concat hits of
              [] -> pure Nothing
              (i, sd, m) : _ -> do
                -- (and, of a side that is loops combined as far as the
                -- longer: below the length of the one the space is of)
                parts <- concat . take 1 . drop i . IM.findWithDefault [] (bId pl) <$> readIORef (eParts env)
                let within c0 = do
                      c <- find env c0
                      if c == s
                        then pure (LitB True)
                        else
                          shapeOf env c >>= \case
                            Copy x _ -> within x
                            Zip how x0 y0 -> do
                              x <- find env x0
                              y <- find env y0
                              inX <- covers env x s
                              inY <- covers env y s
                              if not (inX || inY)
                                then pure (LitB True)
                                else do
                                  let part = if inX then x else y
                                  rest <- within part
                                  case (how, lookup part parts) of
                                    (Longer, Just (len, open)) -> do
                                      below <-
                                        if len == Lit endless
                                          then pure (LitB True)
                                          else do
                                            i0 <- letIn env b 0 TWord Index
                                            place <- letIn env b 0 TWord (Add (cPlace cur !! i) i0)
                                            letIn env b 0 TBool (Lt place len)
                                      andIn env b 0 below open >>= andIn env b 0 rest
                                    (Longer, Nothing) -> refuse
                                    _ -> pure rest
                            _ -> pure (LitB True)
                inSide <- within (sdInner sd)
                Just <$> andIn env b 0 m inSide
      _ -> pure Nothing
    go s c
      | c == s = pure (LitB True)
      | c == 0 = pure (LitB True)
      | otherwise =
          shapeOf env c >>= \case
            -- (a copy of a space: as that space)
            Copy x _ -> go s =<< find env x
            Clamp x _ -> go s =<< find env x
            Own _ -> pure (LitB True)
            Wide -> pure (LitB True)
            Flat _ -> pure (LitB True)
            -- (the sides' masks are 'pieceMask''s)
            Pieces {} -> pure (LitB True)
            PieceSlots _ -> pure (LitB True)
            Zip how x0 y0 -> do
              x <- find env x0
              y <- find env y0
              inX <- covers env x s
              inY <- covers env y s
              if not (inX || inY)
                then pure (LitB True)
                else do
                  let side = if inX then x else y
                  rest <- go s side
                  case how of
                    Longer -> do
                      (len, open) <- maybe (bug "a combined loop that doesn't know a side's length") pure (IM.lookup side (bSides b))
                      within <-
                        if len == Lit endless
                          then pure (LitB True)
                          else do
                            i <- letIn env b 0 TWord Index
                            letIn env b 0 TBool (Lt i len)
                      andIn env b 0 within open >>= andIn env b 0 rest
                    _ -> pure rest

-- * Nodes

-- | What a block's memos are kept by: the block, and, in a loop over
-- pieces' block, the side being lowered for.
keyOf :: Env -> BlockB -> IO Int
keyOf env b = do
  pieces <- IM.member (bId b) <$> readIORef (eCursors env)
  side <- readIORef (eSide env)
  pure (bId b * 64 + (if pieces then maybe 0 (+ 1) side else 0))

-- | Something lowered for a side of a loop over pieces.
forSide :: Env -> Maybe Int -> IO a -> IO a
forSide env side act = do
  outer <- readIORef (eSide env)
  writeIORef (eSide env) side
  r <- act
  r <$ writeIORef (eSide env) outer

-- | Whether a slot is before a loop's end, in a block of the loop's
-- space, for a statement of round r: true at every slot but for what a
-- @takeThrough@ ends, and the loops made from it slot by slot. It matters
-- for a segment with no last slot, which is as long as the slots before
-- its end.
aliveIn :: Env -> Node Val -> BlockB -> Int -> IO (Atom V)
aliveIn env nd b r = case nodeOp nd of
  TakeThrough _ _ -> do
    _ <- lowerIn env nd b
    bk <- keyOf env b
    fromMaybe (LitB True) . Map.lookup (key nd, bk) <$> readIORef (eAlive env)
  Map _ x -> aliveIn env x b r
  Filter _ x -> aliveIn env x b r
  Somes x -> aliveIn env x b r
  G.Scan _ _ x -> aliveIn env x b r
  G.ScanLeft _ _ x -> aliveIn env x b r
  Read _ x -> aliveIn env x b r
  G.Search _ x -> aliveIn env x b r
  G.Index x -> aliveIn env x b r
  -- (the same slots, by another name)
  Under c _ -> aliveIn env c b r
  Flatten x -> aliveIn env x b r
  Spread _ t -> aliveIn env t b r
  Broadcast _ c -> aliveIn env c b r
  ZipWith _ x y -> both x y
  ZipExact _ x y -> both x y
  -- (worked out once for a block: what is kept is told by the one
  -- variable)
  AlignWith _ _ _ x y ->
    keyOf env b >>= \bk ->
      Map.lookup (key nd, bk) <$> readIORef (eAlive env) >>= \case
        Just a -> pure a
        Nothing -> do
          ax <- aliveIn env x b r
          ay <- aliveIn env y b r
          a <- case (ax, ay) of
            (LitB True, _) -> pure (LitB True)
            (_, LitB True) -> pure (LitB True)
            _ -> letIn env b r TBool (Or ax ay)
          bk <- keyOf env b
          a <$ modifyIORef' (eAlive env) (Map.insert (key nd, bk) a)
  -- (a loop combined into a longer one: before its own end)
  _ -> maskOf env b =<< spaceOf env nd
  where
    both x y = do
      ax <- aliveIn env x b r
      ay <- aliveIn env y b r
      andIn env b r ax ay

-- | A node's value in a block of its space.
lowerIn :: Env -> Node Val -> BlockB -> IO L
lowerIn env nd b = do
  side <- sideHere
  forSide env side do
    bk <- keyOf env b
    Map.lookup (key nd, bk) <$> readIORef (eMemo env) >>= \case
      Just l -> pure l
      Nothing -> do
        -- a node that needs itself: a space whose lengths are computed
        -- from a reduction over it (two expands zipped, one of the
        -- other's sums), which no loop can run; the generic path computes
        -- it in order
        busy <- Set.member (key nd, bk) <$> readIORef (eLowering env)
        when busy refuse
        modifyIORef' (eLowering env) (Set.insert (key nd, bk))
        l <- case eScalar env nd of
          Just v -> scalar v
          Nothing -> lowerNode env nd b
        modifyIORef' (eLowering env) (Set.delete (key nd, bk))
        modifyIORef' (eMemo env) (Map.insert (key nd, bk) l)
        pure l
  where
    -- the side this is lowered for: none in a piece's slots (its nodes
    -- say whose they are); else the one being lowered for, or the one
    -- the block (a loop in a loop over pieces' block) was made for, or,
    -- in the loop over pieces' block itself, the first whose rows the
    -- node is of
    sideHere = do
      inPiece <- if bSpace b == 0 then pure False else pieceSlots env (bSpace b)
      outer <- readIORef (eSide env)
      cs <- readIORef (eCursors env)
      tags <- readIORef (eKidSide env)
      let made blk
            | IM.member (bId blk) cs = Nothing
            | Just i <- IM.lookup (bId blk) tags = Just i
            | otherwise = bParent blk >>= made
      case (inPiece, outer, made b, IM.lookup (bId b) cs) of
        (True, _, _, _) -> pure Nothing
        (_, Just _, _, _) -> pure outer
        (_, _, Just i, _) -> pure (Just i)
        (_, _, _, Just cur) -> do
          sp <- spaceOf env nd
          hits <- forM (zip [0 ..] (cSides cur)) \(i, sd) -> (\oks -> [i | or oks]) <$> mapM (\r -> covers env r sp) (sdRows sd)
          pure (case concat hits of i : _ -> Just i; [] -> Nothing)
        _ -> pure Nothing
    -- a value the run has: its words are parameters
    scalar = \case
      Nothing -> pure (L [Lit 0] (LitB False) (VWord Nothing) 0)
      Just v -> case valueV v of
        Just sh -> do
          at <- niParams <$> info env nd
          pure (L [Var (pvar (at + i)) | i <- [0 .. shapeWidth (eraseV sh) - 1]] (LitB True) sh 0)
        _ -> refuse

-- | Each slot's number in the flattened segment, in the block of a
-- flattened loop's deepest level: its segment's start, which is the sizes
-- of the segments before it (a running sum in the enclosing block), and
-- its number there.
positionIn :: Env -> BlockB -> Int -> IO (Atom V)
positionIn env b over0 = do
  -- (in a piece's slots: the place in the combined loop's segment, which
  -- a side flattened any number of times is along from its start)
  inPiece <- if bSpace b == 0 then pure False else pieceSlots env (bSpace b)
  positionAt env b (if inPiece then 0 else over0)

positionAt :: Env -> BlockB -> Int -> IO (Atom V)
positionAt env b over =
  IM.lookup over <$> readIORef (bPosition b) >>= \case
    Just i -> pure i
    Nothing -> do
      pb <- maybe (bug "the program's block as a loop's") pure (bParent b)
      add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
      dropL <- maybe (bug "no plan for Nat.drop") pure =<< lamNatDrop
      let q = bRound b
      if bLen b == Lit endless
        then endlessFrom pb add
        else do
          size <- case bOpen b of
            LitB True -> pure (bLen b)
            open -> letIn env pb q TWord (Select open (bLen b) (Lit 0))
          through <- fresh env
          -- (a loop flattened more than once: the sum is carried over as many
          -- of the enclosing block's loops as the levels joined, less two)
          emit pb q (Scan (Total [add] [Lit 0] [size] (LitB True) [] over Nothing Nothing)) [through]
          start <- letIn env pb q TWord (Apply dropL [Var through, size])
          i0 <- letIn env b 0 TWord Index
          i <- letIn env b 0 TWord (Add start i0)
          i <$ modifyIORef' (bPosition b) (IM.insert over i)
  where
    -- Rows with no last slot: a row is as long as the slots before its
    -- loop leaves, which is known only once it has. So the rows' block is
    -- run a row at a time, with where the next row starts carried from
    -- row to row: the slots the rows before it ran. A loop flattened more
    -- than once: each level's block between carries it too, starting from
    -- the enclosing block's and giving that one the slots its rows ran.
    endlessFrom pb add = do
      let ups :: Int -> BlockB -> IO [BlockB]
          ups 0 blk = pure [blk]
          ups k blk = (blk :) <$> (maybe (bug "a flattened loop of more levels than loops") pure (bParent blk) >>= ups (k - 1))
      chain <- ups over pb
      -- (from the outermost in: each starts at the enclosing one's)
      starts <-
        foldM
          ( \above blk -> do
              v <- fresh env
              emit blk 0 (Carried 0 [(TWord, case above of [] -> Lit 0; (a : _) -> Var a)]) [v]
              pure (v : above)
          )
          []
          (reverse chain)
      ran <- fresh env
      -- (a count of the slots the loop runs: 'whole' says so, to what
      -- lets a loop leave)
      modifyIORef' (bCloses b) ((Fold (Total [add] [Lit 0] [Lit 1] (LitB True) [] 0 (Just (LitB True)) Nothing), [ran]) :)
      -- each block's count of the slots under one of its slots goes to its
      -- start, and, summed over its slots, to the enclosing block
      let up inner counted = \case
            [] -> pure ()
            (blk, start) : more -> do
              let q' = bRound inner + 1
              here <- case bOpen inner of
                LitB True -> pure counted
                open -> letIn env blk q' TWord (Select open counted (Lit 0))
              next <- letIn env blk q' TWord (Add (Var start) here)
              emit blk q' (Next [(Var start, next)]) []
              case more of
                [] -> pure ()
                _ -> do
                  total <- fresh env
                  modifyIORef' (bCloses blk) ((Fold (Total [add] [Lit 0] [here] (LitB True) [] 0 (Just (LitB True)) Nothing), [total]) :)
                  up blk (Var total) more
      up b (Var ran) (zip chain starts)
      i0 <- letIn env b 0 TWord Index
      i <- letIn env b 0 TWord (Add (Var (head starts)) i0)
      i <$ modifyIORef' (bPosition b) (IM.insert over i)

lowerNode :: Env -> Node Val -> BlockB -> IO L
lowerNode env nd b = case nodeOp nd of
  Scalar _ -> bug "a scalar the run wasn't given"
  Naturals ->
    numbers $
      besideOf nd >>= \case
        -- (beside a flattened loop: the numbers of its slots)
        True -> (\i -> L [i] (LitB True) nat 0) <$> positionIn env b 0
        False -> do
          i <- letIn env b 0 TWord Index
          p <- maskOf env b =<< spaceOf env nd
          pure (L [i] p nat 0)
  -- the node of an expand is its slots' numbers
  Expand x ->
    numbers $
      besideOf nd >>= \case
        -- (beside a flattened loop: the numbers of that loop's slots, as
        -- far as this one's length, which is a value two blocks out)
        True -> do
          i <- positionIn env b 0
          outer <- maybe (bug "a loop beside a flattened one, not two loops in") pure (bParent b >>= bParent)
          len <- lowerIn env x outer
          unless (readyFor b outer len) refuse
          -- (the block's loop stops at this loop's length)
          cut <-
            shapeOf env (bSpace b) <&> \case
              Clamp {} -> True
              _ -> False
          unless cut refuse
          pure (L [i] (lPresent len) nat 0)
        False -> do
          i <- letIn env b 0 TWord Index
          p <- maskOf env b =<< spaceOf env nd
          pure (L [i] p nat 0)
  -- (a number at every slot of its loop's space. A segment with no last
  -- slot is its loop's slots before the loop's end, so it ends where the
  -- loop does; one with a length has every slot)
  G.Index x -> placed x $ do
    l <- here x
    levels <- levelsOf env =<< spaceOf env x
    beside <- besideOf x
    i <- case levels of
      [_] | not beside -> letIn env b (lRound l) TWord Index
      -- a slot of a flattened loop, or of a loop beside one: its number
      -- in the flattened segment
      _ | beside -> positionIn env b 0
      -- (more levels as one: the sum is carried over the loops between)
      _ -> positionIn env b (length levels - 2)
    p0 <- maskOf env b =<< spaceOf env x
    -- (a flattened loop combined with another: a slot is the node's as
    -- far as the other's length, which the other's own numbers say)
    p <- andIn env b (lRound l) p0 =<< besideMask =<< spaceOf env x
    open <- openEnded
    p' <-
      if open
        then andIn env b (lRound l) p =<< aliveIn env x b (lRound l)
        else pure p
    pure (L [i] p' nat (lRound l))
  Read arr x -> do
    l <- here x
    i <- one l
    k <- P.kind arr
    a <- avar . niArray <$> info env nd
    let r = lRound l
    n <- letIn env b r TWord (Size a)
    ok <- letIn env b r TBool (Lt i n)
    emit b r (Check (lPresent l) ok) []
    v <- letIn env b r TWord (Load a i)
    pure (L [v] (lPresent l) (VWord (Just (kindTy k))) r)
  -- (a search reads its array wherever the value is, and cannot fail)
  G.Search _ x -> do
    l <- here x
    q <- one l
    a <- avar . niArray <$> info env nd
    v <- letIn env b (lRound l) TWord (Search a q)
    pure (L [v] (lPresent l) nat (lRound l))
  Map f x -> do
    l <- here x
    (sh, ws) <- planned f [l] (lRound l)
    pure (L ws (lPresent l) sh (lRound l))
  ZipWith f x y -> zipped f x y
  -- (in one space, which the space's 'Check' has said: a zipWith; where
  -- the lengths differ the program is abandoned, and the generic path
  -- leaves the parent gaps)
  ZipExact f x y -> zipped f x y
  Filter f x -> do
    l <- here x
    keep <- test f l (lRound l)
    p <- andIn env b (lRound l) (lPresent l) keep
    pure l {lPresent = p}
  -- each segment up to the first slot that passes, and that one. A count
  -- of the passes so far (at the slot, with it) is the pass itself only
  -- where none came before
  TakeThrough f x -> do
    side <- sideOf x
    -- (along a side's row that it ends, in a piece's slots: below)
    -- (Just: whether the row goes on past this one's cut)
    ender <- case (side, bParent b) of
      (Just (_, i, Nothing), Just pl) ->
        (Map.lookup (bId pl, i) <$> readIORef (eEnded env)) <&> \case
          Just (_, ts, longer) | key nd `elem` map key ts -> Just longer
          _ -> Nothing
      _ -> pure Nothing
    carried <- case side of
      -- (the row ends at its cut: nothing has passed in the row's pieces
      -- before this one)
      _ | ender == Just False -> pure 0
      Just _ -> pure 1
      Nothing -> carriedBy x
    l <- here x
    let r = lRound l
    hit <- test f l r
    passed <- andIn env b r (lPresent l) hit
    c <- fresh env
    first <- case side of
      -- along a side's rows, in the loop over pieces: whether a row
      -- before this one passed, and whether this one does, carried from
      -- slot to slot and worked out at a row's first slot
      Just (cur, i, Just lv) -> do
        let fr = cFresh cur !! i !! lv
        prior <- fresh env
        mine <- fresh env
        over <- persistOf env b
        emit b 0 (Carried over [(TBool, LitB False), (TBool, LitB False)]) [prior, mine]
        -- (at the first row of the level's segment, nothing has passed)
        atFirst <- letIn env b r TBool (Eq (cRow cur !! i !! lv) (Lit 0)) >>= andIn env b r fr
        going <- letIn env b r TBool (Not atFirst)
        prior0 <- andIn env b r going (Var prior)
        mine0 <- andIn env b r going (Var mine)
        left <- andIn env b r fr mine0
        priorNow <- letIn env b r TBool (Or prior0 left)
        hitNow <- andIn env b r fr passed
        stays <- letIn env b r TBool (Not fr) >>= andIn env b r mine0
        mineNow <- letIn env b r TBool (Or hitNow stays)
        emit b r (Next [(Var prior, priorNow), (Var mine, mineNow)]) []
        letIn env b r TBool (Not priorNow)
      _ ->
        if carried == 0
          then Var c <$ emit b r (Until passed) [c]
          else do
            -- along a flattened loop: the passes so far, counted from one
            -- segment into the next, are the slot's own pass only up to
            -- the first
            add <- maybe (bug "no plan for Nat.+") pure =<< lamNatAdd
            w <- letIn env b r TWord (ToWord passed)
            -- (along a side's row, in a piece's slots: it starts again
            -- with the row)
            again <- case side of
              Just (cur, i, Nothing) -> (\(_, _, firsts, _, _) -> Just (firsts !! i)) <$> maybe (bug "a piece asked for before its loop over pieces has one") pure (cTail cur)
              _ -> pure Nothing
            -- (and, where the loop over pieces is under another loop's
            -- slots, from one of those to the next: the row goes on)
            along <- case (side, bParent b) of
              (Just (_, _, Nothing), Just pl) -> (carried +) <$> persistOf env pl
              _ -> pure carried
            emit b r (ScanLeft (Total [add] [Lit 0] [w] (LitB True) [] along Nothing again)) [c]
            letIn env b r TBool (Eq (Var c) w)
    -- before the loop's end: before its loop's, and no slot before this
    -- one has passed. (A slot that holds a value is before its loop's
    -- end, so the values kept are the ones at such slots.)
    alive <- andIn env b r first =<< aliveIn env x b r
    bk <- keyOf env b
    modifyIORef' (eAlive env) (Map.insert (key nd, bk) alive)
    kept <- andIn env b r (lPresent l) alive
    -- (a loop can leave at its own cut: one carried from segment to
    -- segment has every loop run on)
    -- (a loop can leave at its cut. A count carried from segment to
    -- segment says so in the segments after the cut's too. Not along a
    -- side's rows, in a loop over pieces.)
    case (side, ender) of
      (Just (_, _, Just _), _) -> pure ()
      -- (along a side's row that it can end, in a piece's slots: where
      -- the row ends is worked out from every such takeThrough, when the
      -- block is made)
      (_, Just _) -> modifyIORef' (eCutAt env) (Map.insert (bId b, key nd) (first, passed, r))
      _ -> emit b r (Cut (if carried == 0 then Var c else first) passed alive carried) []
    pure l {lPresent = kept}
  -- in one space (the space's 'Check' has said so): each of the three
  -- functions on every slot, and the one for what is present selected.
  -- (A function that fails on a slot it isn't selected for abandons the
  -- program, and the generic path, which doesn't apply it there, runs.)
  AlignWith fl fr fb x y -> do
    lx <- here x
    ly <- here y
    let r = max (lRound lx) (lRound ly)
    (shL, wl, nl) <- plannedAt 0 fl [lx] r
    (shR, wr, nr) <- plannedAt nl fr [ly] r
    (shB, wb, _) <- plannedAt (nl + nr) fb [lx, ly] r
    unless (eraseV shL == eraseV shR && eraseV shL == eraseV shB) refuse
    sh <- maybe refuse pure (joinV shL shR >>= joinV shB)
    -- (a select of one atom either way is that atom: orElse, whose both
    -- is its left, is one select)
    let select c t f
          | t == f = pure t
          | otherwise = case c of
              LitB True -> pure t
              LitB False -> pure f
              _ -> letIn env b r TWord (Select c t f)
    ws <- forM (zip3 wl wr wb) \(u, v, w) -> do
      -- both where the right is present, else the left; that where the
      -- left is present, else the right
      inner <- select (lPresent ly) w u
      select (lPresent lx) inner v
    p0 <- case (lPresent lx, lPresent ly) of
      (LitB True, _) -> pure (LitB True)
      (_, LitB True) -> pure (LitB True)
      (px, py) -> letIn env b r TBool (Or px py)
    -- (where both loops have ended, so has this one: a loop with no last
    -- slot can leave there)
    alive <- aliveIn env nd b r
    p <- case alive of
      LitB _ -> pure p0
      _ -> do
        ended <- letIn env b r TBool (Not alive)
        emit b r (Cut alive ended alive 0) []
        andIn env b r alive p0
    pure (L ws p sh r)
  -- an Optional's Some field, present where the tag is Some's
  Somes x -> do
    l <- here x
    let r = lRound l
    case (lShape l, lWords l) of
      (VSum ty cs, tag : fields)
        | ty == TT.typeTag TT.someTag,
          Just [fv] <- lookup someC cs,
          f0 : _ <- sumLayout cs -> do
            -- (Some's field is the first of the fields' places)
            unless (eraseV f0 == eraseV fv) refuse
            isSome <- letIn env b r TBool (Eq tag (Lit someC))
            p <- andIn env b r (lPresent l) isSome
            pure (L (take (shapeWidth (eraseV fv)) fields) p fv r)
      _ -> refuse
  -- a parent's value in each of its segment's slots: the enclosing
  -- block's variables, used here
  Broadcast p c -> do
    lc <- here c
    (pb, _) <- outTo 1 (spaceOf env p) =<< maybe (bug "a broadcast in the program's block") pure (bParent b)
    -- (in a loop over pieces: the row of the side the second loop is of)
    whose <- fmap (\(_, i, _) -> i) <$> sideOf c
    lp <- maybe id (forSide env . Just) whose (lowerIn env p pb)
    -- (a value of a block further out than the enclosing one is taken to
    -- be ready when this loop starts: one of the first round is)
    unless (readyFor b pb lp) refuse
    -- (in a piece's slots, of the shorter of the sides: every side is at
    -- a row of its own there, so "the row is one of the side's" is true)
    rows <- IM.lookup (bId pb) <$> readIORef (eCursors env)
    -- (unless a side can be done before the others: one whose rows end
    -- where a takeThrough of their own does)
    cutSides <- IM.member (bId pb) <$> readIORef (eRan env)
    let parent = case rows of
          Just cur | not (hasLonger (cTree cur)), not cutSides, lPresent lp `elem` concat (cWithin cur) -> LitB True
          _ -> lPresent lp
    pr <- andIn env b (lRound lc) parent (lPresent lc)
    pure (L (lWords lp) pr (lShape lp) (lRound lc))
  -- a slot's value in every slot below it: the variables of the block
  -- that many levels out, used here. A scalar's: the program's block's.
  -- (A scalar of a flatMap's function is a slot of the flatMap's loop.)
  Spread s t -> do
    lt <- here t
    ss <- spaceOf env s
    (sb, k) <- if ss == 0 then pure (eTop env, 0 :: Int) else outTo 0 (pure ss) b
    whose <- fmap (\(_, i, _) -> i) <$> sideOf t
    ls <- maybe id (forSide env . Just) whose (lowerIn env s sb)
    unless (ss == 0 || readyFor b sb ls) refuse
    let r = if ss /= 0 && k == 0 then max (lRound lt) (lRound ls) else lRound lt
    pr <- andIn env b r (lPresent ls) (lPresent lt)
    pure (L (lWords ls) pr (lShape ls) r)
  -- a root under a loop's slots: the root's nodes, in this loop
  Under c _ -> here c
  -- the node's slots, in the loops they were in: what reads it knows
  -- they are one segment (its space says so)
  Flatten x -> here x
  -- unit where a slot has a segment: what the loop over the segments
  -- would be told
  Parents x -> do
    -- (a flattened loop combined with another has a segment where both
    -- have: not worked out here)
    sx <- find env =<< spaceOf env x
    pieced <- pieceSlots env =<< phys env sx
    combined <- (&&) <$> isJoined env sx <*> (isJust <$> zipOf env sx)
    -- (a loop over pieces has a segment where its sides have; a
    -- flattened loop cut by a loop beside it, where that loop has too)
    beside <- if combined && not pieced then sidesOpen sx else pure (LitB True)
    -- (of a flattened loop: the outermost of the loops it is in)
    c <-
      (levelsOf env =<< spaceOf env x) >>= \case
        s : _ -> pure s
        [] -> bug "a space of no levels"
    (q, measure) <- sized env b c []
    (_, open0, _) <- measure
    open <- andIn env b q open0 beside
    pure (L [] open (VTuple []) q)
  G.Scan z f x -> total True (\t -> Scan t) z f x
  G.ScanLeft z f x -> total False (\t -> ScanLeft t) z f x
  G.Reduce z f x -> close True Reduce z f x
  G.Fold z f x -> close False Fold z f x
  _ -> bug "a result of a run, as a loop's node"
  where
    nat = VWord (Just WNat)
    someC = TT.maskTags TT.someTag
    here x = lowerIn env x b
    -- whether the block's loop is over segments with no last slot: by its
    -- length, or, for a piece's slots, by its sides' rows (the shorter of
    -- the sides has none if no side has; the longer, if some side has)
    openEnded
      | bLen b == Lit endless = pure True
      | otherwise = case bParent b of
          Just pl -> do
            isPiece <- pieceSlots env (bSpace b)
            IM.lookup (bId pl) <$> readIORef (eCursors env) >>= \case
              Just _ | isPiece -> do
                _ <- pieceOf env pl
                cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId pl) =<< readIORef (eCursors env)
                (lens, _, _, _, _) <- maybe (bug "a piece asked for before its loop over pieces has one") pure (cTail cur)
                let none = [len == Lit endless || (not (null (sdRows sd)) && n == Lit endless) | (sd, len, (n, _)) <- zip3 (cSides cur) lens (cOuter cur)]
                    endlessIn = \case
                      TLeaf i -> none !! i
                      TNode how kids -> (if how == Longer then or else and) (map (endlessIn . snd) kids)
                pure (endlessIn (cTree cur))
              _ -> pure False
          Nothing -> pure False
    -- For a node of a side of a loop over pieces, lowered in that loop's
    -- block (the side's rows: True) or in its inner loop (the side's
    -- slots: False): the cursors and which side.
    sideOf x = do
      s <- spaceOf env x
      cs <- readIORef (eCursors env)
      let firstM = \case
            [] -> pure Nothing
            (i, c) : more -> covers env c s >>= \ok -> if ok then pure (Just i) else firstM more
      if s == 0
        then pure Nothing
        else case IM.lookup (bId b) cs of
          Just cur -> do
            -- (of the side being lowered for, if its rows have the node)
            mine <- readIORef (eSide env)
            let rowsOf = [((i, lv), r) | (i, sd) <- zip [0 :: Int ..] (cSides cur), (lv, r) <- zip [0 :: Int ..] (sdRows sd)]
            fmap (\(i, lv) -> (cur, i, Just lv)) <$> firstM ([x | x@((i, _), _) <- rowsOf, Just i == mine] ++ rowsOf)
          Nothing -> case bParent b of
            Just pl | IM.member (bId pl) cs -> do
              isPiece <- pieceSlots env (bSpace b)
              mine <- (== bSpace b) <$> phys env s
              -- (a flattened side's own nodes are along its whole
              -- segment, which is the combined loop's from its start: as
              -- the combined loop's nodes)
              whole <- isJoined env s
              if not isPiece || mine || whole
                then pure Nothing
                else do
                  _ <- pieceOf env pl
                  cur <- maybe (bug "a loop over pieces with no cursors") pure . IM.lookup (bId pl) =<< readIORef (eCursors env)
                  fmap (\(i, _) -> (cur, i, Nothing)) <$> firstM [((i, 0), sdInner sd) | (i, sd) <- zip [0 :: Int ..] (cSides cur)]
            _ -> pure Nothing
    -- a slot's number in a side's segment, and whether the slot is one
    -- of the side's: the side's row (in the loop over pieces), or its
    -- place in the row (in a piece's slots)
    placeOf (cur, i, level) r
      | Just lv <- level = pure (cRow cur !! i !! lv, cWithin cur !! i !! lv)
      | otherwise = do
          (_, masks, _, _, _) <- maybe (bug "a piece asked for before its loop over pieces has one") pure (cTail cur)
          i0 <- letIn env b r TWord Index
          p <- letIn env b r TWord (Add (cPlace cur !! i) i0)
          pure (p, masks !! i)
    numbers other =
      sideOf nd >>= \case
        Just side@(_, _, level) -> do
          (p, m) <- placeOf side 0
          -- (in a piece's slots, of a side that is loops combined as far
          -- as the longer: only below the node's own loop's length)
          m' <- if isNothing level then maskOf env b =<< spaceOf env nd else pure m
          pure (L [p] m' nat 0)
        Nothing -> other
    placed x other =
      sideOf x >>= \case
        Just side -> do
          l <- here x
          (\(p, m) -> L [p] m nat (lRound l)) <$> placeOf side (lRound l)
        Nothing -> other
    -- how many loops out what runs along a node's segment starts again:
    -- 0, but along a flattened loop's, where it carries on from one loop
    -- to the next (one level of that: the backends' limit)
    carriedBy x = do
      beside <- besideOf x
      (levelsOf env =<< spaceOf env x) >>= \case
        -- (a loop beside a flattened one runs along that one's loops)
        [_] -> pure (if beside then 1 else 0 :: Int)
        -- (as many loops out as the levels joined, less one: what the
        -- backends are told the segments of)
        ls | length ls <= 17 -> pure (length ls - 1)
        _ -> refuse
    -- whether each loop that a flattened one is combined with, into a
    -- space, has a segment: a value of this block
    sidesOpen s0 = do
      s <- find env s0
      flat <- isJoined env s
      zipOf env s >>= \case
        Just (_, x, y) | flat -> do
          ox <- sidesOpen x
          oy <- sidesOpen y
          andIn env b 0 ox oy
        _ -> do
          isFlat <- isJoined env s
          if isFlat
            then pure (LitB True)
            else do
              es <- expandsOf env s
              foldM
                ( \acc e -> case nodeOp e of
                    Expand x -> andIn env b 0 acc . lPresent =<< lowerIn env x b
                    _ -> pure acc
                )
                (LitB True)
                es
    -- whether a node's slots are not this block's loop's: a loop combined
    -- with a flattened one, lowered in the flattened loop's block
    besideOf x = do
      s <- spaceOf env x
      if s == 0 then pure False else not <$> covers env (bSpace b) s
    -- where a space that a flattened loop is combined into has slots:
    -- below the length of each loop it is combined with
    besideMask s0 = do
      s <- find env s0
      flat <- isJoined env s
      zipOf env s >>= \case
        Just (_, x, y) | flat -> do
          mx <- besideMask x
          my <- besideMask y
          andIn env b 0 mx my
        _ -> do
          mine <- covers env (bSpace b) s
          if mine
            then pure (LitB True)
            else do
              -- (the block's loop stops at the other loop's length: a
              -- slot is the other's where the other has a segment)
              es <- expandsOf env s
              foldM (\acc e -> andIn env b 0 acc . lPresent =<< lowerIn env e b) (LitB True) es
    -- the block, this one or one further out, whose loop is over a space,
    -- and how many blocks out it is
    outTo k0 getS blk0 = do
      s <- getS
      let go k blk = do
            ok <- covers env (bSpace blk) s
            if ok then pure (blk, k :: Int) else maybe refuse (go (k + 1)) (bParent blk)
      go k0 blk0
    -- a test of a node's values: a Boolean
    test f0 l r =
      (normal f0 >>= lambdaTypedR [lShape l]) >>= \case
        Just (_, [lam]) -> case lamPassthrough lam of
          -- the Boolean is one of the argument's words
          Just j -> letIn env b r TBool (Truthy (lWords l !! j))
          Nothing
            | planBits (lamPlan lam) -> do
                caps <- capsOf 0 lam
                letIn env b r TBool (Apply lam (caps ++ lWords l))
            | otherwise -> refuse
        _ -> refuse
    one l = case lWords l of
      [w] -> pure w
      _ -> refuse
    zipped f x y = do
      lx <- here x
      ly <- here y
      let r = max (lRound lx) (lRound ly)
      (sh, ws) <- planned f [lx, ly] r
      p <- andIn env b r (lPresent lx) (lPresent ly)
      pure (L ws p sh r)
    -- a function of the nodes' values: an atom for each word of its
    -- result
    planned f0 ls r = (\(sh, ws, _) -> (sh, ws)) <$> plannedAt 0 f0 ls r
    -- the same, for a function whose captured numbers are the node's
    -- parameters after so many others (a node of several functions), and
    -- how many it captured
    plannedAt skip f0 ls r = do
      f <- normal f0
      (sh, lams) <- maybe refuse pure =<< lambdaTypedR (map lShape ls) f
      let args = concatMap lWords ls
      unless (length lams == shapeWidth (eraseV sh)) refuse
      baked <- niBaked <$> info env nd
      ws <- forM lams \lam -> do
        caps <- capsOf skip lam
        case lamPassthrough lam of
          Just j | j < length args -> pure (args !! j)
          -- a function that gives a number whatever its arguments: the
          -- number where it is a loop's length (part of the graph's
          -- shape), else a number of its code or one it captured
          _ | Just c <- baked, Just _ <- lamConstPart lam -> pure (Lit c)
          _ | Just (Right c) <- lamConstPart lam -> pure (Lit c)
          _ | Just (Left i) <- lamConstPart lam, i < length caps -> pure (caps !! i)
          _
            | planBits (lamPlan lam) -> do
                bit <- letIn env b r TBool (Apply lam (caps ++ args))
                letIn env b r TWord (ToWord bit)
            | otherwise -> letIn env b r TWord (Apply lam (caps ++ args))
      -- (a function that gives no word, the unit's, has no plan to say
      -- how many numbers it captured)
      pure (sh, ws, capturedCount f)
    -- the numbers a function captured: parameters, after so many others
    -- of the node
    capsOf skip lam = do
      at <- niParams <$> info env nd
      pure [Var (pvar (at + skip + i)) | i <- [0 .. length (lamCaps lam) - 1]]
    -- a function that combines an accumulator and an element, and the
    -- accumulator it starts from
    combining same z f0 l = do
      f <- normal f0
      Acc zsh zs zv <- maybe refuse pure (accOf f same (lShape l) z)
      when (same && eraseV (lShape l) /= zsh) refuse
      (rv, lams0) <- maybe refuse pure =<< lambdaTypedR [zv, if same then zv else lShape l] f
      -- (a Boolean of the accumulator is kept as a word)
      lams <- mapM lamWord lams0
      unless (eraseV rv == zsh && length lams == length zs) refuse
      -- the starting value's words are parameters (as the value itself
      -- has them: laid out here as the accumulator has them), then the
      -- function's captured numbers
      v0 <- maybe refuse pure (valueV z)
      at <- niParams <$> info env nd
      let w0 = shapeWidth (eraseV v0)
      start <- maybe refuse pure (relayout v0 zv [Var (pvar (at + i)) | i <- [0 .. w0 - 1]])
      caps <- case lams of
        lam : _ -> capsOf w0 lam
        [] -> pure []
      pure (zv, Total lams start (lWords l) (lPresent l) caps 0 Nothing Nothing)
    -- a running value along the segment
    total same mk z f x = do
      carried <- carriedBy x
      l <- here x
      (zv, t0) <- combining same z f l
      -- (a scan combines in an order of its own, by a slot's number in
      -- its segment, which the backends carry from one loop to the next;
      -- along a side's rows the order's state is written out: 'scanRows')
      let ordered = same && not (all (isJust . lamOrderless) (combine t0))
      side <- sideOf x
      case side of
        -- along a side's rows, in the loop over pieces: the running value
        -- is carried from slot to slot, and goes on at a row's first slot
        Just (cur, i, Just lv) -> do
          if ordered
            then scanRows cur i lv l zv t0
            else do
              let r = lRound l
              step <- andIn env b r (cFresh cur !! i !! lv) (lPresent l)
              carried' <- mapM (const (fresh env)) (initial t0)
              over <- persistOf env b
              emit b 0 (Carried over [(TWord, z0) | z0 <- initial t0]) carried'
              -- (at the first row of the level's segment, it starts again:
              -- the level above has gone to its next row)
              atFirst <- letIn env b r TBool (Eq (cRow cur !! i !! lv) (Lit 0)) >>= andIn env b r (cFresh cur !! i !! lv)
              accs <- forM (zip carried' (initial t0)) \(a, z0) -> letIn env b r TWord (Select atFirst z0 (Var a))
              let args = accs ++ inputs t0
              news <- forM (combine t0) \lam -> case lamPassthrough lam of
                Just j | j < length args -> pure (args !! j)
                _ -> letIn env b r TWord (Apply lam (captured t0 ++ args))
              outs <- forM (zip news accs) \(new, a) -> letIn env b r TWord (Select step new a)
              emit b r (Next (zip (map Var carried') outs)) []
              pure (L outs (lPresent l) zv r)
        -- along a side's row, in a piece's slots: carried from piece to
        -- piece, starting again with the row
        Just (cur, i, Nothing) -> do
          (_, _, firsts, _, _) <- maybe (bug "a piece asked for before its loop over pieces has one") pure (cTail cur)
          -- (and, where the loop over pieces is under another loop's
          -- slots, from one of those to the next: the row goes on)
          along <- maybe (pure 0) (persistOf env) (bParent b)
          let t = t0 {reach = 1 + along, anew = Just (firsts !! i)}
          vs <- mapM (const (fresh env)) (initial t)
          emit b (lRound l) (mk t) vs
          pure (L (map Var vs) (lPresent l) zv (lRound l))
        Nothing -> do
          let t = t0 {reach = carried}
          vs <- mapM (const (fresh env)) (initial t)
          emit b (lRound l) (mk t) vs
          pure (L (map Var vs) (lPresent l) zv (lRound l))
    -- A scan in scan's own order along a side's rows, in the loop over
    -- pieces: the order's state written out, carried from slot to slot
    -- and stepped at a row's first slot. For a row at place j of its
    -- block of 8: the running value before the block (c), the last row at
    -- an even place (prev), and lanes 1, 3 and 5 as the order's steps
    -- leave them (p1, p3, p5). A row that isn't present is the starting
    -- value. (The order doesn't depend on how many rows follow.)
    scanRows cur i lv l zv t0 = do
      let r = lRound l
          k = length (initial t0)
          fr = cFresh cur !! i !! lv
          f xs ys = forM (combine t0) \lam -> case lamPassthrough lam of
            Just j | j < 2 * k -> pure ((xs ++ ys) !! j)
            _ -> letIn env b r TWord (Apply lam (captured t0 ++ xs ++ ys))
          pick c xs ys = forM (zip xs ys) \(x', y') -> if x' == y' then pure x' else letIn env b r TWord (Select c x' y')
          eqLit a w = letIn env b r TBool (Eq a (Lit w))
          anyOf = foldM (\a c -> case a of LitB False -> pure c; _ -> letIn env b r TBool (Or a c)) (LitB False)
      vars <- mapM (const (mapM (const (fresh env)) [1 .. k])) [1 .. 5 :: Int]
      place <- fresh env
      over <- persistOf env b
      emit b 0 (Carried over (concat (replicate 5 [(TWord, z0) | z0 <- initial t0]) ++ [(TWord, Lit 0)])) (concat vars ++ [place])
      atFirst <- eqLit (cRow cur !! i !! lv) 0 >>= andIn env b r fr
      -- (the level's segment starts: the state starts again)
      state <- forM vars \vs -> pick atFirst (initial t0) (map Var vs)
      j <- letIn env b r TWord (Select atFirst (Lit 0) (Var place))
      let (c, prev, p1, p3, p5) = case state of
            [a1, a2, a3, a4, a5] -> (a1, a2, a3, a4, a5)
            _ -> error "Loop.IR.Lower: a scan's state"
      e <- pick (lPresent l) (lWords l) (initial t0)
      a <- f prev e
      b1 <- f p1 e
      b2 <- f p1 a
      c1 <- f p3 e
      c2 <- f p3 a
      d1 <- f p5 e >>= f p3
      d2 <- f p5 a >>= f p3
      js <- mapM (eqLit j) [0 .. 7]
      let lane = zip js [e, a, b1, b2, c1, c2, d1, d2]
      v <- foldM (\acc (is, x') -> pick is x' acc) e (drop 1 lane)
      out <- f c v
      -- the state after the row
      odd' <- anyOf [js !! 1, js !! 3, js !! 5, js !! 7]
      even' <- letIn env b r TBool (Not odd')
      let lastLane = js !! 7
      c' <- pick lastLane out c
      prev' <- pick even' e prev
      p1' <- pick (js !! 1) a p1
      p3' <- pick (js !! 3) b2 p3
      p5' <- pick (js !! 5) a p5
      j1 <- letIn env b r TWord (Add j (Lit 1))
      j' <- letIn env b r TWord (Select lastLane (Lit 0) j1)
      -- (a slot that isn't a row's first: as it was)
      let keep new old = pick fr new old
      nexts <- forM (zip vars (zip [c', prev', p1', p3', p5'] state)) \(vs, (new, old)) -> zip (map Var vs) <$> keep new old
      jk <- keep [j'] [j]
      -- (the value at the row's later slots is the row's: kept)
      held <- mapM (const (fresh env)) [1 .. k]
      emit b 0 (Carried over [(TWord, z0) | z0 <- initial t0]) held
      shown <- keep out (map Var held)
      emit b r (Next (concat nexts ++ zip [Var place] jk ++ zip (map Var held) shown)) []
      pure (L shown (lPresent l) zv r)
    -- a segment's value in its parent's slot: the node is in this block,
    -- and what it combines is in a loop of this block
    close same mk z f x = do
      c <- spaceOf env x
      when (c == 0) (bug "a total of the scalar's space")
      -- (the loops between this block and the node's: one, but for a
      -- flattened loop)
      levels <- levelsOf env c
      kids <-
        foldM
          ( \ks s -> do
              (deps, _) <- outerDeps env s [x]
              k <- childOf env (case ks of k0 : _ -> k0; [] -> b) s deps
              pure (k : ks)
          )
          []
          levels
      (kid, outer) <- case kids of
        k : ks -> pure (k, ks)
        [] -> bug "a total of a space of no levels"
      l <- lowerIn env x kid
      (zv, t0) <- combining same z f l
      -- a flattened loop's total. A reduction: its segments' totals,
      -- combined the same way. A fold: carried on from each segment to the
      -- next (one level of that), so each segment's is the fold so far,
      -- and the whole is the last segment's
      -- (a reduction combines in an order of its own, by a slot's number
      -- in its segment. Its segments' totals combined are the same bits
      -- only for one word and a function whose order can't be seen; then
      -- the starting value is to enter as often as it does along one
      -- segment: once a lane and once a gap, so the segments' own totals
      -- start from the function's identity, with the starting value at
      -- their gaps, and a slot with no segment adds the identity.)
      -- how a reduction along a flattened loop is done: by the segments'
      -- own totals where the function's order can't be seen (below), else
      -- carried from segment to segment and ended by a close of the
      -- enclosing block (one word, two levels)
      let joined = same && not (null outer)
      identity <- pure case (joined, map lamOrderless (combine t0), initial t0) of
        (True, [Just e], [_]) -> Just (Lit e)
        _ -> Nothing
      let streamed = joined && identity == Nothing
      let k0 = length (initial t0)
          r = lRound l
      t <- case identity of
        -- (the starting value is to enter as often as it does along one
        -- segment: once a lane and once a gap. So the segments' own
        -- totals start from the function's identity, with the starting
        -- value at their gaps, and a slot with no segment adds the
        -- identity.)
        Just e -> do
          filled <- case (present t0, inputs t0, initial t0) of
            (LitB True, xs, _) -> pure xs
            (p, [x], [z0]) -> (: []) <$> letIn env kid r TWord (Select p x z0)
            _ -> bug "the identity of a total of more than one word"
          pure t0 {initial = [e], inputs = filled, present = LitB True}
        Nothing
          | streamed -> pure t0 {reach = length outer}
          | same -> pure t0
          | otherwise -> pure t0 {reach = length outer}
      vs <- mapM (const (fresh env)) (initial t)
      modifyIORef' (bCloses kid) ((mk t, vs) :)
      lastOf <- if same then pure [] else mapM (\i -> lamArgument (k0 + i)) [0 .. k0 - 1]
      let levelsOut = length outer
      (top, vsTop, _) <-
        foldM
          ( \(inner, vi, n) k -> do
              vo <- mapM (const (fresh env)) (initial t)
              -- (a loop over pieces is run a slot at a time: its slots'
              -- totals are combined left to right, from the identity, and
              -- the starting value enters after it: 'entered')
              seqK <- overPieces env (bSpace k)
              over <- case identity of
                Just e | seqK -> do
                  let q = bRound inner + 1
                  filled <- case (bOpen inner, vi) of
                    (LitB True, _) -> pure (map Var vi)
                    (o, [v]) -> (: []) <$> letIn env k q TWord (Select o (Var v) e)
                    _ -> bug "the identity of a total of more than one word"
                  pure t0 {initial = [e], inputs = filled, present = LitB True}
                Just e -> do
                  -- (the outermost starts from the starting value)
                  let q = bRound inner + 1
                  filled <- case (bOpen inner, vi) of
                    (LitB True, _) -> pure (map Var vi)
                    (o, [v]) -> (: []) <$> letIn env k q TWord (Select o (Var v) e)
                    _ -> bug "the identity of a total of more than one word"
                  pure t0 {initial = if n == levelsOut then initial t0 else [e], inputs = filled, present = LitB True}
                Nothing
                  -- (the end of the carried reduction)
                  -- (in the outermost of the loops; the ones between
                  -- pass it on)
                  | streamed -> pure t0 {inputs = map Var vi, present = LitB True, reach = if n == levelsOut then -1 else -2}
                  -- (the last of the loop's values so far: carried over
                  -- the loops still to go, so that a segment with no
                  -- loop in it has the value before it)
                  | otherwise -> pure (Total lastOf (initial t) (map Var vi) (bOpen inner) [] (levelsOut - n) Nothing Nothing)
              modifyIORef' (bCloses k) (((if seqK && isJust identity then Fold else mk) over, vo) :)
              pure (k, vo, n + 1)
          )
          (kid, vs, 1 :: Int)
          outer
      -- (a flattened loop combined with another: a segment only where
      -- the other has one)
      -- (only then: a loop of its own has a segment where its loop has)
      -- (the starting value as it enters a reduction: once a lane, the
      -- eight lanes combined; then the total)
      topSeq <- overPieces env (bSpace top)
      entered <- case (identity, combine t0, initial t0, vsTop) of
        (Just _, [lam], [z0], [v])
          | topSeq,
            not (null outer) -> do
              let q = bRound top + 1
                  f x y = letIn env b q TWord (Apply lam (captured t0 ++ [x, y]))
              z2 <- f z0 z0
              z4 <- f z2 z2
              z8 <- f z4 z4
              (: []) <$> f z8 (Var v)
        _ -> pure (map Var vsTop)
      rc <- find env c
      combined <- (&&) <$> isJoined env rc <*> (isJust <$> zipOf env rc)
      pieced <- pieceSlots env =<< phys env rc
      beside <- if combined && not pieced then sidesOpen c else pure (LitB True)
      open <- andIn env b (bRound top + 1) (bOpen top) beside
      pure (L entered open zv (bRound top + 1))

kindTy :: Kind -> WTy
kindTy = \case
  Floats -> WFloat
  Ints -> WInt
  Nats -> WNat
  Bits -> WBool

-- * Blocks as terms

-- | The block, its statements in the order of their rounds, each round's
-- loops after its statements.
assemble :: BlockB -> Ending V -> IO Block
assemble b ending = do
  items <- reverse <$> readIORef (bItems b)
  kids <- readIORef (bKids b)
  loops <- forM kids \k -> do
    closes <- reverse <$> readIORef (bCloses k)
    body <- assemble k (Finish (map fst closes))
    pure (bRound k, Nested (bLen k) (bOpen k) body, concatMap snd closes)
  let rounds = nub (sortOn id ([r | (r, _, _) <- items] ++ [r | (r, _, _) <- loops]))
      ordered = concat [[(s, vs) | (r', s, vs) <- items, r' == r] ++ [(s, vs) | (r', s, vs) <- loops, r' == r] | r <- rounds]
      -- A loop that leaves where a side's row ends (a 'Leave' made here,
      -- not a cut a rewrite may take): a backend runs each statement over
      -- a batch's slots before the next, so what is before the 'Leave' has
      -- run past it. Nothing stored, and no loop, is before one; nothing
      -- carried is before two (before one, it is the row's own, which
      -- starts again with the next row).
      leavesAfter = drop 1 (scanr (\(s, _) n -> case s of Leave {} -> n + 1; _ -> n) (0 :: Int) ordered)
      early (s, _) n = case s of
        Emit {} -> n >= 1
        Nested {} -> n >= 1
        Scan t -> reach t /= 0 && n >= 2
        ScanLeft t -> reach t /= 0 && n >= 2
        _ -> False
  when (or (zipWith early ordered leavesAfter)) refuse
  pure (foldr (\(s, vs) rest -> Then' s vs rest) (End' ending) ordered)

-- * Sinks

-- | The program that computes the given results (nodes of the scalar
-- space: reductions, folds, writes and collects), given each node's depth
-- and the scalars the run has already. Refuses ('Blocks.Refused') a graph
-- with a function that doesn't plan or a value that isn't words.
--
-- The two loops of an @alignWith@ are taken to be in one space, which a
-- 'Check' says, unless the first argument is True: then they have a space
-- of their own, as long as the longer, where each side's slots are
-- present only before its own end. That costs the reads of an array
-- their runs (a read past the shorter side's end must not happen), so it
-- is for the runs where the first program's check fails.
lower :: Bool -> Survey -> (Node Val -> Maybe (Maybe Val)) -> [Node Val] -> IO Lowered
lower aligned sv scalarOf sinks = do
  topB <- BlockB 0 Nothing 0 0 (Lit 1) (LitB True) <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> pure IM.empty <*> newIORef IM.empty <*> newIORef IM.empty
  env <-
    Env known aligned sv
      <$> newIORef IM.empty
      <*> newIORef IM.empty
      <*> newIORef IM.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef IM.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef IM.empty
      <*> newIORef Map.empty
      <*> newIORef IM.empty
      <*> newIORef []
      <*> newIORef []
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef IM.empty
      <*> newIORef Nothing
      <*> newIORef IM.empty
      <*> newIORef 1
      <*> newIORef 1
      <*> newIORef Map.empty
      <*> newIORef Set.empty
      <*> newIORef Map.empty
      <*> newIORef []
      <*> pure topB
  spaces env sinks
  results <- newIORef []
  stores' <- newIORef []
  outs' <- forM sinks \sk -> case nodeOp sk of
    Write _ _ x -> do
      l <- sinkValue env x
      -- (an array's element is one word)
      unless (length (lWords l) == 1) refuse
      buf <- buffer env 1
      ni <- info env sk
      modifyIORef' stores' (++ [(buf, Var (pvar (niParams ni)), avar (niArray ni))])
      OutStore buf (lShape l) <$ emitIn env x (Emit (Store buf) (lWords l) (lPresent l))
    Collect _ x -> do
      l <- sinkValue env x
      unless (length (lWords l) == 1) refuse
      buf <- buffer env 1
      OutAppend buf (lShape l) <$ emitIn env x (Emit (Append buf) (lWords l) (lPresent l))
    CollectBoxed x -> do
      l <- sinkValue env x
      buf <- buffer env (length (lWords l))
      OutAppend buf (lShape l) <$ emitIn env x (Emit (Append buf) (lWords l) (lPresent l))
    -- the pairs of index and value, in order: applied after the run
    Scatter _ _ i x -> do
      si <- spaceOf env i
      sx <- spaceOf env x
      c <- derive env Shorter si sx
      when (c == 0) (bug "a scatter of the scalar's space")
      b <- blockFor env c [i, x]
      li <- lowerIn env i b
      lx <- lowerIn env x b
      -- (a value of up to three words: what a scatter by a function's
      -- plan takes, 'planScatterWith')
      unless (length (lWords li) == 1 && length (lWords lx) >= 1 && length (lWords lx) <= 3) refuse
      let r = max (lRound li) (lRound lx)
      p <- andIn env b r (lPresent li) (lPresent lx)
      buf <- buffer env (1 + length (lWords lx))
      OutAppend buf (lShape lx) <$ emit b r (Emit (Append buf) (lWords li ++ lWords lx) p) []
    _ -> do
      l <- lowerIn env sk topB
      at <- length <$> readIORef results
      present <- case lPresent l of
        LitB p -> pure (Lit (if p then 1 else 0))
        p -> letIn env topB (lRound l) TWord (ToWord p)
      modifyIORef' results (++ lWords l ++ [present])
      pure (OutValue (lShape l) at (length (lWords l)))
  rs <- readIORef results
  blk <- assemble topB (Results rs)
  bufs <- readIORef (eInputs env)
  kinds <- mapM (\a -> InArray <$> P.kind a <*> P.width a) (sArrays sv)
  let ps = map pvar [0 .. nParams sv - 1]
      as = map avar [0 .. length kinds - 1]
      ins = [(p, InWord) | p <- ps] ++ zip as kinds ++ bufs
  sts <- readIORef stores'
  pure (Lowered (Program ins blk) ps as outs' sts)
  where
    -- (the sinks themselves are what is being computed)
    known nd
      | any ((== key nd) . key) sinks = Nothing
      | otherwise = scalarOf nd
    blockOf env x = do
      c <- spaceOf env x
      when (c == 0) (bug "a result of the scalar's space")
      blockFor env c [x]
    sinkValue env x = blockOf env x >>= lowerIn env x
    emitIn env x s = do
      b <- blockOf env x
      l <- lowerIn env x b
      emit b (lRound l) s []
    buffer env k = do
      v <- fresh env
      v <$ modifyIORef' (eInputs env) (++ [(v, InBuffer k)])

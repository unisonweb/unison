-- | The graph a @Loop g d a@ value is (unison-runtime/src/Unison/Runtime/Loop/README.md).
--
-- Each of the basis operations allocates a node: a fresh id, the
-- operation and its arguments (functions, arrays, earlier nodes). Nothing
-- runs until @Loop.run@. The id is what makes sharing visible: a node
-- reached twice is one node, computed once, and its writes happen once.
--
-- The types are parametric in the value type so that the runtime's value
-- type ('Unison.Runtime.Stack.Val') can hold them.
module Unison.Runtime.Loop.Graph
  ( Node (..),
    Op (..),
    node,
    children,
    withChildren,
    graph,
    depthIn,
    opName,
    Step (..),
    Phase (..),
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.Primitive.Array (Array)
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.PrimitiveArray (MPrimArr)

data Node v = Node
  { nodeId :: !Word64,
    nodeOp :: !(Op v)
  }

-- | The operations of the basis, less @run@. Function arguments are
-- closures; @z@ arguments come before their function, as in the builtins.
data Op v
  = Scalar v
  | -- | 0, 1, 2 and on: one segment, under the scalar, with no last slot
    Naturals
  | Expand (Node v)
  | Index (Node v)
  | Read MPrimArr (Node v)
  | -- | the elements of an array of any values at the indices
    ReadBoxed (Array v) (Node v)
  | -- | each value's place in a sorted array: how many of the array's
    -- elements are less than it, by a binary search
    Search MPrimArr (Node v)
  | Map v (Node v)
  | -- | where both have values: at each level the shorter of two segments
    ZipWith v (Node v) (Node v)
  | -- | where either has values: at each level the longer of two segments.
    -- The functions for a value on the left only, on the right only, and
    -- on both
    AlignWith v v v (Node v) (Node v)
  | -- | as 'ZipWith', with a parent gap where two segments' lengths differ
    ZipExact v (Node v) (Node v)
  | -- | the scalar's slot as an @Optional@: @None@ for a gap
    Optionally (Node v)
  | -- | a slot holding @Some x@ holds @x@; one holding @None@ is a gap
    Somes (Node v)
  | Filter v (Node v)
  | -- | each segment's slots up to the first that passes the test, and
    -- that one; the slots after it are gaps (and need not be worked out)
    TakeThrough v (Node v)
  | Scan v v (Node v)
  | ScanLeft v v (Node v)
  | -- | each segment run left to right from a state over its present
    -- slots: the function gives a @Loop.Step@ (@Emit@: a value and the next
    -- state; @Skip@: a gap and the next state; @Last@: a value, and the
    -- segment ends after it; @Stop@: the segment ends before it). One output
    -- slot for each input slot.
    Transduce v v (Node v)
  | -- | rows of the first's lengths, taken in order from the second's
    -- segment under the same parent slot: a level more than either
    Unflatten (Node v) (Node v)
  | -- | the parent, then the child
    Broadcast (Node v) (Node v)
  | -- | the scalar, then the loop it spreads over
    Spread (Node v) (Node v)
  | Reduce v v (Node v)
  | -- | each segment combined, grouped any way (the function is associative)
    Fold v v (Node v)
  | -- | each segment folded left to right
    FoldLeft v v (Node v)
  | Write MPrimArr Word64 (Node v)
  | -- | the function that combines an element with a value, the
    -- indices, then the values
    Scatter v MPrimArr (Node v) (Node v)
  | -- | the constructor of the new array
    Collect v (Node v)
  | CollectBoxed (Node v)
  | -- | k, the array, then the loop of key and value pairs: the values
    -- grouped by key, stable (a sink)
    Partition v MPrimArr (Node v)
  | -- | the two deepest levels as one: the segments under each slot, end to
    -- end
    Flatten (Node v)
  | -- | a slot for each segment of the deepest level, holding unit
    Parents (Node v)
  | -- | the first's segments of the deepest level, then the second's, under
    -- each parent slot: the levels above line up as 'AlignWith''s do (the
    -- longer of two segments), and a parent slot is a gap where both are
    Concat (Node v) (Node v)
  | -- | what the function given to @Loop.flatMap@ is applied to: a scalar
    -- that stands for each slot's value of the loop of its 'FlatMap'
    Placeholder
  | -- | the placeholder, the loop the function gave for it (of depth 1),
    -- then the loop: under each slot, the function's loop for that slot's
    -- value
    FlatMap (Node v) (Node v) (Node v)
  | -- | a loop that is the same for every slot of the second: a copy of it
    -- under each of the second's slots, as new levels. What a 'FlatMap' is
    -- once its function's loop is put under its loop
    -- ("Unison.Runtime.Loop.IR.Inline"): the generic path never sees one.
    Under (Node v) (Node v)

-- | The nodes an operation reads, in argument order.
children :: Op v -> [Node v]
children = \case
  Scalar _ -> []
  Naturals -> []
  Expand n -> [n]
  Index n -> [n]
  Read _ n -> [n]
  ReadBoxed _ n -> [n]
  Search _ n -> [n]
  Map _ n -> [n]
  ZipWith _ a b -> [a, b]
  AlignWith _ _ _ a b -> [a, b]
  ZipExact _ a b -> [a, b]
  Optionally n -> [n]
  Somes n -> [n]
  Filter _ n -> [n]
  TakeThrough _ n -> [n]
  Scan _ _ n -> [n]
  ScanLeft _ _ n -> [n]
  Transduce _ _ n -> [n]
  Unflatten l x -> [l, x]
  Broadcast p c -> [p, c]
  Spread s t -> [s, t]
  Reduce _ _ n -> [n]
  Fold _ _ n -> [n]
  FoldLeft _ _ n -> [n]
  Write _ _ n -> [n]
  Scatter _ _ i v -> [i, v]
  Collect _ n -> [n]
  CollectBoxed n -> [n]
  Partition _ _ n -> [n]
  Flatten n -> [n]
  Parents n -> [n]
  Concat a b -> [a, b]
  Placeholder -> []
  FlatMap _ b l -> [l, b]
  Under c l -> [c, l]

-- | The operation, of other nodes: as many as 'children' gives, in its
-- order.
withChildren :: Op v -> [Node v] -> Op v
withChildren op cs = case (op, cs) of
  (Scalar _, []) -> op
  (Naturals, []) -> op
  (Placeholder, []) -> op
  (Expand _, [n]) -> Expand n
  (Index _, [n]) -> Index n
  (Read a _, [n]) -> Read a n
  (ReadBoxed a _, [n]) -> ReadBoxed a n
  (Search a _, [n]) -> Search a n
  (Map f _, [n]) -> Map f n
  (ZipWith f _ _, [a, b]) -> ZipWith f a b
  (AlignWith f g h _ _, [a, b]) -> AlignWith f g h a b
  (ZipExact f _ _, [a, b]) -> ZipExact f a b
  (Optionally _, [n]) -> Optionally n
  (Somes _, [n]) -> Somes n
  (Filter f _, [n]) -> Filter f n
  (TakeThrough f _, [n]) -> TakeThrough f n
  (Scan z f _, [n]) -> Scan z f n
  (ScanLeft z f _, [n]) -> ScanLeft z f n
  (Transduce z f _, [n]) -> Transduce z f n
  (Unflatten _ _, [l, x]) -> Unflatten l x
  (Broadcast _ _, [p, c]) -> Broadcast p c
  (Spread _ _, [s, t]) -> Spread s t
  (Reduce z f _, [n]) -> Reduce z f n
  (Fold z f _, [n]) -> Fold z f n
  (FoldLeft z f _, [n]) -> FoldLeft z f n
  (Write a o _, [n]) -> Write a o n
  (Scatter f a _ _, [i, v]) -> Scatter f a i v
  (Collect new _, [n]) -> Collect new n
  (CollectBoxed _, [n]) -> CollectBoxed n
  (Partition k a _, [n]) -> Partition k a n
  (Flatten _, [n]) -> Flatten n
  (Parents _, [n]) -> Parents n
  (Concat _ _, [a, b]) -> Concat a b
  (FlatMap p _ _, [l, b]) -> FlatMap p b l
  (Under _ _, [c, l]) -> Under c l
  _ -> error "Loop.Graph.withChildren: not the operation's number of nodes"

-- | The nodes reachable from the root, each once, children first.
graph :: Node v -> [Node v]
graph root = reverse (snd (go (IS.empty, []) root))
  where
    k = fromIntegral . nodeId
    go (seen, acc) nd
      | IS.member (k nd) seen = (seen, acc)
      | otherwise =
          let (seen', acc') = foldl go (IS.insert (k nd) seen, acc) (children (nodeOp nd))
           in (seen', nd : acc')

-- | A node's depth, given its children's (by their ids).
depthIn :: IM.IntMap Int -> Node v -> Int
depthIn m (Node _ op) = case op of
  Scalar _ -> 0
  Naturals -> 1
  Expand n -> d n + 1
  Reduce _ _ n -> d n - 1
  Fold _ _ n -> d n - 1
  FoldLeft _ _ n -> d n - 1
  Write {} -> 0
  Scatter {} -> 0
  Collect {} -> 0
  CollectBoxed _ -> 0
  Partition {} -> 0
  Broadcast _ c -> d c
  Spread _ t -> d t
  Flatten n -> d n - 1
  Unflatten l _ -> d l + 1
  Parents n -> d n - 1
  FlatMap _ _ l -> d l + 1
  Under c l -> d c + d l
  _ -> case children op of
    n : _ -> d n
    [] -> 0
  where
    d n = m IM.! fromIntegral (nodeId n)

opName :: Op v -> String
opName = \case
  Scalar _ -> "Loop.scalar"
  Naturals -> "Loop.nats"
  Expand _ -> "Loop.expand"
  Index _ -> "Loop.index"
  Read _ _ -> "Loop.read"
  ReadBoxed _ _ -> "Loop.readBoxed"
  Search _ _ -> "Loop.searchSorted"
  Map _ _ -> "Loop.map"
  ZipWith {} -> "Loop.zipWith"
  AlignWith {} -> "Loop.alignWith"
  ZipExact {} -> "Loop.zipExactWith"
  Optionally _ -> "Loop.Sink.valueOptional"
  Somes _ -> "Loop.somes"
  Filter _ _ -> "Loop.filter"
  TakeThrough _ _ -> "Loop.takeThrough"
  Scan {} -> "Loop.scan"
  ScanLeft {} -> "Loop.scanLeft"
  Transduce {} -> "Loop.transduce"
  Unflatten {} -> "Loop.unflatten"
  Broadcast _ _ -> "Loop.broadcast"
  Spread _ _ -> "Loop.spread"
  Reduce {} -> "Loop.reduce"
  Fold {} -> "Loop.fold"
  FoldLeft {} -> "Loop.foldLeft"
  Write {} -> "Loop.Sink.into"
  Scatter {} -> "Loop.Sink.scatterWith"
  Collect _ _ -> "Loop.Sink.collect"
  CollectBoxed _ -> "Loop.collectBoxed"
  Partition {} -> "Loop.Sink.partition"
  Flatten _ -> "Loop.flatten"
  Parents _ -> "Loop.parents"
  Concat _ _ -> "Loop.append"
  Placeholder -> "Loop.flatMap's argument"
  FlatMap {} -> "Loop.flatMap"
  Under {} -> "Loop.flatMap's loop"

nextId :: IORef Word64
nextId = unsafePerformIO (newIORef 0)
{-# NOINLINE nextId #-}

-- | A new node, with a fresh id.
node :: Op v -> IO (Node v)
node op = do
  i <- atomicModifyIORef' nextId \n -> (n + 1, n)
  pure (Node i op)

-- | Where a run is: the generic path ('Unison.Runtime.Loop') runs in
-- Haskell until it needs a Unison function applied, then hands the call
-- to the intermediate code that drives it, which applies the function and
-- resumes it with the result.
data Step v
  = Done v
  | -- | apply the function to the arguments, then continue with the result
    Call v [v] (v -> IO (Step v))

data Phase v
  = -- | not started
    Start (IO (Step v))
  | -- | waiting for a function's result
    Waiting v [v] (v -> IO (Step v))
  | Finished v
  | -- | a run used after it ended, or a step that raised
    Broken

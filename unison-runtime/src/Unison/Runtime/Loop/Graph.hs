-- | The graph a @Loop g d a@ value is (docs/design/numeric-loops.md,
-- docs/design/numerics/loops-plan.md, L1).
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
    opName,
    Step (..),
    Phase (..),
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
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
  | -- | the parent, then the child
    Broadcast (Node v) (Node v)
  | -- | the scalar, then the loop it spreads over
    Spread (Node v) (Node v)
  | Reduce v v (Node v)
  | Fold v v (Node v)
  | Write MPrimArr Word64 (Node v)
  | -- | the function that combines an element with a value, the
    -- indices, then the values
    Scatter v MPrimArr (Node v) (Node v)
  | -- | the constructor of the new array
    Collect v (Node v)
  | CollectBoxed (Node v)

-- | The nodes an operation reads, in argument order.
children :: Op v -> [Node v]
children = \case
  Scalar _ -> []
  Naturals -> []
  Expand n -> [n]
  Index n -> [n]
  Read _ n -> [n]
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
  Broadcast p c -> [p, c]
  Spread s t -> [s, t]
  Reduce _ _ n -> [n]
  Fold _ _ n -> [n]
  Write _ _ n -> [n]
  Scatter _ _ i v -> [i, v]
  Collect _ n -> [n]
  CollectBoxed n -> [n]

opName :: Op v -> String
opName = \case
  Scalar _ -> "Loop.scalar"
  Naturals -> "Loop.nats"
  Expand _ -> "Loop.expand"
  Index _ -> "Loop.index"
  Read _ _ -> "Loop.read"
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
  Broadcast _ _ -> "Loop.broadcast"
  Spread _ _ -> "Loop.spread"
  Reduce {} -> "Loop.reduce"
  Fold {} -> "Loop.fold"
  Write {} -> "Loop.Sink.into"
  Scatter {} -> "Loop.Sink.scatterWith"
  Collect _ _ -> "Loop.Sink.collect"
  CollectBoxed _ -> "Loop.collectBoxed"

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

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
    naturals,
    readsNaturals,
    children,
    mapChildren,
    opName,
    Step (..),
    Phase (..),
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)
import Unison.Runtime.PrimArray (MPrimArr)

data Node v = Node
  { nodeId :: !Word64,
    nodeOp :: !(Op v)
  }

-- | The operations of the basis, less @run@. Function arguments are
-- closures; @z@ arguments come before their function, as in the builtins.
data Op v
  = Scalar v
  | -- | 0, 1, 2 and on: a segment with no end. A run takes as much of it as
    -- its @takeThrough@s leave ('Unison.Runtime.Loop.startNats'); nothing
    -- else runs this node.
    Naturals
  | Expand (Node v)
  | Index (Node v)
  | Read MPrimArr (Node v)
  | Map v (Node v)
  | ZipWith v (Node v) (Node v)
  | -- | the first's slot where it holds a value, else the second's
    OrElse (Node v) (Node v)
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
  Map _ n -> [n]
  ZipWith _ a b -> [a, b]
  OrElse a b -> [a, b]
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

-- | The operation with each node it reads replaced, in argument order.
mapChildren :: (Monad m) => (Node v -> m (Node v)) -> Op v -> m (Op v)
mapChildren f = \case
  Scalar x -> pure (Scalar x)
  Naturals -> pure Naturals
  Expand n -> Expand <$> f n
  Index n -> Index <$> f n
  Read a n -> Read a <$> f n
  Map g n -> Map g <$> f n
  ZipWith g a b -> ZipWith g <$> f a <*> f b
  OrElse a b -> OrElse <$> f a <*> f b
  Somes n -> Somes <$> f n
  Filter g n -> Filter g <$> f n
  TakeThrough g n -> TakeThrough g <$> f n
  Scan z g n -> Scan z g <$> f n
  ScanLeft z g n -> ScanLeft z g <$> f n
  Broadcast p c -> Broadcast <$> f p <*> f c
  Spread s t -> Spread <$> f s <*> f t
  Reduce z g n -> Reduce z g <$> f n
  Fold z g n -> Fold z g <$> f n
  Write a o n -> Write a o <$> f n
  Scatter g a i v -> Scatter g a <$> f i <*> f v
  Collect g n -> Collect g <$> f n
  CollectBoxed n -> CollectBoxed <$> f n

opName :: Op v -> String
opName = \case
  Scalar _ -> "Loop.scalar"
  Naturals -> "Loop.nats"
  Expand _ -> "Loop.expand"
  Index _ -> "Loop.index"
  Read _ _ -> "Loop.read"
  Map _ _ -> "Loop.map"
  ZipWith {} -> "Loop.zipWith"
  OrElse _ _ -> "Loop.orElse"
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

-- | Whether a 'Naturals' node has ever been made. Until one is, no graph
-- reads one, and a run needn't look for one.
naturalsMade :: IORef Bool
naturalsMade = unsafePerformIO (newIORef False)
{-# NOINLINE naturalsMade #-}

-- | A new 'Naturals' node.
naturals :: IO (Node v)
naturals = writeIORef naturalsMade True >> node Naturals

-- | Whether the graph reads a 'Naturals' node.
readsNaturals :: Node v -> IO Bool
readsNaturals root = do
  made <- readIORef naturalsMade
  pure (made && go [root])
  where
    go = \case
      [] -> False
      nd : rest -> case nodeOp nd of
        Naturals -> True
        op -> go (children op ++ rest)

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

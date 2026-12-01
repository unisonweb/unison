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
    Step (..),
    Phase (..),
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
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
  | Expand (Node v)
  | Index (Node v)
  | Read MPrimArr (Node v)
  | Map v (Node v)
  | ZipWith v (Node v) (Node v)
  | Filter v (Node v)
  | Scan v v (Node v)
  | ScanLeft v v (Node v)
  | -- | the parent, then the child
    Broadcast (Node v) (Node v)
  | -- | the scalar, then the loop it spreads over
    Spread (Node v) (Node v)
  | Reduce v v (Node v)
  | Fold v v (Node v)
  | Write MPrimArr Word64 (Node v)
  | -- | the indices, then the values
    Scatter MPrimArr (Node v) (Node v)
  | -- | the constructor of the new array
    Collect v (Node v)
  | CollectBoxed (Node v)

-- | The nodes an operation reads, in argument order.
children :: Op v -> [Node v]
children = \case
  Scalar _ -> []
  Expand n -> [n]
  Index n -> [n]
  Read _ n -> [n]
  Map _ n -> [n]
  ZipWith _ a b -> [a, b]
  Filter _ n -> [n]
  Scan _ _ n -> [n]
  ScanLeft _ _ n -> [n]
  Broadcast p c -> [p, c]
  Spread s t -> [s, t]
  Reduce _ _ n -> [n]
  Fold _ _ n -> [n]
  Write _ _ n -> [n]
  Scatter _ i v -> [i, v]
  Collect _ n -> [n]
  CollectBoxed n -> [n]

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

-- | A graph with no @Loop.flatMap@ in it: each function's loop, built once
-- for a placeholder ("Unison.Runtime.Loop.Graph"), put under the loop its
-- flatMap is of.
--
-- A node of the function's loop that reads the placeholder is built again
-- with the loop in the placeholder's place. Every operation works at any
-- depth, so the node it gives is the same operation, as many levels down as
-- the loop is deep: @Loop.expand x@, of the placeholder @x@, becomes
-- @Loop.expand l@.
--
-- A node that doesn't read the placeholder is the same for every slot of
-- the loop (a root from outside, @Loop.nats@, a number). Where one is
-- combined with a node that does, it is put under the loop first: a scalar
-- by a 'Spread' over the loop, a loop by an 'Under'.
--
-- The generic path ("Unison.Runtime.Loop") keeps the flatMaps: it applies
-- each function's loop to a slot's value at a time.
module Unison.Runtime.Loop.IR.Inline (inline) where

import Control.Monad (forM)
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Unison.Runtime.Loop.Graph
import Unison.Runtime.Loop.IR.Values (refuse)

key :: Node v -> Int
key = fromIntegral . nodeId

-- | The same results, of graphs with no 'FlatMap'. A node the run has the
-- value of already (the first argument says which) is left as it is: its
-- value is found by the node. Refuses
-- ('Unison.Runtime.Loop.IR.Values.Refused') a function's loop that holds a
-- result (a write, a collect) of its argument.
inline :: (Node v -> Bool) -> [Node v] -> IO [Node v]
inline given sinks = do
  done <- newIORef IM.empty
  -- (the results themselves are what is being computed)
  let known nd = given nd && all ((/= key nd) . key) sinks
  mapM (flat known done) sinks

-- | A node with every flatMap under it inlined: the node itself where there
-- was none.
flat :: (Node v -> Bool) -> IORef (IM.IntMap (Node v)) -> Node v -> IO (Node v)
flat known done nd
  | known nd = pure nd
  | otherwise =
      IM.lookup (key nd) <$> readIORef done >>= \case
        Just r -> pure r
        Nothing -> do
          r <- case nodeOp nd of
            FlatMap p b l -> do
              l' <- flat known done l
              b' <- flat known done b
              under p l' b'
            op -> do
              cs <- mapM (flat known done) (children op)
              if map key cs == map key (children op) then pure nd else node (withChildren op cs)
          r <$ modifyIORef' done (IM.insert (key nd) r)

-- | The loop a function gave for the placeholder @p@, under each slot of
-- @l@.
under :: Node v -> Node v -> Node v -> IO (Node v)
under p l b
  | not (reads b) = node (Under b l)
  | otherwise = do
      done <- newIORef IM.empty
      go done b
  where
    nodes = graph b
    -- the nodes that read the placeholder, directly or through others
    readers = foldl (\m nd -> if key nd == key p || any (\c -> IS.member (key c) m) (children (nodeOp nd)) then IS.insert (key nd) m else m) IS.empty nodes
    reads nd = IS.member (key nd) readers
    depths = foldl (\m nd -> IM.insert (key nd) (depthIn m nd) m) IM.empty nodes
    depth nd = depths IM.! key nd
    go done nd
      | key nd == key p = pure l
      -- (what doesn't read the placeholder is the same node: a loop put
      -- under an enclosing function's loop already, whose own loop does)
      | not (reads nd) = pure nd
      | otherwise =
          IM.lookup (key nd) <$> readIORef done >>= \case
            Just r -> pure r
            Nothing -> do
              r <- node =<< again done (nodeOp nd)
              r <$ modifyIORef' done (IM.insert (key nd) r)
    -- one that doesn't read the placeholder, under the loop: with a node
    -- that does, slot by slot (a scalar is spread over that node)
    beside x' y
      | depth y == 0 = node (Spread y x')
      | otherwise = node (Under y l)
    pair done mk x y = case (reads x, reads y) of
      (True, True) -> mk <$> go done x <*> go done y
      (True, False) -> do
        x' <- go done x
        mk x' <$> beside x' y
      (False, True) -> do
        y' <- go done y
        (`mk` y') <$> beside y' x
      (False, False) -> refuse
    again done = \case
      ZipWith f x y -> pair done (ZipWith f) x y
      ZipExact f x y -> pair done (ZipExact f) x y
      AlignWith f g h x y -> pair done (AlignWith f g h) x y
      Concat x y -> pair done Concat x y
      Scatter f a i x -> pair done (Scatter f a) i x
      -- a parent's value on its segment's slots
      Broadcast q c -> case (reads q, reads c) of
        (True, True) -> Broadcast <$> go done q <*> go done c
        (True, False) -> Broadcast <$> go done q <*> node (Under c l)
        (False, _)
          -- (a scalar on every slot below it)
          | depth q == 0 -> Spread q <$> go done c
          | otherwise -> Broadcast <$> node (Under q l) <*> go done c
      -- a scalar's value on every slot of a loop: once the scalar is a
      -- slot of the loop, on every slot below that slot
      Spread s t -> case (reads s, reads t) of
        (True, True) -> Spread <$> go done s <*> go done t
        (True, False)
          | depth t == 0 -> Spread <$> go done s <*> node (Spread t l)
          | otherwise -> Spread <$> go done s <*> node (Under t l)
        (False, _) -> Spread s <$> go done t
      -- (a result of the function's argument can't be run: the types
      -- say so)
      op@Write {} -> refuseOp op
      op@Collect {} -> refuseOp op
      op@CollectBoxed {} -> refuseOp op
      op@Partition {} -> refuseOp op
      op@Optionally {} -> refuseOp op
      op@FlatMap {} -> refuseOp op
      op -> withChildren op <$> forM (children op) (go done)
    refuseOp :: Op v -> IO (Op v)
    refuseOp _ = refuse

-- | The builtins that make a loop's node (@Loop.map@, @Loop.zipWith@,
-- @Loop.reduce@ and the rest), which compiled code makes with a C helper
-- ([@unison_jit_loop_node@](../../../../cbits/jit_builtins_loops.c))
-- instead of a call-out: each is an 'G.Op' constructor of its arguments,
-- in order. The code generator ('loopCon') and the startup check
-- ("Unison.Runtime.JIT.Layout", @probeLoops@) read this table; the C helper
-- learns each constructor's layout and the kinds of its arguments from the
-- check.
module Unison.Runtime.JIT.Loops
  ( LoopArg (..),
    LoopField (..),
    LoopCon (..),
    loopCons,
    loopCon,
    loopConArity,
    loopArgCode,
  )
where

import Unison.Runtime.Foreign.Function.Type (ForeignFunc (..))
import Unison.Runtime.Loop.Graph qualified as G
import Unison.Runtime.PrimitiveArray (MPrimArr)
import Unison.Runtime.Stack (Val)

-- | What an argument of a node's builtin is.
data LoopArg
  = -- | a function or a scalar, kept as it is
    LoopValue
  | -- | a loop, whose node the new one reads
    LoopLoop
  | -- | an immutable packed array, which the node holds as the mutable
    -- array of the same bytes
    LoopArray
  deriving (Eq, Show)

-- | The number the C helper knows a kind of argument by.
loopArgCode :: LoopArg -> Int
loopArgCode = \case
  LoopValue -> 0
  LoopLoop -> 1
  LoopArray -> 2

-- | An argument, as the node holds it.
data LoopField = FieldValue Val | FieldLoop (G.Node Val) | FieldArray MPrimArr

-- | A constructor of 'G.Op': its name, its arguments, how to make it of
-- them, and them, of it.
data LoopCon = LoopCon
  { lcName :: String,
    lcArgs :: [LoopArg],
    lcMake :: [LoopField] -> Maybe (G.Op Val),
    lcFields :: G.Op Val -> Maybe [LoopField]
  }

-- | The constructor a builtin makes a node of, as its place in 'loopCons'.
loopCon :: ForeignFunc -> Maybe Int
loopCon = \case
  Loop_scalar -> Just 0
  Loop_Sink_pure -> Just 0
  Loop_expand -> Just 1
  Loop_index -> Just 2
  Loop_read -> Just 3
  Loop_searchSorted -> Just 4
  Loop_map -> Just 5
  Loop_Sink_map -> Just 5
  Loop_zipWith -> Just 6
  Loop_Sink_map2 -> Just 6
  Loop_alignWith -> Just 7
  Loop_Sink_valueOptional -> Just 8
  Loop_somes -> Just 9
  Loop_filter -> Just 10
  Loop_takeThrough -> Just 11
  Loop_scan -> Just 12
  Loop_scanLeft -> Just 13
  Loop_transduce -> Just 14
  Loop_unflatten -> Just 15
  Loop_broadcast -> Just 16
  Loop_spread -> Just 17
  Loop_reduce -> Just 18
  Loop_foldLeft -> Just 19
  Loop_fold -> Just 20
  Loop_flatten -> Just 21
  Loop_parents -> Just 22
  Loop_append -> Just 23
  Loop_collectBoxed -> Just 24
  _ -> Nothing

-- | How many arguments the constructor of the given place in 'loopCons'
-- takes.
loopConArity :: Int -> Maybe Int
loopConArity i = case drop i loopCons of
  c : _ -> Just (length (lcArgs c))
  [] -> Nothing

loopCons :: [LoopCon]
loopCons =
  [ LoopCon "Scalar" [LoopValue] (\case [FieldValue x] -> Just (G.Scalar x); _ -> Nothing) (\case G.Scalar x -> Just [FieldValue x]; _ -> Nothing),
    loop1 "Expand" G.Expand (\case G.Expand n -> Just n; _ -> Nothing),
    loop1 "Index" G.Index (\case G.Index n -> Just n; _ -> Nothing),
    LoopCon
      "Read"
      [LoopArray, LoopLoop]
      (\case [FieldArray a, FieldLoop n] -> Just (G.Read a n); _ -> Nothing)
      (\case G.Read a n -> Just [FieldArray a, FieldLoop n]; _ -> Nothing),
    LoopCon
      "Search"
      [LoopArray, LoopLoop]
      (\case [FieldArray a, FieldLoop n] -> Just (G.Search a n); _ -> Nothing)
      (\case G.Search a n -> Just [FieldArray a, FieldLoop n]; _ -> Nothing),
    value1 "Map" G.Map (\case G.Map f n -> Just (f, n); _ -> Nothing),
    LoopCon
      "ZipWith"
      [LoopValue, LoopLoop, LoopLoop]
      (\case [FieldValue f, FieldLoop a, FieldLoop b] -> Just (G.ZipWith f a b); _ -> Nothing)
      (\case G.ZipWith f a b -> Just [FieldValue f, FieldLoop a, FieldLoop b]; _ -> Nothing),
    LoopCon
      "AlignWith"
      [LoopValue, LoopValue, LoopValue, LoopLoop, LoopLoop]
      (\case [FieldValue l, FieldValue r, FieldValue f, FieldLoop a, FieldLoop b] -> Just (G.AlignWith l r f a b); _ -> Nothing)
      (\case G.AlignWith l r f a b -> Just [FieldValue l, FieldValue r, FieldValue f, FieldLoop a, FieldLoop b]; _ -> Nothing),
    loop1 "Optionally" G.Optionally (\case G.Optionally n -> Just n; _ -> Nothing),
    loop1 "Somes" G.Somes (\case G.Somes n -> Just n; _ -> Nothing),
    value1 "Filter" G.Filter (\case G.Filter f n -> Just (f, n); _ -> Nothing),
    value1 "TakeThrough" G.TakeThrough (\case G.TakeThrough f n -> Just (f, n); _ -> Nothing),
    value2 "Scan" G.Scan (\case G.Scan z f n -> Just (z, f, n); _ -> Nothing),
    value2 "ScanLeft" G.ScanLeft (\case G.ScanLeft z f n -> Just (z, f, n); _ -> Nothing),
    value2 "Transduce" G.Transduce (\case G.Transduce z f n -> Just (z, f, n); _ -> Nothing),
    loop2 "Unflatten" G.Unflatten (\case G.Unflatten a b -> Just (a, b); _ -> Nothing),
    loop2 "Broadcast" G.Broadcast (\case G.Broadcast a b -> Just (a, b); _ -> Nothing),
    loop2 "Spread" G.Spread (\case G.Spread a b -> Just (a, b); _ -> Nothing),
    value2 "Reduce" G.Reduce (\case G.Reduce z f n -> Just (z, f, n); _ -> Nothing),
    value2 "FoldLeft" G.FoldLeft (\case G.FoldLeft z f n -> Just (z, f, n); _ -> Nothing),
    value2 "Fold" G.Fold (\case G.Fold z f n -> Just (z, f, n); _ -> Nothing),
    loop1 "Flatten" G.Flatten (\case G.Flatten n -> Just n; _ -> Nothing),
    loop1 "Parents" G.Parents (\case G.Parents n -> Just n; _ -> Nothing),
    loop2 "Concat" G.Concat (\case G.Concat a b -> Just (a, b); _ -> Nothing),
    loop1 "CollectBoxed" G.CollectBoxed (\case G.CollectBoxed n -> Just n; _ -> Nothing)
  ]
  where
    -- (a loop)
    loop1 name make take =
      LoopCon
        name
        [LoopLoop]
        (\case [FieldLoop n] -> Just (make n); _ -> Nothing)
        (fmap (\n -> [FieldLoop n]) . take)
    -- (two loops)
    loop2 name make take =
      LoopCon
        name
        [LoopLoop, LoopLoop]
        (\case [FieldLoop a, FieldLoop b] -> Just (make a b); _ -> Nothing)
        (fmap (\(a, b) -> [FieldLoop a, FieldLoop b]) . take)
    -- (a function, then a loop)
    value1 name make take =
      LoopCon
        name
        [LoopValue, LoopLoop]
        (\case [FieldValue f, FieldLoop n] -> Just (make f n); _ -> Nothing)
        (fmap (\(f, n) -> [FieldValue f, FieldLoop n]) . take)
    -- (a starting value, a function, then a loop)
    value2 name make take =
      LoopCon
        name
        [LoopValue, LoopValue, LoopLoop]
        (\case [FieldValue z, FieldValue f, FieldLoop n] -> Just (make z f n); _ -> Nothing)
        (fmap (\(z, f, n) -> [FieldValue z, FieldValue f, FieldLoop n]) . take)

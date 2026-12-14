{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The one intermediate representation of loops: a typed loop nest that
-- every graph of loops is lowered to ("Unison.Runtime.Loop.IR.Producer"),
-- that an evaluator defines the meaning of
-- ("Unison.Runtime.Loop.IR.Eval"), and that each backend translates one
-- construct at a time ("Unison.Runtime.Loop.IR.C",
-- "Unison.Runtime.Loop.IR.Kernel"). Every speed improvement is a function
-- from a program to a program ("Unison.Runtime.Loop.IR.Rewrite"), so a
-- program runs correctly without any of them.
--
-- = An example
--
-- This Unison program reads @xs[0]@ to @xs[n-1]@, keeps the elements
-- below 10, doubles them and adds them up:
--
-- > Loop.run
-- >   (Loop.reduce 0 (Nat.+)
-- >     (Loop.map (x -> x * 2)
-- >       (Loop.filter (x -> x < 10)
-- >         (Loop.read xs (Loop.range n)))))
--
-- In the IR, written informally ('pretty' prints the real thing), it is:
--
-- > program (xs : array of Nat, n : Nat)
-- >   loop n times                     -- a Nested: its body runs once per slot
-- >     i    = index                   -- which slot this is: 0, 1, 2, ...
-- >     size = size of xs
-- >     inb  = i < size
-- >     check inb                      -- else abandon the run
-- >     x    = xs[i]
-- >     keep = x < 10
-- >     y    = x * 2
-- >     finish with
-- >       total = reduce (+) from 0 over y where keep
-- >   result total
--
-- = The pieces
--
-- A /block/ is statements and then an ending. It runs once for each slot
-- of the loop it is the body of (the program's own block: once). A
-- /variable/ is a value of the block that defines it: one word, or one
-- Boolean, for each slot. A statement that defines variables is followed
-- by the rest of its block under a binder for each (an abstract binding
-- tree: "Unison.ABT.Normalized", as the runtime's ANF is). Statements
-- have no hidden state, and no order beyond a variable being defined
-- before it is used.
--
-- A gap is not a notion of the IR: whether a slot holds a value is a
-- Boolean variable like any other (@keep@ above), named where it
-- matters. Statements compute their results for every slot, present or
-- not, which is harmless because they have no effect; the ones where
-- presence matters take the Boolean as an argument, as the @reduce@
-- above does.
--
-- A value of more than one word (a tuple, a sum type) is one variable for
-- each word; "Unison.Runtime.Loop.IR.Values" has the layout.
--
-- A 'Check' states what the program assumed. One that fails abandons the
-- run before anything it wrote is seen, and the generic path
-- ("Unison.Runtime.Loop") computes the run and raises what it should.
module Unison.Runtime.Loop.IR
  ( V,
    Ty (..),
    Atom (..),
    Exp (..),
    Total (..),
    Stmt (..),
    Piece (..),
    Note (..),
    endless,
    Sink (..),
    Close (..),
    Ending (..),
    BlockF (..),
    Block,
    InputTy (..),
    wordsInput,
    loadTag,
    storesInto,
    Program (..),
    defines,
    sequential,
    pattern Then',
    pattern End',
    stmtAtoms,
    mapAtoms,
    mapEndingAtoms,
    pretty,
  )
where

import Data.Bifoldable (Bifoldable (..))
import Data.Bifunctor (Bifunctor (..))
import Data.List (intercalate)
import Data.Text qualified as T
import Data.Word (Word64)
import Unison.ABT.Normalized qualified as ABTN
import Unison.Runtime.PrimitiveArray (Kind (..), Width (..))
import Unison.Runtime.PrimitiveArray.Lambda (Lam (..), nativeHalf, planBits)
import Unison.Symbol (Symbol (..))
import Unison.Var qualified as Var

-- | Variables.
type V = Symbol

-- | What a variable holds at each slot.
data Ty = TWord | TBool
  deriving (Eq, Show)

-- | What can be an argument: a variable or a constant.
data Atom v
  = Var v
  | -- | a word
    Lit !Word64
  | -- | a Boolean
    LitB !Bool
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | The right-hand side of a 'Let'. It has no effect and cannot fail,
-- except 'Apply', whose plan can have a step that fails (a division by
-- zero); the run is then abandoned for the slow path, which raises what
-- the program should.
data Exp v
  = -- | a planned function of words: one word, or one Boolean, of its
    -- result. The atoms are the numbers the function captured, then its
    -- arguments' words (the 'Lam' is used for its plan only: what it
    -- captured in the run it was lowered in is not the program's).
    Apply Lam [Atom v]
  | And (Atom v) (Atom v)
  | Or (Atom v) (Atom v)
  | Not (Atom v)
  | -- | the second where the first (a Boolean) is true, else the third
    Select (Atom v) (Atom v) (Atom v)
  | -- | whether two words are equal
    Eq (Atom v) (Atom v)
  | -- | whether the first word is less than the second, as Nats
    Lt (Atom v) (Atom v)
  | -- | a Boolean as a word, 0 or 1
    ToWord (Atom v)
  | -- | whether a word isn't 0
    Truthy (Atom v)
  | -- | the slot's number in its segment, from 0
    Index
  | -- | the length of an array (a variable of the program's inputs)
    Size v
  | -- | an array's element (a word; a Boolean array's: 0 or 1). A 'Check'
    -- before it says the index is in bounds wherever it is used.
    Load v (Atom v)
  | -- | a word's place in an array taken as sorted: the binary search of
    -- @search.indices@ over the whole array, in the order of the array's
    -- kind. It reads the array wherever the word is, and cannot fail.
    Search v (Atom v)
  | -- | consecutive elements: the element at the atom plus the slot's number
    -- in its segment, where a 'Check' in the enclosing block has said the
    -- whole run is in bounds (a rewrite of 'Load': "IR.Rewrite")
    LoadRun v (Atom v)
  | -- | elements a step apart: the element at the first atom plus the
    -- slot's number in its segment times the second, where a 'Check' of
    -- 'Fits' in the enclosing block has said the whole run is in bounds (a
    -- rewrite of 'Load': "IR.Rewrite"). The step is a word: one of all
    -- ones is a step of -1.
    LoadStep v (Atom v) (Atom v)
  | -- | whether the numbers from the first atom, by steps of the second
    -- (as an Int), as many as the third, are all at least 0 and below
    -- the fourth (which is at most 2^62)
    Within (Atom v) (Atom v) (Atom v) (Atom v)
  | -- | the sum of two words
    Add (Atom v) (Atom v)
  deriving (Functor, Foldable, Traversable)

-- | What is combined along a segment: a function of an accumulator's words
-- and an element's (one plan for each word of the result), where it starts,
-- each slot's element, and whether the slot holds one.
data Total v = Total
  { combine :: [Lam],
    initial :: [Atom v],
    inputs :: [Atom v],
    present :: Atom v,
    -- | the numbers the function captured
    captured :: [Atom v],
    -- | how many loops out it starts again: 0, with each segment of its
    -- block's loop; 1, with each segment of the loop that loop is in, so
    -- that it carries on from one segment to the next (a running total
    -- or a fold along a flattened loop); 2 or more, that many loops out (a
    -- loop flattened more than once). Of a 'Reduce' in a 'Finish': the
    -- reduction is carried too, its elements kept in reduce's order; -1 is
    -- the close of the enclosing block that ends it, and -2 one of a
    -- block between that passes it on (its one input is the variable of
    -- the close it passes on or ends).
    reach :: Int,
    -- | of a 'Scan' whose segment isn't its block's loop's: how many
    -- slots the segment has (a value of the block, the same at every
    -- slot of the segment). Scan's order is by a slot's place in its
    -- segment and by the segment's length (its last 0 to 7 slots are
    -- combined one at a time), so a scan lowered in a loop that is
    -- shorter than its segment (two loops combined), or that is one of
    -- the loops its segment is made of (a flattened loop: a 'reach' of 1
    -- or more), is told the length. Nothing: the loop's own length. (Of a
    -- 'Fold' in a 'Finish', a true Boolean says that it counts the slots
    -- its loop runs, so a loop that leaves early may: "IR.Rewrite".)
    whole :: Maybe (Atom v),
    -- | of a total that carries on from one segment to the next (a
    -- 'reach' of 1 or more): a Boolean of the enclosing block's slot, true
    -- where it starts again all the same. (A loop over the pieces of
    -- segments: a total along one of those segments carries on from a
    -- piece to the next, and starts again with the segment.)
    anew :: Maybe (Atom v)
  }
  deriving (Functor, Foldable, Traversable)

-- | Where an 'Emit' sends a slot's words: a buffer among the inputs.
data Sink v
  = -- | at the slot's place: its rank among all the slots that reach the
    -- statement, present or not (@into@)
    Store v
  | -- | after the last, where present (@collect@)
    Append v
  | -- | into an array itself, at the atom plus the slot's number in its
    -- segment, where present: a 'Store' that nothing can undo (a rewrite:
    -- "IR.Rewrite")
    StoreAt v (Atom v)
  deriving (Functor, Foldable, Traversable)

data Stmt v e
  = -- | Defines one variable.
    Let Ty (Exp v)
  | -- | Defines nothing. The run is abandoned if some slot has the first
    -- true and the second false.
    Check (Atom v) (Atom v)
  | -- | A loop inside this block: for each slot where the second atom is
    -- true, the body runs for each of as many new slots as the first says
    -- (a segment). The body ends in 'Finish'; this defines the variables
    -- its closes give, in order.
    Nested (Atom v) (Atom v) e
  | -- | The running value at each slot, in scan's order (the Loop README), with
    -- the starting value where a slot isn't present. Defines as many
    -- variables as the starting value has words.
    Scan (Total v)
  | -- | The running value at each slot, left to right, skipping slots that
    -- aren't present.
    ScanLeft (Total v)
  | -- | Defines nothing. A slot's words to a buffer, where present.
    Emit (Sink v) [Atom v] (Atom v)
  | -- | Defines one Boolean: true at the slots of a segment up to and
    -- including the first where the atom (a Boolean) is true, false at
    -- the slots after it (@takeThrough@'s cut).
    Until (Atom v)
  | -- | Defines nothing, and means nothing: it says that the third atom
    -- (a Boolean) is false at every slot where the first (an 'Until''s
    -- value, of the second) is. A loop whose every store and total is
    -- only of slots where the third is true can leave the rest of the
    -- segment.
    -- The number: how many loops out the first atom is carried from (a
    -- cut along a flattened loop: false at every slot after the cut's,
    -- in the segments after it too), 0 for an 'Until''s.
    Cut (Atom v) (Atom v) (Atom v) Int
  | -- | Defines nothing. Nothing the block does is of a slot where the
    -- first atom (an 'Until''s value, of the second) is false: the
    -- segment ends with the first slot where the second is true, and the
    -- loop leaves the rest of it (a rewrite of 'Cut', where every store,
    -- inner loop and total of the block is only of kept slots:
    -- "IR.Rewrite")
    -- The number: how many enclosing loops' segments end with that slot
    -- too (a cut along a flattened loop: the rows after it are of no
    -- use).
    Leave (Atom v) (Atom v) Int
  | -- | Defines a variable for each atom: at a segment's first slot the
    -- atom's value (a value of the enclosing block, or a constant), at
    -- every other slot what the block's 'Next' gave for it at the slot
    -- before. A block with one is run a slot at a time, in order, and no
    -- statement of it is a 'Scan' or a 'ScanLeft'. (A loop whose state is
    -- some words: a cursor over a flattened loop's rows.) The number: how
    -- many enclosing loops the variables are carried over, as a total's
    -- reach. Over one, a segment's first slot has what the 'Next' of the
    -- last slot of the segment before gave, and the atom's value only
    -- under a new segment of the enclosing loop; and so on outwards.
    Carried Int [(Ty, Atom v)]
  | -- | Defines nothing. Each first atom is a variable that a 'Carried' of
    -- the block defines; at the next slot it is the second atom's value
    -- at this one.
    Next [(Atom v, Atom v)]
  | -- | Defines nothing, and means nothing: it says that the next so many
    -- statements of the block are one piece for compiled code, where
    -- there is some (the last rewrite: "IR.Pieces"). Without the code
    -- they are run as they are.
    Piece Piece Int
  | -- | Defines nothing, and means nothing: something a rewrite found
    -- that a backend can use ("IR.Notes").
    Note (Note v)
  deriving (Functor)

-- | The length of a segment with no last slot (@Loop.nats@'s): more slots
-- than a run could take. A loop of so many ends only where a 'Leave' lets
-- it, so a program with one that has no 'Leave' is not run.
endless :: Word64
endless = 2 ^ (62 :: Int)

-- | What a rewrite found of the block a 'Note' is in.
data Note v
  = -- | Every variable of the block is the enclosing block's, a run of
    -- an array, or is written straight to an array or to the enclosing
    -- block. A backend that keeps a column of a batch for each variable
    -- needs none, for a batch that is one piece of a segment, and such a
    -- batch can be of any length.
    NoColumns
  | -- | The block stores nothing and has no loop in it: its segments can
    -- be worked out in any order, so several at once.
    AnyOrder
  | -- | The variable is stored into an array by a 'StoreAt' of the block,
    -- and what defines it (a function's result, a kernel's, a running
    -- total's) can write it there as it works it out.
    Straight v
  deriving (Eq, Functor, Foldable, Traversable)

-- | What the statements after a 'Piece' are.
data Piece
  = -- | 'Let's: one function over a batch (a kernel), or, with the
    -- slot's number among them, one loop over a segment that works the
    -- number out itself (a stage of Lets)
    OfLets
  | -- | statements that only a running total reads, then the total (a
    -- 'Scan' or a 'ScanLeft'): one loop over a segment (a stage)
    OfRunning
  | -- | statements that only the given closes of the block's 'Finish'
    -- read (by their places in it; all of one kind): one loop over a
    -- segment, which works the closes out
    OfCloses [Int]
  | -- | statements that only a store into an array reads, then the store
    -- (a 'StoreAt', at every slot): one loop over a segment, which loads,
    -- computes and stores each element. For arrays whose elements are
    -- stored in fewer than 64 bits: the loop is then one that works in
    -- lanes of the elements' width where the operations allow it.
    OfStore
  | -- | a block run a slot at a time ('sequential'), at its start: the
    -- next so many statements are the block's (with its pieces), and
    -- they are one function over a segment's slots, which takes the steps
    -- in order, each loop of the block a call of its stage
    -- ("IR.Kernel"'s stepper). Without it, the statements after it are
    -- run as they are.
    OfSteps
  deriving (Eq, Show)

-- | One value for each segment, in the enclosing block.
data Close v
  = -- | in reduce's order (the Loop README), the starting value where a slot
    -- isn't present
    Reduce (Total v)
  | -- | left to right, skipping slots that aren't present
    Fold (Total v)
  deriving (Functor, Foldable, Traversable)

data Ending v
  = -- | of a 'Nested' loop's body
    Finish [Close v]
  | -- | of the program: words it gives back
    Results [Atom v]
  deriving (Functor, Foldable, Traversable)

data BlockF v e
  = -- | a statement, then the rest of the block, which binds what the
    -- statement defines
    Then (Stmt v e) e
  | End (Ending v)
  deriving (Functor)

type Block = ABTN.Term BlockF V

-- | A statement, the variables it defines, and the rest of the block.
pattern Then' :: Stmt V Block -> [V] -> Block -> Block
pattern Then' s vs rest <- ABTN.TTm (Then s (ABTN.TAbss vs rest))
  where
    Then' s vs rest = ABTN.TTm (Then s (ABTN.TAbss vs rest))

pattern End' :: Ending V -> Block
pattern End' e = ABTN.TTm (End e)

{-# COMPLETE Then', End' #-}

instance Bifunctor Stmt where
  bimap f g = \case
    Let t e -> Let t (fmap f e)
    Check p ok -> Check (fmap f p) (fmap f ok)
    Nested l o b -> Nested (fmap f l) (fmap f o) (g b)
    Scan t -> Scan (fmap f t)
    ScanLeft t -> ScanLeft (fmap f t)
    Emit s ws p -> Emit (fmap f s) (map (fmap f) ws) (fmap f p)
    Until a -> Until (fmap f a)
    Carried r as -> Carried r [(t, fmap f a) | (t, a) <- as]
    Next ps -> Next [(fmap f v, fmap f a) | (v, a) <- ps]
    Cut u h k r -> Cut (fmap f u) (fmap f h) (fmap f k) r
    Leave u h o -> Leave (fmap f u) (fmap f h) o
    Piece k n -> Piece k n
    Note n -> Note (fmap f n)

instance Bifoldable Stmt where
  bifoldMap f g = \case
    Let _ e -> foldMap f e
    Check p ok -> foldMap f p <> foldMap f ok
    Nested l o b -> foldMap f l <> foldMap f o <> g b
    Scan t -> foldMap f t
    ScanLeft t -> foldMap f t
    Emit s ws p -> foldMap f s <> foldMap (foldMap f) ws <> foldMap f p
    Until a -> foldMap f a
    Carried _ as -> foldMap (foldMap f . snd) as
    Next ps -> foldMap (\(v, a) -> foldMap f v <> foldMap f a) ps
    Cut u h k _ -> foldMap f u <> foldMap f h <> foldMap f k
    Leave u h _ -> foldMap f u <> foldMap f h
    Piece _ _ -> mempty
    Note n -> foldMap f n

instance Bifunctor BlockF where
  bimap f g = \case
    Then s e -> Then (bimap f g s) (g e)
    End e -> End (fmap f e)

instance Bifoldable BlockF where
  bifoldMap f g = \case
    Then s e -> bifoldMap f g s <> g e
    End e -> foldMap f e

-- | How many variables a statement defines.
defines :: Stmt V Block -> Int
defines = \case
  Let {} -> 1
  Check {} -> 0
  Nested _ _ body -> closesOf body
  Scan t -> length (initial t)
  ScanLeft t -> length (initial t)
  Emit {} -> 0
  Until {} -> 1
  Carried _ as -> length as
  Next {} -> 0
  Cut {} -> 0
  Leave {} -> 0
  Piece {} -> 0
  Note {} -> 0
  where
    closesOf = \case
      Then' _ _ rest -> closesOf rest
      End' (Finish cs) -> sum [length (initial (totalOf c)) | c <- cs]
      End' (Results _) -> 0
    totalOf = \case
      Reduce t -> t
      Fold t -> t

-- | Whether a block is run a slot at a time: it has a 'Carried'.
sequential :: Block -> Bool
sequential = \case
  Then' (Carried _ _) _ _ -> True
  Then' _ _ rest -> sequential rest
  End' _ -> False

-- | The atoms a statement reads (not its body's).
stmtAtoms :: Stmt v e -> [Atom v]
stmtAtoms = \case
  Let _ e -> expAtoms e
  Check p ok -> [p, ok]
  Nested l o _ -> [l, o]
  Scan t -> totalAtoms t
  ScanLeft t -> totalAtoms t
  Emit sink ws p -> ws ++ [p] ++ [o | StoreAt _ o <- [sink]]
  Until a -> [a]
  Carried _ as -> map snd as
  Next ps -> concat [[v, a] | (v, a) <- ps]
  Cut u h k _ -> [u, h, k]
  Leave u h _ -> [u, h]
  Piece _ _ -> []
  Note _ -> []
  where
    totalAtoms t = initial t ++ inputs t ++ [present t] ++ captured t ++ maybe [] pure (whole t) ++ maybe [] pure (anew t)
    expAtoms = \case
      Apply _ as -> as
      And a b -> [a, b]
      Or a b -> [a, b]
      Not a -> [a]
      Select c a b -> [c, a, b]
      Eq a b -> [a, b]
      Lt a b -> [a, b]
      ToWord a -> [a]
      Truthy a -> [a]
      Index -> []
      Size _ -> []
      Load _ i -> [i]
      Search _ q -> [q]
      LoadRun _ i -> [i]
      LoadStep _ b s -> [b, s]
      Within b s n m -> [b, s, n, m]
      Add a b -> [a, b]

-- | A statement with each atom it reads replaced (not its body's).
mapAtoms :: (Atom v -> Atom v) -> Stmt v e -> Stmt v e
mapAtoms f = \case
  Let t e -> Let t (expr e)
  Check p ok -> Check (f p) (f ok)
  Nested l o b -> Nested (f l) (f o) b
  Scan t -> Scan (total f t)
  ScanLeft t -> ScanLeft (total f t)
  Emit sink ws p ->
    Emit
      (case sink of StoreAt a o -> StoreAt a (f o); other -> other)
      (map f ws)
      (f p)
  Until a -> Until (f a)
  Carried r as -> Carried r [(t, f a) | (t, a) <- as]
  -- (the variable is the Carried's: only the value is read)
  Next ps -> Next [(v, f a) | (v, a) <- ps]
  Cut u h k r -> Cut (f u) (f h) (f k) r
  Leave u h o -> Leave (f u) (f h) o
  Piece k n -> Piece k n
  Note n -> Note n
  where
    expr = \case
      Apply l as -> Apply l (map f as)
      And a b -> And (f a) (f b)
      Or a b -> Or (f a) (f b)
      Not a -> Not (f a)
      Select c a b -> Select (f c) (f a) (f b)
      Eq a b -> Eq (f a) (f b)
      Lt a b -> Lt (f a) (f b)
      ToWord a -> ToWord (f a)
      Truthy a -> Truthy (f a)
      Index -> Index
      Size a -> Size a
      Load a i -> Load a (f i)
      Search a q -> Search a (f q)
      LoadRun a i -> LoadRun a (f i)
      LoadStep a b s -> LoadStep a (f b) (f s)
      Within b s n m -> Within (f b) (f s) (f n) (f m)
      Add a b -> Add (f a) (f b)

total :: (Atom v -> Atom v) -> Total v -> Total v
total f (Total fs zs xs p cs r w a) = Total fs (map f zs) (map f xs) (f p) (map f cs) r (fmap f w) (fmap f a)

-- | An ending with each atom replaced.
mapEndingAtoms :: (Atom v -> Atom v) -> Ending v -> Ending v
mapEndingAtoms f = \case
  Finish cs -> Finish [case c of Reduce t -> Reduce (total f t); Fold t -> Fold (total f t) | c <- cs]
  Results as -> Results (map f as)

-- | What a run supplies for an input.
data InputTy
  = -- | a word of the run: a scalar's, a number a function captured, an
    -- offset
    InWord
  | -- | an array the program reads or stores into: what its elements
    -- are, and the width each is stored in
    InArray Kind Width
  | -- | a buffer of so many words a slot, for 'Store's or for 'Append's
    InBuffer Int
  deriving (Eq, Show)

-- | Whether an input is an array of words: Floats, Ints or Nats stored
-- in 64 bits, which a load or a store can copy as they are. Of another
-- array (Bits, or elements stored in fewer bits) a load widens each
-- element and a store narrows it.
wordsInput :: InputTy -> Bool
wordsInput = \case
  InArray k w -> k /= Bits && w == W64
  _ -> False

-- | For an array that compiled code can load from itself (a stage:
-- "Unison.Runtime.Loop.IR.Kernel"), what its elements are: the kind and
-- the width as one number, as in the array's header (the kind, plus four
-- times the width's place among 64, 32, 16 and 8 bits). Not Bits; and
-- Floats in 16 bits only where the machine has instructions to widen and
-- narrow them ('nativeHalf'): elsewhere the interpreter loads those.
loadTag :: InputTy -> Maybe Int
loadTag = \case
  InArray k w | k /= Bits && (nativeHalf || not (k == Floats && w == W16)) -> Just (fromEnum k + 4 * fromEnum w)
  _ -> Nothing

-- | Whether a 'StoreAt' can store into an input: an array of Floats, Ints
-- or Nats, of any width (the store narrows each word to the array's).
storesInto :: InputTy -> Bool
storesInto = \case
  InArray k _ -> k /= Bits
  _ -> False

-- | A program: its inputs (the free variables of its block) and its
-- block, which runs once and ends in 'Results'.
data Program = Program
  { inputs' :: [(V, InputTy)],
    top :: Block
  }

-- | The program as text, for traces.
pretty :: Program -> String
pretty (Program ins blk) =
  unlines $
    ["program (" ++ intercalate ", " [name v ++ " : " ++ show t | (v, t) <- ins] ++ ")"]
      ++ block 1 blk
  where
    ind d s = replicate (2 * d) ' ' ++ s
    name (Symbol n t) = kind t ++ show n
    kind = \case
      Var.User u | not (T.null u) -> T.unpack u
      _ -> "v"
    block :: Int -> Block -> [String]
    block d = \case
      Then' s vs rest -> stmt d s vs ++ block d rest
      End' (Finish cs) -> [ind d ("finish " ++ intercalate "; " (map close cs))]
      End' (Results as) -> [ind d ("results " ++ unwords (map atom as))]
    defs [] = ""
    defs vs = unwords (map name vs) ++ " = "
    stmt d s vs = case s of
      Let t e -> [ind d (defs vs ++ expr e ++ (if t == TBool then "  : Bool" else ""))]
      Check p ok -> [ind d ("check " ++ atom ok ++ " where " ++ atom p)]
      Nested l o body ->
        [ind d (defs vs ++ "loop " ++ atom l ++ " times" ++ (if o == LitB True then "" else " where " ++ atom o))]
          ++ block (d + 1) body
      Scan t -> [ind d (defs vs ++ "scan " ++ total t)]
      ScanLeft t -> [ind d (defs vs ++ "scanLeft " ++ total t)]
      Emit (Store b) ws p -> [ind d ("store " ++ name b ++ " " ++ unwords (map atom ws) ++ " where " ++ atom p)]
      Emit (Append b) ws p -> [ind d ("append " ++ name b ++ " " ++ unwords (map atom ws) ++ " where " ++ atom p)]
      Emit (StoreAt a o) ws p -> [ind d (name a ++ "[" ++ atom o ++ " + index] := " ++ unwords (map atom ws) ++ " where " ++ atom p)]
      Until a -> [ind d (defs vs ++ "until " ++ atom a ++ "  : Bool")]
      Carried r as -> [ind d (defs vs ++ "carried from " ++ unwords (map (atom . snd) as) ++ (if r > 0 then " over " ++ show r else ""))]
      Next ps -> [ind d ("next " ++ intercalate ", " [atom v ++ " := " ++ atom a | (v, a) <- ps])]
      Cut u h k _ -> [ind d ("cut where not " ++ atom u ++ " (until " ++ atom h ++ ") keeps " ++ atom k)]
      Leave u h o -> [ind d ("leave where not " ++ atom u ++ " (until " ++ atom h ++ ")" ++ (if o > 0 then ", and " ++ show o ++ " out" else ""))]
      Note n -> [ind d ("note: " ++ (case n of NoColumns -> "no columns"; AnyOrder -> "any order"; Straight v -> name v ++ " is written straight to its array"))]
      Piece k n -> [ind d ("piece of " ++ show n ++ ": " ++ (case k of OfLets -> "a kernel"; OfRunning -> "a running total's"; OfCloses is -> "of closes " ++ unwords (map show is); OfStore -> "a store's"; OfSteps -> "the block's steps"))]
    close = \case
      Reduce t -> "reduce " ++ total t
      Fold t -> "fold " ++ total t
    total (Total fs zs xs p _ r w a) =
      "<" ++ show (length fs) ++ " plans> from " ++ unwords (map atom zs) ++ " over " ++ unwords (map atom xs) ++ " where " ++ atom p ++ (if r > 0 then " carried " ++ show r else "") ++ maybe "" (\x -> " of " ++ atom x ++ " slots") w ++ maybe "" (\x -> " anew where " ++ atom x) a
    atom = \case
      Var v -> name v
      Lit w -> show w
      LitB b -> if b then "true" else "false"
    expr = \case
      Apply l as -> "plan" ++ (if planBits (lamPlan l) then "?" else "") ++ "(" ++ intercalate ", " (map atom as) ++ ")"
      And a b -> atom a ++ " and " ++ atom b
      Or a b -> atom a ++ " or " ++ atom b
      Not a -> "not " ++ atom a
      Select c a b -> "select " ++ atom c ++ " " ++ atom a ++ " " ++ atom b
      Eq a b -> atom a ++ " == " ++ atom b
      Lt a b -> atom a ++ " < " ++ atom b
      ToWord a -> "word " ++ atom a
      Truthy a -> "truthy " ++ atom a
      Index -> "index"
      Size a -> "size " ++ name a
      Load a i -> name a ++ "[" ++ atom i ++ "]"
      Search a q -> "search " ++ name a ++ " " ++ atom q
      LoadRun a i -> name a ++ "[" ++ atom i ++ " + index]"
      LoadStep a b s -> name a ++ "[" ++ atom b ++ " + index * " ++ atom s ++ "]"
      Within b s n m -> atom n ++ " from " ++ atom b ++ " by " ++ atom s ++ " within " ++ atom m
      Add a b -> atom a ++ " + " ++ atom b

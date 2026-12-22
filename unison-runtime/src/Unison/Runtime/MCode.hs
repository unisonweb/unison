{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
-- See the note in Stack.hs: the JIT relies on GCombInfo's optimized layout.
{-# OPTIONS_GHC -O2 -funbox-strict-fields #-}

module Unison.Runtime.MCode
  ( Args' (..),
    Args (..),
    FieldRef (..),
    RecordShape (..),
    mkRecordShape,
    shapeSlot,
    recordShape,
    recordShapeFrom,
    RefNums (..),
    MLit (..),
    GInstr (..),
    Instr,
    RInstr,
    GSection (.., MatchT, MatchW),
    RSection,
    Section,
    GComb (.., Lam),
    FrameLayout (..),
    emptyLayout,
    layoutPadding,
    widePadding,
    Deopt (..),
    BaseFrame (..),
    Slot (..),
    GCombInfo (..),
    NativeCell,
    readNativeCode,
    readNativeEntry,
    writeNativeCode,
    bumpNativeCount,
    readNativeCount,
    writeNativeCount,
    claimNativeCell,
    nativeRegisterEntryOffset,
    writeNativeRegisterEntry,
    releaseNativeCell,
    takeNativeCell,
    nativeCellRequested,
    readNativeVerdict,
    writeNativeVerdict,
    NativeCellPool (..),
    newNativeCells,
    nativeCellAt,
    newNativeCellPool,
    takeNativeCells,
    growNativeCellPool,
    noNativeCell,
    attachNativeCells,
    Comb,
    RComb (..),
    RCombInfo,
    GCombs,
    RCombs,
    CombIx (..),
    GRef (..),
    RRef,
    Ref,
    Prim1 (..),
    Prim2 (..),
    GBranch (..),
    Arm (..),
    ConstructorArity,
    armSection,
    Branch,
    RBranch,
    RecordFieldMappings (..),
    emptyRecordFieldMappings,
    convertFieldNamesToRefs,
    emitCombs,
    Emitted (..),
    DeoptGap,
    preparedGroup,
    rewrittenLambdas,
    emitComb,
    emptyRCtx,
    resolveCombs,
    sanitizeCombsOfForeignFuncs,
    absurdCombs,
    emptyRNs,
    argsToLists,
    argsToArgs',
    countArgs,
    pushCount,
    combRef,
    combDeps,
    combTypes,
    prettyCombs,
    prettyComb,
    prettySection,
    prettyIns,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.RWS
import Control.Monad.Reader
import Control.Monad.State.Strict
import Control.Monad.Trans.Writer.CPS (WriterT, runWriterT)
import Data.Bifoldable (Bifoldable (..))
import Data.Bifunctor (Bifunctor, bimap, first)
import Data.Bitraversable (Bitraversable (..), bifoldMapDefault, bimapDefault)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Coerce
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List (intersperse)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Primitive.PrimArray
import Data.Primitive.PrimArray qualified as PA
import Data.Semigroup (Max (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Traversable (for)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Void (Void, absurd)
import Data.Word (Word16, Word64)
import Foreign.Marshal.Alloc (callocBytes)
import Foreign.Ptr (WordPtr (..), nullPtr, plusPtr, ptrToWordPtr, wordPtrToPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.Exts (Word (W#), Word#, atomicCasWordAddr#, atomicReadWordAddr#, atomicWriteWordAddr#, eqWord#, isTrue#, plusAddr#)
import GHC.IO (IO (..))
import GHC.Ptr (Ptr (..))
import GHC.Stack (HasCallStack)
import System.IO.Unsafe (unsafePerformIO)
import Unison.ABT.Normalized (pattern TAbss)
import Unison.Reference (Reference, showShort)
import Unison.Referent (Referent)
import Unison.Runtime.ANF
  ( ANormal,
    Branched (..),
    CTag,
    Direction (..),
    Func (..),
    Mem (..),
    PackedTag (..),
    SuperGroup (..),
    SuperNormal (..),
    packTags,
    pattern TApp,
    pattern TBLit,
    pattern TBox,
    pattern TDiscard,
    pattern TFOp,
    pattern TFrc,
    pattern THnd,
    pattern TLets,
    pattern TLit,
    pattern TLocal,
    pattern TMatch,
    pattern TName,
    pattern TPrm,
    pattern TShift,
    pattern TUpdate,
    pattern TVar,
  )
import Unison.Runtime.ANF qualified as ANF
import Unison.Runtime.Foreign.Function.Type (ForeignFunc (..), foreignFuncBuiltinName)
import Unison.Runtime.InternalError (internalBug)
import Unison.Runtime.MCode.Explode
import Unison.Runtime.MCode.Wide (letYields, wideBody, wideCon)
import Unison.Runtime.Wide (wideK, wideOn, wideWidth)
import Unison.Util.BiMap (BiMap)
import Unison.Util.BiMap qualified as BiMap
import Unison.Util.Bytes (Bytes)
import Unison.Util.EnumContainers as EC
import Unison.Util.Monoid (foldMapM)
import Unison.Util.Text (Text)
import Unison.Var (Var)

-- This outlines some of the ideas/features in this core
-- language, and how they may be used to implement features of
-- the surface language.

-----------------------
-- Delimited control --
-----------------------

-- There is native support for delimited control operations in
-- the core language. This means we can:
--   1. delimit a block of code with an integer tagged prompt,
--      which corresponds to pushing a frame onto the
--      continuation with said tag
--   2. capture a portion of the continuation up to a particular
--      tag frame and turn it into a value, which _removes_ the
--      tag frame from the continuation in the process
--   3. push such a captured value back onto the continuation

-- TBD: Since the captured continuations in _delimited_ control
-- are (in this case impure) functions, it may make sense to make
-- the representation of functions support these captured
-- continuations directly.

-- The obvious use case of this feature is effects and handlers.
-- Delimiting a block with a prompt is part of installing a
-- handler for said block at least naively. The other part is
-- establishing the code that should be executed for each
-- operation to be handled.

-- It's important (I believe) in #2 that the prompt be removed
-- from the continuation by a control effect. The captured
-- continuation not being automatically delimited corresponds to
-- a shallow handler's obligation to re-establish the handling of
-- a re-invoked computation if it wishes to do so. The delimiter
-- being removed from the capturing code's continuation
-- corresponds to a handler being allowed to yield effects from
-- the same siganture that it is handling.

-- In special cases, it should be possible to omit use of control
-- effects in handlers. At the least, if a handler case resumes
-- the computation in tail position, it should be unnecessary to
-- capture the continuation at all. If all cases act this way, we
-- don't need a delimiter, because we will never capture.

-- TBD: it may make more sense to have prompt pushing be part of
-- some other construct, due to A-normal forms of the code.

-----------------------------
-- Unboxed sum-of-products --
-----------------------------

-- It is not usually stated this way, but one of the core
-- features of the STG machine is that functions/closures can
-- return unboxed sum-of-products types. This is actually the way
-- _all_ data types work in STG. The discriminee of a case
-- statement must eventually return by pushing several values
-- onto the stack (the product part) and specifying which branch
-- to return to (the sum part).

-- The way heap allocated data is produced is that an
-- intermediate frame may be in the continuation that grabs this
-- information from the local storage and puts it into the heap.
-- If this frame were omitted, only the unboxed component would
-- be left. Also, in STG, the heap allocated data is just a means
-- of reconstructing its unboxed analogue. Evaluating a heap
-- allocated data type value just results in pushing its stored
-- fields back on the stack, and immediately returning the tag.

-- The portion of this with the heap allocation frame omitted
-- seems to be a natural match for the case analysis portion of
-- handlers. A naive implementation of an effect algebra is as
-- the data type of the polynomial functor generated by the
-- signature, and handling corresponds to case analysis. However,
-- in a real implementation, we don't want a heap allocated
-- representation of this algebra, because its purpose is control
-- flow. Each operation will be handled once as it occurs, and we
-- won't save work by remembering some reified representation of
-- which operations were used.

-- Since handlers in unison are written as functions, it seems to
-- make sense to define a calling convention for unboxed
-- sum-of-products as arguments. Variable numbers of stack
-- positions could be pushed for such arguments, with tags
-- specifying which case is being provided.

-- TBD: sum arguments to a function correspond to a product of
-- functions, so it's possible that the calling convention for
-- these functions should be similar to returning to a case,
-- where we push arguments and then select which of several
-- pieces of code to jump to. This view also seems relevant to
-- the optimized implementation of certain forms of handler,
-- where we want effects to just directly select some code to
-- execute based on state that has been threaded to that point.

-- One thing to note: it probably does not make sense to
-- completely divide returns into unboxed returns and allocation
-- frames. The reason this works in STG is laziness. Naming a
-- computation with `let` does not do any evaluation, but it does
-- allocate space for its (boxed) result. The only thing that
-- _does_ demand evaluation is case analysis. So, if a value with
-- sum type is being evaluated, we know it must be about to be
-- unpacked, and it makes little sense to pack it on the stack,
-- though we can build a closure version of it in the writeback
-- location established by `let`.

-- By contrast, in unison a `let` of a sum type evaluates it
-- immediately, even if no one is analyzing it. So we might waste
-- work rearranging the stack with the unpacked contents when we
-- only needed the closure version to begin with. Instead, we
-- gain the ability to make the unpacking operation use no stack,
-- because we know what we are unpacking must be a value. Turning
-- boxed function calls into unboxed versions thus seems like a
-- situational optimization, rather than a universal calling
-- convention.

-------------------------------
-- Delimited Dynamic Binding --
-------------------------------

-- There is a final component to the implementation of ability
-- handlers in this runtime system, and that is dynamically
-- scoped variables associated to each prompt. Each prompt
-- corresponds to an ability signature, and `reset` to a handler
-- for said signature, but we need storage space for the code
-- installed by said handler. It is possible to implement
-- dynamically scoped variables entirely with delimited
-- continuations, but it is more efficient to keep track of the
-- storage directly when manipulating the continuations.

-- The dynamic scoping---and how it interacts with
-- continuations---corresponds to the nested structure of
-- handlers. Installing a handler establishes a variable scope,
-- shadowing outer scopes for the same prompt. Shifting, however,
-- can exit these scopes dynamically. So, for instance, if we
-- have a structure like:

--    reset 0 $ ...
--      reset 1 $ ...
--        reset 0 $ ...
--          shift 1 <E>

-- We have nested scopes 0>1>0, with the second 0 shadowing the
-- first. However, when we shift to 1, the inner 0 scope is
-- captured into the continuation, and uses of the 0 ability in
-- <E> will be handled by the outer handler until it is shadowed
-- again (and the captured continuation will re-establish the
-- shadowing).

-- Mutation of the variables is possible, but mutation only
-- affects the current scope. Essentially, the dynamic scoping is
-- of mutable references, and when scope changes, we switch
-- between different references, and the mutation of each
-- reference does not affect the others. The purpose of the
-- mutation is to enable more efficient implementation of
-- certain recursive, 'deep' handlers, since those can operate
-- more like stateful code than control operators.

data Sandboxed = Tracked | Untracked
  deriving (Show, Eq, Ord)

data Args'
  = Arg1 !Int
  | Arg2 !Int !Int
  | -- frame index of each argument to the function
    ArgN {-# UNPACK #-} !(PrimArray Int)
  | ArgR !Int !Int
  deriving (Show)

data Args
  = ZArgs
  | VArg1 !Int
  | VArg2 !Int !Int
  | VArgR !Int !Int
  | VArgN {-# UNPACK #-} !(PrimArray Int)
  | VArgV !Int
  deriving (Show, Eq, Ord)

argsToArgs' :: Args -> Args'
argsToArgs' = \case
  ZArgs -> ArgN PA.emptyPrimArray
  VArg1 i -> Arg1 i
  VArg2 i j -> Arg2 i j
  VArgR i l -> ArgR i l
  VArgN us -> ArgN us
  VArgV n -> ArgR 0 n
{-# INLINEABLE argsToArgs' #-}

-- | Efficient mapping for record field names
newtype FieldRef = FieldRef Word64
  deriving newtype (Show, Eq, Ord, Enum, EnumKey)

-- | The shape of a record: which fields it has, and where each one sits in a
-- record value's slots.
--
-- One of these is built per record-construction site and is carried by every
-- value built there. Reaching it from the value is what lets `Eq` and
-- `compareClosure` -- which are pure, with no access to the code cache --
-- order two records of *different* shapes by field name. That case is
-- reachable: two records with different fields can be compared once they are
-- wrapped in `Any`, which erases their types.
data RecordShape = RecordShape
  { -- | Interned id for this field set. Not used for ordering: it is handed
    -- out in allocation order, which is why ordering goes through
    -- 'shapeFields' instead.
    shapeRef :: !ANF.RecordRef,
    -- | The record's field names, ascending. Slot @i@ of a record value holds
    -- the value of @shapeFields ! i@.
    shapeFields :: !(Vector ANF.FieldName),
    -- | The field numbers ('FieldRef'), ascending; with 'shapeSlots' the
    -- slot of each field, for 'RecUnpack' and 'RecSet'. Two unboxed arrays
    -- searched by 'shapeSlot' rather than a map: a lookup is a binary search
    -- over a few words, and native code does the same search over the
    -- @ByteArray#@s (unison_jit_rec_pos). Built by 'mkRecordShape'.
    shapeKeys :: !(PrimArray Word64),
    -- | The slot of the field at the same index of 'shapeKeys'.
    shapeSlots :: !(PrimArray Int)
  }
  deriving stock (Show)

-- | A shape from its reference, its field names ascending, and the number of
-- each field in that order (so the field at slot @i@ has number @refs !! i@).
mkRecordShape :: ANF.RecordRef -> Vector ANF.FieldName -> [FieldRef] -> RecordShape
mkRecordShape ref names refs =
  RecordShape
    { shapeRef = ref,
      shapeFields = names,
      shapeKeys = PA.primArrayFromList (map (\(FieldRef k, _) -> k) sorted),
      shapeSlots = PA.primArrayFromList (map snd sorted)
    }
  where
    sorted = M.toAscList (M.fromList (zip refs [0 ..]))

-- | The slot of a field in a record of this shape: a binary search of
-- 'shapeKeys'. A field the shape lacks is an error, not a result: typechecked
-- code only reads fields the record has, so there is nothing to recover
-- from, and nothing to allocate on the way out.
shapeSlot :: RecordShape -> FieldRef -> Int
shapeSlot shape (FieldRef k) = go 0 (PA.sizeofPrimArray keys)
  where
    keys = shapeKeys shape
    go !lo !hi
      | lo >= hi = error ("shapeSlot: no field " ++ show k ++ " in record " ++ show (V.toList (shapeFields shape)))
      | otherwise =
          let mid = (lo + hi) `div` 2
              k' = PA.indexPrimArray keys mid
           in if k' < k
                then go (mid + 1) hi
                else
                  if k' > k
                    then go lo mid
                    else PA.indexPrimArray (shapeSlots shape) mid
{-# INLINE shapeSlot #-}

-- | Records are equal and ordered by field name, never by 'shapeRef', so that
-- the result doesn't depend on the order field names happened to be interned.
instance Eq RecordShape where
  s1 == s2 = shapeFields s1 == shapeFields s2

instance Ord RecordShape where
  compare s1 s2 = compare (shapeFields s1) (shapeFields s2)

-- | Build the shape for a record schema from already-interned field names.
-- Returns Nothing if any of them is unknown, which shouldn't happen for a
-- schema that is itself already interned.
recordShapeFrom ::
  RecordFieldMappings ->
  ANF.RecordRef ->
  ANF.RecordSchema ->
  Maybe RecordShape
recordShapeFrom (RecordFieldMappings _ m) ref (ANF.RecordSchema fields) = do
  let names = V.fromList (Set.toAscList fields)
  refs <- traverse (\n -> BiMap.lookupL n m) names
  pure (mkRecordShape ref names (V.toList refs))

-- | Build the shape for a record schema, assigning a 'FieldRef' to any field
-- name not yet seen.
recordShape ::
  (MonadState RecordFieldMappings m) =>
  ANF.RecordRef ->
  ANF.RecordSchema ->
  m RecordShape
recordShape ref (ANF.RecordSchema fields) = do
  let names = V.fromList (Set.toAscList fields)
  refs <- convertFieldNamesToRefs names
  pure (mkRecordShape ref names (V.toList refs))

argsToLists :: Args -> [Int]
argsToLists = \case
  ZArgs -> []
  VArg1 i -> [i]
  VArg2 i j -> [i, j]
  VArgR i l -> take l [i ..]
  VArgN us -> primArrayToList us
  VArgV _ -> internalBug [] "argsToLists: DArgV"
{-# INLINEABLE argsToLists #-}

countArgs :: Args -> Int
countArgs ZArgs = 0
countArgs (VArg1 {}) = 1
countArgs (VArg2 {}) = 2
countArgs (VArgR _ l) = l
countArgs (VArgN us) = sizeofPrimArray us
countArgs (VArgV {}) = internalBug [] "countArgs: DArgV"
{-# INLINEABLE countArgs #-}

-- The first six constructors are the ones the interpreter dispatches on
-- most (measured 2026-10-15; "Layouts" in JIT/design.md): GHC
-- gives a type's first six constructors their own pointer tags, and a case
-- on any later one reads the info table. Nothing serializes or orders by
-- this order; the Tag instances are explicit.
data Prim1
  = VWLS -- viewl
  | VWRS -- viewr
  | SIZS -- size
  | SIZT -- size
  | UCNS -- uncons
  | REFR -- Ref.read
  | -- integral
    DECI -- decrement
  | DECN
  | INCI -- increment
  | INCN
  | NEGI -- negate
  | SGNI -- signum
  | LZRO -- leadingZeroes
  | TZRO -- trailingZeroes
  | COMN -- complement
  | COMI -- complement
  | POPC -- popCount
  -- floating
  | ABSF -- abs
  | EXPF -- exp
  | LOGF -- log
  | SQRT -- sqrt
  | COSF -- cos
  | ACOS -- acos
  | COSH -- cosh
  | ACSH -- acosh
  | SINF -- sin
  | ASIN -- asin
  | SINH -- sinh
  | ASNH -- asinh
  | TANF -- tan
  | ATAN -- atan
  | TANH -- tanh
  | ATNH -- atanh
  | ITOF -- intToFloat
  | NTOF -- natToFloat
  | CEIL -- ceiling
  | FLOR -- floor
  | TRNF -- truncate
  | RNDF -- round
  | TRNC -- truncate
  -- Bools
  | NOTB -- not
  -- text
  | USNC -- unsnoc
  | ITOT -- intToText
  | NTOT -- natToText
  | FTOT -- floatToText
  | TTOI -- textToInt
  | TTON -- textToNat
  | TTOF -- textToFloat
  | PAKT -- pack
  | UPKT -- unpack
  -- sequence
  | PAKB -- pack
  | UPKB -- unpack
  | SIZB -- size
  | FLTB -- flatten
  -- code
  | MISS -- isMissing
  | CACH -- cache
  | LKUP -- lookup
  | LOAD -- load
  | CVLD -- validate
  | VALU -- value
  | TLTT --  Term.Link.toText
  | SPEC -- specialize a closure on what it has captured
  | RTIR -- runtime.ir
  -- debug
  | DBTX -- debug text
  | SDBL -- sandbox link list
  | -- Refs
    REFN -- Ref.new
  | RRFC
  | TIKR
  deriving (Show, Eq, Ord, Enum, Bounded)

-- The first six constructors are the ones the interpreter dispatches on
-- most (measured 2026-10-15; "Layouts" in JIT/design.md): GHC
-- gives a type's first six constructors their own pointer tags, and a case
-- on any later one reads the info table. Nothing serializes or orders by
-- this order; the Tag instances are explicit.
data Prim2
  = ADDN
  | EQLN
  | LESN
  | DRPN -- dropn
  | LEQN
  | MULN
  | -- integral
    ADDI -- +
  | SUBI -- -
  | SUBN
  | MULI
  | DIVI -- /
  | DIVN
  | MODI -- mod
  | MODN
  | SHLI -- shiftl
  | SHLN
  | SHRI -- shiftr
  | SHRN
  | POWI -- pow
  | POWN
  | EQLI -- ==
  | NEQI -- !=
  | NEQN
  | LEQI -- <=
  | LESI -- <
  | ANDN -- and
  | ANDI
  | IORN -- or
  | IORI
  | XORN -- xor
  | XORI
  | -- floating
    EQLF -- ==
  | NEQF -- !=
  | LEQF -- <=
  | LESF -- <
  | ADDF -- +
  | SUBF -- -
  | MULF
  | DIVF -- /
  | ATN2 -- atan2
  | POWF -- pow
  | LOGB -- logBase
  | MAXF -- max
  | MINF -- min
  | CAST -- unboxed runtime type cast (int to nat, etc.)
  -- Bools
  | ANDB -- and
  | IORB -- or
  -- universal
  | EQLU -- ==
  | CMPU -- compare
  | LEQU -- <=
  | LESU -- <
  -- text
  | DRPT -- drop
  | CATT -- append
  | TAKT -- take
  | IXOT -- indexof
  | EQLT -- ==
  | LEQT -- <=
  | LEST -- <
  -- sequence
  | DRPS -- drop
  | CATS -- append
  | TAKS -- take
  | CONS -- cons
  | SNOC -- snoc
  | IDXS -- index
  | SPLL -- splitLeft
  | SPLR -- splitRight
  -- bytes
  | TAKB -- take
  | DRPB -- drop
  | IDXB -- index
  | CATB -- append
  | IXOB -- indexof
  -- general
  | THRO -- throw
  | TRCE -- trace
  -- code
  | SDBX -- sandbox
  | SDBV -- sandbox Value
  -- Refs
  | REFW -- Ref.write
  deriving (Show, Eq, Ord, Enum, Bounded)

data MLit
  = MI !Int
  | MN !Word64
  | MC !Char
  | MD !Double
  | MT !Text
  | MM !Referent -- Term Link
  | MY !Reference -- Type Link
  deriving (Show, Eq, Ord)

type Instr = GInstr CombIx

type RInstr val = GInstr (RComb val)

-- Instructions for manipulating the data stack in the main portion of
-- a block
-- The first six constructors are the ones the interpreter dispatches on
-- most (measured 2026-10-15; "Layouts" in JIT/design.md): GHC
-- gives a type's first six constructors their own pointer tags, and a case
-- on any later one reads the info table. Nothing serializes or orders by
-- this order; the Tag instances are explicit.
data GInstr comb
  = -- 2-argument unboxed primitive operations
    Prim2
      !Prim2 -- primitive instruction
      !Int -- index of first prim argument
      !Int -- index of second prim argument
  | -- Push a particular value onto the appropriate stack
    Lit !MLit -- value to push onto the stack
  | -- 1-argument primitive operations
    Prim1
      !Prim1 -- primitive instruction
      !Int -- index of prim argument
  | -- Call out to a Haskell function.
    ForeignCall
      !Bool -- catch exceptions
      !ForeignFunc -- FFI call
      !Args -- arguments
  | -- Pack a data type value into a closure and place it
    -- on the stack.
    Pack
      !PackedTag -- tag: the type's number and the constructor's
      !Args -- arguments to pack
  | -- This is essentially the opposite of `Call`. Pack a given
    -- statically known function into a closure with arguments.
    -- No stack is necessary, because no nested evaluation happens,
    -- so the instruction directly takes a follow-up.
    Name !(GRef comb) !Args
  | -- Use a check-and-set ticket to update a reference
    -- (ref stack index, ticket stack index, new value stack index)
    RefCAS !Int !Int !Int
  | -- Call a dynamically loaded function. The vacuous form of this
    -- instruction is due to the very limited circumstances it can be
    -- called in. Foreign DLL functions are only loaded at runtime, so
    -- never inlined. This means that this instruction always occurs in
    -- the special form produced by the loading function. The entire
    -- body of the closure is `Ins DLLCall (Yield $ VArg1 0)`, and the
    -- arguments to the closure are the loaded DLL function followed by
    -- all its arguments. The function knows how many arguments it
    -- takes, so we don't need to store that information here.
    DLLCall
  | -- Set the value of an affine reference. Note that references are
    -- shared for the prompts of simultaneously installed affine
    -- handlers, so setting one sets all.
    --
    -- Also note: this corresponds to the `handle` part of a recursive
    -- handler, meaning the handler would normally be put back on the
    -- stack. So, this adds itself back to the current affine
    -- environment unless a flag indicates that it's unnecessary.
    SetAff
      !Bool -- is the env update necessary
      !Int -- stack index of the affine handler information
      !Int -- the stack index of the closure to store
  | -- Capture the continuation up to a given marker.
    Capture !Word64 -- the prompt tag
  | -- Discard the continuation up to a given marker.
    Discard !Int -- the index of the affine handler info
  | -- Dump some debugging information about the machine state to
    -- the screen.
    Info !String -- prefix for output
  | -- Write a small data constructor as a wide variable
    -- (Unison.Runtime.Wide): 'wideWidth' new slots, the value slot on top
    -- holding the packed tag and the witness of the field count, the
    -- fields in the slots below. Nothing is allocated.
    PackWide
      !PackedTag
      -- whether to write the slots at the frame's base as the frame's
      -- only slots, for a constructor in tail position: the Yield of
      -- exactly those slots that follows then moves nothing
      !Bool
      -- fields, at most 'wideK'
      !Args
  | -- Box a wide variable in place: when its value slot holds a witness,
    -- the heap object built from it and the field slots replaces it, so
    -- the slot holds an ordinary value from here on and the frame keeps
    -- its layout. Emitted where a wide variable escapes.
    Box
      -- the variable's value slot
      !Int
  | -- Pack a record type into a closure and place it on the stack.
    -- The args arrive in ascending field-name order, matching the shape's
    -- slot order.
    RecPack
      !RecordShape
      -- values to pack
      !Args
  | -- Unpack a set of fields from a record on the boxed stack.
    -- It may be a subset of the record's fields, so the slot each one sits in
    -- is read from the shape carried by the value rather than baked in here:
    -- one pattern can match records of several different shapes, in which a
    -- given field sits at a different slot.
    RecUnpack
      !(Vector FieldRef {- fields to unpack -})
      !Int {- index of record on boxed stack -}
  | -- Replace one field of a record on the boxed stack with a new value,
    -- keeping the record's own field set (and so its shape).
    --
    -- `args` is the record and its new value. As with 'RecUnpack' the slot the
    -- field sits in is read from the *value's* shape, so the same code works
    -- for records built at any construction site.
    RecSet
      !FieldRef {- field to replace -}
      !Args {- the record and the new value -}
  | -- Print a value on the unboxed stack
    Print !Int -- index of the primitive value to print
  | -- Put a delimiter and initial handler on the continuation.
    -- If the context is affine, and there is an affine handler
    -- available, it will be used. Otherwise the non-affine handler
    -- will be used.
    Reset
      !(EnumSet Word64) -- prompt ids
      !Int -- stack index of associated non-affine closure
      !(Maybe Int) -- stack index of affine closure
  | -- Push the local context of an affine handler into the continuation
    InLocal
      !Int -- stack index of the affine handler information
  | -- Fork thread evaluating delayed computation on boxed stack
    Fork !Int
  | -- Atomic transaction evaluating delayed computation on boxed stack
    Atomically !Int
  | -- Build a sequence consisting of a variable number of arguments
    Seq !Args
  | -- Force a delayed expression, catching any runtime exceptions involved
    TryForce !Int
  | -- Attempted to use a builtin that was not allowed in the current sandboxing context.
    SandboxingFailure !Text.Text -- The name of the builtin which failed was sandboxed.
  | -- keep a value alive while subsequent computations are run
    KeepAlive !Int
  | -- create a new foreign pointer with a unison finalizer
    NewForeignPtr
      !Int -- finalizer index
      !Int -- pointer index
  | -- add a unison finalizer to a foreign pointer
    AddFinalizer
      !Int -- foreign pointer index
      !Int -- finalizer index
  | -- build a C-callable function pointer from a Unison function
    MkCallback
      !Int -- FFI spec index
      !Int -- Unison function index
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

type Section = GSection CombIx

type RSection val = GSection (RComb val)

-- The first six constructors are the ones the interpreter dispatches on
-- most (measured 2026-10-15; "Layouts" in JIT/design.md): GHC
-- gives a type's first six constructors their own pointer tags, and a case
-- on any later one reads the info table. Nothing serializes or orders by
-- this order; the Tag instances are explicit.
data GSection comb
  = -- Prefix an instruction onto a section
    Ins !(GInstr comb) !(GSection comb)
  | -- This is the 'fast path', for when we statically know we're
    -- making an exactly saturated call to a statically known
    -- function. This allows skipping various checks that can cost
    -- time in very tight loops. This also allows skipping the
    -- stack check if we know that the current stack allowance is
    -- sufficient for where we're jumping to.
    Call
      !Bool -- skip stack check
      !CombIx
      {- Lazy! Might be cyclic -} comb
      !Args -- arguments
  | -- Branch on a data type without dumping the tag onto the unboxed
    -- stack.
    DMatch
      !(Maybe Reference) -- expected data type
      !Int -- index of data item on boxed stack
      !(GBranch comb) -- branches, each arm with the field count it binds
  | -- Sequence two sections. The second is pushed as a return
    -- point for the results of the first. Stack modifications in
    -- the first are lost on return to the second.
    --
    -- The stored CombIx is a combinator that contains the second
    -- section, which can be used to reconstruct structures that
    -- throw away the section, like serializable continuation values.
    -- Code generation will emit the section as its own combinator,
    -- but also include it directly here.
    Let
      !(GSection comb) -- binding
      !CombIx -- body section refrence
      !Int -- stack safety
      !(GSection comb) -- body code
      !(Ptr NativeCell) -- native code cell of the body's combinator (the re-entry point)
  | -- Yield control to the current continuation, with arguments
    Yield !Args -- values to yield
  | -- Apply a function to arguments. This is the 'slow path', and
    -- handles applying functions from arbitrary sources. This
    -- requires checks to determine what exactly should happen.
    App
      !Bool -- skip argument check for known calling convention
      !(GRef comb) -- function to call
      !Args -- arguments
  | -- Jump to a captured continuation value.
    Jump
      !Int -- index of captured continuation
      !Args -- arguments to send to continuation
  | -- Branch on the value in the unboxed data stack
    Match
      !Int -- index of unboxed item to match on
      !(GBranch comb) -- branches
  | -- Throw an exception with the given message
    Die String
  | -- Immediately stop a thread of interpretation. This is more of
    -- a debugging tool than a proper operation to target.
    Exit
  | -- Branch on a numeric type without dumping it to the stack
    NMatch
      !(Maybe Reference) -- expected data type
      !Int -- index of data item on boxed stack
      !(GBranch comb) -- branches
  | -- Branch on a request representation without dumping the tag
    -- portion to the unboxed stack.
    RMatch
      !Int -- index of request item on the boxed stack
      !(GSection comb) -- pure case
      !(EnumMap Word64 (GBranch comb)) -- effect cases, by ability number
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

data CombIx
  = CIx
      !Reference -- top reference
      !Word64 -- top level
      !Word64 -- section
  deriving (Eq, Ord, Show)

combRef :: CombIx -> Reference
combRef (CIx r _ _) = r

--
data RefNums = RN
  { -- maps type references to their number in the runtime
    dnum :: Reference -> Word64,
    -- cnum maps combinator references to their number
    cnum :: Reference -> Word64,
    -- anum maps combinator references to their main arity
    anum :: Reference -> Maybe Int,
    -- | the specialisations of a combinator of this batch
    -- (Unison.Runtime.MCode.Explode): its call patterns, in worker order
    explode :: Reference -> Maybe [Pattern],
    -- | the product a combinator of this batch returns on every path
    -- (Unison.Runtime.MCode.Explode): it has a product-return worker
    retOf :: Reference -> Maybe Shape,
    -- Map record schemas into their runtime reference
    recNum :: ANF.RecordSchema -> ANF.RecordRef,
    -- | whether the emitter's rewrites (Unison.Runtime.MCode.Explode) may
    -- run on this batch, as far as the process's settings let them
    -- ('rewritesOn'): off to load a batch unoptimized when a table of the
    -- rewritten code could not be built ('emitCombs')
    rewrites :: Bool
  }

emptyRNs :: RefNums
emptyRNs = RN mt mt (const Nothing) (const Nothing) (const Nothing) mt True
  where
    mt _ = internalBug [] "RefNums: empty"

type Comb = GComb Void CombIx

-- Actual information for a proper combinator. The GComb type is no
-- longer strictly a 'combinator.'
data GCombInfo comb
  = LamI
      !Int -- Number of arguments
      !Int -- Maximum needed frame size
      !(GSection comb) -- Entry
      !(Ptr NativeCell) -- Where the JIT keeps this combinator's compiled code
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

-- | A native code cell (see unison-runtime/src/Unison/Runtime/JIT/design.md): the mutable part of a
-- combinator, 40 bytes outside the Haskell heap, never moved and never
-- freed, so generated code can refer to it by address. As a C struct:
--
-- > struct cell {
-- >   void    *code;    // offset 0: the compiled entry point, NULL until compiled
-- >   int64_t  count;   // offset 8: calls made while code was NULL
-- >   int64_t  state;   // offset 16: 0 not yet requested, 1 queued, 2 taken by the compile thread
-- >   int64_t  verdict; // offset 24: whether it is worth compiling (see readNativeVerdict)
-- >   void    *entry;   // offset 32: the register entry, for native callers in other modules
-- > };
--
-- The state only moves forward, so a combinator is asked for only once.
-- The layout is a contract between two readers: this module (the
-- @ and @ accessors below, at those offsets) and
-- the generated code, which loads @ at offset 0 or @ at
-- offset 32 to call through a cell and writes @ at offset 8
-- (JIT/Codegen.hs); nothing in the C runtime reads a cell. The register
-- entry is a function with the signature native code agrees on across
-- modules for the combinator's arity (design.md, "The register entry"):
-- null when the combinator is not compiled, or compiled without a worker.
--
-- The count starts at minus the JIT's compilation threshold when the JIT
-- compiles what gets hot, so that "hot" is the count reaching zero: the
-- interpreter's test is one comparison with a constant. A count that
-- starts at zero or above never gets there.
data NativeCell

nativeCellSize :: Int
nativeCellSize = 40

-- | The offset of the register entry in a cell, for the generated code.
nativeRegisterEntryOffset :: Int
nativeRegisterEntryOffset = 32

-- | Reads the compiled code pointer of a cell. Null means "interpret".
-- An atomic (acquire) load: the compile thread writes a module's pool
-- entries and exit and frame tables before it publishes the code pointer,
-- and an interpreter thread that sees the pointer must then see those too,
-- which on a weakly ordered machine (arm64) a plain load does not promise
-- (an @ldar@, a few cycles on an entry that costs tens of nanoseconds).
readNativeCode :: Ptr NativeCell -> IO (Ptr ())
readNativeCode (Ptr a) = IO $ \s -> case atomicReadWordAddr# a s of
  (# s', w #) -> (# s', wordPtrToPtr (WordPtr (W# w)) #)
{-# INLINE readNativeCode #-}

-- | The compiled code the interpreter should enter, if any. Null means
-- "interpret": there is no code, or the function is so small that getting
-- into native code and back costs more than interpreting it (verdict 3;
-- native callers still call it directly).
readNativeEntry :: Ptr NativeCell -> IO (Ptr ())
readNativeEntry cell = do
  code <- readNativeCode cell
  if code == nullPtr
    then pure code
    else do
      verdict <- peekByteOff cell 24 :: IO Int
      pure (if verdict .&. 3 == 3 then nullPtr else code)
{-# INLINE readNativeEntry #-}

-- | Installs compiled code. A single atomic (release) pointer write:
-- readers on other threads see either the old value or the new one, and a
-- reader that sees the new one sees everything the compile thread wrote
-- before it (see 'readNativeCode').
writeNativeCode :: Ptr NativeCell -> Ptr () -> IO ()
writeNativeCode (Ptr a) code = IO $ \s -> case atomicWriteWordAddr# a w s of s' -> (# s', () #)
  where
    !(WordPtr (W# w)) = ptrToWordPtr code

-- | Installs the register entry (null for none), the same way as the
-- code pointer; written before the code pointer, so that a thread which
-- sees the code sees the entry.
writeNativeRegisterEntry :: Ptr NativeCell -> Ptr () -> IO ()
writeNativeRegisterEntry (Ptr a) code = IO $ \s -> case atomicWriteWordAddr# (plusAddr# a 32#) w s of s' -> (# s', () #)
  where
    !(WordPtr (W# w)) = ptrToWordPtr code

-- | Counts a call made while the cell had no compiled code, and says
-- whether that made it hot (the count reached zero). Not atomic; a lost
-- count under contention does not matter.
bumpNativeCount :: Ptr NativeCell -> IO Bool
bumpNativeCount cell = do
  n <- peekByteOff cell 8 :: IO Int
  pokeByteOff cell 8 (n + 1)
  pure (n == -1)
{-# INLINE bumpNativeCount #-}

readNativeCount :: Ptr NativeCell -> IO Int
readNativeCount cell = peekByteOff cell 8

-- | Sets a cell's count: negative, to make it hot after that many more
-- calls.
writeNativeCount :: Ptr NativeCell -> Int -> IO ()
writeNativeCount cell n = pokeByteOff cell 8 n

-- | Marks the cell as requested (state 0 to 1), atomically, and says
-- whether this call was the one that did. Whoever does owns the request,
-- and queues it.
claimNativeCell :: Ptr NativeCell -> IO Bool
claimNativeCell cell = casNativeState cell 0## 1##

-- | Puts the state back to 0: for a request that could not be queued.
releaseNativeCell :: Ptr NativeCell -> IO ()
releaseNativeCell cell = pokeByteOff cell 16 (0 :: Int)

-- | The compile thread takes the cell (state 2), whether it was requested
-- or not, and says whether this call was the one that did. A combinator
-- that is taken is being compiled, or has been, or can't be. A request
-- found already taken when it comes off the queue is dropped: its
-- combinator went into an earlier batch.
takeNativeCell :: Ptr NativeCell -> IO Bool
takeNativeCell cell = do
  wasRequested <- casNativeState cell 1## 2##
  if wasRequested then pure True else casNativeState cell 0## 2##

casNativeState :: Ptr NativeCell -> Word# -> Word# -> IO Bool
casNativeState (Ptr cell) from to = IO $ \s ->
  case atomicCasWordAddr# (plusAddr# cell 16#) from to s of
    (# s', old #) -> (# s', isTrue# (eqWord# old from) #)

-- | Whether a request for the cell is queued.
nativeCellRequested :: Ptr NativeCell -> IO Bool
nativeCellRequested cell = (== (1 :: Int)) <$> peekByteOff cell 16

-- | What the JIT has decided about compiling the cell's combinator. Zero:
-- nothing yet. Otherwise the low two bits say: 1 worth compiling, 2 better
-- left to the interpreter, because native code for it would spend its time
-- leaving native code, 3 worth compiling for native callers but too small
-- to be worth entering from the interpreter. The bits above hold an
-- estimate the JIT keeps for judging callers (see JIT.Estimate). Only the thread that compiles writes
-- this; the interpreter reads it when it finds code in the cell.
readNativeVerdict :: Ptr NativeCell -> IO Int
readNativeVerdict cell = peekByteOff cell 24

writeNativeVerdict :: Ptr NativeCell -> Int -> IO ()
writeNativeVerdict cell v = pokeByteOff cell 24 v

-- | Allocates zeroed cells for @n@ combinators, as one block that is
-- never freed.
newNativeCells :: Int -> IO (Ptr NativeCell)
newNativeCells n = callocBytes (max 1 n * nativeCellSize)

-- | The cell at index @i@ of a block from 'newNativeCells'.
nativeCellAt :: Ptr NativeCell -> Int -> Ptr NativeCell
nativeCellAt base i = base `plusPtr` (i * nativeCellSize)

-- | A shared cell for combinators that are never compiled: builtins,
-- and combinators that were not loaded through the code cache.
noNativeCell :: Ptr NativeCell
noNativeCell = unsafePerformIO (newNativeCells 1)
{-# NOINLINE noNativeCell #-}

-- | Cells are handed out from a pool, so that loading code (an STM
-- transaction) never has to allocate memory: a retried transaction
-- would leak it. The pool is a block of cells and a count of how many
-- are in use. When it runs out, a new block is allocated outside the
-- transaction with 'growNativeCellPool'. Old blocks stay in use, and
-- are never freed.
data NativeCellPool = NativeCellPool !(Ptr NativeCell) !Int !Int -- block, used, capacity

-- The first argument is the count every cell starts with: minus the
-- threshold in the JIT's @on@ mode, zero (never hot) otherwise
-- (JIT.initialNativeCount).
newNativeCellPool :: Int -> Int -> IO NativeCellPool
newNativeCellPool initialNativeCount capacity = do
  block <- newNativeCells capacity
  when (initialNativeCount /= 0) $
    forM_ [0 .. capacity - 1] $
      \i -> writeNativeCount (nativeCellAt block i) initialNativeCount
  pure (NativeCellPool block 0 capacity)

-- | Takes @n@ cells from the pool, or fails if it has fewer left.
takeNativeCells :: Int -> NativeCellPool -> Maybe (Ptr NativeCell, NativeCellPool)
takeNativeCells n (NativeCellPool block used capacity)
  | used + n <= capacity = Just (nativeCellAt block used, NativeCellPool block (used + n) capacity)
  | otherwise = Nothing

-- | A fresh block with room for at least @n@ cells, and at least twice
-- the old capacity so that growing stays rare.
growNativeCellPool :: Int -> Int -> NativeCellPool -> IO NativeCellPool
growNativeCellPool initialNativeCount n (NativeCellPool _ _ capacity) = newNativeCellPool initialNativeCount (max n (2 * capacity))

-- | Gives every combinator in a group of freshly loaded code its own
-- cell from @base@, numbering them in order. Returns the count used.
attachNativeCells ::
  Ptr NativeCell -> EnumMap Word64 (GCombs val comb) -> (Int, EnumMap Word64 (GCombs val comb))
attachNativeCells base groups = (n, fmap attachLets groups')
  where
    (groups', n) = runState (traverse (traverse attach) groups) 0
    attach (Comb (LamI a f s _) lay) = state \i -> (Comb (LamI a f s (nativeCellAt base i)) lay, i + 1)
    attach c = pure c
    -- Every Let names its body's combinator, which is in the same group;
    -- the Let carries that combinator's cell so the interpreter can find
    -- the body's native code when it pops the Let's frame. That only
    -- works when the body combinator's arity is the depth of the frame the
    -- interpreter has at that point. Inside a Let binding it isn't: the
    -- binding runs in a fresh frame, but the combinator's arguments also
    -- include the enclosing function's slots below that frame. So a Let
    -- inside a binding gets no re-entry point and its body is interpreted.
    attachLets combs = fmap attachComb combs
      where
        attachComb (Comb (LamI a f s c) lay) = Comb (LamI a f (setLets False s) c) lay
        attachComb c = c
        cellOf inBinding w
          | inBinding = noNativeCell
          | otherwise = case EC.lookup w combs of
              Just (Comb (LamI _ _ _ c) _) -> c
              _ -> noNativeCell
        setLets inB section = case section of
          Let b cix@(CIx _ _ w) f bd _ -> Let (setLets True b) cix f (setLets inB bd) (cellOf inB w)
          Ins i nx -> Ins i (setLets inB nx)
          Match i bs -> Match i (setLetsB inB bs)
          DMatch i j bs -> DMatch i j (setLetsB inB bs)
          NMatch i j bs -> NMatch i j (setLetsB inB bs)
          RMatch i s bs -> RMatch i (setLets inB s) (fmap (setLetsB inB) bs)
          App {} -> section
          Call {} -> section
          Jump {} -> section
          Yield {} -> section
          Die {} -> section
          Exit -> section
        setLetsA inB (Arm n s) = Arm n (setLets inB s)
        setLetsB inB = \case
          Test1 i s d -> Test1 i (setLetsA inB s) (setLets inB d)
          Test2 i s j t d -> Test2 i (setLetsA inB s) j (setLetsA inB t) (setLets inB d)
          TestW d m -> TestW (setLets inB d) (fmap (setLetsA inB) m)
          TestT d m -> TestT (setLets inB d) (fmap (setLets inB) m)
          TestY d m -> TestY (setLets inB d) (fmap (setLets inB) m)

data GComb val comb
  = Comb
      {-# UNPACK #-} !(GCombInfo comb)
      -- | the frame layout, when this is the body of an indirect let: the
      -- value slot and width of each wide variable of the let's frame,
      -- counting from the top ('wideSlots'); empty for a top-level
      -- combinator, whose arguments are one slot each
      !FrameLayout
  | -- A pre-evaluated comb, typically a pure top-level const
    CachedVal !Word64 {- top level comb ix -} !val
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

-- | Matches any combinator, ignoring its native code cell. Building one
-- with this gives it the shared "never compiled" cell, so don't use it to
-- rebuild a combinator that already has a cell of its own.
pattern Lam ::
  Int -> Int -> GSection comb -> GComb val comb
pattern Lam a f sect <- Comb (LamI a f sect _) _
  where
    Lam a f sect = Comb (LamI a f sect noNativeCell) emptyLayout

-- it seems GHC can't figure this out itself
{-# COMPLETE CachedVal, Lam #-}

instance Bifunctor GComb where
  bimap = bimapDefault

instance Bifoldable GComb where
  bifoldMap = bifoldMapDefault

instance Bitraversable GComb where
  bitraverse f _ (CachedVal cix c) = CachedVal cix <$> f c
  bitraverse _ f (Comb (LamI a fr s cell) lay) = (\s' -> Comb (LamI a fr s' cell) lay) <$> traverse f s

type RCombs val = GCombs val (RComb val)

-- | The fixed point of a GComb where all references to a Comb are themselves Combs.
newtype RComb val = RComb {unRComb :: GComb val (RComb val)}

type RCombInfo val = GCombInfo (RComb val)

instance Show (RComb val) where
  show _ = "<RCOMB>"

-- | Map of combinators, parameterized by comb reference type
type GCombs val comb = EnumMap Word64 (GComb val comb)

-- | A reference to a combinator, parameterized by comb
type Ref = GRef CombIx

type RRef val = GRef (RComb val)

data GRef comb
  = Stk !Int -- stack reference to a closure
  | Env !CombIx {- Lazy! Might be cyclic -} comb
  | Dyn !Word64 -- dynamic scope reference to a closure
  deriving (Show, Functor, Foldable, Traversable)

instance Eq (GRef comb) where
  a == b = compare a b == EQ

instance Ord (GRef comb) where
  compare (Stk a) (Stk b) = compare a b
  compare (Stk {}) _ = LT
  compare _ (Stk {}) = GT
  compare (Env a _) (Env b _) = compare a b
  compare (Env {}) _ = LT
  compare _ (Env {}) = GT
  compare (Dyn a) (Dyn b) = compare a b

type Branch = GBranch CombIx

type RBranch val = GBranch (RComb val)

-- | How many fields a match arm binds: the number of slots 'emitCase' lays
-- the arm's context out with. A data or request match's arm carries it
-- ('Arm'), because it is the one thing about an arm that the object being
-- matched cannot say: the interpreter pushes the object's own fields and
-- runs the arm only when their count is the arm's ('dataBranch'), and
-- native code reads the object's count (its pointer tag, or the lengths
-- of a wide constructor's arrays) and takes the arm only when the two
-- agree. The arms of a match on an unboxed value bind no fields (0).
type ConstructorArity = Int

-- | A case of a branch: the fields it binds and its code.
data Arm comb = Arm !ConstructorArity !(GSection comb)
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

armSection :: Arm comb -> GSection comb
armSection (Arm _ s) = s
{-# INLINE armSection #-}

data GBranch comb
  = -- if tag == n then t else f
    Test1
      !Word64
      {-# UNPACK #-} !(Arm comb)
      !(GSection comb)
  | Test2
      !Word64
      {-# UNPACK #-} !(Arm comb) -- if tag == m then ...
      !Word64
      {-# UNPACK #-} !(Arm comb) -- else if tag == n then ...
      !(GSection comb) -- else ...
  | TestW
      !(GSection comb)
      !(EnumMap Word64 (Arm comb))
  | TestT
      !(GSection comb)
      !(M.Map Text (GSection comb))
  | TestY
      !(GSection comb)
      !(M.Map Bytes (GSection comb))
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable)

branchToEnumMap :: GBranch comb -> Maybe ((GSection comb), EnumMap Word64 (Arm comb))
branchToEnumMap = \case
  (Test1 k t d) -> Just (d, EC.mapSingleton k t)
  (Test2 k1 s1 k2 s2 d) -> Just (d, EC.mapFromList [(k1, s1), (k2, s2)])
  (TestW d m) -> Just (d, m)
  _ -> Nothing

-- Convenience patterns for matches used in the algorithms below.
pattern MatchW :: Int -> (GSection comb) -> EnumMap Word64 (GSection comb) -> (GSection comb)
pattern MatchW i d cs <- Match i (branchToEnumMap -> Just (d, fmap armSection -> cs))
  where
    MatchW i d cs = Match i (mkBranch d (fmap (Arm 0) cs))

pattern MatchT :: Int -> (GSection comb) -> M.Map Text (GSection comb) -> (GSection comb)
pattern MatchT i d cs = Match i (TestT d cs)

pattern MatchY :: Int -> (GSection comb) -> M.Map Bytes (GSection comb) -> (GSection comb)
pattern MatchY i d cs = Match i (TestY d cs)

pattern NMatchW ::
  Maybe Reference -> Int -> (GSection comb) -> EnumMap Word64 (GSection comb) -> (GSection comb)
pattern NMatchW r i d cs <- NMatch r i (branchToEnumMap -> Just (d, fmap armSection -> cs))
  where
    NMatchW r i d cs = NMatch r i $ mkBranch d (fmap (Arm 0) cs)

mkBranch :: (GSection comb) -> (EnumMap Word64 (Arm comb)) -> GBranch comb
mkBranch d m = case EC.mapToList m of
  [(k, v)] -> Test1 k v d
  [(k1, v1), (k2, v2)] -> Test2 k1 v1 k2 v2 d
  _ -> TestW d m

-- Representation of the variable context available in the current
-- frame. This tracks tags that have been dumped to the stack for
-- proper indexing. The `Block` constructor is used to mark when we
-- go into the first portion of a `Let`, to track the size of that
-- sub-frame.
data Ctx v
  = ECtx
  | -- | The boundary of a let's binding, which runs in a frame of its
    -- own: the index of the let's body section (the frame below is the
    -- let's, 'chainOf')
    Block !Word64 (Ctx v)
  | Tag (Ctx v)
  | Var v Mem (Ctx v)
  | -- | A wide variable (Unison.Runtime.Wide, a 'WD' binder): 'wideWidth'
    -- slots, the value slot on top, resolved to that slot.
    Wide v Mem (Ctx v)
  deriving (Show)

-- Represents the context formed by the top-level let rec around a
-- set of definitions. Previous steps have normalized the term to
-- only contain a single recursive binding group. The variables in
-- this binding group are resolved to numbered combinators rather
-- than stack positions.
data RCtx v = RCtx
  { rctxCombs :: M.Map v Word64,
    -- | how many arguments each of the group's functions takes, so that a
    -- call with exactly that many can be a direct one ('emitFunction')
    rctxArities :: M.Map v Int,
    -- | for a lambda the explosion rewrote: its unoptimized form, which
    -- the frames of a continuation are written out as ('deoptOf')
    rctxBase :: Maybe (BaseInfo v)
  }

emptyRCtx :: RCtx v
emptyRCtx = RCtx M.empty M.empty Nothing

-- | What the emitter of a rewritten lambda knows about the unoptimized
-- lambda it stands for, for 'deoptOf': the unoptimized body's lets by
-- their binders, with the section index each got; the frames of each
-- unoptimized section ('chainOf', collected as the unoptimized lambda was
-- emitted); the products the unoptimized body builds, by variable
-- ('conLets'); where its variables went and which lets the rewrite
-- changed ('Prepared'); the rewritten body's own lets by section index;
-- and, for a join point (Unison.Runtime.MCode.Explode, 'Join'), the
-- binders of the unoptimized let whose binding its site was in, where
-- its frames stop, and the flag, since a variable a join point's frame
-- cannot rebuild is one the unoptimized code never reads there; and the
-- variables the rewrite found dead wherever a frame holds them
-- ('preparedDead').
data BaseInfo v = BaseInfo
  { baseLets :: M.Map [v] Word64,
    baseChains :: EC.EnumMap Word64 (Chain v),
    baseCons :: M.Map v (Built v),
    baseSources :: Sources v,
    baseLetOf :: M.Map [v] [v],
    -- | the lets the rewrite added around calls that passed more
    -- arguments than the function takes ('splitCalls'), by their
    -- binders, with the extra arguments
    baseSplits :: M.Map [v] [v],
    optLets :: EC.EnumMap Word64 [v],
    baseCut :: Maybe [v],
    baseJoin :: Bool,
    baseDead :: Set v
  }

-- | The frames a context spans, innermost first, each as the index of
-- the let whose frame it is (none for the innermost, which is the frame
-- of the section being recorded) and its narrowed slots from the top: a
-- variable's, or the tag slot of an unboxed sum.
type Chain v = [(Maybe Word64, [Entry v])]

data Entry v = EVar v | ETag
  deriving (Eq, Show)

chainOf :: Ctx v -> Chain v
chainOf = go Nothing []
  where
    go lbl acc ECtx = [(lbl, reverse acc)]
    go lbl acc (Block w ctx) = (lbl, reverse acc) : go (Just w) [] ctx
    go lbl acc (Tag ctx) = go lbl (ETag : acc) ctx
    go lbl acc (Var v _ ctx) = go lbl (EVar v : acc) ctx
    go lbl acc (Wide v _ ctx) = go lbl (EVar v : acc) ctx

-- Add a sequence of variables and corresponding calling conventions
-- to the context.
ctx :: [v] -> [Mem] -> Ctx v
ctx vs cs = pushCtx (zip vs cs) ECtx

-- Look up a variable in the context, getting its position on the
-- relevant stack and its calling convention if it is there.
ctxResolve :: (Var v) => Ctx v -> v -> Maybe (Int, Mem)
ctxResolve ctx v = walk 0 ctx
  where
    walk _ ECtx = Nothing
    walk i (Block _ ctx) = walk i ctx
    walk i (Tag ctx) = walk (i + 1) ctx
    walk i (Var x m ctx)
      | v == x = Just (i, m)
      | otherwise = walk (i + 1) ctx
    walk i (Wide x m ctx)
      | v == x = Just (i, m)
      | otherwise = walk (i + wideWidth) ctx

-- | Whether a variable's nearest binding in the context is wide.
ctxWide :: (Var v) => Ctx v -> v -> Bool
ctxWide ctx v = walk ctx
  where
    walk ECtx = False
    walk (Block _ ctx) = walk ctx
    walk (Tag ctx) = walk ctx
    walk (Var x _ ctx)
      | v == x = False
      | otherwise = walk ctx
    walk (Wide x _ ctx)
      | v == x = True
      | otherwise = walk ctx

-- | Add a sequence of variables and calling conventions to the context:
-- a 'WD' binder (Unison.Runtime.MCode.Wide) as a wide entry, boxed, the
-- others as one slot each.
pushCtx :: [(v, Mem)] -> Ctx v -> Ctx v
pushCtx new old = foldr push old new
  where
    push (v, WD) = Wide v BX
    push (v, m) = Var v m

-- Concatenate two contexts
catCtx :: Ctx v -> Ctx v -> Ctx v
catCtx ECtx r = r
catCtx (Tag l) r = Tag $ catCtx l r
catCtx (Block w l) r = Block w $ catCtx l r
catCtx (Var v m l) r = Var v m $ catCtx l r
catCtx (Wide v m l) r = Wide v m $ catCtx l r

-- Split the context after a particular variable
breakAfter :: (Eq v) => (v -> Bool) -> Ctx v -> (Ctx v, Ctx v)
breakAfter _ ECtx = (ECtx, ECtx)
breakAfter p (Tag vs) = first Tag $ breakAfter p vs
breakAfter p (Block w vs) = first (Block w) $ breakAfter p vs
breakAfter p (Var v m vs) = (Var v m lvs, rvs)
  where
    (lvs, rvs)
      | p v = (ECtx, vs)
      | otherwise = breakAfter p vs
breakAfter p (Wide v m vs) = (Wide v m lvs, rvs)
  where
    (lvs, rvs)
      | p v = (ECtx, vs)
      | otherwise = breakAfter p vs

-- | The wide variables of a frame: the index of each one's value slot,
-- counting from the top of the context, in increasing order, with the
-- variable's width in slots. This is what a serialized continuation needs
-- to map the frame's variables to its slots (reflectValue0 and reifyValue0
-- in Machine.hs). Every width is 'wideWidth' today; the table allows a
-- width per variable.
wideSlots :: Ctx v -> [(Int, Int)]
wideSlots = go 0
  where
    go !_ ECtx = []
    go i (Block _ ctx) = go i ctx
    go i (Tag ctx) = go (i + 1) ctx
    go i (Var _ _ ctx) = go (i + 1) ctx
    go i (Wide _ _ ctx) = (i, wideWidth) : go (i + wideWidth) ctx

-- | What a let body's combinator knows about the frame it is resumed
-- over: the wide variables of the frame, each as (the index of its value
-- slot from the top of the frame, its width in slots), in increasing
-- order; and, for a section the explosion rewrote, the frames the
-- unoptimized code has at this point, for a continuation written out
-- ('Deopt').
data FrameLayout = FrameLayout
  { wideVars :: [(Int, Int)],
    baseFrames :: Maybe Deopt,
    -- | the depth of the context at the let, in slots, counting the
    -- enclosing frames when the let is inside a binding: the frame's slot
    -- @j@ from the top is offset @frameDepth - j@ in the liveness of the
    -- body ('Unison.Runtime.MCode.Live', used by the serializer)
    frameDepth :: Int,
    -- | how many lets of the same function the let is inside the binding
    -- of: that many Push frames outward in a continuation are the frames
    -- of those lets, which this section's code reads into
    enclosingLets :: Int
  }
  deriving (Show, Eq, Ord)

emptyLayout :: FrameLayout
emptyLayout = FrameLayout [] Nothing 0 0

-- | The slots a frame layout adds over one per variable, for a frame
-- that holds n variables. A section inside a let's binding lists the
-- wide variables of the enclosing frames too, below its own slots
-- ('wideSlots' walks the whole context), and those are not this frame's:
-- a wide variable at wide index i is the frame's when its narrow index,
-- i less the padding of the wide variables above it, is below n. (Until
-- 2026-11-02 every listed variable counted, so a frame inside a binding
-- with a wide variable in the enclosing frame came up short.)
layoutPadding :: Int -> FrameLayout -> Int
layoutPadding n lay = go 0 (wideVars lay)
  where
    go pad ((i, w) : ws) | i - pad < n = go (pad + w - 1) ws
    go pad _ = pad

-- | The same for a frame of f slots, wide.
widePadding :: Int -> FrameLayout -> Int
widePadding f lay = sum [w - 1 | (i, w) <- wideVars lay, i < f]

-- | How a continuation's frame for a section the explosion rewrote is
-- written out as the frames the unoptimized code has at that point
-- (design.md, "Continuations across processes"; built by 'deoptOf',
-- applied by 'Unison.Runtime.Machine.deoptCont'). The frames come
-- innermost first, each as the index of the unoptimized section it
-- resumes, in the group, and its slots from the top; a let whose binding
-- the rewrite moved into the enclosing frame ('sinkCalls') gives two, the
-- binding's and the let's, and the optimized frame's pending arguments go
-- with the last. A slot is copied from the optimized frames, by frame (0
-- this one, 1 the enclosing let's, counting the continuation's Push
-- frames outward) and narrowed index from the top, or is a product the
-- optimized code no longer holds, packed from such slots, or is dead, a
-- slot the unoptimized code never reads there, written as unit.
--
-- Or the frame has no unoptimized frame at all ('Elided'): the frame of a
-- let the rewrite added around a call that passed its function more
-- arguments than it takes (Unison.Runtime.MCode.Explode, 'splitCalls'),
-- which the unoptimized code makes as one call, with the extra arguments
-- pending on the callee's frame. The slots, the extra arguments in
-- order, then the frame's own pending arguments, are written out as
-- pending arguments of the frame inside it (or of the continuation, when
-- no frame is inside it).
data Deopt = Deopt [BaseFrame] | Elided [Slot]
  deriving (Show, Eq, Ord)

data BaseFrame = BaseFrame !Word64 [Slot]
  deriving (Show, Eq, Ord)

data Slot
  = Copy !Int !Int
  | PackSlot !PackedTag [Slot]
  | RecSlot !RecordShape [Slot]
  | -- | the record the first slot gives with the field set to what the
    -- second gives, as the record update the optimized code left out
    -- would have made it
    SetSlot !FieldRef Slot Slot
  | Dead
  deriving (Show, Eq, Ord)

-- Modify the context to contain the variables introduced by an
-- unboxed sum
sumCtx :: (Var v) => Ctx v -> v -> [(v, Mem)] -> Ctx v
sumCtx ctx v vcs
  | (lctx, rctx) <- breakAfter (== v) ctx =
      catCtx lctx $ pushCtx vcs rctx

-- Look up a variable in the top let rec context
rctxResolve :: (Var v) => RCtx v -> v -> Maybe Word64
rctxResolve ctx u = M.lookup u (rctxCombs ctx)

-- convenient alias for our most used type
type RNormal = ANormal Reference

-- Compile a top-level definition group to a collection of combinators.
-- The provided word refers to the numbering for the overall group,
-- and intra-group calls are numbered locally, with 0 specifying
-- the global entry point.

-- | The combinators of a group, under its number, and, when the explosion
-- rewrote any of its lambdas so that a frame differs, the group as the
-- unoptimized code has it, under the second number: what a continuation
-- written out by this process resumes in another, and what one from
-- another process resumes here (design.md, "Continuations across
-- processes"). Or, when a section the rewrites changed has a table that
-- cannot be built, why ('DeoptGap'): the caller then loads the code with
-- the rewrites off ('rewrites'), since code whose continuations cannot be
-- written out is not code to run.
emitCombs ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  Word64 ->
  SuperGroup Reference v ->
  State RecordFieldMappings (Either [DeoptGap] (EnumMap Word64 Comb, Maybe (EnumMap Word64 Comb)))
emitCombs rns grpr grpn grpnBase (Rec grp ent) = do
  -- the unoptimized form of every lambda first, with its binders named as
  -- the rewrite names them ('uniqueBody'), for the frames of each of its
  -- sections, which the rewritten lambdas' sections are written out as
  bases <- traverse (\(ix, lam) -> (ix,) <$> emitComb rns grpr grpnBase rec (ix, uniqueLambda lam)) lams
  let baseInfo ix lam p =
        let Lambda _ (TAbss _ bd) = uniqueLambda lam
            chains = fromMaybe mempty (Prelude.lookup ix [(i, emittedChains e) | (i, e) <- bases])
         in BaseInfo
              { baseLets = M.fromList [(us, letIndex w ix) | TLets (Indirect w) us _ _ _ <- universe bd],
                baseChains = chains,
                baseCons = conLets bd,
                baseSources = preparedSources p,
                baseLetOf = preparedLets p,
                baseSplits = preparedSplits p,
                optLets = mempty,
                baseCut = Nothing,
                baseJoin = False,
                baseDead = preparedDead p
              }
      recFor ix lam p = rec {rctxBase = Just (baseInfo ix lam p)}
      recJoin ix lam p jn =
        rec
          { rctxBase =
              Just
                (baseInfo ix lam p)
                  { baseSources = preparedSources p <> joinSources jn,
                    baseCut = joinCut jn,
                    baseJoin = True
                  }
          }
      -- a prepared form of the lambda at index bix, emitted at index ix
      -- (its own, or a worker's), and its join points at theirs
      emitPrepared bix ix lam p =
        foldMapM
          (\(i, l, mjn) -> emitComb rns grpr grpn (maybe (recFor bix lam p) (recJoin bix lam p) mjn) (i, l))
          (preparedLambdas ix p)
  -- every lambda is rewritten for the batch's workers first
  -- (Unison.Runtime.MCode.Explode, 'preparedGroup'): the emitter sees calls
  -- of workers and yields of several values as forms of their own
  emitted <- traverse (\(bix, ix, lam, p) -> (bix == ix,) <$> emitPrepared bix ix lam p) (preparedGroup b grpr (Rec grp ent))
  let own = foldMap (emittedCombs . snd) (filter fst emitted)
      gaps = foldMap (emittedGaps . snd) emitted
  -- the group needs its unoptimized form beside it when a frame or a
  -- section number of its own lambdas (not of the workers, which are
  -- extra) differs from the unoptimized code's: then a continuation from
  -- another process resumes in the copy, and this process's recipes name
  -- its sections. The copy is the unoptimized lambdas as emitted above,
  -- their binders renamed and their lets numbered as 'uniqueBody' does,
  -- which is what a process with every rewrite off emits for the group
  -- ('prepareBody'), so the two agree on every section's number.
  let rewritten = or [isJust (baseFrames lay) | (_, Comb _ lay) <- EC.mapToList own]
      base = if rewritten then Just (foldMap (emittedCombs . snd) bases) else Nothing
      rewriting = rewritesOn && rewrites rns
  -- with every rewrite off the group is its own unoptimized form, so a
  -- table, or a table that cannot be built, means the emitter sees a
  -- difference the rewrites did not make
  when ((rewritten || not (null gaps)) && not rewriting) $
    internalBug [] $
      "emitCombs: a deoptimization table with every rewrite off, in group " ++ show grpr ++ concatMap ("\n" ++) gaps
  pure $
    if null gaps
      then Right (foldMap (emittedCombs . snd) emitted, base)
      else Left [show grpr ++ ": " ++ g | g <- gaps]
  where
    b = batchOf rns
    (rvs, cmbs) = unzip grp
    ixs = map (`shiftL` 16) [1 ..]
    lams = (0, ent) : zip ixs cmbs
    rec =
      emptyRCtx
        { rctxCombs = M.fromList $ zip rvs ixs,
          rctxArities = M.fromList [(v, length ccs) | (v, Lambda ccs _) <- grp]
        }
    uniqueLambda (Lambda ccs (TAbss vs bd)) = Lambda ccs (TAbss vs (uniqueBody bd))

-- | The lambdas of a group as the batch's rewrites make them
-- (Unison.Runtime.MCode.Explode), in the order they are emitted: the entry;
-- a function that returns a product on every path also gets a
-- product-return worker, the lambda with its tails yielding the product's
-- leaves (the entry keeps the original body, as with a specialisation, so
-- that a caller that doesn't take the result apart, the function's own
-- recursion included, pays nothing); a specialisation of the entry per
-- call pattern its callers in the batch build, each a combinator of its
-- own; then the local functions. Each is the index of the lambda it was
-- made from, the index it goes at, that lambda, and the rewritten form,
-- whose join points go at 'joinIndex' of the second index. What the
-- emitter emits ('emitCombs'), and what `ir.optimized` in ucm shows.
preparedGroup ::
  (Var v) =>
  Batch ->
  Reference ->
  SuperGroup Reference v ->
  [(Word64, Word64, SuperNormal Reference v, Prepared v)]
preparedGroup b grpr (Rec grp ent) =
  [ (bix, ix, lam, splitCalls b locals p)
  | (bix, ix, lam, p) <-
      [(0, 0, ent, prepare b (setting 0) ent)]
        ++ [(0, retIndex, ent, returnWorker b s ent) | Just s <- [batchRets b grpr]]
        ++ [ (0, specIndex k, ent, specialise b (setting (specIndex k)) pat ent)
           | Just pats <- [batchSpecs b grpr],
             (k, pat) <- zip [1 ..] pats
           ]
        ++ [(ix, ix, lam, prepare b (setting ix) lam) | (ix, lam) <- zip ixs cmbs]
  ]
  where
    -- (the group's local functions, which no frame holds)
    locals = Set.fromList rvs
    (rvs, cmbs) = unzip grp
    ixs = map (`shiftL` 16) [1 ..]
    -- where a lambda's join points go (Unison.Runtime.MCode.Explode)
    setting ix = Just (JoinSetting ix grpr (Set.fromList rvs))

-- | The lambdas of a group by combinator index, each as 'emitComb' gets
-- it: the rewritten forms of 'preparedGroup' and their join points, with
-- 'combBody' applied last as 'emitComb' applies it (the unoptimized copy
-- of a rewritten group is not among them). What `ir.optimized` in ucm
-- shows.
rewrittenLambdas ::
  (Var v) =>
  Batch ->
  Reference ->
  SuperGroup Reference v ->
  [(Word64, SuperNormal Reference v)]
rewrittenLambdas b grpr g =
  [ (i, wide lam)
  | (_, ix, _, p) <- preparedGroup b grpr g,
    (i, lam, _) <- preparedLambdas ix p
  ]
  where
    wide (Lambda ccs (TAbss vs bd)) = Lambda ccs (TAbss vs (combBody bd))

-- | A rewritten lambda going at an index and its join points, each with
-- its index and the join point it is, in the order they are emitted.
preparedLambdas :: Word64 -> Prepared v -> [(Word64, SuperNormal Reference v, Maybe (Join v))]
preparedLambdas ix p =
  (ix, preparedLambda p, Nothing)
    : [(joinIndex ix k, joinLambda jn, Just jn) | (k, jn) <- zip [1 ..] (preparedJoins p)]

-- | The last pass over a body before 'emitComb' emits it: the wide binders
-- marked and the boxes placed (Unison.Runtime.MCode.Wide).
combBody :: (Var v) => ANormal Reference v -> ANormal Reference v
combBody = wideBody

-- | What the explosion's rewrites know about the batch
-- (Unison.Runtime.MCode.Explode): the call patterns, the returned
-- products and the arities the loader found.
batchOf :: RefNums -> Batch
batchOf rns = Batch (explode rns) (retOf rns) (anum rns) (rewrites rns)

-- | How many values a combinator of a function's group yields to a call:
-- one, or the leaves of the product for the product-return worker
-- (Unison.Runtime.MCode.Explode). A call of the worker of a function that
-- returns no product is a bug: no rewrite makes one.
combYields :: RefNums -> Reference -> Word64 -> Maybe Int
combYields rns r i
  | i == retIndex = case retOf rns r of
      Just s -> Just (shapeLeaves s)
      Nothing -> internalBug [] $ "combYields: a call of the product-return worker of a function that returns no product: " ++ show r
  | otherwise = Just 1

-- | lazily replace all references to combinators with the combinators themselves,
-- tying the knot recursively when necessary.
resolveCombs ::
  -- Existing in-scope combs that might be referenced
  Maybe (EnumMap Word64 (RCombs val)) ->
  -- Combinators which need their knots tied.
  EnumMap Word64 (GCombs val CombIx) ->
  EnumMap Word64 (RCombs val)
resolveCombs mayExisting combs =
  -- Fixed point lookup;
  -- We make sure not to force resolved Combs or we'll loop forever.
  let ~resolved =
        combs
          <&> (fmap . fmap) \(CIx _ n i) ->
            let cmbs = case mayExisting >>= EC.lookup n of
                  Just cmbs -> cmbs
                  Nothing ->
                    case EC.lookup n resolved of
                      Just cmbs -> cmbs
                      Nothing -> error $ "unknown combinator `" ++ show n ++ "`."
             in case EC.lookup i cmbs of
                  Just cmb -> RComb cmb
                  Nothing ->
                    error $
                      "unknown section `"
                        ++ show i
                        ++ "` of combinator `"
                        ++ show n
                        ++ "`."
   in resolved

absurdCombs :: EnumMap Word64 (EnumMap Word64 (GComb Void cix)) -> EnumMap Word64 (GCombs any cix)
absurdCombs = fmap . fmap . first $ absurd

-- Type for aggregating the necessary stack frame size. First field is the
-- necessary size. The Applicative instance takes the
-- maximum, so that combining values from different branches
-- results in finding the maximum number of slots either side requires.
--
-- TODO: Now that we have a single stack, most of this counting can probably be simplified.
data Counted a = C !Int a
  deriving (Functor)

instance Applicative Counted where
  pure = C 0
  C s0 f <*> C s1 x = C (max s0 s1) (f x)

instance Monad Counted where
  C s0 x >>= f =
    let C s1 y = f x
     in C (max s0 s1) y

data RecordFieldMappings
  = RecordFieldMappings
      (FieldRef {- next unassigned ref -})
      (BiMap ANF.FieldName FieldRef {- mapping from field name to field ref -})
  deriving stock (Show, Eq, Ord)

-- | No field names assigned yet. The starting state for `emitCombs` and
-- friends, in the same spirit as `emptyRNs`.
emptyRecordFieldMappings :: RecordFieldMappings
emptyRecordFieldMappings = RecordFieldMappings (FieldRef 0) mempty

-- | Note that the Ord instance for Field Refs is arbitrary and not tied to the field name Ord instance.
convertFieldNamesToRefs :: (MonadState RecordFieldMappings m, Traversable f) => f ANF.FieldName -> m (f FieldRef)
convertFieldNamesToRefs names = for names \name -> do
  RecordFieldMappings next m <- get
  case BiMap.lookupL name m of
    Just fr -> pure fr
    Nothing -> do
      put $ RecordFieldMappings (succ next) (BiMap.insert name next m)
      pure next

-- | The emitter of one combinator: the combinator's index, and what it
-- writes out: the sections recorded as combinators, the frame size
-- reached, and the frames of each section ('Chain', read when the
-- unoptimized form of a rewritten lambda is emitted, 'emitCombs').
newtype Emit v a
  = EM ((ReaderT Word64 (WriterT (EmitOut v) (State RecordFieldMappings))) a)
  deriving newtype (Functor, Applicative, Monad, MonadReader Word64, MonadWriter (EmitOut v), MonadState RecordFieldMappings)

-- | What the emitter writes out as it goes: the sections, the frame size
-- reached, the frames of each section, and the deoptimization tables it
-- could not build ('DeoptGap').
type EmitOut v = (EC.EnumMap Word64 Comb, Max Int, EC.EnumMap Word64 (Chain v), [DeoptGap])

-- | Why a section's deoptimization table could not be built ('deoptOf'):
-- the rewrites changed something the table cannot describe. Always a bug
-- in the rewrites (Unison.Runtime.MCode.Explode), which 'emitCombs'
-- reports so that its caller can load the code unoptimized instead.
type DeoptGap = String

-- | What emitting a combinator wrote out ('EmitOut'), but the frame size.
data Emitted v = Emitted
  { emittedCombs :: EC.EnumMap Word64 Comb,
    emittedChains :: EC.EnumMap Word64 (Chain v),
    emittedGaps :: [DeoptGap]
  }

instance Semigroup (Emitted v) where
  Emitted c h g <> Emitted c' h' g' = Emitted (c <> c') (h <> h') (g <> g')

instance Monoid (Emitted v) where
  mempty = Emitted mempty mempty mempty

runEmit :: Word64 -> Emit v a -> State RecordFieldMappings (Emitted v)
runEmit w (EM e) =
  e
    & flip runReaderT w
    & runWriterT
    <&> \(_a, (ec, _, chains, gaps)) -> Emitted ec chains gaps

counted :: Counted a -> Emit v a
counted (C n a) = tell (mempty, Max n, mempty, mempty) *> pure a

letIndex :: Word16 -> Word64 -> Word64
letIndex l c = c .|. fromIntegral l

-- | Records the body of an indirect let as a combinator of its own: its
-- arity is the let's frame plus the yielded variables, and its frame layout
-- is the frame's wide variables, from the context of the let.
record :: (Var v) => RefNums -> RCtx v -> Ctx v -> [(v, Mem)] -> Word16 -> Emit v Section -> Emit v (Word64, Comb)
record rns rec ctx vcs l es = do
  c <- ask
  (s, (_m, Max sz, _, _)) <- listen es
  let na = countCtx0 0 (pushCtx vcs ctx)
      n = letIndex l c
      chain = chainOf ctx
  base <- case rctxBase rec of
    Just bi ->
      deoptOf rns bi n (map fst vcs) chain >>= \case
        Right d -> pure d
        Left gap -> Nothing <$ tell (mempty, 0, mempty, [gap])
    Nothing -> pure Nothing
  let comb = Comb (LamI na sz s noNativeCell) (FrameLayout (wideSlots ctx) base (countCtx0 0 ctx) (length (chainOf ctx) - 1))
  tell (EC.mapSingleton n comb, 0, EC.mapSingleton n chain, mempty)
  pure $ (n, comb)

recordTop :: [v] -> Word16 -> Emit v Section -> Emit v ()
recordTop vs l (EM e) = EM do
  c <- ask
  (s, (_m, Max sz, _, _)) <- listen e
  let na = length vs
      n = letIndex l c
      lam = Lam na sz s
  tell (EC.mapSingleton n lam, 0, mempty, mempty)
  pure ()

-- | The frames the unoptimized code has where a rewritten section has
-- its frame ('Deopt'), from the section's index, the let's binders and
-- the frames of its context, against the unoptimized lambda
-- ('BaseInfo'); Nothing when they are the same frame, which is when the
-- section is its own unoptimized form. The unoptimized let is the one
-- binding the same names, or the let of the product for a let of a
-- result's leaves; its frames are taken up to the frame of the enclosing
-- optimized let's unoptimized section, which that let's own frame stands
-- for (for a join point, whose lambda has no enclosing let, up to the
-- frame of the let its site was in). A slot is the variable's own if the
-- optimized frames hold it, else what its source says ('Sources'), else
-- the product the unoptimized body built for it ('conLets'); in a join
-- point a variable that is none of these is dead where the unoptimized
-- code resumes, since a join point's parameters cover every variable the
-- unoptimized arm reads (Explode's 'caseSites'), and is written as unit.
-- A table that cannot be built is a gap ('DeoptGap'), which 'emitCombs'
-- reports, rather than a crash.
deoptOf :: (Var v) => RefNums -> BaseInfo v -> Word64 -> [v] -> Chain v -> Emit v (Either DeoptGap (Maybe Deopt))
deoptOf rns bi n us chain
  -- a let the unoptimized code doesn't have: its frame is no frame there,
  -- and the extra arguments it holds are pending arguments of the
  -- callee's ('Elided')
  | Just extra <- M.lookup us (baseSplits bi) =
      runExceptT $
        Just . Elided
          <$> traverse
            (\w -> maybe (gap ("an extra argument not in the frames: " ++ show w)) (pure . uncurry Copy) (optSlot w))
            extra
  | otherwise = runExceptT $ do
      bidx <- baseOf us
      bchain <- found ("no frames for unoptimized section " ++ show bidx) (EC.lookup bidx (baseChains bi))
      enclosing <- case chain of
        (_ : (Just w1, _) : _) -> case EC.lookup w1 (optLets bi) of
          Just us1 -> Just <$> baseOf us1
          Nothing -> gap $ "no let has section " ++ show w1
        _ -> traverse baseOf (baseCut bi)
      produced <- case enclosing of
        Nothing -> pure bchain
        Just b1
          | any ((== Just b1) . fst) bchain -> pure (takeWhile ((/= Just b1) . fst) bchain)
          | otherwise -> gap $ "the enclosing let's unoptimized section " ++ show b1 ++ " is not among the frames of " ++ show bidx
      outer <- traverse (found "an outer frame without a let" . fst) (drop 1 produced)
      let labelled = zip (bidx : outer) (map snd produced)
          -- the section is its own unoptimized form: its own frames (those
          -- above the enclosing let, which stands for the rest) are the
          -- base's, under the same numbers, and the enclosing let's section
          -- is the same section in both
          identity =
            bidx == n
              && length (bsOf us) == length us
              && produced == take (length produced) chain
              && enclosing == case drop (length produced) chain of
                [] -> Nothing
                (lbl, _) : _ -> lbl
          frame (ix, entries) = BaseFrame ix <$> traverse (slot bidx produced) entries
      if identity then pure Nothing else Just . Deopt <$> traverse frame labelled
  where
    gap :: String -> ExceptT DeoptGap (Emit v) a
    gap msg = throwError ("deoptOf: " ++ msg)
    found msg = maybe (gap msg) pure
    bsOf us1 = M.findWithDefault us1 us1 (baseLetOf bi)
    baseOf us1 = found ("no unoptimized let binds " ++ show (bsOf us1)) (M.lookup (bsOf us1) (baseLets bi))
    slot _ _ ETag = gap "a tag slot in a frame the explosion rewrote"
    slot bidx produced (EVar w)
      | Set.member w (baseDead bi) = pure Dead
      | baseJoin bi, not (known (0 :: Int) w) = pure Dead
      | otherwise = var bidx produced (0 :: Int) w
    known depth w
      | depth > 64 = False
      | Just _ <- optSlot w = True
      | Just src <- M.lookup w (baseSources bi) = all (known (depth + 1)) (sourceVars src)
      | Just b <- M.lookup w (baseCons bi) = all (known (depth + 1)) (builtFields b)
      | otherwise = False
    var bidx produced depth w
      | depth > 64 = gap $ "the source of " ++ show w ++ " refers back to itself"
      | Just (d, i) <- optSlot w = pure (Copy d i)
      | Just src <- M.lookup w (baseSources bi) = case src of
          SourceVar u -> var' u
          SourceBuilt b -> pack b
          SourceSet base f x -> do
            fr <- V.head <$> convertFieldNamesToRefs (V.singleton f)
            SetSlot fr <$> var' base <*> var' x
      | Just b <- M.lookup w (baseCons bi) = pack b
      | otherwise =
          gap $
            "no source for "
              ++ show w
              ++ " in the frames of "
              ++ show n
              ++ "; unoptimized let "
              ++ show (bsOf us)
              ++ " (section "
              ++ show bidx
              ++ ") with frames "
              ++ show produced
              ++ "; optimized let "
              ++ show us
              ++ " with frames "
              ++ show chain
      where
        var' = var bidx produced (depth + 1)
        pack (BuiltCon r t fs) = PackSlot (packTags (toEnum . fromIntegral $ dnum rns r) t) <$> traverse var' fs
        pack (BuiltRec rs fs) = RecSlot <$> recordShape (recNum rns rs) rs <*> traverse var' fs
    optSlot w = listToMaybe [(d, i) | (d, (_, es)) <- zip [0 ..] chain, (i, EVar x) <- zip [0 ..] es, x == w]

-- Counts the stack space used by a context and annotates a value
-- with it.
countCtx :: Ctx v -> a -> Emit v a
countCtx ctx = counted . C i
  where
    i = countCtx0 0 ctx

countCtx0 :: Int -> Ctx v -> Int
countCtx0 !i (Var _ _ ctx) = countCtx0 (i + 1) ctx
countCtx0 !i (Wide _ _ ctx) = countCtx0 (i + wideWidth) ctx
countCtx0 i (Tag ctx) = countCtx0 (i + 1) ctx
countCtx0 i (Block _ ctx) = countCtx0 i ctx
countCtx0 i ECtx = i

emitComb ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  (Word64, SuperNormal Reference v) ->
  State RecordFieldMappings (Emitted v)
emitComb rns grpr grpn rec0 (n, Lambda ccs (TAbss vs bd0))
  -- a body yields one value, or the leaves of its product for a
  -- product-return worker (Unison.Runtime.MCode.Explode)
  | Just k <- resultCount (combYields rns) bd,
    Just e <- combYields rns grpr n,
    k /= e =
      internalBug [] $
        "emitComb: a function body that yields " ++ show k ++ " values where " ++ show e ++ " are expected: " ++ show bd
  | otherwise =
      runEmit n
        . recordTop vs 0
        $ emitSection rns grpr grpn rec (ctx vs ccs) bd
  where
    bd = combBody bd0
    -- the lambda's own lets by section index, for 'deoptOf' to find the
    -- let enclosing a section
    rec = rec0 {rctxBase = fmap (\bi -> bi {optLets = EC.mapFromList [(letIndex w n, us) | TLets (Indirect w) us _ _ _ <- universe bd]}) (rctxBase rec0)}

-- | How many values a term yields when it is in tail position, or Nothing
-- for a term that never returns (an error call). Every term yields one
-- value, except a primitive, which yields whatever its instruction pushes
-- ('pushCount': two for a @LOAD@, none for a trace), a term that ends in
-- one, a discard or an update, which push nothing, and the explosion's
-- two forms (Unison.Runtime.MCode.Explode): a yield of several values,
-- and a call of a worker, which yields what the worker's combinator
-- does (the first argument).
--
-- The emitter lays a let's body out for as many slots as the let binds and
-- a function's caller for one, and nothing at run time counts what a yield
-- delivers: a body laid out for more values than arrive reads the slots
-- below its frame. So 'emitSection' refuses a let whose binding yields
-- other than the number of names it binds, 'emitComb' refuses a function
-- body that yields other than one value (which is what lets a call count
-- as one here, with no signature of the callee), and a handled block has
-- to yield one too, since a continuation captured inside it delivers the
-- block's result wherever it is resumed. Typechecked code satisfies all
-- three by construction (a let names one value, or none over a trace or a
-- discard; the two unboxed sums are matched in place, see 'sumFields');
-- code decoded from bytes is held to them here, before any machine code
-- exists for it.
resultCount :: (Var v) => (Reference -> Word64 -> Maybe Int) -> RNormal v -> Maybe Int
resultCount yields = go
  where
    go = \case
      TLets _ _ _ _ bo -> go bo
      TName _ _ _ bo -> go bo
      TLocal _ bo -> go bo
      TShift _ _ e -> go e
      THnd _ _ _ b -> case go b of
        Just n
          | n /= 1 ->
              internalBug [] $
                "emitSection: a handled block that yields " ++ show n ++ " values: " ++ show b
        _ -> Just 1
      TPrm p args -> primCount (emitPOp p) args
      TFOp p args -> primCount (emitFOp p) args
      TDiscard _ -> Just 0
      TUpdate {} -> Just 0
      TBox _ -> Just 0
      TApp FYield vs -> Just (length vs)
      TApp (FWorker r i) _ -> yields r i
      tm@(TMatch _ bs) -> case nubOrd (mapMaybe armCount (toList bs)) of
        [] -> Nothing
        [n] -> Just n
        ns ->
          internalBug [] $
            "emitSection: the arms of a match yield " ++ show ns ++ " values: " ++ show tm
      _ -> Just 1
    armCount (TAbss _ bo) = go bo
    -- the instruction the primitive emits, given arguments of the right
    -- count (which slots they are in does not matter for the count); every
    -- instruction a primitive emits has a count (the ones without one, a
    -- capture, a discard and a sandboxing failure, come from elsewhere)
    primCount emit args = case emit (dummyArgs (length args)) of
      Prim2 THRO _ _ -> Nothing
      instr -> case pushCount instr of
        Just n -> Just n
        Nothing -> internalBug [] $ "resultCount: a primitive emitting an instruction without a push count: " ++ show instr
    dummyArgs = \case
      0 -> ZArgs
      1 -> VArg1 0
      2 -> VArg2 0 0
      n -> VArgN (PA.primArrayFromList (replicate n 0))

-- | A record literal has to supply a value for every field of its shape:
-- a record's values are read by slot, with the slot taken from the shape
-- and no bound taken from the array (native code's record read; the
-- interpreter's indexing is checked and dies), so a short array would be
-- read past its end. Typechecked code never writes one; code decoded from
-- bytes is refused here.
recordArity :: RecordShape -> Int -> a -> a
recordArity shape n a
  | n == V.length (shapeFields shape) = a
  | otherwise =
      internalBug [] $
        "emitSection: a record literal of " ++ show n ++ " values for a shape of " ++ show (V.length (shapeFields shape)) ++ " fields: " ++ show (shapeFields shape)

addCount :: Int -> Emit v a -> Emit v a
addCount i (EM m) = EM $ do
  (a, (_m, Max n, _, _)) <- listen m
  tell (mempty, Max $ n + i, mempty, mempty)
  pure a

-- Emit a machine code section from an ANF term
emitSection ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  RNormal v ->
  Emit v Section
emitSection rns grpr grpn rec ctx (TLets d us ms bu bo)
  -- An unboxed sum: the primitive pushes a tag over the fields of the case
  -- it took, the let names only the tag, and each arm binds the fields of
  -- its tag in place, below the tag ('sumCtx'). So the match has to be the
  -- body of a direct let of the one tag over a primitive that yields a
  -- sum, and an arm has to bind exactly the fields the primitive leaves
  -- for its tag ('sumFields'), or it would read slots the primitive never
  -- wrote. Only two primitives yield a sum, and both are matched this way
  -- in the builtins; a sum match anywhere else is refused.
  | TMatch v (MatchSum cs) <- bo =
      case (d, us, bu) of
        (Direct, [u], TPrm p _)
          | u == v,
            Just (i, UN) <- ctxResolve ectx v,
            all (\(t, (ccs, TAbss vs _)) -> Just (length (zip vs ccs)) == sumFields p t) (EC.mapToList cs) ->
              emitLet rns grpr grpn rec d (zip us ms) ctx bu $
                emitSumMatching rns grpr grpn rec ectx v i cs
        _ ->
          internalBug [] $
            "emitSection: an unboxed sum match that is not the body of a direct let of its tag over a primitive yielding that sum, with each arm binding the primitive's fields for its tag: " ++ show (TLets d us ms bu bo)
  | Just n <- resultCount (combYields rns) bu,
    n /= length us =
      internalBug [] $
        "emitSection: a let of " ++ show (length us) ++ " names whose binding yields " ++ show n ++ " values: " ++ show bu
  -- a wide binder is one variable whose binding yields or builds a small
  -- constructor (Unison.Runtime.MCode.Wide, 'wideBody')
  | WD `elem` ms,
    ms /= [WD] || not (letYields bu || wideCon bu) =
      internalBug [] $ "emitSection: a wide binder on a let that neither yields nor builds a small constructor: " ++ show (TLets d us ms bu bo)
  -- a small constructor stays in its wide variable's slots, boxed where
  -- it escapes ('TBox'): a path on which it never escapes allocates
  -- nothing
  | [WD] <- ms,
    TApp (FCon r n) args <- bu =
      let rt = toEnum . fromIntegral $ dnum rns r
       in addCount wideWidth
            . fmap (Ins (PackWide (packTags rt n) False (emitArgs grpn ctx args)))
            $ emitSection rns grpr grpn rec ectx bo
  | otherwise =
      emitLet rns grpr grpn rec d (zip us ms) ctx bu $
        emitSection rns grpr grpn rec ectx bo
  where
    ectx = pushCtx (zip us ms) ctx
emitSection rns grpr grpn rec ctx (TName u (Left f) args bo) =
  emitClosures grpr grpn rec ctx args $ \ctx as ->
    let cix = (CIx f (cnum rns f) 0)
     in Ins (Name (Env cix cix) as)
          <$> emitSection rns grpr grpn rec (Var u BX ctx) bo
emitSection rns grpr grpn rec ctx (TName u (Right v) args bo)
  | Just (i, BX) <- ctxResolve ctx v =
      emitClosures grpr grpn rec ctx args $ \ctx as ->
        Ins (Name (Stk i) as)
          <$> emitSection rns grpr grpn rec (Var u BX ctx) bo
  | Just n <- rctxResolve rec v =
      emitClosures grpr grpn rec ctx args $ \ctx as ->
        let cix = (CIx grpr grpn n)
         in Ins (Name (Env cix cix) as)
              <$> emitSection rns grpr grpn rec (Var u BX ctx) bo
  | otherwise = emitSectionVErr v
emitSection _ grpr grpn rec ctx (TVar v)
  -- a wide variable yields its slots
  | Just (i, _) <- ctxResolve ctx v,
    wideOn,
    ctxWide ctx v =
      countCtx ctx . Yield $ VArgR i wideWidth
  | Just (i, _) <- ctxResolve ctx v = countCtx ctx . Yield $ VArg1 i
  | Just j <- rctxResolve rec v =
      let cix = (CIx grpr grpn j)
       in countCtx ctx $ App False (Env cix cix) $ ZArgs
  | otherwise = emitSectionVErr v
emitSection _ _ grpn _ ctx (TPrm p args) =
  -- 3 is a conservative estimate of how many extra stack slots
  -- a prim op will need for its results.
  addCount 3
    . countCtx ctx
    . Ins (emitPOp p $ emitArgs grpn ctx args)
    . Yield
    . VArgV
    $ countBlock ctx
emitSection _ _ grpn _ ctx (TFOp p args) =
  addCount 3
    . countCtx ctx
    . Ins (emitFOp p $ emitArgs grpn ctx args)
    . Yield
    . VArgV
    $ countBlock ctx
emitSection rns grpr grpn rec ctx (TApp f args) =
  emitClosures grpr grpn rec ctx args $ \ctx as -> do
    -- A record shape, or the reference for a field a record update replaces,
    -- has to be interned into a shared table, which is why these are resolved
    -- here rather than inside pure `emitFunction`.
    mrec <- case f of
      FRec rs -> Just . RecEmitShape <$> recordShape (recNum rns rs) rs
      FRecSet field -> Just . RecEmitSet . V.head <$> convertFieldNamesToRefs (V.singleton field)
      _ -> pure Nothing
    countCtx ctx $ emitFunction rns mrec grpr grpn rec ctx f as
emitSection rns grpr grpn rec ctx (TLocal v bo)
  | Just (i, BX) <- ctxResolve ctx v =
      Ins (InLocal i)
        <$> emitSection rns grpr grpn rec ctx bo
  | otherwise = emitSectionVErr v
emitSection _ _ _ _ ctx (TLit l) =
  c . countCtx ctx . Ins (emitLit l) . Yield $ VArg1 0
  where
    c
      | ANF.T {} <- l = addCount 1
      | ANF.LM {} <- l = addCount 1
      | ANF.LY {} <- l = addCount 1
      | otherwise = addCount 1
emitSection _ _ _ _ ctx (TBLit l) =
  addCount 1 . countCtx ctx . Ins (emitLit l) . Yield $ VArg1 0
emitSection rns grpr grpn rec ctx (TMatch v bs)
  | Just (i, BX) <- ctxResolve ctx v,
    MatchData r cs df <- bs =
      DMatch (Just r) i
        <$> emitDataMatching r rns grpr grpn rec ctx cs df
  | Just (i, BX) <- ctxResolve ctx v,
    MatchRec (ANF.RecordSchema fields) (TAbss vs bd) <- bs = do
      fieldRefs <- convertFieldNamesToRefs (V.fromList $ Set.toList fields)
      let instr = RecUnpack fieldRefs i
      let newCtx = pushCtx (zip vs (repeat BX {- these are ignored -})) ctx
      Ins instr <$> emitSection rns grpr grpn rec newCtx bd
  | Just (i, BX) <- ctxResolve ctx v,
    MatchRequest hs0 df <- bs,
    hs <- mapFromList $ first (dnum rns) <$> hs0 =
      uncurry (RMatch i)
        <$> emitRequestMatching rns grpr grpn rec ctx hs df
  | Just (i, UN) <- ctxResolve ctx v,
    MatchIntegral cs df <- bs =
      emitLitMatching
        MatchW
        "missing integral case"
        rns
        grpr
        grpn
        rec
        ctx
        i
        cs
        df
  | Just (i, BX) <- ctxResolve ctx v,
    MatchNumeric r cs df <- bs =
      emitLitMatching
        (NMatchW (Just r))
        "missing integral case"
        rns
        grpr
        grpn
        rec
        ctx
        i
        cs
        df
  | Just (i, BX) <- ctxResolve ctx v,
    MatchText cs df <- bs =
      emitLitMatching
        MatchT
        "missing text case"
        rns
        grpr
        grpn
        rec
        ctx
        i
        cs
        df
  | Just (i, BX) <- ctxResolve ctx v,
    MatchBytes cs df <- bs =
      emitLitMatching
        MatchY
        "missing bytes case"
        rns
        grpr
        grpn
        rec
        ctx
        i
        cs
        df
  | MatchSum _ <- bs =
      -- accepted only as the body of the let that binds its tag, above
      internalBug [] $
        "emitSection: an unboxed sum match away from the let that binds its tag: " ++ show (TMatch v bs)
  | Just (_, cc) <- ctxResolve ctx v =
      internalBug [] $
        "emitSection: mismatched calling convention for match: "
          ++ matchCallingError cc bs
  | otherwise =
      internalBug [] $
        "emitSection: could not resolve match variable: " ++ show (ctx, v)
emitSection rns grpr grpn rec ctx (THnd rs nh ah b) =
  case ctxResolve ctx nh of
    Just (i, BX) -> case traverse (ctxResolve ctx) ah of
      Nothing -> case ah of
        Just v -> emitSectionVErr v
        Nothing ->
          internalBug [] "emitSection: ctxResolve failed without variable"
      Just mj ->
        Ins (Reset (EC.setFromList ws) i (fst <$> mj))
          <$> emitSection rns grpr grpn rec ctx b
    _ -> emitSectionVErr nh
  where
    ws = dnum rns <$> rs
emitSection rns grpr grpn rec ctx (TShift r v e) =
  Ins (Capture $ dnum rns r)
    <$> emitSection rns grpr grpn rec (Var v BX ctx) e
emitSection _ _ _ _ ctx (TFrc v)
  | Just (i, BX) <- ctxResolve ctx v =
      countCtx ctx $ App False (Stk i) ZArgs
  | Just _ <- ctxResolve ctx v =
      internalBug [] $
        "emitSection: values to be forced must be boxed: " ++ show v
  | otherwise = emitSectionVErr v
emitSection _ _ _ _ _ tm =
  internalBug [] $ "emitSection: unhandled code: " ++ show tm

-- Emit the code for a function call

-- | What a record-related function needs from the surrounding emit. Both cases
-- intern a name into a shared table, which is why they can't be computed by
-- the pure `emitFunction`.
data RecEmit
  = -- | the shape for a record construction
    RecEmitShape RecordShape
  | -- | the field reference for a record update
    RecEmitSet FieldRef
  deriving (Show)

emitFunction ::
  (Var v) =>
  RefNums ->
  -- | extra information, when emitting a record construction or update
  Maybe RecEmit ->
  Reference ->
  Word64 -> -- self combinator number
  RCtx v -> -- recursive binding group
  Ctx v -> -- local context
  Func Reference v ->
  Args ->
  Section
emitFunction _ _mshape grpr grpn rec ctx (FVar v) as
  | Just (i, BX) <- ctxResolve ctx v =
      App False (Stk i) as
  | Just j <- rctxResolve rec v =
      let cix = CIx grpr grpn j
       in -- a function of the group called with all its arguments: a
          -- direct call, as of a top-level one (FComb below)
          if M.lookup v (rctxArities rec) == Just (countArgs as)
            then Call False cix cix as
            else App False (Env cix cix) as
  | otherwise = emitSectionVErr v
emitFunction rns _mshape _grpr _ _ _ (FComb r) as
  | Just k <- anum rns r,
    countArgs as == k -- exactly saturated call
    =
      Call False cix cix as
  | otherwise -- slow path
    =
      App False (Env cix cix) as
  where
    n = cnum rns r
    cix = CIx r n 0
emitFunction rns _mshape _grpr _ _ _ (FCon r t) as
  | wideOn,
    countArgs as <= wideK =
      Ins (PackWide (packTags rt t) True as)
        . Yield
        $ VArgR 0 wideWidth
  | otherwise =
      Ins (Pack (packTags rt t) as)
        . Yield
        $ VArg1 0
  where
    rt = toEnum . fromIntegral $ dnum rns r
emitFunction _ (Just (RecEmitShape shape)) _grpr _ _ _ (FRec _rs) as =
  recordArity shape (countArgs as)
    . Ins (RecPack shape as)
    . Yield
    $ VArg1 0
emitFunction _ (Just (RecEmitSet field)) _grpr _ _ _ (FRecSet _field) as =
  Ins (RecSet field as)
    . Yield
    $ VArg1 0
emitFunction _ mrec _grpr _ _ _ f@(FRec _rs) _ =
  internalBug [] $ "emitFunction: record construction without a shape: " ++ show (mrec, f)
emitFunction _ mrec _grpr _ _ _ (FRecSet field) _ =
  internalBug [] $ "emitFunction: record update of " ++ show field ++ " without a field reference: " ++ show mrec
emitFunction rns _mshape _grpr _ _ _ (FReq r e) as =
  -- Currently implementing packed calling convention for abilities
  -- TODO ct is 16 bits, but a is 48 bits. This will be a problem if we have
  -- more than 2^16 types.
  Ins (Pack (packTags rt e) as)
    . App True (Dyn a)
    $ VArg1 0
  where
    a = dnum rns r
    rt = toEnum . fromIntegral $ a
emitFunction _ _mshape _grpr _ _ ctx (FCont k) as
  | Just (i, BX) <- ctxResolve ctx k = Jump i as
  | Nothing <- ctxResolve ctx k = emitFunctionVErr k
  | otherwise = internalBug [] $ "emitFunction: continuations are boxed"
emitFunction _ _mshape _grpr _ _ _ (FPrim _) _ =
  internalBug [] "emitFunction: impossible"
-- the explosion's forms (Unison.Runtime.MCode.Explode): a call of a
-- worker of a function's group, always saturated, and a return of several
-- values, each boxed by 'emitClosures' if it was wide
emitFunction rns _mshape _grpr _ _ _ (FWorker r i) as =
  Call False cix cix as
  where
    cix = CIx r (cnum rns r) i
emitFunction _ _mshape _grpr _ _ _ FYield as = Yield as

countBlock :: Ctx v -> Int
countBlock = go 0
  where
    go !i (Var _ _ ctx) = go (i + 1) ctx
    go !i (Wide _ _ ctx) = go (i + wideWidth) ctx
    go i (Tag ctx) = go (i + 1) ctx
    go i _ = i

matchCallingError :: Mem -> Branched Reference v -> String
matchCallingError cc b = "(" ++ show cc ++ "," ++ brs ++ ")"
  where
    brs
      | MatchData _ _ _ <- b = "MatchData"
      | MatchEmpty <- b = "MatchEmpty"
      | MatchIntegral _ _ <- b = "MatchIntegral"
      | MatchNumeric _ _ _ <- b = "MatchNumeric"
      | MatchRequest _ _ <- b = "MatchRequest"
      | MatchSum _ <- b = "MatchSum"
      | MatchText _ _ <- b = "MatchText"
      | MatchBytes _ _ <- b = "MatchBytes"
      | MatchRec _ _ <- b = "MatchRec"

emitSectionVErr :: (Var v, HasCallStack) => v -> a
emitSectionVErr v =
  internalBug [] $
    "emitSection: could not resolve function variable: " ++ show v

emitFunctionVErr :: (Var v, HasCallStack) => v -> a
emitFunctionVErr v =
  internalBug [] $
    "emitFunction: could not resolve function variable: " ++ show v

-- Emit machine code for a let expression. Some expressions do not
-- require a machine code Let, which uses more complicated stack
-- manipulation.
emitLet ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Direction Word16 ->
  [(v, Mem)] ->
  Ctx v ->
  RNormal v ->
  Emit v Section ->
  Emit v Section
emitLet _ _ _ _ _ _ _ (TLit l) =
  fmap (Ins $ emitLit l)
emitLet _ _ _ _ _ _ _ (TBLit l) =
  fmap (Ins $ emitLit l)
-- emitLet rns grp _   _ _   ctx (TApp (FComb r) args)
--   -- We should be able to tell if we are making a saturated call
--   -- or not here. We aren't carrying the information here yet, though.
--   | False -- not saturated
--   = fmap (Ins . Name (Env n 0) $ emitArgs grp ctx args)
--   where
--   n = cnum rns r
emitLet rns _ grpn _ _ _ ctx (TApp (FCon r n) args) =
  fmap (Ins . Pack (packTags rt n) $ emitArgs grpn ctx args)
  where
    rt = toEnum . fromIntegral $ dnum rns r
emitLet rns _ grpn _ _ _ ctx (TApp (FRec rs) args) = \es -> do
  shape <- recordShape (recNum rns rs) rs
  recordArity shape (length args) $
    fmap (Ins . RecPack shape $ emitArgs grpn ctx args) es
-- A record update needs its field's reference interned, the same way a record literal
-- needs its shape interned. `emitSection` resolves it for a call position; a let needs
-- its own case because a chain of updates (`r@f1.set ..)@f2.set ..`) puts every update
-- but the last one in a let.
emitLet _ _ grpn _ _ _ ctx (TApp (FRecSet field) args) = \es -> do
  fieldRef <- V.head <$> convertFieldNamesToRefs (V.singleton field)
  fmap (Ins (RecSet fieldRef (emitArgs grpn ctx args))) es
emitLet _ _ grpn _ _ _ ctx (TApp (FPrim p) args) =
  fmap (Ins . either emitPOp emitFOp p $ emitArgs grpn ctx args)
emitLet _ _ _ _ _ _ ctx (TDiscard v)
  | Just (i, _) <- ctxResolve ctx v = fmap (Ins $ Discard i)
-- a wide variable boxed in place before it escapes
-- (Unison.Runtime.MCode.Wide)
emitLet _ _ _ _ _ _ ctx (TBox v)
  | Just (i, _) <- ctxResolve ctx v,
    ctxWide ctx v =
      fmap (Ins $ Box i)
  | otherwise = internalBug [] $ "emitLet: a box of a variable that is not wide: " ++ show v
emitLet _ _ _ _ _ _ ctx (TUpdate ind r v)
  | Just (i, _) <- ctxResolve ctx r,
    Just (j, _) <- ctxResolve ctx v =
      fmap (Ins $ SetAff ind i j)
emitLet rns grpr grpn rec d vcs ctx bnd
  | Direct <- d =
      internalBug [] $ "unsupported compound direct let: " ++ show bnd
  | Indirect w <- d =
      \esect -> do
        c <- ask
        f
          <$> emitSection rns grpr grpn rec (Block (letIndex w c) ctx) bnd
          <*> record rns rec ctx vcs w esect
  where
    f s (w, Lam _ f bd) =
      let cix = (CIx grpr grpn w)
       in Let s cix f bd noNativeCell

-- Translate from ANF prim ops to machine code operations. The
-- machine code operations are divided with respect to more detailed
-- information about expected number and types of arguments.
emitPOp :: ANF.POp -> Args -> Instr
-- Integral
emitPOp ANF.ADDI = emitP2 ADDI
emitPOp ANF.ADDN = emitP2 ADDN
emitPOp ANF.SUBI = emitP2 SUBI
emitPOp ANF.SUBN = emitP2 SUBN
emitPOp ANF.DRPN = emitP2 DRPN
emitPOp ANF.MULI = emitP2 MULI
emitPOp ANF.MULN = emitP2 MULN
emitPOp ANF.DIVI = emitP2 DIVI
emitPOp ANF.DIVN = emitP2 DIVN
emitPOp ANF.MODI = emitP2 MODI -- TODO: think about how these behave
emitPOp ANF.MODN = emitP2 MODN -- TODO: think about how these behave
emitPOp ANF.POWI = emitP2 POWI
emitPOp ANF.POWN = emitP2 POWN
emitPOp ANF.SHLI = emitP2 SHLI
emitPOp ANF.SHLN = emitP2 SHLN -- Note: left shift behaves uniformly
emitPOp ANF.SHRI = emitP2 SHRI
emitPOp ANF.SHRN = emitP2 SHRN
emitPOp ANF.LEQI = emitP2 LEQI
emitPOp ANF.LESI = emitP2 LESI
emitPOp ANF.LEQN = emitP2 LEQN
emitPOp ANF.LESN = emitP2 LESN
emitPOp ANF.EQLI = emitP2 EQLI
emitPOp ANF.NEQI = emitP2 NEQI
emitPOp ANF.EQLN = emitP2 EQLN
emitPOp ANF.NEQN = emitP2 NEQN
emitPOp ANF.SGNI = emitP1 SGNI
emitPOp ANF.NEGI = emitP1 NEGI
emitPOp ANF.INCI = emitP1 INCI
emitPOp ANF.INCN = emitP1 INCN
emitPOp ANF.DECI = emitP1 DECI
emitPOp ANF.DECN = emitP1 DECN
emitPOp ANF.TRNC = emitP1 TRNC
emitPOp ANF.TZRO = emitP1 TZRO
emitPOp ANF.LZRO = emitP1 LZRO
emitPOp ANF.POPC = emitP1 POPC
emitPOp ANF.ANDN = emitP2 ANDN
emitPOp ANF.ANDI = emitP2 ANDI
emitPOp ANF.IORN = emitP2 IORN
emitPOp ANF.IORI = emitP2 IORI
emitPOp ANF.XORI = emitP2 XORI
emitPOp ANF.XORN = emitP2 XORN
emitPOp ANF.COMN = emitP1 COMN
emitPOp ANF.COMI = emitP1 COMI
-- Float
emitPOp ANF.ADDF = emitP2 ADDF
emitPOp ANF.SUBF = emitP2 SUBF
emitPOp ANF.MULF = emitP2 MULF
emitPOp ANF.DIVF = emitP2 DIVF
emitPOp ANF.LEQF = emitP2 LEQF
emitPOp ANF.LESF = emitP2 LESF
emitPOp ANF.EQLF = emitP2 EQLF
emitPOp ANF.NEQF = emitP2 NEQF
emitPOp ANF.MINF = emitP2 MINF
emitPOp ANF.MAXF = emitP2 MAXF
emitPOp ANF.POWF = emitP2 POWF
emitPOp ANF.EXPF = emitP1 EXPF
emitPOp ANF.ABSF = emitP1 ABSF
emitPOp ANF.SQRT = emitP1 SQRT
emitPOp ANF.LOGF = emitP1 LOGF
emitPOp ANF.LOGB = emitP2 LOGB
emitPOp ANF.CEIL = emitP1 CEIL
emitPOp ANF.FLOR = emitP1 FLOR
emitPOp ANF.TRNF = emitP1 TRNF
emitPOp ANF.RNDF = emitP1 RNDF
emitPOp ANF.COSF = emitP1 COSF
emitPOp ANF.SINF = emitP1 SINF
emitPOp ANF.TANF = emitP1 TANF
emitPOp ANF.COSH = emitP1 COSH
emitPOp ANF.SINH = emitP1 SINH
emitPOp ANF.TANH = emitP1 TANH
emitPOp ANF.ACOS = emitP1 ACOS
emitPOp ANF.ATAN = emitP1 ATAN
emitPOp ANF.ASIN = emitP1 ASIN
emitPOp ANF.ACSH = emitP1 ACSH
emitPOp ANF.ASNH = emitP1 ASNH
emitPOp ANF.ATNH = emitP1 ATNH
emitPOp ANF.ATN2 = emitP2 ATN2
-- conversions
emitPOp ANF.ITOF = emitP1 ITOF
emitPOp ANF.NTOF = emitP1 NTOF
emitPOp ANF.ITOT = emitP1 ITOT
emitPOp ANF.NTOT = emitP1 NTOT
emitPOp ANF.FTOT = emitP1 FTOT
emitPOp ANF.TTON = emitP1 TTON
emitPOp ANF.TTOI = emitP1 TTOI
emitPOp ANF.TTOF = emitP1 TTOF
emitPOp ANF.CAST = emitP2 CAST
-- text
emitPOp ANF.CATT = emitP2 CATT
emitPOp ANF.TAKT = emitP2 TAKT
emitPOp ANF.DRPT = emitP2 DRPT
emitPOp ANF.IXOT = emitP2 IXOT
emitPOp ANF.SIZT = emitP1 SIZT
emitPOp ANF.UCNS = emitP1 UCNS
emitPOp ANF.USNC = emitP1 USNC
emitPOp ANF.EQLT = emitP2 EQLT
emitPOp ANF.LEQT = emitP2 LEQT
emitPOp ANF.PAKT = emitP1 PAKT
emitPOp ANF.UPKT = emitP1 UPKT
-- sequence
emitPOp ANF.CATS = emitP2 CATS
emitPOp ANF.TAKS = emitP2 TAKS
emitPOp ANF.DRPS = emitP2 DRPS
emitPOp ANF.SIZS = emitP1 SIZS
emitPOp ANF.CONS = emitP2 CONS
emitPOp ANF.SNOC = emitP2 SNOC
emitPOp ANF.IDXS = emitP2 IDXS
emitPOp ANF.VWLS = emitP1 VWLS
emitPOp ANF.VWRS = emitP1 VWRS
emitPOp ANF.SPLL = emitP2 SPLL
emitPOp ANF.SPLR = emitP2 SPLR
-- bytes
emitPOp ANF.PAKB = emitP1 PAKB
emitPOp ANF.UPKB = emitP1 UPKB
emitPOp ANF.TAKB = emitP2 TAKB
emitPOp ANF.DRPB = emitP2 DRPB
emitPOp ANF.IXOB = emitP2 IXOB
emitPOp ANF.IDXB = emitP2 IDXB
emitPOp ANF.SIZB = emitP1 SIZB
emitPOp ANF.FLTB = emitP1 FLTB
emitPOp ANF.CATB = emitP2 CATB
-- universal comparison
emitPOp ANF.EQLU = emitP2 EQLU
emitPOp ANF.LEQU = emitP2 LEQU
emitPOp ANF.LESU = emitP2 LESU
emitPOp ANF.CMPU = emitP2 CMPU
-- code operations
emitPOp ANF.MISS = emitP1 MISS
emitPOp ANF.CACH = emitP1 CACH
emitPOp ANF.LKUP = emitP1 LKUP
emitPOp ANF.TLTT = emitP1 TLTT
emitPOp ANF.CVLD = emitP1 CVLD
emitPOp ANF.LOAD = emitP1 LOAD
emitPOp ANF.VALU = emitP1 VALU
emitPOp ANF.SPEC = emitP1 SPEC
emitPOp ANF.RTIR = emitP1 RTIR
emitPOp ANF.SDBX = emitP2 SDBX
emitPOp ANF.SDBL = emitP1 SDBL
emitPOp ANF.SDBV = emitP2 SDBV
-- error call
emitPOp ANF.EROR = emitP2 THRO
emitPOp ANF.TRCE = emitP2 TRCE
emitPOp ANF.DBTX = emitP1 DBTX
-- Refs
emitPOp ANF.REFN = emitP1 REFN
emitPOp ANF.REFR = emitP1 REFR
emitPOp ANF.REFW = emitP2 REFW
emitPOp ANF.RCAS = refCAS
emitPOp ANF.RRFC = emitP1 RRFC
emitPOp ANF.TIKR = emitP1 TIKR
-- non-prim translations
emitPOp ANF.BLDS = Seq
-- Bools
emitPOp ANF.NOTB = emitP1 NOTB
emitPOp ANF.ANDB = emitP2 ANDB
emitPOp ANF.IORB = emitP2 IORB
emitPOp ANF.FORK = \case
  VArg1 i -> Fork i
  _ -> internalBug [] "fork takes exactly one boxed argument"
emitPOp ANF.ATOM = \case
  VArg1 i -> Atomically i
  _ -> internalBug [] "atomically takes exactly one boxed argument"
emitPOp ANF.PRNT = \case
  VArg1 i -> Print i
  _ -> internalBug [] "print takes exactly one boxed argument"
emitPOp ANF.INFO = \case
  ZArgs -> Info "debug"
  _ -> internalBug [] "info takes no arguments"
emitPOp ANF.TFRC = \case
  VArg1 i -> TryForce i
  _ -> internalBug [] "tryEval takes exactly one boxed argument"
emitPOp ANF.KEEP = \case
  VArg1 i -> KeepAlive i
  _ -> internalBug [] "keepAlive takes exactly one boxed argument"
emitPOp ANF.FGNN = \case
  VArg2 i j -> NewForeignPtr i j
  _ -> internalBug [] "newForeignPtr takes exactly two boxed arguments"
emitPOp ANF.FGNF = \case
  VArg2 i j -> AddFinalizer i j
  _ -> internalBug [] "addFinalizer takes exactly two boxed arguments"
emitPOp ANF.MKCB = \case
  VArg2 i j -> MkCallback i j
  _ -> internalBug [] "mkCallback takes exactly two boxed arguments"

-- handled in emitSection because Die is not an instruction

-- Emit machine code for ANF IO operations. These are all translated
-- to 'foreing function' calls, but there is a special case for the
-- standard handle access function, because it does not yield an
-- explicit error.
emitFOp :: ForeignFunc -> Args -> Instr
emitFOp fop = ForeignCall True fop

-- Helper functions for packing the variable argument representation
-- into the indexes stored in prim op instructions
emitP1 :: Prim1 -> Args -> Instr
emitP1 p (VArg1 i) = Prim1 p i
emitP1 p a =
  internalBug [] $
    "wrong number of args for unary unboxed primop: "
      ++ show (p, a)

emitP2 :: Prim2 -> Args -> Instr
emitP2 p (VArg2 i j) = Prim2 p i j
emitP2 p a =
  internalBug [] $
    "wrong number of args for binary unboxed primop: "
      ++ show (p, a)

refCAS :: Args -> Instr
refCAS (VArgN (primArrayToList -> [i, j, k])) = RefCAS i j k
refCAS a =
  internalBug [] $
    "wrong number of args for refCAS: "
      ++ show a

emitDataMatching ::
  (Var v) =>
  Reference ->
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  EnumMap CTag ([Mem], RNormal v) ->
  Maybe (RNormal v) ->
  Emit v Branch
emitDataMatching r rns grpr grpn rec ctx cs df =
  mkBranch <$> edf <*> traverse (emitArm rns grpr grpn rec ctx) (coerce cs)
  where
    -- Note: this is not really accurate. A default data case needs
    -- stack space corresponding to the actual data that shows up there.
    -- However, we currently don't use default cases for data.
    edf
      | Just co <- df = emitSection rns grpr grpn rec ctx co
      | otherwise = countCtx ctx $ Die ("missing data case for hash " <> show r)

-- Emits code corresponding to an unboxed sum match.
-- The match is against a tag on the stack, and cases introduce
-- variables to the middle of the context, because the fields were
-- already there, but it was unknown how many there were until
-- branching on the tag.
emitSumMatching ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  v ->
  Int ->
  EnumMap Word64 ([Mem], RNormal v) ->
  Emit v Section
emitSumMatching rns grpr grpn rec ctx v i cs =
  MatchW i edf <$> traverse (emitSumCase rns grpr grpn rec ctx v) cs
  where
    edf = Die "uncovered unboxed sum case"

emitRequestMatching ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  EnumMap Word64 (EnumMap CTag ([Mem], RNormal v)) ->
  RNormal v ->
  Emit v (Section, EnumMap Word64 Branch)
emitRequestMatching rns grpr grpn rec ctx hs df = (,) <$> pur <*> tops
  where
    pur = emitCase rns grpr grpn rec ctx ([BX], df)
    tops = traverse f (coerce hs)
    f cs = mkBranch edf <$> traverse (emitArm rns grpr grpn rec ctx) cs
    edf = Die "unhandled ability"

emitLitMatching ::
  (Var v) =>
  (Traversable f) =>
  (Int -> Section -> f Section -> Section) ->
  String ->
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  Int ->
  f (RNormal v) ->
  Maybe (RNormal v) ->
  Emit v Section
emitLitMatching con err rns grpr grpn rec ctx i cs df =
  con i <$> edf <*> traverse (emitCase rns grpr grpn rec ctx . ([],)) cs
  where
    edf
      | Just co <- df = emitSection rns grpr grpn rec ctx co
      | otherwise = countCtx ctx $ Die err

emitCase ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  ([Mem], RNormal v) ->
  Emit v Section
emitCase rns grpr grpn rec ctx (ccs, TAbss vs bo) =
  emitSection rns grpr grpn rec (pushCtx (zip vs ccs) ctx) bo

-- | A data or request match arm: its code with the number of fields it
-- binds, the slots 'emitCase' lays its context out with (see 'Arm').
emitArm ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  ([Mem], RNormal v) ->
  Emit v Branch'
emitArm rns grpr grpn rec ctx c@(ccs, TAbss vs _) =
  Arm (length (zip vs ccs)) <$> emitCase rns grpr grpn rec ctx c

type Branch' = Arm CombIx

emitSumCase ::
  (Var v) =>
  RefNums ->
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  v ->
  ([Mem], RNormal v) ->
  Emit v Section
emitSumCase rns grpr grpn rec ctx v (ccs, TAbss vs bo) =
  emitSection rns grpr grpn rec (sumCtx ctx v $ zip vs ccs) bo

litToMLit :: ANF.Lit Reference -> MLit
litToMLit (ANF.I i) = MI (fromIntegral i)
litToMLit (ANF.N n) = MN n
litToMLit (ANF.C c) = MC c
litToMLit (ANF.F d) = MD d
litToMLit (ANF.T t) = MT t
litToMLit (ANF.LM r) = MM r
litToMLit (ANF.LY r) = MY r

-- | Emit a literal as a machine literal of the correct boxed/unboxed format.
emitLit :: ANF.Lit Reference -> Instr
emitLit = Lit . litToMLit

-- Emits some fix-up code for calling functions. Some of the
-- variables in scope come from the top-level let rec, but these
-- are definitions, not values on the stack. These definitions cannot
-- be passed directly as function arguments, and must have a
-- corresponding stack entry allocated first. So, this function inserts
-- these allocations and passes the appropriate context into the
-- provided continuation.
emitClosures ::
  (Var v) =>
  Reference ->
  Word64 ->
  RCtx v ->
  Ctx v ->
  [v] ->
  (Ctx v -> Args -> Emit v Section) ->
  Emit v Section
emitClosures grpr grpn rec ctx args k =
  allocate ctx args $ \ctx -> k ctx $ emitArgs grpn ctx args
  where
    allocate ctx [] k = k ctx
    allocate ctx (a : as) k
      | Just _ <- ctxResolve ctx a = allocate ctx as k
      | Just n <- rctxResolve rec a =
          let cix = (CIx grpr grpn n)
           in Ins (Name (Env cix cix) ZArgs) <$> allocate (Var a BX ctx) as k
      | otherwise =
          internalBug [] $ "emitClosures: unknown reference: " ++ show a ++ show grpr

emitArgs :: (Var v) => Word64 -> Ctx v -> [v] -> Args
emitArgs grpn ctx args
  | Just l <- traverse (ctxResolve ctx) args = demuxArgs l
  | otherwise =
      internalBug [] $
        "emitArgs["
          ++ show grpn
          ++ "]: "
          ++ "could not resolve argument variables: "
          ++ show args

-- Turns a list of stack positions and calling conventions into the
-- argument format expected in the machine code.
demuxArgs :: [(Int, Mem)] -> Args
demuxArgs = \case
  [] -> ZArgs
  [(i, _)] -> VArg1 i
  [(i, _), (j, _)] -> VArg2 i j
  args -> VArgN $ PA.primArrayFromList (fst <$> args)

combDeps :: GComb val comb -> [Word64]
combDeps (Lam _ _ s) = sectionDeps s
combDeps (CachedVal {}) = []

combTypes :: GComb any comb -> [Word64]
combTypes (Lam _ _ s) = sectionTypes s
combTypes (CachedVal {}) = []

sectionDeps :: GSection comb -> [Word64]
sectionDeps (App _ (Env (CIx _ w _) _) _) = [w]
sectionDeps (Call _ (CIx _ w _) _ _) = [w]
sectionDeps (Match _ br) = branchDeps br
sectionDeps (DMatch _ _ br) = branchDeps br
sectionDeps (RMatch _ pu br) =
  sectionDeps pu ++ foldMap branchDeps br
sectionDeps (NMatch _ _ br) = branchDeps br
sectionDeps (Ins i s)
  | Name (Env (CIx _ w _) _) _ <- i = w : sectionDeps s
  | otherwise = sectionDeps s
sectionDeps (Let s (CIx _ w _) _ b _) =
  w : sectionDeps s ++ sectionDeps b
sectionDeps _ = []

sectionTypes :: GSection comb -> [Word64]
sectionTypes (Ins i s) = instrTypes i ++ sectionTypes s
sectionTypes (Let s _ _ b _) = sectionTypes s ++ sectionTypes b
sectionTypes (Match _ br) = branchTypes br
sectionTypes (DMatch _ _ br) = branchTypes br
sectionTypes (NMatch _ _ br) = branchTypes br
sectionTypes (RMatch _ pu br) =
  sectionTypes pu ++ foldMap branchTypes br
sectionTypes _ = []

instrTypes :: GInstr comb -> [Word64]
instrTypes (Pack (PackedTag w) _) = [w `shiftR` 16]
instrTypes (PackWide (PackedTag w) _ _) = [w `shiftR` 16]
instrTypes (Reset ws _ _) = setToList ws
instrTypes (Capture w) = [w]
instrTypes _ = []

branchDeps :: GBranch comb -> [Word64]
branchDeps (Test1 _ (Arm _ s1) d) = sectionDeps s1 ++ sectionDeps d
branchDeps (Test2 _ (Arm _ s1) _ (Arm _ s2) d) =
  sectionDeps s1 ++ sectionDeps s2 ++ sectionDeps d
branchDeps (TestW d m) =
  sectionDeps d ++ foldMap (sectionDeps . armSection) m
branchDeps (TestT d m) =
  sectionDeps d ++ foldMap sectionDeps m
branchDeps (TestY d m) =
  sectionDeps d ++ foldMap sectionDeps m

branchTypes :: GBranch comb -> [Word64]
branchTypes (Test1 _ (Arm _ s1) d) = sectionTypes s1 ++ sectionTypes d
branchTypes (Test2 _ (Arm _ s1) _ (Arm _ s2) d) =
  sectionTypes s1 ++ sectionTypes s2 ++ sectionTypes d
branchTypes (TestW d m) =
  sectionTypes d ++ foldMap (sectionTypes . armSection) m
branchTypes (TestT d m) =
  sectionTypes d ++ foldMap sectionTypes m
branchTypes (TestY d m) =
  sectionTypes d ++ foldMap sectionTypes m

indent :: Int -> ShowS
indent ind = showString (replicate (ind * 2) ' ')

-- | The frames a section is written out as, when they are not its own
-- ('Deopt'): one line per frame, the section it resumes and its slots.
prettyBase :: FrameLayout -> ShowS
prettyBase lay = case baseFrames lay of
  Nothing -> id
  Just (Deopt frames) -> foldr (\(BaseFrame ix slots) r -> showString "  base " . shows ix . showString ": " . showList' slots . showString "\n" . r) id frames
  Just (Elided slots) -> showString "  base: none, pending " . showList' slots . showString "\n"
  where
    showList' slots = showString "[" . foldr (.) id (intersperse (showString ", ") (map slot slots)) . showString "]"
    slot = \case
      Copy d i -> shows d . showString "." . shows i
      PackSlot t ss -> showString "pack " . shows t . showString " " . showList' ss
      RecSlot sh ss -> showString "record " . shows (shapeRef sh) . showString " " . showList' ss
      SetSlot f b x -> showString "set " . shows f . showString " " . showList' [b, x]
      Dead -> showString "dead"

prettyCombs ::
  Word64 ->
  EnumMap Word64 Comb ->
  ShowS
prettyCombs w es =
  foldr
    (\(i, c) r -> prettyComb w i c . showString "\n" . r)
    id
    (mapToList es)

prettyComb :: (Show val, Show comb) => Word64 -> Word64 -> GComb val comb -> ShowS
prettyComb w i = \case
  (Comb (LamI a _ s _) lay) ->
    shows w
      . showString ":"
      . shows i
      . showString ":"
      . shows a
      . showString "\n"
      . prettyBase lay
      . prettySection 2 s
  (CachedVal a b) ->
    shows w
      . showString ":"
      . shows i
      . showString ":"
      . shows a
      . showString "\n"
      . shows b

prettySection :: (Show comb) => Int -> GSection comb -> ShowS
prettySection ind sec =
  indent ind . case sec of
    App _ r as ->
      showString "App "
        . prettyGRef 12 r
        . showString " "
        . prettyArgs as
    Call _ i _ as ->
      showString "Call " . prettyCIx i . showString " " . prettyArgs as
    Jump i as ->
      showString "Jump " . shows i . showString " " . prettyArgs as
    Match i bs ->
      showString "Match "
        . shows i
        . showString "\n"
        . prettyBranches (ind + 1) bs
    Yield as -> showString "Yield " . prettyArgs as
    Ins i nx ->
      prettyIns i . showString "\n" . prettySection ind nx
    Let s _ _ b _ ->
      showString "Let\n"
        . prettySection (ind + 2) s
        . showString "\n"
        . prettySection ind b
    Die s -> showString $ "Die " ++ s
    Exit -> showString "Exit"
    DMatch _ i bs ->
      showString "DMatch "
        . shows i
        . showString "\n"
        . prettyBranches (ind + 1) bs
    NMatch _ i bs ->
      showString "NMatch "
        . shows i
        . showString "\n"
        . prettyBranches (ind + 1) bs
    RMatch i pu bs ->
      showString "RMatch "
        . shows i
        . showString "\nPUR ->\n"
        . prettySection (ind + 1) pu
        . foldr (\p r -> rqc p . r) id (mapToList bs)
      where
        rqc (i, e) =
          showString "\n"
            . shows i
            . showString " ->\n"
            . prettyBranches (ind + 1) e

prettyCIx :: CombIx -> ShowS
prettyCIx (CIx r _ n) =
  prettyRef r . if n == 0 then id else showString "-" . shows n

prettyRef :: Reference -> ShowS
prettyRef = showString . Text.unpack . showShort 10

prettyGRef :: Int -> GRef comb -> ShowS
prettyGRef p r =
  showParen (p > 10) $ case r of
    Stk i -> showString "Stk " . shows i
    Dyn w -> showString "Dyn " . shows w
    Env cix _ -> showString "Env " . prettyCIx cix

prettyBranches :: forall comb. (Show comb) => Int -> GBranch comb -> ShowS
prettyBranches ind bs =
  case bs of
    Test1 i e df -> pdf df . parm i e
    Test2 i ei j ej df -> pdf df . parm i ei . parm j ej
    TestW df m ->
      pdf df . foldr (\(i, e) r -> parm i e . r) id (mapToList m)
    TestT df m ->
      pdf df . foldr (\(i, e) r -> pscase i e . r) id (M.toList m)
    TestY df m ->
      pdf df . foldr (\(i, e) r -> pscase i e . r) id (M.toList m)
  where
    -- a data or request arm with the field count it binds
    parm i (Arm n e) =
      showString "\n"
        . indent ind
        . shows i
        . showString (" [" ++ show n ++ "] ->\n")
        . prettySection (ind + 1) e
    pdf e = indent ind . showString "DFLT ->\n" . prettySection (ind + 1) e
    pscase :: (Show a) => a -> GSection comb -> ShowS
    pscase t e =
      showString "\n"
        . indent ind
        . shows t
        . showString " ->\n"
        . prettySection (ind + 1) e

prettyIns :: (Show comb) => GInstr comb -> ShowS
prettyIns (Pack i as) =
  showString "Pack "
    . shows i
    . (' ' :)
    . prettyArgs as
prettyIns (PackWide i base as) =
  showString (if base then "PackWideRet " else "PackWide ")
    . shows i
    . (' ' :)
    . prettyArgs as
prettyIns (Box i) = showString "Box " . shows i
prettyIns (Lit l) =
  showString "Lit " . showsPrec 11 l
prettyIns (Name r as) =
  showString "Name "
    . prettyGRef 12 r
    . (' ' :)
    . prettyArgs as
prettyIns i = shows i

prettyArgs :: Args -> ShowS
prettyArgs ZArgs = showString "ZArgs"
prettyArgs v = showParen True $ shows v

-- | If running in a sandboxed environment, replace all restricted foreign functions with an error.
sanitizeCombsOfForeignFuncs :: Bool -> (Set ForeignFunc) -> EnumMap Word64 (EnumMap Word64 (GComb Void CombIx)) -> EnumMap Word64 (EnumMap Word64 (GComb Void CombIx))
sanitizeCombsOfForeignFuncs sanitize sandboxedForeigns m
  | sanitize = (fmap . fmap) (sanitizeComb sandboxedForeigns) m
  | otherwise = m

sanitizeComb :: Set ForeignFunc -> GComb Void CombIx -> GComb Void CombIx
sanitizeComb sandboxedForeigns = \case
  Comb (LamI a b s c) lay -> Comb (LamI a b (sanitizeSection sandboxedForeigns s) c) lay

-- | Crawl the source code and statically replace all sandboxed foreign funcs with an error.
sanitizeSection :: Set ForeignFunc -> GSection CombIx -> GSection CombIx
sanitizeSection sandboxedForeigns section = case section of
  Ins (ForeignCall _ f as) nx
    | Set.member f sandboxedForeigns -> Ins (SandboxingFailure (foreignFuncBuiltinName f)) (sanitizeSection sandboxedForeigns nx)
    | otherwise -> Ins (ForeignCall True f as) (sanitizeSection sandboxedForeigns nx)
  Ins i nx -> Ins i (sanitizeSection sandboxedForeigns nx)
  App {} -> section
  Call {} -> section
  Jump {} -> section
  Match i bs -> Match i (sanitizeBranches sandboxedForeigns bs)
  Yield {} -> section
  Let s i f b c -> Let (sanitizeSection sandboxedForeigns s) i f (sanitizeSection sandboxedForeigns b) c
  Die {} -> section
  Exit -> section
  DMatch i j bs -> DMatch i j (sanitizeBranches sandboxedForeigns bs)
  NMatch i j bs -> NMatch i j (sanitizeBranches sandboxedForeigns bs)
  RMatch i s bs -> RMatch i (sanitizeSection sandboxedForeigns s) (fmap (sanitizeBranches sandboxedForeigns) bs)

sanitizeBranches :: Set ForeignFunc -> GBranch CombIx -> GBranch CombIx
sanitizeBranches sandboxedForeigns = \case
  Test1 i s d -> Test1 i (sanitizeArm s) (sanitizeSection sandboxedForeigns d)
  Test2 i s j t d -> Test2 i (sanitizeArm s) j (sanitizeArm t) (sanitizeSection sandboxedForeigns d)
  TestW d m -> TestW (sanitizeSection sandboxedForeigns d) (fmap sanitizeArm m)
  TestT d m -> TestT (sanitizeSection sandboxedForeigns d) (fmap (sanitizeSection sandboxedForeigns) m)
  TestY d m -> TestY (sanitizeSection sandboxedForeigns d) (fmap (sanitizeSection sandboxedForeigns) m)
  where
    sanitizeArm (Arm n s) = Arm n (sanitizeSection sandboxedForeigns s)

-- | How many slots an instruction pushes onto the frame, or Nothing where
-- the interpreter takes over from here (a capture, a sandboxing failure).
-- The one account of an instruction's effect on the frame: the JIT's code
-- generator lays frames out by it and 'resultCount' counts a primitive's
-- results by it, so the two cannot disagree.
pushCount :: GInstr comb -> Maybe Int
pushCount = \case
  Prim1 LOAD _ -> Just 2 -- a tag and the value
  Prim1 _ _ -> Just 1
  Prim2 TRCE _ _ -> Just 0
  Prim2 THRO _ _ -> Just 0 -- never returns
  Prim2 _ _ _ -> Just 1
  RefCAS {} -> Just 1
  ForeignCall {} -> Just 1
  DLLCall -> Just 1
  SetAff {} -> Just 0
  Capture _ -> Nothing
  Discard _ -> Nothing
  Name _ _ -> Just 1
  Info _ -> Just 0
  Pack {} -> Just 1
  PackWide {} -> Just wideWidth
  Box _ -> Just 0
  RecPack {} -> Just 1
  RecUnpack fields _ -> Just (V.length fields)
  RecSet {} -> Just 1
  Lit _ -> Just 1
  Print _ -> Just 0
  Reset {} -> Just 0
  InLocal _ -> Just 0
  Fork _ -> Just 1
  Atomically _ -> Just 1
  Seq _ -> Just 1
  TryForce _ -> Just 1
  SandboxingFailure _ -> Nothing
  KeepAlive _ -> Just 0
  NewForeignPtr _ _ -> Just 1
  AddFinalizer _ _ -> Just 0
  MkCallback _ _ -> Just 1

-- | For the two primitives whose result is an unboxed sum, the fields the
-- interpreter leaves under the tag it pushes, by tag (its LOAD and
-- TryForce cases; 'pushCount' counts LOAD's as two, the tag and the one
-- field, and TryForce's as the one slot it reserves before the sum is
-- known). A match on the tag binds these in place, so an arm has to bind
-- exactly this many; the emitter holds it to that.
sumFields :: ANF.POp -> Word64 -> Maybe Int
sumFields ANF.LOAD 0 = Just 1 -- the references that could not be resolved
sumFields ANF.LOAD 1 = Just 1 -- the value
sumFields ANF.TFRC 0 = Just 3 -- the exception's type link, message and payload
sumFields ANF.TFRC 1 = Just 1 -- the value
sumFields _ _ = Nothing
